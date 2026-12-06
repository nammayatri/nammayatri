module SharedLogic.FRFSStatus where

import API.Types.UI.FRFSTicketService
import qualified API.Types.UI.FRFSTicketService as FRFSBookingPaymentAPI (FRFSBookingPaymentAPI (..))
import qualified API.Types.UI.FRFSTicketService as FRFSTicketService
import qualified BecknV2.FRFS.Enums as Spec
import BecknV2.FRFS.Utils
import Control.Monad.Extra hiding (fromMaybeM)
import qualified Data.Text as Text
import qualified Domain.Types.BoardingOtp as DBoardingOtp
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import qualified Domain.Types.FRFSQuoteCategory as FRFSQuoteCategory
import Domain.Types.FRFSQuoteCategoryType
import qualified Domain.Types.FRFSTicket as DFRFSTicket
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSTicketBookingPayment
import qualified Domain.Types.FRFSTicketBookingPaymentCategory as DTBPC
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBooking
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Journey as DJ
import qualified Domain.Types.JourneyLeg as DJL
import Domain.Types.Merchant
import qualified Domain.Types.Merchant as Merchant
import Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPassPayment as Fields
import EulerHS.Prelude hiding (all, and, any, concatMap, elem, find, foldr, forM_, fromList, groupBy, hoistMaybe, id, length, map, mapM_, maximum, null, readMaybe, toList, whenJust)
import qualified ExternalBPP.CallAPI.Confirm as CallExternalBPP
import qualified ExternalBPP.CallAPI.Status as CallExternalBPP
import qualified ExternalBPP.CallAPI.Types as CallExternalBPP
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import Kernel.External.Payment.Interface
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude hiding (whenJust)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.Common as Common
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common hiding (mkPrice)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQPaymentTransaction
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.FRFSPassConfirm as FRFSPassConfirm
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.FRFSUtils as Utils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import SharedLogic.JobScheduler as JobScheduler
import SharedLogic.Offer as SOffer
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.BecknConfig as CQBC
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Person as CQPerson
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.BecknConfig as SQBC
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.FRFSRecon as QFRFSRecon
import qualified Storage.Queries.FRFSTicket as QFRFSTicket
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSTicketBookingPaymentCategory as QFRFSTicketBookingPaymentCategory
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics.BAPMetrics as Metrics
import qualified Tools.Payment as Payment
import qualified Tools.Wallet as TWallet

-- pass isMultiModalBooking = True in case of multimodal flow
frfsBookingStatus ::
  (CallExternalBPP.FRFSConfirmFlow m r c, HasField "blackListedJobs" r [Text], HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r) =>
  (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Bool ->
  (((DFRFSTicketBookingPayment.FRFSTicketBookingPayment, DPaymentOrder.PaymentOrder, Maybe DPayment.PaymentStatusResp) -> m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes) -> m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes) ->
  DFRFSTicketBooking.FRFSTicketBooking ->
  DP.Person ->
  (DJL.JourneyLeg -> Id DFRFSQuote.FRFSQuote -> m ()) ->
  m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
frfsBookingStatus (personId, merchantId_) isMultiModalBooking withPaymentStatusResponseHandler booking' person switchFRFSQuoteTier = do
  logInfo $ "frfsBookingStatus for booking: " <> show booking'
  let bookingId = booking'.id
  merchant <- CQM.findById merchantId_ >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = booking'.merchantOperatingCityId.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory booking'.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback booking'.merchantOperatingCityId merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory booking'.vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
  unless (personId == booking'.riderId) $ throwError AccessDenied
  now <- getCurrentTime
  let validTillWithBuffer = addUTCTime 5 booking'.validTill
  -- No trip release here: the trip is debited in OnConfirm once the booking is CONFIRMED, and
  -- this guard excludes CONFIRMED, so nothing has been spent for anything reaching this line.
  when (booking'.status /= DFRFSTicketBooking.CONFIRMED && booking'.status /= DFRFSTicketBooking.FAILED && booking'.status /= DFRFSTicketBooking.CANCELLED && booking'.status /= DFRFSTicketBooking.RESCHEDULED && validTillWithBuffer < now) $
    void $ Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "expired_before_status_check" booking'
  booking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId booking.quoteId
  merchantOperatingCity <- getMerchantOperatingCityFromBooking booking
  let commonPersonId = Kernel.Types.Id.cast @DP.Person @DPayment.Person person.id
  logInfo $ "Booking status: " <> show booking.status
  case booking.status of
    DFRFSTicketBooking.NEW -> buildFRFSTicketBookingStatusAPIRes booking quoteCategories Nothing
    DFRFSTicketBooking.FAILED -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, paymentOrder, paymentStatusResp) -> do
        logInfo $ "payment status resp: " <> show paymentStatusResp
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        logInfo $ "payment booking status: " <> show paymentBookingStatus
        when (paymentBookingStatus == FRFSTicketService.FAILURE) do
          void $ Utils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.FAILED "payment_failure_in_failed_booking" (Just booking) paymentBooking
          let mPrice = Common.mkPrice (Just booking'.totalPrice.currency) (HighPrecMoney $ toRational (0 :: Int))
          void $ QFRFSRecon.updateTOrderValueAndSettlementAmountById mPrice mPrice booking.id
        when (paymentBookingStatus == FRFSTicketService.SUCCESS) do
          void $ markJourneyPaymentSuccess booking paymentOrder paymentBooking
        when (paymentBookingStatus == FRFSTicketService.PENDING) do
          void $ Utils.markFRFSBookingStatus DFRFSTicketBooking.PAYMENT_PENDING "payment_pending_recheck" booking
          void $ Utils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.PENDING "payment_pending_recheck" (Just booking) paymentBooking
        buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
    DFRFSTicketBooking.CONFIRMING -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, _, paymentStatusResp) -> do
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        if addUTCTime 5 booking.validTill < now
          then do
            logInfo $ "booking is expired in confirming: " <> show booking
            -- Still CONFIRMING, so no trip was ever debited (OnConfirm does that at CONFIRMED).
            void $ Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "expired_in_confirming" booking
            let updatedBooking = makeUpdatedBooking booking DFRFSTicketBooking.FAILED Nothing Nothing
            buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories (buildPaymentObject updatedBooking paymentBooking paymentBookingStatus)
          else do
            buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes paymentBooking paymentBookingStatus booking quoteCategories
              `orElseM` buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
    DFRFSTicketBooking.CONFIRMED -> do
      void $ addPaymentoffersTags booking'.totalPrice person
      fork "FRFS Booking Status" $ CallExternalBPP.status merchant.id merchantOperatingCity bapConfig booking
      withPaymentStatusResponseHandler $ \(paymentBooking, _, paymentStatusResp) -> do
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes paymentBooking paymentBookingStatus booking quoteCategories
          `orElseM` buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
    DFRFSTicketBooking.APPROVED -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, paymentOrder, paymentStatusResp) -> do
        logInfo $ "payment status response: " <> show paymentStatusResp
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        if paymentBookingStatus == FRFSTicketService.FAILURE
          then do
            logInfo $ "payment failed in approved: " <> show booking
            -- APPROVED, so pre-confirm: nothing debited, nothing to give back.
            Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "payment_failure_in_approved" booking
            Utils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.FAILED "payment_failure_in_approved" (Just booking) paymentBooking
            let updatedBooking = makeUpdatedBooking booking DFRFSTicketBooking.FAILED Nothing Nothing
            buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories (buildPaymentObject updatedBooking paymentBooking paymentBookingStatus)
          else
            if (paymentBookingStatus == FRFSTicketService.SUCCESS) && (booking.validTill < now)
              then do
                logInfo $ "booking is expired in approved: " <> show booking
                void $ Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "expired_in_approved" booking
                let updatedBooking = makeUpdatedBooking booking DFRFSTicketBooking.FAILED Nothing Nothing
                buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories (buildPaymentObject updatedBooking paymentBooking paymentBookingStatus)
              else do
                txn <- HQPaymentTransaction.findNewTransactionByOrderId paymentOrder.id
                let paymentStatus_ = if isNothing txn then FRFSTicketService.NEW else paymentBookingStatus
                void $ Utils.markFRFSBookingStatus DFRFSTicketBooking.PAYMENT_PENDING "awaiting_payment_in_approved" booking
                let updatedBooking = makeUpdatedBooking booking DFRFSTicketBooking.PAYMENT_PENDING Nothing Nothing
                paymentOrder_ <- buildCreateOrderResp paymentOrder commonPersonId merchantOperatingCity.id booking
                let paymentObj =
                      Just $
                        FRFSTicketService.FRFSBookingPaymentAPI
                          { status = paymentStatus_,
                            paymentOrder = paymentOrder_,
                            transactionId = Nothing
                          }
                buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories paymentObj
    DFRFSTicketBooking.PAYMENT_PENDING -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, paymentOrder, paymentStatusResp) -> do
        logInfo $ "paymentStatusResp: " <> show paymentStatusResp
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        logInfo $ "paymentBookingStatus: " <> show paymentBookingStatus
        bookingApiResp <-
          if paymentBookingStatus == FRFSTicketService.FAILURE
            then do
              logInfo $ "payment failed in payment pending: " <> show booking <> ", status: " <> show paymentBookingStatus
              Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "payment_failure_in_payment_pending" booking
              Utils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.FAILED "payment_failure_in_payment_pending" (Just booking) paymentBooking
              let updatedBooking = makeUpdatedBooking booking DFRFSTicketBooking.FAILED Nothing Nothing
              buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories (buildPaymentObject updatedBooking paymentBooking paymentBookingStatus)
            else
              if (paymentBookingStatus == FRFSTicketService.SUCCESS) && (booking.validTill < now)
                then do
                  logInfo $ "booking is expired in payment success and booking is expired: " <> show booking
                  void $ Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "expired_in_payment_pending" booking
                  let updatedBooking = makeUpdatedBooking booking DFRFSTicketBooking.FAILED Nothing Nothing
                  void $ markJourneyPaymentSuccess updatedBooking paymentOrder paymentBooking
                  buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories (buildPaymentObject updatedBooking paymentBooking paymentBookingStatus)
                else do
                  integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity booking
                  let fareCachingAllowed = case integratedBppConfig.providerConfig of
                        DIBC.ONDC ondcCfg -> fromMaybe False ondcCfg.fareCachingAllowed
                        _ -> False
                  let shouldProceedWithConfirm =
                        if fareCachingAllowed
                          then fromMaybe False booking.ondcOnInitReceived
                          else True
                  if paymentBookingStatus == FRFSTicketService.SUCCESS && shouldProceedWithConfirm
                    then do
                      -- Add default TTL of 1 min or the value provided in the config
                      let updatedTTL = addUTCTime (maybe 60 intToNominalDiffTime bapConfig.confirmTTLSec) now
                      transactions <- HQPaymentTransaction.findAllByOrderId paymentOrder.id
                      txnId <- getSuccessTransactionId transactions
                      isLockAcquired <- Hedis.runInMasterCloudRedisCellWithCrossAppRedis $ Hedis.tryLockRedis (FRFSUtils.frfsPaymentSuccessLockKey bookingId) FRFSUtils.paymentSuccessLockTtlSec
                      if isLockAcquired
                        then do
                          void $ Utils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.SUCCESS "payment_success" (Just booking) paymentBooking
                          void $ QFRFSTicketBooking.updateStatusValidTillAndPaymentTxnByIdAndTicketBookingPaymentId DFRFSTicketBooking.CONFIRMING updatedTTL (Just txnId.getId) (Just paymentBooking.id.getId) booking.id
                          unless (booking.status == DFRFSTicketBooking.CONFIRMING) $
                            Metrics.incrementFRFSBookingCount booking.merchantId.getId booking.merchantOperatingCityId.getId (show booking.vehicleType) (show DFRFSTicketBooking.CONFIRMING) "payment_success"
                          mbJourneyLeg <- markJourneyPaymentSuccess booking paymentOrder paymentBooking
                          quoteUpdatedBooking <- maybeM (pure booking) pure (QFRFSTicketBooking.findById bookingId)
                          let mRiderName = person.firstName <&> (\fName -> person.lastName & maybe fName (\lName -> fName <> " " <> lName))
                          mRiderNumber <- mapM decrypt person.mobileNumber
                          whenJust paymentStatusResp $ \statusResp -> do
                            void $ QFRFSTicketBooking.insertPayerVpaIfNotPresent statusResp.payerVpa bookingId
                          mbJourney <- case mbJourneyLeg of
                            Just journeyLeg -> do
                              QJourney.findByPrimaryKey journeyLeg.journeyId
                            Nothing -> pure Nothing
                          let mbIsSingleMode = mbJourney >>= (.isSingleMode)
                          void $ addPaymentoffersTags quoteUpdatedBooking.totalPrice person
                          -- Use payment categories if available, otherwise fall back to quote categories
                          paymentCategories <- QFRFSTicketBookingPaymentCategory.findAllByPaymentId paymentBooking.id
                          let categoriesToUse = if null paymentCategories then quoteCategories else map paymentCategoryToQuoteCategory paymentCategories
                          confirmResp <- CallExternalBPP.confirm merchant merchantOperatingCity bapConfig (mRiderName, mRiderNumber) quoteUpdatedBooking categoriesToUse mbIsSingleMode
                          updatedBooking <-
                            case confirmResp of
                              Left err -> do
                                void $ QFRFSTicketBooking.updateFailureReasonById (Just err) booking.id
                                void $ Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "bpp_confirm_failed" booking
                                return $ makeUpdatedBooking booking DFRFSTicketBooking.FAILED Nothing Nothing
                              Right _ -> do
                                latestStatus <- maybe DFRFSTicketBooking.CONFIRMING (.status) <$> QFRFSTicketBooking.findById booking.id
                                unless (latestStatus == DFRFSTicketBooking.FAILED) $
                                  void $ withTryCatch "frfsStatus:confirmPassCoveredLegs" (FRFSPassConfirm.confirmPassCoveredLegsOfJourney quoteUpdatedBooking)
                                case integratedBppConfig.providerConfig of
                                  DIBC.ONDC _ -> return $ makeUpdatedBooking booking DFRFSTicketBooking.CONFIRMING (Just updatedTTL) (Just txnId.getId)
                                  _ -> return $ makeUpdatedBooking booking latestStatus (Just updatedTTL) (Just txnId.getId)
                          buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories (buildPaymentObject updatedBooking paymentBooking paymentBookingStatus)
                        else buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
                    else do
                      if paymentBookingStatus == FRFSTicketService.REFUNDED
                        then do
                          logInfo $ "payment failed in payment pending: " <> show booking <> ", status: " <> show paymentBookingStatus
                          Utils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "payment_refunded_in_payment_pending" booking
                          let updatedBooking = makeUpdatedBooking booking DFRFSTicketBooking.FAILED Nothing Nothing
                          Utils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUNDED "refunded_in_payment_pending" (Just booking) paymentBooking
                          void $ markJourneyPaymentSuccess updatedBooking paymentOrder paymentBooking
                          let paymentStatusAPI = Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUNDED
                          let mbPaymentObj = paymentStatusAPI <&> \status -> FRFSTicketService.FRFSBookingPaymentAPI {status, paymentOrder = Nothing, transactionId = Nothing}
                          buildFRFSTicketBookingStatusAPIRes updatedBooking quoteCategories mbPaymentObj
                        else do
                          logInfo $ "payment success in payment pending: " <> show booking
                          paymentOrder_ <- buildCreateOrderResp paymentOrder commonPersonId merchantOperatingCity.id booking
                          txn <- HQPaymentTransaction.findNewTransactionByOrderId paymentOrder.id
                          let paymentStatus_ = if isNothing txn then FRFSTicketService.NEW else paymentBookingStatus
                              paymentObj =
                                Just
                                  FRFSTicketService.FRFSBookingPaymentAPI
                                    { status = paymentStatus_,
                                      paymentOrder = paymentOrder_,
                                      transactionId = Nothing
                                    }
                          buildFRFSTicketBookingStatusAPIRes booking quoteCategories paymentObj
        when (isMultiModalBooking && paymentBookingStatus == FRFSTicketService.SUCCESS) $ do
          riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCity.id.getId)
          allFrfsBecknConfigs <- getConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, domain = Just "FRFS", vehicleCategory = Nothing, becknProtocol = Nothing}) (Just (SQBC.findByMerchantIdDomainandMerchantOperatingCityId (Just merchant.id) "FRFS" (Just merchantOperatingCity.id)))
          let initTTLs = map (.initTTLSec) allFrfsBecknConfigs
          let maxInitTTL = intToNominalDiffTime $ case catMaybes initTTLs of
                [] -> 0 -- 30 minutes in seconds if all are Nothing
                ttlList -> maximum ttlList
          let bufferTime = case riderConfig.refundBufferTTLSec of
                Just secs -> secs.getSeconds
                Nothing -> 2 * 60
          let scheduleAfter = maxInitTTL + (intToNominalDiffTime bufferTime) -- schedule job (maxInitTTL + bufferTime) after calling confirm
              jobData = JobScheduler.CheckMultimodalConfirmFailJobData {JobScheduler.bookingId = bookingId}
          createJobIn @_ @'CheckMultimodalConfirmFail (Just merchantId_) (Just merchantOperatingCity.id) scheduleAfter (jobData :: CheckMultimodalConfirmFailJobData)
        return bookingApiResp
    DFRFSTicketBooking.CANCELLED -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, _, paymentStatusResp) -> do
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes paymentBooking paymentBookingStatus booking quoteCategories
          `orElseM` buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
    -- No netting here: the refund is already booked as negative recon rows at on_cancel, and this branch runs on every status poll.
    DFRFSTicketBooking.COUNTER_CANCELLED -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, _, paymentStatusResp) -> do
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes paymentBooking paymentBookingStatus booking quoteCategories
          `orElseM` buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
    DFRFSTicketBooking.CANCEL_INITIATED -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, _, paymentStatusResp) -> do
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes paymentBooking paymentBookingStatus booking quoteCategories
          `orElseM` buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
    DFRFSTicketBooking.TECHNICAL_CANCEL_REJECTED -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, _, paymentStatusResp) -> do
        let paymentBookingStatus = maybe FRFSTicketService.NEW makeTicketBookingPaymentAPIStatus (paymentStatusResp <&> (.status))
        buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes paymentBooking paymentBookingStatus booking quoteCategories
          `orElseM` buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
    DFRFSTicketBooking.RESCHEDULED -> do
      withPaymentStatusResponseHandler $ \(paymentBooking, _, paymentStatusResp) -> do
        let paymentBookingStatus = maybe FRFSTicketService.NEW (makeTicketBookingPaymentAPIStatus . (.status)) paymentStatusResp
        buildFRFSTicketBookingStatusAPIRes booking quoteCategories (buildPaymentObject booking paymentBooking paymentBookingStatus)
  where
    orElseM action fallback = action >>= maybe fallback pure

    markJourneyPaymentSuccess booking paymentOrder paymentBooking = do
      mbJourneyLeg <- QJourneyLeg.findByLegSearchId (Just booking.searchId.getId)
      whenJust mbJourneyLeg $ \journeyLeg -> do
        let journeyId = journeyLeg.journeyId
        whenJust paymentBooking.frfsQuoteId $ \paymentBookingQuoteId -> do
          when (booking.quoteId /= paymentBookingQuoteId) $ do
            switchFRFSQuoteTier journeyLeg paymentBookingQuoteId
        markJourneyPaidForBooking booking paymentOrder journeyId
      pure mbJourneyLeg

    buildPaymentObject booking paymentBooking paymentBookingStatus =
      let paymentStatusAPI =
            case paymentBooking.status of
              DFRFSTicketBookingPayment.REFUND_PENDING -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUND_PENDING
              DFRFSTicketBookingPayment.REFUND_INITIATED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUND_INITIATED
              DFRFSTicketBookingPayment.REFUND_FAILED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUND_FAILED
              DFRFSTicketBookingPayment.REFUNDED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUNDED
              _ ->
                case booking.status of
                  DFRFSTicketBooking.FAILED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.FAILED
                  DFRFSTicketBooking.COUNTER_CANCELLED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUNDED
                  _ ->
                    case paymentBookingStatus of
                      FRFSTicketService.REFUNDED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUNDED
                      FRFSTicketService.FAILURE -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.FAILED
                      FRFSTicketService.SUCCESS -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.SUCCESS
                      FRFSTicketService.PENDING -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.PENDING
                      FRFSTicketService.REFUND_PENDING -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUND_PENDING
                      FRFSTicketService.REFUND_INITIATED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUND_INITIATED
                      FRFSTicketService.REFUND_FAILED -> Just $ Utils.mkTBPStatusAPI DFRFSTicketBookingPayment.REFUND_FAILED
                      FRFSTicketService.NEW -> Nothing
       in paymentStatusAPI <&> \status -> FRFSTicketService.FRFSBookingPaymentAPI {status, paymentOrder = Nothing, transactionId = Nothing}

    buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes ::
      ( EncFlow m r,
        EsqDBFlow m r,
        CacheFlow m r,
        MonadFlow m,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        SchedulerFlow r,
        Metrics.HasBAPMetrics m r,
        HasShortDurationRetryCfg r c
      ) =>
      DFRFSTicketBookingPayment.FRFSTicketBookingPayment ->
      FRFSTicketService.FRFSBookingPaymentStatusAPI ->
      DFRFSTicketBooking.FRFSTicketBooking ->
      [FRFSQuoteCategory.FRFSQuoteCategory] ->
      m (Maybe FRFSTicketService.FRFSTicketBookingStatusAPIRes)
    buildRefundMoreThanOneChargedPaymentBookingStatusAPIRes paymentBooking paymentBookingStatus booking quoteCategories = do
      let ticketBookingPaymentIdMatched = booking.frfsTicketBookingPaymentIdForTicketGeneration == Just paymentBooking.id.getId
          fulfilledByPass = FRFSPassOverride.fullyCoveredByPass booking && booking.status `elem` [DFRFSTicketBooking.CONFIRMING, DFRFSTicketBooking.CONFIRMED]
          alreadyFulfilled = isJust booking.frfsTicketBookingPaymentIdForTicketGeneration || fulfilledByPass
      if paymentBookingStatus == FRFSTicketService.SUCCESS && not ticketBookingPaymentIdMatched && alreadyFulfilled
        then do
          Utils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUND_PENDING "duplicate_charged_payment" (Just booking) paymentBooking
          response <-
            buildFRFSTicketBookingStatusAPIRes
              booking
              quoteCategories
              ( Just $
                  FRFSTicketService.FRFSBookingPaymentAPI
                    { status = FRFSTicketService.REFUND_PENDING,
                      paymentOrder = Nothing,
                      transactionId = Nothing
                    }
              )
          return $ Just response
        else return Nothing

    buildCreateOrderResp paymentOrder commonPersonId merchantOperatingCityId booking
      -- An external order has no session of ours behind it, so there is no payload to return and
      -- nothing to ask the gateway for. This runs on the webhook fulfillment path, where the offer
      -- and session calls below would be made against an order another system owns.
      | paymentOrder.isExternalOrder == Just True = return Nothing
      | otherwise = do
        personEmail <- mapM decrypt person.email
        personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
        isSplitEnabled_ <- Payment.getIsSplitEnabled merchantId_ merchantOperatingCityId Nothing (getPaymentType isMultiModalBooking booking.vehicleType)
        isPercentageSplitEnabled <- Payment.getIsPercentageSplit merchantId_ merchantOperatingCityId Nothing (getPaymentType isMultiModalBooking booking.vehicleType)
        let isSingleMode = fromMaybe False booking.isSingleMode
        splitSettlementDetails <- Payment.mkSplitSettlementDetails isSplitEnabled_ paymentOrder.amount [] isPercentageSplitEnabled isSingleMode
        staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
        nwAddress <- asks (.nwAddress)
        udf1 <- SLUtils.getPersonUdf1 person
        udf2 <- FRFSUtils.getOfferSegmentUdf2 isSingleMode (Just booking.quoteId)
        let udf3 = FRFSUtils.mkTicketingTypeUdf3 isSingleMode (Just booking.vehicleType)
        offerBasket <- Payment.mkOfferBasket merchantId_ merchantOperatingCityId Nothing (getPaymentType isMultiModalBooking booking.vehicleType) paymentOrder.amount 1
        let createOrderReq =
              Payment.CreateOrderReq
                { orderId = paymentOrder.id.getId,
                  orderShortId = paymentOrder.shortId.getShortId,
                  amount = paymentOrder.amount,
                  customerId = staticCustomerId,
                  customerEmail = fromMaybe "growth@nammayatri.in" personEmail,
                  customerPhone = personPhone,
                  customerFirstName = person.firstName,
                  customerLastName = person.lastName,
                  createMandate = Nothing,
                  mandateMaxAmount = Nothing,
                  mandateFrequency = Nothing,
                  mandateEndDate = Nothing,
                  mandateStartDate = Nothing,
                  optionsGetUpiDeepLinks = Nothing,
                  metadataExpiryInMins = Nothing,
                  metadataGatewayReferenceId = Nothing, --- assigned in shared kernel
                  webhookUrl = Just nwAddress,
                  splitSettlementDetails = splitSettlementDetails,
                  basket = offerBasket,
                  paymentRules = Nothing,
                  autoRefundPostSuccess = Nothing,
                  paymentFilter = Nothing,
                  udf1 = udf1,
                  udf2 = udf2,
                  udf3 = udf3
                }
        mbPaymentOrderValidTill <- Payment.getPaymentOrderValidity merchantId_ merchantOperatingCityId Nothing (getPaymentType isMultiModalBooking booking.vehicleType)
        isMetroTestTransaction <- asks (.isMetroTestTransaction)
        mbGatewayReferenceId <- Utils.findGatewayReferenceIdForPaymentOrder paymentOrder.id
        let createWalletCall = TWallet.createWallet person.merchantId person.merchantOperatingCityId
            isMockPayment = fromMaybe False booking.isMockPayment
        DPayment.createOrderService commonMerchantId (Just $ cast merchantOperatingCityId) commonPersonId mbPaymentOrderValidTill Nothing (getPaymentType isMultiModalBooking booking.vehicleType) isMetroTestTransaction createOrderReq (createOrderCall mbGatewayReferenceId merchantOperatingCityId booking (Just person.id.getId) person.clientSdkVersion isMockPayment) (Just createWalletCall) isMockPayment (Just booking.id.getId) False

    createOrderCall mbGatewayReferenceId merchantOperatingCityId booking mRoutingId sdkVersion isMockPayment = Payment.createOrderWithGatewayReferenceId mbGatewayReferenceId merchantId_ merchantOperatingCityId Nothing (getPaymentType isMultiModalBooking booking.vehicleType) mRoutingId sdkVersion (Just isMockPayment)

    commonMerchantId = Kernel.Types.Id.cast @Merchant.Merchant @DPayment.Merchant merchantId_

    makeUpdatedBooking DFRFSTicketBooking.FRFSTicketBooking {..} updatedStatus mTTL transactionId =
      let validTill' = mTTL & fromMaybe validTill
          newPaymentTxnId = transactionId <|> paymentTxnId
       in DFRFSTicketBooking.FRFSTicketBooking {status = updatedStatus, validTill = validTill', paymentTxnId = newPaymentTxnId, ..}
    getSuccessTransactionId transactions = do
      let successTransactions = filter (\transaction -> transaction.status == Payment.CHARGED) transactions
      case successTransactions of
        [] -> throwError $ InvalidRequest "No successful transaction found"
        (transaction : _) -> return transaction.id

getMerchantOperatingCityFromBooking :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DFRFSTicketBooking.FRFSTicketBooking -> m DMOC.MerchantOperatingCity
getMerchantOperatingCityFromBooking tBooking = do
  let moCityId = tBooking.merchantOperatingCityId
  CQMOC.findById moCityId >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOperatingCityId- " <> show moCityId)

-- | The shuttle boarding OTP, shown only to the booking's owner on their own status call. Read from master, not the
-- replica the status path starts from: the issue job writes the OTP, and a lagging replica would hide it.
withOwnerBoardingOtp :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Domain.Types.Person.Person -> DFRFSTicketBooking.FRFSTicketBooking -> FRFSTicketService.FRFSTicketBookingStatusAPIRes -> m FRFSTicketService.FRFSTicketBookingStatusAPIRes
withOwnerBoardingOtp callerId booking FRFSTicketService.FRFSTicketBookingStatusAPIRes {..}
  | booking.riderId /= callerId = pure FRFSTicketService.FRFSTicketBookingStatusAPIRes {boardingOtp = Nothing, ..}
  | otherwise = do
    mbCurrent <- QFRFSTicketBooking.findById booking.id
    -- Fall back to the Redis copy when a whole-record booking write reset the row's OTP to an older read.
    otp <- case DBoardingOtp.getBoardingOtp <$> (mbCurrent >>= (.boardingOtp)) of
      Just rowOtp -> pure (Just rowOtp)
      Nothing -> SharedCabPass.storedBoardingOtp booking.id
    pure FRFSTicketService.FRFSTicketBookingStatusAPIRes {boardingOtp = otp, ..}

buildFRFSTicketBookingStatusAPIRes ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c
  ) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  [FRFSQuoteCategory.FRFSQuoteCategory] ->
  Maybe FRFSTicketService.FRFSBookingPaymentAPI ->
  m FRFSTicketService.FRFSTicketBookingStatusAPIRes
buildFRFSTicketBookingStatusAPIRes booking quoteCategories payment = do
  mbAppliedPassPayment <- FRFSPassOverride.paymentForOverrideAppliedEntity booking.overrideAppliedEntityId
  integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity booking
  merchantOperatingCity <- getMerchantOperatingCityFromBooking booking
  tickets' <- B.runInReplica $ QFRFSTicket.findAllByTicketBookingId booking.id
  (mbTxnId, paymentCategories) <- maybe (pure (Nothing, [])) (const $ FRFSUtils.getBookingTxnIdAndPaymentCategories booking) payment
  let qrEncoding = FRFSUtils.getQREncoding integratedBppConfig
      tickets =
        map
          ( \DFRFSTicket.FRFSTicket {..} ->
              FRFSTicketService.FRFSTicketAPI {qrEncoding, ..}
          )
          tickets'
      fareParameters = FRFSUtils.mkFareParameters (mkCategoryPriceItemFromQuoteCategories quoteCategories)
  (routeStations :: Maybe [FRFSRouteStationsAPI], stations :: Maybe [FRFSStationAPI]) <- do
    if integratedBppConfig.platformType == DIBC.MULTIMODAL
      then return (Nothing, Nothing)
      else do
        let stationsJson :: Maybe [FRFSStationAPI] = decodeFromText booking.stationsJson
        case stationsJson of
          Just stations -> do
            proccessedStations <- mapM (Utils.mkPOrgStationAPI booking.partnerOrgId integratedBppConfig) stations
            let routeStations :: Maybe [FRFSRouteStationsAPI] = decodeFromText =<< booking.routeStationsJson
            return (routeStations, Just proccessedStations)
          Nothing -> do
            let routeStations :: Maybe [FRFSRouteStationsAPI] = decodeFromText =<< booking.routeStationsJson
            return (routeStations, Nothing)
  return $
    FRFSTicketService.FRFSTicketBookingStatusAPIRes
      { bookingId = booking.id,
        overrideType = booking.overrideType,
        overriddenTotalPrice = mkPriceAPIEntity . Common.mkPrice (Just booking.totalPrice.currency) <$> booking.overriddenAmount,
        appliedPurchasedPassPaymentId = Id <$> booking.overrideAppliedEntityId,
        appliedPassId = mbAppliedPassPayment >>= (.passId),
        appliedPassName = mbAppliedPassPayment >>= (.passName),
        startTime = booking.startTime,
        boardingOtp = Nothing,
        city = merchantOperatingCity.city,
        updatedAt = booking.updatedAt,
        createdAt = booking.createdAt,
        _type = booking._type,
        quoteCategories = map mkFRFSQuoteCategoryAPIEntity quoteCategories,
        price = Just $ booking.totalPrice.amount,
        priceWithCurrency = Just $ mkPriceAPIEntity booking.totalPrice,
        quantity = find (\category -> category.categoryType == ADULT) fareParameters.priceItems <&> (.quantity),
        validTill = booking.validTill,
        vehicleType = booking.vehicleType,
        status = booking.status,
        discountedTickets = booking.discountedTickets,
        eventDiscountAmount = booking.eventDiscountAmount,
        payment = payment <&> (\p -> p {FRFSBookingPaymentAPI.transactionId = booking.paymentTxnId}),
        isFareChanged = booking.isFareChanged,
        googleWalletJWTUrl = booking.googleWalletJWTUrl,
        integratedBppConfigId = booking.integratedBppConfigId,
        bppOrderId = booking.bppOrderId,
        txnId = mbTxnId,
        selectedQuoteCategories = map (mkFRFSQuoteCategoryAPIEntity . paymentCategoryToQuoteCategory) $ filter (\category -> category.selectedQuantity > 0) paymentCategories,
        stations = fromMaybe [] stations,
        isSpotBooking = booking.isSpotBooking,
        ..
      }

makeTicketBookingPaymentAPIStatus :: Payment.TransactionStatus -> FRFSTicketService.FRFSBookingPaymentStatusAPI
makeTicketBookingPaymentAPIStatus Payment.NEW = FRFSTicketService.NEW
makeTicketBookingPaymentAPIStatus PENDING_VBV = FRFSTicketService.PENDING
makeTicketBookingPaymentAPIStatus CHARGED = FRFSTicketService.SUCCESS
makeTicketBookingPaymentAPIStatus AUTHENTICATION_FAILED = FRFSTicketService.PENDING -- FRFSTicketService.FAILURE
makeTicketBookingPaymentAPIStatus AUTHORIZATION_FAILED = FRFSTicketService.PENDING -- FRFSTicketService.FAILURE
makeTicketBookingPaymentAPIStatus JUSPAY_DECLINED = FRFSTicketService.PENDING -- FRFSTicketService.FAILURE
makeTicketBookingPaymentAPIStatus AUTHORIZING = FRFSTicketService.PENDING
makeTicketBookingPaymentAPIStatus COD_INITIATED = FRFSTicketService.REFUNDED
makeTicketBookingPaymentAPIStatus STARTED = FRFSTicketService.PENDING
makeTicketBookingPaymentAPIStatus AUTO_REFUNDED = FRFSTicketService.REFUNDED
makeTicketBookingPaymentAPIStatus CLIENT_AUTH_TOKEN_EXPIRED = FRFSTicketService.FAILURE
makeTicketBookingPaymentAPIStatus Payment.CANCELLED = FRFSTicketService.FAILURE
makeTicketBookingPaymentAPIStatus PARTIAL_CHARGED = FRFSTicketService.PENDING

addPaymentoffersTags ::
  ( MonadFlow m,
    CoreMetrics m,
    EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    ServiceFlow m r,
    EsqDBReplicaFlow m r
  ) =>
  Price ->
  DP.Person ->
  m ()
addPaymentoffersTags totalPrice person = do
  logInfo $ "Add payment offer tag, personId: " <> person.id.getId <> ", totalPrice: " <> show totalPrice
  withTryCatch "addPaymentoffersTags:offerListCache" (SOffer.offerListCache person.merchantId person.id person.merchantOperatingCityId DPaymentOrder.Normal totalPrice Nothing)
    >>= \case
      Left err -> do
        logError $ "Error fetching offers for payment tags: " <> show err
        pure ()
      Right offerListResp -> do
        let offerTags = createPaymentOfferTags offerListResp.offerResp
        unless (null offerTags) $ do
          let currentTags = fromMaybe [] person.customerNammaTags
              -- Extract offer codes from new tags (format: "offerCode#STATUS") before wrapping
              newOfferCodes = mapMaybe extractOfferCode offerTags
              -- Remove existing tags that match any of the new offer codes
              filteredCurrentTags = filter (not . hasMatchingOfferCode newOfferCodes) currentTags
              -- Create new tags and add them after removing old ones
              newTags = map LYT.TagNameValueExpiry offerTags
              updatedTags = filteredCurrentTags <> newTags
          CQPerson.updateCustomerTags (Just updatedTags) person.id
          logInfo $ "Added payment offer tags for person: " <> person.id.getId <> ", tags: " <> show offerTags
  where
    createPaymentOfferTags :: [Payment.OfferResp] -> [Text]
    createPaymentOfferTags offers = do
      let tags = mapMaybe createTagFromOffer offers
      tags
      where
        createTagFromOffer :: Payment.OfferResp -> Maybe Text
        createTagFromOffer offer = do
          let offerCode = offer.offerCode
              statusStr = case offer.status of
                Payment.ELIGIBLE -> "ELIGIBLE"
                Payment.INELIGIBLE -> "INELIGIBLE"
          pure $ offerCode <> "#" <> statusStr

    -- Extract offer code from tag string (format: "offerCode#STATUS")
    extractOfferCode :: Text -> Maybe Text
    extractOfferCode tagStr = case Text.splitOn "#" tagStr of
      (offerCode : _) -> Just offerCode
      _ -> Nothing

    -- Check if a tag has a matching offer code
    hasMatchingOfferCode :: [Text] -> LYT.TagNameValueExpiry -> Bool
    hasMatchingOfferCode offerCodes (LYT.TagNameValueExpiry tagStr) =
      case extractOfferCode tagStr of
        Just offerCode -> offerCode `elem` offerCodes
        Nothing -> False

mkFRFSQuoteCategoryAPIEntity :: FRFSQuoteCategory.FRFSQuoteCategory -> FRFSTicketService.FRFSQuoteCategoryAPIEntity
mkFRFSQuoteCategoryAPIEntity FRFSQuoteCategory.FRFSQuoteCategory {..} =
  FRFSTicketService.FRFSQuoteCategoryAPIEntity {categoryMetadata = mkCategoryMetadataAPIEntity <$> categoryMeta, price = mkPriceAPIEntity price, offeredPrice = mkPriceAPIEntity offeredPrice, finalPrice = mkPriceAPIEntity <$> finalPrice, ..}
  where
    mkCategoryMetadataAPIEntity FRFSQuoteCategory.QuoteCategoryMetadata {..} = FRFSTicketService.FRFSTicketCategoryMetadataAPIEntity {..}

-- | Convert FRFSTicketBookingPaymentCategory to FRFSQuoteCategory format
-- This is used for backward compatibility with the confirm flow
paymentCategoryToQuoteCategory :: DTBPC.FRFSTicketBookingPaymentCategory -> FRFSQuoteCategory.FRFSQuoteCategory
paymentCategoryToQuoteCategory DTBPC.FRFSTicketBookingPaymentCategory {..} =
  FRFSQuoteCategory.FRFSQuoteCategory
    { id = Id $ getId id, -- Convert Id type
      quoteId = quoteId,
      bppItemId = bppItemId,
      category = category,
      categoryMeta = categoryMeta,
      price = price,
      offeredPrice = offeredPrice,
      finalPrice = finalPrice,
      selectedQuantity = selectedQuantity,
      merchantId = merchantId,
      merchantOperatingCityId = merchantOperatingCityId,
      createdAt = createdAt,
      updatedAt = updatedAt,
      seatIds = seatIds,
      seatLabels = seatLabels,
      holdId = holdId
    }

markJourneyPaidForBooking ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, HasField "isMetroTestTransaction" r Bool) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  DPaymentOrder.PaymentOrder ->
  Id DJ.Journey ->
  m ()
markJourneyPaidForBooking booking paymentOrder journeyId = do
  isTestTransaction <- asks (.isMetroTestTransaction)
  let updatedOrderShortId = DPayment.updateShortId paymentOrder.paymentServiceType isTestTransaction paymentOrder.shortId.getShortId
  void $ QJourney.updatePaymentOrderShortId (Just $ ShortId updatedOrderShortId) (Just True) journeyId
  now <- getCurrentTime
  newStatus <-
    if
        | booking.status == DFRFSTicketBooking.FAILED -> pure DJ.FAILED
        | booking.isSpotBooking == Just True || not (maybe False (> now) booking.startTime) -> pure DJ.INPROGRESS
        | otherwise -> do
          mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
          pure $ if (mbRiderConfig >>= (.frfsKeepJourneyConfirmedUntilDeparture)) == Just True then DJ.CONFIRMED else DJ.INPROGRESS
  mbJourney <- QJourney.findByPrimaryKey journeyId
  whenJust mbJourney $ \journey ->
    when (newStatus > journey.status) $ void $ QJourney.updateStatus newStatus journeyId
