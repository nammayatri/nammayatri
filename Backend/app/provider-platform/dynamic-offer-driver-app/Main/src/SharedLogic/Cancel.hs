{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Cancel where

import BecknV2.OnDemand.Settlement (EstimateOfferDiscount (EstimateOfferDiscount))
import qualified Control.Monad.Catch as C
import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import qualified Domain.Types as DTC
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.ConditionalCharges as DCC
import qualified Domain.Types.DriverQuote as Fields
import qualified Domain.Types.Estimate as DEst
import qualified Domain.Types.FareParameters as DFareParams
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.Merchant as DMerc
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Domain.Types.TransporterConfig (TransporterConfig)
import qualified Domain.Types.Vehicle as DVeh
import qualified Environment
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, DeploymentVersion)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import Lib.Scheduler (SchedulerType)
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import qualified SharedLogic.AcUpgrade as SAcUpgrade
import SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers (sendSearchRequestToDrivers')
import qualified SharedLogic.Analytics as Analytics
import SharedLogic.Booking
import qualified SharedLogic.CallBAP as BP
import SharedLogic.CallBAPInternal
import qualified SharedLogic.CancellationFault as CancellationFault
import SharedLogic.DriverPool
import qualified SharedLogic.DriverPool as DP
import qualified SharedLogic.DriverPool.Types as SDT
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.FarePolicy
import qualified SharedLogic.FleetEngine as FleetEngine
import SharedLogic.GoogleTranslate (TranslateFlow)
import SharedLogic.MerchantPaymentMethod
import SharedLogic.Ride (multipleRouteKey, searchRequestKey)
import SharedLogic.SearchTry
import qualified SharedLogic.SearchTryLocker as CS
import qualified SharedLogic.Type as SLT
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as QMPM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.DriverQuote as QDQ
import qualified Storage.Queries.Estimate as QEst
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchTry as QST
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import TransactionLogs.Types

reAllocateBookingIfPossible ::
  ( EncFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    Metrics.HasBPPMetrics m r,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime,
    HasField "version" r DeploymentVersion,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    Metrics.HasSendSearchRequestToDriverMetrics m r,
    Metrics.HasDriverSearchRequestResponseMetrics m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "singleBatchProcessingTempDelay" r NominalDiffTime,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    TranslateFlow m r,
    LT.HasLocationService m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasField "blackListedJobs" r [Text],
    HasField "enableLtsPoolDataForPooling" r Bool,
    Redis.HedisLTSFlowEnv r,
    ClickhouseFlow m r,
    Finance.HasActorInfo m r,
    Redis.HedisFlow m r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m,
    HasField "driverQuoteExpirationSeconds" r NominalDiffTime,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    EventStreamFlow m r,
    HasPrettyLogger m r,
    ServiceFlow m r,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds,
    C.MonadCatch m,
    Analytics.PublishesFleetAnalytics m
  ) =>
  Bool ->
  Bool ->
  DMerc.Merchant ->
  SRB.Booking ->
  DRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  SBCR.BookingCancellationReason ->
  -- | the cancellation's fault verdict (Nothing when no fault rule ran)
  Maybe CancellationFault.FaultVerdict ->
  Bool ->
  m Bool
reAllocateBookingIfPossible isValueAddNP userReallocationEnabled merchant booking ride driver vehicle bookingCReason mbFaultVerdict isForceReallocation
  -- A cancel the verdict puts on the customer (a no-show the driver reports, say) ends the booking: the customer is
  -- charged for it on on_cancel and is not sent another driver. Only the rider's own cancel can still ask for one
  -- (a rider asking for a different driver is judged at fault too).
  | bookingCReason.source /= SBCR.ByUser && CancellationFault.isCustomerAtFault mbFaultVerdict = do
    logInfo $ "Not reallocating booking " <> booking.id.getId <> ": the customer is at fault for its " <> show bookingCReason.source <> " cancellation"
    cancelRideTransactionForNonReallocation Nothing Nothing
  | otherwise =
    -- INSTANT_AUTO reallocates through this same shared path as every other OneWayOnDemandDynamicOffer tier, no carve-out.
    case booking.tripCategory of
      DTC.OneWay DTC.OneWayOnDemandDynamicOffer -> reallocateDynamicOffer
      DTC.Ambulance DTC.OneWayOnDemandDynamicOffer -> reallocateDynamicOffer
      DTC.Rental DTC.OnDemandStaticOffer -> reallocateStaticOffer
      DTC.IntercityRental DTC.OnDemandStaticOffer _ -> reallocateStaticOffer
      DTC.InterCity DTC.OneWayOnDemandStaticOffer _ -> reallocateStaticOffer
      DTC.Delivery DTC.OneWayOnDemandDynamicOffer -> reallocateDynamicOffer
      DTC.OneWay DTC.OneWayOnDemandStaticOffer -> reallocateStaticOffer
      -- a dropped run is not re-offered through the on-demand path; the shared-run fallback job
      -- re-assigns it from the owned fleet or the curated board (module A)
      -- a shared-route run its driver dropped (or whose activation failed) is searched again on its one
      -- booking (the single-booking static reallocation: the rider platform keeps every seat's booking and marks them
      -- awaiting a driver); ops taking the driver off (unassign: ByMerchant with isForceReallocation) is the same as the
      -- driver dropping it; a cancel by ops or by the rider platform ends the run
      DTC.SharedRoute _
        | bookingCReason.source `elem` [SBCR.ByDriver, SBCR.ByApplication, SBCR.ByAllocator] || opsUnassign -> reallocateSharedRun
        | otherwise -> cancelRideTransactionForNonReallocation Nothing Nothing
      _ -> cancelRideTransactionForNonReallocation Nothing Nothing
  where
    opsUnassign = bookingCReason.source == SBCR.ByMerchant && isForceReallocation
    reallocateDynamicOffer = do
      now <- getCurrentTime
      driverQuote <- QDQ.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      searchTry <- QST.findById driverQuote.searchTryId >>= fromMaybeM (SearchTryNotFound driverQuote.searchTryId.getId)
      searchReq <- QSR.findById searchTry.requestId >>= fromMaybeM (SearchRequestNotFound searchTry.requestId.getId)
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
      isRepeatSearch <- checkIfRepeatSearch searchTry ride.driverArrivalTime searchReq.isReallocationEnabled now booking.isScheduled transporterConfig
      let searchRepeatLimit = if booking.isScheduled then transporterConfig.scheduledRideSearchRepeatLimit else transporterConfig.searchRepeatLimit
          underRepeatCap = searchTry.searchRepeatCounter < searchRepeatLimit
          bppReallocationAllowed = transporterConfig.enableBppReallocation == Just True
      -- isForceReallocation lets system-triggered cancels (e.g. pickup stall monitor) bypass the
      -- repeat-search gate. Under BPP reallocation it still respects the N-times cap (the reused
      -- booking would otherwise loop); with the flag off the bypass stays uncapped as before.
      if isRepeatSearch || (isForceReallocation && (not bppReallocationAllowed || underRepeatCap))
        then performDynamicOfferReallocation transporterConfig driverQuote searchReq searchTry
        else cancelRideTransactionForNonReallocation Nothing (Just searchTry.estimateId)

    reallocateSharedRun = do
      now <- getCurrentTime
      quote <- QQuote.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      searchReq <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
      mbSearchTry <- QST.findLastByRequestId quote.searchRequestId
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
      -- like any other booking, it is re-offered up to departure instead of ending, keeping its departure and staying
      -- scheduled (createNewBookingAndQuote)
      case mbSearchTry of
        Just searchTry -> performStaticOfferReallocation' True quote searchReq (Just searchTry) transporterConfig now
        -- no search to repeat (the run was handed to its driver: a vehicle bound to the route, ops' driver): its driver
        -- dropping it is not a cancel. It is offered to the pool as a run still needing a driver, and the rider platform
        -- is told it awaits one. Only the driver's own cancel (or ops' unassign) does this; the application's and the
        -- allocator's cancels end the run as before
        Nothing | bookingCReason.source == SBCR.ByDriver || opsUnassign -> performStaticOfferReallocation' True quote searchReq Nothing transporterConfig now
        _ -> cancelRideTransactionForNonReallocation Nothing Nothing

    reallocateStaticOffer = do
      now <- getCurrentTime
      quote <- QQuote.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      searchReq <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
      searchTry <- QST.findLastByRequestId quote.searchRequestId >>= fromMaybeM (SearchTryNotFound quote.searchRequestId.getId)
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
      -- scheduled as the booking says: the search's flag is the decision at search time, the booking's what the ride is now
      -- (a reallocation may have made it immediate)
      isRepeatSearch <- checkIfRepeatSearch searchTry ride.driverArrivalTime searchReq.isReallocationEnabled now booking.isScheduled transporterConfig
      let searchRepeatLimit = if booking.isScheduled then transporterConfig.scheduledRideSearchRepeatLimit else transporterConfig.searchRepeatLimit
          underRepeatCap = searchTry.searchRepeatCounter < searchRepeatLimit
          bppReallocationAllowed = transporterConfig.enableBppReallocation == Just True
      if isRepeatSearch || (isForceReallocation && (not bppReallocationAllowed || underRepeatCap))
        then performStaticOfferReallocation quote searchReq searchTry transporterConfig now
        else cancelRideTransactionForNonReallocation Nothing Nothing

    performDynamicOfferReallocation transporterConfig driverQuote searchReq searchTry = do
      mbBetterDriverSearchTry <- QST.findActiveBetterDriverSearch searchReq.id booking.id.getId
      case mbBetterDriverSearchTry of
        -- A stand-by search is already live and a replacement is now needed: let it serve
        -- as the reallocation instead of starting a duplicate.
        Just betterDriverSearchTry -> do
          -- The booking is reused as on the path below: the new driver's car may have no AC.
          when (transporterConfig.enableBppReallocation == Just True) $
            void $ SAcUpgrade.dropAcUpgradeForReallocation booking
          QST.promoteBetterDriverSearchToReallocation betterDriverSearchTry.id
          notifyBapOfPromotedReallocation transporterConfig driverQuote
          return True
        Nothing -> performDynamicOfferReallocation' transporterConfig driverQuote searchReq searchTry

    notifyBapOfPromotedReallocation transporterConfig driverQuote =
      when (isValueAddNP && transporterConfig.enableBppReallocation /= Just True) $ do
        updateResult <- withTryCatch "sendEstimateRepetitionUpdateToBAP:promoteBetterDriverSearch" $ BP.sendEstimateRepetitionUpdateToBAP booking ride driverQuote.estimateId bookingCReason.source driver vehicle
        case updateResult of
          Left err -> logError $ "Reallocation update to BAP failed after promoting better-driver search for bookingId " <> booking.id.getId <> ": " <> show err
          Right _ -> fork "FleetEngine: cancel old trip on promoted reallocation" $ FleetEngine.notifyTripCancelled booking.merchantOperatingCityId ride.id

    performDynamicOfferReallocation' transporterConfig driverQuote searchReq searchTry = do
      let searchBlacklistTtl = fromMaybe 3600 transporterConfig.driverSearchBlacklistDurationSeconds
      DP.addDriverToSearchCancelledList searchBlacklistTtl searchReq.id ride.driverId
      let singleBooking = transporterConfig.enableBppReallocation == Just True
      -- Reuse the same booking (one order.id): flip it back from CANCELLED to NEW so the re-broadcast's
      -- accept can auto-assign onto it. Pricing is rewritten at accept (dynamic fare is per-driver).
      when singleBooking $ do
        -- The new driver's car may have no AC.
        void $ SAcUpgrade.dropAcUpgradeForReallocation booking
        QRB.updateStatus booking.id SRB.NEW
      let conditionalCharges = driverQuote.fareParams.conditionalCharges
      tripQuoteDetails <- createTripQuoteDetails searchReq searchTry driverQuote.estimateId conditionalCharges
      merchantPaymentMethod <- maybe (return Nothing) QMPM.findById booking.paymentMethodId
      let paymentMethodInfo = mkPaymentMethodInfo <$> merchantPaymentMethod
      mbRiderDetails <- maybe (pure Nothing) QRD.findById searchReq.riderId
      let driverSearchBatchInput =
            DriverSearchBatchInput
              { sendSearchRequestToDrivers = sendSearchRequestToDrivers',
                merchant,
                searchReq,
                tripQuoteDetails = tripQuoteDetails,
                customerExtraFee = searchTry.customerExtraFee,
                negativeFareAdjustment = searchTry.negativeFareAdjustment,
                paymentChargeDetails = booking.paymentChargeDetails,
                estimateOfferDiscounts = [EstimateOfferDiscount tqd.estimateOrQuoteId discount booking.fixedPriceIncludedCharges (show <$> booking.fixedPriceRedemptionMethod) booking.selectedOfferId | tqd <- tripQuoteDetails, Just discount <- [booking.discountAmount]],
                messageId = booking.id.getId,
                isRepeatSearch = True,
                isAllocatorBatch = False,
                billingCategory = searchTry.billingCategory,
                paymentMethodInfo = paymentMethodInfo,
                riderDetails = mbRiderDetails,
                emailDomain = searchTry.emailDomain,
                businessEmailDomain = searchTry.businessEmailDomain,
                driverPreference = searchTry.driverPreference,
                addOnData = searchTry.addOnData,
                betterDriverSearchForBookingId = Nothing
              }
      handleDriverSearchBatch driverSearchBatchInput booking searchTry.estimateId False singleBooking

    performStaticOfferReallocation quote searchReq searchTry transporterConfig now = do
      mbBetterDriverSearchTry <- QST.findActiveBetterDriverSearch searchReq.id booking.id.getId
      case mbBetterDriverSearchTry of
        -- Same as the dynamic-offer path above; the AC fee and flag go as on the path below.
        Just betterDriverSearchTry -> do
          void $ SAcUpgrade.dropAcUpgradeForReallocation booking
          QST.promoteBetterDriverSearchToReallocation betterDriverSearchTry.id
          return True
        Nothing -> performStaticOfferReallocation' False quote searchReq (Just searchTry) transporterConfig now

    -- forceSingleBooking: the booking is kept whatever the city's reallocation setting (a shared-route run)
    -- mbSearchTry: none for a run handed to its driver without a search; the search is then made from the booking
    performStaticOfferReallocation' forceSingleBooking quote searchReq0 mbSearchTry transporterConfig now = do
      let searchBlacklistTtl = fromMaybe 3600 transporterConfig.driverSearchBlacklistDurationSeconds
      -- the search of a run handed to its driver is dedicated to that driver, who just dropped it: it is open to the pool now
      searchReq <- case mbSearchTry of
        Nothing | isJust searchReq0.driverIdForSearch -> do
          let openSearchReq = searchReq0 {DSR.driverIdForSearch = Nothing}
          QSR.updateByPrimaryKey openSearchReq
          pure openSearchReq
        _ -> pure searchReq0
      DP.addDriverToSearchCancelledList searchBlacklistTtl searchReq.id ride.driverId
      -- The booking is offered again at its own fare, so the AC fee and flag go first: the new driver's car may have no AC.
      offeredBooking <- SAcUpgrade.dropAcUpgradeForReallocation booking
      (newBooking, newQuote) <- createNewBookingAndQuote offeredBooking quote transporterConfig now searchReq
      let singleBooking = forceSingleBooking || transporterConfig.enableBppReallocation == Just True
          targetBooking = if singleBooking then offeredBooking{SRB.quoteId = newQuote.id.getId, SRB.status = SRB.NEW, SRB.isScheduled = newBooking.isScheduled, SRB.startTime = newBooking.startTime, SRB.updatedAt = now} else newBooking
      let mbDriverExtraFeeBounds = ((,) <$> searchReq.estimatedDistance <*> ((.driverExtraFeeBounds) =<< (quote.farePolicy))) <&> uncurry DFP.findDriverExtraFeeBoundsByDistance
          driverPickUpCharge = USRD.extractDriverPickupCharges . (.farePolicyDetails) =<< (quote.farePolicy)
          driverParkingCharge = (.parkingCharge) =<< (quote.farePolicy)
      tripQuoteDetail <- buildTripQuoteDetail searchReq booking.tripCategory booking.vehicleServiceTier quote.vehicleServiceTierName offeredBooking.estimatedFare (Just booking.isDashboardRequest) (mbDriverExtraFeeBounds <&> (.minFee)) (mbDriverExtraFeeBounds <&> (.maxFee)) (mbDriverExtraFeeBounds <&> (.stepFee)) (mbDriverExtraFeeBounds <&> (.defaultStepFee)) driverPickUpCharge driverParkingCharge newQuote.id.getId [] False booking.fareParams.congestionCharge booking.fareParams.petCharges booking.fareParams.priorityCharges booking.commission booking.fareParams.tollCharges booking.fareParams.govtCharges booking.fareParams.driverCancellationNotAllowed booking.fareParams.bufferedFare Nothing Nothing
      void $ clearCachedFarePolicyByEstOrQuoteId booking.quoteId
      QQuote.create newQuote
      if singleBooking
        then QRB.updateReallocationReset newQuote.id.getId targetBooking.startTime targetBooking.isScheduled booking.id
        else QRB.createBooking newBooking
      when targetBooking.isScheduled $ do
        -- Drop the old member first; reallocation can move startTime to a different Redis date bucket.
        when booking.isScheduled $ removeBookingFromRedis booking
        void $ addScheduledBookingInRedis targetBooking
      merchantPaymentMethod <- maybe (return Nothing) QMPM.findById booking.paymentMethodId
      let paymentMethodInfo = mkPaymentMethodInfo <$> merchantPaymentMethod
      mbRiderDetails <- maybe (pure Nothing) QRD.findById searchReq.riderId
      let driverSearchBatchInput =
            DriverSearchBatchInput
              { sendSearchRequestToDrivers = sendSearchRequestToDrivers',
                merchant,
                searchReq,
                tripQuoteDetails = [tripQuoteDetail],
                customerExtraFee = mbSearchTry >>= (.customerExtraFee),
                negativeFareAdjustment = mbSearchTry >>= (.negativeFareAdjustment),
                paymentChargeDetails = booking.paymentChargeDetails,
                estimateOfferDiscounts = [EstimateOfferDiscount tripQuoteDetail.estimateOrQuoteId discount booking.fixedPriceIncludedCharges (show <$> booking.fixedPriceRedemptionMethod) booking.selectedOfferId | Just discount <- [booking.discountAmount]],
                messageId = booking.id.getId,
                isRepeatSearch = True,
                isAllocatorBatch = False,
                billingCategory = maybe booking.billingCategory (.billingCategory) mbSearchTry,
                paymentMethodInfo = paymentMethodInfo,
                riderDetails = mbRiderDetails,
                emailDomain = maybe booking.emailDomain (.emailDomain) mbSearchTry,
                businessEmailDomain = maybe booking.businessEmailDomain (.businessEmailDomain) mbSearchTry,
                driverPreference = mbSearchTry >>= (.driverPreference),
                addOnData = maybe booking.addOnData (.addOnData) mbSearchTry,
                betterDriverSearchForBookingId = Nothing
              }
      handleDriverSearchBatch driverSearchBatchInput targetBooking (maybe quote.id.getId (.estimateId) mbSearchTry) True singleBooking

    handleDriverSearchBatch driverSearchBatchInput newBooking estimateId isStatic singleBooking = do
      -- Reused booking keeps booking.id, so the triggering cancel's marker would block the next driver's accept.
      -- A rider cancel is consumed (kept present to reject a repeat reassign); only rider cancels ever set one.
      when singleBooking $
        if bookingCReason.source == SBCR.ByUser
          then CS.markBookingReallocationStarted booking.id
          else CS.markBookingCancellationCompleted booking.id
      -- Static reallocation has already persisted its replacement booking, so a cleanup here must cancel it.
      let mbBookingToCancel = if isStatic then Just newBooking else Nothing
      if not isValueAddNP && not singleBooking
        then cancelRideTransactionForNonReallocation mbBookingToCancel (Just estimateId)
        else do
          -- value-add NP sends the repetition update up-front; single-booking reallocation sends its own update just below, also before the re-broadcast
          unless singleBooking $
            if isStatic then BP.sendQuoteRepetitionUpdateToBAP booking ride newBooking.id bookingCReason.source driver vehicle else BP.sendEstimateRepetitionUpdateToBAP booking ride (Id estimateId) bookingCReason.source driver vehicle
          -- The BAP must see the reallocation before the re-broadcast can produce an accept: its isAssignable
          -- check rejects a RIDE_ASSIGNED while the booking is still TRIP_ASSIGNED, so a late reallocation
          -- update would park the booking in AWAITING_REASSIGNMENT for good.
          reallocationUpdateResult <-
            if singleBooking
              then withTryCatch "sendReallocationUpdateToBAP:handleDriverSearchBatch" (BP.sendReallocationUpdateToBAP booking ride bookingCReason.source driver vehicle)
              else pure (Right ())
          case reallocationUpdateResult of
            Left err -> do
              logError $ "Reallocation update to BAP failed for bookingId " <> booking.id.getId <> ", aborting reallocation: " <> show err
              cancelRideTransactionForNonReallocation (if singleBooking then Just newBooking else mbBookingToCancel) (Just estimateId)
            Right _ -> do
              result <- withTryCatch "initiateDriverSearchBatch:handleDriverSearchBatch" (initiateDriverSearchBatch driverSearchBatchInput)
              case result of
                Right _ -> do
                  -- Reallocation-success branch skips sendBookingCancelledUpdateToBAP, so cancel the old FE trip here.
                  fork "FleetEngine: cancel old trip on reallocation success" $
                    FleetEngine.notifyTripCancelled booking.merchantOperatingCityId ride.id
                  return True
                Left err -> do
                  logError $ "Reallocation sent to BAP but search failed for bookingId " <> booking.id.getId <> ": " <> show err
                  cancelRideTransactionForNonReallocation (if singleBooking then Just newBooking else mbBookingToCancel) (Just estimateId)

    createTripQuoteDetails ::
      ( MonadFlow m,
        CacheFlow m r,
        EsqDBFlow m r,
        EsqDBReplicaFlow m r,
        HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
        HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
        HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
        ClickhouseFlow m r,
        HasField "enableAPILatencyLogging" r Bool,
        HasField "enableAPIPrometheusMetricLogging" r Bool
      ) =>
      DSR.SearchRequest ->
      DST.SearchTry ->
      Id DEst.Estimate ->
      [DCC.ConditionalCharges] ->
      m [SDT.TripQuoteDetail]
    createTripQuoteDetails searchReq searchTry estimateId conditionalCharges = do
      if length searchTry.estimateIds > 1
        then traverse (createQuoteDetails searchReq searchTry conditionalCharges) searchTry.estimateIds
        else do
          quoteDetail <- createQuoteDetails searchReq searchTry conditionalCharges estimateId.getId
          return [quoteDetail]

    createNewBookingAndQuote bookingToCopy quote transporterConfig now searchReq = do
      bookingId <- generateGUID
      quoteId <- generateGUID
      fareParamsId <- generateGUID
      searchRequestExpirationSeconds <- asks (.searchRequestExpirationSeconds)
      -- a shared-route run keeps its departure and stays a scheduled booking (ops assign its driver from Scheduled
      -- Bookings and the shuttle console up to departure); any other booking near its start becomes an immediate one
      let keepsSchedule = DTC.isSharedRouteTrip booking.tripCategory
          newIsScheduled = booking.isScheduled && (keepsSchedule || transporterConfig.scheduleRideBufferTime `addUTCTime` now < searchReq.startTime)
          newFareParams = quote.fareParams{DFareParams.id = fareParamsId, DFareParams.updatedAt = now}
          newQuote = quote{DQuote.id = Id quoteId, DQuote.fareParams = newFareParams, DQuote.validTill = searchRequestExpirationSeconds `addUTCTime` now, DQuote.isScheduled = newIsScheduled}
          newBooking = bookingToCopy{SRB.id = bookingId, SRB.quoteId = quoteId, SRB.status = SRB.NEW, SRB.isScheduled = newIsScheduled, SRB.startTime = if keepsSchedule then bookingToCopy.startTime else max now bookingToCopy.startTime, SRB.createdAt = now, SRB.updatedAt = now}
      return (newBooking, newQuote)

    createQuoteDetails ::
      ( MonadFlow m,
        CacheFlow m r,
        EsqDBFlow m r,
        EsqDBReplicaFlow m r,
        HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
        HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
        HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
        ClickhouseFlow m r,
        HasField "enableAPILatencyLogging" r Bool,
        HasField "enableAPIPrometheusMetricLogging" r Bool
      ) =>
      DSR.SearchRequest ->
      DST.SearchTry ->
      [DCC.ConditionalCharges] ->
      Text ->
      m SDT.TripQuoteDetail
    createQuoteDetails searchReq searchTry conditionalCharges estimateId = do
      estimate <- QEst.findById (Id estimateId) >>= fromMaybeM (EstimateNotFound estimateId)
      let mbDriverExtraFeeBounds = if isJust estimate.driverExtraFeeBounds then estimate.driverExtraFeeBounds else ((,) <$> estimate.estimatedDistance <*> (join $ (.driverExtraFeeBounds) <$> estimate.farePolicy)) <&> \(dist, driverExtraFeeBounds) -> DFP.findDriverExtraFeeBoundsByDistance dist driverExtraFeeBounds
          driverPickUpCharge = join $ USRD.extractDriverPickupCharges <$> ((.farePolicyDetails) <$> estimate.farePolicy)
          driverParkingCharge = join $ (.parkingCharge) <$> estimate.farePolicy
          businessDiscount = if searchTry.billingCategory == SLT.BUSINESS then fromMaybe 0.0 estimate.businessDiscount else 0.0
          personalDiscount = if searchTry.billingCategory == SLT.PERSONAL then fromMaybe 0.0 estimate.personalDiscount else 0.0
      buildTripQuoteDetail searchReq estimate.tripCategory estimate.vehicleServiceTier estimate.vehicleServiceTierName (estimate.minFare + fromMaybe 0 searchTry.customerExtraFee + fromMaybe 0 searchTry.petCharges - businessDiscount - personalDiscount) (Just booking.isDashboardRequest) (mbDriverExtraFeeBounds <&> (.minFee)) (mbDriverExtraFeeBounds <&> (.maxFee)) (mbDriverExtraFeeBounds <&> (.stepFee)) (mbDriverExtraFeeBounds <&> (.defaultStepFee)) driverPickUpCharge driverParkingCharge estimate.id.getId conditionalCharges False ((.congestionCharge) =<< estimate.fareParams) searchTry.petCharges (estimate.fareParams >>= (.priorityCharges)) estimate.commissionCharges booking.fareParams.tollCharges booking.fareParams.govtCharges booking.fareParams.driverCancellationNotAllowed booking.fareParams.bufferedFare estimate.farePolicy estimate.fareParams
    cancelRideTransactionForNonReallocation ::
      ( MonadFlow m,
        Redis.HedisFlow m r,
        EsqDBReplicaFlow m r,
        CacheFlow m r,
        EsqDBFlow m r
      ) =>
      Maybe SRB.Booking ->
      Maybe Text ->
      m Bool
    cancelRideTransactionForNonReallocation mbNewBooking mbEstimateId = do
      -- No replacement is coming, so a live stand-by search must not swap one in anyway.
      QDQ.findById (Id booking.quoteId) >>= \mbDriverQuote ->
        whenJust mbDriverQuote $ \driverQuote -> QST.cancelBetterDriverSearch driverQuote.requestId booking.id.getId
      Redis.del $ multipleRouteKey booking.transactionId
      Redis.del $ searchRequestKey booking.transactionId
      whenJust mbEstimateId $ \estimateId ->
        void $ clearCachedFarePolicyByEstOrQuoteId estimateId
      whenJust mbNewBooking $ \newBooking -> do
        bookingCancellationReason <- buildBookingCancellationReason newBooking
        QBCR.upsert bookingCancellationReason
        QRB.updateStatus newBooking.id SRB.CANCELLED
      void $ clearCachedFarePolicyByEstOrQuoteId booking.quoteId -- shouldn't be required for new booking
      return False
    checkIfRepeatSearch :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DST.SearchTry -> Maybe UTCTime -> Maybe Bool -> UTCTime -> Bool -> TransporterConfig -> m Bool
    checkIfRepeatSearch searchTry driverArrivalTime isReallocationEnabled now isScheduled transporterConfig = do
      let searchRepeatLimit = if isScheduled then transporterConfig.scheduledRideSearchRepeatLimit else transporterConfig.searchRepeatLimit
          isSearchTryValid = searchTry.validTill > now
          arrivedPickupThreshold = highPrecMetersToMeters transporterConfig.arrivedPickupThreshold
          driverHasNotArrived = isNothing driverArrivalTime || maybe True (> arrivedPickupThreshold) bookingCReason.driverDistToPickup
          scheduleReallocationAllowed = transporterConfig.enableScheduleReallocation == Just True
          bppReallocationAllowed = transporterConfig.enableBppReallocation == Just True
      return $
        searchTry.searchRepeatCounter < searchRepeatLimit
          -- userReallocationEnabled is BAP-supplied, so under BPP reallocation isValueAddNP keeps rider-cancel
          -- reallocation to our own BAPs (MSIL is a non-value-add NP). With the flag off, 3P behaviour is unchanged.
          && (bookingCReason.source == SBCR.ByDriver || (bookingCReason.source == SBCR.ByFleetOwner && scheduleReallocationAllowed) || (bookingCReason.source == SBCR.ByUser && userReallocationEnabled && (not bppReallocationAllowed || isValueAddNP)))
          && (isSearchTryValid || isScheduled)
          -- BPP reallocation (static + dynamic) opts in via enableBppReallocation; else fall back to the BAP flag.
          && (bppReallocationAllowed || fromMaybe False isReallocationEnabled)
          && (driverHasNotArrived || (scheduleReallocationAllowed && booking.startTime > now))

    buildBookingCancellationReason newBooking = do
      cancelledAt <- getCurrentTime
      return $
        SBCR.BookingCancellationReason
          { bookingId = newBooking.id,
            rideId = Nothing,
            merchantId = Just newBooking.providerId,
            source = SBCR.ByApplication,
            reasonCode = Nothing,
            driverId = Nothing,
            additionalInfo = Just "Reallocation Failed",
            ondcCancellationReasonId = Nothing,
            driverCancellationLocation = Nothing,
            driverDistToPickup = Nothing,
            distanceUnit = newBooking.distanceUnit,
            merchantOperatingCityId = Just newBooking.merchantOperatingCityId,
            createdAt = Just cancelledAt,
            updatedAt = Just cancelledAt,
            ..
          }

mkCancelSearchInitLockKey :: Text -> Text
mkCancelSearchInitLockKey transactionId = "cancelSearchInit:" <> transactionId
