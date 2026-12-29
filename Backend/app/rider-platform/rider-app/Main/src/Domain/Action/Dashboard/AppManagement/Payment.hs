module Domain.Action.Dashboard.AppManagement.Payment
  ( getPaymentRefundRequestList,
    getPaymentRefundRequestInfo,
    postPaymentRefundRequestRespond,
    postPaymentRefundRequestInitiate,
    postPaymentRefundRequestBookingInitiate,
    getPaymentFareBreakup,
  )
where

import qualified API.Types.Dashboard.AppManagement.Payment as Common
import qualified API.Types.UI.RidePayment
import Control.Applicative ((<|>))
import qualified Dashboard.Common as Common
import Data.List (sort)
import qualified Domain.Action.UI.RidePayment as DRidePayment
import qualified "this" Domain.Types.Booking as DBooking
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Merchant as DM
import qualified "this" Domain.Types.Person as DP
import qualified "this" Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import Domain.Types.TranslationKey (TranslatedText)
import Environment
import Kernel.Beam.Functions (runInReplica)
import qualified Kernel.External.Payment.Interface
import Kernel.External.Types (Language)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified "payment" Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Lib.Payment.Domain.Types.Refunds as Fields
import Lib.Payment.Domain.Types.SupportReferences (SupportReferences)
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.Charge as Charge
import qualified SharedLogic.RiderPayment.Policy as ChargePolicy
import qualified SharedLogic.RiderPayment.Refund as Refund
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify

getPaymentRefundRequestList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Language ->
  Maybe Int ->
  Maybe Int ->
  Maybe DRefundRequest.RefundRequestStatus ->
  Maybe DRefundRequest.RefundRequestCode ->
  Maybe (Id DP.Person) ->
  Maybe (Id DPaymentOrder.PaymentOrder) ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Flow Common.RefundRequestResp
getPaymentRefundRequestList merchantShortId opCity mbDashboardLanguage mbLimit mbOffset status code customerId orderId from to _mbRequestorId = do
  merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
  refundRequests <- runInReplica $ QRefundRequest.findAllRefundRequestItem merchantOpCity.id limit offset status code customerId orderId from to
  let count = length refundRequests
  let summary = Common.Summary {totalCount = count, count}
  items <- forM refundRequests $ \rr -> do
    rrOrderId <- QRefundRequest.orderIdOf rr
    mkRefundRequestItem rrOrderId rr <$> DRidePayment.refundDescriptionText merchantOpCity.id mbDashboardLanguage rr.description
  pure $ Common.RefundRequestResp {refundRequests = items, summary = summary}
  where
    maxLimit = 20
    defaultLimit = 10

-- | A support refund is approved and recorded as paid on its own screens only: acting on it here would skip
--   its approval steps and send money.
findStandardRefund :: Id DRefundRequest.RefundRequest -> Flow DRefundRequest.RefundRequest
findStandardRefund refundRequestId = do
  refundRequest <- QRefundRequest.findById refundRequestId >>= fromMaybeM (RefundRequestDoesNotExist refundRequestId.getId)
  when (refundRequest.requestType == Just DRefundRequest.SUPPORT) $ throwError (RefundRequestDoesNotExist refundRequestId.getId)
  pure refundRequest

mkRefundRequestItem :: Id DPaymentOrder.PaymentOrder -> DRefundRequest.RefundRequest -> TranslatedText -> Common.RefundRequestItem
mkRefundRequestItem orderId DRefundRequest.RefundRequest {orderId = _, ..} translatedDescription =
  Common.RefundRequestItem
    { description = translatedDescription,
      refundsAmount = flip PriceAPIEntity currency <$> refundsAmount,
      requestedAmount = flip PriceAPIEntity currency <$> requestedAmount,
      transactionAmount = PriceAPIEntity transactionAmount currency,
      ..
    }

getPaymentRefundRequestInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Language ->
  Id DRefundRequest.RefundRequest ->
  Maybe Bool ->
  Maybe Text ->
  Flow Common.RefundRequestInfoResp
getPaymentRefundRequestInfo merchantShortId opCity mbDashboardLanguage refundRequestId refreshRefunds _mbRequestorId = do
  refundRequest <- findStandardRefund refundRequestId
  translatedDescription <- DRidePayment.refundDescriptionText refundRequest.merchantOperatingCityId mbDashboardLanguage refundRequest.description
  orderId <- QRefundRequest.orderIdOf refundRequest
  mbRideId <- SPayment.getRideIdForOrder orderId
  let refundRequestInfoHandler =
        DRidePayment.RefundRequestInfoHandler
          { validateRefundRequestOwner = \rr -> do
              merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
              merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
              unless (rr.merchantOperatingCityId == merchantOpCity.id) $ throwError (RefundRequestDoesNotExist refundRequestId.getId),
            mkRefundRequestInfoResp = mkRefundRequestInfoResp orderId mbRideId translatedDescription,
            fetchRefunds = \refundsId -> (Just <$>) $ HQRefunds.findById refundsId >>= fromMaybeM (InvalidRequest $ "No refunds matches passed data \"" <> refundsId.getId <> "\" not exist.") -- required only for admin
          }
  DRidePayment.fetchPaymentRefundRequestInfo @Common.RefundRequestInfoResp refundRequestInfoHandler refreshRefunds refundRequest

mkRefundRequestInfoResp ::
  Id DPaymentOrder.PaymentOrder ->
  Maybe (Id DRide.Ride) ->
  TranslatedText ->
  DRefundRequest.RefundRequest ->
  Maybe Text ->
  Maybe Kernel.External.Payment.Interface.RefundStatus ->
  Maybe Text ->
  Maybe SupportReferences ->
  Common.RefundRequestInfoResp
mkRefundRequestInfoResp orderId rideId translatedDescription DRefundRequest.RefundRequest {orderId = _, ..} evidence refundStatus errorCode supportReferences =
  Common.RefundRequestInfoResp
    { description = translatedDescription,
      refundsAmount = flip PriceAPIEntity currency <$> refundsAmount,
      requestedAmount = flip PriceAPIEntity currency <$> requestedAmount,
      transactionAmount = PriceAPIEntity transactionAmount currency,
      requestedRefundComponents = map mkRefundComponentItem <$> requestedRefundComponents,
      approvedRefundComponents = map mkRefundComponentItem <$> approvedRefundedComponents,
      rideId = rideId,
      ..
    }
  where
    mkRefundComponentItem c = Common.RefundComponentItem {component = c.component, amount = PriceAPIEntity c.amount currency}

postPaymentRefundRequestRespond ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DRefundRequest.RefundRequest ->
  Maybe Text ->
  Common.RefundRequestRespondReq ->
  Flow Common.RefundRequestRespondResp
postPaymentRefundRequestRespond merchantShortId opCity refundRequestId _mbRequestorId req = do
  -- Resolve the row before acquiring the lock so the per-orderId key can be derived from it.
  refundRequest <- findStandardRefund refundRequestId
  orderId <- QRefundRequest.orderIdOf refundRequest
  eResult <- Redis.whenWithLockRedisAndReturnValue (DRidePayment.refundRequestProccessingKey orderId) 60 $ do
    merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
    merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
    unless (refundRequest.merchantOperatingCityId == merchantOpCity.id) $ throwError (RefundRequestDoesNotExist refundRequestId.getId)
    case (refundRequest.status, req.approve) of
      (DRefundRequest.OPEN, True) -> initiateRefunds orderId refundRequest
      (DRefundRequest.OPEN, False) -> rejectRefunds orderId refundRequest
      (DRefundRequest.FAILED, True) -> initiateRetryRefunds orderId refundRequest -- initiate new attempt
      (DRefundRequest.FAILED, False) -> rejectRefunds orderId refundRequest
      (DRefundRequest.APPROVED, True) -> throwError (InvalidRequest "Refund request already approved")
      (DRefundRequest.APPROVED, False) -> throwError (InvalidRequest "Couldn't reject refund request as it's already approved and refunds initiated")
      (DRefundRequest.REJECTED, True) -> throwError (InvalidRequest "Refund request already rejected") -- should we allow approve if previously rejected?
      (DRefundRequest.REJECTED, False) -> throwError (InvalidRequest "Refund request already rejected")
      (DRefundRequest.REFUNDED, _) -> throwError (InvalidRequest "Refunds already processed")
  case eResult of
    Left _ -> do
      logError $ "Order refund already in progress: " <> orderId.getId
      throwError (InvalidRequest "Order refund already in progress")
    Right result -> return result
  where
    initiateRetryRefunds orderId refundRequest = do
      -- A retry can't tell a gateway timeout from a decline, and the retry's status is read off the order's first refund.
      when (refundRequest.refundPurpose == DRefundRequest.BOOKING_DEPOSIT) $
        throwError (InvalidRequest "Retrying a booking deposit refund is disabled; settle it manually")
      unless (req.retryRefunds == Just True) $
        throwError (InvalidRequest "Refund was failed. Set retryRefund flag for new attempt")
      initiateRefunds orderId refundRequest

    initiateRefunds orderId refundRequest
      | refundRequest.refundPurpose == DRefundRequest.BOOKING_DEPOSIT =
        throwError (InvalidRequest "Booking deposit refunds are issued automatically; they cannot be approved here")
      | otherwise = do
        logInfo $ "Refund request approved by admin: orderId: " <> orderId.getId <> ". Initiate refunds: refundsTries: " <> show (refundRequest.refundsTries + 1)
        -- Approved breakdown: admin's override if supplied, else the prior approval (retry) or the customer's requested set.
        let approvedComps = req.refundComponents <&> map (\c -> DRefundRequest.RefundComponentAmount {amount = c.amount.amount, component = c.component})
            -- like the components, fall back to the prior approval on retry so an omitted flag can't flip absorb->clawback
            deductFromDriver = req.deductFromDriver <|> refundRequest.deductFromDriver
        comps <- (approvedComps <|> refundRequest.approvedRefundedComponents <|> refundRequest.requestedRefundComponents) & fromMaybeM (InvalidRequest "No refund components to approve")
        when (null comps) $ throwError (InvalidRequest "No refund components to approve")
        -- A retry sends the credits its failed attempt left in the rider's wallet, so it must be for the same amounts.
        let terms deduct cs = (deduct, sort [(c.component, roundAmountByCurrency refundRequest.currency c.amount) | c <- cs])
        when (refundRequest.status == DRefundRequest.FAILED && Just (terms deductFromDriver comps) /= (terms refundRequest.deductFromDriver <$> refundRequest.approvedRefundedComponents)) $ do
          liveCredits <- RidePaymentFinance.liveRefundCreditLegs refundRequest.id
          unless (null liveCredits) $
            throwError (InvalidRequest "This refund was already credited to the rider's wallet; retry it with the same components and deductFromDriver")
        rideId <- SPayment.getRideIdForOrder orderId >>= fromMaybeM (InternalError $ "No ride mapping found for order: " <> orderId.getId)
        ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
        booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
        -- Per-city kill-switch: approving/retrying is rejected too, so rows predating a
        -- city being switched off can't be pushed through.
        refundsEnabled <- maybe (pure False) (ChargePolicy.refundsEnabledFor booking.merchantOperatingCityId) (DRidePayment.chargePurposeOfRefund refundRequest.refundPurpose)
        unless refundsEnabled $
          throwError (InvalidRequest "Payment refunds are not enabled for this city")
        -- Component-wise ledger cap — same basis as customer create / admin initiate.
        DRidePayment.validateRefundComponents rideId booking (Just refundRequest.id) (map (\c -> API.Types.UI.RidePayment.RefundComponentReq {component = c.component, amount = PriceAPIEntity c.amount refundRequest.currency}) comps)
        existingRequests <- QRefundRequest.findAllByOrderId (Just orderId)
        when (any (\r -> r.status == DRefundRequest.APPROVED && r.id /= refundRequest.id) existingRequests) $
          throwError (InvalidRequest $ "Another refund request is in flight for order: " <> orderId.getId)
        let updRefundsAmount = Just (sum (map (.amount) comps))
        QRefundRequest.updateRefundDetails DRefundRequest.APPROVED req.responseDescription updRefundsAmount (refundRequest.refundsTries + 1) deductFromDriver (Just comps) refundRequest.id
        let updRefundRequest =
              refundRequest{DRefundRequest.status = DRefundRequest.APPROVED,
                            DRefundRequest.responseDescription = req.responseDescription,
                            DRefundRequest.refundsAmount = updRefundsAmount,
                            DRefundRequest.refundsTries = refundRequest.refundsTries + 1,
                            DRefundRequest.deductFromDriver = deductFromDriver,
                            DRefundRequest.approvedRefundedComponents = Just comps
                           }
        QRide.updateRefundRequestStatus (Just updRefundRequest.status) rideId
        Notify.notifyRefunds updRefundRequest
        sendRefund booking ride updRefundRequest (fromMaybe False req.retryRefunds)

    rejectRefunds orderId refundRequest = do
      logInfo $ "Refund request rejected by admin: orderId: " <> orderId.getId
      QRefundRequest.updateRefundDetails DRefundRequest.REJECTED req.responseDescription refundRequest.refundsAmount refundRequest.refundsTries Nothing Nothing refundRequest.id
      let updRefundRequest = refundRequest{DRefundRequest.status = DRefundRequest.REJECTED, DRefundRequest.responseDescription = req.responseDescription}
      mbRideId <- SPayment.getRideIdForOrder orderId
      whenJust mbRideId $ \rid -> QRide.updateRefundRequestStatus (Just updRefundRequest.status) rid
      Notify.notifyRefunds updRefundRequest
      pure Common.RefundRequestRespondResp {status = updRefundRequest.status, refundStatus = Nothing, errorCode = Nothing}

-- | Send an approved charge refund: the BPP mirrors the approval, then the kernel credits the wallet
--   and sends the money to the card (SharedLogic.RiderPayment.Charge.refundSettled). The response
--   reads the request and its gateway attempt as they stand after that, whether the gateway answered
--   at once or the refund is still in flight.
sendRefund :: DBooking.Booking -> DRide.Ride -> DRefundRequest.RefundRequest -> Bool -> Flow Common.RefundRequestRespondResp
sendRefund booking ride refundRequest retry = do
  (splits, discountRecovery) <- DRidePayment.refundSplitsFor booking ride refundRequest
  Refund.tellBppRaised refundRequest ride splits
  res <- Charge.refundSettled booking ride refundRequest splits discountRecovery retry
  case res of
    Left err -> do
      -- nothing reached the gateway and the kernel took back what it credited: the attempt failed
      logError $ "refund request " <> refundRequest.id.getId <> ": kernel transfer not started: " <> show err
      QRefundRequest.updateRefundStatus DRefundRequest.FAILED refundRequest.id
      QRide.updateRefundRequestStatus (Just DRefundRequest.FAILED) ride.id
      let failed = refundRequest {DRefundRequest.status = DRefundRequest.FAILED}
      Refund.tellBppFailed failed ride
      Notify.notifyRefunds failed
      pure Common.RefundRequestRespondResp {status = DRefundRequest.FAILED, refundStatus = Nothing, errorCode = Nothing}
    Right _ -> respondWith refundRequest

-- | The request and its latest gateway attempt, as the dashboard shows them.
respondWith :: DRefundRequest.RefundRequest -> Flow Common.RefundRequestRespondResp
respondWith refundRequest = do
  current <- fromMaybe refundRequest <$> QRefundRequest.findById refundRequest.id
  mbAttempt <- join <$> mapM HQRefunds.findById current.refundsId
  pure Common.RefundRequestRespondResp {status = current.status, refundStatus = (.status) <$> mbAttempt, errorCode = mbAttempt >>= (.errorCode)}

postPaymentRefundRequestInitiate ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DRide.Ride ->
  Maybe Bool ->
  Maybe Text ->
  Common.RefundRequestInitiateReq ->
  Flow Common.RefundRequestRespondResp
postPaymentRefundRequestInitiate merchantShortId opCity rideId mbAutoApprove _mbRequestorId req = do
  merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let autoApprove = fromMaybe True mbAutoApprove -- server-set by the dashboard proxy; absent (legacy) = auto-approve
  let h =
        DRidePayment.RefundRequestCreateHandler
          { validateRefundRequester = \booking ->
              unless (booking.merchantOperatingCityId == merchantOpCity.id) $ throwError (RideDoesNotExist rideId.getId),
            mkRefundRequestRow = \ctx -> do
              -- Dashboard /initiate is component-wise only (same as customer create); without
              -- autoApprove the row is born OPEN like a customer-created request, awaiting /respond.
              when (null req.refundComponents) $ throwError (InvalidRequest "refundComponents required")
              let uiComps = map (\c -> API.Types.UI.RidePayment.RefundComponentReq {component = c.component, amount = c.amount}) req.refundComponents
              DRidePayment.validateRefundComponents rideId ctx.booking Nothing uiComps
              evidenceS3Path <- DRidePayment.uploadRefundEvidence req.evidence req.fileType req.reqContentType ctx rideId
              let total = sum (map (\c -> c.amount.amount) req.refundComponents)
                  requestedAmount = Just total
                  refundsAmount = if autoApprove then Just total else Nothing
                  refundsTries = if autoApprove then 1 else 0
                  code = DRefundRequest.RefundRequestCode (if autoApprove then "ADMIN_INITIATED" else "AGENT_INITIATED")
                  description = fromMaybe (snd (DRidePayment.defaultRefundDescription autoApprove)) req.description
                  comps = Just (map (\c -> DRefundRequest.RefundComponentAmount {amount = c.amount.amount, component = c.component}) req.refundComponents)
              DRidePayment.buildRefundRequestRow
                ctx
                evidenceS3Path
                code
                description
                requestedAmount
                refundsAmount
                refundsTries
                (if autoApprove then DRefundRequest.APPROVED else DRefundRequest.OPEN)
                req.deductFromDriver
                comps
                (if autoApprove then comps else Nothing),
            postCreate = \refundRequest -> do
              Notify.notifyRefunds refundRequest
              if autoApprove
                then do
                  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
                  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
                  sendRefund booking ride refundRequest False
                else pure Common.RefundRequestRespondResp {status = DRefundRequest.OPEN, refundStatus = Nothing, errorCode = Nothing}
          }
  DRidePayment.createPaymentRefundRequest h rideId

getPaymentFareBreakup ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DRide.Ride ->
  Maybe Text ->
  Flow API.Types.UI.RidePayment.FareBreakupRes
getPaymentFareBreakup merchantShortId opCity rideId _mbRequestorId = do
  merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  unless (booking.merchantOperatingCityId == merchantOpCity.id) $ throwError (RideDoesNotExist rideId.getId)
  DRidePayment.getFareBreakupForRide rideId booking

postPaymentRefundRequestBookingInitiate ::
  Kernel.Types.Id.ShortId DM.Merchant ->
  Context.City ->
  Kernel.Types.Id.Id Common.Booking ->
  Maybe Text ->
  Environment.Flow Common.RefundRequestRespondResp
postPaymentRefundRequestBookingInitiate merchantShortId opCity phantomBookingId _mbRequestorId = do
  merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let bookingId = cast @Common.Booking @DBooking.Booking phantomBookingId
  booking <- QBooking.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  -- Same not-found error as a truly missing booking, so a foreign tenant can't probe ids.
  unless (booking.merchantOperatingCityId == merchantOpCity.id) $
    throwError (BookingDoesNotExist bookingId.getId)
  unless (booking.status `elem` DBooking.terminalBookingStatus) $
    throwError (InvalidRequest $ "Booking " <> bookingId.getId <> " is still in status " <> show booking.status <> "; deposit can be refunded only after the booking is terminal")
  when (isNothing booking.bookingDepositAmount) $
    throwError (InvalidRequest $ "Booking " <> bookingId.getId <> " has no booking deposit")
  mbCharge <- Charge.findForBooking booking RC.BookingDeposit
  charge <- mbCharge & fromMaybeM (InvalidRequest $ "Booking " <> bookingId.getId <> " has no booking deposit Charge")
  depositWasCaptured <- (.settled) <$> Charge.holdStateOf charge
  when depositWasCaptured $
    throwError (InvalidRequest $ "Booking deposit for " <> bookingId.getId <> " was forfeited (captured to revenue); nothing to refund")
  Charge.unwind booking
  orders <- Charge.ordersOf booking charge
  reqs <- concat <$> mapM (QRefundRequest.findAllByOrderId . Just . (.id)) orders
  let deposits = filter (\r -> r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT) reqs
  -- Prefer a live/actionable row over historical ones; any representative is fine beyond that.
  case find (\r -> r.status `elem` [DRefundRequest.APPROVED, DRefundRequest.FAILED, DRefundRequest.OPEN]) deposits <|> listToMaybe deposits of
    Nothing -> throwError (InvalidRequest $ "No deposit refund was initiated for " <> bookingId.getId <> ": no paid order was credited to the wallet, or the wallet balance is re-spent on a live booking")
    Just r -> pure Common.RefundRequestRespondResp {status = r.status, refundStatus = Nothing, errorCode = Nothing}
