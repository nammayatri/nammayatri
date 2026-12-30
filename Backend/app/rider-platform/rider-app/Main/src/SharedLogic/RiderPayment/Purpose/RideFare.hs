{-
  SharedLogic.RiderPayment.Purpose.RideFare

  The fare of a ride as a Charge.

    assign     'authorizeAtAssign': the estimated fare lines are held. ViaWallet and short, the
               Charge authorizes the shortfall on the rider's saved card (the policy's CardIntent
               shape); a card the gateway will not capture cancels the booking, as before.
    ride end   'settleAtRideEnd': the lines are re-held at the final amounts (tip included), the card
               intent is re-sized to the new shortfall, and the Charge settles by its policy: after
               the city's settle delay through the deadline job, or at once. Cash settles on the spot.
    settle     'executeSettle' (the deadline job, and every "collect now" path): capture the intent;
               the money lands in the wallet; the holds settle. A failed capture settles the holds all
               the same: the wallet goes negative and that negative balance is the rider's dues
               (SharedLogic.RiderPayment.Dues). Nothing else records a due.
    cancel     SharedLogic.RiderPayment.Charge.unwind, with every other Charge of the booking: the
               card intent is cancelled, the holds voided, the invoice cancelled.

  What is NOT a wallet top-up here: the Paytm EDC booth order of a prepaid booking (RideBooking
  orders; Domain.Action.UI.Payment). A booth collects a fare slice for the platform, not rider money.
-}
module SharedLogic.RiderPayment.Purpose.RideFare
  ( FareFlow,
    policyFor,
    chargeFor,
    prepaidAmount,
    AssignInput (..),
    authorizeAtAssign,
    RideEndInput (..),
    settleAtRideEnd,
    executeSettle,
    captureNow,
    onIntentCharged,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified Data.HashMap.Strict as HM
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.FinanceM (FinanceCtx (..))
import qualified Lib.Payment.Domain.Action as Fields
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified Lib.Types.SpecialLocation as SL
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.Policy as Policy
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FareBreakup as QFareBreakup
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import TransactionLogs.Types (KeyConfig, TokenConfig)

-- | What collecting a fare needs: the Charge verbs with their card funding and deadline job, plus the
--   BPP sync and invoices.
type FareFlow m r c =
  ( Charge.ScheduleFlow m r c,
    EsqDBReplicaFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    CoreMetrics m,
    HasRequestId r
  )

policyFor :: (CacheFlow m r, EsqDBFlow m r) => Maybe DM.Merchant -> DRB.Booking -> m ChargePolicy
policyFor mbMerchant booking = Policy.resolve $ Policy.inputFor booking RC.RideFare (Policy.bookingPaysOnline mbMerchant booking)

chargeFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> DRide.Ride -> m (Maybe Charge)
chargeFor booking ride = Charge.findForRide booking ride RC.RideFare

-- | What a fare collected BEFORE confirm amounts to: the platform's slice of the fare as the booking's
--   settlement type defines it (the commission, the parking, both), the whole estimated fare when the
--   platform collects it all. The parking part is read from the fare breakup on_init persisted, so
--   before on_init it is the estimate without parking and the Charge is re-sized at on_init.
prepaidAmount :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m HighPrecMoney
prepaidAmount booking = do
  parkingAmount <-
    if SL.edcCollectsParking booking.fareSettlementType
      then do
        breakups <- SFareBreakupInfo.getFareBreakupsWithFallback booking.id.getId DFareBreakup.BOOKING (QFareBreakup.findAllByEntityIdAndEntityType booking.id.getId DFareBreakup.BOOKING)
        let lineSums = FB.componentLines ((\b -> FB.BreakupLine b.description b.amount.amount) <$> breakups)
        pure $ sum [base + tax | (base, tax) <- [lineSums.parking, lineSums.airportEntryFee]]
      else pure 0
  let commissionAmount = fromMaybe 0 booking.commission
  pure $ case booking.fareSettlementType of
    Just SL.CommissionOnly -> commissionAmount
    Just SL.ParkingOnly -> parkingAmount
    Just SL.CommissionAndParking -> commissionAmount + parkingAmount
    _ -> booking.estimatedTotalFare.amount

ensureCharge :: (Charge.ChargeFlow m r) => DRB.Booking -> DRide.Ride -> Price -> ChargePolicy -> m Charge
ensureCharge booking ride amount policy =
  Charge.plan
    Charge.PlanInput
      { booking = booking,
        rideId = Just ride.id,
        purpose = RC.RideFare,
        amount = amount.amount,
        currency = amount.currency,
        policy = policy,
        expiresAt = Nothing
      }

-- | The finance context fare lines are posted under (the provider fields the invoice needs, the
--   rider's name). isOnline selects wallet legs (True) or the cash memo legs (False).
fareCtx :: DRB.Booking -> DRide.Ride -> DP.Person -> Currency -> Bool -> FinanceCtx
fareCtx booking ride rider currency isOnline =
  RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
    (RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId currency isOnline booking.riderId.getId ride.id.getId Nothing Nothing (pickupAddress booking))
      { issuedToName = rider.firstName
      }

pickupAddress :: DRB.Booking -> Maybe Text
pickupAddress booking = listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]

-- | How the fare's shortfall is funded on the saved card: the ride's intent, re-sized as the fare
--   changes, routed to the driver's connected account, with the offer's discount applied at the gateway.
fundingTerms :: DRB.Booking -> DRide.Ride -> DP.Person -> Payment.AccountId -> HighPrecMoney -> HighPrecMoney -> Charge.FundingTerms
fundingTerms booking ride rider driverAccountId captureDiscount applicationFeeAmount =
  Charge.FundingTerms
    { rider,
      driverAccountId,
      applicationFeeAmount,
      captureDiscount,
      offerId = booking.selectedOfferId,
      riderGrossUp = 0,
      platformOnly = False,
      rideId = ride.id,
      orderRef = ride.id,
      reuseOrder = True,
      captureNow = False
    }

-- | What the gateway takes off for an offer: larger than the offer's face value, because discounting
--   the fare also removes the payment charge that sat on it.
captureDiscountOf :: Maybe DOfferEntity.OfferEntity -> HighPrecMoney
captureDiscountOf = maybe 0 (\e -> max 0 (e.amountSaved - e.payoutAmount))

-- ---------------------------------------------------------------------------
-- assign
-- ---------------------------------------------------------------------------

data AssignInput = AssignInput
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    rider :: DP.Person,
    mbMerchant :: Maybe DM.Merchant,
    -- | the driver's connected account; Just when the ride is paid online
    driverAccountId :: Maybe Payment.AccountId,
    estimatedBreakups :: [DFareBreakup.FareBreakup],
    bookingOfferEntity :: Maybe DOfferEntity.OfferEntity,
    -- | platform commission plus the payment charge the platform collects
    applicationFeeAmount :: HighPrecMoney
  }

-- | Hold the estimated fare when a driver is assigned. Online: the shortfall is authorized on the
--   saved card; a gateway refusal cancels the booking (the rider is told to use another card), and
--   the cancellation's unwind returns the holds just placed.
authorizeAtAssign :: (FareFlow m r c) => AssignInput -> m ()
authorizeAtAssign input = do
  policy <- policyFor input.mbMerchant input.booking
  -- a wallet-funded fare needs somewhere to send the money: without the driver's account it is cash
  let fundingMode = if policy.fundingMode == RC.ViaWallet && isJust input.driverAccountId then RC.ViaWallet else RC.Cash
      effectivePolicy = Policy.withFundingMode fundingMode policy
      isOnline = fundingMode == RC.ViaWallet
      booking = input.booking
      ride = input.ride
      bookingDiscountAmount = maybe 0 (.discountAmount) input.bookingOfferEntity
      bookingPayoutAmount = maybe 0 (.payoutAmount) input.bookingOfferEntity
      ledgerCtx = fareCtx booking ride input.rider booking.estimatedFare.currency isOnline
      ledgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType booking.estimatedFare.amount input.estimatedBreakups bookingDiscountAmount (SOffer.offerEntityIncludedCharges input.bookingOfferEntity) bookingPayoutAmount input.applicationFeeAmount ledgerCtx
  charge <- ensureCharge booking ride booking.estimatedFare effectivePolicy
  res <-
    Charge.authorize
      Charge.AuthorizeInput
        { charge,
          policy = effectivePolicy,
          booking,
          holdSpec = Charge.FareLines ledgerInfo,
          funding = (\acc -> fundingTerms booking ride input.rider acc (captureDiscountOf input.bookingOfferEntity) input.applicationFeeAmount) <$> input.driverAccountId
        }
  logInfo $ "ride fare assigned: charge " <> charge.id.getId <> " " <> show res.outcome <> " funding " <> show fundingMode
  case res.topUp of
    Just (Charge.TopUpFailed err) -> do
      logError $ "ride fare: card authorization failed at assign for ride " <> ride.id.getId <> ": " <> show err
      SPayment.paymentErrorHandler booking err
      throwError (InvalidRequest "Payment failed, booking cancelled")
    Just (Charge.TopUpAuthorized resp) -> do
      -- only an intent the gateway will capture may carry the ride: STARTED (requires_capture) or CHARGED
      mbOrder <- QOrder.findById resp.orderId
      whenJust mbOrder $ \order ->
        when (order.status `notElem` [Payment.STARTED, Payment.CHARGED]) $ do
          let reason = case order.status of
                Payment.PENDING_VBV -> "Your card requires additional authentication. Please use a different payment method."
                Payment.CANCELLED -> "Payment was cancelled. Please try again."
                Payment.AUTHENTICATION_FAILED -> "Card authentication failed. Please use a different payment method."
                Payment.AUTHORIZATION_FAILED -> "Card authorization failed. Please use a different payment method."
                Payment.JUSPAY_DECLINED -> "Payment was declined. Please use a different payment method."
                _ -> "Payment could not be processed. Please try again with a different payment method."
          logError $ "ride fare: intent in non-capturable status " <> show order.status <> ", cancelling ride " <> ride.id.getId
          let paymentError = toException (Payment.CardError (Payment.StripeErrorInfo {errorCode = Just (show order.status), errorMessage = Just reason}))
          SPayment.paymentErrorHandler booking paymentError
          throwError $ InvalidRequest "Payment non-capturable, booking cancelled"
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- ride end
-- ---------------------------------------------------------------------------

data RideEndInput = RideEndInput
  { booking :: DRB.Booking,
    -- | the ride as the handler is about to persist it (COMPLETED, fare, totalFare with tip)
    ride :: DRide.Ride,
    rider :: DP.Person,
    mbMerchant :: Maybe DM.Merchant,
    -- | the fare the policy computed, without the tip
    totalFare :: Price,
    breakups :: [DFareBreakup.FareBreakup],
    rideOfferEntity :: Maybe DOfferEntity.OfferEntity,
    -- | the discount-applicable fare incl. its tax (the offer's basis)
    discountApplicableFareAmountTaxIncl :: HighPrecMoney,
    applicationFeeAmount :: HighPrecMoney
  }

-- | The ride ended: re-hold the fare at its final lines and settle by the policy. Cash settles now;
--   ViaWallet re-sizes the card intent and settles through 'executeSettle', now or after the city's
--   settle delay.
settleAtRideEnd :: (FareFlow m r c) => RideEndInput -> m ()
settleAtRideEnd input = do
  policy <- policyFor input.mbMerchant input.booking
  let booking = input.booking
      ride = input.ride
      isOnline = ride.onlinePayment
      fundingMode = if isOnline then RC.ViaWallet else RC.Cash
      effectivePolicy = Policy.withFundingMode fundingMode policy
      rideDiscountAmount = maybe 0 (.discountAmount) input.rideOfferEntity
      ridePayoutAmount = maybe 0 (.payoutAmount) input.rideOfferEntity
      ledgerCtx = fareCtx booking ride input.rider input.totalFare.currency isOnline
      ledgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType input.totalFare.amount input.breakups rideDiscountAmount (SOffer.offerEntityIncludedCharges input.rideOfferEntity) ridePayoutAmount input.applicationFeeAmount ledgerCtx
      tipAmount = maybe 0 (.amount) ride.tipAmount
      zeroEffective = zeroEffectiveFare booking ride input.rider ledgerInfo input.discountApplicableFareAmountTaxIncl rideDiscountAmount
  charge <- ensureCharge booking ride (mkPrice (Just input.totalFare.currency) (input.totalFare.amount + tipAmount)) effectivePolicy >>= \c -> Charge.setAmount c (input.totalFare.amount + tipAmount)
  case fundingMode of
    RC.Cash -> do
      -- the memo lines at the final amounts, settled on the spot: the rider paid the driver
      void $ Charge.collect Charge.AuthorizeInput {charge, policy = effectivePolicy, booking, holdSpec = Charge.FareLines ledgerInfo, funding = Nothing} RidePaymentFinance.settledReasonRidePayment
      paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid ride.id.getId
      SInvoiceEmailSchedule.schedulePaidInvoiceEmails booking.merchantId booking.merchantOperatingCityId ride.id paidInvoiceTypes
      logInfo $ "cash ride settled for ride " <> ride.id.getId
    RC.ViaWallet
      -- an offer covers the whole fare: nothing to hold, nothing to collect
      | SPayment.ledgerInfoRiderTotal ledgerInfo <= 0 && isJust booking.selectedOfferId -> zeroEffective
    RC.ViaWallet -> do
      ensureTipHold booking ride input.rider tipAmount
      driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
      res <-
        Charge.authorize
          Charge.AuthorizeInput
            { charge,
              policy = effectivePolicy,
              booking,
              holdSpec = Charge.FareLines ledgerInfo,
              funding = Just (fundingTerms booking ride input.rider driverAccountId (captureDiscountOf input.rideOfferEntity) input.applicationFeeAmount)
            }
      case res.topUp of
        -- the offer covers the shortfall: the fare is fully discounted, no capture
        Just Charge.TopUpNotNeeded -> zeroEffective
        other -> do
          whenJust other $ \case
            Charge.TopUpFailed err -> logError $ "ride fare: re-sizing the card intent failed at ride end for " <> ride.id.getId <> ": " <> show err <> "; the settle will retry"
            _ -> pure ()
          Charge.settleSchedule charge booking effectivePolicy >>= \case
            Charge.SettleNow -> void $ executeSettle ride booking input.rider
            Charge.SettleLater settleAt -> logInfo $ "ride fare for " <> ride.id.getId <> " settles at " <> show settleAt

-- | A tip added while the ride ran has no hold yet: post it so the fare's holds carry it.
ensureTipHold :: (FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> HighPrecMoney -> m ()
ensureTipHold booking ride rider tipAmount =
  when (tipAmount > 0) $ do
    existing <- RidePaymentFinance.findRidePaymentEntries ride.id.getId
    unless (any (\e -> e.referenceType == RidePaymentFinance.ridePaymentRefTip && e.status /= LE.VOIDED) existing) $
      void $ RidePaymentFinance.createTipLedger (fareCtx booking ride rider booking.estimatedFare.currency True) tipAmount

-- | An offer covers the whole fare: the lines settle as fully discounted, the offer is applied, the
--   ride is paid. No gateway, no wallet movement.
zeroEffectiveFare :: (FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> SPayment.RidePaymentLedgerInfo -> HighPrecMoney -> HighPrecMoney -> m ()
zeroEffectiveFare booking ride rider ledgerInfo discountApplicableFareAmountTaxIncl discountAmount = do
  SPayment.zeroEffectivePaymentDueToOffer booking.merchantId booking.merchantOperatingCityId ride.id rider booking.selectedOfferId booking.estimatedFare.currency discountApplicableFareAmountTaxIncl discountAmount ledgerInfo booking
  -- the lines settled as fully discounted above; the Charge row follows them
  mbCharge <- chargeFor booking ride
  whenJust mbCharge $ \charge -> void $ Charge.settle charge booking RidePaymentFinance.settledReasonRidePayment
  SPayment.notifyBppPaymentStatus True ride.id

-- ---------------------------------------------------------------------------
-- settle
-- ---------------------------------------------------------------------------

-- | The deadline job and every "collect now" path: capture the card intent, land the money, settle the
--   holds. The holds settle whatever the gateway said; a failed capture leaves the wallet negative
--   (dues) and the ride's payment status Failed for the rider to clear. True when the fare is paid.
executeSettle :: (FareFlow m r c) => DRide.Ride -> DRB.Booking -> DP.Person -> m Bool
executeSettle ride booking rider = do
  mbMerchant <- CQM.findById booking.merchantId
  policy <- policyFor mbMerchant booking
  charge <- ensureCharge booking ride (fromMaybe booking.estimatedFare ride.totalFare) policy
  alreadySettled <- RidePaymentFinance.isRidePaymentSettled ride.id.getId
  if alreadySettled
    then do
      logInfo $ "ride fare already settled for ride " <> ride.id.getId
      void $ Charge.settle charge booking RidePaymentFinance.settledReasonRidePayment
      pure True
    else do
      shortfall <- Charge.shortfallFor booking charge
      mbOrder <- QOrder.findByDomainEntityId ride.id.getId
      funded <-
        if shortfall <= 0
          then pure True
          else case mbOrder of
            Just order | order.status == Payment.CHARGED -> do
              -- captured earlier (a webhook, a retry): the credit may still be owed
              Wallet.withRiderWalletLock booking.merchantId booking.riderId $ TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
              pure True
            Just order | order.status == Payment.CANCELLED -> do
              logError $ "ride fare: intent already cancelled for ride " <> ride.id.getId <> "; the shortfall becomes dues"
              pure False
            _ -> captureShortfall shortfall
      void $ Charge.settle charge booking RidePaymentFinance.settledReasonRidePayment
      if funded
        then do
          paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid ride.id.getId
          SInvoiceEmailSchedule.schedulePaidInvoiceEmails booking.merchantId booking.merchantOperatingCityId ride.id paidInvoiceTypes
          QRide.markPaymentStatus DRide.Completed ride.id
          SPayment.notifyBppPaymentStatus True ride.id
        else do
          RidePaymentFinance.markRideInvoiceIssued ride.id.getId
          QRide.markPaymentStatus DRide.Failed ride.id
          SPayment.notifyBppPaymentStatus False ride.id
          logError $ "ride fare: capture failed for ride " <> ride.id.getId <> "; the wallet is negative by the shortfall and the rider has to clear dues"
      pure funded
  where
    captureShortfall shortfall = do
      driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
      mbRideOfferEntity <- QOfferEntity.findByEntityIdAndEntityType ride.id.getId DOfferEntity.RIDE
      let applicationFee = fromMaybe 0 ride.commission + SPayment.paymentChargeForAppFee ride.paymentCharge ride.paymentChargeBearer
          terms = fundingTerms booking ride rider driverAccountId (captureDiscountOf mbRideOfferEntity) applicationFee
          req =
            TopUp.CardIntentReq
              { amount = shortfall + terms.captureDiscount,
                discountAmount = terms.captureDiscount,
                offerId = terms.offerId,
                applicationFeeAmount = terms.applicationFeeAmount,
                currency = booking.estimatedFare.currency,
                driverAccountId,
                rideRef = ride.id,
                existingOrderId = Nothing,
                platformOnly = False
              }
      QRide.markPaymentStatus DRide.Initiated ride.id
      -- the intent follows the shortfall as it stands now (a top-up may have landed since ride end)
      eitherResp <- withTryCatch "rideFare:captureShortfall:authorize" $ TopUp.startCardTopUp booking rider True req
      case eitherResp of
        Left err -> do
          logError $ "ride fare: could not (re)authorize the intent for ride " <> ride.id.getId <> ": " <> show err
          pure False
        Right Nothing -> pure True -- an offer covers it
        Right (Just resp) ->
          withTryCatch "rideFare:captureShortfall:capture" (TopUp.captureIntoWallet (Wallet.withRiderWalletLock booking.merchantId booking.riderId) booking rider resp ride.id) >>= \case
            Right captured -> pure captured
            Left err -> False <$ logError ("ride fare: capture threw for ride " <> ride.id.getId <> ": " <> show err)

-- | Collect a ride whose fare is still unsettled, now (the rider's capture endpoint, the pre-select
--   check). False when the gateway refused and the wallet went negative.
captureNow :: (FareFlow m r c) => DRide.Ride -> DRB.Booking -> DP.Person -> m Bool
captureNow ride booking rider =
  Redis.withWaitAndLockRedis (SPayment.paymentJobExecLockKey ride.id.getId) 10 50000 $
    executeSettle ride booking rider

-- ---------------------------------------------------------------------------
-- webhooks
-- ---------------------------------------------------------------------------

-- | A ride's card intent reported CHARGED by the gateway (webhook): land the money and settle the
--   ride's holds, in case the settle job has not or could not.
onIntentCharged :: (FareFlow m r c) => DOrder.PaymentOrder -> Text -> m ()
onIntentCharged order rideIdText = do
  let rideId = Id rideIdText :: Id DRide.Ride
  mbRide <- QRide.findById rideId
  whenJust mbRide $ \ride -> do
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
    pendingEntries <- RidePaymentFinance.findUnsettledRidePaymentEntries rideIdText
    Wallet.withRiderWalletLock booking.merchantId booking.riderId $ TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
    unless (null pendingEntries) $ do
      mbCharge <- chargeFor booking ride
      let ledgerCtx = fareCtx booking ride rider (fromMaybe INR ((.currency) <$> listToMaybe pendingEntries)) True
      case mbCharge of
        Just charge -> void $ Charge.settle charge booking RidePaymentFinance.settledReasonRidePayment
        Nothing ->
          RidePaymentFinance.settleRidePaymentLedger ledgerCtx (map (.id) pendingEntries) RidePaymentFinance.settledReasonRidePayment >>= \case
            Right () -> logInfo $ "settled " <> show (length pendingEntries) <> " entries via webhook for ride " <> rideIdText
            Left err -> logError $ "webhook settle failed for ride " <> rideIdText <> ": " <> show err
      void $ RidePaymentFinance.markRideInvoicePaid rideIdText
      QRide.markPaymentStatus DRide.Completed ride.id
