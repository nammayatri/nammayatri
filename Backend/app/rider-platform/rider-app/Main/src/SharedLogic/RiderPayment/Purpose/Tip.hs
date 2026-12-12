{-
  SharedLogic.RiderPayment.Purpose.Tip

  A tip is a Charge of its own only when the fare is already settled; before that it rides along
  with the fare.

    ride running      editable, nothing to collect yet: the BPP is told, the ride records it, the
                      fare's holds carry it at ride end
    ride ended,       the tip hold is posted next to the fare's and the fare is collected now, tip
    fare unsettled    included (its card intent is re-sized)
    fare settled      its own Charge: hold, card intent for the shortfall (plus the payment charge
                      the fare was priced with), capture, settle, the invoice regenerated with a Tip line
    cash ride         recorded; the driver collects it in cash

  The BPP is always told BEFORE anything is written or charged here: a BPP outage then leaves nothing
  on either side and the rider simply retries (populateTipAmount is idempotent).
-}
module SharedLogic.RiderPayment.Purpose.Tip
  ( addTip,
  )
where

import qualified API.Types.UI.RidePayment as API
import qualified BecknV2.OnDemand.Settlement as Settlement
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.FareBreakupInfo as DFareBreakupInfo
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.Purpose.RideFare as RideFare
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FareBreakup as QFareBreakup
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

-- | Add (or, while the ride runs, edit) the tip of a ride.
addTip :: (RideFare.FareFlow m r c) => DP.Person -> Id DM.Merchant -> Id DRide.Ride -> API.AddTipRequest -> m ()
addTip person merchantId rideId tipRequest =
  Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey rideId.getId) 10 20 50000 $ do
    ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
    unless (ride.status `elem` [DRide.NEW, DRide.INPROGRESS, DRide.COMPLETED]) $
      throwError $ RideInvalidStatus ("Cannot tip a ride in status " <> show ride.status)
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    unless (booking.riderId == person.id) $ throwError $ InvalidRequest "Person is not the owner of the ride"
    when (tipRequest.amount.amount < 0) $ throwError $ InvalidRequest "Tip amount cannot be negative"
    merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
    let tipAmount = mkPrice (Just tipRequest.amount.currency) tipRequest.amount.amount
        mbTipAmount = if tipRequest.amount.amount > 0 then Just tipAmount else Nothing
    if ride.status /= DRide.COMPLETED
      then do
        -- editable until the ride ends; an amount of 0 removes it
        void $ CallBPPInternal.populateTipAmount merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId tipRequest.amount.amount
        QRide.updateTipByRideId mbTipAmount rideId
      else do
        fareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback rideId.getId DFareBreakup.RIDE (QFareBreakup.findAllByEntityIdAndEntityType rideId.getId DFareBreakup.RIDE)
        when (any (\fb -> fb.description == SFareBreakupInfo.tipFareBreakupTitle) fareBreakups) $ throwError $ InvalidRequest "Tip already added"
        void $ CallBPPInternal.populateTipAmount merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId tipRequest.amount.amount
        if not ride.onlinePayment
          then QRide.updateTipByRideId (Just tipAmount) rideId
          else
            if ride.paymentStatus == DRide.Completed
              then tipAsOwnCharge booking ride person tipAmount
              else tipWithUnsettledFare booking ride person tipAmount
        SFareBreakupInfo.addFareBreakupInfoItems rideId.getId DFareBreakup.RIDE [DFareBreakupInfo.FareBreakupInfoItem {description = SFareBreakupInfo.tipFareBreakupTitle, amount = tipAmount.amount, currency = tipAmount.currency}] (Just booking.merchantId) (Just booking.merchantOperatingCityId)

-- | The fare is not settled yet: the tip hold joins the fare's and the fare is collected now, tip included.
tipWithUnsettledFare :: (RideFare.FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> Price -> m ()
tipWithUnsettledFare booking ride person tipAmount = do
  QRide.updateTipByRideId (Just tipAmount) ride.id
  let ctx = RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId tipAmount.currency True person.id.getId ride.id.getId Nothing Nothing Nothing
  void $ RidePaymentFinance.createTipLedger ctx tipAmount.amount
  paid <- RideFare.executeSettle ride {DRide.tipAmount = Just tipAmount} booking person
  when paid $ RidePaymentFinance.regenerateRideTipInvoice ride.id.getId tipAmount.amount

-- | The fare was collected already: the tip is a Charge of its own, funded and settled at once.
tipAsOwnCharge :: (RideFare.FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> Price -> m ()
tipAsOwnCharge booking ride person tipAmount = do
  mbMerchant <- CQM.findById booking.merchantId
  policy <- RideFare.policyFor mbMerchant booking
  charge <-
    Charge.plan
      Charge.PlanInput
        { booking,
          rideId = Just ride.id,
          purpose = RC.Tip,
          amount = Just tipAmount.amount,
          currency = tipAmount.currency,
          policy = policy {fundingMode = RC.ViaWallet, timing = RC.OnEvent},
          expiresAt = Nothing
        }
  let ctx = RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId tipAmount.currency True person.id.getId ride.id.getId Nothing Nothing Nothing
  -- the gateway charges on the tip capture too, at the rate the ride was priced at
  mbPaymentCharge <- Settlement.bookingPaymentChargeDetails booking
  let levied = SPayment.levyPaymentChargeOn mbPaymentCharge tipAmount.amount
  captureOutcome <- liftIO (newIORef Nothing)
  _ <-
    Charge.authorize
      Charge.AuthorizeInput
        { charge,
          policy = policy {fundingMode = RC.ViaWallet, timing = RC.OnEvent, shortfall = RC.TopUpAlongsideHold},
          booking,
          holdSpec = Charge.TipLine ctx tipAmount.amount,
          onShortfall = \shortfall ->
            when (policy.topUpShape == RC.CardIntent) $ do
              outcome <- withTryCatch "tip:capture" $ captureTip booking ride person shortfall levied
              liftIO (writeIORef captureOutcome (Just outcome))
        }
  liftIO (readIORef captureOutcome) >>= \case
    Just (Left err) -> logError $ "tip: card capture failed for ride " <> ride.id.getId <> ": " <> show err <> "; the tip is the rider's dues"
    _ -> pure ()
  void $ Charge.settle charge booking ctx RidePaymentFinance.settledReasonTipPayment
  QRide.updateTipByRideId (Just tipAmount) ride.id
  RidePaymentFinance.regenerateRideTipInvoice ride.id.getId tipAmount.amount

-- | Authorize and capture the tip's shortfall on the saved card and land it in the wallet. Runs inside
--   the Charge's authorize, so the rider wallet lock is already held.
captureTip :: (RideFare.FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> HighPrecMoney -> SPayment.LeviedPaymentCharge -> m ()
captureTip booking ride person shortfall levied = do
  driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
  let req =
        TopUp.CardIntentReq
          { amount = shortfall + levied.riderGrossUp,
            discountAmount = 0,
            offerId = Nothing,
            -- no platform commission on a tip, but the gateway fee on it is real and recovered here
            applicationFeeAmount = levied.applicationFee,
            currency = booking.estimatedFare.currency,
            driverAccountId,
            -- its own order, so it never collides with the ride's intent
            rideRef = Id ("tip:" <> ride.id.getId),
            existingOrderId = Nothing,
            platformOnly = False
          }
  mbResp <- TopUp.authorizeCardIntent booking person req
  whenJust mbResp $ \resp -> do
    captured <- TopUp.captureCardIntent booking person resp.paymentIntentId ride.id
    if captured
      then do
        order <- QOrder.findById resp.orderId >>= fromMaybeM (PaymentOrderNotFound resp.orderId.getId)
        TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
      else do
        TopUp.markTopUpFailed resp.orderId Nothing
        logError $ "tip: capture declined for ride " <> ride.id.getId
