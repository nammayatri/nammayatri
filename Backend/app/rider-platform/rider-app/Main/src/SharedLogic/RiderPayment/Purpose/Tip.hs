{-
  SharedLogic.RiderPayment.Purpose.Tip

  A tip is a Charge of its own only when the fare is already settled; before that it rides along
  with the fare.

    ride running      editable, nothing to collect yet: the BPP is told, the ride records it, the
                      fare's holds carry it at ride end
    ride ended,       the tip hold is posted next to the fare's and the fare is collected now, tip
    fare unsettled    included (its card intent is re-sized)
    fare settled      its own Charge, collected by its policy: held, the shortfall (plus the payment
                      charge the fare was priced with) authorized and captured on the card at once,
                      settled now or after the policy's delay, the invoice regenerated with a Tip line
    cash ride         recorded; the driver collects it in cash

  The BPP is always told BEFORE anything is written or charged here: a BPP outage then leaves nothing
  on either side and the rider simply retries (populateTipAmount is idempotent).
-}
module SharedLogic.RiderPayment.Purpose.Tip
  ( addTip,
    settleDue,
  )
where

import qualified API.Types.UI.RidePayment as API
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
import Lib.Finance.FinanceM (FinanceCtx)
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.Purpose.RideFare as RideFare
import qualified SharedLogic.Settlement as Settlement
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FareBreakup as QFareBreakup
import qualified Storage.Queries.Ride as QRide
import Tools.Error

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
  void $ RidePaymentFinance.createTipLedger (tipCtx booking ride person tipAmount.currency) tipAmount.amount
  paid <- RideFare.executeSettle ride {DRide.tipAmount = Just tipAmount} booking person
  when paid $ RidePaymentFinance.regenerateRideTipInvoice ride.id.getId tipAmount.amount

-- | The fare was collected already: the tip is a Charge of its own, collected by its policy.
tipAsOwnCharge :: (RideFare.FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> Price -> m ()
tipAsOwnCharge booking ride person tipAmount = do
  mbMerchant <- CQM.findById booking.merchantId
  policy <- tipPolicy mbMerchant
  charge <-
    Charge.plan
      Charge.PlanInput
        { booking,
          rideId = Just ride.id,
          purpose = RC.Tip,
          amount = tipAmount.amount,
          currency = tipAmount.currency,
          policy,
          expiresAt = Nothing
        }
  -- the gateway charges on the tip capture too, at the rate the ride was priced at
  mbPaymentCharge <- Settlement.bookingPaymentChargeDetails booking
  let levied = SPayment.levyPaymentChargeOn mbPaymentCharge tipAmount.amount
      funding =
        [ Charge.FundingTerms
            { rider = person,
              driverAccountId,
              -- no platform commission on a tip, but the gateway fee on it is real and recovered here
              applicationFeeAmount = levied.applicationFee,
              captureDiscount = 0,
              offerId = Nothing,
              riderGrossUp = levied.riderGrossUp,
              platformOnly = False,
              rideId = ride.id,
              -- its own order, so it never collides with the ride's intent
              orderRef = Id ("tip:" <> ride.id.getId),
              reuseOrder = False,
              captureNow = True
            }
          | policy.topUpShape == RC.CardIntent,
            Just driverAccountId <- [ride.driverAccountId]
        ]
  (res, when') <-
    Charge.collect
      Charge.AuthorizeInput
        { charge,
          policy = policy {fundingMode = RC.ViaWallet, shortfall = RC.TopUpAlongsideHold},
          booking,
          holdSpec = Charge.TipLine (tipCtx booking ride person tipAmount.currency) tipAmount.amount,
          funding = listToMaybe funding
        }
      RidePaymentFinance.settledReasonTipPayment
  case res.topUp of
    Just (Charge.TopUpFailed err) -> logError $ "tip: card capture failed for ride " <> ride.id.getId <> ": " <> show err <> "; the tip is the rider's dues"
    Just Charge.TopUpDeclined -> logError $ "tip: capture declined for ride " <> ride.id.getId <> "; the tip is the rider's dues"
    _ -> pure ()
  QRide.updateTipByRideId (Just tipAmount) ride.id
  case when' of
    Charge.SettleNow -> RidePaymentFinance.regenerateRideTipInvoice ride.id.getId tipAmount.amount
    Charge.SettleLater settleAt -> logInfo $ "tip for ride " <> ride.id.getId <> " held; it settles at " <> show settleAt
  where
    -- the tip is collected the way the fare is, but always on the event
    tipPolicy mbMerchant = (\p -> p {timing = RC.OnEvent}) <$> RideFare.policyFor mbMerchant booking

-- | The deadline job: a tip whose policy settles after a delay settles now, and the invoice gains its
--   Tip line.
settleDue :: (RideFare.FareFlow m r c) => Charge -> DRB.Booking -> m ()
settleDue charge booking = do
  rideId <- charge.rideId & fromMaybeM (InternalError $ "tip charge " <> charge.id.getId <> " has no ride")
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  void $ Charge.settle charge booking RidePaymentFinance.settledReasonTipPayment
  RidePaymentFinance.regenerateRideTipInvoice ride.id.getId charge.amount

tipCtx :: DRB.Booking -> DRide.Ride -> DP.Person -> Currency -> FinanceCtx
tipCtx booking ride person currency =
  RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId currency True person.id.getId ride.id.getId Nothing Nothing Nothing
