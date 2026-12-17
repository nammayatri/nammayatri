{-
  SharedLogic.RiderPayment.Webhook

  Where a gateway's answer about a ride-hailing order lands. One dispatcher for the three kinds of
  order the rider app mints for ride hailing; every other payment service type (FRFS, parking, passes,
  BBPS, tickets) keeps its own handler in Domain.Action.UI.Payment and never passes through here.

    BookingDeposit   a pay-now top-up for the deposit        -> BeforeConfirm.onOrderStatus
    RideBooking      a booth rider's prepaid fare, on the
                     Paytm EDC terminal                      -> BeforeConfirm.onOrderStatus
    RideHailing      a ride's card intent, a tip's intent,
                     or a pay-now top-up for the dues        -> Purpose.RideFare

  The webhook, the status poll, the refund-status job and the status endpoint all funnel into
  SharedLogic.Payment.syncOrderStatus with the handler this module hands out, so a payment is landed
  the same way whichever path saw it first (the landing is idempotent on the ledger).
-}
module SharedLogic.RiderPayment.Webhook
  ( rideHailingFulfillmentHandler,
    onRideHailingOrderCharged,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.Merchant as DM
import Environment (Flow)
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.BeforeConfirm as BeforeConfirm
import qualified SharedLogic.RiderPayment.Dues as Dues
import qualified SharedLogic.RiderPayment.Purpose.RideFare as RideFare
import Storage.Beam.Payment ()
import Tools.Error
import qualified Tools.Fields as Fields

-- | The fulfilment handler for a ride-hailing order, or Nothing for every other service type.
rideHailingFulfillmentHandler :: DOrder.PaymentServiceType -> Id DM.Merchant -> Id DOrder.PaymentOrder -> Maybe (SPayment.FulfillmentStatusHandler Flow)
rideHailingFulfillmentHandler serviceType _merchantId orderId = case serviceType of
  DOrder.BookingDeposit -> Just (BeforeConfirm.onOrderStatus False orderId)
  DOrder.RideBooking -> Just (BeforeConfirm.onOrderStatus False orderId)
  DOrder.RideHailing -> Just rideHailing
  _ -> Nothing
  where
    rideHailing paymentStatusResp = do
      status <- DPayment.getTransactionStatus paymentStatusResp
      order <- QOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
      case status of
        Payment.CHARGED -> do
          onRideHailingOrderCharged order
          pure (DPayment.FulfillmentSucceeded, order.domainEntityId, Nothing)
        Payment.CANCELLED -> pure (DPayment.FulfillmentFailed, order.domainEntityId, Nothing)
        _ -> pure (DPayment.FulfillmentPending, order.domainEntityId, Nothing)

-- | A RideHailing order is CHARGED, whichever path noticed (Juspay webhook, Stripe webhook, poll):
--   a dues top-up credits the wallet; a ride's or a tip's intent lands the money and settles the ride.
onRideHailingOrderCharged :: DOrder.PaymentOrder -> Flow ()
onRideHailingOrderCharged order = case order.domainEntityId of
  Nothing -> logInfo $ "ride-hailing order " <> order.id.getId <> " has no domain entity; nothing to land"
  Just ref
    | Dues.isDuesOrderRef ref -> Dues.onWalletTopUpCharged order
    | otherwise -> RideFare.onIntentCharged order (fromMaybe ref (T.stripPrefix "tip:" ref))
