-- | The booking deposit endpoints: what the app shows while a scheduled booking waits for its deposit,
--   the pay-now order for the shortfall, and the rider's own refund-to-source request. All money logic
--   is SharedLogic.RiderPayment.Purpose.Deposit; this module only authorises the caller.
module Domain.Action.UI.BookingDeposit
  ( getBookingDepositStatus,
    postBookingDepositPaymentIntent,
    postBookingDepositRefund,
  )
where

import qualified API.Types.UI.BookingDeposit as API
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (elem, id, null, whenJust)
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.RiderPayment.BeforeConfirm as BeforeConfirm
import qualified SharedLogic.RiderPayment.Charge as Charge
import qualified SharedLogic.RiderPayment.Purpose.Deposit as Deposit
import qualified Storage.Queries.Booking as QRB

-- | Authorise the caller, read the deposit, and reconcile the latest pay-now order with the gateway.
validateAndSync ::
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person) ->
  Kernel.Types.Id.Id DRB.Booking ->
  Environment.Flow (DRB.Booking, HighPrecMoney)
validateAndSync mbPersonId bookingId = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person id is required")
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  unless (booking.riderId == personId) $ throwError AccessDenied
  fee <- booking.bookingDepositAmount & fromMaybeM (InvalidRequest "Booking has no booking fee")
  BeforeConfirm.syncLatestOrders booking
  pure (booking, fee)

-- | Poll endpoint. Reconciles an in-flight payment with the gateway; otherwise read-only (a held deposit
--   on a withheld booking does trigger the confirm).
getBookingDepositStatus ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id DRB.Booking ->
    Environment.Flow API.BookingDepositStatusResp
  )
getBookingDepositStatus (mbPersonId, _merchantId) bookingId = do
  (booking, fee) <- validateAndSync mbPersonId bookingId
  resp <- Deposit.statusResponse booking fee
  when (resp.feeStatus == API.COVERED) $ BeforeConfirm.resumeIfWithheld booking
  pure resp

-- | How to fund the deposit: covered from the wallet, or a pay-now order for the shortfall.
postBookingDepositPaymentIntent ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id DRB.Booking ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Environment.Flow API.BookingDepositPaymentResp
  )
postBookingDepositPaymentIntent (mbPersonId, _merchantId) bookingId mbIsMockPayment = do
  (booking, fee) <- validateAndSync mbPersonId bookingId
  when (booking.status `elem` DRB.terminalBookingStatus) $
    throwError $ RideInvalidStatus $ "Booking " <> booking.id.getId <> " is " <> show booking.status
  charge <- Deposit.chargeFor booking >>= fromMaybeM (InvalidRequest "Booking has no booking deposit charge")
  (result, available) <- BeforeConfirm.topUp booking charge (fromMaybe False mbIsMockPayment)
  (feeStatus, sdkPayload) <- case result of
    BeforeConfirm.CoveredByBalance -> do
      BeforeConfirm.resumeIfWithheld booking
      pure (API.COVERED, Nothing)
    BeforeConfirm.OrderReady resp -> pure (API.PAYABLE, Just resp)
    BeforeConfirm.OrderProcessing -> pure (API.PROCESSING, Nothing)
    BeforeConfirm.OrderUnavailable -> pure (API.RETRY, Nothing)
    BeforeConfirm.PayWindowClosed -> throwError $ InvalidRequest "The payment window for this booking has closed"
  pure
    API.BookingDepositPaymentResp
      { requiredAmount = fee,
        availableBalance = available,
        feeStatus = feeStatus,
        sdkPayload = sdkPayload
      }

-- | The rider asks for their deposit back once the booking has ended.
postBookingDepositRefund ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id DRB.Booking ->
    Environment.Flow API.BookingDepositStatusResp
  )
postBookingDepositRefund (mbPersonId, merchantId) bookingId = do
  (booking, _fee) <- validateAndSync mbPersonId bookingId
  unless (booking.status `elem` DRB.terminalBookingStatus) $
    throwError (InvalidRequest $ "Booking is still in status " <> show booking.status <> "; the booking fee can be refunded only after the booking ends")
  mbCharge <- Charge.findForBooking booking RC.BookingDeposit
  forfeited <- maybe (pure False) (fmap (.settled) . Charge.holdStateOf) mbCharge
  when forfeited $
    throwError (InvalidRequest "Booking fee was forfeited; nothing to refund")
  Charge.unwind booking
  getBookingDepositStatus (mbPersonId, merchantId) bookingId
