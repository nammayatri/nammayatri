{-
  SharedLogic.RiderPayment.Purpose.Deposit

  The booking deposit: a refundable stake a rider puts down on a scheduled ride, held BEFORE the
  Beckn confirm leaves (SharedLogic.RiderPayment.BeforeConfirm runs that lifecycle for every purpose
  timed so) and given back when the booking ends (SharedLogic.RiderPayment.Charge.unwind: on a
  completed ride the deposit is the one Charge returned). Only a fee-bearing cancellation keeps it:
  'forfeit' settles it before the unwind, and the caller nets what was kept off the fee. What is here
  is the deposit's own: the amount the BPP is told it holds, the app's view of it, and the forfeit.
-}
module SharedLogic.RiderPayment.Purpose.Deposit
  ( chargeFor,
    securedAmount,
    statusResponse,
    withBookingDeposit,
    forfeit,
  )
where

import qualified API.Types.UI.BookingDeposit as API
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Booking.API as SRB
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.RefundRequest as DRefundRequest
import Environment (Flow)
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Utils.Common
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Payment.Domain.Types.PaymentOrder as Fields
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Tools.Fields as Fields

chargeFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m (Maybe Charge)
chargeFor booking = Charge.findForBooking booking RC.BookingDeposit

-- | The deposit the BAP actually holds for this booking (what the confirm tells the BPP).
securedAmount :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m (Maybe HighPrecMoney)
securedAmount booking = case booking.bookingDepositAmount of
  Nothing -> pure Nothing
  Just amount -> do
    holds <- Wallet.findHolds Charge.depositHoldRefType booking.id.getId
    pure $ if null holds then Nothing else Just amount

-- | What the app shows for the deposit, from the ledger (the Charge's holds), the latest order and the
--   refund requests of its orders. Read-only: the endpoint resumes a withheld confirm on COVERED.
statusResponse :: (Charge.ChargeFlow m r) => DRB.Booking -> HighPrecMoney -> m API.BookingDepositStatusResp
statusResponse booking fee = do
  mbCharge <- chargeFor booking
  holdState <- maybe (pure (Charge.HoldState False [])) Charge.holdStateOf mbCharge
  orders <- maybe (pure []) (Charge.ordersOf booking) mbCharge
  refundReqs <- concat <$> mapM (QRefundRequest.findAllByOrderId . Just . (.id)) orders
  let refundStates = [r.status | r <- refundReqs, r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT]
      refundInProgress = DRefundRequest.APPROVED `elem` refundStates
      refundFailed = DRefundRequest.FAILED `elem` refundStates
      refunded = DRefundRequest.REFUNDED `elem` refundStates
  available <- Wallet.availableBalance booking.merchantId booking.merchantOperatingCityId booking.riderId
  if holdState.settled || booking.status `elem` DRB.terminalBookingStatus || refundInProgress || refundFailed
    then do
      let st
            | holdState.settled = API.FORFEITED
            | refunded = API.REFUNDED
            | refundFailed = API.REFUND_FAILED
            | refundInProgress = API.REFUND_IN_PROGRESS
            | not (null orders) && any ((== Payment.CHARGED) . (.status)) orders = API.REFUND_IN_PROGRESS
            | otherwise = API.REFUNDED
      pure (mkResp available st)
    else do
      res <- withTryCatch "deposit:liveStatus" (liveStatus holdState (listToMaybe orders))
      case res of
        Right st -> pure (mkResp available st)
        Left err -> do
          logError $ "booking deposit live status failed for " <> booking.id.getId <> "; returning RETRY: " <> show err
          pure (mkResp 0 API.RETRY)
  where
    mkResp available st = API.BookingDepositStatusResp {requiredAmount = fee, availableBalance = available, feeStatus = st}
    liveStatus holdState mbLatestOrder
      -- a held deposit on a withheld booking is the caller's cue to resume the confirm
      | not (null holdState.pending) = pure API.COVERED
      | otherwise = do
        let (inFlight, attemptFailed) = TopUp.attemptVerdict mbLatestOrder
        pure $
          if inFlight
            then API.PROCESSING
            else if attemptFailed then API.FAILED else API.PAYABLE

-- | The deposit block of a booking API entity. Reallocated and rescheduled bookings are skipped: the
--   rekey moved their Charge to the new booking.
withBookingDeposit :: DRB.Booking -> SRB.BookingAPIEntity -> Flow SRB.BookingAPIEntity
withBookingDeposit booking entity = case booking.bookingDepositAmount of
  Just amount | booking.status `notElem` DRB.replacedBookingStatuses -> do
    mbCharge <- chargeFor booking
    holdState <- maybe (pure (Charge.HoldState False [])) Charge.holdStateOf mbCharge
    everHeld <- not . null <$> Ledger.getEntriesByReference Charge.depositHoldRefType booking.id.getId
    orders <- maybe (pure []) (Charge.ordersOf booking) mbCharge
    refundReqs <- concatMap (filter (\r -> r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT)) <$> mapM (QRefundRequest.findAllByOrderId . Just . (.id)) orders
    let refundStates = map (.status) refundReqs
        isLive = booking.status `notElem` DRB.terminalBookingStatus && null holdState.pending && not holdState.settled
        (inFlight, attemptFailed) = if isLive then TopUp.attemptVerdict (listToMaybe orders) else (False, False)
        displayStatus
          | holdState.settled = API.FORFEITED
          | booking.status `elem` DRB.terminalBookingStatus =
            if DRefundRequest.FAILED `elem` refundStates
              then API.REFUND_FAILED
              else
                if DRefundRequest.APPROVED `elem` refundStates
                  then API.REFUND_IN_PROGRESS
                  else
                    if DRefundRequest.REFUNDED `elem` refundStates
                      then API.REFUNDED
                      else if everHeld then API.RETURNED_TO_WALLET else API.NOT_PAID
          | not (null holdState.pending) = API.COVERED
          | inFlight = API.PROCESSING
          | attemptFailed = API.FAILED
          | otherwise = API.PAYABLE
    refunds <- concat <$> mapM (\o -> QOrder.findById o.id >>= SRB.getOrderRefunds) [o | o <- orders, Just o.id `elem` map (.orderId) refundReqs]
    pure entity {SRB.bookingDeposit = Just (SRB.BookingDepositInfo amount displayStatus refunds)}
  _ -> pure entity

-- | A fee-bearing cancellation keeps the deposit: a held deposit settles into platform revenue.
--   Returns what was kept (nothing when nothing was held: an unfunded deposit is returned with the
--   booking's other Charges). Runs before 'Charge.unwind', which then skips the settled deposit.
forfeit :: (Charge.ChargeFlow m r) => DRB.Booking -> m HighPrecMoney
forfeit booking =
  chargeFor booking >>= \case
    Nothing -> pure 0
    Just charge -> do
      status <- Charge.currentStatus booking charge
      if status /= Charge.HeldNow
        then 0 <$ logInfo ("booking deposit of " <> booking.id.getId <> " is " <> show status <> "; nothing to forfeit")
        else Charge.settle charge booking "booking deposit forfeited"
