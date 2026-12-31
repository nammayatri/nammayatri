{-
  SharedLogic.RiderPayment.Dues

  What the rider owes, and how it is cleared. Dues are the negative part of the rider's wallet
  balance and nothing else (SharedLogic.RiderPayment.Wallet): a settled hold the wallet could not
  cover left it there. This module is the rider-facing side of that number:

    duesView         the negative balance itemised by the debits that make it up and their rides
    clearDues        a top-up of exactly the negative balance: a card on file is authorized and
                     captured here, a pay-now order is handed to the app
    guardNewRide     what select checks: a fare still waiting on its settle job is collected first,
                     then dues block the rider when the wallet class enforces its minimum
    afterWalletCredited  a credit landed (dues cleared, a top-up refunded back): the most recent
                     ride's unpaid fare is paid now, a cancellation fee that went due is told settled

  Nothing here posts a hold or a settlement; the purposes do that through the Charge verbs.
-}
module SharedLogic.RiderPayment.Dues
  ( duesView,
    clearDues,
    duesOrderRef,
    isDuesOrderRef,
    guardNewRide,
    afterWalletCredited,
    onWalletTopUpCharged,
  )
where

import qualified API.Types.UI.RidePayment as APIRidePayment
import Data.List (nub)
import qualified Data.Text as T
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Environment (Flow)
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Payment.Domain.Action as Fields
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.Purpose.Cancellation as Cancellation
import qualified SharedLogic.RiderPayment.Purpose.RideFare as RideFare
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

-- | The rider's dues as the app shows them: the negative wallet balance, itemised by the debits that
--   make it up and the rides they came from.
duesView :: (FinanceBeamFlow.BeamFlow m r) => DP.Person -> m APIRidePayment.GetDueAmountResp
duesView person = do
  breakdown <- Wallet.duesBreakdown person.merchantId person.merchantOperatingCityId person.id
  let byRef refType = sum [amt | (r, amt) <- breakdown.byReferenceType, r == refType]
      perRide rideId =
        APIRidePayment.DueAmountRide
          { rideId = Id rideId,
            amount = sum [amt | (_, amt, r) <- breakdown.items, r == rideId],
            items = [APIRidePayment.DueItem {reference = refType, amount = amt} | (refType, amt, r) <- breakdown.items, r == rideId]
          }
  pure
    APIRidePayment.GetDueAmountResp
      { rides = map perRide breakdown.referenceIds,
        totalDueAmount = breakdown.total,
        rideFareDue = byRef RidePaymentFinance.ridePaymentRefRideFare,
        gstDue = sum (map (byRef . RidePaymentFinance.ridePaymentRefGST) RidePaymentFinance.taxRegimes),
        tollFareDue = byRef RidePaymentFinance.ridePaymentRefTollFare,
        tollVatDue = sum (map (byRef . RidePaymentFinance.ridePaymentRefTollVAT) RidePaymentFinance.taxRegimes),
        platformFeeDue = byRef RidePaymentFinance.ridePaymentRefPlatformFee,
        currency = breakdown.currency
      }

-- | Clear the dues: a top-up of exactly the negative balance. With a card on file the intent is
--   authorized and captured here; with pay-now the order is returned for the app to show.
clearDues :: DP.Person -> Maybe Payment.PaymentMethodId -> Bool -> Flow APIRidePayment.ClearDuesResp
clearDues person mbPaymentMethodId isMockPayment =
  -- the wallet account lock: the credit below and any hold on the wallet are serialised by the kernel
  Wallet.withRiderWalletLock person.merchantId person.id $ do
    owed <- Wallet.dues person.merchantId person.merchantOperatingCityId person.id
    when (owed <= 0) $ throwError $ InvalidRequest "No pending dues to clear"
    -- the rides whose fees make up the dues, read before the credit wipes the negative balance:
    -- every one of them is cleared below, not only the most recent ride
    dueRideIds <- map Id . (.referenceIds) <$> Wallet.duesBreakdown person.merchantId person.merchantOperatingCityId person.id
    mbLatest <- QRide.findMostRecentRideForRider person.id
    (ride, booking) <- mbLatest & fromMaybeM (InvalidRequest "No ride found for the dues")
    mbMerchant <- CQM.findById booking.merchantId
    policy <- RideFare.policyFor mbMerchant booking
    let currency = booking.estimatedFare.currency
        failure msg = APIRidePayment.ClearDuesResp {orderId = Nothing, status = APIRidePayment.FAILED, amountCleared = 0, currency, ridesCleared = [], errorMessage = Just msg, sdkPayload = Nothing}
    case policy.topUpShape of
      RC.CardIntent -> do
        whenJust mbPaymentMethodId $ SPayment.updateDefaultPersonPaymentMethodId person
        driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
        let appFee = fromMaybe 0 ride.commission + SPayment.paymentChargeForAppFee ride.paymentCharge ride.paymentChargeBearer
            duesRef = Id (duesOrderRef person.id) :: Id DRide.Ride
            req =
              TopUp.CardIntentReq
                { amount = owed,
                  discountAmount = 0,
                  offerId = Nothing,
                  applicationFeeAmount = appFee,
                  currency,
                  driverAccountId,
                  rideRef = duesRef,
                  existingOrderId = Nothing,
                  -- never route dues through the ride's connected account
                  platformOnly = True
                }
        eitherIntent <- withTryCatch "clearDues:authorize" $ TopUp.authorizeCardIntent booking person req
        case eitherIntent of
          Left err -> do
            logError $ "clear dues: intent create failed for rider " <> person.id.getId <> ": " <> show err
            pure $ failure (userMessage (show err))
          Right Nothing -> pure $ failure "Payment order expired, please try again."
          Right (Just resp) -> do
            captured <- withTryCatch "clearDues:capture" $ TopUp.captureIntoWallet (Wallet.withRiderWalletLock person.merchantId person.id) booking person resp ride.id
            case captured of
              Right True -> do
                afterWalletCredited person dueRideIds
                pure APIRidePayment.ClearDuesResp {orderId = Just resp.orderId, status = APIRidePayment.SUCCESS, amountCleared = owed, currency, ridesCleared = nub (ride.id : dueRideIds), errorMessage = Nothing, sdkPayload = Nothing}
              Right False -> pure $ failure "Payment failed. Please try again."
              Left err -> pure $ failure (userMessage (show err))
      RC.PayNowOrder -> do
        outcome <-
          TopUp.mintPayNowOrder
            TopUp.PayNowRequest
              { rider = person,
                merchantId = booking.merchantId,
                merchantOperatingCityId = booking.merchantOperatingCityId,
                currency,
                purpose = RC.RideFare,
                paymentInstrument = booking.paymentInstrument,
                dashboardAgentId = Nothing,
                chargeRef = duesOrderRef person.id,
                amount = owed,
                isMockPayment,
                payWindowDeadline = Nothing,
                orderExpiryMinutes = policy.orderExpiryMinutes
              }
        case outcome of
          TopUp.PayNowReady orderResp -> pure APIRidePayment.ClearDuesResp {orderId = Nothing, status = APIRidePayment.PAYABLE, amountCleared = 0, currency, ridesCleared = [], errorMessage = Nothing, sdkPayload = Just orderResp}
          TopUp.PayNowInFlight -> pure APIRidePayment.ClearDuesResp {orderId = Nothing, status = APIRidePayment.PAYABLE, amountCleared = 0, currency, ridesCleared = [], errorMessage = Nothing, sdkPayload = Nothing}
          _ -> pure $ failure "Payment failed. Please try again."
  where
    userMessage errMsg
      | "insufficient" `T.isInfixOf` T.toLower errMsg = "Payment failed due to insufficient funds. Please check your payment method."
      | "declined" `T.isInfixOf` T.toLower errMsg = "Payment was declined by your bank. Please try a different payment method."
      | "expired" `T.isInfixOf` T.toLower errMsg = "Payment method has expired. Please update your payment method."
      | "invalid" `T.isInfixOf` T.toLower errMsg = "Invalid payment method. Please check your payment details."
      | "timeout" `T.isInfixOf` T.toLower errMsg = "Payment request timed out. Please try again."
      | "network" `T.isInfixOf` T.toLower errMsg = "Network error occurred. Please check your connection and try again."
      | otherwise = "Payment failed. Please try again or contact support if the issue persists."

-- | The domain entity a dues top-up order (or intent) is stamped with: the rider, not a ride. The
--   webhook tells a dues order from a ride intent by this prefix.
duesOrderRef :: Id DP.Person -> Text
duesOrderRef riderId = "dues:" <> riderId.getId

isDuesOrderRef :: Text -> Bool
isDuesOrderRef = T.isPrefixOf "dues:"

-- | A wallet credit landed (dues cleared, a top-up refunded back): the rider's most recent ride, if
--   its fare was left unpaid, is paid now; a cancellation fee that went due is told settled to the BPP.
afterWalletCredited :: (RideFare.FareFlow m r c) => DP.Person -> [Id DRide.Ride] -> m ()
afterWalletCredited person dueRideIds = do
  owed <- Wallet.dues person.merchantId person.merchantOperatingCityId person.id
  when (owed <= 0) $ do
    mbLatest <- QRide.findMostRecentRideForRider person.id
    whenJust mbLatest $ \(latest, _booking) -> do
      -- the join above reads the replica directly; the fee/payment status columns were just written
      -- through KV, so the row is read back through it before deciding what the credit settles
      ride <- fromMaybe latest <$> QRide.findById latest.id
      settled ride
    -- a rider may owe for more than one ride (a city whose wallet class lets the balance stay
    -- negative between rides): every ride the dues were made of is told it is paid, not only the
    -- most recent one
    forM_ (filter (\rid -> Just rid /= ((.id) . fst <$> mbLatest)) (nub dueRideIds)) $ \rid ->
      QRide.findById rid >>= mapM_ settled
  where
    settled ride = do
      when (ride.paymentStatus == DRide.Failed) $ do
        QRide.markPaymentStatus DRide.Completed ride.id
        SPayment.notifyBppPaymentStatus True ride.id
      Cancellation.onDuesCleared person ride

-- | Select: a fare still waiting on its settle job is collected first, then a rider with dues cannot
--   book when the wallet class enforces its minimum (Wallet.duesBlock).
guardNewRide :: (RideFare.FareFlow m r c) => DP.Person -> m ()
guardNewRide person = do
  mbLatest <- QRide.findMostRecentRideForRider person.id
  whenJust mbLatest $ \(ride, booking) ->
    Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey ride.id.getId) 10 20 50000 $ do
      blockOnDues
      -- a completed ride whose settle job has not run yet: collect it now rather than let two rides pile up
      pendingEntries <- RidePaymentFinance.findPendingRidePaymentEntries ride.id.getId
      when (ride.status == DRide.COMPLETED && ride.onlinePayment && not (null pendingEntries)) $ do
        paid <- RideFare.executeSettle ride booking person
        unless paid blockOnDues
  where
    blockOnDues =
      Wallet.duesBlock person.merchantId person.merchantOperatingCityId person.id >>= \case
        Just owed -> do
          logError $ "blocking new ride: rider " <> person.id.getId <> " owes " <> show owed
          throwError $ InvalidRequest "You have pending dues from a previous ride. Please clear your dues before booking a new ride."
        Nothing -> pure ()

-- | A pay-now wallet top-up order (dues) is CHARGED: credit and run the after-credit hooks.
onWalletTopUpCharged :: (RideFare.FareFlow m r c) => DOrder.PaymentOrder -> m ()
onWalletTopUpCharged order = do
  let riderId = cast @DPayment.Person @DP.Person order.personId
  person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  mocId <- maybe (pure person.merchantOperatingCityId) (pure . cast) order.merchantOperatingCityId
  dueRideIds <- map Id . (.referenceIds) <$> Wallet.duesBreakdown person.merchantId mocId person.id
  Wallet.withRiderWalletLock person.merchantId person.id $ TopUp.creditCharged person.id (cast order.merchantId) mocId order
  afterWalletCredited person dueRideIds
