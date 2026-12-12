{-
  SharedLogic.RiderPayment.WithheldConfirm

  A booking whose Charge must be funded BeforeConfirm (a booking deposit, a booth prepay) does not
  send its Beckn confirm from on_init; it is withheld until the money lands. This module is the one
  place the withheld confirm is claimed and sent, shared by both purposes and by every path that can
  trigger it (the webhook, the status poll, the expiry job, the deposit endpoints).

  Exactly one confirm per booking: a Redis claim ('claim') is taken before the call and released only
  if the call fails, so a concurrent trigger finds the claim and does nothing. The claim key keeps its
  deposit-era name so a rolling deploy keeps excluding older pods.
-}
module SharedLogic.RiderPayment.WithheldConfirm
  ( SendFlow,
    withFulfilLock,
    whenWithFulfilLock,
    isTriggered,
    claim,
    releaseClaim,
    send,
    resume,
    confirmFromOrder,
  )
where

import qualified Beckn.ACL.Confirm as ACL
import qualified Domain.Action.Beckn.OnInit as DOnInit
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingStatus as SRB
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonFlowStatus as DPFS
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.Queries.Booking as QRideB
import Tools.Error
import Tools.Metrics (HasBAPMetrics)

fulfilLockKey, triggeredKey :: Id DRB.Booking -> Text
fulfilLockKey bookingId = "BookingDeposit:Fulfil:" <> bookingId.getId
triggeredKey bookingId = "BookingDeposit:FulfilTriggered:" <> bookingId.getId

-- | Serialises "a payment landed, decide what to do" per booking across the API server and the
--   scheduler. Only the lock calls are cross-app: the work inside keeps the app prefix KV needs.
withFulfilLock :: (Redis.HedisFlow m r, MonadMask m, MonadFlow m) => Id DRB.Booking -> m a -> m a
withFulfilLock bookingId =
  Redis.withWaitAndLockMasterCloudCrossAppRedis "withheldConfirm" "waitForFulfilLock" (fulfilLockKey bookingId) 60 10000

-- | Non-waiting variant for resumers: skip when another holder is active.
whenWithFulfilLock :: (Redis.HedisFlow m r, MonadMask m, MonadFlow m) => Id DRB.Booking -> m a -> m (Either () a)
whenWithFulfilLock bookingId action = do
  let key = fulfilLockKey bookingId
  locked <- Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.tryLockRedis key 60
  if locked
    then Right <$> finally action (Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.unlockRedis key)
    else pure (Left ())

isTriggered :: (CacheFlow m r) => Id DRB.Booking -> m Bool
isTriggered bookingId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis $ (== Just "1") <$> Redis.get @Text (triggeredKey bookingId)

-- | True for the one caller that may send the confirm.
claim :: (CacheFlow m r) => Id DRB.Booking -> m Bool
claim bookingId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.setNxExpire (triggeredKey bookingId) 86400 ("1" :: Text)

releaseClaim :: (CacheFlow m r) => Id DRB.Booking -> m ()
releaseClaim bookingId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis . void $ Redis.del (triggeredKey bookingId)

type SendFlow m r c =
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    MonadMask m,
    HasBAPMetrics m r,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r
  )

-- | Send a claimed confirm. On failure the claim is released so the next trigger retries.
send :: (SendFlow m r c) => Id DRB.Booking -> Id DP.Person -> m ()
send bookingId riderId = do
  res <- withTryCatch "withheldConfirm:send" $ do
    onInitRes <- DOnInit.buildOnInitResFromBooking bookingId
    confirmReq <- ACL.buildConfirmReqV2 onInitRes
    void . withShortRetry $ CallBPP.confirmV2 onInitRes.bppUrl confirmReq onInitRes.merchant.id
  case res of
    Left err -> do
      releaseClaim bookingId
      throwM err
    Right () ->
      -- Clear the fee-wait flow status only if it is still OURS: the status is one key per rider and a
      -- confirm landing late, after the rider abandoned this booking and started a new search, must
      -- not wipe that search's WAITING_FOR_DRIVER_OFFERS.
      QPFS.getStatus riderId >>= \case
        Just DPFS.WAITING_FOR_BOOKING_FEE_PAYMENT {bookingId = feeBookingId}
          | feeBookingId == bookingId -> QPFS.clearCache riderId
        _ -> pure ()

-- | Send the withheld confirm of a booking whose Charge is now funded. Idempotent: a booking already
--   confirmed, already claimed, or whose on_init has not been processed yet is left alone.
resume :: (SendFlow m r c) => Id DRB.Booking -> m ()
resume bookingId = do
  result <- whenWithFulfilLock bookingId $ do
    alreadyTriggered <- isTriggered bookingId
    if alreadyTriggered
      then pure Nothing
      else do
        booking <- QRideB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
        if booking.status /= SRB.NEW
          then Nothing <$ logInfo ("withheld confirm: booking " <> bookingId.getId <> " already " <> show booking.status <> "; not resuming")
          else case booking.bppBookingId of
            Nothing -> Nothing <$ logError ("withheld confirm for " <> bookingId.getId <> " deferred: on_init not yet processed")
            Just _ -> do
              claimed <- claim bookingId
              pure (if claimed then Just booking.riderId else Nothing)
  case result of
    Left () -> logInfo $ "withheld confirm for " <> bookingId.getId <> " skipped: another resumer holds the lock"
    Right mbRider -> whenJust mbRider $ send bookingId

-- | The webhook landing of a prepaid booking order (booth prepay): confirm the booking the order names.
confirmFromOrder :: (SendFlow m r c) => DOrder.PaymentOrder -> m (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
confirmFromOrder order = do
  bookingIdText <- order.domainEntityId & fromMaybeM (InvalidRequest "RideBooking order has no domainEntityId")
  resume (Id bookingIdText)
  pure (DPayment.FulfillmentSucceeded, Just bookingIdText, Nothing)
