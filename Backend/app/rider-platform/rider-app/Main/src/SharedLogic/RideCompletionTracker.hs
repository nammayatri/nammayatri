-- | Remembers, in Redis, that the BPP told us a ride is completed until our side has completed it too.
--
-- The rider app ACKs RIDE_COMPLETED before processing it, so the BPP never resends it. When a step of
-- 'Domain.Action.Beckn.Common.rideCompletedReqHandler' throws, the ride stays INPROGRESS here while it is COMPLETED on
-- the driver side. The record is written before the handler's first step and deleted once the booking and the ride are
-- both written COMPLETED, so a record still there (see 'isStuck') is a ride to sync.
--
-- Every event is logged under the tag RideCompletion with the booking, ride, merchant, city, source and step, and
-- counted in ride_completion_count (which has no booking or ride label, as that would add a series per ride).
module SharedLogic.RideCompletionTracker
  ( CompletionState (..),
    CompletionRecord (..),
    CompletionSource (..),
    CompletionTracker (..),
    isStuck,
    recordTtl,
    completionSource,
    getCompletionRecord,
    findStuckCompletions,
    trackRideCompletion,
    claimSync,
    markSyncRequested,
    logSyncStarted,
    logSyncRequestFailed,
  )
where

import qualified Data.Aeson as A
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Ride as DRide
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Tools.Metrics.BAPMetrics (HasBAPMetrics, incrementRideCompletionCounter)

data CompletionState
  = -- | The handler is running, or its server went away while it was.
    PROCESSING
  | -- | A step threw before the ride was written COMPLETED.
    FAILED
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

data CompletionRecord = CompletionRecord
  { rideId :: Id DRide.Ride,
    state :: CompletionState,
    -- | When the BPP's first ride-completed message for the booking was taken up.
    receivedAt :: UTCTime,
    -- | When the handler last started.
    startedAt :: UTCTime,
    failedStep :: Maybe Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

-- | What made the handler run.
data CompletionSource
  = -- | The BPP's own ride-completed message.
    NORMAL
  | -- | A sync started by the flowStatus API.
    FLOW_STATUS
  | -- | A sync started by the booking status and booking list APIs, for a ride well past its estimated end.
    BOOKING_STATUS
  | -- | The dashboard's ride sync API, which the ride sync cron calls too.
    SYNC_API
  | -- | Any other resend (e.g. the driver side's ride sync).
    OTHER
  deriving (Generic, Show, Read, Eq, FromJSON, ToJSON)

-- | What the handler reports as it goes.
data CompletionTracker m = CompletionTracker
  { -- | Names the step that starts here; a failure is reported under the last name given.
    atStep :: Text -> m (),
    -- | The booking and the ride are both written COMPLETED.
    markCompleted :: m ()
  }

-- | A record in PROCESSING is left alone for this long: the handler is normally still running.
processingGraceSeconds :: NominalDiffTime
processingGraceSeconds = 120

-- | Automatic syncs of one booking are at least this far apart.
syncGapSeconds :: Int
syncGapSeconds = 300

recordTtlSeconds :: Int
recordTtlSeconds = 7 * 86400

isStuck :: UTCTime -> CompletionRecord -> Bool
isStuck now record = record.state == FAILED || diffUTCTime now record.startedAt > processingGraceSeconds

-- | The seconds left of the 7 days since the first message, so retries don't keep a record alive for good.
recordTtl :: UTCTime -> CompletionRecord -> Int
recordTtl now record = max 60 $ recordTtlSeconds - floor (diffUTCTime now record.receivedAt)

-- | Which source a handler run belongs to, from whether it answers a sync of ours, the last sync requested for the
-- booking, and the record it found.
completionSource :: Bool -> Maybe CompletionSource -> Maybe CompletionRecord -> CompletionSource
completionSource isSyncReply mbRequestedBy mbRecord
  | isSyncReply = fromMaybe OTHER mbRequestedBy
  | ((.state) <$> mbRecord) == Just FAILED = OTHER
  | otherwise = NORMAL

mkRecordKey :: Id DRB.Booking -> Text
mkRecordKey bookingId = "RideCompletion:Pending:" <> bookingId.getId

-- | Holds the source of the last sync requested for the booking, for 'syncGapSeconds'.
mkSyncKey :: Id DRB.Booking -> Text
mkSyncKey bookingId = "RideCompletion:SyncRequestedBy:" <> bookingId.getId

-- | The city's bookings that have a record, scored by when their first ride-completed message was taken up.
mkPendingListKey :: Id DMOC.MerchantOperatingCity -> Text
mkPendingListKey cityId = "RideCompletion:PendingList:" <> cityId.getId

getCompletionRecord :: CacheFlow m r => Id DRB.Booking -> m (Maybe CompletionRecord)
getCompletionRecord bookingId = Redis.safeGet (mkRecordKey bookingId)

saveRecord :: CacheFlow m r => Id DRB.Booking -> UTCTime -> CompletionRecord -> m ()
saveRecord bookingId now record =
  Redis.runInMultiCloudRedisWrite $ Redis.setExp (mkRecordKey bookingId) record (recordTtl now record)

addToPendingList :: CacheFlow m r => DRB.Booking -> CompletionRecord -> m ()
addToPendingList booking record = Redis.runInMultiCloudRedisWrite $ do
  let key = mkPendingListKey booking.merchantOperatingCityId
  Redis.zAdd key [(toScore record.receivedAt, booking.id.getId)]
  Redis.expire key recordTtlSeconds

-- | zRem' and not zRem: it encodes the member the way zAdd did.
removeFromPendingList :: CacheFlow m r => Id DMOC.MerchantOperatingCity -> Id DRB.Booking -> m ()
removeFromPendingList cityId bookingId = Redis.runInMultiCloudRedisWrite $ Redis.zRem' (mkPendingListKey cityId) [bookingId.getId]

toScore :: UTCTime -> Double
toScore = realToFrac . utcTimeToPOSIXSeconds

-- | The city's stuck ride completions, oldest first. Bookings left in the list without a record are dropped from it.
findStuckCompletions :: CacheFlow m r => Id DMOC.MerchantOperatingCity -> m [(Id DRB.Booking, CompletionRecord)]
findStuckCompletions cityId = do
  now <- getCurrentTime
  members <- Redis.zRangeByScore (mkPendingListKey cityId) 0 (toScore now)
  let bookingIds = Id <$> mapMaybe A.decodeStrict members
  records <- forM bookingIds $ \bookingId -> do
    mbRecord <- getCompletionRecord bookingId
    when (isNothing mbRecord) $ safely "pruneList" $ removeFromPendingList cityId bookingId
    pure $ (bookingId,) <$> mbRecord
  pure . filter (isStuck now . snd) $ catMaybes records

-- | True when no sync of the booking was requested in the last 'syncGapSeconds'; the caller must then start one.
claimSync :: CacheFlow m r => CompletionSource -> Id DRB.Booking -> m Bool
claimSync source bookingId = Redis.runInMultiCloudRedisWrite $ Redis.setNxExpire (mkSyncKey bookingId) syncGapSeconds source

-- | A sync asked for by hand always goes ahead; the automatic ones then wait out the gap.
markSyncRequested :: CacheFlow m r => CompletionSource -> Id DRB.Booking -> m ()
markSyncRequested source bookingId =
  safely "markSyncRequested" . Redis.runInMultiCloudRedisWrite $ Redis.setExp (mkSyncKey bookingId) source syncGapSeconds

-- | Runs the ride-completed handler with its progress recorded. An exception is rethrown as it was: this changes what is
-- known about a failure, not what the failure does.
trackRideCompletion ::
  (CacheFlow m r, HasBAPMetrics m r) =>
  -- | The run answers a sync of ours.
  Bool ->
  DRB.Booking ->
  DRide.Ride ->
  (CompletionTracker m -> m ()) ->
  m ()
trackRideCompletion isSyncReply booking ride action = do
  now <- getCurrentTime
  mbRecord <- join <$> orNothing "getRecord" (getCompletionRecord booking.id)
  mbRequestedBy <- if isSyncReply then join <$> orNothing "getSyncSource" (Redis.safeGet $ mkSyncKey booking.id) else pure Nothing
  let source = completionSource isSyncReply mbRequestedBy mbRecord
      record = CompletionRecord {rideId = ride.id, state = PROCESSING, receivedAt = maybe now (.receivedAt) mbRecord, startedAt = now, failedStep = mbRecord >>= (.failedStep)}
  safely "saveRecord" $ do
    saveRecord booking.id now record
    addToPendingList booking record
  report booking (Just ride.id) "received" source "none" Nothing
  stepRef <- liftIO $ newIORef "start"
  completedRef <- liftIO $ newIORef False
  let tracker =
        CompletionTracker
          { atStep = liftIO . writeIORef stepRef,
            markCompleted = do
              liftIO $ writeIORef completedRef True
              safely "deleteRecord" $ do
                Redis.runInMultiCloudRedisWrite $ Redis.del (mkRecordKey booking.id)
                removeFromPendingList booking.merchantOperatingCityId booking.id
              report booking (Just ride.id) "completed" source "none" Nothing
          }
  withTryCatch "rideCompletedReqHandler" (action tracker) >>= \case
    Right () -> pure ()
    Left err -> do
      step <- liftIO $ readIORef stepRef
      completed <- liftIO $ readIORef completedRef
      if completed
        then report booking (Just ride.id) "failed_after_completion" source step (Just $ show err)
        else do
          failedAt <- getCurrentTime
          safely "saveFailure" $ saveRecord booking.id failedAt record {state = FAILED, failedStep = Just step}
          report booking (Just ride.id) "failed" source step (Just $ show err)
      throwM err

logSyncStarted :: (CacheFlow m r, HasBAPMetrics m r) => CompletionSource -> DRB.Booking -> Maybe CompletionRecord -> m ()
logSyncStarted source booking mbRecord =
  report booking Nothing "sync_started" source (fromMaybe "none" $ mbRecord >>= (.failedStep)) Nothing

-- | The status request never reached the BPP, so the handler will not run for this sync.
logSyncRequestFailed :: (CacheFlow m r, HasBAPMetrics m r) => CompletionSource -> DRB.Booking -> SomeException -> m ()
logSyncRequestFailed source booking err = report booking Nothing "sync_request_failed" source "status_request" (Just $ show err)

report :: (CacheFlow m r, HasBAPMetrics m r) => DRB.Booking -> Maybe (Id DRide.Ride) -> Text -> CompletionSource -> Text -> Maybe Text -> m ()
report booking mbRideId event source step mbError = do
  let line =
        "event=" <> event
          <> " source="
          <> show source
          <> " step="
          <> step
          <> " bookingId="
          <> booking.id.getId
          <> maybe "" (\rideId -> " rideId=" <> rideId.getId) mbRideId
          <> " merchantId="
          <> booking.merchantId.getId
          <> " merchantOperatingCityId="
          <> booking.merchantOperatingCityId.getId
          <> maybe "" (" error=" <>) mbError
  if isJust mbError then logTagError "RideCompletion" line else logTagInfo "RideCompletion" line
  incrementRideCompletionCounter booking.merchantId.getId booking.merchantOperatingCityId.getId event (show source) step

-- | Redis being down must not fail the ride's completion.
safely :: CacheFlow m r => Text -> m () -> m ()
safely name = void . orNothing name

orNothing :: CacheFlow m r => Text -> m a -> m (Maybe a)
orNothing name action = either (const Nothing) Just <$> withTryCatch ("RideCompletionTracker:" <> name) action
