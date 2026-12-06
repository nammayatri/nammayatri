module SharedLogic.SharedCab.Booking
  ( withBookingLock,
    shared,
    bookingSeats,
    partySizes,
    partyMap,
    partyOf,
    stopAddresses,
  )
where

import qualified Data.Aeson as A
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import qualified Database.Redis as RawRedis
import qualified Domain.Types.FRFSQuoteCategory as Fields
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicket
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.StationsExtraInformation as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeRedis)
import SharedLogic.SharedCab.LegState (seatsHeld)
import qualified Storage.CachedQueries.StationsExtraInformation as CQStationsExtraInformation
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import System.Random (randomRIO)
import Tools.Error (RedisLockError (..))

-- | The stops' addresses from the city's station information (cached); a stop without one is left out.
stopAddresses :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => Id DMOC.MerchantOperatingCity -> [Text] -> m (Map.Map Text Text)
stopAddresses cityId codes =
  Map.fromList . mapMaybe (\info -> (,) info.stationId <$> info.address) <$> CQStationsExtraInformation.getBystationIdsAndCity codes cityId

withBookingLock :: (Redis.HedisFlow m r, MonadFlow m, MonadMask m) => Id DFRFSTicketBooking.FRFSTicketBooking -> m a -> m a
withBookingLock bookingId = withOwnedLock "waitForBookingLock" (bookingLockKey bookingId) bookingLockTtlSec 10000

-- | A cancel holds the booking lock across the BPP cancel and the payment status call: the lock must outlive them.
bookingLockTtlSec :: Int
bookingLockTtlSec = 30

-- | A booking holds its whole party's seats while any of its ticket rows is still held (one group ticket or one per rider).
bookingSeats :: Int -> [DFRFSTicket.FRFSTicketStatus] -> Int
bookingSeats party statuses = if seatsHeld statuses > 0 then max 1 party else 0

partySizes :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => [DFRFSTicketBooking.FRFSTicketBooking] -> m (Map.Map Text Int)
partySizes bookings
  | null bookings = pure Map.empty
  | otherwise = do
    categories <- QFRFSQuoteCategory.findAllByQuoteIds (map (.quoteId) bookings)
    pure $ partyMap [(b.id.getId, b.quoteId.getId) | b <- bookings] [(c.quoteId.getId, c.selectedQuantity) | c <- categories]

partyMap :: [(Text, Text)] -> [(Text, Int)] -> Map.Map Text Int
partyMap bookingQuotes categoryRows = Map.fromList [(bookingId, Map.findWithDefault 1 quoteId byQuote) | (bookingId, quoteId) <- bookingQuotes]
  where
    byQuote = Map.fromListWith (+) categoryRows

partyOf :: Map.Map Text Int -> DFRFSTicketBooking.FRFSTicketBooking -> Int
partyOf parties b = max 1 (Map.findWithDefault 1 b.id.getId parties)

-- | The cross-app master cell, unprefixed, so every app and the scheduler see the allocation and degraded-boarding keys.
shared :: (Redis.HedisFlow m r, MonadFlow m) => m a -> m a
shared = Redis.runInMasterCloudRedisCellWithCrossAppRedis . Redis.withMasterRedis

-- | Waits for the lock, retrying every `delayMicros` plus up to half again of jitter, for at most 'lockWaitSec'; then fails with a
-- retriable error instead of holding the request. `operation` labels the wait in the datastore latency metric.
withOwnedLock :: (Redis.HedisFlow m r, MonadFlow m, MonadMask m) => Text -> Text -> Int -> Int -> m a -> m a
withOwnedLock operation key ttlSec delayMicros action = do
  owner <- generateGUIDText
  deadline <- addUTCTime lockWaitSec <$> getCurrentTime
  let pause = liftIO (randomRIO (delayMicros, delayMicros + delayMicros `div` 2)) >>= threadDelay
  acquired <- withTimeRedis "sharedCab" operation (waitUntil getCurrentTime deadline (acquire key ttlSec owner) pause)
  unless acquired $ throwError (RedisLockStillProcessing key)
  action `finally` release key owner

lockWaitSec :: NominalDiffTime
lockWaitSec = 5

-- | Tries until `tryAcquire` succeeds or the clock has passed `deadline` after a failed try, pausing between tries.
waitUntil :: Monad m => m UTCTime -> UTCTime -> m Bool -> m () -> m Bool
waitUntil clock deadline tryAcquire pause = go
  where
    go =
      tryAcquire >>= \case
        True -> pure True
        False -> clock >>= \now -> if now >= deadline then pure False else pause >> go

acquire :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Int -> Text -> m Bool
acquire key ttlSec owner = (== Right RawRedis.Ok) <$> onLockKey key (\k -> acquireOwned k ttlSec owner)

release :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Text -> m ()
release key owner =
  withTryCatch "sharedCab:releaseLock" (onLockKey key (`releaseOwned` owner)) >>= \case
    Left err -> logError $ "sharedCab: could not release lock " <> key <> ": " <> show err
    Right _ -> pure ()

onLockKey :: (Redis.HedisFlow m r, MonadFlow m) => Text -> (ByteString -> RawRedis.Redis (Either RawRedis.Reply a)) -> m (Either RawRedis.Reply a)
onLockKey key = shared . Redis.runWithPrefixEither (Redis.buildLockResourceName key)

ownerValue :: Text -> ByteString
ownerValue = BSL.toStrict . A.encode

acquireOwned :: ByteString -> Int -> Text -> RawRedis.Redis (Either RawRedis.Reply RawRedis.Status)
acquireOwned key ttlSec owner = RawRedis.setOpts key (ownerValue owner) (RawRedis.SetOpts (Just (toInteger ttlSec)) Nothing (Just RawRedis.Nx))

releaseOwned :: ByteString -> Text -> RawRedis.Redis (Either RawRedis.Reply Integer)
releaseOwned key owner = RawRedis.eval releaseScript [key] [ownerValue owner]
  where
    releaseScript = "if redis.call('GET', KEYS[1]) == ARGV[1] then return redis.call('DEL', KEYS[1]) else return 0 end"

bookingLockKey :: Id DFRFSTicketBooking.FRFSTicketBooking -> Text
bookingLockKey bookingId = "sharedcab:lock:booking:" <> bookingId.getId
