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

import qualified Data.Map.Strict as Map
import qualified Domain.Types.FRFSQuoteCategory as Fields
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicket
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.StationsExtraInformation as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.SharedCab.Keys (bookingLockKey)
import SharedLogic.SharedCab.LegState (seatsHeld)
import SharedLogic.SharedCab.Lock (shared, withOwnedLock)
import qualified Storage.CachedQueries.StationsExtraInformation as CQStationsExtraInformation
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory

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
