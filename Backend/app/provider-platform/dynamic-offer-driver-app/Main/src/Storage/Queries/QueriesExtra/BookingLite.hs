{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.QueriesExtra.BookingLite where

import qualified Database.Beam as B
import qualified Domain.Types.Booking
import qualified Domain.Types.Common
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.RiderDetails
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Kernel.Utils.Common
import qualified Kernel.Utils.JSON
import qualified Lib.Types.SpecialLocation
import qualified Lib.Yudhishthira.Types
import qualified Sequelize as Se
import qualified Storage.Beam.Booking as Beam
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Queries.Transformers.Booking

---------------- Use this function if you need the data which are here as per your domain requirement ----------------
---------------- Add items in the below domain according to your use                                  ----------------
---------------- NOTE: keep this lightweight — only scalar columns / pure transforms, NO extra table  ----------------
---------------- reads (LocationMapping / Location / FareParameters). It must stay a single KV read.  ----------------

findByIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe BookingLite))
findByIdLite id = findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findBookingsFromDBLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [Kernel.Types.Id.Id BookingLite] -> m [BookingLite]
findBookingsFromDBLite bookingIds = findAllWithKV [Se.Is Beam.id $ Se.In (Kernel.Types.Id.getId <$> bookingIds)]

-- Lite list read for the ops "scheduled bookings" dashboard: scalar columns only, NO
-- LocationMapping/Location joins (pickup is resolved per-page in the handler).
findScheduledBookingsInWindowLite ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  [Domain.Types.Booking.BookingStatus] ->
  UTCTime ->
  UTCTime ->
  m [BookingLite]
findScheduledBookingsInWindowLite merchantOpCityId statuses fromTime toTime =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just (Kernel.Types.Id.getId merchantOpCityId)),
          Se.Is Beam.isScheduled $ Se.Eq (Just True),
          Se.Is Beam.status $ Se.In statuses,
          Se.Is Beam.startTime $ Se.GreaterThanOrEq fromTime,
          Se.Is Beam.startTime $ Se.LessThanOrEq toTime
        ]
    ]

-- | History page of transactionIds (latest pickup first): paging booking rows would split reallocated transactions.
findScheduledTransactionIdsLite ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  [Domain.Types.Booking.BookingStatus] ->
  UTCTime ->
  UTCTime ->
  Int ->
  Int ->
  m [Text]
findScheduledTransactionIdsLite merchantOpCityId statuses fromTime toTime limit offset = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ (fromIntegral limit) $
            B.offset_ (fromIntegral offset) $
              B.orderBy_ (\(txnId, latestStart) -> (B.desc_ latestStart, B.asc_ txnId)) $
                B.aggregate_ (\booking -> (B.group_ (Beam.transactionId booking), B.max_ (Beam.startTime booking))) $
                  B.filter_'
                    ( \booking ->
                        (Beam.merchantOperatingCityId booking B.==?. B.val_ (Just (Kernel.Types.Id.getId merchantOpCityId)))
                          B.&&?. (Beam.isScheduled booking B.==?. B.val_ (Just True))
                          B.&&?. B.sqlBool_ (Beam.status booking `B.in_` (B.val_ <$> statuses))
                          B.&&?. B.sqlBool_ (Beam.startTime booking B.>=. B.val_ fromTime)
                          B.&&?. B.sqlBool_ (Beam.startTime booking B.<=. B.val_ toTime)
                    )
                    $ B.all_ (BeamCommon.booking BeamCommon.atlasDB)
  case res of
    Right rows -> pure $ map fst rows
    Left err -> do
      Kernel.Utils.Common.logTagError "findScheduledTransactionIdsLite" ("DB failure. Error: " <> show err)
      pure []

-- All bookings sharing a transactionId, lite (for reallocation-count without location joins).
findAllByTransactionIdLite :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m [BookingLite]
findAllByTransactionIdLite txnId = findAllWithKV [Se.Is Beam.transactionId $ Se.Eq txnId]

findAllByTransactionIdsLite :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m [BookingLite]
findAllByTransactionIdsLite [] = pure []
findAllByTransactionIdsLite txnIds = findAllWithKV [Se.Is Beam.transactionId $ Se.In txnIds]

-- | Zone Live Bookings: bookings picked up at one special location, by pickup time, newest first.
-- Filters on the derived pickup_special_location_id column (partial index with start_time) and
-- reads the replica, since the dashboard polls.
findZoneBookingsByStartTimeLite ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Text ->
  Maybe [Domain.Types.Booking.BookingStatus] ->
  UTCTime ->
  UTCTime ->
  Int ->
  Int ->
  m [BookingLite]
findZoneBookingsByStartTimeLite merchantOpCityId specialLocationId mbStatuses fromTime toTime limit offset =
  runInReplica $
    findAllWithOptionsDb
      [ Se.And $
          [ Se.Is Beam.pickupSpecialLocationId $ Se.Eq (Just specialLocationId),
            Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just (Kernel.Types.Id.getId merchantOpCityId)),
            Se.Is Beam.startTime $ Se.GreaterThanOrEq fromTime,
            Se.Is Beam.startTime $ Se.LessThanOrEq toTime
          ]
            <> [Se.Is Beam.status $ Se.In statuses | Just statuses <- [mbStatuses]]
      ]
      (Se.Desc Beam.startTime)
      (Just limit)
      (Just offset)

-- | Zone bookings whose row last changed in the window (cancellations: the status change sets updated_at).
findZoneBookingsByUpdatedAtLite ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Text ->
  [Domain.Types.Booking.BookingStatus] ->
  UTCTime ->
  UTCTime ->
  Int ->
  m [BookingLite]
findZoneBookingsByUpdatedAtLite merchantOpCityId specialLocationId statuses fromTime toTime limit =
  runInReplica $
    findAllWithOptionsDb
      [ Se.And
          [ Se.Is Beam.pickupSpecialLocationId $ Se.Eq (Just specialLocationId),
            Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just (Kernel.Types.Id.getId merchantOpCityId)),
            Se.Is Beam.status $ Se.In statuses,
            Se.Is Beam.updatedAt $ Se.GreaterThanOrEq fromTime,
            Se.Is Beam.updatedAt $ Se.LessThanOrEq toTime
          ]
      ]
      (Se.Desc Beam.updatedAt)
      (Just limit)
      Nothing

data BookingLite = BookingLite
  { id :: Kernel.Types.Id.Id Domain.Types.Booking.Booking,
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Domain.Types.Booking.BookingStatus,
    transactionId :: Kernel.Prelude.Text,
    providerId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    quoteId :: Kernel.Prelude.Text,
    bapId :: Kernel.Prelude.Text,
    displayBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.RiderDetails.RiderDetails),
    vehicleServiceTier :: Domain.Types.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Text,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Utils.Common.Currency,
    tripCategory :: Domain.Types.Common.TripCategory,
    startTime :: Kernel.Prelude.UTCTime,
    isScheduled :: Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    configInExperimentVersions :: [Lib.Yudhishthira.Types.ConfigVersionMap],
    area :: Kernel.Prelude.Maybe Lib.Types.SpecialLocation.Area,
    specialLocationTag :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    numberOfPassengers :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCheckInBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfCabinBags :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type BookingLiteTable = Beam.BookingT Identity

instance FromTType' BookingLiteTable BookingLite where
  fromTType' (Beam.BookingT {..}) = do
    pure $
      Just
        BookingLite
          { id = Kernel.Types.Id.Id id,
            riderName = riderName,
            status = status,
            transactionId = transactionId,
            providerId = Kernel.Types.Id.Id providerId,
            quoteId = quoteId,
            bapId = bapId,
            displayBookingId = displayBookingId,
            riderId = Kernel.Types.Id.Id <$> riderId,
            vehicleServiceTier = vehicleVariant,
            vehicleServiceTierName = fromMaybe (show vehicleVariant) vehicleServiceTierName,
            estimatedFare = estimatedFare,
            currency = fromMaybe Kernel.Types.Common.INR currency,
            tripCategory = Storage.Queries.Transformers.Booking.getTripCategory bookingType tripCategory,
            startTime = startTime,
            isScheduled = fromMaybe False isScheduled,
            createdAt = createdAt,
            updatedAt = updatedAt,
            configInExperimentVersions = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe =<< configInExperimentVersions),
            area = area,
            specialLocationTag = specialLocationTag,
            numberOfPassengers = numberOfPassengers,
            numberOfCheckInBags = numberOfCheckInBags,
            numberOfCabinBags = numberOfCabinBags
          }
