-- | Zone Live Bookings reads its bookings from ClickHouse only: the columns 'QBookingLite.BookingLite'
-- needs, for one city and a time window. The zone is not a column: callers keep the rows whose area picks
-- up at their zone. Kept apart from "Storage.Clickhouse.Booking" so its 'findById' (Invoice, Fleet live
-- map) keeps selecting only the few columns it reads.
--
-- Only columns both the main and the BT ClickHouse booking tables have are read: BT has no
-- display_booking_id, number_of_passengers, number_of_check_in_bags or number_of_cabin_bags, so those
-- come back empty.
module Storage.Clickhouse.ZoneLiveBooking
  ( findAllByCityAndStartTime,
    findAllByCityStatusesAndUpdatedAt,
    findAllByTransactionIds,
  )
where

import qualified Data.Aeson as A
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Common (Currency (INR), HighPrecMoney)
import Kernel.Types.Id
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.Transformers.Booking as TBooking

data BookingT f = BookingT
  { id :: C f (Id DB.Booking),
    merchantOperatingCityId :: C f (Maybe (Id DMOC.MerchantOperatingCity)),
    providerId :: C f (Id DM.Merchant),
    status :: C f (Maybe Text),
    transactionId :: C f (Maybe Text),
    quoteId :: C f (Maybe Text),
    bapId :: C f (Maybe Text),
    riderId :: C f (Maybe Text),
    riderName :: C f (Maybe Text),
    vehicleVariant :: C f (Maybe Text),
    vehicleServiceTierName :: C f (Maybe Text),
    estimatedFare :: C f (Maybe HighPrecMoney),
    currency :: C f (Maybe Text),
    tripCategory :: C f (Maybe Text),
    bookingType :: C f (Maybe Text),
    startTime :: C f UTCTime,
    isScheduled :: C f (Maybe Bool),
    createdAt :: C f UTCTime,
    updatedAt :: C f UTCTime,
    configInExperimentVersions :: C f (Maybe Text),
    area :: C f (Maybe Text),
    specialLocationTag :: C f (Maybe Text),
    fromLocationId :: C f (Maybe Text)
  }
  deriving (Generic)

deriving instance Show Booking

bookingTTable :: BookingT (FieldModification BookingT)
bookingTTable =
  BookingT
    { id = "id",
      merchantOperatingCityId = "merchant_operating_city_id",
      providerId = "provider_id",
      status = "status",
      transactionId = "transaction_id",
      quoteId = "quote_id",
      bapId = "bap_id",
      riderId = "rider_id",
      riderName = "rider_name",
      vehicleVariant = "vehicle_variant",
      vehicleServiceTierName = "vehicle_service_tier_name",
      estimatedFare = "estimated_fare",
      currency = "currency",
      tripCategory = "trip_category",
      bookingType = "booking_type",
      startTime = "start_time",
      isScheduled = "is_scheduled",
      createdAt = "created_at",
      updatedAt = "updated_at",
      configInExperimentVersions = "config_in_experiment_versions",
      area = "area",
      specialLocationTag = "special_location_tag",
      fromLocationId = "from_location_id"
    }

type Booking = BookingT Identity

$(TH.mkClickhouseInstances ''BookingT 'SELECT_FINAL_MODIFIER)

-- | The converted rows, and whether the raw read reached @limit@ (so more rows may be unread). Taken
-- before incomplete rows are dropped, so a dropped row cannot hide that the read was cut.
withCapFlag :: Int -> [Booking] -> ([QBookingLite.BookingLite], Bool)
withCapFlag limit rows = (mapMaybe toBookingLite rows, length rows >= limit)

-- | The city's bookings with pickup time in [from, to] (in these statuses, if given), newest pickup
-- first, at most @limit@, and whether the read reached @limit@. Only bookings created since
-- @createdSince@ are read: neither start_time nor the city leads the table's sort key, so without a
-- created_at bound the read scans the city's whole booking history.
findAllByCityAndStartTime ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  Id DMOC.MerchantOperatingCity ->
  Maybe [DB.BookingStatus] ->
  UTCTime ->
  UTCTime ->
  Int ->
  m ([QBookingLite.BookingLite], Bool)
findAllByCityAndStartTime createdSince merchantOpCityId mbStatuses from to limit =
  fmap (withCapFlag limit) . CH.findAll $
    CH.select $
      CH.orderBy_ (\booking _ -> CH.desc booking.startTime) $
        CH.limit_ limit $
          CH.filter_
            ( \booking ->
                booking.merchantOperatingCityId CH.==. Just merchantOpCityId
                  CH.&&. booking.createdAt >=. createdSince
                  CH.&&. booking.startTime >=. from
                  CH.&&. booking.startTime <=. to
                  CH.&&. CH.whenJust_ mbStatuses (\statuses -> booking.status `CH.in_` map (Just . show) statuses)
            )
            (CH.all_ @CH.APP_SERVICE_CLICKHOUSE bookingTTable)

-- | The city's bookings in these statuses whose row last changed in [from, to] (a cancellation sets
-- updated_at), most recent first, at most @limit@, and whether the read reached @limit@. Only bookings
-- created since @createdSince@ are read, for the same reason as 'findAllByCityAndStartTime'.
findAllByCityStatusesAndUpdatedAt ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  Id DMOC.MerchantOperatingCity ->
  [DB.BookingStatus] ->
  UTCTime ->
  UTCTime ->
  Int ->
  m ([QBookingLite.BookingLite], Bool)
findAllByCityStatusesAndUpdatedAt createdSince merchantOpCityId statuses from to limit =
  fmap (withCapFlag limit) . CH.findAll $
    CH.select $
      CH.orderBy_ (\booking _ -> CH.desc booking.updatedAt) $
        CH.limit_ limit $
          CH.filter_
            ( \booking ->
                booking.merchantOperatingCityId CH.==. Just merchantOpCityId
                  CH.&&. booking.createdAt >=. createdSince
                  CH.&&. booking.status `CH.in_` map (Just . show) statuses
                  CH.&&. booking.updatedAt >=. from
                  CH.&&. booking.updatedAt <=. to
            )
            (CH.all_ @CH.APP_SERVICE_CLICKHOUSE bookingTTable)

-- | Every booking of these transactions created since @since@ (a transaction's bookings come after its
-- search, so the bound only prunes old partitions).
findAllByTransactionIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Text] ->
  m [QBookingLite.BookingLite]
findAllByTransactionIds _ [] = pure []
findAllByTransactionIds since transactionIds =
  fmap (mapMaybe toBookingLite) . CH.findAll $
    CH.select $
      CH.filter_
        ( \booking ->
            booking.transactionId `CH.in_` map Just transactionIds
              CH.&&. booking.createdAt >=. since
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE bookingTTable)

-- | ClickHouse keeps enums as their Show text and JSON columns (area, trip category, experiment
-- versions) as JSON text. A row missing a column Postgres requires is dropped rather than guessed.
toBookingLite :: Booking -> Maybe QBookingLite.BookingLite
toBookingLite row = do
  bookingStatus <- readText =<< row.status
  txnId <- row.transactionId
  rowQuoteId <- row.quoteId
  rowBapId <- row.bapId
  serviceTier <- readText =<< row.vehicleVariant
  fare <- row.estimatedFare
  let rowBookingType = fromMaybe DB.NormalBooking (readText =<< row.bookingType)
  pure
    QBookingLite.BookingLite
      { QBookingLite.id = row.id,
        QBookingLite.riderName = row.riderName,
        QBookingLite.status = bookingStatus,
        QBookingLite.transactionId = txnId,
        QBookingLite.providerId = row.providerId,
        QBookingLite.quoteId = rowQuoteId,
        QBookingLite.bapId = rowBapId,
        QBookingLite.displayBookingId = Nothing,
        QBookingLite.riderId = Id <$> row.riderId,
        QBookingLite.vehicleServiceTier = serviceTier,
        QBookingLite.vehicleServiceTierName = fromMaybe (show serviceTier) row.vehicleServiceTierName,
        QBookingLite.estimatedFare = fare,
        QBookingLite.currency = fromMaybe INR (readText =<< row.currency),
        QBookingLite.tripCategory = TBooking.getTripCategory rowBookingType (decodeJsonText row.tripCategory),
        QBookingLite.startTime = row.startTime,
        QBookingLite.isScheduled = fromMaybe False row.isScheduled,
        QBookingLite.createdAt = row.createdAt,
        QBookingLite.updatedAt = row.updatedAt,
        QBookingLite.configInExperimentVersions = fromMaybe [] (decodeJsonText row.configInExperimentVersions),
        QBookingLite.area = decodeJsonText row.area,
        QBookingLite.specialLocationTag = row.specialLocationTag,
        QBookingLite.numberOfPassengers = Nothing,
        QBookingLite.numberOfCheckInBags = Nothing,
        QBookingLite.numberOfCabinBags = Nothing,
        QBookingLite.fromLocationId = row.fromLocationId
      }

readText :: Read a => Text -> Maybe a
readText = readMaybe . T.unpack

decodeJsonText :: FromJSON a => Maybe Text -> Maybe a
decodeJsonText mbText = A.decodeStrict . TE.encodeUtf8 =<< mbText
