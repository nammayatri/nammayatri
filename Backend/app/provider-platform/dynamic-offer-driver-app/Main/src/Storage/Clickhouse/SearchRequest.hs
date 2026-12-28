-- | Zone Live Bookings reads its searches from ClickHouse only: the columns
-- 'QSRLite.SearchRequestLite' needs, for one city since a time. The zone is not a column: callers keep the
-- rows that pick up at their zone.
--
-- Only columns both the main and the BT ClickHouse search_request tables have are read: BT has no
-- pickup_area, pickup_gate_id, rider_name or user_sdk_version, so those come back empty (the zone and
-- gate are then read from area, the rider name from the booking).
module Storage.Clickhouse.SearchRequest
  ( findAllByCitySince,
  )
where

import qualified Data.Aeson as A
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.SearchRequest as DSR
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Common (Meters, Seconds (..))
import Kernel.Types.Id
import qualified Storage.Clickhouse.ZoneLiveBooking as CHZoneBooking
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite

data SearchRequestT f = SearchRequestT
  { id :: C f (Id DSR.SearchRequest),
    merchantOperatingCityId :: C f (Maybe (Id DMOC.MerchantOperatingCity)),
    providerId :: C f (Id DM.Merchant),
    transactionId :: C f (Maybe Text),
    area :: C f (Maybe Text),
    autoAssignEnabled :: C f (Maybe Text),
    driverIdForSearch :: C f (Maybe Text),
    estimatedDistance :: C f (Maybe Meters),
    estimatedDuration :: C f (Maybe Int),
    isScheduled :: C f (Maybe Text),
    pickupZoneGateId :: C f (Maybe Text),
    riderId :: C f (Maybe Text),
    startTime :: C f (Maybe UTCTime),
    createdAt :: C f UTCTime
  }
  deriving (Generic)

deriving instance Show SearchRequest

searchRequestTTable :: SearchRequestT (FieldModification SearchRequestT)
searchRequestTTable =
  SearchRequestT
    { id = "id",
      merchantOperatingCityId = "merchant_operating_city_id",
      providerId = "provider_id",
      transactionId = "transaction_id",
      area = "area",
      autoAssignEnabled = "auto_assign_enabled",
      driverIdForSearch = "driver_id_for_search",
      estimatedDistance = "estimated_distance",
      estimatedDuration = "estimated_duration",
      isScheduled = "is_scheduled",
      pickupZoneGateId = "pickup_zone_gate_id",
      riderId = "rider_id",
      startTime = "start_time",
      createdAt = "created_at"
    }

type SearchRequest = SearchRequestT Identity

$(TH.mkClickhouseInstances ''SearchRequestT 'SELECT_FINAL_MODIFIER)

-- | The city's searches picked up at this zone (the match runs in ClickHouse, see
-- 'CHZoneBooking.pickupAreaPatterns'), created since @since@, newest first, at most @limit@.
findAllByCitySince ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DMOC.MerchantOperatingCity ->
  Text ->
  UTCTime ->
  Int ->
  m ([QSRLite.SearchRequestLite], Bool)
findAllByCitySince merchantOpCityId pickupZoneId since limit =
  -- Whether the raw read reached @limit@ is taken before incomplete rows are dropped, so a dropped row
  -- cannot hide that the read was cut.
  fmap (\rows -> (mapMaybe toSearchRequestLite rows, length rows >= limit)) . (CHZoneBooking.orThrow "search requests" =<<) . CH.findAllEither $
    CH.select $
      CH.orderBy_ (\searchRequest _ -> CH.desc searchRequest.createdAt) $
        CH.limit_ limit $
          CH.filter_
            ( \searchRequest ->
                searchRequest.merchantOperatingCityId CH.==. Just merchantOpCityId
                  CH.&&. searchRequest.createdAt >=. since
                  CH.&&. foldr1 (CH.||.) [CH.ifNull_ searchRequest.area (CH.valColumn "") `CH.like_` p | p <- CHZoneBooking.pickupAreaPatterns pickupZoneId]
            )
            (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchRequestTTable)

-- | A row without a transaction id (required in Postgres) is dropped rather than guessed. The area is
-- kept as its JSON text.
toSearchRequestLite :: SearchRequest -> Maybe QSRLite.SearchRequestLite
toSearchRequestLite row = do
  txnId <- row.transactionId
  pure
    QSRLite.SearchRequestLite
      { QSRLite.area = A.decodeStrict . TE.encodeUtf8 =<< row.area,
        QSRLite.autoAssignEnabled = CHZoneBooking.readFlag =<< row.autoAssignEnabled,
        QSRLite.createdAt = row.createdAt,
        QSRLite.driverIdForSearch = Id <$> row.driverIdForSearch,
        QSRLite.estimatedDistance = row.estimatedDistance,
        QSRLite.estimatedDuration = Seconds <$> row.estimatedDuration,
        QSRLite.id = row.id,
        QSRLite.isScheduled = fromMaybe False (CHZoneBooking.readFlag =<< row.isScheduled),
        QSRLite.pickupZoneGateId = row.pickupZoneGateId,
        QSRLite.pickupArea = Nothing,
        QSRLite.pickupGateId = Nothing,
        QSRLite.riderId = row.riderId,
        QSRLite.riderName = Nothing,
        QSRLite.providerId = row.providerId,
        QSRLite.startTime = fromMaybe row.createdAt row.startTime,
        QSRLite.transactionId = txnId,
        QSRLite.userSdkVersion = Nothing
      }
