-- | Zone Live Bookings: the search tries of the zone's searches, from ClickHouse.
module Storage.Clickhouse.ZoneLiveSearchTry
  ( ZoneSearchTry (..),
    findRecentByRequestIds,
  )
where

import qualified Data.Text as T
import Domain.Types.Common (ServiceTierType)
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id

data SearchTryT f = SearchTryT
  { requestId :: C f (Maybe Text),
    status :: C f (Maybe Text),
    validTill :: C f (Maybe UTCTime),
    searchRepeatCounter :: C f (Maybe Text),
    vehicleVariant :: C f (Maybe Text),
    vehicleServiceTierName :: C f (Maybe Text),
    createdAt :: C f UTCTime,
    sign :: C f Int
  }
  deriving (Generic)

deriving instance Show SearchTry

searchTryTTable :: SearchTryT (FieldModification SearchTryT)
searchTryTTable =
  SearchTryT
    { requestId = "request_id",
      status = "status",
      validTill = "valid_till",
      searchRepeatCounter = "search_repeat_counter",
      vehicleVariant = "vehicle_variant",
      vehicleServiceTierName = "vehicle_service_tier_name",
      createdAt = "created_at",
      sign = "sign"
    }

type SearchTry = SearchTryT Identity

$(TH.mkClickhouseInstances ''SearchTryT 'SELECT_FINAL_MODIFIER)

data ZoneSearchTry = ZoneSearchTry
  { tryRequestId :: Id DSR.SearchRequest,
    tryStatus :: DST.SearchTryStatus,
    tryValidTill :: UTCTime,
    tryRepeatCounter :: Int,
    tryServiceTier :: Maybe ServiceTierType,
    tryServiceTierName :: Maybe Text,
    tryCreatedAt :: UTCTime
  }

-- | The newest search tries of these searches created since @since@ (a try comes after its search, so
-- the bound only prunes old partitions), at most @limit@, and whether the read reached @limit@: the
-- limit is across all the searches, so when it is reached the oldest searches can be missing tries.
-- search_try is a collapsing table: only rows with sign 1 are live.
findRecentByRequestIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Id DSR.SearchRequest] ->
  Int ->
  m ([ZoneSearchTry], Bool)
findRecentByRequestIds _ [] _ = pure ([], False)
findRecentByRequestIds since requestIds limit =
  fmap (\rows -> (mapMaybe toZoneSearchTry rows, length rows >= limit)) . CH.findAll $
    CH.select $
      CH.orderBy_ (\searchTry _ -> CH.desc searchTry.createdAt) $
        CH.limit_ limit $
          CH.filter_
            ( \searchTry ->
                searchTry.requestId `CH.in_` map (Just . (.getId)) requestIds
                  CH.&&. searchTry.createdAt >=. since
                  CH.&&. searchTry.sign CH.==. 1
            )
            (CH.all_ @CH.APP_SERVICE_CLICKHOUSE searchTryTTable)

-- | A row whose request, status or valid-till is missing is dropped: those decide the request state.
toZoneSearchTry :: SearchTry -> Maybe ZoneSearchTry
toZoneSearchTry row = do
  rowRequestId <- row.requestId
  rowStatus <- readText =<< row.status
  rowValidTill <- row.validTill
  pure
    ZoneSearchTry
      { tryRequestId = Id rowRequestId,
        tryStatus = rowStatus,
        tryValidTill = rowValidTill,
        tryRepeatCounter = fromMaybe 0 (readText =<< row.searchRepeatCounter),
        tryServiceTier = readText =<< row.vehicleVariant,
        tryServiceTierName = row.vehicleServiceTierName,
        tryCreatedAt = row.createdAt
      }

readText :: Read a => Text -> Maybe a
readText = readMaybe . T.unpack
