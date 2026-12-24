-- | Zone Live Bookings: pickup addresses, from ClickHouse, by the booking's from_location_id (the BT
-- ClickHouse has no location_mapping, so a pickup edited after booking shows as first booked).
module Storage.Clickhouse.ZoneLiveLocation
  ( ZoneLocation (..),
    findAllByIds,
  )
where

import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import qualified Storage.Clickhouse.ZoneLiveBooking as CHZoneBooking

data LocationT f = LocationT
  { id :: C f Text,
    lat :: C f (Maybe Double),
    lon :: C f (Maybe Double),
    street :: C f (Maybe Text),
    city :: C f (Maybe Text),
    state :: C f (Maybe Text),
    country :: C f (Maybe Text),
    building :: C f (Maybe Text),
    door :: C f (Maybe Text),
    areaCode :: C f (Maybe Text),
    area :: C f (Maybe Text),
    createdAt :: C f UTCTime
  }
  deriving (Generic)

deriving instance Show Location

locationTTable :: LocationT (FieldModification LocationT)
locationTTable =
  LocationT
    { id = "id",
      lat = "lat",
      lon = "lon",
      street = "street",
      city = "city",
      state = "state",
      country = "country",
      building = "building",
      door = "door",
      areaCode = "area_code",
      area = "area",
      createdAt = "created_at"
    }

type Location = LocationT Identity

$(TH.mkClickhouseInstances ''LocationT 'SELECT_FINAL_MODIFIER)

data ZoneLocation = ZoneLocation
  { locationId :: Text,
    locationLat :: Double,
    locationLon :: Double,
    locationStreet :: Maybe Text,
    locationCity :: Maybe Text,
    locationState :: Maybe Text,
    locationCountry :: Maybe Text,
    locationBuilding :: Maybe Text,
    locationDoor :: Maybe Text,
    locationAreaCode :: Maybe Text,
    locationArea :: Maybe Text
  }

-- | These locations, created since @since@ (a booking's pickup is written with its search, so the bound
-- only prunes old partitions). A location without coordinates is dropped.
findAllByIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Text] ->
  m [ZoneLocation]
findAllByIds _ [] = pure []
findAllByIds since locationIds =
  fmap (mapMaybe toZoneLocation) . (CHZoneBooking.orThrow "locations" =<<) . CH.findAllEither $
    CH.select $
      CH.filter_
        ( \location ->
            location.id `CH.in_` locationIds
              CH.&&. location.createdAt >=. since
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE locationTTable)

toZoneLocation :: Location -> Maybe ZoneLocation
toZoneLocation row = do
  rowLat <- row.lat
  rowLon <- row.lon
  pure
    ZoneLocation
      { locationId = row.id,
        locationLat = rowLat,
        locationLon = rowLon,
        locationStreet = row.street,
        locationCity = row.city,
        locationState = row.state,
        locationCountry = row.country,
        locationBuilding = row.building,
        locationDoor = row.door,
        locationAreaCode = row.areaCode,
        locationArea = row.area
      }
