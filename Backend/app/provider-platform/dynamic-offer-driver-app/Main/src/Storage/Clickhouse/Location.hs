module Storage.Clickhouse.Location where

import qualified Domain.Types.Location as DLocation
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id
import Kernel.Utils.Common

data LocationT f = LocationT
  { id :: C f (Id DLocation.Location),
    fullAddress :: C f (Maybe Text),
    createdAt :: C f UTCTime,
    updatedAt :: C f CH.DateTime,
    door :: C f (Maybe Text),
    building :: C f (Maybe Text),
    street :: C f (Maybe Text),
    area :: C f (Maybe Text),
    areaCode :: C f (Maybe Text),
    city :: C f (Maybe Text),
    state :: C f (Maybe Text)
  }
  deriving (Generic)

deriving instance Show Location

-- TODO move to TH (quietSnake)
locationTTable :: LocationT (FieldModification LocationT)
locationTTable =
  LocationT
    { id = "id",
      fullAddress = "full_address",
      createdAt = "created_at",
      updatedAt = "updated_at",
      door = "door",
      building = "building",
      street = "street",
      area = "area",
      areaCode = "area_code",
      city = "city",
      state = "state"
    }

type Location = LocationT Identity

$(TH.mkClickhouseInstances ''LocationT 'SELECT_FINAL_MODIFIER)

findFullAddressById ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DLocation.Location ->
  UTCTime ->
  m (Maybe Text)
findFullAddressById id createdAt = do
  location <-
    CH.findAll $
      CH.select_ (\loc -> CH.notGrouped (loc.fullAddress)) $
        CH.filter_
          ( \location ->
              location.id CH.==. id
                CH.&&. location.createdAt >=. addUTCTime (-120) createdAt -- locations are created before booking, so 2 mins buffer is added here
          )
          (CH.all_ @CH.APP_SERVICE_CLICKHOUSE locationTTable)
  return . join . listToMaybe $ location

data LocationAddress = LocationAddress
  { door :: Maybe Text,
    building :: Maybe Text,
    street :: Maybe Text,
    area :: Maybe Text,
    areaCode :: Maybe Text,
    city :: Maybe Text,
    state :: Maybe Text
  }

-- | The address parts of each location, from its latest copy. Only locations created since `since`
-- are read, which only prunes old partitions.
findAddressesByIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Id DLocation.Location] ->
  m (Either Text [(Id DLocation.Location, LocationAddress)])
findAddressesByIds _ [] = pure $ Right []
findAddressesByIds since ids =
  fmap (map toAddress)
    <$> CH.findAllEither
      ( CH.select_
          ( \location ->
              CH.groupBy location.id $
                (,CH.argMax location.door location.updatedAt,CH.argMax location.building location.updatedAt,CH.argMax location.street location.updatedAt,CH.argMax location.area location.updatedAt,CH.argMax location.areaCode location.updatedAt,CH.argMax location.city location.updatedAt,CH.argMax location.state location.updatedAt)
          )
          $ CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
            CH.filter_
              (\location -> location.id `CH.in_` ids CH.&&. location.createdAt >=. since)
              (CH.all_ @CH.APP_SERVICE_CLICKHOUSE locationTTable)
      )
  where
    toAddress (locationId, door, building, street, area, areaCode, city, state) = (locationId, LocationAddress {..})
