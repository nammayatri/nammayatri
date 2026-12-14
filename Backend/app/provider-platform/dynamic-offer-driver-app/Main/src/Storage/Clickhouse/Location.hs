module Storage.Clickhouse.Location where

import qualified Domain.Types.Location as DLocation
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Clickhouse.ColumnValues (ColumnValues, columnValues)

data LocationT f = LocationT
  { id :: C f (Id DLocation.Location),
    fullAddress :: C f (Maybe Text),
    createdAt :: C f UTCTime,
    updatedAt :: C f CH.DateTime,
    -- coordinates and address parts
    values :: C f ColumnValues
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
      values = columnValues ["lat", "lon", "door", "building", "street", "area", "area_code", "city", "state"]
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

-- | Coordinates and address parts of each location, from its latest copy. Only locations created
-- since `since` are read, which only prunes old partitions.
findValuesByIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Id DLocation.Location] ->
  m (Either Text [(Id DLocation.Location, ColumnValues)])
findValuesByIds _ [] = pure $ Right []
findValuesByIds since ids =
  CH.findAllEither $
    CH.select_ (\location -> CH.groupBy location.id (,CH.argMax location.values location.updatedAt)) $
      CH.selectModifierOverride CH.NO_SELECT_MODIFIER $
        CH.filter_
          (\location -> location.id `CH.in_` ids CH.&&. location.createdAt >=. since)
          (CH.all_ @CH.APP_SERVICE_CLICKHOUSE locationTTable)
