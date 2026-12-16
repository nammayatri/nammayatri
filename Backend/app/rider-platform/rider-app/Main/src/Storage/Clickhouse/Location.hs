{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Clickhouse.Location where

import qualified Domain.Types.Location as DLocation
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id
import Kernel.Utils.Common

data LocationT f = LocationT
  { id :: C f (Id DLocation.Location),
    ward :: C f (Maybe Text),
    street :: C f (Maybe Text),
    area :: C f (Maybe Text),
    building :: C f (Maybe Text),
    city :: C f (Maybe Text),
    createdAt :: C f UTCTime
  }
  deriving (Generic)

deriving instance Show Location

-- TODO move to TH (quietSnake)
locationTTable :: LocationT (FieldModification LocationT)
locationTTable =
  LocationT
    { id = "id",
      ward = "ward",
      street = "street",
      area = "area",
      building = "building",
      city = "city",
      createdAt = "created_at"
    }

type Location = LocationT Identity

$(TH.mkClickhouseInstances ''LocationT 'SELECT_FINAL_MODIFIER)

findLocationById ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DLocation.Location ->
  UTCTime ->
  m (Maybe Location)
findLocationById id createdAt = do
  -- The table is partitioned by week and sorted by created_at first. The first
  -- query bounds created_at on both sides, so it reads only the partitions in that
  -- window. Code does not bound a booking's location in time: the booking takes the
  -- search request's locations (SharedLogic.Confirm), and a destination edit maps a
  -- location to the booking later (Domain.Action.Beckn.OnUpdate,
  -- OUValidatedEditDestConfirmUpdateReq). So when the window finds nothing, the
  -- second query is the original one.
  mbLocation <- findLocations (addUTCTime (-3600) createdAt) (Just (addUTCTime 300 createdAt))
  case mbLocation of
    Just location -> pure (Just location)
    Nothing -> findLocations (addUTCTime (-604800) createdAt) Nothing
  where
    findLocations fromTime mbUpTo =
      listToMaybe
        <$> CH.findAll
          ( CH.select $
              CH.filter_
                ( \location ->
                    location.id CH.==. id
                      CH.&&. location.createdAt >=. fromTime
                      CH.&&. CH.whenJust_ mbUpTo (\upTo -> location.createdAt <=. upTo)
                )
                (CH.all_ @CH.APP_SERVICE_CLICKHOUSE locationTTable)
          )
