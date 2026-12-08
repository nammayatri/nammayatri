{-# OPTIONS_GHC -Wno-orphans #-}

{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Corporate shuttle trips as stored: a search request with its shuttle* columns set (Storage.Queries.ShuttleTrip turns
-- one into a Domain.Types.ShuttleTrip). Read here as a 'ShuttleTripRow' (only those columns and the pickup and drop
-- location ids), not as a full SearchRequest: a session lists hundreds of trips, and a full search request reads its
-- locations through location_mapping one by one, where these trips' locations are read in one query ('findLocations').
--
-- Like Storage.Queries.QueriesExtra.SearchRequestLite, this module reads search_request into a type of its own, so it must
-- not import Storage.Queries.SearchRequest (nor anything that does): that module's FromTType' instance for the same
-- table would clash with this one.
module Storage.Queries.QueriesExtra.ShuttleTripSearch
  ( ShuttleTripRow (..),
    ShuttleTripDetails (..),
    findRowById,
    findRowByPersonIdAndServiceDateAndSession,
    findRowsByTripIdAndServiceDate,
    findRowsByMerchantOperatingCityIdAndServiceDateAndSession,
    findLocations,
  )
where

import qualified Data.Aeson
import qualified Data.Time
import qualified Domain.Types.Location
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.ShuttleTrip
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Kernel.Utils.JSON
import qualified Sequelize as Se
import qualified Storage.Beam.Location as BeamL
import qualified Storage.Beam.SearchRequest as Beam
import qualified Storage.Queries.Location ()
import qualified Storage.Queries.Transformers.SearchRequest

-- | What a shuttle trip has besides its search request's columns, kept as JSON in search_request.shuttle_details.
data ShuttleTripDetails = ShuttleTripDetails
  { -- | HH:MM the shuttle is at the employee's stop: their pickup (morning) or drop (evening)
    stopTime :: Maybe Text,
    -- | HH:MM the shuttle reaches the office (morning) or leaves it (evening)
    officeTime :: Maybe Text,
    -- | HH:MM slot they ride, at the office
    timeSlot :: Maybe Text,
    -- | FR, DR or MANUAL: the plan the session was confirmed on
    chosenPlan :: Maybe Text,
    -- | the driver platform's ride of the run carrying them, once a driver took it
    bppRideId :: Maybe Text,
    updatedAt :: Maybe UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | A search request that is a shuttle trip: the columns of the trip. Every search request without a shuttle session is
-- not one, and is never read as one.
data ShuttleTripRow = ShuttleTripRow
  { searchRequestId :: Text,
    riderId :: Text,
    merchantId :: Text,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    createdAt :: UTCTime,
    routeCode :: Maybe Text,
    originStopCode :: Maybe Text,
    destinationStopCode :: Maybe Text,
    fromLocationId :: Maybe Text,
    toLocationId :: Maybe Text,
    session :: Domain.Types.ShuttleTrip.ShuttleSession,
    serviceDate :: Data.Time.Day,
    status :: Domain.Types.ShuttleTrip.ShuttleTripStatus,
    tripId :: Maybe Text,
    details :: Maybe ShuttleTripDetails
  }
  deriving (Generic, Show)

type ShuttleTripRowTable = Beam.SearchRequestT Identity

instance FromTType' ShuttleTripRowTable ShuttleTripRow where
  fromTType'
    ( Beam.SearchRequestT
        { id = rowSearchRequestId,
          riderId = rowRiderId,
          merchantId = rowMerchantId,
          merchantOperatingCityId = rowMerchantOperatingCityId,
          createdAt = rowCreatedAt,
          routeCode = rowRouteCode,
          originStopCode = rowOriginStopCode,
          destinationStopCode = rowDestinationStopCode,
          fromLocationId = rowFromLocationId,
          toLocationId = rowToLocationId,
          shuttleSession = rowSession,
          shuttleServiceDate = rowServiceDate,
          shuttleStatus = rowStatus,
          shuttleTripId = rowTripId,
          shuttleDetails = rowDetails
        }
      ) =
      case (rowSession, rowServiceDate, rowStatus) of
        (Just tripSession, Just tripServiceDate, Just tripStatus) -> do
          cityId <- Storage.Queries.Transformers.SearchRequest.backfillMOCId rowMerchantId rowMerchantOperatingCityId
          pure $
            Just
              ShuttleTripRow
                { searchRequestId = rowSearchRequestId,
                  riderId = rowRiderId,
                  merchantId = rowMerchantId,
                  merchantOperatingCityId = cityId,
                  createdAt = rowCreatedAt,
                  routeCode = rowRouteCode,
                  originStopCode = rowOriginStopCode,
                  destinationStopCode = rowDestinationStopCode,
                  fromLocationId = rowFromLocationId,
                  toLocationId = rowToLocationId,
                  session = tripSession,
                  serviceDate = tripServiceDate,
                  status = tripStatus,
                  tripId = rowTripId,
                  details = Kernel.Utils.JSON.valueToMaybe =<< (rowDetails :: Maybe Data.Aeson.Value)
                }
        -- not a shuttle trip
        _ -> pure Nothing

findRowById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> m (Maybe ShuttleTripRow)
findRowById rowId = findOneWithKV [Se.Is Beam.id $ Se.Eq rowId]

-- | The employee's trip on a date and session. Read through KV by rider (a secondary key): a trip written a moment ago is
-- found, so a second one for the same date and session is never made.
findRowByPersonIdAndServiceDateAndSession ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Data.Time.Day ->
  Domain.Types.ShuttleTrip.ShuttleSession ->
  m (Maybe ShuttleTripRow)
findRowByPersonIdAndServiceDateAndSession personId onDate inSession =
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.riderId $ Se.Eq (Kernel.Types.Id.getId personId),
          Se.Is Beam.shuttleServiceDate $ Se.Eq (Just onDate),
          Se.Is Beam.shuttleSession $ Se.Eq (Just inSession)
        ]
    ]

-- | A trip's riders on one date: the employees a run of that trip carries. Read through KV by trip id (a secondary key):
-- a trip just confirmed may not be in Postgres yet.
findRowsByTripIdAndServiceDate :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Text -> Data.Time.Day -> m [ShuttleTripRow]
findRowsByTripIdAndServiceDate ofTripId onDate =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.shuttleTripId $ Se.Eq ofTripId,
          Se.Is Beam.shuttleServiceDate $ Se.Eq (Just onDate)
        ]
    ]

-- | Every trip of a city on a date and session.
findRowsByMerchantOperatingCityIdAndServiceDateAndSession ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Data.Time.Day ->
  Domain.Types.ShuttleTrip.ShuttleSession ->
  m [ShuttleTripRow]
findRowsByMerchantOperatingCityIdAndServiceDateAndSession cityId onDate inSession =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just (Kernel.Types.Id.getId cityId)),
          Se.Is Beam.shuttleServiceDate $ Se.Eq (Just onDate),
          Se.Is Beam.shuttleSession $ Se.Eq (Just inSession)
        ]
    ]

-- | The trips' pickup and drop locations, in one query.
findLocations :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Text] -> m [Domain.Types.Location.Location]
findLocations [] = pure []
findLocations locationIds = findAllWithKV [Se.Is BeamL.id $ Se.In locationIds]
