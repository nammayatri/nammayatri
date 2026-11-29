module Domain.Action.Internal.SharedCabDriverRouteTrip
  ( recordDriverRouteTrip,
    driverRouteTrips,
    routeTripCounts,
  )
where

import API.Types.UI.SharedCabInternal (SharedCabDriverRouteTripCount (..), SharedCabDriverRouteTripReq (..))
import qualified Data.Map.Strict as Map
import Domain.Action.Internal.SharedCabAllocation (verifiedDriver)
import qualified Domain.Types.DriverRouteTrip as DDRT
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person (Person, PersonE (..))
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.DriverRouteTrip as QDRT

defaultDays, maxDays :: Int
defaultDays = 14
maxDays = 30

confirmedTripWeight :: Int
confirmedTripWeight = 3

recordDriverRouteTrip :: Maybe Text -> SharedCabDriverRouteTripReq -> Flow APISuccess
recordDriverRouteTrip apiKey req = do
  person <- verifiedDriver req.driverId apiKey
  seen <- maybe (pure Nothing) QDRT.findByIdempotencyKey req.idempotencyKey
  when (isNothing seen) $ do
    id <- generateGUID
    now <- getCurrentTime
    QDRT.create
      DDRT.DriverRouteTrip
        { id,
          driverId = person.id,
          routeCode = req.routeCode,
          source = fromMaybe DDRT.INFERRED req.source,
          idempotencyKey = fromMaybe id.getId req.idempotencyKey,
          rideId = req.rideId,
          vehicleNumber = req.vehicleNumber,
          merchantId = person.merchantId,
          merchantOperatingCityId = person.merchantOperatingCityId,
          createdAt = now,
          updatedAt = now
        }
  pure Success

driverRouteTrips :: Text -> Maybe Int -> Maybe Text -> Flow [SharedCabDriverRouteTripCount]
driverRouteTrips driverId mbDays apiKey = do
  person <- verifiedDriver driverId apiKey
  counts <- routeTripCounts person.id person.merchantOperatingCityId (fromMaybe defaultDays mbDays)
  pure [SharedCabDriverRouteTripCount {routeCode, tripCount} | (routeCode, tripCount) <- counts]

routeTripCounts :: Id Person -> Id DMOC.MerchantOperatingCity -> Int -> Flow [(Text, Int)]
routeTripCounts personId merchantOpCityId days = do
  now <- getCurrentTime
  let since = addUTCTime (negate . fromIntegral $ (max 1 . min maxDays $ days) * 86400) now
  trips <- QDRT.findAllByDriverIdAndCityCreatedSince Nothing Nothing personId merchantOpCityId since
  let weight trip = if trip.source == DDRT.CONFIRMED then confirmedTripWeight else 1
  pure . Map.toList $ Map.fromListWith (+) [(trip.routeCode, weight trip) | trip <- trips]
