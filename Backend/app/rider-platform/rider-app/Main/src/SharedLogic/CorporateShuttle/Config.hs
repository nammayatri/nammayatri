-- | The city's corporate shuttle config (rider_config.corporateShuttleConfig): the ride card's timings and the seats on
-- one shuttle. There are no defaults in code: a city without it, or with it set wrong, gets a clear error.
module SharedLogic.CorporateShuttle.Config
  ( getShuttleConfig,
    findShuttleConfig,
    corpFeedKey,
    Vehicles,
    vehiclesOf,
    getVehicles,
    vehicleFor,
    seatsOf,
    vehicleSeats,
    smallestVehicle,
    allowsAnyLocation,
    officeClusterMeters,
    offeredVehicles,
    offeredTimes,
    cityTimeDiff,
  )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ServiceTierType as DVST
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.CorporateShuttle.TripRules as Rules
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Tools.Error (GenericError (InvalidRequest))

getShuttleConfig :: Id DMOC.MerchantOperatingCity -> Environment.Flow DRC.CorporateShuttleConfig
getShuttleConfig cityId =
  findShuttleConfig cityId
    >>= fromMaybeM (InvalidRequest "The corporate shuttle is not configured for this city: set rider_config.corporate_shuttle_config")

-- | Nothing for a city without the corporate shuttle (e.g. the home screen banner, asked in every city); a config set
-- wrong is still an error.
findShuttleConfig :: Id DMOC.MerchantOperatingCity -> Environment.Flow (Maybe DRC.CorporateShuttleConfig)
findShuttleConfig cityId = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  forM (riderConfig >>= (.corporateShuttleConfig)) $ \cfg -> case Rules.configProblems cfg of
    [] -> pure cfg
    problems -> throwError (InvalidRequest ("rider_config.corporate_shuttle_config: " <> T.intercalate "; " problems))

-- | The city's corporate shuttle GTFS feed in GIMS, corp_<city> (corp_chennai): its routes, stops and trips live there and
-- nowhere else in the backend.
corpFeedKey :: DMOC.MerchantOperatingCity -> Text
corpFeedKey merchantOperatingCity = "corp_" <> T.toLower (show merchantOperatingCity.city)

-- | The vehicles the city's routes run with (corporate_shuttle_config.vehicles), smallest first: each a ride-hailing
-- service tier and its seats. A route runs with the smallest that seats its fullest trip unless ops chose another for it;
-- its seats are sold and its run made with that tier. The config check wants at least one ('TripRules.configProblems').
type Vehicles = NE.NonEmpty DRC.ShuttleVehicle

vehiclesOf :: DRC.CorporateShuttleConfig -> Maybe Vehicles
vehiclesOf cfg = NE.sortWith (.seats) <$> NE.nonEmpty (fromMaybe [] cfg.vehicles)

getVehicles :: Id DMOC.MerchantOperatingCity -> Environment.Flow Vehicles
getVehicles cityId = do
  cfg <- getShuttleConfig cityId
  vehiclesOf cfg & fromMaybeM (InvalidRequest "rider_config.corporate_shuttle_config.vehicles must name at least one vehicle")

-- | The smallest vehicle the city has any of that seats this many riders, else the largest it has any of.
vehicleFor :: Vehicles -> Int -> DVST.ServiceTierType
vehicleFor vehicles riders = (.serviceTier) (fromMaybe (largestVehicle vehicles) (find (\v -> v.seats >= riders && v.count /= Just 0) vehicles))

-- | The largest vehicle the city has any of (the config check wants at least one).
largestVehicle :: Vehicles -> DRC.ShuttleVehicle
largestVehicle vehicles = maybe (NE.last vehicles) NE.last (NE.nonEmpty (NE.filter ((/= Just 0) . (.count)) vehicles))

-- | The seats of a vehicle the city runs with; Nothing for a tier it does not.
seatsOf :: Vehicles -> DVST.ServiceTierType -> Maybe Int
seatsOf vehicles tier = (.seats) <$> find ((== tier) . (.serviceTier)) vehicles

-- | The seats of a trip's vehicle; the largest vehicle's for a trip with none yet, or one the city no longer lists.
vehicleSeats :: Vehicles -> Maybe DVST.ServiceTierType -> Int
vehicleSeats vehicles mbTier = fromMaybe (largestVehicle vehicles).seats (mbTier >>= seatsOf vehicles)

smallestVehicle :: Vehicles -> DVST.ServiceTierType
smallestVehicle = (.serviceTier) . NE.head

-- | The company's stop mode, set by ops: True: its employees pick any location; False: one of its GIMS stops. A company
-- without its own mode follows the city's allowNewStops (no city config: GIMS stops).
allowsAnyLocation :: Maybe DRC.CorporateShuttleConfig -> DPassOrganization.PassOrganization -> Bool
allowsAnyLocation mbCfg company = fromMaybe (maybe False (.allowNewStops) mbCfg) company.shuttleAllowAnyLocation

-- | How near a cluster's centre an office is put in it (planner.officeClusterMeters; 2 km when the city leaves it out).
officeClusterMeters :: Maybe DRC.CorporateShuttleConfig -> Double
officeClusterMeters mbCfg = maybe 2000 fromIntegral (mbCfg >>= (.planner) >>= (.officeClusterMeters))

-- | The vehicles a rider may prefer in the form: the ones the city's routes run with that it has any of, smallest first.
offeredVehicles :: DRC.CorporateShuttleConfig -> [DVST.ServiceTierType]
offeredVehicles = maybe [] (map (.serviceTier) . NE.filter ((/= Just 0) . (.count))) . vehiclesOf

-- | The times a list of the config offers, in order and each once.
offeredTimes :: Maybe [TimeOfDay] -> [TimeOfDay]
offeredTimes = sort . nubOrd . fromMaybe []

-- | The city's offset from UTC (rider_config.timeDiffFromUtc), which the shuttle's local-time rules run on; IST when the
-- city has no rider config.
cityTimeDiff :: Id DMOC.MerchantOperatingCity -> Environment.Flow Seconds
cityTimeDiff cityId = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ maybe (Seconds 19800) (\(config :: DRC.RiderConfig) -> config.timeDiffFromUtc) mbRiderConfig
