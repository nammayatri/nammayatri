-- | A corporate shuttle plan: its routes ('PlannedRoute', each with its stops) and its trips ('PlanTrip', one per trip
-- and weekday). Only in memory and in the plans kept in Redis (base, FR, DR, and each session's plan under 'sessionKey');
-- there is no table (GIMS has the base). The fields and their JSON are what the plans have always been stored with, so a
-- plan already in Redis still reads. SharedLogic.CorporateShuttle.Sessions makes and keeps plans; Trips reads a kept
-- plan's riders ('planRiders').
module SharedLogic.CorporateShuttle.PlanTrip
  ( PlanTrip (..),
    PlannedRoute (..),
    PlannedStop (..),
    Plan,
    plannerVersion,
    sessionKey,
    planRiders,
    routeRiders,
  )
where

import qualified Data.Map.Strict as Map
import Data.Time (Day)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified "this" Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.ServiceTierType as DVST
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import Kernel.Prelude
import Kernel.Types.Id

-- | One trip of a plan on one weekday: its id, day, route, departure and how many ride it.
data PlanTrip = PlanTrip
  { createdAt :: UTCTime,
    day :: Text, -- lower-case day name, e.g. monday
    departure :: Text, -- HH:MM from the route's first stop
    feedKey :: Text, -- corp_<city>
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    riders :: Int, -- employees planned on this trip that day
    routeCode :: Text, -- CORP-<ORG>-<n>
    tripId :: Text, -- <route>-<HHMM>, as in the GTFS feed
    updatedAt :: UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)

-- | A planned route: one company's, in the city's corp feed: one direction (a morning route and an evening route are two
-- routes, two route ids).
-- tripSlots: per trip id, the slot time its employees asked for (HH:MM) and its direction (TO_OFFICE / FROM_OFFICE).
-- tripRiders: per trip id and day, the riders on it (the plan for the riders coming keeps every route and trip id).
-- vehicleServiceTier: the vehicle the route runs with: the one ops set on the route in GIMS (its route tag) when the base
-- was read from there, else the planner's (by its fullest trip); Nothing only in a plan kept before routes had one. Read
-- it with Sessions.routeTier.
data PlannedRoute = PlannedRoute {routeCode :: Text, routeKind :: Text, passOrganizationId :: Id DPassOrganization.PassOrganization, name :: Text, stops :: [PlannedStop], shape :: [[Double]], distanceMeters :: Int, tripSlots :: Map.Map Text (Text, Text), tripRiders :: Map.Map (Text, Text) [Text], vehicleServiceTier :: Maybe DVST.ServiceTierType}
  deriving (Generic, ToJSON, FromJSON)

-- | stopRiders: the route's riders who board or leave at the stop (none at the office).
data PlannedStop = PlannedStop {stopCode :: Text, name :: Text, lat :: Double, lon :: Double, minutesFromStart :: Int, isOffice :: Bool, stopRiders :: [Text]}
  deriving (Generic, ToJSON, FromJSON)

type Plan = [(PlannedRoute, [PlanTrip])]

-- | The version of what is kept beside the plans (the sessions and the saved base): a new planner leaves them as they are.
plannerVersion :: Text
plannerVersion = "v15"

-- | Where a session's plan is kept once it is fixed (Sessions.savePlan).
sessionKey :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
sessionKey cityId date session = "CorporateShuttle:Session:" <> plannerVersion <> ":" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | Every rider a plan places (person ids), on any of its trips or stops, any day.
planRiders :: Plan -> [Text]
planRiders = concatMap (routeRiders . fst)

-- | Every rider a route places: on its trips and at its stops.
routeRiders :: PlannedRoute -> [Text]
routeRiders route = concat (Map.elems route.tripRiders) <> concatMap (.stopRiders) route.stops
