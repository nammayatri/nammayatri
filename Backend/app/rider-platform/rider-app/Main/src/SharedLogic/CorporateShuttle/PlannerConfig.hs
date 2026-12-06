-- | What the corporate shuttle's route planner goes by, from the city's rider_config.corporateShuttleConfig: the seats, and
-- its optional @planner@ block. A value the block leaves out is the default here. They shape the base routes (the next time
-- they are planned and saved); the autos' seats and fewest riders and the wait at a stop also count for a session's dynamic
-- routes, whose other limits are the feed's sessionReplan (SharedLogic.CorporateShuttle.ReplanConfig).
module SharedLogic.CorporateShuttle.PlannerConfig
  ( PlannerConfig (..),
    defaultPlannerConfig,
    plannerConfigOf,
    plannerProblems,
    baseLimits,
  )
where

import qualified Domain.Types.RiderConfig as DRC
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import qualified SharedLogic.CorporateShuttle.RoutePlanner as RP

data PlannerConfig = PlannerConfig
  { -- | riders one shuttle carries
    seats :: Int,
    -- | the fewest riders a shuttle runs with (a shuttle of fewer seats runs when full)
    minSeats :: Int,
    -- | the furthest anyone walks to their pickup point, along the streets
    walkMeters :: Double,
    -- | someone with nobody else living this close (straight line) is too far to serve
    isolatedMeters :: Double,
    -- | the longest a base route takes from its first stop to the office, or from the office to its last, stops included
    maxRideSecs :: Double,
    -- | how long the shuttle waits at each stop
    stopSecs :: Double,
    -- | an auto's seats, and the fewest riders one runs with
    autoSeats :: Int,
    autoMinSeats :: Int,
    -- | the seat fare of every route
    fare :: HighPrecMoney
  }
  deriving (Show, Eq)

defaultPlannerConfig :: PlannerConfig
defaultPlannerConfig =
  PlannerConfig
    { seats = 6,
      minSeats = 4,
      walkMeters = 300,
      isolatedMeters = 6000,
      maxRideSecs = 40 * 60,
      stopSecs = 60,
      autoSeats = 3,
      autoMinSeats = 2,
      fare = 40
    }

plannerConfigOf :: DRC.CorporateShuttleConfig -> PlannerConfig
plannerConfigOf cfg =
  PlannerConfig
    { seats = cfg.seatsPerShuttle,
      minSeats = from (.minRidersPerShuttle) d.minSeats,
      walkMeters = maybe d.walkMeters fromIntegral (cfg.planner >>= (.maxWalkMeters)),
      isolatedMeters = maybe d.isolatedMeters fromIntegral (cfg.planner >>= (.isolatedMeters)),
      maxRideSecs = maybe d.maxRideSecs ((* 60) . fromIntegral) (cfg.planner >>= (.maxRideMinutes)),
      stopSecs = maybe d.stopSecs fromIntegral (cfg.planner >>= (.stopWaitSec)),
      autoSeats = from (.autoSeats) d.autoSeats,
      autoMinSeats = from (.minRidersPerAuto) d.autoMinSeats,
      fare = from (.seatFare) d.fare
    }
  where
    d = defaultPlannerConfig
    from :: (DRC.ShuttlePlannerConfig -> Maybe a) -> a -> a
    from field whenLeftOut = fromMaybe whenLeftOut (cfg.planner >>= field)

-- | What is wrong with the city's planner settings, if anything.
plannerProblems :: DRC.CorporateShuttleConfig -> [Text]
plannerProblems cfg =
  ["planner.maxWalkMeters must be from 50 to 2000" | p.walkMeters < 50 || p.walkMeters > 2000]
    <> ["planner.isolatedMeters must be positive" | p.isolatedMeters <= 0]
    <> ["planner.maxRideMinutes must be positive" | p.maxRideSecs <= 0]
    <> ["planner.stopWaitSec must be from 0 to 600" | p.stopSecs < 0 || p.stopSecs > 600]
    <> ["planner.minRidersPerShuttle must be at least 1" | p.minSeats < 1]
    <> ["planner.minRidersPerAuto must be from 1 to planner.autoSeats" | p.autoMinSeats < 1 || p.autoMinSeats > p.autoSeats]
    <> ["planner.seatFare must be positive" | p.fare <= 0]
  where
    p = plannerConfigOf cfg

-- | The limits the base routes' shuttles and autos are filled within.
baseLimits :: PlannerConfig -> RP.PlannerLimits
baseLimits p =
  RP.PlannerLimits
    { limitSeats = p.seats,
      limitMinSeats = min p.minSeats p.seats,
      limitMaxRideSecs = p.maxRideSecs,
      limitStopSecs = p.stopSecs,
      limitAutoSeats = p.autoSeats,
      limitAutoMinSeats = p.autoMinSeats,
      limitDriven = mempty
    }
