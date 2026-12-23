-- | Pure rules of the corporate shuttle, kept apart from IO so they can be unit-tested
-- (test/CorporateShuttleTripRulesTests.hs): when a session is finalised, free seats, which vehicle takes a trip, config
-- checks and the city's clock. A session is finalised finaliseBeforeSec (the city's rider_config.corporateShuttleConfig)
-- before its first shuttle leaves: from then its riders' seats are scheduled rides, which they cancel or move until they
-- board; before it, a change goes through their recurring trip.
module SharedLogic.CorporateShuttle.TripRules
  ( configProblems,
    finaliseAt,
    freeSeats,
    takeVehicle,
    localDay,
    localMidnightUtc,
    departureAt,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Time (Day, addUTCTime)
import qualified Data.Time as DT
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ServiceTierType as DVST
import Kernel.Prelude
import Kernel.Types.Common (Seconds (..))
import SharedLogic.CorporateShuttle.Planning (plannerProblems)

-- | What is wrong with a city's config, if anything.
configProblems :: DRC.CorporateShuttleConfig -> [Text]
configProblems cfg =
  ["finaliseBeforeSec must be positive" | cfg.finaliseBeforeSec <= 0]
    <> ["vehicles must name at least one vehicle (a service tier and its seats)" | null vehicles]
    <> ["vehicles: every vehicle seats at least 1" | any ((< 1) . (.seats)) vehicles]
    <> ["vehicles: a service tier is named twice" | length (nubOrd (map (.serviceTier) vehicles)) /= length vehicles]
    <> ["vehicles: every vehicle runs with at least 1 rider and no more than its seats" | any (\v -> v.minRiders < 1 || v.minRiders > v.seats) vehicles]
    <> ["vehicles: how many there are must not be negative" | any (maybe False (< 0) . (.count)) vehicles]
    <> ["vehicles: at least one must be available" | not (null vehicles), all ((== Just 0) . (.count)) vehicles]
    <> ["etaNotifications.thresholdsMinutes must each be from 1 to 120" | Just eta <- [cfg.etaNotifications], any (\t -> t < 1 || t > 120) eta.thresholdsMinutes]
    <> ["etaNotifications.checkIntervalSec must be at least 15" | Just eta <- [cfg.etaNotifications], maybe False (< 15) eta.checkIntervalSec]
    <> plannerProblems cfg
  where
    vehicles = fromMaybe [] cfg.vehicles

before :: Int -> UTCTime -> UTCTime
before secs = addUTCTime (negate (fromIntegral secs))

-- | When a session is finalised by itself: finaliseBeforeSec before its first departure.
finaliseAt :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
finaliseAt cfg = before cfg.finaliseBeforeSec

-- | Seats left on a trip of a vehicle with this many seats and this many riders.
freeSeats :: Int -> Int -> Int
freeSeats seats riders = max 0 (seats - riders)

-- | A vehicle for this many riders (from its fewest to its seats) out of those still free, and what is left: the preferred
-- one when it does, else the smallest. Nothing when none does.
takeVehicle :: Maybe DVST.ServiceTierType -> Int -> [DRC.ShuttleVehicle] -> Maybe (DVST.ServiceTierType, [DRC.ShuttleVehicle])
takeVehicle preferred riders free = (\v -> (v.serviceTier, map (without v) free)) <$> (find ((== preferred) . Just . (.serviceTier)) able <|> listToMaybe able)
  where
    able = sortOn (.seats) (filter (\v -> maybe True (> 0) v.count && riders >= v.minRiders && riders <= v.seats) free)
    without :: DRC.ShuttleVehicle -> DRC.ShuttleVehicle -> DRC.ShuttleVehicle
    without taken v = if v.serviceTier == taken.serviceTier then v {DRC.count = subtract 1 <$> v.count} else v

-- Local time: every rule above runs on the city's clock (rider_config.timeDiffFromUtc), as the planner does.

-- | The local day a UTC instant falls on.
localDay :: Seconds -> UTCTime -> Day
localDay timeDiff t = DT.utctDay $ addUTCTime (fromIntegral timeDiff.getSeconds) t

-- | Local midnight of a day, as UTC.
localMidnightUtc :: Seconds -> Day -> UTCTime
localMidnightUtc timeDiff day = addUTCTime (negate $ fromIntegral timeDiff.getSeconds) (DT.UTCTime day 0)

-- | GTFS departure: seconds after local midnight of the service day (may exceed 24h for a late trip).
departureAt :: Seconds -> Day -> Int -> UTCTime
departureAt timeDiff day secondsAfterMidnight = addUTCTime (fromIntegral secondsAfterMidnight) (localMidnightUtc timeDiff day)
