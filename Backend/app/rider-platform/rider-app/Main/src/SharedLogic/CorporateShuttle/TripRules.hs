-- | Pure rules of the corporate shuttle's ride card, kept apart from IO so they can be unit-tested
-- (test/CorporateShuttleTripRulesTests.hs). Every time is measured back from when the rider boards (the shuttle's time
-- at the stop they get on at), using the city's rider_config.corporateShuttleConfig:
--
-- * X showRideBeforeSec      the ride shows as an upcoming ride; a session's plan is fixed this long before its first
--                            departure, so every rider's trip is known by the time their ride shows;
-- * Y changeWindowSec        cancel and reschedule close; the ticket is issued after it;
-- * K driverDetailsBeforeSec the driver and vehicle from the ticket booking show.
module SharedLogic.CorporateShuttle.TripRules
  ( configProblems,
    planFixAt,
    confirmBy,
    showRideFrom,
    changeWindowClosesAt,
    driverDetailsFrom,
    rideVisible,
    changeOpen,
    driverDetailsDue,
    freeSeats,
    takeVehicle,
    pausedOn,
    startedOn,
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
import qualified Domain.Types.ShuttleInterest as DShuttleInterest
import Kernel.Prelude
import Kernel.Types.Common (Seconds (..))
import SharedLogic.CorporateShuttle.Planning (plannerProblems)

-- | What is wrong with a city's config, if anything. The change window must close no earlier than the ride shows (Y at
-- most X): else the ride would show with its cancel and reschedule already closed.
configProblems :: DRC.CorporateShuttleConfig -> [Text]
configProblems cfg =
  ["showRideBeforeSec must be positive" | cfg.showRideBeforeSec <= 0]
    <> ["changeWindowSec must not be negative" | cfg.changeWindowSec < 0]
    <> ["driverDetailsBeforeSec must not be negative" | cfg.driverDetailsBeforeSec < 0]
    <> ["changeWindowSec must not be more than showRideBeforeSec" | cfg.changeWindowSec > cfg.showRideBeforeSec]
    <> ["confirmBeforeSec must be from 0 to showRideBeforeSec" | Just secs <- [cfg.confirmBeforeSec], secs < 0 || secs > cfg.showRideBeforeSec]
    <> ["vehicles must name at least one vehicle (a service tier and its seats)" | null vehicles]
    <> ["vehicles: every vehicle seats at least 1" | any ((< 1) . (.seats)) vehicles]
    <> ["vehicles: a service tier is named twice" | length (nubOrd (map (.serviceTier) vehicles)) /= length vehicles]
    <> ["vehicles: every vehicle runs with at least 1 rider and no more than its seats" | any (\v -> v.minRiders < 1 || v.minRiders > v.seats) vehicles]
    <> ["vehicles: how many there are must not be negative" | any (maybe False (< 0) . (.count)) vehicles]
    <> ["vehicles: at least one must be available" | not (null vehicles), all ((== Just 0) . (.count)) vehicles]
    <> plannerProblems cfg
  where
    vehicles = fromMaybe [] cfg.vehicles

before :: Int -> UTCTime -> UTCTime
before secs = addUTCTime (negate (fromIntegral secs))

-- | When a session's plan is fixed: X before its first departure.
planFixAt :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
planFixAt cfg = before cfg.showRideBeforeSec

-- | When a closed session ops have not confirmed is confirmed on the default plan: two hours before its first departure unless
-- the city says otherwise, and never before its window closes.
confirmBy :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
confirmBy cfg = before (min cfg.showRideBeforeSec (fromMaybe (2 * 3600) cfg.confirmBeforeSec))

showRideFrom :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
showRideFrom cfg = before cfg.showRideBeforeSec

changeWindowClosesAt :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
changeWindowClosesAt cfg = before cfg.changeWindowSec

driverDetailsFrom :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
driverDetailsFrom cfg = before cfg.driverDetailsBeforeSec

-- | Shown from X before boarding until the shuttle reaches the rider's last stop.
rideVisible :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime -> UTCTime -> Bool
rideVisible cfg now boarding arrival = showRideFrom cfg boarding <= now && now < arrival

-- | Cancel and reschedule are open strictly before Y before boarding.
changeOpen :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime -> Bool
changeOpen cfg now boarding = now < changeWindowClosesAt cfg boarding

driverDetailsDue :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime -> Bool
driverDetailsDue cfg now boarding = driverDetailsFrom cfg boarding <= now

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

-- | Whether the rider paused the shuttle on this (local) date: from pausedFrom through pausedUntil, or from pausedFrom on
-- when no end was given.
pausedOn :: Day -> DShuttleInterest.ShuttleInterest -> Bool
pausedOn date i = maybe False (\from -> from <= date && maybe True (date <=) i.pausedUntil) i.pausedFrom

-- | Whether the rider's subscription has started by this (local) date: they set a start date on or before it.
startedOn :: Day -> DShuttleInterest.ShuttleInterest -> Bool
startedOn date i = maybe False (<= date) i.startDate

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
