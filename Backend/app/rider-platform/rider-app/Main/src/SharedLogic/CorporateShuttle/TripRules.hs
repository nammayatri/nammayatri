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
    showRideFrom,
    changeWindowClosesAt,
    driverDetailsFrom,
    rideVisible,
    changeOpen,
    driverDetailsDue,
    freeSeats,
    pausedOn,
  )
where

import Data.Time (Day, addUTCTime)
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ShuttleInterest as DShuttleInterest
import Kernel.Prelude

-- | What is wrong with a city's config, if anything. The change window must close no earlier than the ride shows (Y at
-- most X): else the ride would show with its cancel and reschedule already closed.
configProblems :: DRC.CorporateShuttleConfig -> [Text]
configProblems cfg =
  ["showRideBeforeSec must be positive" | cfg.showRideBeforeSec <= 0]
    <> ["changeWindowSec must not be negative" | cfg.changeWindowSec < 0]
    <> ["driverDetailsBeforeSec must not be negative" | cfg.driverDetailsBeforeSec < 0]
    <> ["seatsPerShuttle must be at least 1" | cfg.seatsPerShuttle < 1]
    <> ["changeWindowSec must not be more than showRideBeforeSec" | cfg.changeWindowSec > cfg.showRideBeforeSec]

before :: Int -> UTCTime -> UTCTime
before secs = addUTCTime (negate (fromIntegral secs))

-- | When a session's plan is fixed: X before its first departure.
planFixAt :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
planFixAt cfg = before cfg.showRideBeforeSec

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

-- | Seats left on a trip with this many riders.
freeSeats :: DRC.CorporateShuttleConfig -> Int -> Int
freeSeats cfg riders = max 0 (cfg.seatsPerShuttle - riders)

-- | Whether the rider paused the shuttle on this (local) date: from pausedFrom through pausedUntil, or from pausedFrom on
-- when no end was given.
pausedOn :: Day -> DShuttleInterest.ShuttleInterest -> Bool
pausedOn date i = maybe False (\from -> from <= date && maybe True (date <=) i.pausedUntil) i.pausedFrom
