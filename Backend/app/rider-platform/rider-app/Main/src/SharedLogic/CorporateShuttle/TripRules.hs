-- | Pure rules of the corporate shuttle, kept apart from IO so they can be unit-tested
-- (test/CorporateShuttleTripRulesTests.hs): when a session is finalised, free seats, which vehicle takes a trip, config
-- checks and the city's clock. A session is finalised finaliseBeforeSec (the city's rider_config.corporateShuttleConfig)
-- before its first shuttle leaves: from then its riders' seats are scheduled rides, which they cancel or move until they
-- board; before it, a change goes through their recurring trip.
module SharedLogic.CorporateShuttle.TripRules
  ( configProblems,
    finaliseAt,
    sessionOver,
    boardingLongPast,
    seatLapsed,
    seatOfEndedTrip,
    eveningMinutes,
    boardingFrom,
    freeSeats,
    takeVehicle,
    localDay,
    localMidnightUtc,
    departureAt,
    runRemade,
    nextOwnCode,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import qualified Data.Text as T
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
    <> plannerProblems cfg
  where
    vehicles = fromMaybe [] cfg.vehicles

before :: Int -> UTCTime -> UTCTime
before secs = addUTCTime (negate (fromIntegral secs))

-- | When a session is finalised by itself: finaliseBeforeSec before its first departure.
finaliseAt :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime
finaliseAt cfg = before cfg.finaliseBeforeSec

-- | A session is over once its first shuttle has left and its day has ended: until then ops can still finalise it, late.
sessionOver :: Seconds -> UTCTime -> Day -> UTCTime -> Bool
sessionOver timeDiff now date departure = departure <= now && localDay timeDiff now > date

-- | Whether a boarding time was more than 3 hours ago: a seat nobody drove by then has no shuttle coming for it.
boardingLongPast :: UTCTime -> UTCTime -> Bool
boardingLongPast now boardAt = boardAt < before (3 * 3600) now

-- | Whether no shuttle is coming for a seat any more, by its boarding time. A seat not on a trip has none (its booking
-- starts at the session's start for want of one): it is by the session's end.
seatLapsed :: UTCTime -> UTCTime -> Maybe UTCTime -> Bool
seatLapsed now sessionEnd = boardingLongPast now . fromMaybe sessionEnd

-- | Whether a seat is one of the recurring trip that ended then, by when the seat was made and put on its shuttle: one made
-- later is of a trip the rider asked for since. One ops gave by hand can be a row made before, so it goes by when they did.
seatOfEndedTrip :: UTCTime -> Bool -> UTCTime -> UTCTime -> Bool
seatOfEndedTrip endedAt byHand madeAt placedAt = (if byHand then placedAt else madeAt) <= endedAt

-- | An evening time in minutes after the service day's midnight: one earlier on the clock than noon is past midnight.
eveningMinutes :: Int -> Int
eveningMinutes minutes = if minutes < 720 then minutes + 1440 else minutes

-- | A seat's boarding time by its session's start: seats made before eveningMinutes have one past midnight on the service
-- day itself, so before their session. It is the next day.
boardingFrom :: UTCTime -> UTCTime -> UTCTime
boardingFrom sessionStart boardAt = if boardAt < sessionStart then addUTCTime (24 * 3600) boardAt else boardAt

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

-- | Whether a run already with the driver platform has to be made again for its route's new stops: it starts elsewhere or
-- at another time, or its stops come in another order or by another name. Only stops with riders count (before, after: each
-- one's code, name and time), as only those are the driver's; a stop taken off, or one more on the way, joins the run as it is.
runRemade :: [(Text, Text, Int)] -> [(Text, Text, Int)] -> Int -> Int -> Bool
runRemade before' after startBefore startAfter
  | null before' || null after = False
  | otherwise = startBefore /= startAfter || shared before' (codes after) /= shared after (codes before')
  where
    codes stops = [code | (code, _, _) <- stops]
    shared stops others = [(code, name) | (code, name, _) <- stops, code `elem` others]

-- | A code of its own under the prefix: one past the highest number any of the codes has, so never one in use.
nextOwnCode :: Text -> [Text] -> Text
nextOwnCode prefix codes = prefix <> show (1 + maximum (0 : mapMaybe (\code -> T.stripPrefix prefix code >>= readMaybe . T.unpack) codes) :: Int)
