{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Which buses the favourite-bus card shows. Pure, so the rules are easy to test. They mirror the filters the
-- bus tracking screen applies to the routeServiceability response, so a bus on the card is also on that screen.
module SharedLogic.FavouriteBusCard
  ( CardBus (..),
    CandidateBus (..),
    StopEta (..),
    CardMode (..),
    CardState (..),
    CardAttributes (..),
    mkCardState,
    shouldPush,
    isUrgent,
    maxCardBuses,
    maxListedBusesPerRoute,
    nearestFirst,
    pickLiveBuses,
    pickScheduledBuses,
    PushKind (..),
    pushContent,
  )
where

import Data.Aeson (Options (..), defaultOptions)
import Data.List (elemIndex, nubBy, sortOn)
import qualified Data.Text as T
import Data.Time (addUTCTime, defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Kernel.Prelude
import Kernel.Utils.Common (Seconds, secondsToNominalDiffTime)

-- | A bus's expected arrival at one stop.
data StopEta = StopEta
  { stopCode :: Text,
    etaSeconds :: Maybe Integer,
    arrivalUnix :: Integer
  }
  deriving (Show, Eq)

-- | A live or scheduled bus, with its remaining stops in route order.
data CandidateBus = CandidateBus
  { vehicleNumber :: Text,
    isActiveTrip :: Bool,
    stopEtas :: [StopEta]
  }
  deriving (Show, Eq)

-- | One row on the card. LIVE rows carry etaSeconds, SCHEDULED rows carry arrivalUnix.
data CardBus = CardBus
  { vehicleNumber :: Text,
    etaSeconds :: Maybe Integer,
    arrivalUnix :: Maybe Integer
  }
  deriving (Show, Eq, Generic, FromJSON)

-- A field that does not apply to the mode is left out, so LIVE rows have no arrivalUnix and SCHEDULED rows no
-- etaSeconds. The app's content state must use these exact keys, or iOS drops the update without any error.
instance ToJSON CardBus where
  toJSON = genericToJSON defaultOptions {omitNothingFields = True}

-- | What the card shows. The app renders the text itself (minutes, AM/PM, the no-buses message).
data CardMode = LIVE | SCHEDULED | NONE
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The changing part of the card (the Live Activity content state, and the Android data message).
data CardState = CardState
  { mode :: CardMode,
    buses :: [CardBus]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The fixed part of the card, sent once when the card starts.
data CardAttributes = CardAttributes
  { routeCode :: Text,
    routeShortName :: Text,
    stopCode :: Text,
    stopName :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Live buses win; otherwise scheduled ones; otherwise nothing to show.
mkCardState :: [CardBus] -> [CardBus] -> CardState
mkCardState live scheduledBuses
  | not (null live) = CardState LIVE live
  | not (null scheduledBuses) = CardState SCHEDULED scheduledBuses
  | otherwise = CardState NONE []

-- | What the rider can see on the card: the mode, and for each bus the vehicle with its rounded minutes (live) or its
-- scheduled arrival. Two states with the same key look the same on the phone.
visibleKey :: CardState -> (CardMode, [(Text, Maybe Integer, Maybe Integer)])
visibleKey state = (state.mode, [(b.vehicleNumber, minutes <$> b.etaSeconds, b.arrivalUnix) | b <- state.buses])
  where
    minutes secs = max 0 ((secs + 30) `div` 60)

-- | Push only when something the rider can see changed since the last push that went out (Nothing: none yet).
-- 6 min 10 s and 5 min 40 s both show "6 mins", so they need no push.
shouldPush :: Maybe CardState -> CardState -> Bool
shouldPush lastSent new = fmap visibleKey lastSent /= Just (visibleKey new)

-- | A live bus is under two minutes away: worth a high-priority push.
isUrgent :: CardState -> Bool
isUrgent state = state.mode == LIVE && any (maybe False (< urgentEtaSeconds) . (.etaSeconds)) (take 1 state.buses)
  where
    urgentEtaSeconds = 120

maxCardBuses :: Int
maxCardBuses = 2

-- | How many buses of a route the tracking screen lists (its limitPerRoute), cut before repeated vehicles are removed.
maxListedBusesPerRoute :: Int
maxListedBusesPerRoute = 3

-- | The live buses routeServiceability returns for a route: the @limit@ nearest to the rider's stop, passed ones
-- included, so this runs before any other filtering. Each bus comes with its distance in metres; Nothing for every bus
-- (the stop has no coordinates) keeps the order they came in.
nearestFirst :: Ord distance => Int -> [(Maybe distance, a)] -> [a]
nearestFirst limit = take limit . map snd . sortOn fst

-- | The card's rows from buses already in the screen's order: the screen's per-route limit, then one row per vehicle
-- (a vehicle with no number is not listed), then the first two.
cardRows :: [CardBus] -> [CardBus]
cardRows ordered =
  take maxCardBuses . nubBy sameVehicle . filter hasNumber $ take maxListedBusesPerRoute ordered
  where
    sameVehicle :: CardBus -> CardBus -> Bool
    sameVehicle a b = a.vehicleNumber == b.vehicleNumber
    hasNumber :: CardBus -> Bool
    hasNumber b = not (T.null b.vehicleNumber)

-- | Live buses that have not passed the stop and arrive within the threshold. Nearest first (fewest stops to go,
-- then soonest, then vehicle number so the order does not flip between polls). @routeStops@ are the route's stop codes
-- in order; a bus whose next stop comes after the rider's stop there has passed it.
pickLiveBuses :: Integer -> Text -> Integer -> [Text] -> [CandidateBus] -> [CardBus]
pickLiveBuses nowUnix stop thresholdSecs routeStops buses =
  cardRows . map snd . sortOn fst $ mapMaybe candidate buses
  where
    candidate bus = do
      guard (not (crossed bus))
      (stopsToGo, stopEta) <- findStop stop bus.stopEtas
      let eta = liveEtaSeconds nowUnix stopEta
      guard (eta < thresholdSecs)
      pure ((stopsToGo, eta, bus.vehicleNumber), CardBus {vehicleNumber = bus.vehicleNumber, etaSeconds = Just eta, arrivalUnix = Nothing})
    -- Only judged when both stops are on the route's list, as on the screen.
    crossed :: CandidateBus -> Bool
    crossed bus = fromMaybe False $ do
      next <- listToMaybe bus.stopEtas
      nextIndex <- elemIndex next.stopCode routeStops
      riderIndex <- elemIndex stop routeStops
      pure (nextIndex > riderIndex)

-- | Trips that have not started, start at or before the rider's stop, reach it in the future and within the threshold.
-- Soonest first.
pickScheduledBuses :: Integer -> Text -> Integer -> [Text] -> [CandidateBus] -> [CardBus]
pickScheduledBuses nowUnix stop thresholdSecs routeStops buses =
  cardRows . map snd . sortOn fst $ mapMaybe candidate buses
  where
    candidate bus = do
      guard (not bus.isActiveTrip)
      guard (not (startsBeyondStop bus))
      (_, stopEta) <- findStop stop bus.stopEtas
      let wait = stopEta.arrivalUnix - nowUnix
      guard (wait > 0 && wait < thresholdSecs)
      pure ((stopEta.arrivalUnix, bus.vehicleNumber), CardBus {vehicleNumber = bus.vehicleNumber, etaSeconds = Nothing, arrivalUnix = Just stopEta.arrivalUnix})
    -- A stop missing from the route's list counts as before every stop, as on the screen.
    startsBeyondStop :: CandidateBus -> Bool
    startsBeyondStop bus =
      positionOf stop < maybe (-1) (positionOf . (.stopCode)) (listToMaybe bus.stopEtas)
    positionOf :: Text -> Int
    positionOf code = fromMaybe (-1) (elemIndex code routeStops)

-- | The stop's position among the bus's remaining stops, and its entry. Nothing when the bus has passed it.
findStop :: Text -> [StopEta] -> Maybe (Int, StopEta)
findStop stop stopEtas = listToMaybe [(i, e) | (i, e) <- zip [0 ..] stopEtas, e.stopCode == stop]

-- | Same as the app: a non-zero eta_seconds wins, otherwise time to the arrival, never negative.
liveEtaSeconds :: Integer -> StopEta -> Integer
liveEtaSeconds nowUnix stopEta = case stopEta.etaSeconds of
  Just s | s /= 0 -> s
  _ -> max 0 (stopEta.arrivalUnix - nowUnix)

-- | Which static sentence a reminder push uses. Same split as the card modes.
data PushKind = PushLive | PushScheduled | PushNoBus
  deriving (Show, Eq)

-- | The sentence a push carries and the words that fill it, for riders whose phone cannot show the card. LIVE fills in
-- the minutes as English text ("3 mins, 5 mins", etaText) and as bare numbers ("3, 5", etaMinutes) for templates in
-- other languages to add their own word for minutes. SCHEDULED the times of day in the rider's local time ("8:15 AM, 8:40 AM"). A mode with
-- nothing to fill falls back to the no-buses sentence.
pushContent :: Seconds -> CardAttributes -> CardState -> (PushKind, [(Text, Text)])
pushContent timeDiffFromUtc attributes state = case state.mode of
  LIVE | not (null etas) -> (PushLive, base <> [("etaText", T.intercalate ", " (map minutesText etas)), ("etaMinutes", T.intercalate ", " (map (show . minutesOf) etas))])
  SCHEDULED | not (null arrivals) -> (PushScheduled, base <> [("timeText", T.intercalate ", " (map timeText arrivals))])
  _ -> (PushNoBus, base)
  where
    base = [("routeName", attributes.routeShortName), ("stopName", attributes.stopName)]
    etas = mapMaybe (.etaSeconds) state.buses
    arrivals = mapMaybe (.arrivalUnix) state.buses
    -- rounded up, at least one
    minutesOf secs = max 1 ((secs + 59) `div` 60)
    minutesText secs = let m = minutesOf secs in if m == 1 then "1 min" else show m <> " mins"
    timeText unix =
      T.pack . formatTime defaultTimeLocale "%-I:%M %p" . addUTCTime (secondsToNominalDiffTime timeDiffFromUtc) $
        posixSecondsToUTCTime (fromInteger unix)
