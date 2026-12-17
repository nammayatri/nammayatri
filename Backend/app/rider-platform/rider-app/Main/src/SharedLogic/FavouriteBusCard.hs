{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Which buses the card shows. The rules mirror the bus tracking screen, so the card and the screen agree.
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
    arrivingBus,
    arrivingPushParams,
  )
where

import BecknV2.FRFS.Enums (ServiceTierType)
import Data.Aeson (Options (..), defaultOptions)
import Data.List (elemIndex, nubBy, sortOn)
import qualified Data.Text as T
import Data.Time (addUTCTime, defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Kernel.Prelude
import Kernel.Utils.Common (Seconds, secondsToNominalDiffTime)

data StopEta = StopEta
  { stopCode :: Text,
    etaSeconds :: Maybe Integer,
    arrivalUnix :: Integer
  }
  deriving (Show, Eq)

data CandidateBus = CandidateBus
  { vehicleNumber :: Text,
    isActiveTrip :: Bool,
    stopEtas :: [StopEta],
    serviceTierType :: Maybe ServiceTierType,
    serviceTierName :: Maybe Text
  }
  deriving (Show, Eq)

data CardBus = CardBus
  { vehicleNumber :: Text,
    etaSeconds :: Maybe Integer,
    arrivalUnix :: Maybe Integer,
    serviceTierType :: Maybe ServiceTierType,
    serviceTierName :: Maybe Text
  }
  deriving (Show, Eq, Generic, FromJSON)

-- The app's content state must use these exact keys, or iOS silently drops the update.
instance ToJSON CardBus where
  toJSON = genericToJSON defaultOptions {omitNothingFields = True}

data CardMode = LIVE | SCHEDULED | NONE
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data CardState = CardState
  { mode :: CardMode,
    buses :: [CardBus]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data CardAttributes = CardAttributes
  { routeCode :: Text,
    routeShortName :: Text,
    stopCode :: Text,
    stopName :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

mkCardState :: [CardBus] -> [CardBus] -> CardState
mkCardState live scheduledBuses
  | not (null live) = CardState LIVE live
  | not (null scheduledBuses) = CardState SCHEDULED scheduledBuses
  | otherwise = CardState NONE []

visibleKey :: CardState -> (CardMode, [(Text, Maybe Integer, Maybe Integer)])
visibleKey state = (state.mode, [(b.vehicleNumber, minutes <$> b.etaSeconds, b.arrivalUnix) | b <- state.buses])
  where
    minutes secs = max 0 ((secs + 30) `div` 60)

-- | Push only on a visible change: ETAs are compared in rounded minutes.
shouldPush :: Maybe CardState -> CardState -> Bool
shouldPush lastSent new = fmap visibleKey lastSent /= Just (visibleKey new)

isUrgent :: CardState -> Bool
isUrgent state = state.mode == LIVE && any (maybe False (< urgentEtaSeconds) . (.etaSeconds)) (take 1 state.buses)
  where
    urgentEtaSeconds = 120

maxCardBuses :: Int
maxCardBuses = 2

maxListedBusesPerRoute :: Int
maxListedBusesPerRoute = 3

-- | Runs before any other filtering, as routeServiceability does (passed buses count towards the limit).
nearestFirst :: Ord distance => Int -> [(Maybe distance, a)] -> [a]
nearestFirst limit = take limit . map snd . sortOn fst

cardRows :: [CardBus] -> [CardBus]
cardRows ordered =
  take maxCardBuses . nubBy sameVehicle . filter hasNumber $ take maxListedBusesPerRoute ordered
  where
    sameVehicle :: CardBus -> CardBus -> Bool
    sameVehicle a b = a.vehicleNumber == b.vehicleNumber
    hasNumber :: CardBus -> Bool
    hasNumber b = not (T.null b.vehicleNumber)

-- | @routeStops@ are in route order. Vehicle number breaks ties so the order does not flip between polls.
pickLiveBuses :: Integer -> Text -> Integer -> [Text] -> [CandidateBus] -> [CardBus]
pickLiveBuses nowUnix stop thresholdSecs routeStops buses =
  cardRows . map snd . sortOn fst $ mapMaybe candidate buses
  where
    candidate bus = do
      guard (not (crossed bus))
      (stopsToGo, stopEta) <- findStop stop bus.stopEtas
      let eta = liveEtaSeconds nowUnix stopEta
      guard (eta < thresholdSecs)
      -- (sort key: fewest stops away, then soonest, then vehicle number; the card row)
      pure ((stopsToGo, eta, bus.vehicleNumber), toCardBus bus (Just eta) Nothing)
    -- Only judged when both stops are on the route's list, as on the screen.
    crossed :: CandidateBus -> Bool
    crossed bus = fromMaybe False $ do
      next <- listToMaybe bus.stopEtas
      nextIndex <- elemIndex next.stopCode routeStops
      riderIndex <- elemIndex stop routeStops
      pure (nextIndex > riderIndex)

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
      -- (sort key: earliest arrival, then vehicle number; the card row)
      pure ((stopEta.arrivalUnix, bus.vehicleNumber), toCardBus bus Nothing (Just stopEta.arrivalUnix))
    -- A stop missing from the route's list counts as before every stop, as on the screen.
    startsBeyondStop :: CandidateBus -> Bool
    startsBeyondStop bus =
      positionOf stop < maybe (-1) (positionOf . (.stopCode)) (listToMaybe bus.stopEtas)
    positionOf :: Text -> Int
    positionOf code = fromMaybe (-1) (elemIndex code routeStops)

-- | A live bus has an ETA, a scheduled one an arrival time.
toCardBus :: CandidateBus -> Maybe Integer -> Maybe Integer -> CardBus
toCardBus bus etaSeconds arrivalUnix =
  CardBus
    { vehicleNumber = bus.vehicleNumber,
      etaSeconds,
      arrivalUnix,
      serviceTierType = bus.serviceTierType,
      serviceTierName = bus.serviceTierName
    }

findStop :: Text -> [StopEta] -> Maybe (Int, StopEta)
findStop stop stopEtas = listToMaybe [(i, e) | (i, e) <- zip [0 ..] stopEtas, e.stopCode == stop]

liveEtaSeconds :: Integer -> StopEta -> Integer
liveEtaSeconds nowUnix stopEta = case stopEta.etaSeconds of
  Just s | s /= 0 -> s
  _ -> max 0 (stopEta.arrivalUnix - nowUnix)

data PushKind = PushLive | PushScheduled | PushNoBus
  deriving (Show, Eq)

-- | etaText is English ("3 mins, 5 mins"); etaMinutes is bare numbers ("3, 5") for other languages' templates.
pushContent :: Seconds -> CardAttributes -> CardState -> (PushKind, [(Text, Text)])
pushContent timeDiffFromUtc attributes state = case state.mode of
  LIVE | not (null etas) -> (PushLive, base <> [("etaText", T.intercalate ", " (map minutesText etas)), ("etaMinutes", T.intercalate ", " (map (show . minutesOf) etas))])
  SCHEDULED | not (null arrivals) -> (PushScheduled, base <> [("timeText", T.intercalate ", " (map timeText arrivals))])
  _ -> (PushNoBus, base)
  where
    base = [("routeName", attributes.routeShortName), ("stopName", attributes.stopName)]
    etas = mapMaybe (.etaSeconds) state.buses
    arrivals = mapMaybe (.arrivalUnix) state.buses
    minutesOf secs = max 1 ((secs + 59) `div` 60)
    minutesText secs = let m = minutesOf secs in if m == 1 then "1 min" else show m <> " mins"
    timeText unix =
      T.pack . formatTime defaultTimeLocale "%-I:%M %p" . addUTCTime (secondsToNominalDiffTime timeDiffFromUtc) $
        posixSecondsToUTCTime (fromInteger unix)

-- | The nearest live bus once it is within @alertSecs@ of the stop, unless already closer than @minSecs@. 0 turns it off.
arrivingBus :: Integer -> Integer -> CardState -> Maybe CardBus
arrivingBus alertSecs minSecs state
  | state.mode /= LIVE || alertSecs <= 0 = Nothing
  | otherwise = case state.buses of
    bus : _ | Just eta <- bus.etaSeconds, eta <= alertSecs && eta >= minSecs -> Just bus
    _ -> Nothing

arrivingPushParams :: CardAttributes -> CardBus -> [(Text, Text)]
arrivingPushParams attributes bus =
  [ ("routeName", attributes.routeShortName),
    ("stopName", attributes.stopName),
    ("vehicleNumber", bus.vehicleNumber),
    ("serviceTierName", fromMaybe "" bus.serviceTierName),
    ("etaMinutes", maybe "" (\secs -> show (max 1 ((secs + 59) `div` 60))) bus.etaSeconds)
  ]
