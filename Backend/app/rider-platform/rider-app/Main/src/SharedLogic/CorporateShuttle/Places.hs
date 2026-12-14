-- | A corporate shuttle rider's places, each way: where the morning shuttle picks them up (their home) and where the
-- evening one drops them, and the stop each way. They live in the shared location tables: a location row each, mapped to
-- the rider with tag SHUTTLE_INTEREST and entityId = their person id, at these orders:
--
--   0  the morning pickup (home)          2  the morning stop
--   1  the evening drop                   3  the evening stop
--
-- When the evening drop is the morning pickup, order 1 maps the same location row as order 0, and order 3 the same as
-- order 2: one place, one stop, both ways. A stop is a location row whose title is its name and whose extras hold its code
-- (as the shuttle's trips keep their stops, SharedLogic.CorporateShuttle.Trips). No mapping at order 2 or 3: no stop that
-- way yet (an own location the planner has not given a stop).
--
-- The shuttle_interest row's pickup and stop columns keep a copy of the morning places, written with them: a row whose
-- places were never written here (no order 0 mapping) is read from those columns, the evening the same as the morning.
module SharedLogic.CorporateShuttle.Places
  ( Home (..),
    Stop (..),
    Places (..),
    fromColumns,
    withMorningColumns,
    sameHome,
    sameWay,
    homeOf,
    stopOf,
    pointOf,
    sessionView,
    load,
    loadAll,
    save,
    toJsonPairs,
    parseEvening,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Domain.Types.Location as DL
import Domain.Types.LocationAddress (LocationAddress (..))
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.ShuttleInterest as DShuttleInterest
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Utils as DU
import qualified Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.LocationMapping as SLM
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM

-- | A home-side place: where it is and its address.
data Home = Home {lat :: Double, lon :: Double, address :: Text}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | A stop: its code (a GIMS stop code, or the one the planner gave an own location), name and place.
data Stop = Stop {code :: Text, name :: Text, lat :: Double, lon :: Double}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

data Places = Places
  { morningHome :: Home,
    eveningHome :: Home,
    morningStop :: Maybe Stop,
    eveningStop :: Maybe Stop
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

morningHomeOrder, eveningHomeOrder, morningStopOrder, eveningStopOrder :: Int
morningHomeOrder = 0
eveningHomeOrder = 1
morningStopOrder = 2
eveningStopOrder = 3

-- | The places the row's columns keep: the morning ones, the evening the same.
fromColumns :: DShuttleInterest.ShuttleInterest -> Places
fromColumns i =
  Places
    { morningHome = home,
      eveningHome = home,
      morningStop = stop,
      eveningStop = stop
    }
  where
    home = Home {lat = i.pickupLat, lon = i.pickupLon, address = i.pickupAddress}
    stop = (\c n la lo -> Stop {code = c, name = n, lat = la, lon = lo}) <$> i.stopCode <*> i.stopName <*> i.stopLat <*> i.stopLon

-- | The row with its pickup and stop columns copying the morning places.
withMorningColumns :: Places -> DShuttleInterest.ShuttleInterest -> DShuttleInterest.ShuttleInterest
withMorningColumns p i = (sessionView DShuttleTrip.MORNING (i, p)) {DShuttleInterest.pickupAddress = p.morningHome.address}

-- | Whether the evening drop is the morning pickup: the same point.
sameHome :: Places -> Bool
sameHome p = samePoint p.morningHome p.eveningHome

samePoint :: Home -> Home -> Bool
samePoint a b = a.lat == b.lat && a.lon == b.lon

-- | Both ways have the same place and stop.
sameWay :: Places -> Bool
sameWay p = sameHome p && p.morningStop == p.eveningStop

homeOf :: DShuttleTrip.ShuttleSession -> Places -> Home
homeOf DShuttleTrip.MORNING p = p.morningHome
homeOf DShuttleTrip.EVENING p = p.eveningHome

stopOf :: DShuttleTrip.ShuttleSession -> Places -> Maybe Stop
stopOf DShuttleTrip.MORNING p = p.morningStop
stopOf DShuttleTrip.EVENING p = p.eveningStop

-- | Where the rider is planned that way: at their stop when they have one, else at their home.
pointOf :: DShuttleTrip.ShuttleSession -> Places -> LatLong
pointOf session p = maybe (LatLong h.lat h.lon) (\s -> LatLong s.lat s.lon) (stopOf session p)
  where
    h = homeOf session p

-- | The row as one way sees it: its pickup and stop columns holding that way's home-side place and stop. Lets the code
-- that works one session at a time read the rider's place for it from the columns it always read.
sessionView :: DShuttleTrip.ShuttleSession -> (DShuttleInterest.ShuttleInterest, Places) -> DShuttleInterest.ShuttleInterest
sessionView session (i, p) =
  i
    { DShuttleInterest.pickupLat = h.lat,
      DShuttleInterest.pickupLon = h.lon,
      DShuttleInterest.pickupAddress = h.address,
      DShuttleInterest.stopCode = (.code) <$> s,
      DShuttleInterest.stopName = (.name) <$> s,
      DShuttleInterest.stopLat = (.lat) <$> s,
      DShuttleInterest.stopLon = (.lon) <$> s
    }
  where
    h = homeOf session p
    s = stopOf session p

-- Storage ---------------------------------------------------------------------------------------------------------------

entityOf :: DShuttleInterest.ShuttleInterest -> Text
entityOf i = i.personId.getId

-- | The rider's live mappings by order, each with its location (the newest mapping when two saves raced at one order).
currentMappings :: DShuttleInterest.ShuttleInterest -> Environment.Flow (Map.Map Int (DLM.LocationMapping, DL.Location))
currentMappings i = do
  start <- QLM.getLatestStartByEntityId (entityOf i)
  rest <- QLM.getLatestStopsByEntityId' (entityOf i)
  -- oldest first, so the newest at an order is the one kept
  let mappings = sortOn (.createdAt) (filter ((== DLM.SHUTTLE_INTEREST) . (.tag)) (maybeToList start <> rest))
      byOrder = Map.fromList [(m.order, m) | m <- mappings]
  locations <- forM (Map.toList byOrder) $ \(order, m) -> fmap (\l -> (order, (m, l))) <$> QL.findById m.locationId
  pure (Map.fromList (catMaybes locations))

homeOfLocation :: DL.Location -> Home
homeOfLocation l = Home {lat = l.lat, lon = l.lon, address = fromMaybe "" (l.address.title <|> l.address.area)}

stopOfLocation :: DL.Location -> Maybe Stop
stopOfLocation l = (\c -> Stop {code = c, name = fromMaybe c l.address.title, lat = l.lat, lon = l.lon}) <$> l.address.extras

-- | The rider's places: from the location rows, else (never written there) from the row's columns.
load :: DShuttleInterest.ShuttleInterest -> Environment.Flow Places
load i = placesOf i <$> currentMappings i

placesOf :: DShuttleInterest.ShuttleInterest -> Map.Map Int (DLM.LocationMapping, DL.Location) -> Places
placesOf i current = case locationAt morningHomeOrder of
  Nothing -> fromColumns i
  Just morningLoc ->
    let pickup = homeOfLocation morningLoc
     in Places
          { morningHome = pickup,
            -- always written with order 0; a missing one reads as the same place
            eveningHome = maybe pickup homeOfLocation (locationAt eveningHomeOrder),
            morningStop = locationAt morningStopOrder >>= stopOfLocation,
            eveningStop = locationAt eveningStopOrder >>= stopOfLocation
          }
  where
    locationAt order = snd <$> Map.lookup order current

-- | Every row with its places, a few riders at a time.
loadAll :: [DShuttleInterest.ShuttleInterest] -> Environment.Flow [(DShuttleInterest.ShuttleInterest, Places)]
loadAll interests = concat <$> mapM (DU.mapConcurrently (\i -> (i,) <$> load i)) (chunks interests)
  where
    chunks xs = case splitAt 16 xs of
      ([], _) -> []
      (c, rest) -> c : chunks rest

-- | Saves the rider's places: each order whose place changed gets a new location row (or, the same place both ways, the
-- morning one's) and mapping, the old mapping retired; a stop that is gone has its mapping retired. Unchanged orders are
-- left as they are. The row's own columns are the caller's (withMorningColumns).
save :: DShuttleInterest.ShuttleInterest -> Places -> Environment.Flow ()
save i new = do
  current <- currentMappings i
  morningHomeId <- putHome current morningHomeOrder new.morningHome Nothing
  void $ putHome current eveningHomeOrder new.eveningHome (if sameHome new then Just morningHomeId else Nothing)
  morningStopId <- putStop current morningStopOrder new.morningStop Nothing
  void $ putStop current eveningStopOrder new.eveningStop (if new.eveningStop == new.morningStop then morningStopId else Nothing)
  where
    -- shared: the place is the morning one, whose row this order maps too. Location rows are never changed, only mapped,
    -- so a row that still says the place is kept whichever order made it
    putHome current order home shared = case (Map.lookup order current, shared) of
      (Just (m, _), Just sid) | m.locationId == sid -> pure sid
      (_, Just sid) -> sid <$ mapTo order sid
      (Just (_, l), Nothing) | homeOfLocation l == home -> pure l.id
      (_, Nothing) -> do
        l <- newLocation home.lat home.lon (homeAddress home)
        l.id <$ mapTo order l.id
    putStop current order mbStop shared = case (Map.lookup order current, mbStop, shared) of
      (Nothing, Nothing, _) -> pure Nothing
      (Just _, Nothing, _) -> Nothing <$ QLM.updatePastMappingVersions (entityOf i) order
      (Just (m, _), Just _, Just sid) | m.locationId == sid -> pure (Just sid)
      (_, Just _, Just sid) -> Just sid <$ mapTo order sid
      (Just (_, l), Just stop, Nothing) | stopOfLocation l == Just stop -> pure (Just l.id)
      (_, Just stop, Nothing) -> do
        l <- newLocation stop.lat stop.lon (stopAddress stop)
        Just l.id <$ mapTo order l.id
    mapTo order locationId =
      SLM.buildLocationMapping' locationId (entityOf i) DLM.SHUTTLE_INTEREST (Just i.merchantId) (Just i.merchantOperatingCityId) order >>= QLM.create
    newLocation la lo addr = do
      now <- getCurrentTime
      lid <- generateGUID
      let l =
            DL.Location
              { id = Id lid,
                lat = la,
                lon = lo,
                address = addr,
                createdAt = now,
                updatedAt = now,
                merchantId = Just i.merchantId,
                merchantOperatingCityId = Just i.merchantOperatingCityId
              }
      QL.create l
      pure l

emptyAddress :: LocationAddress
emptyAddress = LocationAddress {street = Nothing, door = Nothing, city = Nothing, state = Nothing, country = Nothing, building = Nothing, areaCode = Nothing, area = Nothing, ward = Nothing, placeId = Nothing, instructions = Nothing, title = Nothing, extras = Nothing}

homeAddress :: Home -> LocationAddress
homeAddress h = emptyAddress {title = Just h.address}

-- | A stop's address: its name, and its code in the extras (as the shuttle's trips keep their stops).
stopAddress :: Stop -> LocationAddress
stopAddress s = emptyAddress {title = Just s.name, area = Just s.name, extras = Just s.code}

-- JSON (the approved form kept in shuttle_interest.previousForm) --------------------------------------------------------

-- | The evening places, as previousForm keeps them beside the morning ones (pickupLat ... and stopCode ...).
toJsonPairs :: Places -> [(A.Key, A.Value)]
toJsonPairs p =
  [ ("eveningDropLat", A.toJSON p.eveningHome.lat),
    ("eveningDropLon", A.toJSON p.eveningHome.lon),
    ("eveningDropAddress", A.toJSON p.eveningHome.address),
    ("eveningStopCode", A.toJSON ((.code) <$> p.eveningStop)),
    ("eveningStopName", A.toJSON ((.name) <$> p.eveningStop)),
    ("eveningStopLat", A.toJSON ((.lat) <$> p.eveningStop)),
    ("eveningStopLon", A.toJSON ((.lon) <$> p.eveningStop))
  ]

-- | The evening places of a kept form over its morning ones: a form kept before the evening had its own place is the
-- morning place and stop both ways.
parseEvening :: A.Object -> Home -> Maybe Stop -> AT.Parser (Home, Maybe Stop)
parseEvening o pickup pickupStop = do
  dropLat <- o A..:? "eveningDropLat"
  dropLon <- o A..:? "eveningDropLon"
  dropAddress <- o A..:? "eveningDropAddress"
  stopCode <- o A..:? "eveningStopCode"
  stopName <- o A..:? "eveningStopName"
  stopLat <- o A..:? "eveningStopLat"
  stopLon <- o A..:? "eveningStopLon"
  pure $ case (,) <$> dropLat <*> dropLon of
    Nothing -> (pickup, pickupStop)
    Just (la, lo) ->
      ( Home {lat = la, lon = lo, address = fromMaybe pickup.address dropAddress},
        (\c n sla slo -> Stop {code = c, name = n, lat = sla, lon = slo}) <$> stopCode <*> stopName <*> stopLat <*> stopLon
      )
