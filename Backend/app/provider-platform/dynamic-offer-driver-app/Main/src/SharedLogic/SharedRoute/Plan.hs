{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.SharedRoute.Plan
  ( Settings (..),
    settingsOf,
    citySettings,
    sharedRideEnabled,
    sharedRideTierEnabled,
    isOnDemandRun,
    StopKind (..),
    PlanStop (..),
    SeatState (..),
    PlanSeat (..),
    RunState (..),
    RunPlan (..),
    SeatSpan (..),
    InsertionInput (..),
    Insertion (..),
    MatchToken (..),
    SeatRequest (..),
    SeatRelease (..),
    stopOffsets,
    bestInsertion,
    lastStopOnTheWay,
    applyInsertion,
    newPlan,
    seatSpans,
    heldSeats,
    runCapacity,
    seatShare,
    onDemandSeats,
    samplePolyline,
    straightSec,
    withRunLock,
    getPlan,
    putPlan,
    findSeatRun,
    saveSeatRun,
    findJoin,
    commitJoin,
    holdsSeat,
    holdsLiveSeat,
    soldSeats,
    sellSeat,
    releaseSeat,
    dropRun,
    closeWindow,
    reindexPool,
    settleRun,
    copyLocation,
  )
where

import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import Data.List.Split (chunksOf)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Domain.Types as DTrip
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.FareParameters as DFParams
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchRequest as DSR
import Domain.Types.ServiceTierType (ServiceTierType)
import qualified Domain.Types.TransporterConfig as DTC
import qualified Kernel.External.Maps as Maps
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.LocationMapping as SLM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import Tools.Error
import qualified Tools.Maps as TMaps

data Settings = Settings
  { windowSec :: Int,
    maxSeats :: Maybe Int,
    detourFactor :: Double,
    maxWaitSec :: Int,
    firstPickupEtaSec :: Int,
    stopWaitSec :: Int,
    joinRadiusMeters :: Double,
    minWindowLeftSec :: Int,
    extraTimeWeight :: Double,
    ownDetourWeight :: Double,
    joinCostShare :: Double,
    maxCandidates :: Int,
    poolSampleMeters :: Double,
    runLifetimeSec :: Int,
    reservationSec :: Int
  }
  deriving (Generic, Show, Eq)

settingsOf :: Maybe DTC.SharedRideConfig -> Settings
settingsOf mbCfg =
  Settings
    { windowSec = positive 180 (.windowSec),
      maxSeats = mfilter (> 0) (mbCfg >>= (.maxSeats)),
      detourFactor = max 1 (positive 1.3 (.detourFactor)),
      maxWaitSec = positive 900 (.maxWaitSec),
      firstPickupEtaSec = atLeastZero 420 (.firstPickupEtaSec),
      stopWaitSec = atLeastZero 60 (.stopWaitSec),
      joinRadiusMeters = positive 1200 (.joinRadiusMeters),
      minWindowLeftSec = atLeastZero 20 (.minWindowLeftSec),
      extraTimeWeight = atLeastZero 0.5 (.extraTimeWeight),
      ownDetourWeight = atLeastZero 0.5 (.ownDetourWeight),
      joinCostShare = positive 0.9 (.joinCostShare),
      maxCandidates = positive 8 (.maxCandidates),
      poolSampleMeters = max 50 (positive 250 (.poolSampleMeters)),
      runLifetimeSec = positive 21600 (.runLifetimeSec),
      reservationSec = positive 90 (.reservationSec)
    }
  where
    valid :: (a -> Bool) -> a -> (DTC.SharedRideConfig -> Maybe a) -> a
    valid ok fallback field = fromMaybe fallback (mfilter ok (mbCfg >>= field))
    positive :: (Ord a, Num a) => a -> (DTC.SharedRideConfig -> Maybe a) -> a
    positive = valid (> 0)
    atLeastZero :: (Ord a, Num a) => a -> (DTC.SharedRideConfig -> Maybe a) -> a
    atLeastZero = valid (>= 0)

citySettings :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m Settings
citySettings city = do
  mbConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = city.getId}) Nothing
  pure (settingsOf (mbConfig >>= (.sharedRideConfig)))

sharedRideEnabled :: Maybe DTC.SharedRideConfig -> Bool
sharedRideEnabled = maybe False (fromMaybe False . (.enabled))

sharedRideTierEnabled :: DTC.SharedRideConfig -> ServiceTierType -> Bool
sharedRideTierEnabled cfg serviceTier = maybe False (serviceTier `elem`) cfg.enabledTiers

isOnDemandRun :: DRB.Booking -> Bool
isOnDemandRun booking = DTrip.isSharedRouteTrip booking.tripCategory && isNothing booking.routeCode

data StopKind = Boarding | Alighting
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data PlanStop = PlanStop
  { stopSeatKey :: Text,
    kind :: StopKind,
    lat :: Double,
    lon :: Double,
    locationId :: Text
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data SeatState = Reserved | Sold
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data PlanSeat = PlanSeat
  { seatKey :: Text,
    seatState :: SeatState,
    heldUntil :: UTCTime,
    pickupBy :: UTCTime,
    maxRideSec :: Int
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data RunState = Open | Locked
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data RunPlan = RunPlan
  { runId :: Text,
    cityId :: Text,
    tier :: ServiceTierType,
    bapId :: Text,
    runState :: RunState,
    version :: Int,
    capacity :: Int,
    windowClosesAt :: UTCTime,
    stops :: [PlanStop],
    legSec :: [Int],
    seats :: [PlanSeat],
    poolSize :: Int
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data SeatSpan = SeatSpan
  { boardAt :: Int,
    alightAt :: Int,
    spanMaxRideSec :: Int,
    spanPickupBy :: UTCTime
  }
  deriving stock (Generic, Show, Eq)

data InsertionInput = InsertionInput
  { legs :: [Int],
    dwellSec :: Int,
    firstStopAt :: UTCTime,
    seatCapacity :: Int,
    spans :: [SeatSpan],
    stopToP :: [Maybe Int],
    pToStop :: [Maybe Int],
    stopToQ :: [Maybe Int],
    qToStop :: [Maybe Int],
    direct :: Int,
    riderPickupBy :: UTCTime,
    factor :: Double,
    alpha :: Double,
    beta :: Double
  }
  deriving stock (Generic, Show, Eq)

data Insertion = Insertion
  { boardBefore :: Int,
    alightBefore :: Int,
    cost :: Double,
    addedSec :: Int,
    newLegs :: [Int]
  }
  deriving stock (Generic, Show, Eq)

data MatchToken = MatchToken
  { tokenRunId :: Text,
    tokenVersion :: Int,
    insertion :: Insertion,
    directSec :: Int
  }
  deriving stock (Generic, Show, Eq)

data SeatRequest = SeatRequest
  { requestSeatKey :: Text,
    pickupPoint :: LatLong,
    dropPoint :: LatLong,
    pickupLocationId :: Text,
    dropLocationId :: Text,
    requestPickupBy :: UTCTime,
    requestDirectSec :: Int
  }
  deriving stock (Generic, Show, Eq)

data SeatRelease = RunGone | SeatGone | SeatReleased RunPlan
  deriving stock (Show, Eq)

stopOffsets :: Int -> [Int] -> [Int]
stopOffsets dwell = scanl (\acc leg -> acc + leg + dwell) 0

bestInsertion :: InsertionInput -> Maybe Insertion
bestInsertion inp =
  listToMaybe . List.sortOn (.cost) $ catMaybes [candidate i j | i <- [0 .. k - 1], j <- [i .. k]]
  where
    k = length inp.legs + 1
    qOutAt j = if j == k then Just 0 else cellAt inp.qToStop j
    offsets = stopOffsets inp.dwellSec inp.legs
    w = inp.dwellSec
    leg t = fromMaybe 0 (inp.legs `atMay` t)
    off t = fromMaybe 0 (offsets `atMay` t)
    cellAt xs t = join (xs `atMay` t)
    occ t
      | t < 0 = 0
      | otherwise = length (filter (\s -> s.boardAt <= t && t < s.alightAt) inp.spans)
    reachIn i = if i == 0 then Just 0 else cellAt inp.stopToP (i - 1)
    boardTimeOf i toIn = if i == 0 then 0 else off (i - 1) + w + toIn
    candidate i j
      | i == j = do
        toIn <- reachIn i
        qOut <- cellAt inp.qToStop i
        let segIn = if i == 0 then 0 else leg (i - 1)
            added = toIn + w + inp.direct + w + qOut - segIn
            delayAt t = if t >= i then added else 0
            extraOf s = if s.boardAt < i && i <= s.alightAt then added else 0
            legs' = if i == 0 then [inp.direct, qOut] <> inp.legs else take (i - 1) inp.legs <> [toIn, inp.direct, qOut] <> drop i inp.legs
        check i j added inp.direct (boardTimeOf i toIn) delayAt extraOf (occ (i - 1)) legs'
      | otherwise = do
        toIn <- reachIn i
        pOut <- cellAt inp.pToStop i
        toQ <- cellAt inp.stopToQ (j - 1)
        qOut <- qOutAt j
        let segIn = if i == 0 then 0 else leg (i - 1)
            dp = toIn + w + pOut - segIn
            dq = toQ + w + qOut - leg (j - 1)
            tNew = pOut + (off (j - 1) - off i) + w + toQ
            delayAt t = (if t >= i then dp else 0) + (if t >= j then dq else 0)
            extraOf s = (if s.boardAt < i && i <= s.alightAt then dp else 0) + (if s.boardAt < j && j <= s.alightAt then dq else 0)
            peak = maximum (0 : map occ [i - 1 .. j - 1])
            withQ = take (j - 1) inp.legs <> [toQ] <> [qOut | j < k] <> drop j inp.legs
            legs' = if i == 0 then pOut : withQ else take (i - 1) withQ <> [toIn, pOut] <> drop i withQ
        check i j (dp + dq) tNew (boardTimeOf i toIn) delayAt extraOf peak legs'
    check i j added tNew boardTime delayAt extraOf peak legs' = do
      guard (inp.direct > 0)
      guard (fromIntegral tNew <= inp.factor * fromIntegral inp.direct)
      guard (peak + 1 <= inp.seatCapacity)
      guard (addUTCTime (fromIntegral boardTime) inp.firstStopAt <= inp.riderPickupBy)
      guard (all (\s -> off s.alightAt - off s.boardAt + extraOf s <= s.spanMaxRideSec) inp.spans)
      guard (all (\s -> addUTCTime (fromIntegral (off s.boardAt + delayAt s.boardAt)) inp.firstStopAt <= s.spanPickupBy) inp.spans)
      let extras = sum (map extraOf inp.spans)
      pure
        Insertion
          { boardBefore = i,
            alightBefore = j,
            cost = fromIntegral added + inp.alpha * fromIntegral extras + inp.beta * fromIntegral (tNew - inp.direct),
            addedSec = added,
            newLegs = legs'
          }

lastStopOnTheWay :: Double -> LatLong -> LatLong -> RunPlan -> Bool
lastStopOnTheWay factor p q plan = case lastMay plan.stops of
  Just lastStop ->
    let e = stopPoint lastStop
     in metersBetween p e + metersBetween e q <= factor * metersBetween p q
  Nothing -> False

insertAt :: Int -> a -> [a] -> [a]
insertAt n x xs = take n xs <> [x] <> drop n xs

requestStops :: SeatRequest -> (PlanStop, PlanStop)
requestStops req =
  ( PlanStop {stopSeatKey = req.requestSeatKey, kind = Boarding, lat = req.pickupPoint.lat, lon = req.pickupPoint.lon, locationId = req.pickupLocationId},
    PlanStop {stopSeatKey = req.requestSeatKey, kind = Alighting, lat = req.dropPoint.lat, lon = req.dropPoint.lon, locationId = req.dropLocationId}
  )

requestSeat :: Settings -> UTCTime -> SeatRequest -> PlanSeat
requestSeat settings now req =
  PlanSeat
    { seatKey = req.requestSeatKey,
      seatState = Reserved,
      heldUntil = addUTCTime (fromIntegral settings.reservationSec) now,
      pickupBy = req.requestPickupBy,
      maxRideSec = settings.stopWaitSec + ceiling (settings.detourFactor * fromIntegral (max 1 req.requestDirectSec))
    }

applyInsertion :: Settings -> UTCTime -> SeatRequest -> Insertion -> RunPlan -> RunPlan
applyInsertion settings now req ins plan =
  let (pStop, qStop) = requestStops req
   in plan
        { stops = insertAt (ins.alightBefore + 1) qStop (insertAt ins.boardBefore pStop plan.stops),
          legSec = ins.newLegs,
          seats = plan.seats <> [requestSeat settings now req],
          version = plan.version + 1
        }

newPlan :: Settings -> Text -> Id DMOC.MerchantOperatingCity -> ServiceTierType -> Text -> Int -> UTCTime -> SeatRequest -> RunPlan
newPlan settings newRunId city runTier bap seatsCap now req =
  let (pStop, qStop) = requestStops req
   in RunPlan
        { runId = newRunId,
          cityId = city.getId,
          tier = runTier,
          bapId = bap,
          runState = Open,
          version = 1,
          capacity = seatsCap,
          windowClosesAt = addUTCTime (fromIntegral settings.windowSec) now,
          stops = [pStop, qStop],
          legSec = [max 1 req.requestDirectSec],
          seats = [requestSeat settings now req],
          poolSize = 0
        }

isHeld :: UTCTime -> PlanSeat -> Bool
isHeld now seat = seat.seatState == Sold || seat.heldUntil > now

heldSeats :: UTCTime -> RunPlan -> Int
heldSeats now plan = length (filter (isHeld now) plan.seats)

runCapacity :: Settings -> Maybe Int -> Int
runCapacity settings seating = maybe byTier (\m -> maybe m (min m) seating) settings.maxSeats
  where
    byTier = maybe 1 (\s -> max 1 (s - 1)) seating

seatShare :: HighPrecMoney -> Int -> HighPrecMoney
seatShare (HighPrecMoney fare) seats = HighPrecMoney (fromInteger (ceiling (fare / fromIntegral (max 1 seats))))

onDemandSeats :: DRB.Booking -> Maybe (Int, HighPrecMoney)
onDemandSeats booking
  | isOnDemandRun booking = let seats = max 1 (fromMaybe 1 booking.numberOfPassengers) in Just (seats, seatShare booking.estimatedFare seats)
  | otherwise = Nothing

seatSpans :: UTCTime -> RunPlan -> [SeatSpan]
seatSpans now plan = mapMaybe spanOf (filter (isHeld now) plan.seats)
  where
    indexOf key kind' = List.findIndex (\stop -> stop.stopSeatKey == key && stop.kind == kind') plan.stops
    spanOf seat = do
      board <- indexOf seat.seatKey Boarding
      alight <- indexOf seat.seatKey Alighting
      pure SeatSpan {boardAt = board, alightAt = alight, spanMaxRideSec = seat.maxRideSec, spanPickupBy = seat.pickupBy}

samplePolyline :: Double -> [LatLong] -> [LatLong]
samplePolyline step points = case points of
  [] -> []
  (start : rest) -> start : go start 0 rest
  where
    go _ _ [] = []
    go prev carried (next : more) =
      let segment = metersBetween prev next
          firstAt = step - carried
          marks = takeWhile (< segment) (iterate (+ step) firstAt)
          between = [interpolate prev next (d / segment) | d <- marks, segment > 0]
          carried' = if null marks then carried + segment else segment - lastDef firstAt marks
       in between <> (if null more then [next] else []) <> go next carried' more
    interpolate a b f = LatLong {lat = a.lat + (b.lat - a.lat) * f, lon = a.lon + (b.lon - a.lon) * f}

metersBetween :: LatLong -> LatLong -> Double
metersBetween a b = realToFrac (distanceBetweenInMeters a b)

straightSec :: LatLong -> LatLong -> Int
straightSec a b = max 1 (roundToIntegral (metersBetween a b / 5))

planKey :: Text -> Text
planKey rid = "SharedRun:Plan:" <> rid

poolKey :: Text -> ServiceTierType -> Text
poolKey city runTier = "SharedRun:Pool:" <> city <> ":" <> show runTier

seatRunKey :: Text -> Text
seatRunKey key = "SharedRun:Seat:" <> key

withRunLock :: (Redis.HedisFlow m r, MonadMask m) => Text -> m a -> m a
withRunLock rid = Redis.withWaitAndLockRedis ("SharedRun:Handover:" <> rid) 60 50000

getPlan :: (Redis.HedisFlow m r, MonadFlow m) => Text -> m (Maybe RunPlan)
getPlan rid = Redis.withMasterRedis $ Redis.safeGet (planKey rid)

putPlan :: Redis.HedisFlow m r => Settings -> RunPlan -> m ()
putPlan settings plan = Redis.setExp (planKey plan.runId) plan settings.runLifetimeSec

findSeatRun :: (Redis.HedisFlow m r, MonadFlow m) => Text -> m (Maybe Text)
findSeatRun key = Redis.withMasterRedis $ Redis.safeGet (seatRunKey key)

saveSeatRun :: Redis.HedisFlow m r => Settings -> Text -> Text -> m ()
saveSeatRun settings key rid = Redis.setExp (seatRunKey key) rid settings.runLifetimeSec

poolMember :: Text -> Int -> Text
poolMember rid seqNo = rid <> ":" <> show seqNo

parseMember :: Text -> Maybe (Text, Int)
parseMember member = case T.breakOnEnd ":" member of
  (prefix, seqText) | not (T.null prefix) -> (T.dropEnd 1 prefix,) <$> readMaybe (T.unpack seqText)
  _ -> Nothing

durationsOf :: Maps.GetDistanceResp a b -> Maybe Int
durationsOf resp
  | resp.distance == Meters 2000 && resp.duration == Seconds 2000 = Nothing
  | otherwise = Just resp.duration.getSeconds

stopPoint :: PlanStop -> LatLong
stopPoint stop = LatLong {lat = stop.lat, lon = stop.lon}

hasSeat :: Text -> RunPlan -> Bool
hasSeat key plan = any ((== key) . (.seatKey)) plan.seats

canJoin :: Settings -> UTCTime -> Text -> Text -> RunPlan -> Bool
canJoin settings now bap key plan =
  plan.runState == Open
    && plan.bapId == bap
    && diffUTCTime plan.windowClosesAt now >= fromIntegral settings.minWindowLeftSec
    && heldSeats now plan < plan.capacity
    && not (hasSeat key plan)

findJoin ::
  (ServiceFlow m r, Redis.HedisFlow m r) =>
  Settings ->
  Id DMOC.MerchantOperatingCity ->
  ServiceTierType ->
  Text ->
  Text ->
  Text ->
  LatLong ->
  LatLong ->
  UTCTime ->
  m (Maybe MatchToken)
findJoin settings city runTier bap seatKey searchId p q deadline = do
  now <- getCurrentTime
  let key = poolKey city.getId runTier
      radius = Redis.ByRadius (settings.joinRadiusMeters / 1000) "km"
      near point = mapMaybe (parseMember . decodeUtf8) <$> Redis.geoSearch key (Redis.FromLonLat point.lon point.lat) radius
  nearP <- near p
  nearQ <- near q
  let firstNearP = M.fromListWith min nearP
      lastNearQ = M.fromListWith max nearQ
      runIds = M.keys firstNearP
      dropAlongRoute plan = case (M.lookup plan.runId firstNearP, M.lookup plan.runId lastNearQ) of
        (Just seqP, Just seqQ) -> seqP <= seqQ
        _ -> False
  found <- if null runIds then pure M.empty else M.fromList <$> Redis.mGetClusterWithKeys @RunPlan (map planKey runIds)
  let fetched = mapMaybe (\rid -> M.lookup (planKey rid) found) runIds
      plans = filter (\plan -> dropAlongRoute plan || lastStopOnTheWay settings.detourFactor p q plan) fetched
      closed = [plan.runId | plan <- fetched, plan.runState /= Open || plan.windowClosesAt <= now]
      stale = [poolMember r s | (r, s) <- nearP <> nearQ, r `elem` closed]
  unless (null stale) $ void $ Redis.zRem key stale
  let live = take settings.maxCandidates (filter (canJoin settings now bap seatKey) plans)
      allStops = concatMap (map stopPoint . (.stops)) live
  case NE.nonEmpty allStops of
    Nothing -> pure Nothing
    Just stopsNE -> do
      let req origins destinations = Maps.GetDistancesReq {origins, destinations, distanceUnit = Meter, sourceDestinationMapping = Nothing, travelMode = Just Maps.CAR}
          width = length allStops + 1
      fromRider <- map durationsOf . toList <$> TMaps.getDistancesOSRMOnly city (Just searchId) (req (p :| [q]) (NE.appendList stopsNE [q]))
      toRider <- map durationsOf . toList <$> TMaps.getDistancesOSRMOnly city (Just searchId) (req stopsNE (p :| [q]))
      let (pRow, qRow) = case chunksOf width fromRider of
            [a, b] -> (a, b)
            _ -> ([], [])
          toRows = chunksOf 2 toRider
          mbDirect = join (lastMay pRow)
          offsets = scanl (+) 0 (map (length . (.stops)) live)
          tryPlan directS (plan, base) =
            let n = length plan.stops
                slice :: [x] -> [x]
                slice xs = take n (drop base xs)
                column c = map (\row -> join (row `atMay` c)) (slice toRows)
             in (plan,)
                  <$> bestInsertion
                    InsertionInput
                      { legs = plan.legSec,
                        dwellSec = settings.stopWaitSec,
                        firstStopAt = addUTCTime (fromIntegral settings.firstPickupEtaSec) plan.windowClosesAt,
                        seatCapacity = plan.capacity,
                        spans = seatSpans now plan,
                        stopToP = column 0,
                        pToStop = slice pRow,
                        stopToQ = column 1,
                        qToStop = slice qRow,
                        direct = directS,
                        riderPickupBy = deadline,
                        factor = settings.detourFactor,
                        alpha = settings.extraTimeWeight,
                        beta = settings.ownDetourWeight
                      }
      pure $ do
        directS <- mbDirect
        (plan, ins) <- listToMaybe . List.sortOn ((.cost) . snd) $ mapMaybe (tryPlan directS) (zip live offsets)
        guard (ins.cost <= settings.joinCostShare * fromIntegral directS)
        pure MatchToken {tokenRunId = plan.runId, tokenVersion = plan.version, insertion = ins, directSec = directS}

commitJoin :: (Redis.HedisFlow m r, MonadFlow m, MonadMask m, EsqDBFlow m r, CacheFlow m r) => Settings -> SeatRequest -> MatchToken -> m (Maybe DRB.Booking)
commitJoin settings req token = withRunLock token.tokenRunId $ do
  now <- getCurrentTime
  mbPlan <- getPlan token.tokenRunId
  mbRun <- QRB.findById (Id token.tokenRunId)
  case (mbPlan, mbRun) of
    (Just plan, Just run)
      | run.status == DRB.NEW
          && plan.version == token.tokenVersion
          && canJoin settings now plan.bapId req.requestSeatKey plan -> do
        let plan' = applyInsertion settings now req token.insertion plan
        putPlan settings plan'
        saveSeatRun settings req.requestSeatKey plan'.runId
        pure (Just run)
    _ -> pure Nothing

holdsSeat :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Text -> m Bool
holdsSeat rid key =
  getPlan rid <&> \case
    Just plan -> plan.runState == Open && hasSeat key plan
    Nothing -> False

holdsLiveSeat :: UTCTime -> Text -> Id DMOC.MerchantOperatingCity -> ServiceTierType -> RunPlan -> Bool
holdsLiveSeat now key city runTier plan = plan.runState == Open && plan.cityId == city.getId && plan.tier == runTier && any (\seat -> seat.seatKey == key && isHeld now seat) plan.seats

soldSeats :: RunPlan -> Int
soldSeats plan = length (filter ((== Sold) . (.seatState)) plan.seats)

sellSeat :: (Redis.HedisFlow m r, MonadFlow m) => Settings -> Text -> Text -> m (Maybe RunPlan)
sellSeat settings rid key = do
  now <- getCurrentTime
  getPlan rid >>= \case
    Just plan | plan.runState == Open -> case find ((== key) . (.seatKey)) plan.seats of
      Just seat
        | seat.seatState == Sold -> pure (Just plan)
        | length (filter (\s -> s.seatKey /= key && isHeld now s) plan.seats) < plan.capacity -> do
          let plan' = plan {seats = map (\s -> if s.seatKey == key then s {seatState = Sold} else s) plan.seats}
          putPlan settings plan'
          pure (Just plan')
      _ -> pure Nothing
    _ -> pure Nothing

withoutSeatStops :: Text -> [PlanStop] -> [PlanStop]
withoutSeatStops key = filter ((/= key) . (.stopSeatKey))

releaseSeat ::
  (ServiceFlow m r, Redis.HedisFlow m r, EsqDBFlow m r, CacheFlow m r, MonadMask m) =>
  Settings ->
  Text ->
  Text ->
  m SeatRelease
releaseSeat settings rid key = do
  before <- getPlan rid
  prepared <- forM (mfilter (hasSeat key) before) $ \plan -> (plan.version,) <$> stopLegs (Id plan.cityId) rid (withoutSeatStops key plan.stops)
  withRunLock rid $
    getPlan rid >>= \case
      Nothing -> pure RunGone
      Just plan -> case find ((== key) . (.seatKey)) plan.seats of
        Nothing -> pure SeatGone
        Just seat -> do
          now <- getCurrentTime
          let stops' = withoutSeatStops key plan.stops
          legs' <- case prepared of
            Just (version, legs) | version == plan.version -> pure legs
            _ -> stopLegs (Id plan.cityId) rid stops'
          let plan' = plan {seats = filter ((/= key) . (.seatKey)) plan.seats, stops = stops', legSec = legs', version = plan.version + 1}
          forgetSeat rid key
          when (seat.seatState == Sold) $ QRB.updateNumberOfPassengers (Just (soldSeats plan')) (Id rid)
          if heldSeats now plan' == 0 then removePlan plan' else putPlan settings plan'
          pure (SeatReleased plan')

forgetSeat :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Text -> m ()
forgetSeat rid key = do
  mbRun <- findSeatRun key
  when (mbRun == Just rid) $ Redis.del (seatRunKey key)

removeMembers :: (Redis.HedisFlow m r, MonadFlow m) => Text -> ServiceTierType -> Text -> [Int] -> m ()
removeMembers city runTier rid seqNos = unless (null seqNos) . void $ Redis.zRem (poolKey city runTier) (map (poolMember rid) seqNos)

removePlan :: (Redis.HedisFlow m r, MonadFlow m) => RunPlan -> m ()
removePlan plan = do
  removeMembers plan.cityId plan.tier plan.runId [0 .. plan.poolSize - 1]
  forM_ plan.seats (forgetSeat plan.runId . (.seatKey))
  Redis.del (planKey plan.runId)

dropRun :: (Redis.HedisFlow m r, MonadFlow m, MonadMask m) => Text -> m ()
dropRun rid = withRunLock rid $ getPlan rid >>= mapM_ removePlan

stopLegs :: (ServiceFlow m r) => Id DMOC.MerchantOperatingCity -> Text -> [PlanStop] -> m [Int]
stopLegs city rid planStops = do
  let points = map stopPoint planStops
      straight = zipWith straightSec points (drop 1 points)
  case NE.nonEmpty points of
    Just pointsNE | length points >= 2 -> do
      result <- withTryCatch "sharedRun:stopLegs" $ TMaps.getDistancesOSRMOnly city (Just rid) Maps.GetDistancesReq {origins = pointsNE, destinations = pointsNE, distanceUnit = Meter, sourceDestinationMapping = Nothing, travelMode = Just Maps.CAR}
      pure $ case result of
        Right resp ->
          let rows = chunksOf (length points) (map durationsOf (toList resp))
           in zipWith3 (\t s row -> fromMaybe s (join (row `atMay` (t + 1)))) [0 :: Int ..] straight rows
        Left _ -> straight
    _ -> pure straight

closeWindow :: (ServiceFlow m r, Redis.HedisFlow m r, MonadMask m) => Settings -> Text -> (RunPlan -> m a) -> m (Maybe a)
closeWindow settings rid continue =
  withRunLock rid $
    getPlan rid >>= \case
      Nothing -> pure Nothing
      Just plan -> do
        closed <- if plan.runState == Open then lockPlan plan else pure plan
        Just <$> continue closed
  where
    lockPlan plan = do
      let sold = filter ((== Sold) . (.seatState)) plan.seats
          soldKeys = map (.seatKey) sold
          stops' = filter ((`elem` soldKeys) . (.stopSeatKey)) plan.stops
      legs' <- if length stops' == length plan.stops then pure plan.legSec else stopLegs (Id plan.cityId) rid stops'
      let plan' = plan {runState = Locked, seats = sold, stops = stops', legSec = legs', version = plan.version + 1}
      removeMembers plan.cityId plan.tier rid [0 .. plan.poolSize - 1]
      forM_ (filter ((`notElem` soldKeys) . (.seatKey)) plan.seats) (forgetSeat rid . (.seatKey))
      if null sold then removePlan plan' else putPlan settings plan'
      pure plan'

routeOf :: (ServiceFlow m r) => Id DMOC.MerchantOperatingCity -> Text -> [LatLong] -> m (Maybe Maps.RouteInfo)
routeOf city rid points = case NE.nonEmpty points of
  Just pointsNE | length points >= 2 -> do
    result <- withTryCatch "sharedRun:route" $ TMaps.getRoutesOSRMOnly city (Just rid) Maps.GetRoutesReq {waypoints = pointsNE, mode = Just Maps.CAR, calcPoints = True}
    pure $ either (const Nothing) listToMaybe result
  _ -> pure Nothing

reindexPool :: (ServiceFlow m r, Redis.HedisFlow m r, MonadMask m) => Settings -> Text -> m ()
reindexPool settings rid =
  getPlan rid >>= \case
    Just plan | plan.runState == Open -> do
      let points = map stopPoint plan.stops
      mbRoute <- routeOf (Id plan.cityId) rid points
      let path = maybe points (\route -> if null route.points then points else route.points) mbRoute
          sampled = samplePolyline settings.poolSampleMeters path
          size = length sampled
      withRunLock rid $
        getPlan rid >>= \case
          Just current | current.runState == Open && current.version == plan.version && size > 0 -> do
            void $ Redis.geoAdd (poolKey plan.cityId plan.tier) [(point.lon, point.lat, encodeUtf8 (poolMember rid s)) | (s, point) <- zip [0 ..] sampled]
            removeMembers plan.cityId plan.tier rid [size .. current.poolSize - 1]
            putPlan settings current {poolSize = size}
          _ -> pure ()
    _ -> pure ()

copyLocation :: MonadFlow m => UTCTime -> DLoc.Location -> m DLoc.Location
copyLocation now source = do
  locationId <- generateGUID
  pure
    DLoc.Location
      { id = locationId,
        lat = source.lat,
        lon = source.lon,
        address = source.address,
        createdAt = now,
        updatedAt = now,
        merchantId = source.merchantId,
        merchantOperatingCityId = source.merchantOperatingCityId
      }

settleRun ::
  ( ServiceFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    EsqDBReplicaFlow m r,
    BeamFlow m r
  ) =>
  DRB.Booking ->
  RunPlan ->
  m DRB.Booking
settleRun booking plan = do
  now <- getCurrentTime
  locations <- forM plan.stops $ \stop -> QL.findById (Id stop.locationId) >>= fromMaybeM (InternalError $ "shared ride run " <> plan.runId <> ": stop location " <> stop.locationId <> " not found") >>= copyLocation now
  case NE.nonEmpty locations of
    Nothing -> pure booking
    Just locationsNE -> do
      QL.createMany locations
      let firstStop = NE.head locationsNE
          lastStop = NE.last locationsNE
          middle = drop 1 (NE.init locationsNE)
          mbMerchant = Just booking.providerId
          mbCity = Just booking.merchantOperatingCityId
          setRoute entityId tag = do
            SLM.buildPickUpLocationMapping firstStop.id entityId tag mbMerchant mbCity >>= QLM.create
            SLM.syncStopMappings' entityId tag mbMerchant mbCity (map (.id) middle) lastStop.id
      quote <- QQuote.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      searchReq <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
      mbRide <- QRide.findActiveByRBId booking.id
      mbRoute <- routeOf booking.merchantOperatingCityId booking.id.getId (map stopPoint plan.stops)
      let straightMeters = sum (zipWith (\a b -> roundToIntegral (metersBetween a b)) (map stopPoint plan.stops) (drop 1 (map stopPoint plan.stops)))
          distance = fromMaybe (Meters straightMeters) (mbRoute >>= (.distance))
          duration = fromMaybe (Seconds (sum plan.legSec)) (mbRoute >>= (.duration))
          hasStops = Just (not (null middle))
      setRoute booking.id.getId DLM.BOOKING
      setRoute searchReq.id.getId DLM.SEARCH_REQUEST
      QRB.updateHasStops booking.id hasStops
      whenJust mbRide $ \ride -> do
        setRoute ride.id.getId DLM.RIDE
        QRide.updateHasStops ride.id hasStops
      QSR.updateByPrimaryKey searchReq {DSR.fromLocation = firstStop, DSR.toLocation = Just lastStop, DSR.stops = middle, DSR.hasStops = hasStops, DSR.estimatedDistance = Just distance, DSR.estimatedDuration = Just duration}
      mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
      case mbFarePolicy of
        Just farePolicy -> do
          fareParams <- SFP.calculateFareParametersForFarePolicy farePolicy (Just distance) (Just duration) booking.merchantOperatingCityId Nothing
          let fare = FC.fareSum fareParams Nothing
          commission <- FC.calculateCommission fareParams mbFarePolicy
          QFP.create fareParams
          QRB.updateMultipleById fare Nothing (Just distance) (Just duration) Nothing fareParams.id.getId booking.id
          QRB.updateCommission commission booking.id
          QQuote.updateEstimatedFareAndFareParameters quote.id fare fareParams.id
        Nothing -> QRB.updateMultipleById booking.estimatedFare Nothing (Just distance) (Just duration) Nothing booking.fareParams.id.getId booking.id
      QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
