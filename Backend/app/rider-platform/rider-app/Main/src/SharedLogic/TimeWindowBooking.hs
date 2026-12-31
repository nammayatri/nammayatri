-- | Pure rules for TimeWindow ticket services (parking): duration tariff and booking-window checks.
-- Ported from ParkWise backend/src/lib/tariff.ts and booking.ts; keep results identical to those.
module SharedLogic.TimeWindowBooking
  ( DurationTariff (..),
    calculateFee,
    resolveBookingStart,
    snapBookingStart,
    checkBookingWindow,
    effectiveMaxMinutes,
    advanceBookingMaxDays,
    parkingHoldSeconds,
    overlaps,
    peakOverlap,
    firstWithRoom,
    hasRoom,
    relocateStays,
    StayFilter (..),
    stayMatches,
    localDay,
  )
where

import qualified Data.Aeson as A
import Data.List (sortOn)
import Data.OpenApi (NamedSchema (..), ToSchema (..))
import qualified Data.Text as T
import Data.Time (Day, UTCTime (..), addDays, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney (..), Seconds (..))

-- | Stored in service_people_category.duration_tariff as {"tariffType": ..., "rules": ...};
-- "rules" is ParkWise's tariff_rules.rules_json unchanged.
data DurationTariff
  = FlatTariff Double
  | ProgressiveTariff Double [(Double, Double)] -- base fare, slabs of (min hours, rate per hour)
  | TimeBasedTariff [(Int, Int, Double)] -- local start minute, local end minute, rate per hour
  deriving (Show, Eq)

instance A.FromJSON DurationTariff where
  parseJSON = A.withObject "DurationTariff" $ \o -> do
    tariffType :: Text <- o A..: "tariffType"
    case tariffType of
      "flat" -> o A..: "rules" >>= A.withObject "flat" (\r -> FlatTariff <$> r A..:? "amount" A..!= 0)
      "progressive" ->
        o A..: "rules"
          >>= A.withObject "progressive" (\r -> ProgressiveTariff <$> r A..:? "base_fare" A..!= 0 <*> (r A..:? "slabs" A..!= [] >>= mapM slab))
      "time_based" -> o A..: "rules" >>= fmap TimeBasedTariff . mapM band
      other -> fail $ "unknown tariffType" <> T.unpack other
    where
      slab = A.withObject "slab" $ \s -> (,) <$> s A..: "min_hours" <*> s A..: "rate_per_hour"
      band = A.withObject "band" $ \b -> (,,) <$> (b A..: "start_time" >>= hhmm) <*> (b A..: "end_time" >>= hhmm) <*> b A..: "rate_per_hour"
      hhmm txt = case mapM (readMaybe . T.unpack) (T.splitOn ":" txt) of
        Just [h, m] -> pure (h * 60 + m)
        Just [h] -> pure (h * 60)
        _ -> fail $ "bad HH:MM " <> T.unpack txt

-- | Writes the same ParkWise shape the FromJSON instance reads.
instance A.ToJSON DurationTariff where
  toJSON = \case
    FlatTariff amount -> tariffOf "flat" $ A.object ["amount" A..= amount]
    ProgressiveTariff baseFare slabs ->
      tariffOf "progressive" $ A.object ["base_fare" A..= baseFare, "slabs" A..= [A.object ["min_hours" A..= h, "rate_per_hour" A..= r] | (h, r) <- slabs]]
    TimeBasedTariff bands -> tariffOf "time_based" $ A.toJSON [A.object ["start_time" A..= hhmm s, "end_time" A..= hhmm e, "rate_per_hour" A..= r] | (s, e, r) <- bands]
    where
      tariffOf (tariffType :: Text) rules = A.object ["tariffType" A..= tariffType, "rules" A..= rules]
      hhmm minutes = T.justifyRight 2 '0' (show (minutes `div` 60)) <> ":" <> T.justifyRight 2 '0' (show (minutes `mod` 60))

-- | A free-form object in the API docs: the tariff's shape depends on tariffType.
instance ToSchema DurationTariff where
  declareNamedSchema _ = pure $ NamedSchema (Just "DurationTariff") mempty

-- | Fee for [start, end), rounded half-up to 2 decimals like tariff.ts. Time-based bands use city-local clock time.
calculateFee :: Seconds -> DurationTariff -> UTCTime -> UTCTime -> HighPrecMoney
calculateFee tz tariff start end
  | end <= start = 0
  | otherwise = round2 $ case tariff of
    FlatTariff amount -> amount
    ProgressiveTariff base slabs -> progressiveFee base slabs (realToFrac (diffUTCTime end start) / 3600)
    TimeBasedTariff bands -> timeBasedFee bands
  where
    round2 :: Double -> HighPrecMoney
    round2 x = HighPrecMoney (toRational (floor (x * 100 + 0.5) :: Integer) / 100)

    timeBasedFee bands = go start 0
      where
        go cur acc
          | cur >= end = acc
          | otherwise =
            let next = min (addUTCTime 60 cur) end
             in go next (acc + realToFrac (diffUTCTime next cur) / 3600 * rateAt (localMinuteOfDay tz cur))
        rateAt m = maybe 0 (\(_, _, r) -> r) (find (covers m) bands)
        covers m (s, e, _)
          | s < e = m >= s && m < e
          | otherwise = m >= s || m < e -- overnight band, e.g. 22:00-06:00

progressiveFee :: Double -> [(Double, Double)] -> Double -> Double
progressiveFee base slabs hours = go base 0 (sortOn fst slabs)
  where
    go fee _ [] = fee
    go fee prev ((minHours, rate) : rest)
      | hours <= minHours = fee
      | otherwise =
        let next = maybe (1 / 0) fst (listToMaybe rest)
            inSlab = min hours next - max minHours prev
            fee' = if inSlab > 0 then fee + inSlab * rate else fee
         in if hours <= next then fee' else go fee' next rest

localMinuteOfDay :: Seconds -> UTCTime -> Int
localMinuteOfDay (Seconds tz) t = ((floor (utcTimeToPOSIXSeconds t) + tz) `div` 60) `mod` 1440

localDay :: Seconds -> UTCTime -> Day
localDay (Seconds tz) t = utctDay (addUTCTime (fromIntegral tz) t)

-- | A start within 120 seconds of now (or none) means now; quote and booking both use this rule.
snapBookingStart :: UTCTime -> Maybe UTCTime -> UTCTime
snapBookingStart now = maybe now (\start -> if abs (diffUTCTime start now) <= 120 then now else start)

-- | Omitted, or within 2 minutes of now, means start now. Otherwise the start must be in the future
-- and before local midnight ending today + advanceDays. Start-time granularity is left to the client.
resolveBookingStart :: Seconds -> Int -> UTCTime -> Maybe UTCTime -> Either Text UTCTime
resolveBookingStart tz@(Seconds tzSecs) advanceDays now = \case
  Nothing -> Right now
  Just start
    | abs (diffUTCTime start now) <= 120 -> Right now
    | start <= now -> Left "start time must be now or in the future"
    | start >= lastAllowed -> Left $ if advanceDays == 0 then "Advance bookings are allowed for today only" else "Advance bookings are allowed up to " <> show advanceDays <> " day(s) ahead"
    | otherwise -> Right start
  where
    lastAllowed = addUTCTime (fromIntegral (negate tzSecs)) (UTCTime (addDays (1 + fromIntegral advanceDays) (localDay tz now)) 0)

checkBookingWindow :: Int -> UTCTime -> UTCTime -> Either Text ()
checkBookingWindow maxMinutes start end
  | end <= start = Left "end time must be after start time"
  | diffUTCTime end start > fromIntegral (maxMinutes * 60) = Left $ "Parking duration cannot exceed " <> show maxMinutes <> " minutes for this zone"
  | otherwise = Right ()

-- | Zone max duration; unset or non-positive falls back to the 24h platform ceiling.
effectiveMaxMinutes :: Maybe Int -> Int
effectiveMaxMinutes = \case
  Just m | m > 0 -> m
  _ -> 1440

-- | rider_config.parkingConfig.advanceBookingMaxDays, default 0 (today only).
advanceBookingMaxDays :: Maybe Int -> Int
advanceBookingMaxDays = max 0 . fromMaybe 0

-- | rider_config.parkingConfig.holdSeconds: how long an unpaid booking holds its space, default 300.
parkingHoldSeconds :: Maybe Int -> NominalDiffTime
parkingHoldSeconds = fromIntegral . max 0 . fromMaybe 300

-- | An empty window (a stopped booking that never started) overlaps nothing.
overlaps :: UTCTime -> UTCTime -> (UTCTime, UTCTime) -> Bool
overlaps start end (s, e) = s < e && s < end && e > start

-- | The first bay, in the given order, with a space left in [start, end) given its capacity and the windows holding it.
-- A bay without a capacity is never full.
firstWithRoom :: UTCTime -> UTCTime -> [(bay, Maybe Int, [(UTCTime, UTCTime)])] -> Maybe bay
firstWithRoom start end bays = listToMaybe [bay | (bay, capacity, held) <- bays, hasRoom start end capacity held]

hasRoom :: UTCTime -> UTCTime -> Maybe Int -> [(UTCTime, UTCTime)] -> Bool
hasRoom start end capacity held = maybe True (> peakOverlap start end held) capacity

-- | Where each stay goes: the first bay, in the given order, with room for its whole window, counting the stays placed before it.
-- Nothing when one fits nowhere, so either every stay moves or none does.
relocateStays :: Eq bay => [(bay, Maybe Int, [(UTCTime, UTCTime)])] -> [(stay, (UTCTime, UTCTime))] -> Maybe [(stay, bay)]
relocateStays _ [] = Just []
relocateStays bays ((stay, window@(s, e)) : rest) = do
  bay <- firstWithRoom s e bays
  ((stay, bay) :) <$> relocateStays [(b, capacity, if b == bay then window : held else held) | (b, capacity, held) <- bays] rest

-- | What a parking bookings request narrows the stays to besides dates, zone and entry status. Each part is independent and
-- every part that is set must hold (AND), so a request can ask for any mix of them.
data StayFilter category = StayFilter
  { plate :: Maybe Text, -- the plate as it is compared: already normalized (capitals, letters and digits only)
    category :: Maybe category, -- the vehicle type
    liveAt :: Maybe UTCTime -- Just now: only the stays that cover that moment
  }

-- | Whether a stay passes the filter, given its normalized plate, vehicle type and window. A plate that is empty once normalized is
-- neither a plate nor a match, so it passes nothing instead of everything. A stay is live from its start up to, not including, its end.
stayMatches :: Eq category => StayFilter category -> Maybe Text -> Maybe category -> UTCTime -> UTCTime -> Bool
stayMatches f stayPlate stayCategory start end =
  maybe True (\p -> not (T.null p) && stayPlate == Just p) f.plate
    && maybe True (\c -> stayCategory == Just c) f.category
    && maybe True (\now -> start <= now && now < end) f.liveAt

-- | Most windows active at once inside [start, end). Concurrency only rises at a window's start,
-- so checking at start and at each later window start is enough.
peakOverlap :: UTCTime -> UTCTime -> [(UTCTime, UTCTime)] -> Int
peakOverlap start end windows =
  let ws = filter (overlaps start end) windows
      points = start : [s | (s, _) <- ws, s > start]
   in maximum [length [() | (s, e) <- ws, s <= t, e > t] | t <- points]
