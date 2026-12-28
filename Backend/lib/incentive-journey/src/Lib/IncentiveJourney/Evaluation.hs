{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | Milestone.evaluation: condition JsonLogic only ({ "logic": … }).
-- Slabs live in rewardMetadata (not evaluation). Stats.currentMetrics: bag + in/out + slabPercent.
module Lib.IncentiveJourney.Evaluation
  ( evaluationLogic,
    MetricScope (..),
    metricScopeFor,
    hasTimeBounds,
    evaluationIncludeMetricsAllDay,
    netOffPayout,
    netOffDelta,
    currentMetricsObject,
    mergeCurrentMetrics,
    mergeCurrentMetricsScoped,
    maxMergeCurrentMetrics,
    bumpEarningsInCurrentMetrics,
    bumpMetricCountInCurrentMetrics,
    bumpMetricCountInCurrentMetricsWithRedisFloor,
    setMetricCountSplitInCurrentMetrics,
    copyMetricCountSplit,
    bumpInsideRideCountersInCurrentMetrics,
    enrichCurrentMetricsWithDerivedRates,
    metricInsideKey,
    metricOutsideKey,
    lookupNumber,
    lookupMetricInt,
    lookupMetricIntIn,
    lookupOnlineMinutes,
    setSlabPercent,
    earningInsideKey,
    earningOutsideKey,
    slabPercentKey,
    campaignBehaviorMetricBaseNames,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import qualified Kernel.Types.TimeBound as TB

earningInsideKey :: Text
earningInsideKey = "earningInsideTimebound"

earningOutsideKey :: Text
earningOutsideKey = "earningOutsideTimebound"

slabPercentKey :: Text
slabPercentKey = "slabPercent"

-- | Base names for the five campaign behaviour counters (in/out suffixes applied).
campaignBehaviorMetricBaseNames :: [Text]
campaignBehaviorMetricBaseNames =
  [ "onlineMinutes",
    "rrReceived",
    "rrAccepted",
    "dxCancel",
    "dafCancel",
    "nudgeCancel"
  ]

metricInsideKey :: Text -> Text
metricInsideKey base = base <> "InsideTimebound"

metricOutsideKey :: Text -> Text
metricOutsideKey base = base <> "OutsideTimebound"

-- | Which part of the period a milestone's metrics count: inside + outside the window, or inside only.
data MetricScope = AllDayMetrics | InsideTimeboundMetrics
  deriving (Eq, Show)

hasTimeBounds :: Maybe TB.TimeBound -> Bool
hasTimeBounds = \case
  Nothing -> False
  Just TB.Unbounded -> False
  Just _ -> True

-- | Without a window the flag has no effect.
metricScopeFor :: Bool -> Maybe TB.TimeBound -> MetricScope
metricScopeFor includeAllDay mbTimeBounds
  | not includeAllDay && hasTimeBounds mbTimeBounds = InsideTimeboundMetrics
  | otherwise = AllDayMetrics

-- | Settings key in the evaluation column, beside "logic".
includeMetricsAllDayKey :: AKey.Key
includeMetricsAllDayKey = "includeMetricsAllDay"

-- | Absent (or not a Bool) = True, so existing milestones keep counting the whole day.
evaluationIncludeMetricsAllDay :: Maybe A.Value -> Bool
evaluationIncludeMetricsAllDay = \case
  Just (A.Object o) | Just (A.Bool b) <- AKM.lookup includeMetricsAllDayKey o -> b
  _ -> True

-- | JsonLogic gate from evaluation column (key "logic"); a stored bare rule is still read as the rule.
-- A settings-only object ({"includeMetricsAllDay": false}) is not a rule, so simple milestones keep their condition.
evaluationLogic :: Maybe A.Value -> Maybe A.Value
evaluationLogic = \case
  Just (A.Object o)
    | Just logic <- AKM.lookup "logic" o -> nonNull logic
    | AKM.member includeMetricsAllDayKey o -> Nothing
  other -> other >>= nonNull
  where
    nonNull A.Null = Nothing
    nonNull v = Just v

-- | max(0, (guaranteeAmount - earnings) * slabPercent / 100), rounded to Int rupees.
netOffPayout :: Int -> HighPrecMoney -> Int -> Int
netOffPayout guaranteeAmount earnings slabPercent =
  max 0 (netOffDelta guaranteeAmount earnings slabPercent)

-- | (guarantee - earnings) * pct / 100 — may be negative before max(0, …) in netOffPayout.
netOffDelta :: Int -> HighPrecMoney -> Int -> Int
netOffDelta guaranteeAmount earnings slabPercent =
  let earn = round earnings :: Int
      raw = (guaranteeAmount - earn) * slabPercent
   in raw `div` 100

currentMetricsObject :: Maybe A.Value -> AKM.KeyMap A.Value
currentMetricsObject = \case
  Just (A.Object o) -> o
  _ -> AKM.empty

-- | Derived fields must not be max-merged: counters can move while an old rate/slab
-- stays higher. Strip before merge; recompute rates after (callers refresh slabPercent).
derivedCurrentMetricsKeys :: [Text]
derivedCurrentMetricsKeys =
  [ "acceptanceRate",
    "cancellationRate",
    slabPercentKey
  ]

stripDerivedCurrentMetrics :: AKM.KeyMap A.Value -> AKM.KeyMap A.Value
stripDerivedCurrentMetrics o =
  foldl' (\acc k -> AKM.delete (AKey.fromText k) acc) o derivedCurrentMetricsKeys

-- | Set a campaign behaviour counter from an Inside/OutsideTimebound split (settle / Saarthi
-- refresh). Callers split ping-credited intervals with Window.onlineMinutesInsideOutsideIntervals
-- against the milestone timeBounds. Flat base = inside + outside (same as 'lookupMetricInt').
--
-- Raise-only: a driver's online minutes must never go down on screen or in payout, so the two
-- values read (Inside, and the all-day total = max(Inside + Outside, flat)) each keep
-- max(existing, ping) — a ping recompute that comes out lower (late/out-of-order pings) never
-- lowers what was already shown. Outside is the remainder (total − Inside), so taking the larger
-- Inside from one source and the larger Outside from the other can never count a minute twice.
setMetricCountSplitInCurrentMetrics :: Maybe A.Value -> Text -> Int -> Int -> Maybe A.Value
setMetricCountSplitInCurrentMetrics mbExisting baseName inside outside =
  let current k = maybe 0 round (lookupNumber mbExisting k)
      curIns = current (metricInsideKey baseName)
      curAll = max (curIns + current (metricOutsideKey baseName)) (current baseName)
      ins = max curIns (max 0 inside)
      total = max curAll (max 0 inside + max 0 outside)
      out = max 0 (total - ins)
      o = stripDerivedCurrentMetrics (currentMetricsObject mbExisting)
      updated =
        AKM.insert (AKey.fromText baseName) (A.Number (fromIntegral total)) $
          AKM.insert (AKey.fromText (metricInsideKey baseName)) (A.Number (fromIntegral ins)) $
            AKM.insert (AKey.fromText (metricOutsideKey baseName)) (A.Number (fromIntegral out)) o
   in enrichCurrentMetricsWithDerivedRates (Just (A.Object updated))

-- | Copy baseName + its Inside/OutsideTimebound keys from src over dst exactly (other dst keys
-- kept), then refresh rates. Keys missing in src are left as in dst.
copyMetricCountSplit :: Maybe A.Value -> Maybe A.Value -> Text -> Maybe A.Value
copyMetricCountSplit src dst baseName =
  let srcObj = currentMetricsObject src
      copyKey acc k = maybe acc (\v -> AKM.insert (AKey.fromText k) v acc) (AKM.lookup (AKey.fromText k) srcObj)
      updated = foldl' copyKey (currentMetricsObject dst) [baseName, metricInsideKey baseName, metricOutsideKey baseName]
   in enrichCurrentMetricsWithDerivedRates (Just (A.Object updated))

-- | Progressive merge: never lower an existing numeric stats field with a smaller bag value
-- (protects DB currentMetrics if Redis was wiped and rebuilt at 0).
-- Recomputes acceptance/cancellation rates from the merged counts.
mergeCurrentMetrics :: Maybe A.Value -> HM.HashMap Text Int -> Maybe A.Value
mergeCurrentMetrics mbExisting bag = mergeCurrentMetricsScoped mbExisting bag bag

-- | Behaviour *InsideTimebound keys take only the inside bag: copying all-day counts there would
-- double-count them in Inside + Outside and leak them into inside-only milestones.
mergeCurrentMetricsScoped :: Maybe A.Value -> HM.HashMap Text Int -> HM.HashMap Text Int -> Maybe A.Value
mergeCurrentMetricsScoped mbExisting allDayBag insideBag =
  let base = stripDerivedCurrentMetrics (currentMetricsObject mbExisting)
      raise acc' (tk, v) =
        let aKey = AKey.fromText tk
            existingN = case AKM.lookup aKey acc' of
              Just (A.Number n) -> round n
              _ -> 0
            kept = max existingN v
         in AKM.insert aKey (A.Number (fromIntegral kept)) acc'
      flat = foldl' raise base (HM.toList allDayBag)
      -- Keep the tick-written InsideTimebound keys in sync so rates never see Inside=4, flat=2.
      merged =
        foldl'
          raise
          flat
          [ (metricInsideKey k, v)
            | (k, v) <- HM.toList insideBag,
              k `elem` campaignBehaviorMetricBaseNames
          ]
   in enrichCurrentMetricsWithDerivedRates (Just (A.Object merged))

-- | Union two currentMetrics blobs; numeric keys keep the higher value (lost-update guard
-- when an upsert was computed from a slightly stale read under the stats row lock).
-- Rates are recomputed from merged counts; slabPercent is stripped (caller refreshes).
maxMergeCurrentMetrics :: Maybe A.Value -> Maybe A.Value -> Maybe A.Value
maxMergeCurrentMetrics mbA mbB =
  case (mbA, mbB) of
    (Nothing, Nothing) -> Nothing
    _ ->
      let oa = stripDerivedCurrentMetrics (currentMetricsObject mbA)
          ob = stripDerivedCurrentMetrics (currentMetricsObject mbB)
          keys = AKM.keys oa <> filter (`notElem` AKM.keys oa) (AKM.keys ob)
          merged =
            foldl'
              ( \acc k ->
                  case (AKM.lookup k oa, AKM.lookup k ob) of
                    (Just (A.Number na), Just (A.Number nb)) ->
                      AKM.insert k (A.Number (max na nb)) acc
                    (Just va, Just _) -> AKM.insert k va acc
                    (Just va, Nothing) -> AKM.insert k va acc
                    (Nothing, Just vb) -> AKM.insert k vb acc
                    (Nothing, Nothing) -> acc
              )
              AKM.empty
              keys
       in enrichCurrentMetricsWithDerivedRates (Just (A.Object merged))

bumpEarningsInCurrentMetrics :: Maybe A.Value -> Bool -> HighPrecMoney -> Maybe A.Value
bumpEarningsInCurrentMetrics mbExisting insideTimeBound =
  bumpNumericInCurrentMetrics mbExisting (if insideTimeBound then earningInsideKey else earningOutsideKey)

-- | Bump a campaign behaviour counter into Inside/OutsideTimebound keys, then refresh derived rates.
bumpMetricCountInCurrentMetrics :: Maybe A.Value -> Text -> Bool -> Int -> Maybe A.Value
bumpMetricCountInCurrentMetrics mbExisting baseName insideTimeBound delta =
  let key = if insideTimeBound then metricInsideKey baseName else metricOutsideKey baseName
   in enrichCurrentMetricsWithDerivedRates $
        bumpNumericInCurrentMetrics mbExisting key (fromIntegral delta)

-- | Inside + redisFloor>0: set InsideTimebound = max(existing, redisFloor) — Redis ij:bm is SoT.
-- Idempotent under Kafka redelivery / duplicate ticks (no delta add). Outside (or redisFloor=0
-- e.g. key miss): delta-only — ij:bm has no outside counter.
-- Absolute ping overwrite (settle / Saarthi refresh) uses setMetricCountSplitInCurrentMetrics
-- with a timeBounds split — not this tick path (must not dump total into Inside and clear Outside).
bumpMetricCountInCurrentMetricsWithRedisFloor :: Maybe A.Value -> Text -> Bool -> Int -> Int -> Maybe A.Value
bumpMetricCountInCurrentMetricsWithRedisFloor mbExisting baseName insideTimeBound delta redisFloor
  | insideTimeBound && redisFloor > 0 =
    ensureMetricInsideAtLeast mbExisting baseName redisFloor
  | otherwise =
    bumpMetricCountInCurrentMetrics mbExisting baseName insideTimeBound delta

-- | Raise InsideTimebound to at least redisFloor (Redis ij:bm SoT), keep flat base in sync,
-- then refresh rates. Flat keys from ride-end merges must not lag Inside (acceptanceRate 200%).
-- Flat only rises: it may already include OutsideTimebound / all-day counts above redisFloor.
ensureMetricInsideAtLeast :: Maybe A.Value -> Text -> Int -> Maybe A.Value
ensureMetricInsideAtLeast mbMetrics baseName redisFloor =
  let insideKey = metricInsideKey baseName
      flatKey = AKey.fromText baseName
      curInside = maybe 0 round (lookupNumber mbMetrics insideKey)
      curFlat = maybe 0 round (lookupNumber mbMetrics baseName)
      alreadyOk = redisFloor <= curInside && redisFloor <= curFlat
   in if alreadyOk
        then enrichCurrentMetricsWithDerivedRates mbMetrics
        else
          let o = currentMetricsObject mbMetrics
              updated =
                AKM.insert flatKey (A.Number (fromIntegral (max curFlat redisFloor))) $
                  AKM.insert (AKey.fromText insideKey) (A.Number (fromIntegral (max curInside redisFloor))) o
           in enrichCurrentMetricsWithDerivedRates (Just (A.Object updated))

-- | Ride-end inside the milestone window: add the ride to the ride counters' *InsideTimebound keys.
bumpInsideRideCountersInCurrentMetrics :: Maybe A.Value -> [(Text, Int)] -> Maybe A.Value
bumpInsideRideCountersInCurrentMetrics =
  foldl' (\acc (base, delta) -> bumpNumericInCurrentMetrics acc (metricInsideKey base) (fromIntegral delta))

-- | Persist period-scoped rates next to counts in currentMetrics (for UI / settle).
-- acceptanceRate = rrAccepted*100/rrReceived; cancellationRate = (dx+daf)*100/rrAccepted.
-- Cap at 100 — counts must never imply >100% (guards flat/Inside skew).
enrichCurrentMetricsWithDerivedRates :: Maybe A.Value -> Maybe A.Value
enrichCurrentMetricsWithDerivedRates mbMetrics =
  let rrRecv = lookupMetricInt mbMetrics mempty "rrReceived"
      rrAcc = lookupMetricInt mbMetrics mempty "rrAccepted"
      cancels =
        lookupMetricInt mbMetrics mempty "dxCancel"
          + lookupMetricInt mbMetrics mempty "dafCancel"
      (acceptRate, cancelRate) = derivedRates rrRecv rrAcc cancels
      o = currentMetricsObject mbMetrics
      updated =
        AKM.insert (AKey.fromText "acceptanceRate") (A.Number (fromIntegral acceptRate)) $
          AKM.insert (AKey.fromText "cancellationRate") (A.Number (fromIntegral cancelRate)) o
   in Just (A.Object updated)

derivedRates :: Int -> Int -> Int -> (Int, Int)
derivedRates rrRecv rrAcc cancels =
  let acceptRate =
        if rrRecv <= 0
          then 0
          else min 100 ((rrAcc * 100) `div` rrRecv)
      cancelRate =
        if rrAcc <= 0
          then if cancels <= 0 then 0 else 100
          else min 100 ((cancels * 100) `div` rrAcc)
   in (acceptRate, cancelRate)

bumpNumericInCurrentMetrics :: Maybe A.Value -> Text -> HighPrecMoney -> Maybe A.Value
bumpNumericInCurrentMetrics mbExisting key delta =
  let o = currentMetricsObject mbExisting
      aKey = AKey.fromText key
      existing = case AKM.lookup aKey o of
        Just (A.Number n) -> realToFrac n
        _ -> 0
      updated = AKM.insert aKey (A.Number (realToFrac (existing + delta))) o
   in Just (A.Object updated)

lookupNumber :: Maybe A.Value -> Text -> Maybe HighPrecMoney
lookupNumber mbMetrics key = do
  A.Object o <- mbMetrics
  case AKM.lookup (AKey.fromText key) o of
    Just (A.Number n) -> Just (realToFrac n)
    _ -> Nothing

-- | Resolve slab metric from currentMetrics or bag (Int-ish).
-- Tick path writes *InsideTimebound / *OutsideTimebound. Prefer those over a flat key —
-- ride-end merges can leave flat "dafCancel": 0 that must not mask InsideTimebound: 1.
-- A higher flat key still wins: ride counters keep their all-day value flat and add only an Inside key.
lookupMetricInt :: Maybe A.Value -> HM.HashMap Text Int -> Text -> Int
lookupMetricInt mbMetrics bag metricName =
  let mbInside = lookupNumber mbMetrics (metricInsideKey metricName)
      mbOutside = lookupNumber mbMetrics (metricOutsideKey metricName)
      mbFlat = lookupNumber mbMetrics metricName
   in case (mbInside, mbOutside) of
        (Nothing, Nothing) ->
          case mbFlat of
            Just n -> round n
            Nothing ->
              HM.lookupDefault 0 metricName bag
                `max` HM.lookupDefault 0 (metricInsideKey metricName) bag
        _ ->
          (maybe 0 round mbInside + maybe 0 round mbOutside)
            `max` maybe 0 round mbFlat

-- | Inside only: the *InsideTimebound key (missing = 0, never the flat all-day key); rates from inside counts.
lookupMetricIntIn :: MetricScope -> Maybe A.Value -> HM.HashMap Text Int -> Text -> Int
lookupMetricIntIn AllDayMetrics mbMetrics bag metricName = lookupMetricInt mbMetrics bag metricName
lookupMetricIntIn InsideTimeboundMetrics mbMetrics bag metricName
  | metricName == "acceptanceRate" = fst rates
  | metricName == "cancellationRate" = snd rates
  | otherwise = inside metricName
  where
    rates = derivedRates (inside "rrReceived") (inside "rrAccepted") (inside "dxCancel" + inside "dafCancel")
    inside name =
      let key = if "InsideTimebound" `T.isSuffixOf` name then name else metricInsideKey name
       in case lookupNumber mbMetrics key of
            Just n -> round n
            Nothing -> HM.lookupDefault 0 key bag

-- | Online minutes for MG slabs (flat "onlineMinutes", same as other metrics).
lookupOnlineMinutes :: MetricScope -> Maybe A.Value -> HM.HashMap Text Int -> Int
lookupOnlineMinutes scope mbMetrics bag = lookupMetricIntIn scope mbMetrics bag "onlineMinutes"

setSlabPercent :: Maybe A.Value -> Int -> Maybe A.Value
setSlabPercent mbExisting percent =
  let o = currentMetricsObject mbExisting
      updated = AKM.insert (AKey.fromText slabPercentKey) (A.Number (fromIntegral percent)) o
   in Just (A.Object updated)
