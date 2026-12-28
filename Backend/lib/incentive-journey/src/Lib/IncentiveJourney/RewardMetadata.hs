{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | rewardMetadata / streakEndRewardMetadata parsers for NetOff + streak periodDays.
-- Slabs live here; evaluation column is condition JsonLogic only.
module Lib.IncentiveJourney.RewardMetadata
  ( AmountSlab (..),
    PercentSlab (..),
    MetricPercentRule (..),
    MgAmountFromValueUnit (..),
    MilestoneRewardMeta (..),
    StreakRewardMeta (..),
    parseMilestoneRewardMeta,
    decodeMilestoneRewardMeta,
    parseStreakRewardMeta,
    decodeStreakRewardMeta,
    injectPeriodDaysIntoStreakMeta,
    replacePeriodDaysInStreakMeta,
    streakMetaPeriodDays,
    mgAmountSlabsInMinutes,
    streakMgAmountSlabsInMinutes,
    resolveAmountSlab,
    resolvePercentSlab,
    resolveMinPercent,
    netEarningsForCampaign,
    -- | TODOCAMPAIGN: replace with real violation metric names when product finalizes.
    violationMetricNamesPlaceholder,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson (Value, withObject, (.:), (.:?))
import qualified Data.Aeson as A
import Data.Ord (comparing)
import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import qualified Lib.IncentiveJourney.Evaluation as Evaluation

-- | Unit of mgAmountSlabs[].fromValue as sent by dashboard/UI.
-- Backend always compares against online minutes; Hours is converted (*60) at resolve time.
-- Default Minutes keeps existing configs (0/60/180) working unchanged.
data MgAmountFromValueUnit = Minutes | Hours
  deriving (Eq, Show, Generic)
  deriving anyclass (ToSchema)

instance A.ToJSON MgAmountFromValueUnit where
  toJSON Minutes = A.String "Minutes"
  toJSON Hours = A.String "Hours"

instance A.FromJSON MgAmountFromValueUnit where
  parseJSON = A.withText "MgAmountFromValueUnit" $ \t ->
    case T.toLower t of
      "hours" -> pure Hours
      "hour" -> pure Hours
      "minutes" -> pure Minutes
      "minute" -> pure Minutes
      "mins" -> pure Minutes
      _ -> pure Minutes

-- | MG amount by online-minutes threshold (fromValue unit via mgAmountSlabsFromValueUnit).
data AmountSlab = AmountSlab
  { fromValue :: Int,
    amount :: Int
  }
  deriving (Eq, Show, Generic)
  deriving anyclass (ToSchema)

instance A.FromJSON AmountSlab where
  parseJSON = withObject "AmountSlab" $ \o ->
    AmountSlab
      <$> o .: "fromValue"
      <*> o .: "amount"

instance A.ToJSON AmountSlab where
  toJSON AmountSlab {..} =
    A.object ["fromValue" A..= fromValue, "amount" A..= amount]

fromValueToMinutes :: MgAmountFromValueUnit -> Int -> Int
fromValueToMinutes Minutes v = v
fromValueToMinutes Hours v = v * 60

data PercentSlab = PercentSlab
  { fromValue :: Int,
    percent :: Int
  }
  deriving (Eq, Show, Generic)
  deriving anyclass (ToSchema)

instance A.FromJSON PercentSlab where
  parseJSON = withObject "PercentSlab" $ \o ->
    PercentSlab
      <$> o .: "fromValue"
      <*> o .: "percent"

instance A.ToJSON PercentSlab where
  toJSON PercentSlab {..} =
    A.object ["fromValue" A..= fromValue, "percent" A..= percent]

data MetricPercentRule = MetricPercentRule
  { metric :: Text,
    slabs :: [PercentSlab]
  }
  deriving (Eq, Show, Generic)
  deriving anyclass (ToSchema)

instance A.FromJSON MetricPercentRule where
  parseJSON = withObject "MetricPercentRule" $ \o ->
    MetricPercentRule
      <$> o .: "metric"
      <*> o .: "slabs"

instance A.ToJSON MetricPercentRule where
  toJSON MetricPercentRule {..} =
    A.object ["metric" A..= metric, "slabs" A..= slabs]

data MilestoneRewardMeta = MilestoneRewardMeta
  { includeEarningsAllDay :: Bool,
    -- | False with milestone timeBounds: MG online slabs + percent rules count only inside the window.
    includeMetricsAllDay :: Bool,
    -- | Online-time → MG amount. Preferred over static rewardValue when non-empty.
    mgAmountSlabs :: [AmountSlab],
    -- | Unit of mgAmountSlabs.fromValue. Default Minutes (existing configs). UI Hours → *60 at resolve.
    mgAmountSlabsFromValueUnit :: MgAmountFromValueUnit,
    -- | Per-metric % slabs; final payout uses minimum applicable %.
    percentSlabs :: [MetricPercentRule],
    -- | Violation-count % (sum of named inside-timebound metrics).
    violationPercentSlabs :: [PercentSlab],
    -- | Metric keys summed for violation %. Empty → use placeholder list.
    violationMetrics :: [Text]
  }
  deriving (Eq, Show, Generic)
  deriving anyclass (ToSchema)

instance A.FromJSON MilestoneRewardMeta where
  parseJSON = withObject "MilestoneRewardMeta" $ \o ->
    MilestoneRewardMeta
      <$> (o .:? "includeEarningsAllDay" A..!= False)
      <*> (o .:? "includeMetricsAllDay" A..!= True)
      <*> (o .:? "mgAmountSlabs" A..!= [])
      <*> (o .:? "mgAmountSlabsFromValueUnit" A..!= Minutes)
      <*> (o .:? "percentSlabs" A..!= [])
      <*> (o .:? "violationPercentSlabs" A..!= [])
      <*> (o .:? "violationMetrics" A..!= [])

instance A.ToJSON MilestoneRewardMeta where
  toJSON MilestoneRewardMeta {..} =
    A.object
      [ "includeEarningsAllDay" A..= includeEarningsAllDay,
        "includeMetricsAllDay" A..= includeMetricsAllDay,
        "mgAmountSlabs" A..= mgAmountSlabs,
        "mgAmountSlabsFromValueUnit" A..= mgAmountSlabsFromValueUnit,
        "percentSlabs" A..= percentSlabs,
        "violationPercentSlabs" A..= violationPercentSlabs,
        "violationMetrics" A..= violationMetrics
      ]

data StreakRewardMeta = StreakRewardMeta
  { includeEarningsAllDay :: Bool,
    includeMetricsAllDay :: Bool,
    mgAmountSlabs :: [AmountSlab],
    mgAmountSlabsFromValueUnit :: MgAmountFromValueUnit,
    percentSlabs :: [MetricPercentRule],
    violationPercentSlabs :: [PercentSlab],
    violationMetrics :: [Text],
    -- | Days per streak settlement slice; must divide campaign length.
    periodDays :: Maybe Int,
    -- | When True (default): negative (MG−earnings) rows reduce the streak sum.
    -- When False: treat those rows as 0 — only shortfalls count toward Cash.
    considerExtraEarning :: Bool,
    -- | Campaign-level NetOff earnings: when True, keep parking in net earnings.
    -- When False (default): subtract parking. Toll is always kept in net.
    -- Applies to all NetOff accumulation under this CJM (milestone + streak).
    includeExtraCharges :: Bool,
    -- | SWO fields may share this JSON; ignored for NetOff.
    serviceName :: Maybe Text,
    waiveOffMode :: Maybe Text,
    -- | Nudge-payout fields; ignored for NetOff / SWO.
    payoutAmountPerKm :: Maybe HighPrecMoney,
    bufferDistanceKm :: Maybe Double,
    maxDeadKm :: Maybe Double
  }
  deriving (Eq, Show, Generic)

instance A.FromJSON StreakRewardMeta where
  parseJSON = withObject "StreakRewardMeta" $ \o ->
    StreakRewardMeta
      <$> (o .:? "includeEarningsAllDay" A..!= False)
      <*> (o .:? "includeMetricsAllDay" A..!= True)
      <*> (o .:? "mgAmountSlabs" A..!= [])
      <*> (o .:? "mgAmountSlabsFromValueUnit" A..!= Minutes)
      <*> (o .:? "percentSlabs" A..!= [])
      <*> (o .:? "violationPercentSlabs" A..!= [])
      <*> (o .:? "violationMetrics" A..!= [])
      <*> (o .:? "periodDays")
      <*> (o .:? "considerExtraEarning" A..!= True)
      <*> (o .:? "includeExtraCharges" A..!= False)
      <*> (o .:? "serviceName")
      <*> (o .:? "waiveOffMode")
      <*> (o .:? "payoutAmountPerKm")
      <*> (o .:? "bufferDistanceKm")
      <*> (o .:? "maxDeadKm")

instance A.ToJSON StreakRewardMeta where
  toJSON StreakRewardMeta {..} =
    A.object $
      catMaybes
        [ Just ("includeEarningsAllDay" A..= includeEarningsAllDay),
          Just ("includeMetricsAllDay" A..= includeMetricsAllDay),
          Just ("mgAmountSlabs" A..= mgAmountSlabs),
          Just ("mgAmountSlabsFromValueUnit" A..= mgAmountSlabsFromValueUnit),
          Just ("percentSlabs" A..= percentSlabs),
          Just ("violationPercentSlabs" A..= violationPercentSlabs),
          Just ("violationMetrics" A..= violationMetrics),
          ("periodDays" A..=) <$> periodDays,
          Just ("considerExtraEarning" A..= considerExtraEarning),
          Just ("includeExtraCharges" A..= includeExtraCharges),
          ("serviceName" A..=) <$> serviceName,
          ("waiveOffMode" A..=) <$> waiveOffMode,
          ("payoutAmountPerKm" A..=) <$> payoutAmountPerKm,
          ("bufferDistanceKm" A..=) <$> bufferDistanceKm,
          ("maxDeadKm" A..=) <$> maxDeadKm
        ]

-- | Slabs with fromValue expressed in minutes for comparison to onlineMinutes.
mgAmountSlabsInMinutes :: MilestoneRewardMeta -> [AmountSlab]
mgAmountSlabsInMinutes meta =
  map (amountSlabInMinutes meta.mgAmountSlabsFromValueUnit) meta.mgAmountSlabs

streakMgAmountSlabsInMinutes :: StreakRewardMeta -> [AmountSlab]
streakMgAmountSlabsInMinutes meta =
  map (amountSlabInMinutes meta.mgAmountSlabsFromValueUnit) meta.mgAmountSlabs

amountSlabInMinutes :: MgAmountFromValueUnit -> AmountSlab -> AmountSlab
amountSlabInMinutes unit AmountSlab {fromValue, amount} =
  AmountSlab
    { fromValue = fromValueToMinutes unit fromValue,
      amount = amount
    }

-- | Strict decode for dashboard write validation. Left = malformed JSON shape/types.
decodeMilestoneRewardMeta :: Value -> Either String MilestoneRewardMeta
decodeMilestoneRewardMeta v =
  case A.fromJSON v of
    A.Success m -> Right m
    A.Error err -> Left err

-- | Soft parse for settle/eval: bad JSON → empty meta (no crash on legacy rows).
parseMilestoneRewardMeta :: Maybe Value -> MilestoneRewardMeta
parseMilestoneRewardMeta = \case
  Nothing -> emptyMilestoneMeta
  Just v -> either (const emptyMilestoneMeta) (\m -> m) (decodeMilestoneRewardMeta v)

emptyMilestoneMeta :: MilestoneRewardMeta
emptyMilestoneMeta =
  MilestoneRewardMeta
    { includeEarningsAllDay = False,
      includeMetricsAllDay = True,
      mgAmountSlabs = [],
      mgAmountSlabsFromValueUnit = Minutes,
      percentSlabs = [],
      violationPercentSlabs = [],
      violationMetrics = []
    }

decodeStreakRewardMeta :: Value -> Either String StreakRewardMeta
decodeStreakRewardMeta v =
  case A.fromJSON v of
    A.Success m -> Right m
    A.Error err -> Left err

-- | Soft parse for settle/eval: bad JSON → empty meta.
parseStreakRewardMeta :: Maybe Value -> StreakRewardMeta
parseStreakRewardMeta = \case
  Nothing -> emptyStreakMeta
  Just v -> either (const emptyStreakMeta) (\m -> m) (decodeStreakRewardMeta v)

-- | Merge API periodDays into streakEndRewardMetadata JSON (Nothing keeps existing periodDays).
injectPeriodDaysIntoStreakMeta :: Maybe Int -> Maybe Value -> Maybe Value
injectPeriodDaysIntoStreakMeta mbPeriodDays mbMeta =
  case mbPeriodDays of
    Nothing | isNothing mbMeta -> mbMeta
    _ ->
      let meta = parseStreakRewardMeta mbMeta
          meta' = meta {periodDays = mbPeriodDays <|> meta.periodDays}
       in Just (A.toJSON meta')

-- | Set periodDays exactly — Nothing clears it (dashboard clearPeriodDays).
replacePeriodDaysInStreakMeta :: Maybe Int -> Maybe Value -> Maybe Value
replacePeriodDaysInStreakMeta mbPeriodDays mbMeta =
  case (mbPeriodDays, mbMeta) of
    (Nothing, Nothing) -> Nothing
    _ ->
      let meta = parseStreakRewardMeta mbMeta
          meta' = meta {periodDays = mbPeriodDays}
       in Just (A.toJSON meta')

streakMetaPeriodDays :: Maybe Value -> Maybe Int
streakMetaPeriodDays = (.periodDays) . parseStreakRewardMeta

emptyStreakMeta :: StreakRewardMeta
emptyStreakMeta =
  StreakRewardMeta
    { includeEarningsAllDay = False,
      includeMetricsAllDay = True,
      mgAmountSlabs = [],
      mgAmountSlabsFromValueUnit = Minutes,
      percentSlabs = [],
      violationPercentSlabs = [],
      violationMetrics = [],
      periodDays = Nothing,
      considerExtraEarning = True,
      includeExtraCharges = False,
      serviceName = Nothing,
      waiveOffMode = Nothing,
      payoutAmountPerKm = Nothing,
      bufferDistanceKm = Nothing,
      maxDeadKm = Nothing
    }

-- | NetOff ride earnings for a CJM: toll always kept; parking only when includeExtraCharges.
netEarningsForCampaign :: Bool -> Int -> Int -> Int
netEarningsForCampaign includeExtraCharges fareWithTollKept parkingCharge =
  if includeExtraCharges
    then max 0 fareWithTollKept
    else max 0 (fareWithTollKept - parkingCharge)

-- | Highest fromValue <= metricValue wins; empty → 0.
-- Pick by threshold (not max amount/%) so decreasing violation/percent slabs work.
resolveAmountSlab :: [AmountSlab] -> Int -> Int
resolveAmountSlab slabs metricValue =
  let eligible = filter (\s -> s.fromValue <= metricValue) slabs
   in case eligible of
        [] -> 0
        xs -> (.amount) (maximumBy (comparing (.fromValue)) xs)

resolvePercentSlab :: [PercentSlab] -> Int -> Int
resolvePercentSlab slabs metricValue =
  let eligible = filter (\s -> s.fromValue <= metricValue) slabs
   in case eligible of
        [] -> 0
        xs -> (.percent) (maximumBy (comparing (.fromValue)) xs)

-- | Minimum % across metric percent rules + violation rule. Empty rules → Nothing.
resolveMinPercent ::
  Evaluation.MetricScope ->
  Maybe Value -> -- currentMetrics
  [MetricPercentRule] ->
  [PercentSlab] -> -- violation
  [Text] -> -- violation metric names
  Maybe Int
resolveMinPercent scope mbMetrics percentRules violationSlabs violationNames =
  let metricPercents =
        map
          ( \rule ->
              let val = Evaluation.lookupMetricIntIn scope mbMetrics mempty rule.metric
               in resolvePercentSlab rule.slabs val
          )
          percentRules
      violNames =
        if null violationNames
          then violationMetricNamesPlaceholder
          else violationNames
      violPct =
        if null violationSlabs
          then Nothing
          else
            let totalInt =
                  sum $
                    map
                      (Evaluation.lookupMetricInt mbMetrics mempty . Evaluation.metricInsideKey)
                      violNames
             in Just (resolvePercentSlab violationSlabs totalInt)
      allPcts = metricPercents <> maybeToList violPct
   in case allPcts of
        [] -> Nothing
        xs -> Just (minimum xs)

-- | TODOCAMPAIGN: product will supply real violation metric names later.
violationMetricNamesPlaceholder :: [Text]
violationMetricNamesPlaceholder =
  [ "dxCancel",
    "dafCancel",
    "nudgeCancel"
  ]
