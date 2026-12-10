{-# LANGUAGE ExistentialQuantification #-}

module Lib.ConfigPilot.Interface.Getter
  ( DimMatcher (..),
    resolveConfigList,
    resolveCityWideConfigList,
    PersonIdKey (..),
    invalidateConfigInMem,
  )
where

import Data.List (sort)
import Kernel.Beam.Functions (runInMasterDbAndRedis, runWithLenientDecode)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Logging (logDebug)
import Lib.ConfigPilot.Config.GetterInternal (PersonIdKey (..), configPilotInMemKey, configPilotRedisKey, getCodeVersion, getConfigImpl, invalidateConfigInMem, registerConfigPilotRelease, selectActiveElementVersions)
import Lib.ConfigPilot.Interface.Types (ConfigDimensions (..))
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Yudhishthira.Types as LYT

-- | Pairs a dims-side extractor with a cfg-side extractor and a custom equality
-- function for optional secondary-key filtering.
--
-- When the dims extractor returns 'Nothing' the filter is skipped (pass-all).
-- When it returns 'Just x', the cfg extractor must return 'Just y' where
-- @eqFn x y@ holds for the record to pass.
--
-- Examples:
--   Non-Maybe cfg field:  @DimMatcher (.callService)    (Just . (.callService)) (==)@
--   Maybe cfg field:      @DimMatcher (.vehicleCategory) (.vehicleCategory)     (==)@
--   Custom equality:      @DimMatcher (.domain) (Just . (.domain)) (\a b -> Text.toLower a == Text.toLower b)@
data DimMatcher dims cfg
  = forall a.
    DimMatcher
      (dims -> Maybe a)
      (cfg -> Maybe a)
      (a -> a -> Bool)

-- | One-stop resolver for list-valued configs keyed by 'MerchantOperatingCity'.
--
-- Handles fetch → filter → wrap → dynamic-logic in one call.
-- Pass @[]@ for @matchers@ when no secondary-key filtering is needed.
--
-- The caller applies the primary key to the fetch action directly
-- (avoids phantom-type mismatch between lib and app @Id@ types):
--
-- > getConfigList a =
-- >   resolveConfigList a (LYT.RIDER_CONFIG MyConfig) (Id a.merchantOperatingCityId)
-- >     (MyQuery.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId) (Just []))
-- >     []
resolveConfigList ::
  forall dims cfg m r.
  ( ConfigDimensions dims,
    FromJSON cfg,
    ToJSON cfg,
    Typeable cfg,
    Show cfg,
    BeamFlow.BeamFlow m r
  ) =>
  dims ->
  LYT.LogicDomain ->
  Id LYT.MerchantOperatingCity ->
  m [cfg] ->
  [DimMatcher dims cfg] ->
  -- | Optional fallback matchers: used when primary matchers yield no results.
  Maybe [DimMatcher dims cfg] ->
  m [cfg]
resolveConfigList dims logicDomain mocId fetch matchers fallback = do
  versions <- selectActiveElementVersions logicDomain mocId
  let versionKey = show (sort versions)
  deploymentVersion <- getCodeVersion
  let l1Key = configPilotInMemKey dims <> [versionKey]
  let l2Key = configPilotRedisKey (getConfigType dims) deploymentVersion
  let l2Field = dimensionsCacheKey dims <> ":v:" <> versionKey
  logDebug $ "CP Log: [READ] domain=" <> show logicDomain <> " dims=" <> dimensionsCacheKey dims <> " selectedVersions=" <> versionKey <> " codeVersion=" <> deploymentVersion <> " l1Key=" <> show l1Key <> " l2Key=" <> l2Key <> " l2Field=" <> l2Field

  IM.withInMemCache l1Key 7200 $
    Hedis.withRedisCache l2Key [l2Field] l2TtlSeconds $ do
      registerConfigPilotRelease (getConfigType dims) deploymentVersion l2TtlSeconds
      logDebug $ "CP Log: [FILL] domain=" <> show logicDomain <> " dims=" <> dimensionsCacheKey dims <> " versions=" <> versionKey <> " codeVersion=" <> deploymentVersion
      cfgs <- runInMasterDbAndRedis (runWithLenientDecode fetch)
      let applyMatchers ms = filter (\c -> all (matchesDim dims c) ms) cfgs
      let filtered = case (applyMatchers matchers, fallback) of
            ([], Just fb) -> applyMatchers fb
            (results, _) -> results
      let wrappers = map (\c -> LYT.Config {config = c, extraDimensions = Nothing, identifier = 0}) filtered
      mapM (\w -> getConfigImpl versions w logicDomain mocId) wrappers
  where
    l2TtlSeconds :: Hedis.ExpirationTime
    l2TtlSeconds = 14400
    matchesDim dims' c (DimMatcher getDimVal getCfgVal eqFn) =
      maybe True (\dv -> maybe False (eqFn dv) (getCfgVal c)) (getDimVal dims')

-- | 'resolveConfigList' for configs whose @fetch@ reads the whole city, whatever the
-- dimensions (e.g. DocumentVerificationConfig's @findAllByMerchantOpCityId@).
--
-- 'resolveConfigList' stores its filtered, patched result in Redis per dimension combination,
-- so every combination's field repeats the same rows. DocumentVerificationConfig rows embed the
-- full @supportedVehicleClasses@ list (~2.5k entries, ~94 KB), so its hash grew to ~300 MB
-- (1,594 fields of 0.7-1.6 MB) on one Valkey shard. Here Redis holds the city's raw rows once
-- per city and release; the dimension filter and the dynamic-logic patches run on the cached
-- rows, in the same order as 'resolveConfigList' (filter, then patch), and the result is kept
-- in memory per dimension combination as before.
--
-- Only use it when @fetch@ ignores the dimensions: the Redis field is the city alone.
resolveCityWideConfigList ::
  forall dims cfg m r.
  ( ConfigDimensions dims,
    FromJSON cfg,
    ToJSON cfg,
    Typeable cfg,
    Show cfg,
    BeamFlow.BeamFlow m r
  ) =>
  dims ->
  LYT.LogicDomain ->
  Id LYT.MerchantOperatingCity ->
  m [cfg] ->
  [DimMatcher dims cfg] ->
  -- | Optional fallback matchers: used when primary matchers yield no results.
  Maybe [DimMatcher dims cfg] ->
  m [cfg]
resolveCityWideConfigList dims logicDomain mocId fetch matchers fallback = do
  versions <- selectActiveElementVersions logicDomain mocId
  let versionKey = show (sort versions)
  deploymentVersion <- getCodeVersion
  let l1Key = configPilotInMemKey dims <> [versionKey]
  let l2Key = configPilotRedisKey (getConfigType dims) deploymentVersion
  let l2Field = "city:" <> getId mocId
  IM.withInMemCache l1Key 7200 $ do
    cfgs <-
      Hedis.withRedisCache l2Key [l2Field] l2TtlSeconds $ do
        registerConfigPilotRelease (getConfigType dims) deploymentVersion l2TtlSeconds
        logDebug $ "CP Log: [FILL city-wide] domain=" <> show logicDomain <> " city=" <> getId mocId <> " codeVersion=" <> deploymentVersion
        runInMasterDbAndRedis (runWithLenientDecode fetch)
    let applyMatchers ms = filter (\c -> all (matchesDim c) ms) cfgs
    let filtered = case (applyMatchers matchers, fallback) of
          ([], Just fb) -> applyMatchers fb
          (results, _) -> results
    let wrappers = map (\c -> LYT.Config {config = c, extraDimensions = Nothing, identifier = 0}) filtered
    mapM (\w -> getConfigImpl versions w logicDomain mocId) wrappers
  where
    l2TtlSeconds :: Hedis.ExpirationTime
    l2TtlSeconds = 14400
    matchesDim c (DimMatcher getDimVal getCfgVal eqFn) =
      maybe True (\dv -> maybe False (eqFn dv) (getCfgVal c)) (getDimVal dims)
