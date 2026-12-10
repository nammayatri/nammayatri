{-# LANGUAGE ExistentialQuantification #-}

module Lib.ConfigPilot.Interface.Getter
  ( DimMatcher (..),
    FetchScope (..),
    resolveConfigList,
    PersonIdKey (..),
    invalidateConfigInMem,
  )
where

import Data.List (sort)
import Kernel.Beam.Functions (runInMasterDbAndRedis, runWithLenientDecode)
import Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.CacheFlow (InMemEnv (..))
import Kernel.Types.Id
import Kernel.Utils.Logging (logDebug)
import Lib.ConfigPilot.Config.GetterInternal (PersonIdKey (..), applyActiveLogics, configPilotInMemKey, getCodeVersion, invalidateConfigInMem, resolveActiveLogics, selectActiveElementVersions, withRegisteredRedisCache)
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

-- | What a config's @fetch@ reads. Every caller of 'resolveConfigList' states it, because it
-- decides what the caches hold, and the wrong one serves wrong config.
data FetchScope
  = -- | @fetch@ reads exactly the rows of the city passed to 'resolveConfigList', whatever the
    -- other dimensions are (e.g. @findAllByMerchantOpCityId (Id a.merchantOperatingCityId)@).
    -- The city's raw rows are cached once per city (Redis, and in memory per pod), and each
    -- dimension combination is filtered and patched from them. One copy per city instead of
    -- one per combination: DocumentVerificationConfig's per-combination copies reached ~300 MB.
    -- Where the in-memory cache is off, it behaves like 'ByDimensions' (see 'resolveConfigList').
    WholeCity
  | -- | @fetch@ depends on the dimensions (a message key, a phone number, a config id), reads
    -- by merchant or another key, or the city passed is not the one it reads (e.g. @""@). Redis
    -- holds the filtered, patched result per dimension combination and selected versions.
    ByDimensions
  deriving (Eq, Show)

-- | One-stop resolver for list-valued configs keyed by 'MerchantOperatingCity'.
--
-- Handles fetch → filter → wrap → dynamic-logic in one call.
-- Pass @[]@ for @matchers@ when no secondary-key filtering is needed.
--
-- The caller applies the primary key to the fetch action directly
-- (avoids phantom-type mismatch between lib and app @Id@ types), and says what it reads
-- ('FetchScope'):
--
-- > getConfigList a =
-- >   resolveConfigList LCP.WholeCity a (LYT.RIDER_CONFIG MyConfig) (Id a.merchantOperatingCityId)
-- >     (MyQuery.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId) (Just []))
-- >     []
--
-- Every scope filters the fetched rows on their stored values, then applies the dynamic-logic
-- patches of the selected versions to the rows that match, so the result is the same; only what
-- is cached where differs:
--
-- * L1 (in memory, per pod, 2 h; cleared by 'invalidateConfigInMem'): the result per dimension
--   combination and selected versions. 'WholeCity' also keeps the city's raw rows and the
--   resolved patches per city and selected versions, so a combination's miss reads no Redis.
-- * L2 (Redis hash @ConfigPilot:<type>:c:<release>@, 4 h after its last write; deleted by
--   'invalidateConfigInMem'): 'WholeCity' stores the city's raw rows in field @city:<cityId>@;
--   'ByDimensions' stores the result in field @<dims>:v:<versions>@.
--
-- With the in-memory cache off (@enableInMem = False@) 'WholeCity' runs as 'ByDimensions':
-- without L1 every call would read the whole city's rows and resolve the patches.
resolveConfigList ::
  forall dims cfg m r.
  ( ConfigDimensions dims,
    FromJSON cfg,
    ToJSON cfg,
    Typeable cfg,
    Show cfg,
    BeamFlow.BeamFlow m r
  ) =>
  FetchScope ->
  dims ->
  LYT.LogicDomain ->
  Id LYT.MerchantOperatingCity ->
  m [cfg] ->
  [DimMatcher dims cfg] ->
  -- | Optional fallback matchers: used when primary matchers yield no results.
  Maybe [DimMatcher dims cfg] ->
  m [cfg]
resolveConfigList declaredScope dims logicDomain mocId fetch matchers fallback = do
  inMemEnabled <- asks (.inMemEnv.enableInMem)
  let scope = if inMemEnabled then declaredScope else ByDimensions
  versions <- selectActiveElementVersions logicDomain mocId
  let versionKey = show (sort versions)
  deploymentVersion <- getCodeVersion
  let cfgType = getConfigType dims
  let l1Key = configPilotInMemKey dims <> [versionKey]
  let l2Field = case scope of
        WholeCity -> "city:" <> getId mocId
        ByDimensions -> dimensionsCacheKey dims <> ":v:" <> versionKey
  logDebug $ "CP Log: [READ] domain=" <> show logicDomain <> " scope=" <> show scope <> " dims=" <> dimensionsCacheKey dims <> " selectedVersions=" <> versionKey <> " codeVersion=" <> deploymentVersion <> " l1Key=" <> show l1Key <> " l2Field=" <> l2Field
  let fetchRows = do
        logDebug $ "CP Log: [FILL] domain=" <> show logicDomain <> " scope=" <> show scope <> " dims=" <> dimensionsCacheKey dims <> " versions=" <> versionKey <> " codeVersion=" <> deploymentVersion
        runInMasterDbAndRedis (runWithLenientDecode fetch)
  let filterRows cfgs =
        let applyMatchers ms = filter (\c -> all (matchesDim c) ms) cfgs
         in case (applyMatchers matchers, fallback) of
              ([], Just fb) -> applyMatchers fb
              (results, _) -> results
  let patchRows getLogics rows =
        if null rows
          then pure []
          else do
            logics <- getLogics
            mapM (\c -> applyActiveLogics logics (LYT.Config {config = c, extraDimensions = Nothing, identifier = 0}) logicDomain mocId) rows
  let resolveLogics = resolveActiveLogics versions logicDomain mocId
  IM.withInMemCache l1Key 7200 $ case scope of
    ByDimensions ->
      withRegisteredRedisCache cfgType deploymentVersion l2Field $ do
        cfgs <- fetchRows
        patchRows resolveLogics (filterRows cfgs)
    WholeCity -> do
      -- In memory too, so each combination's L1 miss doesn't re-read the whole city from Redis.
      cityRows <-
        IM.withInMemCache ["ConfigPilot", show cfgType, "_cityRows", getId mocId] 7200 $
          withRegisteredRedisCache cfgType deploymentVersion l2Field fetchRows
      patchRows
        (IM.withInMemCache ["ConfigPilot", show cfgType, "_logics", show logicDomain, getId mocId, versionKey] 7200 resolveLogics)
        (filterRows cityRows)
  where
    matchesDim c (DimMatcher getDimVal getCfgVal eqFn) =
      maybe True (\dv -> maybe False (eqFn dv) (getCfgVal c)) (getDimVal dims)
