-- | Config getter: re-exports getConfig for external use.
module Lib.ConfigPilot.Config.GetterInternal
  ( getConfigImpl,
    resolveActiveLogics,
    applyActiveLogics,
    selectActiveElementVersions,
    invalidateConfigInMem,
    configPilotInMemKey,
    configPilotRedisKey,
    configPilotL2TtlSeconds,
    withRegisteredRedisCache,
    getCodeVersion,
    PersonIdKey (..),
  )
where

import Data.Aeson ((.=))
import qualified Data.Aeson as A
import qualified Data.Text as T
import Data.Time (timeToTimeOfDay, utctDayTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified EulerHS.Language as L
import EulerHS.Types (OptionEntity)
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.Prelude
import Kernel.Randomizer
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.InMem as IM
import Kernel.Tools.Metrics.CoreMetrics.Types (CoreMetrics)
import Kernel.Types.CacheFlow (HasInMemEnv)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, MonadFlow, getCurrentTime, logDebug, throwError, withTryCatch)
import Lib.ConfigPilot.Interface.Types (ConfigDimensions (..))
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Yudhishthira.Storage.CachedQueries.AppDynamicLogicRollout as CADLR
import qualified Lib.Yudhishthira.Storage.Queries.AppDynamicLogicElementExtra as CADLE
import Lib.Yudhishthira.Tools.DynamicLogicGroup (chooseWithGroups)
import qualified Lib.Yudhishthira.Tools.TimeBoundRollout as LYTB
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types.AppDynamicLogicElement as Fields
import qualified Lib.Yudhishthira.Types.AppDynamicLogicRollout as Fields
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType)
import System.Environment (lookupEnv)

-- | Key for storing personId in EulerHS option local context.
data PersonIdKey = PersonIdKey
  deriving stock (Generic, Typeable, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

instance OptionEntity PersonIdKey Text

-- | Per-request selection of the active dynamic-logic element versions for a
-- config domain.
selectActiveElementVersions ::
  forall m r.
  BeamFlow.BeamFlow m r =>
  LYT.LogicDomain ->
  Id LYT.MerchantOperatingCity ->
  m [Int]
selectActiveElementVersions logicDomain merchantOpCityId = do
  experimentRunning <- CADLR.isExperimentRunningCached merchantOpCityId logicDomain
  if not experimentRunning
    then do
      logDebug $ "CP Log: [SELECT_NO_EXPERIMENT] domain=" <> show logicDomain <> " mocId=" <> merchantOpCityId.getId <> " -> [] (base resolved in fill)"
      pure []
    else do
      mTxnId <- L.getOptionLocal TxnIdKey
      logDebug $ "CP Log: [SELECT_START] domain=" <> show logicDomain <> " mocId=" <> merchantOpCityId.getId <> " path=" <> maybe "fresh-toss" (const "txn-sticky") mTxnId <> " txnId=" <> show mTxnId
      case mTxnId of
        Just txnId -> getTxnIdStickyVersions txnId
        Nothing -> getActiveRolloutVersionsWithToss
  where
    mkTxnIdConfigStickyKey txnId = "sticky_config_versions:" <> txnId <> ":" <> show logicDomain <> ":" <> merchantOpCityId.getId

    getTxnIdStickyVersions txnId = do
      let stickyKey = mkTxnIdConfigStickyKey txnId
      mVersions <- Hedis.get stickyKey
      case mVersions of
        Just versions -> do
          logDebug $ "CP Log: [SELECT_TXN_HIT] domain=" <> show logicDomain <> " stickyKey=" <> stickyKey <> " versions=" <> show versions
          pure versions
        Nothing -> do
          versions <- getActiveRolloutVersionsWithToss
          Hedis.setExp stickyKey versions 7200
          logDebug $ "CP Log: [SELECT_TXN_NEW] domain=" <> show logicDomain <> " stickyKey=" <> stickyKey <> " frozeVersions=" <> show versions <> " ttlSec=7200"
          pure versions

    getActiveRolloutVersionsWithToss = do
      allActiveRollouts <- CADLR.findActiveByMerchantOpCityAndDomain merchantOpCityId logicDomain
      -- Narrow the experiment rollouts to the current time window.
      nonBaseRollouts <-
        LYTB.filterByActiveTimeBound merchantOpCityId logicDomain $
          filter (\r -> r.isBaseVersion /= Just True) allActiveRollouts
      -- Group-aware selection of the experiment (non-base) rollout: honors a
      -- per-transaction experiment-group decision (TxnIdKey) shared with the
      -- legacy Tools.DynamicLogic path. Falls back to a plain toss when no txn/group.
      mbSelectedRollout <- chooseWithGroups nonBaseRollouts tossOverCumulative
      let baseRollout = find (\rollout -> rollout.isBaseVersion == Just True) allActiveRollouts
      let selectedRollouts = maybeToList mbSelectedRollout <> maybeToList baseRollout
      when (null allActiveRollouts) $ logDebug $ "CP Log: [SELECT_NO_ROLLOUTS] domain=" <> show logicDomain <> " mocId=" <> merchantOpCityId.getId <> " -> serving raw default (no logic applied)"
      when (isNothing baseRollout) $ logDebug $ "CP Log: [SELECT_NO_BASE] domain=" <> show logicDomain <> " mocId=" <> merchantOpCityId.getId <> " -> no base version; only experiment (if any) applied"
      logDebug $ "[GETCONFIG_SELECT] domain=" <> show logicDomain <> " active=" <> show (map (\r -> (r.version, r.isBaseVersion)) allActiveRollouts) <> " base=" <> show ((.version) <$> baseRollout) <> " selected=" <> show ((.version) <$> selectedRollouts)
      pure $ (.version) <$> selectedRollouts
    tossOverCumulative cands = do
      let cumulativeRollouts = buildCumulativeRollouts cands
      toss <- getRandomInRange (1, 100 :: Int)
      pure $ fst <$> find (\(_, cumulativePerc) -> toss <= cumulativePerc) cumulativeRollouts
    buildCumulativeRollouts rollouts =
      snd $
        foldl'
          ( \(prevPerc, acc) rollout ->
              let newPerc = prevPerc + rollout.percentageRollout
               in (newPerc, acc <> [(rollout, newPerc)])
          )
          (0, [])
          rollouts

-- | Core config-fetching logic: given the already-selected element versions,
-- fetch those elements and apply their JSON-patch logics to the wrapped config.
getConfigImpl ::
  forall b m r.
  (FromJSON b, ToJSON b, BeamFlow.BeamFlow m r) =>
  [Int] ->
  LYT.Config b ->
  LYT.LogicDomain ->
  Id LYT.MerchantOperatingCity ->
  m b
getConfigImpl activeElementVersions wrappedConfig logicDomain merchantOpCityId = do
  logics <- resolveActiveLogics activeElementVersions logicDomain merchantOpCityId
  applyActiveLogics logics wrappedConfig logicDomain merchantOpCityId

-- | The dynamic-logic patches to apply for these selected versions (the base rollout when none
-- is selected). They depend only on the versions, domain and city, not on the row, so resolve
-- them once and apply them to every row with 'applyActiveLogics': each call reads the base
-- rollout and the logic elements from Redis/KV.
resolveActiveLogics ::
  forall m r.
  BeamFlow.BeamFlow m r =>
  [Int] ->
  LYT.LogicDomain ->
  Id LYT.MerchantOperatingCity ->
  m [A.Value]
resolveActiveLogics activeElementVersions logicDomain merchantOpCityId = do
  effectiveVersions <- case activeElementVersions of
    [] -> do
      mbBase <- CADLR.findBaseRolloutByMerchantOpCityAndDomain merchantOpCityId logicDomain
      case mbBase of
        Just base -> do
          logDebug $ "CP Log: [APPLY_BASE] domain=" <> show logicDomain <> " baseVersion=" <> show base.version
          pure [base.version]
        Nothing -> do
          logDebug $ "CP Log: [APPLY_NO_BASE] domain=" <> show logicDomain <> " -> no base rollout; config returned unchanged"
          pure []
    versions -> pure versions
  allActiveElements <- CADLE.findByDomainAndVersions Nothing Nothing logicDomain effectiveVersions
  logDebug $ "CP Log: [APPLY] domain=" <> show logicDomain <> " mocId=" <> merchantOpCityId.getId <> " versions=" <> show effectiveVersions <> " elementsFound=" <> show (length allActiveElements)
  pure $ map (.logic) allActiveElements

-- | Apply patches from 'resolveActiveLogics' to one row.
applyActiveLogics ::
  forall b m r.
  (FromJSON b, ToJSON b, BeamFlow.BeamFlow m r) =>
  [A.Value] ->
  LYT.Config b ->
  LYT.LogicDomain ->
  Id LYT.MerchantOperatingCity ->
  m b
applyActiveLogics baseLogics wrappedConfig logicDomain merchantOpCityId = do
  resp <- LYTU.runLogics baseLogics wrappedConfig
  case A.fromJSON resp.result of
    A.Success (cfg :: LYT.Config b) -> do
      logDebug $ "ConfigPilot read path: successfully applied JSON patch to config for logicDomain: " <> show logicDomain <> ", merchantOpCityId: " <> merchantOpCityId.getId <> ". Output: " <> decodeUtf8 (A.encode cfg.config)
      pure cfg.config
    A.Error e -> do
      logDebug $ "ConfigPilot read path: error applying JSON patch to config for logicDomain: " <> show logicDomain <> ", merchantOpCityId: " <> merchantOpCityId.getId <> ". Error: " <> show e
      throwError $ InvalidRequest $ "Error occurred while applying JSON patch to the config. " <> show e

-- | Build the in-mem cache key from dimensions. Uses 'dimensionsCacheKey' so
-- that every field in the dimensions record automatically included.
configPilotInMemKey :: ConfigDimensions a => a -> [Text]
configPilotInMemKey dims = ["ConfigPilot", show (getConfigType dims), dimensionsCacheKey dims]

-- | The Redis (L2) hash for one config type and one release: @ConfigPilot:<type>:c:<release>@.
--
-- The release is part of the key, not of each field, because Redis TTLs are per key: every
-- 'Hedis.withRedisCache' fill sets the hash's TTL, so with every release's fields in one hash
-- the hash never expired while any pod kept filling it, and each release's copy stayed
-- forever (TranslationRider reached 273 MB, mostly field names of past releases). Now a
-- release's hash expires on its own once no pod of that release fills it.
configPilotRedisKey :: ConfigType -> Text -> Text
configPilotRedisKey cfgType release = "ConfigPilot:" <> show cfgType <> ":c:" <> release

-- | The releases that have written a 'configPilotRedisKey' hash for a config type, so
-- 'invalidateConfigInMem' can delete them all: a sorted set, member = release, score = unix time
-- of its latest registration.
configPilotReleasesKey :: ConfigType -> Text
configPilotReleasesKey cfgType = "ConfigPilot:" <> show cfgType <> ":release_index"

-- | How long past a release's latest registration its hash can still exist: the hash TTL, plus
-- a margin for the time between registering and writing (one fill: a DB read).
releaseRetentionSeconds :: Hedis.ExpirationTime -> Integer
releaseRetentionSeconds ttl = toInteger ttl + 3600

-- | Record that this release is about to write its hash for @cfgType@, and say whether the
-- record is confirmed (read back from the master). Call it before every write and write only if
-- it returns 'True' (see 'withRegisteredRedisCache'): a hash that exists then always has its
-- release in the set with a score no older than its last write, so an invalidation at any
-- moment finds it. Redis errors are logged and give 'False', so a config read never fails on it.
registerConfigPilotRelease :: (MonadFlow m, CacheFlow m r) => ConfigType -> Text -> Hedis.ExpirationTime -> m Bool
registerConfigPilotRelease cfgType release ttl = do
  let releasesKey = configPilotReleasesKey cfgType
  now <- floor . utcTimeToPOSIXSeconds <$> getCurrentTime
  Hedis.zAddExp releasesKey release now (fromInteger (releaseRetentionSeconds ttl))
  confirmed <- withTryCatch "registerConfigPilotRelease:zScore" (Hedis.withMasterRedis $ Hedis.zScore releasesKey release)
  pure $ case confirmed of
    -- Another pod may have overwritten the score with its own, a second or so older: still far
    -- inside 'releaseRetentionSeconds'' margin, so it counts.
    Right (Just score) -> score >= fromInteger (now - 60)
    _ -> False

-- | 'Hedis.withRedisCache' for 'configPilotRedisKey' hashes: on a miss, register the release
-- first ('registerConfigPilotRelease') and write the hash only if that is confirmed; otherwise
-- return the fetched value uncached. A hash is therefore never written without its release being
-- findable by 'invalidateConfigInMem' (e.g. when the registry's shard is failing).
withRegisteredRedisCache ::
  (ToJSON b, FromJSON b, MonadFlow m, CacheFlow m r) =>
  ConfigType ->
  Text ->
  Text ->
  m b ->
  m b
withRegisteredRedisCache cfgType release field fill =
  case Hedis.buildRedisCacheField [field] of
    Nothing -> fill
    Just cacheField -> do
      let hashKey = configPilotRedisKey cfgType release
      Hedis.safeHGet hashKey cacheField >>= \case
        Just res -> pure res
        Nothing -> do
          registered <- registerConfigPilotRelease cfgType release configPilotL2TtlSeconds
          res <- fill
          when registered $ Hedis.hSetExp hashKey cacheField res configPilotL2TtlSeconds
          pure res

-- | Delete every registered release's L2 hash for @cfgType@, plus the single pre-release-key hash
-- that pods of older releases fill. Members are never removed while their hash can still exist
-- (only those registered longer ago than 'releaseRetentionSeconds'), so a fill that registers
-- during an invalidation is never dropped from the set; the set holds the releases of the last
-- few hours.
delConfigPilotRedis :: (MonadFlow m, CacheFlow m r) => ConfigType -> m ()
delConfigPilotRedis cfgType = do
  let releasesKey = configPilotReleasesKey cfgType
  releases <- map decodeUtf8 <$> Hedis.withMasterRedis (Hedis.zRange releasesKey 0 (-1))
  forM_ releases $ Hedis.del . configPilotRedisKey cfgType
  now <- floor . utcTimeToPOSIXSeconds <$> getCurrentTime
  void $ Hedis.zRemRangeByScore releasesKey 0 (fromInteger (now - releaseRetentionSeconds configPilotL2TtlSeconds))
  Hedis.delRedisCacheBucket ("ConfigPilot:" <> show cfgType)

-- | TTL of a 'configPilotRedisKey' hash, refreshed on each write.
configPilotL2TtlSeconds :: Hedis.ExpirationTime
configPilotL2TtlSeconds = 14400

getCodeVersion :: MonadIO m => m Text
getCodeVersion = do
  mbVersion <- liftIO $ lookupEnv "DEPLOYMENT_VERSION"
  pure $ case mbVersion of
    Just v | not (null v) -> T.pack v
    _ -> "DEV"

-- | Invalidate both cache layers for a config type across all pods: the in-mem
-- L1 (shudhi sidecar + Redis cleanup flag) and the Redis L2 hash bucket.
invalidateConfigInMem :: (MonadFlow m, CacheFlow m r, CoreMetrics m, HasInMemEnv r) => ConfigType -> m ()
invalidateConfigInMem cfgType = do
  let keyPrefix :: Text = "ConfigPilot:" <> show cfgType
  now <- getCurrentTime
  let val = A.object ["forceCleanupTimestamp" .= timeOfDayFromUTCTime now, "forceCleanupKeyPrefix" .= keyPrefix]
  Hedis.setExp "inmem:force:cleanup:timeofday" val 600
  delConfigPilotRedis cfgType -- L2 under caller's keyModifier
  Hedis.withCrossAppRedis $ do
    Hedis.setExp "inmem:force:cleanup:timeofday" val 600
    delConfigPilotRedis cfgType -- L2 unprefixed (kafka-consumers / cross-app readers)
  logDebug $ "Redis Key Deleted (prefixed + unprefixed): " <> keyPrefix
  IM.refreshInMem keyPrefix -- L1: clear in-mem across pods via the shudhi sidecar (the Redis flag above is the TTL-based fallback)
  logDebug $ "InMemKey Key Deleted : " <> keyPrefix
  where
    timeOfDayFromUTCTime t =
      let dayTime = utctDayTime t
       in timeToTimeOfDay dayTime
