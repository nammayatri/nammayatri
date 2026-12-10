{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Environment
  ( Env,
    FlowHandler,
    FlowServer,
    Flow,
    AppCfg (..),
    AppEnv (..),
    BAPs (..),
    SFTPConfig (..),
    ParkingVendorCfg (..),
    buildAppEnv,
    releaseAppEnv,
    cacheRegistryKey,
  )
where

import AWS.S3
import qualified BecknV2.FRFS.Enums as Spec
import qualified BecknV2.OnDemand.Enums as BecknSpec
import qualified ConfigPilotFrontend.Types as CPT
import qualified Data.HashMap.Strict as HM
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Database.PostgreSQL.Simple as PG
import Domain.Types (GatewayAndRegistryService (..))
import qualified Domain.Types.BecknConfig as Fields
import Domain.Types.FeedbackForm
import qualified Domain.Types.Merchant as DM
import "lib-dashboard" Domain.Types.ServerName (DataServer)
import Email.Types (EmailServiceConfig)
import EulerHS.Prelude (newEmptyTMVarIO, (+||), (||+))
import Kernel.External.BapHostRedirect (BapHostRedirectMap)
import Kernel.External.Encryption (EncTools (..))
import Kernel.External.Infobip.Types (InfoBIPConfig)
import qualified Kernel.External.MasterCloudForward as MCF
import Kernel.External.Slack.Types (SlackConfig)
import Kernel.External.SocialLogin.Types (SocialLoginConfig)
import Kernel.Prelude
import Kernel.Sms.Config
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis as Redis hiding (ttl)
import Kernel.Storage.Hedis.AppPrefixes (riderAppPrefix)
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.App
import qualified Kernel.Types.Beckn.Domain as Domain
import Kernel.Types.Cache
import qualified Kernel.Types.CacheFlow as CF
import Kernel.Types.Common (Days, Distance, DistanceUnit (Meter), HighPrecMeters, Seconds (..), convertHighPrecMetersToDistance)
import Kernel.Types.Credentials (PrivateKey)
import Kernel.Types.Error
import Kernel.Types.Flow
import Kernel.Types.Id
import Kernel.Types.Registry
import Kernel.Types.SlidingWindowLimiter
import Kernel.Types.Version (CloudType)
import Kernel.Utils.App (getPodName, lookupCloudType, lookupDeploymentVersion)
import Kernel.Utils.Common (CacheConfig, fromMaybeM, logError, throwError)
import Kernel.Utils.Dhall (FromDhall)
import Kernel.Utils.IOLogging
import qualified Kernel.Utils.Registry as Registry
import Kernel.Utils.Servant.Client (HttpClientOptions, RetryCfg)
import Kernel.Utils.Servant.SignatureAuth
import qualified Lib.Finance.Core.Types as Finance
import Lib.Scheduler.Types
import Lib.SessionizerMetrics.Prometheus.Internal
import Lib.SessionizerMetrics.Types.Event
import Passetto.Client
import Passetto.Lib (mkPassettoContextAuto)
import qualified Registry.Beckn.Nammayatri.Types as NyRegistry
import SharedLogic.External.LocationTrackingService.Types
import SharedLogic.GoogleTranslate
import SharedLogic.JobScheduler
import Slack.Types (SlackNotificationConfig)
import Storage
import Storage.CachedQueries.Merchant as CM
import qualified Storage.Queries.BecknConfig as QBC
import System.Environment as SE
import "lib-dashboard" Tools.Auth.SessionPolicy (SessionRotationConfig, assertSessionRotationConfig)
import Tools.Error
import Tools.Metrics
import Tools.Streaming.Kafka
import TransactionLogs.Types hiding (ONDC)
import qualified UrlShortner.Common as UrlShortner

-- | SFTP configuration for partner invoice data export
data SFTPConfig = SFTPConfig
  { host :: Text,
    port :: Int,
    username :: Text,
    privateKeyPath :: Maybe Text,
    password :: Maybe Text,
    remotePath :: Text
  }
  deriving (Generic, FromDhall, Show)

data AppCfg = AppCfg
  { esqDBCfg :: EsqDBConfig,
    esqDBReplicaCfg :: EsqDBConfig,
    hedisCfg :: HedisCfg,
    hedisClusterCfgs :: [HedisCloudCfg],
    ltsRedisCfgs :: [HedisCloudCfg],
    ltsReplicaRedis :: Maybe HedisCfg,
    hedisNonCriticalCfg :: HedisCfg,
    hedisNonCriticalClusterCfg :: HedisCfg,
    cutOffHedisCluster :: Bool,
    cutOffNonCriticalHedisCluster :: Bool,
    riderClickhouseCfg :: ClickhouseCfg,
    kafkaClickhouseCfg :: ClickhouseCfg,
    dashboardClickhouseCfg :: ClickhouseCfg,
    hedisMigrationStage :: Bool,
    smsCfg :: SmsConfig,
    infoBIPCfg :: InfoBIPConfig,
    port :: Int,
    metricsPort :: Int,
    hostName :: Text,
    searchRequestExpiry :: Maybe Seconds,
    migrationPath :: [FilePath],
    autoMigrate :: Bool,
    coreVersion :: Text,
    loggerConfig :: LoggerConfig,
    internalAPIKey :: Text,
    internalClickhouseAPIKey :: Text,
    assetPublisherApiKey :: Text,
    cloudSwitchPassword :: Maybe Text,
    frfsMetricsRateLimitHits :: Int,
    frfsMetricsRateLimitWindowSec :: Int,
    googleTranslateUrl :: BaseUrl,
    googleTranslateKey :: Text,
    metricsSearchDurationTimeout :: Seconds,
    graceTerminationPeriod :: Seconds,
    apiRateLimitOptions :: APIRateLimitOptions,
    searchRateLimitOptions :: APIRateLimitOptions,
    slackCfg :: SlackConfig,
    searchLimitExceedNotificationTemplate :: Text,
    s3Config :: S3Config,
    s3PublicConfig :: S3Config,
    s3RewardsConfig :: S3Config,
    storageServiceConfig :: StorageServiceConfig,
    storagePublicServiceConfig :: StorageServiceConfig,
    httpClientOptions :: HttpClientOptions,
    shortDurationRetryCfg :: RetryCfg,
    longDurationRetryCfg :: RetryCfg,
    authTokenCacheExpiry :: Seconds,
    -- Dashboard operator sessions, verified by this server instead of the proxy.
    -- Names are fixed by the HasFlowEnv constraints in lib-dashboard's Tools.Auth.Common.
    registrationTokenExpiry :: Days,
    registrationTokenInactivityTimeout :: Maybe Seconds,
    -- | Sliding replacement of dashboard session tokens; None keeps a token for registrationTokenExpiry days.
    dashboardSessionRotation :: Maybe SessionRotationConfig,
    authTokenCacheKeyPrefix :: Text,
    passwordExpiryDays :: Maybe Int,
    -- Per-operator limit on the dashboard routes this server serves directly.
    dashboardApiRateLimitOptions :: APIRateLimitOptions,
    -- Dashboard operator login / 2FA / user administration, served here as well as
    -- by provider-dashboard. Field names are fixed by the HasFlowEnv constraints in
    -- lib-dashboard's Domain.Action.Dashboard.* handlers.
    dataServers :: [DataServer],
    updateRestrictedBppRoles :: [Text],
    loginRateLimitOptions :: APIRateLimitOptions,
    merchantUserAccountNumber :: Int,
    enforceStrongPasswordPolicy :: Bool,
    twoFaOtpTTLInSecs :: Maybe Int,
    twoFaMaxOtpVerifyAttempts :: Maybe Int,
    totpStepSize :: Maybe Int,
    totpClockSkew :: Maybe Int,
    twoFaIssuerName :: Text,
    twoFaFixedCode :: Maybe Text,
    -- Control Centre web address, used for links in dashboard emails (forgot password). Unset = no link emails.
    controlCentreUrl :: Maybe Text,
    -- Opt-in second connection to atlas_dashboard. Absent = this server never
    -- enters runInDashboardDb and behaves exactly as before.
    esqDashboardDBCfg :: Maybe EsqDBConfig,
    esqDashboardDBReplicaCfg :: Maybe EsqDBConfig,
    signingKey :: PrivateKey,
    storeRidesTimeLimit :: Int,
    signatureExpiry :: Seconds,
    disableSignatureAuth :: Bool,
    encTools :: EncTools,
    kafkaProducerCfg :: KafkaProducerCfg,
    secondaryKafkaProducerCfg :: Maybe KafkaProducerCfg,
    nwAddress :: BaseUrl,
    selfUIUrl :: BaseUrl,
    dashboardToken :: Text,
    driverDashboardToken :: Maybe Text,
    issueLookupToken :: Maybe Text,
    -- One shared key for control-center's /internal endpoints (routePolylines, tripActuals).
    -- The name is historical: renaming it breaks every deployed config, so it stays.
    routePolylinesAPIKey :: Maybe Text,
    cacheConfig :: CacheConfig,
    cacheTranslationConfig :: CacheTranslationConfig,
    cacheFeedbackFormConfig :: CacheFeedbackFormConfig,
    maxEmergencyNumberCount :: Int,
    minTripDistanceForReferralCfg :: Maybe HighPrecMeters,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    enableAPILatencyLogging :: Bool,
    enableAPIPrometheusMetricLogging :: Bool,
    eventStreamMap :: [EventStreamMap],
    kvConfigUpdateFrequency :: Int,
    incomingAPIResponseTimeout :: Int,
    maxShards :: Int,
    jobInfoMapx :: M.Map RiderJobType Bool,
    jobRetryOnExceptionMapx :: M.Map RiderJobType Bool,
    schedulerSetName :: Text,
    schedulerType :: SchedulerType,
    internalEndPointMap :: M.Map BaseUrl BaseUrl,
    _version :: Text,
    hotSpotExpiry :: Seconds,
    ondcTokenMap :: M.Map KeyConfig TokenConfig,
    iosValidateEnpoint :: Text,
    socialLoginConfig :: SocialLoginConfig,
    isMetroTestTransaction :: Bool,
    urlShortnerConfig :: UrlShortner.UrlShortnerConfig,
    maxNotificationShards :: Int,
    sosAlertsTopicARN :: Text,
    slackNotificationConfig :: SlackNotificationConfig,
    emailServiceConfig :: EmailServiceConfig,
    ondcRegistryUrl :: BaseUrl,
    ondcGatewayUrl :: BaseUrl,
    nyRegistryUrl :: BaseUrl,
    nyGatewayUrl :: BaseUrl,
    fabricGatewayBaseUrl :: BaseUrl,
    googleSAPrivateKey :: String,
    ltsCfg :: LocationTrackingeServiceConfig,
    locationTrackingServiceKey :: Text,
    locationTrackingServiceOldKeys :: [Text],
    enforcingInternalAuth :: Bool,
    exotelCallbackKeys :: [Text],
    enforceSecurityChecks :: Bool,
    zendeskWebhookToken :: Text,
    xyneWebhookSigningSecret :: Text,
    xyneWebhookBearerToken :: Text,
    -- Relay for the Xyne desk's Facebook Page and Instagram webhooks
    -- (Domain.Action.UI.MetaXyneDeskWebhook). Deployment-wide, like the
    -- xyneWebhook* values above: one Meta App per platform, one Xyne.
    xyneDeskIngestUrl :: BaseUrl,
    xyneDeskMetaVerifyToken :: Text,
    xyneDeskFacebookAppSecret :: Text,
    xyneDeskInstagramAppSecret :: Text,
    -- No meta-prefixed config left here at all: metaBotEnabled was
    -- redundant with meta_config.enabled (per-row), and metaTrackerEnabled
    -- was redundant with the tracker loop's own per-tick check of that same
    -- column (WhatsappBot.Adapter.Tracker just finds nothing to do when no
    -- row is enabled, so it never needed a separate "should I start"
    -- switch). Poll/session/tracker timing values moved into MetaBotCfg
    -- (Domain.Types.Extra.MetaWebhookConfig) earlier for the same reason —
    -- meta_config is now the single source of truth for all of this,
    -- nothing WhatsApp-bot-related is hardcoded in dhall anymore.
    nammayatriRegistryConfig :: NyRegistry.RegistryConfig,
    nearByDriverAPIRateLimitOptions :: APIRateLimitOptions,
    seatBookingConfirmAPIRateLimitOptions :: APIRateLimitOptions,
    passSelectAPIRateLimitOptions :: APIRateLimitOptions,
    sosTrackingRateLimitOptions :: APIRateLimitOptions,
    erssStatusUpdateRateLimitOptions :: APIRateLimitOptions,
    selfBaseUrl :: BaseUrl,
    tsServiceConfig :: CPT.TSServiceConfig,
    inMemConfig :: CF.InMemConfig,
    disableViaPointTimetableCheck :: Bool,
    parkingApiKey :: Text,
    corporatePartnerApiToken :: Text,
    noSignatureSubscribers :: [Text],
    blackListedJobs :: [Text],
    sftpConfig :: SFTPConfig,
    masterCloudProxyConfig :: MCF.MasterCloudProxyConfig,
    bapHostRedirectMap :: BapHostRedirectMap,
    useCachedActiveRidesList :: Bool,
    parkingVendors :: [ParkingVendorCfg]
  }
  deriving (Generic, FromDhall)

-- | An external parking vendor allowed to call @/parking/vendor/{vendorId}/webhook@, and the IPs or CIDR ranges its calls come from.
data ParkingVendorCfg = ParkingVendorCfg
  { vendorId :: Text,
    allowedIps :: [Text]
  }
  deriving (Generic, FromDhall)

-- TODO coreVersion should be hardcoded in spec, because we can't change coreVersion without changing code
data AppEnv = AppEnv
  { smsCfg :: SmsConfig,
    infoBIPCfg :: InfoBIPConfig,
    jobInfoMap :: M.Map Text Bool,
    schedulerSetName :: Text,
    schedulerType :: SchedulerType,
    hostName :: Text,
    searchRequestExpiry :: Maybe Seconds,
    coreVersion :: Text,
    serviceClickhouseEnv :: ClickhouseEnv,
    kafkaClickhouseEnv :: ClickhouseEnv,
    dashboardClickhouseEnv :: ClickhouseEnv,
    serviceClickhouseCfg :: ClickhouseCfg,
    kafkaClickhouseCfg :: ClickhouseCfg,
    dashboardClickhouseCfg :: ClickhouseCfg,
    loggerConfig :: LoggerConfig,
    internalAPIKey :: Text,
    internalClickhouseAPIKey :: Text,
    assetPublisherApiKey :: Text,
    cloudSwitchPassword :: Maybe Text,
    frfsMetricsRateLimitHits :: Int,
    frfsMetricsRateLimitWindowSec :: Int,
    googleTranslateUrl :: BaseUrl,
    googleTranslateKey :: Text,
    graceTerminationPeriod :: Seconds,
    apiRateLimitOptions :: APIRateLimitOptions,
    searchRateLimitOptions :: APIRateLimitOptions,
    slackCfg :: SlackConfig,
    searchLimitExceedNotificationTemplate :: Text,
    httpClientOptions :: HttpClientOptions,
    shortDurationRetryCfg :: RetryCfg,
    longDurationRetryCfg :: RetryCfg,
    authTokenCacheExpiry :: Seconds,
    registrationTokenExpiry :: Days,
    registrationTokenInactivityTimeout :: Maybe Seconds,
    -- | Sliding replacement of dashboard session tokens; None keeps a token for registrationTokenExpiry days.
    dashboardSessionRotation :: Maybe SessionRotationConfig,
    authTokenCacheKeyPrefix :: Text,
    passwordExpiryDays :: Maybe Int,
    -- Per-operator limit on the dashboard routes this server serves directly.
    dashboardApiRateLimitOptions :: APIRateLimitOptions,
    -- Dashboard operator login / 2FA / user administration, served here as well as
    -- by provider-dashboard. Field names are fixed by the HasFlowEnv constraints in
    -- lib-dashboard's Domain.Action.Dashboard.* handlers.
    dataServers :: [DataServer],
    updateRestrictedBppRoles :: [Text],
    loginRateLimitOptions :: APIRateLimitOptions,
    merchantUserAccountNumber :: Int,
    enforceStrongPasswordPolicy :: Bool,
    twoFaOtpTTLInSecs :: Maybe Int,
    twoFaMaxOtpVerifyAttempts :: Maybe Int,
    totpStepSize :: Maybe Int,
    totpClockSkew :: Maybe Int,
    twoFaIssuerName :: Text,
    twoFaFixedCode :: Maybe Text,
    -- Control Centre web address, used for links in dashboard emails (forgot password). Unset = no link emails.
    controlCentreUrl :: Maybe Text,
    storeRidesTimeLimit :: Int,
    signingKey :: PrivateKey,
    signatureExpiry :: Seconds,
    s3Config :: S3Config,
    s3PublicConfig :: S3Config,
    s3RewardsConfig :: S3Config,
    s3Env :: S3Env Flow,
    s3EnvPublic :: S3Env Flow,
    s3RewardsEnv :: S3Env Flow,
    disableSignatureAuth :: Bool,
    encTools :: EncTools,
    nwAddress :: BaseUrl,
    selfUIUrl :: BaseUrl,
    hedisEnv :: HedisEnv,
    ltsHedisEnv :: HedisEnv,
    peerLTSHedisEnvs :: [(CloudType, HedisEnv)],
    ltsReplicaHedisEnv :: Maybe HedisEnv,
    hedisNonCriticalEnv :: HedisEnv,
    hedisNonCriticalClusterEnv :: HedisEnv,
    hedisClusterEnv :: HedisEnv,
    peerHedisClusterEnvs :: [(CloudType, HedisEnv)],
    cutOffHedisCluster :: Bool,
    cutOffNonCriticalHedisCluster :: Bool,
    hedisMigrationStage :: Bool,
    esqDBEnv :: EsqDBEnv,
    esqDBReplicaEnv :: EsqDBEnv,
    isShuttingDown :: TMVar (),
    bapMetrics :: BAPMetricsContainer,
    coreMetrics :: CoreMetricsContainer,
    loggerEnv :: LoggerEnv,
    kafkaProducerTools :: KafkaProducerTools,
    kafkaEnvs :: BAPKafkaEnvs,
    dashboardToken :: Text,
    driverDashboardToken :: Maybe Text,
    issueLookupToken :: Maybe Text,
    -- One shared key for control-center's /internal endpoints (routePolylines, tripActuals).
    -- The name is historical: renaming it breaks every deployed config, so it stays.
    routePolylinesAPIKey :: Maybe Text,
    cacheConfig :: CacheConfig,
    cacheTranslationConfig :: CacheTranslationConfig,
    cacheFeedbackFormConfig :: CacheFeedbackFormConfig,
    maxEmergencyNumberCount :: Int,
    minTripDistanceForReferralCfg :: Maybe Distance,
    version :: DeploymentVersion,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    enableAPILatencyLogging :: Bool,
    enableAPIPrometheusMetricLogging :: Bool,
    eventStreamMap :: [EventStreamMap],
    eventRequestCounter :: EventCounterMetric,
    incomingAPIResponseTimeout :: Int,
    maxShards :: Int,
    internalEndPointHashMap :: HM.HashMap BaseUrl BaseUrl,
    _version :: Text,
    hotSpotExpiry :: Seconds,
    shouldLogRequestId :: Bool,
    sessionId :: Maybe Text,
    requestId :: Maybe Text,
    kafkaProducerForART :: Maybe KafkaProducerTools,
    ondcTokenHashMap :: HM.HashMap KeyConfig TokenConfig,
    iosValidateEnpoint :: Text,
    socialLoginConfig :: SocialLoginConfig,
    isMetroTestTransaction :: Bool,
    urlShortnerConfig :: UrlShortner.UrlShortnerConfig,
    maxNotificationShards :: Int,
    passettoContext :: PassettoContext,
    sosAlertsTopicARN :: Text,
    slackNotificationConfig :: SlackNotificationConfig,
    emailServiceConfig :: EmailServiceConfig,
    psqlConn :: PG.Connection,
    ondcRegistryUrl :: BaseUrl,
    ondcGatewayUrl :: BaseUrl,
    nyRegistryUrl :: BaseUrl,
    nyGatewayUrl :: BaseUrl,
    fabricGatewayBaseUrl :: BaseUrl,
    googleSAPrivateKey :: String,
    ltsCfg :: LocationTrackingeServiceConfig,
    locationTrackingServiceKey :: Text,
    locationTrackingServiceOldKeys :: [Text],
    enforcingInternalAuth :: Bool,
    exotelCallbackKeys :: [Text],
    enforceSecurityChecks :: Bool,
    zendeskWebhookToken :: Text,
    xyneWebhookSigningSecret :: Text,
    xyneWebhookBearerToken :: Text,
    -- Relay for the Xyne desk's Facebook Page and Instagram webhooks
    -- (Domain.Action.UI.MetaXyneDeskWebhook). Deployment-wide, like the
    -- xyneWebhook* values above: one Meta App per platform, one Xyne.
    xyneDeskIngestUrl :: BaseUrl,
    xyneDeskMetaVerifyToken :: Text,
    xyneDeskFacebookAppSecret :: Text,
    xyneDeskInstagramAppSecret :: Text,
    -- No meta-prefixed config left here at all: metaBotEnabled was
    -- redundant with meta_config.enabled (per-row), and metaTrackerEnabled
    -- was redundant with the tracker loop's own per-tick check of that same
    -- column (WhatsappBot.Adapter.Tracker just finds nothing to do when no
    -- row is enabled, so it never needed a separate "should I start"
    -- switch). Poll/session/tracker timing values moved into MetaBotCfg
    -- (Domain.Types.Extra.MetaWebhookConfig) earlier for the same reason —
    -- meta_config is now the single source of truth for all of this,
    -- nothing WhatsApp-bot-related is hardcoded in dhall anymore.
    nammayatriRegistryConfig :: NyRegistry.RegistryConfig,
    nearByDriverAPIRateLimitOptions :: APIRateLimitOptions,
    seatBookingConfirmAPIRateLimitOptions :: APIRateLimitOptions,
    passSelectAPIRateLimitOptions :: APIRateLimitOptions,
    sosTrackingRateLimitOptions :: APIRateLimitOptions,
    erssStatusUpdateRateLimitOptions :: APIRateLimitOptions,
    selfBaseUrl :: BaseUrl,
    tsServiceConfig :: CPT.TSServiceConfig,
    inMemEnv :: CF.InMemEnv,
    disableViaPointTimetableCheck :: Bool,
    url :: Maybe Text,
    parkingApiKey :: Text,
    corporatePartnerApiToken :: Text,
    noSignatureSubscribers :: [Text],
    blackListedJobs :: [Text],
    cloudType :: Maybe CloudType,
    sftpConfig :: SFTPConfig,
    masterCloudProxyConfig :: MCF.MasterCloudProxyConfig,
    bapHostRedirectMap :: BapHostRedirectMap,
    useCachedActiveRidesList :: Bool,
    parkingVendors :: [ParkingVendorCfg],
    actorInfo :: Finance.ActorInfo
  }
  deriving (Generic)

toConnectInfo :: EsqDBConfig -> ConnectInfo
toConnectInfo config =
  ConnectInfo
    { connectHost = T.unpack config.connectHost,
      connectPort = config.connectPort,
      connectUser = T.unpack config.connectUser,
      connectPassword = T.unpack config.connectPassword,
      connectDatabase = T.unpack config.connectDatabase
    }

buildAppEnv :: AppCfg -> IO AppEnv
buildAppEnv cfg@AppCfg {..} = do
  assertSessionRotationConfig registrationTokenInactivityTimeout dashboardSessionRotation
  hostname <- getPodName
  psqlConn <- PG.connect (toConnectInfo esqDBCfg)
  version <- lookupDeploymentVersion
  cloudType <- Just <$> lookupCloudType
  isShuttingDown <- newEmptyTMVarIO
  passettoContext <- uncurry mkPassettoContextAuto encTools.service
  bapMetrics <- registerBAPMetricsContainer metricsSearchDurationTimeout
  coreMetrics <- registerCoreMetricsContainer
  loggerEnv <- prepareLoggerEnv loggerConfig hostname
  esqDBEnv <- prepareEsqDBEnv esqDBCfg loggerEnv
  esqDBReplicaEnv <- prepareEsqDBEnv esqDBReplicaCfg loggerEnv
  eventRequestCounter <- registerEventRequestCounterMetric
  kafkaProducerTools <- buildKafkaProducerTools kafkaProducerCfg secondaryKafkaProducerCfg
  kafkaEnvs <- buildBAPKafkaEnvs
  let jobInfoMap :: (M.Map Text Bool) = M.mapKeys show jobInfoMapx
  let nonCriticalModifierFunc = ("ab:n_c:" <>)
  hedisEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisCfg riderAppPrefix
  let requestId = Nothing
  let sessionId = Nothing
  shouldLogRequestId <- fromMaybe False . (>>= readMaybe) <$> SE.lookupEnv "SHOULD_LOG_REQUEST_ID"
  hedisNonCriticalEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisNonCriticalCfg nonCriticalModifierFunc
  let kafkaProducerForART = Just kafkaProducerTools
  (localHedisClusterEnv, peerHedisClusterEnvs) <- connectHedisClusterClouds hedisClusterCfgs riderAppPrefix
  hedisClusterEnv <-
    if cutOffHedisCluster
      then disconnectHedis localHedisClusterEnv >> pure hedisEnv
      else pure localHedisClusterEnv
  hedisNonCriticalClusterEnv <-
    if cutOffNonCriticalHedisCluster
      then pure hedisNonCriticalEnv
      else connectHedisCluster hedisNonCriticalClusterCfg nonCriticalModifierFunc
  s3Env <- buildStorageEnvIO loggerEnv cfg.storageServiceConfig
  s3EnvPublic <- buildStorageEnvIO loggerEnv cfg.storagePublicServiceConfig
  let s3RewardsEnv = buildS3Env cfg.s3RewardsConfig
  let internalEndPointHashMap = HM.fromList $ M.toList internalEndPointMap
  serviceClickhouseEnv <- createConn riderClickhouseCfg
  kafkaClickhouseEnv <- createConn kafkaClickhouseCfg
  dashboardClickhouseEnv <- createConn dashboardClickhouseCfg
  let serviceClickhouseCfg = riderClickhouseCfg
  let ondcTokenHashMap = HM.fromList $ M.toList ondcTokenMap
  (ltsHedisEnv, peerLTSHedisEnvs) <- connectHedisStandaloneClouds ltsRedisCfgs identity
  ltsReplicaHedisEnv <- case ltsReplicaRedis of
    Nothing -> pure Nothing
    Just replicaCfg ->
      Kernel.Prelude.try (connectHedis replicaCfg identity) >>= \case
        Left (e :: SomeException) -> do
          putStrLn $ "ERROR: Failed to connect to LTS replica Redis: " ++ show e
          pure Nothing
        Right env -> pure (Just env)
  inMemEnv <- IM.setupInMemEnv inMemConfig (Just hedisClusterEnv)
  let url = Nothing
  let actorInfo = Finance.ActorInfo {actorType = Finance.UNKNOWN, actorId = requestId} -- to be modified in api handler
  return AppEnv {minTripDistanceForReferralCfg = convertHighPrecMetersToDistance Meter <$> minTripDistanceForReferralCfg, disableViaPointTimetableCheck = disableViaPointTimetableCheck, ..}

releaseAppEnv :: AppEnv -> IO ()
releaseAppEnv AppEnv {..} = do
  releaseKafkaProducerTools kafkaProducerTools
  releaseLoggerEnv loggerEnv
  disconnectHedis hedisEnv
  disconnectHedis hedisClusterEnv
  mapM_ (disconnectHedis . snd) peerHedisClusterEnvs
  disconnectHedis ltsHedisEnv
  mapM_ (disconnectHedis . snd) peerLTSHedisEnvs
  maybe (pure ()) disconnectHedis ltsReplicaHedisEnv

type Env = EnvR AppEnv

type FlowHandler = FlowHandlerR AppEnv

type FlowServer api = FlowServerR AppEnv api

type Flow = FlowR AppEnv

data BAPs a = BAPs
  { metro :: a,
    cabs :: a
  }
  deriving (Generic, FromDhall)

instance AuthenticatingEntity AppEnv where
  getSigningKey = (.signingKey)
  getSignatureExpiry = (.signatureExpiry)

instance MCF.HasMasterCloudForwarder AppEnv where
  masterCloudProxyConfig appEnv = appEnv.masterCloudProxyConfig

instance Registry Flow where
  registryLookup = Registry.withSubscriberCache performLookup
    where
      performLookup sub = do
        merchant <- CM.findById (Id sub.merchant_id) >>= fromMaybeM (MerchantDoesNotExist sub.merchant_id)
        performRegistryLookup merchant.gatewayAndRegistryPriorityList sub merchant 1
      fetchUrlFromList :: [Domain.Types.GatewayAndRegistryService] -> Flow BaseUrl
      fetchUrlFromList priorityList = do
        case priorityList of
          (Fabric : rest) -> fetchUrlFromList rest
          (NY : _) -> asks (.nyRegistryUrl)
          _ -> asks (.ondcRegistryUrl)
      retryWithNextRegistry :: ExternalAPICallError -> BaseUrl -> SimpleLookupRequest -> DM.Merchant -> Int -> Flow (Maybe Subscriber)
      retryWithNextRegistry _ registryUrl sub merchant tryNumber = do
        logError $ "registry " <> show registryUrl <> " seems down for lookup of subscriber_id:" <> sub.subscriber_id <> ", trying with next registryUrl"
        let maxRetries = length merchant.gatewayAndRegistryPriorityList
        if tryNumber > maxRetries
          then throwError $ InternalError $ "Max retries reached for lookup of subscriber_id:" <> sub.subscriber_id <> ", perhaps all registries are down"
          else do
            let networkPriorityList = reorderList merchant.gatewayAndRegistryPriorityList
            performRegistryLookup networkPriorityList sub merchant tryNumber
      performRegistryLookup :: [Domain.Types.GatewayAndRegistryService] -> SimpleLookupRequest -> DM.Merchant -> Int -> Flow (Maybe Subscriber)
      performRegistryLookup priorityList sub merchant tryNumber = do
        fetchUrlFromList priorityList >>= \registryUrl -> do
          selfSubId <-
            if sub.domain == Domain.PUBLIC_TRANSPORT
              then do
                bapConfig <- QBC.findByMerchantIdDomainAndVehicle (Just merchant.id) (show Spec.FRFS) BecknSpec.METRO >>= fromMaybeM (BecknConfigNotFound $ "MerchantId:" +|| merchant.id.getId ||+ "Domain:" +|| Spec.FRFS ||+ "Vehicle:" +|| BecknSpec.METRO ||+ "")
                pure bapConfig.subscriberId
              else pure merchant.bapId
          Registry.registryLookup registryUrl sub selfSubId
            `catch` \e -> retryWithNextRegistry e registryUrl sub merchant (tryNumber + 1)
      reorderList :: [a] -> [a]
      reorderList [] = []
      reorderList (x : xs) = xs ++ [x]

cacheRegistryKey :: Text
cacheRegistryKey = "taxi-bap:registry:"

instance Cache Subscriber Flow where
  type CacheKey Subscriber = SimpleLookupRequest
  getKey = Redis.get . (cacheRegistryKey <>) . lookupRequestToRedisKey
  setKey = Redis.set . (cacheRegistryKey <>) . lookupRequestToRedisKey
  delKey = Redis.del . (cacheRegistryKey <>) . lookupRequestToRedisKey

instance CacheEx Subscriber Flow where
  setKeyEx ttls = (\k v -> Redis.setExp k v ttls.getSeconds) . (cacheRegistryKey <>) . lookupRequestToRedisKey
