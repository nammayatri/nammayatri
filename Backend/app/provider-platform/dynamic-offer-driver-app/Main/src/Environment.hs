{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Environment where

import AWS.S3
import qualified ConfigPilotFrontend.Types as CPT
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Database.PostgreSQL.Simple as PG
import Domain.Types (GatewayAndRegistryService (..))
import Domain.Types.External.LiveEKD
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.RegistryMapFallback as Fields
import "lib-dashboard" Domain.Types.ServerName (DataServer)
import Email.Types (EmailServiceConfig)
import EulerHS.Prelude
import Kernel.External.BapHostRedirect (BapHostRedirectMap)
import Kernel.External.Encryption (EncTools)
import qualified Kernel.External.Encryption as Fields
import qualified Kernel.External.MasterCloudForward as MCF
import Kernel.External.Slack.Types (SlackConfig)
import Kernel.External.SocialLogin.Types (SocialLoginConfig)
import Kernel.Prelude (NominalDiffTime, UTCTime)
import Kernel.Sms.Config
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis as Redis hiding (ttl)
import qualified Kernel.Storage.InMem as IM
import Kernel.Streaming.Kafka.Producer.Types
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.App
import Kernel.Types.Cache
import qualified Kernel.Types.CacheFlow as KTC
import Kernel.Types.Common (Days, HighPrecMeters, Seconds (..))
import Kernel.Types.Credentials (PrivateKey)
import Kernel.Types.Error
import Kernel.Types.Flow (FlowR)
import Kernel.Types.Id
import Kernel.Types.Registry
import Kernel.Types.SlidingWindowLimiter
import Kernel.Types.Version (CloudType)
import Kernel.Utils.App (lookupCloudType, lookupDeploymentVersion)
import Kernel.Utils.Common (CacheConfig, fromMaybeM, logError, throwError)
import Kernel.Utils.Dhall (FromDhall)
import Kernel.Utils.IOLogging
import qualified Kernel.Utils.Registry as Registry
import Kernel.Utils.Servant.Client
import Kernel.Utils.Servant.SignatureAuth
import qualified Lib.Finance.Core.Types as Finance
import Lib.Scheduler.Types (SchedulerType)
import Lib.SessionizerMetrics.Prometheus.Internal
import Lib.SessionizerMetrics.Types.Event
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as HttpTLS
import Passetto.Client
import Passetto.Lib (mkPassettoContextAuto)
import qualified Registry.Beckn.Nammayatri.Types as NyRegistry
import SharedLogic.Allocator (AllocatorJobType)
import SharedLogic.CallBAPInternal
import SharedLogic.External.LocationTrackingService.Types
import SharedLogic.GoogleTranslate
import Slack.Types (SlackNotificationConfig)
import Storage
import Storage.CachedQueries.Merchant as CM
import Storage.CachedQueries.RegistryMapFallback as CRM
import Storage.DocumentVault (DocumentVault, DocumentVaultConfig, buildDocumentVault)
import System.Environment (lookupEnv)
import Tools.Metrics
import TransactionLogs.Types hiding (ONDC)
import qualified UrlShortner.Common as UrlShortner

data RideEventsRedisCfg = RideEventsRedisCfg
  { streamPrefix :: Text,
    shardCount :: Int
  }
  deriving (Generic, FromDhall, Show)

data RideEventsKafkaCfg = RideEventsKafkaCfg
  { kafkaTopic :: Text
  }
  deriving (Generic, FromDhall, Show)

data RideEventsPublisherCfg = RideEventsPublisherCfg
  { redisConfig :: Maybe RideEventsRedisCfg,
    kafkaConfig :: Maybe RideEventsKafkaCfg
  }
  deriving (Generic, FromDhall, Show)

data AppCfg = AppCfg
  { esqDBCfg :: EsqDBConfig,
    esqDBReplicaCfg :: EsqDBConfig,
    hedisMigrationStage :: Bool, -- TODO: remove once data migration is done.
    cutOffHedisCluster :: Bool,
    hedisCfg :: HedisCfg,
    hedisClusterCfgs :: [HedisCloudCfg],
    ltsRedisCfgs :: [HedisCloudCfg],
    ltsReplicaRedisCfg :: Maybe HedisCfg,
    hedisNonCriticalCfg :: HedisCfg,
    hedisNonCriticalClusterCfg :: HedisCfg,
    kafkaClickhouseCfg :: ClickhouseCfg,
    driverClickhouseCfg :: ClickhouseCfg,
    dashboardClickhouseCfg :: ClickhouseCfg,
    port :: Int,
    metricsPort :: Int,
    hostName :: Text,
    nwAddress :: BaseUrl,
    selfUIUrl :: BaseUrl,
    signingKey :: PrivateKey,
    signatureExpiry :: Seconds,
    s3Config :: S3Config,
    s3PublicConfig :: S3Config,
    storageServiceConfig :: StorageServiceConfig,
    storagePublicServiceConfig :: StorageServiceConfig,
    documentVaultConfig :: Maybe DocumentVaultConfig,
    migrationPath :: [FilePath],
    autoMigrate :: Bool,
    coreVersion :: Text,
    loggerConfig :: LoggerConfig,
    graceTerminationPeriod :: Seconds,
    encTools :: EncTools,
    authTokenCacheExpiry :: Seconds,
    -- Dashboard operator sessions, verified by this server instead of the proxy.
    -- Names are fixed by the HasFlowEnv constraints in lib-dashboard's Tools.Auth.Common.
    registrationTokenExpiry :: Days,
    registrationTokenInactivityTimeout :: Maybe Seconds,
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
    is2faMandatory :: Bool,
    twoFaEnforcementDeadlineText :: Maybe Text, -- ISO 8601; parsed to UTCTime in buildAppEnv
    twoFaOtpTTLInSecs :: Maybe Int,
    twoFaMaxOtpVerifyAttempts :: Maybe Int,
    totpStepSize :: Maybe Int,
    totpClockSkew :: Maybe Int,
    twoFaIssuerName :: Text,
    -- Dashboard routes this server now serves directly that are not part of the
    -- login tree: the internal-auth probe, the Exotel heartbeat, and the CAC shim.
    internalAuthAPIKey :: Text,
    internalAuthAPIOldKeys :: [Text],
    exotelToken :: Text,
    -- Opt-in second connection to atlas_dashboard. Absent = this server never
    -- enters runInDashboardDb and behaves exactly as before.
    esqDashboardDBCfg :: Maybe EsqDBConfig,
    esqDashboardDBReplicaCfg :: Maybe EsqDBConfig,
    disableSignatureAuth :: Bool,
    smsCfg :: SmsConfig,
    slackCfg :: SlackConfig,
    apiRateLimitOptions :: APIRateLimitOptions,
    sendOtpRateLimitOptions :: APIRateLimitOptions,
    externalServiceRateLimitOptions :: APIRateLimitOptions,
    googleTranslateUrl :: BaseUrl,
    googleTranslateKey :: Text,
    appBackendBapInternal :: AppBackendBapInternal,
    searchRequestExpirationSeconds :: Int,
    searchRequestExpirationSecondsForMultimodal :: Int,
    driverQuoteExpirationSeconds :: Int,
    httpClientOptions :: HttpClientOptions,
    shortDurationRetryCfg :: RetryCfg,
    longDurationRetryCfg :: RetryCfg,
    driverUnlockDelay :: Seconds,
    dashboardToken :: Text,
    -- | Session token of the read-only issue lookup service operator (the
    -- same one rider-app sends). Requests carrying it are restricted to the
    -- endpoints in issue_config.allowed_lookup_endpoints for the city.
    issueLookupToken :: Maybe Text,
    cloudSwitchPassword :: Maybe Text,
    cacheConfig :: CacheConfig,
    metricsSearchDurationTimeout :: Seconds,
    driverLocationUpdateRateLimitOptions :: APIRateLimitOptions,
    cacheTranslationConfig :: CacheTranslationConfig,
    kafkaProducerCfg :: KafkaProducerCfg,
    secondaryKafkaProducerCfg :: Maybe KafkaProducerCfg,
    driverLocationUpdateTopic :: Text,
    broadcastMessageTopic :: Text,
    fleetCommunicationDispatchTopic :: Text,
    snapToRoadSnippetThreshold :: HighPrecMeters,
    droppedPointsThreshold :: HighPrecMeters,
    osrmMatchThreshold :: HighPrecMeters,
    maxShards :: Int,
    maxNotificationShards :: Int,
    gateNotifiedKeyShards :: Int,
    activeDriversListKeyShards :: Int,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    enableAPILatencyLogging :: Bool,
    enableAPIPrometheusMetricLogging :: Bool,
    eventStreamMap :: [EventStreamMap],
    kvConfigUpdateFrequency :: Int,
    locationTrackingServiceKey :: Text,
    locationTrackingServiceOldKeys :: [Text],
    enforcingInternalAuth :: Bool,
    schedulerSetName :: Text,
    schedulerType :: SchedulerType,
    jobInfoMapx :: M.Map AllocatorJobType Bool,
    jobRetryOnExceptionMapx :: M.Map AllocatorJobType Bool,
    ltsCfg :: LocationTrackingeServiceConfig,
    modelNamesMap :: M.Map Text Text,
    incomingAPIResponseTimeout :: Int,
    internalEndPointMap :: M.Map BaseUrl BaseUrl,
    _version :: Text,
    cacConfig :: KTC.CacConfig,
    cacTenants :: [String],
    superPositionConfig :: KTC.SuperPositionConfig,
    maxStraightLineRectificationThreshold :: HighPrecMeters,
    singleBatchProcessingTempDelay :: NominalDiffTime,
    ondcTokenMap :: M.Map KeyConfig TokenConfig,
    iosValidateEnpoint :: Text,
    socialLoginConfig :: SocialLoginConfig,
    quoteRespondCoolDown :: Int,
    sosAlertsTopicARN :: Text,
    slackNotificationConfig :: SlackNotificationConfig,
    emailServiceConfig :: EmailServiceConfig,
    ondcRegistryUrl :: BaseUrl,
    ondcGatewayUrl :: BaseUrl,
    nyRegistryUrl :: BaseUrl,
    nyGatewayUrl :: BaseUrl,
    fabricGatewayBaseUrl :: BaseUrl,
    nammayatriRegistryConfig :: NyRegistry.RegistryConfig,
    urlShortnerConfig :: UrlShortner.UrlShortnerConfig,
    vocalyticsCnfg :: VocalyticsCnfg,
    selfBaseUrl :: BaseUrl,
    meterRideReferralLink :: Text,
    minDistanceBetweenTwoPoints :: Int,
    tsServiceConfig :: CPT.TSServiceConfig,
    inMemConfig :: KTC.InMemConfig,
    driverFleetLocationListAPIRateLimitOptions :: APIRateLimitOptions,
    noSignatureSubscribers :: [Text],
    bapHostRedirectMap :: BapHostRedirectMap,
    blackListedJobs :: [Text],
    ttenTokenCacheExpiry :: Seconds,
    imageExtractionTimeoutSec :: Seconds,
    bulkRcPlaceholderImagePath :: Text,
    masterCloudProxyConfig :: MCF.MasterCloudProxyConfig,
    enableLtsPoolDataForPooling :: Bool,
    rideEventsPublisherCfg :: Maybe RideEventsPublisherCfg,
    -- | Same shape as ride-events publisher; stream prefix for BehaviourMetricTick.
    ijBehaviorTickPublisherCfg :: Maybe RideEventsPublisherCfg,
    xyneWebhookSigningSecret :: Text,
    xyneWebhookBearerToken :: Text
  }
  deriving (Generic, FromDhall)

data AppEnv = AppEnv
  { hostName :: Text,
    jobInfoMap :: M.Map Text Bool,
    nwAddress :: BaseUrl,
    signingKey :: PrivateKey,
    selfUIUrl :: BaseUrl,
    signatureExpiry :: Seconds,
    coreVersion :: Text,
    loggerConfig :: LoggerConfig,
    s3Config :: S3Config,
    s3PublicConfig :: S3Config,
    graceTerminationPeriod :: Seconds,
    disableSignatureAuth :: Bool,
    esqDBEnv :: EsqDBEnv,
    esqDBReplicaEnv :: EsqDBEnv,
    kafkaClickhouseEnv :: ClickhouseEnv,
    serviceClickhouseEnv :: ClickhouseEnv,
    dashboardClickhouseEnv :: ClickhouseEnv,
    hedisMigrationStage :: Bool,
    cutOffHedisCluster :: Bool,
    hedisEnv :: HedisEnv,
    ltsHedisEnv :: HedisEnv,
    peerLTSHedisEnvs :: [(CloudType, HedisEnv)],
    ltsReplicaHedisEnv :: Maybe HedisEnv,
    hedisNonCriticalEnv :: HedisEnv,
    hedisNonCriticalClusterEnv :: HedisEnv,
    hedisClusterEnv :: HedisEnv,
    peerHedisClusterEnvs :: [(CloudType, HedisEnv)],
    isShuttingDown :: TMVar (),
    loggerEnv :: LoggerEnv,
    encTools :: EncTools,
    authTokenCacheExpiry :: Seconds,
    registrationTokenExpiry :: Days,
    registrationTokenInactivityTimeout :: Maybe Seconds,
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
    is2faMandatory :: Bool,
    twoFaEnforcementDeadline :: Maybe UTCTime,
    twoFaOtpTTLInSecs :: Maybe Int,
    twoFaMaxOtpVerifyAttempts :: Maybe Int,
    totpStepSize :: Maybe Int,
    totpClockSkew :: Maybe Int,
    twoFaIssuerName :: Text,
    internalAuthAPIKey :: Text,
    internalAuthAPIOldKeys :: [Text],
    exotelToken :: Text,
    -- Read from AUTH_MAP. Absent means "no CAC tokens configured" rather than a
    -- boot failure: provider-dashboard errors out without it, but refusing to
    -- start a rider/driver-facing server over a shim that is documented as
    -- temporary would be the wrong trade.
    cacAclMap :: [(String, [(String, String)])],
    port :: Int,
    coreMetrics :: Metrics.CoreMetricsContainer,
    httpClientOptions :: HttpClientOptions,
    shortDurationRetryCfg :: RetryCfg,
    longDurationRetryCfg :: RetryCfg,
    smsCfg :: SmsConfig,
    slackCfg :: SlackConfig,
    apiRateLimitOptions :: APIRateLimitOptions,
    sendOtpRateLimitOptions :: APIRateLimitOptions,
    externalServiceRateLimitOptions :: APIRateLimitOptions,
    googleTranslateUrl :: BaseUrl,
    appBackendBapInternal :: AppBackendBapInternal,
    googleTranslateKey :: Text,
    bppMetrics :: BPPMetricsContainer,
    ssrMetrics :: SendSearchRequestToDriverMetricsContainer,
    driverSearchRequestResponseMetrics :: DriverSearchRequestResponseMetricsContainer,
    driverSupplyMetrics :: DriverSupplyMetricsContainer,
    searchRequestExpirationSeconds :: NominalDiffTime,
    searchRequestExpirationSecondsForMultimodal :: NominalDiffTime,
    driverQuoteExpirationSeconds :: NominalDiffTime,
    driverUnlockDelay :: Seconds,
    dashboardToken :: Text,
    -- | Session token of the read-only issue lookup service operator (the
    -- same one rider-app sends). Requests carrying it are restricted to the
    -- endpoints in issue_config.allowed_lookup_endpoints for the city.
    issueLookupToken :: Maybe Text,
    cloudSwitchPassword :: Maybe Text,
    cacheConfig :: CacheConfig,
    s3Env :: S3Env Flow,
    s3EnvPublic :: S3Env Flow,
    documentVault :: Maybe DocumentVault,
    driverLocationUpdateRateLimitOptions :: APIRateLimitOptions,
    cacheTranslationConfig :: CacheTranslationConfig,
    kafkaProducerCfg :: KafkaProducerCfg,
    kafkaProducerTools :: KafkaProducerTools,
    driverLocationUpdateTopic :: Text,
    broadcastMessageTopic :: Text,
    fleetCommunicationDispatchTopic :: Text,
    snapToRoadSnippetThreshold :: HighPrecMeters,
    droppedPointsThreshold :: HighPrecMeters,
    osrmMatchThreshold :: HighPrecMeters,
    maxShards :: Int,
    maxNotificationShards :: Int,
    gateNotifiedKeyShards :: Int,
    activeDriversListKeyShards :: Int,
    enableDriverFeeShardedFanOut :: Bool,
    allowLegacyFleetOtpKey :: Bool,
    version :: Metrics.DeploymentVersion,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    enableAPILatencyLogging :: Bool,
    enableAPIPrometheusMetricLogging :: Bool,
    eventStreamMap :: [EventStreamMap],
    locationTrackingServiceKey :: Text,
    locationTrackingServiceOldKeys :: [Text],
    enforcingInternalAuth :: Bool,
    eventRequestCounter :: EventCounterMetric,
    schedulerSetName :: Text,
    schedulerType :: SchedulerType,
    ltsCfg :: LocationTrackingeServiceConfig,
    modelNamesHashMap :: HMS.HashMap Text Text,
    incomingAPIResponseTimeout :: Int,
    internalEndPointHashMap :: HMS.HashMap BaseUrl BaseUrl,
    _version :: Text,
    cacConfig :: KTC.CacConfig,
    cacTenants :: [String],
    superPositionConfig :: KTC.SuperPositionConfig,
    requestId :: Maybe Text,
    shouldLogRequestId :: Bool,
    sessionId :: Maybe Text,
    kafkaProducerForART :: Maybe KafkaProducerTools,
    maxStraightLineRectificationThreshold :: HighPrecMeters,
    singleBatchProcessingTempDelay :: NominalDiffTime,
    ondcTokenHashMap :: HMS.HashMap KeyConfig TokenConfig,
    iosValidateEnpoint :: Text,
    socialLoginConfig :: SocialLoginConfig,
    passettoContext :: PassettoContext,
    quoteRespondCoolDown :: Int,
    sosAlertsTopicARN :: Text,
    slackNotificationConfig :: SlackNotificationConfig,
    emailServiceConfig :: EmailServiceConfig,
    psqlConn :: PG.Connection,
    serviceClickhouseCfg :: ClickhouseCfg,
    dashboardClickhouseCfg :: ClickhouseCfg,
    kafkaClickhouseCfg :: ClickhouseCfg,
    ondcRegistryUrl :: BaseUrl,
    ondcGatewayUrl :: BaseUrl,
    nyRegistryUrl :: BaseUrl,
    nyGatewayUrl :: BaseUrl,
    fabricGatewayBaseUrl :: BaseUrl,
    nammayatriRegistryConfig :: NyRegistry.RegistryConfig,
    urlShortnerConfig :: UrlShortner.UrlShortnerConfig,
    vocalyticsCnfg :: VocalyticsCnfg,
    selfBaseUrl :: BaseUrl,
    meterRideReferralLink :: Text,
    minDistanceBetweenTwoPoints :: Int,
    tsServiceConfig :: CPT.TSServiceConfig,
    inMemEnv :: KTC.InMemEnv,
    url :: Maybe Text,
    driverFleetLocationListAPIRateLimitOptions :: APIRateLimitOptions,
    noSignatureSubscribers :: [Text],
    bapHostRedirectMap :: BapHostRedirectMap,
    blackListedJobs :: [Text],
    cloudType :: Maybe CloudType,
    ttenTokenCacheExpiry :: Seconds,
    imageExtractionTimeoutSec :: Seconds,
    bulkRcPlaceholderImagePath :: Text,
    masterCloudProxyConfig :: MCF.MasterCloudProxyConfig,
    masterCloudForwarderManager :: Http.Manager,
    enableLtsPoolDataForPooling :: Bool,
    rideEventsPublisherCfg :: Maybe RideEventsPublisherCfg,
    ijBehaviorTickPublisherCfg :: Maybe RideEventsPublisherCfg,
    xyneWebhookSigningSecret :: Text,
    xyneWebhookBearerToken :: Text,
    actorInfo :: Finance.ActorInfo
  }
  deriving (Generic)

instance AuthenticatingEntity AppEnv where
  getSigningKey = (.signingKey)
  getSignatureExpiry = (.signatureExpiry)

instance MCF.HasMasterCloudForwarder AppEnv where
  masterCloudProxyConfig = (.masterCloudProxyConfig)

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
buildAppEnv cfg@AppCfg {searchRequestExpirationSeconds = _searchRequestExpirationSeconds, driverQuoteExpirationSeconds = _driverQuoteExpirationSeconds, searchRequestExpirationSecondsForMultimodal = _searchRequestExpirationSecondsForMultimodal, ..} = do
  hostname <- map T.pack <$> lookupEnv "POD_NAME"
  psqlConn <- PG.connect (toConnectInfo esqDBCfg)
  version <- lookupDeploymentVersion
  cloudType <- Just <$> lookupCloudType
  passettoContext <- uncurry mkPassettoContextAuto encTools.service
  isShuttingDown <- newEmptyTMVarIO
  loggerEnv <- prepareLoggerEnv loggerConfig hostname
  esqDBEnv <- prepareEsqDBEnv esqDBCfg loggerEnv
  kafkaProducerTools <- buildKafkaProducerTools kafkaProducerCfg secondaryKafkaProducerCfg
  esqDBReplicaEnv <- prepareEsqDBEnv esqDBReplicaCfg loggerEnv
  eventRequestCounter <- registerEventRequestCounterMetric
  let modifierFunc = ("dynamic-offer-driver-app:" <>)
  hedisEnv <- connectHedis hedisCfg modifierFunc -- will be depreciated once data is migrated to cluster
  (ltsHedisEnv, peerLTSHedisEnvs) <- connectHedisStandaloneClouds ltsRedisCfgs ("dynamic-offer-driver-app-lts:" <>)
  ltsReplicaHedisEnv <- case ltsReplicaRedisCfg of
    Nothing -> pure Nothing
    Just replicaCfg ->
      try (connectHedis replicaCfg ("dynamic-offer-driver-app-lts:" <>)) >>= \case
        Left (e :: SomeException) -> do
          putStrLn $ "ERROR: Failed to connect to LTS replica hedis: " ++ show e
          pure Nothing
        Right env -> pure (Just env)
  hedisNonCriticalEnv <- connectHedis hedisNonCriticalCfg modifierFunc
  (localHedisClusterEnv, peerHedisClusterEnvs) <- connectHedisClusterClouds hedisClusterCfgs modifierFunc
  hedisClusterEnv <-
    if cutOffHedisCluster
      then disconnectHedis localHedisClusterEnv >> pure hedisEnv
      else pure localHedisClusterEnv
  hedisNonCriticalClusterEnv <-
    if cutOffHedisCluster
      then pure hedisNonCriticalEnv
      else connectHedisCluster hedisNonCriticalClusterCfg modifierFunc
  let requestId = Nothing
  shouldLogRequestId <- fromMaybe False . (>>= readMaybe) <$> lookupEnv "SHOULD_LOG_REQUEST_ID"
  enableDriverFeeShardedFanOut <- fromMaybe False . (>>= readMaybe) <$> lookupEnv "ENABLE_DRIVER_FEE_SHARDED_FAN_OUT"
  allowLegacyFleetOtpKey <- fromMaybe False . (>>= readMaybe) <$> lookupEnv "ALLOW_LEGACY_FLEET_OTP_KEY"
  let sessionId = Nothing
  let kafkaProducerForART = Just kafkaProducerTools
  bppMetrics <- registerBPPMetricsContainer metricsSearchDurationTimeout
  ssrMetrics <- registerSendSearchRequestToDriverMetricsContainer
  driverSearchRequestResponseMetrics <- registerDriverSearchRequestResponseMetricsContainer
  driverSupplyMetrics <- registerDriverSupplyMetricsContainer
  coreMetrics <- Metrics.registerCoreMetricsContainer
  kafkaClickhouseEnv <- createConn kafkaClickhouseCfg
  serviceClickhouseEnv <- createConn driverClickhouseCfg
  dashboardClickhouseEnv <- createConn dashboardClickhouseCfg
  let jobInfoMap :: (M.Map Text Bool) = M.mapKeys show jobInfoMapx
  let searchRequestExpirationSeconds = fromIntegral cfg.searchRequestExpirationSeconds
      driverQuoteExpirationSeconds = fromIntegral cfg.driverQuoteExpirationSeconds
      searchRequestExpirationSecondsForMultimodal = fromIntegral cfg.searchRequestExpirationSecondsForMultimodal
  s3Env <- buildStorageEnvIO loggerEnv cfg.storageServiceConfig
  s3EnvPublic <- buildStorageEnvIO loggerEnv cfg.storagePublicServiceConfig
  documentVault <- mapM buildDocumentVault cfg.documentVaultConfig
  let internalEndPointHashMap = HMS.fromList $ M.toList internalEndPointMap
  let ondcTokenHashMap = HMS.fromList $ M.toList ondcTokenMap
      serviceClickhouseCfg = driverClickhouseCfg
  inMemEnv <- IM.setupInMemEnv inMemConfig (Just hedisClusterEnv)
  let url = Nothing
  masterCloudForwarderManager <- Http.newManager (setResponseTimeout cfg.httpClientOptions.timeoutMs HttpTLS.tlsManagerSettings)
  let actorInfo = Finance.ActorInfo {actorType = Finance.UNKNOWN, actorId = requestId} -- to be modified in api handler
  -- AppCfg carries the ISO 8601 string, AppEnv wants UTCTime. Same parse as
  -- lib-dashboard's buildAppEnv so a deadline behaves identically here.
  let twoFaEnforcementDeadline = twoFaEnforcementDeadlineText >>= parseIso8601UTC
  -- Unlike provider-dashboard, an unset or unparseable AUTH_MAP is not fatal here:
  -- it just means no CAC tokens are configured and the shim denies every request.
  cacAclMap <- maybe [] (fromMaybe [] . readMaybe) <$> lookupEnv "AUTH_MAP"
  return AppEnv {modelNamesHashMap = HMS.fromList $ M.toList modelNamesMap, ..}
  where
    parseIso8601UTC :: Text -> Maybe UTCTime
    parseIso8601UTC t =
      let str = T.unpack t
          tryFormats [] = Nothing
          tryFormats (f : fs) = case parseTimeM True defaultTimeLocale f str of
            Just v -> Just v
            Nothing -> tryFormats fs
       in tryFormats
            [ "%Y-%m-%dT%H:%M:%SZ",
              "%Y-%m-%dT%H:%M:%S%QZ",
              "%Y-%m-%d %H:%M:%S%z"
            ]

releaseAppEnv :: AppEnv -> IO ()
releaseAppEnv AppEnv {..} = do
  -- FIXME: disconnect database?
  releaseLoggerEnv loggerEnv
  disconnectHedis hedisEnv
  disconnectHedis ltsHedisEnv
  mapM_ (disconnectHedis . snd) peerLTSHedisEnvs
  maybe (pure ()) disconnectHedis ltsReplicaHedisEnv
  disconnectHedis hedisClusterEnv
  mapM_ (disconnectHedis . snd) peerHedisClusterEnvs

type Env = EnvR AppEnv

type FlowHandler = FlowHandlerR AppEnv

type FlowServer api = FlowServerR AppEnv api

type Flow = FlowR AppEnv

instance Registry Flow where
  registryLookup = Registry.withSubscriberCache performLookup
    where
      performLookup sub = do
        mbRegistryMapFallback <- CRM.findBySubscriberIdAndUniqueId sub.subscriber_id sub.unique_key_id
        merchant <- CM.findById (Id sub.merchant_id) >>= fromMaybeM (MerchantDoesNotExist sub.merchant_id)
        case mbRegistryMapFallback of
          Just registryMapFallback -> do
            Registry.registryLookup registryMapFallback.registryUrl sub merchant.subscriberId.getShortId
          Nothing -> do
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
          Registry.registryLookup registryUrl sub merchant.subscriberId.getShortId
            `catch` \e -> retryWithNextRegistry e registryUrl sub merchant (tryNumber + 1)
      reorderList :: [a] -> [a]
      reorderList [] = []
      reorderList (x : xs) = xs ++ [x]

cacheRegistryKey :: Text
cacheRegistryKey = "dynamic-offer-driver-app:registry:"

instance Cache Subscriber Flow where
  type CacheKey Subscriber = SimpleLookupRequest
  getKey = Redis.get . (cacheRegistryKey <>) . lookupRequestToRedisKey
  setKey = Redis.set . (cacheRegistryKey <>) . lookupRequestToRedisKey
  delKey = Redis.del . (cacheRegistryKey <>) . lookupRequestToRedisKey

instance CacheEx Subscriber Flow where
  setKeyEx ttl = (\k v -> Redis.setExp k v ttl.getSeconds) . (cacheRegistryKey <>) . lookupRequestToRedisKey
