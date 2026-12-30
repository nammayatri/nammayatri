module Main (main) where

import Data.UUID (UUID)
import Domain.Action.Dashboard.Registration (OtherSession (..), mkOtherSessions, otherSessionsOf, sessionsToEnd)
import Domain.Types.LoginDevice
import Domain.Types.Person (Person)
import Domain.Types.RegistrationToken (PreviousToken (..), RegistrationToken (..))
import qualified EulerHS.Runtime as R
import Kernel.Prelude
import Kernel.Storage.Hedis.Config
import qualified Kernel.Storage.Hedis.Queries as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.App (lookupDeploymentVersion)
import Kernel.Utils.Common
import Kernel.Utils.IOLogging (LoggerEnv, withLoggerEnv)
import System.Environment (lookupEnv)
import Test.Hspec
import qualified Tools.Auth.Common as Auth
import Tools.Auth.SessionPolicy

data TestEnv = TestEnv
  { loggerConfig :: LoggerConfig,
    loggerEnv :: LoggerEnv,
    hedisEnv :: HedisEnv,
    hedisNonCriticalEnv :: HedisEnv,
    hedisNonCriticalClusterEnv :: HedisEnv,
    hedisClusterEnv :: HedisEnv,
    peerHedisClusterEnvs :: [(CloudType, HedisEnv)],
    hedisMigrationStage :: Bool,
    cutOffHedisCluster :: Bool,
    coreMetrics :: Metrics.CoreMetricsContainer,
    version :: Metrics.DeploymentVersion,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    url :: Maybe Text,
    requestId :: Maybe Text,
    shouldLogRequestId :: Bool,
    sessionId :: Maybe Text,
    kafkaProducerForART :: Maybe KafkaProducerTools,
    authTokenCacheKeyPrefix :: Text,
    registrationTokenExpiry :: Days,
    registrationTokenInactivityTimeout :: Maybe Seconds,
    dashboardSessionRotation :: Maybe SessionRotationConfig
  }
  deriving (Generic)

type TestFlow = FlowR TestEnv

withTestEnv :: ((forall a. TestFlow a -> IO a) -> IO ()) -> IO ()
withTestEnv action = do
  mbPort <- lookupEnv "TEST_REDIS_PORT"
  let redisCfg = defaultHedisCfg {connectPort = fromMaybe defaultHedisCfg.connectPort (readMaybe =<< mbPort)}
  withHedisEnv redisCfg ("libDashboardTests:" <>) $ \hedisEnv ->
    withLoggerEnv defaultLoggerConfig Nothing $ \loggerEnv -> do
      coreMetrics <- Metrics.registerCoreMetricsContainer
      version <- lookupDeploymentVersion
      let env =
            TestEnv
              { loggerConfig = defaultLoggerConfig,
                hedisNonCriticalEnv = hedisEnv,
                hedisNonCriticalClusterEnv = hedisEnv,
                hedisClusterEnv = hedisEnv,
                peerHedisClusterEnvs = [],
                hedisMigrationStage = False,
                cutOffHedisCluster = False,
                enableRedisLatencyLogging = False,
                enablePrometheusMetricLogging = False,
                url = Nothing,
                requestId = Nothing,
                shouldLogRequestId = False,
                sessionId = Nothing,
                kafkaProducerForART = Nothing,
                authTokenCacheKeyPrefix = "auth:",
                registrationTokenExpiry = 365,
                registrationTokenInactivityTimeout = Just 600,
                dashboardSessionRotation = Just rotationCfg,
                ..
              }
      R.withFlowRuntime Nothing $ \flowRt -> action (runFlowR flowRt env)

testPersonId :: Id Person
testPersonId = Id "person-1"

-- What a later request finds in Redis for this token: the cached person, and the last activity.
cachedEntries :: Text -> TestFlow (Maybe (Id Person), Maybe UTCTime)
cachedEntries token = do
  authKey <- Auth.authTokenCacheKey token
  activityKey <- Auth.tokenActivityCacheKey token
  (,) <$> Redis.get authKey <*> Redis.get activityKey

recordActivity :: Text -> TestFlow ()
recordActivity token = do
  now <- getCurrentTime
  activityKey <- Auth.tokenActivityCacheKey token
  Redis.setExp activityKey now 600

-- Each step below is one Redis step of a request or a logout, run in the order that races.
main :: IO ()
main = withTestEnv $ \run -> hspec $ do
  describe "caching a token verified against the database" $ do
    it "caches a token that was not revoked" $ do
      entries <- run $ do
        token <- generateGUID
        Auth.cacheVerifiedToken token testPersonId 600
        cachedEntries token
      fst entries `shouldBe` Just testPersonId

    it "does not cache a token revoked after its database check (inactivity tracking off)" $ do
      entries <- run $ do
        token <- generateGUID
        Auth.cleanCachedToken token
        Auth.cacheVerifiedToken token testPersonId 600
        cachedEntries token
      entries `shouldBe` (Nothing, Nothing)

    it "does not cache a token revoked after its database check (inactivity tracking on)" $ do
      entries <- run $ do
        token <- generateGUID
        Auth.cleanCachedToken token
        recordActivity token
        Auth.cacheVerifiedToken token testPersonId 600
        cachedEntries token
      entries `shouldBe` (Nothing, Nothing)

    it "drops a token revoked after it was cached" $ do
      entries <- run $ do
        token <- generateGUID
        recordActivity token
        Auth.cacheVerifiedToken token testPersonId 600
        Auth.cleanCachedToken token
        cachedEntries token
      entries `shouldBe` (Nothing, Nothing)

    it "keeps caching the person's other tokens when one is revoked" $ do
      entries <- run $ do
        revoked <- generateGUID
        other <- generateGUID
        Auth.cleanCachedToken revoked
        Auth.cacheVerifiedToken other testPersonId 600
        cachedEntries other
      fst entries `shouldBe` Just testPersonId

  describe "how long a verified token stays cached" $ do
    it "never past the token's own expiry" $
      Auth.cacheSeconds 600 120 `shouldBe` 120
    it "no longer than the cache setting" $
      Auth.cacheSeconds 600 100000 `shouldBe` 600
    it "at least a second" $
      Auth.cacheSeconds 600 0.2 `shouldBe` 1

  describe "inactivity" $ do
    it "keeps a token used within the timeout" $ do
      kept <- run $ do
        regToken <- freshToken
        Auth.seedTokenActivity regToken.token
        Auth.filterActiveTokens [regToken]
      length kept `shouldBe` 1
    it "keeps a token this server never saw used: another server may have" $ do
      kept <- run $ Auth.filterActiveTokens . pure =<< freshToken
      length kept `shouldBe` 1
    it "drops a token unused for longer than the timeout" $ do
      kept <- run $ do
        regToken <- freshToken
        now <- getCurrentTime
        activityKey <- Auth.tokenActivityCacheKey regToken.token
        Redis.setExp activityKey (addUTCTime (-601) now) 600
        Auth.filterActiveTokens [regToken]
      length kept `shouldBe` 0

  sessionPolicySpec
  loginDeviceSpec

-- | A token minted now, in a session that started now.
freshToken :: TestFlow RegistrationToken
freshToken = do
  token <- generateGUID
  now <- getCurrentTime
  pure
    RegistrationToken
      { id = Id token,
        token,
        personId = testPersonId,
        createdAt = now,
        enabled = True,
        deviceId = Nothing,
        deviceName = Nothing,
        userAgent = Nothing,
        isOtpSession = False,
        selectedFleetIds = Nothing,
        previous = Nothing
      }

rotationCfg :: SessionRotationConfig
rotationCfg = SessionRotationConfig {tokenLifetime = 3600, rotateAfter = 1800, gracePeriod = 60, maxSessionDuration = 43200}

sessionPolicySpec :: Spec
sessionPolicySpec = do
  describe "tokenVerdict without rotation" $ do
    it "accepts a token until its days are up" $
      tokenVerdict 2 Nothing (minute (2 * 1440 - 1)) (session Nothing 0) `shouldBe` TokenLive (minute (2 * 1440))
    it "never asks to replace it" $
      tokenVerdict 2 Nothing (minute 1439) (session Nothing 0) `shouldBe` TokenLive (minute (2 * 1440))
    it "refuses it once its days are up" $
      tokenVerdict 2 Nothing (minute (2 * 1440)) (session Nothing 0) `shouldBe` TokenLifetimeOver

  describe "tokenVerdict with rotation" $ do
    let verdict now = tokenVerdict 365 (Just rotationCfg) (minute now)
        -- A token minted at @minted@ in a login that started at @started@ (minutes): rotated, unless they are equal.
        tokenOf started minted =
          (session Nothing started)
            { previous = if minted == started then Nothing else Just PreviousToken {token = "previous", rotatedAt = minute minted}
            } ::
            RegistrationToken
    it "accepts a young token until it is due for replacement" $
      verdict 10 (tokenOf 0 0) `shouldBe` TokenLive (minute 30)
    it "asks to replace a token past rotateAfter" $
      verdict 30 (tokenOf 0 0) `shouldBe` TokenDueForRotation
    it "refuses a token past its lifetime" $
      verdict 60 (tokenOf 0 0) `shouldBe` TokenLifetimeOver
    it "ends the session at its cap, whatever the token's age" $
      verdict 720 (tokenOf 0 700) `shouldBe` SessionOver
    it "keeps a token that already reaches the cap instead of replacing it" $ do
      verdict 700 (tokenOf 0 670) `shouldBe` TokenLive (minute 720)
      verdict 719 (tokenOf 0 670) `shouldBe` TokenLive (minute 720)
    it "still replaces a token whose lifetime ends before the cap" $
      verdict 670 (tokenOf 0 640) `shouldBe` TokenDueForRotation

  describe "replacedVerdict" $ do
    -- gracePeriod is 60 seconds.
    let rotatedAt = minute 10
        replaced = PreviousToken {token = "previous", rotatedAt}
    it "resolves a token replaced within its grace period, for the rest of it" $
      replacedVerdict (Just rotationCfg) (addUTCTime 15 rotatedAt) replaced `shouldBe` ReplacedWithinGrace 45
    it "treats a replaced token presented after its grace period as reused" $
      replacedVerdict (Just rotationCfg) (addUTCTime 60 rotatedAt) replaced `shouldBe` ReplacedTokenReused
    it "has no grace period once rotation is turned off" $
      replacedVerdict Nothing (addUTCTime 1 rotatedAt) replaced `shouldBe` ReplacedTokenReused

  describe "sessionRotationConfigErrors" $ do
    it "accepts a consistent config" $
      sessionRotationConfigErrors (Just 600) rotationCfg `shouldBe` []
    it "rejects replacing a token no earlier than it expires" $
      sessionRotationConfigErrors Nothing rotationCfg {rotateAfter = 3600} `shouldSatisfy` (not . null)
    it "rejects an inactivity timeout longer than a token lives" $
      sessionRotationConfigErrors (Just 7200) rotationCfg `shouldSatisfy` (not . null)
    it "rejects a session cap shorter than a token's lifetime" $
      sessionRotationConfigErrors Nothing rotationCfg {maxSessionDuration = 1800} `shouldSatisfy` (not . null)
    it "rejects a zero grace period" $
      sessionRotationConfigErrors Nothing rotationCfg {gracePeriod = 0} `shouldSatisfy` (not . null)

loginDeviceSpec :: Spec
loginDeviceSpec = do
  describe "mkLoginDevice" $ do
    it "keeps the typed name and the User-Agent as sent" $ do
      let named = device noHeaders {xDeviceName = Just "Front%20Desk%20PC", userAgentHeader = Just chromeWindows}
      (named.deviceName, named.userAgent) `shouldBe` (Just "Front Desk PC", Just chromeWindows)
    it "treats a blank name as no name" $
      (device noHeaders {xDeviceName = Just "  "}).deviceName `shouldBe` Nothing
    it "keeps non-English names" $
      (device noHeaders {xDeviceName = Just "%E0%A4%AE%E0%A5%87%E0%A4%9C"}).deviceName `shouldBe` Just "मेज"
    it "keeps a valid id and ignores a bad one instead of failing" $ do
      (device noHeaders {xDeviceId = Just (Right deviceUuid)}).deviceId `shouldBe` Just deviceUuid
      (device noHeaders {xDeviceId = Just (Left "invalid UUID")}).deviceId `shouldBe` Nothing
    it "knows nothing when no header is sent" $
      device noHeaders `shouldBe` unknownDevice

  describe "clientIpFromForwardedFor" $ do
    it "ignores hops the client added on the left" $
      clientIpFromForwardedFor 3 "6.6.6.6, 1.2.3.4, 10.0.0.1, 10.0.0.2" `shouldBe` Just (read "1.2.3.4")
    it "gives nothing when there are fewer hops than expected" $
      clientIpFromForwardedFor 3 "1.2.3.4" `shouldBe` Nothing
    it "strips a port but keeps IPv6 whole" $ do
      clientIpFromForwardedFor 1 "1.2.3.4:5678" `shouldBe` Just (read "1.2.3.4")
      clientIpFromForwardedFor 1 "2001:db8::1" `shouldBe` Just (read "2001:db8::1")
      clientIpFromForwardedFor 1 "[2001:db8::1]:443" `shouldBe` Just (read "2001:db8::1")
    it "drops a value that is not an IP" $ do
      clientIpFromForwardedFor 1 "not-an-ip" `shouldBe` Nothing
      clientIpFromForwardedFor 1 "999.1.1.1" `shouldBe` Nothing

  describe "mkOtherSessions" $ do
    it "keeps two identical-looking browsers apart, newest first" $
      mkOtherSessions (Just (uuid 3)) [session (Just 1) 1, session (Just 2) 2]
        `shouldBe` [OtherSession (Id "2") Nothing (Just chromeWindows) (minute 2), OtherSession (Id "1") Nothing (Just chromeWindows) (minute 1)]
    it "leaves out the browser being logged in from" $
      mkOtherSessions (Just (uuid 1)) [session (Just 1) 1] `shouldBe` []
    it "lists a browser once, with its latest login" $
      mkOtherSessions (Just (uuid 3)) [session (Just 1) 1, session (Just 1) 3]
        `shouldBe` [OtherSession (Id "3") Nothing (Just chromeWindows) (minute 3)]
    it "never merges or hides sessions without an id" $
      length (mkOtherSessions Nothing [session Nothing 1, session Nothing 2]) `shouldBe` 2

  describe "otherSessionsOf" $ do
    it "leaves out this session and others from this browser" $
      (.registrationTokenId) <$> otherSessionsOf "2" [session (Just 1) 1, session (Just 1) 2, session (Just 2) 3]
        `shouldBe` [Id "3"]
    it "leaves out this session when its browser is unknown" $
      (.registrationTokenId) <$> otherSessionsOf "2" [session Nothing 1, session Nothing 2]
        `shouldBe` [Id "1"]

  describe "sessionsToEnd" $ do
    let sessions = [session (Just 1) 1, session (Just 1) 2, session (Just 2) 3, session Nothing 4, session Nothing 5, session (Just 3) 6]
        ended current target = (.token) <$> sessionsToEnd current target sessions
    it "signs out every session of the chosen device" $
      ended "6" (Just $ session (Just 1) 2) `shouldBe` ["1", "2"]
    it "signs out only the chosen session when its browser is unknown" $
      ended "6" (Just $ session Nothing 4) `shouldBe` ["4"]
    it "signs out everything but the current session when no device is chosen" $
      ended "6" Nothing `shouldBe` ["1", "2", "3", "4", "5"]
    it "never signs out the session making the request" $
      ended "2" (Just $ session (Just 1) 1) `shouldBe` ["1"]
  where
    deviceUuid = uuid 1
    device = mkLoginDevice 3
    noHeaders = DeviceHeaders Nothing Nothing Nothing Nothing

minute :: Int -> UTCTime
minute minutes = addUTCTime (fromIntegral minutes * 60) (read "2026-12-16 09:00:00 UTC")

session :: Maybe Int -> Int -> RegistrationToken
session mbDeviceId minutes =
  RegistrationToken
    { id = Id $ show minutes,
      token = show minutes,
      personId = Id "person",
      createdAt = minute minutes,
      enabled = True,
      deviceId = uuid <$> mbDeviceId,
      deviceName = Nothing,
      userAgent = Just chromeWindows,
      isOtpSession = False,
      selectedFleetIds = Nothing,
      previous = Nothing
    }

-- | A distinct device id per number.
uuid :: Int -> UUID
uuid n = read $ "3f9c1b2e-0000-4000-8000-00000000000" <> show n

chromeWindows :: Text
chromeWindows = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36"
