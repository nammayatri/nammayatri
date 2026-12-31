"""
The engine that talks to this server only.

Upstream's engine is written for outside services Mova never chose. Settings, the
edge, the outgoing door and the firewall already close them (docs/outgoing.md);
these patches make the program itself follow the same rules.

  1. nothing is announced to a messaging service at sign-in
  2. the unused services' routes and code are gone: phone calls, message
     translation, marketing, delivery reports, document checks, chat alerts
  3. one function makes every HTTP call of the engine, and it refuses any
     address that is not this machine
  4. a notification carries its type, and nothing about the ride
  5. a log line keeps to docs/logs.md: the method, the path, the status

3, 4 and 5 are in shared-kernel, which stack used to fetch by itself: the
workflow now clones it to <source-root>/shared-kernel and
prepare-stack-yaml.py makes it a project package, or no patch could reach it.

THE SETTINGS RECORD (AppCfg) IS LEFT WHOLE, ON PURPOSE. Dhall refuses a file
with a field the program does not know, so removing one there would tie the
image to a new settings file and make a rollback fail at start. AppEnv, what the
running program can read, loses them.

Three forms, all strict:
  PATCHES  (path, line, old, new, note)          old is found exactly once
  CUTS     (path, first, last, new, note)        from `first` up to, and not
           including, `last` (None: end of file); each found exactly once
  DELETED  whole files; no kept file may still import them (checked)
"""

BACKEND = "Backend"
R = f"{BACKEND}/app/rider-platform/rider-app/Main/src"
D = f"{BACKEND}/app/provider-platform/dynamic-offer-driver-app/Main/src"
LIB = f"{BACKEND}/lib/beckn-services/src"
K = "shared-kernel/lib/mobility-core/src/Kernel"

DISPATCH = f"{D}/SharedLogic/Allocator/Jobs/SendSearchRequestToDrivers.hs"
DISPATCH_SEND = (f"{D}/SharedLogic/Allocator/Jobs/SendSearchRequestToDrivers"
                 "/Handle/Internal/SendSearchRequestToDrivers.hs")

DELETED = [
    # rider: calls, translation, marketing, delivery reports, messaging opt-in
    f"{R}/API/UI/Call.hs",
    f"{R}/API/UI/GoogleTranslate.hs",
    f"{R}/API/UI/Whatsapp.hs",
    f"{R}/API/UI/Webengage/InfoBIPWebhook.hs",
    f"{R}/API/UI/Webengage/Webengage.hs",
    f"{R}/Domain/Action/UI/Call.hs",
    f"{R}/Domain/Action/UI/Whatsapp.hs",
    f"{R}/Domain/Action/UI/Webengage/InfoBIPWebhook.hs",
    f"{R}/Domain/Action/UI/Webengage/Webengage.hs",
    f"{R}/Tools/Whatsapp.hs",
    f"{R}/Domain/Types/CallStatus.hs",
    f"{R}/Domain/Types/Webengage.hs",
    f"{R}/Storage/Queries/CallStatus.hs",
    f"{R}/Storage/Queries/Webengage.hs",
    f"{R}/Storage/Tabular/CallStatus.hs",
    f"{R}/Storage/Tabular/Webengage.hs",
    # driver: calls, messaging opt-in, document checks. Its CallStatus stays:
    # the console's ride page counts calls from it (always 0 here).
    f"{D}/API/UI/Call.hs",
    f"{D}/API/UI/Whatsapp.hs",
    f"{D}/Domain/Action/UI/Call.hs",
    f"{D}/Domain/Action/UI/Whatsapp.hs",
    f"{D}/Domain/Action/UI/DriverOnboarding/DriverLicense.hs",
    f"{D}/Domain/Action/UI/DriverOnboarding/IdfyWebhook.hs",
    f"{D}/Domain/Action/UI/DriverOnboarding/VehicleRegistrationCertificate.hs",
    f"{D}/SharedLogic/DriverOnboarding.hs",
    f"{D}/Tools/Whatsapp.hs",
    # the document checker's client. Types/IdfyConfig.hs stays: AppCfg reads it.
    f"{LIB}/Idfy/Auth.hs",
    f"{LIB}/Idfy/External/Flow.hs",
    f"{LIB}/Idfy/Flow.hs",
    f"{LIB}/Idfy/Types.hs",
    f"{LIB}/Idfy/Types/Error.hs",
    f"{LIB}/Idfy/Types/Request.hs",
    f"{LIB}/Idfy/Types/Response.hs",
    f"{LIB}/Idfy/WebhookHandler.hs",
]

# Packages that import the files above and are not built (no stack target).
NOT_BUILT = [f"{BACKEND}/app/mocks/idfy"]

_TRANSLATE_TYPE = '''module SharedLogic.GoogleTranslate
  ( CacheTranslationConfig (..),
  )
where

import Kernel.Prelude (Generic)
import Kernel.Utils.Common (Seconds)
import Kernel.Utils.Dhall (FromDhall)

-- | Mova: only the shape of a setting. The settings file still has the field,
-- and nothing translates anything here.
newtype CacheTranslationConfig = CacheTranslationConfig
  { expTranslationTime :: Seconds
  }
  deriving (Generic, FromDhall)
'''

CUTS = [
    # ── 1. sign-in ──────────────────────────────────────────────────────────
    (
        f"{R}/Domain/Action/UI/Registration.hs",
        "  unless (decPerson.whatsappNotificationEnrollStatus ==",
        "  return $ AuthVerifyRes token personAPIEntity",
        "  -- Mova: nothing is announced to a messaging service here.\n",
        "rider: sign-in calls nobody",
    ),
    (
        f"{R}/Domain/Action/UI/Registration.hs",
        "callWhatsappOptApi ::",
        "getRegistrationTokenE ::",
        "",
        "rider: the call itself",
    ),
    (
        f"{D}/Domain/Action/UI/Registration.hs",
        "  unless (decPerson.whatsappNotificationEnrollStatus ==",
        "  let personAPIEntity = SP.makePersonAPIEntity decPerson",
        "  -- Mova: nothing is announced to a messaging service here.\n",
        "driver: sign-in calls nobody",
    ),
    (
        f"{D}/Domain/Action/UI/Registration.hs",
        "callWhatsappOptApi ::",
        "checkRegistrationTokenExists ::",
        "",
        "driver: the call itself",
    ),
    # ── 2. unused services ──────────────────────────────────────────────────
    (
        f"{R}/SharedLogic/GoogleTranslate.hs",
        "module SharedLogic.GoogleTranslate",
        None,
        _TRANSLATE_TYPE,
        "rider: translation gone, its setting's shape stays",
    ),
    (
        f"{D}/SharedLogic/GoogleTranslate.hs",
        "module SharedLogic.GoogleTranslate",
        None,
        _TRANSLATE_TYPE,
        "driver: same",
    ),
    # The names of the places went out to be translated when a driver had
    # another language than English, inside the job that offers him the ride:
    # a refused call there would have left the passenger without a driver.
    (
        DISPATCH_SEND,
        "buildTranslatedSearchReqLocation ::",
        None,
        "",
        "driver: a ride request is offered as it is, never translated",
    ),
    (
        f"{D}/API/UI/DriverOnboarding.hs",
        '  "driver" :> "register"',
        '"driver" :> "referral"',
        "  ",
        "driver: the document-check routes",
    ),
    (
        f"{D}/API/UI/DriverOnboarding.hs",
        "  ( verifyDL\n",
        "addReferral\n    :<|> getDocs",
        "  ",
        "driver: their handlers",
    ),
    (
        f"{D}/API/UI/DriverOnboarding.hs",
        "verifyDL :: Id DP.Person",
        "addReferral :: Id DP.Person",
        "",
        "driver: their functions",
    ),
    (
        f"{D}/Domain/Action/UI/DriverOnboarding/Image.hs",
        "data ImageValidateRequest = ImageValidateRequest",
        "data GetDocsResponse = GetDocsResponse",
        "",
        "driver: sending an image to be checked, the types",
    ),
    (
        f"{D}/Domain/Action/UI/DriverOnboarding/Image.hs",
        "createPath ::",
        "-- FIXME: Temporary API will move to dashboard later",
        "",
        "driver: sending an image to be checked",
    ),
    (
        f"{D}/Domain/Action/Dashboard/Driver/Registration.hs",
        "mapImageType :: Common.DocumentType",
        None,
        "",
        "driver: the office's document checks",
    ),
    (
        f"{D}/API/Dashboard/Driver/Registration.hs",
        "uploadDocument :: ShortId",
        None,
        "",
        "driver: the office's document checks, handlers",
    ),
    # ── 4. notifications ────────────────────────────────────────────────────
    (
        f"{K}/External/FCM/Flow.hs",
        "createApnsConfig :: FCMData a",
        "createAndroidNotification :: FCMNotificationTitle",
        "",
        "kernel: the copy of the notification made for iPhones",
    ),
]

PATCHES = [
    # ── 1. sign-in ──────────────────────────────────────────────────────────
    (
        f"{R}/Domain/Action/UI/Registration.hs",
        66,
        "import qualified Tools.SMS as Sms\nimport Tools.Whatsapp\n",
        "import qualified Tools.SMS as Sms\n",
        "rider: import",
    ),
    (
        f"{D}/Domain/Action/UI/Registration.hs",
        62,
        "import Tools.SMS as Sms hiding (Success)\nimport Tools.Whatsapp as Whatsapp\n",
        "import Tools.SMS as Sms hiding (Success)\n",
        "driver: import",
    ),
    # ── 2. unused services: rider ───────────────────────────────────────────
    (f"{R}/API/UI.hs", 22, "import qualified API.UI.Call as Call\n", "", "rider: import"),
    (f"{R}/API/UI.hs", 29, "import qualified API.UI.GoogleTranslate as GoogleTranslateProxy\n", "", "rider: import"),
    (
        f"{R}/API/UI.hs",
        41,
        "import qualified API.UI.Webengage.InfoBIPWebhook as InfoBIPWebhook\n"
        "import qualified API.UI.Webengage.Webengage as Webengage\n"
        "import qualified API.UI.Whatsapp as Whatsapp\n",
        "",
        "rider: imports",
    ),
    (f"{R}/API/UI.hs", 60, "           :<|> Call.API\n", "", "rider: route"),
    (f"{R}/API/UI.hs", 67, "           :<|> GoogleTranslateProxy.API\n", "", "rider: route"),
    (
        f"{R}/API/UI.hs",
        70,
        "           :<|> Webengage.API\n"
        "           :<|> InfoBIPWebhook.API\n"
        "           :<|> Frontend.API\n"
        "           :<|> Whatsapp.API\n",
        "           :<|> Frontend.API\n",
        "rider: routes",
    ),
    (f"{R}/API/UI.hs", 87, "    :<|> Call.handler\n", "", "rider: handler"),
    (f"{R}/API/UI.hs", 94, "    :<|> GoogleTranslateProxy.handler\n", "", "rider: handler"),
    (
        f"{R}/API/UI.hs",
        97,
        "    :<|> Webengage.handler\n"
        "    :<|> InfoBIPWebhook.handler\n"
        "    :<|> Frontend.handler\n"
        "    :<|> Whatsapp.handler\n",
        "    :<|> Frontend.handler\n",
        "rider: handlers",
    ),
    (
        f"{R}/API/UI/Search.hs",
        33,
        "import qualified Data.Text as T\n",
        "",
        "rider: import",
    ),
    (
        f"{R}/API/UI/Search.hs",
        39,
        "import qualified Kernel.External.Slack.Flow as SF\n"
        "import Kernel.External.Slack.Types (SlackConfig)\n",
        "",
        "rider: imports",
    ),
    (
        f"{R}/API/UI/Search.hs",
        209,
        "    HasFlowEnv m r '[\"slackCfg\" ::: SlackConfig],\n"
        "    HasFlowEnv m r '[\"searchRateLimitOptions\" ::: APIRateLimitOptions],\n"
        "    HasFlowEnv m r '[\"searchLimitExceedNotificationTemplate\" ::: Text],\n",
        "    HasFlowEnv m r '[\"searchRateLimitOptions\" ::: APIRateLimitOptions],\n",
        "rider: too many searches, constraints",
    ),
    (
        f"{R}/API/UI/Search.hs",
        220,
        "  unlessM (slidingWindowLimiter key hitsLimit limitResetTimeInSec) $ do\n"
        "    msgTemplate <- asks (.searchLimitExceedNotificationTemplate)\n"
        "    let message = T.replace \"{#cust-id#}\" (getId personId) msgTemplate\n"
        "    _ <- SF.postMessage message\n"
        "    throwError $ HitsLimitError limitResetTimeInSec\n",
        "  unlessM (slidingWindowLimiter key hitsLimit limitResetTimeInSec) $\n"
        "    throwError $ HitsLimitError limitResetTimeInSec\n",
        "rider: too many searches are refused, and nobody is messaged",
    ),
    (
        f"{R}/Environment.hs",
        108,
        "  { smsCfg :: SmsConfig,\n"
        "    infoBIPCfg :: InfoBIPConfig,\n"
        "    webengageCfg :: WebengageConfig,\n",
        "  { smsCfg :: SmsConfig,\n",
        "rider: the running program does not hold them",
    ),
    (
        f"{R}/Environment.hs",
        115,
        "    searchRequestExpiry :: Maybe Seconds,\n"
        "    exotelCfg :: Maybe ExotelCfg,\n"
        "    coreVersion :: Text,\n"
        "    loggerConfig :: LoggerConfig,\n"
        "    googleTranslateUrl :: BaseUrl,\n"
        "    googleTranslateKey :: Text,\n"
        "    graceTerminationPeriod :: Seconds,\n",
        "    searchRequestExpiry :: Maybe Seconds,\n"
        "    coreVersion :: Text,\n"
        "    loggerConfig :: LoggerConfig,\n"
        "    graceTerminationPeriod :: Seconds,\n",
        "rider: same",
    ),
    # ── 2. unused services: driver ──────────────────────────────────────────
    (f"{D}/API/UI.hs", 21, "import qualified API.UI.Call as Call\n", "", "driver: import"),
    (f"{D}/API/UI.hs", 35, "import qualified API.UI.Whatsapp as Whatsapp\n", "", "driver: import"),
    (f"{D}/API/UI.hs", 55, "           :<|> Call.API\n", "", "driver: route"),
    (f"{D}/API/UI.hs", 57, "           :<|> Whatsapp.API\n", "", "driver: route"),
    (f"{D}/API/UI.hs", 75, "    :<|> Call.handler\n", "", "driver: handler"),
    (f"{D}/API/UI.hs", 77, "    :<|> Whatsapp.handler\n", "", "driver: handler"),
    (
        f"{D}/API.hs",
        20,
        "-- import Domain.Action.UI.DriverOnboarding.DriverLicense as DriverOnboarding\n"
        "-- import Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DriverOnboarding\n\n",
        "",
        "driver: two dead lines",
    ),
    (
        f"{D}/API.hs",
        25,
        "import Domain.Action.UI.DriverOnboarding.IdfyWebhook as DriverOnboarding\n",
        "",
        "driver: import",
    ),
    (f"{D}/API.hs", 28, "import qualified Idfy.Flow as Idfy\n", "", "driver: import"),
    (f"{D}/API.hs", 43, "    :<|> Idfy.IdfyWebhookAPI\n", "", "driver: route"),
    (
        f"{D}/API.hs",
        53,
        "    :<|> Idfy.idfyWebhookHandler DriverOnboarding.onVerify\n",
        "",
        "driver: handler",
    ),
    (f"{D}/App.hs", 23, "import Idfy.Auth\n", "", "driver: import"),
    (
        f"{D}/App.hs",
        79,
        "                (Nothing,) <$> mkS3MbManager flowRt appEnv appCfg.s3Config,\n"
        "                Just (Just 20000, prepareIdfyHttpManager 20000)\n",
        "                (Nothing,) <$> mkS3MbManager flowRt appEnv appCfg.s3Config\n",
        "driver: no connection kept for the document checker",
    ),
    (
        f"{D}/Environment.hs",
        142,
        "    driverOnboardingConfigs :: DriverOnboardingConfigs,\n"
        "    slackCfg :: SlackConfig,\n"
        "    apiRateLimitOptions :: APIRateLimitOptions,\n"
        "    googleTranslateUrl :: BaseUrl,\n"
        "    googleTranslateKey :: Text,\n"
        "    bppMetrics :: BPPMetricsContainer,\n",
        "    driverOnboardingConfigs :: DriverOnboardingConfigs,\n"
        "    apiRateLimitOptions :: APIRateLimitOptions,\n"
        "    bppMetrics :: BPPMetricsContainer,\n",
        "driver: the running program does not hold them",
    ),
    (
        f"{D}/Environment.hs",
        149,
        "    driverQuoteExpirationSeconds :: NominalDiffTime,\n"
        "    driverUnlockDelay :: Seconds,\n"
        "    idfyCfg :: Idfy.IdfyConfig,\n",
        "    driverQuoteExpirationSeconds :: NominalDiffTime,\n"
        "    driverUnlockDelay :: Seconds,\n",
        "driver: same",
    ),
    (DISPATCH, 31, "import SharedLogic.GoogleTranslate (TranslateFlow)\n", "", "driver: import"),
    (
        DISPATCH,
        37,
        "sendSearchRequestToDrivers ::\n  ( EncFlow m r,\n    TranslateFlow m r,\n",
        "sendSearchRequestToDrivers ::\n  ( EncFlow m r,\n",
        "driver: constraint",
    ),
    (
        DISPATCH,
        59,
        "sendSearchRequestToDrivers' ::\n  ( EncFlow m r,\n    TranslateFlow m r,\n",
        "sendSearchRequestToDrivers' ::\n  ( EncFlow m r,\n",
        "driver: constraint",
    ),
    (DISPATCH_SEND, 20, "import qualified Data.Map as M\n", "", "driver: import"),
    (
        DISPATCH_SEND,
        24,
        "import qualified Domain.Types.SearchRequest.SearchReqLocation as DLoc\n",
        "",
        "driver: import",
    ),
    (
        DISPATCH_SEND,
        28,
        "import qualified Kernel.Storage.Hedis as Redis\nimport Kernel.Types.Common\n",
        "import qualified Kernel.Storage.Hedis as Redis\n"
        "import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)\n"
        "import Kernel.Types.Common\n",
        "driver: import",
    ),
    (DISPATCH_SEND, 36, "import SharedLogic.GoogleTranslate\n", "", "driver: import"),
    (DISPATCH_SEND, 40, "import Tools.Maps as Maps\n", "", "driver: import"),
    (
        DISPATCH_SEND,
        43,
        "type LanguageDictionary = M.Map Maps.Language DSearchReq.SearchRequest\n\n",
        "",
        "driver: type",
    ),
    (
        DISPATCH_SEND,
        46,
        "  ( Log m,\n    EsqDBFlow m r,\n    TranslateFlow m r,\n",
        "  ( Log m,\n    EsqDBFlow m r,\n    CoreMetrics m,\n",
        "driver: constraint",
    ),
    (
        DISPATCH_SEND,
        65,
        "  languageDictionary <- foldM (addLanguageToDictionary searchReq) M.empty driverPool\n",
        "",
        "driver: no dictionary",
    ),
    (
        DISPATCH_SEND,
        77,
        "    let language = fromMaybe Maps.ENGLISH dPoolRes.driverPoolResult.language\n"
        "    let translatedSearchReq = fromMaybe searchReq $ M.lookup language languageDictionary\n"
        "    let entityData = makeSearchRequestForDriverAPIEntity sReqFD translatedSearchReq dPoolRes.rideRequestPopupDelayDuration\n",
        "    let entityData = makeSearchRequestForDriverAPIEntity sReqFD searchReq dPoolRes.rideRequestPopupDelayDuration\n",
        "driver: the request as it is",
    ),
    (
        f"{D}/API/UI/DriverOnboarding.hs",
        17,
        "import qualified Domain.Action.UI.DriverOnboarding.DriverLicense as DriverOnboarding\n",
        "",
        "driver: import",
    ),
    (
        f"{D}/API/UI/DriverOnboarding.hs",
        20,
        "import qualified Domain.Action.UI.DriverOnboarding.Status as DriverOnboarding\n"
        "import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DriverOnboarding\n",
        "",
        "driver: imports",
    ),
    (f"{D}/API/UI/DriverOnboarding.hs", 25, "import Kernel.ServantMultipart\n", "", "driver: import"),
    (
        f"{D}/Domain/Action/UI/DriverOnboarding/Image.hs",
        20,
        "import qualified Data.ByteString as BS\n",
        "",
        "driver: import",
    ),
    (
        f"{D}/Domain/Action/UI/DriverOnboarding/Image.hs",
        21,
        "import Data.Text as T hiding (length)\n"
        "import Data.Time.Format.ISO8601\n"
        "import Domain.Types.DriverOnboarding.Error\n",
        "import qualified Data.Text as T\n",
        "driver: imports",
    ),
    (
        f"{D}/Domain/Action/UI/DriverOnboarding/Image.hs",
        28,
        "import qualified EulerHS.Language as L\n"
        "import EulerHS.Types (base64Encode)\n"
        "import qualified Idfy.Flow as Idfy\n"
        "import Kernel.External.Encryption (decrypt, getDbHash)\n",
        "import Kernel.External.Encryption (getDbHash)\n",
        "driver: imports",
    ),
    (
        f"{D}/Domain/Action/UI/DriverOnboarding/Image.hs",
        33,
        "import Kernel.Storage.Esqueleto hiding (isNothing)\nimport Kernel.Types.Common\n",
        "import Kernel.Storage.Esqueleto.Transactionable (runInReplica)\n",
        "driver: imports",
    ),
    (
        f"{D}/Domain/Action/UI/DriverOnboarding/Image.hs",
        38,
        "import Servant.Multipart\n"
        "import SharedLogic.DriverOnboarding\n"
        "import qualified Storage.CachedQueries.Merchant as CQM\n",
        "",
        "driver: imports",
    ),
    (
        f"{D}/Domain/Action/Dashboard/Driver/Registration.hs",
        17,
        "    getDocument,\n    uploadDocument,\n    registerDL,\n    registerRC,\n",
        "    getDocument,\n",
        "driver: the office's document checks, exports",
    ),
    (
        f"{D}/Domain/Action/Dashboard/Driver/Registration.hs",
        26,
        "import Domain.Action.UI.DriverOnboarding.DriverLicense\n",
        "",
        "driver: import",
    ),
    (
        f"{D}/Domain/Action/Dashboard/Driver/Registration.hs",
        28,
        "import Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate\n",
        "",
        "driver: import",
    ),
    (
        f"{D}/Domain/Action/Dashboard/Driver/Registration.hs",
        30,
        "import qualified Domain.Types.DriverOnboarding.Image as Domain\n",
        "",
        "driver: import",
    ),
    (
        f"{D}/Domain/Action/Dashboard/Driver/Registration.hs",
        35,
        "import Kernel.Types.APISuccess (APISuccess)\n",
        "",
        "driver: import",
    ),
    (
        f"{D}/API/Dashboard/Driver/Registration.hs",
        22,
        "import Kernel.Types.APISuccess (APISuccess)\n",
        "",
        "driver: import",
    ),
    (
        f"{D}/API/Dashboard/Driver/Registration.hs",
        30,
        "    :<|> Common.UploadDocumentAPI\n"
        "    :<|> Common.RegisterDLAPI\n"
        "    :<|> Common.RegisterRCAPI\n",
        "",
        "driver: the office's document checks, routes",
    ),
    (
        f"{D}/API/Dashboard/Driver/Registration.hs",
        38,
        "    :<|> uploadDocument merchantId\n"
        "    :<|> registerDL merchantId\n"
        "    :<|> registerRC merchantId\n",
        "",
        "driver: the office's document checks, handlers",
    ),
    # ── 3. this machine, or nothing ─────────────────────────────────────────
    (
        f"{K}/Utils/Servant/Client.hs",
        20,
        "module Kernel.Utils.Servant.Client where\n\nimport qualified Data.Aeson as A\n",
        "module Kernel.Utils.Servant.Client where\n\n"
        "import qualified Control.Exception as Exception\n"
        "import qualified Data.Aeson as A\n",
        "kernel: import",
    ),
    (
        f"{K}/Utils/Servant/Client.hs",
        88,
        """-- Why do we call L.callAPI' (Just "default") instead of L.callAPI' Nothing?
callAPI' ::
  Maybe ET.ManagerSelector ->
  CallAPI' m res (Either ClientError res)
callAPI' mbManagerSelector baseUrl eulerClient desc =
  withLogTag "callAPI" $ do
""",
        """-- | Mova: the engine calls the programs of its own server, and nobody else.
-- Every HTTP call of the engine passes by callAPI' below, whatever the settings
-- or the database say. Two do not: the phone-number keys (Encryption.hs, an
-- address of this server) and Google's sign-in for notifications (JWT.hs).
isThisServer :: BaseUrl -> Bool
isThisServer url = baseUrlHost url == "localhost" || baseUrlHost url == "127.0.0.1"

outsideRefused :: String
outsideRefused = "movin: outside address refused"

-- Why do we call L.callAPI' (Just "default") instead of L.callAPI' Nothing?
callAPI' ::
  Maybe ET.ManagerSelector ->
  CallAPI' m res (Either ClientError res)
callAPI' mbManagerSelector baseUrl eulerClient desc
  | not (isThisServer baseUrl) = do
    logError $ fromString outsideRefused <> " " <> show (baseUrlHost baseUrl)
    return . Left . ConnectionError . Exception.toException $ Exception.ErrorCall outsideRefused
  | otherwise = withLogTag "callAPI" $ do
""",
        "kernel: an address that is not this machine is refused",
    ),
    # ── 4. notifications ────────────────────────────────────────────────────
    (
        f"{K}/External/FCM/Flow.hs",
        61,
        """  def{fcmToken = Just recipientId,
      fcmAndroid = Just androidCfg,
      fcmApns = Just apnsCfg
     }
  where
    androidCfg = createAndroidConfig msgData priority
    apnsCfg = createApnsConfig msgData
""",
        """  def{fcmToken = Just recipientId,
      fcmAndroid = Just androidCfg
     }
  where
    androidCfg = createAndroidConfig msgData priority
""",
        "kernel: one copy of the notification, not two",
    ),
    (
        f"{K}/External/FCM/Types.hs",
        31,
        "import Kernel.Utils.Text (decodeFromText, encodeToText)\n",
        "import Kernel.Utils.Text (decodeFromText)\n",
        "kernel: import",
    ),
    (
        f"{K}/External/FCM/Types.hs",
        338,
        """      [ "notification_type" .= fcmNotificationType,
        "show_notification" .= fcmShowNotification,
        "entity_type" .= fcmEntityType,
        "entity_ids" .= fcmEntityIds,
        "entity_data" .= encodeToText fcmEntityData,
        "notification_json" .= encodeToText fcmNotificationJSON
      ]
""",
        """      [ -- Mova: the type and nothing else. The app draws its own words from it
        -- and reads no other field; the ride stays on this server.
        "notification_type" .= fcmNotificationType
      ]
""",
        "kernel: a notification carries its type",
    ),
    # ── 5. logs ─────────────────────────────────────────────────────────────
    (
        f"{K}/Utils/App.hs",
        38,
        "import qualified Data.CaseInsensitive as CI\n",
        "",
        "kernel: import",
    ),
    (
        f"{K}/Utils/App.hs",
        59,
        """data RequestInfo = RequestInfo
  { requestMethod :: Method,
    rawPathInfo :: ByteString,
    rawQueryString :: ByteString,
    requestHeaders :: RequestHeaders
  }
  deriving (Show)

data ResponseInfo = ResponseInfo
  { statusCode :: Int,
    statusMessage :: Text,
    headers :: [(Text, Text)]
  }
  deriving (Show)
""",
        """-- Mova: the method and the path (docs/logs.md).
data RequestInfo = RequestInfo
  { requestMethod :: Method,
    rawPathInfo :: ByteString
  }
  deriving (Show)

data ResponseInfo = ResponseInfo
  { statusCode :: Int,
    statusMessage :: Text
  }
  deriving (Show)
""",
        "kernel: what a request leaves in the log",
    ),
    (
        f"{K}/Utils/App.hs",
        145,
        """      let (status, headers, _) = responseToStream resp
          code = HTTP.statusCode status
          decodeHeader = bimap (decodeUtf8 . CI.original) decodeUtf8
          respInfo =
            ResponseInfo
              { statusCode = code,
                statusMessage = decodeUtf8 $ HTTP.statusMessage status,
                headers = decodeHeader <$> headers
              }
""",
        """      let (status, _, _) = responseToStream resp
          code = HTTP.statusCode status
          respInfo =
            ResponseInfo
              { statusCode = code,
                statusMessage = decodeUtf8 $ HTTP.statusMessage status
              }
""",
        "kernel: and its answer",
    ),
    (
        f"{K}/Types/Error.hs",
        51,
        """    InvalidToken token -> Just $ "Invalid token: " <> token
""",
        """    InvalidToken _ -> Just "Invalid token"
""",
        "kernel: the short form of the session error",
    ),
]


STAMP = ".mova-closed-engine"


def _module(path):
    """Backend/.../src/API/UI/Call.hs -> API.UI.Call"""
    return path.split("/src/", 1)[1][: -len(".hs")].replace("/", ".")


def apply(root, fail):
    """All of it or none of it: every site is checked before a file is written."""
    import re

    stamp = root / STAMP
    if stamp.is_file():
        print("  = the closed engine  (already applied)")
        return

    texts = {}

    def read(rel):
        if rel not in texts:
            if not (root / rel).is_file():
                fail(f"missing file: {rel}\n  The source is not the pinned one, or "
                     "shared-kernel was not cloned beside Backend/.")
            texts[rel] = (root / rel).read_text(encoding="utf-8")
        return texts[rel]

    def once(rel, what):
        n = read(rel).count(what)
        if n != 1:
            fail(f"{rel}: {n} occurrences, expected exactly 1, of:\n  {what}")
        return texts[rel].index(what)

    gone = set(DELETED)
    for rel, *_ in PATCHES + CUTS:
        if rel in gone:
            fail(f"{rel} is both edited and deleted")
    for rel in DELETED:
        if not (root / rel).is_file():
            fail(f"to delete, and not there: {rel}")

    for rel, first, last, new, note in CUTS:
        a = once(rel, first)
        b = len(texts[rel]) if last is None else once(rel, last)
        if a >= b:
            fail(f"{rel}: the end of the cut comes before its start ({note})")
        texts[rel] = texts[rel][:a] + new + texts[rel][b:]
        print(f"  - {rel}  {note}")

    for rel, line, old, new, note in PATCHES:
        a = once(rel, old)
        texts[rel] = texts[rel].replace(old, new)
        print(f"  + {rel}  {note}")

    # Nobody left behind may import a file that goes.
    # Both apps name their files alike, so a module is looked for in its own tree.
    def tree(rel):
        return R if rel.startswith(R) else D
    modules = {(t, _module(rel)) for rel in DELETED
               for t in ((R, D) if rel.startswith(LIB) else (tree(rel),))}
    kept = {f for base in (R, D, LIB, D.replace("/Main/", "/Allocator/"))
            for f in (root / base).rglob("*.hs")}
    for f in sorted(kept):
        rel = f.relative_to(root).as_posix()
        if rel in gone:
            continue
        text = texts.get(rel) or f.read_text(encoding="utf-8")
        for m in re.findall(r"^import +(?:qualified +)?([\w.]+)", text, re.M):
            if (tree(rel), m) in modules:
                fail(f"{rel} still imports {m}, which is deleted")

    for rel, text in texts.items():
        (root / rel).write_text(text.rstrip("\n") + "\n", encoding="utf-8")
    for rel in DELETED:
        (root / rel).unlink()
        print(f"  x {rel}")
    stamp.write_text("applied\n", encoding="utf-8")
    print(f"\nClosed engine: {len(PATCHES)} edits, {len(CUTS)} cuts, "
          f"{len(DELETED)} files deleted")
