-- | driver-app -> rider-app client for the shared-cab internal API (/internal/sharedCab/*). Every call maps the rider app's
-- APIError envelope onto BapProxyError, so the driver app surfaces the rider app's errorCode and HTTP status unchanged.
module SharedLogic.SharedCab.RiderClient
  ( NearbyStandDemand (..),
    getSharedCabNearbyDemand,
    getSharedCabSession,
    riderClientTimeoutMs,
    prepareRiderClientHttpManager,
  )
where

import qualified Data.HashMap.Strict as HM
import Domain.Types.SharedCabSession
import EulerHS.Types (EulerClient, client)
import qualified EulerHS.Types as ET
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Utils.Common hiding (Error)
import Kernel.Utils.Monitoring.Prometheus.Servant (SanitizedUrl)
import qualified Kernel.Utils.Servant.Client as EC
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Http
import Servant hiding (throwError)
import Tools.Error (BapProxyError (..))

type BAPFlow m r =
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  )

type InternalAPI api = "internal" :> "sharedCab" :> api

type TokenHeader = Header "token" Text

data NearbyStandDemand = NearbyStandDemand
  { stopCode :: Text,
    lat :: Double,
    lon :: Double,
    searching :: Int
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

type NearbyDemandAPI =
  InternalAPI
    ( "nearbyDemand"
        :> QueryParam' '[Required, Strict] "agencyId" Text
        :> QueryParam' '[Required, Strict] "lat" Double
        :> QueryParam' '[Required, Strict] "lon" Double
        :> QueryParam "vehicleNumber" Text
        :> QueryParam "routeCodes" Text
        :> TokenHeader
        :> Get '[JSON] [NearbyStandDemand]
    )

-- | Parameterised on the response so the reconciler can probe the same endpoint without decoding the session. agencyId names the
-- rider-app merchant to ask for the plate's run if rider-app lost the session. rideId names a shared-route run: rider-app then
-- answers with the bookings placed on that ride, which have no plate session.
type SessionAPI res =
  InternalAPI
    ( "session"
        :> QueryParam' '[Required, Strict] "driverId" Text
        :> QueryParam' '[Required, Strict] "vehicleNumber" Text
        :> QueryParam' '[Required, Strict] "agencyId" Text
        :> QueryParam "rideId" Text
        :> TokenHeader
        :> Get '[JSON] res
    )

-- | The driver's verbs on one seat of their run, as the rider platform's booking-operation endpoint takes them: the
-- booking is the seat's (a ticket booking for the shared cab, a ride booking for the corporate shuttle).
data SharedCabBookingOperation = BOARDED_WITHOUT_CODE | BOARDED_WITH_OTP | NO_SHOW | DROPPED
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

data SharedCabBookingOperationReq = SharedCabBookingOperationReq
  { operation :: SharedCabBookingOperation,
    vehicleNumber :: Text,
    otp :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON)

type BookingOperationAPI =
  InternalAPI
    ( "booking"
        :> Capture "bookingId" Text
        :> "operations"
        :> TokenHeader
        :> ReqBody '[JSON] SharedCabBookingOperationReq
        :> Post '[JSON] SharedCabSession
    )

sessionClient :: Text -> Text -> Text -> Maybe Text -> Maybe Text -> EulerClient (Maybe SharedCabSession)
sessionClient = client (Proxy @(SessionAPI (Maybe SharedCabSession)))

callRider :: (BAPFlow m r, SanitizedUrl api, ToJSON a) => BaseUrl -> Text -> EulerClient a -> Proxy api -> m a
callRider internalUrl desc eulerClient api = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @BapProxyError) (Just (ET.ManagerSelector riderClientManagerKey)) (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl eulerClient desc api

-- | Every driver action waits on one call to rider-app: a slow rider-app fails it in 5 s instead of the default client timeout.
riderClientTimeoutMs :: Int
riderClientTimeoutMs = 5000

riderClientManagerKey :: Text
riderClientManagerKey = "shared-cab-rider-client"

prepareRiderClientHttpManager :: HM.HashMap Text Http.ManagerSettings
prepareRiderClientHttpManager =
  HM.singleton riderClientManagerKey $ Http.tlsManagerSettings {Http.managerResponseTimeout = Http.responseTimeoutMicro (riderClientTimeoutMs * 1000)}

getSharedCabNearbyDemand :: BAPFlow m r => Text -> BaseUrl -> Text -> Double -> Double -> Text -> Maybe Text -> m [NearbyStandDemand]
getSharedCabNearbyDemand apiKey internalUrl agencyId latitude longitude vehicleNumber mbRouteCodes =
  callRider internalUrl "GetSharedCabNearbyDemand" (client (Proxy @NearbyDemandAPI) agencyId latitude longitude (Just vehicleNumber) mbRouteCodes (Just apiKey)) (Proxy @NearbyDemandAPI)

-- | No live session arrives as SHARED_CAB_SESSION_NOT_FOUND in the error body (not a bare status); every other error re-throws verbatim.
getSharedCabSession :: BAPFlow m r => Text -> BaseUrl -> Text -> Text -> Text -> Maybe Text -> m (Maybe SharedCabSession)
getSharedCabSession apiKey internalUrl driverId vehicleNumber agencyId mbRideId = do
  callRider internalUrl "GetSharedCabSession" (sessionClient driverId vehicleNumber agencyId mbRideId (Just apiKey)) (Proxy @(SessionAPI (Maybe SharedCabSession)))
    `catch` \case
      BapProxyResponseError _ code _ _ | code == sessionNotFoundErrorCode -> pure Nothing
      err -> throwError err

-- | One verb on one seat; the rider platform answers with the run's session as it stands after it.
postSharedCabBookingOperation :: BAPFlow m r => Text -> BaseUrl -> Text -> SharedCabBookingOperationReq -> m SharedCabSession
postSharedCabBookingOperation apiKey internalUrl bookingId req =
  callRider internalUrl "PostSharedCabBookingOperation" (client (Proxy @BookingOperationAPI) bookingId (Just apiKey) req) (Proxy @BookingOperationAPI)

sessionNotFoundErrorCode :: Text
sessionNotFoundErrorCode = "SHARED_CAB_SESSION_NOT_FOUND"
