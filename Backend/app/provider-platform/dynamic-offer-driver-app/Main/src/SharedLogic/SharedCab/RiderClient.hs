{-# LANGUAGE TypeApplications #-}

-- | driver-app -> rider-app client for the shared-cab internal API (/internal/sharedCab/*). Every call maps the rider app's
-- APIError envelope onto BapProxyError, so the driver app surfaces the rider app's errorCode and HTTP status unchanged.
module SharedLogic.SharedCab.RiderClient
  ( BAPDemandReq (..),
    getSharedCabRouteData,
    postSharedCabRoutesDemand,
    NearbyStandDemand (..),
    getSharedCabNearbyDemand,
    getSharedCabSession,
    RiderCallNumberResp (..),
    getRiderCallNumber,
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

data BAPDemandReq = BAPDemandReq
  { agencyId :: Text,
    routeCodes :: [Text]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON)

type InternalAPI api = "internal" :> "sharedCab" :> api

type TokenHeader = Header "token" Text

type RouteDataAPI =
  InternalAPI
    ( "routes"
        :> "data"
        :> QueryParam' '[Required, Strict] "agencyId" Text
        :> TokenHeader
        :> Get '[JSON] SharedCabRouteDataResp
    )

type DemandAPI = InternalAPI ("routes" :> "demand" :> TokenHeader :> ReqBody '[JSON] BAPDemandReq :> Post '[JSON] SharedCabDemandResp)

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

newtype RiderCallNumberResp = RiderCallNumberResp {riderNumber :: Text}
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON)

type CallNumberAPI =
  InternalAPI
    ( "booking"
        :> Capture "bookingId" Text
        :> "callNumber"
        :> QueryParam' '[Required, Strict] "driverId" Text
        :> QueryParam' '[Required, Strict] "vehicleNumber" Text
        :> TokenHeader
        :> Get '[JSON] RiderCallNumberResp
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

getSharedCabRouteData :: BAPFlow m r => Text -> BaseUrl -> Text -> m SharedCabRouteDataResp
getSharedCabRouteData apiKey internalUrl agencyId = do
  callRider internalUrl "GetSharedCabRouteData" (client (Proxy @RouteDataAPI) agencyId (Just apiKey)) (Proxy @RouteDataAPI)

postSharedCabRoutesDemand :: BAPFlow m r => Text -> BaseUrl -> BAPDemandReq -> m SharedCabDemandResp
postSharedCabRoutesDemand apiKey internalUrl req = do
  callRider internalUrl "PostSharedCabRoutesDemand" (client (Proxy @DemandAPI) (Just apiKey) req) (Proxy @DemandAPI)

getSharedCabNearbyDemand :: BAPFlow m r => Text -> BaseUrl -> Text -> Double -> Double -> Text -> m [NearbyStandDemand]
getSharedCabNearbyDemand apiKey internalUrl agencyId latitude longitude vehicleNumber =
  callRider internalUrl "GetSharedCabNearbyDemand" (client (Proxy @NearbyDemandAPI) agencyId latitude longitude (Just vehicleNumber) (Just apiKey)) (Proxy @NearbyDemandAPI)

-- | No live session arrives as SHARED_CAB_SESSION_NOT_FOUND in the error body (not a bare status); every other error re-throws verbatim.
getSharedCabSession :: BAPFlow m r => Text -> BaseUrl -> Text -> Text -> Text -> Maybe Text -> m (Maybe SharedCabSession)
getSharedCabSession apiKey internalUrl driverId vehicleNumber agencyId mbRideId = do
  callRider internalUrl "GetSharedCabSession" (sessionClient driverId vehicleNumber agencyId mbRideId (Just apiKey)) (Proxy @(SessionAPI (Maybe SharedCabSession)))
    `catch` \case
      BapProxyResponseError _ code _ _ | code == sessionNotFoundErrorCode -> pure Nothing
      err -> throwError err

sessionNotFoundErrorCode :: Text
sessionNotFoundErrorCode = "SHARED_CAB_SESSION_NOT_FOUND"

-- | The rider's phone for a driver-initiated masked call; rider-app answers only for the driver whose live cab holds the booking.
getRiderCallNumber :: BAPFlow m r => Text -> BaseUrl -> Text -> Text -> Text -> m RiderCallNumberResp
getRiderCallNumber apiKey internalUrl bookingId driverId vehicleNumber =
  callRider internalUrl "GetSharedCabRiderCallNumber" (client (Proxy @CallNumberAPI) bookingId driverId vehicleNumber (Just apiKey)) (Proxy @CallNumberAPI)
