{-# OPTIONS_GHC -Wno-unused-imports #-}

{-# LANGUAGE StandaloneKindSignatures #-}
module API.Types.ProviderPlatform.Management.Endpoints.DriverOnlineTime where
import EulerHS.Prelude hiding (id, state)
import Servant
import Data.OpenApi (ToSchema)
import Servant.Client
import Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Dashboard.Common
import qualified Data.Time
import qualified Kernel.Prelude
import qualified EulerHS.Types
import qualified Data.Singletons.TH



data DriverOnlineTimeItem
    = DriverOnlineTimeItem {driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
                            date :: Data.Time.Day,
                            onlineSeconds :: Kernel.Prelude.Int,
                            onlineHours :: Kernel.Prelude.Double,
                            onRideSeconds :: Kernel.Prelude.Int,
                            excludedGapSeconds :: Kernel.Prelude.Int,
                            pingCount :: Kernel.Prelude.Int,
                            firstPingAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
                            lastPingAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime}
    deriving stock Generic
    deriving anyclass (ToJSON, FromJSON, ToSchema)
data DriverOnlineTimeReq
    = DriverOnlineTimeReq {driverIds :: [Kernel.Types.Id.Id Dashboard.Common.Driver], date :: Kernel.Prelude.Maybe Data.Time.Day, maxGapSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
    deriving stock Generic
    deriving anyclass (ToJSON, FromJSON, ToSchema)
data DriverOnlineTimeResp
    = DriverOnlineTimeResp {results :: [DriverOnlineTimeItem]}
    deriving stock Generic
    deriving anyclass (ToJSON, FromJSON, ToSchema)
data DriverOnlineTimeSingleReq
    = DriverOnlineTimeSingleReq {driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver, date :: Kernel.Prelude.Maybe Data.Time.Day, maxGapSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
    deriving stock Generic
    deriving anyclass (ToJSON, FromJSON, ToSchema)
type API = "driverOnlineTime" :> (PostDriverOnlineTimeDriverOnlineTime :<|> PostDriverOnlineTimeDriverOnlineTimeSingle)
type PostDriverOnlineTimeDriverOnlineTime = "driver" :> ("onlineTime" :> (ReqBody ('[JSON]) DriverOnlineTimeReq :> Post ('[JSON]) DriverOnlineTimeResp))
type PostDriverOnlineTimeDriverOnlineTimeSingle = "driver" :> ("onlineTime" :> ("single" :> (ReqBody ('[JSON]) DriverOnlineTimeSingleReq :> Post ('[JSON]) DriverOnlineTimeItem)))
data DriverOnlineTimeAPIs
    = DriverOnlineTimeAPIs {postDriverOnlineTimeDriverOnlineTime :: (DriverOnlineTimeReq -> EulerHS.Types.EulerClient DriverOnlineTimeResp),
                            postDriverOnlineTimeDriverOnlineTimeSingle :: (DriverOnlineTimeSingleReq -> EulerHS.Types.EulerClient DriverOnlineTimeItem)}
mkDriverOnlineTimeAPIs :: Client EulerHS.Types.EulerClient API -> DriverOnlineTimeAPIs
mkDriverOnlineTimeAPIs driverOnlineTimeClient = (DriverOnlineTimeAPIs {..})
                           where {postDriverOnlineTimeDriverOnlineTime :<|> postDriverOnlineTimeDriverOnlineTimeSingle = driverOnlineTimeClient}
data DriverOnlineTimeUserActionType
    = POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME
    | POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME_SINGLE
    deriving stock (Show, Read, Generic, Eq, Ord)
    deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [(''DriverOnlineTimeUserActionType)])

