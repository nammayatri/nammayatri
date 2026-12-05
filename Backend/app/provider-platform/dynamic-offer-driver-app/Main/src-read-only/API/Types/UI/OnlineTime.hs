{-# OPTIONS_GHC -Wno-unused-imports #-}


module API.Types.UI.OnlineTime where
import EulerHS.Prelude hiding (id)
import Servant
import Tools.Auth
import Data.OpenApi (ToSchema)
import qualified Kernel.Prelude
import qualified Data.Time



data RefreshDriverOnlineTimeReq
    = RefreshDriverOnlineTimeReq {date :: Kernel.Prelude.Maybe Data.Time.Day, maxGapSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
    deriving stock Generic
    deriving anyclass (ToJSON, FromJSON, ToSchema)
data RefreshDriverOnlineTimeResp
    = RefreshDriverOnlineTimeResp {date :: Data.Time.Day,
                                   onlineSeconds :: Kernel.Prelude.Int,
                                   onlineHours :: Kernel.Prelude.Double,
                                   onRideSeconds :: Kernel.Prelude.Int,
                                   excludedGapSeconds :: Kernel.Prelude.Int,
                                   pingCount :: Kernel.Prelude.Int,
                                   firstPingAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
                                   lastPingAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime}
    deriving stock Generic
    deriving anyclass (ToJSON, FromJSON, ToSchema)



