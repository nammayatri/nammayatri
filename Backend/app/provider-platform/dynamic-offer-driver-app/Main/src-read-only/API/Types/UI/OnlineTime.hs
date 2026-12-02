{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.OnlineTime where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data RefreshDriverOnlineTimeReq = RefreshDriverOnlineTimeReq {fromDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime, toDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime, maxGapSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RefreshDriverOnlineTimeResp = RefreshDriverOnlineTimeResp
  { onlineSeconds :: Kernel.Prelude.Int,
    onlineHours :: Kernel.Prelude.Double,
    onRideSeconds :: Kernel.Prelude.Int,
    excludedGapSeconds :: Kernel.Prelude.Int,
    pingCount :: Kernel.Prelude.Int,
    firstPingAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    lastPingAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
