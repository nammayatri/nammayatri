{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DriverRideRequestStats where

import Data.OpenApi (ToSchema)
import qualified Data.Time
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data DriverRideRequestStatsResp = DriverRideRequestStatsResp
  { date :: Data.Time.Day,
    totalRequests :: Kernel.Prelude.Int,
    acceptedCount :: Kernel.Prelude.Int,
    rejectedCount :: Kernel.Prelude.Int,
    ignoredCount :: Kernel.Prelude.Int,
    notShownCount :: Kernel.Prelude.Int,
    acceptanceRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
