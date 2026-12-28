{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.OnlineHours where

import Data.OpenApi (ToSchema)
import qualified Data.Time
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping
import Servant
import Tools.Auth

data DriverOnlineHoursReq = DriverOnlineHoursReq {cjmId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping.CohortJourneyMapping)}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverOnlineHoursResp = DriverOnlineHoursResp
  { date :: Data.Time.Day,
    onlineSeconds :: Kernel.Prelude.Int,
    onlineHours :: Kernel.Prelude.Double,
    timeBoundedOnlineMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    lastUpdatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
