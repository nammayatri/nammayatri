{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DemandHotspots where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data DemandNudgeReq = DemandNudgeReq {lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, timestamp :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GetDemandHotspotsResp = GetDemandHotspotsResp {createdAt :: Kernel.Prelude.UTCTime, enableDemandHotspots :: Kernel.Prelude.Bool, expiryAt :: Kernel.Prelude.UTCTime, hotspotsDetails :: [HotspotsDetails]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data HotspotCategoryCount = HotspotCategoryCount {frequency :: Kernel.Prelude.Int, isScheduled :: Kernel.Prelude.Bool, tripOption :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data HotspotsDetails = HotspotsDetails {categories :: [HotspotCategoryCount], frequency :: Kernel.Prelude.Int, location :: Kernel.External.Maps.Types.LatLong, stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
