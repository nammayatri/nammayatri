{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.NudgeRide where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Servant
import Tools.Auth

data NudgeRideCancelData = NudgeRideCancelData {reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StartNudgeData = StartNudgeData
  { point :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    hotspotLoc :: Kernel.External.Maps.Types.LatLong,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    estimatedDistanceMeters :: Kernel.Types.Common.Meters
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CompleteNudgeData = CompleteNudgeData {point :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NudgeRideEvent
  = StartNudge StartNudgeData
  | CompleteNudge CompleteNudgeData
  | CancelNudge NudgeRideCancelData
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
