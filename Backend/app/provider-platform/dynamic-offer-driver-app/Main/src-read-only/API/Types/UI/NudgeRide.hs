{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.NudgeRide where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data CompleteNudgeData = CompleteNudgeData {point :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NudgeRideCancelData = NudgeRideCancelData {reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NudgeRideEvent
  = StartNudge StartNudgeData
  | CompleteNudge CompleteNudgeData
  | CancelNudge NudgeRideCancelData
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StartNudgeData = StartNudgeData {point :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
