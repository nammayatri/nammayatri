{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.SharedCabInternal where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Servant
import Tools.Auth

data NearbyStandDemand = NearbyStandDemand {lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, searching :: Kernel.Prelude.Int, stopCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedCabBookingOperation
  = BOARDED_WITHOUT_CODE
  | BOARDED_WITH_OTP
  | NO_SHOW
  | DROPPED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedCabBookingOperationReq = SharedCabBookingOperationReq {operation :: SharedCabBookingOperation, otp :: Kernel.Prelude.Maybe Kernel.Prelude.Text, vehicleNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedRunPassenger = SharedRunPassenger
  { boardStopCode :: Kernel.Prelude.Text,
    boarded :: Kernel.Prelude.Bool,
    dropStopCode :: Kernel.Prelude.Text,
    fare :: Kernel.Types.Common.HighPrecMoney,
    firstName :: Kernel.Prelude.Text,
    seats :: Kernel.Prelude.Int,
    ticketBookingId :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
