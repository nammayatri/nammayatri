{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.SharedCabInternal where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Servant
import Tools.Auth

data SharedRunPassenger = SharedRunPassenger
  { boardStopCode :: Kernel.Prelude.Text,
    boarded :: Kernel.Prelude.Bool,
    consentToShareMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    dropStopCode :: Kernel.Prelude.Text,
    dropped :: Kernel.Prelude.Bool,
    fare :: Kernel.Types.Common.HighPrecMoney,
    firstName :: Kernel.Prelude.Text,
    mobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    seats :: Kernel.Prelude.Int,
    ticketBookingId :: Kernel.Prelude.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
