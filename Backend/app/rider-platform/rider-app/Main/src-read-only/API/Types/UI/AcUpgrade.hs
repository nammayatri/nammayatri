{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.AcUpgrade where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.BookingUpdateRequest
import EulerHS.Prelude hiding (id)
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

data AcUpgradeResp = AcUpgradeResp {bookingUpdateRequestId :: Kernel.Types.Id.Id Domain.Types.BookingUpdateRequest.BookingUpdateRequest}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
