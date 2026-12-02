{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.EditLocation where

import qualified Data.Maybe
import Data.OpenApi (ToSchema)
import qualified Domain.Types.BookingUpdateRequest
import qualified Domain.Types.Location
import EulerHS.Prelude hiding (id)
import Servant
import Tools.Auth

data EditLocationResultAPIResp = EditLocationResultAPIResp {bookingUpdateRequestDetails :: Domain.Types.BookingUpdateRequest.BookingUpdateRequest, stops :: Data.Maybe.Maybe [Domain.Types.Location.LocationAPIEntity]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
