{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.Booking where

import qualified Dashboard.Common.Booking
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import Kernel.Types.Common
import Servant

type PostBookingCancelAllStuck = "cancel" :> "allStuck" :> ReqBody '[JSON] Dashboard.Common.Booking.StuckBookingsCancelReq :> Post '[JSON] Dashboard.Common.Booking.StuckBookingsCancelRes

type PostBookingSyncMultiple = "sync" :> ReqBody '[JSON] Dashboard.Common.Booking.MultipleBookingSyncReq :> Post '[JSON] Dashboard.Common.Booking.MultipleBookingSyncResp

data BookingUserActionType
  = POST_BOOKING_CANCEL_ALL_STUCK
  | POST_BOOKING_SYNC_MULTIPLE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''BookingUserActionType])
