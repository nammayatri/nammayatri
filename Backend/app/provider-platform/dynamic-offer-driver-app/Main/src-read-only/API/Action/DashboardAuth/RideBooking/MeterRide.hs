{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.MeterRide
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.MeterRide
import qualified "this" API.Types.UI.PriceBreakup
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.MeterRide
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified "this" Domain.Types.Ride
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "meterRide" :> GetMeterRidePrice

type GetMeterRidePrice = API.Types.Dashboard.RideBooking.MeterRide.GetMeterRidePrice

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getMeterRidePrice merchantId city

getMeterRidePrice :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> Environment.FlowHandler API.Types.UI.PriceBreakup.MeterRidePriceRes))
getMeterRidePrice merchantShortId opCity rideId = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.RideBooking.MeterRide.getMeterRidePrice merchantShortId opCity rideId
