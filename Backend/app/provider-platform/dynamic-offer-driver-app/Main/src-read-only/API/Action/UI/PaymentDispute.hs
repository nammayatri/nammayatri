{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.PaymentDispute
  ( API,
    handler,
  )
where

import qualified API.Types.UI.PaymentDispute
import qualified Control.Lens
import qualified Domain.Action.UI.PaymentDispute
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PaymentDispute
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  TokenAuth :> "driver" :> "ride" :> Capture "rideId" (Kernel.Types.Id.Id Domain.Types.Ride.Ride) :> "paymentDispute"
    :> ReqBody
         '[JSON]
         Domain.Types.PaymentDispute.PaymentDisputeReq
    :> Post '[JSON] API.Types.UI.PaymentDispute.PaymentDisputeRes

handler :: Environment.FlowServer API
handler = postDriverRidePaymentDispute

postDriverRidePaymentDispute ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Domain.Types.PaymentDispute.PaymentDisputeReq ->
  Environment.FlowHandler API.Types.UI.PaymentDispute.PaymentDisputeRes
postDriverRidePaymentDispute auth rideId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.PaymentDispute.postDriverRidePaymentDispute (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId req
