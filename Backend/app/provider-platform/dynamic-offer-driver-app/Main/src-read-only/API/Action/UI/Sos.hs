{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.Sos
  ( API,
    handler,
  )
where

import qualified API.Types.UI.Sos
import qualified Control.Lens
import qualified Domain.Action.UI.Sos
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.External.Maps
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Safety.Domain.Types.Sos
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth :> "sos" :> "getDetails" :> Capture "rideId" (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
      :> Get
           '[JSON]
           API.Types.UI.Sos.SosDetailsRes
  )
    :<|> TokenAuth
    :> "sos"
    :> "create"
    :> ReqBody '[JSON] API.Types.UI.Sos.SosReq
    :> Post
         '[JSON]
         API.Types.UI.Sos.SosRes
    :<|> TokenAuth
    :> "sos"
    :> "markRideAsSafe"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.MarkAsSafeReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "sos"
    :> "rideDetails"
    :> Capture
         "rideShortId"
         (Kernel.Types.Id.ShortId Domain.Types.Ride.Ride)
    :> Get
         '[JSON]
         API.Types.UI.Sos.RideDetailsForDriverRes
    :<|> "sos"
    :> "rideRoute"
    :> Capture
         "rideShortId"
         (Kernel.Types.Id.ShortId Domain.Types.Ride.Ride)
    :> MandatoryQueryParam
         "lat"
         Kernel.Prelude.Double
    :> MandatoryQueryParam
         "lon"
         Kernel.Prelude.Double
    :> Get
         '[JSON]
         Kernel.External.Maps.GetRoutesResp

handler :: Environment.FlowServer API
handler = getSosGetDetails :<|> postSosCreate :<|> postSosMarkRideAsSafe :<|> getSosRideDetails :<|> getSosRideRoute

getSosGetDetails ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Environment.FlowHandler API.Types.UI.Sos.SosDetailsRes
getSosGetDetails auth rideId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.getSosGetDetails (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId

postSosCreate ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.Sos.SosReq ->
  Environment.FlowHandler API.Types.UI.Sos.SosRes
postSosCreate auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosCreate (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postSosMarkRideAsSafe ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  API.Types.UI.Sos.MarkAsSafeReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosMarkRideAsSafe auth sosId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosMarkRideAsSafe (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosId req

getSosRideDetails :: Kernel.Types.Id.ShortId Domain.Types.Ride.Ride -> Environment.FlowHandler API.Types.UI.Sos.RideDetailsForDriverRes
getSosRideDetails rideShortId = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Sos.getSosRideDetails rideShortId

getSosRideRoute :: Kernel.Types.Id.ShortId Domain.Types.Ride.Ride -> Kernel.Prelude.Double -> Kernel.Prelude.Double -> Environment.FlowHandler Kernel.External.Maps.GetRoutesResp
getSosRideRoute rideShortId lat lon = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Sos.getSosRideRoute rideShortId lat lon
