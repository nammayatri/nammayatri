{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.VehicleDetails
  ( API,
    handler,
  )
where

import qualified API.Types.UI.VehicleDetails
import qualified Control.Lens
import qualified Domain.Action.UI.VehicleDetails
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleDetails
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
  ( TokenAuth :> "vehicleMakes" :> QueryParam "vehicleType" Domain.Types.FleetOwnership.VehicleType
      :> Get
           '[JSON]
           API.Types.UI.VehicleDetails.VehicleMakesResp
  )
    :<|> TokenAuth
    :> "vehicleModels"
    :> QueryParam "vehicleType" Domain.Types.FleetOwnership.VehicleType
    :> ReqBody
         '[JSON]
         API.Types.UI.VehicleDetails.VehicleModelsReq
    :> Post
         '[JSON]
         API.Types.UI.VehicleDetails.VehicleModelsResp
    :<|> TokenAuth
    :> "vehicleModelsV2"
    :> QueryParam
         "vehicleType"
         Domain.Types.FleetOwnership.VehicleType
    :> Get
         '[JSON]
         [API.Types.UI.VehicleDetails.VehicleMakeModelsItem]
    :<|> TokenAuth
    :> "vehicleDetails"
    :> QueryParam
         "vehicleType"
         Domain.Types.FleetOwnership.VehicleType
    :> ReqBody
         '[JSON]
         API.Types.UI.VehicleDetails.VehicleDetailsReq
    :> Post
         '[JSON]
         Domain.Types.VehicleDetails.VehicleDetails

handler :: Environment.FlowServer API
handler = getVehicleMakes :<|> postVehicleModels :<|> getVehicleModelsV2 :<|> postVehicleDetails

getVehicleMakes ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
  Environment.FlowHandler API.Types.UI.VehicleDetails.VehicleMakesResp
getVehicleMakes auth vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.VehicleDetails.getVehicleMakes (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) vehicleType

postVehicleModels ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
  API.Types.UI.VehicleDetails.VehicleModelsReq ->
  Environment.FlowHandler API.Types.UI.VehicleDetails.VehicleModelsResp
postVehicleModels auth vehicleType req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.VehicleDetails.postVehicleModels (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) vehicleType req

getVehicleModelsV2 ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
  Environment.FlowHandler [API.Types.UI.VehicleDetails.VehicleMakeModelsItem]
getVehicleModelsV2 auth vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.VehicleDetails.getVehicleModelsV2 (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) vehicleType

postVehicleDetails ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
  API.Types.UI.VehicleDetails.VehicleDetailsReq ->
  Environment.FlowHandler Domain.Types.VehicleDetails.VehicleDetails
postVehicleDetails auth vehicleType req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.VehicleDetails.postVehicleDetails (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) vehicleType req
