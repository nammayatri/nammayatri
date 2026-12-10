{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.FRFSFleetOperator
  ( API,
    handler,
  )
where

import qualified API.Types.UI.FRFSFleetOperator
import qualified BecknV2.FRFS.Enums
import qualified Control.Lens
import qualified Data.Text
import qualified Domain.Action.UI.FRFSFleetOperator
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth :> "v2" :> "frfs" :> "route" :> Capture "routeCode" Data.Text.Text :> QueryParam "integratedBppConfigId" Data.Text.Text
      :> QueryParam
           "platformType"
           Data.Text.Text
      :> MandatoryQueryParam "city" Kernel.Types.Beckn.Context.City
      :> MandatoryQueryParam
           "vehicleType"
           BecknV2.FRFS.Enums.VehicleCategory
      :> Get
           '[JSON]
           API.Types.UI.FRFSFleetOperator.FRFSRouteAPI
  )
    :<|> TokenAuth
    :> "v2"
    :> "frfs"
    :> "trip"
    :> Capture
         "tripId"
         Data.Text.Text
    :> "route"
    :> Capture
         "routeId"
         Data.Text.Text
    :> "manifest"
    :> Get
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FRFSTripPassengerManifestResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "tripAction"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FleetOperatorTripActionReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FleetOperatorTripActionResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "currentOperation"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FleetOperatorCurrentOperationReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FleetOperatorCurrentOperationResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "activeManifest"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FRFSActiveManifestReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FRFSActiveManifestResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "reportIncident"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSFleetOperator.FleetOperatorIncidentReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "submitInspection"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSFleetOperator.SubmitVehicleInspectionReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSFleetOperator.SubmitVehicleInspectionResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "markAttendance"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSFleetOperator.AttendanceMarkReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSFleetOperator.AttendanceMarkResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "attendanceHistory"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSFleetOperator.AttendanceHistoryReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSFleetOperator.AttendanceHistoryResp
    :<|> TokenAuth
    :> "v2"
    :> "frfs"
    :> "busTripSchedule"
    :> Capture
         "routeId"
         Data.Text.Text
    :> MandatoryQueryParam
         "tripNumber"
         Kernel.Prelude.Int
    :> MandatoryQueryParam
         "waybillNo"
         Data.Text.Text
    :> Get
         '[JSON]
         API.Types.UI.FRFSFleetOperator.BusTripScheduleResp

handler :: Environment.FlowServer API
handler = getV2FrfsRoute :<|> getV2FrfsTripRouteManifest :<|> postFrfsFleetOperatorTripAction :<|> postFrfsFleetOperatorCurrentOperation :<|> postFrfsFleetOperatorActiveManifest :<|> postFrfsFleetOperatorReportIncident :<|> postFrfsFleetOperatorSubmitInspection :<|> postFrfsFleetOperatorMarkAttendance :<|> postFrfsFleetOperatorAttendanceHistory :<|> getV2FrfsBusTripSchedule

getV2FrfsRoute ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Types.Beckn.Context.City ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.FRFSRouteAPI
getV2FrfsRoute auth routeCode integratedBppConfigId platformType city vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.getV2FrfsRoute (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeCode integratedBppConfigId platformType city vehicleType

getV2FrfsTripRouteManifest ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Data.Text.Text ->
  Data.Text.Text ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.FRFSTripPassengerManifestResp
getV2FrfsTripRouteManifest auth tripId routeId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.getV2FrfsTripRouteManifest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) tripId routeId

postFrfsFleetOperatorTripAction ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.FRFSFleetOperator.FleetOperatorTripActionReq ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.FleetOperatorTripActionResp
postFrfsFleetOperatorTripAction auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.postFrfsFleetOperatorTripAction (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postFrfsFleetOperatorCurrentOperation ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.FRFSFleetOperator.FleetOperatorCurrentOperationReq ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.FleetOperatorCurrentOperationResp
postFrfsFleetOperatorCurrentOperation auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.postFrfsFleetOperatorCurrentOperation (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postFrfsFleetOperatorActiveManifest ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.FRFSFleetOperator.FRFSActiveManifestReq ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.FRFSActiveManifestResp
postFrfsFleetOperatorActiveManifest auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.postFrfsFleetOperatorActiveManifest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postFrfsFleetOperatorReportIncident ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.FRFSFleetOperator.FleetOperatorIncidentReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsFleetOperatorReportIncident auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.postFrfsFleetOperatorReportIncident (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postFrfsFleetOperatorSubmitInspection ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.FRFSFleetOperator.SubmitVehicleInspectionReq ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.SubmitVehicleInspectionResp
postFrfsFleetOperatorSubmitInspection auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.postFrfsFleetOperatorSubmitInspection (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postFrfsFleetOperatorMarkAttendance ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.FRFSFleetOperator.AttendanceMarkReq ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.AttendanceMarkResp
postFrfsFleetOperatorMarkAttendance auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.postFrfsFleetOperatorMarkAttendance (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postFrfsFleetOperatorAttendanceHistory ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.FRFSFleetOperator.AttendanceHistoryReq ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.AttendanceHistoryResp
postFrfsFleetOperatorAttendanceHistory auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.postFrfsFleetOperatorAttendanceHistory (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getV2FrfsBusTripSchedule ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Data.Text.Text ->
  Kernel.Prelude.Int ->
  Data.Text.Text ->
  Environment.FlowHandler API.Types.UI.FRFSFleetOperator.BusTripScheduleResp
getV2FrfsBusTripSchedule auth routeId tripNumber waybillNo = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSFleetOperator.getV2FrfsBusTripSchedule (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeId tripNumber waybillNo
