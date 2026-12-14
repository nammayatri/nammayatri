{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.OperationHub
  ( API,
    handler,
  )
where

import qualified API.Types.UI.OperationHub
import qualified Control.Lens
import qualified Domain.Action.UI.OperationHub
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.OperationHub
import qualified Domain.Types.OperationHubRequests
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  (TokenAuth :> "operation" :> "getAllHubs" :> Get '[JSON] [Domain.Types.OperationHub.OperationHub]) :<|> TokenAuth :> "operation" :> "createRequest"
    :> ReqBody
         '[JSON]
         API.Types.UI.OperationHub.DriverOperationHubRequest
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "operation"
    :> "getRequests"
    :> QueryParam
         "mbFrom"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "mbTo"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "mbLimit"
         Kernel.Prelude.Int
    :> QueryParam
         "mbOffset"
         Kernel.Prelude.Int
    :> QueryParam
         "mbStatus"
         Domain.Types.OperationHubRequests.RequestStatus
    :> QueryParam
         "mbReqType"
         Domain.Types.OperationHubRequests.RequestType
    :> QueryParam
         "mbRcNo"
         Kernel.Prelude.Text
    :> QueryParam
         "mbDriverId"
         (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> Get
         '[JSON]
         API.Types.UI.OperationHub.OperationHubRequestsResp

handler :: Environment.FlowServer API
handler = getOperationGetAllHubs :<|> postOperationCreateRequest :<|> getOperationGetRequests

getOperationGetAllHubs ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler [Domain.Types.OperationHub.OperationHub]
getOperationGetAllHubs auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OperationHub.getOperationGetAllHubs (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

postOperationCreateRequest ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.OperationHub.DriverOperationHubRequest ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postOperationCreateRequest auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OperationHub.postOperationCreateRequest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getOperationGetRequests ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Domain.Types.OperationHubRequests.RequestStatus ->
  Kernel.Prelude.Maybe Domain.Types.OperationHubRequests.RequestType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person) ->
  Environment.FlowHandler API.Types.UI.OperationHub.OperationHubRequestsResp
getOperationGetRequests auth mbFrom mbTo mbLimit mbOffset mbStatus mbReqType mbRcNo mbDriverId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OperationHub.getOperationGetRequests (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) mbFrom mbTo mbLimit mbOffset mbStatus mbReqType mbRcNo mbDriverId
