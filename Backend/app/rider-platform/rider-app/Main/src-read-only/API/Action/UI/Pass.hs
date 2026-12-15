{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.Pass
  ( API,
    handler,
  )
where

import qualified API.Types.UI.Pass
import qualified Control.Lens
import qualified Data.Text
import qualified Data.Time
import qualified Domain.Action.UI.Pass
import qualified Domain.Types.Merchant
import qualified Domain.Types.Pass
import qualified Domain.Types.Person
import qualified Domain.Types.PurchasedPass
import qualified Domain.Types.PurchasedPassPayment
import qualified Domain.Types.StudentPassDetails
import qualified Environment
import EulerHS.Prelude
import qualified IssueManagement.Common.UI.Issue
import qualified IssueManagement.Domain.Types.MediaFile
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth :> "multimodal" :> "pass" :> "availablePasses" :> QueryParam "language" Kernel.External.Types.Language
      :> Get
           '[JSON]
           [API.Types.UI.Pass.PassInfoAPIEntity]
  )
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> Capture
         "passId"
         (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
    :> "select"
    :> QueryParam
         "deviceId"
         Data.Text.Text
    :> QueryParam
         "imeiNumber"
         Data.Text.Text
    :> QueryParam
         "isMockPayment"
         Kernel.Prelude.Bool
    :> QueryParam
         "passPhotoMediaId"
         Data.Text.Text
    :> QueryParam
         "profilePicture"
         Data.Text.Text
    :> QueryParam
         "startDate"
         Data.Time.Day
    :> Post
         '[JSON]
         API.Types.UI.Pass.PassSelectionAPIEntity
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> Capture
         "passId"
         (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
    :> "calculateFare"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.PassCalculateFareReq
    :> Post
         '[JSON]
         API.Types.UI.Pass.PassCalculateFareResp
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "v2"
    :> Capture
         "passId"
         (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
    :> "select"
    :> QueryParam
         "isMockPayment"
         Kernel.Prelude.Bool
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.PassSelectReq
    :> Post
         '[JSON]
         API.Types.UI.Pass.PassSelectionAPIEntity
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "list"
    :> QueryParam
         "deviceId"
         Data.Text.Text
    :> QueryParam
         "imeiNumber"
         Data.Text.Text
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "status"
         Domain.Types.PurchasedPass.StatusType
    :> Get
         '[JSON]
         [API.Types.UI.Pass.PurchasedPassAPIEntity]
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> Capture
         "purchasedPassId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> "verify"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.PassVerifyReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "switchDeviceId"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.PassSwitchDeviceIdReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "transactions"
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "status"
         Data.Text.Text
    :> Get
         '[JSON]
         [API.Types.UI.Pass.PurchasedPassTransactionAPIEntity]
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "frfsStatistics"
    :> MandatoryQueryParam
         "purchasedPassPaymentId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment)
    :> Get
         '[JSON]
         API.Types.UI.Pass.FRFSPassTicketStatisticsResp
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "activateToday"
    :> Capture
         "passNumber"
         Kernel.Prelude.Int
    :> QueryParam
         "date"
         Data.Time.Day
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> Capture
         "purchasedPassId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> "uploadProfilePicture"
    :> QueryParam
         "imeiNumber"
         Data.Text.Text
    :> QueryParam
         "reupload"
         Kernel.Prelude.Bool
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         IssueManagement.Common.UI.Issue.IssueMediaUploadReq
    :> Post
         '[JSON]
         IssueManagement.Common.UI.Issue.IssueMediaUploadRes
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "uploadProfilePicture"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.PassUploadProfilePictureReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "photo"
    :> Capture
         "mediaId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile)
    :> Get
         '[JSON]
         Data.Text.Text
    :<|> TokenAuth
    :> "multimodal"
    :> "pass"
    :> "set"
    :> "prefSrcAndDest"
    :> Capture
         "purchasedPassId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.SetPassPrefSrcAndDestReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "studentPass"
    :> "routes"
    :> "check"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.StudentPassRouteCheckReq
    :> Post
         '[JSON]
         API.Types.UI.Pass.StudentPassRouteCheckResp
    :<|> TokenAuth
    :> "studentPass"
    :> Capture
         "studentPassDetailsId"
         (Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails)
    :> "routes"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.StudentPassRoutesReq
    :> Post
         '[JSON]
         API.Types.UI.Pass.StudentPassRoutesResp
    :<|> TokenAuth
    :> "studentPass"
    :> "sendOtp"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.StudentPassSendOtpReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "studentPass"
    :> "verifyOtp"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.StudentPassVerifyOtpReq
    :> Post
         '[JSON]
         API.Types.UI.Pass.StudentPassVerifyOtpResp
    :<|> TokenAuth
    :> "studentPass"
    :> Capture
         "studentPassDetailsId"
         (Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails)
    :> "umisRecords"
    :> QueryParam
         "passId"
         (Kernel.Types.Id.Id Domain.Types.Pass.Pass)
    :> Post
         '[JSON]
         [API.Types.UI.Pass.StudentPassUMISOption]
    :<|> TokenAuth
    :> "studentPass"
    :> Capture
         "studentPassDetailsId"
         (Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails)
    :> "confirm"
    :> ReqBody
         '[JSON]
         API.Types.UI.Pass.StudentPassConfirmReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "studentPass"
    :> "details"
    :> Get
         '[JSON]
         API.Types.UI.Pass.StudentPassDetailsResp

handler :: Environment.FlowServer API
handler = getMultimodalPassAvailablePasses :<|> postMultimodalPassSelect :<|> postMultimodalPassCalculateFare :<|> postMultimodalPassV2Select :<|> getMultimodalPassList :<|> postMultimodalPassVerify :<|> postMultimodalPassSwitchDeviceId :<|> getMultimodalPassTransactions :<|> getMultimodalPassFrfsStatistics :<|> postMultimodalPassActivateToday :<|> postMultimodalPassUploadProfilePicture :<|> postMultimodalPassUploadProfilePictureV1 :<|> getMultimodalPassPhoto :<|> postMultimodalPassSetPrefSrcAndDest :<|> postStudentPassRoutesCheck :<|> postStudentPassRoutes :<|> postStudentPassSendOtp :<|> postStudentPassVerifyOtp :<|> postStudentPassUmisRecords :<|> postStudentPassConfirm :<|> getStudentPassDetails

getMultimodalPassAvailablePasses ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Environment.FlowHandler [API.Types.UI.Pass.PassInfoAPIEntity]
getMultimodalPassAvailablePasses auth language = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.getMultimodalPassAvailablePasses (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) language

postMultimodalPassSelect ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Pass.Pass ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Time.Day ->
  Environment.FlowHandler API.Types.UI.Pass.PassSelectionAPIEntity
postMultimodalPassSelect auth passId deviceId imeiNumber isMockPayment passPhotoMediaId profilePicture startDate = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassSelect (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) passId deviceId imeiNumber isMockPayment passPhotoMediaId profilePicture startDate

postMultimodalPassCalculateFare ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Pass.Pass ->
  API.Types.UI.Pass.PassCalculateFareReq ->
  Environment.FlowHandler API.Types.UI.Pass.PassCalculateFareResp
postMultimodalPassCalculateFare auth passId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassCalculateFare (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) passId req

postMultimodalPassV2Select ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Pass.Pass ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  API.Types.UI.Pass.PassSelectReq ->
  Environment.FlowHandler API.Types.UI.Pass.PassSelectionAPIEntity
postMultimodalPassV2Select auth passId isMockPayment req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassV2Select (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) passId isMockPayment req

getMultimodalPassList ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Domain.Types.PurchasedPass.StatusType ->
  Environment.FlowHandler [API.Types.UI.Pass.PurchasedPassAPIEntity]
getMultimodalPassList auth deviceId imeiNumber language limit offset status = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.getMultimodalPassList (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) deviceId imeiNumber language limit offset status

postMultimodalPassVerify ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  API.Types.UI.Pass.PassVerifyReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalPassVerify auth purchasedPassId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassVerify (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) purchasedPassId req

postMultimodalPassSwitchDeviceId ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Pass.PassSwitchDeviceIdReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalPassSwitchDeviceId auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassSwitchDeviceId (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getMultimodalPassTransactions ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Environment.FlowHandler [API.Types.UI.Pass.PurchasedPassTransactionAPIEntity]
getMultimodalPassTransactions auth limit offset status = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.getMultimodalPassTransactions (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) limit offset status

getMultimodalPassFrfsStatistics ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment ->
  Environment.FlowHandler API.Types.UI.Pass.FRFSPassTicketStatisticsResp
getMultimodalPassFrfsStatistics auth purchasedPassPaymentId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.getMultimodalPassFrfsStatistics (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) purchasedPassPaymentId

postMultimodalPassActivateToday ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Data.Time.Day ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalPassActivateToday auth passNumber date = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassActivateToday (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) passNumber date

postMultimodalPassUploadProfilePicture ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  IssueManagement.Common.UI.Issue.IssueMediaUploadReq ->
  Environment.FlowHandler IssueManagement.Common.UI.Issue.IssueMediaUploadRes
postMultimodalPassUploadProfilePicture auth purchasedPassId imeiNumber reupload req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassUploadProfilePicture (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) purchasedPassId imeiNumber reupload req

postMultimodalPassUploadProfilePictureV1 ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Pass.PassUploadProfilePictureReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalPassUploadProfilePictureV1 auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassUploadProfilePictureV1 (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getMultimodalPassPhoto ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile ->
  Environment.FlowHandler Data.Text.Text
getMultimodalPassPhoto auth mediaId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.getMultimodalPassPhoto (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) mediaId

postMultimodalPassSetPrefSrcAndDest ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  API.Types.UI.Pass.SetPassPrefSrcAndDestReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalPassSetPrefSrcAndDest auth purchasedPassId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postMultimodalPassSetPrefSrcAndDest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) purchasedPassId req

postStudentPassRoutesCheck ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Pass.StudentPassRouteCheckReq ->
  Environment.FlowHandler API.Types.UI.Pass.StudentPassRouteCheckResp
postStudentPassRoutesCheck auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postStudentPassRoutesCheck (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postStudentPassRoutes ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails ->
  API.Types.UI.Pass.StudentPassRoutesReq ->
  Environment.FlowHandler API.Types.UI.Pass.StudentPassRoutesResp
postStudentPassRoutes auth studentPassDetailsId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postStudentPassRoutes (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) studentPassDetailsId req

postStudentPassSendOtp ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Pass.StudentPassSendOtpReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postStudentPassSendOtp auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postStudentPassSendOtp (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postStudentPassVerifyOtp ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Pass.StudentPassVerifyOtpReq ->
  Environment.FlowHandler API.Types.UI.Pass.StudentPassVerifyOtpResp
postStudentPassVerifyOtp auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postStudentPassVerifyOtp (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postStudentPassUmisRecords ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Pass.Pass) ->
  Environment.FlowHandler [API.Types.UI.Pass.StudentPassUMISOption]
postStudentPassUmisRecords auth studentPassDetailsId passId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postStudentPassUmisRecords (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) studentPassDetailsId passId

postStudentPassConfirm ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.StudentPassDetails.StudentPassDetails ->
  API.Types.UI.Pass.StudentPassConfirmReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postStudentPassConfirm auth studentPassDetailsId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.postStudentPassConfirm (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) studentPassDetailsId req

getStudentPassDetails :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.Pass.StudentPassDetailsResp
getStudentPassDetails auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Pass.getStudentPassDetails (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)
