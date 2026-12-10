{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.Permit
  ( API,
    handler,
  )
where

import qualified Data.Time
import qualified Domain.Action.UI.Permit
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Permit.Api.Types
import qualified Lib.Permit.Domain.Types.PermitApplication
import qualified Lib.Permit.Types
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( "permit" :> "auth" :> "otp" :> Header "x-forwarded-for" Kernel.Prelude.Text :> ReqBody '[JSON] Lib.Permit.Api.Types.PermitAuthOtpReq
      :> Post
           '[JSON]
           Kernel.Types.APISuccess.APISuccess
  )
    :<|> "permit"
    :> "auth"
    :> "verify"
    :> ReqBody
         '[JSON]
         Lib.Permit.Api.Types.PermitAuthVerifyReq
    :> Post
         '[JSON]
         Lib.Permit.Api.Types.PermitAuthVerifyRes
    :<|> "permit"
    :> "auth"
    :> "logout"
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "permit"
    :> "limits"
    :> QueryParam
         "travelDate"
         Data.Time.Day
    :> MandatoryQueryParam
         "permitType"
         Lib.Permit.Types.PermitType
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         Lib.Permit.Api.Types.PermitLimitsRes
    :<|> "permit"
    :> "application"
    :> "list"
    :> MandatoryQueryParam
         "permitType"
         Lib.Permit.Types.PermitType
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         Lib.Permit.Api.Types.PermitApplicationListRes
    :<|> "permit"
    :> "application"
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         Lib.Permit.Api.Types.PermitCreateApplicationReq
    :> Post
         '[JSON]
         Lib.Permit.Api.Types.PermitCreateApplicationRes
    :<|> "permit"
    :> "application"
    :> Capture
         "applicationId"
         (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication)
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         Lib.Permit.Api.Types.PermitUpdateApplicationReq
    :> Put
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "permit"
    :> "application"
    :> Capture
         "applicationId"
         (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication)
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         Lib.Permit.Api.Types.PermitMyApplicationRes
    :<|> "permit"
    :> "application"
    :> Capture
         "applicationId"
         (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication)
    :> "document"
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         Lib.Permit.Api.Types.PermitDocumentUploadReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "permit"
    :> "application"
    :> Capture
         "applicationId"
         (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication)
    :> "undertakingOtp"
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> Post
         '[JSON]
         Lib.Permit.Api.Types.PermitUndertakingOtpRes
    :<|> "permit"
    :> "application"
    :> Capture
         "applicationId"
         (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication)
    :> "submit"
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         Lib.Permit.Api.Types.PermitSubmitReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "permit"
    :> "application"
    :> Capture
         "applicationId"
         (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication)
    :> "withdraw"
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "permit"
    :> "application"
    :> Capture
         "applicationId"
         (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication)
    :> "pass"
    :> Header
         "x-permit-token"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         Lib.Permit.Api.Types.PermitPassRes

handler :: Environment.FlowServer API
handler = postPermitAuthOtp :<|> postPermitAuthVerify :<|> postPermitAuthLogout :<|> getPermitLimits :<|> getPermitApplicationList :<|> postPermitApplication :<|> putPermitApplication :<|> getPermitApplication :<|> postPermitApplicationDocument :<|> postPermitApplicationUndertakingOtp :<|> postPermitApplicationSubmit :<|> postPermitApplicationWithdraw :<|> getPermitApplicationPass

postPermitAuthOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> Lib.Permit.Api.Types.PermitAuthOtpReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postPermitAuthOtp xForwardedFor req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitAuthOtp xForwardedFor req

postPermitAuthVerify :: Lib.Permit.Api.Types.PermitAuthVerifyReq -> Environment.FlowHandler Lib.Permit.Api.Types.PermitAuthVerifyRes
postPermitAuthVerify req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitAuthVerify req

postPermitAuthLogout :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postPermitAuthLogout xPermitToken = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitAuthLogout xPermitToken

getPermitLimits :: Kernel.Prelude.Maybe Data.Time.Day -> Lib.Permit.Types.PermitType -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Lib.Permit.Api.Types.PermitLimitsRes
getPermitLimits travelDate permitType xPermitToken = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.getPermitLimits travelDate permitType xPermitToken

getPermitApplicationList :: Lib.Permit.Types.PermitType -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Lib.Permit.Api.Types.PermitApplicationListRes
getPermitApplicationList permitType xPermitToken = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.getPermitApplicationList permitType xPermitToken

postPermitApplication :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> Lib.Permit.Api.Types.PermitCreateApplicationReq -> Environment.FlowHandler Lib.Permit.Api.Types.PermitCreateApplicationRes
postPermitApplication xPermitToken req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitApplication xPermitToken req

putPermitApplication :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Lib.Permit.Api.Types.PermitUpdateApplicationReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
putPermitApplication applicationId xPermitToken req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.putPermitApplication applicationId xPermitToken req

getPermitApplication :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Lib.Permit.Api.Types.PermitMyApplicationRes
getPermitApplication applicationId xPermitToken = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.getPermitApplication applicationId xPermitToken

postPermitApplicationDocument :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Lib.Permit.Api.Types.PermitDocumentUploadReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postPermitApplicationDocument applicationId xPermitToken req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitApplicationDocument applicationId xPermitToken req

postPermitApplicationUndertakingOtp :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Lib.Permit.Api.Types.PermitUndertakingOtpRes
postPermitApplicationUndertakingOtp applicationId xPermitToken = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitApplicationUndertakingOtp applicationId xPermitToken

postPermitApplicationSubmit :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Lib.Permit.Api.Types.PermitSubmitReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postPermitApplicationSubmit applicationId xPermitToken req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitApplicationSubmit applicationId xPermitToken req

postPermitApplicationWithdraw :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postPermitApplicationWithdraw applicationId xPermitToken = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.postPermitApplicationWithdraw applicationId xPermitToken

getPermitApplicationPass :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Lib.Permit.Api.Types.PermitPassRes
getPermitApplicationPass applicationId xPermitToken = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Permit.getPermitApplicationPass applicationId xPermitToken
