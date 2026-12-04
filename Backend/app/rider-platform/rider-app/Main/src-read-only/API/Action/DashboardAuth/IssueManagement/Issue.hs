{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.IssueManagement.Issue
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.IssueManagement.Issue
import qualified Control.Lens
import qualified Data.Aeson
import qualified Domain.Action.Dashboard.IssueManagement.Issue
import qualified Domain.Action.DashboardAuth.IssueManagement.Issue
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified IssueManagement.Common
import qualified IssueManagement.Common.Dashboard.Issue
import qualified IssueManagement.Common.UI.Issue
import qualified IssueManagement.Domain.Types.Issue.IssueApiIntegration
import qualified IssueManagement.Domain.Types.Issue.IssueCategory
import qualified IssueManagement.Domain.Types.Issue.IssueMessage
import qualified IssueManagement.Domain.Types.Issue.IssueOption
import qualified IssueManagement.Domain.Types.Issue.IssueReport
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "issueV2" :> (GetIssueCategoryList :<|> GetIssueList :<|> GetIssueInfo :<|> GetIssueInfoV2 :<|> PutIssueUpdate :<|> PostIssueChatUpload :<|> PostIssueComment :<|> GetIssueMedia :<|> PostIssueTicketStatusCallBack :<|> PostIssueCategoryCreate :<|> PostIssueCategoryUpdate :<|> PostIssueOptionCreate :<|> PostIssueOptionUpdate :<|> PostIssueMessageUpsert :<|> PostIssueKaptureCreate :<|> GetIssueCategoryDetail :<|> GetIssueOptionDetail :<|> GetIssueMessageDetail :<|> GetIssueMessageList :<|> GetIssueOptionList :<|> DeleteIssueCategory :<|> DeleteIssueOption :<|> DeleteIssueMessage :<|> GetIssueCategoryFlowPreview :<|> GetIssueTranslations :<|> PostIssueBulkUpsertTranslations :<|> GetIssueConfig :<|> PostIssueConfigUpdate :<|> PostIssueCategoryReorder :<|> PostIssueOptionReorder :<|> PostIssueMessageReorder :<|> PostIssueCategoryCopy :<|> PostIssueCategoryDefaultCopy :<|> PostIssueCategoryAllCopy :<|> PostIssueChatMessage :<|> GetIssueChatMessages :<|> PostIssueChatRead :<|> GetIssueApiIntegrationList :<|> PostIssueApiIntegrationUpsert :<|> PostIssueApiIntegrationDelete :<|> GetIssueFlowSimulate :<|> GetIssueTicketDetails)

type GetIssueCategoryList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_CATEGORY_LIST" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueCategoryList

type GetIssueList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_LIST" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueList

type GetIssueInfo = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_INFO" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueInfo

type GetIssueInfoV2 = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_INFO_V2" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueInfoV2

type PutIssueUpdate = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/PUT_ISSUE_UPDATE" :> API.Types.RiderPlatform.IssueManagement.Issue.PutIssueUpdate

type PostIssueChatUpload = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CHAT_UPLOAD" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueChatUpload

type PostIssueComment = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_COMMENT" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueComment

type GetIssueMedia = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_MEDIA" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueMedia

type PostIssueTicketStatusCallBack =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_TICKET_STATUS_CALL_BACK"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueTicketStatusCallBack

type PostIssueCategoryCreate =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_CREATE"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueCategoryCreate

type PostIssueCategoryUpdate =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_UPDATE"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueCategoryUpdate

type PostIssueOptionCreate = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_OPTION_CREATE" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueOptionCreate

type PostIssueOptionUpdate = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_OPTION_UPDATE" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueOptionUpdate

type PostIssueMessageUpsert =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_MESSAGE_UPSERT"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueMessageUpsert

type PostIssueKaptureCreate =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_KAPTURE_CREATE"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueKaptureCreate

type GetIssueCategoryDetail =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_CATEGORY_DETAIL"
    :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueCategoryDetail

type GetIssueOptionDetail = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_OPTION_DETAIL" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueOptionDetail

type GetIssueMessageDetail = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_MESSAGE_DETAIL" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueMessageDetail

type GetIssueMessageList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_MESSAGE_LIST" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueMessageList

type GetIssueOptionList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_OPTION_LIST" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueOptionList

type DeleteIssueCategory = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/DELETE_ISSUE_CATEGORY" :> API.Types.RiderPlatform.IssueManagement.Issue.DeleteIssueCategory

type DeleteIssueOption = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/DELETE_ISSUE_OPTION" :> API.Types.RiderPlatform.IssueManagement.Issue.DeleteIssueOption

type DeleteIssueMessage = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/DELETE_ISSUE_MESSAGE" :> API.Types.RiderPlatform.IssueManagement.Issue.DeleteIssueMessage

type GetIssueCategoryFlowPreview =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_CATEGORY_FLOW_PREVIEW"
    :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueCategoryFlowPreview

type GetIssueTranslations = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_TRANSLATIONS" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueTranslations

type PostIssueBulkUpsertTranslations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_BULK_UPSERT_TRANSLATIONS"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueBulkUpsertTranslations

type GetIssueConfig = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_CONFIG" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueConfig

type PostIssueConfigUpdate = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CONFIG_UPDATE" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueConfigUpdate

type PostIssueCategoryReorder =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_REORDER"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueCategoryReorder

type PostIssueOptionReorder =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_OPTION_REORDER"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueOptionReorder

type PostIssueMessageReorder =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_MESSAGE_REORDER"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueMessageReorder

type PostIssueCategoryCopy = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_COPY" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueCategoryCopy

type PostIssueCategoryDefaultCopy =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_DEFAULT_COPY"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueCategoryDefaultCopy

type PostIssueCategoryAllCopy =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_ALL_COPY"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueCategoryAllCopy

type PostIssueChatMessage = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CHAT_MESSAGE" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueChatMessage

type GetIssueChatMessages = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_CHAT_MESSAGES" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueChatMessages

type PostIssueChatRead = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CHAT_READ" :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueChatRead

type GetIssueApiIntegrationList =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_API_INTEGRATION_LIST"
    :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueApiIntegrationList

type PostIssueApiIntegrationUpsert =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_API_INTEGRATION_UPSERT"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueApiIntegrationUpsert

type PostIssueApiIntegrationDelete =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_API_INTEGRATION_DELETE"
    :> API.Types.RiderPlatform.IssueManagement.Issue.PostIssueApiIntegrationDelete

type GetIssueFlowSimulate = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_FLOW_SIMULATE" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueFlowSimulate

type GetIssueTicketDetails = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/GET_ISSUE_TICKET_DETAILS" :> API.Types.RiderPlatform.IssueManagement.Issue.GetIssueTicketDetails

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getIssueCategoryList merchantId city :<|> getIssueList merchantId city :<|> getIssueInfo merchantId city :<|> getIssueInfoV2 merchantId city :<|> putIssueUpdate merchantId city :<|> postIssueChatUpload merchantId city :<|> postIssueComment merchantId city :<|> getIssueMedia merchantId city :<|> postIssueTicketStatusCallBack merchantId city :<|> postIssueCategoryCreate merchantId city :<|> postIssueCategoryUpdate merchantId city :<|> postIssueOptionCreate merchantId city :<|> postIssueOptionUpdate merchantId city :<|> postIssueMessageUpsert merchantId city :<|> postIssueKaptureCreate merchantId city :<|> getIssueCategoryDetail merchantId city :<|> getIssueOptionDetail merchantId city :<|> getIssueMessageDetail merchantId city :<|> getIssueMessageList merchantId city :<|> getIssueOptionList merchantId city :<|> deleteIssueCategory merchantId city :<|> deleteIssueOption merchantId city :<|> deleteIssueMessage merchantId city :<|> getIssueCategoryFlowPreview merchantId city :<|> getIssueTranslations merchantId city :<|> postIssueBulkUpsertTranslations merchantId city :<|> getIssueConfig merchantId city :<|> postIssueConfigUpdate merchantId city :<|> postIssueCategoryReorder merchantId city :<|> postIssueOptionReorder merchantId city :<|> postIssueMessageReorder merchantId city :<|> postIssueCategoryCopy merchantId city :<|> postIssueCategoryDefaultCopy merchantId city :<|> postIssueCategoryAllCopy merchantId city :<|> postIssueChatMessage merchantId city :<|> getIssueChatMessages merchantId city :<|> postIssueChatRead merchantId city :<|> getIssueApiIntegrationList merchantId city :<|> postIssueApiIntegrationUpsert merchantId city :<|> postIssueApiIntegrationDelete merchantId city :<|> getIssueFlowSimulate merchantId city :<|> getIssueTicketDetails merchantId city

getIssueCategoryList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueCategoryListRes))
getIssueCategoryList merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueCategoryList merchantShortId opCity
    )

getIssueList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe IssueManagement.Common.IssueStatus -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId IssueManagement.Common.Ride) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueReportListResponse))))))))))))))
getIssueList merchantShortId opCity dashboardUser limit offset status category categoryName assignee countryCode phoneNumber rideShortId descriptionSearch fromDate toDate =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueList merchantShortId opCity limit offset status category categoryName assignee countryCode phoneNumber rideShortId descriptionSearch fromDate toDate
    )

getIssueInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueInfoDRes)))
getIssueInfo merchantShortId opCity dashboardUser issueId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueInfo merchantShortId opCity issueId
    )

getIssueInfoV2 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueInfoDRes))))
getIssueInfoV2 merchantShortId opCity dashboardUser issueId issueShortId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueInfoV2 merchantShortId opCity issueId issueShortId
    )

putIssueUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> (IssueManagement.Common.Dashboard.Issue.IssueUpdateReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
putIssueUpdate merchantShortId opCity dashboardUser issueId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/PUT_ISSUE_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.IssueManagement.Issue.putIssueUpdate merchantShortId opCity dashboardUser issueId req
    )

postIssueChatUpload :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.UI.Issue.IssueMediaUploadReq -> Environment.FlowHandler IssueManagement.Common.UI.Issue.IssueMediaUploadRes)))
postIssueChatUpload merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CHAT_UPLOAD" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueChatUpload merchantShortId opCity req
    )

postIssueComment :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> (IssueManagement.Common.Dashboard.Issue.IssueAddCommentReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postIssueComment merchantShortId opCity dashboardUser issueId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_COMMENT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.IssueManagement.Issue.postIssueComment merchantShortId opCity dashboardUser issueId req
    )

getIssueMedia :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Prelude.Text)))
getIssueMedia merchantShortId opCity dashboardUser filePath =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueMedia merchantShortId opCity filePath
    )

postIssueTicketStatusCallBack :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Aeson.Value -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueTicketStatusCallBack merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_TICKET_STATUS_CALL_BACK" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueTicketStatusCallBack merchantShortId opCity req
    )

postIssueCategoryCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.CreateIssueCategoryReq -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.CreateIssueCategoryRes)))
postIssueCategoryCreate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueCategoryCreate merchantShortId opCity req
    )

postIssueCategoryUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory -> (IssueManagement.Common.Dashboard.Issue.UpdateIssueCategoryReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postIssueCategoryUpdate merchantShortId opCity dashboardUser issueCategoryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueCategoryUpdate merchantShortId opCity issueCategoryId req
    )

postIssueOptionCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage -> (IssueManagement.Common.Dashboard.Issue.CreateIssueOptionReq -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.CreateIssueOptionRes)))))
postIssueOptionCreate merchantShortId opCity dashboardUser issueCategoryId issueMessageId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_OPTION_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueOptionCreate merchantShortId opCity issueCategoryId issueMessageId req
    )

postIssueOptionUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption -> (IssueManagement.Common.Dashboard.Issue.UpdateIssueOptionReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postIssueOptionUpdate merchantShortId opCity dashboardUser issueOptionid req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_OPTION_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueOptionUpdate merchantShortId opCity issueOptionid req
    )

postIssueMessageUpsert :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.UpsertIssueMessageReq -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.UpsertIssueMessageRes)))
postIssueMessageUpsert merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_MESSAGE_UPSERT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueMessageUpsert merchantShortId opCity req
    )

postIssueKaptureCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.IssueReportReqV2 -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueKaptureCreate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_KAPTURE_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueKaptureCreate merchantShortId opCity req
    )

getIssueCategoryDetail :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueCategoryDetailRes))))
getIssueCategoryDetail merchantShortId opCity dashboardUser categoryId language =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueCategoryDetail merchantShortId opCity categoryId language
    )

getIssueOptionDetail :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueOptionDetailRes))))
getIssueOptionDetail merchantShortId opCity dashboardUser optionId language =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueOptionDetail merchantShortId opCity optionId language
    )

getIssueMessageDetail :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueMessageDetailRes))))
getIssueMessageDetail merchantShortId opCity dashboardUser messageId language =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueMessageDetail merchantShortId opCity messageId language
    )

getIssueMessageList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption) -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueMessageListRes))))))
getIssueMessageList merchantShortId opCity dashboardUser categoryId optionId isActive language =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueMessageList merchantShortId opCity categoryId optionId isActive language
    )

getIssueOptionList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage) -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueOptionListDRes))))))
getIssueOptionList merchantShortId opCity dashboardUser categoryId messageId isActive language =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueOptionList merchantShortId opCity categoryId messageId isActive language
    )

deleteIssueCategory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
deleteIssueCategory merchantShortId opCity dashboardUser categoryId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/DELETE_ISSUE_CATEGORY" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.deleteIssueCategory merchantShortId opCity categoryId
    )

deleteIssueOption :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
deleteIssueOption merchantShortId opCity dashboardUser optionId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/DELETE_ISSUE_OPTION" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.deleteIssueOption merchantShortId opCity optionId
    )

deleteIssueMessage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
deleteIssueMessage merchantShortId opCity dashboardUser messageId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/DELETE_ISSUE_MESSAGE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.deleteIssueMessage merchantShortId opCity messageId
    )

getIssueCategoryFlowPreview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueCategoryFlowPreviewRes))))
getIssueCategoryFlowPreview merchantShortId opCity dashboardUser categoryId language =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueCategoryFlowPreview merchantShortId opCity categoryId language
    )

getIssueTranslations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueTranslationListRes)))
getIssueTranslations merchantShortId opCity dashboardUser sentence =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueTranslations merchantShortId opCity sentence
    )

postIssueBulkUpsertTranslations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.BulkUpsertTranslationsReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueBulkUpsertTranslations merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_BULK_UPSERT_TRANSLATIONS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueBulkUpsertTranslations merchantShortId opCity req
    )

getIssueConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.IssueConfigRes))
getIssueConfig merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueConfig merchantShortId opCity
    )

postIssueConfigUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.UpdateIssueConfigReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueConfigUpdate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CONFIG_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueConfigUpdate merchantShortId opCity req
    )

postIssueCategoryReorder :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.ReorderIssueCategoryReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueCategoryReorder merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_REORDER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueCategoryReorder merchantShortId opCity req
    )

postIssueOptionReorder :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.ReorderIssueOptionReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueOptionReorder merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_OPTION_REORDER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueOptionReorder merchantShortId opCity req
    )

postIssueMessageReorder :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.ReorderIssueMessageReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueMessageReorder merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_MESSAGE_REORDER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueMessageReorder merchantShortId opCity req
    )

postIssueCategoryCopy :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.CopyIssueCategoryReq -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.CopyIssueCategoryRes)))
postIssueCategoryCopy merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_COPY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueCategoryCopy merchantShortId opCity req
    )

postIssueCategoryDefaultCopy :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryRes))
postIssueCategoryDefaultCopy merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_DEFAULT_COPY" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueCategoryDefaultCopy merchantShortId opCity
    )

postIssueCategoryAllCopy :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryReq -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryRes)))
postIssueCategoryAllCopy merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CATEGORY_ALL_COPY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueCategoryAllCopy merchantShortId opCity req
    )

postIssueChatMessage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> (IssueManagement.Common.Dashboard.Issue.SendChatMessageReq -> Environment.FlowHandler IssueManagement.Common.UI.Issue.ChatMessageItem))))
postIssueChatMessage merchantShortId opCity dashboardUser issueId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CHAT_MESSAGE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.IssueManagement.Issue.postIssueChatMessage merchantShortId opCity dashboardUser issueId req
    )

getIssueChatMessages :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler [IssueManagement.Common.UI.Issue.ChatMessageItem])))))
getIssueChatMessages merchantShortId opCity dashboardUser issueId since limit =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueChatMessages merchantShortId opCity issueId since limit
    )

postIssueChatRead :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> (IssueManagement.Common.Dashboard.Issue.MarkChatReadByUserReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postIssueChatRead merchantShortId opCity dashboardUser issueId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_CHAT_READ" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueChatRead merchantShortId opCity issueId req
    )

getIssueApiIntegrationList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.ApiIntegrationListRes))
getIssueApiIntegrationList merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueApiIntegrationList merchantShortId opCity
    )

postIssueApiIntegrationUpsert :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (IssueManagement.Common.Dashboard.Issue.UpsertApiIntegrationReq -> Environment.FlowHandler IssueManagement.Common.Dashboard.Issue.UpsertApiIntegrationRes)))
postIssueApiIntegrationUpsert merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_API_INTEGRATION_UPSERT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueApiIntegrationUpsert merchantShortId opCity req
    )

postIssueApiIntegrationDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueApiIntegration.IssueApiIntegration -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueApiIntegrationDelete merchantShortId opCity dashboardUser apiIntegrationId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE/POST_ISSUE_API_INTEGRATION_DELETE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.postIssueApiIntegrationDelete merchantShortId opCity apiIntegrationId
    )

getIssueFlowSimulate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Common.Ride) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory -> Environment.FlowHandler IssueManagement.Common.UI.Issue.IssueOptionListRes))))))
getIssueFlowSimulate merchantShortId opCity dashboardUser optionId rideId sessionId categoryId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueFlowSimulate merchantShortId opCity optionId rideId sessionId categoryId
    )

getIssueTicketDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> Environment.FlowHandler IssueManagement.Common.UI.Issue.IssueTicketDetailsRes)))
getIssueTicketDetails merchantShortId opCity dashboardUser issueReportId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.Issue.getIssueTicketDetails merchantShortId opCity issueReportId
    )
