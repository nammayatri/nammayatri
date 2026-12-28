{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.IssueManagement.Endpoints.Issue where

import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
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
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant hiding (Summary)

type GetIssueCategoryList = "category" :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.IssueCategoryListRes

type GetIssueList =
  "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int :> QueryParam "status" IssueManagement.Common.IssueStatus
    :> QueryParam
         "category"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory)
    :> QueryParam
         "categoryName"
         Kernel.Prelude.Text
    :> QueryParam
         "assignee"
         Kernel.Prelude.Text
    :> QueryParam
         "countryCode"
         Kernel.Prelude.Text
    :> QueryParam
         "phoneNumber"
         Kernel.Prelude.Text
    :> QueryParam
         "rideShortId"
         (Kernel.Types.Id.ShortId IssueManagement.Common.Ride)
    :> QueryParam
         "descriptionSearch"
         Kernel.Prelude.Text
    :> QueryParam
         "fromDate"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "toDate"
         Kernel.Prelude.UTCTime
    :> Get
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.IssueReportListResponse

type GetIssueInfo = Capture "issueId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) :> "info" :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.IssueInfoDRes

type GetIssueInfoV2 =
  "info" :> QueryParam "issueId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport)
    :> QueryParam
         "issueShortId"
         (Kernel.Types.Id.ShortId IssueManagement.Domain.Types.Issue.IssueReport.IssueReport)
    :> Get
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.IssueInfoDRes

type PutIssueUpdate =
  Capture "issueId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) :> "update"
    :> ReqBody
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.IssueUpdateReq
    :> Put '[JSON] Kernel.Types.APISuccess.APISuccess

type PostIssueChatUpload =
  "upload" :> Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp IssueManagement.Common.UI.Issue.IssueMediaUploadReq
    :> Post
         '[JSON]
         IssueManagement.Common.UI.Issue.IssueMediaUploadRes

type PostIssueComment =
  Capture "issueId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) :> "comment"
    :> ReqBody
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.IssueAddCommentReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetIssueMedia = "media" :> MandatoryQueryParam "filePath" Kernel.Prelude.Text :> Get '[JSON] Kernel.Prelude.Text

type PostIssueTicketStatusCallBack = "kapture" :> "ticketStatus" :> ReqBody '[JSON] Data.Aeson.Value :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostIssueCategoryCreate =
  "category" :> "create" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.CreateIssueCategoryReq
    :> Post
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.CreateIssueCategoryRes

type PostIssueCategoryUpdate =
  "category" :> "update"
    :> MandatoryQueryParam
         "issueCategoryId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory)
    :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.UpdateIssueCategoryReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostIssueOptionCreate =
  "option" :> "create"
    :> MandatoryQueryParam
         "issueCategoryId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory)
    :> MandatoryQueryParam
         "issueMessageId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage)
    :> ReqBody
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.CreateIssueOptionReq
    :> Post
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.CreateIssueOptionRes

type PostIssueOptionUpdate =
  "option" :> "update" :> MandatoryQueryParam "issueOptionid" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption)
    :> ReqBody
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.UpdateIssueOptionReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostIssueMessageUpsert =
  "message" :> "upsert"
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         IssueManagement.Common.Dashboard.Issue.UpsertIssueMessageReq
    :> Post '[JSON] IssueManagement.Common.Dashboard.Issue.UpsertIssueMessageRes

type PostIssueKaptureCreate = "kapture" :> "create" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.IssueReportReqV2 :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetIssueCategoryDetail =
  "category" :> Capture "categoryId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) :> "detail"
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.IssueCategoryDetailRes

type GetIssueOptionDetail =
  "option" :> Capture "optionId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption) :> "detail"
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.IssueOptionDetailRes

type GetIssueMessageDetail =
  "message" :> Capture "messageId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage) :> "detail"
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.IssueMessageDetailRes

type GetIssueMessageList =
  "message" :> "list" :> QueryParam "categoryId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory)
    :> QueryParam
         "optionId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption)
    :> QueryParam
         "isActive"
         Kernel.Prelude.Bool
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> Get
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.IssueMessageListRes

type GetIssueOptionList =
  "option" :> "list" :> QueryParam "categoryId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory)
    :> QueryParam
         "messageId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage)
    :> QueryParam
         "isActive"
         Kernel.Prelude.Bool
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> Get
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.IssueOptionListDRes

type DeleteIssueCategory =
  "category" :> Capture "categoryId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) :> "delete"
    :> Delete
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type DeleteIssueOption =
  "option" :> Capture "optionId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption) :> "delete"
    :> Delete
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type DeleteIssueMessage =
  "message" :> Capture "messageId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage) :> "delete"
    :> Delete
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type GetIssueCategoryFlowPreview =
  "category" :> Capture "categoryId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) :> "preview"
    :> QueryParam
         "language"
         Kernel.External.Types.Language
    :> Get
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.IssueCategoryFlowPreviewRes

type GetIssueTranslations = "translation" :> "list" :> MandatoryQueryParam "sentence" Kernel.Prelude.Text :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.IssueTranslationListRes

type PostIssueBulkUpsertTranslations =
  "translation" :> "bulk" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.BulkUpsertTranslationsReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type GetIssueConfig = "config" :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.IssueConfigRes

type PostIssueConfigUpdate = "config" :> "update" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.UpdateIssueConfigReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostIssueCategoryReorder = "category" :> "reorder" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.ReorderIssueCategoryReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostIssueOptionReorder = "option" :> "reorder" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.ReorderIssueOptionReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostIssueMessageReorder = "message" :> "reorder" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.ReorderIssueMessageReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostIssueCategoryCopy =
  "category" :> "copy" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.CopyIssueCategoryReq
    :> Post
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.CopyIssueCategoryRes

type PostIssueCategoryDefaultCopy = "category" :> "copyAllDefault" :> Post '[JSON] IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryRes

type PostIssueCategoryAllCopy =
  "category" :> "copyAll" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryReq
    :> Post
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryRes

type PostIssueChatMessage =
  Capture "issueId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) :> "chat" :> "message"
    :> ReqBody
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.SendChatMessageReq
    :> Post '[JSON] IssueManagement.Common.UI.Issue.ChatMessageItem

type GetIssueChatMessages =
  Capture "issueId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) :> "chat" :> "messages"
    :> QueryParam
         "since"
         Kernel.Prelude.UTCTime
    :> QueryParam "limit" Kernel.Prelude.Int
    :> Get
         '[JSON]
         [IssueManagement.Common.UI.Issue.ChatMessageItem]

type PostIssueChatRead =
  Capture "issueId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) :> "chat" :> "read"
    :> ReqBody
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.MarkChatReadByUserReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetIssueApiIntegrationList = "apiIntegration" :> "list" :> Get '[JSON] IssueManagement.Common.Dashboard.Issue.ApiIntegrationListRes

type PostIssueApiIntegrationUpsert =
  "apiIntegration" :> "upsert" :> ReqBody '[JSON] IssueManagement.Common.Dashboard.Issue.UpsertApiIntegrationReq
    :> Post
         '[JSON]
         IssueManagement.Common.Dashboard.Issue.UpsertApiIntegrationRes

type PostIssueApiIntegrationDelete =
  "apiIntegration"
    :> Capture
         "apiIntegrationId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueApiIntegration.IssueApiIntegration)
    :> "delete"
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetIssueFlowSimulate =
  "flow" :> "simulate" :> QueryParam "optionId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption)
    :> QueryParam
         "rideId"
         (Kernel.Types.Id.Id IssueManagement.Common.Ride)
    :> QueryParam
         "sessionId"
         Kernel.Prelude.Text
    :> MandatoryQueryParam
         "categoryId"
         (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory)
    :> Get
         '[JSON]
         IssueManagement.Common.UI.Issue.IssueOptionListRes

type GetIssueTicketDetails =
  Capture "issueReportId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) :> "ticketDetails"
    :> Get
         '[JSON]
         IssueManagement.Common.UI.Issue.IssueTicketDetailsRes

data IssueUserActionType
  = GET_ISSUE_CATEGORY_LIST
  | GET_ISSUE_LIST
  | GET_ISSUE_INFO
  | GET_ISSUE_INFO_V2
  | PUT_ISSUE_UPDATE
  | POST_ISSUE_CHAT_UPLOAD
  | POST_ISSUE_COMMENT
  | GET_ISSUE_MEDIA
  | POST_ISSUE_TICKET_STATUS_CALL_BACK
  | POST_ISSUE_CATEGORY_CREATE
  | POST_ISSUE_CATEGORY_UPDATE
  | POST_ISSUE_OPTION_CREATE
  | POST_ISSUE_OPTION_UPDATE
  | POST_ISSUE_MESSAGE_UPSERT
  | POST_ISSUE_KAPTURE_CREATE
  | GET_ISSUE_CATEGORY_DETAIL
  | GET_ISSUE_OPTION_DETAIL
  | GET_ISSUE_MESSAGE_DETAIL
  | GET_ISSUE_MESSAGE_LIST
  | GET_ISSUE_OPTION_LIST
  | DELETE_ISSUE_CATEGORY
  | DELETE_ISSUE_OPTION
  | DELETE_ISSUE_MESSAGE
  | GET_ISSUE_CATEGORY_FLOW_PREVIEW
  | GET_ISSUE_TRANSLATIONS
  | POST_ISSUE_BULK_UPSERT_TRANSLATIONS
  | GET_ISSUE_CONFIG
  | POST_ISSUE_CONFIG_UPDATE
  | POST_ISSUE_CATEGORY_REORDER
  | POST_ISSUE_OPTION_REORDER
  | POST_ISSUE_MESSAGE_REORDER
  | POST_ISSUE_CATEGORY_COPY
  | POST_ISSUE_CATEGORY_DEFAULT_COPY
  | POST_ISSUE_CATEGORY_ALL_COPY
  | POST_ISSUE_CHAT_MESSAGE
  | GET_ISSUE_CHAT_MESSAGES
  | POST_ISSUE_CHAT_READ
  | GET_ISSUE_API_INTEGRATION_LIST
  | POST_ISSUE_API_INTEGRATION_UPSERT
  | POST_ISSUE_API_INTEGRATION_DELETE
  | GET_ISSUE_FLOW_SIMULATE
  | GET_ISSUE_TICKET_DETAILS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''IssueUserActionType])
