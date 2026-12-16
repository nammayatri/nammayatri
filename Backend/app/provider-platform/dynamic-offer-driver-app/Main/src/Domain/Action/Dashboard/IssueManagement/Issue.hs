module Domain.Action.Dashboard.IssueManagement.Issue
  ( getIssueCategoryList,
    getIssueList,
    getIssueInfo,
    getIssueInfoV2,
    putIssueUpdate,
    postIssueComment,
    getIssueMedia,
    postIssueTicketStatusCallBack,
    postIssueCategoryCreate,
    postIssueCategoryUpdate,
    postIssueOptionCreate,
    postIssueOptionUpdate,
    postIssueMessageUpsert,
    -- New Admin Content Management APIs
    getIssueCategoryDetail,
    getIssueOptionDetail,
    getIssueMessageDetail,
    getIssueMessageList,
    getIssueOptionList,
    deleteIssueCategory,
    deleteIssueOption,
    deleteIssueMessage,
    getIssueCategoryFlowPreview,
    getIssueTranslations,
    postIssueBulkUpsertTranslations,
    getIssueConfig,
    postIssueConfigUpdate,
    postIssueCategoryReorder,
    postIssueOptionReorder,
    postIssueMessageReorder,
    postIssueCategoryCopy,
    postIssueCategoryDefaultCopy,
    postIssueCategoryAllCopy,
    -- Live chat APIs
    postIssueChatMessage,
    getIssueChatMessages,
    postIssueChatRead,
    postIssueChatUpload,
    -- IGM Dashboard APIs
    getIGMIssueTrail,
    postIGMIssueTriggerActionUpdate,
    getIssueTicketDetails,
  )
where

import qualified API.UI.Issue as AUI
import qualified Data.Aeson
import qualified Domain.Types.Merchant
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Common as Common
import qualified IssueManagement.Common.Dashboard.Issue
import qualified IssueManagement.Common.UI.Issue
import qualified IssueManagement.Domain.Action.Dashboard.Issue as DIssue
import qualified IssueManagement.Domain.Action.UI.Issue as DAI
import qualified IssueManagement.Domain.Types.Issue.IssueCategory
import qualified IssueManagement.Domain.Types.Issue.IssueMessage
import qualified IssueManagement.Domain.Types.Issue.IssueOption
import qualified IssueManagement.Domain.Types.Issue.IssueReport
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIR
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Error
import qualified Kernel.Types.Id
import qualified Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import qualified Lib.Yudhishthira.Types as LYT
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Tools.DynamicLogic as DynamicLogic
import qualified Tools.Fields as Fields

dashboardIssueHandle :: DAI.ServiceHandle Environment.Flow
dashboardIssueHandle = AUI.driverIssueHandle

getIssueCategoryList ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueCategoryListRes
getIssueCategoryList (Kernel.Types.Id.ShortId merchantShortId) opCity =
  DIssue.issueCategoryList (Kernel.Types.Id.ShortId merchantShortId) opCity dashboardIssueHandle Common.DRIVER

getIssueList ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Common.IssueStatus ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Common.Ride) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueReportListResponse
getIssueList (Kernel.Types.Id.ShortId merchantShortId) opCity mbLimit mbOffset mbStatus mbCategoryId mbCategoryName mbAssignee mbCountryCode mbMobileNumber mbRideShortId mbDescriptionSearch mbFromDate mbToDate =
  DIssue.issueList (Kernel.Types.Id.ShortId merchantShortId) opCity mbLimit mbOffset mbStatus (Kernel.Types.Id.cast <$> mbCategoryId) mbCategoryName mbAssignee mbCountryCode mbMobileNumber mbRideShortId mbDescriptionSearch mbFromDate mbToDate dashboardIssueHandle Common.DRIVER

getIssueInfo ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueInfoDRes
getIssueInfo (Kernel.Types.Id.ShortId merchantShortId) opCity issueReportId =
  DIssue.issueInfo (Kernel.Types.Id.ShortId merchantShortId) opCity (Just issueReportId) Nothing dashboardIssueHandle Common.DRIVER

getIssueInfoV2 ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId IssueManagement.Domain.Types.Issue.IssueReport.IssueReport) ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueInfoDRes
getIssueInfoV2 (Kernel.Types.Id.ShortId merchantShortId) opCity mbIssueReportId mbIssueReportShortId =
  DIssue.issueInfo (Kernel.Types.Id.ShortId merchantShortId) opCity mbIssueReportId mbIssueReportShortId dashboardIssueHandle Common.DRIVER

putIssueUpdate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  IssueManagement.Common.Dashboard.Issue.IssueUpdateByUserReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
putIssueUpdate (Kernel.Types.Id.ShortId merchantShortId) opCity issueReportId req =
  DIssue.issueUpdate (Kernel.Types.Id.ShortId merchantShortId) opCity (Kernel.Types.Id.cast issueReportId) dashboardIssueHandle Common.DRIVER req

postIssueComment ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  IssueManagement.Common.Dashboard.Issue.IssueAddCommentByUserReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueComment (Kernel.Types.Id.ShortId merchantShortId) opCity issueReportId req =
  DIssue.issueAddComment (Kernel.Types.Id.ShortId merchantShortId) opCity (Kernel.Types.Id.cast issueReportId) dashboardIssueHandle req

getIssueMedia ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Environment.Flow Kernel.Prelude.Text
getIssueMedia (Kernel.Types.Id.ShortId merchantShortId) _opCity = DIssue.issueFetchMedia (Kernel.Types.Id.ShortId merchantShortId)

postIssueChatUpload ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.UI.Issue.IssueMediaUploadReq ->
  Environment.Flow IssueManagement.Common.UI.Issue.IssueMediaUploadRes
postIssueChatUpload (Kernel.Types.Id.ShortId merchantShortId) opCity req =
  DIssue.issueChatUpload (Kernel.Types.Id.ShortId merchantShortId) opCity dashboardIssueHandle req Common.DRIVER

postIssueTicketStatusCallBack ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Data.Aeson.Value ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueTicketStatusCallBack (Kernel.Types.Id.ShortId _merchantShortId) _opCity req = DIssue.ticketStatusCallBack req dashboardIssueHandle Common.DRIVER

postIssueCategoryCreate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.CreateIssueCategoryReq ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.CreateIssueCategoryRes
postIssueCategoryCreate (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.createIssueCategory (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

postIssueCategoryUpdate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory ->
  IssueManagement.Common.Dashboard.Issue.UpdateIssueCategoryReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueCategoryUpdate (Kernel.Types.Id.ShortId merchantShortId) city issueCategoryId req =
  DIssue.updateIssueCategory (Kernel.Types.Id.ShortId merchantShortId) city issueCategoryId req dashboardIssueHandle Common.DRIVER

postIssueOptionCreate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage ->
  IssueManagement.Common.Dashboard.Issue.CreateIssueOptionReq ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.CreateIssueOptionRes
postIssueOptionCreate (Kernel.Types.Id.ShortId merchantShortId) city issueCategoryId issueMessageId req =
  DIssue.createIssueOption (Kernel.Types.Id.ShortId merchantShortId) city Nothing issueCategoryId issueMessageId dashboardIssueHandle req Common.DRIVER

postIssueOptionUpdate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption ->
  IssueManagement.Common.Dashboard.Issue.UpdateIssueOptionReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueOptionUpdate (Kernel.Types.Id.ShortId merchantShortId) city issueOptionId req =
  DIssue.updateIssueOption (Kernel.Types.Id.ShortId merchantShortId) city issueOptionId req dashboardIssueHandle Common.DRIVER

postIssueMessageUpsert ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.UpsertIssueMessageReq ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.UpsertIssueMessageRes
postIssueMessageUpsert (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.upsertIssueMessage (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

-----------------------------------------------------------
-- New Admin Content Management APIs ----------------------

getIssueCategoryDetail ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueCategoryDetailRes
getIssueCategoryDetail (Kernel.Types.Id.ShortId merchantShortId) city categoryId mbLanguage =
  DIssue.getCategoryDetail (Kernel.Types.Id.ShortId merchantShortId) city categoryId mbLanguage dashboardIssueHandle Common.DRIVER

getIssueOptionDetail ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueOptionDetailRes
getIssueOptionDetail (Kernel.Types.Id.ShortId merchantShortId) city optionId mbLanguage =
  DIssue.getOptionDetail (Kernel.Types.Id.ShortId merchantShortId) city optionId mbLanguage dashboardIssueHandle Common.DRIVER

getIssueMessageDetail ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueMessageDetailRes
getIssueMessageDetail (Kernel.Types.Id.ShortId merchantShortId) city messageId mbLanguage =
  DIssue.getMessageDetail (Kernel.Types.Id.ShortId merchantShortId) city messageId mbLanguage dashboardIssueHandle Common.DRIVER

getIssueMessageList ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueMessageListRes
getIssueMessageList (Kernel.Types.Id.ShortId merchantShortId) city mbCategoryId mbOptionId mbIsActive mbLanguage =
  DIssue.listMessages (Kernel.Types.Id.ShortId merchantShortId) city mbCategoryId mbOptionId mbIsActive mbLanguage dashboardIssueHandle Common.DRIVER

getIssueOptionList ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory) ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueOptionListDRes
getIssueOptionList (Kernel.Types.Id.ShortId merchantShortId) city mbCategoryId mbMessageId mbIsActive mbLanguage =
  DIssue.listOptions (Kernel.Types.Id.ShortId merchantShortId) city mbCategoryId mbMessageId mbIsActive mbLanguage dashboardIssueHandle Common.DRIVER

deleteIssueCategory ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
deleteIssueCategory (Kernel.Types.Id.ShortId merchantShortId) city categoryId =
  DIssue.deleteIssueCategory (Kernel.Types.Id.ShortId merchantShortId) city categoryId dashboardIssueHandle Common.DRIVER

deleteIssueOption ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueOption.IssueOption ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
deleteIssueOption (Kernel.Types.Id.ShortId merchantShortId) city optionId =
  DIssue.deleteIssueOption (Kernel.Types.Id.ShortId merchantShortId) city optionId dashboardIssueHandle Common.DRIVER

deleteIssueMessage ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueMessage.IssueMessage ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
deleteIssueMessage (Kernel.Types.Id.ShortId merchantShortId) city messageId =
  DIssue.deleteIssueMessage (Kernel.Types.Id.ShortId merchantShortId) city messageId dashboardIssueHandle Common.DRIVER

getIssueCategoryFlowPreview ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueCategory.IssueCategory ->
  Kernel.Prelude.Maybe Kernel.External.Types.Language ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueCategoryFlowPreviewRes
getIssueCategoryFlowPreview (Kernel.Types.Id.ShortId merchantShortId) city categoryId mbLanguage =
  DIssue.previewCategoryFlow (Kernel.Types.Id.ShortId merchantShortId) city categoryId mbLanguage dashboardIssueHandle Common.DRIVER

getIssueTranslations ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueTranslationListRes
getIssueTranslations (Kernel.Types.Id.ShortId merchantShortId) city sentence =
  DIssue.getTranslations (Kernel.Types.Id.ShortId merchantShortId) city sentence dashboardIssueHandle Common.DRIVER

postIssueBulkUpsertTranslations ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.BulkUpsertTranslationsReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueBulkUpsertTranslations (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.bulkUpsertTranslations (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

getIssueConfig ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IssueConfigRes
getIssueConfig (Kernel.Types.Id.ShortId merchantShortId) city =
  DIssue.getIssueConfig (Kernel.Types.Id.ShortId merchantShortId) city dashboardIssueHandle Common.DRIVER

postIssueConfigUpdate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.UpdateIssueConfigReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueConfigUpdate (Kernel.Types.Id.ShortId merchantShortId) city req = do
  res <- DIssue.updateIssueConfig (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER
  -- also clear the config-pilot caches the app reads IssueConfig through
  merchantOpCity <-
    CQMOC.findByMerchantShortIdAndCity (Kernel.Types.Id.ShortId merchantShortId) city
      >>= Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.MerchantOperatingCityNotFound $ "merchant-short-Id-" <> merchantShortId <> "-city-" <> show city)
  DynamicLogic.deleteConfigHashKey (Kernel.Types.Id.cast merchantOpCity.id) (LYT.DRIVER_CONFIG LYT.IssueConfig)
  invalidateConfigInMem LYT.IssueConfigDriver
  pure res

postIssueCategoryReorder ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.ReorderIssueCategoryReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueCategoryReorder (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.reorderCategories (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

postIssueOptionReorder ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.ReorderIssueOptionReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueOptionReorder (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.reorderOptions (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

postIssueMessageReorder ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.ReorderIssueMessageReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueMessageReorder (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.reorderMessages (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

postIssueCategoryCopy ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.CopyIssueCategoryReq ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.CopyIssueCategoryRes
postIssueCategoryCopy (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.copyIssueCategory (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

postIssueCategoryDefaultCopy ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryRes
postIssueCategoryDefaultCopy (Kernel.Types.Id.ShortId merchantShortId) city =
  DIssue.copyAllDefaultIssueCategories (Kernel.Types.Id.ShortId merchantShortId) city dashboardIssueHandle Common.DRIVER

postIssueCategoryAllCopy ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryReq ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.CopyAllIssueCategoryRes
postIssueCategoryAllCopy (Kernel.Types.Id.ShortId merchantShortId) city req =
  DIssue.copyAllIssueCategories (Kernel.Types.Id.ShortId merchantShortId) city req dashboardIssueHandle Common.DRIVER

-----------------------------------------------------------
-- Live chat APIs ------------------------------------------

postIssueChatMessage ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  IssueManagement.Common.Dashboard.Issue.SendChatMessageByUserReq ->
  Environment.Flow IssueManagement.Common.UI.Issue.ChatMessageItem
postIssueChatMessage (Kernel.Types.Id.ShortId merchantShortId) city issueReportId req =
  DIssue.sendDashboardChatMessage
    (Kernel.Types.Id.ShortId merchantShortId)
    city
    (Kernel.Types.Id.cast issueReportId)
    dashboardIssueHandle
    Common.DRIVER
    (Just "Control Centre Agent")
    req

getIssueChatMessages ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Environment.Flow [IssueManagement.Common.UI.Issue.ChatMessageItem]
getIssueChatMessages (Kernel.Types.Id.ShortId merchantShortId) city issueReportId mbSince mbLimit =
  DIssue.listDashboardChatMessages
    (Kernel.Types.Id.ShortId merchantShortId)
    city
    (Kernel.Types.Id.cast issueReportId)
    dashboardIssueHandle
    Common.DRIVER
    mbSince
    mbLimit

postIssueChatRead ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  IssueManagement.Common.Dashboard.Issue.MarkChatReadByUserReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIssueChatRead (Kernel.Types.Id.ShortId merchantShortId) city issueReportId req =
  DIssue.markDashboardChatRead
    (Kernel.Types.Id.ShortId merchantShortId)
    city
    (Kernel.Types.Id.cast issueReportId)
    dashboardIssueHandle
    Common.DRIVER
    req

getIGMIssueTrail ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  Environment.Flow IssueManagement.Common.Dashboard.Issue.IgmIssueData
getIGMIssueTrail (Kernel.Types.Id.ShortId merchantShortId) opCity issueReportId =
  DIssue.igmIssueGetTrail (Kernel.Types.Id.ShortId merchantShortId) opCity (Kernel.Types.Id.cast issueReportId) dashboardIssueHandle

postIGMIssueTriggerActionUpdate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport ->
  IssueManagement.Common.Dashboard.Issue.IgmRespondentActionPayload ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postIGMIssueTriggerActionUpdate (Kernel.Types.Id.ShortId merchantShortId) opCity issueReportId req =
  DIssue.igmIssueTriggerActionUpdate (Kernel.Types.Id.ShortId merchantShortId) opCity (Kernel.Types.Id.cast issueReportId) dashboardIssueHandle req

getIssueTicketDetails :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport -> Environment.Flow IssueManagement.Common.UI.Issue.IssueTicketDetailsRes)
getIssueTicketDetails (Kernel.Types.Id.ShortId merchantShortId) opCity issueReportId = do
  issueReport <- QIR.findById issueReportId >>= Kernel.Utils.Common.fromMaybeM (Kernel.Types.Error.InvalidRequest "Issue report not found")
  void $ DIssue.checkMerchantCityAccess (Kernel.Types.Id.ShortId merchantShortId) opCity issueReport Nothing dashboardIssueHandle
  DAI.getTicketDetails issueReportId dashboardIssueHandle True
