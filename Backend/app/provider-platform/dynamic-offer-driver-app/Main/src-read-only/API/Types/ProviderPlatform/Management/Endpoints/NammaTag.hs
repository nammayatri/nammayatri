{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.NammaTag where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Lib.BehaviorTracker.Types
import qualified Lib.Yudhishthira.Types
import qualified Lib.Yudhishthira.Types.KaalChakraJobRun
import Servant

type PostNammaTagTagCreate = "tag" :> "create" :> ReqBody '[JSON] Lib.Yudhishthira.Types.CreateNammaTagRequest :> Post '[JSON] Lib.Yudhishthira.Types.CreateNammaTagResponse

type PostNammaTagTagVerify = "tag" :> "verify" :> ReqBody '[JSON] Lib.Yudhishthira.Types.VerifyNammaTagRequest :> Post '[JSON] Lib.Yudhishthira.Types.VerifyNammaTagResponse

type PostNammaTagTagUpdate = "tag" :> "update" :> ReqBody '[JSON] Lib.Yudhishthira.Types.UpdateNammaTagRequest :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteNammaTagTagDelete = "tag" :> "delete" :> MandatoryQueryParam "tagName" Kernel.Prelude.Text :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

type GetNammaTagTagAll = "tag" :> "all" :> Get '[JSON] [Lib.Yudhishthira.Types.NammaTagDetailsResp]

type GetNammaTagTagDetails = "tag" :> "details" :> MandatoryQueryParam "tagName" Kernel.Prelude.Text :> Get '[JSON] Lib.Yudhishthira.Types.NammaTagDetailsResp

type PostNammaTagQueryCreate = "query" :> "create" :> ReqBody '[JSON] Lib.Yudhishthira.Types.ChakraQueriesAPIEntity :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagQueryUpdate = "query" :> "update" :> ReqBody '[JSON] Lib.Yudhishthira.Types.ChakraQueryUpdateReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteNammaTagQueryDelete = "query" :> "delete" :> ReqBody '[JSON] Lib.Yudhishthira.Types.ChakraQueryDeleteReq :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

type GetNammaTagQueryDetails =
  "query" :> "details" :> MandatoryQueryParam "chakra" Lib.Yudhishthira.Types.Chakra :> MandatoryQueryParam "queryName" Kernel.Prelude.Text
    :> Get
         '[JSON]
         Lib.Yudhishthira.Types.ChakraQueriesAPIEntity

type PostNammaTagAppDynamicLogicVerify = "appDynamicLogic" :> "verify" :> ReqBody '[JSON] Lib.Yudhishthira.Types.AppDynamicLogicReq :> Post '[JSON] Lib.Yudhishthira.Types.AppDynamicLogicResp

type GetNammaTagAppDynamicLogic =
  "appDynamicLogic" :> QueryParam "version" Kernel.Prelude.Int :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> Get
         '[JSON]
         [Lib.Yudhishthira.Types.GetLogicsResp]

type PostNammaTagRunJob = "runJob" :> ReqBody '[JSON] Lib.Yudhishthira.Types.RunKaalChakraJobReq :> Post '[JSON] Lib.Yudhishthira.Types.RunKaalChakraJobRes

type GetNammaTagTimeBounds = "timeBounds" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain :> Get '[JSON] Lib.Yudhishthira.Types.TimeBoundResp

type PostNammaTagTimeBoundsCreate = "timeBounds" :> "create" :> ReqBody '[JSON] Lib.Yudhishthira.Types.CreateTimeBoundRequest :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteNammaTagTimeBoundsDelete =
  "timeBounds" :> "delete" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> MandatoryQueryParam
         "name"
         Kernel.Prelude.Text
    :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

type GetNammaTagAppDynamicLogicGetLogicRollout =
  "appDynamicLogic" :> "getLogicRollout" :> QueryParam "activeOnly" Kernel.Prelude.Bool
    :> QueryParam
         "timeBound"
         Kernel.Prelude.Text
    :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> Get
         '[JSON]
         [Lib.Yudhishthira.Types.LogicRolloutObject]

type PostNammaTagAppDynamicLogicUpsertLogicRollout =
  "appDynamicLogic" :> "upsertLogicRollout" :> ReqBody '[JSON] Lib.Yudhishthira.Types.LogicRolloutReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostNammaTagAppDynamicLogicBulkUpsertLogicRollout =
  "appDynamicLogic" :> "bulkUpsertLogicRollout" :> ReqBody '[JSON] Lib.Yudhishthira.Types.BulkLogicRolloutReq
    :> Post
         '[JSON]
         Lib.Yudhishthira.Types.BulkLogicRolloutResult

type GetNammaTagBehaviorStatus = "behavior" :> "status" :> Get '[JSON] Lib.Yudhishthira.Types.BehaviourStatusRes

type PostNammaTagBehaviorEnable =
  "behavior" :> "enable" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> ReqBody
         '[JSON]
         Lib.Yudhishthira.Types.EnableBehaviourReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagBehaviorDisable = "behavior" :> "disable" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagBehaviorMarkCanonical =
  "behavior" :> "markCanonical" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> ReqBody
         '[JSON]
         Lib.Yudhishthira.Types.MarkCanonicalReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagAppDynamicLogicUpdateExperimentGroup =
  "appDynamicLogic" :> "updateExperimentGroup" :> ReqBody '[JSON] Lib.Yudhishthira.Types.UpdateRolloutGroupReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type GetNammaTagAppDynamicLogicExperimentGroups =
  "appDynamicLogic" :> "experimentGroups" :> QueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> Get
         '[JSON]
         [Lib.Yudhishthira.Types.RolloutGroupInfo]

type GetNammaTagAppDynamicLogicVersions =
  "appDynamicLogic" :> "versions" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> MandatoryQueryParam
         "domain"
         Lib.Yudhishthira.Types.LogicDomain
    :> Get '[JSON] Lib.Yudhishthira.Types.AppDynamicLogicVersionResp

type GetNammaTagAppDynamicLogicWindowConfig =
  "appDynamicLogic" :> "windowConfig" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> Get
         '[JSON]
         Lib.Yudhishthira.Types.RulebookWindowConfigResp

type GetNammaTagAppDynamicLogicDomains = "appDynamicLogic" :> "domains" :> Get '[JSON] Lib.Yudhishthira.Types.AppDynamicLogicDomainResp

type GetNammaTagAppDynamicLogicDomainsAndEvents =
  "appDynamicLogic" :> "domainsAndEvents" :> QueryParam "fetchNammaTagNames" Kernel.Prelude.Bool
    :> Get
         '[JSON]
         Lib.Yudhishthira.Types.NammaTagEventsOrNammaTagNamesResp

type GetNammaTagAppDynamicLogicGetDomainSchema =
  "appDynamicLogic" :> "getDomainSchema" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> Get
         '[JSON]
         Lib.Yudhishthira.Types.DomainSchemaResp

type GetNammaTagQueryAll = "query" :> "all" :> MandatoryQueryParam "chakra" Lib.Yudhishthira.Types.Chakra :> Get '[JSON] Lib.Yudhishthira.Types.ChakraQueryResp

type PostNammaTagConfigPilotGetVersion =
  "configPilot" :> "getVersion" :> ReqBody '[JSON] Lib.Yudhishthira.Types.UiConfigRequest
    :> Post
         '[JSON]
         Lib.Yudhishthira.Types.UiConfigGetVersionResponse

type PostNammaTagConfigPilotGetConfig = "configPilot" :> "getConfig" :> ReqBody '[JSON] Lib.Yudhishthira.Types.UiConfigRequest :> Post '[JSON] Lib.Yudhishthira.Types.UiConfigResponse

type PostNammaTagConfigPilotCreateUiConfig = "configPilot" :> "createUiConfig" :> ReqBody '[JSON] Lib.Yudhishthira.Types.CreateConfigRequest :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetNammaTagConfigPilotAllConfigs = "configPilot" :> "allConfigs" :> QueryParam "underExperiment" Kernel.Prelude.Bool :> Get '[JSON] [Lib.Yudhishthira.Types.ConfigType]

type GetNammaTagConfigPilotConfigDetails = "configPilot" :> Capture "tableName" Lib.Yudhishthira.Types.ConfigType :> "configDetails" :> Get '[JSON] [Lib.Yudhishthira.Types.ConfigDetailsResp]

type GetNammaTagConfigPilotGetTableData = "configPilot" :> Capture "tableName" Lib.Yudhishthira.Types.ConfigType :> "getTableData" :> Get '[JSON] Lib.Yudhishthira.Types.TableDataResp

type GetNammaTagConfigPilotGetTableDataFromDB = "configPilot" :> Capture "tableName" Lib.Yudhishthira.Types.ConfigType :> "getTableDataFromDB" :> Get '[JSON] Lib.Yudhishthira.Types.TableDataResp

type GetNammaTagConfigPilotAllUiConfigs = "configPilot" :> "allUiConfigs" :> QueryParam "underExperiment" Kernel.Prelude.Bool :> Get '[JSON] [Lib.Yudhishthira.Types.LogicDomain]

type GetNammaTagConfigPilotUiConfigDetails =
  "configPilot" :> "uiConfigDetails" :> ReqBody '[JSON] Lib.Yudhishthira.Types.UiDevicePlatformReq
    :> Get
         '[JSON]
         [Lib.Yudhishthira.Types.ConfigDetailsResp]

type GetNammaTagConfigPilotGetUiTableData = "configPilot" :> "getUiTableData" :> ReqBody '[JSON] Lib.Yudhishthira.Types.UiDevicePlatformReq :> Get '[JSON] Lib.Yudhishthira.Types.TableDataResp

type GetNammaTagConfigPilotAlwaysOnList =
  "configPilot" :> "alwaysOnList" :> MandatoryQueryParam "domain" Lib.Yudhishthira.Types.LogicDomain
    :> Get
         '[JSON]
         Lib.Yudhishthira.Types.AlwaysOnListResp

type PostNammaTagConfigPilotActionChange = "configPilot" :> "actionChange" :> ReqBody '[JSON] Lib.Yudhishthira.Types.ActionChangeRequest :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagConfigPilotGetPatchedElement =
  "configPilot" :> "getPatchedElement" :> ReqBody '[JSON] Lib.Yudhishthira.Types.GetPatchedElementReq
    :> Post
         '[JSON]
         Lib.Yudhishthira.Types.GetPatchedElementResp

type PostNammaTagConfigPilotGetConfigWithDimensions =
  "configPilot" :> Capture "configType" Lib.Yudhishthira.Types.ConfigType :> "getConfigWithDimensions"
    :> ReqBody
         '[JSON]
         Lib.Yudhishthira.Types.ConfigPilotGetConfigRequest
    :> Post '[JSON] Lib.Yudhishthira.Types.TableDataResp

type GetNammaTagConfigPilotGetDimensionSchema =
  "configPilot" :> Capture "configType" Lib.Yudhishthira.Types.ConfigType :> "getDimensionSchema"
    :> Get
         '[JSON]
         Lib.Yudhishthira.Types.DomainSchemaResp

type PostNammaTagConfigPilotCreateRow =
  "configPilot" :> Capture "configType" Lib.Yudhishthira.Types.ConfigType :> "createRow"
    :> ReqBody
         '[JSON]
         Lib.Yudhishthira.Types.ConfigPilotCreateRowRequest
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagConfigPilotVerify =
  "configPilot" :> Capture "configType" Lib.Yudhishthira.Types.ConfigType :> "verify"
    :> ReqBody
         '[JSON]
         Lib.Yudhishthira.Types.ConfigPilotVerifyReq
    :> Post '[JSON] Lib.Yudhishthira.Types.AppDynamicLogicResp

type PostNammaTagConfigPilotUpsertLogicRollout =
  "configPilot" :> Capture "configType" Lib.Yudhishthira.Types.ConfigType :> "upsertLogicRollout"
    :> ReqBody
         '[JSON]
         Lib.Yudhishthira.Types.ConfigPilotRolloutReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagConfigPilotRolloutAction =
  "configPilot" :> Capture "configType" Lib.Yudhishthira.Types.ConfigType :> "rolloutAction"
    :> ReqBody
         '[JSON]
         Lib.Yudhishthira.Types.ConfigPilotActionChangeRequest
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetNammaTagBehaviorVisibility =
  "behaviorVisibility" :> Capture "entityType" Kernel.Prelude.Text :> Capture "entityId" Kernel.Prelude.Text
    :> Get
         '[JSON]
         Lib.BehaviorTracker.Types.EntityBehaviorVisibility

type GetNammaTagChakraRuns =
  "chakra" :> "runs" :> QueryParam "from" Kernel.Prelude.UTCTime :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam "status" Lib.Yudhishthira.Types.KaalChakraJobRun.KaalChakraJobRunStatus
    :> QueryParam
         "to"
         Kernel.Prelude.UTCTime
    :> MandatoryQueryParam
         "chakra"
         Lib.Yudhishthira.Types.Chakra
    :> Get
         '[JSON]
         Lib.Yudhishthira.Types.ChakraRunListRes

type GetNammaTagChakraRun = "chakra" :> "run" :> Capture "eventId" Kernel.Prelude.Text :> Get '[JSON] Lib.Yudhishthira.Types.ChakraRunDetailRes

type PostNammaTagChakraJobsReschedule = "chakra" :> "jobs" :> "reschedule" :> ReqBody '[JSON] Lib.Yudhishthira.Types.ChakraJobRescheduleReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagChakraJobsCancel = "chakra" :> "jobs" :> "cancel" :> ReqBody '[JSON] Lib.Yudhishthira.Types.ChakraJobCancelReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostNammaTagChakraJobsDelete = "chakra" :> "jobs" :> "delete" :> ReqBody '[JSON] Lib.Yudhishthira.Types.ChakraJobDeleteReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetNammaTagChakraJobsUpcoming = "chakra" :> "jobs" :> "upcoming" :> Get '[JSON] Lib.Yudhishthira.Types.ChakraUpcomingJobsRes

data NammaTagUserActionType
  = POST_NAMMA_TAG_TAG_CREATE
  | POST_NAMMA_TAG_TAG_VERIFY
  | POST_NAMMA_TAG_TAG_UPDATE
  | DELETE_NAMMA_TAG_TAG_DELETE
  | GET_NAMMA_TAG_TAG_ALL
  | GET_NAMMA_TAG_TAG_DETAILS
  | POST_NAMMA_TAG_QUERY_CREATE
  | POST_NAMMA_TAG_QUERY_UPDATE
  | DELETE_NAMMA_TAG_QUERY_DELETE
  | GET_NAMMA_TAG_QUERY_DETAILS
  | POST_NAMMA_TAG_APP_DYNAMIC_LOGIC_VERIFY
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC
  | POST_NAMMA_TAG_RUN_JOB
  | GET_NAMMA_TAG_TIME_BOUNDS
  | POST_NAMMA_TAG_TIME_BOUNDS_CREATE
  | DELETE_NAMMA_TAG_TIME_BOUNDS_DELETE
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC_GET_LOGIC_ROLLOUT
  | POST_NAMMA_TAG_APP_DYNAMIC_LOGIC_UPSERT_LOGIC_ROLLOUT
  | POST_NAMMA_TAG_APP_DYNAMIC_LOGIC_BULK_UPSERT_LOGIC_ROLLOUT
  | GET_NAMMA_TAG_BEHAVIOR_STATUS
  | POST_NAMMA_TAG_BEHAVIOR_ENABLE
  | POST_NAMMA_TAG_BEHAVIOR_DISABLE
  | POST_NAMMA_TAG_BEHAVIOR_MARK_CANONICAL
  | POST_NAMMA_TAG_APP_DYNAMIC_LOGIC_UPDATE_EXPERIMENT_GROUP
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC_EXPERIMENT_GROUPS
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC_VERSIONS
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC_WINDOW_CONFIG
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC_DOMAINS
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC_DOMAINS_AND_EVENTS
  | GET_NAMMA_TAG_APP_DYNAMIC_LOGIC_GET_DOMAIN_SCHEMA
  | GET_NAMMA_TAG_QUERY_ALL
  | POST_NAMMA_TAG_CONFIG_PILOT_GET_VERSION
  | POST_NAMMA_TAG_CONFIG_PILOT_GET_CONFIG
  | POST_NAMMA_TAG_CONFIG_PILOT_CREATE_UI_CONFIG
  | GET_NAMMA_TAG_CONFIG_PILOT_ALL_CONFIGS
  | GET_NAMMA_TAG_CONFIG_PILOT_CONFIG_DETAILS
  | GET_NAMMA_TAG_CONFIG_PILOT_GET_TABLE_DATA
  | GET_NAMMA_TAG_CONFIG_PILOT_GET_TABLE_DATA_FROM_DB
  | GET_NAMMA_TAG_CONFIG_PILOT_ALL_UI_CONFIGS
  | GET_NAMMA_TAG_CONFIG_PILOT_UI_CONFIG_DETAILS
  | GET_NAMMA_TAG_CONFIG_PILOT_GET_UI_TABLE_DATA
  | GET_NAMMA_TAG_CONFIG_PILOT_ALWAYS_ON_LIST
  | POST_NAMMA_TAG_CONFIG_PILOT_ACTION_CHANGE
  | POST_NAMMA_TAG_CONFIG_PILOT_GET_PATCHED_ELEMENT
  | POST_NAMMA_TAG_CONFIG_PILOT_GET_CONFIG_WITH_DIMENSIONS
  | GET_NAMMA_TAG_CONFIG_PILOT_GET_DIMENSION_SCHEMA
  | POST_NAMMA_TAG_CONFIG_PILOT_CREATE_ROW
  | POST_NAMMA_TAG_CONFIG_PILOT_VERIFY
  | POST_NAMMA_TAG_CONFIG_PILOT_UPSERT_LOGIC_ROLLOUT
  | POST_NAMMA_TAG_CONFIG_PILOT_ROLLOUT_ACTION
  | GET_NAMMA_TAG_BEHAVIOR_VISIBILITY
  | GET_NAMMA_TAG_CHAKRA_RUNS
  | GET_NAMMA_TAG_CHAKRA_RUN
  | POST_NAMMA_TAG_CHAKRA_JOBS_RESCHEDULE
  | POST_NAMMA_TAG_CHAKRA_JOBS_CANCEL
  | POST_NAMMA_TAG_CHAKRA_JOBS_DELETE
  | GET_NAMMA_TAG_CHAKRA_JOBS_UPCOMING
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''NammaTagUserActionType])
