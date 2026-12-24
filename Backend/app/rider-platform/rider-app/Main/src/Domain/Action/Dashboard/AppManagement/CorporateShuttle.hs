-- | Control centre: the corporate shuttle's routes, sessions, runs and ops' decisions (API spec
-- RiderPlatform/AppManagement/API/CorporateShuttle.yaml). The work is SharedLogic.CorporateShuttle.Sessions'; this maps
-- the endpoints onto it.
module Domain.Action.Dashboard.AppManagement.CorporateShuttle
  ( getCorporateShuttlePublishedRoutes,
    postCorporateShuttleRoutesPublish,
    getCorporateShuttleSubscriptions,
    getCorporateShuttleSessionStatus,
    postCorporateShuttleSessionFinalise,
    postCorporateShuttleSessionReset,
    postCorporateShuttleSessionInGims,
    getCorporateShuttleHistory,
    postCorporateShuttleRequestsGimsCheck,
    getCorporateShuttleCompaniesStopMode,
    postCorporateShuttleCompaniesStopMode,
    postCorporateShuttleManualRuns,
    postCorporateShuttleRequestsDecisions,
    postCorporateShuttleSessionReplan,
  )
where

import qualified API.Types.Dashboard.AppManagement.CorporateShuttle as ShuttleAPI
import Data.Time (Day)
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Environment
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess)
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import qualified SharedLogic.CorporateShuttle.Sessions as Sessions

getCorporateShuttlePublishedRoutes :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Text -> Maybe Bool -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleAPI.ShuttlePublishedRoutesResp
getCorporateShuttlePublishedRoutes = Sessions.publishedRoutesOf

postCorporateShuttleRoutesPublish :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Bool -> Maybe Day -> ShuttleAPI.ShuttleRoutesPublishReq -> Environment.Flow ShuttleAPI.ShuttleRoutesPublishResp
postCorporateShuttleRoutesPublish = Sessions.publishGtfs

getCorporateShuttleSubscriptions :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleAPI.ShuttleSubscriptionListResp
getCorporateShuttleSubscriptions = Sessions.riderSubscriptions

getCorporateShuttleSessionStatus :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleAPI.ShuttleSessionStatusResp
getCorporateShuttleSessionStatus = Sessions.sessionStatusOf

postCorporateShuttleSessionFinalise :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Text -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow APISuccess
postCorporateShuttleSessionFinalise = Sessions.finaliseSessionNow

postCorporateShuttleSessionReset :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow APISuccess
postCorporateShuttleSessionReset = Sessions.resetSessionPlan

postCorporateShuttleSessionInGims :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow APISuccess
postCorporateShuttleSessionInGims = Sessions.markSessionInGims

getCorporateShuttleHistory :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> Day -> Environment.Flow ShuttleAPI.ShuttleHistoryResp
getCorporateShuttleHistory = Sessions.sessionHistory

postCorporateShuttleRequestsGimsCheck :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleStopGimsCheckReq -> Environment.Flow ShuttleAPI.ShuttleStopGimsCheckResp
postCorporateShuttleRequestsGimsCheck = Sessions.gimsCheckRequests

getCorporateShuttleCompaniesStopMode :: Id.ShortId DMerchant.Merchant -> Context.City -> Environment.Flow ShuttleAPI.ShuttleCompanyStopModeListResp
getCorporateShuttleCompaniesStopMode = Sessions.companyStopModes

postCorporateShuttleCompaniesStopMode :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleCompanyStopModeReq -> Environment.Flow APISuccess
postCorporateShuttleCompaniesStopMode = Sessions.setCompanyStopMode

postCorporateShuttleManualRuns :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleManualRunsReq -> Environment.Flow ShuttleAPI.ShuttleManualRunsResp
postCorporateShuttleManualRuns = Sessions.runManualSession

postCorporateShuttleRequestsDecisions :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleRequestDecisionsReq -> Environment.Flow APISuccess
postCorporateShuttleRequestsDecisions = Sessions.saveRequestDecisions

postCorporateShuttleSessionReplan :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleRideChangesReq -> Environment.Flow ShuttleAPI.ShuttleRideChangesResp
postCorporateShuttleSessionReplan = Sessions.replanSessionRides
