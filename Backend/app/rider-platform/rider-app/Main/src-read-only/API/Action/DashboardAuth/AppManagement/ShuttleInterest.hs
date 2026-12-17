{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.ShuttleInterest
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.ShuttleInterest
import qualified Control.Lens
import qualified Data.Time
import qualified Domain.Action.Dashboard.AppManagement.ShuttleInterest
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.PassOrganization
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.ShuttleInterest
import qualified "this" Domain.Types.ShuttleTrip
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "shuttleInterest" :> (GetShuttleInterestList :<|> GetShuttleInterestMapPoints :<|> GetShuttleInterestPublishedRoutes :<|> PostShuttleInterestShuttleRoutesPublish :<|> GetShuttleInterestSubscriptions :<|> GetShuttleInterestSessionStatus :<|> GetShuttleInterestAnalysis :<|> PostShuttleInterestAnalysisCancel :<|> PostShuttleInterestSessionSelect :<|> PostShuttleInterestSessionReset :<|> PostShuttleInterestSessionInGims :<|> GetShuttleInterestHistory :<|> PostShuttleInterestSessionWindow :<|> GetShuttleInterestStopRequests :<|> PostShuttleInterestStopRequestsReview :<|> PostShuttleInterestStopRequestsGimsCheck :<|> GetShuttleInterestCompaniesStopMode :<|> PostShuttleInterestCompaniesStopMode :<|> PostShuttleInterestManualRuns :<|> PostShuttleInterestRequestsDecisions :<|> PostShuttleInterestPublishedRoutesWithEdits :<|> PostShuttleInterestSessionReplan)

type GetShuttleInterestList =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_LIST"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestList

type GetShuttleInterestMapPoints =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_MAP_POINTS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestMapPoints

type GetShuttleInterestPublishedRoutes =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_PUBLISHED_ROUTES"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestPublishedRoutes

type PostShuttleInterestShuttleRoutesPublish =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SHUTTLE_ROUTES_PUBLISH"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestShuttleRoutesPublish

type GetShuttleInterestSubscriptions =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_SUBSCRIPTIONS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestSubscriptions

type GetShuttleInterestSessionStatus =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_SESSION_STATUS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestSessionStatus

type GetShuttleInterestAnalysis =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_ANALYSIS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestAnalysis

type PostShuttleInterestAnalysisCancel =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_ANALYSIS_CANCEL"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestAnalysisCancel

type PostShuttleInterestSessionSelect =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_SELECT"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestSessionSelect

type PostShuttleInterestSessionReset =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_RESET"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestSessionReset

type PostShuttleInterestSessionInGims =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_IN_GIMS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestSessionInGims

type GetShuttleInterestHistory =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_HISTORY"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestHistory

type PostShuttleInterestSessionWindow =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_WINDOW"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestSessionWindow

type GetShuttleInterestStopRequests =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_STOP_REQUESTS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestStopRequests

type PostShuttleInterestStopRequestsReview =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_STOP_REQUESTS_REVIEW"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestStopRequestsReview

type PostShuttleInterestStopRequestsGimsCheck =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_STOP_REQUESTS_GIMS_CHECK"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestStopRequestsGimsCheck

type GetShuttleInterestCompaniesStopMode =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_COMPANIES_STOP_MODE"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.GetShuttleInterestCompaniesStopMode

type PostShuttleInterestCompaniesStopMode =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_COMPANIES_STOP_MODE"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestCompaniesStopMode

type PostShuttleInterestManualRuns =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_MANUAL_RUNS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestManualRuns

type PostShuttleInterestRequestsDecisions =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_REQUESTS_DECISIONS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestRequestsDecisions

type PostShuttleInterestPublishedRoutesWithEdits =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_PUBLISHED_ROUTES_WITH_EDITS"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestPublishedRoutesWithEdits

type PostShuttleInterestSessionReplan =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_REPLAN"
    :> API.Types.Dashboard.AppManagement.ShuttleInterest.PostShuttleInterestSessionReplan

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getShuttleInterestList merchantId city :<|> getShuttleInterestMapPoints merchantId city :<|> getShuttleInterestPublishedRoutes merchantId city :<|> postShuttleInterestShuttleRoutesPublish merchantId city :<|> getShuttleInterestSubscriptions merchantId city :<|> getShuttleInterestSessionStatus merchantId city :<|> getShuttleInterestAnalysis merchantId city :<|> postShuttleInterestAnalysisCancel merchantId city :<|> postShuttleInterestSessionSelect merchantId city :<|> postShuttleInterestSessionReset merchantId city :<|> postShuttleInterestSessionInGims merchantId city :<|> getShuttleInterestHistory merchantId city :<|> postShuttleInterestSessionWindow merchantId city :<|> getShuttleInterestStopRequests merchantId city :<|> postShuttleInterestStopRequestsReview merchantId city :<|> postShuttleInterestStopRequestsGimsCheck merchantId city :<|> getShuttleInterestCompaniesStopMode merchantId city :<|> postShuttleInterestCompaniesStopMode merchantId city :<|> postShuttleInterestManualRuns merchantId city :<|> postShuttleInterestRequestsDecisions merchantId city :<|> postShuttleInterestPublishedRoutesWithEdits merchantId city :<|> postShuttleInterestSessionReplan merchantId city

getShuttleInterestList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleInterestListResp
getShuttleInterestList merchantShortId opCity dashboardUser passOrganizationId companyDomain limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestList merchantShortId opCity passOrganizationId companyDomain limit offset
    )

getShuttleInterestMapPoints :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleInterestMapResp
getShuttleInterestMapPoints merchantShortId opCity dashboardUser passOrganizationId companyDomain =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestMapPoints merchantShortId opCity passOrganizationId companyDomain
    )

getShuttleInterestPublishedRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Data.Time.Day -> Kernel.Prelude.Maybe Domain.Types.ShuttleTrip.ShuttleSession -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttlePublishedRoutesResp
getShuttleInterestPublishedRoutes merchantShortId opCity dashboardUser day subscribedOnly serviceDate session replan =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestPublishedRoutes merchantShortId opCity day subscribedOnly serviceDate session replan
    )

postShuttleInterestShuttleRoutesPublish :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Data.Time.Day -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleRoutesPublishResp
postShuttleInterestShuttleRoutesPublish merchantShortId opCity dashboardUser subscribedOnly serviceDate =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SHUTTLE_ROUTES_PUBLISH" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestShuttleRoutesPublish merchantShortId opCity subscribedOnly serviceDate
    )

getShuttleInterestSubscriptions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Data.Time.Day -> Kernel.Prelude.Maybe Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleSubscriptionListResp
getShuttleInterestSubscriptions merchantShortId opCity dashboardUser serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestSubscriptions merchantShortId opCity serviceDate session
    )

getShuttleInterestSessionStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleSessionStatusResp
getShuttleInterestSessionStatus merchantShortId opCity dashboardUser serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestSessionStatus merchantShortId opCity serviceDate session
    )

getShuttleInterestAnalysis :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleAnalysisResp
getShuttleInterestAnalysis merchantShortId opCity dashboardUser recompute serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestAnalysis merchantShortId opCity recompute serviceDate session
    )

postShuttleInterestAnalysisCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Kernel.Prelude.Bool -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestAnalysisCancel merchantShortId opCity dashboardUser personId serviceDate session cancel =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_ANALYSIS_CANCEL" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestAnalysisCancel merchantShortId opCity personId serviceDate session cancel
    )

postShuttleInterestSessionSelect :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestSessionSelect merchantShortId opCity dashboardUser serviceDate session plan =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_SELECT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionSelect merchantShortId opCity serviceDate session plan
    )

postShuttleInterestSessionReset :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestSessionReset merchantShortId opCity dashboardUser serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_RESET" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionReset merchantShortId opCity serviceDate session
    )

postShuttleInterestSessionInGims :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestSessionInGims merchantShortId opCity dashboardUser serviceDate session what =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_IN_GIMS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionInGims merchantShortId opCity serviceDate session what
    )

getShuttleInterestHistory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Data.Time.Day -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleHistoryResp
getShuttleInterestHistory merchantShortId opCity dashboardUser from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestHistory merchantShortId opCity from to
    )

postShuttleInterestSessionWindow :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Kernel.Prelude.Int -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestSessionWindow merchantShortId opCity dashboardUser serviceDate session minutes =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_WINDOW" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionWindow merchantShortId opCity serviceDate session minutes
    )

getShuttleInterestStopRequests :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopStatus -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleStopRequestListResp
getShuttleInterestStopRequests merchantShortId opCity dashboardUser status passOrganizationId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestStopRequests merchantShortId opCity status passOrganizationId
    )

postShuttleInterestStopRequestsReview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleStopRequestReviewReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestStopRequestsReview merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_STOP_REQUESTS_REVIEW" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestStopRequestsReview merchantShortId opCity req
    )

postShuttleInterestStopRequestsGimsCheck :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleStopGimsCheckReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleStopGimsCheckResp
postShuttleInterestStopRequestsGimsCheck merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_STOP_REQUESTS_GIMS_CHECK" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestStopRequestsGimsCheck merchantShortId opCity req
    )

getShuttleInterestCompaniesStopMode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleCompanyStopModeListResp
getShuttleInterestCompaniesStopMode merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestCompaniesStopMode merchantShortId opCity
    )

postShuttleInterestCompaniesStopMode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleCompanyStopModeReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestCompaniesStopMode merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_COMPANIES_STOP_MODE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestCompaniesStopMode merchantShortId opCity req
    )

postShuttleInterestManualRuns :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleManualRunsReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleManualRunsResp
postShuttleInterestManualRuns merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_MANUAL_RUNS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestManualRuns merchantShortId opCity req
    )

postShuttleInterestRequestsDecisions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleRequestDecisionsReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestRequestsDecisions merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_REQUESTS_DECISIONS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestRequestsDecisions merchantShortId opCity req
    )

postShuttleInterestPublishedRoutesWithEdits :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleRouteEditsReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestPublishedRoutesWithEdits merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_PUBLISHED_ROUTES_WITH_EDITS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestPublishedRoutesWithEdits merchantShortId opCity req
    )

postShuttleInterestSessionReplan :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleRideChangesReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleRideChangesResp
postShuttleInterestSessionReplan merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_REPLAN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionReplan merchantShortId opCity req
    )
