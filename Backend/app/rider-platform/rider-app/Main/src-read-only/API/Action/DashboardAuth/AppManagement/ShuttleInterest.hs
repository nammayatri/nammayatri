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

type API = "shuttleInterest" :> (GetShuttleInterestList :<|> (GetShuttleInterestMapPoints :<|> (GetShuttleInterestPublishedRoutes :<|> (PostShuttleInterestShuttleRoutesPublish :<|> (GetShuttleInterestSubscriptions :<|> (GetShuttleInterestSessionStatus :<|> (GetShuttleInterestAnalysis :<|> (PostShuttleInterestAnalysisCancel :<|> (PostShuttleInterestSessionSelect :<|> (PostShuttleInterestSessionReset :<|> (PostShuttleInterestSessionInGims :<|> (GetShuttleInterestHistory :<|> (PostShuttleInterestSessionWindow :<|> (GetShuttleInterestStopRequests :<|> (PostShuttleInterestStopRequestsReview :<|> (GetShuttleInterestCompaniesStopMode :<|> (PostShuttleInterestCompaniesStopMode :<|> PostShuttleInterestManualRuns)))))))))))))))))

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

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getShuttleInterestList merchantId city :<|> getShuttleInterestMapPoints merchantId city :<|> getShuttleInterestPublishedRoutes merchantId city :<|> postShuttleInterestShuttleRoutesPublish merchantId city :<|> getShuttleInterestSubscriptions merchantId city :<|> getShuttleInterestSessionStatus merchantId city :<|> getShuttleInterestAnalysis merchantId city :<|> postShuttleInterestAnalysisCancel merchantId city :<|> postShuttleInterestSessionSelect merchantId city :<|> postShuttleInterestSessionReset merchantId city :<|> postShuttleInterestSessionInGims merchantId city :<|> getShuttleInterestHistory merchantId city :<|> postShuttleInterestSessionWindow merchantId city :<|> getShuttleInterestStopRequests merchantId city :<|> postShuttleInterestStopRequestsReview merchantId city :<|> getShuttleInterestCompaniesStopMode merchantId city :<|> postShuttleInterestCompaniesStopMode merchantId city :<|> postShuttleInterestManualRuns merchantId city

getShuttleInterestList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleInterestListResp))))))
getShuttleInterestList a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a5 a7 a6
        Tools.ActorInfo.withDashboardUserActorInfo a5 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestList a7 a6 a4 a3 a2 a1
    )

getShuttleInterestMapPoints :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleInterestMapResp))))
getShuttleInterestMapPoints a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestMapPoints a5 a4 a2 a1
    )

getShuttleInterestPublishedRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Data.Time.Day) -> (Kernel.Prelude.Maybe (Domain.Types.ShuttleTrip.ShuttleSession) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttlePublishedRoutesResp))))))
getShuttleInterestPublishedRoutes a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a5 a7 a6
        Tools.ActorInfo.withDashboardUserActorInfo a5 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestPublishedRoutes a7 a6 a4 a3 a2 a1
    )

postShuttleInterestShuttleRoutesPublish :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Data.Time.Day) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleRoutesPublishResp))))
postShuttleInterestShuttleRoutesPublish a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SHUTTLE_ROUTES_PUBLISH" a3 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestShuttleRoutesPublish a5 a4 a2 a1
    )

getShuttleInterestSubscriptions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Data.Time.Day) -> (Kernel.Prelude.Maybe (Domain.Types.ShuttleTrip.ShuttleSession) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleSubscriptionListResp))))
getShuttleInterestSubscriptions a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestSubscriptions a5 a4 a2 a1
    )

getShuttleInterestSessionStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleSessionStatusResp))))
getShuttleInterestSessionStatus a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestSessionStatus a5 a4 a2 a1
    )

getShuttleInterestAnalysis :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleAnalysisResp)))))
getShuttleInterestAnalysis a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a4 a6 a5
        Tools.ActorInfo.withDashboardUserActorInfo a4 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestAnalysis a6 a5 a3 a2 a1
    )

postShuttleInterestAnalysisCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Bool -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))))
postShuttleInterestAnalysisCancel a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a5 a7 a6
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_ANALYSIS_CANCEL" a5 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a5 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestAnalysisCancel a7 a6 a4 a3 a2 a1
    )

postShuttleInterestSessionSelect :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postShuttleInterestSessionSelect a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a4 a6 a5
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_SELECT" a4 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a4 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionSelect a6 a5 a3 a2 a1
    )

postShuttleInterestSessionReset :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postShuttleInterestSessionReset a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_RESET" a3 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionReset a5 a4 a2 a1
    )

postShuttleInterestSessionInGims :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postShuttleInterestSessionInGims a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a4 a6 a5
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_IN_GIMS" a4 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a4 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionInGims a6 a5 a3 a2 a1
    )

getShuttleInterestHistory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Time.Day -> (Data.Time.Day -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleHistoryResp))))
getShuttleInterestHistory a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestHistory a5 a4 a2 a1
    )

postShuttleInterestSessionWindow :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> (Kernel.Prelude.Int -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postShuttleInterestSessionWindow a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a4 a6 a5
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_WINDOW" a4 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo a4 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestSessionWindow a6 a5 a3 a2 a1
    )

getShuttleInterestStopRequests :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Domain.Types.ShuttleInterest.ShuttleStopStatus) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleStopRequestListResp))))
getShuttleInterestStopRequests a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestStopRequests a5 a4 a2 a1
    )

postShuttleInterestStopRequestsReview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleStopRequestReviewReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postShuttleInterestStopRequestsReview a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_STOP_REQUESTS_REVIEW" a2 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestStopRequestsReview a4 a3 a1
    )

getShuttleInterestCompaniesStopMode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleCompanyStopModeListResp))
getShuttleInterestCompaniesStopMode a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a1 a3 a2
        Tools.ActorInfo.withDashboardUserActorInfo a1 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.getShuttleInterestCompaniesStopMode a3 a2
    )

postShuttleInterestCompaniesStopMode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleCompanyStopModeReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postShuttleInterestCompaniesStopMode a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_COMPANIES_STOP_MODE" a2 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestCompaniesStopMode a4 a3 a1
    )

postShuttleInterestManualRuns :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleManualRunsReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.ShuttleInterest.ShuttleManualRunsResp)))
postShuttleInterestManualRuns a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_MANUAL_RUNS" a2 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.Dashboard.AppManagement.ShuttleInterest.postShuttleInterestManualRuns a4 a3 a1
    )
