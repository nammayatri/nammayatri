{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.CorporateShuttle
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.CorporateShuttle
import qualified Control.Lens
import qualified Data.Time
import qualified Domain.Action.Dashboard.AppManagement.CorporateShuttle
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.ShuttleTrip
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "corporateShuttle" :> (GetCorporateShuttlePublishedRoutes :<|> PostCorporateShuttleRoutesPublish :<|> GetCorporateShuttleSubscriptions :<|> GetCorporateShuttleSessionStatus :<|> PostCorporateShuttleSessionFinalise :<|> PostCorporateShuttleSessionReset :<|> PostCorporateShuttleSessionInGims :<|> GetCorporateShuttleHistory :<|> PostCorporateShuttleRequestsGimsCheck :<|> GetCorporateShuttleCompaniesStopMode :<|> PostCorporateShuttleCompaniesStopMode :<|> PostCorporateShuttleManualRuns :<|> PostCorporateShuttleRequestsDecisions :<|> PostCorporateShuttleSessionReplan)

type GetCorporateShuttlePublishedRoutes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_PUBLISHED_ROUTES"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.GetCorporateShuttlePublishedRoutes

type PostCorporateShuttleRoutesPublish =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_ROUTES_PUBLISH"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleRoutesPublish

type GetCorporateShuttleSubscriptions =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_SUBSCRIPTIONS"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.GetCorporateShuttleSubscriptions

type GetCorporateShuttleSessionStatus =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_SESSION_STATUS"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.GetCorporateShuttleSessionStatus

type PostCorporateShuttleSessionFinalise =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_FINALISE"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleSessionFinalise

type PostCorporateShuttleSessionReset =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_RESET"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleSessionReset

type PostCorporateShuttleSessionInGims =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_IN_GIMS"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleSessionInGims

type GetCorporateShuttleHistory =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_HISTORY"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.GetCorporateShuttleHistory

type PostCorporateShuttleRequestsGimsCheck =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_REQUESTS_GIMS_CHECK"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleRequestsGimsCheck

type GetCorporateShuttleCompaniesStopMode =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_COMPANIES_STOP_MODE"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.GetCorporateShuttleCompaniesStopMode

type PostCorporateShuttleCompaniesStopMode =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_COMPANIES_STOP_MODE"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleCompaniesStopMode

type PostCorporateShuttleManualRuns =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_MANUAL_RUNS"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleManualRuns

type PostCorporateShuttleRequestsDecisions =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_REQUESTS_DECISIONS"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleRequestsDecisions

type PostCorporateShuttleSessionReplan =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_REPLAN"
    :> API.Types.Dashboard.AppManagement.CorporateShuttle.PostCorporateShuttleSessionReplan

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getCorporateShuttlePublishedRoutes merchantId city :<|> postCorporateShuttleRoutesPublish merchantId city :<|> getCorporateShuttleSubscriptions merchantId city :<|> getCorporateShuttleSessionStatus merchantId city :<|> postCorporateShuttleSessionFinalise merchantId city :<|> postCorporateShuttleSessionReset merchantId city :<|> postCorporateShuttleSessionInGims merchantId city :<|> getCorporateShuttleHistory merchantId city :<|> postCorporateShuttleRequestsGimsCheck merchantId city :<|> getCorporateShuttleCompaniesStopMode merchantId city :<|> postCorporateShuttleCompaniesStopMode merchantId city :<|> postCorporateShuttleManualRuns merchantId city :<|> postCorporateShuttleRequestsDecisions merchantId city :<|> postCorporateShuttleSessionReplan merchantId city

getCorporateShuttlePublishedRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Data.Time.Day -> Kernel.Prelude.Maybe Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttlePublishedRoutesResp
getCorporateShuttlePublishedRoutes merchantShortId opCity dashboardUser day subscribedOnly serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.getCorporateShuttlePublishedRoutes merchantShortId opCity day subscribedOnly serviceDate session
    )

postCorporateShuttleRoutesPublish :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Data.Time.Day -> API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleRoutesPublishReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleRoutesPublishResp
postCorporateShuttleRoutesPublish merchantShortId opCity dashboardUser subscribedOnly serviceDate req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_ROUTES_PUBLISH" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleRoutesPublish merchantShortId opCity subscribedOnly serviceDate req
    )

getCorporateShuttleSubscriptions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Data.Time.Day -> Kernel.Prelude.Maybe Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleSubscriptionListResp
getCorporateShuttleSubscriptions merchantShortId opCity dashboardUser serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.getCorporateShuttleSubscriptions merchantShortId opCity serviceDate session
    )

getCorporateShuttleSessionStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleSessionStatusResp
getCorporateShuttleSessionStatus merchantShortId opCity dashboardUser serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.getCorporateShuttleSessionStatus merchantShortId opCity serviceDate session
    )

postCorporateShuttleSessionFinalise :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCorporateShuttleSessionFinalise merchantShortId opCity dashboardUser routes serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_FINALISE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleSessionFinalise merchantShortId opCity routes serviceDate session
    )

postCorporateShuttleSessionReset :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCorporateShuttleSessionReset merchantShortId opCity dashboardUser serviceDate session =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_RESET" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleSessionReset merchantShortId opCity serviceDate session
    )

postCorporateShuttleSessionInGims :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Domain.Types.ShuttleTrip.ShuttleSession -> Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCorporateShuttleSessionInGims merchantShortId opCity dashboardUser serviceDate session what =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_IN_GIMS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleSessionInGims merchantShortId opCity serviceDate session what
    )

getCorporateShuttleHistory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Data.Time.Day -> Data.Time.Day -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleHistoryResp
getCorporateShuttleHistory merchantShortId opCity dashboardUser from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.getCorporateShuttleHistory merchantShortId opCity from to
    )

postCorporateShuttleRequestsGimsCheck :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleStopGimsCheckReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleStopGimsCheckResp
postCorporateShuttleRequestsGimsCheck merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_REQUESTS_GIMS_CHECK" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleRequestsGimsCheck merchantShortId opCity req
    )

getCorporateShuttleCompaniesStopMode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleCompanyStopModeListResp
getCorporateShuttleCompaniesStopMode merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.getCorporateShuttleCompaniesStopMode merchantShortId opCity
    )

postCorporateShuttleCompaniesStopMode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleCompanyStopModeReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCorporateShuttleCompaniesStopMode merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_COMPANIES_STOP_MODE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleCompaniesStopMode merchantShortId opCity req
    )

postCorporateShuttleManualRuns :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleManualRunsReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleManualRunsResp
postCorporateShuttleManualRuns merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_MANUAL_RUNS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleManualRuns merchantShortId opCity req
    )

postCorporateShuttleRequestsDecisions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleRequestDecisionsReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCorporateShuttleRequestsDecisions merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_REQUESTS_DECISIONS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleRequestsDecisions merchantShortId opCity req
    )

postCorporateShuttleSessionReplan :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleRideChangesReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.CorporateShuttle.ShuttleRideChangesResp
postCorporateShuttleSessionReplan merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_REPLAN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.CorporateShuttle.postCorporateShuttleSessionReplan merchantShortId opCity req
    )
