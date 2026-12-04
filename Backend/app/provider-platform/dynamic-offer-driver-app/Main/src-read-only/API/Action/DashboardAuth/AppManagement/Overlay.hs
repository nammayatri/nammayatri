{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.Overlay
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.Overlay
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.Overlay
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "overlay" :> (PostOverlayCreate :<|> PostOverlayDelete :<|> GetOverlayList :<|> GetOverlayInfo :<|> PostOverlaySchedule)

type PostOverlayCreate = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/POST_OVERLAY_CREATE" :> API.Types.Dashboard.AppManagement.Overlay.PostOverlayCreate

type PostOverlayDelete = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/POST_OVERLAY_DELETE" :> API.Types.Dashboard.AppManagement.Overlay.PostOverlayDelete

type GetOverlayList = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/GET_OVERLAY_LIST" :> API.Types.Dashboard.AppManagement.Overlay.GetOverlayList

type GetOverlayInfo = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/GET_OVERLAY_INFO" :> API.Types.Dashboard.AppManagement.Overlay.GetOverlayInfo

type PostOverlaySchedule = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/POST_OVERLAY_SCHEDULE" :> API.Types.Dashboard.AppManagement.Overlay.PostOverlaySchedule

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postOverlayCreate merchantId city :<|> postOverlayDelete merchantId city :<|> getOverlayList merchantId city :<|> getOverlayInfo merchantId city :<|> postOverlaySchedule merchantId city

postOverlayCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.Overlay.CreateOverlayReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postOverlayCreate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/POST_OVERLAY_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Overlay.postOverlayCreate merchantShortId opCity req
    )

postOverlayDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.Overlay.DeleteOverlayReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postOverlayDelete merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/POST_OVERLAY_DELETE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Overlay.postOverlayDelete merchantShortId opCity req
    )

getOverlayList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Overlay.ListOverlayResp))
getOverlayList merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Overlay.getOverlayList merchantShortId opCity
    )

getOverlayInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Overlay.OverlayInfoResp))))
getOverlayInfo merchantShortId opCity dashboardUser udf1 overlayKey =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Overlay.getOverlayInfo merchantShortId opCity udf1 overlayKey
    )

postOverlaySchedule :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.Overlay.ScheduleOverlay -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postOverlaySchedule merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/OVERLAY/POST_OVERLAY_SCHEDULE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Overlay.postOverlaySchedule merchantShortId opCity req
    )
