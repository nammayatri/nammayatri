{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.FRFSTicket
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.FRFSTicket
import qualified BecknV2.FRFS.Enums
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Data.Text
import qualified Domain.Action.Dashboard.FRFSTicket
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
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

type API = "fRFSTicket" :> (GetFRFSTicketFrfsRoutes :<|> GetFRFSTicketFrfsRouteFareList :<|> PutFRFSTicketFrfsRouteFareUpsert :<|> GetFRFSTicketFrfsStageFareList :<|> PutFRFSTicketFrfsStageFareUpsert :<|> GetFRFSTicketFrfsRouteStations :<|> GetFRFSTicketFrfsGtfs :<|> PostFRFSTicketFrfsStatusUpdate :<|> GetFRFSTicketFrfsTripCancelPreview :<|> PostFRFSTicketFrfsTripCancel :<|> GetFRFSTicketFrfsTripCancellations :<|> GetFRFSTicketFrfsTripCancelStatus)

type GetFRFSTicketFrfsRoutes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_ROUTES"
    :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsRoutes

type GetFRFSTicketFrfsRouteFareList =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_ROUTE_FARE_LIST"
    :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsRouteFareList

type PutFRFSTicketFrfsRouteFareUpsert =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/PUT_FRFS_TICKET_FRFS_ROUTE_FARE_UPSERT"
    :> API.Types.RiderPlatform.Management.FRFSTicket.PutFRFSTicketFrfsRouteFareUpsert

type GetFRFSTicketFrfsStageFareList =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_STAGE_FARE_LIST"
    :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsStageFareList

type PutFRFSTicketFrfsStageFareUpsert =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/PUT_FRFS_TICKET_FRFS_STAGE_FARE_UPSERT"
    :> API.Types.RiderPlatform.Management.FRFSTicket.PutFRFSTicketFrfsStageFareUpsert

type GetFRFSTicketFrfsRouteStations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_ROUTE_STATIONS"
    :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsRouteStations

type GetFRFSTicketFrfsGtfs = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_GTFS" :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsGtfs

type PostFRFSTicketFrfsStatusUpdate =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/POST_FRFS_TICKET_FRFS_STATUS_UPDATE"
    :> API.Types.RiderPlatform.Management.FRFSTicket.PostFRFSTicketFrfsStatusUpdate

type GetFRFSTicketFrfsTripCancelPreview =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_TRIP_CANCEL_PREVIEW"
    :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsTripCancelPreview

type PostFRFSTicketFrfsTripCancel =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/POST_FRFS_TICKET_FRFS_TRIP_CANCEL"
    :> API.Types.RiderPlatform.Management.FRFSTicket.PostFRFSTicketFrfsTripCancel

type GetFRFSTicketFrfsTripCancellations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_TRIP_CANCELLATIONS"
    :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsTripCancellations

type GetFRFSTicketFrfsTripCancelStatus =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/FRFS_TICKET/GET_FRFS_TICKET_FRFS_TRIP_CANCEL_STATUS"
    :> API.Types.RiderPlatform.Management.FRFSTicket.GetFRFSTicketFrfsTripCancelStatus

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getFRFSTicketFrfsRoutes merchantId city :<|> getFRFSTicketFrfsRouteFareList merchantId city :<|> putFRFSTicketFrfsRouteFareUpsert merchantId city :<|> getFRFSTicketFrfsStageFareList merchantId city :<|> putFRFSTicketFrfsStageFareUpsert merchantId city :<|> getFRFSTicketFrfsRouteStations merchantId city :<|> getFRFSTicketFrfsGtfs merchantId city :<|> postFRFSTicketFrfsStatusUpdate merchantId city :<|> getFRFSTicketFrfsTripCancelPreview merchantId city :<|> postFRFSTicketFrfsTripCancel merchantId city :<|> getFRFSTicketFrfsTripCancellations merchantId city :<|> getFRFSTicketFrfsTripCancelStatus merchantId city

getFRFSTicketFrfsRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Data.Text.Text -> (Kernel.Prelude.Int -> (Kernel.Prelude.Int -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler [API.Types.RiderPlatform.Management.FRFSTicket.FRFSDashboardRouteAPI]))))))
getFRFSTicketFrfsRoutes merchantShortId opCity dashboardUser searchStr limit offset vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsRoutes merchantShortId opCity searchStr limit offset vehicleType
    )

getFRFSTicketFrfsRouteFareList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Text.Text -> (Kernel.Types.Id.Id Dashboard.Common.IntegratedBPPConfig -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler API.Types.RiderPlatform.Management.FRFSTicket.FRFSRouteFareAPI)))))
getFRFSTicketFrfsRouteFareList merchantShortId opCity dashboardUser routeCode integratedBppConfigId vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsRouteFareList merchantShortId opCity routeCode integratedBppConfigId vehicleType
    )

putFRFSTicketFrfsRouteFareUpsert :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Text.Text -> (Kernel.Types.Id.Id Dashboard.Common.IntegratedBPPConfig -> (BecknV2.FRFS.Enums.VehicleCategory -> (API.Types.RiderPlatform.Management.FRFSTicket.UpsertRouteFareReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.FRFSTicket.UpsertRouteFareResp))))))
putFRFSTicketFrfsRouteFareUpsert merchantShortId opCity dashboardUser routeCode integratedBppConfigId vehicleType req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/FRFS_TICKET/PUT_FRFS_TICKET_FRFS_ROUTE_FARE_UPSERT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.putFRFSTicketFrfsRouteFareUpsert merchantShortId opCity routeCode integratedBppConfigId vehicleType req
    )

getFRFSTicketFrfsStageFareList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler [API.Types.RiderPlatform.Management.FRFSTicket.FRFSStageFareAPI])))
getFRFSTicketFrfsStageFareList merchantShortId opCity dashboardUser vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsStageFareList merchantShortId opCity vehicleType
    )

putFRFSTicketFrfsStageFareUpsert :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.IntegratedBPPConfig -> (BecknV2.FRFS.Enums.VehicleCategory -> (API.Types.RiderPlatform.Management.FRFSTicket.UpsertStageFareReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.FRFSTicket.UpsertStageFareResp)))))
putFRFSTicketFrfsStageFareUpsert merchantShortId opCity dashboardUser integratedBppConfigId vehicleType req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/FRFS_TICKET/PUT_FRFS_TICKET_FRFS_STAGE_FARE_UPSERT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.putFRFSTicketFrfsStageFareUpsert merchantShortId opCity integratedBppConfigId vehicleType req
    )

getFRFSTicketFrfsRouteStations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Data.Text.Text -> (Kernel.Prelude.Int -> (Kernel.Prelude.Int -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler [API.Types.RiderPlatform.Management.FRFSTicket.FRFSStationAPI]))))))
getFRFSTicketFrfsRouteStations merchantShortId opCity dashboardUser searchStr limit offset vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsRouteStations merchantShortId opCity searchStr limit offset vehicleType
    )

getFRFSTicketFrfsGtfs :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.IntegratedBPPConfig) -> (Kernel.Prelude.Maybe Dashboard.Common.PlatformType -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler API.Types.RiderPlatform.Management.FRFSTicket.FRFSGtfsRes)))))
getFRFSTicketFrfsGtfs merchantShortId opCity dashboardUser integratedBppConfigId platformType vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsGtfs merchantShortId opCity integratedBppConfigId platformType vehicleType
    )

postFRFSTicketFrfsStatusUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.RiderPlatform.Management.FRFSTicket.FRFSStatusUpdateReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postFRFSTicketFrfsStatusUpdate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/FRFS_TICKET/POST_FRFS_TICKET_FRFS_STATUS_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.postFRFSTicketFrfsStatusUpdate merchantShortId opCity (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getFRFSTicketFrfsTripCancelPreview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Text.Text -> (Kernel.Prelude.Maybe Data.Text.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.FRFSTicket.TripCancelPreviewResp))))
getFRFSTicketFrfsTripCancelPreview merchantShortId opCity dashboardUser tripId stopCode =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsTripCancelPreview merchantShortId opCity tripId stopCode
    )

postFRFSTicketFrfsTripCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Text.Text -> (API.Types.RiderPlatform.Management.FRFSTicket.TripCancelReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.FRFSTicket.TripCancelResp))))
postFRFSTicketFrfsTripCancel merchantShortId opCity dashboardUser tripId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/FRFS_TICKET/POST_FRFS_TICKET_FRFS_TRIP_CANCEL" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.postFRFSTicketFrfsTripCancel merchantShortId opCity tripId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getFRFSTicketFrfsTripCancellations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.UTCTime -> (Kernel.Prelude.UTCTime -> Environment.FlowHandler [API.Types.RiderPlatform.Management.FRFSTicket.TripCancelOperation]))))))
getFRFSTicketFrfsTripCancellations merchantShortId opCity dashboardUser limit offset fromDate toDate =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsTripCancellations merchantShortId opCity limit offset fromDate toDate
    )

getFRFSTicketFrfsTripCancelStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Text.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.FRFSTicket.TripCancelStatusResp)))
getFRFSTicketFrfsTripCancelStatus merchantShortId opCity dashboardUser tripId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.FRFSTicket.getFRFSTicketFrfsTripCancelStatus merchantShortId opCity tripId
    )
