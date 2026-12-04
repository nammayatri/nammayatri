{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.DepotManager
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.DepotManager
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.DepotManager
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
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

type API = "depotManager" :> (PostDepotManagerUpsertOne :<|> PostDepotManagerUpsertMany :<|> GetDepotManagerList :<|> DeleteDepotManager :<|> GetDepotManagerByMobileNumber :<|> GetDepotManagerByDepotCode)

type PostDepotManagerUpsertOne =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/POST_DEPOT_MANAGER_UPSERT_ONE"
    :> API.Types.Dashboard.AppManagement.DepotManager.PostDepotManagerUpsertOne

type PostDepotManagerUpsertMany =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/POST_DEPOT_MANAGER_UPSERT_MANY"
    :> API.Types.Dashboard.AppManagement.DepotManager.PostDepotManagerUpsertMany

type GetDepotManagerList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/GET_DEPOT_MANAGER_LIST"
    :> API.Types.Dashboard.AppManagement.DepotManager.GetDepotManagerList

type DeleteDepotManager =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/DELETE_DEPOT_MANAGER"
    :> API.Types.Dashboard.AppManagement.DepotManager.DeleteDepotManager

type GetDepotManagerByMobileNumber =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/GET_DEPOT_MANAGER_BY_MOBILE_NUMBER"
    :> API.Types.Dashboard.AppManagement.DepotManager.GetDepotManagerByMobileNumber

type GetDepotManagerByDepotCode =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/GET_DEPOT_MANAGER_BY_DEPOT_CODE"
    :> API.Types.Dashboard.AppManagement.DepotManager.GetDepotManagerByDepotCode

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postDepotManagerUpsertOne merchantId city :<|> postDepotManagerUpsertMany merchantId city :<|> getDepotManagerList merchantId city :<|> deleteDepotManager merchantId city :<|> getDepotManagerByMobileNumber merchantId city :<|> getDepotManagerByDepotCode merchantId city

postDepotManagerUpsertOne :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.DepotManager.DepotManagerDetail -> Environment.FlowHandler API.Types.Dashboard.AppManagement.DepotManager.UpsertDepotManagerResp)))
postDepotManagerUpsertOne merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/POST_DEPOT_MANAGER_UPSERT_ONE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DepotManager.postDepotManagerUpsertOne merchantShortId opCity req
    )

postDepotManagerUpsertMany :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.DepotManager.DepotManagerDetails -> Environment.FlowHandler API.Types.Dashboard.AppManagement.DepotManager.UpsertDepotManagerResp)))
postDepotManagerUpsertMany merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/POST_DEPOT_MANAGER_UPSERT_MANY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DepotManager.postDepotManagerUpsertMany merchantShortId opCity req
    )

getDepotManagerList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.Dashboard.AppManagement.DepotManager.DepotManagerListResp))))
getDepotManagerList merchantShortId opCity dashboardUser limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DepotManager.getDepotManagerList merchantShortId opCity limit offset
    )

deleteDepotManager :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.DepotManager.DeleteDepotManagerReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
deleteDepotManager merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_APP_MANAGEMENT/DEPOT_MANAGER/DELETE_DEPOT_MANAGER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DepotManager.deleteDepotManager merchantShortId opCity req
    )

getDepotManagerByMobileNumber :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.Dashboard.AppManagement.DepotManager.DepotManagerInfo))))
getDepotManagerByMobileNumber merchantShortId opCity dashboardUser mobileNumber countryCode =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DepotManager.getDepotManagerByMobileNumber merchantShortId opCity mobileNumber countryCode
    )

getDepotManagerByDepotCode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.Dashboard.AppManagement.DepotManager.DepotManagerListResp)))))
getDepotManagerByDepotCode merchantShortId opCity dashboardUser depotCode limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.DepotManager.getDepotManagerByDepotCode merchantShortId opCity depotCode limit offset
    )
