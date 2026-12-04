{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.Customer
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.Customer
import qualified "this" API.Types.UI.DeletedPerson
import qualified "this" API.Types.UI.Sos
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.Customer
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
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

type API = "customer" :> (PostCustomerSosCreate :<|> PostCustomerDeletedPerson :<|> GetCustomerSavedLocations :<|> PostCustomerSavedLocations :<|> DeleteCustomerSavedLocations)

type PostCustomerSosCreate = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CUSTOMER/POST_CUSTOMER_SOS_CREATE" :> API.Types.Dashboard.AppManagement.Customer.PostCustomerSosCreate

type PostCustomerDeletedPerson =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CUSTOMER/POST_CUSTOMER_DELETED_PERSON"
    :> API.Types.Dashboard.AppManagement.Customer.PostCustomerDeletedPerson

type GetCustomerSavedLocations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CUSTOMER/GET_CUSTOMER_SAVED_LOCATIONS"
    :> API.Types.Dashboard.AppManagement.Customer.GetCustomerSavedLocations

type PostCustomerSavedLocations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CUSTOMER/POST_CUSTOMER_SAVED_LOCATIONS"
    :> API.Types.Dashboard.AppManagement.Customer.PostCustomerSavedLocations

type DeleteCustomerSavedLocations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/CUSTOMER/DELETE_CUSTOMER_SAVED_LOCATIONS"
    :> API.Types.Dashboard.AppManagement.Customer.DeleteCustomerSavedLocations

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postCustomerSosCreate merchantId city :<|> postCustomerDeletedPerson merchantId city :<|> getCustomerSavedLocations merchantId city :<|> postCustomerSavedLocations merchantId city :<|> deleteCustomerSavedLocations merchantId city

postCustomerSosCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (API.Types.UI.Sos.SosReq -> Environment.FlowHandler API.Types.UI.Sos.SosRes))))
postCustomerSosCreate merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CUSTOMER/POST_CUSTOMER_SOS_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Customer.postCustomerSosCreate merchantShortId opCity customerId req
    )

postCustomerDeletedPerson :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (API.Types.UI.DeletedPerson.DeletedPersonReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postCustomerDeletedPerson merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CUSTOMER/POST_CUSTOMER_DELETED_PERSON" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Customer.postCustomerDeletedPerson merchantShortId opCity customerId req
    )

getCustomerSavedLocations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Customer.SavedReqLocationsListRes)))
getCustomerSavedLocations merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Customer.getCustomerSavedLocations merchantShortId opCity customerId
    )

postCustomerSavedLocations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (API.Types.Dashboard.AppManagement.Customer.CreateSavedReqLocationReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postCustomerSavedLocations merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CUSTOMER/POST_CUSTOMER_SAVED_LOCATIONS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Customer.postCustomerSavedLocations merchantShortId opCity customerId req
    )

deleteCustomerSavedLocations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
deleteCustomerSavedLocations merchantShortId opCity dashboardUser customerId tag =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/CUSTOMER/DELETE_CUSTOMER_SAVED_LOCATIONS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Customer.deleteCustomerSavedLocations merchantShortId opCity customerId tag
    )
