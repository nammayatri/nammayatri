{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Customer
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.Customer
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Domain.Action.Dashboard.Customer
import qualified Domain.Action.DashboardAuth.Management.Customer
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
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

type API = "customer" :> (GetCustomerList :<|> DeleteCustomerDelete :<|> PostCustomerBlock :<|> PostCustomerUnblock :<|> GetCustomerInfo :<|> GetCustomerCancellationDuesDetails :<|> PostCustomerUpdateSafetyCenterBlocking :<|> PostCustomerPersonNumbers :<|> PostCustomerPersonId :<|> PostCustomerUpdatePaymentMode :<|> PostCustomerOffersList :<|> PostCustomerApplyOffer :<|> PostCustomerEnsureExists :<|> PostCustomerBulkApplyOffer :<|> GetCustomerLoginLimit :<|> PostCustomerLoginLimitReset)

type GetCustomerList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/GET_CUSTOMER_LIST" :> API.Types.RiderPlatform.Management.Customer.GetCustomerList

type DeleteCustomerDelete = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/DELETE_CUSTOMER_DELETE" :> API.Types.RiderPlatform.Management.Customer.DeleteCustomerDelete

type PostCustomerBlock = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_BLOCK" :> API.Types.RiderPlatform.Management.Customer.PostCustomerBlock

type PostCustomerUnblock = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_UNBLOCK" :> API.Types.RiderPlatform.Management.Customer.PostCustomerUnblock

type GetCustomerInfo = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/GET_CUSTOMER_INFO" :> API.Types.RiderPlatform.Management.Customer.GetCustomerInfo

type GetCustomerCancellationDuesDetails =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/CUSTOMER/GET_CUSTOMER_CANCELLATION_DUES_DETAILS"
    :> API.Types.RiderPlatform.Management.Customer.GetCustomerCancellationDuesDetails

type PostCustomerUpdateSafetyCenterBlocking =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_UPDATE_SAFETY_CENTER_BLOCKING"
    :> API.Types.RiderPlatform.Management.Customer.PostCustomerUpdateSafetyCenterBlocking

type PostCustomerPersonNumbers =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_PERSON_NUMBERS"
    :> API.Types.RiderPlatform.Management.Customer.PostCustomerPersonNumbers

type PostCustomerPersonId = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_PERSON_ID" :> API.Types.RiderPlatform.Management.Customer.PostCustomerPersonId

type PostCustomerUpdatePaymentMode =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_UPDATE_PAYMENT_MODE"
    :> API.Types.RiderPlatform.Management.Customer.PostCustomerUpdatePaymentMode

type PostCustomerOffersList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_OFFERS_LIST" :> API.Types.RiderPlatform.Management.Customer.PostCustomerOffersList

type PostCustomerApplyOffer = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_APPLY_OFFER" :> API.Types.RiderPlatform.Management.Customer.PostCustomerApplyOffer

type PostCustomerEnsureExists =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_ENSURE_EXISTS"
    :> API.Types.RiderPlatform.Management.Customer.PostCustomerEnsureExists

type PostCustomerBulkApplyOffer =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_BULK_APPLY_OFFER"
    :> API.Types.RiderPlatform.Management.Customer.PostCustomerBulkApplyOffer

type GetCustomerLoginLimit = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/GET_CUSTOMER_LOGIN_LIMIT" :> API.Types.RiderPlatform.Management.Customer.GetCustomerLoginLimit

type PostCustomerLoginLimitReset =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_LOGIN_LIMIT_RESET"
    :> API.Types.RiderPlatform.Management.Customer.PostCustomerLoginLimitReset

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getCustomerList merchantId city :<|> deleteCustomerDelete merchantId city :<|> postCustomerBlock merchantId city :<|> postCustomerUnblock merchantId city :<|> getCustomerInfo merchantId city :<|> getCustomerCancellationDuesDetails merchantId city :<|> postCustomerUpdateSafetyCenterBlocking merchantId city :<|> postCustomerPersonNumbers merchantId city :<|> postCustomerPersonId merchantId city :<|> postCustomerUpdatePaymentMode merchantId city :<|> postCustomerOffersList merchantId city :<|> postCustomerApplyOffer merchantId city :<|> postCustomerEnsureExists merchantId city :<|> postCustomerBulkApplyOffer merchantId city :<|> getCustomerLoginLimit merchantId city :<|> postCustomerLoginLimitReset merchantId city

getCustomerList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Customer) -> Environment.FlowHandler API.Types.RiderPlatform.Management.Customer.CustomerListRes
getCustomerList merchantShortId opCity dashboardUser limit offset enabled blocked phone countryCode personId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.getCustomerList merchantShortId opCity limit offset enabled blocked phone countryCode personId
    )

deleteCustomerDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
deleteCustomerDelete merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/DELETE_CUSTOMER_DELETE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.deleteCustomerDelete merchantShortId opCity customerId
    )

postCustomerBlock :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> API.Types.RiderPlatform.Management.Customer.BlockCustomerReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCustomerBlock merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_BLOCK" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerBlock merchantShortId opCity customerId (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )

postCustomerUnblock :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCustomerUnblock merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_UNBLOCK" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerUnblock merchantShortId opCity customerId (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser)
    )

getCustomerInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> Environment.FlowHandler API.Types.RiderPlatform.Management.Customer.CustomerInfoRes
getCustomerInfo merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.getCustomerInfo merchantShortId opCity customerId
    )

getCustomerCancellationDuesDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> Environment.FlowHandler API.Types.RiderPlatform.Management.Customer.CancellationDuesDetailsRes
getCustomerCancellationDuesDetails merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.getCustomerCancellationDuesDetails merchantShortId opCity customerId
    )

postCustomerUpdateSafetyCenterBlocking :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> API.Types.RiderPlatform.Management.Customer.UpdateSafetyCenterBlockingReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCustomerUpdateSafetyCenterBlocking merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_UPDATE_SAFETY_CENTER_BLOCKING" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerUpdateSafetyCenterBlocking merchantShortId opCity customerId req
    )

postCustomerPersonNumbers :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Dashboard.Common.PersonIdsReq -> Environment.FlowHandler [Dashboard.Common.PersonRes]
postCustomerPersonNumbers merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_PERSON_NUMBERS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerPersonNumbers merchantShortId opCity req
    )

postCustomerPersonId :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Dashboard.Common.PersonMobileNoReq -> Environment.FlowHandler [Dashboard.Common.PersonRes]
postCustomerPersonId merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_PERSON_ID" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerPersonId merchantShortId opCity req
    )

postCustomerUpdatePaymentMode :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> API.Types.RiderPlatform.Management.Customer.UpdatePaymentModeReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCustomerUpdatePaymentMode merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_UPDATE_PAYMENT_MODE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerUpdatePaymentMode merchantShortId opCity customerId req
    )

postCustomerOffersList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.Customer.CustomerOffersListReq -> Environment.FlowHandler [API.Types.RiderPlatform.Management.Customer.CustomerOfferEntity]
postCustomerOffersList merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_OFFERS_LIST" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.Customer.postCustomerOffersList merchantShortId opCity dashboardUser req
    )

postCustomerApplyOffer :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.Customer.ApplyCustomerOfferReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCustomerApplyOffer merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_APPLY_OFFER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerApplyOffer merchantShortId opCity req
    )

postCustomerEnsureExists :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.Customer.CustomerEnsureExistsReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCustomerEnsureExists merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_ENSURE_EXISTS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerEnsureExists merchantShortId opCity req
    )

postCustomerBulkApplyOffer :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.Customer.BulkApplyCustomerOfferReq -> Environment.FlowHandler [API.Types.RiderPlatform.Management.Customer.BulkApplyCustomerOfferRes]
postCustomerBulkApplyOffer merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_BULK_APPLY_OFFER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerBulkApplyOffer merchantShortId opCity req
    )

getCustomerLoginLimit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> Environment.FlowHandler API.Types.RiderPlatform.Management.Customer.LoginLimitStatusRes
getCustomerLoginLimit merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.getCustomerLoginLimit merchantShortId opCity customerId
    )

postCustomerLoginLimitReset :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Customer -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postCustomerLoginLimitReset merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_LOGIN_LIMIT_RESET" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Customer.postCustomerLoginLimitReset merchantShortId opCity customerId
    )
