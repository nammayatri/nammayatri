{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Driver
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Driver
import qualified API.Types.ProviderPlatform.Fleet.Driver
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Dashboard.Common.Driver
import qualified Domain.Action.Dashboard.RideBooking.Driver
import qualified Domain.Action.DashboardAuth.RideBooking.Driver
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

type API = "driver" :> (GetDriverPaymentDue :<|> PostDriverEnable :<|> PostDriverCollectCash :<|> PostDriverV2CollectCash :<|> PostDriverExemptCash :<|> PostDriverV2ExemptCash :<|> GetDriverInfo :<|> GetDriverFeedbackList :<|> PostDriverUnlinkVehicle :<|> PostDriverEndRCAssociation :<|> PostDriverDeleteAadhaar :<|> PostDriverDeletePanCard :<|> PostDriverAddVehicle :<|> PostDriverSetRCStatus :<|> PostDriverExemptDriverFee)

type GetDriverPaymentDue = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/GET_DRIVER_PAYMENT_DUE" :> API.Types.Dashboard.RideBooking.Driver.GetDriverPaymentDue

type PostDriverEnable = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_ENABLE" :> API.Types.Dashboard.RideBooking.Driver.PostDriverEnable

type PostDriverCollectCash = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_COLLECT_CASH" :> API.Types.Dashboard.RideBooking.Driver.PostDriverCollectCash

type PostDriverV2CollectCash = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_V2_COLLECT_CASH" :> API.Types.Dashboard.RideBooking.Driver.PostDriverV2CollectCash

type PostDriverExemptCash = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_EXEMPT_CASH" :> API.Types.Dashboard.RideBooking.Driver.PostDriverExemptCash

type PostDriverV2ExemptCash = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_V2_EXEMPT_CASH" :> API.Types.Dashboard.RideBooking.Driver.PostDriverV2ExemptCash

type GetDriverInfo = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/GET_DRIVER_INFO" :> API.Types.Dashboard.RideBooking.Driver.GetDriverInfo

type GetDriverFeedbackList = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/GET_DRIVER_FEEDBACK_LIST" :> API.Types.Dashboard.RideBooking.Driver.GetDriverFeedbackList

type PostDriverUnlinkVehicle = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_UNLINK_VEHICLE" :> API.Types.Dashboard.RideBooking.Driver.PostDriverUnlinkVehicle

type PostDriverEndRCAssociation =
  DashboardUserAuth
    'DRIVER_OFFER_BPP
    "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_END_RC_ASSOCIATION"
    :> API.Types.Dashboard.RideBooking.Driver.PostDriverEndRCAssociation

type PostDriverDeleteAadhaar = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_DELETE_AADHAAR" :> API.Types.Dashboard.RideBooking.Driver.PostDriverDeleteAadhaar

type PostDriverDeletePanCard = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_DELETE_PAN_CARD" :> API.Types.Dashboard.RideBooking.Driver.PostDriverDeletePanCard

type PostDriverAddVehicle = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_ADD_VEHICLE" :> API.Types.Dashboard.RideBooking.Driver.PostDriverAddVehicle

type PostDriverSetRCStatus = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_SET_RC_STATUS" :> API.Types.Dashboard.RideBooking.Driver.PostDriverSetRCStatus

type PostDriverExemptDriverFee = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_EXEMPT_DRIVER_FEE" :> API.Types.Dashboard.RideBooking.Driver.PostDriverExemptDriverFee

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getDriverPaymentDue merchantId city :<|> postDriverEnable merchantId city :<|> postDriverCollectCash merchantId city :<|> postDriverV2CollectCash merchantId city :<|> postDriverExemptCash merchantId city :<|> postDriverV2ExemptCash merchantId city :<|> getDriverInfo merchantId city :<|> getDriverFeedbackList merchantId city :<|> postDriverUnlinkVehicle merchantId city :<|> postDriverEndRCAssociation merchantId city :<|> postDriverDeleteAadhaar merchantId city :<|> postDriverDeletePanCard merchantId city :<|> postDriverAddVehicle merchantId city :<|> postDriverSetRCStatus merchantId city :<|> postDriverExemptDriverFee merchantId city

getDriverPaymentDue :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler [API.Types.Dashboard.RideBooking.Driver.DriverOutstandingBalanceResp]))))
getDriverPaymentDue merchantShortId opCity dashboardUser countryCode phone =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.getDriverPaymentDue merchantShortId opCity countryCode phone
    )

postDriverEnable :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverEnable merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_ENABLE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverEnable merchantShortId opCity driverId
    )

postDriverCollectCash :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverCollectCash merchantShortId opCity dashboardUser driverId vendorId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_COLLECT_CASH" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.RideBooking.Driver.postDriverCollectCash merchantShortId opCity dashboardUser driverId vendorId
    )

postDriverV2CollectCash :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Dashboard.Common.Driver.ServiceNames -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverV2CollectCash merchantShortId opCity dashboardUser driverId serviceName vendorId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_V2_COLLECT_CASH" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverV2CollectCash merchantShortId opCity driverId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) serviceName vendorId
    )

postDriverExemptCash :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverExemptCash merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_EXEMPT_CASH" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.RideBooking.Driver.postDriverExemptCash merchantShortId opCity dashboardUser driverId
    )

postDriverV2ExemptCash :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Dashboard.Common.Driver.ServiceNames -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverV2ExemptCash merchantShortId opCity dashboardUser driverId serviceName =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_V2_EXEMPT_CASH" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverV2ExemptCash merchantShortId opCity driverId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) serviceName
    )

getDriverInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.Dashboard.RideBooking.Driver.DriverInfoRes)))))))))))
getDriverInfo merchantShortId opCity dashboardUser mobileNumber mobileCountryCode vehicleNumber dlNumber rcNumber email personId walletId operatorBadgeToken =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.RideBooking.Driver.getDriverInfo merchantShortId opCity dashboardUser mobileNumber mobileCountryCode vehicleNumber dlNumber rcNumber email personId walletId operatorBadgeToken
    )

getDriverFeedbackList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.Dashboard.RideBooking.Driver.GetFeedbackListRes)))))
getDriverFeedbackList merchantShortId opCity dashboardUser personId mobileNumber mobileCountryCode =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.getDriverFeedbackList merchantShortId opCity personId mobileNumber mobileCountryCode
    )

postDriverUnlinkVehicle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverUnlinkVehicle merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_UNLINK_VEHICLE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverUnlinkVehicle merchantShortId opCity driverId
    )

postDriverEndRCAssociation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverEndRCAssociation merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_END_RC_ASSOCIATION" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverEndRCAssociation merchantShortId opCity driverId
    )

postDriverDeleteAadhaar :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverDeleteAadhaar merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_DELETE_AADHAAR" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverDeleteAadhaar merchantShortId opCity driverId
    )

postDriverDeletePanCard :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postDriverDeletePanCard merchantShortId opCity dashboardUser driverId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_DELETE_PAN_CARD" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverDeletePanCard merchantShortId opCity driverId
    )

postDriverAddVehicle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (API.Types.ProviderPlatform.Fleet.Driver.AddVehicleReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverAddVehicle merchantShortId opCity dashboardUser driverId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_ADD_VEHICLE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverAddVehicle merchantShortId opCity driverId req
    )

postDriverSetRCStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (API.Types.ProviderPlatform.Fleet.Driver.RCStatusReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postDriverSetRCStatus merchantShortId opCity dashboardUser driverId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_SET_RC_STATUS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverSetRCStatus merchantShortId opCity driverId req
    )

postDriverExemptDriverFee :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Dashboard.Common.Driver.ServiceNames -> (API.Types.Dashboard.RideBooking.Driver.ExemptionAndCashCollectionDriverFeeReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postDriverExemptDriverFee merchantShortId opCity dashboardUser driverId serviceName req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/DRIVER/POST_DRIVER_EXEMPT_DRIVER_FEE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Driver.postDriverExemptDriverFee merchantShortId opCity driverId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) serviceName req
    )
