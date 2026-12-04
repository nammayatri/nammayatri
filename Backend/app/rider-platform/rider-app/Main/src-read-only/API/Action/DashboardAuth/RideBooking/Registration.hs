{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Registration
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Registration
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.Registration
import qualified "this" Domain.Action.UI.Registration
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.RegistrationToken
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

type API = "registration" :> (PostRegistrationAuth :<|> PostRegistrationVerify :<|> PostRegistrationOtpResend :<|> PostRegistrationLogout)

type PostRegistrationAuth = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_AUTH" :> API.Types.Dashboard.RideBooking.Registration.PostRegistrationAuth

type PostRegistrationVerify = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_VERIFY" :> API.Types.Dashboard.RideBooking.Registration.PostRegistrationVerify

type PostRegistrationOtpResend =
  DashboardUserAuth
    'APP_BACKEND
    "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_OTP_RESEND"
    :> API.Types.Dashboard.RideBooking.Registration.PostRegistrationOtpResend

type PostRegistrationLogout = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_LOGOUT" :> API.Types.Dashboard.RideBooking.Registration.PostRegistrationLogout

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postRegistrationAuth merchantId city :<|> postRegistrationVerify merchantId city :<|> postRegistrationOtpResend merchantId city :<|> postRegistrationLogout merchantId city

postRegistrationAuth :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.RideBooking.Registration.CustomerAuthReq -> Environment.FlowHandler Domain.Action.UI.Registration.AuthRes)))
postRegistrationAuth merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_AUTH" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Registration.postRegistrationAuth merchantShortId opCity req
    )

postRegistrationVerify :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.RegistrationToken.RegistrationToken -> (Domain.Action.UI.Registration.AuthVerifyReq -> Environment.FlowHandler Domain.Action.UI.Registration.AuthVerifyRes))))
postRegistrationVerify merchantShortId opCity dashboardUser authId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_VERIFY" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Registration.postRegistrationVerify merchantShortId opCity authId req
    )

postRegistrationOtpResend :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.RegistrationToken.RegistrationToken -> Environment.FlowHandler Domain.Action.UI.Registration.ResendAuthRes)))
postRegistrationOtpResend merchantShortId opCity dashboardUser authId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_OTP_RESEND" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Registration.postRegistrationOtpResend merchantShortId opCity authId
    )

postRegistrationLogout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postRegistrationLogout merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/REGISTRATION/POST_REGISTRATION_LOGOUT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Registration.postRegistrationLogout merchantShortId opCity customerId
    )
