{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.RideBooking.Endpoints.Registration where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Action.UI.Registration
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.RegistrationToken
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant

data CustomerAuthReq = CustomerAuthReq
  { mobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    otpChannel :: Kernel.Prelude.Maybe Domain.Action.UI.Registration.OTPChannel,
    email :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type PostRegistrationAuth = "auth" :> ReqBody '[JSON] CustomerAuthReq :> Post '[JSON] Domain.Action.UI.Registration.AuthRes

type PostRegistrationVerify =
  Capture "authId" (Kernel.Types.Id.Id Domain.Types.RegistrationToken.RegistrationToken) :> "verify"
    :> ReqBody
         '[JSON]
         Domain.Action.UI.Registration.AuthVerifyReq
    :> Post '[JSON] Domain.Action.UI.Registration.AuthVerifyRes

type PostRegistrationOtpResend =
  "otp" :> Capture "authId" (Kernel.Types.Id.Id Domain.Types.RegistrationToken.RegistrationToken) :> "resend"
    :> Post
         '[JSON]
         Domain.Action.UI.Registration.ResendAuthRes

type PostRegistrationLogout = "logout" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data RegistrationUserActionType
  = POST_REGISTRATION_AUTH
  | POST_REGISTRATION_VERIFY
  | POST_REGISTRATION_OTP_RESEND
  | POST_REGISTRATION_LOGOUT
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''RegistrationUserActionType])
