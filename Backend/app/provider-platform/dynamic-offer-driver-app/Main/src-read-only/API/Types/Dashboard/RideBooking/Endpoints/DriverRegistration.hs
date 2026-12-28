{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.RideBooking.Endpoints.DriverRegistration where

import qualified Dashboard.ProviderPlatform.Management.DriverRegistration
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Servant

type PostDriverRegistrationAuth =
  "auth" :> ReqBody '[JSON] Dashboard.ProviderPlatform.Management.DriverRegistration.AuthReq
    :> Post
         '[JSON]
         Dashboard.ProviderPlatform.Management.DriverRegistration.AuthRes

type PostDriverRegistrationVerify =
  Capture "authId" Kernel.Prelude.Text :> "verify" :> ReqBody '[JSON] Dashboard.ProviderPlatform.Management.DriverRegistration.AuthVerifyReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

data DriverRegistrationUserActionType
  = POST_DRIVER_REGISTRATION_AUTH
  | POST_DRIVER_REGISTRATION_VERIFY
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''DriverRegistrationUserActionType])
