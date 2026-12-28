{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DriverGovtScheme where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data NpsConsentReq = NpsConsentReq {consent :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NpsConsentRes = NpsConsentRes {consentGiven :: Kernel.Prelude.Maybe Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
