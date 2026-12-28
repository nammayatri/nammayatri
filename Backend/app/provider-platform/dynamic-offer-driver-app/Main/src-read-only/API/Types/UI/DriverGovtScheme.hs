{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DriverGovtScheme where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.DriverGovtScheme
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data GovtSchemeConsentInfo = GovtSchemeConsentInfo {consentGiven :: Kernel.Prelude.Bool, scheme :: Domain.Types.DriverGovtScheme.GovtScheme}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GovtSchemeConsentReq = GovtSchemeConsentReq {consent :: Kernel.Prelude.Bool, scheme :: Domain.Types.DriverGovtScheme.GovtScheme}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GovtSchemeConsentRes = GovtSchemeConsentRes {schemes :: [GovtSchemeConsentInfo]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
