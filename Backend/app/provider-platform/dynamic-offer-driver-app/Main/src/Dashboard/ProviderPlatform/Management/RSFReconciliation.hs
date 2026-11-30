{-# OPTIONS_GHC -Wno-orphans #-}

module Dashboard.ProviderPlatform.Management.RSFReconciliation (module ReExport) where

import API.Types.ProviderPlatform.Management.Endpoints.RSFReconciliation
import Dashboard.Common as ReExport
import Kernel.Prelude

instance HideSecrets BankVerifyReq where
  hideSecrets = identity

instance HideSecrets ManualConfirmReq where
  hideSecrets = identity

instance HideSecrets ManualAllocationReq where
  hideSecrets = identity
