{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Fleet.Endpoints.PayoutAccount where

import qualified API.Types.ProviderPlatform.Management.DriverRegistration
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types.PaymentMode
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Payout.Interface.Types
import qualified Kernel.External.Verification.Interface.Types
import qualified Kernel.External.Verification.Types
import qualified Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import Servant

data PayoutAccountReq = PayoutAccountReq
  { accountType :: PayoutAccountType,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentMode :: Kernel.Prelude.Maybe Domain.Types.PaymentMode.PaymentMode,
    bankAccountNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankIfscCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutAccountTReq = PayoutAccountTReq
  { accountType :: PayoutAccountType,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentMode :: Kernel.Prelude.Maybe Domain.Types.PaymentMode.PaymentMode,
    bankAccountNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets PayoutAccountReq where
  type ReqWithoutSecrets PayoutAccountReq = PayoutAccountTReq
  hideSecrets (PayoutAccountReq {..}) = (PayoutAccountTReq {accountType = hideSecrets accountType, ..})

data PayoutAccountResp = PayoutAccountResp
  { accountType :: PayoutAccountType,
    bankVerifyResp :: Kernel.Prelude.Maybe Kernel.External.Verification.Interface.Types.VerifyAsyncResp,
    upiRegistrationResp :: Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.DriverRegistration.PayoutRegistrationRes
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutAccountStatusReq = PayoutAccountStatusReq
  { accountType :: PayoutAccountType,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    upiOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutAccountStatusTReq = PayoutAccountStatusTReq
  { accountType :: PayoutAccountType,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    upiOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets PayoutAccountStatusReq where
  type ReqWithoutSecrets PayoutAccountStatusReq = PayoutAccountStatusTReq
  hideSecrets (PayoutAccountStatusReq {..}) = (PayoutAccountStatusTReq {accountType = hideSecrets accountType, ..})

data PayoutAccountStatusResp = PayoutAccountStatusResp
  { accountType :: PayoutAccountType,
    bankInfoResp :: Kernel.Prelude.Maybe Kernel.External.Verification.Types.BankAccountVerificationResponse,
    upiStatusResp :: Kernel.Prelude.Maybe Kernel.External.Payout.Interface.Types.PayoutOrderStatusResp
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutAccountType
  = BANK
  | UPI
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PayoutAccountType where
  hideSecrets = Kernel.Prelude.identity

type PostPayoutAccount = "payout" :> "account" :> ReqBody '[JSON] PayoutAccountReq :> Post '[JSON] PayoutAccountResp

type PostPayoutAccountStatus = "payout" :> "account" :> "status" :> ReqBody '[JSON] PayoutAccountStatusReq :> Post '[JSON] PayoutAccountStatusResp

data PayoutAccountUserActionType
  = POST_PAYOUT_ACCOUNT
  | POST_PAYOUT_ACCOUNT_STATUS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''PayoutAccountUserActionType])
