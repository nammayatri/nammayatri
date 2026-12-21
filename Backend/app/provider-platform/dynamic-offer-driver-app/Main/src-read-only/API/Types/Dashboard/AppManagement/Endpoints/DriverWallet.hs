{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.DriverWallet where

import qualified "this" API.Types.UI.DriverWallet
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Action.UI.Plan
import qualified "this" Domain.Types.Person
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified "payment" Lib.Payment.Domain.Types.PayoutRequest
import Servant

data AirportCashRechargeRequest = AirportCashRechargeRequest {amount :: Kernel.Types.Common.HighPrecMoney, referenceId :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AirportCashRechargeRequest where
  hideSecrets = Kernel.Prelude.identity

data BankAccountItem = BankAccountItem
  { accountId :: Kernel.Prelude.Text,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Driver,
    role :: Domain.Types.Person.Role,
    firstName :: Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chargesEnabled :: Kernel.Prelude.Bool,
    payoutsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    detailsSubmitted :: Kernel.Prelude.Bool,
    bankName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankAccountLast4 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BankAccountListResponse = BankAccountListResponse {items :: [BankAccountItem], count :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetDriverWalletWalletBalance = "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "balance" :> Get '[JSON] API.Types.UI.DriverWallet.WalletBalanceResponse

type GetDriverWalletWalletTransactions =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "transactions"
    :> QueryParam
         "fromDate"
         Kernel.Prelude.UTCTime
    :> QueryParam "toDate" Kernel.Prelude.UTCTime
    :> QueryParam
         "aggBy"
         API.Types.UI.DriverWallet.AggregationLevel
    :> QueryParam
         "fetchEarnings"
         Kernel.Prelude.Bool
    :> Get
         '[JSON]
         API.Types.UI.DriverWallet.WalletSummaryResponse

type PostDriverWalletWalletPayout = "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "payout" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostDriverWalletWalletTopup =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "topup"
    :> ReqBody
         '[JSON]
         API.Types.UI.DriverWallet.TopUpRequest
    :> Post '[JSON] Domain.Action.UI.Plan.PlanSubscribeRes

type PostDriverWalletWalletAirportCashRecharge =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "airportCashRecharge"
    :> ReqBody
         '[JSON]
         AirportCashRechargeRequest
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetDriverWalletWalletPayoutHistory =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "payoutHistory"
    :> QueryParam
         "from"
         Kernel.Prelude.UTCTime
    :> QueryParam "to" Kernel.Prelude.UTCTime
    :> QueryParam
         "status"
         [Lib.Payment.Domain.Types.PayoutRequest.PayoutRequestStatus]
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         '[JSON]
         API.Types.UI.DriverWallet.PayoutHistoryResponse

type GetDriverWalletWalletTransactionHistory =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "transactionHistory"
    :> QueryParam
         "fromDate"
         Kernel.Prelude.UTCTime
    :> QueryParam "toDate" Kernel.Prelude.UTCTime
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         '[JSON]
         API.Types.UI.DriverWallet.WalletTransactionHistoryResponse

type GetDriverWalletWalletLedgerHistory =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "ledgerHistory"
    :> QueryParam
         "fromDate"
         Kernel.Prelude.UTCTime
    :> QueryParam "toDate" Kernel.Prelude.UTCTime
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "entityId"
         Kernel.Prelude.Text
    :> QueryParam
         "fetchEarnings"
         Kernel.Prelude.Bool
    :> Get
         '[JSON]
         API.Types.UI.DriverWallet.WalletLedgerEntriesResponse

type GetDriverWalletBankAccounts =
  "bankAccounts" :> QueryParam "accountId" Kernel.Prelude.Text :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> Get
         '[JSON]
         BankAccountListResponse

data DriverWalletUserActionType
  = GET_DRIVER_WALLET_WALLET_BALANCE
  | GET_DRIVER_WALLET_WALLET_TRANSACTIONS
  | POST_DRIVER_WALLET_WALLET_PAYOUT
  | POST_DRIVER_WALLET_WALLET_TOPUP
  | POST_DRIVER_WALLET_WALLET_AIRPORT_CASH_RECHARGE
  | GET_DRIVER_WALLET_WALLET_PAYOUT_HISTORY
  | GET_DRIVER_WALLET_WALLET_TRANSACTION_HISTORY
  | GET_DRIVER_WALLET_WALLET_LEDGER_HISTORY
  | GET_DRIVER_WALLET_BANK_ACCOUNTS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''DriverWalletUserActionType])
