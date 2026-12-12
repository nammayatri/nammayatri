{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.DriverWallet where

import qualified "this" API.Types.UI.DriverWallet
import Data.Aeson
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
import Kernel.Utils.TH
import qualified "payment" Lib.Payment.Domain.Types.PayoutRequest
import Servant

data AirportCashRechargeRequest = AirportCashRechargeRequest {amount :: Kernel.Types.Common.HighPrecMoney, referenceId :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AirportCashRechargeRequest where
  hideSecrets = Kernel.Prelude.identity

data OfferPayoutItem = OfferPayoutItem
  { rideId :: Kernel.Prelude.Text,
    rideShortId :: Kernel.Prelude.Text,
    rideEndedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverId :: Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    walletOwnerId :: Kernel.Prelude.Text,
    walletOwnerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    amount :: Kernel.Types.Common.HighPrecMoney,
    creditedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    status :: OfferPayoutStatus,
    creditedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    creditEntryId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    creditedById :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    creditReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payoutFailureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payoutRequestedById :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paidOutAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OfferPayoutListRes = OfferPayoutListRes {items :: [OfferPayoutItem], totalCount :: Kernel.Prelude.Int, buckets :: [OfferPayoutStatusTotal]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OfferPayoutStatus
  = NOT_CREDITED
  | CREDITED
  | PAYING_OUT
  | PAID_OUT
  | PAYOUT_FAILED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data OfferPayoutStatusTotal = OfferPayoutStatusTotal {status :: OfferPayoutStatus, count :: Kernel.Prelude.Int, totalAmount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletCreditReq = WalletCreditReq
  { referenceType :: Kernel.Prelude.Text,
    referenceId :: Kernel.Prelude.Text,
    amount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets WalletCreditReq where
  hideSecrets = Kernel.Prelude.identity

data WalletCreditResp = WalletCreditResp {walletOwnerId :: Kernel.Prelude.Text, ledgerEntryId :: Kernel.Prelude.Text, amount :: Kernel.Types.Common.HighPrecMoney, alreadyCredited :: Kernel.Prelude.Bool}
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

type PostDriverWalletWalletPayout =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "payout" :> QueryParam "creditEntryId" Kernel.Prelude.Text
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostDriverWalletWalletCredit =
  "wallet" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Driver) :> "credit" :> ReqBody '[JSON] WalletCreditReq
    :> Post
         '[JSON]
         WalletCreditResp

type GetDriverWalletWalletOfferPayoutList =
  "wallet" :> "offerPayout" :> "list" :> QueryParam "status" OfferPayoutStatus :> QueryParam "search" Kernel.Prelude.Text
    :> QueryParam
         "from"
         Kernel.Prelude.UTCTime
    :> QueryParam "to" Kernel.Prelude.UTCTime
    :> QueryParam
         "sortDesc"
         Kernel.Prelude.Bool
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         '[JSON]
         OfferPayoutListRes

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

data DriverWalletUserActionType
  = GET_DRIVER_WALLET_WALLET_BALANCE
  | GET_DRIVER_WALLET_WALLET_TRANSACTIONS
  | POST_DRIVER_WALLET_WALLET_PAYOUT
  | POST_DRIVER_WALLET_WALLET_CREDIT
  | GET_DRIVER_WALLET_WALLET_OFFER_PAYOUT_LIST
  | POST_DRIVER_WALLET_WALLET_TOPUP
  | POST_DRIVER_WALLET_WALLET_AIRPORT_CASH_RECHARGE
  | GET_DRIVER_WALLET_WALLET_PAYOUT_HISTORY
  | GET_DRIVER_WALLET_WALLET_TRANSACTION_HISTORY
  | GET_DRIVER_WALLET_WALLET_LEDGER_HISTORY
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''OfferPayoutStatus)

$(Data.Singletons.TH.genSingletons [''DriverWalletUserActionType])
