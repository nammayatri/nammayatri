{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DriverWallet where

import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Time
import qualified Domain.Types.DriverInformation
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified Domain.Types.TranslationKey
import qualified Domain.Types.WalletTransaction
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import qualified Lib.Finance.Domain.Types.LedgerEntry
import qualified Lib.Payment.Domain.Types.Common
import qualified Lib.Payment.Domain.Types.PaymentOrder
import qualified Lib.Payment.Domain.Types.PayoutRequest
import qualified Lib.Payment.Domain.Types.SupportReferences
import Servant
import Tools.Auth

data AggregationLevel
  = Day
  | Week
  | Month
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data PaymentOrderInfo = PaymentOrderInfo {id :: Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentOrder.PaymentOrder, walletStatus :: Domain.Types.WalletTransaction.WalletTransactionStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutHistoryItem = PayoutHistoryItem
  { amount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    bankAccountLast4 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankReference :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankReferenceType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    entityName :: Kernel.Prelude.Maybe Lib.Payment.Domain.Types.Common.EntityName,
    failureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    ledgerEntryIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    ledgerTransferAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    merchantTopUpAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    payoutFee :: Kernel.Types.Common.HighPrecMoney,
    payoutMethod :: Kernel.Prelude.Text,
    payoutRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payoutType :: Kernel.Prelude.Maybe Lib.Payment.Domain.Types.PayoutRequest.PayoutType,
    payoutVpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Lib.Payment.Domain.Types.PayoutRequest.PayoutRequestStatus,
    statusUpdatedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    supportReferences :: Kernel.Prelude.Maybe Lib.Payment.Domain.Types.SupportReferences.SupportReferences,
    timestamp :: Data.Time.UTCTime,
    transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    transferAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutHistoryResponse = PayoutHistoryResponse
  { items :: [PayoutHistoryItem],
    lastPayout :: Kernel.Prelude.Maybe PayoutHistoryItem,
    nextScheduledPayoutAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    totalPaidOut :: Kernel.Types.Common.HighPrecMoney,
    totalPending :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PendingPayoutInfo = PendingPayoutInfo {amount :: Kernel.Types.Common.HighPrecMoney, count :: Kernel.Prelude.Int, kind :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TopUpRequest = TopUpRequest {amount :: Kernel.Types.Common.HighPrecMoney, purpose :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletAggregateBucket = WalletAggregateBucket
  { deductions :: Kernel.Types.Common.HighPrecMoney,
    earnings :: Kernel.Types.Common.HighPrecMoney,
    from :: Data.Time.UTCTime,
    netEarnings :: Kernel.Types.Common.HighPrecMoney,
    to :: Data.Time.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletAutopayInfo = WalletAutopayInfo
  { mandateMaxAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    nextRechargeAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    nextRechargeAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    status :: Kernel.Prelude.Maybe Domain.Types.DriverInformation.DriverAutoPayStatus,
    triggerBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletBalanceResponse = WalletBalanceResponse
  { autopay :: Kernel.Prelude.Maybe WalletAutopayInfo,
    blockerEnforced :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    currentBalance :: Kernel.Types.Common.HighPrecMoney,
    helpEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSubscriptionWalletManaged :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    minimumBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    pendingPayouts :: Kernel.Prelude.Maybe [PendingPayoutInfo],
    showWithdrawOption :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    walletStage :: Kernel.Prelude.Maybe WalletStage,
    withdrawableBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletItem = WalletItem
  { itemName :: Domain.Types.TranslationKey.TranslatedText,
    itemReference :: Kernel.Prelude.Text,
    itemValue :: Kernel.Types.Common.HighPrecMoney,
    nonRedeemableBalance :: Kernel.Types.Common.HighPrecMoney,
    redeemableBalance :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletItemGroup = WalletItemGroup {items :: [WalletItem], totalAmount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerEntriesResponse = WalletLedgerEntriesResponse
  { additions :: WalletLedgerTotal,
    deductions :: WalletLedgerTotal,
    endingBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    groups :: [WalletLedgerEntryGroup],
    netAmount :: Kernel.Types.Common.HighPrecMoney,
    startingBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    totalGroups :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerEntryGroup = WalletLedgerEntryGroup
  { date :: Data.Time.UTCTime,
    entries :: [WalletLedgerEntryItem],
    groupData :: Kernel.Prelude.Maybe WalletLedgerGroupData,
    groupType :: WalletLedgerEntryGroupType,
    netAmount :: Kernel.Types.Common.HighPrecMoney,
    referenceId :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerEntryGroupType
  = RIDE
  | CANCELLED_BOOKING
  | WALLET_PAYOUT
  | OTHER
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerEntryItem = WalletLedgerEntryItem
  { account :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    date :: Data.Time.UTCTime,
    entityReferenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    entityReferenceType :: Kernel.Prelude.Maybe Lib.Finance.Domain.Types.LedgerEntry.EntityReferenceType,
    entryId :: Kernel.Types.Id.Id Lib.Finance.Domain.Types.LedgerEntry.LedgerEntry,
    isCredit :: Kernel.Prelude.Bool,
    isDisplayOnly :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isReversal :: Kernel.Prelude.Bool,
    itemName :: Domain.Types.TranslationKey.TranslatedText,
    itemReference :: Kernel.Prelude.Text,
    itemValue :: Kernel.Types.Common.HighPrecMoney,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reversalOf :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Finance.Domain.Types.LedgerEntry.LedgerEntry),
    settlementStatus :: Kernel.Prelude.Maybe Lib.Finance.Domain.Types.LedgerEntry.SettlementStatus,
    status :: Kernel.Prelude.Maybe Lib.Finance.Domain.Types.LedgerEntry.EntryStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerGroupData
  = RideWallet WalletLedgerRideInfo
  | PayoutWallet WalletPaymentInfo
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerRideInfo = WalletLedgerRideInfo
  { driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isOnline :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    rideEndTime :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    rideId :: Kernel.Types.Id.Id Domain.Types.Ride.Ride,
    rideShortId :: Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerTotal = WalletLedgerTotal
  { items :: [WalletItem],
    nonRedeemableAmount :: Kernel.Types.Common.HighPrecMoney,
    redeemableAmount :: Kernel.Types.Common.HighPrecMoney,
    totalAmount :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLineStatus
  = DONE
  | WAITING
  | PAYMENT_FAILED
  | MONEY_RETURNED
  | BEING_CHECKED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletPaymentInfo = WalletPaymentInfo
  { completedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    initiatedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    kind :: WalletPaymentKind,
    payoutVpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    referenceId :: Kernel.Prelude.Text,
    scheduledAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    stage :: WalletPaymentStage,
    transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletPaymentKind
  = TOPUP
  | AUTOPAY
  | PAYOUT
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletPaymentStage
  = INITIATED
  | PROCESSING
  | SUCCESS
  | FAILED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletPayoutConfig = WalletPayoutConfig
  { minimumPayoutAmount :: Kernel.Types.Common.HighPrecMoney,
    payoutCutOffDays :: Kernel.Prelude.Int,
    payoutEnabled :: Kernel.Prelude.Bool,
    payoutFee :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletStage
  = COMING_SOON
  | LIVE
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletSummaryResponse = WalletSummaryResponse
  { additions :: WalletItemGroup,
    agg :: [WalletAggregateBucket],
    currentBalance :: Kernel.Types.Common.HighPrecMoney,
    deductions :: WalletItemGroup,
    holdBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    netEarningsBalance :: Kernel.Types.Common.HighPrecMoney,
    nonRedeemableBalance :: Kernel.Types.Common.HighPrecMoney,
    payoutConfig :: WalletPayoutConfig,
    payoutCutoffAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    processingPayoutBalance :: Kernel.Types.Common.HighPrecMoney,
    redeemableBalance :: Kernel.Types.Common.HighPrecMoney,
    redeemableEntryIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletTransactionHistoryItem = WalletTransactionHistoryItem
  { date :: Data.Time.UTCTime,
    displayStatus :: WalletLineStatus,
    isCredit :: Kernel.Prelude.Bool,
    itemName :: Domain.Types.TranslationKey.TranslatedText,
    itemReference :: Kernel.Prelude.Text,
    itemValue :: Kernel.Types.Common.HighPrecMoney,
    lineRef :: Kernel.Prelude.Text,
    payment :: Kernel.Prelude.Maybe WalletPaymentInfo,
    paymentOrder :: Kernel.Prelude.Maybe PaymentOrderInfo,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideShortId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Lib.Finance.Domain.Types.LedgerEntry.EntryStatus,
    subtitle :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletTransactionHistoryResponse = WalletTransactionHistoryResponse {items :: [WalletTransactionHistoryItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum (''AggregationLevel))
