{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.FinanceManagement where

import qualified Dashboard.Common
import Data.Aeson
import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified "beckn-spec" Domain.Types.Invoice
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import qualified Lib.Finance.Core.Types
import qualified Lib.Finance.Domain.Types.AuditEntry
import qualified Lib.Finance.Domain.Types.Invoice
import qualified Lib.Finance.Domain.Types.JournalEntryTransaction
import qualified Lib.Finance.Domain.Types.LedgerEntry
import qualified Lib.Finance.Domain.Types.SapJournalEntry
import qualified Lib.Finance.Reconciliation.Types
import Servant
import Servant.Client

data AdjustmentCategory
  = RideRelatedCredit
  | RideRelatedDebit
  | PayoutRelatedCredit
  | PayoutRelatedDebit
  | TdsReimbursementCredit
  | TdsReimbursementDebit
  | IncentiveCredit
  | IncentiveDebit
  | MiscellaneousCredit
  | MiscellaneousDebit
  | TdsDeductionDebit
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data AdjustmentDirection
  = Credit
  | Debit
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data AdjustmentRequestStatus
  = PENDING_APPROVAL
  | REJECTED
  | POSTED
  | POST_FAILED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data AuditListItem = AuditListItem
  { auditEntryId :: Kernel.Prelude.Text,
    entityType :: Lib.Finance.Domain.Types.AuditEntry.AuditEntityType,
    entityId :: Kernel.Prelude.Text,
    action :: Lib.Finance.Domain.Types.AuditEntry.AuditAction,
    actorType :: Lib.Finance.Core.Types.ActorType,
    actorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    previousState :: Kernel.Prelude.Maybe Data.Aeson.Value,
    newState :: Kernel.Prelude.Maybe Data.Aeson.Value,
    metadata :: Kernel.Prelude.Maybe Data.Aeson.Value,
    ipAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AuditListRes = AuditListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, auditEntries :: [AuditListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeductionTypeOption = DeductionTypeOption {referenceId :: Kernel.Prelude.Text, name :: Domain.Types.TranslationKey.TranslatedText}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EarningsSummaryRes = EarningsSummaryRes
  { totalRideEarnings :: Kernel.Types.Common.HighPrecMoney,
    totalIncentives :: Kernel.Types.Common.HighPrecMoney,
    totalPenalties :: Kernel.Types.Common.HighPrecMoney,
    grossEarnings :: Kernel.Types.Common.HighPrecMoney,
    totalTdsDeducted :: Kernel.Types.Common.HighPrecMoney,
    totalGstDeducted :: Kernel.Types.Common.HighPrecMoney,
    netEarnings :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FinanceInvoicePdfResp = FinanceInvoicePdfResp {pdfBase64 :: Kernel.Prelude.Text, invoiceNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FinanceInvoicePdfUrlResp = FinanceInvoicePdfUrlResp {invoiceId :: Kernel.Prelude.Text, pdfUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOperatorListItem = FleetOperatorListItem
  { fleetOperatorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    legalName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    gstin :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementPreference :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    linkedDriverIds :: [Kernel.Prelude.Text],
    totalEarnings :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    totalDeductions :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    outstandingBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    payoutReference :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payoutAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    payoutStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOperatorListRes = FleetOperatorListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, fleetOperators :: [FleetOperatorListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data InvoiceListItem = InvoiceListItem
  { invoiceId :: Kernel.Prelude.Text,
    invoiceNumber :: Kernel.Prelude.Text,
    invoiceType :: Domain.Types.Invoice.InvoiceType,
    invoiceDate :: Kernel.Prelude.UTCTime,
    invoiceStatus :: Lib.Finance.Domain.Types.Invoice.InvoiceStatus,
    counterpartyType :: Kernel.Prelude.Text,
    counterpartyId :: Kernel.Prelude.Text,
    taxableValue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gstRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    gstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    totalInvoiceValue :: Kernel.Types.Common.HighPrecMoney,
    tdsReference :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    irn :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    qrCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    subscriptionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cgstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    sgstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    igstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    supplierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    supplierAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    supplierGstin :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    supplierTaxNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    supplierId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantGstin :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issuedToName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issuedToAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issuedByName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issuedByAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    gstinOfParty :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sacCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentMethod :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    taxableValueOfServiceSupplied :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    lineItems :: Data.Aeson.Value,
    generatedAt :: Kernel.Prelude.UTCTime,
    taxRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    issuedToTaxNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issuedByTaxNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    recognizedRevenue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    deferredRevenue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    linkedInvoices :: [LinkedInvoices],
    referenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data InvoiceListRes = InvoiceListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, invoices :: [InvoiceListItem], deductionTypes :: [DeductionTypeOption]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LedgerAdjustmentItem = LedgerAdjustmentItem
  { adjustmentRequestId :: Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest,
    personId :: Kernel.Types.Id.Id Dashboard.Common.Person,
    category :: AdjustmentCategory,
    direction :: AdjustmentDirection,
    amount :: Kernel.Types.Common.PriceAPIEntity,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    referenceType :: Kernel.Prelude.Text,
    referenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    adminMakerId :: Kernel.Types.Id.Id Dashboard.Common.Person,
    adminCheckerId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person),
    adminMakerName :: Kernel.Prelude.Text,
    adminCheckerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: AdjustmentRequestStatus,
    errorMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    ledgerEntryId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    postedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rejectionReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rejectedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LedgerAdjustmentListRes = LedgerAdjustmentListRes {summary :: Dashboard.Common.Summary, adjustmentRequests :: [LedgerAdjustmentItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LedgerAdjustmentRejectReq = LedgerAdjustmentRejectReq {rejectionReason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets LedgerAdjustmentRejectReq where
  hideSecrets = Kernel.Prelude.identity

data LinkedInvoices = LinkedInvoices {invoiceType :: Domain.Types.Invoice.InvoiceType, invoices :: [InvoiceListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LinkedRideItem = LinkedRideItem {rideId :: Kernel.Prelude.Text, bookingId :: Kernel.Prelude.Text, rideCreatedAt :: Kernel.Prelude.UTCTime, rideSubscriptionDebitAmount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentModeFilter
  = UPI
  | Card
  | NetBanking
  | Wallet
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data PaymentSettlementListItem = PaymentSettlementListItem
  { subscriptionPurchaseId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantRefNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgApprovalCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    transactionDateAndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    transactionType :: Kernel.Prelude.Maybe TransactionTypeFilter,
    chargedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    paymentStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgFees :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gstOnPgFees :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    netAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    merchantId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverMobileNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverEmailId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chargebackAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    chargebackId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chargebackReasonCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chargebackStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    representmentStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    settlementCycle :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    utr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rrnNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reconciliationStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reconciliationDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    differenceAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    bankId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgTxnId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mercId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cardType :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentSettlementListRes = PaymentSettlementListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, settlements :: [PaymentSettlementListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentStatusFilter
  = Success
  | Failed
  | Pending
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data PaymentTransactionReportItem = PaymentTransactionReportItem
  { gatewayTransactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    referenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    correlationId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    parentTransactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    transactionType :: Kernel.Prelude.Maybe TransactionTypeFilter,
    transactionStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    failureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    errorCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    transactionInitiationDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    paymentPageOpenDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    paymentGatewayOpenDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    refundInitiationDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    refundCompletionDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    transactionAmountGross :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    netAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gatewayCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gstOnCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tdsAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    withholdingAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    refundAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    exchangeRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    paymentMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentSubMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    upiId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    upiAppName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cardType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cardNetwork :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    maskedCardNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issuerBank :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    walletProvider :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerMobile :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerEmail :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    subscriptionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatingLocation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    refundId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    refundReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    refundMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    refundStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    ipAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgMerchantId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rrn :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    attemptTimestamp :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentTransactionReportListRes = PaymentTransactionReportListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, transactions :: [PaymentTransactionReportItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutListItem = PayoutListItem
  { payoutReference :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payoutAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    payoutDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    payoutStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutListRes = PayoutListRes {totalItems :: Kernel.Prelude.Int, payouts :: [PayoutListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PgGateway
  = Juspay
  | BillDesk
  | RazorPay
  | CCAvenue
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data ReconciliationEntry = ReconciliationEntry
  { entityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    partyId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sourceRecordId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    targetRecordId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    component :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    expectedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    actualAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    variance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    disputeAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    reconStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mismatchReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mismatchCategory :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timestamp :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    transactionDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    settlementDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    settlementId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    settlementMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rrn :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    utr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pgTxnId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    subscriptionAmountExclGst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gstOnSubscription :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    totalTransactionAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    subscriptionPurchaseId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    purchaseTimestamp :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    purchaseStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    planName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    entitledAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    consumedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    remainingAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    transactionType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    linkedEntityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideCompletedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rideEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    sourceCreatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    entryKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    firstSeenAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    sourceLifecycle :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    open :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    resolvedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    closeReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    groupTargetKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    groupSourceTotal :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    groupTargetAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ReconciliationRes = ReconciliationRes {summary :: ReconciliationSummary, totalItems :: Kernel.Prelude.Int, exceptions :: [ReconciliationEntry], completed :: [ReconciliationEntry]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ReconciliationSummary = ReconciliationSummary
  { totalRecords :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    totalDiscrepancies :: Kernel.Prelude.Int,
    matchedRecords :: Kernel.Prelude.Int,
    matchRate :: Kernel.Prelude.Text,
    sourceTotal :: Kernel.Types.Common.HighPrecMoney,
    targetTotal :: Kernel.Types.Common.HighPrecMoney,
    varianceAmount :: Kernel.Types.Common.HighPrecMoney,
    disputeAmountTotal :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ReconciliationTriggerReq = ReconciliationTriggerReq
  { domain :: Lib.Finance.Reconciliation.Types.Domain,
    source :: Lib.Finance.Reconciliation.Types.DataSource,
    target :: Lib.Finance.Reconciliation.Types.DataSource,
    day :: Kernel.Prelude.Maybe Data.Time.Day,
    runAt :: Kernel.Prelude.Maybe Kernel.Prelude.TimeOfDay
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ReconciliationTriggerRes = ReconciliationTriggerRes {success :: Kernel.Prelude.Bool, message :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SapJournalItem = SapJournalItem
  { id :: Kernel.Prelude.Text,
    belnr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    batchId :: Kernel.Prelude.Text,
    blart :: Kernel.Prelude.Text,
    transactionType :: Kernel.Prelude.Text,
    description :: Kernel.Prelude.Text,
    budat :: Kernel.Prelude.Text,
    bldat :: Kernel.Prelude.Text,
    gjahr :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    totalDebitAmount :: Kernel.Types.Common.HighPrecMoney,
    totalCreditAmount :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Prelude.Text,
    transactionCount :: Kernel.Prelude.Int,
    glNumber :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    glName :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    sapMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    merchantId :: Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SapJournalListRes = SapJournalListRes {journals :: [SapJournalItem], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SapJournalTransactionItem = SapJournalTransactionItem
  { debitAmount :: Kernel.Types.Common.HighPrecMoney,
    creditAmount :: Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Prelude.Text,
    description :: Kernel.Prelude.Text,
    referenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    referenceType :: Kernel.Prelude.Maybe Lib.Finance.Domain.Types.JournalEntryTransaction.ReferenceType,
    creationDate :: Kernel.Prelude.UTCTime,
    createdBy :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SapJournalTransactionsRes = SapJournalTransactionsRes {total :: Kernel.Prelude.Int, transactions :: [SapJournalTransactionItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubmitLedgerAdjustmentReq = SubmitLedgerAdjustmentReq
  { personId :: Kernel.Types.Id.Id Dashboard.Common.Person,
    category :: AdjustmentCategory,
    direction :: AdjustmentDirection,
    amount :: Kernel.Types.Common.PriceAPIEntity,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    referenceType :: Kernel.Prelude.Text,
    referenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    documentBase64 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentFileExtension :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubmitLedgerAdjustmentTReq = SubmitLedgerAdjustmentTReq
  { personId :: Kernel.Types.Id.Id Dashboard.Common.Person,
    category :: AdjustmentCategory,
    direction :: AdjustmentDirection,
    amount :: Kernel.Types.Common.PriceAPIEntity,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    referenceType :: Kernel.Prelude.Text,
    referenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    documentFileExtension :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubscriptionPurchaseListItem = SubscriptionPurchaseListItem
  { subscriptionPurchaseId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    purchasedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhoneNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerPhoneNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    amount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    planName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    planType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    planAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    planRideCredits :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    planStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    planValidityDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    planGeography :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    planVehicleCategory :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    subscriptionStartDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    subscriptionEndDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    subscriptionStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    baseAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    discountAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    totalAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    grossSubscriptionAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gstRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    gstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cgstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    sgstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    igstAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    totalSubscriptionAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    invoiceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    totalEntitledValue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    utilizedValue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    remainingValue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    revenueRecognized :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    linkedRides :: [LinkedRideItem],
    createdAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    orderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubscriptionPurchaseListRes = SubscriptionPurchaseListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, subscriptions :: [SubscriptionPurchaseListItem], failedOwnerIds :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubscriptionPurchaseStatus
  = SubscriptionPending
  | SubscriptionActive
  | SubscriptionExpired
  | SubscriptionFailed
  | SubscriptionExhausted
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data TdsReimbursementDetailRes = TdsReimbursementDetailRes
  { requestId :: Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest,
    fleetOwnerId :: Kernel.Prelude.Text,
    fleetOwnerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tanNumber :: Kernel.Prelude.Text,
    certNumber :: Kernel.Prelude.Text,
    quarter :: TdsReimbursementQuarter,
    assessmentYear :: Kernel.Prelude.Text,
    certAmount :: Kernel.Types.Common.HighPrecMoney,
    tdsRate :: Kernel.Prelude.Double,
    tdsSection :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    status :: TdsReimbursementStatus,
    rejectionReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    submittedAt :: Kernel.Prelude.UTCTime,
    invoiceLines :: [TdsReimbursementStatusInvoiceLine],
    totalTdsAmount :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementHistoryItem = TdsReimbursementHistoryItem
  { requestId :: Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest,
    quarter :: TdsReimbursementQuarter,
    assessmentYear :: Kernel.Prelude.Text,
    status :: TdsReimbursementStatus,
    tanNumber :: Kernel.Prelude.Text,
    certNumber :: Kernel.Prelude.Text,
    certAmount :: Kernel.Types.Common.HighPrecMoney,
    tdsRate :: Kernel.Prelude.Double,
    tdsSection :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    rejectionReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    submittedAt :: Kernel.Prelude.UTCTime,
    approvedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    creditedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    ledgerEntryId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    invoiceLines :: [TdsReimbursementStatusInvoiceLine],
    totalTdsAmount :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype TdsReimbursementHistoryRes = TdsReimbursementHistoryRes {requests :: [TdsReimbursementHistoryItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementInvoiceLineReq = TdsReimbursementInvoiceLineReq {invoiceId :: Kernel.Types.Id.Id Lib.Finance.Domain.Types.Invoice.Invoice, tdsAmount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementListItem = TdsReimbursementListItem
  { requestId :: Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest,
    fleetOwnerId :: Kernel.Prelude.Text,
    fleetOwnerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    adminMakerId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person),
    adminCheckerId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person),
    adminMakerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    adminCheckerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tanNumber :: Kernel.Prelude.Text,
    certNumber :: Kernel.Prelude.Text,
    quarter :: TdsReimbursementQuarter,
    assessmentYear :: Kernel.Prelude.Text,
    tdsSection :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    certAmount :: Kernel.Types.Common.HighPrecMoney,
    status :: TdsReimbursementStatus,
    invoiceCount :: Kernel.Prelude.Int,
    submittedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementListRes = TdsReimbursementListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, tdsReimbursementRequests :: [TdsReimbursementListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementQuarter
  = Q1
  | Q2
  | Q3
  | Q4
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

newtype TdsReimbursementRejectReq = TdsReimbursementRejectReq {rejectionReason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype TdsReimbursementRequestPreviewRes = TdsReimbursementRequestPreviewRes {invoiceLines :: [TdsReimbursementStatusInvoiceLine]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementRequestSubmitReq = TdsReimbursementRequestSubmitReq
  { tanNumber :: Kernel.Prelude.Text,
    certNumber :: Kernel.Prelude.Text,
    quarter :: TdsReimbursementQuarter,
    assessmentYear :: Kernel.Prelude.Text,
    tdsSection :: Kernel.Prelude.Text,
    certAmount :: Kernel.Types.Common.HighPrecMoney,
    tdsRate :: Kernel.Prelude.Double,
    documentId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    invoiceLines :: [TdsReimbursementInvoiceLineReq]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementRequestSubmitRes = TdsReimbursementRequestSubmitRes {requestId :: Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest, status :: TdsReimbursementStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementRequestSubmitTReq = TdsReimbursementRequestSubmitTReq
  { quarter :: TdsReimbursementQuarter,
    assessmentYear :: Kernel.Prelude.Text,
    tdsSection :: Kernel.Prelude.Text,
    certAmount :: Kernel.Types.Common.HighPrecMoney,
    tdsRate :: Kernel.Prelude.Double,
    documentId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    invoiceLines :: [TdsReimbursementInvoiceLineReq]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementStatus
  = TDS_PENDING
  | TDS_APPROVED
  | TDS_REJECTED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data TdsReimbursementStatusInvoiceLine = TdsReimbursementStatusInvoiceLine
  { invoiceId :: Kernel.Types.Id.Id Lib.Finance.Domain.Types.Invoice.Invoice,
    invoiceNumber :: Kernel.Prelude.Text,
    invoiceDate :: Data.Time.Day,
    baseValue :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    gst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    invoiceValue :: Kernel.Types.Common.HighPrecMoney,
    tdsAmount :: Kernel.Types.Common.HighPrecMoney,
    revenueRecognisedSnapshot :: Kernel.Types.Common.HighPrecMoney,
    tdsCreditReceivable :: Kernel.Types.Common.HighPrecMoney,
    deferment :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsReimbursementStatusRes = TdsReimbursementStatusRes
  { status :: Kernel.Prelude.Maybe TdsReimbursementStatus,
    requestId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest),
    tanNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    certNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    certAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    tdsSection :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    rejectionReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    submittedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    approvedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    creditedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    ledgerEntryId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    invoiceLines :: [TdsReimbursementStatusInvoiceLine],
    totalTdsAmount :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TransactionTypeFilter
  = Order
  | Refund
  | Chargeback
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data WalletLedgerItem = WalletLedgerItem
  { walletTxnId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    walletTxnDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    sourceType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sourceReferenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    creditAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    debitAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    openingBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    closingBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    subscriptionAllocations :: Kernel.Prelude.Maybe [Lib.Finance.Domain.Types.LedgerEntry.SubscriptionCreditAllocation],
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletLedgerRes = WalletLedgerRes
  { availableWalletBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    lockedWalletBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    lastWalletUpdatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    totalItems :: Kernel.Prelude.Int,
    ledgerEntries :: [WalletLedgerItem],
    expiryEntries :: Kernel.Prelude.Maybe [WalletLedgerItem],
    creditEntries :: Kernel.Prelude.Maybe [WalletLedgerItem],
    subscriptionId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase)
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type API = "financeManagement" :> (GetFinanceManagementSubscriptionPurchaseList :<|> (GetFinanceManagementFinanceInvoicePdf :<|> (GetFinanceManagementFinanceInvoicePdfUrl :<|> (GetFinanceManagementFinanceInvoiceList :<|> (GetFinanceManagementFinanceAuditList :<|> (GetFinanceManagementFinanceReconciliation :<|> (GetFinanceManagementFinancePaymentSettlementList :<|> (GetFinanceManagementFinancePaymentGatewayTransactionList :<|> (GetFinanceManagementFinanceWalletLedger :<|> (PostFinanceManagementReconciliationTrigger :<|> (PostFinanceManagementFinanceAdjustmentSubmitHelper :<|> (GetFinanceManagementFinanceAdjustmentListHelper :<|> (PostFinanceManagementFinanceAdjustmentApproveHelper :<|> (PostFinanceManagementFinanceAdjustmentRejectHelper :<|> (GetFinanceManagementFinanceSapJournals :<|> (GetFinanceManagementFinanceSapJournalsTransactions :<|> (PostFinanceManagementTdsReimbursementRequestSubmitHelper :<|> (PostFinanceManagementTdsReimbursementRequestPreviewHelper :<|> (GetFinanceManagementTdsReimbursementStatusHelper :<|> (GetFinanceManagementTdsReimbursementHistoryHelper :<|> (GetFinanceManagementTdsReimbursementListHelper :<|> (GetFinanceManagementTdsReimbursement :<|> PostFinanceManagementTdsReimbursementRejectHelper))))))))))))))))))))))

type GetFinanceManagementSubscriptionPurchaseList =
  "subscriptionPurchase"
    :> ( "list"
           :> ( QueryParam "amountMax" Kernel.Types.Common.HighPrecMoney
                  :> ( QueryParam
                         "amountMin"
                         Kernel.Types.Common.HighPrecMoney
                         :> ( QueryParam "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
                                :> ( QueryParam
                                       "fleetOwnerId"
                                       Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "from"
                                              Kernel.Prelude.UTCTime
                                              :> ( QueryParam
                                                     "limit"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "serviceName"
                                                                   Kernel.Prelude.Text
                                                                   :> ( QueryParam
                                                                          "status"
                                                                          SubscriptionPurchaseStatus
                                                                          :> ( QueryParam
                                                                                 "subscriptionId"
                                                                                 Kernel.Prelude.Text
                                                                                 :> ( QueryParam
                                                                                        "to"
                                                                                        Kernel.Prelude.UTCTime
                                                                                        :> Get
                                                                                             ('[JSON])
                                                                                             SubscriptionPurchaseListRes
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceInvoicePdf =
  "finance"
    :> ( "invoice"
           :> ( "pdf"
                  :> ( QueryParam "fleetOwnerOrDriverId" Kernel.Prelude.Text
                         :> ( QueryParam
                                "from"
                                Kernel.Prelude.UTCTime
                                :> ( QueryParam "invoiceId" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "invoiceNumber"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "invoiceType"
                                                     Domain.Types.Invoice.InvoiceType
                                                     :> ( QueryParam
                                                            "issuedToType"
                                                            Domain.Types.Invoice.IssuedToType
                                                            :> ( QueryParam
                                                                   "issuedToTypes"
                                                                   [Domain.Types.Invoice.IssuedToType]
                                                                   :> ( QueryParam
                                                                          "language"
                                                                          Kernel.External.Types.Language
                                                                          :> ( QueryParam
                                                                                 "limit"
                                                                                 Kernel.Prelude.Int
                                                                                 :> ( QueryParam
                                                                                        "offset"
                                                                                        Kernel.Prelude.Int
                                                                                        :> ( QueryParam
                                                                                               "rideId"
                                                                                               Kernel.Prelude.Text
                                                                                               :> ( QueryParam
                                                                                                      "status"
                                                                                                      Lib.Finance.Domain.Types.Invoice.InvoiceStatus
                                                                                                      :> ( QueryParam
                                                                                                             "to"
                                                                                                             Kernel.Prelude.UTCTime
                                                                                                             :> Get
                                                                                                                  ('[JSON])
                                                                                                                  FinanceInvoicePdfResp
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceInvoicePdfUrl = "finance" :> ("invoice" :> ("pdfUrl" :> (MandatoryQueryParam "invoiceId" Kernel.Prelude.Text :> Get ('[JSON]) FinanceInvoicePdfUrlResp)))

type GetFinanceManagementFinanceInvoiceList =
  "finance"
    :> ( "invoice"
           :> ( "list"
                  :> ( QueryParam "fleetOwnerOrDriverId" Kernel.Prelude.Text
                         :> ( QueryParam
                                "from"
                                Kernel.Prelude.UTCTime
                                :> ( QueryParam "invoiceId" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "invoiceNumber"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "invoiceType"
                                                     Domain.Types.Invoice.InvoiceType
                                                     :> ( QueryParam
                                                            "issuedToType"
                                                            Domain.Types.Invoice.IssuedToType
                                                            :> ( QueryParam
                                                                   "issuedToTypes"
                                                                   [Domain.Types.Invoice.IssuedToType]
                                                                   :> ( QueryParam
                                                                          "limit"
                                                                          Kernel.Prelude.Int
                                                                          :> ( QueryParam
                                                                                 "offset"
                                                                                 Kernel.Prelude.Int
                                                                                 :> ( QueryParam
                                                                                        "referenceId"
                                                                                        Kernel.Prelude.Text
                                                                                        :> ( QueryParam
                                                                                               "status"
                                                                                               Lib.Finance.Domain.Types.Invoice.InvoiceStatus
                                                                                               :> ( QueryParam
                                                                                                      "to"
                                                                                                      Kernel.Prelude.UTCTime
                                                                                                      :> Get
                                                                                                           ('[JSON])
                                                                                                           InvoiceListRes
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceAuditList =
  "finance"
    :> ( "audit"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "from"
                                       Kernel.Prelude.UTCTime
                                       :> ( QueryParam "to" Kernel.Prelude.UTCTime
                                              :> ( QueryParam
                                                     "entityType"
                                                     Lib.Finance.Domain.Types.AuditEntry.AuditEntityType
                                                     :> ( QueryParam
                                                            "action"
                                                            Lib.Finance.Domain.Types.AuditEntry.AuditAction
                                                            :> ( QueryParam
                                                                   "actorType"
                                                                   Lib.Finance.Core.Types.ActorType
                                                                   :> ( QueryParam
                                                                          "actorId"
                                                                          Kernel.Prelude.Text
                                                                          :> ( QueryParam
                                                                                 "entityId"
                                                                                 Kernel.Prelude.Text
                                                                                 :> Get
                                                                                      ('[JSON])
                                                                                      AuditListRes
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceReconciliation =
  "finance"
    :> ( "reconciliation"
           :> ( QueryParam "fromDate" Kernel.Prelude.UTCTime
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam
                                "offset"
                                Kernel.Prelude.Int
                                :> ( QueryParam
                                       "reconStatuses"
                                       [Lib.Finance.Reconciliation.Types.ReconciliationStatus]
                                       :> ( QueryParam
                                              "toDate"
                                              Kernel.Prelude.UTCTime
                                              :> ( MandatoryQueryParam
                                                     "domain"
                                                     Lib.Finance.Reconciliation.Types.Domain
                                                     :> ( MandatoryQueryParam
                                                            "source"
                                                            Lib.Finance.Reconciliation.Types.DataSource
                                                            :> ( MandatoryQueryParam
                                                                   "target"
                                                                   Lib.Finance.Reconciliation.Types.DataSource
                                                                   :> Get
                                                                        ('[JSON])
                                                                        ReconciliationRes
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinancePaymentSettlementList =
  "finance"
    :> ( "payment"
           :> ( "settlement"
                  :> ( "list"
                         :> ( QueryParam "from" Kernel.Prelude.UTCTime
                                :> ( QueryParam
                                       "limit"
                                       Kernel.Prelude.Int
                                       :> ( QueryParam "offset" Kernel.Prelude.Int
                                              :> ( QueryParam
                                                     "paymentOrderShortId"
                                                     (Kernel.Types.Id.ShortId Dashboard.Common.PaymentOrder)
                                                     :> ( QueryParam
                                                            "pgApprovalCode"
                                                            Kernel.Prelude.Text
                                                            :> ( QueryParam
                                                                   "pgGateway"
                                                                   PgGateway
                                                                   :> ( QueryParam
                                                                          "settlementAmountMax"
                                                                          Kernel.Types.Common.HighPrecMoney
                                                                          :> ( QueryParam
                                                                                 "settlementAmountMin"
                                                                                 Kernel.Types.Common.HighPrecMoney
                                                                                 :> ( QueryParam
                                                                                        "settlementFrom"
                                                                                        Kernel.Prelude.UTCTime
                                                                                        :> ( QueryParam
                                                                                               "settlementId"
                                                                                               (Kernel.Types.Id.Id Dashboard.Common.PGPaymentSettlementReport)
                                                                                               :> ( QueryParam
                                                                                                      "settlementTo"
                                                                                                      Kernel.Prelude.UTCTime
                                                                                                      :> ( QueryParam
                                                                                                             "settlementUtr"
                                                                                                             Kernel.Prelude.Text
                                                                                                             :> ( QueryParam
                                                                                                                    "subscriptionPurchaseId"
                                                                                                                    (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase)
                                                                                                                    :> ( QueryParam
                                                                                                                           "to"
                                                                                                                           Kernel.Prelude.UTCTime
                                                                                                                           :> Get
                                                                                                                                ('[JSON])
                                                                                                                                PaymentSettlementListRes
                                                                                                                       )
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinancePaymentGatewayTransactionList =
  "finance"
    :> ( "payment"
           :> ( "gateway"
                  :> ( "transaction"
                         :> ( "list"
                                :> ( QueryParam
                                       "from"
                                       Kernel.Prelude.UTCTime
                                       :> ( QueryParam "gatewayTransactionId" Kernel.Prelude.Text
                                              :> ( QueryParam "limit" Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "paymentMode"
                                                                   PaymentModeFilter
                                                                   :> ( QueryParam
                                                                          "paymentOrderId"
                                                                          (Kernel.Types.Id.ShortId Dashboard.Common.PaymentOrder)
                                                                          :> ( QueryParam
                                                                                 "paymentStatus"
                                                                                 PaymentStatusFilter
                                                                                 :> ( QueryParam
                                                                                        "pgGateway"
                                                                                        PgGateway
                                                                                        :> ( QueryParam
                                                                                               "rrn"
                                                                                               Kernel.Prelude.Text
                                                                                               :> ( QueryParam
                                                                                                      "subscriptionId"
                                                                                                      (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase)
                                                                                                      :> ( QueryParam
                                                                                                             "to"
                                                                                                             Kernel.Prelude.UTCTime
                                                                                                             :> ( QueryParam
                                                                                                                    "txnAmountMax"
                                                                                                                    Kernel.Types.Common.HighPrecMoney
                                                                                                                    :> ( QueryParam
                                                                                                                           "txnAmountMin"
                                                                                                                           Kernel.Types.Common.HighPrecMoney
                                                                                                                           :> Get
                                                                                                                                ('[JSON])
                                                                                                                                PaymentTransactionReportListRes
                                                                                                                       )
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceWalletLedger =
  "finance"
    :> ( "wallet"
           :> ( "ledger"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "driverId"
                                       Kernel.Prelude.Text
                                       :> ( QueryParam "fleetOperatorId" Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "concernedIndividualId"
                                                     Kernel.Prelude.Text
                                                     :> ( QueryParam
                                                            "from"
                                                            Kernel.Prelude.UTCTime
                                                            :> ( QueryParam
                                                                   "to"
                                                                   Kernel.Prelude.UTCTime
                                                                   :> ( QueryParam
                                                                          "sourceType"
                                                                          Kernel.Prelude.Text
                                                                          :> ( QueryParam
                                                                                 "subscriptionId"
                                                                                 (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase)
                                                                                 :> ( QueryParam
                                                                                        "accountType"
                                                                                        Kernel.Prelude.Text
                                                                                        :> Get
                                                                                             ('[JSON])
                                                                                             WalletLedgerRes
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostFinanceManagementReconciliationTrigger = "reconciliation" :> ("trigger" :> (ReqBody ('[JSON]) ReconciliationTriggerReq :> Post ('[JSON]) ReconciliationTriggerRes))

type PostFinanceManagementFinanceAdjustmentSubmit = "finance" :> ("adjustment" :> ("submit" :> (ReqBody ('[JSON]) SubmitLedgerAdjustmentReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)))

type PostFinanceManagementFinanceAdjustmentSubmitHelper =
  "finance"
    :> ( "adjustment"
           :> ( "submit"
                  :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                         :> ( MandatoryQueryParam
                                "requestorName"
                                Kernel.Prelude.Text
                                :> ( ReqBody ('[JSON]) SubmitLedgerAdjustmentReq
                                       :> Post
                                            ('[JSON])
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceAdjustmentList =
  "finance"
    :> ( "adjustment"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam
                                "offset"
                                Kernel.Prelude.Int
                                :> ( QueryParam "adjustmentRequestId" (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest)
                                       :> ( QueryParam
                                              "status"
                                              AdjustmentRequestStatus
                                              :> ( QueryParam
                                                     "personId"
                                                     (Kernel.Types.Id.Id Dashboard.Common.Person)
                                                     :> ( QueryParam
                                                            "excludeCurrentAdminMaker"
                                                            Kernel.Prelude.Bool
                                                            :> ( QueryParam
                                                                   "category"
                                                                   AdjustmentCategory
                                                                   :> ( QueryParam
                                                                          "direction"
                                                                          AdjustmentDirection
                                                                          :> ( QueryParam
                                                                                 "referenceType"
                                                                                 Kernel.Prelude.Text
                                                                                 :> ( QueryParam
                                                                                        "referenceId"
                                                                                        Kernel.Prelude.Text
                                                                                        :> ( QueryParam
                                                                                               "adminMakerId"
                                                                                               (Kernel.Types.Id.Id Dashboard.Common.Person)
                                                                                               :> ( QueryParam
                                                                                                      "adminCheckerId"
                                                                                                      (Kernel.Types.Id.Id Dashboard.Common.Person)
                                                                                                      :> ( QueryParam
                                                                                                             "from"
                                                                                                             Kernel.Prelude.UTCTime
                                                                                                             :> ( QueryParam
                                                                                                                    "to"
                                                                                                                    Kernel.Prelude.UTCTime
                                                                                                                    :> Get
                                                                                                                         ('[JSON])
                                                                                                                         LedgerAdjustmentListRes
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceAdjustmentListHelper =
  "finance"
    :> ( "adjustment"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam
                                "offset"
                                Kernel.Prelude.Int
                                :> ( QueryParam "adjustmentRequestId" (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest)
                                       :> ( QueryParam
                                              "status"
                                              AdjustmentRequestStatus
                                              :> ( QueryParam
                                                     "personId"
                                                     (Kernel.Types.Id.Id Dashboard.Common.Person)
                                                     :> ( QueryParam
                                                            "excludeCurrentAdminMaker"
                                                            Kernel.Prelude.Bool
                                                            :> ( QueryParam
                                                                   "category"
                                                                   AdjustmentCategory
                                                                   :> ( QueryParam
                                                                          "direction"
                                                                          AdjustmentDirection
                                                                          :> ( QueryParam
                                                                                 "referenceType"
                                                                                 Kernel.Prelude.Text
                                                                                 :> ( QueryParam
                                                                                        "referenceId"
                                                                                        Kernel.Prelude.Text
                                                                                        :> ( QueryParam
                                                                                               "adminMakerId"
                                                                                               (Kernel.Types.Id.Id Dashboard.Common.Person)
                                                                                               :> ( QueryParam
                                                                                                      "adminCheckerId"
                                                                                                      (Kernel.Types.Id.Id Dashboard.Common.Person)
                                                                                                      :> ( QueryParam
                                                                                                             "from"
                                                                                                             Kernel.Prelude.UTCTime
                                                                                                             :> ( QueryParam
                                                                                                                    "to"
                                                                                                                    Kernel.Prelude.UTCTime
                                                                                                                    :> ( MandatoryQueryParam
                                                                                                                           "requestorId"
                                                                                                                           Kernel.Prelude.Text
                                                                                                                           :> Get
                                                                                                                                ('[JSON])
                                                                                                                                LedgerAdjustmentListRes
                                                                                                                       )
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostFinanceManagementFinanceAdjustmentApprove =
  "finance"
    :> ( "adjustment"
           :> ( Capture
                  "adjustmentRequestId"
                  (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest)
                  :> ("approve" :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)
              )
       )

type PostFinanceManagementFinanceAdjustmentApproveHelper =
  "finance"
    :> ( "adjustment"
           :> ( Capture
                  "adjustmentRequestId"
                  (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest)
                  :> ( "approve"
                         :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                                :> ( MandatoryQueryParam
                                       "requestorName"
                                       Kernel.Prelude.Text
                                       :> Post
                                            ('[JSON])
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type PostFinanceManagementFinanceAdjustmentReject =
  "finance"
    :> ( "adjustment"
           :> ( Capture
                  "adjustmentRequestId"
                  (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest)
                  :> ("reject" :> (ReqBody ('[JSON]) LedgerAdjustmentRejectReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))
              )
       )

type PostFinanceManagementFinanceAdjustmentRejectHelper =
  "finance"
    :> ( "adjustment"
           :> ( Capture
                  "adjustmentRequestId"
                  (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest)
                  :> ( "reject"
                         :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                                :> ( MandatoryQueryParam
                                       "requestorName"
                                       Kernel.Prelude.Text
                                       :> ( ReqBody
                                              ('[JSON])
                                              LedgerAdjustmentRejectReq
                                              :> Post
                                                   ('[JSON])
                                                   Kernel.Types.APISuccess.APISuccess
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceSapJournals =
  "finance"
    :> ( "sapJournals"
           :> ( QueryParam "batchId" Kernel.Prelude.Text
                  :> ( QueryParam "belnr" Kernel.Prelude.Text
                         :> ( QueryParam
                                "dateFrom"
                                Kernel.Prelude.UTCTime
                                :> ( QueryParam "dateTo" Kernel.Prelude.UTCTime
                                       :> ( QueryParam
                                              "description"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "glNumber"
                                                     Kernel.Prelude.Text
                                                     :> ( QueryParam
                                                            "limit"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "offset"
                                                                   Kernel.Prelude.Int
                                                                   :> ( QueryParam
                                                                          "status"
                                                                          Lib.Finance.Domain.Types.SapJournalEntry.JournalEntryStatus
                                                                          :> ( QueryParam
                                                                                 "transactionType"
                                                                                 Lib.Finance.Domain.Types.SapJournalEntry.TransactionType
                                                                                 :> Get
                                                                                      ('[JSON])
                                                                                      SapJournalListRes
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementFinanceSapJournalsTransactions =
  "finance"
    :> ( "sapJournals"
           :> ( "transactions"
                  :> ( QueryParam "description" Kernel.Prelude.Text
                         :> ( QueryParam
                                "limit"
                                Kernel.Prelude.Int
                                :> ( QueryParam "offset" Kernel.Prelude.Int
                                       :> ( QueryParam
                                              "referenceId"
                                              Kernel.Prelude.Text
                                              :> ( MandatoryQueryParam
                                                     "sapBatchId"
                                                     Kernel.Prelude.Text
                                                     :> ( MandatoryQueryParam
                                                            "transactionType"
                                                            Lib.Finance.Domain.Types.SapJournalEntry.TransactionType
                                                            :> Get
                                                                 ('[JSON])
                                                                 SapJournalTransactionsRes
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostFinanceManagementTdsReimbursementRequestSubmit =
  "tdsReimbursement"
    :> ( "request"
           :> ( "submit"
                  :> ( ReqBody ('[JSON]) TdsReimbursementRequestSubmitReq
                         :> Post
                              ('[JSON])
                              TdsReimbursementRequestSubmitRes
                     )
              )
       )

type PostFinanceManagementTdsReimbursementRequestSubmitHelper =
  "tdsReimbursement"
    :> ( "request"
           :> ( "submit"
                  :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                         :> ( ReqBody
                                ('[JSON])
                                TdsReimbursementRequestSubmitReq
                                :> Post ('[JSON]) TdsReimbursementRequestSubmitRes
                            )
                     )
              )
       )

type PostFinanceManagementTdsReimbursementRequestPreview =
  "tdsReimbursement"
    :> ( "request"
           :> ( "preview"
                  :> ( ReqBody ('[JSON]) TdsReimbursementRequestSubmitReq
                         :> Post
                              ('[JSON])
                              TdsReimbursementRequestPreviewRes
                     )
              )
       )

type PostFinanceManagementTdsReimbursementRequestPreviewHelper =
  "tdsReimbursement"
    :> ( "request"
           :> ( "preview"
                  :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                         :> ( ReqBody
                                ('[JSON])
                                TdsReimbursementRequestSubmitReq
                                :> Post ('[JSON]) TdsReimbursementRequestPreviewRes
                            )
                     )
              )
       )

type GetFinanceManagementTdsReimbursementStatus =
  "tdsReimbursement"
    :> ( "status"
           :> ( MandatoryQueryParam "quarter" TdsReimbursementQuarter
                  :> ( MandatoryQueryParam
                         "assessmentYear"
                         Kernel.Prelude.Text
                         :> Get ('[JSON]) TdsReimbursementStatusRes
                     )
              )
       )

type GetFinanceManagementTdsReimbursementStatusHelper =
  "tdsReimbursement"
    :> ( "status"
           :> ( MandatoryQueryParam "quarter" TdsReimbursementQuarter
                  :> ( MandatoryQueryParam
                         "assessmentYear"
                         Kernel.Prelude.Text
                         :> (MandatoryQueryParam "requestorId" Kernel.Prelude.Text :> Get ('[JSON]) TdsReimbursementStatusRes)
                     )
              )
       )

type GetFinanceManagementTdsReimbursementHistory = "tdsReimbursement" :> ("history" :> Get ('[JSON]) TdsReimbursementHistoryRes)

type GetFinanceManagementTdsReimbursementHistoryHelper = "tdsReimbursement" :> ("history" :> (MandatoryQueryParam "requestorId" Kernel.Prelude.Text :> Get ('[JSON]) TdsReimbursementHistoryRes))

type GetFinanceManagementTdsReimbursementList =
  "tdsReimbursement"
    :> ( "list"
           :> ( QueryParam "limit" Kernel.Prelude.Int
                  :> ( QueryParam "offset" Kernel.Prelude.Int
                         :> ( QueryParam
                                "fleetOwnerId"
                                Kernel.Prelude.Text
                                :> ( QueryParam "tanNumber" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "quarter"
                                              TdsReimbursementQuarter
                                              :> ( QueryParam
                                                     "assessmentYear"
                                                     Kernel.Prelude.Text
                                                     :> ( QueryParam
                                                            "excludeCurrentAdminMaker"
                                                            Kernel.Prelude.Bool
                                                            :> ( QueryParam
                                                                   "status"
                                                                   TdsReimbursementStatus
                                                                   :> ( QueryParam
                                                                          "from"
                                                                          Kernel.Prelude.UTCTime
                                                                          :> ( QueryParam
                                                                                 "to"
                                                                                 Kernel.Prelude.UTCTime
                                                                                 :> Get
                                                                                      ('[JSON])
                                                                                      TdsReimbursementListRes
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementTdsReimbursementListHelper =
  "tdsReimbursement"
    :> ( "list"
           :> ( QueryParam "limit" Kernel.Prelude.Int
                  :> ( QueryParam "offset" Kernel.Prelude.Int
                         :> ( QueryParam
                                "fleetOwnerId"
                                Kernel.Prelude.Text
                                :> ( QueryParam "tanNumber" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "quarter"
                                              TdsReimbursementQuarter
                                              :> ( QueryParam
                                                     "assessmentYear"
                                                     Kernel.Prelude.Text
                                                     :> ( QueryParam
                                                            "excludeCurrentAdminMaker"
                                                            Kernel.Prelude.Bool
                                                            :> ( QueryParam
                                                                   "status"
                                                                   TdsReimbursementStatus
                                                                   :> ( QueryParam
                                                                          "from"
                                                                          Kernel.Prelude.UTCTime
                                                                          :> ( QueryParam
                                                                                 "to"
                                                                                 Kernel.Prelude.UTCTime
                                                                                 :> ( MandatoryQueryParam
                                                                                        "requestorId"
                                                                                        Kernel.Prelude.Text
                                                                                        :> Get
                                                                                             ('[JSON])
                                                                                             TdsReimbursementListRes
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetFinanceManagementTdsReimbursement = "tdsReimbursement" :> (Capture "requestId" (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest) :> Get ('[JSON]) TdsReimbursementDetailRes)

type PostFinanceManagementTdsReimbursementReject =
  "tdsReimbursement"
    :> ( Capture "requestId" (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest)
           :> ( "reject"
                  :> ( ReqBody
                         ('[JSON])
                         TdsReimbursementRejectReq
                         :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostFinanceManagementTdsReimbursementRejectHelper =
  "tdsReimbursement"
    :> ( Capture
           "requestId"
           (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest)
           :> ( "reject"
                  :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                         :> ( MandatoryQueryParam
                                "requestorName"
                                Kernel.Prelude.Text
                                :> ( ReqBody
                                       ('[JSON])
                                       TdsReimbursementRejectReq
                                       :> Post
                                            ('[JSON])
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

data FinanceManagementAPIs = FinanceManagementAPIs
  { getFinanceManagementSubscriptionPurchaseList :: (Kernel.Prelude.Maybe (Kernel.Types.Common.HighPrecMoney) -> (Kernel.Prelude.Maybe (Kernel.Types.Common.HighPrecMoney) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (SubscriptionPurchaseStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> EulerHS.Types.EulerClient SubscriptionPurchaseListRes))))))))))),
    getFinanceManagementFinanceInvoicePdf :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.Invoice.InvoiceType) -> (Kernel.Prelude.Maybe (Domain.Types.Invoice.IssuedToType) -> (Kernel.Prelude.Maybe ([Domain.Types.Invoice.IssuedToType]) -> (Kernel.Prelude.Maybe (Kernel.External.Types.Language) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Lib.Finance.Domain.Types.Invoice.InvoiceStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> EulerHS.Types.EulerClient FinanceInvoicePdfResp))))))))))))),
    getFinanceManagementFinanceInvoicePdfUrl :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient FinanceInvoicePdfUrlResp),
    getFinanceManagementFinanceInvoiceList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.Invoice.InvoiceType) -> (Kernel.Prelude.Maybe (Domain.Types.Invoice.IssuedToType) -> (Kernel.Prelude.Maybe ([Domain.Types.Invoice.IssuedToType]) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Lib.Finance.Domain.Types.Invoice.InvoiceStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> EulerHS.Types.EulerClient InvoiceListRes)))))))))))),
    getFinanceManagementFinanceAuditList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Lib.Finance.Domain.Types.AuditEntry.AuditEntityType) -> (Kernel.Prelude.Maybe (Lib.Finance.Domain.Types.AuditEntry.AuditAction) -> (Kernel.Prelude.Maybe (Lib.Finance.Core.Types.ActorType) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient AuditListRes))))))))),
    getFinanceManagementFinanceReconciliation :: (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe ([Lib.Finance.Reconciliation.Types.ReconciliationStatus]) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Lib.Finance.Reconciliation.Types.Domain -> (Lib.Finance.Reconciliation.Types.DataSource -> (Lib.Finance.Reconciliation.Types.DataSource -> EulerHS.Types.EulerClient ReconciliationRes)))))))),
    getFinanceManagementFinancePaymentSettlementList :: (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.PaymentOrder) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (PgGateway) -> (Kernel.Prelude.Maybe (Kernel.Types.Common.HighPrecMoney) -> (Kernel.Prelude.Maybe (Kernel.Types.Common.HighPrecMoney) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.PGPaymentSettlementReport) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> EulerHS.Types.EulerClient PaymentSettlementListRes)))))))))))))),
    getFinanceManagementFinancePaymentGatewayTransactionList :: (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (PaymentModeFilter) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.PaymentOrder) -> (Kernel.Prelude.Maybe (PaymentStatusFilter) -> (Kernel.Prelude.Maybe (PgGateway) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Types.Common.HighPrecMoney) -> (Kernel.Prelude.Maybe (Kernel.Types.Common.HighPrecMoney) -> EulerHS.Types.EulerClient PaymentTransactionReportListRes))))))))))))),
    getFinanceManagementFinanceWalletLedger :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient WalletLedgerRes)))))))))),
    postFinanceManagementReconciliationTrigger :: (ReconciliationTriggerReq -> EulerHS.Types.EulerClient ReconciliationTriggerRes),
    postFinanceManagementFinanceAdjustmentSubmit :: (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (SubmitLedgerAdjustmentReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    getFinanceManagementFinanceAdjustmentList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest) -> (Kernel.Prelude.Maybe (AdjustmentRequestStatus) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (AdjustmentCategory) -> (Kernel.Prelude.Maybe (AdjustmentDirection) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient LedgerAdjustmentListRes))))))))))))))),
    postFinanceManagementFinanceAdjustmentApprove :: (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    postFinanceManagementFinanceAdjustmentReject :: (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (LedgerAdjustmentRejectReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))),
    getFinanceManagementFinanceSapJournals :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Lib.Finance.Domain.Types.SapJournalEntry.JournalEntryStatus) -> (Kernel.Prelude.Maybe (Lib.Finance.Domain.Types.SapJournalEntry.TransactionType) -> EulerHS.Types.EulerClient SapJournalListRes)))))))))),
    getFinanceManagementFinanceSapJournalsTransactions :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Text -> (Lib.Finance.Domain.Types.SapJournalEntry.TransactionType -> EulerHS.Types.EulerClient SapJournalTransactionsRes)))))),
    postFinanceManagementTdsReimbursementRequestSubmit :: (Kernel.Prelude.Text -> (TdsReimbursementRequestSubmitReq -> EulerHS.Types.EulerClient TdsReimbursementRequestSubmitRes)),
    postFinanceManagementTdsReimbursementRequestPreview :: (Kernel.Prelude.Text -> (TdsReimbursementRequestSubmitReq -> EulerHS.Types.EulerClient TdsReimbursementRequestPreviewRes)),
    getFinanceManagementTdsReimbursementStatus :: (TdsReimbursementQuarter -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient TdsReimbursementStatusRes))),
    getFinanceManagementTdsReimbursementHistory :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient TdsReimbursementHistoryRes),
    getFinanceManagementTdsReimbursementList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (TdsReimbursementQuarter) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (TdsReimbursementStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient TdsReimbursementListRes))))))))))),
    getFinanceManagementTdsReimbursement :: (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest -> EulerHS.Types.EulerClient TdsReimbursementDetailRes),
    postFinanceManagementTdsReimbursementReject :: (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (TdsReimbursementRejectReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))))
  }

mkFinanceManagementAPIs :: Client EulerHS.Types.EulerClient API -> FinanceManagementAPIs
mkFinanceManagementAPIs financeManagementClient = (FinanceManagementAPIs {..})
  where
    getFinanceManagementSubscriptionPurchaseList :<|> getFinanceManagementFinanceInvoicePdf :<|> getFinanceManagementFinanceInvoicePdfUrl :<|> getFinanceManagementFinanceInvoiceList :<|> getFinanceManagementFinanceAuditList :<|> getFinanceManagementFinanceReconciliation :<|> getFinanceManagementFinancePaymentSettlementList :<|> getFinanceManagementFinancePaymentGatewayTransactionList :<|> getFinanceManagementFinanceWalletLedger :<|> postFinanceManagementReconciliationTrigger :<|> postFinanceManagementFinanceAdjustmentSubmit :<|> getFinanceManagementFinanceAdjustmentList :<|> postFinanceManagementFinanceAdjustmentApprove :<|> postFinanceManagementFinanceAdjustmentReject :<|> getFinanceManagementFinanceSapJournals :<|> getFinanceManagementFinanceSapJournalsTransactions :<|> postFinanceManagementTdsReimbursementRequestSubmit :<|> postFinanceManagementTdsReimbursementRequestPreview :<|> getFinanceManagementTdsReimbursementStatus :<|> getFinanceManagementTdsReimbursementHistory :<|> getFinanceManagementTdsReimbursementList :<|> getFinanceManagementTdsReimbursement :<|> postFinanceManagementTdsReimbursementReject = financeManagementClient

data FinanceManagementUserActionType
  = GET_FINANCE_MANAGEMENT_SUBSCRIPTION_PURCHASE_LIST
  | GET_FINANCE_MANAGEMENT_FINANCE_INVOICE_PDF
  | GET_FINANCE_MANAGEMENT_FINANCE_INVOICE_PDF_URL
  | GET_FINANCE_MANAGEMENT_FINANCE_INVOICE_LIST
  | GET_FINANCE_MANAGEMENT_FINANCE_AUDIT_LIST
  | GET_FINANCE_MANAGEMENT_FINANCE_RECONCILIATION
  | GET_FINANCE_MANAGEMENT_FINANCE_PAYMENT_SETTLEMENT_LIST
  | GET_FINANCE_MANAGEMENT_FINANCE_PAYMENT_GATEWAY_TRANSACTION_LIST
  | GET_FINANCE_MANAGEMENT_FINANCE_WALLET_LEDGER
  | POST_FINANCE_MANAGEMENT_RECONCILIATION_TRIGGER
  | POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_SUBMIT
  | GET_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_LIST
  | POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_APPROVE
  | POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_REJECT
  | GET_FINANCE_MANAGEMENT_FINANCE_SAP_JOURNALS
  | GET_FINANCE_MANAGEMENT_FINANCE_SAP_JOURNALS_TRANSACTIONS
  | POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REQUEST_SUBMIT
  | POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REQUEST_PREVIEW
  | GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_STATUS
  | GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_HISTORY
  | GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_LIST
  | GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT
  | POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REJECT
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum (''AdjustmentCategory))

$(mkHttpInstancesForEnum (''AdjustmentDirection))

$(mkHttpInstancesForEnum (''AdjustmentRequestStatus))

$(mkHttpInstancesForEnum (''PaymentModeFilter))

$(mkHttpInstancesForEnum (''PaymentStatusFilter))

$(mkHttpInstancesForEnum (''PgGateway))

$(mkHttpInstancesForEnum (''SubscriptionPurchaseStatus))

$(mkHttpInstancesForEnum (''TdsReimbursementQuarter))

$(mkHttpInstancesForEnum (''TdsReimbursementStatus))

$(mkHttpInstancesForEnum (''TransactionTypeFilter))

$(Data.Singletons.TH.genSingletons [(''FinanceManagementUserActionType)])
