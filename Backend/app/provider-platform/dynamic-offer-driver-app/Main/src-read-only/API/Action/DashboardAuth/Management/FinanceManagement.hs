{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.FinanceManagement
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.FinanceManagement
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Domain.Action.Dashboard.Management.FinanceManagement
import qualified "beckn-spec" Domain.Types.Invoice
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types
import qualified Lib.Finance.Domain.Types.AuditEntry
import qualified Lib.Finance.Domain.Types.Invoice
import qualified Lib.Finance.Domain.Types.SapJournalEntry
import qualified Lib.Finance.Reconciliation.Types
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "financeManagement" :> (GetFinanceManagementSubscriptionPurchaseList :<|> GetFinanceManagementFinanceInvoicePdf :<|> GetFinanceManagementFinanceInvoicePdfUrl :<|> GetFinanceManagementFinanceInvoiceList :<|> GetFinanceManagementFinanceAuditList :<|> GetFinanceManagementFinanceReconciliation :<|> GetFinanceManagementFinancePaymentSettlementList :<|> GetFinanceManagementFinancePaymentGatewayTransactionList :<|> GetFinanceManagementFinanceWalletLedger :<|> PostFinanceManagementReconciliationTrigger :<|> PostFinanceManagementFinanceAdjustmentSubmit :<|> GetFinanceManagementFinanceAdjustmentList :<|> PostFinanceManagementFinanceAdjustmentApprove :<|> PostFinanceManagementFinanceAdjustmentReject :<|> GetFinanceManagementFinanceSapJournals :<|> GetFinanceManagementFinanceSapJournalsTransactions :<|> PostFinanceManagementTdsReimbursementRequestSubmit :<|> PostFinanceManagementTdsReimbursementRequestPreview :<|> GetFinanceManagementTdsReimbursementStatus :<|> GetFinanceManagementTdsReimbursementHistory :<|> GetFinanceManagementTdsReimbursementList :<|> GetFinanceManagementTdsReimbursement :<|> PostFinanceManagementTdsReimbursementReject)

type GetFinanceManagementSubscriptionPurchaseList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_SUBSCRIPTION_PURCHASE_LIST"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementSubscriptionPurchaseList

type GetFinanceManagementFinanceInvoicePdf =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_INVOICE_PDF"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceInvoicePdf

type GetFinanceManagementFinanceInvoicePdfUrl =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_INVOICE_PDF_URL"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceInvoicePdfUrl

type GetFinanceManagementFinanceInvoiceList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_INVOICE_LIST"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceInvoiceList

type GetFinanceManagementFinanceAuditList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_AUDIT_LIST"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceAuditList

type GetFinanceManagementFinanceReconciliation =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_RECONCILIATION"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceReconciliation

type GetFinanceManagementFinancePaymentSettlementList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_PAYMENT_SETTLEMENT_LIST"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinancePaymentSettlementList

type GetFinanceManagementFinancePaymentGatewayTransactionList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_PAYMENT_GATEWAY_TRANSACTION_LIST"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinancePaymentGatewayTransactionList

type GetFinanceManagementFinanceWalletLedger =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_WALLET_LEDGER"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceWalletLedger

type PostFinanceManagementReconciliationTrigger =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_RECONCILIATION_TRIGGER"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.PostFinanceManagementReconciliationTrigger

type PostFinanceManagementFinanceAdjustmentSubmit =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_SUBMIT"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.PostFinanceManagementFinanceAdjustmentSubmit

type GetFinanceManagementFinanceAdjustmentList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_LIST"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceAdjustmentList

type PostFinanceManagementFinanceAdjustmentApprove =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_APPROVE"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.PostFinanceManagementFinanceAdjustmentApprove

type PostFinanceManagementFinanceAdjustmentReject =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_REJECT"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.PostFinanceManagementFinanceAdjustmentReject

type GetFinanceManagementFinanceSapJournals =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_SAP_JOURNALS"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceSapJournals

type GetFinanceManagementFinanceSapJournalsTransactions =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_FINANCE_SAP_JOURNALS_TRANSACTIONS"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementFinanceSapJournalsTransactions

type PostFinanceManagementTdsReimbursementRequestSubmit =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REQUEST_SUBMIT"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.PostFinanceManagementTdsReimbursementRequestSubmit

type PostFinanceManagementTdsReimbursementRequestPreview =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REQUEST_PREVIEW"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.PostFinanceManagementTdsReimbursementRequestPreview

type GetFinanceManagementTdsReimbursementStatus =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_STATUS"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementTdsReimbursementStatus

type GetFinanceManagementTdsReimbursementHistory =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_HISTORY"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementTdsReimbursementHistory

type GetFinanceManagementTdsReimbursementList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_LIST"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementTdsReimbursementList

type GetFinanceManagementTdsReimbursement =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/GET_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.GetFinanceManagementTdsReimbursement

type PostFinanceManagementTdsReimbursementReject =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REJECT"
    :> API.Types.ProviderPlatform.Management.FinanceManagement.PostFinanceManagementTdsReimbursementReject

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getFinanceManagementSubscriptionPurchaseList merchantId city :<|> getFinanceManagementFinanceInvoicePdf merchantId city :<|> getFinanceManagementFinanceInvoicePdfUrl merchantId city :<|> getFinanceManagementFinanceInvoiceList merchantId city :<|> getFinanceManagementFinanceAuditList merchantId city :<|> getFinanceManagementFinanceReconciliation merchantId city :<|> getFinanceManagementFinancePaymentSettlementList merchantId city :<|> getFinanceManagementFinancePaymentGatewayTransactionList merchantId city :<|> getFinanceManagementFinanceWalletLedger merchantId city :<|> postFinanceManagementReconciliationTrigger merchantId city :<|> postFinanceManagementFinanceAdjustmentSubmit merchantId city :<|> getFinanceManagementFinanceAdjustmentList merchantId city :<|> postFinanceManagementFinanceAdjustmentApprove merchantId city :<|> postFinanceManagementFinanceAdjustmentReject merchantId city :<|> getFinanceManagementFinanceSapJournals merchantId city :<|> getFinanceManagementFinanceSapJournalsTransactions merchantId city :<|> postFinanceManagementTdsReimbursementRequestSubmit merchantId city :<|> postFinanceManagementTdsReimbursementRequestPreview merchantId city :<|> getFinanceManagementTdsReimbursementStatus merchantId city :<|> getFinanceManagementTdsReimbursementHistory merchantId city :<|> getFinanceManagementTdsReimbursementList merchantId city :<|> getFinanceManagementTdsReimbursement merchantId city :<|> postFinanceManagementTdsReimbursementReject merchantId city

getFinanceManagementSubscriptionPurchaseList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.SubscriptionPurchaseStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.SubscriptionPurchaseListRes)))))))))))))
getFinanceManagementSubscriptionPurchaseList merchantShortId opCity dashboardUser amountMax amountMin driverId fleetOwnerId from limit offset serviceName status subscriptionId to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementSubscriptionPurchaseList merchantShortId opCity amountMax amountMin driverId fleetOwnerId from limit offset serviceName status subscriptionId to
    )

getFinanceManagementFinanceInvoicePdf :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Domain.Types.Invoice.InvoiceType -> (Kernel.Prelude.Maybe Domain.Types.Invoice.IssuedToType -> (Kernel.Prelude.Maybe [Domain.Types.Invoice.IssuedToType] -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.Invoice.InvoiceStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.FinanceInvoicePdfResp)))))))))))))))
getFinanceManagementFinanceInvoicePdf merchantShortId opCity dashboardUser fleetOwnerOrDriverId from invoiceId invoiceNumber invoiceType issuedToType issuedToTypes language limit offset rideId status to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceInvoicePdf merchantShortId opCity fleetOwnerOrDriverId from invoiceId invoiceNumber invoiceType issuedToType issuedToTypes language limit offset rideId status to
    )

getFinanceManagementFinanceInvoicePdfUrl :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.FinanceInvoicePdfUrlResp)))
getFinanceManagementFinanceInvoicePdfUrl merchantShortId opCity dashboardUser invoiceId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceInvoicePdfUrl merchantShortId opCity invoiceId
    )

getFinanceManagementFinanceInvoiceList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Domain.Types.Invoice.InvoiceType -> (Kernel.Prelude.Maybe Domain.Types.Invoice.IssuedToType -> (Kernel.Prelude.Maybe [Domain.Types.Invoice.IssuedToType] -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.Invoice.InvoiceStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.InvoiceListRes))))))))))))))
getFinanceManagementFinanceInvoiceList merchantShortId opCity dashboardUser fleetOwnerOrDriverId from invoiceId invoiceNumber invoiceType issuedToType issuedToTypes limit offset referenceId status to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceInvoiceList merchantShortId opCity fleetOwnerOrDriverId from invoiceId invoiceNumber invoiceType issuedToType issuedToTypes limit offset referenceId status to
    )

getFinanceManagementFinanceAuditList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.AuditEntry.AuditEntityType -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.AuditEntry.AuditAction -> (Kernel.Prelude.Maybe Lib.Finance.Core.Types.ActorType -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.AuditListRes)))))))))))
getFinanceManagementFinanceAuditList merchantShortId opCity dashboardUser limit offset from to entityType action actorType actorId entityId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceAuditList merchantShortId opCity limit offset from to entityType action actorType actorId entityId
    )

getFinanceManagementFinanceReconciliation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe [Lib.Finance.Reconciliation.Types.ReconciliationStatus] -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Lib.Finance.Reconciliation.Types.Domain -> (Lib.Finance.Reconciliation.Types.DataSource -> (Lib.Finance.Reconciliation.Types.DataSource -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.ReconciliationRes))))))))))
getFinanceManagementFinanceReconciliation merchantShortId opCity dashboardUser fromDate limit offset reconStatuses toDate domain source target =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceReconciliation merchantShortId opCity fromDate limit offset reconStatuses toDate domain source target
    )

getFinanceManagementFinancePaymentSettlementList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.PaymentOrder) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.PgGateway -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.PGPaymentSettlementReport) -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase) -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.PaymentSettlementListRes))))))))))))))))
getFinanceManagementFinancePaymentSettlementList merchantShortId opCity dashboardUser from limit offset paymentOrderShortId pgApprovalCode pgGateway settlementAmountMax settlementAmountMin settlementFrom settlementId settlementTo settlementUtr subscriptionPurchaseId to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinancePaymentSettlementList merchantShortId opCity from limit offset paymentOrderShortId pgApprovalCode pgGateway settlementAmountMax settlementAmountMin settlementFrom settlementId settlementTo settlementUtr subscriptionPurchaseId to
    )

getFinanceManagementFinancePaymentGatewayTransactionList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.PaymentModeFilter -> (Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.PaymentOrder) -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.PaymentStatusFilter -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.PgGateway -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase) -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.PaymentTransactionReportListRes)))))))))))))))
getFinanceManagementFinancePaymentGatewayTransactionList merchantShortId opCity dashboardUser from gatewayTransactionId limit offset paymentMode paymentOrderId paymentStatus pgGateway rrn subscriptionId to txnAmountMax txnAmountMin =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinancePaymentGatewayTransactionList merchantShortId opCity from gatewayTransactionId limit offset paymentMode paymentOrderId paymentStatus pgGateway rrn subscriptionId to txnAmountMax txnAmountMin
    )

getFinanceManagementFinanceWalletLedger :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SubscriptionPurchase) -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.WalletLedgerRes))))))))))))
getFinanceManagementFinanceWalletLedger merchantShortId opCity dashboardUser limit offset driverId fleetOperatorId concernedIndividualId from to sourceType subscriptionId accountType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceWalletLedger merchantShortId opCity limit offset driverId fleetOperatorId concernedIndividualId from to sourceType subscriptionId accountType
    )

postFinanceManagementReconciliationTrigger :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.FinanceManagement.ReconciliationTriggerReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.ReconciliationTriggerRes)))
postFinanceManagementReconciliationTrigger merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_RECONCILIATION_TRIGGER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.postFinanceManagementReconciliationTrigger merchantShortId opCity req
    )

postFinanceManagementFinanceAdjustmentSubmit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.FinanceManagement.SubmitLedgerAdjustmentReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postFinanceManagementFinanceAdjustmentSubmit merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_SUBMIT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.postFinanceManagementFinanceAdjustmentSubmit merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )

getFinanceManagementFinanceAdjustmentList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest) -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.AdjustmentRequestStatus -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person) -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.AdjustmentCategory -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.AdjustmentDirection -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person) -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.LedgerAdjustmentListRes))))))))))))))))
getFinanceManagementFinanceAdjustmentList merchantShortId opCity dashboardUser limit offset adjustmentRequestId status personId excludeCurrentAdminMaker category direction referenceType referenceId adminMakerId adminCheckerId from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceAdjustmentList merchantShortId opCity limit offset adjustmentRequestId status personId excludeCurrentAdminMaker category direction referenceType referenceId adminMakerId adminCheckerId from to (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )

postFinanceManagementFinanceAdjustmentApprove :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postFinanceManagementFinanceAdjustmentApprove merchantShortId opCity dashboardUser adjustmentRequestId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_APPROVE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.postFinanceManagementFinanceAdjustmentApprove merchantShortId opCity adjustmentRequestId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser)
    )

postFinanceManagementFinanceAdjustmentReject :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.LedgerAdjustmentRequest -> (API.Types.ProviderPlatform.Management.FinanceManagement.LedgerAdjustmentRejectReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postFinanceManagementFinanceAdjustmentReject merchantShortId opCity dashboardUser adjustmentRequestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_FINANCE_ADJUSTMENT_REJECT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.postFinanceManagementFinanceAdjustmentReject merchantShortId opCity adjustmentRequestId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )

getFinanceManagementFinanceSapJournals :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.SapJournalEntry.JournalEntryStatus -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.SapJournalEntry.TransactionType -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.SapJournalListRes))))))))))))
getFinanceManagementFinanceSapJournals merchantShortId opCity dashboardUser batchId belnr dateFrom dateTo description glNumber limit offset status transactionType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceSapJournals merchantShortId opCity batchId belnr dateFrom dateTo description glNumber limit offset status transactionType
    )

getFinanceManagementFinanceSapJournalsTransactions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (Lib.Finance.Domain.Types.SapJournalEntry.TransactionType -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.SapJournalTransactionsRes))))))))
getFinanceManagementFinanceSapJournalsTransactions merchantShortId opCity dashboardUser description limit offset referenceId sapBatchId transactionType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementFinanceSapJournalsTransactions merchantShortId opCity description limit offset referenceId sapBatchId transactionType
    )

postFinanceManagementTdsReimbursementRequestSubmit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementRequestSubmitReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementRequestSubmitRes)))
postFinanceManagementTdsReimbursementRequestSubmit merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REQUEST_SUBMIT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.postFinanceManagementTdsReimbursementRequestSubmit merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

postFinanceManagementTdsReimbursementRequestPreview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementRequestSubmitReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementRequestPreviewRes)))
postFinanceManagementTdsReimbursementRequestPreview merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REQUEST_PREVIEW" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.postFinanceManagementTdsReimbursementRequestPreview merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

getFinanceManagementTdsReimbursementStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementQuarter -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementStatusRes))))
getFinanceManagementTdsReimbursementStatus merchantShortId opCity dashboardUser quarter assessmentYear =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementTdsReimbursementStatus merchantShortId opCity quarter assessmentYear (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )

getFinanceManagementTdsReimbursementHistory :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementHistoryRes))
getFinanceManagementTdsReimbursementHistory merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementTdsReimbursementHistory merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )

getFinanceManagementTdsReimbursementList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementQuarter -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementListRes))))))))))))
getFinanceManagementTdsReimbursementList merchantShortId opCity dashboardUser limit offset fleetOwnerId tanNumber quarter assessmentYear excludeCurrentAdminMaker status from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementTdsReimbursementList merchantShortId opCity limit offset fleetOwnerId tanNumber quarter assessmentYear excludeCurrentAdminMaker status from to (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )

getFinanceManagementTdsReimbursement :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementDetailRes)))
getFinanceManagementTdsReimbursement merchantShortId opCity dashboardUser requestId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.getFinanceManagementTdsReimbursement merchantShortId opCity requestId
    )

postFinanceManagementTdsReimbursementReject :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.FinanceTdsReimbursementRequest -> (API.Types.ProviderPlatform.Management.FinanceManagement.TdsReimbursementRejectReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postFinanceManagementTdsReimbursementReject merchantShortId opCity dashboardUser requestId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FINANCE_MANAGEMENT/POST_FINANCE_MANAGEMENT_TDS_REIMBURSEMENT_REJECT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FinanceManagement.postFinanceManagementTdsReimbursementReject merchantShortId opCity requestId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )
