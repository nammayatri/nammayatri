module Domain.Action.Dashboard.Management.FinanceManagement
  ( getFinanceManagementSubscriptionPurchaseList,
    getFinanceManagementInvoiceList,
    getFinanceManagementFinanceInvoiceList,
    getFinanceManagementFinanceAuditList,
    getFinanceManagementFinanceReconciliation,
    postFinanceManagementReconciliationTrigger,
    getFinanceManagementFinancePaymentSettlementList,
    getFinanceManagementFinancePaymentGatewayTransactionList,
    getFinanceManagementFinanceWalletLedger,
    getFinanceManagementFinanceInvoicePdf,
    getFinanceManagementFinanceInvoicePdfUrl,
    getFinanceManagementFinanceSapJournals,
    getFinanceManagementFinanceSapJournalsTransactions,
    postFinanceManagementTdsReimbursementRequestSubmit,
    postFinanceManagementTdsReimbursementRequestPreview,
    getFinanceManagementTdsReimbursementStatus,
    getFinanceManagementTdsReimbursementHistory,
    getFinanceManagementTdsReimbursementList,
    getFinanceManagementTdsReimbursement,
    postFinanceManagementTdsReimbursementReject,
    postFinanceManagementFinanceAdjustmentSubmit,
    getFinanceManagementFinanceAdjustmentList,
    postFinanceManagementFinanceAdjustmentApprove,
    postFinanceManagementFinanceAdjustmentReject,
  )
where

import qualified API.Types.ProviderPlatform.Management.Endpoints.FinanceManagement as API
import qualified Dashboard.Common
import qualified Dashboard.Common as Common
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as AT
import qualified Data.HashMap.Strict as HM
import Data.List (nub, partition)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime (..), addDays, addUTCTime, diffUTCTime, timeOfDayToTime, utctDay)
import qualified Data.Time as DT
import qualified Domain.Action.UI.DriverWallet as DDriverWallet
import Domain.Action.UI.Plan (getPlanAmount)
import qualified Domain.Types.Image as Fields
import "beckn-spec" Domain.Types.Invoice (InvoiceType (..), IssuedToType (..))
import qualified Domain.Types.LedgerAdjustmentRequest as DLAR
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified "lib-dashboard" Domain.Types.Person as DDashboardPerson
import qualified Domain.Types.Plan as DPlan
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SubscriptionPurchase as DSP
import Environment (Flow)
import qualified Environment as Fields
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions (runInDashboardDb)
import Kernel.External.Types (Language (ENGLISH))
import qualified Kernel.External.Types as KET
import Kernel.Prelude (listToMaybe, showBaseUrl)
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id (Id (..), ShortId (..), cast)
import Kernel.Utils.Common (logError, logWarning, secondsToNominalDiffTime)
import Kernel.Utils.Error (fromMaybeM, throwError)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Core.Types as FinanceCore
import qualified Lib.Finance.Domain.Types.Account as Account
import qualified Lib.Finance.Domain.Types.AuditEntry as AuditEntry
import qualified Lib.Finance.Domain.Types.DirectTaxTransaction as DirectTax
import qualified Lib.Finance.Domain.Types.Extra.FinanceTdsReimbursementRequest as DTdsReqExtra
import qualified Lib.Finance.Domain.Types.FinanceTdsReimbursementInvoiceMapping as DTdsMap
import qualified Lib.Finance.Domain.Types.FinanceTdsReimbursementRequest as DTdsReq
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as IndirectTax
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import qualified Lib.Finance.Domain.Types.InvoiceLedgerLink as Fields
import qualified Lib.Finance.Domain.Types.JournalEntryTransaction as Fields
import qualified Lib.Finance.Domain.Types.LedgerEntry as LedgerEntry
import qualified Lib.Finance.Domain.Types.PgPaymentSettlementReport as PgPaymentSettlementReport
import qualified Lib.Finance.Domain.Types.ReconciliationEntry as ReconciliationEntry
import qualified Lib.Finance.Domain.Types.SapJournalEntry as SJE
import Lib.Finance.Invoice.PdfService
import qualified Lib.Finance.Invoice.RenderTemplate as FRT
import qualified Lib.Finance.Ledger.Service as LedgerService
import qualified Lib.Finance.Reconciliation.Job as ReconJob
import qualified Lib.Finance.Reconciliation.Recipe as Fields
import qualified Lib.Finance.Reconciliation.Runner as ReconRunner
import qualified Lib.Finance.Reconciliation.Types as ReconT
import qualified Lib.Finance.Storage.Queries.AuditEntryExtra as QAuditEntryExtra
import qualified Lib.Finance.Storage.Queries.DirectTaxTransaction as QDirectTax
import qualified Lib.Finance.Storage.Queries.FinanceTdsReimbursementInvoiceMapping as QTdsMap
import qualified Lib.Finance.Storage.Queries.FinanceTdsReimbursementRequest as QTdsReq
import qualified Lib.Finance.Storage.Queries.FinanceTdsReimbursementRequestExtra as QTdsReqExtra
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTax
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransactionExtra as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.Invoice as QFinanceInvoice
import qualified Lib.Finance.Storage.Queries.InvoiceExtra as QFinanceInvoiceExtra
import qualified Lib.Finance.Storage.Queries.InvoiceLedgerLink as QInvoiceLedgerLink
import qualified Lib.Finance.Storage.Queries.JournalEntryTransactionExtra as QJournalEntryTransaction
import qualified Lib.Finance.Storage.Queries.LedgerEntry as QLedgerEntry
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerEntryExtra
import qualified Lib.Finance.Storage.Queries.PgPaymentSettlementReportExtra as QPgPaymentSettlementReport
import qualified Lib.Finance.Storage.Queries.ReconciliationEntryExtra as QReconEntryExtra
import qualified Lib.Finance.Storage.Queries.SapJournalEntry as QSJE
import Lib.Finance.Utils.GstBreakdown (summariseInvoiceTaxTxns)
import qualified Lib.Payment.Domain.Types.PaymentOrder as PaymentOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as PaymentTransaction
import qualified Lib.Payment.Domain.Types.Refunds as PaymentRefund
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQPaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified Lib.Scheduler.JobStorageType.SchedulerType as QSchedulerJob
import SharedLogic.Allocator (AllocatorJobType (..))
import qualified SharedLogic.Allocator
import SharedLogic.Allocator.Jobs.Reconciliation.Reconciliation (reconciliationRegistry)
import qualified SharedLogic.Finance.InvoiceDocument as InvoiceDocument
import qualified SharedLogic.Finance.LedgerAdjustment as LedgerAdjustment
import qualified SharedLogic.Finance.Prepaid as FinancePrepaid
import qualified SharedLogic.Finance.TdsReimbursement as TdsReimbursement
import qualified SharedLogic.Finance.Wallet as WalletService
import qualified SharedLogic.FleetContact as SFleetContact
import qualified SharedLogic.Merchant as SMerchant
import qualified SharedLogic.RenderInvoiceFromTemplate as RIFT
import Storage.Beam.SchedulerJob ()
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import qualified Storage.CachedQueries.InvoiceTemplate as CQIT
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Plan as CQPlan
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.FleetDriverAssociation as QFleetDriver
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.LedgerAdjustmentRequest as QLedgerAdjustmentRequest
import qualified Storage.Queries.Person as QPerson
import qualified "lib-dashboard" Storage.Queries.Person as QDashboardPerson
import qualified Storage.Queries.Plan as QPlan
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SapJournalExtra as QSapJournalEntryBPP
import qualified Storage.Queries.SubscriptionPurchase as QSubscriptionPurchase
import Tools.Encryption (decryptWithDefault)
import qualified Tools.Fields as Fields
import "beckn-services" Tools.InvoicePdf (generateFinanceInvoicePdf)

defaultPageLimit :: Int
defaultPageLimit = 20

maxPageLimit :: Int
maxPageLimit = 100

reconMaxPageLimit :: Int
reconMaxPageLimit = 1000

mkPageLimit :: Maybe Int -> Int
mkPageLimit = min maxPageLimit . max 0 . fromMaybe defaultPageLimit

mkPageOffset :: Maybe Int -> Int
mkPageOffset = max 0 . fromMaybe 0

subscriptionPurchaseIdFromReconEntry :: ReconciliationEntry.ReconciliationEntry -> Maybe Text
subscriptionPurchaseIdFromReconEntry entry = entry.entityId <|> entry.sourceRecordId

-- | Source is the PG settlement (external), target the subscription purchase (system).
pgPaymentVsSubscriptionMismatchCategory :: ReconciliationEntry.ReconciliationEntry -> Maybe Text
pgPaymentVsSubscriptionMismatchCategory entry = case entry.reconStatus of
  ReconT.MATCHED -> Just "Matched"
  ReconT.MISSING_IN_TARGET -> Just "Missing in Subscription Purchase"
  ReconT.MISSING_IN_SOURCE -> Just "Missing in Pg Payment Settlement Report"
  ReconT.HIGHER_IN_TARGET -> Just "Underpaid"
  ReconT.LOWER_IN_TARGET -> Just "Overpaid"
  ReconT.AWAITING_SETTLEMENT -> Just "Awaiting Settlement"

purchaseVsTxnMismatchCategory :: ReconciliationEntry.ReconciliationEntry -> Maybe Text
purchaseVsTxnMismatchCategory entry = case entry.reconStatus of
  ReconT.MATCHED -> Just "Matched"
  ReconT.MISSING_IN_TARGET -> Just "Missing in Subscription Transactions"
  ReconT.MISSING_IN_SOURCE -> Just "Missing in Subscription Purchase"
  ReconT.HIGHER_IN_TARGET -> Just "Over-consumption"
  ReconT.LOWER_IN_TARGET -> Just "Partial consumption"
  ReconT.AWAITING_SETTLEMENT -> Just "Awaiting Settlement"

-- | Dispatch to a recon-family-specific category label based on the
--   (source, target) portion of the spec. Domain is ignored — the label
--   depends on what's being compared, not which business area owns it.
reconEntryMismatchCategory ::
  ReconT.ReconciliationSpec ->
  ReconciliationEntry.ReconciliationEntry ->
  Maybe Text
reconEntryMismatchCategory spec entry = case (spec.source, spec.target) of
  (ReconT.PG_PAYMENT_SETTLEMENT, ReconT.SUBSCRIPTION_PURCHASE) -> pgPaymentVsSubscriptionMismatchCategory entry
  (ReconT.SUBSCRIPTION_PURCHASE, ReconT.LEDGER) -> purchaseVsTxnMismatchCategory entry
  _ -> Nothing

-- | Get subscription purchase list with filters
getFinanceManagementSubscriptionPurchaseList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe (Id Dashboard.Common.Driver) ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe API.SubscriptionPurchaseStatus ->
  Maybe Text ->
  Maybe UTCTime ->
  Flow API.SubscriptionPurchaseListRes
getFinanceManagementSubscriptionPurchaseList merchantShortId opCity mbAmountMax mbAmountMin mbDriverId mbFleetOperatorId mbFrom mbLimit mbOffset mbServiceName mbStatus mbSubscriptionId mbTo = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  let mbParsedServiceName = mbServiceName >>= parseServiceName
      mbParsedStatus = fmap castSubscriptionPurchaseStatus mbStatus

  -- Get subscription purchases based on filters (subscriptionId is optional)
  subscriptions <- case mbSubscriptionId of
    Just subscriptionId -> do
      QSubscriptionPurchase.findByPrimaryKey (Id subscriptionId) >>= \case
        Just sub -> pure [sub]
        Nothing -> pure []
    Nothing -> do
      case (getId <$> mbDriverId, mbFleetOperatorId) of
        (Just driverId, _) ->
          fetchSubscriptionsForOwner driverId DSP.DRIVER (fromMaybe DPlan.PREPAID_SUBSCRIPTION mbParsedServiceName) mbParsedStatus limit offset merchantOpCityId
        (_, Just fleetOwnerId) ->
          fetchSubscriptionsForOwner fleetOwnerId DSP.FLEET_OWNER (fromMaybe DPlan.PREPAID_SUBSCRIPTION mbParsedServiceName) mbParsedStatus limit offset merchantOpCityId
        _ -> do
          QSubscriptionPurchase.findAllByMerchantOpCityIdWithFilters
            merchantOpCityId
            mbParsedServiceName
            mbParsedStatus
            mbFrom
            mbTo
            mbAmountMin
            mbAmountMax
            (Just limit)
            (Just offset)

  -- Build response items (use each subscription's serviceName for plan lookup)
  results <- mapM (\sub -> tryBuildSubscriptionPurchaseItem sub limit offset) subscriptions

  let (failedOwnerIds, items) = partitionEithers results
      totalItems = length items
      summary = Dashboard.Common.Summary {totalCount = totalItems, count = totalItems}

  pure $
    API.SubscriptionPurchaseListRes
      { totalItems,
        summary,
        subscriptions = items,
        failedOwnerIds
      }
  where
    parseServiceName :: Text -> Maybe DPlan.ServiceNames
    parseServiceName "YATRI_SUBSCRIPTION" = Just DPlan.YATRI_SUBSCRIPTION
    parseServiceName "YATRI_RENTAL" = Just DPlan.YATRI_RENTAL
    parseServiceName "PREPAID_SUBSCRIPTION" = Just DPlan.PREPAID_SUBSCRIPTION
    parseServiceName "DASHCAM_RENTAL_CAUTIO" = Just $ DPlan.DASHCAM_RENTAL DPlan.CAUTIO
    parseServiceName "DASHCAM_RENTAL_OWNED" = Just $ DPlan.DASHCAM_RENTAL DPlan.OWNED
    parseServiceName _ = Nothing

    castSubscriptionPurchaseStatus :: API.SubscriptionPurchaseStatus -> DSP.SubscriptionPurchaseStatus
    castSubscriptionPurchaseStatus = \case
      API.SubscriptionPending -> DSP.PENDING
      API.SubscriptionActive -> DSP.ACTIVE
      API.SubscriptionExpired -> DSP.EXPIRED
      API.SubscriptionFailed -> DSP.FAILED
      API.SubscriptionExhausted -> DSP.EXHAUSTED

    fetchSubscriptionsForOwner :: Text -> DSP.SubscriptionOwnerType -> DPlan.ServiceNames -> Maybe DSP.SubscriptionPurchaseStatus -> Int -> Int -> (Id DMOC.MerchantOperatingCity) -> Flow [DSP.SubscriptionPurchase]
    fetchSubscriptionsForOwner ownerId ownerType serviceName mbStatusVal limit offset merchantOpCityId = do
      QSubscriptionPurchase.findAllByOwnerAndServiceNameWithPagination'
        merchantOpCityId
        ownerId
        ownerType
        serviceName
        mbStatusVal
        mbFrom
        mbTo
        mbAmountMin
        mbAmountMax
        (Just limit)
        (Just offset)

    tryBuildSubscriptionPurchaseItem :: DSP.SubscriptionPurchase -> Int -> Int -> Flow (Either Text API.SubscriptionPurchaseListItem)
    tryBuildSubscriptionPurchaseItem subscription limit' offset' = do
      result <- withTryCatch ("buildSubscriptionPurchaseItem:" <> subscription.ownerId) $ buildSubscriptionPurchaseItem subscription limit' offset'
      case result of
        Right item -> pure $ Right item
        Left err -> do
          logError $ "Failed to build subscription item for ownerId: " <> subscription.ownerId <> ", error: " <> show err
          pure $ Left subscription.ownerId

    buildSubscriptionPurchaseItem :: DSP.SubscriptionPurchase -> Int -> Int -> Flow API.SubscriptionPurchaseListItem
    buildSubscriptionPurchaseItem subscription _limit _offset = do
      let serviceName = subscription.serviceName
      -- Get plan details
      plan <-
        CQPlan.findByIdAndPaymentModeWithServiceName subscription.planId DPlan.MANUAL serviceName >>= \case
          Just p -> pure p
          Nothing ->
            QPlan.findByIdAndPaymentModeWithServiceName subscription.planId DPlan.MANUAL serviceName >>= \case
              Just p -> pure p
              Nothing ->
                QPlan.findByPrimaryKey subscription.planId >>= \case
                  Just p -> pure p
                  Nothing -> throwError $ InvalidRequest "Plan not found"

      -- Get owner (driver/fleet) details
      (driverId, driverName, driverPhone, fleetOwnerId, fleetOwnerName, fleetOwnerPhone) <-
        case subscription.ownerType of
          DSP.DRIVER -> do
            person <- QPerson.findById (Id subscription.ownerId) >>= fromMaybeM (PersonDoesNotExist subscription.ownerId)
            let dName = T.intercalate " " $ catMaybes [Just person.firstName, person.middleName, person.lastName]
            dPhone <- decryptWithDefault person.mobileNumber Nothing
            -- Get fleet owner via FleetDriverAssociation (driver -> fleet owner)
            (fId, fName, fPhone) <- do
              mbFleetAssoc <- QFleetDriver.findByDriverId person.id True
              case mbFleetAssoc of
                Just fleetAssoc -> do
                  fPerson <- QPerson.findById (Id fleetAssoc.fleetOwnerId) >>= fromMaybeM (PersonDoesNotExist fleetAssoc.fleetOwnerId)
                  let fName' = T.intercalate " " $ catMaybes [Just fPerson.firstName, fPerson.middleName, fPerson.lastName]
                  fPhone' <- decryptWithDefault fPerson.mobileNumber Nothing
                  pure (Just fleetAssoc.fleetOwnerId, Just fName', fPhone')
                Nothing -> pure (Nothing, Nothing, Nothing)
            pure (Just person.id.getId, Just dName, dPhone, fId, fName, fPhone)
          DSP.FLEET_OWNER -> do
            fPerson <- QPerson.findById (Id subscription.ownerId) >>= fromMaybeM (PersonDoesNotExist subscription.ownerId)
            let fName = T.intercalate " " $ catMaybes [Just fPerson.firstName, fPerson.middleName, fPerson.lastName]
            fPhone <- decryptWithDefault fPerson.mobileNumber Nothing
            pure (Nothing, Nothing, Nothing, Just subscription.ownerId, Just fName, fPhone)

      -- Get merchant operating city for geography
      merchantOpCity <- CQMOC.findById subscription.merchantOperatingCityId
      let planGeography = merchantOpCity <&> (.city) <&> show

      -- Get GST details from indirect tax transaction. Summarise across all
      -- Subscription-type ITT rows (each row now carries only a scaled slice
      -- of the invoice-level breakdown). Keep only rows belonging to an
      -- active (non-Voided, non-Cancelled) invoice so a prior regenerated or
      -- cancelled subscription invoice doesn't double-count into the summary.
      -- Prepaid subscription invoices are written with invoice.referenceId =
      -- Nothing (SharedLogic/Finance/Prepaid.hs), so we can't resolve them
      -- via the subscription id; look each up by invoice_number from the ITT
      -- rows instead.
      indirectTaxTxns <- QIndirectTax.findByReferenceId subscription.id.getId
      let txnInvoiceNums = nub $ mapMaybe (.invoiceNumber) indirectTaxTxns
      subscriptionInvoices <- QFinanceInvoiceExtra.findByNumbers txnInvoiceNums
      let activeInvoiceNums = [inv.invoiceNumber | inv <- subscriptionInvoices, inv.status `notElem` [FinanceInvoice.Voided, FinanceInvoice.Cancelled]]
          isFromActive mbNum = maybe False (`elem` activeInvoiceNums) mbNum
          mbSubscriptionTxn =
            summariseInvoiceTaxTxns $
              filter
                (\txn -> txn.transactionType == IndirectTax.Subscription && isFromActive txn.invoiceNumber)
                indirectTaxTxns

      -- Financials from Plan table (as per Excel)
      let baseAmount = Just $ getPlanAmount plan.planBaseAmount
      let discountAmount = case plan.originalRegistrationAmount of
            Just origAmt -> Just (origAmt - plan.registrationAmount)
            Nothing -> Just 0
      let totalAmount = (\b d -> b - d) <$> baseAmount <*> discountAmount

      -- GST details from IndirectTaxTransaction
      let gstRate = mbSubscriptionTxn <&> (.gstRate)
      let gstAmount = mbSubscriptionTxn <&> (.totalGstAmount)
      let cgstAmount = mbSubscriptionTxn <&> (.cgstAmount)
      let sgstAmount = mbSubscriptionTxn <&> (.sgstAmount)
      let igstAmount = mbSubscriptionTxn <&> (.igstAmount)

      -- Gross and total subscription amounts
      let grossSubscriptionAmount = baseAmount
      let totalSubscriptionAmount = (\b g -> b + g) <$> baseAmount <*> gstAmount

      -- Calculate plan status from Plan's deprecated flag
      let planStatus = Just $ if plan.isDeprecated then "INACTIVE" else "ACTIVE"

      -- Get plan validity days directly from plan table
      let planValidityDays = plan.validityInDays

      -- Calculate usage values
      utilizedValue <- calculateUtilizedValue subscription.id
      let entitledValue = subscription.planRideCredit
          remainingValue = entitledValue - utilizedValue

      -- Get revenue recognized
      revenueRecognized <- calculateRevenueRecognized subscription.id

      -- Get linked rides with rideId, bookingId, rideCreatedAt, rideSubscriptionDebitAmount
      rides <- QRide.findAllBySubscriptionPurchaseId subscription.id
      linkedRides <- mapM (buildLinkedRideItem subscription.id) rides

      pure $
        API.SubscriptionPurchaseListItem
          { subscriptionPurchaseId = Just subscription.id.getId,
            purchasedAt = Just subscription.purchaseTimestamp,
            driverName = driverName,
            fleetOwnerName = fleetOwnerName,
            driverPhoneNumber = driverPhone,
            fleetOwnerPhoneNumber = fleetOwnerPhone,
            driverId = driverId,
            fleetOwnerId = fleetOwnerId,
            status = Just $ show subscription.status,
            amount = Just subscription.planFee,
            planName = Just plan.name,
            planType = Just $ show plan.frequency,
            planAmount = baseAmount,
            planRideCredits = Just subscription.planRideCredit,
            planStatus = planStatus,
            planValidityDays = planValidityDays,
            planGeography = planGeography,
            planVehicleCategory = Just $ show plan.vehicleCategory,
            subscriptionStartDate = subscription.startDate <|> Just subscription.purchaseTimestamp,
            subscriptionEndDate = subscription.expiryDate,
            subscriptionStatus = Just $ show subscription.status,
            baseAmount = baseAmount,
            discountAmount = discountAmount,
            totalAmount = totalAmount,
            grossSubscriptionAmount = grossSubscriptionAmount,
            gstRate = gstRate,
            gstAmount = gstAmount,
            cgstAmount = cgstAmount,
            sgstAmount = sgstAmount,
            igstAmount = igstAmount,
            totalSubscriptionAmount = totalSubscriptionAmount,
            invoiceId = subscription.financeInvoiceId <&> (.getId),
            totalEntitledValue = Just entitledValue,
            utilizedValue = Just utilizedValue,
            remainingValue = Just remainingValue,
            revenueRecognized = Just revenueRecognized,
            linkedRides = linkedRides,
            createdAt = Just subscription.createdAt,
            updatedAt = Just subscription.updatedAt,
            orderId = Just subscription.paymentOrderId.getId
          }

    buildLinkedRideItem :: Id DSP.SubscriptionPurchase -> DRide.Ride -> Flow API.LinkedRideItem
    buildLinkedRideItem subId ride = do
      entries <- QLedgerEntry.findByReference "RideSubscriptionDebit" ride.bookingId.getId
      rideSubscriptionDebitAmount <- fmap sum $ forM entries $ FinancePrepaid.attributableRideDebitAmount subId

      pure $
        API.LinkedRideItem
          { rideId = ride.id.getId,
            bookingId = ride.bookingId.getId,
            rideCreatedAt = ride.createdAt,
            rideSubscriptionDebitAmount = rideSubscriptionDebitAmount
          }

-- Calculate utilized value from RideSubscriptionDebit ledger entries
calculateUtilizedValue :: Id DSP.SubscriptionPurchase -> Flow HighPrecMoney
calculateUtilizedValue subId = do
  -- Get all rides linked to this subscription
  rides <- QRide.findAllBySubscriptionPurchaseId subId
  let bookingIds = map (\r -> r.bookingId.getId) rides

  -- Sum all RideSubscriptionDebit entries for these booking IDs
  utilized <- fmap sum $
    forM bookingIds $ \bId -> do
      entries <- QLedgerEntry.findByReference "RideSubscriptionDebit" bId
      fmap sum $ forM entries $ FinancePrepaid.attributableRideDebitAmount subId

  pure utilized

calculateRevenueRecognized :: Id DSP.SubscriptionPurchase -> Flow HighPrecMoney
calculateRevenueRecognized subId = do
  -- Get all rides linked to this subscription
  rides <- QRide.findAllBySubscriptionPurchaseId subId
  let bookingIds = map (\r -> r.bookingId.getId) rides

  entries <- QLedgerEntryExtra.findByReferenceTypesAndReferenceIds ["RideRevenueRecognition", "ExpiryRevenueRecognition"] bookingIds
  pure $ sum $ map (.amount) entries

-- | Fetch invoices using the shared filter logic for invoice list / pdf endpoints.
-- When @mbIssuedToTypes@ is supplied and non-empty, it overrides the singular
-- @mbIssuedToType@: the list is used
-- as an IN-clause filter on issued_to_type, and the BAP-side statusIn auto-filter
-- is not applied (caller can still pass ?status= explicitly).
fetchInvoicesByFilters ::
  Id DMOC.MerchantOperatingCity ->
  Maybe Text -> -- fleetOwnerOrDriverId
  Maybe UTCTime ->
  Maybe Text -> -- invoiceId
  Maybe Text -> -- invoiceNumber
  Maybe InvoiceType ->
  Maybe IssuedToType ->
  Maybe [IssuedToType] -> -- issuedToTypes (multi-value IN filter)
  Int -> -- limit
  Int -> -- offset
  Maybe Text -> -- referenceId
  Maybe FinanceInvoice.InvoiceStatus ->
  Maybe UTCTime ->
  Flow [FinanceInvoice.Invoice]
fetchInvoicesByFilters merchantOpCityId mbFleetOwnerOrDriverId mbFrom mbInvoiceId mbInvoiceNumber mbInvoiceType mbIssuedToType mbIssuedToTypes limit offset mbReferenceId mbStatus mbTo = do
  let issuedToTypeList = fromMaybe [] mbIssuedToTypes
      useTypeList = not (null issuedToTypeList)
      isBapOrUnfilteredIssuedToType = maybe True (`Kernel.Prelude.elem` [RIDER, CUSTOMER]) mbIssuedToType
      statusIn =
        if useTypeList || isJust mbStatus
          then []
          else
            if isBapOrUnfilteredIssuedToType
              then [FinanceInvoice.Draft, FinanceInvoice.Issued, FinanceInvoice.Paid]
              else []
  when (isJust mbIssuedToType && useTypeList) $
    logWarning "Both issuedToType and issuedToTypes supplied; issuedToType will be ignored"
  let mbSingleIssuedToType = if useTypeList then Nothing else mbIssuedToType
      matchesFilters i =
        i.merchantOperatingCityId == merchantOpCityId.getId
          && maybe True (\invoiceId -> i.id.getId == invoiceId) mbInvoiceId
          && maybe True (== i.invoiceNumber) mbInvoiceNumber
          && maybe True (\referenceId -> i.referenceId == Just referenceId) mbReferenceId
          && maybe True (\partyId -> i.issuedToId == partyId || i.supplierId == Just partyId) mbFleetOwnerOrDriverId
          && maybe True (<= i.issuedAt) mbFrom
          && maybe True (>= i.issuedAt) mbTo
          && maybe True (== i.invoiceType) mbInvoiceType
          && maybe True (== i.status) mbStatus
          && maybe True (== i.issuedToType) mbSingleIssuedToType
          && (null issuedToTypeList || i.issuedToType `Kernel.Prelude.elem` issuedToTypeList)
          && (null statusIn || i.status `Kernel.Prelude.elem` statusIn)
      applyFilters = take limit . drop offset . filter matchesFilters
  case (mbInvoiceId, mbInvoiceNumber, mbReferenceId) of
    (Just invoiceId, _, _) -> applyFilters . maybeToList <$> QFinanceInvoice.findById (Id invoiceId)
    (_, Just invoiceNumber, _) -> applyFilters . maybeToList <$> QFinanceInvoice.findByNumber invoiceNumber
    -- a deduction invoice's referenceId is its deduction type, shared by many invoices: read below, a page at a time
    (_, _, Just referenceId)
      | mbInvoiceType /= Just AggregatedCommission ->
        applyFilters
          <$> maybe
            (QFinanceInvoiceExtra.findByReferenceIdWithStatusFallback referenceId mbInvoiceType mbSingleIssuedToType)
            (\status -> QFinanceInvoiceExtra.findByReferenceIdWithOptions referenceId mbInvoiceType mbSingleIssuedToType [status] Nothing Nothing)
            mbStatus
    _ ->
      QFinanceInvoiceExtra.findByMerchantOpCityIdDateRangeAndReference
        merchantOpCityId.getId
        mbFrom
        mbTo
        mbInvoiceType
        mbReferenceId
        mbStatus
        mbFleetOwnerOrDriverId
        mbSingleIssuedToType
        issuedToTypeList
        statusIn
        (Just limit)
        (Just offset)

-- | Get invoice list with filters
getFinanceManagementInvoiceList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe InvoiceType ->
  Maybe IssuedToType ->
  Maybe [IssuedToType] ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe FinanceInvoice.InvoiceStatus ->
  Maybe UTCTime ->
  Flow API.InvoiceListRes
getFinanceManagementInvoiceList merchantShortId opCity mbFleetOwnerOrDriverId mbFrom mbInvoiceId mbInvoiceNumber mbInvoiceType mbIssuedToType mbIssuedToTypes mbLimit mbOffset mbReferenceId mbStatus mbTo = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  -- the deduction types of the invoices the list covers (all pages, not only this one), for the dashboard's
  -- type filter; read alongside the page. Without both dates it would read every invoice, so it's skipped.
  -- Cached for an hour by city, days and recipient filters: new types only come with the monthly invoices.
  deductionTypesFork <-
    awaitableFork "invoiceList->deductionTypes" $
      case (mbInvoiceType, mbFrom, mbTo) of
        (Just AggregatedCommission, Just from, Just to) -> do
          let issuedToTypes = fromMaybe [] mbIssuedToTypes
              typesKey = T.intercalate ":" ["FinanceInvoice:DeductionTypes", merchantOpCityId.getId, show (utctDay from), show (utctDay to), fromMaybe "" mbFleetOwnerOrDriverId, show issuedToTypes]
          referenceIds <-
            Redis.safeGet typesKey >>= \case
              Just cached -> pure cached
              Nothing -> do
                inRange <- QFinanceInvoiceExtra.findByMerchantOpCityIdAndDateRange merchantOpCityId.getId mbFrom mbTo mbInvoiceType Nothing mbFleetOwnerOrDriverId Nothing issuedToTypes [] Nothing Nothing
                let found = nub (mapMaybe (.referenceId) inRange)
                Redis.setExp typesKey found 3600
                pure found
          nameOf <- DDriverWallet.walletItemNamer merchantOpCityId ENGLISH referenceIds
          pure [API.DeductionTypeOption {referenceId, name = nameOf referenceId (DDriverWallet.referenceTypeToItemName (isJust merchant.vatNumber) referenceId)} | referenceId <- referenceIds]
        _ -> pure []

  mbResolvedReferenceId <- forM mbReferenceId $ \referenceId -> maybe referenceId (.bookingId.getId) <$> QRide.findById (Id referenceId)
  invoicesAll <- fetchInvoicesByFilters merchantOpCityId mbFleetOwnerOrDriverId mbFrom mbInvoiceId mbInvoiceNumber mbInvoiceType mbIssuedToType mbIssuedToTypes limit offset mbResolvedReferenceId mbStatus mbTo

  -- Default (no status filter): hide Voided/Cancelled. Caller can request
  -- explicitly via ?status=Voided / ?status=Cancelled.
  let invoices = case mbStatus of
        Just _ -> invoicesAll
        Nothing -> filter (\i -> i.status `Kernel.Prelude.notElem` [FinanceInvoice.Voided, FinanceInvoice.Cancelled]) invoicesAll

  items <- forM invoices $ \invoice -> QFinanceInvoiceExtra.findLinkedInvoices invoice >>= (`buildInvoiceItem` invoice)

  let totalItems = length items
      summary = Dashboard.Common.Summary {totalCount = totalItems, count = totalItems}

  -- if the types can't be read, the list still loads; the type filter just offers no options
  deductionTypes <-
    L.await Nothing deductionTypesFork >>= \case
      Right types -> pure types
      Left err -> logError ("invoice list: deduction types failed: " <> show err) >> pure []

  pure $
    API.InvoiceListRes
      { totalItems,
        summary,
        invoices = items,
        deductionTypes
      }
  where
    buildInvoiceItem :: [(InvoiceType, [FinanceInvoice.Invoice])] -> FinanceInvoice.Invoice -> Flow API.InvoiceListItem
    buildInvoiceItem linkedGroups invoice = do
      linkedInvoices <- forM linkedGroups $ \(linkedType, linked) -> do
        linkedItems <- mapM (buildInvoiceItem []) linked
        pure API.LinkedInvoices {invoiceType = linkedType, invoices = linkedItems}
      -- Get GST details from indirect tax transaction. Summarise across all
      -- rows for this invoice — each row carries only a scaled slice of the
      -- invoice-level breakdown, so picking one would be a partial amount.
      indirectTaxTxns <- QIndirectTax.findByInvoiceNumber (Just invoice.invoiceNumber)

      let (taxableValue, gstRate, gstAmount, cgstAmount, sgstAmount, igstAmount, gstinOfParty, sacCode, mbTaxRate, mbIssuedToTaxNo, mbIssuedByTaxNo) = case summariseInvoiceTaxTxns indirectTaxTxns of
            Just txn ->
              ( Just txn.taxableValue,
                Just txn.gstRate,
                Just txn.totalGstAmount,
                Just txn.cgstAmount,
                Just txn.sgstAmount,
                Just txn.igstAmount,
                txn.gstinOfParty,
                txn.sacCode,
                txn.taxRate,
                txn.issuedToTaxNo,
                txn.issuedByTaxNo
              )
            Nothing -> (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)

      -- Get TDS details from direct tax transaction by invoiceNumber
      directTaxTxns <- QDirectTax.findByInvoiceNumber (Just invoice.invoiceNumber)
      let tdsRef = case directTaxTxns of
            (txn : _) -> Just $ fromMaybe "" txn.tdsSection <> " (TDS: " <> show txn.tdsAmount <> ")"
            _ -> Nothing

      -- Get linked subscription IDs from ledger links
      ledgerLinks <- QInvoiceLedgerLink.findByInvoice invoice.id
      ledgerEntries <- mapM (QLedgerEntry.findById . (.ledgerEntryId)) ledgerLinks

      let subscriptionIds = [entry.referenceId | Just entry <- ledgerEntries, entry.referenceType == "SubscriptionPurchase"]

      -- Ride ledger entries use types like BaseRide, so resolve the ride via the invoice's booking id
      mbRide <- case invoice.referenceId of
        Just bookingId | invoice.invoiceType == Ride -> QRide.findOneByBookingId (Id bookingId)
        _ -> pure Nothing

      -- Get payment method from payment_transaction via invoice.paymentOrderId
      mbPaymentMethod <- case invoice.entityReferenceId of
        Just orderId -> do
          txns <- HQPaymentTransaction.findAllByOrderId (Id orderId)
          pure $ listToMaybe txns >>= (.paymentMethod)
        Nothing -> pure Nothing

      -- Recognized / deferred revenue (SubscriptionPurchase invoices only)
      (recognizedRevenue, deferredRevenue) <- case invoice.invoiceType of
        SubscriptionPurchase -> do
          recognized <- case listToMaybe subscriptionIds of
            Nothing -> pure 0
            Just subIdText -> do
              let subId = Id subIdText
              mbSubscription <- QSubscriptionPurchase.findByPrimaryKey subId
              case (.status) <$> mbSubscription of
                Just DSP.EXHAUSTED -> pure invoice.subtotal
                Just DSP.EXPIRED -> pure invoice.subtotal
                _ -> calculateRevenueRecognized subId
          pure (Just recognized, Just $ max 0 (invoice.subtotal - recognized))
        _ -> pure (Nothing, Nothing)

      pure $
        API.InvoiceListItem
          { invoiceId = invoice.id.getId,
            invoiceNumber = invoice.invoiceNumber,
            invoiceType = invoice.invoiceType,
            invoiceDate = invoice.issuedAt,
            invoiceStatus = invoice.status,
            counterpartyType = show invoice.issuedToType,
            counterpartyId = invoice.issuedToId,
            taxableValue = taxableValue,
            gstRate = gstRate,
            gstAmount = gstAmount,
            cgstAmount = cgstAmount,
            sgstAmount = sgstAmount,
            igstAmount = igstAmount,
            totalInvoiceValue = invoice.totalAmount,
            tdsReference = tdsRef,
            irn = invoice.irn,
            qrCode = invoice.signedQRCode,
            rideId = (.id.getId) <$> mbRide,
            subscriptionId = listToMaybe subscriptionIds,
            supplierName = invoice.supplierName,
            supplierAddress = invoice.supplierAddress,
            supplierGstin = invoice.supplierGSTIN,
            supplierTaxNo = invoice.supplierTaxNo,
            supplierId = invoice.supplierId,
            merchantGstin = invoice.merchantGstin,
            issuedToName = invoice.issuedToName,
            issuedToAddress = invoice.issuedToAddress,
            issuedByName = invoice.issuedByName,
            issuedByAddress = invoice.issuedByAddress,
            gstinOfParty = gstinOfParty,
            sacCode = sacCode,
            paymentMethod = mbPaymentMethod,
            taxableValueOfServiceSupplied = Just invoice.subtotal,
            lineItems = invoice.lineItems,
            generatedAt = invoice.createdAt,
            taxRate = mbTaxRate,
            issuedToTaxNo = mbIssuedToTaxNo,
            issuedByTaxNo = mbIssuedByTaxNo,
            recognizedRevenue = recognizedRevenue,
            deferredRevenue = deferredRevenue,
            linkedInvoices = linkedInvoices,
            referenceId = invoice.referenceId
          }

-- Alias for generated API
getFinanceManagementFinanceInvoiceList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text -> -- fleetOwnerOrDriverId
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe InvoiceType ->
  Maybe IssuedToType ->
  Maybe [IssuedToType] ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe FinanceInvoice.InvoiceStatus ->
  Maybe UTCTime ->
  Flow API.InvoiceListRes
getFinanceManagementFinanceInvoiceList = getFinanceManagementInvoiceList

getFinanceManagementFinanceAuditList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe AuditEntry.AuditEntityType ->
  Maybe AuditEntry.AuditAction ->
  Maybe FinanceCore.ActorType ->
  Maybe Text ->
  Maybe Text ->
  Flow API.AuditListRes
getFinanceManagementFinanceAuditList merchantShortId opCity mbLimit mbOffset mbFrom mbTo mbEntityType mbAction mbActorType mbActorId mbEntityId = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  entries <-
    QAuditEntryExtra.findByMerchantOpCityIdWithFilters
      merchant.id.getId
      merchantOpCityId.getId
      mbFrom
      mbTo
      mbEntityType
      mbAction
      mbActorType
      mbActorId
      mbEntityId
      (Just limit)
      (Just offset)

  creatorNames <- fetchCreatorNames entries

  let auditEntries = map (toAuditListItem creatorNames) entries
      totalItems = length auditEntries
      summary = Dashboard.Common.Summary {totalCount = totalItems, count = totalItems}

  pure API.AuditListRes {..}
  where
    toAuditListItem :: CreatorNames -> AuditEntry.AuditEntry -> API.AuditListItem
    toAuditListItem creatorNames entry =
      API.AuditListItem
        { auditEntryId = entry.id.getId,
          entityType = entry.entityType,
          entityId = entry.entityId,
          action = entry.action,
          actorType = entry.actorType,
          actorId = entry.actorId,
          previousState = setCreatedByName creatorNames <$> entry.previousState,
          newState = setCreatedByName creatorNames <$> entry.newState,
          metadata = entry.metadata,
          ipAddress = entry.ipAddress,
          createdAt = entry.createdAt,
          updatedAt = entry.updatedAt
        }

-- | Audit snapshots (previousState / newState) are the stored rows as JSON, where
--   "createdBy" is the actor type and "createdById" the person id. These helpers
--   swap "createdBy" for the person's name.
data CreatorNames = CreatorNames
  { dashboardPersonNames :: HM.HashMap Text Text, -- dashboard person id -> name
    personNames :: HM.HashMap Text Text -- driver person id -> name
  }

-- | (createdBy, createdById) of a snapshot, when both are present.
snapshotCreator :: A.Value -> Maybe (FinanceCore.ActorType, Text)
snapshotCreator (A.Object obj) = do
  actorType <- AKM.lookup "createdBy" obj >>= AT.parseMaybe A.parseJSON
  creatorId <- AKM.lookup "createdById" obj >>= AT.parseMaybe A.parseJSON
  pure (actorType, creatorId)
snapshotCreator _ = Nothing

-- | Builds both id -> name maps with one query each.
fetchCreatorNames :: [AuditEntry.AuditEntry] -> Flow CreatorNames
fetchCreatorNames entries = do
  let creators = mapMaybe snapshotCreator $ concatMap (\e -> catMaybes [e.previousState, e.newState]) entries
      dashboardPersonIds = nub [creatorId | (FinanceCore.DASHBOARD_PERSON, creatorId) <- creators]
      personIds = nub [creatorId | (FinanceCore.PERSON, creatorId) <- creators]
  dashboardPersons <- if null dashboardPersonIds then pure [] else runInDashboardDb $ QDashboardPerson.findAllByIds (Id <$> dashboardPersonIds)
  persons <- if null personIds then pure [] else QPerson.getDriversByIdIn (Id <$> personIds)
  pure
    CreatorNames
      { dashboardPersonNames = HM.fromList (dashboardPersonIdAndName <$> dashboardPersons),
        personNames = HM.fromList (personIdAndName <$> persons)
      }
  where
    dashboardPersonIdAndName :: DDashboardPerson.Person -> (Text, Text)
    dashboardPersonIdAndName p = (p.id.getId, p.firstName <> " " <> p.lastName)

    personIdAndName :: DP.Person -> (Text, Text)
    personIdAndName p = (p.id.getId, p.firstName <> maybe "" (" " <>) p.lastName)

-- | Replaces "createdBy" with the creator's name. SYSTEM / JOB / UNKNOWN creators,
--   or a person no longer found, keep the actor type.
setCreatedByName :: CreatorNames -> A.Value -> A.Value
setCreatedByName creatorNames snapshot@(A.Object obj) =
  case snapshotCreator snapshot >>= creatorName of
    Just name -> A.Object (AKM.insert "createdBy" (A.String name) obj)
    Nothing -> snapshot
  where
    creatorName = \case
      (FinanceCore.DASHBOARD_PERSON, creatorId) -> HM.lookup creatorId creatorNames.dashboardPersonNames
      (FinanceCore.PERSON, creatorId) -> HM.lookup creatorId creatorNames.personNames
      _ -> Nothing
setCreatedByName _ snapshot = snapshot

-- | Get reconciliation data. Query params come in as the (domain, source,
--   target) triplet — the same recipe key the framework uses. Flat msil-era
--   fields (pgTxnId, planName, remainingSubscriptionBalance, …) that no
--   longer have first-class columns are decoded out of the entity's
--   entityMeta JSON blob.
getFinanceManagementFinanceReconciliation ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe [ReconT.ReconciliationStatus] ->
  Maybe UTCTime ->
  ReconT.Domain ->
  ReconT.DataSource ->
  ReconT.DataSource ->
  Flow API.ReconciliationRes
getFinanceManagementFinanceReconciliation merchantShortId opCity mbFromDate mbLimit mbOffset mbReconStatuses mbToDate domain source target = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let spec = ReconT.ReconciliationSpec {domain, source, target}
      -- Export pages through the whole day, so this list allows bigger pages than the shared cap.
      limit = min reconMaxPageLimit . max 0 $ fromMaybe defaultPageLimit mbLimit
      offset = mkPageOffset mbOffset
      statuses = fromMaybe [] mbReconStatuses
      -- Subtract IST offset (5h 30m) from incoming dates before querying (DB stores UTC).
      istOffset = secondsToNominalDiffTime 19800
      adjustedFromDate = addUTCTime (- istOffset) <$> mbFromDate
      adjustedToDate = addUTCTime (- istOffset) <$> mbToDate

  -- Re-runs and the sweep make summary counts unsummable, so the cards are summed from the entries, in the database.
  statusTotals <- QReconEntryExtra.findStatusAggregates domain source target merchantOpCityId.getId adjustedFromDate adjustedToDate
  -- An 'Individual' recipe has no groups to sum; specs outside this registry (RSF) may.
  groupTotals <- case (.grouping) <$> ReconJob.lookupRecipe (reconciliationRegistry :: ReconJob.RecipeRegistry Flow) spec of
    Just ReconT.Individual -> pure []
    _ -> QReconEntryExtra.findGroupAggregates domain source target merchantOpCityId.getId adjustedFromDate adjustedToDate
  page <- QReconEntryExtra.findPageBySpecScopeAndDateRange domain source target merchantOpCityId.getId adjustedFromDate adjustedToDate statuses limit offset

  let (matched, mismatched) = partition (\e -> e.reconStatus == ReconT.MATCHED) page
  pure
    API.ReconciliationRes
      { summary = toApiSummary (ReconRunner.aggregateTotals statusTotals groupTotals),
        totalItems = sum [t.aggCount | t <- statusTotals, null statuses || t.aggStatus `elem` statuses],
        exceptions = map (toReconEntry spec) mismatched,
        completed = map (toReconEntry spec) matched
      }
  where
    toApiSummary :: ReconRunner.EntryTotals -> API.ReconciliationSummary
    toApiSummary t =
      API.ReconciliationSummary
        { totalRecords = Just t.totalRecords,
          totalDiscrepancies = t.totalDiscrepancies,
          matchedRecords = t.matchedRecords,
          matchRate = t.matchRate,
          sourceTotal = t.sourceTotal,
          targetTotal = t.targetTotal,
          varianceAmount = t.varianceAmount,
          disputeAmountTotal = t.disputeAmountTotal
        }

    toReconEntry :: ReconT.ReconciliationSpec -> ReconciliationEntry.ReconciliationEntry -> API.ReconciliationEntry
    toReconEntry spec entry =
      let meta = decodeEntityMeta entry.entityMeta
          targetSide = targetMeta entry meta
          remainingBal = metaField meta "remainingSubscriptionBalance"
          mSubId = subscriptionPurchaseIdFromReconEntry entry
          baseEntry =
            API.ReconciliationEntry
              { -- ── Core identity ──────────────────────────────────
                entityId = entry.entityId,
                partyId = entry.partyId,
                sourceRecordId = entry.sourceRecordId,
                targetRecordId = entry.targetRecordId,
                component = entry.component,
                -- ── Amounts / verdict ─────────────────────────────
                expectedAmount = Just entry.expectedAmount,
                actualAmount = Just entry.actualAmount,
                variance = Just entry.variance,
                disputeAmount = Just (abs entry.variance),
                reconStatus = Just (show entry.reconStatus),
                mismatchReason = entry.mismatchReason,
                mismatchCategory = reconEntryMismatchCategory spec entry,
                -- ── Timestamps ────────────────────────────────────
                timestamp = Just entry.timestamp,
                transactionDate = entry.transactionDate,
                -- PG settlement recipes carry the settlement file's date in the source meta.
                settlementDate = entry.settlementDate <|> metaField meta "settlementDate",
                -- ── Settlement context ────────────────────────────
                settlementId = entry.settlementId,
                settlementMode = entry.settlementMode,
                rrn = entry.rrn,
                utr = metaField meta "utr",
                pgOrderId = metaField meta "pgOrderId",
                pgTxnId = metaField meta "pgTxnId",
                paymentOrderId = metaField meta "paymentOrderId",
                -- ── Meta-derived subscription context ─────────────
                subscriptionAmountExclGst = metaField meta "subscriptionAmountExclGst",
                gstOnSubscription = metaField meta "gstOnSubscription",
                totalTransactionAmount = metaField meta "totalTransactionAmount",
                subscriptionPurchaseId = Nothing,
                purchaseTimestamp = Nothing,
                purchaseStatus = metaField meta "purchaseStatus",
                planName = Nothing,
                entitledAmount = Nothing,
                consumedAmount = Nothing,
                remainingAmount = Nothing,
                transactionType = targetTxnTypes targetSide,
                linkedEntityId = Nothing,
                rideCompletedAt = Nothing,
                -- ── Report fields ─────────────────────────────────
                rideId = metaField meta "rideId",
                fleetOwnerId = metaField meta "fleetOwnerId",
                paymentMode = metaField meta "mode",
                rideEndTime = metaField meta "rideEndTime",
                sourceCreatedAt = metaField meta "createdAt",
                -- ── B1: stable identity + upsert bookkeeping ──────
                entryKey = Just entry.entryKey,
                firstSeenAt = Just entry.firstSeenAt,
                sourceLifecycle = Just (show entry.sourceLifecycle),
                -- ── B2: sweep-visible state ───────────────────────
                open = Just entry.open,
                resolvedAt = entry.resolvedAt,
                closeReason = entry.closeReason,
                -- ── GroupByTargetKey / matchKey ───────────────────
                groupTargetKey = entry.groupTargetKey,
                groupSourceTotal = entry.groupSourceTotal,
                groupTargetAmount = entry.groupTargetAmount
              }
       in case (spec.source, spec.target) of
            (ReconT.SUBSCRIPTION_PURCHASE, ReconT.LEDGER) ->
              baseEntry
                { API.subscriptionPurchaseId = mSubId,
                  API.purchaseTimestamp = entry.transactionDate,
                  API.purchaseStatus = metaField meta "purchaseStatus",
                  API.planName = metaField meta "planName",
                  API.entitledAmount = Just entry.expectedAmount,
                  API.consumedAmount = Just $ entry.actualAmount - fromMaybe 0 remainingBal,
                  API.remainingAmount = remainingBal,
                  API.linkedEntityId = mSubId
                }
            -- The row is a booking; its ride is the linked entity. The purchases are
            -- the ones the ride debit drew from; a ride can span two.
            (ReconT.DSR, ReconT.SUBSCRIPTION_PURCHASE) ->
              baseEntry
                { API.linkedEntityId = metaField meta "rideId",
                  API.rideCompletedAt = metaField meta "rideCompletedAt",
                  API.subscriptionPurchaseId = case metaField targetSide "subscriptionPurchaseIds" of
                    Just purchaseIds@(_ : _) -> Just (T.intercalate ", " purchaseIds)
                    _ -> Nothing
                }
            (ReconT.DSSR, ReconT.SUBSCRIPTION_PURCHASE) ->
              baseEntry
                { API.subscriptionPurchaseId = entry.entityId,
                  API.purchaseTimestamp = metaField meta "purchaseTimestamp",
                  API.purchaseStatus = metaField meta "purchaseStatus"
                }
            -- The transaction date is the PG report's; the subscription amounts come with the target.
            (ReconT.PG_PAYMENT_SETTLEMENT, ReconT.SUBSCRIPTION_PURCHASE) ->
              baseEntry
                { API.subscriptionPurchaseId = entry.entityId,
                  API.transactionDate = metaField meta "txnDate",
                  API.subscriptionAmountExclGst = metaField targetSide "subscriptionAmountExclGst",
                  API.gstOnSubscription = metaField targetSide "gstOnSubscription",
                  API.totalTransactionAmount = metaField targetSide "totalTransactionAmount"
                }
            _ -> baseEntry

    -- Decode the entity's meta blob once per entry; recipes serialize it as
    -- an object, so anything else (unlikely) parses as an empty map.
    decodeEntityMeta :: Maybe Text -> AKM.KeyMap A.Value
    decodeEntityMeta Nothing = AKM.empty
    decodeEntityMeta (Just t) = fromMaybe AKM.empty $ A.decodeStrict (TE.encodeUtf8 t)

    metaField :: A.FromJSON a => AKM.KeyMap A.Value -> Text -> Maybe a
    metaField obj key = do
      val <- AKM.lookup (AK.fromText key) obj
      case A.fromJSON val of
        AT.Success x -> Just x
        _ -> Nothing

    -- Target-side meta: the runner keeps it under "target" on a source's entry; an orphan target's entry holds it whole.
    targetMeta :: ReconciliationEntry.ReconciliationEntry -> AKM.KeyMap A.Value -> AKM.KeyMap A.Value
    targetMeta entry obj
      | isNothing entry.sourceRecordId = obj
      | otherwise = case AKM.lookup "target" obj of
        Just (A.Object tgt) -> tgt
        _ -> AKM.empty

    targetTxnTypes :: AKM.KeyMap A.Value -> Maybe Text
    targetTxnTypes tgt = case metaField tgt "referenceTypes" of
      Just types@(_ : _) -> Just (T.intercalate ", " types)
      _ -> metaField tgt "referenceType"

-- | Trigger a reconciliation job.
--
--   Two modes, selected by which field the caller sets:
--
--     * 'day' present  → immediate one-off run for that IST calendar day
--                         (today only for 'PerSourcePerDay' recipes).
--     * 'runAt' present → daily auto-schedule at that IST time-of-day.
--                         The wrapper 'ReconciliationScheduler' job fires
--                         daily, each fire processing D-2 (see that
--                         module for rationale).
postFinanceManagementReconciliationTrigger ::
  ShortId DM.Merchant ->
  Context.City ->
  API.ReconciliationTriggerReq ->
  Flow API.ReconciliationTriggerRes
postFinanceManagementReconciliationTrigger merchantShortId opCity req = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let spec =
        ReconT.ReconciliationSpec
          { domain = req.domain,
            source = req.source,
            target = req.target
          }
      scope =
        ReconT.MerchantScope
          { merchantId = merchant.id.getId,
            merchantOperatingCityId = merchantOpCityId.getId
          }

  case (req.day, req.runAt) of
    (Just _, Just _) -> throwError $ InvalidRequest "Provide exactly one of `day` (immediate) or `runAt` (auto-schedule), not both."
    (Nothing, Nothing) -> throwError $ InvalidRequest "Provide either `day` (immediate) or `runAt` (auto-schedule)."
    (Just day, Nothing) -> scheduleImmediate merchant.id merchantOpCityId spec scope day
    (Nothing, Just runAt) -> scheduleAuto merchant.id merchantOpCityId spec scope runAt
  where
    scheduleImmediate merchantId merchantOpCityId spec scope day = do
      -- One chunk per job under the new stateless runner. Enqueue every
      -- chunk in the requested IST day, using the recipe's own chunkPlan
      -- to slice it — the recipe is the source of truth for chunk size.
      case ReconJob.lookupRecipe (reconciliationRegistry :: ReconJob.RecipeRegistry Flow) spec of
        Nothing ->
          throwError $
            InvalidRequest $
              "No recipe registered for spec " <> ReconT.specKey spec
        Just recipe -> do
          now <- getCurrentTime
          chunks <- case recipe.entryKeying of
            ReconT.PerSource ->
              pure $
                ReconRunner.planChunks
                  recipe.chunkPlan
                  ReconT.DateRange {from = istMidnightAsUtc day, to = istMidnightAsUtc (addDays 1 day)}
            -- Reads sources as they are now, so a past day cannot be rebuilt; one run covers today.
            ReconT.PerSourcePerDay -> do
              unless (day == utcToIstDay now) $
                throwError $ InvalidRequest $ ReconT.specKey spec <> " checks subscriptions as they are now, so it can only be run for today (IST)."
              pure [ReconT.DateRange {from = istMidnightAsUtc day, to = now}]
          forM_ chunks $ \chunk -> do
            let jobData =
                  ReconJob.RecipeJobInput
                    { spec = spec,
                      scope = scope,
                      range = chunk
                    }
            QSchedulerJob.createJobIn @_ @'Reconciliation (Just merchantId) (Just merchantOpCityId) 0 jobData
          pure $
            API.ReconciliationTriggerRes
              { success = True,
                message =
                  "Reconciliation scheduled immediately for "
                    <> ReconT.specKey spec
                    <> " on "
                    <> show day
                    <> " (IST); "
                    <> show (length chunks)
                    <> " chunk jobs enqueued."
              }

    scheduleAuto merchantId merchantOpCityId spec scope runAt = do
      -- The scheduler self-drives at the recipe's chunk cadence, so @runAt@
      -- only controls when the first fire happens; from there the chain
      -- advances on its own regardless of wall-clock time-of-day.
      now <- getCurrentTime
      let todayIst = utcToIstDay now
          nextFireCandidateToday = istAtAsUtc todayIst runAt
          nextFire =
            if nextFireCandidateToday > now
              then nextFireCandidateToday
              else istAtAsUtc (addDays 1 todayIst) runAt
          diff = diffUTCTime nextFire now
          chunkSchedulerData =
            SharedLogic.Allocator.ReconciliationSchedulerJobData
              { spec = spec,
                scope = scope
              }
          sweepData =
            SharedLogic.Allocator.ReconciliationSweepJobData
              { spec = spec,
                scope = scope
              }
      QSchedulerJob.createJobIn @_ @'ReconciliationScheduler (Just merchantId) (Just merchantOpCityId) diff chunkSchedulerData
      -- Kick off the B2 sweep on the same firing schedule. The sweep
      -- self-reschedules at recipe.sweepInterval thereafter, independent
      -- of the chunk scheduler.
      QSchedulerJob.createJobIn @_ @'ReconciliationSweep (Just merchantId) (Just merchantOpCityId) diff sweepData
      pure $
        API.ReconciliationTriggerRes
          { success = True,
            message =
              "Reconciliation auto-schedule started for "
                <> ReconT.specKey spec
                <> "; first fire at "
                <> show nextFire
                <> " UTC. Cadence follows the recipe's chunkPlan; sweep at recipe.sweepInterval."
          }

    -- IST helpers, kept local — mirror the ones in ReconciliationScheduler.
    -- Consider promoting to a shared module if a third caller needs them.
    istOffsetSeconds :: Integer
    istOffsetSeconds = 5 * 3600 + 30 * 60

    utcToIstDay t = utctDay (addUTCTime (secondsToNominalDiffTime (fromIntegral istOffsetSeconds)) t)

    istMidnightAsUtc d = addUTCTime (secondsToNominalDiffTime (negate (fromIntegral istOffsetSeconds))) (UTCTime d 0)

    istAtAsUtc d tod =
      let istWallClock = UTCTime d (timeOfDayToTime tod)
       in addUTCTime (secondsToNominalDiffTime (negate (fromIntegral istOffsetSeconds))) istWallClock

getFinanceManagementFinancePaymentSettlementList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe UTCTime -> -- from
  Maybe Int -> -- limit
  Maybe Int -> -- offset
  Maybe (ShortId Dashboard.Common.PaymentOrder) -> -- paymentOrderShortId
  Maybe Text -> -- pgApprovalCode
  Maybe API.PgGateway -> -- pgGateway
  Maybe HighPrecMoney -> -- settlementAmountMax
  Maybe HighPrecMoney -> -- settlementAmountMin
  Maybe UTCTime -> -- settlementFrom
  Maybe (Id Dashboard.Common.PGPaymentSettlementReport) -> -- settlementId
  Maybe UTCTime -> -- settlementTo
  Maybe Text -> -- settlementUtr
  Maybe (Id Dashboard.Common.SubscriptionPurchase) -> -- subscriptionPurchaseId
  Maybe UTCTime -> -- to
  Flow API.PaymentSettlementListRes
getFinanceManagementFinancePaymentSettlementList merchantShortId opCity mbFrom mbLimit mbOffset mbPaymentOrderShortId mbPgApprovalCode mbPgGateway mbSettlementAmountMax mbSettlementAmountMin mbSettlementFrom mbSettlementId mbSettlementTo mbSettlementUtr mbSubscriptionPurchaseId mbTo = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  reports <-
    QPgPaymentSettlementReport.findAllByMerchantOpCityIdWithFilters
      merchant.id.getId
      merchantOpCityId.getId
      mbFrom
      mbTo
      (mbSubscriptionPurchaseId <&> (.getId))
      (mbPaymentOrderShortId <&> (.getShortId))
      (mbSettlementId <&> (.getId))
      Nothing
      mbPgApprovalCode
      mbSettlementUtr
      mbSettlementFrom
      mbSettlementTo
      (mbPgGateway <&> show)
      mbSettlementAmountMin
      mbSettlementAmountMax
      Nothing
      Nothing
      (Just limit)
      (Just offset)

  -- Bulk-fetch reconciliation entries for these settlement reports so we
  -- can attach per-row recon status / date / variance below. One query for
  -- the whole page; the "latest entry per source id" pick is done in-app.
  let reportIds = reports <&> (.id.getId) & nub
  reconEntries <-
    QReconEntryExtra.findBySpecAndSourceIds
      ReconT.PREPAID_SUBSCRIPTION
      ReconT.PG_PAYMENT_SETTLEMENT
      ReconT.SUBSCRIPTION_PURCHASE
      reportIds
  let latestReconByReportId = pickLatestPerSource reconEntries

  settlements <- mapM (buildPaymentSettlementItem latestReconByReportId) reports

  let totalItems = length settlements
      summary = Dashboard.Common.Summary {totalCount = totalItems, count = totalItems}

  pure API.PaymentSettlementListRes {totalItems, summary, settlements}
  where
    -- Group by sourceRecordId, keep the one with the greatest
    -- (reconciliationDate, updatedAt) tuple. Matches the old
    -- 'upsertLatest' semantic without a scan-per-lookup.
    pickLatestPerSource ::
      [ReconciliationEntry.ReconciliationEntry] ->
      HM.HashMap Text ReconciliationEntry.ReconciliationEntry
    pickLatestPerSource =
      foldl' step HM.empty
      where
        step acc e = case e.sourceRecordId of
          Nothing -> acc
          Just srcId ->
            HM.insertWith
              ( \new old ->
                  if (new.reconciliationDate, new.updatedAt)
                    > (old.reconciliationDate, old.updatedAt)
                    then new
                    else old
              )
              srcId
              e
              acc

    buildPaymentSettlementItem ::
      HM.HashMap Text ReconciliationEntry.ReconciliationEntry ->
      PgPaymentSettlementReport.PgPaymentSettlementReport ->
      Flow API.PaymentSettlementListItem
    buildPaymentSettlementItem latestReconByReportId report = do
      mbSubscription <- case report.subscriptionPurchaseId of
        Just spId -> QSubscriptionPurchase.findByPrimaryKey (Id spId)
        Nothing -> pure Nothing

      mbDriver <- case mbSubscription of
        Just subscription -> QPerson.findById (Id subscription.ownerId)
        Nothing -> pure Nothing

      driverMobileNo <- case mbDriver of
        Just driver -> decryptWithDefault driver.mobileNumber Nothing
        Nothing -> pure Nothing

      let driverName = mkFullName <$> mbDriver
          driverEmailId = mbDriver >>= (.email)
          mbEntry = HM.lookup report.id.getId latestReconByReportId

      pure
        API.PaymentSettlementListItem
          { subscriptionPurchaseId = report.subscriptionPurchaseId,
            merchantRefNo = Just report.merchantId,
            merchantOperatingCityId = Just report.merchantOperatingCityId,
            pgApprovalCode = report.pgApprovalCode,
            pgOrderId = Just report.orderId,
            transactionDateAndTime = report.txnDate,
            transactionType =
              Just
                ( case report.txnType of
                    PgPaymentSettlementReport.ORDER -> API.Order
                    PgPaymentSettlementReport.REFUND -> API.Refund
                    PgPaymentSettlementReport.CHARGEBACK -> API.Chargeback
                ),
            chargedAmount = Just report.txnAmount,
            paymentStatus = Just $ show report.txnStatus,
            pgFees = Just report.pgBaseFee,
            gstOnPgFees = Just report.pgTax,
            netAmount = Just report.settlementAmount,
            merchantId = Just report.merchantId,
            paymentMode = show <$> report.paymentMethod,
            driverName = driverName,
            driverMobileNo = driverMobileNo,
            driverEmailId = driverEmailId,
            pgName = report.paymentGateway,
            chargebackAmount = report.chargebackAmount,
            chargebackId = report.chargebackId,
            chargebackReasonCode = report.chargebackReasonCode,
            chargebackStatus = report.chargebackStatus,
            representmentStatus = Nothing,
            settlementId = report.settlementId,
            settlementDate = report.settlementDate,
            settlementCycle = Nothing,
            settlementAmount = Just report.settlementAmount,
            utr = report.utr,
            settlementStatus = Just "Success",
            rrnNo = report.rrn,
            reconciliationStatus = show . (.reconStatus) <$> mbEntry,
            reconciliationDate = (.reconciliationDate) <$> mbEntry,
            differenceAmount = (.variance) <$> mbEntry,
            bankId = report.bankId,
            pgTxnId = report.pgTxnId,
            mercId = report.vendorId,
            cardType = report.cardType
          }

    mkFullName :: DP.Person -> Text
    mkFullName person = T.intercalate " " $ catMaybes [Just person.firstName, person.middleName, person.lastName]

getFinanceManagementFinancePaymentGatewayTransactionList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe API.PaymentModeFilter ->
  Maybe (ShortId Dashboard.Common.PaymentOrder) ->
  Maybe API.PaymentStatusFilter ->
  Maybe API.PgGateway ->
  Maybe Text ->
  Maybe (Id Dashboard.Common.SubscriptionPurchase) ->
  Maybe UTCTime ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Flow API.PaymentTransactionReportListRes
getFinanceManagementFinancePaymentGatewayTransactionList merchantShortId opCity mbFrom mbGatewayTransactionId mbLimit mbOffset mbPaymentMode mbPaymentOrderId mbPaymentStatus mbPgGateway mbRrn mbSubscriptionId mbTo mbTxnAmountMax mbTxnAmountMin = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  -- Resolve subscription purchases based on filters
  subscriptions <- resolveSubscriptions merchantOpCityId mbSubscriptionId mbPaymentOrderId mbRrn mbGatewayTransactionId mbFrom mbTo mbTxnAmountMin mbTxnAmountMax (Just limit) (Just offset)

  -- For each subscription, look up PaymentOrder, then build ORDER + REFUND entries
  allEntries <- fmap concat $
    forM subscriptions $ \subscription -> do
      mbOrder <- QPaymentOrder.findById subscription.paymentOrderId

      case mbOrder of
        Nothing -> pure []
        Just order -> do
          -- Get all PaymentTransactions for this order → ORDER entries
          paymentTransactions <- HQPaymentTransaction.findAllByOrderId order.id
          -- Get all Refunds for this order → REFUND entries
          refunds <- HQRefunds.findAllByOrderId order.shortId

          -- Resolve payer context (shared across all entries for this subscription)
          payerContext <- resolvePayerContext subscription

          -- Resolve TDS amount from DirectTaxTransaction for this subscription purchase
          directTaxTxns <- QDirectTax.findByReferenceId subscription.id.getId
          let mbTdsAmount = case filter (\txn -> txn.transactionType == DirectTax.Subscription) directTaxTxns of
                (txn : _) -> Just txn.tdsAmount
                _ -> Nothing

          -- Resolve city/operating location
          mbMerchantOpCity <- CQMOC.findById subscription.merchantOperatingCityId
          let cityValue = mbMerchantOpCity <&> (.city) <&> show

          -- Build ORDER entries (one per PaymentTransaction)
          orderEntries <- forM paymentTransactions $ \txn ->
            buildOrderEntry order txn subscription payerContext mbTdsAmount cityValue

          -- Build REFUND entries (one per Refund)
          -- For refund entries, we also need a PaymentTransaction for card/payment info
          let mbRelevantTxn = selectRelevantPaymentTransaction paymentTransactions
          refundEntries <- forM refunds $ \refund ->
            buildRefundEntry order refund mbRelevantTxn subscription payerContext mbTdsAmount cityValue

          pure $ orderEntries <> refundEntries

  -- Apply in-memory filters (only paymentMode, paymentStatus, pgGateway)
  let filteredEntries = filter (matchesFilters mbPaymentMode mbPaymentStatus mbPgGateway mbRrn mbGatewayTransactionId) allEntries
      totalItems = length filteredEntries

  pure $
    API.PaymentTransactionReportListRes
      { totalItems = totalItems,
        summary = Dashboard.Common.Summary {totalCount = totalItems, count = totalItems},
        transactions = filteredEntries
      }
  where
    resolveSubscriptions ::
      Id DMOC.MerchantOperatingCity ->
      Maybe (Id Dashboard.Common.SubscriptionPurchase) ->
      Maybe (ShortId Dashboard.Common.PaymentOrder) ->
      Maybe Text ->
      Maybe Text ->
      Maybe UTCTime ->
      Maybe UTCTime ->
      Maybe HighPrecMoney ->
      Maybe HighPrecMoney ->
      Maybe Int ->
      Maybe Int ->
      Flow [DSP.SubscriptionPurchase]
    resolveSubscriptions merchantOpCityId mbSubId mbOrderId mbRrnFilter mbGatewayTxnIdFilter mbFromDate mbToDate mbAmountMin mbAmountMax dbLimit dbOffset =
      case mbSubId of
        Just subscriptionId ->
          QSubscriptionPurchase.findByPrimaryKey (cast subscriptionId) >>= \case
            Just sub -> pure [sub]
            Nothing -> pure []
        Nothing ->
          case mbOrderId of
            Just paymentOrderId -> do
              mbOrder <- QPaymentOrder.findByShortId (ShortId paymentOrderId.getShortId)
              case mbOrder of
                Just order ->
                  QSubscriptionPurchase.findByPaymentOrderId order.id >>= \case
                    Just sub -> pure [sub]
                    Nothing -> pure []
                Nothing -> pure []
            Nothing
              | isJust mbRrnFilter || isJust mbGatewayTxnIdFilter -> do
                txns <- HQPaymentTransaction.findByRrnOrEpgTxnId mbRrnFilter mbGatewayTxnIdFilter
                let orderIds = nub $ map (\txn -> cast txn.orderId) txns
                subs <- catMaybes <$> mapM QSubscriptionPurchase.findByPaymentOrderId orderIds
                pure subs
              | otherwise -> do
                -- from and to are mandatory when no specific ID filter is provided
                fromDate <- mbFromDate & fromMaybeM (InvalidRequest "'from' date is required when subscriptionId, paymentOrderId, rrn or gatewayTransactionId is not provided")
                toDate <- mbToDate & fromMaybeM (InvalidRequest "'to' date is required when subscriptionId, paymentOrderId, rrn or gatewayTransactionId is not provided")
                QSubscriptionPurchase.findAllByMerchantOpCityIdWithFilters
                  merchantOpCityId
                  (Just DPlan.PREPAID_SUBSCRIPTION)
                  Nothing
                  (Just fromDate)
                  (Just toDate)
                  mbAmountMin
                  mbAmountMax
                  dbLimit
                  dbOffset

    buildOrderEntry ::
      PaymentOrder.PaymentOrder ->
      PaymentTransaction.PaymentTransaction ->
      DSP.SubscriptionPurchase ->
      (Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text) ->
      Maybe HighPrecMoney ->
      Maybe Text ->
      Flow API.PaymentTransactionReportItem
    buildOrderEntry order txn subscription (payerTypeValue, payerNameValue, payerIdValue, payerMobileValue, payerEmailValue, fleetOwnerIdValue) mbTdsAmount cityValue = do
      let paymentModeValue = txn.paymentMethodType <|> txn.paymentMethod
          paymentSubModeValue = txn.paymentMethodType <|> txn.paymentMethod
          walletProviderValue =
            case canonicalizeText <$> paymentModeValue of
              Just "wallet" -> paymentSubModeValue
              _ -> Nothing

      pure $
        API.PaymentTransactionReportItem
          { gatewayTransactionId = txn.epgTxnId,
            merchantOrderId = Just order.shortId.getShortId,
            referenceId = Nothing,
            correlationId = Just subscription.id.getId,
            parentTransactionId = Nothing,
            transactionType = Just API.Order,
            transactionStatus = Just $ show txn.status,
            failureReason = txn.bankErrorMessage,
            errorCode = txn.bankErrorCode,
            transactionInitiationDate = Just txn.createdAt,
            paymentPageOpenDate = Just txn.createdAt,
            paymentGatewayOpenDate = txn.authorizationDateTime,
            refundInitiationDate = Nothing,
            refundCompletionDate = Nothing,
            transactionAmountGross = Just txn.amount,
            netAmount = txn.netAmount,
            gatewayCharges = txn.surchargeAmount,
            gstOnCharges = txn.taxAmount,
            tdsAmount = mbTdsAmount,
            withholdingAmount = Nothing,
            refundAmount = Nothing,
            currency = Just $ show order.currency,
            exchangeRate = Nothing,
            paymentMode = paymentModeValue,
            paymentSubMode = paymentSubModeValue,
            upiId = order.vpa,
            upiAppName = Nothing,
            cardType = txn.cardType,
            cardNetwork = txn.cardBrand,
            maskedCardNumber = mkMaskedCardNumber txn.cardIsin txn.cardLastFourDigits,
            issuerBank = txn.cardIssuer,
            walletProvider = walletProviderValue,
            payerType = payerTypeValue,
            payerName = payerNameValue,
            payerId = payerIdValue,
            payerMobile = payerMobileValue,
            payerEmail = payerEmailValue,
            subscriptionId = Just subscription.id.getId,
            vehicleId = Nothing,
            fleetOwnerId = fleetOwnerIdValue,
            city = cityValue,
            operatingLocation = cityValue,
            serviceType = Just "Ride based subscription",
            refundId = Nothing,
            refundReason = Nothing,
            refundMode = Nothing,
            refundStatus = Nothing,
            ipAddress = Nothing,
            pgName = txn.gatewayName,
            pgMerchantId = order.paymentMerchantId,
            rrn = txn.rrn,
            attemptTimestamp = txn.captureDateTime <|> Just txn.createdAt
          }

    buildRefundEntry ::
      PaymentOrder.PaymentOrder ->
      PaymentRefund.Refunds ->
      Maybe PaymentTransaction.PaymentTransaction ->
      DSP.SubscriptionPurchase ->
      (Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text) ->
      Maybe HighPrecMoney ->
      Maybe Text ->
      Flow API.PaymentTransactionReportItem
    buildRefundEntry order refund mbTxn subscription (payerTypeValue, payerNameValue, payerIdValue, payerMobileValue, payerEmailValue, fleetOwnerIdValue) mbTdsAmount cityValue = do
      let paymentModeValue = (mbTxn >>= (.paymentMethodType)) <|> (mbTxn >>= (.paymentMethod))
          paymentSubModeValue = paymentModeValue
          walletProviderValue =
            case canonicalizeText <$> paymentModeValue of
              Just "wallet" -> paymentSubModeValue
              _ -> Nothing

      pure $
        API.PaymentTransactionReportItem
          { gatewayTransactionId = refund.idAssignedByServiceProvider,
            merchantOrderId = Just order.shortId.getShortId,
            referenceId = Nothing,
            correlationId = Just subscription.id.getId,
            parentTransactionId = Nothing,
            transactionType = Just API.Refund,
            transactionStatus = Just $ show refund.status,
            failureReason = refund.errorMessage,
            errorCode = refund.errorCode,
            transactionInitiationDate = Nothing,
            paymentPageOpenDate = Nothing,
            paymentGatewayOpenDate = Nothing,
            refundInitiationDate = Just refund.createdAt,
            refundCompletionDate = refund.completedAt,
            transactionAmountGross = Just refund.refundAmount,
            netAmount = Just refund.refundAmount,
            gatewayCharges = Nothing,
            gstOnCharges = Just 0,
            tdsAmount = mbTdsAmount,
            withholdingAmount = Nothing,
            refundAmount = Just refund.refundAmount,
            currency = Just $ show order.currency,
            exchangeRate = Nothing,
            paymentMode = paymentModeValue,
            paymentSubMode = paymentSubModeValue,
            upiId = order.vpa,
            upiAppName = Nothing,
            cardType = mbTxn >>= (.cardType),
            cardNetwork = mbTxn >>= (.cardBrand),
            maskedCardNumber = mkMaskedCardNumber (mbTxn >>= (.cardIsin)) (mbTxn >>= (.cardLastFourDigits)),
            issuerBank = mbTxn >>= (.cardIssuer),
            walletProvider = walletProviderValue,
            payerType = payerTypeValue,
            payerName = payerNameValue,
            payerId = payerIdValue,
            payerMobile = payerMobileValue,
            payerEmail = payerEmailValue,
            subscriptionId = Just subscription.id.getId,
            vehicleId = Nothing,
            fleetOwnerId = fleetOwnerIdValue,
            city = cityValue,
            operatingLocation = cityValue,
            serviceType = Just "Ride based subscription",
            refundId = refund.idAssignedByServiceProvider,
            refundReason = Nothing,
            refundMode = paymentModeValue,
            refundStatus = Just $ show refund.status,
            ipAddress = Nothing,
            pgName = mbTxn >>= (.gatewayName),
            pgMerchantId = order.paymentMerchantId,
            rrn = mbTxn >>= (.rrn),
            attemptTimestamp = (mbTxn >>= (.captureDateTime)) <|> (mbTxn <&> (.createdAt))
          }

    selectRelevantPaymentTransaction ::
      [PaymentTransaction.PaymentTransaction] ->
      Maybe PaymentTransaction.PaymentTransaction
    selectRelevantPaymentTransaction transactions =
      listToMaybe (filter (\txn -> canonicalizeText (show txn.status) == "charged") transactions)
        <|> listToMaybe transactions

    resolvePayerContext ::
      DSP.SubscriptionPurchase ->
      Flow (Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)
    resolvePayerContext subscription =
      case subscription.ownerType of
        DSP.DRIVER -> do
          mbDriver <- QPerson.findById (Id subscription.ownerId)
          driverMobile <- maybe (pure Nothing) (\driver -> decryptWithDefault driver.mobileNumber Nothing) mbDriver
          mbFleetAssoc <- case mbDriver of
            Just driver -> QFleetDriver.findByDriverId driver.id True
            Nothing -> pure Nothing
          pure
            ( Just "DCO",
              mkFullName <$> mbDriver,
              Just subscription.ownerId,
              driverMobile,
              mbDriver >>= (.email),
              mbFleetAssoc <&> (.fleetOwnerId)
            )
        DSP.FLEET_OWNER -> do
          mbFleetOwner <- QPerson.findById (Id subscription.ownerId)
          fleetOwnerMobile <- maybe (pure Nothing) (fmap (.mobileNumber) . SFleetContact.contactOf) mbFleetOwner
          pure
            ( Just "FO",
              mkFullName <$> mbFleetOwner,
              Just subscription.ownerId,
              fleetOwnerMobile,
              mbFleetOwner >>= (.email),
              Just subscription.ownerId
            )

    matchesFilters ::
      Maybe API.PaymentModeFilter ->
      Maybe API.PaymentStatusFilter ->
      Maybe API.PgGateway ->
      Maybe Text ->
      Maybe Text ->
      API.PaymentTransactionReportItem ->
      Bool
    matchesFilters mbModeFilter mbStatusFilter mbGwFilter mbRrnFilter mbGatewayTxnIdFilter item =
      and
        [ matchesPaymentModeFilter mbModeFilter item.paymentMode,
          matchesPaymentStatusFilter mbStatusFilter item.transactionStatus,
          matchesPgGatewayFilter mbGwFilter item.pgName,
          matchesRrnFilter mbRrnFilter item.rrn,
          matchesGatewayTransactionIdFilter mbGatewayTxnIdFilter item.gatewayTransactionId
        ]

    matchesPaymentModeFilter :: Maybe API.PaymentModeFilter -> Maybe Text -> Bool
    matchesPaymentModeFilter Nothing _ = True
    matchesPaymentModeFilter (Just modeFilter) mbActualValue =
      let expectedValues = case modeFilter of
            API.UPI -> ["upi"]
            API.Card -> ["card", "creditcard", "debitcard", "credit_card", "debit_card"]
            API.NetBanking -> ["netbanking", "nb"]
            API.Wallet -> ["wallet"]
       in maybe False (\actual -> canonicalizeText actual `elem` expectedValues) mbActualValue

    matchesPaymentStatusFilter :: Maybe API.PaymentStatusFilter -> Maybe Text -> Bool
    matchesPaymentStatusFilter Nothing _ = True
    matchesPaymentStatusFilter (Just statusFilter) mbActualValue =
      let expectedValue = case statusFilter of
            API.Success -> "charged"
            API.Failed -> "authentication_failed"
            API.Pending -> "new"
       in maybe False (\actual -> canonicalizeText actual == expectedValue || canonicalizeText actual == canonicalizeText (show statusFilter)) mbActualValue

    matchesPgGatewayFilter :: Maybe API.PgGateway -> Maybe Text -> Bool
    matchesPgGatewayFilter Nothing _ = True
    matchesPgGatewayFilter (Just gwFilter) mbActualValue =
      let expectedValue = case gwFilter of
            API.Juspay -> "juspay"
            API.BillDesk -> "billdesk"
            API.RazorPay -> "razorpay"
            API.CCAvenue -> "ccavenue"
       in maybe False ((== expectedValue) . canonicalizeText) mbActualValue

    matchesRrnFilter :: Maybe Text -> Maybe Text -> Bool
    matchesRrnFilter Nothing _ = True
    matchesRrnFilter (Just rrnFilter) mbActualValue = mbActualValue == Just rrnFilter

    matchesGatewayTransactionIdFilter :: Maybe Text -> Maybe Text -> Bool
    matchesGatewayTransactionIdFilter Nothing _ = True
    matchesGatewayTransactionIdFilter (Just gwTxnIdFilter) mbActualValue = mbActualValue == Just gwTxnIdFilter

    canonicalizeText :: Text -> Text
    canonicalizeText =
      T.filter (\char -> char /= ' ' && char /= '_' && char /= '-')
        . T.toLower
        . T.strip

    mkMaskedCardNumber :: Maybe Text -> Maybe Text -> Maybe Text
    mkMaskedCardNumber mbCardIsin mbLastFourDigits =
      case (mbCardIsin, mbLastFourDigits) of
        (Just cardIsin, Just lastFourDigits) -> Just $ cardIsin <> "XXXXXX" <> lastFourDigits
        _ -> Nothing

    mkFullName :: DP.Person -> Text
    mkFullName person = T.intercalate " " $ catMaybes [Just person.firstName, person.middleName, person.lastName]

mkEmptyWalletLedgerRes :: Maybe (Id Common.SubscriptionPurchase) -> API.WalletLedgerRes
mkEmptyWalletLedgerRes mbSubscriptionId =
  API.WalletLedgerRes
    { availableWalletBalance = Nothing,
      lockedWalletBalance = Nothing,
      lastWalletUpdatedAt = Nothing,
      totalItems = 0,
      ledgerEntries = [],
      expiryEntries = Nothing,
      creditEntries = Nothing,
      subscriptionId = mbSubscriptionId
    }

buildWalletLedgerItem :: Id Account.Account -> LedgerEntry.LedgerEntry -> API.WalletLedgerItem
buildWalletLedgerItem walletAccountId entry =
  let isCredit = entry.toAccountId == walletAccountId
      creditAmount = if isCredit then Just entry.amount else Just 0
      debitAmount = if not isCredit then Just entry.amount else Just 0
      openingBalance = if isCredit then entry.toStartingBalance else entry.fromStartingBalance
      closingBalance = if isCredit then entry.toEndingBalance else entry.fromEndingBalance
   in API.WalletLedgerItem
        { walletTxnId = Just entry.id.getId,
          walletTxnDate = Just entry.createdAt,
          sourceType = Just entry.referenceType,
          sourceReferenceId = Just entry.referenceId,
          creditAmount = creditAmount,
          debitAmount = debitAmount,
          openingBalance = openingBalance,
          closingBalance = closingBalance,
          subscriptionAllocations = entry.metadataV2 >>= (.subscriptionAllocations),
          reason = entry.metadataV2 >>= (.reason)
        }

mkWalletLedgerRes ::
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe UTCTime ->
  [API.WalletLedgerItem] ->
  Maybe [API.WalletLedgerItem] ->
  Maybe [API.WalletLedgerItem] ->
  Maybe (Id Common.SubscriptionPurchase) ->
  API.WalletLedgerRes
mkWalletLedgerRes availableWalletBalance lockedWalletBalance lastWalletUpdatedAt ledgerEntries mbExpiryEntries mbCreditEntries mbSubscriptionId = do
  let totalItems = length ledgerEntries + maybe 0 length mbExpiryEntries + maybe 0 length mbCreditEntries
  API.WalletLedgerRes
    { availableWalletBalance,
      lockedWalletBalance,
      lastWalletUpdatedAt,
      totalItems,
      ledgerEntries,
      expiryEntries = mbExpiryEntries,
      creditEntries = mbCreditEntries,
      subscriptionId = mbSubscriptionId
    }

-- | Get wallet ledger with filters.
-- API/spec order is: limit, offset, driverId, fleetOperatorId, from, to, sourceType.
getFinanceManagementFinanceWalletLedger ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe (Id Common.SubscriptionPurchase) ->
  Maybe Text ->
  Flow API.WalletLedgerRes
getFinanceManagementFinanceWalletLedger merchantShortId opCity mbLimit mbOffset mbDriverId mbFleetOperatorId mbConcernedIndividualId mbFrom mbTo mbSourceType Nothing mbAccountType = do
  ledgerAccountType <- parseLedgerAccountType mbAccountType
  getFinanceManagementFinanceWalletLedgerImpl merchantShortId opCity mbDriverId mbFleetOperatorId mbConcernedIndividualId mbFrom mbLimit mbOffset mbSourceType mbTo ledgerAccountType
getFinanceManagementFinanceWalletLedger merchantShortId opCity mbLimit mbOffset mbDriverId mbFleetOperatorId mbConcernedIndividualId mbFrom mbTo mbSourceType (Just subscriptionId) _ =
  getFinanceManagementSubscriptionWalletLedgerImpl merchantShortId opCity mbDriverId mbFleetOperatorId mbConcernedIndividualId mbFrom mbLimit mbOffset mbSourceType mbTo subscriptionId

data LedgerAccountType = LiabilityLedger | ControlLedger

parseLedgerAccountType :: Maybe Text -> Flow LedgerAccountType
parseLedgerAccountType = \case
  Nothing -> pure LiabilityLedger
  Just "LIABILITY" -> pure LiabilityLedger
  Just "CONTROL" -> pure ControlLedger
  Just other -> throwError $ InvalidRequest ("accountType must be LIABILITY or CONTROL, got " <> other)

getFinanceManagementFinanceWalletLedgerImpl ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe UTCTime ->
  LedgerAccountType ->
  Flow API.WalletLedgerRes
getFinanceManagementFinanceWalletLedgerImpl merchantShortId opCity mbDriverId mbFleetOperatorId mbConcernedIndividualId mbFrom mbLimit mbOffset mbSourceType mbTo ledgerAccountType = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  -- Resolve owner and optional concernedIndividualId filter (driver within a fleet).
  -- Backward compatibility: when driverId is present and concernedIndividualId is absent,
  -- keep DRIVER context even if fleetOperatorId is also passed.
  let (mbOwnerInfo, mbConcernedIndividualIdFilter) = case (mbDriverId, mbFleetOperatorId, mbConcernedIndividualId) of
        (Just driverId, _, Nothing) -> (Just (Account.DRIVER, driverId), Nothing)
        (Nothing, Just fleetOwnerId, Just cid) -> (Just (Account.FLEET_OWNER, fleetOwnerId), Just cid)
        (Just driverId, Just fleetOwnerId, Just cid)
          | driverId == cid -> (Just (Account.FLEET_OWNER, fleetOwnerId), Just cid)
          | otherwise -> (Nothing, Nothing)
        (Nothing, Just fleetOwnerId, Nothing) -> (Just (Account.FLEET_OWNER, fleetOwnerId), Nothing)
        (Just driverId, Nothing, Just _) -> (Just (Account.DRIVER, driverId), Nothing)
        _ -> (Nothing, Nothing)

  when
    ( isJust mbDriverId
        && isJust mbFleetOperatorId
        && isJust mbConcernedIndividualId
        && mbDriverId /= mbConcernedIndividualId
    )
    $ throwError $ InvalidRequest "driverId and concernedIndividualId must be same when used with fleetOperatorId"

  case mbOwnerInfo of
    Nothing -> pure $ mkEmptyWalletLedgerRes Nothing
    Just (counterpartyType, ownerId) -> do
      mbAccount <- case ledgerAccountType of
        LiabilityLedger -> WalletService.getWalletAccountByOwner counterpartyType ownerId
        ControlLedger -> WalletService.getControlAccountByOwner counterpartyType ownerId

      case mbAccount of
        Nothing -> pure $ mkEmptyWalletLedgerRes Nothing
        Just account -> do
          let availableBalance = account.balance

          -- Locked (post-cutoff) balance straight from the kernel breakdown: policy,
          -- cutoff and eligibility all resolve inside the kernel — this handler only
          -- asks for the number (TDS reimbursements count as redeemable straight away).
          mbLockedBalance <- case ledgerAccountType of
            LiabilityLedger -> Just . (.nonRedeemable) <$> FinanceBalance.getBalanceAmountsWith WalletService.alwaysRedeemableWalletRefs merchantOpCityId.getId account []
            ControlLedger -> pure Nothing

          -- Get last wallet update time from latest ledger entry
          mbLatestEntry <- LedgerService.getLatestEntryByAccount account.id
          let lastUpdated = mbLatestEntry <&> (.createdAt)

          -- Query ledger entries with filters. Ordering (createdAt DESC) and
          -- limit/offset are applied by the query, so the first page is the most
          -- recent activity — slicing here instead would return an arbitrary window.
          let mbReferenceTypes = (\st -> [st]) <$> mbSourceType
          filteredEntries <- LedgerService.findByAccountWithFiltersAndConcernedIndividual account.id mbFrom mbTo Nothing Nothing Nothing mbReferenceTypes mbConcernedIndividualIdFilter (Just limit) (Just offset)

          let ledgerItems = map (buildWalletLedgerItem account.id) filteredEntries

          pure $
            mkWalletLedgerRes
              (Just availableBalance)
              mbLockedBalance
              lastUpdated
              ledgerItems
              Nothing
              Nothing
              Nothing

getFinanceManagementSubscriptionWalletLedgerImpl ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe UTCTime ->
  Id Common.SubscriptionPurchase ->
  Flow API.WalletLedgerRes
getFinanceManagementSubscriptionWalletLedgerImpl merchantShortId opCity mbDriverId mbFleetOperatorId mbConcernedIndividualId mbFrom mbLimit mbOffset mbSourceType mbTo subscriptionId = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  subscription <- QSubscriptionPurchase.findByPrimaryKey (cast subscriptionId) >>= fromMaybeM (InvalidRequest "Subscription not found")
  when (subscription.merchantOperatingCityId /= merchantOpCityId) $
    throwError $ InvalidRequest "Subscription does not belong to this merchant operating city"
  when (isJust mbDriverId && subscription.ownerType == DSP.DRIVER && mbDriverId /= Just subscription.ownerId) $
    throwError $ InvalidRequest "driverId does not match subscription owner"
  when (isJust mbFleetOperatorId && subscription.ownerType == DSP.FLEET_OWNER && mbFleetOperatorId /= Just subscription.ownerId) $
    throwError $ InvalidRequest "fleetOperatorId does not match subscription owner"

  let counterpartyType = case subscription.ownerType of
        DSP.DRIVER -> FinancePrepaid.counterpartyDriver
        DSP.FLEET_OWNER -> FinancePrepaid.counterpartyFleetOwner
  prepaidScope <- FinancePrepaid.resolvePrepaidScope merchantOpCityId subscription.vehicleCategory
  mbAccount <- FinancePrepaid.getPrepaidAccountByOwner counterpartyType subscription.ownerId prepaidScope

  case mbAccount of
    Nothing -> pure $ mkEmptyWalletLedgerRes (Just subscriptionId)
    Just account -> do
      rideDebitEntries <-
        QRide.findSubscriptionRideDebitLedgerEntriesByJoin
          FinancePrepaid.prepaidRideDebitReferenceType
          subscription.id
          account.id
          mbFrom
          mbTo
          mbSourceType
          mbConcernedIndividualId
          limit
          offset
      expiryLedgerEntries <- LedgerService.getEntriesByReference FinancePrepaid.expiryCreditTransferReferenceType subscription.id.getId
      creditLedgerEntries <- LedgerService.getEntriesByReference FinancePrepaid.subscriptionCreditReferenceType subscription.id.getId
      let matchesLedgerFilters entry =
            and
              [ entry.fromAccountId == account.id || entry.toAccountId == account.id,
                maybe True (entry.timestamp >=) mbFrom,
                maybe True (entry.timestamp <=) mbTo,
                maybe True (\sourceType -> entry.referenceType == sourceType) mbSourceType,
                maybe True (\cid -> entry.concernedIndividualId == Just cid) mbConcernedIndividualId
              ]
          expiryFiltered = sortOn (Down . (.timestamp)) $ filter matchesLedgerFilters expiryLedgerEntries
          creditFiltered = sortOn (Down . (.timestamp)) $ filter matchesLedgerFilters creditLedgerEntries

      -- Get last wallet update time from latest ledger entry
      mbLatestEntry <- LedgerService.getLatestEntryByAccount account.id
      let lastUpdated = mbLatestEntry <&> (.createdAt)

      lockedBalance <- FinancePrepaid.getPrepaidPendingHoldByOwner counterpartyType subscription.ownerId prepaidScope
      let ledgerItems = map (buildWalletLedgerItem account.id) rideDebitEntries
          expiryItems = Just $ map (buildWalletLedgerItem account.id) expiryFiltered
          creditItems = Just $ map (buildWalletLedgerItem account.id) creditFiltered

      pure $
        mkWalletLedgerRes
          (Just account.balance)
          (Just lockedBalance)
          lastUpdated
          ledgerItems
          expiryItems
          creditItems
          (Just subscriptionId)

getFinanceManagementFinanceInvoicePdf ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe InvoiceType ->
  Maybe IssuedToType ->
  Maybe [IssuedToType] ->
  Maybe KET.Language ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text -> -- rideId
  Maybe FinanceInvoice.InvoiceStatus ->
  Maybe UTCTime ->
  Flow API.FinanceInvoicePdfResp
getFinanceManagementFinanceInvoicePdf merchantShortId opCity mbFleetOwnerOrDriverId mbFrom mbInvoiceId mbInvoiceNumber mbInvoiceType mbIssuedToType mbIssuedToTypes mbLanguage mbLimit mbOffset mbReferenceId mbStatus mbTo = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> merchant.id.getId <> ", city: " <> show opCity)

  let limit = mkPageLimit mbLimit
      offset = mkPageOffset mbOffset

  mbResolvedReferenceId <- forM mbReferenceId $ \referenceId -> maybe referenceId (.bookingId.getId) <$> QRide.findById (Id referenceId)
  invoicesAll <- fetchInvoicesByFilters merchantOpCity.id mbFleetOwnerOrDriverId mbFrom mbInvoiceId mbInvoiceNumber mbInvoiceType mbIssuedToType mbIssuedToTypes limit offset mbResolvedReferenceId mbStatus mbTo

  -- When no explicit status filter is sent, exclude Voided/Cancelled rows so
  -- the PDF endpoint never renders a dead invoice. Caller can request these
  -- explicitly via ?status=Voided / ?status=Cancelled.
  let invoices = case mbStatus of
        Just _ -> invoicesAll
        Nothing -> filter (\i -> i.status `Kernel.Prelude.notElem` [FinanceInvoice.Voided, FinanceInvoice.Cancelled]) invoicesAll

  when (null invoices) $
    throwError $ InvalidRequest "No invoices found for the given criteria"

  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  let lang = fromMaybe ENGLISH mbLanguage
      tz = DT.minutesToTimeZone (fromIntegral transporterConfig.timeDiffFromUtc `div` 60)
      tmplLogoUrl = transporterConfig.invoiceConfig >>= (.logoUrl) <&> showBaseUrl
      tmplSellerTradeName = transporterConfig.invoiceConfig >>= (.invoiceSellerTradeName)
      tmplAppName = transporterConfig.invoiceConfig >>= (.invoiceAppName)

  -- Per-invoice isolation: parseLineItems throws on legacy/unmigrated rows;
  -- skip those individually so one bad row doesn't kill the whole list response.
  results <- forM invoices $ \inv -> do
    res <- withTryCatch ("renderInvoice:" <> inv.invoiceNumber) $ do
      let items = parseLineItems inv.lineItems
      taxTxns <- QIndirectTax.findByInvoiceNumber (Just inv.invoiceNumber)
      -- Summarise across all ITT rows for the invoice; a single row only
      -- carries a scaled slice of cgst/sgst/igst and a per-component
      -- taxable_value after the invoice service's per-entry allocation.
      let mbTaxTxn = summariseInvoiceTaxTxns taxTxns
      (mbPayType, mbBrand, mbLast4) <- case inv.entityReferenceId of
        Just orderId -> do
          txns <- HQPaymentTransaction.findAllByOrderId (Id orderId)
          let mbTxn = Kernel.Prelude.listToMaybe txns
          pure (mbTxn >>= (.paymentMethodType), mbTxn >>= (.cardBrand), mbTxn >>= (.cardLastFourDigits))
        Nothing -> pure (Nothing, Nothing, Nothing)
      -- Live-fetch AggregatedCommission party metadata (Y-tunnus + merchant VAT).
      (mbRecipientBid, mbSellerBid, mbSellerVat) <- case inv.invoiceType of
        AggregatedCommission -> do
          mbRecipientBid' <- case inv.issuedToType of
            FLEET_OWNER -> do
              mbFleet <- QFOI.findByPrimaryKey (Id inv.issuedToId)
              pure $ mbFleet >>= (.businessLicenseNumberDec)
            _ -> pure Nothing
          mbMerchant <- CQM.findById (Id inv.merchantId)
          pure (mbRecipientBid', mbMerchant >>= (.businessId), mbMerchant >>= (.vatNumber))
        _ -> pure (Nothing, Nothing, Nothing)
      pure $ buildInvoicePdfData inv items mbTaxTxn mbPayType mbBrand mbLast4 mbRecipientBid mbSellerBid mbSellerVat
    case res of
      Right pdfData -> pure (Just pdfData)
      Left err -> do
        logError $ "Skipping invoice " <> inv.invoiceNumber <> " (render failed): " <> show err
        pure Nothing
  let pdfDatas = catMaybes results
  pdfDatasNE <-
    NE.nonEmpty pdfDatas
      & fromMaybeM (InvalidRequest "No invoices could be rendered (all failed)")

  -- Always render a single invoice PDF; never aggregate (have seperate handling for commission aggregation).
  -- If multiple invoices match the filters, the first (newest by issuedAt DESC) is rendered.
  let chosenPdfData = NE.head pdfDatasNE
      chosenInv = chosenPdfData.financeInvoice
  -- A language with no template of its own gets the whole PDF in English, labels included.
  mbTemplate <- CQIT.findByMerchantOpCityIdInvoiceTypeAndLanguage (Id chosenInv.merchantOperatingCityId) (Just chosenInv.invoiceType) lang Nothing
  let pdfLang = if isJust mbTemplate then lang else ENGLISH
  mbStoredPdf <- if pdfLang == ENGLISH then InvoiceDocument.getStoredInvoicePdfBase64 chosenInv else pure Nothing
  pdfBase64 <- case mbStoredPdf of
    Just storedPdf -> pure storedPdf
    Nothing -> do
      mbQrDataUri <- InvoiceDocument.mkInvoiceQrDataUri chosenInv
      renderLineItems <- RIFT.lineItemsForRender (Id chosenInv.merchantOperatingCityId) pdfLang chosenInv.invoiceType chosenPdfData.parsedLineItems
      let ctx =
            FRT.buildInvoiceContext
              FRT.BuildInvoiceContextInput
                { language = pdfLang,
                  logoUrl = tmplLogoUrl,
                  sellerTradeName = tmplSellerTradeName,
                  appName = tmplAppName,
                  invoice = chosenInv,
                  lineItems = renderLineItems,
                  mbTaxTxn = chosenPdfData.mbTaxTxn,
                  mbPaymentMode = chosenPdfData.mbPaymentMethodType,
                  mbCardBrand = chosenPdfData.mbCardBrand,
                  mbCardLastFour = chosenPdfData.mbCardLastFour,
                  mbRecipientBusinessId = chosenPdfData.mbRecipientBusinessId,
                  mbSellerBusinessId = chosenPdfData.mbSellerBusinessId,
                  mbSellerVatNumber = chosenPdfData.mbSellerVatNumber,
                  reverseCharge = transporterConfig.invoiceConfig >>= (.reverseCharge),
                  ecoName = transporterConfig.invoiceConfig >>= (.ecoName),
                  ecoAddress = transporterConfig.invoiceConfig >>= (.ecoAddress),
                  ecoGstin = transporterConfig.invoiceConfig >>= (.ecoGstin),
                  hsnSacCode = transporterConfig.invoiceConfig >>= (.hsnSacCode),
                  categoryOfServices = transporterConfig.invoiceConfig >>= (.categoryOfServices),
                  signatureImageUrl = transporterConfig.invoiceConfig >>= (.signatureImageUrl) <&> showBaseUrl,
                  cityState = transporterConfig.invoiceConfig >>= (.cityState),
                  qrImageDataUri = mbQrDataUri
                }
      html <- RIFT.renderHtml (Id chosenInv.merchantOperatingCityId) (Just chosenInv.invoiceType) pdfLang tz ctx
      generateFinanceInvoicePdf chosenInv.invoiceNumber html

  pure $
    API.FinanceInvoicePdfResp
      { pdfBase64 = pdfBase64,
        invoiceNumber = chosenInv.invoiceNumber
      }

-- | Resolve a short-lived presigned S3 GET URL for a single invoice's PDF, keyed by
--   invoice id. Verifies the invoice belongs to the caller's merchant before handing
--   back a link. When the merchant opted into PDF storage and the object is not yet
--   materialised, it is rendered + stored on demand (write-through) so later calls are
--   cheap presigns. @pdfUrl@ is Nothing when storage is disabled (fall back to the
--   base64 /finance/invoice/pdf endpoint).
getFinanceManagementFinanceInvoicePdfUrl ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Flow API.FinanceInvoicePdfUrlResp
getFinanceManagementFinanceInvoicePdfUrl merchantShortId opCity invoiceId = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  inv <- QFinanceInvoice.findById (Id invoiceId) >>= fromMaybeM (InvalidRequest $ "Invoice not found: " <> invoiceId)
  unless (inv.merchantId == merchant.id.getId && inv.merchantOperatingCityId == merchantOpCityId.getId) $ throwError AccessDenied
  mbPdfUrl <- InvoiceDocument.getInvoicePdfPresignedUrl InvoiceDocument.interactivePresignTtl (Id invoiceId)
  pure $ API.FinanceInvoicePdfUrlResp {invoiceId = invoiceId, pdfUrl = mbPdfUrl}

getFinanceManagementFinanceSapJournals ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe SJE.JournalEntryStatus ->
  Maybe SJE.TransactionType ->
  Flow API.SapJournalListRes
getFinanceManagementFinanceSapJournals merchantShortId opCity mbBatchId mbBelnr mbDateFrom mbDateTo mbDescription mbGlNumber mbLimit mbOffset mbStatus mbTransactionType = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let limitVal = mkPageLimit mbLimit
  entries <- QSapJournalEntryBPP.findByMerchantIdWithFilters merchant.id.getId merchantOpCityId.getId mbDateFrom mbDateTo mbTransactionType mbStatus mbBatchId mbBelnr mbGlNumber mbDescription (Just limitVal) mbOffset
  let totalItems = length entries
      summary = Dashboard.Common.Summary {totalCount = totalItems, count = totalItems}
      journals = map toSapJournalItem entries
  pure API.SapJournalListRes {journals, summary}

getFinanceManagementFinanceSapJournalsTransactions ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Text ->
  SJE.TransactionType ->
  Flow API.SapJournalTransactionsRes
getFinanceManagementFinanceSapJournalsTransactions merchantShortId opCity mbDescription mbLimit mbOffset mbSubscriptionId batchId transactionType = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  journalEntry <- listToMaybe <$> QSJE.findByBatchId batchId >>= fromMaybeM (InvalidRequest $ "No SAP journal entry found for batchId: " <> batchId)
  when (journalEntry.status == SJE.FAILED) $
    throwError $ InvalidRequest "Cannot show transactions for failed SAP jobs"
  entries <-
    QJournalEntryTransaction.findByMerchantIdWithFilters
      merchant.id.getId
      merchantOpCityId.getId
      transactionType
      mbSubscriptionId
      batchId
      mbDescription
      mbLimit
      mbOffset
  let items = map toTransactionItem entries
  pure API.SapJournalTransactionsRes {total = length items, transactions = items}
  where
    toTransactionItem entry =
      API.SapJournalTransactionItem
        { debitAmount = entry.debitAmount,
          creditAmount = entry.creditAmount,
          currency = show entry.currency,
          description = entry.description,
          referenceId = entry.referenceId,
          referenceType = entry.referenceType,
          creationDate = entry.createdAt,
          createdBy = show entry.createdBy
        }

toSapJournalItem :: SJE.SapJournalEntry -> API.SapJournalItem
toSapJournalItem entry =
  API.SapJournalItem
    { id = entry.id.getId,
      belnr = entry.belnr,
      batchId = entry.batchId,
      blart = entry.blart,
      transactionType = show entry.transactionType,
      description = entry.description,
      budat = entry.budat,
      bldat = entry.bldat,
      gjahr = entry.gjahr,
      totalDebitAmount = entry.totalDebitAmount,
      totalCreditAmount = entry.totalCreditAmount,
      currency = show entry.currency,
      transactionCount = entry.transactionCount,
      glNumber = entry.glNumber,
      glName = entry.glName,
      sapMessage = entry.sapMessage,
      status = show entry.status,
      bapId = entry.bapId,
      bapName = entry.bapName,
      merchantId = entry.merchantId,
      merchantOperatingCityId = entry.merchantOperatingCityId,
      createdAt = entry.createdAt,
      updatedAt = entry.updatedAt
    }

postFinanceManagementTdsReimbursementRequestSubmit ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  API.TdsReimbursementRequestSubmitReq ->
  Flow API.TdsReimbursementRequestSubmitRes
postFinanceManagementTdsReimbursementRequestSubmit merchantShortId opCity requestorId req = do
  let lockKey = "tdsReimbursementSubmitLock:" <> requestorId
  Redis.withWaitAndLockRedis lockKey 60 50000 $ do
    (tdsRequest, mappingRows) <- buildTdsReimbursementRequest merchantShortId opCity requestorId req
    QTdsReq.create tdsRequest
    mapM_ QTdsMap.create mappingRows
    pure API.TdsReimbursementRequestSubmitRes {requestId = cast tdsRequest.id, status = API.TDS_PENDING}

postFinanceManagementTdsReimbursementRequestPreview ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  API.TdsReimbursementRequestSubmitReq ->
  Flow API.TdsReimbursementRequestPreviewRes
postFinanceManagementTdsReimbursementRequestPreview merchantShortId opCity requestorId req = do
  (_, mappingRows) <- buildTdsReimbursementRequest merchantShortId opCity requestorId req
  API.TdsReimbursementRequestPreviewRes <$> buildStatusInvoiceLines mappingRows

buildTdsReimbursementRequest ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  API.TdsReimbursementRequestSubmitReq ->
  Flow (DTdsReq.FinanceTdsReimbursementRequest, [DTdsMap.FinanceTdsReimbursementInvoiceMapping])
buildTdsReimbursementRequest merchantShortId opCity requestorId req = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let fleetOwnerId = Id requestorId :: Id DP.Person
  validateBusinessFleetOwner merchant merchantOpCityId requestorId "submit TDS reimbursement requests"

  (assessmentYear, fyStartYear) <- DTdsReqExtra.mkAssessmentYearWithFyStartYear req.assessmentYear
  let quarter = castTdsReimbursementQuarter req.quarter

  requestsForPeriod <- QTdsReq.findAllByFleetOwnerIdQuarterAndAssessmentYear requestorId quarter assessmentYear merchantOpCityId.getId
  let hasActiveDuplicate = any (\r -> r.status `elem` [DTdsReq.PENDING, DTdsReq.APPROVED]) requestsForPeriod
  when hasActiveDuplicate $
    throwError (InvalidRequest "A PENDING or APPROVED TDS reimbursement request already exists for this quarter and assessment year")

  when (null req.invoiceLines) $
    throwError (InvalidRequest "At least one invoice line is required")

  -- The same invoice must not appear twice, otherwise its TDS is counted more than once
  -- towards the certificate total. The (request_id, invoice_id) unique index would also
  -- reject this, but only as an opaque constraint violation at insert time.
  let requestedInvoiceIds = map ((.getId) . (.invoiceId)) req.invoiceLines
      duplicateInvoiceIds = nub $ filter (\i -> length (filter (== i) requestedInvoiceIds) > 1) requestedInvoiceIds
  unless (null duplicateInvoiceIds) $
    throwError (InvalidRequest $ "Duplicate invoice lines for: " <> T.intercalate ", " duplicateInvoiceIds)

  let (periodStart, periodEnd) = quarterDateRange fyStartYear quarter

  let roundingTolerance = 1 :: HighPrecMoney

  invoices <- QFinanceInvoiceExtra.findByIds (map (.invoiceId) req.invoiceLines)
  let invoiceById = HM.fromList [(invoice.id.getId, invoice) | invoice <- invoices]
  invoicesWithLines <- forM req.invoiceLines $ \line -> do
    invoice <- fromMaybeM (InvalidRequest $ "Invoice not found: " <> line.invoiceId.getId) (HM.lookup line.invoiceId.getId invoiceById)
    unless (invoice.issuedToId == requestorId) $
      throwError (InvalidRequest $ "Invoice " <> line.invoiceId.getId <> " does not belong to this fleet owner")
    unless (invoice.issuedAt >= periodStart && invoice.issuedAt < periodEnd) $
      throwError (InvalidRequest $ "Invoice " <> line.invoiceId.getId <> " does not fall within " <> show quarter <> " of assessment year " <> req.assessmentYear)
    pure (line, invoice)

  -- Block invoices already on PENDING/APPROVED mappings or with DirectTax Reimbursed.
  TdsReimbursement.assertInvoicesNotAlreadyClaimedForTdsReimbursement Nothing (snd <$> invoicesWithLines)

  forM_ invoicesWithLines $ \(line, invoice) -> do
    indirectTaxTxns <- QIndirectTax.findByInvoiceNumber (Just invoice.invoiceNumber)
    -- Invoice-level taxable base is the SUM of ITT rows' taxable_values (each
    -- row now stores per-component base; summing recovers the invoice's taxed
    -- subtotal). Single-entry invoices also work — the sum is just one row.
    let invoiceTaxableFromItt = Kernel.Prelude.sum $ map (.taxableValue) indirectTaxTxns
    unless (null indirectTaxTxns || abs (invoice.subtotal - invoiceTaxableFromItt) <= roundingTolerance) $
      throwError
        ( InvalidRequest $
            "Base value mismatch for invoice " <> line.invoiceId.getId <> ": invoice subtotal ("
              <> show invoice.subtotal
              <> ") does not match sum of indirect tax taxable values ("
              <> show invoiceTaxableFromItt
              <> ")"
        )

    let expectedTdsAmount = invoice.subtotal * realToFrac req.tdsRate / 100
    when (abs (line.tdsAmount - expectedTdsAmount) > roundingTolerance) $
      throwError
        ( InvalidRequest $
            "TDS amount (" <> show line.tdsAmount <> ") for invoice " <> line.invoiceId.getId
              <> " does not match "
              <> show req.tdsRate
              <> "% of its taxable value "
              <> show invoice.subtotal
              <> " (expected "
              <> show expectedTdsAmount
              <> ")"
        )

  let sumTdsAmount = sum $ map ((.tdsAmount) . fst) invoicesWithLines
  when (abs (sumTdsAmount - req.certAmount) > roundingTolerance) $
    throwError (InvalidRequest $ "Sum of invoice TDS amounts (" <> show sumTdsAmount <> ") does not match certificate amount (" <> show req.certAmount <> ")")

  document <- QImage.findById (cast req.documentId) >>= fromMaybeM (InvalidRequest $ "Document image not found: " <> req.documentId.getId)
  unless (document.personId == fleetOwnerId) $
    throwError (InvalidRequest $ "Document " <> req.documentId.getId <> " does not belong to this fleet owner")

  requestId <- generateGUID
  now <- getCurrentTime

  -- Each line's TDS is rounded on its own, so the lines can add up to slightly more or less than the
  -- certificate. The certificate is what was deposited with the government, so the stored lines (and
  -- the credit later posted from them) are made to add up to it exactly.
  let allocatedTdsAmounts = allocateTdsToCertificate req.certAmount (map ((.tdsAmount) . fst) invoicesWithLines)
  mappingRows <- forM (zip invoicesWithLines allocatedTdsAmounts) $ \((line, invoice), allocatedTdsAmount) -> do
    revenueRecognised <- getInvoiceRecognizedRevenueForTds invoice
    let tdsCreditReceivable = computeTdsCreditReceivable allocatedTdsAmount revenueRecognised invoice.subtotal
    mappingId <- generateGUID
    pure
      DTdsMap.FinanceTdsReimbursementInvoiceMapping
        { id = mappingId,
          requestId = requestId,
          invoiceId = line.invoiceId,
          revenueRecognisedSnapshot = revenueRecognised,
          tdsAmount = allocatedTdsAmount,
          tdsCreditReceivable = tdsCreditReceivable,
          createdAt = now
        }

  let tdsRequest =
        DTdsReq.FinanceTdsReimbursementRequest
          { id = requestId,
            merchantId = merchant.id.getId,
            merchantOperatingCityId = merchantOpCityId.getId,
            fleetOwnerId = requestorId,
            tanNumber = req.tanNumber,
            certNumber = req.certNumber,
            quarter = quarter,
            assessmentYear = assessmentYear,
            tdsSection = Just req.tdsSection,
            certAmount = req.certAmount,
            tdsRate = req.tdsRate,
            documentId = cast req.documentId,
            status = DTdsReq.PENDING,
            rejectionReason = Nothing,
            adminMakerId = Nothing,
            adminMakerName = Nothing,
            adminCheckerId = Nothing,
            adminCheckerName = Nothing,
            createdAt = now,
            updatedAt = now
          }

  pure (tdsRequest, mappingRows)

castTdsReimbursementQuarter :: API.TdsReimbursementQuarter -> DTdsReq.Quarter
castTdsReimbursementQuarter API.Q1 = DTdsReq.Q1
castTdsReimbursementQuarter API.Q2 = DTdsReq.Q2
castTdsReimbursementQuarter API.Q3 = DTdsReq.Q3
castTdsReimbursementQuarter API.Q4 = DTdsReq.Q4

quarterDateRange :: Integer -> DTdsReq.Quarter -> (UTCTime, UTCTime)
quarterDateRange fyStartYear quarter =
  let mkDay y m d = UTCTime (DT.fromGregorian y m d) 0
   in case quarter of
        DTdsReq.Q1 -> (mkDay fyStartYear 4 1, mkDay fyStartYear 7 1)
        DTdsReq.Q2 -> (mkDay fyStartYear 7 1, mkDay fyStartYear 10 1)
        DTdsReq.Q3 -> (mkDay fyStartYear 10 1, mkDay (fyStartYear + 1) 1 1)
        DTdsReq.Q4 -> (mkDay (fyStartYear + 1) 1 1, mkDay (fyStartYear + 1) 4 1)

getInvoiceRecognizedRevenueForTds :: FinanceInvoice.Invoice -> Flow HighPrecMoney
getInvoiceRecognizedRevenueForTds invoice = case invoice.invoiceType of
  SubscriptionPurchase -> do
    ledgerLinks <- QInvoiceLedgerLink.findByInvoice invoice.id
    ledgerEntries <- mapM (QLedgerEntry.findById . (.ledgerEntryId)) ledgerLinks
    let subscriptionIds = [entry.referenceId | Just entry <- ledgerEntries, entry.referenceType == "SubscriptionPurchase"]
    subIdText <-
      fromMaybeM (InvalidRequest $ "No subscription linked to invoice " <> invoice.id.getId) $
        listToMaybe subscriptionIds
    let subId = Id subIdText
    subscription <-
      QSubscriptionPurchase.findByPrimaryKey subId
        >>= fromMaybeM (InvalidRequest $ "Subscription " <> subId.getId <> " not found for invoice " <> invoice.id.getId)
    case subscription.status of
      DSP.ACTIVE -> calculateRevenueRecognized subId
      DSP.EXHAUSTED -> pure invoice.subtotal
      DSP.EXPIRED -> pure invoice.subtotal
      otherStatus -> throwError $ InvalidRequest $ "Subscription " <> subId.getId <> " is " <> show otherStatus <> ", not eligible for TDS reimbursement"
  otherType -> throwError $ InvalidRequest $ "Invoice " <> invoice.id.getId <> " is of type " <> show otherType <> "; TDS reimbursement only supports SubscriptionPurchase invoices"

-- | Moves the difference between the certificate amount and the sum of the line amounts onto the
--   largest line (the first one on a tie), so the lines add up to the certificate exactly.
--   The fleet portal's review step shows the same allocation (allocateTdsToCertificate in tds-reimbursement/calc.ts).
allocateTdsToCertificate :: HighPrecMoney -> [HighPrecMoney] -> [HighPrecMoney]
allocateTdsToCertificate certificateAmount lineAmounts =
  case nonEmpty (zip [0 :: Int ..] lineAmounts) of
    Nothing -> lineAmounts
    Just indexedAmounts ->
      let largestPosition = fst $ maximumBy (comparing (\(position, lineAmount) -> (lineAmount, Down position))) indexedAmounts
          roundingDifference = certificateAmount - sum lineAmounts
       in zipWith (\position lineAmount -> if position == largestPosition then lineAmount + roundingDifference else lineAmount) [0 ..] lineAmounts

computeTdsCreditReceivable :: HighPrecMoney -> HighPrecMoney -> HighPrecMoney -> HighPrecMoney
computeTdsCreditReceivable tdsAmount revenueRecognised invoiceSubtotal =
  tdsAmount * recognizedFraction
  where
    recognizedFraction
      | invoiceSubtotal <= 0 = 1
      | otherwise = min 1 (max 0 (revenueRecognised / invoiceSubtotal))

castTdsReimbursementRequestStatus :: DTdsReq.FinanceTdsReimbursementRequestStatus -> API.TdsReimbursementStatus
castTdsReimbursementRequestStatus DTdsReq.PENDING = API.TDS_PENDING
castTdsReimbursementRequestStatus DTdsReq.APPROVED = API.TDS_APPROVED
castTdsReimbursementRequestStatus DTdsReq.REJECTED = API.TDS_REJECTED

getFinanceManagementTdsReimbursementStatus ::
  ShortId DM.Merchant ->
  Context.City ->
  API.TdsReimbursementQuarter ->
  Text ->
  Text ->
  Flow API.TdsReimbursementStatusRes
getFinanceManagementTdsReimbursementStatus merchantShortId opCity apiQuarter assessmentYearText requestorId = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  validateBusinessFleetOwner merchant merchantOpCityId requestorId "view TDS reimbursement status"

  assessmentYear <- DTdsReqExtra.mkAssessmentYear assessmentYearText
  let quarter = castTdsReimbursementQuarter apiQuarter

  -- A rejected request can be resubmitted for the same period, so more than one row can match;
  -- the most recently submitted one is the one that reflects the current state.
  requestsForPeriod <- QTdsReq.findAllByFleetOwnerIdQuarterAndAssessmentYear requestorId quarter assessmentYear merchantOpCityId.getId
  let mbRequest = listToMaybe $ sortOn (Down . (.createdAt)) requestsForPeriod

  case mbRequest of
    Nothing ->
      pure
        API.TdsReimbursementStatusRes
          { status = Nothing,
            requestId = Nothing,
            tanNumber = Nothing,
            certNumber = Nothing,
            certAmount = Nothing,
            tdsRate = Nothing,
            tdsSection = Nothing,
            documentId = Nothing,
            rejectionReason = Nothing,
            submittedAt = Nothing,
            approvedAt = Nothing,
            creditedAmount = Nothing,
            ledgerEntryId = Nothing,
            invoiceLines = [],
            totalTdsAmount = 0
          }
    Just request -> do
      mappings <- QTdsMap.findAllByRequestId request.id
      invoiceLines <- buildStatusInvoiceLines mappings
      mbPostedAdjustment <- findPostedTdsAdjustment request
      let totalTdsAmount = sum $ map (.tdsAmount) mappings
      pure
        API.TdsReimbursementStatusRes
          { status = Just (castTdsReimbursementRequestStatus request.status),
            requestId = Just (cast request.id),
            tanNumber = Just request.tanNumber,
            certNumber = Just request.certNumber,
            certAmount = Just request.certAmount,
            tdsRate = Just request.tdsRate,
            tdsSection = request.tdsSection,
            documentId = Just (cast request.documentId),
            rejectionReason = request.rejectionReason,
            submittedAt = Just request.createdAt,
            approvedAt = mbPostedAdjustment >>= (.postedAt),
            creditedAmount = (.amount) <$> mbPostedAdjustment,
            ledgerEntryId = (.getId) <$> (mbPostedAdjustment >>= (.ledgerEntryId)),
            invoiceLines = invoiceLines,
            totalTdsAmount = totalTdsAmount
          }

-- | Every request the fleet owner has submitted, newest first. Unlike the status API this
-- keeps rejected requests that were later resubmitted for the same period.
-- Not paginated: a fleet owner can hold only one PENDING or APPROVED request per quarter and
-- assessment year (checked on submit and by the partial unique index from 0857). Rejected requests
-- aren't capped, but each one is an admin rejecting a PENDING request, so they stay few.
getFinanceManagementTdsReimbursementHistory ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Flow API.TdsReimbursementHistoryRes
getFinanceManagementTdsReimbursementHistory merchantShortId opCity requestorId = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  validateBusinessFleetOwner merchant merchantOpCityId requestorId "view TDS reimbursement history"

  requests <- sortOn (Down . (.createdAt)) <$> QTdsReq.findAllByFleetOwnerIdAndMerchantOperatingCityId requestorId merchantOpCityId.getId
  -- Invoice lines for all requests are loaded together, so the number of lookups doesn't grow with the history.
  mappings <- if null requests then pure [] else QTdsMap.findAllByRequestIds (map (.id) requests)
  linesByMapping <- buildInvoiceLinesByMapping mappings
  -- A missing invoice is skipped rather than failing the response, so one bad record doesn't hide the whole history.
  forM_ linesByMapping $ \(mapping, mbLine) ->
    when (isNothing mbLine) $
      logError $ "Invoice " <> mapping.invoiceId.getId <> " of TDS reimbursement request " <> mapping.requestId.getId <> " not found, leaving it out of the history"
  let linesByRequestId = HM.fromListWith (flip (<>)) [(mapping.requestId.getId, [(mapping, mbLine)]) | (mapping, mbLine) <- linesByMapping]
  items <- forM requests $ \request -> do
    mbPostedAdjustment <- findPostedTdsAdjustment request
    pure $ mkTdsHistoryItem request mbPostedAdjustment (HM.findWithDefault [] request.id.getId linesByRequestId)
  pure API.TdsReimbursementHistoryRes {requests = items}

findPostedTdsAdjustment :: DTdsReq.FinanceTdsReimbursementRequest -> Flow (Maybe DLAR.LedgerAdjustmentRequest)
findPostedTdsAdjustment request
  | request.status == DTdsReq.APPROVED = QLedgerAdjustmentRequest.findByReferenceIdAndStatuses (Just request.id.getId) [DLAR.POSTED]
  | otherwise = pure Nothing

mkTdsHistoryItem ::
  DTdsReq.FinanceTdsReimbursementRequest ->
  Maybe DLAR.LedgerAdjustmentRequest ->
  [(DTdsMap.FinanceTdsReimbursementInvoiceMapping, Maybe API.TdsReimbursementStatusInvoiceLine)] ->
  API.TdsReimbursementHistoryItem
mkTdsHistoryItem request mbPostedAdjustment requestLines =
  let DTdsReq.AssessmentYear assessmentYearText = request.assessmentYear
   in API.TdsReimbursementHistoryItem
        { requestId = cast request.id,
          quarter = castDomainQuarterToTds request.quarter,
          assessmentYear = assessmentYearText,
          status = castTdsReimbursementRequestStatus request.status,
          tanNumber = request.tanNumber,
          certNumber = request.certNumber,
          certAmount = request.certAmount,
          tdsRate = request.tdsRate,
          tdsSection = request.tdsSection,
          documentId = cast request.documentId,
          rejectionReason = request.rejectionReason,
          submittedAt = request.createdAt,
          approvedAt = mbPostedAdjustment >>= (.postedAt),
          creditedAmount = (.amount) <$> mbPostedAdjustment,
          ledgerEntryId = (.getId) <$> (mbPostedAdjustment >>= (.ledgerEntryId)),
          invoiceLines = mapMaybe snd requestLines,
          totalTdsAmount = sum $ map ((.tdsAmount) . fst) requestLines
        }

-- | The requestor must be a business fleet owner of this merchant and city.
validateBusinessFleetOwner :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Text -> Flow ()
validateBusinessFleetOwner merchant merchantOpCityId requestorId action = do
  fleetOwner <- QPerson.findById (Id requestorId :: Id DP.Person) >>= fromMaybeM (PersonDoesNotExist requestorId)
  unless (fleetOwner.merchantId == merchant.id && fleetOwner.merchantOperatingCityId == merchantOpCityId) $
    throwError (PersonDoesNotExist requestorId)
  unless (fleetOwner.role == DP.FLEET_BUSINESS) $
    throwError (InvalidRequest $ "Only business fleet owners can " <> action)

buildStatusInvoiceLines :: [DTdsMap.FinanceTdsReimbursementInvoiceMapping] -> Flow [API.TdsReimbursementStatusInvoiceLine]
buildStatusInvoiceLines mappings = do
  linesByMapping <- buildInvoiceLinesByMapping mappings
  forM linesByMapping $ \(mapping, mbLine) ->
    mbLine & fromMaybeM (InvalidRequest $ "Invoice not found: " <> mapping.invoiceId.getId)

-- | Each mapping with its invoice line, or Nothing when the invoice can't be found,
-- so the caller decides whether a missing invoice is an error.
buildInvoiceLinesByMapping ::
  [DTdsMap.FinanceTdsReimbursementInvoiceMapping] ->
  Flow [(DTdsMap.FinanceTdsReimbursementInvoiceMapping, Maybe API.TdsReimbursementStatusInvoiceLine)]
buildInvoiceLinesByMapping mappings = do
  invoices <- QFinanceInvoiceExtra.findByIds (map (.invoiceId) mappings)
  let invoiceById = HM.fromList [(invoice.id.getId, invoice) | invoice <- invoices]
  indirectTaxTxns <- QIndirectTaxExtra.findByInvoiceNumbers (map (.invoiceNumber) invoices)
  -- Group all ITT rows by invoice_number, then summarise each group into one
  -- invoice-level synthesised row — each real row now stores only a scaled
  -- slice of cgst/sgst/igst and a per-component taxable_value.
  let txnsByInvoiceNumber =
        HM.fromListWith (<>) [(invoiceNumber, [txn]) | txn <- indirectTaxTxns, Just invoiceNumber <- [txn.invoiceNumber]]
      indirectTaxByInvoiceNumber =
        HM.mapMaybe summariseInvoiceTaxTxns txnsByInvoiceNumber
  forM mappings $ \mapping -> do
    mbLine <- forM (HM.lookup mapping.invoiceId.getId invoiceById) $ \invoice -> do
      (baseValue, gst) <- case HM.lookup invoice.invoiceNumber indirectTaxByInvoiceNumber of
        Just txn -> pure (Just txn.taxableValue, Just txn.totalGstAmount)
        Nothing -> do
          logWarning $ "No indirect tax transaction found for invoice " <> invoice.invoiceNumber
          pure (Nothing, Nothing)

      pure
        API.TdsReimbursementStatusInvoiceLine
          { invoiceId = mapping.invoiceId,
            invoiceNumber = invoice.invoiceNumber,
            invoiceDate = utctDay invoice.issuedAt,
            baseValue = baseValue,
            gst = gst,
            invoiceValue = invoice.totalAmount,
            tdsAmount = mapping.tdsAmount,
            revenueRecognisedSnapshot = mapping.revenueRecognisedSnapshot,
            tdsCreditReceivable = mapping.tdsCreditReceivable,
            deferment = mapping.tdsAmount - mapping.tdsCreditReceivable
          }
    pure (mapping, mbLine)

castDomainQuarterToTds :: DTdsReq.Quarter -> API.TdsReimbursementQuarter
castDomainQuarterToTds DTdsReq.Q1 = API.Q1
castDomainQuarterToTds DTdsReq.Q2 = API.Q2
castDomainQuarterToTds DTdsReq.Q3 = API.Q3
castDomainQuarterToTds DTdsReq.Q4 = API.Q4

castTdsReimbursementStatusToDomain :: API.TdsReimbursementStatus -> DTdsReq.FinanceTdsReimbursementRequestStatus
castTdsReimbursementStatusToDomain API.TDS_PENDING = DTdsReq.PENDING
castTdsReimbursementStatusToDomain API.TDS_APPROVED = DTdsReq.APPROVED
castTdsReimbursementStatusToDomain API.TDS_REJECTED = DTdsReq.REJECTED

getFinanceManagementTdsReimbursementList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe API.TdsReimbursementQuarter ->
  Maybe Text ->
  Maybe Bool ->
  Maybe API.TdsReimbursementStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Text ->
  Flow API.TdsReimbursementListRes
getFinanceManagementTdsReimbursementList merchantShortId opCity mbLimit mbOffset mbFleetOwnerId mbTan mbQuarter mbAssessmentYear mbExcludeCurrentAdminMaker mbStatus mbFrom mbTo requestorId = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  mbAssessmentYearTyped <- traverse DTdsReqExtra.mkAssessmentYear mbAssessmentYear
  let mbQuarterTyped = castTdsReimbursementQuarter <$> mbQuarter
      mbStatusTyped = castTdsReimbursementStatusToDomain <$> mbStatus

  let mbExcludeAdminMakerId = if mbExcludeCurrentAdminMaker == Just True then Just requestorId else Nothing

  requests <-
    QTdsReqExtra.findAllByMerchantOpCityIdWithFilters
      merchantOpCityId.getId
      mbFleetOwnerId
      mbTan
      mbQuarterTyped
      mbAssessmentYearTyped
      mbStatusTyped
      mbFrom
      mbTo
      mbExcludeAdminMakerId
      mbLimit
      mbOffset

  items <- mapM buildTdsReimbursementListItem requests
  let totalItems = length items
      summary = Dashboard.Common.Summary {totalCount = totalItems, count = totalItems}

  pure API.TdsReimbursementListRes {totalItems, summary, tdsReimbursementRequests = items}

buildTdsReimbursementListItem :: DTdsReq.FinanceTdsReimbursementRequest -> Flow API.TdsReimbursementListItem
buildTdsReimbursementListItem request = do
  mbFleetOwner <- QPerson.findById (Id request.fleetOwnerId)
  let fleetOwnerName = mbFleetOwner <&> \p -> T.intercalate " " $ catMaybes [Just p.firstName, p.middleName, p.lastName]
      DTdsReq.AssessmentYear assessmentYearText = request.assessmentYear
  mappings <- QTdsMap.findAllByRequestId request.id
  pure
    API.TdsReimbursementListItem
      { requestId = cast request.id,
        fleetOwnerId = request.fleetOwnerId,
        fleetOwnerName = fleetOwnerName,
        adminMakerId = Id @Dashboard.Common.Person <$> request.adminMakerId,
        adminCheckerId = Id @Dashboard.Common.Person <$> request.adminCheckerId,
        adminMakerName = request.adminMakerName,
        adminCheckerName = request.adminCheckerName,
        tanNumber = request.tanNumber,
        certNumber = request.certNumber,
        quarter = castDomainQuarterToTds request.quarter,
        assessmentYear = assessmentYearText,
        tdsSection = request.tdsSection,
        certAmount = request.certAmount,
        status = castTdsReimbursementRequestStatus request.status,
        invoiceCount = length mappings,
        submittedAt = request.createdAt
      }

getFinanceManagementTdsReimbursement ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Dashboard.Common.FinanceTdsReimbursementRequest ->
  Flow API.TdsReimbursementDetailRes
getFinanceManagementTdsReimbursement merchantShortId opCity requestId = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  request <-
    QTdsReq.findByPrimaryKey (cast requestId)
      >>= fromMaybeM (InvalidRequest $ "TDS reimbursement request not found: " <> requestId.getId)
  unless (request.merchantOperatingCityId == merchantOpCityId.getId) $
    throwError (InvalidRequest $ "TDS reimbursement request not found: " <> requestId.getId)

  mbFleetOwner <- QPerson.findById (Id request.fleetOwnerId)
  let fleetOwnerName = mbFleetOwner <&> \p -> T.intercalate " " $ catMaybes [Just p.firstName, p.middleName, p.lastName]
      DTdsReq.AssessmentYear assessmentYearText = request.assessmentYear

  mappings <- QTdsMap.findAllByRequestId request.id
  invoiceLines <- buildStatusInvoiceLines mappings
  let totalTdsAmount = sum $ map (.tdsAmount) mappings

  pure
    API.TdsReimbursementDetailRes
      { requestId = cast request.id,
        fleetOwnerId = request.fleetOwnerId,
        fleetOwnerName = fleetOwnerName,
        tanNumber = request.tanNumber,
        certNumber = request.certNumber,
        quarter = castDomainQuarterToTds request.quarter,
        assessmentYear = assessmentYearText,
        certAmount = request.certAmount,
        tdsRate = request.tdsRate,
        tdsSection = request.tdsSection,
        documentId = cast request.documentId,
        status = castTdsReimbursementRequestStatus request.status,
        rejectionReason = request.rejectionReason,
        submittedAt = request.createdAt,
        invoiceLines = invoiceLines,
        totalTdsAmount = totalTdsAmount
      }

-- | Reject a PENDING TDS reimbursement request. Restricted to admins holding the
-- finance.tds_reimbursement.write capability (see FinanceManagement.yaml migrate block);
-- the caller must always supply a rejectionReason.
postFinanceManagementTdsReimbursementReject ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Dashboard.Common.FinanceTdsReimbursementRequest ->
  Text ->
  Text ->
  API.TdsReimbursementRejectReq ->
  Flow APISuccess
postFinanceManagementTdsReimbursementReject merchantShortId opCity requestId requestorId requestorName req = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  when (T.null (T.strip req.rejectionReason)) $
    throwError (InvalidRequest "rejectionReason must not be empty")

  let lockKey = LedgerAdjustment.ledgerAdjustmentLockKey (Just requestId.getId) (cast @Dashboard.Common.FinanceTdsReimbursementRequest @DLAR.LedgerAdjustmentRequest requestId)
  Redis.whenWithLockRedisAndReturnValue lockKey 60 (rejectLocked merchantOpCityId)
    >>= either (\() -> throwError (InvalidRequest "Another update to this TDS reimbursement request is already in progress")) pure
  where
    rejectLocked merchantOpCityId = do
      request <-
        QTdsReq.findByPrimaryKey (cast requestId)
          >>= fromMaybeM (InvalidRequest $ "TDS reimbursement request not found: " <> requestId.getId)
      unless (request.merchantOperatingCityId == merchantOpCityId.getId) $
        throwError (InvalidRequest $ "TDS reimbursement request not found: " <> requestId.getId)

      unless (request.status == DTdsReq.PENDING) $
        throwError (InvalidRequest $ "TDS reimbursement request " <> requestId.getId <> " is " <> show request.status <> ", only PENDING requests can be rejected")

      mbExistingAdjustment <-
        QLedgerAdjustmentRequest.findByReferenceId (Just requestId.getId)
      whenJust mbExistingAdjustment $ \_ ->
        throwError (InvalidRequest "A ledger adjustment request already exists for this TDS reimbursement request.")

      mbAdminMaker <- QPerson.findById (Id @DP.Person requestorId)
      let adminMakerName = LedgerAdjustment.mkAdminName requestorName mbAdminMaker
      QTdsReq.updateStatusRejectionReasonAndAdminMaker DTdsReq.REJECTED (Just req.rejectionReason) (Just requestorId) (Just adminMakerName) (cast requestId)

      pure Success

postFinanceManagementFinanceAdjustmentSubmit ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  API.SubmitLedgerAdjustmentReq ->
  Flow APISuccess
postFinanceManagementFinanceAdjustmentSubmit = LedgerAdjustment.ledgerAdjustmentSubmit

getFinanceManagementFinanceAdjustmentList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe (Id Dashboard.Common.LedgerAdjustmentRequest) ->
  Maybe API.AdjustmentRequestStatus ->
  Maybe (Id Dashboard.Common.Person) ->
  Maybe Bool ->
  Maybe API.AdjustmentCategory ->
  Maybe API.AdjustmentDirection ->
  Maybe Text ->
  Maybe Text ->
  Maybe (Id Dashboard.Common.Person) ->
  Maybe (Id Dashboard.Common.Person) ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Text ->
  Flow API.LedgerAdjustmentListRes
getFinanceManagementFinanceAdjustmentList merchantShortId opCity mbLimit mbOffset mbAdjustmentRequestId mbStatus mbPersonId mbExcludeCurrentAdminMaker mbCategory mbDirection mbReferenceType mbReferenceId mbAdminMakerId mbAdminCheckerId =
  LedgerAdjustment.ledgerAdjustmentList
    merchantShortId
    opCity
    mbLimit
    mbOffset
    (cast @Dashboard.Common.LedgerAdjustmentRequest @DLAR.LedgerAdjustmentRequest <$> mbAdjustmentRequestId)
    mbStatus
    (cast @Dashboard.Common.Person @DP.Person <$> mbPersonId)
    mbExcludeCurrentAdminMaker
    mbCategory
    mbDirection
    mbReferenceType
    mbReferenceId
    (cast @Dashboard.Common.Person @DP.Person <$> mbAdminMakerId)
    (cast @Dashboard.Common.Person @DP.Person <$> mbAdminCheckerId)

postFinanceManagementFinanceAdjustmentApprove ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Dashboard.Common.LedgerAdjustmentRequest ->
  Text ->
  Text ->
  Flow APISuccess
postFinanceManagementFinanceAdjustmentApprove merchantShortId opCity adjustmentRequestId =
  LedgerAdjustment.ledgerAdjustmentApproveAndPost merchantShortId opCity (cast @Dashboard.Common.LedgerAdjustmentRequest @DLAR.LedgerAdjustmentRequest adjustmentRequestId)

postFinanceManagementFinanceAdjustmentReject ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Dashboard.Common.LedgerAdjustmentRequest ->
  Text ->
  Text ->
  API.LedgerAdjustmentRejectReq ->
  Flow APISuccess
postFinanceManagementFinanceAdjustmentReject merchantShortId opCity adjustmentRequestId requestorId requestorName req =
  LedgerAdjustment.ledgerAdjustmentReject merchantShortId opCity (cast @Dashboard.Common.LedgerAdjustmentRequest @DLAR.LedgerAdjustmentRequest adjustmentRequestId) requestorId requestorName req.rejectionReason
