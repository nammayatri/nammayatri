-- | Prepaid (RideCredit) ledger flows.
--
-- Posting discipline: every full-amount leg goes through FinanceM verbs ('postLeg'),
-- with two deliberate exceptions that stay on direct Ledger.Service calls:
--
--   1. Vehicle-category-SCOPED prepaid legs: the account carries a subLedger
--      ('prepaidSubLedger'), which the PrepaidOwner role cannot express (roleToInput
--      hardcodes subLedger = Nothing). Pooled legs use FinanceM; scoped legs stay direct
--      until the kernel grows a sub-ledger-aware role.
--   2. 'settlePrepaidHoldByReference': settles a PENDING hold at a DIFFERENT amount than
--      it was created for (partial settle) — FinanceM has no partial-settle verb yet.
--
-- Every leg runs through the kernel's runFinance, not SharedLogic.Finance.PostActions:
-- PostActions only acts on (Liability, DRIVER) accounts when ctx.enableWalletGatedTierCheck
-- is set, and prepaid legs never touch such an account (mkPrepaidCtx passes False), so
-- the dispatch would be a no-op. Importing it would also close an import cycle
-- (PostActions -> VehicleServiceTier -> GetNearestDrivers -> Prepaid).
module SharedLogic.Finance.Prepaid
  ( counterpartyDriver,
    counterpartyFleetOwner,
    prepaidRideDebitReferenceType,
    prepaidCancellationDebitReferenceType,
    subscriptionCreditReferenceType,
    subscriptionPurchaseReferenceType,
    subscriptionRideReferenceType,
    expiryRevenueRecognitionReferenceType,
    expiryCreditTransferReferenceType,
    tdsReimbursementReferenceType,
    prepaidSubLedger,
    resolvePrepaidScope,
    getPrepaidAccountByOwner,
    getPrepaidBalanceByOwner,
    getPrepaidPendingHoldByOwner,
    getPrepaidAvailableBalanceByOwner,
    hasPrepaidCreditsValidAt,
    fetchActivePrepaidPurchasesByOwners,
    prepaidCreditsValidAtIn,
    getSubscriptionRemainingAvailableBalance,
    createPrepaidHold,
    findPendingPrepaidHoldByReference,
    voidPrepaidHold,
    creditPrepaidBalance,
    debitPrepaidBalance,
    debitPrepaidBalanceDirect,
    computeFifoSubscriptionAllocations,
    latestSubscriptionPurchase,
    attributableRideDebitAmount,
    settledRideDebitAllocations,
    purchasePlatformFeeNet,
    prepaidRevenueFromPurchase,
    prepaidRevenueFromAllocations,
    handleSubscriptionExpiry,
    handleSubscriptionExpiries,
    ownerHasRideInFlight,
    markPrepaidSettlementPending,
    clearPrepaidSettlementPending,
    checkAndMarkExhaustedSubscriptions,
    activateNextQueuedPurchaseExpiry,
    InvoiceCreationParams (..),
  )
where

import qualified Data.List as DL
import qualified Data.Map as Map
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.DriverPanCard as DPanCard
import Domain.Types.Extra.Plan (ServiceNames (..))
import "beckn-spec" Domain.Types.Invoice (InvoiceType (..), IssuedToType)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Plan as Fields
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.SubscriptionPurchase as DSP
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.External.Encryption (EncFlow, decrypt)
import Kernel.Prelude
import qualified Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Common (Currency (..), HighPrecMoney, MonadFlow, Seconds (..))
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, HasRequestId, addUTCTime, diffUTCTime, fork, getCurrentTime, secondsToNominalDiffTime, withTryCatch)
import Kernel.Utils.Logging (logError, logInfo, logWarning)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance hiding (TransactionType (SubscriptionPurchase), runFinance)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import Lib.Finance.Domain.Types.LedgerEntry (LedgerEntryMetadata (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry
import qualified Lib.Finance.FinanceM as FinanceCtx (FinanceCtx (..))
import qualified Lib.Finance.FinanceM as FinanceM
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.InvoiceLedgerLink as QInvoiceLedgerLink
import SharedLogic.AnalyticsExtra as AnalyticsExtra
import qualified SharedLogic.Finance.B2CQRCode as B2CQRCode
import qualified SharedLogic.Finance.EInvoice
import qualified SharedLogic.Finance.SubscriptionPurchase as SubscriptionPurchaseSvc
import qualified SharedLogic.Finance.Tax as Tax
import SharedLogic.Finance.WalletAccount (buildDriverChargeCtx, computeTdsRateReason)
import qualified Storage.CachedQueries.PlanExtra as CQP
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverGstin as QDriverGstin
import qualified Storage.Queries.Plan as QPlan
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SubscriptionPurchase as QSP
import qualified Storage.Queries.SubscriptionPurchaseExtra as QSPE
import qualified Tools.Fields as Fields

-- | Optional parameters for creating a finance invoice during prepaid balance credit
data InvoiceCreationParams = InvoiceCreationParams
  { paymentOrderId :: Text,
    issuedToType :: IssuedToType,
    issuedToName :: Maybe Text,
    issuedToAddress :: Maybe Text,
    issuedByType :: Text,
    issuedById :: Text,
    issuedByName :: Maybe Text,
    issuedByAddress :: Maybe Text,
    gstinOfParty :: Maybe Text,
    merchantGstin :: Maybe Text,
    merchantShortId :: Text,
    supplierName :: Maybe Text,
    supplierAddress :: Maybe Text,
    isVat :: Bool,
    merchantVatNumber :: Maybe Text
  }
  deriving (Show)

counterpartyDriver :: CounterpartyType
counterpartyDriver = DRIVER

counterpartyFleetOwner :: CounterpartyType
counterpartyFleetOwner = FLEET_OWNER

subscriptionPurchaseReferenceType :: Text
subscriptionPurchaseReferenceType = "SubscriptionPurchase"

subscriptionCreditReferenceType :: Text
subscriptionCreditReferenceType = "SubscriptionCredit"

subscriptionRideReferenceType :: Text
subscriptionRideReferenceType = "RideRevenueRecognition"

prepaidRideDebitReferenceType :: Text
prepaidRideDebitReferenceType = "RideSubscriptionDebit"

prepaidCancellationDebitReferenceType :: Text
prepaidCancellationDebitReferenceType = "CancellationSubscriptionDebit"

expiryRevenueRecognitionReferenceType :: Text
expiryRevenueRecognitionReferenceType = "ExpiryRevenueRecognition"

expiryCreditTransferReferenceType :: Text
expiryCreditTransferReferenceType = "ExpiryCreditTransfer"

tdsReimbursementReferenceType :: Text
tdsReimbursementReferenceType = "TDSReimbursement"

encodePrepaidSubLedger :: DVC.VehicleCategory -> Text
encodePrepaidSubLedger = \case
  DVC.CAR -> "CAR"
  DVC.MOTORCYCLE -> "MOTORCYCLE"
  DVC.TRAIN -> "TRAIN"
  DVC.BUS -> "BUS"
  DVC.FLIGHT -> "FLIGHT"
  DVC.AUTO_CATEGORY -> "AUTO_CATEGORY"
  DVC.AMBULANCE -> "AMBULANCE"
  DVC.TRUCK -> "TRUCK"
  DVC.BOAT -> "BOAT"
  DVC.TOTO -> "TOTO"

-- | Convert an optional vehicle category to a sub-ledger key.
-- When wallet isolation is enabled, each vehicle category has its own
-- RideCredit account. Nothing produces the pooled (non-isolated) account.
prepaidSubLedger :: Maybe DVC.VehicleCategory -> Maybe Text
prepaidSubLedger = fmap encodePrepaidSubLedger

resolvePrepaidScope ::
  (BeamFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe DVC.VehicleCategory ->
  m (Maybe DVC.VehicleCategory)
resolvePrepaidScope merchantOpCityId mbVehicleCategory = do
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  let scopedEnabled = maybe False (fromMaybe False . (.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled)) mbTransporterConfig
  pure $ if scopedEnabled then mbVehicleCategory else Nothing

getPrepaidAccountByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  m (Maybe Account)
getPrepaidAccountByOwner counterpartyType ownerId mbVehicleCategory = do
  let subLedger = prepaidSubLedger mbVehicleCategory
  case subLedger of
    -- Pooled wallet (mbVehicleCategory = Nothing): one RideCredit row per owner today.
    Nothing -> findAccountsByCounterparty (Just counterpartyType) (Just ownerId) RideCredit
    Just _ -> findAccountByCounterpartyAndType (Just counterpartyType) (Just ownerId) RideCredit subLedger

getPrepaidBalanceByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  Maybe DVC.VehicleCategory ->
  m (Maybe HighPrecMoney)
getPrepaidBalanceByOwner counterpartyType ownerId mbVehicleCategory = do
  mbAcc <- getPrepaidAccountByOwner counterpartyType ownerId mbVehicleCategory
  pure $ mbAcc <&> (.balance)

getPrepaidPendingHoldByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  Maybe DVC.VehicleCategory ->
  m HighPrecMoney
getPrepaidPendingHoldByOwner counterpartyType ownerId mbVehicleCategory = do
  mbAcc <- getPrepaidAccountByOwner counterpartyType ownerId mbVehicleCategory
  case mbAcc of
    Nothing -> pure 0
    Just acc -> do
      entries <- getEntriesByAccount acc.id
      pure $ sum $ map (.amount) $ filter (\e -> e.fromAccountId == acc.id && e.status == PENDING && e.referenceType == prepaidRideDebitReferenceType) entries

getPrepaidAvailableBalanceByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  Maybe DVC.VehicleCategory ->
  m (Maybe HighPrecMoney)
getPrepaidAvailableBalanceByOwner counterpartyType ownerId mbVehicleCategory = do
  mbBalance <- getPrepaidBalanceByOwner counterpartyType ownerId mbVehicleCategory
  pendingHold <- getPrepaidPendingHoldByOwner counterpartyType ownerId mbVehicleCategory
  pure $ (\balance -> balance - pendingHold) <$> mbBalance

-- | Whether the owner still has prepaid credits backing a ride that runs at @atTime@.
-- A queued purchase (expiryDate = Nothing) has not started its timer yet and takes over when the
-- FIFO head expires, so it keeps the owner funded past the head's expiry.
hasPrepaidCreditsValidAt ::
  (BeamFlow m r) =>
  Text -> -- Owner ID
  DSP.SubscriptionOwnerType ->
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  UTCTime ->
  m Bool
hasPrepaidCreditsValidAt ownerId ownerType mbVehicleCategory atTime = do
  actives <- QSPE.findAllActiveByOwnerAndServiceName ownerId ownerType PREPAID_SUBSCRIPTION mbVehicleCategory
  pure $ any (\purchase -> maybe True (>= atTime) purchase.expiryDate) actives

fetchActivePrepaidPurchasesByOwners ::
  (BeamFlow m r) =>
  [Text] ->
  m (Map.Map Text [DSP.SubscriptionPurchase])
fetchActivePrepaidPurchasesByOwners ownerIds = do
  purchases <- QSPE.findAllActiveByOwnersAndServiceName (DL.nub ownerIds) PREPAID_SUBSCRIPTION
  pure $ Map.fromListWith (<>) [(purchase.ownerId, [purchase]) | purchase <- purchases]

prepaidCreditsValidAtIn ::
  Map.Map Text [DSP.SubscriptionPurchase] ->
  Text ->
  DSP.SubscriptionOwnerType ->
  Maybe DVC.VehicleCategory ->
  UTCTime ->
  Bool
prepaidCreditsValidAtIn purchasesByOwner ownerId ownerType mbVehicleCategory atTime =
  any (\purchase -> maybe True (>= atTime) purchase.expiryDate) relevant
  where
    relevant = filter matchesScope $ Map.findWithDefault [] ownerId purchasesByOwner
    matchesScope purchase =
      purchase.ownerType == ownerType
        && maybe True (\vc -> purchase.vehicleCategory == Just vc) mbVehicleCategory

counterpartyTypeForSubscription :: DSP.SubscriptionPurchase -> CounterpartyType
counterpartyTypeForSubscription subscription = case subscription.ownerType of
  DSP.FLEET_OWNER -> counterpartyFleetOwner
  DSP.DRIVER -> counterpartyDriver

-- | Wallet FIFO slice attributable to the given subscription (FIFO head only).
-- Prepaid wallet is shared per owner; ride debits consume the oldest ACTIVE purchase first.
-- Subtract newer subscriptions' planRideCredit to reserve their entitlement before attributing
-- the remaining ledger balance to this (oldest) purchase.
getSubscriptionFifoWalletSlice ::
  (BeamFlow m r) =>
  DSP.SubscriptionPurchase ->
  Maybe DVC.VehicleCategory ->
  [DSP.SubscriptionPurchase] ->
  m HighPrecMoney
getSubscriptionFifoWalletSlice subscription prepaidScope allActiveSubscriptions = do
  let counterpartyType = counterpartyTypeForSubscription subscription
      ownerId = subscription.ownerId
      otherActiveSubscriptions = filter (\p -> p.id /= subscription.id) allActiveSubscriptions
      otherActiveCredits = sum $ map (.planRideCredit) otherActiveSubscriptions
  -- Ledger balance (PENDING holds not taken into account): PENDING holds don't reduce account.balance until settle,
  -- and recon consumed counts only SETTLED debits
  mbBalance <- getPrepaidBalanceByOwner counterpartyType ownerId prepaidScope
  let walletBalance = fromMaybe 0 mbBalance
  pure $ max 0 (walletBalance - otherActiveCredits)

-- | Remaining credit for purchase-vs-transaction reconciliation.
-- Ride debits follow FIFO: only the oldest ACTIVE purchase is spent; queued purchases are not
-- debited yet. FIFO head uses a wallet slice (cross-check with ledger); queued uses
-- planRideCredit − settledConsumed (nominal remainder, no wallet attribution needed).
-- EXPIRED / EXHAUSTED: remaining is zero. FAILED/PENDING: should not appear
getSubscriptionRemainingAvailableBalance ::
  (BeamFlow m r) =>
  DSP.SubscriptionPurchase ->
  HighPrecMoney -> -- settled consumed (ride debits + expiry transfers)
  m (Maybe HighPrecMoney)
getSubscriptionRemainingAvailableBalance subscription settledConsumed =
  if subscription.status == DSP.ACTIVE
    then do
      prepaidScope <- resolvePrepaidScope subscription.merchantOperatingCityId subscription.vehicleCategory
      allActiveSubscriptions <-
        QSPE.findAllActiveByOwnerAndServiceName
          subscription.ownerId
          subscription.ownerType
          PREPAID_SUBSCRIPTION
          prepaidScope

      -- True when this purchase is the oldest ACTIVE subscription in FIFO order for its scope.
      let isFifoHeadActiveSubscription = maybe False (\oldest -> oldest.id == subscription.id) (listToMaybe allActiveSubscriptions)
      if isFifoHeadActiveSubscription
        then Just <$> getSubscriptionFifoWalletSlice subscription prepaidScope allActiveSubscriptions
        else -- Queued ACTIVE: not debited on rides yet; wallet slice would belong to the oldest purchase.
          pure . Just $ max 0 (subscription.planRideCredit - settledConsumed)
    else pure Nothing

getOrCreatePrepaidAccount ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  Currency ->
  Text -> -- Merchant ID
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  m (Either FinanceError Account)
getOrCreatePrepaidAccount counterpartyType ownerId currency merchantId mbVehicleCategory = do
  let input =
        AccountInput
          { accountType = RideCredit,
            counterpartyType = Just counterpartyType,
            counterpartyId = Just ownerId,
            subLedger = prepaidSubLedger mbVehicleCategory,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

getOrCreateSellerAssetAccount ::
  (BeamFlow m r) =>
  Currency ->
  Text ->
  m (Either FinanceError Account)
getOrCreateSellerAssetAccount currency merchantId = do
  let input =
        AccountInput
          { accountType = Asset,
            counterpartyType = Just SELLER,
            counterpartyId = Just merchantId,
            subLedger = Nothing,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

getOrCreateSellerLiabilityAccount ::
  (BeamFlow m r) =>
  Currency ->
  Text ->
  m (Either FinanceError Account)
getOrCreateSellerLiabilityAccount currency merchantId = do
  let input =
        AccountInput
          { accountType = Liability,
            counterpartyType = Just SELLER,
            counterpartyId = Just merchantId,
            subLedger = Nothing,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

getOrCreateGovernmentLiabilityAccount ::
  (BeamFlow m r) =>
  Currency ->
  Text ->
  m (Either FinanceError Account)
getOrCreateGovernmentLiabilityAccount currency merchantId = do
  let input =
        AccountInput
          { accountType = Liability,
            counterpartyType = Just GOVERNMENT_INDIRECT,
            counterpartyId = Just merchantId,
            subLedger = Nothing,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

getOrCreateGovtDirectAssetAccount ::
  (BeamFlow m r) =>
  Currency ->
  Text ->
  m (Either FinanceError Account)
getOrCreateGovtDirectAssetAccount currency merchantId = do
  let input =
        AccountInput
          { accountType = Asset,
            counterpartyType = Just GOVERNMENT_DIRECT,
            counterpartyId = Just merchantId,
            subLedger = Nothing,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

getOrCreateGovtDirectExpenseAccount ::
  (BeamFlow m r) =>
  Currency ->
  Text ->
  m (Either FinanceError Account)
getOrCreateGovtDirectExpenseAccount currency merchantId = do
  let input =
        AccountInput
          { accountType = Expense,
            counterpartyType = Just GOVERNMENT_DIRECT,
            counterpartyId = Just merchantId,
            subLedger = Nothing,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

getOrCreateSellerRideCreditAccount ::
  (BeamFlow m r) =>
  Currency ->
  Text ->
  m (Either FinanceError Account)
getOrCreateSellerRideCreditAccount currency merchantId = do
  let input =
        AccountInput
          { accountType = RideCredit,
            counterpartyType = Just SELLER,
            counterpartyId = Just merchantId,
            subLedger = Nothing,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

getOrCreateSellerRevenueAccount ::
  (BeamFlow m r) =>
  Currency ->
  Text ->
  m (Either FinanceError Account)
getOrCreateSellerRevenueAccount currency merchantId = do
  let input =
        AccountInput
          { accountType = Revenue,
            counterpartyType = Just SELLER,
            counterpartyId = Just merchantId,
            subLedger = Nothing,
            currency = currency,
            merchantId = merchantId
          }
  getOrCreateAccount input

-- | Minimal FinanceCtx for prepaid FinanceM postings. Owner-attributed legs (credit /
--   debit against the prepaid account) use this directly; platform-internal legs (GST,
--   liability, revenue, TDS) strip attribution via 'withoutAttribution', matching the
--   per-leg concernedIndividualId the direct path has always written.
mkPrepaidCtx :: CounterpartyType -> Text -> Currency -> Text -> Text -> Text -> FinanceCtx
mkPrepaidCtx counterpartyType ownerId currency merchantId merchantOperatingCityId referenceId =
  buildDriverChargeCtx counterpartyType ownerId merchantId merchantOperatingCityId currency referenceId False

withoutAttribution :: FinanceCtx -> FinanceCtx
withoutAttribution ctx = ctx {FinanceCtx.concernedIndividualId = Nothing}

-- | Post one leg through FinanceM, preserving this module's historical semantics: a
--   failed leg is logged and skipped (Nothing), never aborting the surrounding flow.
postLeg ::
  (MonadFlow m) =>
  Text ->
  m (Either FinanceError (Maybe (Id LedgerEntry), [Id LedgerEntry])) ->
  m (Maybe (Id LedgerEntry))
postLeg legName run =
  run >>= \case
    Left err -> do
      logError $ "Prepaid ledger leg " <> legName <> " failed: " <> show err
      pure Nothing
    Right (mbId, _) -> pure mbId

createPrepaidHold ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  HighPrecMoney ->
  Currency ->
  Text -> -- Merchant ID
  Text -> -- Merchant operating city ID
  Text -> -- Reference ID
  Maybe Lib.Finance.Domain.Types.LedgerEntry.LedgerEntryMetadata ->
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  m (Either FinanceError ())
createPrepaidHold counterpartyType ownerId amount currency merchantId merchantOperatingCityId referenceId metadata mbVehicleCategory = do
  mbOwnerAccount <- getOrCreatePrepaidAccount counterpartyType ownerId currency merchantId mbVehicleCategory
  mbSellerRideCredit <- getOrCreateSellerRideCreditAccount currency merchantId
  case (mbOwnerAccount, mbSellerRideCredit) of
    (Right ownerAccount, Right sellerRideCredit) -> do
      mbExistingHold <- findPendingPrepaidHoldByReference ownerAccount.id prepaidRideDebitReferenceType referenceId
      case mbExistingHold of
        Just _ -> pure $ Right ()
        Nothing -> case prepaidSubLedger mbVehicleCategory of
          Nothing
            | amount > 0 -> do
              let ctxOwner = mkPrepaidCtx counterpartyType ownerId currency merchantId merchantOperatingCityId referenceId
              res <-
                FinanceM.runFinance ctxOwner $
                  transferPendingWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Revenue metadata PrepaidOwner SellerRideCredit amount prepaidRideDebitReferenceType
              pure $ fmap (const ()) res
            | otherwise -> do
              -- ZERO-amount hold must still be written (FinanceM's pending verb skips
              -- amount <= 0): a fully-discounted / zero-estimate booking relies on this
              -- PENDING anchor so settlePrepaidHoldByReference can debit the FINAL fare
              -- at ride end — without it the ride is never debited. Same literal as the
              -- scoped branch below, just on the pooled accounts.
              res <-
                createEntry
                  LedgerEntryInput
                    { fromAccountId = ownerAccount.id,
                      toAccountId = sellerRideCredit.id,
                      concernedIndividualId = if counterpartyType == counterpartyDriver then Just ownerId else Nothing,
                      amount = amount,
                      currency = currency,
                      entryType = Lib.Finance.Domain.Types.LedgerEntry.Revenue,
                      status = PENDING,
                      referenceType = prepaidRideDebitReferenceType,
                      referenceId = referenceId,
                      entityReferenceId = Nothing,
                      entityReferenceType = Nothing,
                      metadata = metadata,
                      merchantId = merchantId,
                      merchantOperatingCityId = merchantOperatingCityId,
                      settlementStatus = Nothing,
                      isOnline = Nothing
                    }
              pure $ fmap (const ()) res
          Just _ -> do
            -- Scoped prepaid account carries a subLedger PrepaidOwner can't express; see
            -- the module header.
            let entryInput =
                  LedgerEntryInput
                    { fromAccountId = ownerAccount.id,
                      toAccountId = sellerRideCredit.id,
                      concernedIndividualId = if counterpartyType == counterpartyDriver then Just ownerId else Nothing,
                      amount = amount,
                      currency = currency,
                      entryType = Lib.Finance.Domain.Types.LedgerEntry.Revenue,
                      status = PENDING,
                      referenceType = prepaidRideDebitReferenceType,
                      referenceId = referenceId,
                      entityReferenceId = Nothing,
                      entityReferenceType = Nothing,
                      metadata = metadata,
                      merchantId = merchantId,
                      merchantOperatingCityId = merchantOperatingCityId,
                      settlementStatus = Nothing,
                      isOnline = Nothing
                    }
            entryRes <- createEntry entryInput
            case entryRes of
              Left err -> pure $ Left err
              Right _ -> pure $ Right ()
    (Left err, _) -> pure $ Left err
    (_, Left err) -> pure $ Left err

findPendingPrepaidHoldByReference ::
  (BeamFlow m r) =>
  Id Account ->
  Text ->
  Text ->
  m (Maybe LedgerEntry)
findPendingPrepaidHoldByReference ownerAccountId referenceType referenceId = do
  entries <- getEntriesByReference referenceType referenceId
  pure $ find (\entry -> entry.fromAccountId == ownerAccountId && entry.status == PENDING) entries

voidPrepaidHold ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  Text -> -- Reference ID
  Text -> -- Reason
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  m ()
voidPrepaidHold counterpartyType ownerId referenceId reason mbVehicleCategory = do
  mbOwnerAccount <- getPrepaidAccountByOwner counterpartyType ownerId mbVehicleCategory
  case mbOwnerAccount of
    Nothing -> pure ()
    Just ownerAccount -> do
      entries <- getEntriesByReference prepaidRideDebitReferenceType referenceId
      let pendingEntries =
            filter
              (\entry -> entry.fromAccountId == ownerAccount.id && entry.status == PENDING)
              entries
      forM_ pendingEntries $ \entry -> voidEntry entry.id reason

settlePrepaidHoldByReference ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  CounterpartyType ->
  Text ->
  Text ->
  HighPrecMoney -> -- Final amount to settle at (may differ from hold amount)
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  Maybe LedgerEntryMetadata ->
  m (Either FinanceError ())
settlePrepaidHoldByReference counterpartyType ownerId referenceId finalAmount mbVehicleCategory mbMetadata = do
  mbOwnerAccount <- getPrepaidAccountByOwner counterpartyType ownerId mbVehicleCategory
  case mbOwnerAccount of
    Nothing -> pure $ Right ()
    Just ownerAccount -> do
      entries <- getEntriesByReference prepaidRideDebitReferenceType referenceId
      let pendingEntries =
            filter
              (\entry -> entry.fromAccountId == ownerAccount.id && entry.status == PENDING)
              entries
      foldM
        ( \_ entry -> do
            let settleAmount = finalAmount
            -- Read starting balances before applying deltas
            fromStartBal <- fromMaybe 0 <$> getBalance entry.fromAccountId
            toStartBal <- fromMaybe 0 <$> getBalance entry.toAccountId
            resFrom <- updateBalanceByDelta entry.fromAccountId (-1 * settleAmount)
            case resFrom of
              Left err -> pure $ Left err
              Right fromEndBal -> do
                resTo <- updateBalanceByDelta entry.toAccountId settleAmount
                case resTo of
                  Left err -> pure $ Left err
                  Right toEndBal -> do
                    settleEntryWithBalancesAndAmount entry.id settleAmount fromStartBal fromEndBal toStartBal toEndBal mbMetadata
                    pure $ Right ()
        )
        (Right ())
        pendingEntries

creditPrepaidBalance ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    Metrics.CoreMetrics m,
    HasRequestId r,
    Finance.HasActorInfo m r
  ) =>
  CounterpartyType ->
  Text -> -- Owner ID
  HighPrecMoney -> -- Ride credit amount
  HighPrecMoney -> -- Paid amount
  Maybe Double -> -- TDS rate (%)
  Maybe GstAmountBreakdown -> -- Explicit CGST/SGST/IGST breakdown (gstAmount computed from this)
  Currency ->
  Text -> -- Merchant ID
  Text -> -- Merchant operating city ID
  Text -> -- Reference ID
  Maybe Lib.Finance.Domain.Types.LedgerEntry.LedgerEntryMetadata ->
  Maybe InvoiceCreationParams -> -- Optional invoice creation params
  Maybe DPanCard.DriverPanCard -> -- Optional PAN card data
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  m (Either FinanceError (HighPrecMoney, Maybe (Id FInvoice.Invoice)))
creditPrepaidBalance counterpartyType ownerId creditAmount paidAmount mbTdsRate mbGstBreakdown currency merchantId merchantOperatingCityId referenceId metadata mbInvoiceParams mbPanCard mbVehicleCategory = do
  let gstAmount = case mbGstBreakdown of
        Just breakdown -> fromMaybe 0 breakdown.cgstAmount + fromMaybe 0 breakdown.sgstAmount + fromMaybe 0 breakdown.igstAmount
        Nothing -> 0
  eInvoiceEnabled <- if isJust mbInvoiceParams then SharedLogic.Finance.EInvoice.isEInvoiceEnabledForCity merchantOperatingCityId else pure False
  mbOwnerAccount <- getOrCreatePrepaidAccount counterpartyType ownerId currency merchantId mbVehicleCategory
  mbSellerAsset <- getOrCreateSellerAssetAccount currency merchantId
  mbSellerLiability <- getOrCreateSellerLiabilityAccount currency merchantId
  mbGovernmentLiability <- getOrCreateGovernmentLiabilityAccount currency merchantId
  mbSellerRideCredit <- getOrCreateSellerRideCreditAccount currency merchantId
  mbGovtDirectAsset <- getOrCreateGovtDirectAssetAccount currency merchantId
  mbGovtDirectExpense <- getOrCreateGovtDirectExpenseAccount currency merchantId
  case (mbOwnerAccount, mbSellerAsset, mbSellerLiability, mbGovernmentLiability, mbSellerRideCredit, mbGovtDirectAsset, mbGovtDirectExpense) of
    (Right ownerAccount, Right sellerAsset, Right sellerLiability, Right governmentLiability, Right sellerRideCredit, Right govtDirectAsset, Right govtDirectExpense) -> do
      existingPurchaseEntries <- getEntriesByReference subscriptionPurchaseReferenceType referenceId
      existingCreditEntries <- getEntriesByReference subscriptionCreditReferenceType referenceId
      existingTdsEntries <- getEntriesByReference tdsReimbursementReferenceType referenceId
      let gstAmount' = max 0 gstAmount
          netAmount = max 0 (paidAmount - gstAmount')
      let purchaseEntryExists fromId toId amount =
            any
              ( \entry ->
                  entry.fromAccountId == fromId
                    && entry.toAccountId == toId
                    && entry.amount == amount
                    && entry.status == SETTLED
              )
              existingPurchaseEntries
          creditEntryExists =
            any
              ( \entry ->
                  entry.fromAccountId == sellerRideCredit.id
                    && entry.toAccountId == ownerAccount.id
                    && entry.amount == creditAmount
                    && entry.status == SETTLED
              )
              existingCreditEntries
          tdsEntryExists fromId toId amount =
            any
              ( \entry ->
                  entry.fromAccountId == fromId
                    && entry.toAccountId == toId
                    && entry.amount == amount
                    && entry.status == SETTLED
              )
              existingTdsEntries
          ctxOwner = mkPrepaidCtx counterpartyType ownerId currency merchantId merchantOperatingCityId referenceId
          ctxPlain = withoutAttribution ctxOwner
      -- Create GST entry (platform-internal: no owner attribution)
      gstEntryId <-
        if paidAmount > 0 && gstAmount' > 0 && not (purchaseEntryExists sellerAsset.id governmentLiability.id gstAmount')
          then
            postLeg "subscriptionPurchaseGst" $
              FinanceM.runFinance ctxPlain $
                transferWithEntryType LiabilityCreated Nothing SellerAsset GovtIndirect gstAmount' subscriptionPurchaseReferenceType Nothing
          else pure Nothing
      -- Create liability entry
      liabilityEntryId <-
        if paidAmount > 0 && netAmount > 0 && not (purchaseEntryExists sellerAsset.id sellerLiability.id netAmount)
          then
            postLeg "subscriptionPurchaseLiability" $
              FinanceM.runFinance ctxPlain $
                transferWithEntryType LiabilityCreated Nothing SellerAsset SellerLiability netAmount subscriptionPurchaseReferenceType Nothing
          else pure Nothing
      -- Create TDS reimbursement entry
      tdsEntryId <-
        case mbTdsRate of
          Just rate | rate > 0 && netAmount > 0 -> do
            let tdsAmount = netAmount * realToFrac rate
            if tdsAmount > 0 && not (tdsEntryExists govtDirectAsset.id govtDirectExpense.id tdsAmount)
              then
                postLeg "tdsReimbursement" $
                  FinanceM.runFinance ctxPlain $
                    transfer GovtDirectAsset GovtDirectExpense tdsAmount tdsReimbursementReferenceType Nothing
              else pure Nothing
          _ -> pure Nothing
      -- Create credit entry (owner-attributed)
      _ <-
        if creditAmount > 0 && not creditEntryExists
          then case prepaidSubLedger mbVehicleCategory of
            Nothing ->
              postLeg "subscriptionCredit" $
                FinanceM.runFinance ctxOwner $
                  transfer SellerRideCredit PrepaidOwner creditAmount subscriptionCreditReferenceType metadata
            Just _ -> do
              -- Scoped prepaid account carries a subLedger PrepaidOwner can't express;
              -- see the module header.
              let creditEntry =
                    LedgerEntryInput
                      { fromAccountId = sellerRideCredit.id,
                        toAccountId = ownerAccount.id,
                        concernedIndividualId = if counterpartyType == counterpartyDriver then Just ownerId else Nothing,
                        amount = creditAmount,
                        currency = currency,
                        entryType = Lib.Finance.Domain.Types.LedgerEntry.Expense,
                        status = SETTLED,
                        referenceType = subscriptionCreditReferenceType,
                        referenceId = referenceId,
                        entityReferenceId = Nothing,
                        entityReferenceType = Nothing,
                        metadata = metadata,
                        merchantId = merchantId,
                        merchantOperatingCityId = merchantOperatingCityId,
                        settlementStatus = Nothing,
                        isOnline = Nothing
                      }
              result <- createEntryWithBalanceUpdate creditEntry
              pure $ either (const Nothing) (Just . (.id)) result
          else pure Nothing
      -- Collect all entry IDs
      let existingLegIds = map (.id) (filter (\entry -> entry.status == SETTLED) (existingPurchaseEntries <> existingTdsEntries))
          entryIds = existingLegIds <> catMaybes [gstEntryId, liabilityEntryId, tdsEntryId]
      alreadyInvoiced <- or <$> mapM (fmap isJust . QInvoiceLedgerLink.findByLedgerEntry) existingLegIds
      -- Create invoice for subscription purchases
      mbInvoiceId <- case mbInvoiceParams of
        Just invoiceParams | not (null entryIds) && not alreadyInvoiced -> do
          panDecrypted <- traverse (decrypt . (.panCardNumber)) mbPanCard
          let panTypeText = mbPanCard >>= (fmap show . (.docType))
              isVat = invoiceParams.isVat
              sellerGstin = if isVat then Nothing else invoiceParams.merchantGstin
              buyerGstin = if isVat then Nothing else invoiceParams.gstinOfParty
              sellerTaxNo = if isVat then invoiceParams.merchantVatNumber else invoiceParams.merchantGstin
          let invoiceInput =
                InvoiceInput
                  { invoiceType = SubscriptionPurchase,
                    entityReferenceId = Just invoiceParams.paymentOrderId,
                    referenceInvoiceNumber = Nothing,
                    issuedToType = invoiceParams.issuedToType,
                    issuedToId = ownerId,
                    issuedToName = invoiceParams.issuedToName,
                    issuedToAddress = invoiceParams.issuedToAddress,
                    issuedByType = invoiceParams.issuedByType,
                    issuedById = invoiceParams.issuedById,
                    issuedByName = invoiceParams.issuedByName,
                    issuedByAddress = invoiceParams.issuedByAddress,
                    supplierName = invoiceParams.supplierName,
                    supplierAddress = invoiceParams.supplierAddress,
                    supplierGSTIN = sellerGstin,
                    supplierTaxNo = if isVat then invoiceParams.merchantVatNumber else Nothing,
                    supplierId = Nothing,
                    merchantGstin = sellerGstin,
                    referenceId = Nothing,
                    gstinOfParty = buyerGstin,
                    panOfParty = panDecrypted,
                    panType = panTypeText,
                    counterpartyId = ownerId,
                    tdsRateReason = computeTdsRateReason mbPanCard False,
                    tanOfDeductee = Nothing,
                    lineItems =
                      let lineItemGstAmount = max 0 gstAmount
                          lineItemNetAmount = max 0 (paidAmount - lineItemGstAmount)
                       in catMaybes
                            [ if lineItemNetAmount > 0
                                then
                                  Just
                                    InvoiceLineItem
                                      { description = "Subscription Plan Fee",
                                        descriptionType = Just SubscriptionPlanFee,
                                        quantity = 1,
                                        unitPrice = lineItemNetAmount,
                                        lineTotal = lineItemNetAmount,
                                        isExternalCharge = False,
                                        groupId = Just "g-subscription",
                                        itemType = Just Fare
                                      }
                                else Nothing,
                              if lineItemGstAmount > 0
                                then
                                  Just
                                    InvoiceLineItem
                                      { description = if isVat then "VAT" else "GST",
                                        descriptionType = Just Gst,
                                        quantity = 1,
                                        unitPrice = lineItemGstAmount,
                                        lineTotal = lineItemGstAmount,
                                        isExternalCharge = False,
                                        groupId = Just "g-subscription",
                                        itemType = Just Tax
                                      }
                                else Nothing
                            ],
                    gstBreakdown = mbGstBreakdown, -- explicit CGST/SGST/IGST from caller, falls back to 50/50 in Service.hs if Nothing
                    taxableBaseByEntryRef = mempty, -- single-entry subscription; fallback formula is correct
                    currency = currency,
                    dueAt = Nothing,
                    merchantId = merchantId,
                    merchantOperatingCityId = merchantOperatingCityId,
                    merchantShortId = invoiceParams.merchantShortId,
                    isVat = isVat,
                    issuedToTaxNo = buyerGstin,
                    issuedByTaxNo = sellerTaxNo,
                    paymentMode = Just "ONLINE", -- subscription paid via Juspay autopay/manual
                    periodStart = Nothing,
                    periodEnd = Nothing
                  }
          invoiceResult <- createInvoiceWithLayout (if eInvoiceEnabled then PurposeDateSeq else DatePurposeSeq) invoiceInput entryIds
          case invoiceResult of
            Right inv -> do
              -- Only reached once the purchase payment is CHARGED; a failure here must not fail the purchase.
              updateInvoiceStatus inv.id FInvoice.Paid
                `catch` (\(e :: SomeException) -> logError $ "Failed to mark subscription invoice Paid: " <> show e)
              -- B2C self-generated unsigned QR (no IRN), as on ride and cancellation invoices.
              -- A buyer with a GSTIN is B2B and gets the IRP-signed QR from the e-invoice below.
              -- Stamped before the invoice can be rendered (a stored PDF is final).
              ( do
                  mbBuyerGstin <- QDriverGstin.findByDriverId (Id inv.issuedToId)
                  when (isNothing mbBuyerGstin) $ do
                    mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId}) Nothing
                    whenJust mbTransporterConfig $ \tc -> B2CQRCode.generateB2CQRForInvoice tc inv.id
                )
                `catch` (\(e :: SomeException) -> logError $ "Failed to generate B2C QR for subscription invoice " <> inv.id.getId <> ": " <> show e)
              -- Fire-and-forget B2B e-invoice generation. Runs in a background
              -- thread so Redis/HTTP calls never block invoice creation.
              -- Any uncaught exception from the forked action is logged and
              -- swallowed so the process is never crashed by a GSP failure.
              -- GST e-invoicing (India IRP) does not apply to a VAT invoice.
              unless isVat $
                fork "generate B2B e-invoice" $
                  SharedLogic.Finance.EInvoice.generateEInvoiceForInvoice inv
                    `catch` ( \(e :: SomeException) ->
                                logError $ "GSTEInvoice: background fork failed: " <> show e
                            )
              pure (Just inv.id)
            Left _err -> pure Nothing
        _ -> pure Nothing
      mbBal <- getBalance ownerAccount.id
      pure $ maybe (Left $ LedgerError AccountMismatch "Balance not found") (\bal -> Right (bal, mbInvoiceId)) mbBal
    (Left err, _, _, _, _, _, _) -> pure $ Left err
    (_, Left err, _, _, _, _, _) -> pure $ Left err
    (_, _, Left err, _, _, _, _) -> pure $ Left err
    (_, _, _, Left err, _, _, _) -> pure $ Left err
    (_, _, _, _, Left err, _, _) -> pure $ Left err
    (_, _, _, _, _, Left err, _) -> pure $ Left err
    (_, _, _, _, _, _, Left err) -> pure $ Left err

debitPrepaidBalance ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  HighPrecMoney -> -- Final ride fare (base fare for settlement)
  HighPrecMoney -> -- Revenue recognition amount
  Currency ->
  Text -> -- Merchant ID
  Text -> -- Merchant operating city ID
  Text -> -- Reference ID (booking ID)
  Maybe Lib.Finance.Domain.Types.LedgerEntry.LedgerEntryMetadata ->
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  m (Either FinanceError HighPrecMoney)
debitPrepaidBalance counterpartyType ownerId finalFare revenueAmount currency merchantId merchantOperatingCityId referenceId mbMetadata mbVehicleCategory = do
  mbOwnerAccount <- getOrCreatePrepaidAccount counterpartyType ownerId currency merchantId mbVehicleCategory
  mbSellerLiability <- getOrCreateSellerLiabilityAccount currency merchantId
  mbSellerRevenue <- getOrCreateSellerRevenueAccount currency merchantId
  case (mbOwnerAccount, mbSellerLiability, mbSellerRevenue) of
    (Right ownerAccount, Right _sellerLiability, Right _sellerRevenue) -> do
      holdRes <- settlePrepaidHoldByReference counterpartyType ownerId referenceId finalFare mbVehicleCategory mbMetadata
      case holdRes of
        Left err -> pure $ Left err
        Right _ -> do
          let ctxPlain = withoutAttribution $ mkPrepaidCtx counterpartyType ownerId currency merchantId merchantOperatingCityId referenceId
          when (revenueAmount > 0) $ do
            -- One revenue entry per booking: the hold settlement above is a no-op on a retried
            -- end-ride job, but this entry would otherwise be recognised a second time.
            alreadyRecognised <- any (\existing -> existing.status == SETTLED) <$> getEntriesByReference subscriptionRideReferenceType referenceId
            unless alreadyRecognised $
              void $
                postLeg "rideRevenueRecognition" $
                  FinanceM.runFinance ctxPlain $
                    transferWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Revenue Nothing SellerLiability SellerRevenue revenueAmount subscriptionRideReferenceType Nothing
          mbBal <- getBalance ownerAccount.id
          pure $ maybe (Left $ LedgerError AccountMismatch "Balance not found") Right mbBal
    (Left err, _, _) -> pure $ Left err
    (_, Left err, _) -> pure $ Left err
    (_, _, Left err) -> pure $ Left err

debitPrepaidBalanceDirect ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  HighPrecMoney -> -- Amount to consume (cancellation base, tax-exclusive)
  HighPrecMoney -> -- Revenue recognition amount
  Currency ->
  Text -> -- Merchant ID
  Text -> -- Merchant operating city ID
  Text -> -- Reference ID (booking ID)
  Maybe Lib.Finance.Domain.Types.LedgerEntry.LedgerEntryMetadata ->
  Maybe DVC.VehicleCategory -> -- Sub-ledger scope (Nothing = pooled)
  m (Either FinanceError HighPrecMoney)
debitPrepaidBalanceDirect counterpartyType ownerId debitAmount revenueAmount currency merchantId merchantOperatingCityId referenceId mbMetadata mbVehicleCategory = do
  mbOwnerAccount <- getOrCreatePrepaidAccount counterpartyType ownerId currency merchantId mbVehicleCategory
  mbSellerRideCredit <- getOrCreateSellerRideCreditAccount currency merchantId
  mbSellerLiability <- getOrCreateSellerLiabilityAccount currency merchantId
  mbSellerRevenue <- getOrCreateSellerRevenueAccount currency merchantId
  case (mbOwnerAccount, mbSellerRideCredit, mbSellerLiability, mbSellerRevenue) of
    (Right ownerAccount, Right sellerRideCredit, Right _sellerLiability, Right _sellerRevenue) -> do
      existing <- getEntriesByReference prepaidCancellationDebitReferenceType referenceId
      let alreadyDebited = any (\e -> e.fromAccountId == ownerAccount.id) existing
      if alreadyDebited
        then do
          mbBal <- getBalance ownerAccount.id
          pure $ maybe (Left $ LedgerError AccountMismatch "Balance not found") Right mbBal
        else do
          let ctxOwner = mkPrepaidCtx counterpartyType ownerId currency merchantId merchantOperatingCityId referenceId
          when (debitAmount > 0) $
            case prepaidSubLedger mbVehicleCategory of
              Nothing ->
                void $
                  postLeg "cancellationDebit" $
                    FinanceM.runFinance ctxOwner $
                      transferWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Revenue Nothing PrepaidOwner SellerRideCredit debitAmount prepaidCancellationDebitReferenceType mbMetadata
              Just _ -> do
                -- Scoped prepaid account carries a subLedger PrepaidOwner can't express;
                -- see the module header.
                let debitEntry =
                      LedgerEntryInput
                        { fromAccountId = ownerAccount.id,
                          toAccountId = sellerRideCredit.id,
                          concernedIndividualId = if counterpartyType == counterpartyDriver then Just ownerId else Nothing,
                          amount = debitAmount,
                          currency = currency,
                          entryType = Lib.Finance.Domain.Types.LedgerEntry.Revenue,
                          status = SETTLED,
                          referenceType = prepaidCancellationDebitReferenceType,
                          referenceId = referenceId,
                          entityReferenceId = Nothing,
                          entityReferenceType = Nothing,
                          metadata = mbMetadata,
                          merchantId = merchantId,
                          merchantOperatingCityId = merchantOperatingCityId,
                          settlementStatus = Nothing,
                          isOnline = Nothing
                        }
                void $ createEntryWithBalanceUpdate debitEntry
          when (revenueAmount > 0) $
            void $
              postLeg "rideRevenueRecognition" $
                FinanceM.runFinance (withoutAttribution ctxOwner) $
                  transferWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Revenue Nothing SellerLiability SellerRevenue revenueAmount subscriptionRideReferenceType Nothing
          mbBal <- getBalance ownerAccount.id
          pure $ maybe (Left $ LedgerError AccountMismatch "Balance not found") Right mbBal
    (Left err, _, _, _) -> pure $ Left err
    (_, Left err, _, _) -> pure $ Left err
    (_, _, Left err, _) -> pure $ Left err
    (_, _, _, Left err) -> pure $ Left err

-- | FIFO-split a ride debit across ACTIVE subscriptions (oldest first).
-- Uses the same wallet-slice idea as exhaustion: remaining on oldest =
-- max(0, balanceBefore − Σ planRideCredit of newer ACTIVE).
-- Always writes at least one allocation when there is a contributing purchase
-- (including the single-subscription case). Remainder after the walk is folded
-- into the last allocation so sum(allocations) == debitAmount when funds exist.
latestSubscriptionPurchase :: [DSP.SubscriptionPurchase] -> Maybe DSP.SubscriptionPurchase
latestSubscriptionPurchase = lastMay . DL.sortOn (.purchaseTimestamp)

-- | GST-stripped platform fee for a purchase, derived from the plan's cgst/sgst rates.
--   `purchase.planFee` is the gross amount the user paid; `calculatePlatformFeeAttr`
--   splits that into (fee, cgst, sgst). Returns `Nothing` when the plan row is gone.
purchasePlatformFeeNet ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  DSP.SubscriptionPurchase ->
  m (Maybe HighPrecMoney)
purchasePlatformFeeNet purchase = do
  mbPlan <- CQP.findByIdAndPaymentModeWithServiceName purchase.planId Fields.MANUAL PREPAID_SUBSCRIPTION
  pure $ do
    plan_ <- mbPlan
    let (fee, _cgst, _sgst) = Tax.calculatePlatformFeeAttr purchase.planFee plan_
    pure fee

-- | Revenue to recognize when `credits` are consumed from this purchase.
--   revenue = credits × platformFeeNet / purchase.planRideCredit
prepaidRevenueFromPurchase ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  DSP.SubscriptionPurchase ->
  HighPrecMoney ->
  m HighPrecMoney
prepaidRevenueFromPurchase purchase credits = do
  mbFeeNet <- purchasePlatformFeeNet purchase
  let totalCredit = purchase.planRideCredit
  pure $ case mbFeeNet of
    Just feeNet | totalCredit > 0 -> (credits * feeNet) / totalCredit
    _ -> 0

-- | Sum revenue across FIFO allocations; each allocation is attributed to its own purchase.
--   Keeps the per-plan accounting invariant: Σ(ride revenue) + (expiry revenue) = platformFeeNet.
prepaidRevenueFromAllocations ::
  (BeamFlow m r, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  [SubscriptionCreditAllocation] ->
  m HighPrecMoney
prepaidRevenueFromAllocations allocations = do
  perPlanRevenues <- forM allocations $ \alloc -> do
    mbPurchase <- QSP.findByPrimaryKey (Id alloc.subscriptionPurchaseId)
    case mbPurchase of
      Nothing -> pure 0
      Just purchase -> prepaidRevenueFromPurchase purchase alloc.amount
  pure $ sum perPlanRevenues

computeFifoSubscriptionAllocations ::
  HighPrecMoney -> -- debit / settled fare
  HighPrecMoney -> -- wallet balance before debit
  [DSP.SubscriptionPurchase] -> -- ACTIVE, purchaseTimestamp ASC
  [SubscriptionCreditAllocation]
computeFifoSubscriptionAllocations debitAmount balanceBefore sortedActive =
  let allocs = reverse $ go sortedActive debitAmount balanceBefore []
   in case (allocs, debitAmount - sum (map (.amount) allocs)) of
        (a : rest, leftover)
          | leftover > 0 ->
            SubscriptionCreditAllocation
              { subscriptionPurchaseId = a.subscriptionPurchaseId,
                amount = a.amount + leftover
              } :
            rest
        _ -> allocs
  where
    go [] _ _ acc = acc
    go _ remFare _ acc | remFare <= 0 = acc
    go (oldest : rest) remFare bal acc =
      let restCredits = sum $ map (.planRideCredit) rest
          available = max 0 (bal - restCredits)
          takeAmt = min remFare available
       in if takeAmt > 0
            then
              go
                rest
                (remFare - takeAmt)
                (bal - takeAmt)
                ( SubscriptionCreditAllocation
                    { subscriptionPurchaseId = oldest.id.getId,
                      amount = takeAmt
                    } :
                  acc
                )
            else go rest remFare bal acc

-- | FIFO allocations persisted on the SETTLED RideSubscriptionDebit entry for a booking,
--   or the empty list when no settled debit exists yet.
--
--   Used by the end-ride finance block to stay retry-safe: on a retry where the
--   first run settled the debit but crashed before posting revenue, the current
--   wallet balance has already been reduced, so recomputing FIFO allocations from it
--   would under-report (often to zero). The ORIGINAL allocations were preserved on
--   the debit entry at settle time (see 'settleEntryWithBalancesAndAmount'), so
--   reading them back gives the revenue formula the right per-plan slices to use.
settledRideDebitAllocations ::
  (BeamFlow m r) =>
  Text ->
  m [SubscriptionCreditAllocation]
settledRideDebitAllocations bookingId = do
  entries <- getEntriesByReference prepaidRideDebitReferenceType bookingId
  pure $
    fromMaybe [] $ do
      settledEntry <- find (\e -> e.status == SETTLED) entries
      settledEntry.metadataV2 >>= (.subscriptionAllocations)

-- | Amount of a RideSubscriptionDebit attributable to one subscription.
-- Validates sum(allocations) == entry.amount (finance amount is source of truth).
-- On missing/invalid metadata: logWarning and fall back to full entry.amount.
attributableRideDebitAmount ::
  MonadFlow m =>
  Id DSP.SubscriptionPurchase ->
  Lib.Finance.Domain.Types.LedgerEntry.LedgerEntry ->
  m HighPrecMoney
attributableRideDebitAmount (Id subPurchaseId) entry =
  case entry.metadataV2 >>= (.subscriptionAllocations) of
    Just allocs
      | sum (map (.amount) allocs) == entry.amount ->
        pure $ maybe 0 (.amount) $ find (\a -> a.subscriptionPurchaseId == subPurchaseId) allocs
      | otherwise -> do
        logWarning $
          "RideSubscriptionDebit allocation sum mismatch for referenceId="
            <> entry.referenceId
            <> " entry.id="
            <> show entry.id
            <> " entry.amount="
            <> show entry.amount
            <> " allocationSum="
            <> show (sum $ map (.amount) allocs)
            <> "; falling back to full entry.amount"
        pure entry.amount
    Nothing -> pure entry.amount

-- | A ride running longer than tripStartTime + estimatedDuration + this is
-- treated as stuck/abandoned and stops blocking subscription expiry. Matches the
-- 6h "ONGOING_6HRS" cutoff used elsewhere for INPROGRESS rides.
inFlightRideGracePeriod :: Seconds
inFlightRideGracePeriod = 6 * 60 * 60

prepaidSettlementPendingKey :: Text -> Text
prepaidSettlementPendingKey ownerId = "PrepaidSettlementPending:" <> ownerId

prepaidSettlementPendingTtl :: Int
prepaidSettlementPendingTtl = 30 * 60

prepaidSettlementPendingWindow :: NominalDiffTime
prepaidSettlementPendingWindow = 30 * 60

-- | Stored as a hash (field = rideId, value = marked-at) rather than a set, so an entry
-- can be cleared by ride id without knowing its timestamp.
markPrepaidSettlementPending :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Text -> m ()
markPrepaidSettlementPending ownerId rideId = do
  now <- getCurrentTime
  Redis.hSetExp (prepaidSettlementPendingKey ownerId) rideId now prepaidSettlementPendingTtl

clearPrepaidSettlementPending :: (Redis.HedisFlow m r) => Text -> Text -> m ()
clearPrepaidSettlementPending ownerId rideId =
  Redis.hDel (prepaidSettlementPendingKey ownerId) [rideId]

ownerHasRideInFlight ::
  (BeamFlow m r, Redis.HedisFlow m r) =>
  DSP.SubscriptionOwnerType ->
  Text ->
  Maybe UTCTime ->
  m Bool
ownerHasRideInFlight ownerType ownerId mbExpiryDate = do
  pendingSettlements :: [(Text, UTCTime)] <- Redis.hGetAll (prepaidSettlementPendingKey ownerId)
  nowForPending <- getCurrentTime
  let pendingWithinWindow = filter (\(_, markedAt) -> diffUTCTime nowForPending markedAt < prepaidSettlementPendingWindow) pendingSettlements
  if not (null pendingWithinWindow)
    then pure True
    else do
      inProgressRides <- case ownerType of
        DSP.DRIVER -> maybeToList <$> QRide.getInProgressByDriverId (Id ownerId)
        DSP.FLEET_OWNER -> QRide.getInProgressByFleetOwnerId ownerId
      let ownedRides = filter (\ride -> maybe True (ride.createdAt <) mbExpiryDate) inProgressRides
      if null ownedRides
        then pure False
        else do
          bookings <- QRB.findAllByIds (ownedRides <&> (.bookingId))
          now <- getCurrentTime
          let estDurationByBooking = Map.fromList [(b.id, b.estimatedDuration) | b <- bookings]
          pure $ any (rideStillInFlight now estDurationByBooking) ownedRides
  where
    rideStillInFlight now estDurationByBooking ride = case ride.tripStartTime of
      Nothing -> False
      Just startedAt ->
        let estDuration = fromMaybe (Seconds 0) (join $ Map.lookup ride.bookingId estDurationByBooking)
            staleAfter = addUTCTime (secondsToNominalDiffTime (estDuration + inFlightRideGracePeriod)) startedAt
         in now < staleAfter

-- | Handle subscription expiry: compute expired credits, create revenue recognition
-- and credit transfer entries, then mark the subscription as EXPIRED.
-- NOTE: Does NOT activate the next queued purchase's expiry timer.
-- The caller is responsible for calling activateNextQueuedPurchaseExpiry if needed.
-- If the owner has a ride still INPROGRESS, expiry is deferred (no-op): the
-- scheduled job reschedules itself and EndRide re-runs this after the fare debit.
--
-- Returns True iff this call actually performed the ACTIVE -> EXPIRED transition.
-- Callers that cascade to the next queued purchase MUST gate that cascade on this
-- result, not on a pre-call status snapshot (the ride-in-flight check can flip
-- between the caller's own check and this one).
handleSubscriptionExpiries ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    Finance.HasActorInfo m r
  ) =>
  [DSP.SubscriptionPurchase] ->
  m Bool
handleSubscriptionExpiries purchases = do
  expiredFlags <- mapM handleSubscriptionExpiry purchases
  pure $ foldr (||) False expiredFlags

handleSubscriptionExpiry ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    Finance.HasActorInfo m r
  ) =>
  DSP.SubscriptionPurchase ->
  m Bool
handleSubscriptionExpiry stalePurchase = do
  mbFreshPurchase <- QSP.findByPrimaryKey stalePurchase.id
  let purchase = fromMaybe stalePurchase mbFreshPurchase
  rideInFlight <-
    if purchase.status == DSP.ACTIVE
      then ownerHasRideInFlight purchase.ownerType purchase.ownerId purchase.expiryDate
      else pure False
  when rideInFlight $
    logInfo $
      "Deferring subscription expiry for " <> purchase.id.getId <> ": owner " <> purchase.ownerId
        <> " has a ride in progress; expiry will run after the ride ends and its fare is debited."
  let shouldExpire = purchase.status == DSP.ACTIVE && not rideInFlight
  when shouldExpire $ do
    let counterpartyType = case purchase.ownerType of
          DSP.FLEET_OWNER -> counterpartyFleetOwner
          DSP.DRIVER -> counterpartyDriver
        ownerId = purchase.ownerId
        currency = INR -- TODO: derive from merchant config if needed
        merchantId = purchase.merchantId.getId
        merchantOperatingCityId = purchase.merchantOperatingCityId.getId
        referenceId = purchase.id.getId

    prepaidScope <- resolvePrepaidScope purchase.merchantOperatingCityId purchase.vehicleCategory

    -- Fetch all other ACTIVE subscriptions in the same scope (excluding the one being expired)
    allActive <- QSPE.findAllActiveByOwnerAndServiceName ownerId purchase.ownerType PREPAID_SUBSCRIPTION prepaidScope
    let otherActive = filter (\p -> p.id /= purchase.id) allActive
        otherActiveCredits = sum $ map (.planRideCredit) otherActive

    -- Get current balance scoped to the same sub-ledger as the expiring purchase
    mbBalance <- getPrepaidBalanceByOwner counterpartyType ownerId prepaidScope
    let currentBalance = fromMaybe 0 mbBalance
        -- Credits attributable to the expiring subscription
        expiredCredits = max 0 (currentBalance - otherActiveCredits)

    when (expiredCredits > 0) $ do
      -- Strip GST from the purchase price before pro-rating. Otherwise the tax portion
      -- of the unused credits leaks from DEFERRED_REVENUE into SUBSCRIPTION_REVENUE,
      -- breaking Σ(ride revenue) + expiry revenue = platformFeeNet.
      mbFeeNet <- purchasePlatformFeeNet purchase
      let platformFeeNet = fromMaybe purchase.planFee mbFeeNet
          totalPlanCredit = purchase.planRideCredit
          revenueAmount =
            if totalPlanCredit > 0
              then (expiredCredits / totalPlanCredit) * platformFeeNet
              else 0

      mbOwnerAccount <- getOrCreatePrepaidAccount counterpartyType ownerId currency merchantId prepaidScope
      mbSellerLiability <- getOrCreateSellerLiabilityAccount currency merchantId
      mbSellerRevenue <- getOrCreateSellerRevenueAccount currency merchantId
      mbSellerRideCredit <- getOrCreateSellerRideCreditAccount currency merchantId

      case (mbOwnerAccount, mbSellerLiability, mbSellerRevenue, mbSellerRideCredit) of
        (Right ownerAccount, Right _sellerLiability, Right _sellerRevenue, Right sellerRideCredit) -> do
          let ctxOwner = mkPrepaidCtx counterpartyType ownerId currency merchantId merchantOperatingCityId referenceId
          -- 1. Revenue Recognition: Seller Liability -> Seller Revenue
          when (revenueAmount > 0) $
            void $
              postLeg "expiryRevenueRecognition" $
                FinanceM.runFinance (withoutAttribution ctxOwner) $
                  transferWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Revenue Nothing SellerLiability SellerRevenue revenueAmount expiryRevenueRecognitionReferenceType Nothing

          -- 2. Credit Transfer: Owner RideCredit -> Seller RideCredit
          case prepaidSubLedger prepaidScope of
            Nothing ->
              void $
                postLeg "expiryCreditTransfer" $
                  FinanceM.runFinance ctxOwner $
                    transfer PrepaidOwner SellerRideCredit expiredCredits expiryCreditTransferReferenceType Nothing
            Just _ -> do
              -- Scoped prepaid account carries a subLedger PrepaidOwner can't express;
              -- see the module header.
              let creditTransferEntry =
                    LedgerEntryInput
                      { fromAccountId = ownerAccount.id,
                        toAccountId = sellerRideCredit.id,
                        concernedIndividualId = if counterpartyType == counterpartyDriver then Just ownerId else Nothing,
                        amount = expiredCredits,
                        currency = currency,
                        entryType = Lib.Finance.Domain.Types.LedgerEntry.Expense,
                        status = SETTLED,
                        referenceType = expiryCreditTransferReferenceType,
                        referenceId = referenceId,
                        entityReferenceId = Nothing,
                        entityReferenceType = Nothing,
                        metadata = Nothing,
                        merchantId = merchantId,
                        merchantOperatingCityId = merchantOperatingCityId,
                        settlementStatus = Nothing,
                        isOnline = Nothing
                      }
              void $ createEntryWithBalanceUpdate creditTransferEntry
        _ -> do
          logInfo $ "Failed to get accounts for subscription expiry: " <> referenceId
          pure ()

    SubscriptionPurchaseSvc.updateSubscriptionPurchaseStatus purchase DSP.EXPIRED
    logInfo $ "Subscription " <> purchase.id.getId <> " expired. Expired credits: " <> show expiredCredits
    when (purchase.ownerType == DSP.DRIVER) $
      void $
        withTryCatch "decrementOperatorTotalActiveDriversOnSubscriptionExpiry" $ do
          mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = purchase.merchantOperatingCityId.getId}) Nothing
          whenJust mbTransporterConfig $ \tc ->
            AnalyticsExtra.decrementOperatorTotalActiveDriversIfDriverHasNoActiveSubscription tc purchase.ownerId
  pure shouldExpire

-- | After a ride debit, check if the oldest ACTIVE subscription should be marked EXHAUSTED.
-- FIFO logic: if the current balance is at or below the sum of newer subscriptions' credits,
-- the oldest subscription's credits are fully used up.
-- When mbVehicleCategory is set, FIFO scope is restricted to that category's purchases only,
-- ensuring CAB exhaustion does not affect AUTO or BIKE queues.
-- Returns (contributing purchase IDs, whether any were exhausted).
-- If any were exhausted, the caller should call activateNextQueuedPurchaseExpiry
-- and schedule follow-up jobs.
checkAndMarkExhaustedSubscriptions ::
  forall m r.
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  DSP.SubscriptionOwnerType ->
  Maybe DVC.VehicleCategory -> -- Category scope for FIFO isolation (Nothing = pooled)
  m ([Id DSP.SubscriptionPurchase], Bool)
checkAndMarkExhaustedSubscriptions counterpartyType ownerId ownerType mbVehicleCategory = do
  allActive <- QSPE.findAllActiveByOwnerAndServiceName ownerId ownerType PREPAID_SUBSCRIPTION mbVehicleCategory
  mbBalance <- getPrepaidBalanceByOwner counterpartyType ownerId mbVehicleCategory
  let currentBalance = fromMaybe 0 mbBalance
      -- Sort by purchaseTimestamp ASC (already from query), process FIFO
      sorted = DL.sortOn (.purchaseTimestamp) allActive
  go sorted currentBalance [] False
  where
    go :: [DSP.SubscriptionPurchase] -> HighPrecMoney -> [Id DSP.SubscriptionPurchase] -> Bool -> m ([Id DSP.SubscriptionPurchase], Bool)
    go [] _ acc exhausted = pure (acc, exhausted)
    go [single] _ acc exhausted = pure (acc <> [single.id], exhausted) -- Last one is always contributing
    go (oldest : rest) balance acc exhausted = do
      let restCredits = sum $ map (.planRideCredit) rest
      if balance <= restCredits
        then do
          -- Oldest subscription's credits are fully consumed
          SubscriptionPurchaseSvc.updateSubscriptionPurchaseStatus oldest DSP.EXHAUSTED
          logInfo $ "Subscription " <> oldest.id.getId <> " marked EXHAUSTED"
          -- Continue checking (there might be more to exhaust)
          go rest balance (acc <> [oldest.id]) True
        else pure (acc <> [oldest.id], exhausted) -- Oldest is partially consumed

-- | Activate the expiry timer for the next queued subscription purchase.
-- A queued purchase is ACTIVE but has expiryDate = Nothing (its timer hasn't started).
-- Called after an exhaustion or expiry event to cascade to the next FIFO purchase.
-- When mbVehicleCategory is set, only purchases of that category are considered,
-- ensuring that exhausting a CAB purchase triggers the next CAB purchase's timer.
-- Returns Just (purchaseId, expiryDate) if a purchase was activated, Nothing otherwise.
-- The caller is responsible for scheduling the ExpireSubscriptionPurchase job.
activateNextQueuedPurchaseExpiry ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Text -> -- Owner ID
  DSP.SubscriptionOwnerType ->
  Maybe DVC.VehicleCategory -> -- Category scope for FIFO isolation (Nothing = pooled)
  m (Maybe (Id DSP.SubscriptionPurchase, UTCTime))
activateNextQueuedPurchaseExpiry ownerId ownerType mbVehicleCategory = do
  allActive <- QSPE.findAllActiveByOwnerAndServiceName ownerId ownerType PREPAID_SUBSCRIPTION mbVehicleCategory
  let sorted = DL.sortOn (.purchaseTimestamp) allActive
      -- Find first ACTIVE purchase with no expiryDate (queued)
      queued = filter (\p -> isNothing p.expiryDate) sorted
  case queued of
    (nextPurchase : _) -> do
      mbPlan <- QPlan.findByPrimaryKey nextPurchase.planId
      case mbPlan of
        Just plan -> do
          now <- getCurrentTime
          let expiryDate = fmap (\days -> addUTCTime (fromIntegral (days * 60 * 60 * 24)) now) plan.validityInDays
          SubscriptionPurchaseSvc.activateSubscriptionPurchaseExpiry nextPurchase expiryDate (Just now)
          logInfo $ "Activated expiry for queued subscription " <> nextPurchase.id.getId <> " with expiryDate: " <> show expiryDate <> " startDate: " <> show now
          pure $ (nextPurchase.id,) <$> expiryDate
        Nothing -> do
          logInfo $ "Plan not found for queued subscription: " <> nextPurchase.planId.getId
          pure Nothing
    [] -> pure Nothing
