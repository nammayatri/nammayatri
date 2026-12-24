{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the

 GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
 -}

module SharedLogic.Allocator.Jobs.Settlement.SAPReportDispatch
  ( runSAPJournalDispatchJob,
  )
where

import Data.List (nub, sort)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Domain.Types.BapMetadata (BapMetadata (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.External.Encryption ()
import qualified Kernel.External.SAP.Config as SAPConfig
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.JournalEntryTransaction as JET
import qualified Lib.Finance.Domain.Types.SapJournalEntry as SJE
import qualified Lib.Finance.Domain.Types.StateTransition as ST
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.DB.Table (SchedulerJobT)
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import SharedLogic.Allocator (AllocatorJobType (..), DispatchCategory (..), SAPJournalDispatchJobData (..))
import SharedLogic.Allocator.Jobs.Settlement.RideRevenueTotals
import SharedLogic.Allocator.Jobs.Settlement.SAPDispatchBuilders
import SharedLogic.Allocator.Jobs.Settlement.SAPDispatchCommon
import SharedLogic.Allocator.Jobs.Settlement.SubscriptionTotals (PGSettlementTotals (..), PGSettlementTransactionRow (..), SubscriptionTotals (..), SubscriptionTransactionRow (..), fetchPGSettlementTotals, fetchSubscriptionTotals)
import qualified SharedLogic.Finance.Prepaid as Prepaid
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.BapMetadata as QBapMetadata
import Tools.Error

-- ---------------------------------------------------------------------------
-- Category-specific totals (bridges fetch → dispatch across heterogeneous types)
-- ---------------------------------------------------------------------------

data CategoryTotals
  = SubscriptionData (SubscriptionTotals, [SubscriptionTransactionRow])
  | PGData (PGSettlementTotals, [PGSettlementTransactionRow], [PGSettlementTransactionRow], [PGSettlementTransactionRow])
  | RideFareRevRecData (M.Map Text (RideFareRevRecTotals, [RideRevenueTransactionRow])) (RideFareRevRecTotals, [RideRevenueTransactionRow])
  | BuyerAppSettlementData (M.Map Text (BuyerAppSettlementTotals, [RideRevenueTransactionRow]))
  | PayoutData (PayoutEventTotals, [RideRevenueTransactionRow])
  | TdsData (TdsTotals, [RideRevenueTransactionRow], [RideRevenueTransactionRow])
  | LedgerAdjData [(LedgerAdjustmentJVConfig, (PayoutEventTotals, [RideRevenueTransactionRow]))]
  | SubscriptionRevenueData (SubscriptionRevenueTotals, [RideRevenueTransactionRow])

-- ---------------------------------------------------------------------------
-- Generic SAP Journal Dispatch Job
-- ---------------------------------------------------------------------------

runSAPJournalDispatchJob ::
  (SAPJobConstraints m r c) =>
  Job 'SAPJournalDispatch ->
  m ExecutionResult
runSAPJournalDispatchJob Job {id, jobInfo} = do
  let jobData = jobInfo.jobData
      cats = sort (nub jobData.dispatchCategories)
      catsLabel = T.intercalate "," (map show cats)
  runSAPDispatchShell
    id.getId
    SAPDispatchShellCfg
      { lockKeyPrefix = "SAPJournalDispatch:" <> catsLabel,
        idempotencyJobType = "SAPJournalDispatch:" <> catsLabel,
        jobLabel = "journal [" <> catsLabel <> "]"
      }
    (mkParams jobData)
    (scheduleNextSAPJournalDispatchJob cats)
    ( \sapCfg token params -> do
        merchantOperatingCity <- CQMOC.findById params.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound params.merchantOperatingCityId.getId)
        let currency = merchantOperatingCity.currency
            mocIdText = params.merchantOperatingCityId.getId
            dayStr = localDispatchDay params
        totalsByKey <- prefetchTotalsForCategoryByKey cats params
        results <- forM cats $ \cat -> do
          totals <- M.lookup (canonicalFetchKey cat) totalsByKey & fromMaybeM (InternalError $ "SAPJournalDispatch: no cached totals for " <> show cat)
          withCategoryClaim mocIdText dayStr (show cat) False $ \claimToken ->
            dispatchByCategory cat sapCfg token params currency totals mocIdText dayStr claimToken
        pure $ and results
    )
  where
    prefetchTotalsForCategoryByKey dispatchCats params =
      M.fromList
        <$> forM
          (nub (map canonicalFetchKey dispatchCats))
          ( \key ->
              (key,) <$> fetchTotalsForCategory key params.merchantId params.merchantOperatingCityId params.startTime params.endTime
          )

-- ---------------------------------------------------------------------------
-- Step 1: Category-specific totals fetch
-- ---------------------------------------------------------------------------

fetchTotalsForCategory ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r
  ) =>
  DispatchCategory ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m CategoryTotals
fetchTotalsForCategory cat mId mocId fromTime toTime = case cat of
  SubscriptionPurchaseDispatch -> SubscriptionData <$> fetchSubscriptionTotals mocId fromTime toTime
  PGOrderDispatch -> PGData <$> fetchPGSettlementTotals mId.getId mocId fromTime toTime
  PGRefundDispatch -> PGData <$> fetchPGSettlementTotals mId.getId mocId fromTime toTime
  PGChargebackDispatch -> PGData <$> fetchPGSettlementTotals mId.getId mocId fromTime toTime
  OnlineRideRevRecDispatch -> uncurry RideFareRevRecData <$> fetchRideFareRevRecTotals mocId fromTime toTime
  OfflineCashRideDispatch -> uncurry RideFareRevRecData <$> fetchRideFareRevRecTotals mocId fromTime toTime
  DriverEarningAccrualDispatch -> uncurry RideFareRevRecData <$> fetchRideFareRevRecTotals mocId fromTime toTime
  BuyerAppSettlementDispatch -> BuyerAppSettlementData <$> fetchBuyerAppSettlementTotalsByBapId mocId fromTime toTime
  PayoutInitiatedDispatch -> PayoutData <$> fetchPayoutEventTotals mocId ST.INITIATE fromTime toTime
  PayoutSettledDispatch -> PayoutData <$> fetchPayoutEventTotals mocId ST.SETTLE_AT_BANK fromTime toTime
  PayoutFailedDispatch -> PayoutData <$> fetchPayoutEventTotals mocId ST.FAIL fromTime toTime
  PayoutReversedDispatch -> PayoutData <$> fetchPayoutEventTotals mocId ST.REVERSE fromTime toTime
  TdsReimbursementDispatch -> TdsData <$> fetchTdsTotals mocId fromTime toTime
  LedgerAdjustmentDispatch -> do
    adjs <- forM ledgerAdjustmentJVConfigs $ \cfg -> do
      t <- fetchLedgerAdjustmentTotals mocId cfg.category cfg.referenceType fromTime toTime
      pure (cfg, t)
    pure $ LedgerAdjData adjs
  SubscriptionRideRevenueDispatch -> SubscriptionRevenueData <$> fetchSubscriptionRevenueTotals Prepaid.subscriptionRideReferenceType mocId fromTime toTime
  SubscriptionExpiryRevenueDispatch -> SubscriptionRevenueData <$> fetchSubscriptionRevenueTotals Prepaid.expiryRevenueRecognitionReferenceType mocId fromTime toTime

canonicalFetchKey :: DispatchCategory -> DispatchCategory
canonicalFetchKey = \case
  PGRefundDispatch -> PGOrderDispatch
  PGChargebackDispatch -> PGOrderDispatch
  OfflineCashRideDispatch -> OnlineRideRevRecDispatch
  DriverEarningAccrualDispatch -> OnlineRideRevRecDispatch
  cat -> cat

-- ---------------------------------------------------------------------------
-- Step 2: Dispatch = resolve BAP names → mkJVSpecs → postJV
-- ---------------------------------------------------------------------------

dispatchByCategory ::
  ( BeamFlow m r,
    EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    CoreMetrics m,
    Finance.HasActorInfo m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  DispatchCategory ->
  SAPConfig.SAPServiceConfig ->
  Text ->
  SAPDispatchJobParams ->
  Currency ->
  CategoryTotals ->
  Text -> -- mocIdText (for claim verify)
  Text -> -- dayStr (for claim verify)
  Text -> -- claimToken from withCategoryClaim
  m Bool
dispatchByCategory cat sapCfg token params currency totals mocIdText dayStr claimToken = do
  bapNameMap <- resolveBapNamesFromTotals totals
  specs <- mkJVSpecs cat params.merchantId params.merchantOperatingCityId currency totals bapNameMap
  let catLabel = show cat
  and
    <$> forM
      specs
      ( \spec -> do
          stillOwned <- refreshCategoryClaim mocIdText dayStr catLabel claimToken
          if not stillOwned
            then do
              logWarning $
                "SAP dispatch: category " <> catLabel <> " claim lost mid-flight for mocId=" <> mocIdText
                  <> " day="
                  <> dayStr
                  <> ", aborting JV post to avoid duplicates"
              pure False
            else postJV sapCfg token params currency spec
      )

-- ---------------------------------------------------------------------------
-- BAP name resolution (only for bap-grouped categories)
-- ---------------------------------------------------------------------------

resolveBapNamesFromTotals ::
  (CacheFlow m r, EsqDBFlow m r, BeamFlow m r) =>
  CategoryTotals ->
  m (M.Map Text Text)
resolveBapNamesFromTotals (RideFareRevRecData onlineMap _) = resolveBapNames (M.keys onlineMap)
resolveBapNamesFromTotals (BuyerAppSettlementData settlementMap) = resolveBapNames (M.keys settlementMap)
resolveBapNamesFromTotals _ = pure M.empty

resolveBapNames ::
  (CacheFlow m r, EsqDBFlow m r, BeamFlow m r) =>
  [Text] ->
  m (M.Map Text Text)
resolveBapNames [] = pure M.empty
resolveBapNames bapIds = do
  metas <- QBapMetadata.findAllBySubscriberIdsAndDomain (Just (show Context.MOBILITY)) (Id <$> bapIds)
  pure $ M.fromList [(meta.id.getId, meta.name) | meta <- metas]

-- ---------------------------------------------------------------------------
-- mkJVSpecs: build specs from category totals (uses mkSpec for common pattern)
-- ---------------------------------------------------------------------------

mkJVSpecs ::
  (BeamFlow m r, Finance.HasActorInfo m r, MonadFlow m) =>
  DispatchCategory ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Currency ->
  CategoryTotals ->
  M.Map Text Text ->
  m [JVSpec m]
mkJVSpecs cat mId mocId currency totals bapNameMap = case (cat, totals) of
  (SubscriptionPurchaseDispatch, SubscriptionData subData) ->
    pure $ mkSubscriptionPurchaseSpecs mId mocId currency subData
  (PGOrderDispatch, PGData (pgTotals, orderRows, _, _)) ->
    pure $ mkPGSpec pgOrderLabel SJE.Order pgTotals.totalOrderAmount pgTotals.orderCount orderRows
  (PGRefundDispatch, PGData (pgTotals, _, refundRows, _)) ->
    pure $ mkPGSpec pgRefundLabel SJE.Refund pgTotals.totalRefundAmount pgTotals.refundCount refundRows
  (PGChargebackDispatch, PGData (pgTotals, _, _, chargebackRows)) ->
    pure $ mkPGSpec pgChargebackLabel SJE.Chargeback pgTotals.totalChargebackAmount pgTotals.chargebackCount chargebackRows
  (OnlineRideRevRecDispatch, RideFareRevRecData onlineMap _) ->
    pure $ mkOnlineRideRevRecSpecsByBapId mId mocId currency onlineMap bapNameMap
  (OfflineCashRideDispatch, RideFareRevRecData _ (offlineTotals, offlineRows)) ->
    pure [mkSpec offlineCashRideLabel SJE.RideFareRevenue JET.Booking (offlineCashTaxRecoveryLegs offlineTotals) offlineTotals.txnCount offlineRows noHeaderAttrs]
  (BuyerAppSettlementDispatch, BuyerAppSettlementData settlementMap) ->
    pure $ mkBuyerAppSettlementSpecsByBapId mId mocId currency settlementMap bapNameMap
  (DriverEarningAccrualDispatch, RideFareRevRecData onlineMap _) ->
    pure $ mkDriverEarningAccrualSpecsByBapId mId mocId currency onlineMap bapNameMap
  (PayoutInitiatedDispatch, PayoutData (piTotals, piRows)) ->
    pure [mkSpec payoutInitiatedLabel SJE.DriverPayout JET.Payout [JVLeg driverBalanceAcct Debit piTotals.totalAmount, JVLeg payoutClearingAcct Credit piTotals.totalAmount] piTotals.txnCount piRows noHeaderAttrs]
  (PayoutSettledDispatch, PayoutData (psTotals, psRows)) ->
    pure [mkSpec payoutSettledAtBankLabel SJE.DriverPayout JET.Payout [JVLeg payoutClearingAcct Debit psTotals.totalAmount, JVLeg bankAcctOutgoing Credit psTotals.totalAmount] psTotals.txnCount psRows noHeaderAttrs]
  (PayoutFailedDispatch, PayoutData (pfTotals, pfRows)) ->
    pure [mkSpec payoutFailedLabel SJE.DriverPayout JET.Payout [JVLeg payoutClearingAcct Debit pfTotals.totalAmount, JVLeg driverBalanceAcct Credit pfTotals.totalAmount] pfTotals.txnCount pfRows noHeaderAttrs]
  (PayoutReversedDispatch, PayoutData (prTotals, prRows)) ->
    pure [mkSpec payoutReversalLabel SJE.DriverPayout JET.Payout [JVLeg bankAcctIncoming Debit prTotals.totalAmount, JVLeg driverBalanceAcct Credit prTotals.totalAmount] prTotals.txnCount prRows noHeaderAttrs]
  (TdsReimbursementDispatch, TdsData (tdsTotals, _deductionRows, reimbursementRows)) ->
    pure [mkSpec tdsReimbursementLabel SJE.TDS JET.TdsReimbursementRequest [JVLeg tdsReceivableAcct Debit tdsTotals.reimbursementAmount, JVLeg driverBalanceAcct Credit tdsTotals.reimbursementAmount] tdsTotals.reimbursementCount reimbursementRows noHeaderAttrs]
  (LedgerAdjustmentDispatch, LedgerAdjData ledgerAdjs) ->
    pure $ mkLedgerAdjustmentSpecs mId mocId currency ledgerAdjs
  (SubscriptionRideRevenueDispatch, SubscriptionRevenueData (rideSubTotals, rideSubRows)) ->
    pure [mkSpec subscriptionRideRevenueLabel SJE.RevenueRecognition JET.SubscriptionPurchase (subscriptionRevenueLegs rideSubTotals) rideSubTotals.txnCount rideSubRows noHeaderAttrs]
  (SubscriptionExpiryRevenueDispatch, SubscriptionRevenueData (expirySubTotals, expirySubRows)) ->
    pure [mkSpec subscriptionExpiryRevenueLabel SJE.RevenueRecognition JET.SubscriptionPurchase (subscriptionRevenueLegs expirySubTotals) expirySubTotals.txnCount expirySubRows noHeaderAttrs]
  (mismatchCat, _) ->
    throwError $ SAPCategoryTotalsShapeMismatch (show mismatchCat)
  where
    mkSpec label txnType refType legs txnCount rows attrs =
      JVSpec
        { label,
          legs,
          transactionType = txnType,
          txnCount,
          headerAttrs = attrs,
          bapId = Nothing,
          bapName = Nothing,
          saveRows = \sapEntryId sapBatchId -> saveRevenueRecognitionTransactions mId mocId sapEntryId sapBatchId label refType txnType currency rows
        }

    mkSpecWithSave label txnType legs txnCount attrs saveRowsFn =
      JVSpec
        { label,
          legs,
          transactionType = txnType,
          txnCount,
          headerAttrs = attrs,
          bapId = Nothing,
          bapName = Nothing,
          saveRows = saveRowsFn
        }

    mkPGSpec lbl txnType amount count pgRows =
      [ mkSpecWithSave
          lbl
          txnType
          [JVLeg bankAcctIncoming Debit amount, JVLeg pgClearingAcct Credit amount]
          count
          noHeaderAttrs
          (\sapEntryId batchId -> savePGSettlementTransactions mId mocId sapEntryId batchId currency pgRows)
      ]

-- ---------------------------------------------------------------------------
-- Schedule next / param conversion
-- ---------------------------------------------------------------------------

scheduleNextSAPJournalDispatchJob ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    JobCreatorEnv r,
    HasSchemaName SchedulerJobT,
    HasField "schedulerType" r SchedulerType
  ) =>
  [DispatchCategory] ->
  NextSAPDispatchSchedule ->
  m ()
scheduleNextSAPJournalDispatchJob cats NextSAPDispatchSchedule {scheduleAfter, minScheduleTime, maxScheduleTime, jobParams} =
  JC.createJobInWithCheck @_ @'SAPJournalDispatch (Just jobParams.merchantId) (Just jobParams.merchantOperatingCityId) scheduleAfter minScheduleTime maxScheduleTime "SAPJournalDispatch" (Just 1) (mkJobData cats jobParams)

mkParams :: SAPJournalDispatchJobData -> SAPDispatchJobParams
mkParams SAPJournalDispatchJobData {dispatchCategories = _, ..} = SAPDispatchJobParams {..}

mkJobData :: [DispatchCategory] -> SAPDispatchJobParams -> SAPJournalDispatchJobData
mkJobData cats SAPDispatchJobParams {..} = SAPJournalDispatchJobData {dispatchCategories = cats, ..}
