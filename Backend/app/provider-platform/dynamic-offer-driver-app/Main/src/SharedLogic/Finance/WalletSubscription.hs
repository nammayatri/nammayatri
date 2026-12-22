{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Collecting a subscription driver_fee from the driver wallet (wallet-subscription cities):
--   the nightly fee and, once, every pending due moved in at switch-over. The wallet may go
--   negative. Each fee is posted at most once (reference = driver fee id) and is marked paid
--   only after the ledger post, so a retry never debits twice and never marks an unpaid fee.
module SharedLogic.Finance.WalletSubscription
  ( WalletDebitKind (..),
    walletCollectedBy,
    walletReferenceSubscriptionFee,
    walletReferenceSubscriptionTax,
    walletReferenceSubscriptionPenalty,
    walletReferenceMigratedDues,
    walletReferenceMigratedDuesTax,
    walletReferenceMigratedDuesPenalty,
    walletReferenceAutopayRecharge,
    walletReferenceLatePaymentCredit,
    walletReferenceBehaviourPenalty,
    resolveWalletOwner,
    debitDriverFeeFromWallet,
    walletDebitIncomplete,
    walletDebitStarted,
    debitBehaviourPenaltyFromWallet,
    creditWalletForPaidDriverFees,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified Domain.Types.DriverFee as DDF
import qualified Domain.Types.Invoice as INV
import qualified Domain.Types.Person as DP
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Domain.Types.TransporterConfig as DTC
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance hiding (runFinance)
import qualified Lib.Finance.FinanceM as FinanceCtx (FinanceCtx (..))
import Lib.Finance.Invoice.Email (currencySymbol)
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import SharedLogic.Finance.PostActions (PostActionsEnv, runFinance)
import qualified SharedLogic.Finance.PostpaidFeeInvoice as PostpaidFeeInvoice
import SharedLogic.Finance.Wallet (buildDriverChargeCtx)
import SharedLogic.Finance.WalletAccount (resolveWalletOwner)
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.Invoice as QINV
import qualified Storage.Queries.Person as QPerson
import Tools.Notifications (buildMerchantPNContentWithFallback, sendNotificationToDriver)

data WalletDebitKind = DailySubscription | MigratedDues
  deriving (Show, Eq)

-- | driver_fee.collected_by for fees paid from the wallet.
walletCollectedBy :: Text
walletCollectedBy = "WALLET"

walletReferenceSubscriptionFee, walletReferenceSubscriptionPenalty :: Text
walletReferenceSubscriptionFee = "WalletSubscriptionFee"
walletReferenceSubscriptionPenalty = "WalletSubscriptionPenalty"

walletReferenceSubscriptionTax :: Tax.Regime -> Text
walletReferenceSubscriptionTax taxRegime = case taxRegime of
  Tax.VAT -> "WalletSubscriptionVAT"
  Tax.GST -> "WalletSubscriptionGST"

walletReferenceMigratedDues, walletReferenceMigratedDuesPenalty :: Text
walletReferenceMigratedDues = "WalletMigratedDues"
walletReferenceMigratedDuesPenalty = "WalletMigratedDuesPenalty"

walletReferenceMigratedDuesTax :: Tax.Regime -> Text
walletReferenceMigratedDuesTax taxRegime = case taxRegime of
  Tax.VAT -> "WalletMigratedDuesVAT"
  Tax.GST -> "WalletMigratedDuesGST"

walletReferenceAutopayRecharge, walletReferenceLatePaymentCredit :: Text
walletReferenceAutopayRecharge = "WalletAutopayRecharge"
walletReferenceLatePaymentCredit = "WalletLatePaymentCredit"

-- | A penalty charged straight to the wallet at the moment it is decided (behaviour engine CHARGE_FEE).
walletReferenceBehaviourPenalty :: Text
walletReferenceBehaviourPenalty = "WalletBehaviourPenalty"

referenceTypes :: Tax.Regime -> WalletDebitKind -> (Text, Text, Text)
referenceTypes taxRegime = \case
  DailySubscription -> (walletReferenceSubscriptionFee, walletReferenceSubscriptionTax taxRegime, walletReferenceSubscriptionPenalty)
  MigratedDues -> (walletReferenceMigratedDues, walletReferenceMigratedDuesTax taxRegime, walletReferenceMigratedDuesPenalty)

-- | The three amounts a fee is debited as: its platform fee, the GST on it (cgst + sgst + govt charges)
--   and any cancellation penalty folded onto it, in paise. The nightly run debits the fee before it is
--   read back, so its split of a GST-inclusive total is unrounded (38.1355.. + 6.8644..). The total is
--   what the driver owes, so it is rounded once and kept; the GST parts are rounded (as the fee row
--   stores them) and the fee is the rest. Rounding the fee on its own could add a paisa (a ₹20 plan:
--   16.95 + 1.53 + 1.53 = 20.01).
feeDebitAmounts :: DDF.DriverFee -> (HighPrecMoney, HighPrecMoney, HighPrecMoney)
feeDebitAmounts fee =
  ( total - gst,
    gst,
    paise (fromMaybe 0 fee.cancellationPenaltyAmount)
  )
  where
    paise = roundHighPrecMoney @HighPrecMoney 2
    gst = paise fee.platformFee.cgst + paise fee.platformFee.sgst + paise fee.govtCharges
    total = paise (fee.platformFee.fee + fee.platformFee.cgst + fee.platformFee.sgst + fee.govtCharges)

-- | Which of a fee's three debit components have no ledger entry yet, under either debit kind (a fee
--   debited as a nightly fee must never be debited again as migrated dues, or the reverse). The three
--   transfers are separate postings, not one transaction, so a crash can leave some of them: each
--   component is judged on its own reference type, all from one read of the fee's entries.
missingDebitComponents ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, BeamFlow m r) =>
  Tax.Regime ->
  DDF.DriverFee ->
  m (Bool, Bool, Bool)
missingDebitComponents taxRegime fee = do
  let (dailyFee, dailyTax, dailyPenalty) = referenceTypes taxRegime DailySubscription
      (migratedFee, migratedTax, migratedPenalty) = referenceTypes taxRegime MigratedDues
  posted <- getEntriesByReferenceId fee.id.getId
  let isPosted refTypes = any (\entry -> entry.referenceType `elem` refTypes) posted
  pure
    ( not (isPosted [dailyFee, migratedFee]),
      not (isPosted [dailyTax, migratedTax]),
      not (isPosted [dailyPenalty, migratedPenalty])
    )

-- | True when a fee has a component with a non-zero amount that is not in the ledger: nothing posted
--   yet, or only part of it.
walletDebitIncomplete ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, BeamFlow m r) =>
  DTC.TransporterConfig ->
  DDF.DriverFee ->
  m Bool
walletDebitIncomplete transporterConfig fee = do
  let taxRegime = fromMaybe Tax.GST transporterConfig.taxConfig.taxRegime
  (feeMissing, gstMissing, penaltyMissing) <- missingDebitComponents taxRegime fee
  let (feeAmount, gstAmount, penaltyAmount) = feeDebitAmounts fee
  pure $ (feeAmount > 0 && feeMissing) || (gstAmount > 0 && gstMissing) || (penaltyAmount > 0 && penaltyMissing)

-- | True when any of a fee's debit components is already in the ledger: a debit began, perhaps without
--   finishing, at the amounts the fee had then, so the fee must keep those amounts until it is cleared.
walletDebitStarted ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, BeamFlow m r) =>
  DTC.TransporterConfig ->
  DDF.DriverFee ->
  m Bool
walletDebitStarted transporterConfig fee = do
  let taxRegime = fromMaybe Tax.GST transporterConfig.taxConfig.taxRegime
  (feeMissing, gstMissing, penaltyMissing) <- missingDebitComponents taxRegime fee
  pure $ not (feeMissing && gstMissing && penaltyMissing)

-- | Debit one fee (platform fee → SellerRevenue, GST → GovtIndirect, any folded penalty →
--   OwnerExpense), then mark it CLEARED (collected_by = WALLET). The ledger entries (reference =
--   driver fee id) are the record of the payment; the postpaid tax invoice (SubscriptionFee, mode
--   WALLET) is issued after, when the city has invoiceConfig.enablePostpaidFeeInvoice on. Migrated
--   dues also have their old invoices deactivated, which kills any open payment link.
debitDriverFeeFromWallet ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    BeamFlow m r,
    HasActorInfo m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r
  ) =>
  DTC.TransporterConfig ->
  WalletDebitKind ->
  DDF.DriverFee ->
  m ()
debitDriverFeeFromWallet transporterConfig kind fee = do
  (counterpartyType, ownerId) <- resolveWalletOwner fee.fleetOwnerId (cast fee.driverId)
  let taxRegime = fromMaybe Tax.GST transporterConfig.taxConfig.taxRegime
      (feeRef, taxRef, penaltyRef) = referenceTypes taxRegime kind
      (feeAmount, gstAmount, penaltyAmount) = feeDebitAmounts fee
      chargeCtx = buildDriverChargeCtx counterpartyType ownerId fee.merchantId.getId fee.merchantOperatingCityId.getId fee.currency fee.id.getId (fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck)
      ctx = chargeCtx {FinanceCtx.concernedIndividualId = Just fee.driverId.getId}
  withOwnerLock ownerId $ do
    -- Each component is posted only if it is not already in the ledger (under either kind), so a retry after
    -- a crash between the three transfers posts exactly what is missing and never debits twice.
    (feeMissing, gstMissing, penaltyMissing) <- missingDebitComponents taxRegime fee
    let postFee = feeMissing && feeAmount > 0
        postGst = gstMissing && gstAmount > 0
        postPenalty = penaltyMissing && penaltyAmount > 0
    when (postFee || postGst || postPenalty) $ do
      result <- runFinance ctx $ do
        when postFee $ void $ transfer OwnerLiability SellerRevenue feeAmount feeRef Nothing
        when postGst $ void $ transfer OwnerLiability GovtIndirect gstAmount taxRef Nothing
        when postPenalty $ void $ transfer OwnerLiability OwnerExpense penaltyAmount penaltyRef Nothing
      case result of
        Left err -> throwError $ InternalError ("Wallet debit failed for driver fee " <> fee.id.getId <> ": " <> show err)
        Right _ -> logInfo $ "Debited driver fee " <> fee.id.getId <> " (" <> show kind <> ") from wallet of " <> ownerId
    -- Only after the ledger post: a crash in between retries into the missing-components check. Still under
    -- the wallet lock, so two jobs on the same fee can't interleave here.
    now <- getCurrentTime
    QDF.updateCollectedPaymentStatus DDF.CLEARED (Just walletCollectedBy) now Nothing fee.id
    -- A migrated due's old invoices are deactivated, which kills any open payment link for it.
    when (kind == MigratedDues) $
      QINV.updateInvoiceStatusByDriverFeeIdsAndMbPaymentMode INV.INACTIVE [fee.id] Nothing
  -- The debit is done by here: an error in the invoice step must not report the debit as failed.
  when (fromMaybe False (transporterConfig.invoiceConfig >>= (.enablePostpaidFeeInvoice))) $ do
    invoiceRes <- withTryCatch "debitDriverFeeFromWallet:postpaidFeeInvoice" $ do
      mbWalletOwner <- QPerson.findById (Id ownerId)
      whenJust mbWalletOwner $ \walletOwner ->
        PostpaidFeeInvoice.createPostpaidFeeInvoice transporterConfig walletOwner fee.id.getId Nothing PostpaidFeeInvoice.PostpaidWallet [fee]
    case invoiceRes of
      Left err -> logError $ "debitDriverFeeFromWallet: postpaid fee invoice failed for fee " <> fee.id.getId <> ": " <> show err
      Right () -> pure ()

debitBehaviourPenaltyFromWallet ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    BeamFlow m r,
    HasActorInfo m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r
  ) =>
  DTC.TransporterConfig ->
  Text ->
  Text ->
  Id DP.Person ->
  HighPrecMoney ->
  Text ->
  m ()
debitBehaviourPenaltyFromWallet transporterConfig merchantIdText merchantOpCityIdText driverId penaltyMoney penaltyChargeRef = do
  (counterpartyType, ownerId) <- resolveWalletOwner Nothing driverId
  let ctx = buildDriverChargeCtx counterpartyType ownerId merchantIdText merchantOpCityIdText transporterConfig.currency penaltyChargeRef (fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck)
  withOwnerLock ownerId $ do
    existing <- getEntriesByReference walletReferenceBehaviourPenalty penaltyChargeRef
    when (null existing) $ do
      result <- runFinance ctx $ void $ transfer OwnerLiability OwnerExpense penaltyMoney walletReferenceBehaviourPenalty Nothing
      case result of
        Left err -> throwError $ InternalError ("Wallet penalty debit failed for driver " <> driverId.getId <> " charge " <> penaltyChargeRef <> ": " <> show err)
        Right _ -> logInfo $ "Debited penalty " <> penaltyChargeRef <> " of " <> show penaltyMoney <> " from wallet of " <> ownerId

-- | Called by 'processPayment' once a payment order succeeds, with the fees as they were before
--   it marked them CLEARED:
--
--   * a WALLET_TOPUP fee (Autopay recharge) is credited to the driver's own wallet -- the money
--     came from the driver's mandate, so it never lands in a fleet wallet;
--   * a fee already collected from the wallet (a migrated due, paid late through an old link or
--     a late webhook) is credited back to the wallet that was debited, instead of being collected
--     twice.
--
--   Each credit is posted at most once (reference checked under the wallet lock).
creditWalletForPaidDriverFees ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    BeamFlow m r,
    HasActorInfo m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r
  ) =>
  DTC.TransporterConfig ->
  DP.Person ->
  Text ->
  [DDF.DriverFee] ->
  m ()
creditWalletForPaidDriverFees transporterConfig driver paymentOrderId feesBeforePayment = do
  -- processPayment marks the fee CLEARED before calling this, so a retry after a failed credit sees it
  -- CLEARED already. Idempotency comes from the reference check in creditWallet, not from the status --
  -- which also means an INACTIVE recharge counts: a charge that timed out client-side was marked INACTIVE,
  -- but if the gateway did charge the mandate the paid order is the proof, and it must be credited.
  let recharges = filter ((== DDF.WALLET_TOPUP) . (.feeType)) feesBeforePayment
      latePaidWalletFees = filter (\df -> df.status == DDF.CLEARED && df.collectedBy == Just walletCollectedBy) feesBeforePayment
  forM_ recharges $ \fee -> do
    void $ creditWallet (DRIVER, fee.driverId.getId) walletReferenceAutopayRecharge fee.id.getId fee
    -- The credit exists now (posted by this delivery or an earlier one). The push goes out once per recharge,
    -- marked separately from the credit: a delivery that stopped after crediting still notifies on the retry.
    firstNotification <- Redis.setNxExpire ("WalletAutopayRechargeNotified:" <> fee.id.getId) (7 * 24 * 3600) True
    when firstNotification $
      fork "wallet autopay recharge notification" $ do
        content <- buildMerchantPNContentWithFallback driver.merchantOperatingCityId driver.language DriverPush_Wallet_AutopayRecharged [("amount", show (feeAmount fee))] ("Wallet recharged", currencySymbol fee.currency <> show (feeAmount fee) <> " has been added to your wallet by Autopay.")
        sendNotificationToDriver driver.merchantOperatingCityId FCM.SHOW Nothing FCM.DRIVER_NOTIFY content driver driver.deviceToken
  forM_ latePaidWalletFees $ \fee -> do
    owner <- resolveWalletOwner fee.fleetOwnerId (cast fee.driverId)
    void $ creditWallet owner walletReferenceLatePaymentCredit (paymentOrderId <> ":" <> fee.id.getId) fee
  where
    feeAmount fee = fee.platformFee.fee + fee.platformFee.cgst + fee.platformFee.sgst + fee.govtCharges + fromMaybe 0 fee.cancellationPenaltyAmount
    creditWallet (counterpartyType, ownerId) referenceType referenceId fee =
      withOwnerLock ownerId $ do
        existing <- getEntriesByReference referenceType referenceId
        if not (null existing)
          then pure False
          else do
            let chargeCtx = buildDriverChargeCtx counterpartyType ownerId fee.merchantId.getId fee.merchantOperatingCityId.getId fee.currency referenceId (fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck)
                ctx = chargeCtx {FinanceCtx.concernedIndividualId = Just fee.driverId.getId}
            result <- runFinance ctx $ void $ transfer PlatformAsset OwnerLiability (feeAmount fee) referenceType Nothing
            case result of
              Left err -> throwError $ InternalError ("Wallet credit failed for driver fee " <> fee.id.getId <> ": " <> show err)
              Right _ -> do
                logInfo $ "Credited " <> referenceType <> " for driver fee " <> fee.id.getId <> " to wallet of " <> ownerId
                pure True
