{-# OPTIONS_GHC -Wno-orphans #-}

{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.DriverWallet
  ( getWalletBalance,
    getWalletTransactions,
    groupLedgerItems,
    lineStatus,
    scheduledAutopayLine,
    walletHistoryItems,
    walletItemNamer,
    translatedRowItemName,
    pdnNoticePeriod,
    walletBalanceAt,
    planFeeReferenceTypes,
    getWalletTransactions',
    getWalletTransactionHistory,
    getWalletTransactionHistory',
    getWalletLedgerHistory,
    getWalletLedgerHistory',
    buildWalletLedgerResponse,
    allWalletReferences,
    postWalletPayout,
    postWalletTopup,
    clearDuesByWalletTopup,
    recordAirportCashRecharge,
    getWalletPayoutHistory,
    counterpartyFromRole,
    mkDriverWalletFinanceCtx,
    isVatMerchant,
  )
where

import qualified API.Types.UI.DriverWallet as DriverWallet
import qualified API.Types.UI.DriverWallet as WalletAggregateBucket (WalletAggregateBucket (..))
import qualified API.Types.UI.DriverWallet as WalletItem (WalletItem (..))
import qualified API.Types.UI.DriverWallet as WalletItemGroup (WalletItemGroup (..))
import qualified API.Types.UI.DriverWallet as WalletLedgerEntryItem (WalletLedgerEntryItem (..))
import qualified API.Types.UI.DriverWallet as WalletPayoutConfig (WalletPayoutConfig (..))
import qualified API.Types.UI.DriverWallet as WalletTransactionHistoryItem (WalletTransactionHistoryItem (..))
import qualified BecknV2.OnDemand.FareBreakup.SubItems as SubItems
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Data.List (nub, partition, span)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Time
import qualified Data.Time.Calendar as Cal
import qualified Domain.Action.UI.Payout as UIPayout
import Domain.Action.UI.Plan hiding (mkDriverFee)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.DriverFee as DDF
import Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverPlan as Fields
import Domain.Types.Extra.MerchantPaymentMethod (isOnlinePaymentInstrument)
import Domain.Types.Extra.TransporterConfig (WalletItemGroupNode)
import "beckn-spec" Domain.Types.Invoice (InvoiceType (..), IssuedToType (..))
import qualified Domain.Types.Mandate as Fields
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Notification as Fields
import qualified Domain.Types.Person as DP
import Domain.Types.Plan (ServiceNames (YATRI_SUBSCRIPTION))
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as DRD
import qualified Domain.Types.ScheduledPayoutConfig as Fields
import Domain.Types.TranslationKey (TranslatedText, textAsReceived, translatedTextToText, translatedTextWithFallback)
import Domain.Types.TranslationKeys (TranslationKey (..), WalletHelpSubtitle (..))
import qualified Domain.Types.TransporterConfig as DTConf
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.WalletTransaction as DWT
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Types (Language (..))
import qualified Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.HideSecrets
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance
  ( Account,
    AccountRole (OwnerLiability, PlatformAsset),
    FinanceCtx (..),
    FinanceError (TransferError),
    InvoiceConfig (..),
    InvoiceLineItem (..),
    ItemType (..),
    LedgerEntryMetadata (..),
    LineItemDescription (..),
    ResolvedAccountConfig,
    TransferErrorCode (TRANSFER_IN_DISABLED),
    getEntriesByReference,
    invoice,
    markEntriesAsClaimed,
    transfer,
    withOwnerLock,
  )
import qualified Lib.Finance as Fields
import Lib.Finance.Account.Interface (AccountInput (..))
import qualified Lib.Finance.Account.Service as FAccountService
import qualified Lib.Finance.AccountConfig as FinanceAccountConfig
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Account as FAccount
import qualified Lib.Finance.Domain.Types.LedgerEntry as FLedgerEntry
import qualified Lib.Finance.Domain.Types.Transfer as DTransfer
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerEntry
import qualified Lib.Finance.Storage.Queries.TransferExtra as QTransferExtra
import qualified Lib.Finance.Transfer.Inbound as Inbound
import qualified Lib.Finance.Transfer.Scheduled as KernelSweep
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import qualified Lib.Payment.Payout.PayoutItems as PayoutItems
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import qualified Lib.Payment.Storage.Queries.PayoutRequestExtra as QPayoutRequestExtra
import SharedLogic.Allocator.Jobs.Payout.ScheduledBatchPayout (findKernelSweepRule)
import SharedLogic.ClientFeatures (ClientFeature (WALLET_HELP), hasClientFeature, parseClientFeatures, saveClientFeatures, supportsClientFeature)
import qualified SharedLogic.Finance.OfferPayout as OfferPayout
import SharedLogic.Finance.PostActions (PostActionsEnv, runFinance)
import SharedLogic.Finance.Prepaid (counterpartyDriver, counterpartyFleetOwner, tdsReimbursementReferenceType)
import qualified SharedLogic.Finance.Rails as Rails
import SharedLogic.Finance.Wallet
import qualified SharedLogic.Finance.WalletAccount as WA
import qualified SharedLogic.Finance.WalletAutopay as WalletAutopay
import SharedLogic.Finance.WalletPayout (WalletPayoutParams (..), computePayoutFee, ensureInstantPayoutAllowed, ensurePayoutsEnabled, instantPayoutAllowedFor, loadPayoutContext)
import qualified SharedLogic.Finance.WalletSubscription as WalletSubscription
import SharedLogic.Merchant (withCityCurrencyRounding)
import qualified SharedLogic.MessageBuilder as MessageBuilder
import SharedLogic.Payout.Bulk.Driver (runInstantPayout)
import SharedLogic.Payout.RetimeScheduledBatchPayout (nextQueuedSweepRunAt)
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Clickhouse.LedgerEntry as CHLE
import Storage.ConfigPilot.Config.ScheduledPayoutConfig (ScheduledPayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverPlan as QDPlan
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Mandate as QMandate
import qualified Storage.Queries.Notification as QNotification
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideDetails
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.WalletTransaction as QWalletTransaction
import Tools.Error
import qualified Tools.Fields as Fields

instance Kernel.Types.HideSecrets.HideSecrets DriverWallet.TopUpRequest where
  hideSecrets = Kernel.Prelude.identity

-- | Pick the counterparty type based on the person's role.

--------------------------------------------------------------------------------
-- getWalletBalance
--------------------------------------------------------------------------------

getWalletBalance ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Environment.Flow DriverWallet.WalletBalanceResponse
  )
getWalletBalance (mbPersonId, _merchantId, mocId) mbClientFeatures = withCityCurrencyRounding mocId $ do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  -- The wallet is opened before any ride is taken, so the app's features are saved here too.
  saveClientFeatures person mbClientFeatures
  let counterparty = counterpartyFromRole person.role
  mbWalletAccount <- getWalletAccountByOwner counterparty driverId.getId
  let currentBalance = maybe 0 (.balance) mbWalletAccount
  -- TODO: Stage, minimum balance, Autopay and withdrawable fields assume the subscription/GST wallet
  -- model. Validate against MSIL and International use cases before relying on them there.
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  let dwc = transporterConfig.driverWalletConfig
      baseResponse =
        DriverWallet.WalletBalanceResponse
          { currentBalance = roundAmountByCurrency transporterConfig.currency currentBalance,
            walletStage = Nothing,
            minimumBalance = Nothing,
            blockerEnforced = Nothing,
            isSubscriptionWalletManaged = Nothing,
            withdrawableBalance = Nothing,
            showWithdrawOption = Nothing,
            autopay = Nothing,
            pendingPayouts = Nothing,
            helpEnabled = Nothing
          }
  if not dwc.enableDriverWallet
    then pure baseResponse
    else do
      withdrawable <- getWithdrawableBalance person counterparty
      pendingEntries <- case mbWalletAccount of
        Nothing -> pure []
        Just walletAccount -> QLedgerEntry.findPendingToAccountByReferenceTypes walletAccount.id (map fst pendingPayoutKinds)
      let pendingPayouts =
            [ DriverWallet.PendingPayoutInfo
                { kind = kind,
                  count = length entries,
                  -- Each entry is rounded as the history shows it, so the total matches its rows.
                  amount = sum (map (roundAmountByCurrency transporterConfig.currency . (.amount)) entries)
                }
              | (referenceType, kind) <- pendingPayoutKinds,
                let entries = filter ((== referenceType) . (.referenceType)) pendingEntries,
                not (null entries)
            ]
          walletResponse =
            baseResponse
              { DriverWallet.withdrawableBalance = roundAmountByCurrency transporterConfig.currency <$> withdrawable,
                DriverWallet.showWithdrawOption = dwc.showWithdrawOption,
                DriverWallet.pendingPayouts = Just pendingPayouts,
                DriverWallet.helpEnabled = Just (dwc.enableWalletHelp == Just True)
              }
      mbVariant <- fmap (.variant) <$> QVehicle.findById driverId
      tiers <- CQVST.findAllByMerchantOpCityId person.merchantOperatingCityId Nothing
      isLive <- WA.isDriverWalletSubscriptionCity transporterConfig
      minBalanceEnforced <- WA.isMinBalanceEnforced counterpartyDriver transporterConfig
      let mbMinimum = mbVariant >>= WA.tierMinimum tiers
      -- A wallet that isn't charged from yet, in a city where no tier minimum is configured, has nothing
      -- new to show: the response stays what it always was.
      if not isLive && isNothing mbMinimum
        then pure walletResponse
        else do
          mbDriverPlan <- QDPlan.findByDriverIdWithServiceName driverId YATRI_SUBSCRIPTION
          mbMandate <- maybe (pure Nothing) QMandate.findById (mbDriverPlan >>= (.mandateId))
          mbRecharge <- WalletAutopay.findOpenAutopayRecharge driverId
          let autopayInfo =
                DriverWallet.WalletAutopayInfo
                  { status = mbDriverPlan >>= (.autoPayStatus),
                    mandateMaxAmount = (.maxAmount) <$> mbMandate,
                    triggerBalance = Just (WA.autopayTriggerBalance dwc tiers mbVariant),
                    nextRechargeAmount = (\recharge -> recharge.platformFee.fee) <$> mbRecharge,
                    nextRechargeAt = (.payBy) <$> mbRecharge
                  }
          if not isLive
            then
              pure
                walletResponse
                  { DriverWallet.walletStage = Just DriverWallet.COMING_SOON,
                    DriverWallet.minimumBalance = mbMinimum,
                    -- The minimum can be enforced before the subscription moves to the wallet.
                    DriverWallet.blockerEnforced = Just minBalanceEnforced,
                    DriverWallet.autopay = Just autopayInfo
                  }
            else
              pure
                walletResponse
                  { DriverWallet.walletStage = Just DriverWallet.LIVE,
                    DriverWallet.minimumBalance = mbMinimum,
                    DriverWallet.blockerEnforced = Just minBalanceEnforced,
                    DriverWallet.isSubscriptionWalletManaged = Just True,
                    DriverWallet.autopay = Just autopayInfo
                  }

-- | Pending wallet credits shown to the driver, by reference type. Other pending entries (cancellation
--   fees not collected yet, TDS) aren't money waiting to be paid out, so they aren't listed.
pendingPayoutKinds :: [(Text, Text)]
pendingPayoutKinds = [(walletReferenceOfferAmount, "OFFER_AMOUNT")]

-- | What the driver could withdraw right now: the same payable figure the payout uses
--   ('computePayoutableBalance', resolved by the kernel under the wallet class's
--   finance_account_config). Only computed where the driver can withdraw (transfer-out on and
--   instant transfer-out allowed for the role's class); elsewhere the response carries no figure.
getWithdrawableBalance ::
  DP.Person ->
  FAccount.CounterpartyType ->
  Environment.Flow (Maybe HighPrecMoney)
getWithdrawableBalance person counterparty = do
  classCfg <- walletClassConfig person.merchantId.getId person.merchantOperatingCityId.getId counterparty
  canWithdraw <- instantPayoutAllowedFor person.merchantId person.merchantOperatingCityId person.role
  if classCfg.transferOutEnabled && canWithdraw
    then Just . (.payoutableBalance) <$> computePayoutableBalance counterparty person.merchantOperatingCityId.getId person.id.getId
    else pure Nothing

--------------------------------------------------------------------------------
-- getWalletTransactions
--------------------------------------------------------------------------------

getWalletTransactions ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe DriverWallet.AggregationLevel ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Environment.Flow DriverWallet.WalletSummaryResponse
  )
getWalletTransactions = getWalletTransactions' (.walletItemGroupsConfig) Nothing

-- | 'getWalletTransactions' with the item names in the given language rather than the person's:
-- the dashboard passes its own user's.
getWalletTransactions' ::
  (DTConf.TransporterConfig -> Maybe [WalletItemGroupNode]) ->
  Kernel.Prelude.Maybe Language ->
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe DriverWallet.AggregationLevel ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.Flow DriverWallet.WalletSummaryResponse
getWalletTransactions' itemGroupsOf mbLanguage (mbPersonId, _merchantId, mocId) mbFromDate mbToDate mbAggBy mbFetchEarnings = withCityCurrencyRounding mocId $ do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  mbOwner <- walletOwnerFor person transporterConfig
  let (counterparty, ownerId, mbConcernedIndividualId) = fromMaybe (counterpartyFromRole person.role, driverId.getId, Nothing) mbOwner
  canWithdraw <- instantPayoutAllowedFor transporterConfig.merchantId mocId person.role
  -- Policy of the account being VIEWED (fleet owner's when FLEET_ACCOUNT), from the kernel.
  classCfg <- walletClassConfig transporterConfig.merchantId.getId mocId.getId counterparty
  now <- getCurrentTime
  case mbOwner of
    Nothing -> pure emptyWalletSummary {DriverWallet.payoutConfig = buildWalletPayoutConfig canWithdraw classCfg transporterConfig.driverWalletConfig 0}
    Just _ -> walletTransactionsFor itemGroupsOf (fromMaybe ENGLISH (mbLanguage <|> person.language)) canWithdraw classCfg counterparty ownerId mbConcernedIndividualId transporterConfig now mbFromDate mbToDate mbAggBy (fromMaybe False mbFetchEarnings)

-- | Whose wallet a person sees, and whose rides within it. Per city: FLEET_ACCOUNT (default) shows a
--   linked driver the fleet owner's account filtered to their rides, OWN_ACCOUNT their own account,
--   HIDDEN nothing (Nothing).
walletOwnerFor :: DP.Person -> DTConf.TransporterConfig -> Environment.Flow (Maybe (FAccount.CounterpartyType, Text, Maybe Text))
walletOwnerFor person transporterConfig = do
  mbFinanceFleetOwnerId <- QFDA.findFinanceFleetOwnerIdByDriverId person.id
  let walletView = fromMaybe DTConf.FLEET_ACCOUNT transporterConfig.driverWalletConfig.fleetLinkedDriverWalletView
  pure $ case mbFinanceFleetOwnerId of
    Just fleetOwnerId
      | walletView == DTConf.FLEET_ACCOUNT -> Just (counterpartyFleetOwner, fleetOwnerId, Just person.id.getId)
      | walletView == DTConf.HIDDEN -> Nothing
    _ -> Just (counterpartyFromRole person.role, person.id.getId, Nothing)

-- | Gives a reference its item name in the reader's language, else the English name passed with it;
-- the references are read here, each distinct one once.
walletItemNamer :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Language -> [Text] -> Environment.Flow (Text -> Text -> TranslatedText)
walletItemNamer mocId language refs = (\texts ref english -> translatedTextWithFallback english (texts (Wallet_Item ref))) <$> CQTranslations.findTextsByKeys (Just mocId) language (map Wallet_Item refs)

-- | 'walletRowItemName' in the reader's language: a gate fee showing its gate name keeps it, no key can stand in for it.
translatedRowItemName :: (Text -> Text -> TranslatedText) -> Bool -> Text -> Maybe Text -> TranslatedText
translatedRowItemName nameOf isVat ref mbReason
  | ref == walletReferenceGateDriverFee, Just reason <- mbReason, not (T.null reason) = textAsReceived (walletRowItemName isVat ref mbReason)
  | otherwise = nameOf ref (walletRowItemName isVat ref mbReason)

walletItemGrouper :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Language -> Maybe [WalletItemGroupNode] -> Environment.Flow (Text -> Maybe (Text, TranslatedText))
walletItemGrouper mocId language mbGroups = do
  let groups = [(key, refs) | SubItems.FareBreakupNode key (SubItems.FareTags refs) <- fromMaybe [] mbGroups]
      groupKeyOfRef = Map.fromListWith (\_ firstKey -> firstKey) [(ref, key) | (key, refs) <- groups, ref <- refs]
  names <- Map.fromList <$> forM (Map.keys (Map.fromList groups)) (\key -> (key,) . translatedTextWithFallback key <$> CQTranslations.findTextByKey (Just mocId) language (Untyped_Key key))
  pure $ \ref -> do
    key <- Map.lookup ref groupKeyOfRef <|> Map.lookup (Map.findWithDefault ref ref legacyReferenceTypes) groupKeyOfRef
    (key,) <$> Map.lookup key names

mergeConfiguredLines :: Ord k => (a -> Maybe k) -> (NE.NonEmpty a -> a) -> [a] -> [a]
mergeConfiguredLines lineKeyOf merge items = mapMaybe emit indexed
  where
    indexed = zip [0 :: Int ..] items
    members = Map.fromListWith (flip (<>)) [(k, item NE.:| []) | item <- items, Just k <- [lineKeyOf item]]
    firstIndex = Map.fromListWith (\_ earlier -> earlier) [(k, idx) | (idx, item) <- indexed, Just k <- [lineKeyOf item]]
    emit (idx, item) = case lineKeyOf item of
      Nothing -> Just item
      Just k
        | Map.lookup k firstIndex == Just idx -> merge <$> Map.lookup k members
        | otherwise -> Nothing

groupLedgerItems :: (Text -> Maybe (Text, TranslatedText)) -> [DriverWallet.WalletLedgerEntryItem] -> [DriverWallet.WalletLedgerEntryItem]
groupLedgerItems groupOf = mergeConfiguredLines lineKeyOf merge
  where
    -- Lines fold only with the same status: a VOIDED first attempt and the SETTLED retry of one
    -- refund must stay two items, or the group reads as one voided line worth both (same key
    -- shape as historyLineKeyOf).
    lineKeyOf item = (\(key, _) -> (key, item.isCredit, item.isReversal, item.status)) <$> groupOf item.itemReference
    merge parts =
      let firstPart = NE.head parts
       in case groupOf firstPart.itemReference of
            Nothing -> firstPart
            Just (key, name) ->
              firstPart
                { WalletLedgerEntryItem.itemReference = key,
                  WalletLedgerEntryItem.itemName = name,
                  WalletLedgerEntryItem.itemValue = sum (fmap (.itemValue) parts),
                  WalletLedgerEntryItem.isDisplayOnly = if length parts > 1 then Just True else firstPart.isDisplayOnly,
                  WalletLedgerEntryItem.reason = if length parts > 1 then Nothing else firstPart.reason
                } ::
                DriverWallet.WalletLedgerEntryItem

-- | The wallet read itself, once it has been decided whose account to read.
walletTransactionsFor ::
  (DTConf.TransporterConfig -> Maybe [WalletItemGroupNode]) ->
  Language ->
  Bool -> -- whether the app may offer this person an instant payout
  ResolvedAccountConfig -> -- kernel policy for the viewed account's class
  FAccount.CounterpartyType ->
  Text ->
  Kernel.Prelude.Maybe Text ->
  DTConf.TransporterConfig ->
  Data.Time.UTCTime ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe DriverWallet.AggregationLevel ->
  Bool ->
  Environment.Flow DriverWallet.WalletSummaryResponse
walletTransactionsFor itemGroupsOf language canWithdraw classCfg counterparty ownerId mbConcernedIndividualId transporterConfig now mbFromDate mbToDate mbAggBy fetchEarnings = do
  let timeDiff = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
      fromDate = fromMaybe (Data.Time.UTCTime (Data.Time.utctDay now) 0) mbFromDate
      toDate = fromMaybe now mbToDate
      aggBy = fromMaybe DriverWallet.Day mbAggBy
  (mbWalletAcc, mbControlAcc) <- getWalletAndControlAccountsByOwner counterparty ownerId
  case (mbWalletAcc, mbControlAcc) of
    (Nothing, Nothing) -> pure emptyWalletSummary {DriverWallet.payoutConfig = buildWalletPayoutConfig canWithdraw classCfg transporterConfig.driverWalletConfig 0}
    _ -> do
      currentBalance <- fromMaybe 0 <$> getWalletBalanceByOwner counterparty ownerId
      let accountIds = catMaybes [(.id) <$> mbWalletAcc, (.id) <$> mbControlAcc]
          useClickhouse = fromMaybe False transporterConfig.driverWalletConfig.fetchWalletTransactionsFromClickhouse
      rows <-
        filter (keepWalletRef fetchEarnings . (.walletReferenceType))
          <$> if useClickhouse
            then fetchWalletRowsFromCH accountIds mbConcernedIndividualId fromDate toDate
            else fetchWalletRowsFromLedger accountIds mbConcernedIndividualId fromDate toDate
      eligibility <- case mbWalletAcc of
        Nothing -> pure emptyWalletPayoutEligibility
        Just walletAcc -> getPayoutEligibilityData transporterConfig.merchantOperatingCityId.getId ownerId walletAcc
      dbHoldBalance <- getWalletHoldBalanceByOwner counterparty ownerId
      offerHoldBalance <- getWalletOfferHoldTotal ownerId
      nameOf <- walletItemNamer transporterConfig.merchantOperatingCityId language (map (.walletReferenceType) rows)
      groupOf <- walletItemGrouper transporterConfig.merchantOperatingCityId language (itemGroupsOf transporterConfig)
      let holdBalance = dbHoldBalance + offerHoldBalance
          -- Bucketing cutoff comes from the kernel's breakdown, never recomputed here;
          -- no cutoff policy -> 'now' (everything counts as redeemable).
          cutoff = fromMaybe now eligibility.cutoffAt
          (rawAdditions, rawDeductions, _) =
            aggregateWalletRows nameOf groupOf (isVatMerchant transporterConfig) accountIds cutoff rows
          -- PENDING ride holds are still inside the wallet balance; Redis offer holds are too.
          redeemableBalance = max 0 (eligibility.redeemableBalance - dbHoldBalance - offerHoldBalance)
          rounded = roundAmountByCurrency transporterConfig.currency
          roundedItems =
            map
              ( \item ->
                  item
                    { WalletItem.itemValue = rounded item.itemValue,
                      WalletItem.redeemableBalance = rounded item.itemValue - rounded item.nonRedeemableBalance,
                      WalletItem.nonRedeemableBalance = rounded item.nonRedeemableBalance
                    } ::
                    DriverWallet.WalletItem
              )
          additions = rawAdditions {WalletItemGroup.items = roundedItems rawAdditions.items, WalletItemGroup.totalAmount = sum (map (rounded . (.itemValue)) rawAdditions.items)} :: DriverWallet.WalletItemGroup
          deductions = rawDeductions {WalletItemGroup.items = roundedItems rawDeductions.items, WalletItemGroup.totalAmount = sum (map (rounded . (.itemValue)) rawDeductions.items)} :: DriverWallet.WalletItemGroup
          netEarningsBalance = additions.totalAmount - deductions.totalAmount
          agg =
            map
              ( \bucket ->
                  bucket
                    { WalletAggregateBucket.earnings = rounded bucket.earnings,
                      WalletAggregateBucket.deductions = rounded bucket.deductions,
                      WalletAggregateBucket.netEarnings = rounded bucket.earnings - rounded bucket.deductions
                    } ::
                    DriverWallet.WalletAggregateBucket
              )
              (bucketizeRows accountIds (generateBucketWindows aggBy timeDiff fromDate toDate) rows)
          payoutConfig = buildWalletPayoutConfig canWithdraw classCfg transporterConfig.driverWalletConfig redeemableBalance
      pure $
        DriverWallet.WalletSummaryResponse
          { currentBalance = rounded currentBalance,
            redeemableBalance = rounded redeemableBalance,
            nonRedeemableBalance = rounded eligibility.nonRedeemableBalance,
            processingPayoutBalance = rounded eligibility.processingPayoutBalance,
            holdBalance = Just (rounded holdBalance),
            netEarningsBalance,
            redeemableEntryIds = Just (map (.getId) eligibility.redeemableEntryIds),
            payoutCutoffAt = eligibility.cutoffAt,
            payoutConfig =
              payoutConfig
                { WalletPayoutConfig.minimumPayoutAmount = rounded payoutConfig.minimumPayoutAmount,
                  WalletPayoutConfig.payoutFee = rounded payoutConfig.payoutFee
                },
            additions,
            deductions,
            agg
          }

emptyWalletSummary :: DriverWallet.WalletSummaryResponse
emptyWalletSummary =
  DriverWallet.WalletSummaryResponse
    { currentBalance = 0,
      redeemableBalance = 0,
      nonRedeemableBalance = 0,
      processingPayoutBalance = 0,
      holdBalance = Just 0,
      netEarningsBalance = 0,
      redeemableEntryIds = Nothing,
      payoutCutoffAt = Nothing,
      payoutConfig =
        DriverWallet.WalletPayoutConfig
          { payoutEnabled = False,
            payoutCutOffDays = 0,
            minimumPayoutAmount = 0,
            payoutFee = 0
          },
      additions = DriverWallet.WalletItemGroup {totalAmount = 0, items = []},
      deductions = DriverWallet.WalletItemGroup {totalAmount = 0, items = []},
      agg = []
    }

-- | @payoutEnabled@ drives the withdraw button, so it is off for roles 'postWalletPayout'
--   would refuse (instantTransferOutEnabled on the role's class). Policy fields come from
--   the kernel class config; only the fee (still domain-side) reads DriverWalletConfig.
buildWalletPayoutConfig :: Bool -> ResolvedAccountConfig -> DTConf.DriverWalletConfig -> HighPrecMoney -> DriverWallet.WalletPayoutConfig
buildWalletPayoutConfig canWithdraw classCfg walletConfig redeemableBalance =
  DriverWallet.WalletPayoutConfig
    { payoutEnabled = classCfg.transferOutEnabled && canWithdraw,
      payoutCutOffDays = maybe 0 (.days) classCfg.redeemableCutoff,
      minimumPayoutAmount = classCfg.minTransferOutAmount,
      payoutFee = computePayoutFee (mfilter (\cfg -> cfg.feeBearer == Just DTConf.DRIVER_BEARER) walletConfig.payoutFee) redeemableBalance
    }

-- | Fetch wallet ledger entries from the primary Postgres ledger store and
--   project them to the minimal row shape consumed by the aggregator.
--   Merges across wallet Liability + Control accounts so cash-mode earnings
--   and online wallet movements show up in the same timeline.
fetchWalletRowsFromLedger ::
  (BeamFlow m r) =>
  [Id Account] ->
  Maybe Text ->
  UTCTime ->
  UTCTime ->
  m [CHLE.WalletEntryRow]
fetchWalletRowsFromLedger accountIds mbConcernedIndividualId fromDate toDate =
  map ledgerEntryToWalletRow <$> fetchWalletLedgerEntries accountIds mbConcernedIndividualId fromDate toDate

walletNonEarningRefs :: [Text]
walletNonEarningRefs =
  [ walletReferencePayout,
    walletReferencePGPayoutCharges,
    walletReferenceTopup,
    WalletSubscription.walletReferenceAutopayRecharge,
    walletReferenceAirportCashRecharge,
    walletReferenceAirportCashWithdrawal
  ]

keepWalletRef :: Bool -> Text -> Bool
keepWalletRef fetchEarnings ref = not fetchEarnings || ref `notElem` walletNonEarningRefs

fetchWalletLedgerEntries ::
  (BeamFlow m r) =>
  [Id Account] ->
  Maybe Text ->
  UTCTime ->
  UTCTime ->
  m [FLedgerEntry.LedgerEntry]
fetchWalletLedgerEntries accountIds mbConcernedIndividualId fromDate toDate = do
  let allRefs = walletSummaryRefs
  entries <-
    QLedgerEntry.findByAccountsWithConcernedIndividual
      accountIds
      allRefs
      (Just fromDate)
      (Just toDate)
      Nothing
      Nothing
      mbConcernedIndividualId
  pure $ filter (\e -> e.status /= FLedgerEntry.VOIDED && not (OfferPayout.isPendingOfferAmount e)) entries

ledgerEntryToWalletRow :: FLedgerEntry.LedgerEntry -> CHLE.WalletEntryRow
ledgerEntryToWalletRow e =
  CHLE.WalletEntryRow
    { walletEntryId = e.id,
      walletAmount = e.amount,
      walletToAccountId = e.toAccountId,
      walletReferenceType = e.referenceType,
      walletTimestamp = e.timestamp
    }

-- | Fetch the same wallet entries from ClickHouse. Used when the transporter
--   config flag is on so the whole summary response is served from CH.
fetchWalletRowsFromCH ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  [Id Account] ->
  Maybe Text ->
  UTCTime ->
  UTCTime ->
  m [CHLE.WalletEntryRow]
fetchWalletRowsFromCH accountIds mbConcernedIndividualId fromDate toDate = do
  rows <- CHLE.findWalletEntries accountIds mbConcernedIndividualId fromDate toDate walletSummaryRefs
  -- ClickHouse has no entry status, so rejected offer amounts are looked up in the ledger.
  let offerAmountIds = nub [row.walletEntryId | row <- rows, row.walletReferenceType == walletReferenceOfferAmount]
  rejectedIds <- map (.id) . filter OfferPayout.isRejectedOfferAmount <$> QLedgerEntry.findByIds offerAmountIds
  pure $ filter ((`notElem` rejectedIds) . (.walletEntryId)) rows

walletSummaryRefs :: [Text]
walletSummaryRefs =
  walletCreditRefs
    <> [walletReferenceAirportCashWithdrawal, walletReferenceGateDriverFee, walletReferencePayout]
    <> [ WalletSubscription.walletReferenceSubscriptionFee,
         WalletSubscription.walletReferenceSubscriptionPenalty,
         WalletSubscription.walletReferenceMigratedDues,
         WalletSubscription.walletReferenceMigratedDuesPenalty,
         WalletSubscription.walletReferenceBehaviourPenalty,
         WalletSubscription.walletReferenceLatePaymentCredit,
         WalletSubscription.walletReferenceAutopayRecharge
       ]
    <> [ taxRef regime
         | taxRef <- [WalletSubscription.walletReferenceSubscriptionTax, WalletSubscription.walletReferenceMigratedDuesTax],
           regime <- [Tax.GST, Tax.VAT]
       ]

-- | Per-reference additions/deductions groups and the net earnings for the window.
--   Items still carry the payout-cutoff split, but the response's own
--   redeemable/non-redeemable pair is NOT derived from these: that pair splits the
--   current balance and is computed by the caller, so the two answer different
--   questions and are not expected to agree.
aggregateWalletRows ::
  (Text -> Text -> TranslatedText) -> -- an item's name in the reader's language
  (Text -> Maybe (Text, TranslatedText)) ->
  Bool -> -- merchant charges VAT rather than GST
  [Id Account] ->
  UTCTime -> -- payout cutoff time
  [CHLE.WalletEntryRow] ->
  (DriverWallet.WalletItemGroup, DriverWallet.WalletItemGroup, HighPrecMoney)
aggregateWalletRows nameOf groupOf isVat accountIds cutoff entries =
  let (addEntries, dedEntries) = partition (\e -> e.walletToAccountId `elem` accountIds) entries
      lineOf ref = fromMaybe (ref, nameOf ref (referenceTypeToItemName isVat ref)) (groupOf ref)
      addLine (name, total, nonRedeem) (_, total', nonRedeem') = (name, total + total', nonRedeem + nonRedeem')
      lineMap redeemableOf =
        foldl'
          ( \acc e ->
              let (key, name) = lineOf e.walletReferenceType
               in Map.insertWith addLine key (name, e.walletAmount, redeemableOf e) acc
          )
          Map.empty

      addRefMap = lineMap (\e -> if e.walletTimestamp >= cutoff then e.walletAmount else 0) addEntries
      addItems =
        map
          ( \(ref, (name, total, nonRedeem)) ->
              DriverWallet.WalletItem
                { itemReference = ref,
                  itemName = name,
                  itemValue = total,
                  redeemableBalance = max 0 (total - nonRedeem),
                  nonRedeemableBalance = nonRedeem
                }
          )
          (Map.toList addRefMap)
      addTotal = sum (map (\(_, total, _) -> total) (Map.elems addRefMap))

      dedRefMap = lineMap (const 0) dedEntries
      dedItems =
        map
          ( \(ref, (name, val, _)) ->
              DriverWallet.WalletItem
                { itemReference = ref,
                  itemName = name,
                  itemValue = val,
                  redeemableBalance = val,
                  nonRedeemableBalance = 0
                }
          )
          (Map.toList dedRefMap)
      dedTotal = sum (map (\(_, val, _) -> val) (Map.elems dedRefMap))
      netEarnings = addTotal - dedTotal
   in ( DriverWallet.WalletItemGroup {totalAmount = addTotal, items = addItems},
        DriverWallet.WalletItemGroup {totalAmount = dedTotal, items = dedItems},
        netEarnings
      )

-- | Group the already-fetched window rows into per-bucket aggregates without
--   touching the database again. Sorts rows by timestamp once and walks
--   buckets/rows together in O(R log R + R + B).
--
--   Splits rows between consecutive buckets at the next bucket's start so the
--   1-second gap between Day buckets (Mon 23:59:59 -> Tue 00:00:00) doesn't
--   drop entries. The last bucket uses an inclusive end since there is no
--   successor.
bucketizeRows ::
  [Id Account] ->
  [(UTCTime, UTCTime)] ->
  [CHLE.WalletEntryRow] ->
  [DriverWallet.WalletAggregateBucket]
bucketizeRows accountIds windows rows =
  let sortedRows = sortOn (.walletTimestamp) rows
      isCredit e = e.walletToAccountId `elem` accountIds
      mkBucket bStart bEnd inBucket =
        let (creds, debs) = partition isCredit inBucket
            earnings = sum (map (.walletAmount) creds)
            deductionsT = sum (map (.walletAmount) debs)
         in DriverWallet.WalletAggregateBucket
              { from = bStart,
                to = bEnd,
                earnings = earnings,
                deductions = deductionsT,
                netEarnings = earnings - deductionsT
              }
      go [] _ = []
      go [(bStart, bEnd)] remaining =
        let valid = dropWhile (\e -> e.walletTimestamp < bStart) remaining
            inBucket = takeWhile (\e -> e.walletTimestamp <= bEnd) valid
         in [mkBucket bStart bEnd inBucket]
      go ((bStart, bEnd) : ws@((nextStart, _) : _)) remaining =
        let valid = dropWhile (\e -> e.walletTimestamp < bStart) remaining
            (inBucket, rest) = span (\e -> e.walletTimestamp < nextStart) valid
         in mkBucket bStart bEnd inBucket : go ws rest
   in go windows sortedRows

-- | Generate inclusive UTC `(from, to)` windows covering [fromDate, toDate]
--   bucketed by the requested aggregation level. Buckets are computed in
--   merchant local TZ (Day / ISO-week / calendar-month) and then clipped to
--   the user's requested window so partial first/last buckets are allowed.
generateBucketWindows ::
  DriverWallet.AggregationLevel ->
  Kernel.Prelude.NominalDiffTime ->
  UTCTime ->
  UTCTime ->
  [(UTCTime, UTCTime)]
generateBucketWindows level timeDiff fromDate toDate =
  let toLocalDay t = Data.Time.utctDay (Data.Time.addUTCTime timeDiff t)
      fromLocalDay = toLocalDay fromDate
      toLocalDay' = toLocalDay toDate
      localBuckets = case level of
        DriverWallet.Day -> [(d, d) | d <- [fromLocalDay .. toLocalDay']]
        DriverWallet.Week -> generateWeekBuckets fromLocalDay toLocalDay'
        DriverWallet.Month -> generateMonthBuckets fromLocalDay toLocalDay'
      toUtcWindow (startDay, endDay) =
        let localStart = Data.Time.UTCTime startDay 0
            localEnd = Data.Time.addUTCTime (-1) (Data.Time.UTCTime (Cal.addDays 1 endDay) 0)
            utcStart = max fromDate (Data.Time.addUTCTime (negate timeDiff) localStart)
            utcEnd = min toDate (Data.Time.addUTCTime (negate timeDiff) localEnd)
         in (utcStart, utcEnd)
   in map toUtcWindow localBuckets

-- | Enumerate ISO weeks (Monday-anchored) overlapping [startDay, endDay].
--   Each entry is (Monday, Sunday) of that week — caller clips to the
--   requested window.
generateWeekBuckets :: Cal.Day -> Cal.Day -> [(Cal.Day, Cal.Day)]
generateWeekBuckets startDay endDay =
  let mondayOf d = Cal.addDays (negate (fromIntegral (fromEnum (Cal.dayOfWeek d) - 1))) d
      go mon
        | mon > endDay = []
        | otherwise = (mon, Cal.addDays 6 mon) : go (Cal.addDays 7 mon)
   in go (mondayOf startDay)

-- | Enumerate calendar months overlapping [startDay, endDay]. Each entry is
--   (1st of month, last day of month) — caller clips to the requested window.
generateMonthBuckets :: Cal.Day -> Cal.Day -> [(Cal.Day, Cal.Day)]
generateMonthBuckets startDay endDay =
  let (sy, sm, _) = Cal.toGregorian startDay
      (ey, em, _) = Cal.toGregorian endDay
      step (y, m)
        | (y, m) > (ey, em) = []
        | otherwise =
          let firstDay = Cal.fromGregorian y m 1
              lastDay = Cal.fromGregorian y m (Cal.gregorianMonthLength y m)
              next = if m == 12 then (y + 1, 1) else (y, m + 1)
           in (firstDay, lastDay) : step next
   in step (sy, sm)

-- | Every reference a wallet row can carry: the key list of the "Wallet" translation domain. The ones
-- 'referenceTypeToItemName' does not name show the reference itself until the key has text.
allWalletReferences :: [Text]
allWalletReferences =
  [ walletReferenceBaseRide,
    walletReferenceTollCharges,
    walletReferenceParkingCharges,
    walletReferenceAirportEntryFeeCharges,
    walletReferenceTopup,
    walletReferenceTDSDeduction,
    walletReferenceTDSDeductionCancellation,
    tdsReimbursementReferenceType,
    walletReferencePayout,
    walletReferenceGateDriverFee,
    walletReferenceAirportCashRecharge,
    walletReferenceAirportCashWithdrawal,
    walletReferenceDiscounts,
    walletReferenceMinimumGuaranteeBonus,
    walletReferenceIncentiveBonus,
    walletReferenceNudgePayout,
    walletReferenceCustomerCancellationCharges,
    walletReferenceCommission,
    walletReferenceCancellationCommission,
    walletReferenceDeductedAtPaymentByPlatform,
    walletReferencePaymentChargePaidByCustomer,
    walletReferencePGPaymentCharges,
    walletReferencePGPayoutCharges,
    walletReferenceConnectAccountCharges,
    WalletSubscription.walletReferenceSubscriptionFee,
    WalletSubscription.walletReferenceSubscriptionPenalty,
    WalletSubscription.walletReferenceMigratedDues,
    WalletSubscription.walletReferenceMigratedDuesPenalty,
    WalletSubscription.walletReferenceAutopayRecharge,
    WalletSubscription.walletReferenceLatePaymentCredit,
    WalletSubscription.walletReferenceBehaviourPenalty,
    walletReferencePayoutSettlement,
    walletReferenceDriverCancellationCharges,
    walletReferenceTips,
    walletReferenceD2DReferral,
    walletReferenceAirportEntryFee,
    walletReferenceWalletIncentive,
    walletReferenceOfferAmount,
    walletReferenceRideFareRefund,
    walletReferenceTollRefund,
    walletReferenceParkingRefund,
    walletReferenceRideFareRefundCommission,
    walletReferenceDiscountsRefund,
    walletReferenceCancellationFeeRefund,
    walletReferencePaymentChargeRefund,
    walletReferencePaymentChargeRefundVAT,
    walletReferenceCancellationRefundCommission,
    WA.walletReferenceStatutoryHold,
    walletItemOnlineRideFare,
    walletItemOnlineRideGst
  ]
    <> [taxReference regime | taxReference <- taxReferences, regime <- [Tax.GST, Tax.VAT]]
  where
    taxReferences =
      [ walletReferenceTollChargesTax,
        walletReferenceParkingChargesTax,
        walletReferenceAirportEntryFeeChargesTax,
        walletReferenceRideTax,
        walletReferenceCustomerCancellationTax,
        walletReferenceCommissionTax,
        walletReferenceCancellationCommissionTax,
        walletReferencePaymentChargeTaxPaidByCustomer,
        walletReferencePGPaymentChargesTax,
        walletReferenceAirportEntryFeeTax,
        walletReferenceRideFareRefundTax,
        walletReferenceTollRefundTax,
        walletReferenceParkingRefundTax,
        walletReferenceRideFareRefundCommissionTax,
        walletReferenceCancellationFeeRefundTax,
        walletReferenceCancellationRefundCommissionTax,
        WalletSubscription.walletReferenceSubscriptionTax,
        WalletSubscription.walletReferenceMigratedDuesTax
      ]

referenceTypeToItemName :: Bool -> Text -> Text
referenceTypeToItemName isVat storedRef
  | ref == walletReferenceBaseRide = "Ride Earnings"
  | ref == walletReferenceTollCharges = "Toll Charges"
  | ref == walletReferenceParkingCharges = "Parking Charges"
  | ref == walletReferenceAirportEntryFeeCharges = "Airport Entry Fee"
  | ref `elem` [walletReferenceTollChargesTax Tax.VAT, walletReferenceTollChargesTax Tax.GST] = "Toll Charges " <> taxLabel
  | ref `elem` [walletReferenceParkingChargesTax Tax.VAT, walletReferenceParkingChargesTax Tax.GST] = "Parking Charges " <> taxLabel
  | ref `elem` [walletReferenceAirportEntryFeeChargesTax Tax.VAT, walletReferenceAirportEntryFeeChargesTax Tax.GST] = "Airport Entry Fee " <> taxLabel
  | ref == walletReferenceTopup = "Wallet Top-up"
  | ref == walletReferenceRideTax Tax.GST = "GST"
  | ref == walletReferenceRideTax Tax.VAT = "VAT"
  | ref == walletReferenceTDSDeduction = "TDS"
  | ref == walletReferenceTDSDeductionCancellation = "TDS (Cancellation)"
  | ref == tdsReimbursementReferenceType = "TDS Reimbursement"
  | ref == walletReferencePayout = "Withdrawal"
  | ref == walletReferenceGateDriverFee = "Gate Fee"
  | ref == walletReferenceAirportCashRecharge = "Airport cash recharge (booth)"
  | ref == walletReferenceAirportCashWithdrawal = "Airport cash withdrawal (booth)"
  | ref == walletReferenceDiscounts = "Discounts Incl. " <> taxLabel
  | ref == walletReferenceMinimumGuaranteeBonus = "Minimum Guarantee Bonus"
  | ref == walletReferenceIncentiveBonus = "Incentive Bonus"
  | ref == walletReferenceOfferAmount = "Offer Amount"
  | ref == walletReferenceNudgePayout = "Nudge Ride Payout"
  | ref == walletReferenceCustomerCancellationCharges = "Cancellation Fee"
  | ref `elem` [walletReferenceCustomerCancellationTax Tax.GST, walletReferenceCustomerCancellationTax Tax.VAT] = "Cancellation Fee " <> taxLabel
  | ref == walletReferenceCommission = "Commission"
  | ref `elem` [walletReferenceCommissionTax Tax.VAT, walletReferenceCommissionTax Tax.GST] = "Commission " <> taxLabel
  | ref == walletReferenceCancellationCommission = "Cancellation Commission"
  | ref `elem` [walletReferenceCancellationCommissionTax Tax.VAT, walletReferenceCancellationCommissionTax Tax.GST] = "Cancellation Commission " <> taxLabel
  | ref == walletReferenceDeductedAtPaymentByPlatform = "Deducted at Payment by Platform"
  | ref == walletReferencePaymentChargePaidByCustomer = "Payment Charge Paid by Customer"
  | ref `elem` [walletReferencePaymentChargeTaxPaidByCustomer Tax.VAT, walletReferencePaymentChargeTaxPaidByCustomer Tax.GST] = "Payment Charge " <> taxLabel <> " Paid by Customer"
  | ref == walletReferencePGPaymentCharges = "Payment Charge"
  | ref `elem` [walletReferencePGPaymentChargesTax Tax.VAT, walletReferencePGPaymentChargesTax Tax.GST] = "Payment Charge " <> taxLabel
  | ref == walletReferencePGPayoutCharges = "Payout Charge"
  | ref == walletReferenceConnectAccountCharges = "Connect Account Charge"
  | ref == WalletSubscription.walletReferenceSubscriptionFee = "Subscription Fee"
  | ref `elem` [WalletSubscription.walletReferenceSubscriptionTax Tax.VAT, WalletSubscription.walletReferenceSubscriptionTax Tax.GST] = "Subscription Fee " <> taxLabel
  | ref == WalletSubscription.walletReferenceSubscriptionPenalty = "Cancellation Penalty"
  | ref == WalletSubscription.walletReferenceMigratedDues = "Pending Dues"
  | ref `elem` [WalletSubscription.walletReferenceMigratedDuesTax Tax.VAT, WalletSubscription.walletReferenceMigratedDuesTax Tax.GST] = "Pending Dues " <> taxLabel
  | ref == WalletSubscription.walletReferenceMigratedDuesPenalty = "Pending Cancellation Penalty"
  | ref == WalletSubscription.walletReferenceAutopayRecharge = "Wallet Recharge (Autopay)"
  | ref == WalletSubscription.walletReferenceLatePaymentCredit = "Late Payment Credited"
  | ref == WalletSubscription.walletReferenceBehaviourPenalty = "Penalty"
  | otherwise = ref
  where
    ref = Map.findWithDefault storedRef storedRef legacyReferenceTypes
    taxLabel = if isVat then "VAT" else "GST"

legacyReferenceTypes :: Map.Map Text Text
legacyReferenceTypes =
  Map.fromList
    [ ("GSTOnline", walletReferenceRideTax Tax.GST),
      ("GSTCash", walletReferenceRideTax Tax.GST),
      ("VATOnline", walletReferenceRideTax Tax.VAT),
      ("VATCash", walletReferenceRideTax Tax.VAT),
      ("TDSDeductionOnline", walletReferenceTDSDeduction),
      ("TDSDeductionCash", walletReferenceTDSDeduction),
      ("CommissionOnline", walletReferenceCommission),
      ("CommissionCash", walletReferenceCommission),
      ("CommissionVATOnline", walletReferenceCommissionTax Tax.VAT),
      ("CommissionVATCash", walletReferenceCommissionTax Tax.VAT),
      ("DiscountsOnline", walletReferenceDiscounts),
      ("DiscountsCash", walletReferenceDiscounts)
    ]

isVatMerchant :: DTConf.TransporterConfig -> Bool
isVatMerchant transporterConfig = transporterConfig.taxConfig.taxRegime == Just Tax.VAT

-- | Per-row item name. A gate DriverFeeItem is booked under one shared reference
--   type but is configured per gate, so the gate's item names are carried on the ledger entry
--   metadata and shown here in place of the generic bucket label. Every other
--   reference type has a fixed name. The wallet summary still aggregates gate fees
--   under the bucket label -- it groups by reference type and has no metadata.
walletRowItemName :: Bool -> Text -> Maybe Text -> Text
walletRowItemName isVat ref mbReason
  | ref == walletReferenceGateDriverFee,
    Just reason <- mbReason,
    not (T.null reason) =
    reason
  | otherwise = referenceTypeToItemName isVat ref

--------------------------------------------------------------------------------
-- getWalletTransactionHistory (paginated per-row ledger entries)
--------------------------------------------------------------------------------

getWalletTransactionHistory ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Environment.Flow DriverWallet.WalletTransactionHistoryResponse
  )
getWalletTransactionHistory tokenInfo mbFromDate mbToDate mbLimit mbOffset mbClientFeatures =
  getWalletTransactionHistory' (.walletItemGroupsConfig) Nothing mbClientFeatures True tokenInfo mbFromDate mbToDate mbLimit mbOffset

-- | 'getWalletTransactionHistory' with the item names in the given language rather than the
-- person's: the dashboard passes its own user's. The app's @x-client-features@ header is saved on
-- the person; the dashboard sends none. The Bool lets the history show the lines that have no
-- ledger entry yet (a scheduled AutoPay recharge), when the app shows the wallet help flow and the
-- city has it on; the dashboard keeps to the ledger.
getWalletTransactionHistory' ::
  (DTConf.TransporterConfig -> Maybe [WalletItemGroupNode]) ->
  Kernel.Prelude.Maybe Language ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Bool ->
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Environment.Flow DriverWallet.WalletTransactionHistoryResponse
getWalletTransactionHistory' itemGroupsOf mbLanguage mbClientFeatures includeNonLedgerLines (mbPersonId, _merchantId, mocId) mbFromDate mbToDate mbLimit mbOffset = withCityCurrencyRounding mocId $ do
  validateInput
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  saveClientFeatures person mbClientFeatures
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  let isVat = isVatMerchant transporterConfig
  let counterParty = counterpartyFromRole person.role
  mbWalletAcc <- getWalletAccountByOwner counterParty driverId.getId
  case mbWalletAcc of
    Nothing -> pure DriverWallet.WalletTransactionHistoryResponse {items = []}
    Just walletAcc -> do
      entries <- filter (not . OfferPayout.isRejectedOfferAmount) <$> QLedgerEntry.findByAccountsWithOptions [walletAcc.id] [] mbFromDate mbToDate mbLimit mbOffset
      let language = fromMaybe ENGLISH (mbLanguage <|> person.language)
      ledgerItems <- walletHistoryItems itemGroupsOf language person transporterConfig walletAcc entries
      -- The header of this request first: the person was read before it was saved.
      let showsWalletHelp = maybe (supportsClientFeature WALLET_HELP person) (hasClientFeature WALLET_HELP . Just . parseClientFeatures) mbClientFeatures
          -- Lines with no ledger entry have no place in the ledger's pages: they lead the first one.
          isFirstPage = maybe True (== 0) mbOffset
          inRange t = maybe True (<= t) mbFromDate && maybe True (>= t) mbToDate
          showsNonLedgerLines = includeNonLedgerLines && showsWalletHelp && transporterConfig.driverWalletConfig.enableWalletHelp == Just True && isFirstPage
      pendingItems <-
        if not showsNonLedgerLines
          then pure []
          else
            WalletAutopay.findOpenAutopayRecharge driverId >>= \case
              -- Once charged, the recharge is a ledger entry on this page: shown once.
              Just fee | inRange fee.createdAt && fee.id.getId `notElem` map (.referenceId) entries -> do
                notifications <- QNotification.findAllByDriverFeeIds [fee.id]
                nameOf <- walletItemNamer mocId language [WalletSubscription.walletReferenceAutopayRecharge]
                let executionAts = [Data.Time.addUTCTime pdnNoticePeriod n.createdAt | n <- notifications]
                pure [scheduledAutopayLine (translatedRowItemName nameOf isVat WalletSubscription.walletReferenceAutopayRecharge Nothing) fee (maximum <$> NE.nonEmpty executionAts)]
              _ -> pure []
      pure DriverWallet.WalletTransactionHistoryResponse {items = pendingItems <> ledgerItems}
  where
    validateInput =
      unless ((isJust mbFromDate && isJust mbToDate) || (isJust mbLimit && isJust mbOffset)) $
        throwError $ InvalidRequest "Either fromDate+toDate or limit+offset must be provided"

-- | The history lines of these ledger entries, in the order given: the parts of a configured
--   group fold into one line. The help flow builds one line with it.
walletHistoryItems ::
  (DTConf.TransporterConfig -> Maybe [WalletItemGroupNode]) ->
  Language ->
  DP.Person ->
  DTConf.TransporterConfig ->
  Account ->
  [FLedgerEntry.LedgerEntry] ->
  Environment.Flow [DriverWallet.WalletTransactionHistoryItem]
walletHistoryItems itemGroupsOf language person transporterConfig walletAcc entries = do
  let mocId = transporterConfig.merchantOperatingCityId
      driverId = person.id
      isVat = isVatMerchant transporterConfig
  nameOf <- walletItemNamer mocId language (map (.referenceType) entries)
  groupOf <- walletItemGrouper mocId language (itemGroupsOf transporterConfig)
  let referenceIdsOf refType = [e.referenceId | e <- entries, e.referenceType == refType]
      topupOrderIds = referenceIdsOf walletReferenceTopup
      payoutRequestIds = referenceIdsOf walletReferencePayout
      autopayFeeIds = map Id (referenceIdsOf WalletSubscription.walletReferenceAutopayRecharge)
      -- A plan fee's entries (fee, its tax, its penalty) are posted under the driver fee id.
      isPlanFee e = e.referenceType `elem` planFeeReferenceTypes
      planFeeIds = nub [Id e.referenceId | e <- entries, isPlanFee e]
  -- Top-up and payout status comes from the kernel transfer row; wallet_transaction and
  -- payout_request are the fallbacks for rows from before the kernel owned the flow. A
  -- top-up with neither exists only because its credit ledger entry exists, i.e. it succeeded.
  topupTransfers <- QTransferExtra.findByDirectionRefTypeAndRefIds DTransfer.INBOUND walletReferenceTopup topupOrderIds
  payoutTransfers <- QTransferExtra.findByDirectionRefTypeAndRefIds DTransfer.OUTBOUND walletReferencePayout payoutRequestIds
  walletTxns <- QWalletTransaction.findAllByPaymentOrderIds (map Id topupOrderIds)
  autopayFees <- QDF.findAllByIds autopayFeeIds
  autopayNotifications <- QNotification.findAllByDriverFeeIds autopayFeeIds
  payoutRequests <- QPayoutRequestExtra.findByIds payoutRequestIds
  planFees <- if null planFeeIds then pure [] else QDF.findAllByIds planFeeIds
  subtitleTexts <- CQTranslations.findTextsByKeys (Just mocId) language (map WalletHelp_Subtitle [minBound .. maxBound])
  let planFeeStartById = Map.fromList [(fee.id.getId, fee.startTime) | fee <- planFees]
      timeDiff = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
      subtitleWith key english placeholder value =
        textAsReceived . T.replace (MessageBuilder.templateText placeholder) value . translatedTextToText $
          translatedTextWithFallback english (subtitleTexts (WalletHelp_Subtitle key))
      subtitleOf e payment
        | isPlanFee e =
          (\start -> subtitleWith PlanFeeFor "Plan fee for {#date#}" "date" (T.pack (Data.Time.formatTime Data.Time.defaultTimeLocale "%-d %b" (Data.Time.addUTCTime timeDiff start))))
            <$> Map.lookup e.referenceId planFeeStartById
        | e.referenceType == walletReferenceBaseRide =
          (\online -> if online then translatedTextWithFallback "Online ride" (subtitleTexts (WalletHelp_Subtitle OnlineRide)) else translatedTextWithFallback "Cash ride" (subtitleTexts (WalletHelp_Subtitle CashRide)))
            <$> e.isOnline
        | otherwise = subtitleWith ToUpiId "To {#upiId#}" "upiId" <$> (payment >>= (.payoutVpa))
  -- Offer amounts are posted under the booking id.
  let isRideOffer e = e.referenceType `elem` [walletReferenceOfferAmount, walletReferenceDiscounts]
      bookingIds = nub [Id e.referenceId | e <- entries, isRideOffer e]
  rides <- if null bookingIds then pure [] else QRide.findRidesByBookingId bookingIds
  -- A booking can have several rides: the driver's own, else the latest.
  let preferRide new old
        | old.driverId == driverId = old
        | new.driverId == driverId || new.createdAt > old.createdAt = new
        | otherwise = old
      rideByBookingId = Map.fromListWith preferRide [(ride.bookingId.getId, ride) | ride <- rides]
  let sources =
        PaymentSources
          { topupTransferByOrderId = Map.fromList [(t.referenceId, t) | t <- topupTransfers],
            walletTxnByOrderId = Map.fromList [(wt.paymentOrderId.getId, wt) | wt <- walletTxns],
            autopayFeeById = Map.fromList [(fee.id.getId, fee) | fee <- autopayFees],
            executionAtByFeeId = Map.fromListWith max [(n.driverFeeId.getId, Data.Time.addUTCTime pdnNoticePeriod n.createdAt) | n <- autopayNotifications],
            payoutTransferByRequestId = Map.fromList [(t.referenceId, t) | t <- payoutTransfers],
            payoutRequestById = Map.fromList [(pr.id.getId, pr) | pr <- payoutRequests]
          }
      statusFor refId =
        -- transfer row first, then the frozen wallet_transaction row, then SUCCESS
        maybe (maybe DWT.SUCCESS (.status) (Map.lookup refId sources.walletTxnByOrderId)) (walletStatusFromTransfer . (.status)) (Map.lookup refId sources.topupTransferByOrderId)
  let mkItem e =
        let isTopup = e.referenceType == walletReferenceTopup
            mbReason = e.metadataV2 >>= (.reason)
            mbRide = if isRideOffer e then Map.lookup e.referenceId rideByBookingId else Nothing
            paymentOrder =
              if isTopup
                then
                  Just
                    DriverWallet.PaymentOrderInfo
                      { id = Id e.referenceId,
                        walletStatus = statusFor e.referenceId
                      }
                else Nothing
            payment = paymentInfoFor sources e
         in DriverWallet.WalletTransactionHistoryItem
              { itemReference = e.referenceType,
                itemName = translatedRowItemName nameOf isVat e.referenceType mbReason,
                itemValue = e.amount,
                isCredit = e.toAccountId == walletAcc.id,
                status = e.status,
                lineRef = e.id.getId,
                subtitle = subtitleOf e payment,
                displayStatus = lineStatus (e.toAccountId == walletAcc.id) e payment,
                paymentOrder = paymentOrder,
                payment = payment,
                date = e.timestamp,
                reason = mbReason,
                rideShortId = (.shortId.getShortId) <$> mbRide,
                -- Only the ride's driver can open its details.
                rideId = (.id.getId) <$> mfilter ((== driverId) . (.driverId)) mbRide
              }
      historyLineKeyOf (e, item) = (\(key, _) -> (e.referenceId, key, item.isCredit, e.status)) <$> groupOf e.referenceType
      mergeHistoryItems parts =
        let (firstEntry, firstItem) = NE.head parts
         in case groupOf firstEntry.referenceType of
              Nothing -> (firstEntry, firstItem)
              Just (key, name) ->
                ( firstEntry,
                  firstItem
                    { WalletTransactionHistoryItem.itemReference = key,
                      WalletTransactionHistoryItem.itemName = name,
                      WalletTransactionHistoryItem.itemValue = sum (fmap ((.itemValue) . snd) parts),
                      -- The ride or plan fee of the line is the same for every part: the first that has one.
                      WalletTransactionHistoryItem.subtitle = Kernel.Prelude.listToMaybe (mapMaybe ((.subtitle) . snd) (NE.toList parts)),
                      WalletTransactionHistoryItem.rideShortId = Kernel.Prelude.listToMaybe (mapMaybe ((.rideShortId) . snd) (NE.toList parts)),
                      WalletTransactionHistoryItem.rideId = Kernel.Prelude.listToMaybe (mapMaybe ((.rideId) . snd) (NE.toList parts))
                    } ::
                    DriverWallet.WalletTransactionHistoryItem
                )
  pure (map snd (mergeConfiguredLines historyLineKeyOf mergeHistoryItems [(e, mkItem e) | e <- entries]))
  where
    -- Presentation mapping only; the canonical lifecycle lives on the transfer row.
    walletStatusFromTransfer = \case
      DTransfer.CREATED -> DWT.INITIATED
      DTransfer.SUBMITTED -> DWT.INITIATED
      DTransfer.IN_FLIGHT -> DWT.PROCESSING
      DTransfer.NEEDS_REVIEW -> DWT.PROCESSING
      DTransfer.SUCCEEDED -> DWT.SUCCESS
      DTransfer.FAILED -> DWT.FAILED
      DTransfer.REVERSED -> DWT.REFUNDED

-- | Where a history row's payment status comes from, fetched once per page.
data PaymentSources = PaymentSources
  { topupTransferByOrderId :: Map.Map Text DTransfer.Transfer,
    walletTxnByOrderId :: Map.Map Text DWT.WalletTransaction,
    autopayFeeById :: Map.Map Text DDF.DriverFee,
    executionAtByFeeId :: Map.Map Text Data.Time.UTCTime,
    payoutTransferByRequestId :: Map.Map Text DTransfer.Transfer,
    payoutRequestById :: Map.Map Text PR.PayoutRequest
  }

paymentInfoFor :: PaymentSources -> FLedgerEntry.LedgerEntry -> Maybe DriverWallet.WalletPaymentInfo
paymentInfoFor sources e
  | e.referenceType == walletReferenceTopup =
    let mbTransfer = Map.lookup e.referenceId sources.topupTransferByOrderId
        mbWalletTxn = Map.lookup e.referenceId sources.walletTxnByOrderId
        stage = case mbTransfer of
          Just t -> transferStage t.status
          Nothing -> maybe DriverWallet.SUCCESS (topupStage . (.status)) mbWalletTxn
     in Just
          (emptyPaymentInfo DriverWallet.TOPUP stage)
            { DriverWallet.initiatedAt = ((.createdAt) <$> mbTransfer) <|> ((.createdAt) <$> mbWalletTxn),
              DriverWallet.completedAt = if stage == DriverWallet.SUCCESS then Just e.timestamp else Nothing
            }
  | e.referenceType == WalletSubscription.walletReferenceAutopayRecharge =
    let mbFee = Map.lookup e.referenceId sources.autopayFeeById
     in Just
          (emptyPaymentInfo DriverWallet.AUTOPAY DriverWallet.SUCCESS)
            { DriverWallet.initiatedAt = (.createdAt) <$> mbFee,
              DriverWallet.scheduledAt = Map.lookup e.referenceId sources.executionAtByFeeId,
              DriverWallet.completedAt = Just e.timestamp
            }
  | e.referenceType == walletReferencePayout =
    let mbTransfer = Map.lookup e.referenceId sources.payoutTransferByRequestId
        mbPayout = Map.lookup e.referenceId sources.payoutRequestById
        stage = case mbTransfer of
          Just t -> transferStage t.status
          Nothing -> maybe (if e.status == FLedgerEntry.VOIDED then DriverWallet.FAILED else DriverWallet.PROCESSING) (payoutStage . (.status)) mbPayout
     in Just
          (emptyPaymentInfo DriverWallet.PAYOUT stage)
            { DriverWallet.initiatedAt = ((.createdAt) <$> mbTransfer) <|> ((.createdAt) <$> mbPayout) <|> Just e.timestamp,
              DriverWallet.scheduledAt = mbPayout >>= (.expectedCreditTime),
              DriverWallet.completedAt = if stage == DriverWallet.SUCCESS then ((.updatedAt) <$> mbTransfer) <|> ((.updatedAt) <$> mbPayout) else Nothing,
              DriverWallet.payoutVpa = mbPayout >>= (.customerVpa),
              DriverWallet.transactionId = mbPayout >>= (.payoutTransactionId)
            }
  | otherwise = Nothing
  where
    emptyPaymentInfo kind stage =
      DriverWallet.WalletPaymentInfo
        { kind,
          stage,
          referenceId = e.referenceId,
          initiatedAt = Nothing,
          scheduledAt = Nothing,
          completedAt = Nothing,
          payoutVpa = Nothing,
          transactionId = Nothing
        }

-- | What the driver is told about a history line (the Bool: it credits the wallet): money came back
-- on a reversed debit and on the reversal that credits it back; a top-up, AutoPay or withdrawal goes
-- by its payment; any other line by its ledger status. A reversal keeps its original's reference,
-- so a returned withdrawal's credit would otherwise read as its failed payout.
lineStatus :: Bool -> FLedgerEntry.LedgerEntry -> Maybe DriverWallet.WalletPaymentInfo -> DriverWallet.WalletLineStatus
lineStatus isCredit e mbPayment
  | not isCredit && isJust e.reversedBy = DriverWallet.MONEY_RETURNED
  | isCredit && isJust e.reversalOf = DriverWallet.MONEY_RETURNED
  | Just payment <- mbPayment = case payment.stage of
    DriverWallet.SUCCESS -> DriverWallet.DONE
    DriverWallet.FAILED -> DriverWallet.PAYMENT_FAILED
    DriverWallet.INITIATED -> DriverWallet.WAITING
    DriverWallet.PROCESSING -> DriverWallet.WAITING
  | otherwise = case e.status of
    FLedgerEntry.SETTLED -> DriverWallet.DONE
    FLedgerEntry.VOIDED -> DriverWallet.PAYMENT_FAILED
    FLedgerEntry.PENDING -> DriverWallet.WAITING
    FLedgerEntry.DUE -> DriverWallet.WAITING

-- | A scheduled AutoPay recharge, before it is charged: a credit that is waiting, dated when it was
-- scheduled, with the time it will be charged (when its notice has gone out). Its line is its driver fee.
scheduledAutopayLine :: TranslatedText -> DDF.DriverFee -> Maybe Data.Time.UTCTime -> DriverWallet.WalletTransactionHistoryItem
scheduledAutopayLine name fee mbExecutionAt =
  DriverWallet.WalletTransactionHistoryItem
    { itemReference = WalletSubscription.walletReferenceAutopayRecharge,
      itemName = name,
      -- a wallet recharge carries no tax: the fee is the amount
      itemValue = fee.platformFee.fee,
      isCredit = True,
      status = FLedgerEntry.PENDING,
      lineRef = fee.id.getId,
      subtitle = Nothing,
      displayStatus = DriverWallet.WAITING,
      paymentOrder = Nothing,
      payment =
        Just
          DriverWallet.WalletPaymentInfo
            { kind = DriverWallet.AUTOPAY,
              stage = DriverWallet.INITIATED,
              referenceId = fee.id.getId,
              initiatedAt = Just fee.createdAt,
              scheduledAt = mbExecutionAt,
              completedAt = Nothing,
              payoutVpa = Nothing,
              transactionId = Nothing
            },
      date = fee.createdAt,
      reason = Nothing,
      rideShortId = Nothing,
      rideId = Nothing
    }

-- | The entries a plan fee is debited as, each posted under the driver fee id.
planFeeReferenceTypes :: [Text]
planFeeReferenceTypes =
  [ WalletSubscription.walletReferenceSubscriptionFee,
    WalletSubscription.walletReferenceSubscriptionPenalty,
    WalletSubscription.walletReferenceSubscriptionTax Tax.GST,
    WalletSubscription.walletReferenceSubscriptionTax Tax.VAT
  ]

transferStage :: DTransfer.TransferStatus -> DriverWallet.WalletPaymentStage
transferStage = \case
  DTransfer.CREATED -> DriverWallet.INITIATED
  DTransfer.SUBMITTED -> DriverWallet.INITIATED
  DTransfer.IN_FLIGHT -> DriverWallet.PROCESSING
  DTransfer.NEEDS_REVIEW -> DriverWallet.PROCESSING
  DTransfer.SUCCEEDED -> DriverWallet.SUCCESS
  DTransfer.FAILED -> DriverWallet.FAILED
  DTransfer.REVERSED -> DriverWallet.FAILED

pdnNoticePeriod :: Kernel.Prelude.NominalDiffTime
pdnNoticePeriod = 24 * 3600

topupStage :: DWT.WalletTransactionStatus -> DriverWallet.WalletPaymentStage
topupStage = \case
  DWT.INITIATED -> DriverWallet.INITIATED
  DWT.PROCESSING -> DriverWallet.PROCESSING
  DWT.SUCCESS -> DriverWallet.SUCCESS
  _ -> DriverWallet.FAILED

payoutStage :: PR.PayoutRequestStatus -> DriverWallet.WalletPaymentStage
payoutStage = \case
  PR.INITIATED -> DriverWallet.INITIATED
  PR.PROCESSING -> DriverWallet.PROCESSING
  PR.RETRYING -> DriverWallet.PROCESSING
  PR.CASH_PENDING -> DriverWallet.PROCESSING
  PR.CREDITED -> DriverWallet.SUCCESS
  PR.CASH_PAID -> DriverWallet.SUCCESS
  _ -> DriverWallet.FAILED

--------------------------------------------------------------------------------
-- getWalletLedgerHistory
--------------------------------------------------------------------------------

getWalletLedgerHistory ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Environment.Flow DriverWallet.WalletLedgerEntriesResponse
  )
getWalletLedgerHistory = getWalletLedgerHistory' (.walletItemGroupsConfig) False

getWalletLedgerHistory' ::
  (DTConf.TransporterConfig -> Maybe [WalletItemGroupNode]) ->
  Bool ->
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe Data.Time.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Environment.Flow DriverWallet.WalletLedgerEntriesResponse
getWalletLedgerHistory' itemGroupsOf fetchEarnings (mbPersonId, _merchantId, mocId) mbFromDate mbToDate mbLimit mbOffset mbEntityId = withCityCurrencyRounding mocId $ do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  now <- getCurrentTime
  let fromDate = fromMaybe (Data.Time.UTCTime (Data.Time.utctDay now) 0) mbFromDate
      toDate = fromMaybe now mbToDate
  when (Data.Time.diffUTCTime toDate fromDate > fromIntegral (ledgerHistoryMaxDays * 24 * 3600 + 3600)) $
    throwError $ LedgerHistoryRangeTooLong ledgerHistoryMaxDays
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  mbOwner <- walletOwnerFor person transporterConfig
  (mbWalletAcc, mbControlAcc) <- case mbOwner of
    Nothing -> pure (Nothing, Nothing)
    Just (counterparty, ownerId, _)
      | fetchEarnings -> getWalletAndControlAccountsByOwner counterparty ownerId
      | otherwise -> (,Nothing) <$> getWalletAccountByOwner counterparty ownerId
  case (mbOwner, mbWalletAcc) of
    (Just (_, _, mbConcernedIndividualId), Just walletAcc) -> do
      let mbControlAccId = (.id) <$> mbControlAcc
          accountIds = walletAcc.id : maybeToList mbControlAccId
      let limit = min 100 (max 1 (fromMaybe 20 mbLimit))
          offset = max 0 (fromMaybe 0 mbOffset)
      entityIds <- case mbEntityId of
        Nothing -> pure []
        Just entityId -> do
          mbRide <- QRide.findById (Id entityId)
          pure $ entityId : [ride.bookingId.getId | Just ride <- [mbRide], ride.driverId == driverId]
      let matchesEntity e = e.referenceId `elem` entityIds || maybe False (`elem` entityIds) e.entityReferenceId
          keepEntry e = if null entityIds then e.status == FLedgerEntry.SETTLED else matchesEntity e && not (OfferPayout.isPendingOfferAmount e || OfferPayout.isRejectedOfferAmount e)
      entries <-
        if fetchEarnings && null entityIds
          then filter (keepWalletRef True . (.referenceType)) <$> fetchWalletLedgerEntries accountIds mbConcernedIndividualId fromDate toDate
          else filter keepEntry <$> QLedgerEntry.findByAccountsWithConcernedIndividual accountIds [] (Just fromDate) (Just toDate) Nothing Nothing mbConcernedIndividualId
      let showBalances =
            not fetchEarnings
              && isNothing mbConcernedIndividualId
              && null entityIds
              && Data.Time.diffUTCTime now toDate <= fromIntegral (ledgerHistoryMaxDays * 24 * 3600)
      mbEndingBalance <- if showBalances then Just <$> walletBalanceAt walletAcc toDate else pure Nothing
      buildWalletLedgerResponse itemGroupsOf person transporterConfig walletAcc mbControlAccId mbEndingBalance limit offset entries
    _ -> pure emptyLedgerEntriesResponse

walletBalanceAt :: (BeamFlow m r) => Account -> UTCTime -> m HighPrecMoney
walletBalanceAt walletAcc balanceTime = go (2 :: Int)
  where
    currentBalance = maybe walletAcc.balance (.balance) <$> FAccountService.getAccount walletAcc.id
    go retries = do
      before <- currentBalance
      now <- getCurrentTime
      if balanceTime >= now
        then pure before
        else do
          laterEntries <- QLedgerEntry.findSettledByAccountAfter walletAcc.id balanceTime
          after <- currentBalance
          if after == before || retries <= 0
            then pure $ after - sum (map walletEntryDelta laterEntries)
            else go (retries - 1)
    walletEntryDelta e = if e.toAccountId == walletAcc.id then e.amount else negate e.amount

buildWalletLedgerResponse ::
  (DTConf.TransporterConfig -> Maybe [WalletItemGroupNode]) ->
  DP.Person ->
  DTConf.TransporterConfig ->
  Account ->
  Maybe (Id Account) ->
  Maybe HighPrecMoney ->
  Int ->
  Int ->
  [FLedgerEntry.LedgerEntry] ->
  Environment.Flow DriverWallet.WalletLedgerEntriesResponse
buildWalletLedgerResponse itemGroupsOf person transporterConfig walletAcc mbControlAccId mbEndingBalance limit offset entries = do
  now <- getCurrentTime
  accountConfig <- FinanceAccountConfig.getAccountConfigForAccount transporterConfig.merchantOperatingCityId.getId walletAcc
  let accountIds = walletAcc.id : maybeToList mbControlAccId
      groups = groupEntriesByReference entries
      pageOfGroups = take limit (drop offset groups)
  nameOf <- walletItemNamer person.merchantOperatingCityId (fromMaybe ENGLISH person.language) (map (.referenceType) entries)
  groupOf <- walletItemGrouper person.merchantOperatingCityId (fromMaybe ENGLISH person.language) (itemGroupsOf transporterConfig)
  let isVat = isVatMerchant transporterConfig
      cutoff = maybe now (`FinanceAccountConfig.cutoffTimeFor` now) accountConfig.redeemableCutoff
      (additions, deductions, netAmount) =
        aggregateWalletRows nameOf groupOf isVat accountIds cutoff (map ledgerEntryToWalletRow entries)
  pageGroups <- buildLedgerEntryGroups nameOf groupOf isVat person accountIds mbControlAccId pageOfGroups
  pure
    DriverWallet.WalletLedgerEntriesResponse
      { additions = toLedgerTotal additions,
        deductions = toLedgerTotal deductions,
        netAmount,
        startingBalance = subtract netAmount <$> mbEndingBalance,
        endingBalance = mbEndingBalance,
        totalGroups = length groups,
        groups = pageGroups
      }

ledgerHistoryMaxDays :: Int
ledgerHistoryMaxDays = 31

emptyLedgerEntriesResponse :: DriverWallet.WalletLedgerEntriesResponse
emptyLedgerEntriesResponse =
  DriverWallet.WalletLedgerEntriesResponse
    { additions = emptyTotal,
      deductions = emptyTotal,
      netAmount = 0,
      startingBalance = Nothing,
      endingBalance = Nothing,
      totalGroups = 0,
      groups = []
    }
  where
    emptyTotal = DriverWallet.WalletLedgerTotal {totalAmount = 0, redeemableAmount = 0, nonRedeemableAmount = 0, items = []}

isWalletPayoutEntry :: FLedgerEntry.LedgerEntry -> Bool
isWalletPayoutEntry e = e.referenceType == walletReferencePayout

toLedgerTotal :: DriverWallet.WalletItemGroup -> DriverWallet.WalletLedgerTotal
toLedgerTotal itemGroup =
  DriverWallet.WalletLedgerTotal
    { totalAmount = itemGroup.totalAmount,
      redeemableAmount = sum (map (.redeemableBalance) itemGroup.items),
      nonRedeemableAmount = sum (map (.nonRedeemableBalance) itemGroup.items),
      items = itemGroup.items
    }

groupEntriesByReference :: [FLedgerEntry.LedgerEntry] -> [(Text, UTCTime, [FLedgerEntry.LedgerEntry])]
groupEntriesByReference entries =
  map (\(refId, (refEntries, latestAt)) -> (refId, latestAt, sortOn (.timestamp) refEntries)) $
    reverse $
      sortOn (\(_, (_, latestAt)) -> latestAt) $
        Map.toList $
          Map.fromListWith (\(es1, t1) (es2, t2) -> (es1 <> es2, max t1 t2)) [(e.referenceId, ([e], e.timestamp)) | e <- entries]

buildLedgerEntryGroups ::
  (Text -> Text -> TranslatedText) ->
  (Text -> Maybe (Text, TranslatedText)) ->
  Bool ->
  DP.Person ->
  [Id Account] ->
  Maybe (Id Account) ->
  [(Text, UTCTime, [FLedgerEntry.LedgerEntry])] ->
  Environment.Flow [DriverWallet.WalletLedgerEntryGroup]
buildLedgerEntryGroups nameOf groupOf isVat viewer accountIds mbControlAccId groups = do
  bookings <- QBooking.findAllByIds [Id refId | (refId, _, _) <- groups]
  rides <- if null bookings then pure [] else QRide.findRidesByBookingId (map (.id) bookings)
  rideDetails <- QRideDetails.findAllByRideIds (map (.id) rides)
  let otherDriverIds = filter (/= viewer.id) (map (.driverId) rides)
  otherDrivers <- if null otherDriverIds then pure [] else QPerson.getDriversByIdIn otherDriverIds
  let payoutRequestIds = [refId | (refId, _, refEntries) <- groups, any isWalletPayoutEntry refEntries]
  payoutTransfers <- QTransferExtra.findByDirectionRefTypeAndRefIds DTransfer.OUTBOUND walletReferencePayout payoutRequestIds
  payoutRequests <- QPayoutRequestExtra.findByIds payoutRequestIds
  let onlineBookingIds = [b.id.getId | b <- bookings, bookingIsOnline b == Just True]
  onlineTaxEntries <-
    if isVat || null onlineBookingIds
      then pure []
      else QLedgerEntry.findByReferenceTypesAndReferenceIds (Map.keys onlineTaxBaseReferenceTypes) onlineBookingIds
  onlineNameOf <- if null (govtTaxLegs onlineTaxEntries) then pure nameOf else walletItemNamer viewer.merchantOperatingCityId (fromMaybe ENGLISH viewer.language) [walletItemOnlineRideFare, walletItemOnlineRideGst]
  let bookingById = Map.fromList [(b.id.getId, b) | b <- bookings]
      onlineTaxLegsByBooking = Map.fromListWith (<>) [(e.referenceId, [e]) | e <- govtTaxLegs onlineTaxEntries]
      ridesByBookingId = Map.fromListWith (<>) [(r.bookingId.getId, [r]) | r <- rides]
      vehicleNumberByRideId = vehicleNumbersByRideId rideDetails
      driverNameById = Map.fromList [(d.id.getId, QRide.personFullName d) | d <- viewer : otherDrivers]
      sources =
        PaymentSources
          { topupTransferByOrderId = Map.empty,
            walletTxnByOrderId = Map.empty,
            autopayFeeById = Map.empty,
            executionAtByFeeId = Map.empty,
            payoutTransferByRequestId = Map.fromList [(t.referenceId, t) | t <- payoutTransfers],
            payoutRequestById = Map.fromList [(pr.id.getId, pr) | pr <- payoutRequests]
          }
      mkGroup (refId, latestAt, refEntries) =
        let mbBooking = Map.lookup refId bookingById
            mbRide = pickBookingRide =<< Map.lookup refId ridesByBookingId
            groupType
              | any isWalletPayoutEntry refEntries = DriverWallet.WALLET_PAYOUT
              | Just booking <- mbBooking, booking.status == DRB.CANCELLED = DriverWallet.CANCELLED_BOOKING
              | isJust mbBooking = DriverWallet.RIDE
              | otherwise = DriverWallet.OTHER
            signedAmount e = if e.toAccountId `elem` accountIds then e.amount else negate e.amount
            payoutHolds = filter (\e -> isWalletPayoutEntry e && e.entryType /= FLedgerEntry.Reversal) refEntries
            mbRideInfo = mkLedgerRideInfo driverNameById vehicleNumberByRideId <$> mbBooking <*> mbRide
            mbPayoutInfo = Kernel.Prelude.listToMaybe (Kernel.Prelude.mapMaybe (paymentInfoFor sources) payoutHolds)
         in DriverWallet.WalletLedgerEntryGroup
              { referenceId = refId,
                groupType,
                date = latestAt,
                netAmount = sum (map signedAmount refEntries),
                groupData = (DriverWallet.RideWallet <$> mbRideInfo) <|> (DriverWallet.PayoutWallet <$> mbPayoutInfo),
                entries =
                  groupLedgerItems groupOf $
                    withOnlineTaxBreakup
                      onlineNameOf
                      (sortOn (.timestamp) (Map.findWithDefault [] refId onlineTaxLegsByBooking))
                      (map (mkLedgerEntryItem nameOf isVat accountIds mbControlAccId) refEntries)
              }
  pure (map mkGroup groups)

pickBookingRide :: [DRide.Ride] -> Maybe DRide.Ride
pickBookingRide rides = Kernel.Prelude.listToMaybe (reverse (sortOn rank rides))
  where
    rank r = (r.status /= DRide.CANCELLED, r.createdAt)

vehicleNumbersByRideId :: [DRD.RideDetails] -> Map.Map Text Text
vehicleNumbersByRideId rideDetails = Map.fromList [(rd.id.getId, rd.vehicleNumber) | rd <- rideDetails]

mkLedgerRideInfo :: Map.Map Text Text -> Map.Map Text Text -> DRB.Booking -> DRide.Ride -> DriverWallet.WalletLedgerRideInfo
mkLedgerRideInfo driverNameById vehicleNumberByRideId booking ride =
  DriverWallet.WalletLedgerRideInfo
    { rideId = ride.id,
      rideShortId = ride.shortId.getShortId,
      rideEndTime = ride.tripEndTime,
      driverId = ride.driverId,
      driverName = Map.lookup ride.driverId.getId driverNameById,
      vehicleNumber = Map.lookup ride.id.getId vehicleNumberByRideId,
      isOnline = bookingIsOnline booking
    }

bookingIsOnline :: DRB.Booking -> Maybe Bool
bookingIsOnline booking = booking.ledgerWriteMode <|> (isOnlinePaymentInstrument <$> booking.paymentInstrument)

mkLedgerEntryItem :: (Text -> Text -> TranslatedText) -> Bool -> [Id Account] -> Maybe (Id Account) -> FLedgerEntry.LedgerEntry -> DriverWallet.WalletLedgerEntryItem
mkLedgerEntryItem nameOf isVat accountIds mbControlAccId e =
  DriverWallet.WalletLedgerEntryItem
    { account = Just (ledgerAccountLabel mbControlAccId e),
      entryId = e.id,
      itemReference = e.referenceType,
      itemName = translatedRowItemName nameOf isVat e.referenceType (e.metadataV2 >>= (.reason)),
      itemValue = e.amount,
      isCredit = e.toAccountId `elem` accountIds,
      isReversal = e.entryType == FLedgerEntry.Reversal,
      date = e.timestamp,
      status = Just e.status,
      settlementStatus = e.settlementStatus,
      entityReferenceType = e.entityReferenceType,
      entityReferenceId = e.entityReferenceId,
      reversalOf = e.reversalOf,
      isDisplayOnly = Nothing,
      reason = e.metadataV2 >>= (.reason)
    }

ledgerAccountLabel :: Maybe (Id Account) -> FLedgerEntry.LedgerEntry -> Text
ledgerAccountLabel mbControlAccId e
  | isJust mbControlAccId && (Just e.toAccountId == mbControlAccId || Just e.fromAccountId == mbControlAccId) = "CONTROL"
  | otherwise = "LIABILITY"

onlineTaxBaseReferenceTypes :: Map.Map Text Text
onlineTaxBaseReferenceTypes =
  Map.fromList
    [ (walletReferenceRideTax Tax.GST, walletReferenceBaseRide),
      ("GSTOnline", walletReferenceBaseRide),
      (walletReferenceTollChargesTax Tax.GST, walletReferenceTollCharges),
      (walletReferenceParkingChargesTax Tax.GST, walletReferenceParkingCharges),
      (walletReferenceAirportEntryFeeChargesTax Tax.GST, walletReferenceAirportEntryFeeCharges)
    ]

govtTaxLegs :: [FLedgerEntry.LedgerEntry] -> [FLedgerEntry.LedgerEntry]
govtTaxLegs taxEntries = filter isGovtLeg live
  where
    live = filter (\e -> e.entryType /= FLedgerEntry.Reversal && isNothing e.reversedBy) taxEntries
    isGovtLeg e =
      e.status == FLedgerEntry.SETTLED
        && any (\prev -> prev.referenceId == e.referenceId && prev.referenceType == e.referenceType && prev.toAccountId == e.fromAccountId) live

-- | The references that name the grossed-up online ride fare and its GST line.
walletItemOnlineRideFare, walletItemOnlineRideGst :: Text
walletItemOnlineRideFare = "OnlineRideFare"
walletItemOnlineRideGst = "OnlineRideGst"

withOnlineTaxBreakup :: (Text -> Text -> TranslatedText) -> [FLedgerEntry.LedgerEntry] -> [DriverWallet.WalletLedgerEntryItem] -> [DriverWallet.WalletLedgerEntryItem]
withOnlineTaxBreakup nameOf taxLegs items = case appliedLegs of
  leg : _ | not (any (.isReversal) items) -> reverse throughLastGrossed <> [gstItem leg] <> reverse afterLastGrossed
  _ -> items
  where
    taxByBase = Map.fromListWith (+) [(baseRef, leg.amount) | leg <- taxLegs, Just baseRef <- [Map.lookup leg.referenceType onlineTaxBaseReferenceTypes]]
    (unmatchedTax, grossedItems) = mapAccumL grossUp taxByBase items
    grossUp pendingTax item = case Map.lookup item.itemReference pendingTax of
      Just tax
        | item.isCredit && not item.isReversal && isNothing item.entityReferenceType ->
          ( Map.delete item.itemReference pendingTax,
            item
              { WalletLedgerEntryItem.itemName = if item.itemReference == walletReferenceBaseRide then nameOf walletItemOnlineRideFare "Ride Fare" else item.itemName,
                WalletLedgerEntryItem.itemValue = item.itemValue + tax,
                WalletLedgerEntryItem.isDisplayOnly = Just True
              } ::
              DriverWallet.WalletLedgerEntryItem
          )
      _ -> (pendingTax, item)
    appliedLegs = filter (\leg -> maybe False (`Map.notMember` unmatchedTax) (Map.lookup leg.referenceType onlineTaxBaseReferenceTypes)) taxLegs
    (afterLastGrossed, throughLastGrossed) = break ((== Just True) . (.isDisplayOnly)) (reverse grossedItems)
    gstItem leg =
      DriverWallet.WalletLedgerEntryItem
        { account = Nothing,
          entryId = leg.id,
          itemReference = leg.referenceType,
          itemName = nameOf walletItemOnlineRideGst "GST",
          itemValue = sum (map (.amount) appliedLegs),
          isCredit = False,
          isReversal = False,
          date = leg.timestamp,
          status = Just leg.status,
          settlementStatus = leg.settlementStatus,
          entityReferenceType = leg.entityReferenceType,
          entityReferenceId = leg.entityReferenceId,
          reversalOf = Nothing,
          isDisplayOnly = Just True,
          reason = Nothing
        }

--------------------------------------------------------------------------------
-- getWalletPayoutHistory
--------------------------------------------------------------------------------

getWalletPayoutHistory ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe Data.Time.UTCTime ->
    Kernel.Prelude.Maybe [PR.PayoutRequestStatus] ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Environment.Flow DriverWallet.PayoutHistoryResponse
  )
getWalletPayoutHistory (mbPersonId, merchantId, mocId) mbFrom mbTo mbStatuses mbLimit mbOffset = withCityCurrencyRounding mocId $ do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  let rounded = roundAmountByCurrency transporterConfig.currency
  let statuses = fromMaybe [] mbStatuses
      limit = mbLimit
      offset = mbOffset

  refreshNonTerminalWalletPayouts driverId
  -- EXCLUDED rows are for admins (the driver gets a push); dropped in the query so limit/offset stay right.
  items <- PayoutItems.getPayoutItems driverId.getId mbFrom mbTo statuses [PR.EXCLUDED, PR.APPROVAL_PENDING] limit offset

  let apiItems = map (toHistoryItem rounded) items
      totalPaidOut = rounded $ sum [fromMaybe 0 i.amount | i <- items, isPaidOut i.status]
      totalPending = rounded $ sum [fromMaybe 0 i.amount | i <- items, isPending i.status]
      lastPayout = Kernel.Prelude.listToMaybe [toHistoryItem rounded i | i <- items, isPaidOut i.status]

  nextScheduledPayoutAt <- nextWalletSweepAt merchantId mocId

  pure $
    DriverWallet.PayoutHistoryResponse
      { totalPaidOut,
        lastPayout,
        totalPending,
        items = apiItems,
        nextScheduledPayoutAt
      }
  where
    refreshNonTerminalWalletPayouts driverId = do
      pending <- QPayoutRequestExtra.findByBeneficiaryWithFilters driverId.getId Nothing Nothing [PR.INITIATED, PR.PROCESSING] [] Nothing Nothing
      forM_ pending $ \pr ->
        whenJust pr.payoutTransactionId $ \payoutOrderId -> do
          mbOrder <- QPayoutOrder.findById (Id payoutOrderId)
          whenJust mbOrder $ \order ->
            void $ withTryCatch ("refreshWalletPayout:" <> pr.id.getId) (UIPayout.refreshPayoutOrderWithSettlement order)

    isPaidOut s = s == PR.CREDITED || s == PR.CASH_PAID
    isPending s = s == PR.INITIATED || s == PR.PROCESSING

    toHistoryItem :: (HighPrecMoney -> HighPrecMoney) -> PayoutItems.PayoutItem -> DriverWallet.PayoutHistoryItem
    toHistoryItem rounded i =
      DriverWallet.PayoutHistoryItem
        { amount = rounded <$> i.amount,
          payoutFee = rounded i.payoutFee,
          entityName = i.entityName,
          status = i.status,
          timestamp = i.timestamp,
          payoutMethod = i.payoutMethod,
          payoutVpa = i.payoutVpa,
          bankName = i.bankName,
          bankAccountLast4 = i.bankAccountLast4,
          payoutType = i.payoutType,
          transactionId = i.transactionId,
          bankReference = i.bankReference,
          bankReferenceType = i.bankReferenceType,
          statusUpdatedAt = Just i.statusUpdatedAt,
          transferAmount = rounded <$> i.transferAmount,
          ledgerTransferAmount = rounded <$> i.ledgerTransferAmount,
          merchantTopUpAmount = rounded <$> i.merchantTopUpAmount,
          supportReferences = i.supportReferences,
          failureReason = i.failureReason,
          payoutRequestId = Just i.payoutRequestId,
          ledgerEntryIds = i.ledgerEntryIds
        }

-- | When the city's automatic wallet payout will next run, for the payout history screen. Nothing
--   unless all three gates the sweep job checks are on: the (Liability, DRIVER) class config's
--   transferOutEnabled, the DRIVER_WALLET_TRANSACTION ScheduledPayoutConfig's isEnabled, and an enabled
--   kernel sweep rule. Uses the queued sweep job's own run time, so interval schedules (HOURLY,
--   EVERY_N_DAYS) match the job; falls back to the rule's next run when no job is queued.
nextWalletSweepAt ::
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Environment.Flow (Maybe UTCTime)
nextWalletSweepAt merchantId mocId = do
  driverClassCfg <-
    FinanceAccountConfig.getAccountConfig
      FinanceAccountConfig.AccountClass
        { merchantId = merchantId.getId,
          merchantOperatingCityId = mocId.getId,
          accountType = FAccount.Liability,
          counterpartyType = Just FAccount.DRIVER,
          subLedger = Nothing
        }
  mbSweepConfig <- getOneConfig (ScheduledPayoutConfigDimensions {merchantOperatingCityId = mocId.getId, isEnabled = Nothing, payoutCategory = Just DPayment.DRIVER_WALLET_TRANSACTION}) Nothing
  mbSweepRule <- findKernelSweepRule merchantId mocId
  case (driverClassCfg.transferOutEnabled, mfilter (.isEnabled) mbSweepConfig, mbSweepRule) of
    (True, Just sweepConfig, Just sweepRule) -> do
      mbQueuedAt <- nextQueuedSweepRunAt sweepConfig
      case mbQueuedAt of
        Just queuedAt -> pure (Just queuedAt)
        Nothing -> Just . KernelSweep.computeNextRunTime sweepRule <$> getCurrentTime
    _ -> pure Nothing

--------------------------------------------------------------------------------
-- postWalletPayout
--------------------------------------------------------------------------------

-- | All context needed for payout operations, loaded once at the start.
postWalletPayout ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Environment.Flow APISuccess.APISuccess
  )
postWalletPayout (mbPersonId, merchantId, mocId) = do
  ctx <- loadPayoutContext mbPersonId merchantId mocId
  ensurePayoutsEnabled ctx
  ensureInstantPayoutAllowed ctx
  let params =
        WalletPayoutParams
          { payoutType = PR.INSTANT,
            mbMinimumPayoutOverride = Nothing, -- the class config's minTransferOutAmount applies
            throwOnBelowMinimum = True,
            mbEntryPayout = Nothing
          }
  runInstantPayout ctx params
  pure APISuccess.Success

--------------------------------------------------------------------------------
-- postWalletTopup (finance ledger: platform Asset -> driver RideCredit, reference WalletTopup)
--------------------------------------------------------------------------------

postWalletTopup ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id DP.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    DriverWallet.TopUpRequest ->
    Environment.Flow PlanSubscribeRes
  )
postWalletTopup (mbPersonId, merchantId, mocId) = doWalletTopup mbPersonId merchantId mocId
  where
    doWalletTopup mbP mId mocId0 r =
      do
        driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbP
        driverInfo <- QDI.findById driverId >>= fromMaybeM DriverInfoNotFound
        when driverInfo.blocked $ throwError (DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason))
        when (r.amount <= 0) $ throwError $ InvalidRequest "Top-up amount must be greater than zero"
        Redis.whenWithLockRedisAndReturnValue (makeWalletTopupLockKey driverId.getId) 10 $ do
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId0.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId0.getId)
          walletAccount <-
            FAccountService.getOrCreateAccount
              AccountInput
                { accountType = FAccount.Liability,
                  counterpartyType = Just FAccount.DRIVER,
                  counterpartyId = Just driverId.getId,
                  subLedger = Nothing,
                  currency = transporterConfig.currency,
                  merchantId = mId.getId
                }
              >>= fromEitherM (\e -> InternalError ("Failed to resolve wallet account for topup: " <> show e))
          -- The whole recharge process (reuse/supersede of open intents, order creation,
          -- the transfer row, the SDK payload) is the kernel's; PSP-speak lives in the
          -- rail module. The typed order response is tapped at source (the kernel keeps
          -- payloads opaque), so no JSON re-decode.
          respRef <- newIORef Nothing
          (topupTransfer, _payload) <-
            Inbound.initiateTransferIn
              (Rails.mkJuspayPgInboundRail driverId mId mocId0 (liftIO . writeIORef respRef . Just))
              Inbound.InboundSpec
                { amount = r.amount,
                  referenceType = walletReferenceTopup,
                  accountId = walletAccount.id,
                  metadata = DTransfer.emptyTransferMetadata,
                  -- one wallet serves every city: top-up follows the city the app is used in
                  merchantOperatingCityId = mocId0.getId
                }
              >>= either
                ( \case
                    -- config gate, not a server fault: tell the app, not the pager
                    TransferError TRANSFER_IN_DISABLED _ -> throwError $ InvalidRequest "Wallet top-up is not enabled for this city"
                    e -> throwError $ InternalError ("Failed to initiate topup transfer: " <> show e)
                )
                pure
          orderResp <- readIORef respRef >>= fromMaybeM (InternalError "Topup order response missing after collect")
          -- TRANSITIONAL dual-write for the staggered release: old pods still read
          -- wallet_transaction (reuse query, webhook update, UI). Dropped together with
          -- the table once the post-release backfill (migration 0017) has run.
          mirrorWalletTransaction driverId mId mocId0 r.amount (Id topupTransfer.referenceId)
          pure $
            PlanSubscribeRes
              { orderId = Id topupTransfer.referenceId,
                orderResp
              }
        >>= \case
          Right res -> pure res
          Left _ -> throwError WalletTopupLockFailed

    -- TRANSITIONAL (see above): mirror of the pre-kernel intent bookkeeping.
    --   The kernel re-serves the open order of the same amount, whose row a status poll may already
    --   have moved past INITIATED: a second row for one order makes the webhook's update fail and
    --   the credit never post, so an order that has a row (in any status) gets no new one.
    mirrorWalletTransaction driverId mId mocId0 amount orderId = do
      orderHasRow <- QWalletTransaction.existsByPaymentOrderId orderId
      unless orderHasRow $ do
        mbExisting <- QWalletTransaction.findByDriverIdAndStatus driverId DWT.INITIATED
        whenJust mbExisting $ \existing -> QWalletTransaction.updateStatusByPaymentOrderId DWT.EXPIRED existing.paymentOrderId
        walletTxnId <- generateGUID
        now <- getCurrentTime
        QWalletTransaction.create $
          DWT.WalletTransaction
            { id = Id walletTxnId,
              driverId = driverId,
              paymentOrderId = orderId,
              amount = amount,
              status = DWT.INITIATED,
              merchantId = Just mId,
              merchantOperatingCityId = Just mocId0,
              createdAt = now,
              updatedAt = now
            }

    makeWalletTopupLockKey :: Text -> Text
    makeWalletTopupLockKey dId = "wallet-topup-lock:" <> dId

-- | "Clear dues" from the driver app in a wallet-subscription city: a wallet top-up of what the driver
--   is short of their tier's minimum balance, so one payment brings them back to the minimum and lets
--   them go online again (0 when the tier has no minimum). Nothing (the caller keeps the payment-link
--   flow) outside wallet cities, and while the driver still has overdue fees the dues migration has not
--   moved into the wallet yet.
clearDuesByWalletTopup ::
  ( Kernel.Types.Id.Id DP.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.Flow (Maybe PlanSubscribeRes)
clearDuesByWalletTopup (driverId, merchantId, mocId) = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  walletSubscriptionCity <- WA.isDriverWalletSubscriptionCity transporterConfig
  if not walletSubscriptionCity
    then pure Nothing
    else do
      unmigratedDues <- QDF.findAllByStatusAndDriverIdWithServiceName driverId [DDF.PAYMENT_OVERDUE] Nothing YATRI_SUBSCRIPTION
      if not (null unmigratedDues)
        then pure Nothing
        else do
          (ownerCounterparty, ownerId) <- WalletSubscription.resolveWalletOwner Nothing driverId
          balance <- fromMaybe 0 <$> WA.getWalletAvailableBalanceByOwner ownerCounterparty ownerId
          mbVariant <- fmap (.variant) <$> QVehicle.findById driverId
          tiers <- CQVST.findAllByMerchantOpCityId mocId Nothing
          let minimumBalance = fromMaybe 0 (mbVariant >>= WA.tierMinimum tiers)
              shortfall = minimumBalance - balance
          when (shortfall <= 0) $ throwError $ InvalidRequest "No dues to clear"
          Just <$> postWalletTopup (Just driverId, merchantId, mocId) DriverWallet.TopUpRequest {amount = shortfall, purpose = Nothing}

--------------------------------------------------------------------------------
-- recordAirportCashRecharge (booth operator took cash; credit driver wallet, idempotent by referenceId)
--------------------------------------------------------------------------------

-- | Shared helper to build a FinanceCtx for driver wallet recharges (topup/cash).
--   Populates merchant/supplier metadata so invoices and analytics have rich context.
--   Supplier name/address come from transporterConfig.invoiceConfig (wallet* fields).
mkDriverWalletFinanceCtx ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  Id DP.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Currency ->
  Text -> -- referenceId (order id or booth receipt id)
  Bool -> -- caller-resolved driverWalletConfig.enableWalletGatedTierCheck
  Maybe DTConf.InvoiceConfig -> -- caller-resolved transporterConfig.invoiceConfig
  m FinanceCtx
mkDriverWalletFinanceCtx driverId merchantId mocId currency referenceId walletGateEnabled mbInvoiceConfig = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  merchantOpCity <- CQMOC.findById mocId >>= fromMaybeM (MerchantOperatingCityNotFound mocId.getId)
  let mName = Just merchant.name
      mShortId = Just merchant.shortId.getShortId
      address =
        Just $
          fromMaybe
            ( show merchantOpCity.city
                <> ", "
                <> show merchantOpCity.state
                <> ", "
                <> show merchantOpCity.country
            )
            merchantOpCity.address
      supplierName = (mbInvoiceConfig >>= (.walletInvoiceSupplierName)) <|> mName
      supplierAddress = (mbInvoiceConfig >>= (.walletInvoiceSupplierAddress)) <|> address
      merchantGstin = merchantOpCity.gstin <|> merchant.gstin
      supplierId = Just merchantId.getId
  (issuedToName, _) <- driverInvoiceParty mocId driverId Nothing
  pure
    FinanceCtx
      { merchantId = merchantId.getId,
        merchantOpCityId = mocId.getId,
        currency = currency,
        isOnline = False,
        counterpartyType = FAccount.DRIVER,
        counterpartyId = driverId.getId,
        concernedIndividualId = Just driverId.getId,
        referenceId = referenceId,
        entityReferenceId = Nothing,
        entityReferenceType = Nothing,
        merchantName = mName,
        merchantShortId = mShortId,
        issuedByAddress = address,
        supplierName = supplierName,
        supplierGSTIN = merchantGstin,
        merchantGstin = merchantGstin,
        supplierVatNumber = merchant.vatNumber,
        supplierAddress = supplierAddress,
        merchantVatNumber = merchant.vatNumber,
        supplierId = supplierId,
        panOfParty = Nothing,
        panType = Nothing,
        tdsRateReason = Nothing,
        emitLedgerEntries = True,
        fromLocationAddress = Nothing,
        issuedToName = issuedToName,
        invoiceIssuedById = Nothing,
        enableWalletGatedTierCheck = walletGateEnabled,
        buyerCounterpartyId = Nothing,
        initialSettlementStatus = Nothing
      }

-- | Record airport booth cash recharge: credit driver wallet (PlatformAsset → OwnerLiability)
--   with referenceType = walletReferenceAirportCashRecharge. Idempotent by referenceId (e.g. booth receipt id).
--   A negative amount performs a reversal: the accounts are swapped (OwnerLiability → PlatformAsset)
--   for the absolute amount and no invoice is generated.
recordAirportCashRecharge ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    Redis.HedisLTSFlowEnv r,
    Redis.HedisFlow m r,
    Finance.HasActorInfo m r,
    PostActionsEnv r
  ) =>
  (Id DP.Person, Id Domain.Types.Merchant.Merchant, Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) ->
  HighPrecMoney ->
  Text -> -- referenceId for idempotency (e.g. booth receipt id)
  Maybe Text -> -- reason for the booth payment (stored on the ledger entry metadata)
  m ()
recordAirportCashRecharge (driverId, merchantId, mocId) amount referenceId mbReason = do
  driverInfo <- QDI.findById driverId >>= fromMaybeM DriverInfoNotFound
  when driverInfo.blocked $ throwError (DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason))
  now <- getCurrentTime
  effectiveAirport <- QDI.resolveAirportRestriction now driverInfo
  when (effectiveAirport == DI.BLOCKED) $ throwError DriverNotEnabledForAirport
  when (amount == 0) $ throwError $ InvalidRequest "Cash recharge amount must not be zero"
  let isReversal = amount < 0
      absAmount = abs amount
      referenceType = if isReversal then walletReferenceAirportCashWithdrawal else walletReferenceAirportCashRecharge
  -- Under the wallet lock so this credit can't interleave with another posting on the wallet.
  withOwnerLock driverId.getId $ do
    existing <- getEntriesByReference referenceType referenceId
    when (null existing) $ do
      merchantOpCity <- CQMOC.findById mocId >>= fromMaybeM (MerchantOperatingCityNotFound mocId.getId)
      let currency = merchantOpCity.currency
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
      ctx <- mkDriverWalletFinanceCtx driverId merchantId mocId currency referenceId (fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck) transporterConfig.invoiceConfig
      let cashRechargeInvoiceConfig =
            InvoiceConfig
              { invoiceType = SubscriptionPurchase,
                issuedToType = DRIVER,
                issuedToId = driverId.getId,
                issuedToName = Nothing,
                issuedToAddress = Nothing,
                issuedById = Nothing,
                referenceId = Nothing,
                lineItems = [InvoiceLineItem {description = "Airport Cash Recharge", descriptionType = Just AirportCashRecharge, quantity = 1, unitPrice = amount, lineTotal = amount, isExternalCharge = False, groupId = Just "g-airport", itemType = Just Fare}],
                gstBreakdown = Nothing,
                taxableBaseByEntryRef = mempty, -- single-entry; fallback formula is correct
                isVat = isVatMerchant transporterConfig,
                issuedToTaxNo = Nothing,
                issuedByTaxNo = Nothing,
                paymentMode = Just "CASH",
                periodStart = Nothing,
                periodEnd = Nothing
              }
      let mbLedgerMetadata =
            mbReason <&> \reason ->
              LedgerEntryMetadata
                { d2cReferralEarnings = Nothing,
                  d2dReferralEarnings = Nothing,
                  dailyStatsId = Nothing,
                  driverPayable = Nothing,
                  payoutOrderId = Nothing,
                  reason = Just reason,
                  subscriptionAllocations = Nothing
                }
      result <-
        runFinance ctx $
          if isReversal
            then void $ transfer OwnerLiability PlatformAsset absAmount referenceType mbLedgerMetadata
            else do
              _ <- transfer PlatformAsset OwnerLiability amount referenceType mbLedgerMetadata
              void $ invoice cashRechargeInvoiceConfig
      (_, entryIds) <- fromEitherM (\e -> WalletLedgerEntryFailed ("airport cash recharge: " <> show e)) result
      when isReversal $ markEntriesAsClaimed entryIds
