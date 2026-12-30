{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Thin helpers extracted from SharedLogic.Finance.Wallet, with no dependency on it -- lets
--   Wallet.hs and VehicleServiceTier.hs both use them without a Wallet<->PostActions import cycle (see the Import-cycle note in docs/backend/design/post-actions-finance-plan.md).
module SharedLogic.Finance.WalletAccount
  ( getWalletAccountByOwner,
    getControlAccountByOwner,
    getWalletAndControlAccountsByOwner,
    getWalletBalanceByOwner,
    hasMinWalletBalance,
    validateWalletDebitAmount,
    getControlBalanceByOwner,
    computeTdsRateReason,
    estimateWalletDeductions,
    walletReferenceStatutoryHold,
    cashWalletCheckEnabled,
    estimateBufferedStatutoryDeductions,
    shouldCheckCashWallet,
    getWalletHoldBalanceByOwner,
    makeWalletOfferHoldsKey,
    makePrepaidOfferHoldsKey,
    estimateOfferDeductions,
    getWalletOfferHoldTotalExcluding,
    getPrepaidOfferHoldTotalExcluding,
    getWalletAvailableBalanceByOwner,
    buildDriverChargeCtx,
    isDriverWalletSubscriptionCity,
    isFleetWalletSubscriptionCity,
    resolveWalletOwner,
    isMinBalanceEnforced,
    walletClassConfig,
    driverWalletConfigErrors,
    walletMinBalanceExemptTagName,
    isWalletMinBalanceExempt,
    tierMinimum,
    autopayTriggerBalance,
    findWalletAccountsByOwners,
  )
where

import Control.Applicative ((<|>))
import qualified Domain.Types.DriverPanCard as DPanCard
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.VehicleServiceTier as DVST
import qualified Domain.Types.VehicleVariant as DV
import Kernel.Prelude
import Kernel.Types.Common
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.Account as QFAccount
import Lib.Finance.TempBalanceHold (getOfferHoldTotalExcludingAtKey)
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT

-- | Wallet (Liability, pooled) accounts of one owner type for many owners, in one query. The query is
--   scoped by owner type, so a person holding both a DRIVER and a FLEET_OWNER wallet gets only the
--   one asked for and one can't overwrite the other.
--   Statutory holds are not subtracted: they only exist with the cash-ride gate on, which
--   wallet-subscription cities keep off.
findWalletAccountsByOwners ::
  (BeamFlow m r) =>
  CounterpartyType ->
  [Text] ->
  m [Account]
findWalletAccountsByOwners counterpartyType ownerIds
  | null ownerIds = pure []
  | otherwise = QFAccount.findAllByCounterpartyIdsAndType (Just <$> ownerIds) (Just counterpartyType) Liability Nothing

getWalletAccountByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  m (Maybe Account)
getWalletAccountByOwner counterpartyType ownerId =
  findAccountsByCounterparty (Just counterpartyType) (Just ownerId) Liability

-- | Returns the driver's Control (cash-earnings memo) account, if any. Distinct
--   from the Liability wallet account — Control tracks cumulative cash ride
--   earnings (direct rider → driver), while Liability tracks what the platform
--   actually owes the driver.
getControlAccountByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  m (Maybe Account)
getControlAccountByOwner counterpartyType ownerId =
  findAccountsByCounterparty (Just counterpartyType) (Just ownerId) Control

-- | Fetch both Liability (real wallet) and Control (cash-earnings memo)
--   accounts for an owner. Used by the driver wallet transactions feed which
--   merges entries across both so cash rides surface alongside online earnings.
getWalletAndControlAccountsByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  m (Maybe Account, Maybe Account)
getWalletAndControlAccountsByOwner counterpartyType ownerId = do
  mbLiability <- findAccountsByCounterparty (Just counterpartyType) (Just ownerId) Liability
  mbControl <- findAccountsByCounterparty (Just counterpartyType) (Just ownerId) Control
  pure (mbLiability, mbControl)

getWalletBalanceByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  m (Maybe HighPrecMoney)
getWalletBalanceByOwner counterpartyType ownerId = do
  mbAcc <- getWalletAccountByOwner counterpartyType ownerId
  pure $ mbAcc <&> (.balance)

hasMinWalletBalance ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Maybe HighPrecMoney ->
  Text ->
  m Bool
hasMinWalletBalance counterpartyType mbMinBalance ownerId =
  case mbMinBalance of
    Nothing -> pure True
    Just minBalance -> maybe False (>= minBalance) <$> getWalletBalanceByOwner counterpartyType ownerId

-- | Ensures a wallet debit amount does not exceed the owner's current liability balance.
validateWalletDebitAmount ::
  (BeamFlow m r, MonadFlow m) =>
  CounterpartyType ->
  Text ->
  HighPrecMoney ->
  m ()
validateWalletDebitAmount counterpartyType ownerId debitAmount = do
  walletBalance <-
    getWalletBalanceByOwner counterpartyType ownerId
      >>= maybe (throwError (InvalidRequest "Wallet balance not found")) pure
  when (debitAmount > walletBalance) $
    throwError (InvalidRequest $ "Could not debit more than wallet balance: " <> show walletBalance)

-- | Balance of the Control (cash-earnings memo) account.
getControlBalanceByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  m (Maybe HighPrecMoney)
getControlBalanceByOwner counterpartyType ownerId = do
  mbAcc <- getControlAccountByOwner counterpartyType ownerId
  pure $ mbAcc <&> (.balance)

-- | Pure helper to compute TDS rate reason from PAN card data and LDC status.
computeTdsRateReason :: Maybe DPanCard.DriverPanCard -> Bool -> Maybe TdsRateReason
computeTdsRateReason mbPanCard hasCustomRate =
  let hasValidPan = maybe False (\pan -> pan.verificationStatus == Documents.VALID) mbPanCard
      panAadhaarLinked = maybe False (\pan -> pan.panAadhaarLinkage == Just DPanCard.PAN_AADHAAR_LINKED) mbPanCard
   in Just $
        if not hasValidPan
          then NO_PAN
          else
            if hasCustomRate
              then LDC_CERTIFICATE
              else
                if panAadhaarLinked
                  then PAN_AADHAR_LINKAGE
                  else PAN

estimateWalletDeductions ::
  Maybe Double -> -- effective TDS rate
  HighPrecMoney -> -- baseFare (rideFare at allocation time, which is already baseFare)
  HighPrecMoney -- estimated TDS deduction
estimateWalletDeductions mbTdsRate baseFare =
  case mbTdsRate of
    Just rate | rate > 0 -> max 0 baseFare * realToFrac rate
    _ -> 0

-- Moved from SharedLogic.Finance.Wallet: needed by Storage.Queries.Person.GetNearestDrivers,
-- which cannot import Wallet.hs directly (Wallet -> PostActions -> VehicleServiceTier ->
-- GetNearestDrivers would cycle). Wallet.hs re-exports these for its own callers.

walletReferenceStatutoryHold :: Text
walletReferenceStatutoryHold = "StatutoryDeductionHold"

cashWalletCheckEnabled :: DTC.DriverWalletConfig -> Bool
cashWalletCheckEnabled dwc = dwc.enableDriverWallet && isJust dwc.minWalletAmountForCashRides

-- | The kernel class config for a wallet owner — the single policy source for payout
--   enablement, instant eligibility, minimums, per-day cap and the redeemable cutoff.
--   A wallet is the (Liability, counterparty) class; FLEET_BUSINESS folds into
--   FLEET_OWNER via 'counterpartyFromRole' before this is called. The driver wallet class
--   (DRIVER) also holds subscriptionFromBalance and enforceMinBalance, read by
--   'isDriverWalletSubscriptionCity' and 'isMinBalanceEnforced'.
walletClassConfig ::
  (BeamFlow m r) =>
  Text -> -- merchant id
  Text -> -- merchant operating city id
  CounterpartyType ->
  m ResolvedAccountConfig
walletClassConfig merchantId merchantOperatingCityId counterparty =
  getAccountConfig
    AccountClass
      { merchantId,
        merchantOperatingCityId,
        accountType = Liability,
        counterpartyType = Just counterparty,
        subLedger = Nothing
      }

-- | The wallet the charges of this feature settle in: the fleet owner's when the fleet pays them (a fee
--   with driver_fee.fleet_owner_id), else the driver's own. (Ride earnings, ride GST and cancellation
--   postings keep following the ride's fleet owner, as they did before this feature; the airport entry
--   fee at ride start is posted to the driver.)
resolveWalletOwner :: (Applicative m) => Maybe (Id DP.Person) -> Id DP.Person -> m (CounterpartyType, Text)
resolveWalletOwner mbPayingFleetOwnerId driverId = pure $ case mbPayingFleetOwnerId of
  Just fleetOwnerId -> (FLEET_OWNER, fleetOwnerId.getId)
  Nothing -> (DRIVER, driverId.getId)

-- | The subscription is paid from the driver wallet: the wallet is on and the driver wallet class has
--   subscriptionFromBalance.
isDriverWalletSubscriptionCity :: (BeamFlow m r) => DTC.TransporterConfig -> m Bool
isDriverWalletSubscriptionCity config = (config.driverWalletConfig.enableDriverWallet &&) . (.subscriptionFromBalance) <$> walletClassConfig config.merchantId.getId config.merchantOperatingCityId.getId DRIVER

-- | A fleet driver's subscription is paid from the fleet owner's wallet: the city is a driver
--   wallet-subscription city and the fleet owner wallet class has subscriptionFromBalance too.
isFleetWalletSubscriptionCity :: (BeamFlow m r) => DTC.TransporterConfig -> m Bool
isFleetWalletSubscriptionCity config = do
  driverWalletSubscription <- isDriverWalletSubscriptionCity config
  if driverWalletSubscription
    then (.subscriptionFromBalance) <$> walletClassConfig config.merchantId.getId config.merchantOperatingCityId.getId FLEET_OWNER
    else pure False

-- | The go-online minimum blocks drivers: in any city with the wallet on and enforceMinBalance on the
--   wallet class, whether or not the subscription is paid from the wallet. The driver wallet class
--   enforces the service tier's minWalletBalanceToGoOnline on the driver's own wallet; the fleet owner
--   class enforces fleetMinWalletBalanceToGoOnline on the fleet wallet of drivers whose fleet pays their
--   subscription. It is the only wallet block; a wallet-subscription city must have it on for drivers
--   (see 'driverWalletConfigErrors').
isMinBalanceEnforced :: (BeamFlow m r) => CounterpartyType -> DTC.TransporterConfig -> m Bool
isMinBalanceEnforced counterparty config = (config.driverWalletConfig.enableDriverWallet &&) . (.enforceMinBalance) <$> walletClassConfig config.merchantId.getId config.merchantOperatingCityId.getId counterparty

-- | What is wrong with a city's wallet settings (the driver wallet config and the ride GST rates),
--   given the driver wallet's kernel class config (finance_account_config) and its service tiers;
--   empty when they are consistent. ConfigPilot runs it on the patched TransporterConfig before a
--   change to these settings is saved.
driverWalletConfigErrors :: DTC.TransporterConfig -> ResolvedAccountConfig -> [DVST.VehicleServiceTier] -> [Text]
driverWalletConfigErrors config driverWalletClass tiers =
  [msg | (True, msg) <- checks]
  where
    dwc = config.driverWalletConfig
    rideGst = config.taxConfig.rideGst
    -- The stored rates are fractions (0.025 means 2.5%), as seeded and as FareCalculator uses them.
    rates = catMaybes [rideGst.cgstPercentage, rideGst.sgstPercentage, rideGst.igstPercentage]
    gstRateMessage = "GST rates are fractions between 0 and 1 (for example 0.025 for 2.5%)"
    enforcing = driverWalletClass.enforceMinBalance
    walletSubscription = driverWalletClass.subscriptionFromBalance
    checks =
      [ (any (\rate -> rate < 0 || rate > 1) rates || sum rates > 1, gstRateMessage),
        (walletSubscription && not dwc.enableDriverWallet, "subscriptionFromBalance (finance_account_config) needs enableDriverWallet"),
        -- The minimum is the only wallet block: without it a wallet-subscription city never blocks.
        (walletSubscription && not enforcing, "subscriptionFromBalance needs enforceMinBalance on the driver wallet class (finance_account_config)"),
        -- Dues are cleared by topping the wallet up, which the kernel gates per account class.
        (walletSubscription && not driverWalletClass.transferInEnabled, "subscriptionFromBalance needs top-ups on for the driver wallet class (finance_account_config.transfer_in_enabled)"),
        -- The nightly fee is debited even into negative; the kernel refuses that unless the class allows it.
        (walletSubscription && not driverWalletClass.allowNegativeBalance, "subscriptionFromBalance needs negative balances allowed for the driver wallet class (finance_account_config.allow_negative_balance)"),
        (walletSubscription && dwc.forceOnlineLedger == Just True, "subscriptionFromBalance needs forceOnlineLedger = false, or cash-ride GST is never debited"),
        (enforcing && not dwc.enableDriverWallet, "enforceMinBalance (finance_account_config) needs enableDriverWallet"),
        (enforcing && all (isNothing . (.minWalletBalanceToGoOnline)) tiers, "Set minWalletBalanceToGoOnline on at least one service tier before enforcing it"),
        (dwc.enableWalletHelp == Just True && not dwc.enableDriverWallet, "enableWalletHelp needs enableDriverWallet"),
        (notPositive dwc.walletHelpDuplicateWindowMinutes, "walletHelpDuplicateWindowMinutes must be above 0"),
        (notPositive dwc.walletHelpPayoutDelayMinutes, "walletHelpPayoutDelayMinutes must be above 0"),
        (notPositive dwc.walletHelpSupportReplyHours, "walletHelpSupportReplyHours must be above 0"),
        (notPositive dwc.walletHelpFailedRefundWorkingDays, "walletHelpFailedRefundWorkingDays must be above 0")
      ]
    notPositive = maybe False (<= 0)

walletMinBalanceExemptTagName :: Text
walletMinBalanceExemptTagName = "WalletMinBalanceExempt"

isWalletMinBalanceExempt :: UTCTime -> Maybe [LYT.TagNameValueExpiry] -> Bool
isWalletMinBalanceExempt now mbTags =
  any ((== Just (LYT.TagName walletMinBalanceExemptTagName)) . Yudhishthira.parseTagName) $
    Yudhishthira.filterExpiredTags' now (fromMaybe [] mbTags)

-- | Balance at or below which an Autopay recharge is scheduled: the driver's default service tier's
--   trigger value, else that tier's blocking minimum, else the city's minWalletAmountForCashRides,
--   else 0. Normally higher than the minimum, so the driver is topped up before they reach the level
--   at which they are blocked from going online.
autopayTriggerBalance :: DTC.DriverWalletConfig -> [DVST.VehicleServiceTier] -> Maybe DV.VehicleVariant -> HighPrecMoney
autopayTriggerBalance dwc cityServiceTiers mbVariant =
  fromMaybe 0 $ (mbVariant >>= tierTrigger) <|> dwc.minWalletAmountForCashRides
  where
    tierTrigger variant =
      find (\vst -> variant `elem` vst.defaultForVehicleVariant) cityServiceTiers >>= \vst -> vst.autopayTriggerBalance <|> vst.minWalletBalanceToGoOnline

tierMinimum :: [DVST.VehicleServiceTier] -> DV.VehicleVariant -> Maybe HighPrecMoney
tierMinimum cityServiceTiers variant =
  find (\vst -> variant `elem` vst.defaultForVehicleVariant) cityServiceTiers >>= (.minWalletBalanceToGoOnline)

-- | Statutory deductions (GST + TDS) the driver would owe if the fare grew to
--   its ceiling. 'mbBufferedFare' is 'FareParameters.bufferedFare', computed
--   per component in 'calculateFareParameters'; absent means the fare policy
--   has no cap configured, so the raw fare is used and nothing is buffered.
estimateBufferedStatutoryDeductions :: DTC.TaxConfig -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> HighPrecMoney
estimateBufferedStatutoryDeductions taxConfig mbFare mbBufferedFare govtCharges_ tollCharges_ parkingCharge_ =
  case mbFare of
    Nothing -> 0
    Just fare ->
      let bufferedFare = fromMaybe fare mbBufferedFare
          fareScale = if fare > 0 then bufferedFare.getHighPrecMoney / fare.getHighPrecMoney else 1
          gstAmount = HighPrecMoney ((fromMaybe 0 govtCharges_).getHighPrecMoney * fareScale)
          tollAmount = fromMaybe 0 tollCharges_
          parkingAmount = fromMaybe 0 parkingCharge_
          baseFare = max 0 (bufferedFare - gstAmount - tollAmount - parkingAmount)
          tdsRate = Just taxConfig.invalidPanTdsRate.rate
       in gstAmount + estimateWalletDeductions tdsRate baseFare

shouldCheckCashWallet :: Maybe DMPM.PaymentInstrument -> Bool
shouldCheckCashWallet = \case
  Nothing -> True
  Just DMPM.Cash -> True
  Just DMPM.BoothOnline -> True
  _ -> False

getWalletHoldBalanceByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  m HighPrecMoney
getWalletHoldBalanceByOwner counterpartyType ownerId = do
  mbAcc <- getWalletAccountByOwner counterpartyType ownerId
  case mbAcc of
    Nothing -> pure 0
    Just acc -> do
      entries <- getEntriesByFromAccountStatusAndReferenceType acc.id PENDING walletReferenceStatutoryHold
      pure $ sum $ map (.amount) entries

makeWalletOfferHoldsKey :: Text -> Text
makeWalletOfferHoldsKey ownerId = "WalletOfferHolds:" <> ownerId

makePrepaidOfferHoldsKey :: Text -> Text
makePrepaidOfferHoldsKey ownerId = "PrepaidOfferHolds:" <> ownerId

-- | Statutory deductions for an offer, computed from the base fare: the gross is
--   base + govt + toll + parking, buffered per the wallet config.
estimateOfferDeductions :: DTC.TaxConfig -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> HighPrecMoney
estimateOfferDeductions taxConfig mbBaseFare mbBufferedFare govtCharges tollCharges parkingCharge =
  let mbGross = (\bf -> bf + fromMaybe 0 govtCharges + fromMaybe 0 tollCharges + fromMaybe 0 parkingCharge) <$> mbBaseFare
   in estimateBufferedStatutoryDeductions taxConfig mbGross mbBufferedFare govtCharges tollCharges parkingCharge

-- | Total live wallet offer holds, excluding the given search try's own hold
--   (used when that hold is about to convert into a real ledger hold).
getWalletOfferHoldTotalExcluding :: (CacheFlow m r, MonadFlow m) => Text -> Maybe Text -> m HighPrecMoney
getWalletOfferHoldTotalExcluding = getOfferHoldTotalExcludingAtKey . makeWalletOfferHoldsKey

getPrepaidOfferHoldTotalExcluding :: (CacheFlow m r, MonadFlow m) => Text -> Maybe Text -> m HighPrecMoney
getPrepaidOfferHoldTotalExcluding = getOfferHoldTotalExcludingAtKey . makePrepaidOfferHoldsKey

getWalletAvailableBalanceByOwner ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  m (Maybe HighPrecMoney)
getWalletAvailableBalanceByOwner counterpartyType ownerId = do
  mbBalance <- getWalletBalanceByOwner counterpartyType ownerId
  pendingHold <- getWalletHoldBalanceByOwner counterpartyType ownerId
  pure $ (\balance -> balance - pendingHold) <$> mbBalance

-- | Minimal FinanceCtx for posting a driver-side Stripe charge (payout / connect),
--   where no booking/ride is in scope. Counterparty is the driver (or fleet owner),
--   so OwnerLiability resolves to their wallet.
buildDriverChargeCtx ::
  CounterpartyType -> -- DRIVER or FLEET_OWNER
  Text -> -- owner (driver / fleet owner) id
  Text -> -- merchant id
  Text -> -- merchant operating city id
  Currency ->
  Text -> -- reference id (e.g. payout order id / period key)
  Bool -> -- caller-resolved driverWalletConfig.enableWalletGatedTierCheck
  FinanceCtx
buildDriverChargeCtx counterpartyType ownerId merchantId merchantOperatingCityId currency referenceId walletGateEnabled =
  FinanceCtx
    { merchantId = merchantId,
      merchantOpCityId = merchantOperatingCityId,
      currency = currency,
      isOnline = False,
      counterpartyType = counterpartyType,
      counterpartyId = ownerId,
      concernedIndividualId = if counterpartyType == DRIVER then Just ownerId else Nothing,
      referenceId = referenceId,
      entityReferenceId = Nothing,
      entityReferenceType = Nothing,
      merchantName = Nothing,
      merchantShortId = Nothing,
      issuedByAddress = Nothing,
      supplierName = Nothing,
      supplierGSTIN = Nothing,
      supplierVatNumber = Nothing,
      supplierAddress = Nothing,
      merchantGstin = Nothing,
      merchantVatNumber = Nothing,
      supplierId = Nothing,
      panOfParty = Nothing,
      panType = Nothing,
      tdsRateReason = Nothing,
      emitLedgerEntries = True,
      fromLocationAddress = Nothing,
      issuedToName = Nothing,
      invoiceIssuedById = Nothing,
      enableWalletGatedTierCheck = walletGateEnabled,
      initialSettlementStatus = Nothing,
      buyerCounterpartyId = Nothing
    }
