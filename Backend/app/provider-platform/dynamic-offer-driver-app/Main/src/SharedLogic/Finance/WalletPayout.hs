module SharedLogic.Finance.WalletPayout
  ( PayoutContext (..),
    WalletPayoutParams (..),
    EntryPayout (..),
    WalletPayoutFlow,
    loadPayoutContext,
    ensurePayoutsEnabled,
    instantPayoutAllowedFor,
    ensureInstantPayoutAllowed,
    computePayoutFee,
    runWalletPayout,
    runWalletPayoutWith,
    PayoutPrefetch (..),
    initiateWalletPayoutWith,
    reversalPendingPrefix,
    WalletPayoutPlan (..),
    walletPayoutRetryHandle,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.DriverBankAccount as DDBA
import qualified Domain.Types.DriverInformation as Fields
import Domain.Types.Extra.Plan
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantServiceConfig as DEMSC
import qualified Domain.Types.Person as DP
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Domain.Types.TransporterConfig as DTConf
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Notification.FCM.Types as FCM
import qualified Kernel.External.Payment.Interface as IPayment
import qualified Kernel.External.Payout.Interface as IPayout
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance (LedgerEntryMetadata (..))
import qualified Lib.Finance.AccountConfig as Fields
import Lib.Finance.Balance (TransferAmount (..), ownerLockKey)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Account as FAccount
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Domain.Types.Transfer as DTransfer
import Lib.Finance.Error.Types (AccountErrorCode (InsufficientBalance), FinanceError (..), TransferErrorCode (..))
import Lib.Finance.Ledger.Service (settleEntry)
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.LedgerEntry as QLedgerEntry
import qualified Lib.Finance.Transfer.Outbound as Outbound
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutBatch as DPayoutBatch
import qualified Lib.Payment.Domain.Types.PayoutOrder as DPayoutOrder
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import qualified Lib.Payment.Payout.Bulk.Transaction as BulkTransaction
import qualified Lib.Payment.Payout.Bulk.Types as Bulk
import qualified Lib.Payment.Payout.Request as PayoutRequest
import qualified Lib.Payment.Payout.Retry as PayoutRetry
import Lib.Payment.Payout.StatusCheck (isPayoutOrderFailed)
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPR
import SharedLogic.Finance.PostActions (PostActionsEnv, runFinance)
import qualified SharedLogic.Finance.Rails as Rails
import SharedLogic.Finance.Wallet
import SharedLogic.Finance.WalletAccount (makeWalletOfferHoldsKey)
import qualified SharedLogic.Payment as SPayment
import SharedLogic.PayoutStatusCheck (afterPayoutOrderCreated)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FleetOwnerInformationExtra as QFOI
import qualified Storage.Queries.Person as QPerson
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify
import qualified Tools.Payment as TPayment
import qualified Tools.Payout as Payout

data PayoutContext = PayoutContext
  { driverId :: Id DP.Person,
    merchantId :: Id Domain.Types.Merchant.Merchant,
    mocId :: Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    person :: DP.Person,
    payoutVpa :: Maybe Text,
    transporterConfig :: DTConf.TransporterConfig
  }

-- | The per-day payout cap and the minimum both moved to the kernel
--   (finance_account_config maxTransferOutPerDay / minTransferOutAmount).
--   mbMinimumPayoutOverride exists for the scheduled sweep, whose rule may set a
--   higher floor than the class minimum; Nothing = the class minimum applies.
data WalletPayoutParams = WalletPayoutParams
  { payoutType :: PR.PayoutType,
    mbMinimumPayoutOverride :: Maybe HighPrecMoney,
    throwOnBelowMinimum :: Bool,
    -- | Pay out exactly one ledger entry of the wallet instead of the payable balance.
    mbEntryPayout :: Maybe EntryPayout
  }

-- | One ledger entry paid out in full, fee waived; no minimum payout. Its payout request, waiting for
--   approval, is the one sent.
newtype EntryPayout = EntryPayout {payoutRequest :: PR.PayoutRequest}

data WalletPayoutPlan = WalletPayoutPlan
  { payoutableBalance :: HighPrecMoney,
    -- | Nothing = no redeemable cutoff configured for the class
    cutoff :: Maybe UTCTime,
    redeemableEntryIds :: [Text],
    merchantTransferAmount :: HighPrecMoney
  }

type WalletPayoutFlow m r =
  ( EncFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    BeamFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    Redis.HedisLTSFlowEnv r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text],
    PostActionsEnv r
  )

loadPayoutContext ::
  (EsqDBFlow m r, CacheFlow m r) =>
  Maybe (Id DP.Person) ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m PayoutContext
loadPayoutContext mbPersonId merchantId mocId = do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  payoutVpa <- case person.role of
    DP.FLEET_OWNER -> do
      mbFleetInfo <- QFOI.findByPersonIdAndEnabledAndVerified Nothing Nothing driverId
      pure (mbFleetInfo >>= (.payoutVpa))
    DP.FLEET_BUSINESS -> do
      mbFleetInfo <- QFOI.findByPersonIdAndEnabledAndVerified Nothing Nothing driverId
      pure (mbFleetInfo >>= (.payoutVpa))
    _ -> do
      mbDriverInfo <- QDI.findById driverId
      pure (mbDriverInfo >>= (.payoutVpa))
  pure PayoutContext {..}

-- | Payout enablement is the kernel class config's transferOutEnabled — one switch per
--   (Liability, counterparty) class per city.
ensurePayoutsEnabled :: (BeamFlow m r, MonadFlow m) => PayoutContext -> m ()
ensurePayoutsEnabled ctx = do
  cfg <- walletClassConfig ctx.merchantId.getId ctx.mocId.getId (counterpartyFromRole ctx.person.role)
  unless cfg.transferOutEnabled $
    throwError $ InvalidRequest "Payouts are disabled"

-- | Whether this role may take an instant payout in the city: the class config's
--   instantTransferOutEnabled. Roles map to classes via 'counterpartyFromRole'
--   (FLEET_BUSINESS folds into FLEET_OWNER), so the old instantPayoutExcludedRoles
--   list is now simply instantTransferOutEnabled = False on the FLEET_OWNER class row.
instantPayoutAllowedFor :: (BeamFlow m r) => Id Domain.Types.Merchant.Merchant -> Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> DP.Role -> m Bool
instantPayoutAllowedFor merchantId mocId role =
  (.instantTransferOutEnabled) <$> walletClassConfig merchantId.getId mocId.getId (counterpartyFromRole role)

-- | Instant payouts only; scheduled and adhoc payouts skip it. Kept apart from
--   transferOutEnabled so a city can leave payouts to admins and the sweep.
ensureInstantPayoutAllowed :: (BeamFlow m r, MonadFlow m) => PayoutContext -> m ()
ensureInstantPayoutAllowed ctx = do
  allowed <- instantPayoutAllowedFor ctx.merchantId ctx.mocId ctx.person.role
  unless allowed $ throwError InstantPayoutNotAllowed

-- | Reason prefix for held money given back because the payout was never sent.
payoutNotSentPrefix :: Text
payoutNotSentPrefix = "Payout not sent: "

connectedBalanceNegativePrefix :: Text
connectedBalanceNegativePrefix = "CONNECTED_ACCOUNT_NEGATIVE_BALANCE: "

connectedBalanceUnavailablePrefix :: Text
connectedBalanceUnavailablePrefix = "CONNECTED_ACCOUNT_BALANCE_UNAVAILABLE: "

-- | Failure reason prefix when the payout was never sent and its hold could not be given back.
--   Ops find these by this prefix and reverse the hold.
reversalPendingPrefix :: Text
reversalPendingPrefix = "REVERSAL_PENDING: "

-- | Mark the request failed with a reason (one history row).
failRequest ::
  (BeamFlow m r, PaymentBeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Id PR.PayoutRequest ->
  Text ->
  m ()
failRequest requestId reason = do
  mbRequest <- QPR.findById requestId
  whenJust mbRequest $ \request -> do
    unless (request.status == PR.AUTO_PAY_FAILED) $
      PayoutRequest.updateStatusWithHistoryById PR.AUTO_PAY_FAILED (Just reason) request
    QPR.updateStatusWithReasonById PR.AUTO_PAY_FAILED (Just reason) request.id

-- | Bulk only: fail this request's order, if one was made, so it never goes in a file.
failBulkOrderIfAny ::
  (PaymentBeamFlow.BeamFlow m r) =>
  Maybe (Id DPayoutBatch.PayoutBatch) ->
  Id PR.PayoutRequest ->
  Text ->
  m ()
failBulkOrderIfAny mbBatchId requestId reason =
  whenJust mbBatchId $ \batchId -> do
    orders <- QPayoutOrder.findAllByBatchId (Just batchId)
    let ordersOfRequest = [order | order <- orders, (listToMaybe =<< order.entityIds) == Just requestId.getId]
    forM_ ordersOfRequest $ \order ->
      BulkTransaction.updateBulkOrderOutcome IPayout.FAILURE Nothing Nothing Nothing (Just "NOT_SENT") (Just reason) order

resolvePayoutVpa :: (MonadFlow m) => PayoutContext -> m Text
resolvePayoutVpa ctx =
  fromMaybeM (InternalError $ "Payout vpa not present for " <> ctx.driverId.getId) ctx.payoutVpa

computePayoutFee :: Maybe DTConf.PayoutFeeConfig -> HighPrecMoney -> HighPrecMoney
computePayoutFee Nothing _ = 0
computePayoutFee (Just feeConfig) amount =
  min amount . SPayment.roundToTwoDecimalPlaces $ computeStripePayoutFee feeConfig amount

-- | One wallet payout attempt for a payee under the wallet lock: the amount finder and the
--   initiate (payout request + OwnerPayoutLiability hold) both run inside it.
--   The kernel's initiateTransferOut additionally locks "Finance:BalanceLock:<accountId>"
--   — a different key from this driverId-keyed one, so nesting cannot deadlock; this
--   outer lock goes away once every wallet read/write is behind the kernel lock.
runWalletPayout :: (WalletPayoutFlow m r) => PayoutContext -> WalletPayoutParams -> m ()
runWalletPayout ctx params =
  PayoutRequest.runPayoutUnderLock (ownerLockKey ctx.driverId.getId) 10 (maybe (findWalletPayoutAmount ctx params) (findEntryPayoutPlan ctx) params.mbEntryPayout) (initiateWalletPayout ctx params)

-- | 'runWalletPayout' with a caller-supplied initiate step, under the same wallet lock and amount checks.
runWalletPayoutWith :: (WalletPayoutFlow m r) => PayoutContext -> WalletPayoutParams -> (WalletPayoutPlan -> m ()) -> m ()
runWalletPayoutWith ctx params initiate = do
  when (isJust params.mbEntryPayout) $ throwError (InvalidRequest "An entry payout is not supported on the bulk payout rail")
  PayoutRequest.runPayoutUnderLock (ownerLockKey ctx.driverId.getId) 10 (findWalletPayoutAmount ctx params) initiate

findWalletPayoutAmount :: (WalletPayoutFlow m r) => PayoutContext -> WalletPayoutParams -> m (Maybe WalletPayoutPlan)
findWalletPayoutAmount ctx params = do
  let counterparty = counterpartyFromRole ctx.person.role
  -- The per-day payout cap is enforced by the kernel (finance_account_config
  -- maxTransferOutPerDay, instant transfers only) inside initiateTransferOut; the
  -- cutoff and minimum come from the same class config via the breakdown.
  pb <- computePayoutableBalance counterparty ctx.mocId.getId ctx.driverId.getId
  let eligibility = pb.eligibility
      payoutableBalance = pb.payoutableBalance
      minimumPayoutAmount = fromMaybe pb.classConfig.minTransferOutAmount params.mbMinimumPayoutOverride
  logInfo $ "Payout eligibility for " <> ctx.driverId.getId <> ": walletBalance=" <> show pb.walletBalance <> ", nonRedeemable=" <> show eligibility.nonRedeemableBalance <> ", processingPayout=" <> show eligibility.processingPayoutBalance <> ", rideHold=" <> show pb.rideHoldBalance <> ", offerHold=" <> show pb.offerHoldBalance <> ", payoutableBalance=" <> show payoutableBalance <> ", minimum=" <> show minimumPayoutAmount <> ", redeemableEntryIds=" <> show eligibility.redeemableEntryIds
  if payoutableBalance < minimumPayoutAmount
    then do
      when params.throwOnBelowMinimum $ throwError $ InvalidRequest ("Minimum payout amount is " <> show minimumPayoutAmount)
      pure Nothing
    else
      pure $
        Just
          WalletPayoutPlan
            { payoutableBalance,
              cutoff = pb.resolvedCutoff,
              redeemableEntryIds = map (.getId) eligibility.redeemableEntryIds,
              merchantTransferAmount = eligibility.merchantTransferAmount
            }

-- | The request must still wait for approval, and its entry must be in the payee's wallet, not voided or paid out, and covered by the payable balance.
--   A pending entry is settled into the wallet first, under the payout lock.
findEntryPayoutPlan :: (WalletPayoutFlow m r) => PayoutContext -> EntryPayout -> m (Maybe WalletPayoutPlan)
findEntryPayoutPlan ctx entryPayout = do
  let counterparty = counterpartyFromRole ctx.person.role
      payoutRequestId = entryPayout.payoutRequest.id
  payoutRequest <- QPR.findById payoutRequestId >>= fromMaybeM (InvalidRequest $ "Payout request " <> payoutRequestId.getId <> " not found")
  unless (payoutRequest.status == PR.APPROVAL_PENDING) $
    throwError (InvalidRequest $ "Payout request " <> payoutRequestId.getId <> " is not awaiting approval")
  entryId <- case payoutRequest.ledgerEntryIds of
    Just [ledgerEntryId] -> pure ledgerEntryId
    _ -> throwError (InternalError $ "Payout request " <> payoutRequestId.getId <> " does not name one ledger entry")
  entry <- QLedgerEntry.findById (Id entryId) >>= fromMaybeM (InvalidRequest $ "Ledger entry " <> entryId <> " not found")
  when (entry.status == LE.VOIDED) $
    throwError (InvalidRequest $ "Ledger entry " <> entryId <> " is voided")
  walletAccount <- getWalletAccountByOwner counterparty ctx.driverId.getId >>= fromMaybeM (InvalidRequest "The payee has no wallet yet")
  unless (entry.toAccountId == walletAccount.id) $
    throwError (InvalidRequest $ "Ledger entry " <> entryId <> " is not in the payee's wallet")
  when (entry.settlementStatus `elem` [Just LE.PROCESSING, Just LE.PAID_OUT]) $
    throwError (InvalidRequest $ "Ledger entry " <> entryId <> " is already paid out or in progress")
  when (entry.status == LE.PENDING) $ settleEntry entry.id
  pb <- computePayoutableBalance counterparty ctx.mocId.getId ctx.driverId.getId
  when (entry.amount > pb.payoutableBalance) $
    throwError (InvalidRequest $ "The wallet's payable balance (" <> show pb.payoutableBalance <> ") is below the entry's amount")
  pure $
    Just
      WalletPayoutPlan
        { payoutableBalance = entry.amount,
          cutoff = pb.resolvedCutoff,
          redeemableEntryIds = [entryId],
          merchantTransferAmount = entry.amount
        }

-- | The initiate step of 'runWalletPayout' (instant payouts and the Juspay/Stripe sweep):
--   no batch, coverage up to the cutoff, and a per-order status check.
initiateWalletPayout :: (WalletPayoutFlow m r) => PayoutContext -> WalletPayoutParams -> WalletPayoutPlan -> m ()
initiateWalletPayout ctx params WalletPayoutPlan {..} =
  void $ initiateWalletPayoutWithEntry params.mbEntryPayout ctx payoutableBalance params.payoutType Nothing cutoff redeemableEntryIds merchantTransferAmount Nothing Nothing afterPayoutOrderCreated

-- | Payout route and decrypted phone, resolved before the wallet lock so they are not fetched while holding it.
data PayoutPrefetch = PayoutPrefetch
  { route :: (IPayout.PayoutServiceFlow, DEMSC.ServiceName, Maybe DDBA.DriverBankAccount),
    customerPhone :: Maybe Text
  }

initiateWalletPayoutWith ::
  ( EncFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    BeamFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r
  ) =>
  PayoutContext ->
  HighPrecMoney ->
  PR.PayoutType ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  [Text] ->
  HighPrecMoney ->
  Maybe (Id DPayoutBatch.PayoutBatch) ->
  Maybe PayoutPrefetch ->
  (DPayoutOrder.PayoutOrder -> m ()) ->
  m (Maybe DPayoutOrder.PayoutOrder)
initiateWalletPayoutWith ctx payoutableBalance payoutType coverageFrom coverageTo redeemableEntryIds merchantTransferAmount mbBatchId mbPrefetch afterOrderCreated =
  initiateWalletPayoutWithEntry Nothing ctx payoutableBalance payoutType coverageFrom coverageTo redeemableEntryIds merchantTransferAmount mbBatchId mbPrefetch afterOrderCreated

-- | Create the request and order for one beneficiary and hold the amount, so a second payout cannot
--   see the same money. Every rail submits first and holds after; the bulk rail's submit only writes the
--   order locally, so a failed hold fails that order again (see the FAILED branch below).
initiateWalletPayoutWithEntry ::
  ( EncFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    BeamFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r
  ) =>
  Maybe EntryPayout ->
  PayoutContext ->
  HighPrecMoney -> -- payoutable balance
  PR.PayoutType -> -- INSTANT, SCHEDULED or ADHOC
  Maybe UTCTime -> -- coverageFrom
  Maybe UTCTime -> -- coverageTo
  [Text] -> -- redeemable entry ids, stashed for the settlement path
  HighPrecMoney -> -- merchant transfer amount (VAT input + discounts)

  -- | The batch this payout is claimed into on the bulk rail; Nothing elsewhere.
  Maybe (Id DPayoutBatch.PayoutBatch) ->
  -- | Resolved by the caller outside the lock (the bulk claim); Nothing resolves it here.
  Maybe PayoutPrefetch ->
  -- | Run once the order is saved, e.g. a per-order status check. Passed in so this function needs
  --   no job-creator constraint. Ignored on the bulk rail.
  (DPayoutOrder.PayoutOrder -> m ()) ->
  m (Maybe DPayoutOrder.PayoutOrder)
initiateWalletPayoutWithEntry mbEntryPayout ctx payoutableBalance payoutType coverageFrom coverageTo redeemableEntryIds merchantTransferAmount mbBatchId mbPrefetch afterOrderCreated = do
  phoneNo <- maybe (mapM decrypt ctx.person.mobileNumber) (pure . (.customerPhone)) mbPrefetch
  merchantOperatingCity <- CQMOC.findById (cast ctx.person.merchantOperatingCityId) >>= fromMaybeM (MerchantOperatingCityNotFound ctx.person.merchantOperatingCityId.getId)
  (payoutServiceFlow, payoutServiceName, mbPersonBankAccount) <-
    maybe
      (Payout.getCreatePayoutServiceFlow (Payout.SubscriptionConfigOption PREPAID_SUBSCRIPTION) DEMSC.PayoutService ctx.person.clientSdkVersion ctx.person.merchantOperatingCityId ctx.person.id)
      (pure . (.route))
      mbPrefetch
  vpa <- case payoutServiceFlow of
    IPayout.JuspayFlow -> Just <$> resolvePayoutVpa ctx
    IPayout.StripeFlow -> pure Nothing
    -- No VPA on the bulk rail: HDFC pays to the account number and IFSC resolved above.
    IPayout.BulkFlow -> do
      when (isNothing mbBatchId) $
        throwError (InvalidRequest "A payout on the bulk rail must belong to a payout batch")
      pure Nothing
  connectedBalanceCheck <- case (payoutServiceFlow, mbPersonBankAccount) of
    (IPayout.StripeFlow, Just bankAccount) -> do
      chargeRouting <- TPayment.fetchEffectiveChargeRouting ctx.person.merchantOperatingCityId bankAccount.paymentMode
      if chargeRouting /= Just IPayment.PlatformOnlyCharge
        then pure (Right Nothing)
        else
          withTryCatch "getConnectedAccountAvailableBalance" (Payout.getConnectedAccountAvailableBalance payoutServiceName ctx.person.merchantOperatingCityId bankAccount.accountId ctx.transporterConfig.currency)
            <&> \case
              Left e -> Left $ connectedBalanceUnavailablePrefix <> bankAccount.accountId <> ": " <> show e
              Right available
                | available < 0 -> Left $ connectedBalanceNegativePrefix <> show available <> " on " <> bankAccount.accountId
                | otherwise -> Right (Just available)
    _ -> pure (Right Nothing)
  let fee = if isJust mbEntryPayout then 0 else computePayoutFee ctx.transporterConfig.driverWalletConfig.payoutFee payoutableBalance
      -- Floor (not round-half-up) to whole cents so the disbursed amount never exceeds the
      -- wallet balance; otherwise the hold can overdraw the wallet by a sub-cent rounding delta.
      netAmount = SPayment.floorToTwoDecimalPlaces (payoutableBalance - fee)
      -- HDFC CBX has no per-order status API, so a per-order status-check job could never be answered.
      onOrderCreated = case payoutServiceFlow of
        IPayout.BulkFlow -> \_ -> pure ()
        _ -> afterOrderCreated
      (payoutBankName, payoutBankAccountLast4) = bankLabel payoutServiceFlow mbPersonBankAccount
      submission =
        PayoutRequest.PayoutSubmission
          { batchId = mbBatchId,
            beneficiaryId = ctx.driverId.getId,
            entityName = DPayment.DRIVER_WALLET_TRANSACTION,
            entityId = ctx.driverId.getId,
            entityRefId = mbEntryPayout >>= (.payoutRequest.entityRefId),
            amount = netAmount,
            currency = ctx.transporterConfig.currency,
            payoutFee = if isJust mbEntryPayout then Just 0 else if fee > 0 then Just fee else Nothing,
            transferAmount = either (const Nothing) (Just . maybe (min netAmount merchantTransferAmount) (\available -> max 0 (netAmount - available))) connectedBalanceCheck,
            merchantId = ctx.merchantId.getId,
            merchantOpCityId = ctx.mocId.getId,
            city = show merchantOperatingCity.city,
            vpa = vpa,
            -- mbPersonBankAccount is the account the payout is actually sent to. For a fleet driver
            -- that is the fleet owner's on Stripe, and their own on the bulk rail.
            bankName = payoutBankName,
            bankAccountLast4 = payoutBankAccountLast4,
            customerName = Just ctx.person.firstName,
            customerPhone = phoneNo,
            customerEmail = ctx.person.email,
            remark = "Settlement for wallet",
            orderType = "FULFILL_ONLY",
            scheduledAt = Nothing,
            payoutType = Just payoutType,
            coverageFrom = coverageFrom,
            coverageTo = coverageTo,
            -- persisted so a lost Redis stash can still resolve the covered entries
            ledgerEntryIds = redeemableEntryIds,
            payoutServiceFlow
          }
      -- The bulk rail has no single-order API: the order is written locally and sent later in a batch file.
      payoutCall =
        if payoutServiceFlow == IPayout.BulkFlow
          then Bulk.localOrderCall
          else Payout.createPayoutOrder payoutServiceName ctx.person.merchantOperatingCityId ctx.person.id mbPersonBankAccount
      counterparty = counterpartyFromRole ctx.person.role
      ownerPayoutCtxFor pr = buildDriverChargeCtx counterparty ctx.driverId.getId ctx.merchantId.getId ctx.mocId.getId ctx.transporterConfig.currency pr.id.getId (fromMaybe False ctx.transporterConfig.driverWalletConfig.enableWalletGatedTierCheck)
      metadata =
        LedgerEntryMetadata
          { driverPayable = Just (negate netAmount),
            payoutOrderId = Nothing,
            reason = Nothing,
            subscriptionAllocations = Nothing,
            d2cReferralEarnings = Nothing,
            d2dReferralEarnings = Nothing,
            dailyStatsId = Nothing
          }
      initiatedPush = do
        content <- Notify.buildMerchantPNContentWithFallback ctx.person.merchantOperatingCityId ctx.person.language (if fee > 0 then DriverPush_Payout_InitiatedWithFee else DriverPush_Payout_Initiated) [("amount", show netAmount), ("fee", show fee)] ("Payout Initiated", "Your payout of " <> show netAmount <> " has been initiated." <> if fee > 0 then " (Fee: " <> show fee <> ")" else "")
        Notify.sendNotificationToDriver ctx.person.merchantOperatingCityId FCM.SHOW Nothing FCM.PAYOUT_INITIATED content ctx.person ctx.person.deviceToken

  if netAmount <= 0.0
    then pure Nothing
    else do
      -- The PayoutRequest is created first for every rail: its id anchors the kernel
      -- transfer, every ledger leg, and the PayoutOrder. Hold/submit ordering, the
      -- compensation ladder and the canonical status live in the kernel now; the rail
      -- closure keeps writing PayoutRequest/PayoutOrder statuses as derived views.
      pr <- case mbEntryPayout of
        Nothing -> do
          pr <- PayoutRequest.buildPayoutRequest submission
          PayoutRequest.createPayoutRequest pr
          pure pr
        Just entryPayout -> approvePayoutRequest submission entryPayout.payoutRequest
      case connectedBalanceCheck of
        Left reason -> do
          failRequest pr.id (payoutNotSentPrefix <> reason)
          logError $ "Wallet payout not sent for " <> ctx.driverId.getId <> " | payoutRequest " <> pr.id.getId <> ": " <> reason
          pure Nothing
        Right _ -> do
          walletAccount <-
            getWalletAccountByOwner counterparty ctx.driverId.getId
              >>= fromMaybeM (InternalError $ "Wallet account missing for payout " <> pr.id.getId)
          let rail =
                Rails.mkWalletPayoutRail
                  payoutServiceFlow
                  pr
                  submission.transferAmount
                  ctx.transporterConfig.currency
                  payoutCall
                  onOrderCreated
                  (\reason -> failBulkOrderIfAny mbBatchId pr.id (payoutNotSentPrefix <> reason))
              spec =
                Outbound.OutboundSpec
                  { ctx = ownerPayoutCtxFor pr,
                    account = walletAccount,
                    -- netAmount, not payoutableBalance: the hold has always been the disbursed
                    -- amount; the payout fee posts its own legs at settlement.
                    amount = Exact netAmount,
                    referenceType = walletReferencePayout,
                    referenceId = pr.id.getId,
                    ledgerRefs = walletPayoutLedgerRefs,
                    instant = payoutType == PR.INSTANT,
                    legacyOfferHoldKeys = [makeWalletOfferHoldsKey ctx.driverId.getId],
                    alwaysRedeemableRefs = alwaysRedeemableWalletRefs,
                    coveredEntryIds = Just (map Id redeemableEntryIds),
                    holdLedgerMetadata = Just metadata,
                    metadata = DTransfer.emptyTransferMetadata
                  }
          result <- Outbound.initiateTransferOut runFinance rail spec
          case result of
            Left err -> do
              -- Pre-submit rejection: nothing was sent and nothing is held.
              failRequest pr.id (payoutNotSentPrefix <> "KERNEL_REJECTED")
              logError $ "Wallet payout rejected by finance kernel for payoutRequest " <> pr.id.getId <> ": " <> show err
              case err of
                -- The pre-check (ensurePayoutsEnabled, same kernel config) passed, so a refusal here means the
                -- finance_account_config row is missing or wrong — be loud, not silent.
                TransferError TRANSFER_OUT_DISABLED _ -> throwError $ InvalidRequest "Payouts are disabled for this wallet class (finance_account_config)"
                TransferError INSTANT_TRANSFER_NOT_ALLOWED _ -> throwError InstantPayoutNotAllowed
                -- Same client-visible error the driver always got for the per-day cap; the kernel
                -- only gates instant payouts, so scheduled sweeps never reach this.
                TransferError TRANSFER_DAILY_LIMIT_REACHED _ -> throwError $ InvalidRequest "Maximum payouts per day reached"
                -- The balance moved between the domain's read and the kernel's locked
                -- re-read (cash-ride commission, a fresh offer hold): surface it — a
                -- silent Success with nothing paid is worse than asking to retry.
                AccountError InsufficientBalance _ -> throwError $ InvalidRequest "Wallet balance changed; please retry the payout"
                _ -> throwError $ InternalError ("Wallet payout rejected by finance kernel: " <> show err)
            Right transfer -> case transfer.status of
              DTransfer.FAILED -> do
                -- Kernel already compensated: hold reversed, covered entries released.
                -- A bulk order was only written locally; a failed hold must not leave it in the batch.
                failBulkOrderIfAny mbBatchId pr.id (payoutNotSentPrefix <> fromMaybe "FAILED" transfer.lastError)
                failRequest pr.id (payoutNotSentPrefix <> fromMaybe "FAILED" transfer.lastError)
                logError $ "Wallet payout not sent for " <> ctx.driverId.getId <> " | payoutRequest " <> pr.id.getId <> ": " <> fromMaybe "FAILED" transfer.lastError
                pure Nothing
              DTransfer.NEEDS_REVIEW -> do
                -- Money stays parked on OwnerPayoutLiability; ops resolve via the transfer row.
                -- The request keeps whatever status the rail left (PROCESSING on ambiguous
                -- sends — the money may be with the partner). ONE exception: a failed
                -- give-back (reversal pending) must also land on the PayoutRequest, because
                -- the ops hold-release tool and the batch-close guards read
                -- pr.failureReason for the REVERSAL_PENDING prefix — exactly as before the
                -- kernel owned compensation.
                let reviewReason = fromMaybe "" transfer.lastError
                when (reversalPendingPrefix `T.isPrefixOf` reviewReason) $
                  failRequest pr.id reviewReason
                logError $ "Wallet payout needs review for " <> ctx.driverId.getId <> " | payoutRequest " <> pr.id.getId <> ": " <> reviewReason
                pure Nothing
              _ -> do
                mbOrder <- maybe (pure Nothing) QPayoutOrder.findByOrderId transfer.railOrderId
                case mbOrder of
                  Just order
                    | payoutServiceFlow == IPayout.StripeFlow && isJust order.transferId && isPayoutOrderFailed order.status ->
                      PayoutRetry.parkPayoutForRetry pr.id (fromMaybe (show order.status) order.responseMessage)
                  _ ->
                    -- Forked so the batch claim, under each wallet lock, does not wait on FCM.
                    fork ("WalletPayoutInitiatedNotify:" <> pr.id.getId) initiatedPush
                pure mbOrder
  where
    -- HDFC CBX gives no bank name: use the IFSC bank code and the account's last 4 digits.
    bankLabel :: IPayout.PayoutServiceFlow -> Maybe DDBA.DriverBankAccount -> (Maybe Text, Maybe Text)
    bankLabel IPayout.BulkFlow mbAccount =
      ( T.toUpper . T.take 4 <$> nonBlank (mbAccount >>= (.ifscCode)),
        T.takeEnd 4 <$> nonBlank ((.accountId) <$> mbAccount)
      )
    bankLabel _ mbAccount = (mbAccount >>= (.bankName), mbAccount >>= (.bankAccountLast4))

    nonBlank :: Maybe Text -> Maybe Text
    nonBlank = mfilter (not . T.null) . fmap T.strip

-- | Fills the waiting request with the payout's details and moves it to INITIATED; it keeps its id, remark and creation time.
approvePayoutRequest :: (BeamFlow m r, Finance.HasActorInfo m r) => PayoutRequest.PayoutSubmission -> PR.PayoutRequest -> m PR.PayoutRequest
approvePayoutRequest submission waiting = do
  built <- PayoutRequest.buildPayoutRequest submission
  let pr = built {PR.id = waiting.id, PR.status = waiting.status, PR.remark = waiting.remark, PR.createdAt = waiting.createdAt}
  QPR.updateByPrimaryKey pr
  PayoutRequest.updateStatusWithHistoryById PR.INITIATED (Just "Payout approved") pr
  pure pr {PR.status = PR.INITIATED}

walletPayoutRetryHandle :: (WalletPayoutFlow m r, PaymentBeamFlow.BeamFlow m r) => PayoutRetry.Handle m
walletPayoutRetryHandle =
  PayoutRetry.Handle
    { transferReferenceType = walletReferencePayout,
      executePayout = executeWalletPayoutWithoutTransfer
    }

executeWalletPayoutWithoutTransfer :: (WalletPayoutFlow m r, PaymentBeamFlow.BeamFlow m r) => PR.PayoutRequest -> m PayoutRequest.ExecutionOutcome
executeWalletPayoutWithoutTransfer pr = do
  let mocId = Id pr.merchantOperatingCityId
  person <- QPerson.findById (Id pr.beneficiaryId) >>= fromMaybeM (PersonNotFound pr.beneficiaryId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = pr.merchantOperatingCityId}) Nothing >>= fromMaybeM (TransporterConfigNotFound pr.merchantOperatingCityId)
  (payoutServiceFlow, payoutServiceName, mbPersonBankAccount) <-
    Payout.getCreatePayoutServiceFlow (Payout.SubscriptionConfigOption PREPAID_SUBSCRIPTION) DEMSC.PayoutService person.clientSdkVersion mocId person.id
  PayoutRequest.executePayoutRequestWithOutcome
    (Just 0)
    transporterConfig.currency
    payoutServiceFlow
    pr
    (Payout.createPayoutOrder payoutServiceName mocId person.id mbPersonBankAccount)
    afterPayoutOrderCreated
