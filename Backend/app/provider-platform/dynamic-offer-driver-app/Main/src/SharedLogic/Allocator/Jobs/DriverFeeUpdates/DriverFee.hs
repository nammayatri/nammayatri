{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.DriverFeeUpdates.DriverFee
  ( calculateDriverFeeForDrivers,
    sendManualPaymentLink,
    getsetManualLinkErrorTrackingKey,
    updateCancellationPenaltyAccumulationFees,
  )
where

import Control.Monad (replicateM)
import qualified Control.Monad.Catch as C
import Control.Monad.Extra (mapMaybeM)
import Data.Fixed (mod')
import Data.List (nubBy)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Ord
import qualified Data.Text as T
import Data.Time hiding (getCurrentTime, nominalDiffTimeToSeconds, secondsToNominalDiffTime)
import qualified Domain.Action.UI.Driver as DDriver
import Domain.Action.UI.Ride.EndRide.Internal (getDriverFeeBillNumberKey, getDriverFeeCalcJobCache, getPlan, mkDriverFee, mkDriverFeeBillNumberKey, setDriverFeeCalcJobCache)
import Domain.Types.DriverFee
import qualified Domain.Types.DriverPlan as DPlan
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.Invoice as INV
import Domain.Types.Mandate (Mandate (..))
import Domain.Types.Merchant
import Domain.Types.MerchantMessage (MessageKey (..))
import Domain.Types.MerchantOperatingCity
import Domain.Types.Overlay (OverlayCondition (..))
import Domain.Types.Person
import Domain.Types.Plan (BasedOnEntity (..), PaymentMode (AUTOPAY, MANUAL), Plan (..), PlanBaseAmount (..), ServiceNames (..))
import Domain.Types.SubscriptionConfig
import Domain.Types.TransporterConfig (TransporterConfig)
import qualified Domain.Types.VendorFee as DVF
import qualified Domain.Types.VendorSplitDetails as Fields
import Kernel.Beam.Functions (runInMasterDbAndRedis)
import Kernel.External.Encryption
import qualified Kernel.External.Payment.Interface as PaymentInterface
import qualified Kernel.External.Payment.Interface.Types as Payment
import qualified Kernel.External.Payment.Juspay.Types.CreateOrder as Fields
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.Hedis.Queries as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Error
import Kernel.Types.Id (Id (Id), cast)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.ActiveDriversList as ADL
import SharedLogic.Allocator
import qualified SharedLogic.Allocator.Jobs.Overlay.SendOverlay as SLOSO
import SharedLogic.DriverFee (calcNumRides, calculatePlatformFeeAttr, getPaymentModeAndVehicleCategoryKey, jobDuplicationPreventionKey, roundToHalf, setCoinToCashUsedAmount, setCreateDriverFeeForServiceInSchedulerKey, toCreateDriverFeeForService)
import SharedLogic.Finance.WalletAccount (isDriverWalletSubscriptionCity)
import SharedLogic.Finance.WalletFloor (WalletFloorOfflineFlow)
import qualified SharedLogic.Finance.WalletFloor as WalletFloor
import qualified SharedLogic.Finance.WalletSubscription as WalletSubscription
import qualified SharedLogic.Merchant as SMerchant
import qualified SharedLogic.Payment as SPayment
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Plan as CQP
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import qualified Storage.CachedQueries.VendorSplitDetails as CQVSD
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.Queries.DriverFee as QDF
import Storage.Queries.DriverInformation (updatePendingPayment, updateSubscription)
import Storage.Queries.DriverPlan as QDPlan
import qualified Storage.Queries.DriverStats as QDS
import qualified Storage.Queries.Invoice as QINV
import qualified Storage.Queries.Mandate as QMD
import qualified Storage.Queries.Person as QP
import Storage.Queries.VendorFee as QVF
import qualified Tools.Fields as Fields
import qualified Tools.Payment as TPayment

calculateDriverFeeForDrivers ::
  forall m r c.
  ( WalletFloorOfflineFlow m r,
    EncFlow m r,
    HasShortDurationRetryCfg r c,
    HasField "maxShards" r Int,
    HasField "activeDriversListKeyShards" r Int,
    HasField "enableDriverFeeShardedFanOut" r Bool,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r,
    HasKafkaProducer r
  ) =>
  Job 'CalculateDriverFees ->
  m ExecutionResult
calculateDriverFeeForDrivers Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  -- handle 1st time
  let jobData = jobInfo.jobData
      merchantId = jobData.merchantId
      mbMerchantOpCityId = jobData.merchantOperatingCityId
      startTime = jobData.startTime
      endTime = jobData.endTime
      serviceName = fromMaybe YATRI_SUBSCRIPTION jobData.serviceName
      recalculateManualReview = fromMaybe False jobData.recalculateManualReview
  let jobDataT :: Text = show jobData
  hashedJobData <- getHash jobDataT
  let lockKey = "CalculateDriverFeesScheduler:Lock:" <> hashedJobData
  lockResult <- Hedis.whenWithLockRedisAndReturnValue lockKey 1800 $ do
    now <- getCurrentTime
    merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
    merchantOpCityId <- CQMOC.getMerchantOpCityId mbMerchantOpCityId merchant Nothing
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
    subscriptionConfigs <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName >>= fromMaybeM (InternalError $ "No subscription config found" <> show serviceName)
    walletSubscriptionCity <- isDriverWalletSubscriptionCity transporterConfig
    driverFees <- getOrGenerateDriverFeeDataBasedOnServiceName serviceName startTime endTime merchantId merchantOpCityId transporterConfig recalculateManualReview subscriptionConfigs jobData.shardNum
    when (jobData.shardNum == Just 0 || isNothing jobData.shardNum) $
      updateCancellationPenaltyAccumulationFees serviceName transporterConfig merchant.id merchantOpCityId
    let threshold = transporterConfig.driverFeeRetryThresholdConfig
    driverFeesToProccess <-
      mapMaybeM
        ( \driverFee -> do
            let count = driverFee.schedulerTryCount
                driverFeeId = driverFee.id
            if count > threshold
              then do
                QDF.updateStatus MANUAL_REVIEW_NEEDED driverFeeId now
                return Nothing
              else do
                QDF.updateRetryCount (count + 1) driverFeeId
                return (Just driverFee)
        )
        driverFees
    flip C.catchAll (\e -> C.mask_ $ logError $ "Driver fee scheduler for merchant id " <> merchantId.getId <> " failed. Error: " <> show e) $ do
      for_ driverFeesToProccess $ \driverFee -> do
        let fleetPays = isJust driverFee.fleetOwnerId
        mbDriverPlan <- findByDriverIdWithServiceName (fromMaybe (cast driverFee.driverId) driverFee.fleetOwnerId) serviceName
        mbPlanFromDPlan <- getPlan mbDriverPlan serviceName merchantOpCityId (Just recalculateManualReview) (mbDriverPlan >>= (.vehicleCategory))
        let useDriverPlan = ((mbPlanFromDPlan <&> (.merchantOpCityId)) == Just driverFee.merchantOperatingCityId) && ((mbPlanFromDPlan <&> (.vehicleCategory)) == Just driverFee.vehicleCategory)
        mbPlan <- if useDriverPlan then pure mbPlanFromDPlan else maybe (pure Nothing) (\planId' -> CQP.findByIdAndPaymentModeWithServiceName planId' (fromMaybe MANUAL $ mbDriverPlan <&> (.planType)) serviceName) driverFee.planId
        let maxCreditLimitLinkedToDPlan = mbPlan <&> (.maxCreditLimit)
            isPlanToggleAllowedAtPlanLevel = mbPlan <&> (.subscribedFlagToggleAllowed)
        mbDriverStat <- QDS.findById (cast driverFee.driverId)
        case mbPlan of
          Nothing -> pure ()
          Just plan -> do
            let (planBaseFrequcency, baseAmount) = getFreqAndBaseAmountcase plan.planBaseAmount
                (mandateSetupDate, mandateId, waiveOffMode, waiveOffPercentage, waiveOffValidTill) = case mbDriverPlan of
                  Nothing -> (now, Nothing, DPlan.NO_WAIVE_OFF, 0.0, Nothing) -- if there is no driverplan in that case we pass Nothing to avoid waiveoff in getFinalOrderAmount function
                  Just driverPlan -> (fromMaybe now driverPlan.mandateSetupDate, driverPlan.mandateId, driverPlan.waiveOfMode, driverPlan.waiverOffPercentage, driverPlan.waiveOffValidTill)
                coinCashLeft = if plan.eligibleForCoinDiscount && not fleetPays then max 0.0 $ maybe 0.0 (.coinCovertedToCashLeft) mbDriverStat else 0.0

            driver <- QP.findById (cast driverFee.driverId) >>= fromMaybeM (PersonDoesNotExist driverFee.driverId.getId)
            let numRidesForPlanCharges = calcNumRides driverFee transporterConfig - plan.freeRideCount

            --------- find all payment pending cancellation penalties ------------
            cancellationPenalties <-
              if fleetPays
                then pure []
                else QDF.findPendingCancellationPenaltiesForDriver (cast driverFee.driverId) serviceName merchant.id merchantOpCityId
            let totalCancellationPenalty = sum $ map (\cp -> roundToHalf cp.currency $ fromMaybe 0 cp.cancellationPenaltyAmount) cancellationPenalties
            driverFeeWithPenalties <-
              if totalCancellationPenalty > 0
                then do
                  QDF.updateCancellationPenaltyAmount driverFee.id totalCancellationPenalty now
                  -- source penalties are consumed later (after placement), so a failure keeps them re-billable
                  pure $ driverFee {cancellationPenaltyAmount = Just totalCancellationPenalty}
                else do
                  pure driverFee
            --------- calculations based of frequency happens here ------------
            isMemberEligibleForOffers <- SPayment.checkDriverMembership (cast driverFee.driverId) driverFee.merchantOperatingCityId plan.serviceName (Just subscriptionConfigs)
            (feeWithoutDiscount, totalFee, offerId, offerTitle) <- do
              calcFinalOrderAmounts merchantId transporterConfig driver plan mandateSetupDate numRidesForPlanCharges planBaseFrequcency baseAmount driverFeeWithPenalties waiveOffPercentage waiveOffMode waiveOffValidTill isMemberEligibleForOffers
            when (totalFee /= 0 && fromMaybe False subscriptionConfigs.isVendorSplitEnabled && fromMaybe False subscriptionConfigs.enableDailyPlanVendorSplit) $
              recomputeVendorFeesForPlan driverFee.id plan driverFee.merchantOperatingCityId
            ---------------------------------------------------------------------
            ------------- update driver fee with offer and plan details ---------
            let offerAndPlanTitle = Just plan.name <> Just "-*@*-" <> offerTitle ---- this we will send in payment history ----
            updateOfferAndPlanDetails offerId offerAndPlanTitle (Just plan.id) (Just plan.paymentMode) driverFee.id
            let driverFeeUpdateWithPlanAndOffer =
                  driverFee
                    { offerId = offerId,
                      planOfferTitle = offerAndPlanTitle,
                      planId = Just plan.id,
                      planMode = Just plan.paymentMode,
                      cancellationPenaltyAmount = Just totalCancellationPenalty
                    }
            --------------------------------------------------
            -- Wallet cities: the fee is debited from the wallet, so it is never split per mandate
            -- limit and never goes to Autopay or a payment link.
            let walletCity = serviceName == YATRI_SUBSCRIPTION && walletSubscriptionCity
                paymentMode = if walletCity then MANUAL else maybe MANUAL (.planType) mbDriverPlan
                splitMandateId = if walletCity then Nothing else mandateId
            let nonEmptyDriverId = NE.fromList [driverFee.driverId]
            ------------- process driver fee based on payment mode ----------------
            -- only subscription processing here; guard on totalFee > 0 so a zero-fee (free-ride) day with a
            -- cancellation penalty does not enter the coin-clear branch (coinCashLeft >= 0 is always true) and
            -- driverFeeSplitter is never called with 0 (avoids a 0/0 split and a mis-routed execution invoice).
            when (totalFee > 0) $ do
              if coinCashLeft >= totalFee
                then do
                  void $ QDS.updateCoinToCashByDriverId (cast driverFeeUpdateWithPlanAndOffer.driverId) (-1.0 * totalFee)
                  setCoinToCashUsedAmount driverFeeUpdateWithPlanAndOffer totalFee
                  -- clear by coins and zero the cancellation in one write (it goes on a separate fee below)
                  QDF.updateStatusAndCancellationPenaltyByIds CLEARED_BY_YATRI_COINS 0 [driverFeeUpdateWithPlanAndOffer.id] now
                  driverFeeSplitter paymentMode plan feeWithoutDiscount totalFee driverFeeUpdateWithPlanAndOffer splitMandateId Nothing subscriptionConfigs transporterConfig now
                  invoice <- mkInvoiceAgainstDriverFee driverFeeUpdateWithPlanAndOffer (True, paymentMode == AUTOPAY)
                  updateAmountPaidByCoins (Just totalFee) driverFeeUpdateWithPlanAndOffer.id
                  QINV.create invoice
                else do
                  when (coinCashLeft > 0) $ do
                    QDS.updateCoinToCashByDriverId (cast driverFeeUpdateWithPlanAndOffer.driverId) (-1.0 * coinCashLeft)
                    setCoinToCashUsedAmount driverFeeUpdateWithPlanAndOffer coinCashLeft
                  driverFeeSplitter paymentMode plan feeWithoutDiscount totalFee driverFeeUpdateWithPlanAndOffer splitMandateId (Just coinCashLeft) subscriptionConfigs transporterConfig now
                  unless walletCity $ do
                    updatePendingPayment True (cast driverFeeUpdateWithPlanAndOffer.driverId)
                    SLOSO.addSendOverlaySchedulerDriverIds merchantOpCityId (Just driverFee.vehicleCategory) (Just "PaymentOverdueGreaterThan") nonEmptyDriverId
                    SLOSO.addSendOverlaySchedulerDriverIds merchantOpCityId (Just driverFee.vehicleCategory) (Just "PaymentOverdueBetween") nonEmptyDriverId
            -------------------------------------------------------------------------------
            -- blocking
            dueDriverFees <- QDF.findAllFeeByTypeServiceStatusAndDriver serviceName (cast driverFee.driverId) [RECURRING_INVOICE, RECURRING_EXECUTION_INVOICE] [PAYMENT_PENDING, PAYMENT_OVERDUE]
            let driverFeeIds = map (.id) dueDriverFees
                due = sum $ map (\fee -> if (fee.startTime /= startTime && fee.endTime /= endTime) then roundToHalf driverFee.currency $ fee.govtCharges + fee.platformFee.fee + fee.platformFee.cgst + fee.platformFee.sgst + fromMaybe 0 fee.cancellationPenaltyAmount else 0) dueDriverFees
            let isBlocked = roundToHalf driverFee.currency (due + totalFee - min coinCashLeft totalFee) >= fromMaybe plan.maxCreditLimit maxCreditLimitLinkedToDPlan
                -- parent won't be billed itself (coins cleared it, or zero-fee day) -> penalty goes on a child, not a fold
                parentCleared = (totalFee > 0 && coinCashLeft >= totalFee) || totalFee == 0
            -- always credit the cancellation to vendor fee: child for AUTOPAY/parent-cleared, fold for MANUAL.
            -- no withTryCatch: a failure must retry, not be swallowed.
            cancellationChildIds <- handleCancellationPenalty paymentMode parentCleared driverFeeWithPenalties subscriptionConfigs transporterConfig now
            -- consume the source penalties only after placement, so a failure above keeps them re-billable
            when (totalCancellationPenalty > 0) $
              QDF.updateStatusAndAddedToFeeId ADDED_TO_INVOICE (Just driverFee.id) (map (.id) cancellationPenalties) now
            if walletCity
              then do
                -- Debit what is still payable (the parent unless coins cleared it, plus any
                -- cancellation child) from the wallet, even into negative; the wallet floor and
                -- Autopay take over from here instead of today's dues blocking.
                let parentPayable = totalFee > 0 && coinCashLeft < totalFee
                -- The coins above are already spent and the parent's amounts already reset. Take the parent
                -- out of ONGOING before debiting, so a failed debit is retried by WalletIntegrityCheck as
                -- just the debit, and not recalculated (with no coins left) by the next batch.
                when parentPayable $ QDF.updateStatus PAYMENT_PENDING driverFee.id now
                feesToDebit <- QDF.findAllByDriverFeeIds ([driverFee.id | parentPayable] <> cancellationChildIds)
                forM_ feesToDebit $ \feeToDebit ->
                  withTryCatch "debitDriverFeeFromWallet:nightly" (WalletSubscription.debitDriverFeeFromWallet transporterConfig WalletSubscription.DailySubscription feeToDebit) >>= \case
                    Left err -> logError $ "Nightly wallet debit failed for driver fee " <> feeToDebit.id.getId <> ", WalletIntegrityCheck will retry: " <> show err
                    Right () -> pure ()
                -- Floor, recharge and nudge are follow-ups: one driver's failure here must not stop the
                -- rest of the batch (the next debit, ride end or go-online check runs them again).
                -- They are about the driver's own wallet, which a fee the fleet pays doesn't touch.
                unless fleetPays $
                  withTryCatch "afterWalletDebit:nightly" (WalletFloor.afterWalletDebit transporterConfig driver) >>= \case
                    Left err -> logError $ "Wallet floor follow-up failed for driver " <> driver.id.getId <> " after the nightly debit: " <> show err
                    Right () -> pure ()
              else
                if isBlocked
                  then do
                    -- driverFeeIds was queried before the cancellation children existed, so add cancellationChildIds
                    -- (from handleCancellationPenalty, no re-query) to also convert them to manual for a blocked driver.
                    updateDriverFeeToManual $ driverFeeIds <> [driverFee.id] <> cancellationChildIds
                    when (fromMaybe plan.subscribedFlagToggleAllowed isPlanToggleAllowedAtPlanLevel) $ do
                      updateSubscription False (cast driverFee.driverId)
                      SLOSO.addSendOverlaySchedulerDriverIds merchantOpCityId (Just driverFee.vehicleCategory) (Just "BlockedDrivers") nonEmptyDriverId
                  else -- bill the parent only if it has a subscription fee coins didn't cover; otherwise it's CLEARED
                  -- and the penalty is already on a child (above).

                    when (totalFee > 0 && coinCashLeft < totalFee) $
                      processDriverFee paymentMode driverFeeWithPenalties subscriptionConfigs transporterConfig
            updateSerialOrderForInvoicesInWindow driverFee.id merchantOpCityId startTime endTime serviceName transporterConfig.timeDiffFromUtc

    let closeOutWindow =
          Hedis.setNxExpire (jobDuplicationPreventionKey hashedJobData "DriverFeeCalc") (3600 * 12) True -- 12 hours
            >>= \duplicationKey ->
              when duplicationKey do
                scheduleJobs transporterConfig startTime endTime merchantId merchantOpCityId serviceName subscriptionConfigs jobData
                -- Wallet cities: check the window's wallet postings once the nightly debits are done.
                when (serviceName == YATRI_SUBSCRIPTION && walletSubscriptionCity) $ do
                  createJobIn @_ @'WalletIntegrityCheck (Just merchantId) (Just merchantOpCityId) 3600 $
                    WalletIntegrityCheckJobData {merchantId = merchantId, merchantOperatingCityId = merchantOpCityId, startTime = startTime, endTime = endTime}
    case listToMaybe driverFees of
      Nothing -> case jobData.shardNum of
        Nothing -> do
          closeOutWindow
          return Complete
        Just shardNum -> do
          let shardsCompletedKey = mkShardsCompletedKey merchantOpCityId serviceName startTime endTime
          void $ Hedis.sAdd shardsCompletedKey [shardNum]
          Hedis.expire shardsCompletedKey (2 * 24 * 3600)
          completedShards <- length <$> Hedis.sMembers @Int shardsCompletedKey
          totalShards <- asks @r (.activeDriversListKeyShards)
          when (completedShards >= totalShards) closeOutWindow
          return Complete
      _ -> ReSchedule <$> getRescheduledTime (fromMaybe 5 transporterConfig.driverFeeCalculatorBatchGap)

  case lockResult of
    Left () -> do
      logError $ "Driver fee calculation job for merchant " <> merchantId.getId <> " could not acquire lock. Rescheduling job."
      ReSchedule <$> getRescheduledTime 600
    Right result -> return result

-- | Place the cancellation penalty on separate collectible fees and return all cancellation-child ids
-- (existing + new) so the caller can convert them to manual for a blocked driver. Idempotent: children
-- already placed by a previous (crashed) run are completed and counted, and only the shortfall is created.
splitCancellationPenaltyIntoDriverFees ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  PaymentMode ->
  DriverFee ->
  SubscriptionConfig ->
  TransporterConfig ->
  UTCTime ->
  m [Id DriverFee]
splitCancellationPenaltyIntoDriverFees paymentMode parentDriverFee subscriptionConfig transporterConfig now = do
  let totalCancellationAmount = fromMaybe 0 parentDriverFee.cancellationPenaltyAmount
  if totalCancellationAmount <= 0
    then pure []
    else do
      -- idempotent: complete existing children, then create only the shortfall so a retry can't duplicate; parent zeroed last
      existingChildren <- QDF.findCancellationPenaltyChildrenByParentId parentDriverFee.driverId parentDriverFee.id
      -- repair from the child's stored fee type; today's plan mode must not put an autopay invoice on a manual child
      forM_ existingChildren $ \child -> do
        let childPaymentMode = if child.feeType == RECURRING_EXECUTION_INVOICE then AUTOPAY else MANUAL
        ensureCancellationChildDependents childPaymentMode subscriptionConfig transporterConfig.cancellationFeeVendor now child
      let alreadySplit = sum $ map (fromMaybe 0 . (.cancellationPenaltyAmount)) existingChildren
          remainingToSplit = totalCancellationAmount - alreadySplit
      newChildIds <-
        if remainingToSplit <= 0
          then pure []
          else do
            mbDriverPlan <- QDPlan.findByDriverIdWithServiceName (cast parentDriverFee.driverId) parentDriverFee.serviceName
            mandate <- maybe (pure Nothing) QMD.findById (mbDriverPlan >>= (.mandateId))
            case mandate <&> (.maxAmount) of
              Nothing -> do
                -- MANUAL plans have no mandate by design; only an AUTOPAY plan missing its mandate is worth logging
                when (paymentMode == AUTOPAY) $
                  logError $ "No mandate max amount found for driver plan " <> maybe "[No Plan]" (.getId) parentDriverFee.planId
                childId <- createCancellationPenaltyDriverFee paymentMode parentDriverFee remainingToSplit (Just parentDriverFee.id) subscriptionConfig transporterConfig.cancellationFeeVendor now
                pure [childId]
              Just maxAmt -> do
                if remainingToSplit <= maxAmt || maxAmt == 0
                  then do
                    childId <- createCancellationPenaltyDriverFee paymentMode parentDriverFee remainingToSplit (Just parentDriverFee.id) subscriptionConfig transporterConfig.cancellationFeeVendor now
                    pure [childId]
                  else do
                    let numSplits = ceiling (remainingToSplit / maxAmt) :: Int
                        amounts = splitAmountToMaximizeMandateUsage remainingToSplit maxAmt numSplits
                    forM amounts $ \amount ->
                      createCancellationPenaltyDriverFee paymentMode parentDriverFee amount (Just parentDriverFee.id) subscriptionConfig transporterConfig.cancellationFeeVendor now
      QDF.updateCancellationPenaltyAmount parentDriverFee.id 0 now
      -- ids collected from the create calls (not a re-query) so the blocked-driver branch can convert them
      pure (map (.id) existingChildren <> newChildIds)
  where
    splitAmountToMaximizeMandateUsage :: HighPrecMoney -> HighPrecMoney -> Int -> [HighPrecMoney]
    splitAmountToMaximizeMandateUsage totalAmount maxAmount numSplits
      | numSplits <= 1 = [totalAmount]
      | otherwise =
        let fullSplits = replicate (numSplits - 1) maxAmount
            remainder = totalAmount - (fromIntegral (numSplits - 1) * maxAmount)
         in fullSplits ++ [remainder]

-- | Create a single CANCELLATION_PENALTY DriverFee with optional VendorFee.
-- For MANUAL it is a manual-collectible RECURRING_INVOICE (no autopay stage); for AUTOPAY a
-- RECURRING_EXECUTION_INVOICE with NOTIFICATION_SCHEDULED (the existing autopay-cancellation flow).
createCancellationPenaltyDriverFee ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  PaymentMode ->
  DriverFee ->
  HighPrecMoney ->
  Maybe (Id DriverFee) ->
  SubscriptionConfig ->
  Maybe Text ->
  UTCTime ->
  m (Id DriverFee)
createCancellationPenaltyDriverFee paymentMode parentFee amount mbSplitOfDriverFeeId subscriptionConfig vendor now = do
  childId <- generateGUID
  let childDriverFee =
        DriverFee
          { id = childId,
            govtCharges = 0,
            platformFee = PlatformFee {fee = 0, cgst = 0, sgst = 0, currency = parentFee.currency},
            driverId = parentFee.driverId,
            merchantId = parentFee.merchantId,
            merchantOperatingCityId = parentFee.merchantOperatingCityId,
            serviceName = parentFee.serviceName,
            cancellationPenaltyAmount = Just amount,
            feeType = if paymentMode == AUTOPAY then RECURRING_EXECUTION_INVOICE else RECURRING_INVOICE,
            splitOfDriverFeeId = mbSplitOfDriverFeeId,
            status = if paymentMode == AUTOPAY || subscriptionConfig.allowManualPaymentLinks then PAYMENT_PENDING else PAYMENT_OVERDUE,
            autopayPaymentStage = if paymentMode == AUTOPAY then Just NOTIFICATION_SCHEDULED else Nothing,
            createdAt = now,
            updatedAt = now,
            numRides = 0,
            addedToFeeId = Nothing,
            amountPaidByCoin = Nothing,
            badDebtDeclarationDate = Nothing,
            badDebtRecoveryDate = Nothing,
            billNumber = Nothing,
            collectedAt = Nothing,
            collectedBy = Nothing,
            currency = parentFee.currency,
            endTime = parentFee.endTime,
            feeWithoutDiscount = Nothing,
            hasSibling = Nothing,
            notificationRetryCount = parentFee.notificationRetryCount,
            offerId = Nothing,
            overlaySent = False,
            payBy = parentFee.payBy,
            planId = parentFee.planId,
            planMode = parentFee.planMode,
            planOfferTitle = parentFee.planOfferTitle,
            refundEntityId = Nothing,
            refundedAmount = Nothing,
            refundedAt = Nothing,
            refundedBy = Nothing,
            schedulerTryCount = parentFee.schedulerTryCount,
            siblingFeeId = Nothing,
            specialZoneAmount = 0,
            specialZoneRideCount = 0,
            specialZoneRideCharges = Nothing,
            perRideBaseAmount = Nothing,
            dailyBaseCount = 0,
            dailyBaseAmount = Nothing,
            stageUpdatedAt = Nothing,
            startTime = parentFee.startTime,
            totalEarnings = 0,
            validDays = parentFee.validDays,
            vehicleCategory = parentFee.vehicleCategory,
            vehicleNumber = Nothing,
            collectedAtVendorId = Nothing,
            fleetOwnerId = parentFee.fleetOwnerId
          }
  QDF.create childDriverFee
  -- create dependents idempotently, so a retry completes a child whose vendor fee/invoice wasn't written
  ensureCancellationChildDependents paymentMode subscriptionConfig vendor now childDriverFee
  pure childId

-- | Find-or-create a cancellation child's dependents so a partial child completes on retry: the vendor fee
-- (both modes), and only for AUTOPAY the execution invoice + NOTIFICATION_SCHEDULED stage. A MANUAL child is
-- a RECURRING_INVOICE collected via the manual payment-link job, which creates its own invoice later.
ensureCancellationChildDependents ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  PaymentMode ->
  SubscriptionConfig ->
  Maybe Text ->
  UTCTime ->
  DriverFee ->
  m ()
ensureCancellationChildDependents paymentMode subscriptionConfig vendor now childDriverFee = do
  when (fromMaybe False subscriptionConfig.isVendorSplitEnabled && isJust vendor) $ do
    let vendorId = fromMaybe "CANCELLATION_PENALTY_VENDOR" vendor
    mbVendorFee <- QVF.findByVendorAndDriverFeeId vendorId childDriverFee.id
    when (isNothing mbVendorFee) $
      QVF.create
        DVF.VendorFee
          { driverFeeId = childDriverFee.id,
            vendorId = vendorId,
            amount = fromMaybe 0 childDriverFee.cancellationPenaltyAmount,
            createdAt = now,
            updatedAt = now
          }
  -- AUTOPAY only: the execution invoice + notification stage. A MANUAL child is collected by the manual
  -- payment-link job, which creates its own invoice; creating an autopay invoice here would strand it.
  when (paymentMode == AUTOPAY) $ do
    mbInvoice <- QINV.findLatestByDriverFeeId childDriverFee.id
    when (isNothing mbInvoice) $ do
      invoice <- mkInvoiceAgainstDriverFee childDriverFee (False, True)
      QINV.create invoice
    when (childDriverFee.autopayPaymentStage `elem` [Nothing, Just NOTIFICATION_SCHEDULED]) $
      QDF.updateAutopayPaymentStageById (Just NOTIFICATION_SCHEDULED) (Just now) childDriverFee.id

processDriverFee ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  PaymentMode ->
  DriverFee ->
  SubscriptionConfig ->
  TransporterConfig ->
  m ()
processDriverFee paymentMode driverFee subscriptionConfig _transporterConfig = do
  now <- getCurrentTime
  -- cancellation attribution is owned by handleCancellationPenalty; here we only advance status + invoice
  case paymentMode of
    MANUAL ->
      if subscriptionConfig.allowManualPaymentLinks
        then do
          updateStatus PAYMENT_PENDING driverFee.id now
          updateFeeType RECURRING_INVOICE driverFee.id
        else updateDriverFeeToManual [driverFee.id]
    AUTOPAY -> do
      updateStatus PAYMENT_PENDING driverFee.id now
      updateFeeType RECURRING_EXECUTION_INVOICE driverFee.id
      invoice <- mkInvoiceAgainstDriverFee driverFee (False, True)
      QINV.create invoice
      QDF.updateAutopayPaymentStageById (Just NOTIFICATION_SCHEDULED) (Just now) driverFee.id

-- | Credit the cancellation to vendor fee: a separate child for AUTOPAY/parent-cleared, or fold onto the parent
-- for MANUAL. Returns the child ids placed (empty for the fold) so a blocked driver's children can be made manual.
handleCancellationPenalty ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  PaymentMode ->
  Bool ->
  DriverFee ->
  SubscriptionConfig ->
  TransporterConfig ->
  UTCTime ->
  m [Id DriverFee]
handleCancellationPenalty paymentMode parentCleared driverFee subscriptionConfig transporterConfig now
  | fromMaybe 0 driverFee.cancellationPenaltyAmount <= 0 = pure []
  | parentCleared || paymentMode == AUTOPAY = splitCancellationPenaltyIntoDriverFees paymentMode driverFee subscriptionConfig transporterConfig now
  | otherwise = makeVendorFeeForCancellationPenalty driverFee subscriptionConfig transporterConfig >> pure []

processRestFee ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  PaymentMode ->
  DriverFee ->
  [DVF.VendorFee] ->
  SubscriptionConfig ->
  DriverFee ->
  HighPrecMoney ->
  TransporterConfig ->
  m ()
processRestFee paymentMode DriverFee {..} vendorFees subscriptionConfig _ _ transporterConfig = do
  let driverFee =
        DriverFee
          { status = if paymentMode == MANUAL && not (subscriptionConfig.allowManualPaymentLinks) then PAYMENT_OVERDUE else PAYMENT_PENDING,
            feeType = if paymentMode == MANUAL then RECURRING_INVOICE else RECURRING_EXECUTION_INVOICE,
            ..
          }
  QDF.create driverFee
  when (fromMaybe False subscriptionConfig.isVendorSplitEnabled) $ mapM_ (QVF.create) vendorFees
  processDriverFee paymentMode driverFee subscriptionConfig transporterConfig
  updateSerialOrderForInvoicesInWindow driverFee.id merchantOperatingCityId startTime endTime driverFee.serviceName transporterConfig.timeDiffFromUtc

makeOfferReq :: HighPrecMoney -> Person -> Plan -> UTCTime -> UTCTime -> Int -> TransporterConfig -> Maybe Bool -> [Payment.Basket] -> Payment.OfferListReq
makeOfferReq totalFee driver plan dutyDate registrationDate numOfRides transporterConfig isMember offerBasket =
  let offerOrder = Payment.OfferOrder {orderId = Nothing, amount = totalFee, currency = transporterConfig.currency, basket = offerBasket} -- add UDFs
      customerReq = Payment.OfferCustomer {customerId = driver.id.getId, email = driver.email, mobile = Nothing}
   in Payment.OfferListReq
        { order = offerOrder,
          customer = Just customerReq,
          planId = plan.id.getId,
          registrationDate,
          paymentMode = getPaymentModeAndVehicleCategoryKey plan,
          dutyDate,
          numOfRides,
          offerListingMetric = if transporterConfig.enableUdfForOffers then Just Payment.IS_APPLICABLE else Nothing,
          staticCustomerId = Nothing,
          deviceImei = Nothing,
          membershipStatus = Payment.MembershipStatus <$> isMember
        }

getFinalOrderAmount ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  HighPrecMoney ->
  Id Merchant ->
  TransporterConfig ->
  Person ->
  Plan ->
  UTCTime ->
  Int ->
  DriverFee ->
  HighPrecMoney ->
  DPlan.WaiveOffMode ->
  Maybe UTCTime ->
  Maybe Bool ->
  m (HighPrecMoney, HighPrecMoney, Maybe Text, Maybe Text)
getFinalOrderAmount feeWithoutDiscount merchantId transporterConfig driver plan registrationDate numOfRidesConsideredForCharges driverFee waiveOffPercentage waiveOffMode waiveOffValidTill isMemberEligibleForOffers = do
  now <- getCurrentTime
  let dutyDate = driverFee.createdAt
      registrationDateLocal = addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) registrationDate
      waiveOffValidTillIst = fmap (addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc)) waiveOffValidTill
      isWaiveOffActive = waiveOffMode /= DPlan.NO_WAIVE_OFF && maybe False (driverFee.startTime <=) waiveOffValidTillIst
      waiveOffMultiplier = if isWaiveOffActive then (1.0 - (waiveOffPercentage / 100)) else 1.0
      feeWithoutDiscountWithWaiveOff = feeWithoutDiscount * waiveOffMultiplier
      feeWithoutDiscountWithWaiveOffAndSpecialZone = feeWithoutDiscountWithWaiveOff + driverFee.specialZoneAmount
      feeWithOutDiscountPlusSpecialZone = feeWithoutDiscount + driverFee.specialZoneAmount
  if (feeWithOutDiscountPlusSpecialZone == 0 || feeWithoutDiscountWithWaiveOffAndSpecialZone == 0)
    then do
      updateCollectedPaymentStatus CLEARED Nothing now Nothing driverFee.id
      return (0, 0, Nothing, Nothing)
    else do
      offerResp <- do
        case waiveOffMode of
          DPlan.WITHOUT_OFFER | isWaiveOffActive -> return []
          _ -> do
            subscriptionConfig <-
              CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName driverFee.merchantOperatingCityId Nothing plan.serviceName
                >>= fromMaybeM (InternalError $ "No subscription config found" <> show plan.serviceName)
            paymentServiceName <- TPayment.decidePaymentService subscriptionConfig.paymentServiceName driver.clientSdkVersion driver.merchantOperatingCityId
            offerBasket <- TPayment.mkOfferBasket driverFee.merchantOperatingCityId (Just paymentServiceName) feeWithoutDiscountWithWaiveOff
            offers <- SPayment.offerListCache merchantId driverFee.driverId driverFee.merchantOperatingCityId plan.serviceName (makeOfferReq feeWithoutDiscountWithWaiveOff driver plan dutyDate registrationDateLocal numOfRidesConsideredForCharges transporterConfig isMemberEligibleForOffers offerBasket)
            return offers.offerResp
      (finalOrderAmount, offerId, offerTitle) <-
        if null offerResp
          then pure (feeWithoutDiscountWithWaiveOff, Nothing, Nothing)
          else do
            let bestOffer = minimumBy (comparing (.finalOrderAmount)) offerResp
            pure (bestOffer.finalOrderAmount, Just bestOffer.offerId, bestOffer.offerDescription.title)
      if finalOrderAmount + driverFee.specialZoneAmount == 0
        then do
          updateCollectedPaymentStatus CLEARED offerId now Nothing driverFee.id
          updateFeeWithoutDiscount (Just feeWithOutDiscountPlusSpecialZone) driverFee.id
          return (0, 0, offerId, offerTitle)
        else return (feeWithOutDiscountPlusSpecialZone, finalOrderAmount + driverFee.specialZoneAmount, offerId, offerTitle)

splitPlatformFee :: (MonadFlow m) => HighPrecMoney -> HighPrecMoney -> Plan -> DriverFee -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> [DVF.VendorFee] -> UTCTime -> m [(DriverFee, [DVF.VendorFee])]
splitPlatformFee feeWithoutDiscount_ totalFee plan DriverFee {..} maxAmountPerDriverfeeThreshold coinClearedAmount vendorFees now = do
  let maxAmount = fromMaybe totalFee maxAmountPerDriverfeeThreshold
  let numEntities = totalFee / maxAmount
      numEntitiesInt = floor numEntities :: Integer
      remainingFee = totalFee `mod'` maxAmount
      coinDiscount = if remainingFee <= 0 then coinClearedAmount else Nothing
      vendorFeeAmountEqualPartsAndRemaining =
        map
          ( \vf -> do
              let amountVf = vf.amount / numEntities
              let remainingVf = vf.amount - (amountVf * (HighPrecMoney $ toRational numEntitiesInt))
              let vendorId = vf.vendorId
              (amountVf, vendorId, remainingVf)
          )
          $ vendorFees
  newIds <- replicateM (fromInteger $ if remainingFee == 0.0 then numEntitiesInt - 1 else numEntitiesInt) (generateGUID)
  let idsToApply = newIds <> [id]
  let vendorFeeAmountEqualParts :: [(HighPrecMoney, Text)] = map (\(amount, vendorId, _) -> (amount, vendorId)) vendorFeeAmountEqualPartsAndRemaining
  let vendorFeeAmountRemaining :: [(HighPrecMoney, Text)] = map (\(_, vendorId, amount) -> (amount, vendorId)) vendorFeeAmountEqualPartsAndRemaining
  let entityList = replicate (fromInteger numEntitiesInt) (maxAmount, coinDiscount, vendorFeeAmountEqualParts) ++ [(remainingFee, coinClearedAmount, vendorFeeAmountRemaining) | remainingFee > 0]
  let entityListZpWithId = zip idsToApply entityList
   in mapM
        ( \(driverFeeId, (fee, coinPaidAmount, vendorFeeData)) -> do
            let (platformFee_, cgst, sgst) = calculatePlatformFeeAttr fee plan
                isChild = driverFeeId /= id
                dfee =
                  DriverFee
                    { platformFee = PlatformFee {fee = platformFee_, ..},
                      feeType = feeType,
                      feeWithoutDiscount = Just feeWithoutDiscount_, -- same for all splitted ones, not remaining fee
                      amountPaidByCoin = coinPaidAmount,
                      splitOfDriverFeeId = if isChild then Just id else Nothing,
                      -- Cancellation penalty stays on the parent only; children must not re-trigger cancellation handling.
                      cancellationPenaltyAmount = if isChild then Nothing else cancellationPenaltyAmount,
                      id = driverFeeId,
                      ..
                    }
            let vfs = map (\(amount, vendorId) -> DVF.VendorFee {driverFeeId = driverFeeId, vendorId = vendorId, amount = amount, createdAt = now, updatedAt = now}) $ vendorFeeData
            return $ (dfee, vfs)
        )
        $ entityListZpWithId

getFreqAndBaseAmountcase :: PlanBaseAmount -> (Text, HighPrecMoney)
getFreqAndBaseAmountcase planBaseAmount = case planBaseAmount of
  PERRIDE_BASE amount -> ("PER_RIDE" :: Text, amount)
  DAILY_BASE amount -> ("DAILY" :: Text, amount)
  WEEKLY_BASE amount -> ("WEEKLY" :: Text, amount)
  MONTHLY_BASE amount -> ("MONTHLY" :: Text, amount)
  RECHARGE_BASE amount -> ("RECHARGE" :: Text, amount)

driverFeeSplitter ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  PaymentMode ->
  Plan ->
  HighPrecMoney ->
  HighPrecMoney ->
  DriverFee ->
  Maybe (Id Mandate) ->
  Maybe HighPrecMoney ->
  SubscriptionConfig ->
  TransporterConfig ->
  UTCTime ->
  m ()
driverFeeSplitter paymentMode plan feeWithoutDiscount totalFee driverFee mandateId mbCoinAmountUsed subscriptionConfigs transporterConfig now = do
  mandate <- maybe (pure Nothing) QMD.findById mandateId
  let amountForSpiltting = if isNothing mbCoinAmountUsed then Just $ roundToHalf driverFee.currency totalFee else roundToHalf driverFee.currency <$> (mandate <&> (.maxAmount))
      coinAmountUsed = fromMaybe 0 mbCoinAmountUsed
      totalFeeWithCoinDeduction = roundToHalf driverFee.currency $ totalFee - coinAmountUsed
  vendorFees <- runInMasterDbAndRedis $ QVF.findAllByDriverFeeId driverFee.id
  splittedFeesWithRespectiveVendorFee <- splitPlatformFee feeWithoutDiscount totalFeeWithCoinDeduction plan driverFee amountForSpiltting mbCoinAmountUsed vendorFees now
  case splittedFeesWithRespectiveVendorFee of
    [] -> throwError (InternalError "No driver fee entity with non zero total fee")
    _ -> do
      let hasChildSplits = length splittedFeesWithRespectiveVendorFee > 1
      forM_ splittedFeesWithRespectiveVendorFee $ \(dfee, vfee) -> do
        if dfee.id /= driverFee.id
          then processRestFee paymentMode dfee vfee subscriptionConfigs driverFee totalFee transporterConfig
          else do
            -- Reset The Original Fee Amount & adjust the vendor fee amount by subtracting sums of child vendor fees
            resetFee dfee.id dfee.govtCharges dfee.platformFee (Just feeWithoutDiscount) dfee.amountPaidByCoin now
            -- only net out child shares when there are children; with none, the parent already holds the full vendor amount
            when hasChildSplits $ QVF.resetVendorFee dfee.merchantOperatingCityId vfee

getRescheduledTime :: (MonadFlow m) => NominalDiffTime -> m UTCTime
getRescheduledTime gap = addUTCTime gap <$> getCurrentTime

mkShardsCompletedKey :: Id MerchantOperatingCity -> ServiceNames -> UTCTime -> UTCTime -> Text
mkShardsCompletedKey merchantOpCityId serviceName startTime endTime =
  "CalcDriverFees:ShardsCompleted:" <> merchantOpCityId.getId <> ":" <> show serviceName <> ":" <> show startTime <> ":" <> show endTime

updateSerialOrderForInvoicesInWindow ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DriverFee ->
  Id MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  ServiceNames ->
  Seconds ->
  m ()
updateSerialOrderForInvoicesInWindow driverFeeId merchantOpCityId startTime endTime serviceName timeDiffFromUtc = do
  let dateStr = ADL.localDateStr startTime (secondsToNominalDiffTime timeDiffFromUtc)
      billNumberKey = mkDriverFeeBillNumberKey merchantOpCityId serviceName dateStr
  Hedis.whenWithLockRedis (billNumberGenerationLockKey billNumberKey) 60 $ do
    counter <- getDriverFeeBillNumberKey merchantOpCityId serviceName dateStr
    when (isNothing counter) $ do
      count <- listToMaybe <$> QDF.findMaxBillNumberInRangeForServiceName merchantOpCityId startTime endTime serviceName
      void $ Hedis.incrby billNumberKey (maybe 0 toInteger (count >>= (.billNumber)))
    billNumber' <- Hedis.incr billNumberKey
    Hedis.expire billNumberKey (24 * 3600)
    QDF.updateBillNumberById (Just (fromInteger billNumber')) driverFeeId

getOrGenerateDriverFeeDataBasedOnServiceName ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  ServiceNames ->
  UTCTime ->
  UTCTime ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  TransporterConfig ->
  Bool ->
  SubscriptionConfig ->
  Maybe Int ->
  m [DriverFee]
getOrGenerateDriverFeeDataBasedOnServiceName serviceName startTime endTime merchantId merchantOperatingCityId transporterConfig recalculateManualReview subsConfig shardNum = do
  now <- getCurrentTime
  let statusToCheck = if recalculateManualReview then MANUAL_REVIEW_NEEDED else ONGOING
  let enableCityBasedFeeSwitch = subsConfig.enableCityBasedFeeSwitch
  case serviceName of
    YATRI_SUBSCRIPTION -> do
      driverFeeElderSiblings <- case shardNum of
        Nothing -> QDF.findAllFeesInRangeWithStatusAndServiceName (Just merchantId) merchantOperatingCityId startTime endTime statusToCheck transporterConfig.driverFeeCalculatorBatchSize serviceName enableCityBasedFeeSwitch
        Just shard -> do
          activeDriverIds <- ADL.getNextDriverBatch ("CalculateDriverFees:" <> merchantId.getId <> ":" <> merchantOperatingCityId.getId <> ":" <> show serviceName) shard startTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) (fromMaybe 5000 transporterConfig.driverFeeCalculatorBatchSize)
          QDF.findAllFeesInRangeWithStatusAndServiceNameByDriverIds (Just merchantId) merchantOperatingCityId startTime endTime statusToCheck transporterConfig.driverFeeCalculatorBatchSize serviceName enableCityBasedFeeSwitch (Id <$> activeDriverIds)
      --- here we are only finding siblings of that particular city due to disablement of city based fee switch we need to do nub as duplicate entries can be there ----
      driverFeeRestSiblings <- QDF.findAllChildsOFDriverFee merchantOperatingCityId startTime endTime statusToCheck serviceName (map (.id) $ filter (\dfee -> dfee.hasSibling == Just True) driverFeeElderSiblings) True
      return $ filter (\dfee -> dfee.merchantOperatingCityId == merchantOperatingCityId) $ nubBy (\x y -> x.id == y.id) $ driverFeeElderSiblings <> driverFeeRestSiblings
    YATRI_RENTAL -> generateDriverFee now enableCityBasedFeeSwitch
    DASHCAM_RENTAL _ -> generateDriverFee now enableCityBasedFeeSwitch
    PREPAID_SUBSCRIPTION -> pure []
  where
    generateDriverFee now enableCityBasedFeeSwitch = do
      when (startTime >= endTime) $ throwError (InternalError "Invalid time range for driver fee calculation")
      let mbStartTime = Just startTime
          mbEndTime = Just endTime
      mbtoCreateDriverFeeForService <- toCreateDriverFeeForService serviceName merchantOperatingCityId
      if fromMaybe True mbtoCreateDriverFeeForService
        then do
          driverEligibleForRentals <- case shardNum of
            Nothing -> findAllDriversEligibleForService serviceName merchantId merchantOperatingCityId endTime (fromMaybe 0 transporterConfig.driverFeeCalculatorBatchSize)
            Just shard -> do
              activeDriverIds <- ADL.getNextDriverBatch ("CalculateDriverFeesRental:" <> merchantId.getId <> ":" <> merchantOperatingCityId.getId <> ":" <> show serviceName) shard startTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) (fromMaybe 5000 transporterConfig.driverFeeCalculatorBatchSize)
              findAllDriversEligibleForServiceByDriverIds serviceName merchantId merchantOperatingCityId endTime (fromMaybe 0 transporterConfig.driverFeeCalculatorBatchSize) (Id <$> activeDriverIds)
          driverFees <-
            mapMaybeM
              ( \dPlan -> do
                  mbExistingDFee <- QDF.findFeeByDriverIdAndServiceNameInRange (cast dPlan.driverId) serviceName startTime endTime
                  if isNothing mbExistingDFee
                    then do
                      currency <- SMerchant.getCurrencyByMerchantOpCity merchantOperatingCityId
                      driverFee <- mkDriverFee serviceName now mbStartTime mbEndTime merchantId dPlan.driverId Nothing Nothing 0 0.0 0.0 0.0 currency transporterConfig Nothing False Nothing (Just subsConfig)
                      updateLastBillGeneratedAt (cast dPlan.driverId) serviceName endTime
                      QDF.create driverFee
                      return $ Just driverFee
                    else do
                      updateLastBillGeneratedAt (cast dPlan.driverId) serviceName endTime
                      return Nothing
              )
              driverEligibleForRentals
          return $ maybe driverFees (\limit -> take limit driverFees) transporterConfig.driverFeeCalculatorBatchSize
        else case shardNum of
          Nothing -> QDF.findAllFeesInRangeWithStatusAndServiceName (Just merchantId) merchantOperatingCityId startTime endTime ONGOING transporterConfig.driverFeeCalculatorBatchSize serviceName enableCityBasedFeeSwitch
          Just shard -> do
            activeDriverIds <- ADL.getNextDriverBatch ("CalculateDriverFees:" <> merchantId.getId <> ":" <> merchantOperatingCityId.getId <> ":" <> show serviceName) shard startTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) (fromMaybe 5000 transporterConfig.driverFeeCalculatorBatchSize)
            QDF.findAllFeesInRangeWithStatusAndServiceNameByDriverIds (Just merchantId) merchantOperatingCityId startTime endTime ONGOING transporterConfig.driverFeeCalculatorBatchSize serviceName enableCityBasedFeeSwitch (Id <$> activeDriverIds)

mkInvoiceAgainstDriverFee ::
  ( MonadFlow m
  ) =>
  DriverFee ->
  (Bool, Bool) ->
  m INV.Invoice
mkInvoiceAgainstDriverFee driverFee (isCoinCleared, isAutoPay) = do
  invoiceId <- generateGUID
  shortId <- generateShortId
  now <- getCurrentTime
  return $
    INV.Invoice
      { id = Id invoiceId,
        invoiceShortId = shortId.getShortId,
        driverFeeId = driverFee.id,
        invoiceStatus = if isCoinCleared then INV.CLEARED_BY_YATRI_COINS else INV.ACTIVE_INVOICE,
        paymentMode = if isCoinCleared && not isAutoPay then INV.MANUAL_INVOICE else INV.AUTOPAY_INVOICE,
        bankErrorCode = Nothing,
        bankErrorMessage = Nothing,
        bankErrorUpdatedAt = Nothing,
        maxMandateAmount = Nothing,
        driverId = driverFee.driverId,
        lastStatusCheckedAt = Nothing,
        serviceName = driverFee.serviceName,
        merchantId = Just driverFee.merchantId,
        merchantOperatingCityId = driverFee.merchantOperatingCityId,
        updatedAt = now,
        createdAt = now
      }

scheduleJobs ::
  (CacheFlow m r, EsqDBFlow m r, JobCreatorEnv r, HasField "schedulerType" r SchedulerType, HasField "activeDriversListKeyShards" r Int, HasField "enableDriverFeeShardedFanOut" r Bool) =>
  TransporterConfig ->
  UTCTime ->
  UTCTime ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  ServiceNames ->
  SubscriptionConfig ->
  CalculateDriverFeesJobData ->
  m ()
scheduleJobs transporterConfig startTime endTime merchantId merchantOpCityId serviceName subscriptionConfigs jobData = do
  now <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let dfNotificationTime = transporterConfig.driverAutoPayNotificationTime
  let timeDiffNormalFlow = addUTCTime dfNotificationTime endTime
  let timeDiffNormalFlowLinkSendJob = addUTCTime subscriptionConfigs.paymentLinkJobTime endTime
  let dfCalculationJobTs = if timeDiffNormalFlow > now then diffUTCTime timeDiffNormalFlow now else 5 * 60 --- 5 min
  let paymentLinkSendJobTs = if timeDiffNormalFlowLinkSendJob > now then diffUTCTime timeDiffNormalFlowLinkSendJob now else 5 * 60 --- 5 min
      scheduleChildJobs = fromMaybe True jobData.createChildJobs && not (fromMaybe False jobData.recalculateManualReview)
      scheduleNotification = scheduleChildJobs && fromMaybe scheduleChildJobs jobData.scheduleNotification
      scheduleOverlay = scheduleChildJobs && fromMaybe scheduleChildJobs jobData.scheduleOverlay
      scheduleManualPaymentLink = scheduleChildJobs && fromMaybe scheduleChildJobs jobData.scheduleManualPaymentLink
      scheduleDriverFeeCalc = scheduleChildJobs && fromMaybe scheduleChildJobs jobData.scheduleDriverFeeCalc
  shardNums <- case serviceName of
    YATRI_SUBSCRIPTION -> ADL.getShardNumsForFanOut
    _ -> pure [Nothing]
  when scheduleNotification $
    Redis.runInMasterCloudRedisCell $
      forM_ shardNums $ \shardNum ->
        createJobIn @_ @'SendPDNNotificationToDriver (Just merchantId) (Just merchantOpCityId) dfCalculationJobTs $
          SendPDNNotificationToDriverJobData
            { merchantId = merchantId,
              merchantOperatingCityId = Just merchantOpCityId,
              startTime = startTime,
              endTime = endTime,
              retryCount = Just 0,
              serviceName = Just serviceName,
              shardNum = shardNum
            }
  when (subscriptionConfigs.useOverlayService && scheduleOverlay) $
    Redis.runInMasterCloudRedisCell $
      forM_ shardNums $ \shardNum -> do
        createJobIn @_ @'SendOverlay (Just merchantId) (Just merchantOpCityId) (dfCalculationJobTs + 5400) $
          SendOverlayJobData
            { merchantId = merchantId,
              rescheduleInterval = Nothing,
              overlayKey = manualInvoiceGeneratedNudgeKey,
              udf1 = Just $ show MANUAL,
              condition = InvoiceGenerated MANUAL,
              scheduledTime = TimeOfDay 0 0 0, -- won't be used as rescheduleInterval is Nothing
              freeTrialDays = transporterConfig.freeTrialDays,
              timeDiffFromUtc = transporterConfig.timeDiffFromUtc,
              driverPaymentCycleDuration = transporterConfig.driverPaymentCycleDuration,
              driverPaymentCycleStartTime = transporterConfig.driverPaymentCycleStartTime,
              driverFeeOverlaySendingTimeLimitInDays = transporterConfig.driverFeeOverlaySendingTimeLimitInDays,
              merchantOperatingCityId = Just merchantOpCityId,
              overlayBatchSize = transporterConfig.overlayBatchSize,
              serviceName = Just serviceName,
              vehicleCategory = Nothing,
              shardNum = shardNum
            }
        createJobIn @_ @'SendOverlay (Just merchantId) (Just merchantOpCityId) (dfCalculationJobTs + 5400) $
          SendOverlayJobData
            { merchantId = merchantId,
              rescheduleInterval = Nothing,
              overlayKey = autopayInvoiceGeneratedNudgeKey,
              udf1 = Just $ show AUTOPAY,
              condition = InvoiceGenerated AUTOPAY,
              scheduledTime = TimeOfDay 0 0 0, -- won't be used as rescheduleInterval is Nothing
              freeTrialDays = transporterConfig.freeTrialDays,
              timeDiffFromUtc = transporterConfig.timeDiffFromUtc,
              driverPaymentCycleDuration = transporterConfig.driverPaymentCycleDuration,
              driverPaymentCycleStartTime = transporterConfig.driverPaymentCycleStartTime,
              merchantOperatingCityId = Just merchantOpCityId,
              driverFeeOverlaySendingTimeLimitInDays = transporterConfig.driverFeeOverlaySendingTimeLimitInDays,
              overlayBatchSize = transporterConfig.overlayBatchSize,
              serviceName = Just serviceName,
              vehicleCategory = Nothing,
              shardNum = shardNum
            }
  when (subscriptionConfigs.allowManualPaymentLinks && scheduleManualPaymentLink) $
    Redis.runInMasterCloudRedisCell $
      forM_ shardNums $ \shardNum ->
        createJobIn @_ @'SendManualPaymentLink (Just merchantId) (Just merchantOpCityId) paymentLinkSendJobTs $
          SendManualPaymentLinkJobData
            { merchantId = merchantId,
              merchantOperatingCityId = merchantOpCityId,
              serviceName = serviceName,
              startTime = startTime,
              endTime = endTime,
              channel = subscriptionConfigs.paymentLinkChannel,
              shardNum = shardNum
            }
  when (subscriptionConfigs.allowDriverFeeCalcSchedule && scheduleDriverFeeCalc) $ do
    let potentialStart = addUTCTime transporterConfig.driverPaymentCycleStartTime (UTCTime (utctDay endTime) (secondsToDiffTime 0))
        startTime' = if now >= potentialStart then potentialStart else addUTCTime (-1 * transporterConfig.driverPaymentCycleDuration) potentialStart
        endTime' = addUTCTime transporterConfig.driverPaymentCycleDuration startTime'
    case transporterConfig.driverFeeCalculationTime of
      Nothing -> pure ()
      Just dfCalcTime ->
        Redis.runInMasterCloudRedisCell $ do
          isDfCaclculationJobScheduled <- getDriverFeeCalcJobCache startTime' endTime' merchantOpCityId serviceName
          let dfCalculationJobTs' = diffUTCTime (addUTCTime dfCalcTime endTime') now
          case isDfCaclculationJobScheduled of
            ----- marker ---
            Nothing -> do
              forM_ shardNums $ \shardNum ->
                createJobIn @_ @'CalculateDriverFees (Just merchantId) (Just merchantOpCityId) dfCalculationJobTs' $
                  CalculateDriverFeesJobData
                    { merchantId = merchantId,
                      merchantOperatingCityId = Just merchantOpCityId,
                      startTime = startTime',
                      serviceName = Just serviceName,
                      endTime = endTime',
                      scheduleNotification = Just True,
                      scheduleOverlay = Just True,
                      scheduleManualPaymentLink = Just True,
                      scheduleDriverFeeCalc = Just True,
                      recalculateManualReview = Nothing,
                      createChildJobs = Just True,
                      shardNum = shardNum
                    }
              setDriverFeeCalcJobCache startTime endTime' merchantOpCityId serviceName dfCalculationJobTs
              setCreateDriverFeeForServiceInSchedulerKey serviceName merchantOpCityId True
            _ -> pure ()

calcFinalOrderAmounts ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasKafkaProducer r
  ) =>
  Id Merchant ->
  TransporterConfig ->
  Person ->
  Plan ->
  UTCTime ->
  Int ->
  Text ->
  HighPrecMoney ->
  DriverFee ->
  HighPrecMoney ->
  DPlan.WaiveOffMode ->
  Maybe UTCTime ->
  Maybe Bool ->
  m (HighPrecMoney, HighPrecMoney, Maybe Text, Maybe Text)
calcFinalOrderAmounts merchantId transporterConfig driver plan mandateSetupDate numRidesForPlanCharges planBaseFrequcency baseAmount driverFee waiveOffPercentage waiveOffMode waiveOffValidTill isMemberEligibleForOffers =
  case (planBaseFrequcency, plan.basedOnEntity) of
    -- Both ride-based branches prefer the charge accrued per ride (basePlanAccrual in
    -- EndRide.Internal), which is split by plan frequency and so survives a mid-window plan switch.
    -- Deriving it here from numRidesForPlanCharges alone cannot: this picks one branch for the
    -- whole row using the plan the row currently points at, and planSwitchGeneric rewrites that
    -- plan retroactively for the entire ongoing window -- so a day split across Daily Per Ride and
    -- Daily Unlimited gets billed wholly at whichever plan the driver happened to end on.
    -- Rows written before the accrual columns existed (or non-ride DriverFees like cancellation
    -- penalties) have both perRideBaseAmount/dailyBaseAmount at Nothing (NULL) and fall back to
    -- the pre-existing formula. A *new* row can legitimately accrue to exactly 0 (e.g. still
    -- within plan.freeRideCount) -- that's Just 0, written unconditionally by
    -- Storage.Queries.DriverFeeExtra.updateFee -- and must be trusted as "nothing owed yet", not
    -- misread as "not recorded, recompute from scratch". Checking isJust rather than > 0 is what
    -- tells the two apart.
    ("PER_RIDE", RIDE) -> do
      let isAccrualRecorded = isJust driverFee.perRideBaseAmount || isJust driverFee.dailyBaseAmount
          accrued = fromMaybe 0 driverFee.perRideBaseAmount + fromMaybe 0 driverFee.dailyBaseAmount
          feeWithoutDiscount =
            if isAccrualRecorded
              then accrued
              else max 0 (min plan.maxAmount (baseAmount * HighPrecMoney (toRational numRidesForPlanCharges)))
      getFinalOrderAmount feeWithoutDiscount merchantId transporterConfig driver plan mandateSetupDate numRidesForPlanCharges driverFee waiveOffPercentage waiveOffMode waiveOffValidTill isMemberEligibleForOffers
    ("DAILY", RIDE) -> do
      let isAccrualRecorded = isJust driverFee.perRideBaseAmount || isJust driverFee.dailyBaseAmount
          accrued = fromMaybe 0 driverFee.perRideBaseAmount + fromMaybe 0 driverFee.dailyBaseAmount
          feeWithoutDiscount =
            if isAccrualRecorded
              then accrued
              else if numRidesForPlanCharges > 0 then baseAmount else 0
      getFinalOrderAmount feeWithoutDiscount merchantId transporterConfig driver plan mandateSetupDate numRidesForPlanCharges driverFee waiveOffPercentage waiveOffMode waiveOffValidTill isMemberEligibleForOffers
    ("DAILY", NONE) -> do
      let feeWithoutDiscount = baseAmount
      getFinalOrderAmount feeWithoutDiscount merchantId transporterConfig driver plan mandateSetupDate numRidesForPlanCharges driverFee waiveOffPercentage waiveOffMode waiveOffValidTill isMemberEligibleForOffers
    _ -> return (0.0, 0.0, Nothing, Nothing)

manualInvoiceGeneratedNudgeKey :: Text
manualInvoiceGeneratedNudgeKey = "INVOICE_GENERATED_MANUAL"

autopayInvoiceGeneratedNudgeKey :: Text
autopayInvoiceGeneratedNudgeKey = "INVOICE_GENERATED_AUTOPAY"

sendManualPaymentLink ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    EsqDBReplicaFlow m r,
    HasShortDurationRetryCfg r c,
    HasField "maxShards" r Int,
    HasField "activeDriversListKeyShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "smsCfg" r SmsConfig,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasKafkaProducer r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  Job 'SendManualPaymentLink ->
  m ExecutionResult
sendManualPaymentLink Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      merchantId = jobData.merchantId
      opCityId = jobData.merchantOperatingCityId
      endTime = jobData.endTime
      serviceName = jobData.serviceName
  now <- getCurrentTime
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = opCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound opCityId.getId)
  subscriptionConfigs <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName opCityId Nothing serviceName >>= fromMaybeM (InternalError $ "No subscription config found" <> show serviceName)
  walletSubscriptionCity <- isDriverWalletSubscriptionCity transporterConfig
  -- Validate that the time difference since endTime does not exceed the max delay threshold
  let nowLocalTime = addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) now
      timeDiffSinceEndTime = diffUTCTime nowLocalTime endTime
  case subscriptionConfigs.sendManualPaymentLinkJobMaxDelay of
    _
      | walletSubscriptionCity && serviceName == YATRI_SUBSCRIPTION ->
        -- Wallet cities have no dues to collect by link: the fee comes from the wallet, and a
        -- pending Autopay recharge must never be turned into a manual payment link.
        return Complete
    Just maxDelay
      | timeDiffSinceEndTime > maxDelay ->
        return $ Terminate $ "Job scheduled too late. Time since endTime: " <> show (timeDiffSinceEndTime / 3600) <> " hours, Maximum allowed delay: " <> show (maxDelay / 3600) <> " hours. Marking as Failed."
    _ -> do
      let deepLinkExpiry = subscriptionConfigs.deepLinkExpiryTimeInMinutes
      driverPlansToProccess <- case jobData.shardNum of
        Nothing -> findAllDriversToSendManualPaymentLinkWithLimit serviceName merchantId opCityId endTime subscriptionConfigs.genericBatchSizeForJobs
        Just shard -> do
          activeDriverIds <- ADL.getNextDriverBatch ("SendManualPaymentLink:" <> merchantId.getId <> ":" <> opCityId.getId <> ":" <> show serviceName) shard jobData.startTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) subscriptionConfigs.genericBatchSizeForJobs
          findAllDriversToSendManualPaymentLinkWithLimitByDriverIds serviceName merchantId opCityId endTime subscriptionConfigs.genericBatchSizeForJobs (Id <$> activeDriverIds)
      if null driverPlansToProccess
        then return Complete
        else do
          processAndSendManualPaymentLink driverPlansToProccess subscriptionConfigs merchantId opCityId serviceName deepLinkExpiry endTime now
          ReSchedule <$> getRescheduledTime subscriptionConfigs.genericJobRescheduleTime

processAndSendManualPaymentLink ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r, HasField "smsCfg" r SmsConfig, HasKafkaProducer r, HasFlowEnv m r '["nwAddress" ::: BaseUrl], Finance.HasActorInfo m r) =>
  [DPlan.DriverPlan] ->
  SubscriptionConfig ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  ServiceNames ->
  Maybe Int ->
  UTCTime ->
  UTCTime ->
  m ()
processAndSendManualPaymentLink driverPlansToProccess subscriptionConfigs merchantId opCityId serviceName mbDeepLinkExpiry endTime now = do
  forM_ driverPlansToProccess $ \driverPlanForManualCharge -> do
    let driverId = driverPlanForManualCharge.driverId
    -- Rate limiting check: max subscriptionConfigs.maxRetryCount messages per driver within configured expiry window
    let rateLimitKey = mkPaymentLinkRateLimitKey driverId
        expirySeconds = maybe 21600 (getSeconds . nominalDiffTimeToSeconds) subscriptionConfigs.manualPaymentLinkRateLimitExpirySeconds
    currentCount <- incrWithExpiry rateLimitKey expirySeconds
    let withinRateLimit = currentCount <= fromIntegral subscriptionConfigs.maxRetryCount
    unless withinRateLimit $ logError $ "Rate limit exceeded for driver: " <> driverId.getId <> " (count: " <> show currentCount <> "). Skipping payment link send."
    when withinRateLimit $ do
      getPendingAndOverDueDriverFees <- QDF.findAllByStatusAndDriverIdWithServiceName driverId [PAYMENT_OVERDUE, PAYMENT_PENDING] Nothing serviceName
      updateStatusByIds PAYMENT_OVERDUE (map (.id) $ filter ((== PAYMENT_PENDING) . (.status)) getPendingAndOverDueDriverFees) now
      let allowDeepLink = subscriptionConfigs.sendDeepLink
      let mbDeepLinkData = if allowDeepLink then Just $ SPayment.DeepLinkData {sendDeepLink = Just True, expiryTimeInMinutes = mbDeepLinkExpiry} else Nothing --Nothing
      if not $ null getPendingAndOverDueDriverFees
        then do
          resp' <- withTryCatch "clearDriverDues:processAndSendManualPaymentLink" $ DDriver.clearDriverDues (driverId, merchantId, opCityId) serviceName Nothing mbDeepLinkData
          errorCatchAndHandle
            driverId
            resp'
            subscriptionConfigs
            endTime
            now
            ( \resp -> do
                let mbPaymentLink = resp.orderResp.payment_links
                    payload = resp.orderResp.sdk_payload.payload
                    mbAmount = readMaybe (T.unpack payload.amount) :: Maybe HighPrecMoney
                whatsAppResp <- withTryCatch "sendLinkTroughChannelProvided:processAndSendManualPaymentLink" $ SPayment.sendLinkTroughChannelProvided mbPaymentLink driverId mbAmount (Just subscriptionConfigs.paymentLinkChannel) allowDeepLink WHATSAPP_SEND_MANUAL_PAYMENT_LINK
                errorCatchAndHandle driverId whatsAppResp subscriptionConfigs endTime now (\_ -> QDPlan.updateLastPaymentLinkSentAtDateByDriverIdAndServiceName (Just endTime) driverId serviceName)
            )
        else do
          QDPlan.updateLastPaymentLinkSentAtDateByDriverIdAndServiceName (Just endTime) driverId serviceName

errorCatchAndHandle ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r, HasField "smsCfg" r SmsConfig) =>
  Id Driver ->
  Either SomeException a ->
  SubscriptionConfig ->
  UTCTime ->
  UTCTime ->
  (a -> m ()) ->
  m ()
errorCatchAndHandle driverId resp' subscriptionConfig endTime _ function = do
  case resp' of
    Left _ -> do
      let expirySeconds = maybe 21600 (getSeconds . nominalDiffTimeToSeconds) subscriptionConfig.manualPaymentLinkRateLimitExpirySeconds
      eligibleForRetryInNextBatch <- isEligibleForRetryInNextBatch (mkManualLinkErrorTrackingByDriverIdKey driverId) subscriptionConfig.maxRetryCount expirySeconds
      if eligibleForRetryInNextBatch
        then return ()
        else QDPlan.updateLastPaymentLinkSentAtDateByDriverIdAndServiceName (Just endTime) driverId subscriptionConfig.serviceName
    Right resp -> function resp

-- | Increment a Redis key and ensure it has an expiry set
-- Checks TTL after increment and sets expiry if missing (TTL = -1)
-- This prevents keys from persisting indefinitely if process crashes between INCR and EXPIRE
incrWithExpiry :: (MonadFlow m, CacheFlow m r) => Text -> Int -> m Integer
incrWithExpiry key expirySeconds = do
  count <- Hedis.incr key
  ttl <- Hedis.ttl key
  when (ttl == -1) $ Hedis.expire key expirySeconds
  return count

isEligibleForRetryInNextBatch :: (MonadFlow m, CacheFlow m r) => Text -> Int -> Int -> m Bool
isEligibleForRetryInNextBatch key maxCount expirySeconds = do
  count <- incrWithExpiry key expirySeconds
  return $ count <= fromIntegral maxCount

mkManualLinkErrorTrackingByDriverIdKey :: Id Driver -> Text
mkManualLinkErrorTrackingByDriverIdKey driverId = "ErrorRetryCountFor:DriverId:" <> driverId.getId

mkPaymentLinkRateLimitKey :: Id Driver -> Text
mkPaymentLinkRateLimitKey driverId = "SendPaymentLink:RateLimit:DriverId:" <> driverId.getId

getsetManualLinkErrorTrackingKey :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> m (Maybe Int)
getsetManualLinkErrorTrackingKey driverId = Hedis.get (mkManualLinkErrorTrackingByDriverIdKey driverId)

-- Old pods store a Bool here. Keep this key boolean so a pod from either version can read it.
cancellationVendorFeeGuardKey :: Id DriverFee -> Text
cancellationVendorFeeGuardKey driverFeeId = "VendorFee:CancellationApplied:" <> driverFeeId.getId

-- Pre-penalty vendor amount. Separate from the boolean key so a rolling deploy never decodes Bool as money.
cancellationVendorFeeBaseKey :: Id DriverFee -> Text
cancellationVendorFeeBaseKey driverFeeId = "VendorFee:CancellationBase:" <> driverFeeId.getId

makeVendorFeeForCancellationPenalty ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) =>
  DriverFee ->
  SubscriptionConfig ->
  TransporterConfig ->
  m ()
makeVendorFeeForCancellationPenalty driverFee subscriptionConfig transporterConfig = when (fromMaybe False subscriptionConfig.isVendorSplitEnabled && isJust transporterConfig.cancellationFeeVendor && fromMaybe 0 driverFee.cancellationPenaltyAmount > 0) $ do
  let vendorId = fromMaybe "CANCELLATION_PENALTY_VENDOR" transporterConfig.cancellationFeeVendor
      cancellationAmount = fromMaybe 0 driverFee.cancellationPenaltyAmount
      appliedKey = cancellationVendorFeeGuardKey driverFee.id
      baseKey = cancellationVendorFeeBaseKey driverFee.id
      guardTtl = 3600 * 24
  alreadyApplied <- Hedis.get appliedKey
  -- Old pods set this Bool after an additive write. Skip so a new pod does not add the penalty again.
  unless (alreadyApplied == Just True) $ do
    mbBase <- Hedis.get baseKey
    -- Read the current vendor fee only when the base is not stored yet. A retry uses the stored base.
    (base, mbExisting) <- case (mbBase :: Maybe HighPrecMoney) of
      Just b -> (b,) <$> runInMasterDbAndRedis (QVF.findByVendorAndDriverFeeId vendorId driverFee.id)
      Nothing -> do
        mbExisting <- runInMasterDbAndRedis $ QVF.findByVendorAndDriverFeeId vendorId driverFee.id
        let b = SPayment.roundToTwoDecimalPlaces (maybe 0 (.amount) mbExisting)
        Hedis.setExp baseKey b guardTtl
        pure (b, mbExisting)
    let targetAmount = SPayment.roundToTwoDecimalPlaces (base + cancellationAmount)
    case mbExisting of
      Just _ -> QVF.updateAmount driverFee.id vendorId targetAmount
      Nothing ->
        QVF.create
          DVF.VendorFee
            { driverFeeId = driverFee.id,
              vendorId = vendorId,
              amount = targetAmount,
              createdAt = driverFee.createdAt,
              updatedAt = driverFee.updatedAt
            }
    -- Set after the write. A crash before this still retries from the stored base, so the amount is not added twice.
    Hedis.setExp appliedKey True guardTtl

updateCancellationPenaltyAccumulationFees :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasKafkaProducer r) => ServiceNames -> TransporterConfig -> Id Merchant -> Id MerchantOperatingCity -> m ()
updateCancellationPenaltyAccumulationFees serviceName transporterConfig merchantId merchantOperatingCityId = do
  now <- getCurrentTime
  QDF.moveCancellationPenaltiesToIndisputeWindow serviceName merchantId merchantOperatingCityId
  let disputeWindowSeconds = secondsToNominalDiffTime $ fromMaybe (Seconds 172800) transporterConfig.cancellationFeeDisputeWindow
  disputePenalties <- QDF.findAllCancellationPenaltiesInDisputeWindow serviceName merchantId merchantOperatingCityId
  forM_ disputePenalties $ \penalty -> do
    let disputeEndTime = addUTCTime disputeWindowSeconds penalty.endTime
    when (now >= disputeEndTime) $ do
      let penaltyAmount = fromMaybe 0.0 penalty.cancellationPenaltyAmount
          amountWithGst = penaltyAmount * 1.18
      QDF.moveCancellationPenaltyToPaymentPending penalty.id amountWithGst
  logInfo $ "updateCancellationPenaltyAccumulationFees: Processed cancellation penalty status changes for service: " <> show serviceName <> " merchant: " <> merchantId.getId <> " operatingCity: " <> merchantOperatingCityId.getId

recomputeVendorFeesForPlan ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DriverFee ->
  Plan ->
  Id MerchantOperatingCity ->
  m ()
recomputeVendorFeesForPlan driverFeeId plan cityId = do
  planSplits <- CQVSD.findAllByCityAndPlan cityId plan.id
  unless (null planSplits) $ do
    now <- getCurrentTime
    QVF.deleteAllByDriverFeeId driverFeeId
    -- rows are recreated here, so clear both guards to let makeVendorFeeForCancellationPenalty re-apply the cancellation
    Hedis.del (cancellationVendorFeeGuardKey driverFeeId)
    Hedis.del (cancellationVendorFeeBaseKey driverFeeId)
    forM_ planSplits $ \vsd -> do
      let amount = maybe (HighPrecMoney (toRational vsd.splitValue)) (min (HighPrecMoney (toRational vsd.splitValue))) vsd.maxVendorFeeAmount
      QVF.create
        DVF.VendorFee
          { amount = SPayment.roundToTwoDecimalPlaces amount,
            driverFeeId = driverFeeId,
            vendorId = vsd.vendorId,
            createdAt = now,
            updatedAt = now
          }
