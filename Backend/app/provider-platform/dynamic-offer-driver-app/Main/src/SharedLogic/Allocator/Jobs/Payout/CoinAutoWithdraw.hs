{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.Payout.CoinAutoWithdraw where

import qualified Domain.Action.UI.DriverCoin as DCoin
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PayoutConfig as DPC
import qualified Domain.Types.PurchaseHistory as DPH
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.DriverCoins.Coins as Coins
import qualified Lib.Finance.Core.Types as Finance
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobInWithCheck)
import SharedLogic.Allocator
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.PayoutConfig as CQPC
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformationExtra as QDIE
import qualified Storage.Queries.Vehicle as QVeh

coinAutoWithdrawJobHandler ::
  ( EncFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Job 'CoinAutoWithdraw ->
  m ExecutionResult
coinAutoWithdrawJobHandler Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      merchantId = jobData.merchantId
      merchantOpCityId = jobData.merchantOperatingCityId
      lastDriverId = jobData.lastDriverId
      toScheduleNext = jobData.toScheduleNext
  payoutConfigList <-
    getConfig
      (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, isPayoutEnabled = Nothing})
      (Just (CQPC.findAllByMerchantOpCityId merchantOpCityId Nothing))
  let autoCfgs = filter (\pc -> pc.coinAutoWithdrawEnabled == Just True) payoutConfigList
  case autoCfgs of
    [] -> do
      logInfo $ "CoinAutoWithdraw: no vehicleCategory with coinAutoWithdrawEnabled for city " <> merchantOpCityId.getId
      return Complete
    (headCfg : _) -> do
      transporterConfig <-
        getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
          >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      if not transporterConfig.coinFeature
        then do
          logInfo $ "CoinAutoWithdraw: coinFeature off for city " <> merchantOpCityId.getId
          when toScheduleNext $ scheduleNextDay headCfg merchantId merchantOpCityId
          return Complete
        else runBatch autoCfgs headCfg transporterConfig merchantId merchantOpCityId lastDriverId toScheduleNext

runBatch ::
  ( EncFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text]
  ) =>
  [DPC.PayoutConfig] ->
  DPC.PayoutConfig ->
  DTC.TransporterConfig ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Bool ->
  m ExecutionResult
runBatch autoCfgs headCfg transporterConfig merchantId merchantOpCityId lastDriverId toScheduleNext = do
  let batchDrivers = headCfg.batchLimit
  drivers <- QDIE.findEligibleForScheduledPayout merchantOpCityId batchDrivers (Id <$> lastDriverId) True
  logDebug $ "CoinAutoWithdraw: fetched " <> show (length drivers) <> " drivers for city " <> merchantOpCityId.getId
  for_ drivers $ \driverInfo ->
    fork ("coin-auto-withdraw driverId:" <> driverInfo.driverId.getId) $
      processDriver autoCfgs transporterConfig merchantId merchantOpCityId driverInfo
  if length drivers >= batchDrivers
    then do
      let nextLast = (.driverId.getId) <$> listToMaybe (reverse drivers)
      enqueueContinuation nextLast merchantId merchantOpCityId toScheduleNext
      return Complete
    else do
      when toScheduleNext $ scheduleNextDay headCfg merchantId merchantOpCityId
      return Complete

processDriver ::
  ( EncFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text]
  ) =>
  [DPC.PayoutConfig] ->
  DTC.TransporterConfig ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DI.DriverInformation ->
  m ()
processDriver autoCfgs transporterConfig merchantId merchantOpCityId driverInfo = do
  let driverId = driverInfo.driverId
      lockKey = "ConvertCoinToCash:DriverId:" <> driverId.getId
  mbVehicle <- QVeh.findById driverId
  let vehCategory = fromMaybe DVC.AUTO_CATEGORY ((.category) =<< mbVehicle)
      mbCategoryCfg = find (\pc -> pc.vehicleCategory == vehCategory && pc.coinAutoWithdrawEnabled == Just True) autoCfgs
  case mbCategoryCfg of
    Nothing -> pure ()
    Just categoryCfg -> Redis.whenWithLockRedis lockKey 120 $ do
      coinBalance <- Coins.getCoinsByDriverId driverId transporterConfig.timeDiffFromUtc
      let step = transporterConfig.stepFunctionToConvertCoins
          conversionRate = transporterConfig.coinConversionRate
          minCoinsFromMoney = case (categoryCfg.coinRedemptionMinimumLimit, conversionRate > 0) of
            (Just m, True) -> Just (ceiling (m / conversionRate) :: Int)
            _ -> Nothing
          minCoins = fromMaybe step minCoinsFromMoney
      when (step > 0 && coinBalance >= minCoins) $ do
        let withdrawable = (coinBalance `div` step) * step
        when (withdrawable >= minCoins) $ do
          let req = DCoin.ConvertCoinToCashReq {coins = withdrawable, coinRedemptionType = Just DPH.DirectPayout}
          result <- try @_ @SomeException $ DCoin.handler (driverId, merchantId, merchantOpCityId) req
          case result of
            Right _ -> logInfo $ "CoinAutoWithdraw: withdrew " <> show withdrawable <> " coins for driverId: " <> driverId.getId
            Left err -> logError $ "CoinAutoWithdraw: failed for driverId: " <> driverId.getId <> " | error: " <> show err

enqueueContinuation ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Maybe Text ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  m ()
enqueueContinuation nextLast merchantId merchantOpCityId toScheduleNext = do
  now <- getCurrentTime
  let gap = 60 :: NominalDiffTime
  Redis.runInMasterCloudRedisCell $
    createJobInWithCheck @_ @'CoinAutoWithdraw
      (Just merchantId)
      (Just merchantOpCityId)
      gap
      (addUTCTime gap now)
      (addUTCTime (gap + 300) now)
      "CoinAutoWithdraw"
      (Just 1)
      $ CoinAutoWithdrawJobData
        { merchantId = merchantId,
          merchantOperatingCityId = merchantOpCityId,
          toScheduleNext = toScheduleNext,
          lastDriverId = nextLast
        }

scheduleNextDay ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  DPC.PayoutConfig ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m ()
scheduleNextDay payoutCfg merchantId merchantOpCityId = do
  now <- getCurrentTime
  let gap = payoutCfg.timeDiff
  logDebug $ "CoinAutoWithdraw: rescheduling in " <> show gap
  Redis.runInMasterCloudRedisCell $
    createJobInWithCheck @_ @'CoinAutoWithdraw
      (Just merchantId)
      (Just merchantOpCityId)
      gap
      (addUTCTime gap now)
      (addUTCTime (gap + 3600) now)
      "CoinAutoWithdraw"
      (Just 1)
      $ CoinAutoWithdrawJobData
        { merchantId = merchantId,
          merchantOperatingCityId = merchantOpCityId,
          toScheduleNext = True,
          lastDriverId = Nothing
        }
