{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Management.DriverCoins
  ( postDriverCoinsBulkUploadCoins,
    postDriverCoinsBulkUploadCoinsV2,
    getDriverCoinsCoinHistory,
    postDriverCoinsBlacklistedEventsUpdate,
  )
where

import qualified "this" API.Types.ProviderPlatform.Management.DriverCoins as Common
import Data.Coerce (coerce)
import qualified Data.Map.Strict as Map
import Data.Time (UTCTime (UTCTime, utctDay))
import qualified Domain.Types.Coins.CoinHistory as DTCC
import qualified Domain.Types.Coins.CoinsConfig as DTCoinsConfig
import qualified Domain.Types.DriverStats as DDS
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as SP
import Domain.Types.PurchaseHistory as PurchaseHistory
import Domain.Types.Ride as Ride
import Domain.Types.TransporterConfig
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleVariant as VecVarient
import Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Beam.Functions as B
import Kernel.Storage.Clickhouse.Config
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.DriverCoins.Coins as Coins
import Lib.DriverCoins.Types
import qualified Lib.Finance.Core.Types as Finance
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.Merchant as SMerchant
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.Queries.Coins.CoinHistory as CHistory
import qualified Storage.Queries.Coins.CoinsConfig as SQCC
import qualified Storage.Queries.DriverStats as QDriverStats
import Storage.Queries.Person as Person
import Storage.Queries.PurchaseHistory as PHistory
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.Vehicle as QVeh
import Tools.Error

postDriverCoinsBulkUploadCoins :: ShortId DM.Merchant -> Context.City -> Common.BulkUploadCoinsReq -> Flow Common.BulkUploadCoinRes
postDriverCoinsBulkUploadCoins merchantShortId opCity Common.BulkUploadCoinsReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  unless (transporterConfig.coinFeature) $
    throwError $ CoinServiceUnavailable merchant.id.getId
  updateCoinResults <- mapM (\Common.DriverIdListWithCoins {..} -> bulkUpdateByDriverId merchant.id merchantOpCityId (Id driverId :: Id SP.Person) BulkUploadFunction coins bulkUploadTitle expirationTime transporterConfig Nothing) driverIdListWithCoins
  let successCount = length $ filter isNothing updateCoinResults
      failedItems = catMaybes updateCoinResults
      failedCount = length failedItems
  pure $ Common.BulkUploadCoinRes {success = successCount, failed = failedCount, failedItems = failedItems}

bulkUpdateByDriverId ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r,
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id SP.Person ->
  DriverCoinsFunctionType ->
  Int ->
  Common.Translations ->
  Maybe Int ->
  TransporterConfig ->
  Maybe Text ->
  m (Maybe Common.BulkUploadFailedItem)
bulkUpdateByDriverId merchantId merchantOpCityId driverId eventFunction coinsValue bulkUploadTitle mbexpirationTime transporterConfig entityId = do
  if coinsValue < 0
    then do
      -- logError $ "Coins value cannot be negative in bulk upload for driverId: " <> show driverId <> " coin value: " <> show coinsValue
      pure $ Just $ Common.BulkUploadFailedItem {driverId = driverId.getId, errorMessage = "Coins value cannot be negative"}
    else do
      now <- getCurrentTime
      uuid <- generateGUIDText
      -- Same gate as updateEventAndGetCoinsvalueWithoutNotification: recovery awards on a
      -- negative balance must not expire, or the driver falls back into the same debt.
      currentBalance <- Coins.getCoinsByDriverId driverId transporterConfig.timeDiffFromUtc
      let expiryTime =
            if currentBalance < 0
              then Nothing
              else fmap (\expirationTime -> UTCTime (utctDay $ addUTCTime (fromIntegral expirationTime) now) 0) mbexpirationTime
          status_ = if coinsValue > 0 then Remaining else Used
      driverExists <- Person.findById driverId
      if isNothing driverExists
        then do
          pure $ Just $ Common.BulkUploadFailedItem {driverId = driverId.getId, errorMessage = "Driver not found"}
        else do
          QVeh.findById driverId >>= \case
            Just vehicle -> do
              Coins.updateDriverCoins driverId coinsValue transporterConfig.timeDiffFromUtc
              let driverCoinEvent =
                    DTCC.CoinHistory
                      { id = Id uuid,
                        driverId = driverId.getId,
                        merchantId = merchantId.getId,
                        merchantOptCityId = merchantOpCityId.getId,
                        eventFunction = eventFunction,
                        displayName = Just bulkUploadTitle.en,
                        coins = coinsValue,
                        status = status_,
                        createdAt = now,
                        updatedAt = now,
                        expirationAt = expiryTime,
                        coinsUsed = 0,
                        bulkUploadTitle = Just bulkUploadTitle,
                        entityId = entityId,
                        vehicleCategory = Just $ VecVarient.castVehicleVariantToVehicleCategory vehicle.variant,
                        serviceTierType = Nothing
                      }
              CHistory.updateCoinEvent driverCoinEvent
              Coins.sendCoinsNotification merchantOpCityId driverId coinsValue eventFunction
              pure Nothing
            Nothing -> pure $ Just $ Common.BulkUploadFailedItem {driverId = driverId.getId, errorMessage = "Vehicle not found for driverId: " <> driverId.getId}

postDriverCoinsBulkUploadCoinsV2 :: ShortId DM.Merchant -> Context.City -> Common.BulkUploadCoinsReqV2 -> Flow Common.BulkUploadCoinRes
postDriverCoinsBulkUploadCoinsV2 merchantShortId opCity Common.BulkUploadCoinsReqV2 {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.getMerchantOpCity merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  unless (transporterConfig.coinFeature) $
    throwError $ CoinServiceUnavailable merchant.id.getId
  SMerchant.checkCurrencies merchantOpCity.currency $ driverIdListWithCoins <&> (.amountWithCurrency)
  updateCoinResults <- mapM (\Common.DriverIdListWithAmount {..} -> bulkUpdateByDriverIdV2 merchant.id merchantOpCity.id (Id driverId :: Id SP.Person) eventFunction (fromMaybe amount $ amountWithCurrency <&> (.amount)) bulkUploadTitle expirationTime transporterConfig Nothing) driverIdListWithCoins
  let successCount = length $ filter isNothing updateCoinResults
      failedItems = catMaybes updateCoinResults
      failedCount = length failedItems
  pure $ Common.BulkUploadCoinRes {success = successCount, failed = failedCount, failedItems = failedItems}

bulkUpdateByDriverIdV2 ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r,
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id SP.Person ->
  DriverCoinsFunctionType ->
  HighPrecMoney ->
  Common.Translations ->
  Maybe Int ->
  TransporterConfig ->
  Maybe Text ->
  m (Maybe Common.BulkUploadFailedItem)
bulkUpdateByDriverIdV2 merchantId merchantOpCityId driverId eventFunction amount bulkUploadTitle mbexpirationTime transporterConfig entityId = do
  case eventFunction of
    BulkUploadFunctionV2 _ -> do
      let coinsValue_ = amount.getHighPrecMoney / transporterConfig.coinConversionRate.getHighPrecMoney
          coinsValue = round coinsValue_
      now <- getCurrentTime
      uuid <- generateGUIDText
      -- Same gate as updateEventAndGetCoinsvalueWithoutNotification: recovery awards on a
      -- negative balance must not expire, or the driver falls back into the same debt.
      currentBalance <- Coins.getCoinsByDriverId driverId transporterConfig.timeDiffFromUtc
      let expiryTime =
            if currentBalance < 0
              then Nothing
              else fmap (\expirationTime -> UTCTime (utctDay $ addUTCTime (fromIntegral expirationTime) now) 0) mbexpirationTime
          status_ = if coinsValue > 0 then Remaining else Used
      driverExists <- Person.findById driverId
      if isNothing driverExists
        then do
          pure $ Just $ Common.BulkUploadFailedItem {driverId = driverId.getId, errorMessage = "Driver not found"}
        else do
          QVeh.findById driverId >>= \case
            Just vehicle -> do
              Coins.updateDriverCoins driverId coinsValue transporterConfig.timeDiffFromUtc
              let driverCoinEvent =
                    DTCC.CoinHistory
                      { id = Id uuid,
                        driverId = driverId.getId,
                        merchantId = merchantId.getId,
                        merchantOptCityId = merchantOpCityId.getId,
                        eventFunction = eventFunction,
                        displayName = Just bulkUploadTitle.en,
                        coins = coinsValue,
                        status = status_,
                        createdAt = now,
                        updatedAt = now,
                        expirationAt = expiryTime,
                        coinsUsed = 0,
                        bulkUploadTitle = Just bulkUploadTitle,
                        entityId = entityId,
                        vehicleCategory = Just $ VecVarient.castVehicleVariantToVehicleCategory vehicle.variant,
                        serviceTierType = Nothing
                      }
              CHistory.updateCoinEvent driverCoinEvent
              Coins.sendCoinsNotificationV2 merchantOpCityId driverId amount coinsValue eventFunction
              pure Nothing
            Nothing -> pure $ Just $ Common.BulkUploadFailedItem {driverId = driverId.getId, errorMessage = "Vehicle not found for driverId: " <> driverId.getId}
    otherEventFunction -> throwError $ NonBulkUploadCoinFunction $ show otherEventFunction

getDriverCoinsCoinHistory :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Integer -> Maybe Integer -> Flow Common.CoinHistoryRes
getDriverCoinsCoinHistory merchantShortId opCity reqDriverId mbLimit mbOffset = do
  let driverId = cast @Common.Driver @SP.Driver reqDriverId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  unless (transporterConfig.coinFeature) $
    throwError $ CoinServiceUnavailable merchant.id.getId
  coinBalance_ <- Coins.getCoinsByDriverId driverId transporterConfig.timeDiffFromUtc
  driver <- B.runInReplica $ Person.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let coinUsed_ = driver.usedCoins
      totalCoinsEarned_ = driver.totalEarnedCoins
      coinExpired_ = totalCoinsEarned_ - (coinBalance_ + coinUsed_)
  coinEarnSummary <- B.runInReplica $ CHistory.totalCoinEarnHistory driverId mbLimit mbOffset
  coinBurnSummary <- B.runInReplica $ PHistory.getPurchasedHistory driverId mbLimit mbOffset
  cityConfigs <- B.runInReplica $ SQCC.findAllByMerchantOptCityId merchantOpCityId
  let displayNameByEvent =
        Map.fromList $
          mapMaybe
            ( \cfg ->
                fmap (\cfgDisplayName -> (cfg.eventFunction, cfgDisplayName)) cfg.displayName
            )
            (cityConfigs :: [DTCoinsConfig.CoinsConfig])
  coinEarnHistory <- B.runInReplica $ mapM (toEarnHistoryItem displayNameByEvent) coinEarnSummary
  let coinBurnHistory = map toBurnHistoryItem coinBurnSummary

  pure
    Common.CoinHistoryRes
      { coinBalance = coinBalance_,
        coinEarned = totalCoinsEarned_,
        coinUsed = coinUsed_,
        coinExpired = coinExpired_,
        coinEarnHistory = coinEarnHistory,
        coinBurnHistory = coinBurnHistory
      }
  where
    toEarnHistoryItem :: Map.Map DriverCoinsFunctionType Text -> DTCC.CoinHistory -> Flow Common.CoinEarnHistoryItem
    toEarnHistoryItem displayNameByEvent DTCC.CoinHistory {driverId = _driverId, ..} = do
      mbRideShortId <- case entityId of
        Just rideIdText -> do
          mbRide <- QRide.findById (Id rideIdText :: Id Ride.Ride)
          pure $ fmap (\ride -> coerce @(ShortId Ride.Ride) @(ShortId Common.Ride) ride.shortId) mbRide
        Nothing -> pure Nothing
      pure $
        Common.CoinEarnHistoryItem
          { coins = coins,
            status = status,
            eventFunction = eventFunction,
            displayName = displayName <|> Map.lookup eventFunction displayNameByEvent,
            createdAt = createdAt,
            expirationAt = expirationAt,
            coinsUsed = coinsUsed,
            bulkUploadTitle = bulkUploadTitle,
            rideId = entityId,
            rideShortId = mbRideShortId
          }

    toBurnHistoryItem :: PurchaseHistory -> Common.CoinBurnHistoryItem
    toBurnHistoryItem PurchaseHistory {driverId = _driverId, ..} =
      Common.CoinBurnHistoryItem
        { numCoins = numCoins,
          cash = cash,
          cashWithCurrency = PriceAPIEntity cash currency,
          title = title,
          createdAt = createdAt,
          updatedAt = updatedAt
        }

postDriverCoinsBlacklistedEventsUpdate :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateBlacklistedCoinEventsReq -> Flow APISuccess
postDriverCoinsBlacklistedEventsUpdate merchantShortId opCity reqDriverId Common.UpdateBlacklistedCoinEventsReq {..} = do
  let driverId = cast @Common.Driver @SP.Driver reqDriverId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.getMerchantOpCity merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  unless (transporterConfig.coinFeature) $
    throwError $ CoinServiceUnavailable merchant.id.getId
  mbStats <- QDriverStats.findByPrimaryKey driverId
  stats <- case mbStats of
    Just ds -> pure ds
    Nothing -> throwError $ InternalError "driver stats does not exists for driver cannot blacklist"
  let updatedStats = stats {DDS.blacklistCoinEvents = Just blacklistedEvents}
  QDriverStats.updateByPrimaryKey updatedStats
  pure Success
