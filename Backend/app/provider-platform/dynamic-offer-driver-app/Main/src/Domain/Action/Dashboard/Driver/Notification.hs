{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Driver.Notification
  ( sendDummyRideRequestToDriver,
    triggerDummyRideRequest,
  )
where

import qualified "this" API.Types.ProviderPlatform.Management.Driver as Common
import Data.Time hiding (getCurrentTime, secondsToNominalDiffTime)
import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import qualified Domain.Types as DTC
import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.DriverIntelligentPoolConfig as Fields
import qualified Domain.Types.DriverLocation as Fields
import Domain.Types.EmptyDynamicParam
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.SearchReqLocation as DSSL
import Domain.Types.TranslationKey (TranslatedText, translatedTextWithFallback)
import Domain.Types.TranslationKeys (DummyRideSkipReason (..), TranslationKey (..), dummyRideSkipReasonText)
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleVariant as DVeh
import Domain.Utils (safeLast)
import Environment
import Kernel.Beam.Functions as B
import Kernel.External.Maps.Types
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.Subscription.BillingModel (isPrepaidDriverWithCatalogueFallback)
import qualified SharedLogic.Type as SLT
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.DriverIntelligentPoolConfig as CMDP
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as TN

--------------------------------------------------------------------------------------------------

sendDummyRideRequestToDriver :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow Common.DummyRideRequestRes
sendDummyRideRequestToDriver merchantShortId opCity driverId = do
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityDoesNotExist $ "merchantShortId: " <> merchantShortId.getShortId <> ", opCity: " <> show opCity)

  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access check
  unless (merchantOperatingCity.id == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  dummyRideRequestRes <- triggerDummyRideRequest driver merchantOperatingCity.id True
  case dummyRideRequestRes.result of
    "SUCCESS" -> pure $ Common.DummyRideRequestRes {result = "SUCCESS", reason = Nothing}
    "SKIPPED" -> pure $ Common.DummyRideRequestRes {result = "SKIPPED", reason = dummyRideRequestRes.reason}
    _ -> do
      reason <- translatedTextWithFallback (dummyRideSkipReasonText UnknownReason) <$> CQTranslations.findTextByKey (Just merchantOperatingCity.id) ENGLISH (DummyRide_SkipReason UnknownReason)
      pure $ Common.DummyRideRequestRes {result = "ERROR", reason = Just reason}

triggerDummyRideRequest ::
  ( EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasKafkaProducer r,
    HasShortDurationRetryCfg r c,
    Hedis.HedisLTSFlowEnv r
  ) =>
  DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  m Common.DummyRideRequestRes
triggerDummyRideRequest driver merchantOperatingCityId isDashboardTrigger = do
  driverInfo <- B.runInReplica $ QDI.findById driver.id >>= fromMaybeM DriverInfoNotFound
  -- Mirror the real ride-request eligibility (isDriverModeEligible in
  -- Storage.Queries.Person.GetNearestDrivers): a driver in ONLINE/SILENT mode is
  -- eligible regardless of `active`; `active` only matters when no mode is set.
  -- `subscribed` only speaks for a postpaid driver, so reporting "not subscribed" for a
  -- prepaid one would send ops chasing a flag that is meant to be false for them.
  -- Same predicate the go-online gate and pooling use, not the bare model: a legacy
  -- prepaid driver whose ride_billing_model is still null would otherwise be reported
  -- as "not subscribed", which is exactly the misleading answer noted above.
  merchant <- CQM.findById driver.merchantId >>= fromMaybeM (MerchantNotFound driver.merchantId.getId)
  mbFinanceFleetOwnerId <- QFDA.findFinanceFleetOwnerIdByDriverId driver.id
  let isPrepaid =
        isPrepaidDriverWithCatalogueFallback
          (fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled)
          mbFinanceFleetOwnerId
          driverInfo.rideBillingModel
          driverInfo.servicesEnabledForSubscription
      isDriverOnline = case driverInfo.mode of
        Just DCommon.ONLINE -> True
        Just DCommon.SILENT -> True
        Nothing -> driverInfo.active
        _ -> False
      mbStaticSkipReason
        | driverInfo.blocked = Just DriverBlocked
        | not isPrepaid && not driverInfo.subscribed = Just DriverNotSubscribed
        | not isDriverOnline = Just DriverOffline
        | driverInfo.onRide = Just DriverAlreadyOnRide
        | otherwise = Nothing
  case mbStaticSkipReason of
    Just skipReason -> skipWithLog skipReason Nothing
    Nothing -> do
      now <- getCurrentTime
      driverLocationResult <- withTryCatch "driversLocation:triggerDummyRideRequest" $ LF.driversLocationByCloudType [driver.id] driver.cloudType
      let mbDriverLocation = case driverLocationResult of
            Left _ -> Nothing
            Right locations -> safeLast locations
      intelligentPoolConfig <- CMDP.getDriverIntelligentPoolConfigFromDB merchantOperatingCityId
      let locationUpdateSampleTime = maybe 3 (.locationUpdateSampleTime) intelligentPoolConfig
          gpsFreshnessCutoff = addUTCTime (fromIntegral $ (-60) * locationUpdateSampleTime.getMinutes) now
          hasStaleGps = maybe True (\driverLocation -> driverLocation.coordinatesCalculatedAt < gpsFreshnessCutoff) mbDriverLocation
      if hasStaleGps
        then do
          let latestGpsAt = fmap (.coordinatesCalculatedAt) mbDriverLocation
          skipWithLog GpsIssue (Just $ "latestGpsAt:-" <> show latestGpsAt <> ",gpsFreshnessCutoff:-" <> show gpsFreshnessCutoff)
        else do
          vehicle <- B.runInReplica $ QVehicle.findById driver.id >>= fromMaybeM (VehicleDoesNotExist driver.id.getId)
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist merchantOperatingCityId.getId)
          let dummyFromLocation = transporterConfig.dummyFromLocation
              dummyToLocation = transporterConfig.dummyToLocation
              dummyShowDriverAdditions = fromMaybe True transporterConfig.dummyShowDriverAdditions
              isValueAddNP = True
          let dummyServiceTier = DVeh.castVariantToServiceTier vehicle.variant
          dummyServiceTierName <- translatedTextWithFallback (show dummyServiceTier) <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) (fromMaybe ENGLISH driver.language) (ServiceTier_Name dummyServiceTier)
          let entityData = mkDummyNotificationEntityData (Just driver.merchantId) (Just merchantOperatingCityId) now vehicle.variant dummyServiceTierName dummyFromLocation dummyToLocation dummyShowDriverAdditions isValueAddNP transporterConfig.currency
          pushTemplate <- TN.findSearchRequestPushTemplate merchantOperatingCityId Nothing driver.language
          let notificationData = TN.buildSendSearchRequestNotificationData pushTemplate transporterConfig.timeDiffFromUtc driver.id driver.deviceToken entityData EmptyDynamicParam
          logDebug $ "Sending dummy notification to driver:-" <> show driver.id <> ",entityData:-" <> show entityData <> ",triggeredByDashboard:-" <> show isDashboardTrigger
          let otherMerchantIds = ["840327a8-f17c-4d7c-8199-a583cfaadc5f", "7e6a2982-f8b5-4c67-b8af-bf41f1b4a2c9", "8c91f173-a0e3-4c5b-b3a1-2a58d00f29b2"] -- Array Contents are : [Dev/Master , UAT , Prod]
              fallBackCity = bool (TN.getNewMerchantOpCityId driver.clientSdkVersion merchantOperatingCityId) (TN.cityFallback driver.clientSdkVersion merchantOperatingCityId) (driver.merchantId `elem` otherMerchantIds) -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
          void $ TN.sendSearchRequestToDriverNotificationWithPerson driver.merchantId fallBackCity driver.id (Just driver) notificationData
          pure $ Common.DummyRideRequestRes {result = "SUCCESS", reason = Nothing}
  where
    skipWithLog skipReason mbExtra = do
      logInfo $ "Skipping dummy ride notification for driver:-" <> show driver.id <> ",reason:-" <> dummyRideSkipReasonText skipReason <> maybe "" (\e -> "," <> e) mbExtra <> ",triggeredByDashboard:-" <> show isDashboardTrigger
      reason <- translatedTextWithFallback (dummyRideSkipReasonText skipReason) <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) (if isDashboardTrigger then ENGLISH else fromMaybe ENGLISH driver.language) (DummyRide_SkipReason skipReason)
      pure $ Common.DummyRideRequestRes {result = "SKIPPED", reason = Just reason}

mkDummyNotificationEntityData ::
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  UTCTime ->
  DVeh.VehicleVariant ->
  TranslatedText ->
  DLoc.DummyLocationInfo ->
  DLoc.DummyLocationInfo ->
  Bool ->
  Bool ->
  Currency ->
  USRD.SearchRequestForDriverAPIEntity
mkDummyNotificationEntityData mbMerchantId mbMerchantOpCityId now driverVehicle tierName fromLocData toLocData dummyShowDriverAdditions isValueAddNP currency =
  let searchRequestValidTill = addUTCTime 30 now
      fromLocation = mkDummySearchReqFromLocation mbMerchantId mbMerchantOpCityId now fromLocData
      toLocation = Just $ mkDummySearchReqToLocation mbMerchantId mbMerchantOpCityId now toLocData
      -- newFromLocation = mkDummyFromLocation now fromLocData
      -- newToLocation = Just $ mkDummyToLocation now toLocData
      mkDummyPrice (amountInt :: Int) = PriceAPIEntity (toHighPrecMoney amountInt) currency
      (driverMinExtraFee, driverMaxExtraFee, driverMinExtraFeeWithCurrency, driverMaxExtraFeeWithCurrency, driverDefaultStepFeeWithCurrency, driverStepFeeWithCurrency) =
        if dummyShowDriverAdditions
          then (Just (Money 0), Just (Money 20), Just $ mkDummyPrice 0, Just $ mkDummyPrice 20, Just $ mkDummyPrice 10, Just $ mkDummyPrice 10)
          else (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
   in USRD.SearchRequestForDriverAPIEntity
        { searchRequestId = Id fromLocData.dummyId,
          searchTryId = Id fromLocData.dummyId,
          startTime = now,
          distance = Just fromLocData.distance,
          congestionCharges = Nothing,
          petCharges = Nothing,
          distanceWithUnit = Just $ convertMetersToDistance Meter fromLocData.distance,
          distanceToPickup = Meters 149,
          distanceToPickupWithUnit = Distance 149.0 Meter,
          durationToPickup = Seconds 65,
          baseFare = Money fromLocData.baseFare,
          baseFareWithCurrency = mkDummyPrice fromLocData.baseFare,
          driverLatLong = LatLong {lat = fromLocData.lat, lon = fromLocData.lon},
          rideRequestPopupDelayDuration = Seconds 0,
          keepHiddenForSeconds = Seconds 0,
          requestedVehicleVariant = driverVehicle,
          airConditioned = Nothing,
          vehicleServiceTier = Just tierName,
          vehicleServiceTierName = Nothing,
          bapName = Nothing,
          bapLogo = Nothing,
          customerExtraFee = Nothing,
          customerExtraFeeWithCurrency = Nothing,
          specialLocationTag = Nothing,
          tollCharges = Nothing,
          tollChargesWithCurrency = Nothing,
          tollNames = Nothing,
          disabilityTag = Nothing,
          billingCategory = SLT.PERSONAL,
          goHomeRequestId = Nothing,
          isTranslated = False,
          -- customerCancellationDues = 0,
          -- customerCancellationDuesWithCurrency = mkDummyPrice 0,
          tripCategory = DTC.OneWay DTC.OneWayOnDemandDynamicOffer,
          isScheduled = False,
          scheduledRideMinWalletBalance = Nothing,
          preferenceMatchScore = Nothing,
          duration = Just (Seconds 300),
          pickupZone = False, -- TODO: make it dynamic ?
          specialZoneExtraTip = Nothing,
          specialZoneExtraTipWithCurrency = Nothing,
          driverPickUpCharges = Nothing,
          parkingCharge = Nothing,
          driverPickUpChargesWithCurrency = Nothing,
          driverDefaultStepFeeWithCurrencyV2 = driverDefaultStepFeeWithCurrency,
          useSilentFCMForForwardBatch = False,
          isOnRide = False,
          isFavourite = Just False,
          isReferredRideReq = Nothing,
          roundTrip = Just False,
          returnTime = Nothing,
          middleStopCount = 0,
          parcelQuantity = Nothing,
          parcelType = Nothing,
          conditionalCharges = [],
          isSafetyPlus = False,
          safetyPlusCharges = Nothing,
          coinsRewardedOnGoldTierRide = Nothing,
          cancellationCharges = Nothing,
          commissionCharges = Nothing,
          isPaymentOnline = Nothing,
          driverCancellationNotAllowed = Nothing,
          luggageCharges = Nothing,
          numberOfCheckInBags = Nothing,
          numberOfCabinBags = Nothing,
          numberOfPassengers = Nothing,
          customerRating = Nothing,
          showRoutePerRequest = Nothing,
          offerCustomerAmount = Nothing,
          offerDiscountAmount = Nothing,
          ..
        }

mkDummySearchReqFromLocation ::
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  UTCTime ->
  DLoc.DummyLocationInfo ->
  DSSL.SearchReqLocation
mkDummySearchReqFromLocation mbMerchantId mbMerchantOpCityId now fromLocData =
  let DLoc.LocationAddress {..} = mkDummyFromAddress fromLocData
   in DSSL.SearchReqLocation
        { id = Id fromLocData.dummyId,
          lat = fromLocData.lat,
          lon = fromLocData.lon,
          full_address = fullAddress,
          createdAt = now,
          updatedAt = now,
          merchantId = mbMerchantId,
          merchantOperatingCityId = mbMerchantOpCityId,
          ..
        }

mkDummySearchReqToLocation ::
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  UTCTime ->
  DLoc.DummyLocationInfo ->
  DSSL.SearchReqLocation
mkDummySearchReqToLocation mbMerchantId mbMerchantOpCityId now toLocData =
  let DLoc.LocationAddress {..} = mkDummyToAddress toLocData
   in DSSL.SearchReqLocation
        { id = Id toLocData.dummyId,
          lat = toLocData.lat,
          lon = toLocData.lon,
          full_address = fullAddress,
          createdAt = now,
          updatedAt = now,
          merchantId = mbMerchantId,
          merchantOperatingCityId = mbMerchantOpCityId,
          ..
        }

-- mkDummyFromLocation :: UTCTime -> DLoc.DummyLocationInfo -> DLoc.Location
-- mkDummyFromLocation now fromLocData =
--   DLoc.Location
--     { id = Id fromLocData.dummyId,
--       address = mkDummyFromAddress fromLocData,
--       lat = fromLocData.lat,
--       lon = fromLocData.lon,
--       createdAt = now,
--       updatedAt = now
--     }

-- mkDummyToLocation :: UTCTime -> DLoc.DummyLocationInfo -> DLoc.Location
-- mkDummyToLocation now toLocData =
--   DLoc.Location
--     { id = Id toLocData.dummyId,
--       address = mkDummyToAddress toLocData,
--       lat = toLocData.lat,
--       lon = toLocData.lon,
--       createdAt = now,
--       updatedAt = now
--     }

mkDummyFromAddress :: DLoc.DummyLocationInfo -> DLoc.LocationAddress
mkDummyFromAddress DLoc.DummyLocationInfo {..} = DLoc.LocationAddress {..}

mkDummyToAddress :: DLoc.DummyLocationInfo -> DLoc.LocationAddress
mkDummyToAddress DLoc.DummyLocationInfo {..} = DLoc.LocationAddress {..}

--------------------------------------------------------------------------------------------------
