{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.SearchRequest where

import qualified Data.Text
import qualified Domain.Types.RefereeLink
import qualified Domain.Types.RiderPreferredOption
import qualified Domain.Types.SearchRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import qualified Kernel.Types.Price
import qualified Kernel.Types.Version
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.Common
import qualified Kernel.Utils.JSON
import qualified Kernel.Utils.Version
import qualified Storage.Beam.SearchRequest as Beam
import qualified Storage.Queries.Transformers.SearchRequest

instance FromTType' Beam.SearchRequest Domain.Types.SearchRequest.SearchRequest where
  fromTType' (Beam.SearchRequestT {..}) = do
    backendConfigVersion' <- mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> backendConfigVersion)
    clientBundleVersion' <- mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> clientBundleVersion)
    clientConfigVersion' <- mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> clientConfigVersion)
    clientSdkVersion' <- mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> clientSdkVersion)
    fromLocation' <- Storage.Queries.Transformers.SearchRequest.getFromLocation id
    merchantOperatingCityId' <- Storage.Queries.Transformers.SearchRequest.backfillMOCId merchantId merchantOperatingCityId
    stops' <- Storage.Queries.Transformers.SearchRequest.getStops id hasStops
    toLocation' <- Storage.Queries.Transformers.SearchRequest.getToLocation id
    pure $
      Just
        Domain.Types.SearchRequest.SearchRequest
          { allJourneysLoaded = allJourneysLoaded,
            autoAssignEnabled = autoAssignEnabled,
            autoAssignEnabledV2 = autoAssignEnabledV2,
            availablePaymentMethods = Kernel.Types.Id.Id <$> availablePaymentMethods,
            backendAppVersion = backendAppVersion,
            backendConfigVersion = backendConfigVersion',
            betterPointRideDistanceSaved = betterPointRideDistanceSaved,
            betterPointWalkFromDrop = betterPointWalkFromDrop,
            betterPointWalkToPickup = betterPointWalkToPickup,
            busLocationData = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe =<< busLocationData),
            clientBundleVersion = clientBundleVersion',
            clientConfigVersion = clientConfigVersion',
            clientDevice = Kernel.Utils.Version.mkClientDevice clientOsType clientOsVersion clientModelName clientManufacturer,
            clientId = Kernel.Types.Id.Id <$> clientId,
            clientReactNativeVersion = clientReactNativeVersion,
            clientSdkVersion = clientSdkVersion',
            cloudType = cloudType,
            configInExperimentVersions = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe =<< configInExperimentVersions),
            createdAt = createdAt,
            customerExtraFee = Kernel.Utils.Common.mkPriceWithDefault customerExtraFeeAmount currency <$> customerExtraFee,
            destinationStopCode = destinationStopCode,
            device = device,
            disabilityTag = disabilityTag,
            discoveredDropSpecialLocationId = discoveredDropSpecialLocationId,
            discoveredSpecialLocationId = discoveredSpecialLocationId,
            distance = ((Kernel.Utils.Common.mkDistanceWithDefault distanceUnit distanceValue . Kernel.Types.Common.HighPrecMeters <$> distance)),
            distanceUnit = Kernel.Prelude.fromMaybe Kernel.Types.Common.Meter distanceUnit,
            driverIdentifier = Domain.Types.RefereeLink.mkDriverIdentifier driverIdentifierType driverIdentifierValue,
            estimatedRideDuration = estimatedRideDuration,
            estimatedRideStaticDuration = estimatedRideStaticDuration,
            fromLocation = fromLocation',
            fromSpecialLocationId = fromSpecialLocationId,
            hasBetterPointSuggestion = hasBetterPointSuggestion,
            hasMultimodalSearch = hasMultimodalSearch,
            hasStops = hasStops,
            id = Kernel.Types.Id.Id id,
            initiatedBy = initiatedBy,
            isAdvanceBookingEnabled = isAdvanceBookingEnabled,
            isDashboardRequest = isDashboardRequest,
            isMeterRideSearch = isMeterRideSearch,
            isMultimodalSearch = isMultimodalSearch,
            isPetRide = isPetRide,
            isSilentReallocationEnabled = isSilentReallocationEnabled,
            isWhatsappRequest = isWhatsappRequest,
            language = language,
            maxDistance = ((Kernel.Utils.Common.mkDistanceWithDefault distanceUnit maxDistanceValue . Kernel.Types.Common.HighPrecMeters <$> maxDistance)),
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = merchantOperatingCityId',
            multimodalSearchRequestId = multimodalSearchRequestId,
            negativeFareAdjustment = Kernel.Utils.Common.mkPriceWithDefault negativeFareAdjustmentAmount currency <$> negativeFareAdjustment,
            numberOfCabinBags = numberOfCabinBags,
            numberOfCheckInBags = numberOfCheckInBags,
            numberOfPassengers = numberOfPassengers,
            offersFraudCheckFailureReason = offersFraudCheckFailureReason,
            onSearchFailed = onSearchFailed,
            originStopCode = originStopCode,
            parentSearchRequestId = Kernel.Types.Id.Id <$> parentSearchRequestId,
            placeNameSource = placeNameSource,
            recentLocationId = Kernel.Types.Id.Id <$> recentLocationId,
            rescheduledFromBookingId = rescheduledFromBookingId,
            returnTime = returnTime,
            riderId = Kernel.Types.Id.Id riderId,
            riderPreferredOption = fromMaybe Domain.Types.RiderPreferredOption.OneWay riderPreferredOption,
            roundTrip = roundTrip,
            routeCacheUsed = routeCacheUsed,
            routeCode = routeCode,
            searchMode = searchMode,
            selectedPaymentInstrument = selectedPaymentInstrument,
            selectedPaymentMethodId = selectedPaymentMethodId,
            shuttleDetails = shuttleDetails,
            shuttleServiceDate = shuttleServiceDate,
            shuttleSession = shuttleSession,
            shuttleStatus = shuttleStatus,
            shuttleTripId = shuttleTripId,
            silentReallocationWindowSeconds = silentReallocationWindowSeconds,
            startTime = startTime,
            stops = stops',
            syncSearch = syncSearch,
            toLocation = toLocation',
            toSpecialLocationId = toSpecialLocationId,
            totalRidesCount = totalRidesCount,
            validTill = validTill,
            vehicleCategory = vehicleCategory
          }

instance ToTType' Beam.SearchRequest Domain.Types.SearchRequest.SearchRequest where
  toTType' (Domain.Types.SearchRequest.SearchRequest {..}) = do
    Beam.SearchRequestT
      { Beam.allJourneysLoaded = allJourneysLoaded,
        Beam.autoAssignEnabled = autoAssignEnabled,
        Beam.autoAssignEnabledV2 = autoAssignEnabledV2,
        Beam.availablePaymentMethods = Kernel.Types.Id.getId <$> availablePaymentMethods,
        Beam.backendAppVersion = backendAppVersion,
        Beam.backendConfigVersion = Kernel.Utils.Version.versionToText <$> backendConfigVersion,
        Beam.betterPointRideDistanceSaved = betterPointRideDistanceSaved,
        Beam.betterPointWalkFromDrop = betterPointWalkFromDrop,
        Beam.betterPointWalkToPickup = betterPointWalkToPickup,
        Beam.busLocationData = Just $ toJSON busLocationData,
        Beam.clientBundleVersion = Kernel.Utils.Version.versionToText <$> clientBundleVersion,
        Beam.clientConfigVersion = Kernel.Utils.Version.versionToText <$> clientConfigVersion,
        Beam.clientManufacturer = (clientDevice >>= Kernel.Types.Version.deviceManufacturer),
        Beam.clientModelName = (clientDevice <&> Kernel.Types.Version.deviceModel),
        Beam.clientOsType = clientDevice <&> Kernel.Types.Version.deviceType,
        Beam.clientOsVersion = clientDevice <&> Kernel.Types.Version.deviceVersion,
        Beam.clientId = Kernel.Types.Id.getId <$> clientId,
        Beam.clientReactNativeVersion = clientReactNativeVersion,
        Beam.clientSdkVersion = Kernel.Utils.Version.versionToText <$> clientSdkVersion,
        Beam.cloudType = cloudType,
        Beam.configInExperimentVersions = Just $ toJSON configInExperimentVersions,
        Beam.createdAt = createdAt,
        Beam.currency = maybe (negativeFareAdjustment <&> Kernel.Types.Price.getPriceCurrency) Just (customerExtraFee <&> Kernel.Types.Price.getPriceCurrency),
        Beam.customerExtraFee = (customerExtraFee <&> Kernel.Types.Price.getPriceAmountInt),
        Beam.customerExtraFeeAmount = (customerExtraFee <&> Kernel.Types.Price.getPriceAmount),
        Beam.destinationStopCode = destinationStopCode,
        Beam.device = device,
        Beam.disabilityTag = disabilityTag,
        Beam.discoveredDropSpecialLocationId = discoveredDropSpecialLocationId,
        Beam.discoveredSpecialLocationId = discoveredSpecialLocationId,
        Beam.distance = ((Kernel.Utils.Common.getHighPrecMeters . Kernel.Utils.Common.distanceToHighPrecMeters <$> distance)),
        Beam.distanceValue = (Kernel.Utils.Common.distanceToHighPrecDistance distanceUnit <$> distance),
        Beam.distanceUnit = Kernel.Prelude.Just distanceUnit,
        Beam.driverIdentifierType = driverIdentifier <&> Domain.Types.RefereeLink._type,
        Beam.driverIdentifierValue = driverIdentifier <&> Domain.Types.RefereeLink.value,
        Beam.estimatedRideDuration = estimatedRideDuration,
        Beam.estimatedRideStaticDuration = estimatedRideStaticDuration,
        Beam.fromLocationId = (Just $ Storage.Queries.Transformers.SearchRequest.getLocationId fromLocation),
        Beam.fromSpecialLocationId = fromSpecialLocationId,
        Beam.hasBetterPointSuggestion = hasBetterPointSuggestion,
        Beam.hasMultimodalSearch = hasMultimodalSearch,
        Beam.hasStops = hasStops,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.initiatedBy = initiatedBy,
        Beam.isAdvanceBookingEnabled = isAdvanceBookingEnabled,
        Beam.isDashboardRequest = isDashboardRequest,
        Beam.isMeterRideSearch = isMeterRideSearch,
        Beam.isMultimodalSearch = isMultimodalSearch,
        Beam.isPetRide = isPetRide,
        Beam.isSilentReallocationEnabled = isSilentReallocationEnabled,
        Beam.isWhatsappRequest = isWhatsappRequest,
        Beam.language = language,
        Beam.maxDistance = ((Kernel.Utils.Common.getHighPrecMeters . Kernel.Utils.Common.distanceToHighPrecMeters <$> maxDistance)),
        Beam.maxDistanceValue = (Kernel.Utils.Common.distanceToHighPrecDistance distanceUnit) <$> maxDistance,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = (Just $ Kernel.Types.Id.getId merchantOperatingCityId),
        Beam.multimodalSearchRequestId = multimodalSearchRequestId,
        Beam.negativeFareAdjustment = (negativeFareAdjustment <&> Kernel.Types.Price.getPriceAmountInt),
        Beam.negativeFareAdjustmentAmount = (negativeFareAdjustment <&> Kernel.Types.Price.getPriceAmount),
        Beam.numberOfCabinBags = numberOfCabinBags,
        Beam.numberOfCheckInBags = numberOfCheckInBags,
        Beam.numberOfPassengers = numberOfPassengers,
        Beam.offersFraudCheckFailureReason = offersFraudCheckFailureReason,
        Beam.onSearchFailed = onSearchFailed,
        Beam.originStopCode = originStopCode,
        Beam.parentSearchRequestId = Kernel.Types.Id.getId <$> parentSearchRequestId,
        Beam.placeNameSource = placeNameSource,
        Beam.recentLocationId = Kernel.Types.Id.getId <$> recentLocationId,
        Beam.rescheduledFromBookingId = rescheduledFromBookingId,
        Beam.returnTime = returnTime,
        Beam.riderId = Kernel.Types.Id.getId riderId,
        Beam.riderPreferredOption = (Just riderPreferredOption),
        Beam.roundTrip = roundTrip,
        Beam.routeCacheUsed = routeCacheUsed,
        Beam.routeCode = routeCode,
        Beam.searchMode = searchMode,
        Beam.selectedPaymentInstrument = selectedPaymentInstrument,
        Beam.selectedPaymentMethodId = selectedPaymentMethodId,
        Beam.shuttleDetails = shuttleDetails,
        Beam.shuttleServiceDate = shuttleServiceDate,
        Beam.shuttleSession = shuttleSession,
        Beam.shuttleStatus = shuttleStatus,
        Beam.shuttleTripId = shuttleTripId,
        Beam.silentReallocationWindowSeconds = silentReallocationWindowSeconds,
        Beam.startTime = startTime,
        Beam.syncSearch = syncSearch,
        Beam.toLocationId = Storage.Queries.Transformers.SearchRequest.getLocationId <$> toLocation,
        Beam.toSpecialLocationId = toSpecialLocationId,
        Beam.totalRidesCount = totalRidesCount,
        Beam.validTill = validTill,
        Beam.vehicleCategory = vehicleCategory
      }
