{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.MerchantServiceUsageConfig where

import qualified Data.Aeson
import qualified Domain.Types.MerchantServiceUsageConfig
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Insurance.Types
import qualified Kernel.External.Maps.Types
import qualified Kernel.External.MultiModal.Types
import qualified Kernel.External.Payment.Types
import qualified Kernel.External.Payout.Types
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Storage.Beam.MerchantServiceUsageConfig as Beam

instance FromTType' Beam.MerchantServiceUsageConfig Domain.Types.MerchantServiceUsageConfig.MerchantServiceUsageConfig where
  fromTType' (Beam.MerchantServiceUsageConfigT {..}) = do
    pure $
      Just
        Domain.Types.MerchantServiceUsageConfig.MerchantServiceUsageConfig
          { aadhaarVerificationService = aadhaarVerificationService,
            additionalIssueTicketServices = additionalIssueTicketServices,
            additionalSosTicketServices = additionalSosTicketServices,
            autoComplete = autoComplete,
            cancelPaymentIntent = fromMaybe Kernel.External.Payment.Types.Stripe cancelPaymentIntent,
            capturePaymentIntent = capturePaymentIntent,
            createEphemeralKeys = createEphemeralKeys,
            createPaymentCustomer = createPaymentCustomer,
            createPaymentIntent = createPaymentIntent,
            createPayoutOrder = fromMaybe Kernel.External.Payout.Types.Juspay createPayoutOrder,
            createRefunds = fromMaybe Kernel.External.Payment.Types.Stripe createRefunds,
            createSetupIntent = createSetupIntent,
            createdAt = createdAt,
            deleteCard = deleteCard,
            enableDashboardSms = enableDashboardSms,
            eventTrackingOverrides = Kernel.Utils.JSON.valueToMaybe =<< eventTrackingOverrides,
            eventTrackingProviders = fromMaybe [] eventTrackingProviders,
            getBetterPointWalkDistance = fromMaybe Kernel.External.Maps.Types.OSRM getBetterPointWalkDistance,
            getCardList = getCardList,
            getDistances = getDistances,
            getDistancesForCancelRide = getDistancesForCancelRide,
            getDistancesForScheduledRides = getDistancesForScheduledRides,
            getExophone = getExophone,
            getFirstPickupRoute = getFirstPickupRoute,
            getFrfsAutocompleteDistances = fromMaybe Kernel.External.Maps.Types.OSRM getFrfsAutocompleteDistances,
            getInstructionRoute = fromMaybe Kernel.External.Maps.Types.OSRM getInstructionRoute,
            getMultiModalService = fromMaybe Kernel.External.MultiModal.Types.OTPTransit getMultiModalService,
            getMultimodalWalkDistance = fromMaybe Kernel.External.Maps.Types.OSRM getMultimodalWalkDistance,
            getPickupRoutes = getPickupRoutes,
            getPlaceDetails = getPlaceDetails,
            getPlaceName = getPlaceName,
            getRefunds = fromMaybe Kernel.External.Payment.Types.Stripe getRefunds,
            getRouteAtDeparture = fromMaybe Kernel.External.Maps.Types.Google getRouteAtDeparture,
            getRoutes = getRoutes,
            getTripRoutes = getTripRoutes,
            initiateCall = initiateCall,
            insuranceService = fromMaybe Kernel.External.Insurance.Types.Acko insuranceService,
            issueTicketService = issueTicketService,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            notifyPerson = notifyPerson,
            notifyPersonProviders = notifyPersonProviders,
            notifyPersonProvidersCategories = notifyPersonProvidersCategories,
            payoutOrderStatus = fromMaybe Kernel.External.Payout.Types.Juspay payoutOrderStatus,
            smsProvidersPriorityList = smsProvidersPriorityList,
            snapToRoad = snapToRoad,
            sosTicketService = sosTicketService,
            updateAmountInPaymentIntent = updateAmountInPaymentIntent,
            updatePaymentMethodInIntent = updatePaymentMethodInIntent,
            updatedAt = updatedAt,
            useFraudDetection = useFraudDetection,
            whatsappProvidersPriorityList = whatsappProvidersPriorityList
          }

instance ToTType' Beam.MerchantServiceUsageConfig Domain.Types.MerchantServiceUsageConfig.MerchantServiceUsageConfig where
  toTType' (Domain.Types.MerchantServiceUsageConfig.MerchantServiceUsageConfig {..}) = do
    Beam.MerchantServiceUsageConfigT
      { Beam.aadhaarVerificationService = aadhaarVerificationService,
        Beam.additionalIssueTicketServices = additionalIssueTicketServices,
        Beam.additionalSosTicketServices = additionalSosTicketServices,
        Beam.autoComplete = autoComplete,
        Beam.cancelPaymentIntent = Kernel.Prelude.Just cancelPaymentIntent,
        Beam.capturePaymentIntent = capturePaymentIntent,
        Beam.createEphemeralKeys = createEphemeralKeys,
        Beam.createPaymentCustomer = createPaymentCustomer,
        Beam.createPaymentIntent = createPaymentIntent,
        Beam.createPayoutOrder = Kernel.Prelude.Just createPayoutOrder,
        Beam.createRefunds = Kernel.Prelude.Just createRefunds,
        Beam.createSetupIntent = createSetupIntent,
        Beam.createdAt = createdAt,
        Beam.deleteCard = deleteCard,
        Beam.enableDashboardSms = enableDashboardSms,
        Beam.eventTrackingOverrides = Data.Aeson.toJSON <$> eventTrackingOverrides,
        Beam.eventTrackingProviders = Kernel.Prelude.Just eventTrackingProviders,
        Beam.getBetterPointWalkDistance = Kernel.Prelude.Just getBetterPointWalkDistance,
        Beam.getCardList = getCardList,
        Beam.getDistances = getDistances,
        Beam.getDistancesForCancelRide = getDistancesForCancelRide,
        Beam.getDistancesForScheduledRides = getDistancesForScheduledRides,
        Beam.getExophone = getExophone,
        Beam.getFirstPickupRoute = getFirstPickupRoute,
        Beam.getFrfsAutocompleteDistances = Kernel.Prelude.Just getFrfsAutocompleteDistances,
        Beam.getInstructionRoute = Kernel.Prelude.Just getInstructionRoute,
        Beam.getMultiModalService = Kernel.Prelude.Just getMultiModalService,
        Beam.getMultimodalWalkDistance = Kernel.Prelude.Just getMultimodalWalkDistance,
        Beam.getPickupRoutes = getPickupRoutes,
        Beam.getPlaceDetails = getPlaceDetails,
        Beam.getPlaceName = getPlaceName,
        Beam.getRefunds = Kernel.Prelude.Just getRefunds,
        Beam.getRouteAtDeparture = Kernel.Prelude.Just getRouteAtDeparture,
        Beam.getRoutes = getRoutes,
        Beam.getTripRoutes = getTripRoutes,
        Beam.initiateCall = initiateCall,
        Beam.insuranceService = Kernel.Prelude.Just insuranceService,
        Beam.issueTicketService = issueTicketService,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.notifyPerson = notifyPerson,
        Beam.notifyPersonProviders = notifyPersonProviders,
        Beam.notifyPersonProvidersCategories = notifyPersonProvidersCategories,
        Beam.payoutOrderStatus = Kernel.Prelude.Just payoutOrderStatus,
        Beam.smsProvidersPriorityList = smsProvidersPriorityList,
        Beam.snapToRoad = snapToRoad,
        Beam.sosTicketService = sosTicketService,
        Beam.updateAmountInPaymentIntent = updateAmountInPaymentIntent,
        Beam.updatePaymentMethodInIntent = updatePaymentMethodInIntent,
        Beam.updatedAt = updatedAt,
        Beam.useFraudDetection = useFraudDetection,
        Beam.whatsappProvidersPriorityList = whatsappProvidersPriorityList
      }
