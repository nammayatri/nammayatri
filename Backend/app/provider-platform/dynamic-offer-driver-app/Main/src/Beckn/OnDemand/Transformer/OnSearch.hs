module Beckn.OnDemand.Transformer.OnSearch where

import qualified Beckn.OnDemand.Utils.Common
import Beckn.OnDemand.Utils.OnSearch
import qualified BecknV2.OnDemand.Types
import qualified BecknV2.OnDemand.Utils.Common
import qualified BecknV2.OnDemand.Utils.Context
import qualified BecknV2.Utils as BUtils
import qualified Data.List
import qualified Data.Text
import qualified Domain.Action.Beckn.Search
import Domain.Types.BecknConfig as DBC
import qualified Domain.Types.FarePolicy as Fields
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.App
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Price
import qualified SharedLogic.Settlement
import qualified Tools.Fields as Fields

buildOnSearchMessage :: Domain.Action.Beckn.Search.DSearchRes -> DBC.BecknConfig -> Bool -> Maybe BecknV2.OnDemand.Types.OnSearchReqMessage
buildOnSearchMessage res bppConfig isValueAddNP = do
  let onSearchReqMessageCatalog_ = tfCatalog res bppConfig isValueAddNP
      returnData = BecknV2.OnDemand.Types.OnSearchReqMessage {onSearchReqMessageCatalog = onSearchReqMessageCatalog_}
      allNothing = BecknV2.OnDemand.Utils.Common.allNothing returnData
  if allNothing
    then Nothing
    else Just returnData

buildOnSearchRideReq :: (Monad m, Kernel.Types.App.MonadFlow m) => Kernel.Prelude.Text -> DBC.BecknConfig -> Domain.Action.Beckn.Search.DSearchRes -> Kernel.Types.Beckn.Context.Action -> Kernel.Types.Beckn.Context.Domain -> Data.Text.Text -> Maybe Data.Text.Text -> Data.Text.Text -> Kernel.Prelude.BaseUrl -> Maybe Data.Text.Text -> Maybe Kernel.Prelude.BaseUrl -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Beckn.Context.Country -> Bool -> m BecknV2.OnDemand.Types.OnSearchReq
buildOnSearchRideReq onSearchTtl bppConfig res action domain messageId transactionId bapId bapUri bppId bppUri city country isValueAddNP = do
  let onSearchReqError_ = Nothing
  onSearchReqContext_ <- BecknV2.OnDemand.Utils.Context.buildContextV2 action domain messageId transactionId bapId bapUri bppId bppUri city country (Just onSearchTtl)
  let onSearchReqMessage_ = buildOnSearchMessage res bppConfig isValueAddNP
  pure $ BecknV2.OnDemand.Types.OnSearchReq {onSearchReqContext = onSearchReqContext_, onSearchReqError = onSearchReqError_, onSearchReqMessage = onSearchReqMessage_}

tfCatalog :: Domain.Action.Beckn.Search.DSearchRes -> DBC.BecknConfig -> Bool -> BecknV2.OnDemand.Types.Catalog
tfCatalog res bppConfig isValueAddNP = do
  let catalogDescriptor_ = tfCatalogDescriptor res
      catalogProviders_ = tfCatalogProviders res bppConfig isValueAddNP & Just . Data.List.singleton
  BecknV2.OnDemand.Types.Catalog {catalogDescriptor = catalogDescriptor_, catalogProviders = catalogProviders_, catalogTags = Nothing}

tfCatalogDescriptor :: Domain.Action.Beckn.Search.DSearchRes -> Maybe BecknV2.OnDemand.Types.Descriptor
tfCatalogDescriptor res = do
  let descriptorCode_ = Nothing
      descriptorName_ = Just res.provider.name
      descriptorShortDesc_ = Nothing
      returnData = BecknV2.OnDemand.Types.Descriptor {descriptorLongDesc = Nothing, descriptorCode = descriptorCode_, descriptorName = descriptorName_, descriptorShortDesc = descriptorShortDesc_}
      allNothing = BecknV2.OnDemand.Utils.Common.allNothing returnData
  if allNothing
    then Nothing
    else Just returnData

tfCatalogProviders :: Domain.Action.Beckn.Search.DSearchRes -> DBC.BecknConfig -> Bool -> BecknV2.OnDemand.Types.Provider
tfCatalogProviders res bppConfig isValueAddNP = do
  let providerId_ = Just bppConfig.subscriberId
      providerLocations_ = Just $ Beckn.OnDemand.Utils.OnSearch.mkProviderLocations ((map (\(_, _, c, _) -> c) res.estimates) <> (map (\(_, _, c, _) -> c) res.quotes))
      providerPayments_ = Just $ mkPayment res.provider bppConfig Nothing (Beckn.OnDemand.Utils.Common.pickAdvertisedPaymentInstrument (show bppConfig.collectedBy) res.paymentMethodsInfo)
      providerDescriptor_ = Just $ Beckn.OnDemand.Utils.Common.mkProviderDescriptor res.provider
      pricings = (map (Beckn.OnDemand.Utils.Common.convertEstimateToPricing res.specialLocationName res.specialLocationSupportNumber res.fareSettlementType) res.estimates) <> (map (Beckn.OnDemand.Utils.Common.convertQuoteToPricing res.specialLocationName res.specialLocationSupportNumber res.fareSettlementType) res.quotes)
      providerFulfillments_ = map (tfProviderFulfillments res isValueAddNP) pricings & Just
      providerItems_ = Just $ map (tfProviderItems res isValueAddNP) pricings
      allTripCategories = Data.List.nubBy (\a b -> BecknV2.OnDemand.Utils.Common.tripCategoryToCategoryCode a == BecknV2.OnDemand.Utils.Common.tripCategoryToCategoryCode b) $ map (.tripCategory) pricings
      providerCategories_ = Just $ map BecknV2.OnDemand.Utils.Common.mkCategory allTripCategories
  BecknV2.OnDemand.Types.Provider {providerCategories = providerCategories_, providerDescriptor = providerDescriptor_, providerFulfillments = providerFulfillments_, providerId = providerId_, providerItems = providerItems_, providerLocations = providerLocations_, providerPayments = providerPayments_}

tfItemPrice :: Beckn.OnDemand.Utils.Common.Pricing -> Maybe BecknV2.OnDemand.Types.Price
tfItemPrice pricing = do
  let priceComputedValue_ = Nothing
      priceCurrency_ = Just $ show pricing.currency
      priceMaximumValue_ = Just $ Kernel.Types.Price.showPriceWithRoundingWithoutCurrency $ Kernel.Types.Price.mkPrice (Just pricing.currency) pricing.pricingMaxFare
      priceMinimumValue_ = Just $ Kernel.Types.Price.showPriceWithRoundingWithoutCurrency $ Kernel.Types.Price.mkPrice (Just pricing.currency) pricing.pricingMinFare
      priceOfferedValue_ = Just $ Kernel.Types.Price.showPriceWithRoundingWithoutCurrency $ Kernel.Types.Price.mkPrice (Just pricing.currency) pricing.pricingMinFare
      priceValue_ = Just $ Kernel.Types.Price.showPriceWithRoundingWithoutCurrency $ Kernel.Types.Price.mkPrice (Just pricing.currency) pricing.pricingMinFare
      returnData = BecknV2.OnDemand.Types.Price {priceComputedValue = priceComputedValue_, priceCurrency = priceCurrency_, priceMaximumValue = priceMaximumValue_, priceMinimumValue = priceMinimumValue_, priceOfferedValue = priceOfferedValue_, priceValue = priceValue_}
      allNothing = BecknV2.OnDemand.Utils.Common.allNothing returnData
  if allNothing
    then Nothing
    else Just returnData

tfProviderFulfillments :: Domain.Action.Beckn.Search.DSearchRes -> Bool -> Beckn.OnDemand.Utils.Common.Pricing -> BecknV2.OnDemand.Types.Fulfillment
tfProviderFulfillments res isValueAddNP pricing = do
  let fulfillmentAgent_ = Nothing
      fulfillmentCustomer_ = Nothing
      fulfillmentId_ = Just pricing.pricingId
      fulfillmentState_ = Nothing
      -- ONDC v2.1.0: For scheduled rides (startTime > now), include pickup time window
      -- duration so the BAP knows this is a scheduled fulfillment with a pickup window.
      isScheduled = res.startTime > res.now
      mbScheduledPickupDuration = if isScheduled then Just (BUtils.formatTimeDifference res.transporterConfig.scheduleRideBufferTime) else Nothing
      -- A one-sided special location does not build a drop location, so on_select still has no END stop.
      -- on_search keeps the old coordinates-only END stop from the drop point in that case.
      addressedStops = Beckn.OnDemand.Utils.Common.mkStops' res.originAddress res.destinationAddress res.stopAddresses Nothing Nothing (Just res.startTime) mbScheduledPickupDuration
      gpsStops = Beckn.OnDemand.Utils.Common.mkStops res.fromLocation res.toLocation res.stops res.startTime mbScheduledPickupDuration
      gpsEndStop = gpsStops >>= Data.List.find (\stop -> stop.stopType == Just "END")
      -- Keeps the [START, END, intermediates...] order that mkStops and mkStops' emit everywhere else.
      insertEndAfterStart endStop stops = case stops of
        (start : rest) -> start : endStop : rest
        [] -> [endStop]
      -- Addresses are for external BAPs; our own BAP does not read on_search stops, so it keeps the coordinates-only payload.
      fulfillmentStops_
        | isValueAddNP = gpsStops
        | otherwise = case (res.destinationAddress, gpsEndStop) of
          (Nothing, Just endStop) -> insertEndAfterStart endStop <$> addressedStops
          _ -> addressedStops
      fulfillmentTags_ = Beckn.OnDemand.Utils.Common.mkVehicleTags pricing.vehicleServiceTierAirConditioned pricing.isAirConditioned (pricing.fareParams >>= (.driverCancellationNotAllowed)) (pricing.farePolicy >>= (.luggageFitEnabled))
      fulfillmentType_ = Just pricing.fulfillmentType
      fulfillmentVehicle_ = tfVehicle pricing
  BecknV2.OnDemand.Types.Fulfillment {fulfillmentAgent = fulfillmentAgent_, fulfillmentCustomer = fulfillmentCustomer_, fulfillmentId = fulfillmentId_, fulfillmentState = fulfillmentState_, fulfillmentStops = fulfillmentStops_, fulfillmentTags = fulfillmentTags_, fulfillmentType = fulfillmentType_, fulfillmentVehicle = fulfillmentVehicle_}

tfProviderItems :: Domain.Action.Beckn.Search.DSearchRes -> Bool -> Beckn.OnDemand.Utils.Common.Pricing -> BecknV2.OnDemand.Types.Item
tfProviderItems res isValueAddNP pricing = do
  let itemDescriptor_ = tfItemDescriptor pricing
      itemFulfillmentIds_ = Just [pricing.pricingId]
      itemId_ = Just pricing.pricingId
      itemLocationIds_ = Beckn.OnDemand.Utils.OnSearch.mkItemLocationIds ((map (\(_, _, c, _) -> c) res.estimates) <> (map (\(_, _, c, _) -> c) res.quotes))
      itemPaymentIds_ = Nothing
      riderTaxRates = SharedLogic.Settlement.riderTaxRates res.transporterConfig (pricing.farePolicy >>= (.rideTaxConfig)) (pricing.farePolicy >>= (.tollTaxConfig)) (pricing.farePolicy >>= (.parkingTaxConfig)) Nothing
      itemTags_ = Beckn.OnDemand.Utils.OnSearch.mkItemTags pricing isValueAddNP (not $ null res.stops) res.reservedTime (Just riderTaxRates)
      itemPrice_ = tfItemPrice pricing
      itemCategoryIds_ = Just [BecknV2.OnDemand.Utils.Common.tripCategoryToCategoryCode pricing.tripCategory]
  let itemAddOns_ = Beckn.OnDemand.Utils.OnSearch.mkRentalAddOns pricing
  BecknV2.OnDemand.Types.Item {itemAddOns = itemAddOns_, itemCategoryIds = itemCategoryIds_, itemCancellationTerms = Just Beckn.OnDemand.Utils.Common.mkItemCancellationTerms, itemDescriptor = itemDescriptor_, itemFulfillmentIds = itemFulfillmentIds_, itemId = itemId_, itemLocationIds = itemLocationIds_, itemPaymentIds = itemPaymentIds_, itemPrice = itemPrice_, itemTags = itemTags_}

tfVehicle :: Beckn.OnDemand.Utils.Common.Pricing -> Maybe BecknV2.OnDemand.Types.Vehicle
tfVehicle pricing = do
  let (category, variant) = Beckn.OnDemand.Utils.Common.castVariant pricing.vehicleVariant
      vehicleCategory_ = Just category
      vehicleColor_ = Nothing
      vehicleMake_ = Nothing
      vehicleModel_ = Nothing
      vehicleRegistration_ = Nothing
      vehicleVariant_ = Just variant
      vehicleCapacity_ = pricing.vehicleServiceTierSeatingCapacity
      vehicleLuggageCapacity_ = pricing.vehicleServiceTierLuggageCapacity
      vehicleEnergyType_ = Nothing -- TODO: populate when Pricing includes energy_type
      returnData = BecknV2.OnDemand.Types.Vehicle {vehicleCategory = vehicleCategory_, vehicleColor = vehicleColor_, vehicleEnergyType = vehicleEnergyType_, vehicleMake = vehicleMake_, vehicleModel = vehicleModel_, vehicleRegistration = vehicleRegistration_, vehicleVariant = vehicleVariant_, vehicleCapacity = vehicleCapacity_, vehicleLuggageCapacity = vehicleLuggageCapacity_}
      allNothing = BecknV2.OnDemand.Utils.Common.allNothing returnData
  if allNothing
    then Nothing
    else Just returnData

tfItemDescriptor :: Beckn.OnDemand.Utils.Common.Pricing -> Maybe BecknV2.OnDemand.Types.Descriptor
tfItemDescriptor pricing =
  Just
    BecknV2.OnDemand.Types.Descriptor
      { descriptorLongDesc = Nothing,
        descriptorCode = Just $ show pricing.vehicleServiceTier,
        descriptorShortDesc = pricing.serviceTierDescription,
        descriptorName = Just pricing.serviceTierName
      }
