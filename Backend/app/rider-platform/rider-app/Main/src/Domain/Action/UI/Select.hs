{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Select
  ( DSelectReq (..),
    EstimateSelectedOffer (..),
    DSelectRes (..),
    DSelectResultRes (..),
    SelectListRes (..),
    QuotesResultResponse (..),
    DSelectResDetails (..),
    SelectFlow,
    select,
    select2,
    selectList,
    selectResult,
    MultimodalSelectRes (..),
  )
where

import qualified BecknV2.OnDemand.Enums as DVCT
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import Control.Applicative ((<|>))
import Control.Monad.Extra (anyM)
import qualified Data.HashMap.Strict as HMS
import Data.OpenApi hiding (name)
import qualified Data.Text as T
import qualified Domain.Action.UI.Estimate as UEstimate
import qualified Domain.Action.UI.Registration as Reg
import Domain.Types.Booking
import Domain.Types.BookingStatus
import qualified Domain.Types.BppDetails as Fields
import Domain.Types.Common
import qualified Domain.Types.DeliveryDetails as DTDD
import qualified Domain.Types.DriverOffer as DDO
import qualified Domain.Types.Estimate as DEstimate
import qualified Domain.Types.EstimateStatus as DEstimate
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Journey as DJ
import qualified Domain.Types.JourneyLeg as DJL
import Domain.Types.LocationAddress (LocationAddress)
import qualified Domain.Types.LocationAddress as DLA
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.ParcelDetails as DParcel
import qualified Domain.Types.ParcelType as DParcel
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.PersonFlowStatus as DPFS
import qualified Domain.Types.Quote as Fields
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SearchRequest as DSearchReq
import qualified Domain.Types.SearchRequestPartiesLink as DSRPL
import qualified Domain.Types.Trip as Trip
import qualified Domain.Types.VehicleVariant as DV
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import qualified Kernel.Tools.Metrics.AppMetrics as Metrics
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common hiding (id)
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Payment.Domain.Action as Fields
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import Lib.SessionizerMetrics.Types.Event
import qualified Lib.Types.SpecialLocation as DSpecialLocation
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.LocationAddressEnrichment as LAE
import SharedLogic.MerchantPaymentMethod
import qualified SharedLogic.Offer as SOffer
import SharedLogic.PassengerLuggage (validatePassengerLuggageCounts, validatePassengerLuggageFit)
import qualified SharedLogic.Payment as SPayment
import SharedLogic.Quote
import qualified SharedLogic.RiderPayment.Dues as Dues
import qualified SharedLogic.Settlement as Settlement
import SharedLogic.Type
import qualified Storage.CachedQueries.BppDetails as CQBPP
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as QMPM
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.CachedQueries.ValueAddNP as CQVNP
import Storage.ConfigPilot.Config.MerchantPaymentMethod (MerchantPaymentMethodDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverOffer as QDOffer
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.Location as QLoc
import qualified Storage.Queries.ParcelDetails as QParcel
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.SearchRequest as QSearchRequest
import qualified Storage.Queries.SearchRequestPartiesLink as QSRPL
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.SharedRedisKeys as SharedRedisKeys
import TransactionLogs.Types

type SelectFlow m r c =
  ( SchedulerFlow r,
    HasField "blackListedJobs" r [Text],
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EventStreamFlow m r,
    EncFlow m r,
    CoreMetrics m,
    HasCoreMetrics r,
    HasRequestId r,
    ServiceFlow m r,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType],
    Redis.HedisFlow m r,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r,
    Finance.HasActorInfo m r
  )

data DSelectReq = DSelectReq
  { customerExtraFee :: Maybe Money,
    customerExtraFeeWithCurrency :: Maybe PriceAPIEntity,
    negativeFareAdjustment :: Maybe Money,
    negativeFareAdjustmentWithCurrency :: Maybe PriceAPIEntity,
    autoAssignEnabled :: Bool,
    autoAssignEnabledV2 :: Maybe Bool,
    isPetRide :: Maybe Bool,
    paymentMethodId :: Maybe Payment.PaymentMethodId,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    otherSelectedEstimates :: Maybe [Id DEstimate.Estimate],
    isAdvancedBookingEnabled :: Maybe Bool,
    deliveryDetails :: Maybe DTDD.DeliveryDetails,
    disabilityDisable :: Maybe Bool,
    billingCategory :: Maybe BillingCategory,
    preferSafetyPlus :: Maybe Bool,
    driverPreference :: Maybe [Text],
    selectedOfferId :: Maybe Text,
    -- | The offer each selected estimate is booked with. When given, an estimate missing from it is booked without an
    -- offer; when absent, every selected estimate takes 'selectedOfferId'.
    selectedOffers :: Maybe [EstimateSelectedOffer],
    numberOfPassengers :: Maybe Int,
    numberOfCheckInBags :: Maybe Int,
    numberOfCabinBags :: Maybe Int,
    -- | What the app's own geocoder calls a walk-and-save pickup/drop the customer is
    -- selecting. Ignored for an ordinary estimate, whose locations the customer named
    -- themselves when they searched. See 'updateSuggestedLocationAddresses'.
    suggestedPickupAddress :: Maybe LocationAddress,
    suggestedDropAddress :: Maybe LocationAddress
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EstimateSelectedOffer = EstimateSelectedOffer
  { estimateId :: Id DEstimate.Estimate,
    offerId :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

minNegativeFareAdjustment :: Money
minNegativeFareAdjustment = -1000

minNegativeFareAdjustmentAmount :: HighPrecMoney
minNegativeFareAdjustmentAmount = -1000.0

validateDSelectReq :: Validate DSelectReq
validateDSelectReq DSelectReq {..} =
  sequenceA_
    [ validateField "customerExtraFee" customerExtraFee $ InMaybe $ InRange @Money 1 100000,
      whenJust customerExtraFeeWithCurrency $ \obj ->
        validateObject "customerExtraFeeWithCurrency" obj $ \obj' ->
          validateField "amount" obj'.amount $ InRange @HighPrecMoney 1.0 100000.0,
      validateField "negativeFareAdjustment" negativeFareAdjustment $ InMaybe $ InRange @Money minNegativeFareAdjustment 0,
      validateField "selectedOffers" selectedOffers $ InMaybe $ UniqueField @"estimateId",
      validatePassengerLuggageCounts (numberOfPassengers, numberOfCheckInBags, numberOfCabinBags),
      whenJust negativeFareAdjustmentWithCurrency $ \obj ->
        validateObject "negativeFareAdjustmentWithCurrency" obj $ \obj' ->
          validateField "amount" obj'.amount $ InRange @HighPrecMoney minNegativeFareAdjustmentAmount 0.0,
      whenJust deliveryDetails $ \(DTDD.DeliveryDetails {..}) ->
        sequenceA_
          [ validateObject "senderDetails" senderDetails validatePersonDetails,
            validateObject "receiverDetails" receiverDetails validatePersonDetails,
            validateField "parcelQuantity" parcelQuantity $ InMaybe $ InRange @Int 1 100000
          ]
    ]

validatePersonDetails :: Validate DTDD.PersonDetails
validatePersonDetails DTDD.PersonDetails {..} =
  sequenceA_
    [ validateField "phoneNumber" phoneNumber P.mobileNumber,
      whenJust countryCode $ \cc -> validateField "countryCode" cc P.mobileCountryCode
    ]

data DSelectRes = DSelectRes
  { searchRequest :: DSearchReq.SearchRequest,
    estimate :: DEstimate.Estimate,
    remainingEstimateBppIds :: [Id DEstimate.BPPEstimate],
    providerId :: Text,
    providerUrl :: BaseUrl,
    variant :: DV.VehicleVariant,
    customerExtraFee :: Maybe Money,
    customerExtraFeeWithCurrency :: Maybe PriceAPIEntity,
    negativeFareAdjustment :: Maybe Money,
    negativeFareAdjustmentWithCurrency :: Maybe PriceAPIEntity,
    merchant :: DM.Merchant,
    city :: Context.City,
    billingCategory :: BillingCategory,
    autoAssignEnabled :: Bool,
    isPetRide :: Maybe Bool,
    phoneNumber :: Maybe Text,
    -- | Customer display name, sent to value-add-NP BPPs in select
    -- (fulfillment.customer.person) for the one-shot assignment flow.
    riderName :: Maybe Text,
    isValueAddNP :: Bool,
    isAdvancedBookingEnabled :: Bool,
    isMultipleOrNoDeviceIdExist :: Maybe Bool,
    toUpdateDeviceIdInfo :: Bool,
    tripCategory :: Maybe TripCategory,
    disabilityDisable :: Maybe Bool,
    selectResDetails :: Maybe DSelectResDetails,
    preferSafetyPlus :: Bool,
    driverPreference :: Maybe [Text],
    mbJourneyId :: Maybe (Id DJ.Journey),
    paymentMethodInfo :: Maybe DMPM.PaymentMethodInfo,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    paymentChargeDetails :: Maybe PaymentCharge.PaymentChargeDetails,
    estimateOfferDiscounts :: [PaymentCharge.EstimateOfferDiscount],
    paymentMode :: Maybe DMPM.PaymentMode,
    emailDomain :: Maybe Text,
    customerRating :: Maybe Centesimal,
    customerTotalRatings :: Int,
    customerGender :: DPerson.Gender,
    numberOfPassengers :: Maybe Int,
    numberOfCheckInBags :: Maybe Int,
    numberOfCabinBags :: Maybe Int
  }

data DSelectResDetails = DSelectResDelivery DParcel.ParcelDetails

newtype DSelectResultRes = DSelectResultRes
  { selectTtl :: Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data QuotesResultResponse = QuotesResultResponse
  { selectedQuotes :: Maybe SelectListRes,
    bookingId :: Maybe (Id Booking), -- DEPRECATED
    batchConfig :: Maybe SharedRedisKeys.BatchConfig,
    bookingIdV2 :: Maybe (Id Booking)
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype SelectListRes = SelectListRes
  { selectedQuotes :: [QuoteAPIEntity]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

select :: SelectFlow m r c => Id DPerson.Person -> Id DEstimate.Estimate -> DSelectReq -> m DSelectRes
select personId estimateId req = do
  now <- getCurrentTime
  estimate <- QEstimate.findById estimateId >>= fromMaybeM (EstimateDoesNotExist estimateId.getId)
  when (estimate.validTill < now) $ throwError (InvalidRequest $ "Estimate expired " <> show estimate.id) -- select validation check
  select2 personId estimateId req Nothing

select2 :: SelectFlow m r c => Id DPerson.Person -> Id DEstimate.Estimate -> DSelectReq -> Maybe (DJ.Journey, DJL.JourneyLeg) -> m DSelectRes
select2 personId estimateId req@DSelectReq {..} mbJourneyLegData = do
  runRequestValidation validateDSelectReq req
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  when (not (fromMaybe False person.businessProfileVerified) && billingCategory == Just BUSINESS) $ throwError (InvalidRequest "Business profile not verified for business billing category")
  merchant <- QM.findById person.merchantId >>= fromMaybeM (MerchantNotFound person.merchantId.getId)
  SPayment.validatePaymentInstrument merchant paymentInstrument paymentMethodId
  estimate <- QEstimate.findById estimateId >>= fromMaybeM (EstimateDoesNotExist estimateId.getId)
  Metrics.startGenericLatencyMetrics Metrics.SELECT_TO_SEND_REQUEST estimate.requestId.getId
  let searchRequestId = estimate.requestId
  remainingEstimates <- catMaybes <$> (QEstimate.findById `mapM` filter ((/=) estimate.id) (fromMaybe [] otherSelectedEstimates))
  unless (all (\e -> e.requestId == searchRequestId) remainingEstimates) $ throwError (InvalidRequest "All selected estimate should belong to same search request")
  whenJust selectedOffers $ \estimateOffers ->
    unless (all ((`elem` ((.id) <$> (estimate : remainingEstimates))) . (.estimateId)) estimateOffers) $ throwError (InvalidRequest "selectedOffers names an estimate that is not selected")
  validatePassengerLuggageFit numberOfPassengers numberOfCheckInBags numberOfCabinBags (estimate : remainingEstimates)
  let remainingEstimateBppIds = remainingEstimates <&> (.bppEstimateId)
  isValueAddNP <- CQVNP.isValueAddNP estimate.providerId
  phoneNumber <- bool (pure Nothing) (getPhoneNo person) isValueAddNP
  searchRequest <- QSearchRequest.findById searchRequestId >>= fromMaybeM (SearchRequestDoesNotExist searchRequestId.getId)
  -- The counts are kept on the search request, for the booking, only when every selected estimate has the feature on.
  let isPassengerLuggageKept = all (\selected -> selected.luggageFitEnabled == Just True) (estimate : remainingEstimates)
      (keptPassengers, keptCheckInBags, keptCabinBags) = if isPassengerLuggageKept then (numberOfPassengers, numberOfCheckInBags, numberOfCabinBags) else (Nothing, Nothing, Nothing)
  when ((keptPassengers, keptCheckInBags, keptCabinBags) /= (searchRequest.numberOfPassengers, searchRequest.numberOfCheckInBags, searchRequest.numberOfCabinBags)) $
    QSearchRequest.updatePassengerLuggage keptPassengers keptCheckInBags keptCabinBags searchRequest.id
  -- Rescheduling goes through static quotes only (confirm), where the old booking stays until its
  -- replacement is confirmed; a driver-offer select would have to give the old booking up first.
  when (isJust searchRequest.rescheduledFromBookingId) $ throwError RescheduleNotSupportedForTripType
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = searchRequest.merchantOperatingCityId.getId}) Nothing
  when (disabilityDisable == Just True) $ QSearchRequest.updateDisability searchRequest.id Nothing
  -- Do this before anything is dispatched to the provider: from here on the address is
  -- what the driver is sent to.
  when (isJust searchRequest.parentSearchRequestId) $
    updateSuggestedLocationAddresses personId person.merchantId riderConfig searchRequest req
  let merchantOperatingCityId = searchRequest.merchantOperatingCityId

  city <- CQMOC.findById merchantOperatingCityId >>= fmap (.city) . fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
  paymentChargeDetails <- Settlement.resolvePaymentChargeDetails merchantOperatingCityId paymentInstrument
  let mbCustomerExtraFee = (mkPriceFromAPIEntity <$> req.customerExtraFeeWithCurrency) <|> (mkPriceFromMoney Nothing <$> req.customerExtraFee)
  let mbNegativeFareAdjustment = (mkPriceFromAPIEntity <$> req.negativeFareAdjustmentWithCurrency) <|> (mkPriceFromMoney Nothing <$> req.negativeFareAdjustment)
  Kernel.Prelude.whenJust req.customerExtraFeeWithCurrency $ \reqWithCurrency -> do
    unless (estimate.estimatedFare.currency == reqWithCurrency.currency) $
      throwError $ InvalidRequest "Invalid currency"
  dselectResDetails <-
    DEstimate.tripCategory estimate & \case
      Just (Trip.Delivery _) -> do
        parcelDetails <- QParcel.findBySearchRequestId searchRequest.id
        return $ DSelectResDelivery <$> parcelDetails
      _ -> pure Nothing
  let lastUsedVehicleServiceTiers = insertVehicleServiceTierAndCategory (maybe 5 (.noOfRideRequestsConfig) riderConfig) estimate.vehicleServiceTierType person.lastUsedVehicleServiceTiers
  let lastUsedVehicleCategories = insertVehicleServiceTierAndCategory (maybe 5 (.noOfRideRequestsConfig) riderConfig) (fromMaybe DVCT.AUTO_RICKSHAW estimate.vehicleCategory) person.lastUsedVehicleCategories
  let toUpdateDeviceIdInfo =
        if fromMaybe False (riderConfig >>= (.isDeviceIdCheckDisabled))
          then False
          else (fromMaybe 0 person.totalRidesCount) == 0
  isMultipleOrNoDeviceIdExist <-
    maybe
      (return Nothing)
      ( \deviceId -> do
          if toUpdateDeviceIdInfo
            then do
              personsWithSameDeviceId <- QP.findAllByDeviceId (Just deviceId)
              return $ Just (length personsWithSameDeviceId > 1)
            else return Nothing
      )
      person.deviceId

  let mbUpdatedJourneyData =
        mbJourneyLegData <&> \(journey, journeyLeg) ->
          ( journey {DJ.status = DJ.INPROGRESS},
            journeyLeg {DJL.legPricingId = Just estimate.id.getId, DJL.legSearchId = Just searchRequest.id.getId}
          )

  -- Select Transaction
  -- Check and capture pending payments BEFORE driver allocation
  when merchant.onlinePayment $ do
    whenJust paymentMethodId $ \pmId ->
      SPayment.updateDefaultPersonPaymentMethodId person pmId -- Make payment method as default payment method for customer
    Dues.guardNewRide person

  merchantPaymentMethod <- maybe (return Nothing) (\pmId -> getOneConfig (MerchantPaymentMethodDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, configId = Just pmId}) (Just (maybeToList <$> QMPM.findById (Id pmId)))) req.paymentMethodId
  let paymentMethodInfo = mkPaymentMethodInfo <$> merchantPaymentMethod
  when (maybe False Trip.isDeliveryTrip (DEstimate.tripCategory estimate)) $ do
    validDeliveryDetails <- deliveryDetails & fromMaybeM (InvalidRequest "Delivery details not found for trip category Delivery")
    updateRequiredDeliveryDetails searchRequestId searchRequest.merchantId searchRequest.merchantOperatingCityId validDeliveryDetails
    let senderLocationId = searchRequest.fromLocation.id
    receiverLocationId <- (searchRequest.toLocation <&> (.id)) & fromMaybeM (InvalidRequest "Receiver location not found for trip category Delivery")
    let senderLocationAddress = validDeliveryDetails.senderDetails.address
        receiverLocationAddress = validDeliveryDetails.receiverDetails.address
    QLoc.updateInstructionsAndExtrasById senderLocationAddress.instructions senderLocationAddress.extras senderLocationId
    QLoc.updateInstructionsAndExtrasById receiverLocationAddress.instructions receiverLocationAddress.extras receiverLocationId
    QSearchRequest.updateInitiatedBy (Just $ Trip.DeliveryParty validDeliveryDetails.initiatedAs) searchRequestId
  QP.updateLastUsedVehicleServiceTiersAndCategories lastUsedVehicleServiceTiers lastUsedVehicleCategories personId
  mbPickupZone :: Maybe DSpecialLocation.SpecialLocation <- QSpecialLocation.findSpecialLocationByLatLong' (LatLong searchRequest.fromLocation.lat searchRequest.fromLocation.lon)
  let isDriverSelectionEnabledInZone = fromMaybe True (mbPickupZone >>= (.isDriverSelectionEnabled))
  let finalAutoAssignEnabled = autoAssignEnabled || not isDriverSelectionEnabledInZone
      finalAutoAssignEnabledV2 = if isDriverSelectionEnabledInZone then autoAssignEnabledV2 else Just True
  QSearchRequest.updateMultipleByRequestId searchRequestId finalAutoAssignEnabled (fromMaybe False finalAutoAssignEnabledV2) isAdvancedBookingEnabled
  QPFS.updateStatus searchRequest.riderId DPFS.WAITING_FOR_DRIVER_OFFERS {estimateId = estimateId, otherSelectedEstimates, validTill = searchRequest.validTill, providerId = Just estimate.providerId, tripCategory = estimate.tripCategory, searchRequestId = Just searchRequest.id}
  QEstimate.updateStatus DEstimate.DRIVER_QUOTE_REQUESTED estimateId
  -- Each estimate is priced with its own offer. It keeps that offer only when the offer is listed for its tier, so a tier
  -- the offer does not cover is booked without it.
  selectedEstimateDiscounts <- forM (estimate : remainingEstimates) $ \selectedEstimate -> do
    let requestedOfferId = case selectedOffers of
          Just estimateOffers -> (.offerId) <$> find (\estimateOffer -> estimateOffer.estimateId == selectedEstimate.id) estimateOffers
          Nothing -> selectedOfferId
    -- An offer whose terms or pricing cannot be read is not booked, since it cannot be checked against the tier.
    mbOfferTerms <- forM requestedOfferId $ \offerId ->
      withTryCatch "selectOfferTerms" (SOffer.fixedPriceTerms offerId) >>= \case
        Left err -> Nothing <$ logError ("Failed to look up the fixed-price terms of offer " <> offerId <> ", so it is not booked: " <> show err)
        Right terms -> pure (Just (offerId, terms))
    let offerTerms = join mbOfferTerms >>= snd
        offerIncludedCharges = (.includedCharges) <$> offerTerms
        offerRedemptionMethod = offerTerms >>= (.driverRedemptionMethod)
    (estimateOfferId, discount) <- case join mbOfferTerms of
      Nothing -> pure (Nothing, Nothing)
      Just (offerId, _) -> do
        fareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback selectedEstimate.id.getId DFareBreakup.ESTIMATE (pure [])
        let (fareCtx, offerBaseAmount) = SOffer.offerFareCtx selectedEstimate.fareSettlementType selectedEstimate.estimatedTotalFare.amount fareBreakups
            offerBasePrice = mkPrice (Just selectedEstimate.estimatedTotalFare.currency) offerBaseAmount
        offerResult <- withTryCatch "selectOfferDiscount" $ SOffer.getSelectedOfferDetailsWithBasket searchRequest.merchantId personId merchantOperatingCityId DOrder.RideHailing (show selectedEstimate.vehicleServiceTierType) offerBasePrice offerId offerIncludedCharges fareCtx Nothing Nothing (Just (SOffer.SearchOf searchRequest))
        case offerResult of
          Left err -> do
            logError $ "Failed to compute selected offer discount for estimateId " <> selectedEstimate.id.getId <> ", so it is booked without the offer: " <> show err
            pure (Nothing, Nothing)
          Right mbOffer -> pure (offerId <$ mbOffer, mfilter (> 0) ((.discountAmount) . snd <$> mbOffer))
    let estimateIncludedCharges = offerIncludedCharges <* estimateOfferId
    QEstimate.updateSelectedOfferId estimateOfferId discount estimateIncludedCharges selectedEstimate.id
    pure (selectedEstimate.bppEstimateId, discount, estimateIncludedCharges, offerRedemptionMethod, estimateOfferId)
  -- A fixed price that saves nothing at select still goes to the driver side, so the driver side re-prices it at ride end.
  let estimateOfferDiscounts = [PaymentCharge.EstimateOfferDiscount bppEstimateId.getId discount includedCharges (show <$> redemptionMethod) offerId | (bppEstimateId, mbDiscount, includedCharges, redemptionMethod, offerId) <- selectedEstimateDiscounts, discount <- maybeToList (mbDiscount <|> (0 <$ includedCharges))]
  QDOffer.updateStatus DDO.INACTIVE estimateId
  when (isJust mbCustomerExtraFee || isJust mbNegativeFareAdjustment || isJust req.paymentMethodId || isJust req.paymentInstrument) $ do
    void $ QSearchRequest.updateCustomerExtraFeeAndPaymentMethod searchRequest.id mbCustomerExtraFee mbNegativeFareAdjustment req.paymentMethodId req.paymentInstrument
  when (isJust req.isPetRide) $ do
    QSearchRequest.updatePetRide req.isPetRide searchRequest.id
  whenJust mbUpdatedJourneyData $ \(journey, journeyLeg) -> do
    QJourney.updateByPrimaryKey journey
    QJourneyLeg.updateByPrimaryKey journeyLeg
  let emailToUse = if billingCategory == Just BUSINESS then person.businessEmail else person.email
  decryptedEmail <- mapM decrypt emailToUse
  let emailDomain = T.strip . snd <$> (decryptedEmail >>= (\e -> if T.isInfixOf "@" e then Just (T.breakOn "@" e) else Nothing))
  let emailDomain' = T.drop 1 <$> emailDomain -- drop the leading '@'
  pure
    DSelectRes
      { providerId = estimate.providerId,
        providerUrl = estimate.providerUrl,
        variant = DV.castServiceTierToVariant estimate.vehicleServiceTierType, -- TODO: fix later
        isAdvancedBookingEnabled = fromMaybe False isAdvancedBookingEnabled,
        tripCategory = estimate.tripCategory,
        selectResDetails = dselectResDetails,
        preferSafetyPlus = fromMaybe False preferSafetyPlus,
        driverPreference = driverPreference,
        mbJourneyId = (\(journey, _) -> journey.id) <$> mbUpdatedJourneyData,
        paymentMethodInfo = paymentMethodInfo,
        billingCategory = fromMaybe PERSONAL billingCategory,
        paymentMode = person.paymentMode,
        emailDomain = emailDomain',
        riderName = bool Nothing person.firstName isValueAddNP,
        customerRating = person.rating,
        customerTotalRatings = person.totalRatings,
        customerGender = person.gender,
        customerExtraFee = (.amountInt) <$> mbCustomerExtraFee,
        customerExtraFeeWithCurrency = mkPriceAPIEntity <$> mbCustomerExtraFee,
        autoAssignEnabled = finalAutoAssignEnabled,
        ..
      }
  where
    getPhoneNo :: EncFlow m r => DPerson.Person -> m (Maybe (UnencryptedItem (EncryptedHashed Text)))
    getPhoneNo person = do
      mapM decrypt person.mobileNumber

-- | Names the endpoints of a walk-and-save search the customer has just committed to.
--
-- A shadow search's moved endpoint starts out carrying the address of the customer's own
-- pickup or drop. That is deliberate: the point is a short walk away, so the address is
-- close enough to show next to a fare, and naming it properly would have put a
-- reverse-geocode on /rideSearch, which the suggestion has to stay out of the way of.
--
-- Selecting is where that stops being good enough — the address is about to become where a
-- driver is sent and what the receipt says. The app geocodes the markers it draws, so it
-- normally sends the names in with the selection; when it does not, they are resolved here.
-- Only the end that actually moved is touched, since the other is still exactly what the
-- customer typed.
updateSuggestedLocationAddresses ::
  SelectFlow m r c =>
  Id DPerson.Person ->
  Id DM.Merchant ->
  Maybe DRC.RiderConfig ->
  DSearchReq.SearchRequest ->
  DSelectReq ->
  m ()
updateSuggestedLocationAddresses personId merchantId mbRiderConfig searchRequest req = do
  when (isJust searchRequest.betterPointWalkToPickup) $
    setAddress searchRequest.fromLocation req.suggestedPickupAddress
  whenJust ((,) <$> searchRequest.betterPointWalkFromDrop <*> searchRequest.toLocation) $ \(_, toLocation) ->
    setAddress toLocation req.suggestedDropAddress
  where
    -- The app geocodes the markers it draws, so a name normally arrives with the selection
    -- and nothing is looked up. Resolving one it did not send costs a map call on the
    -- booking path, so the city has to ask for it.
    resolvePlaceName = maybe False (fromMaybe False . (.betterPointResolvePlaceNameOnSelect)) mbRiderConfig

    setAddress location mbAddress = do
      -- 'reverseGeocodeAddress' answers from the place-name cache when it can and returns
      -- Nothing rather than throwing -- the customer's own address is still on the
      -- location, and a worse name beats failing the selection.
      mbResolved <- case mbAddress of
        Just address -> pure (Just address)
        Nothing
          | resolvePlaceName -> LAE.reverseGeocodeAddress personId merchantId (LatLong location.lat location.lon)
          | otherwise -> pure Nothing
      whenJust mbResolved $ \address ->
        -- Carry over what the customer attached to the ride rather than to the place: a
        -- note for the driver is about this booking, and no geocoder knows it.
        QLoc.updateAddress address {DLA.instructions = location.address.instructions, DLA.extras = location.address.extras} location.id

--DEPRECATED
selectList :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Id DEstimate.Estimate -> m SelectListRes
selectList estimateId = do
  estimate <- runInReplica $ QEstimate.findById estimateId >>= fromMaybeM (EstimateDoesNotExist estimateId.getId)
  when (UEstimate.isCancelled estimate.status) $ throwError $ EstimateCancelled estimate.id.getId
  selectedQuotes <- runInReplica $ QQuote.findAllByEstimateId estimateId DDO.ACTIVE
  bppDetailList <- forM ((.providerId) <$> selectedQuotes) (\bppId -> CQBPP.findBySubscriberIdAndDomain bppId Context.MOBILITY >>= fromMaybeM (InternalError $ "BPP details not found for providerId:-" <> bppId <> "and domain:-" <> show Context.MOBILITY))
  isValueAddNPList <- forM bppDetailList $ \bpp -> CQVAN.isValueAddNP bpp.subscriberId
  SelectListRes <$> mkQAPIEntityList Nothing selectedQuotes bppDetailList isValueAddNPList

selectResult :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Id DEstimate.Estimate -> m QuotesResultResponse
selectResult estimateId = do
  estimate <- runInReplica $ QEstimate.findById estimateId >>= fromMaybeM (EstimateDoesNotExist estimateId.getId)
  batchConfig <- SharedRedisKeys.getBatchConfig estimate.requestId.getId
  res <- runMaybeT $ do
    when (UEstimate.isCancelled estimate.status) $ MaybeT $ throwError $ EstimateCancelled estimate.id.getId
    booking <- MaybeT . runInReplica $ QBooking.findByTransactionIdAndStatus estimate.requestId.getId [NEW, CONFIRMED, TRIP_ASSIGNED, AWAITING_REASSIGNMENT, CANCELLED]
    let bookingId = if booking.status == TRIP_ASSIGNED then Just booking.id else Nothing
    let bookingIdV2 = Just booking.id
    return $ QuotesResultResponse {selectedQuotes = Nothing, ..}
  case res of
    Just r -> pure r
    Nothing -> do
      selectedQuotes <- runInReplica $ QQuote.findAllQuotesBySRId estimate.requestId DDO.ACTIVE
      bppDetailList <- forM ((.providerId) <$> selectedQuotes) (\bppId -> CQBPP.findBySubscriberIdAndDomain bppId Context.MOBILITY >>= fromMaybeM (InternalError $ "BPP details not found for providerId:-" <> bppId <> "and domain:-" <> show Context.MOBILITY))
      isValueAddNPList <- forM bppDetailList $ \bpp -> CQVAN.isValueAddNP bpp.subscriberId
      quoteEntities <- mkQAPIEntityList Nothing selectedQuotes bppDetailList isValueAddNPList
      return $ QuotesResultResponse {bookingId = Nothing, bookingIdV2 = Nothing, selectedQuotes = Just $ SelectListRes quoteEntities, ..}

updateRequiredDeliveryDetails :: SelectFlow m r c => Id DSearchReq.SearchRequest -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> DTDD.DeliveryDetails -> m ()
updateRequiredDeliveryDetails searchRequestId merchantId merchantOperatingCityId deliveryDetails = do
  senderPartyId <- Reg.createPersonWithPhoneNumber merchantId (deliveryDetails.senderDetails.phoneNumber) (deliveryDetails.senderDetails.countryCode)
  receiverPartyId <- Reg.createPersonWithPhoneNumber merchantId (deliveryDetails.receiverDetails.phoneNumber) (deliveryDetails.receiverDetails.countryCode)
  let parcelType = fromMaybe (DParcel.Others "Unknown") deliveryDetails.parcelType
      quantity = deliveryDetails.parcelQuantity
  -- restrict here only as why send request to driver and restrict later during booking
  isActiveBookingPresentForAnyParty <- anyM (\partyId -> isJust <$> QBooking.findLatestSelfAndPartyBookingByRiderId partyId) [senderPartyId, receiverPartyId]
  when isActiveBookingPresentForAnyParty $ throwError $ InvalidRequest "ACTIVE_BOOKING_PRESENT_FOR_OTHER_INVOLVED_PARTIES"
  senderSpId <- Id <$> generateGUID
  receiverSpId <- Id <$> generateGUID
  now <- getCurrentTime
  let senderParty =
        DSRPL.SearchRequestPartiesLink
          { id = senderSpId,
            partyId = senderPartyId,
            partyName = deliveryDetails.senderDetails.name,
            partyType = Trip.DeliveryParty Trip.Sender,
            searchRequestId = searchRequestId,
            createdAt = now,
            updatedAt = now
          }
  let receiverParty =
        DSRPL.SearchRequestPartiesLink
          { id = receiverSpId,
            partyId = receiverPartyId,
            partyName = deliveryDetails.receiverDetails.name,
            partyType = Trip.DeliveryParty Trip.Receiver,
            searchRequestId = searchRequestId,
            createdAt = now,
            updatedAt = now
          }
  QSRPL.createMany [senderParty, receiverParty]
  QParcel.create $ DParcel.ParcelDetails {createdAt = now, updatedAt = now, ..}

insertVehicleServiceTierAndCategory :: (Eq a) => Int -> a -> [a] -> [a]
insertVehicleServiceTierAndCategory n newVehicle currentList =
  let updated = currentList ++ [newVehicle]
   in drop (length updated - max 0 n) updated

data MultimodalSelectRes = MultimodalSelectRes
  { journeyId :: Maybe (Id DJ.Journey),
    result :: Text
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)
