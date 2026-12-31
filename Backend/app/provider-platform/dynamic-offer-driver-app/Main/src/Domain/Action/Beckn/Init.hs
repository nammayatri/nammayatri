{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.Init where

import BecknV2.OnDemand.Settlement (PaymentChargeDetails)
import qualified BecknV2.OnDemand.Types as Spec
-- import qualified Domain.Action.UI.DemandHotspots as DemandHotspots
import Data.List (findIndex)
import Domain.Types
import qualified Domain.Types.AddOnConfig as DAddOnConfig
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.ConditionalCharges as DTCC
import qualified Domain.Types.DeliveryDetails as DTDD
import qualified Domain.Types.DeliveryPersonDetails as DTDPD
import qualified Domain.Types.DriverQuote as DDQ
import qualified Domain.Types.Exophone as DExophone
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.FarePolicy as DFarePolicy
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.MerchantPaymentMethod as MerchantPaymentMethodD (MerchantPaymentMethodD (..))
import qualified Domain.Types.Quote as DQ
import qualified Domain.Types.RiderDetails as DRD
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Domain.Types.SharedRoute (SharedRunSpec, perSeatKey)
import qualified Domain.Types.Trip as DTrip
import qualified Domain.Types.VehicleServiceTier as Fields
import qualified Domain.Types.VehicleVariant as Veh
import Kernel.Beam.Functions
import qualified Kernel.External.Maps as Maps
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Randomizer (getRandomElement)
import Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import Lib.SessionizerMetrics.Types.Event
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.AddOn as SAddOn
import SharedLogic.Cancel
import SharedLogic.External.LocationTrackingService.Types (HasLocationService)
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.MetricsLabels as SML
import qualified SharedLogic.PassengerLuggage as SPL
import qualified SharedLogic.RiderDetails as SRD
import SharedLogic.Settlement (driverTaxRates)
import qualified SharedLogic.SpecialZoneDriverDemand as SpecialZoneDriverDemand
import qualified SharedLogic.Type as SLT
import qualified Storage.CachedQueries.Exophone as CQExophone
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverQuote as QDQuote
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Location as QLoc
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchTry as QST
import qualified Storage.Queries.Transformers.Booking as TBooking
import Tools.Error
import Tools.Event
import qualified Tools.Fields as Fields
-- import qualified Tools.Maps as Maps
import qualified Tools.Maps as TMaps
import qualified Tools.Metrics.ARDUBPPMetrics as BPPMetrics

data FulfillmentId = QuoteId (Id DQ.Quote) | DriverQuoteId (Id DDQ.DriverQuote)

data InitReq = InitReq
  { fulfillmentId :: FulfillmentId,
    vehicleVariant :: Veh.VehicleVariant,
    bapId :: Text,
    bapUri :: BaseUrl,
    bapCity :: Context.City,
    bapCountry :: Context.Country,
    maxEstimatedDistance :: Maybe HighPrecMeters,
    paymentMethodInfo :: Maybe DMPM.PaymentMethodInfo,
    bppSubscriberId :: Maybe Text,
    riderPhoneNumber :: Text,
    mbRiderName :: Maybe Text,
    estimateId :: Text,
    initReqDetails :: Maybe InitReqDetails,
    isAdvanceBookingEnabled :: Maybe Bool,
    isInsured :: Maybe Bool,
    insuredAmount :: Maybe Text,
    paymentMode :: Maybe DMPM.PaymentMode,
    paymentStatus :: Maybe Text, -- payment.status as sent by the BAP at init; stored on the booking and echoed back
    displayBookingId :: Maybe Text,
    riderGender :: Maybe Text,
    discountAmount :: Maybe HighPrecMoney,
    fixedPriceIncludedCharges :: Maybe [Text],
    fixedPriceRedemptionMethod :: Maybe DOffer.DriverRedemptionMethod,
    paymentChargeDetails :: Maybe PaymentChargeDetails,
    -- | A BAP can select more than one add-on on the same item -- empty when
    -- none was echoed, never a single Maybe.
    addOns :: [Spec.AddOn],
    -- | The group's counts, sent at confirm for quotes, which have no select step.
    numberOfPassengers :: Maybe Int,
    numberOfCheckInBags :: Maybe Int,
    numberOfCabinBags :: Maybe Int,
    -- | A seat on a shared-route run: the run the seat is on (tag group SHARED_RUN_INFO). The run is made from the
    -- first seat's init (API.Beckn.Init, SharedLogic.SharedRoute.Run.ensureRunFromInit); its quote is the item.
    sharedRun :: Maybe SharedRunSpec,
    -- | The fulfillment's start and end as the BAP sent them: a seat's own pickup and drop, which price the seat
    -- (the run's fare policy priced for one seat, Domain.Action.Beckn.Init.handler); the quote's pickup and drop otherwise
    pickupPoint :: Maybe LatLong,
    dropPoint :: Maybe LatLong
  }

data InitReqDetails = InitReqDeliveryDetails DTDD.DeliveryDetails

-- | What an init was validated against: a driver's quote (dynamic offer), a static quote, or a shared-route run's quote
-- with the run's one booking, which every seat's init binds to.
data ValidatedInitQuote = ValidatedQuote DQ.Quote | ValidatedEstimate DDQ.DriverQuote DST.SearchTry | ValidatedSharedRun DQ.Quote DRB.Booking

data ValidatedInitReq = ValidatedInitReq
  { searchRequest :: DSR.SearchRequest,
    quote :: ValidatedInitQuote
  }

data InitRes = InitRes
  { booking :: DRB.Booking,
    transporter :: DM.Merchant,
    paymentMethodInfo :: Maybe DMPM.PaymentMethodInfo,
    driverName :: Maybe Text,
    driverId :: Maybe Text,
    bppSubscriberId :: Maybe Text,
    riderPhoneNumber :: Text,
    riderName :: Maybe Text,
    vehicleVariant :: Veh.VehicleVariant,
    paymentId :: Text,
    cancellationFee :: Maybe PriceAPIEntity,
    estimateId :: Text,
    riderGender :: Maybe Text,
    -- | The pickup window the on_init says on a scheduled booking (Beckn.ACL.OnInit): the city's scheduled ride buffer.
    scheduleRideBufferTime :: NominalDiffTime
  }

-- | What an init is locked on: its fulfillment, since a quote serves one search. A shared-route run's one quote is inited
-- by every seat on the run, each with its own transaction, so a seat's lock is its own.
initLockScope :: InitReq -> Text -> Text
initLockScope req transactionId = perSeatKey (isJust req.sharedRun) fulfillmentId transactionId
  where
    fulfillmentId = case req.fulfillmentId of
      DriverQuoteId (Id fId) -> fId
      QuoteId (Id fId) -> fId

handler ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    EventStreamFlow m r,
    EncFlow m r,
    HasLocationService m r,
    BPPMetrics.HasBPPMetrics m r,
    HasShortDurationRetryCfg r c,
    HasRequestId r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Redis.HedisLTSFlowEnv r,
    HasField "gateNotifiedKeyShards" r Int,
    BeamFlow m r
  ) =>
  Id DM.Merchant ->
  InitReq ->
  ValidatedInitReq ->
  m InitRes
handler merchantId req validatedReq = do
  transporter <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  now <- getCurrentTime
  paymentId <- generateGUID
  let searchRequest = validatedReq.searchRequest
      riderName = req.mbRiderName
      riderPhoneNumber = req.riderPhoneNumber
  whenJust req.isAdvanceBookingEnabled $ \isAdvanceBookingEnabled' -> do
    QSR.updateIsAdvancedBookingEnabled isAdvanceBookingEnabled' searchRequest.id
  (mbPaymentMethod, paymentUrl) <- fetchPaymentMethodAndUrl searchRequest.merchantOperatingCityId
  (riderDetails, isNewRider) <-
    SRD.getRiderDetails
      searchRequest.currency
      merchantId
      (Just searchRequest.merchantOperatingCityId)
      (fromMaybe "+91" transporter.mobileCountryCode)
      req.riderPhoneNumber
      req.bapId
      False
      Nothing
  when isNewRider $ QRD.create riderDetails
  (booking, driverName, driverId) <-
    case validatedReq.quote of
      ValidatedEstimate driverQuote searchTry -> do
        booking <- buildBooking (mkBuildBookingReq DRB.NEW (Just riderDetails.id) req.mbRiderName) searchRequest driverQuote searchTry.billingCategory driverQuote.id.getId driverQuote.tripCategory now mbPaymentMethod paymentUrl (Just driverQuote.distanceToPickup) req.initReqDetails searchRequest.configInExperimentVersions driverQuote.coinsRewardedOnGoldTierRide driverQuote.preferenceMatchScore (Just driverQuote.searchTryId) (Just driverQuote.durationToPickup) searchTry.emailDomain searchTry.businessEmailDomain driverQuote.isAutoAccepted searchTry.addOnData
        triggerBookingCreatedEvent BookingEventData {booking = booking, personId = driverQuote.driverId, merchantId = transporter.id}
        QRB.createBooking booking
        QFP.updatePaymentCharge driverQuote.fareParams booking.fareParams
        QST.updateStatus DST.COMPLETED (searchTry.id)
        QST.markReallocationOutcome searchTry
        return (booking, Just driverQuote.driverName, Just driverQuote.driverId.getId)
      ValidatedSharedRun _ runBooking -> do
        -- the run's booking stands for the seat; the fare the rider platform is told is the seat's own: the run's fare
        -- policy priced for one seat (SharingParams SeatFare), the rider's stop to their drop, at the run's occupancy
        case (req.pickupPoint, req.dropPoint) of
          (Just pickupPoint, Just dropPoint) -> do
            fullFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback runBooking.quoteId >>= fromMaybeM (InternalError $ "shared run " <> runBooking.id.getId <> " has no fare policy")
            legDistance <- (.distance) <$> TMaps.getDistance merchantId runBooking.merchantOperatingCityId (Just runBooking.id.getId) Maps.GetDistanceReq {origin = pickupPoint, destination = dropPoint, travelMode = Just Maps.CAR, distanceUnit = runBooking.distanceUnit, sourceDestinationMapping = Nothing}
            let runStops = searchRequest.fromLocation : searchRequest.stops <> maybeToList searchRequest.toLocation
                stopIndex point = findIndex (\stop -> getHighPrecMeters (distanceBetweenInMeters point (LatLong stop.lat stop.lon)) <= 30) runStops
                stopsPassed = mfilter (> 0) ((-) <$> stopIndex dropPoint <*> stopIndex pickupPoint)
                sharing = FC.SharingParams {pricedFor = FC.SeatFare, seatsSold = fromMaybe 0 runBooking.numberOfPassengers, seatCapacity = runBooking.vehicleServiceTierSeatingCapacity, seatLegDistance = Just legDistance, seatStopsPassed = stopsPassed}
            seatFareParams <- SFP.calculateFareParametersForFarePolicy fullFarePolicy (Just legDistance) Nothing runBooking.merchantOperatingCityId (Just sharing)
            return (runBooking {DRB.estimatedFare = FC.fareSum seatFareParams Nothing, DRB.fareParams = seatFareParams}, Nothing, Nothing)
          _ -> return (runBooking, Nothing, Nothing)
      ValidatedQuote validatedQuote -> do
        (searchRequestWithLuggage, quote) <- applyPassengerLuggageToQuote req searchRequest validatedQuote
        booking <- buildBooking (mkBuildBookingReq DRB.NEW (Just riderDetails.id) req.mbRiderName) searchRequestWithLuggage quote SLT.PERSONAL quote.id.getId quote.tripCategory now mbPaymentMethod paymentUrl Nothing req.initReqDetails searchRequest.configInExperimentVersions Nothing Nothing Nothing Nothing Nothing Nothing Nothing quote.addOnData
        QRB.createBooking booking
        QFP.updatePaymentCharge quote.fareParams booking.fareParams
        cityLabel <- SML.getCityLabel searchRequest.merchantOperatingCityId
        distanceEdges <- SML.getDistanceBucketEdges searchRequest.merchantOperatingCityId
        let (pickupZone, dropZone) = SML.specialZoneLabels booking.area
        BPPMetrics.incrementRiderAcceptanceCount
          transporter.shortId.getShortId
          cityLabel
          (show booking.vehicleServiceTier)
          "special_zone"
          (SML.distanceBucketLabel distanceEdges booking.estimatedDistance)
          pickupZone
          dropZone
        return (booking, Nothing, Nothing)
  -- Special zone driver demand pipeline: fires for BOTH estimate-based (normal Select → Init)
  -- and quote-based (special zone OTP direct Init) flows. Moved here from Select.hs because
  -- special zone OTP rides skip Select entirely — the customer confirms a quote from on_search.
  logDebug $
    "Init pickupZoneGateId=" <> show searchRequest.pickupZoneGateId
      <> " pickupGateId="
      <> show searchRequest.pickupGateId
      <> " vehicleServiceTier="
      <> show booking.vehicleServiceTier
      <> " searchRequestId="
      <> searchRequest.id.getId
  whenJust searchRequest.pickupZoneGateId $ \pickupZoneGateId -> do
    let serviceTier = booking.vehicleServiceTier
        vehicleVariant = Veh.castServiceTierToVariant serviceTier
    logInfo $
      "Firing special zone demand pipeline from Init for gateId=" <> pickupZoneGateId
        <> " variant="
        <> show vehicleVariant
        <> " serviceTier="
        <> show serviceTier
        <> " searchRequestId="
        <> searchRequest.id.getId
    fork "specialZoneDriverDemandPipeline" $
      SpecialZoneDriverDemand.runDemandCheckForVariants
        searchRequest.merchantOperatingCityId
        merchantId
        booking.id.getId
        pickupZoneGateId
        [(show vehicleVariant, serviceTier)]
  -- Search stays in the hotspot until the ride starts.
  -- fork "Updating Demand Hotspots on booking" $ do
  --   let lat = searchRequest.fromLocation.lat
  --       lon = searchRequest.fromLocation.lon
  --       merchantOpCityId = searchRequest.merchantOperatingCityId
  --   transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  --   DemandHotspots.removeDemandHotspot searchRequest.id merchantOpCityId transporterConfig (Maps.LatLong lat lon) Nothing False
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = searchRequest.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound searchRequest.merchantOperatingCityId.getId)
  let paymentMethodInfo = req.paymentMethodInfo
      bppSubscriberId = req.bppSubscriberId
      estimateId = req.estimateId
      cancellationFee = Nothing
      riderGender = req.riderGender
      scheduleRideBufferTime = transporterConfig.scheduleRideBufferTime
  pure InitRes {vehicleVariant = req.vehicleVariant, ..}
  where
    mkBuildBookingReq initialStatus' riderId' riderName' =
      BuildBookingReq
        { merchantId = merchantId,
          bapId = req.bapId,
          bapCity = Just req.bapCity,
          bapCountry = Just req.bapCountry,
          maxEstimatedDistance = req.maxEstimatedDistance,
          estimateId = req.estimateId,
          isInsured = req.isInsured,
          insuredAmount = req.insuredAmount,
          displayBookingId = req.displayBookingId,
          discountAmount = req.discountAmount,
          fixedPriceIncludedCharges = req.fixedPriceIncludedCharges,
          fixedPriceRedemptionMethod = req.fixedPriceRedemptionMethod,
          selectedOfferId = Nothing,
          paymentChargeDetails = req.paymentChargeDetails,
          paymentStatus = req.paymentStatus,
          initialStatus = initialStatus',
          riderId = riderId',
          riderName = riderName'
        }
    fetchPaymentMethodAndUrl merchantOpCityId = do
      mbPaymentMethod <- forM req.paymentMethodInfo $ \paymentMethodInfo -> do
        allPaymentMethods <-
          CQMPM.findAllByMerchantOpCityId merchantOpCityId
        let mbPaymentMethod = find (compareMerchantPaymentMethod (DMPM.bookablePaymentMethodInfo paymentMethodInfo)) allPaymentMethods
        paymentMethod <- mbPaymentMethod & fromMaybeM (InvalidRequest "Payment method not allowed")
        -- Keep the requested instrument: Online books against the UPI method but stays Online on the booking.
        pure paymentMethod {MerchantPaymentMethodD.paymentInstrument = paymentMethodInfo.paymentInstrument}
      pure (mbPaymentMethod, Nothing) -- TODO : Remove paymentUrl from here altogether

-- | Formerly-closure-captured inputs of buildBooking, so both Beckn init and the
-- one-shot assignment path (SharedLogic.OneShotAssign) can build a booking. One-shot
-- creates the row directly in its final state (TRIP_ASSIGNED, rider fields set).
data BuildBookingReq = BuildBookingReq
  { merchantId :: Id DM.Merchant,
    bapId :: Text,
    bapCity :: Maybe Context.City,
    bapCountry :: Maybe Context.Country,
    maxEstimatedDistance :: Maybe HighPrecMeters,
    estimateId :: Text,
    isInsured :: Maybe Bool,
    insuredAmount :: Maybe Text,
    displayBookingId :: Maybe Text,
    discountAmount :: Maybe HighPrecMoney,
    fixedPriceIncludedCharges :: Maybe [Text],
    fixedPriceRedemptionMethod :: Maybe DOffer.DriverRedemptionMethod,
    selectedOfferId :: Maybe Text,
    paymentChargeDetails :: Maybe PaymentChargeDetails,
    paymentStatus :: Maybe Text, -- payment.status the BAP sent (Nothing => NOT_PAID on the wire)
    initialStatus :: DRB.BookingStatus,
    riderId :: Maybe (Id DRD.RiderDetails),
    riderName :: Maybe Text
  }

buildBooking ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    EncFlow m r,
    HasField "vehicleServiceTier" q ServiceTierType,
    HasField "distance" q (Maybe Meters),
    HasField "estimatedFare" q HighPrecMoney,
    HasField "currency" q Currency,
    HasField "fareParams" q DFP.FareParameters,
    HasField "specialLocationTag" q (Maybe Text)
  ) =>
  BuildBookingReq ->
  DSR.SearchRequest ->
  q ->
  SLT.BillingCategory ->
  Text ->
  TripCategory ->
  UTCTime ->
  Maybe DMPM.MerchantPaymentMethod ->
  Maybe Text ->
  Maybe Meters ->
  Maybe InitReqDetails ->
  [LYT.ConfigVersionMap] ->
  Maybe Int ->
  Maybe Double ->
  Maybe (Id DST.SearchTry) ->
  Maybe Seconds ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  [DAddOnConfig.AddOnData] ->
  m DRB.Booking
buildBooking bArgs searchRequest driverQuote billingCategory quoteId tripCategory now mbPaymentMethod paymentUrl distanceToPickup initReqDetails configInExperimentVersions coinsRewardedOnGoldTierRide mbPreferenceMatchScore searchTryId dqDurationToPickup emailDomain businessEmailDomain isAutoAccepted addOnData = do
  id <- Id <$> generateGUID
  let fromLocation = searchRequest.fromLocation
      toLocation = searchRequest.toLocation
      stops = searchRequest.stops
      isTollApplicable = isTollApplicableForTrip driverQuote.vehicleServiceTier tripCategory
  exophone <- findRandomExophone searchRequest.merchantOperatingCityId searchRequest DExophone.CALL_RIDE
  vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow driverQuote.vehicleServiceTier searchRequest.merchantOperatingCityId (searchRequest.area >>= SL.pickupSpecialZoneIdFromArea) >>= fromMaybeM (VehicleServiceTierNotFound (show driverQuote.vehicleServiceTier))
  mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback quoteId
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = searchRequest.merchantOperatingCityId.getId}) Nothing
  commission <- FC.calculateCommission driverQuote.fareParams mbFarePolicy
  let cancellationDuesCommission = FC.calculateCancellationDuesCommission searchRequest.customerCancellationDuesCommission driverQuote.fareParams
  let mbClampedDiscount = FC.clampDiscountToDiscountable bArgs.fixedPriceIncludedCharges driverQuote.fareParams bArgs.discountAmount
      chargeRes =
        FC.finalisePaymentCharge
          bArgs.paymentChargeDetails
          driverQuote.estimatedFare
          (fromMaybe 0 driverQuote.fareParams.paymentProcessingFee + fromMaybe 0 driverQuote.fareParams.paymentProcessingFeeTax)
          mbClampedDiscount
          driverQuote.fareParams

  mbSpecialLocation <- maybe (pure Nothing) (QSpecialLocation.findById . Id) (searchRequest.area >>= SL.pickupSpecialZoneIdFromArea)
  let fareSettlementType = mbSpecialLocation >>= (.fareSettlementType)
      isSpotRide = (\fp -> fp.isDerived == Just True) <$> mbFarePolicy
  let bapUri = showBaseUrl searchRequest.bapUri
      displayBookingId = bArgs.displayBookingId
  (initiatedAs, senderDetails, receiverDetails) <- do
    case tripCategory of
      Delivery _ -> do
        initReqDetail' <- fromMaybeM (InternalError "Delivery details not found") initReqDetails
        case initReqDetail' of
          InitReqDeliveryDetails deliveryDetails -> makeBookingDeliveryDetails searchRequest deliveryDetails bArgs.merchantId
      _ -> pure (Nothing, Nothing, Nothing)
  pure
    DRB.Booking
      { transactionId = searchRequest.transactionId,
        status = bArgs.initialStatus,
        providerId = bArgs.merchantId,
        merchantOperatingCityId = searchRequest.merchantOperatingCityId,
        primaryExophone = exophone.primaryPhone,
        bapId = bArgs.bapId,
        bapCity = bArgs.bapCity,
        bapCountry = bArgs.bapCountry,
        riderId = bArgs.riderId,
        numberShareConsent = Nothing,
        estimatedCongestionCharge = driverQuote.fareParams.congestionCharge,
        vehicleServiceTier = driverQuote.vehicleServiceTier,
        vehicleServiceTierName = vehicleServiceTierItem.name,
        vehicleServiceTierSeatingCapacity = vehicleServiceTierItem.seatingCapacity,
        vehicleServiceTierAirConditioned = vehicleServiceTierItem.airConditionedThreshold,
        isAirConditioned = vehicleServiceTierItem.isAirConditioned,
        estimatedDistance = driverQuote.distance,
        maxEstimatedDistance = bArgs.maxEstimatedDistance,
        createdAt = now,
        updatedAt = now,
        isPetRide = isJust driverQuote.fareParams.petCharges,
        preferenceMatchScore = mbPreferenceMatchScore,
        estimatedFare = chargeRes.adjustedFare,
        currency = driverQuote.currency,
        distanceUnit = searchRequest.distanceUnit,
        customerLanguage = searchRequest.customerLanguage,
        riderName = bArgs.riderName,
        billingCategory = billingCategory,
        estimatedDuration = searchRequest.estimatedDuration,
        estimatedStaticDuration = searchRequest.estimatedStaticDuration,
        fareParams = chargeRes.adjustedFareParams,
        specialLocationTag = driverQuote.specialLocationTag,
        specialLocationName = searchRequest.specialLocationName,
        specialZoneOtpCode = Nothing,
        disabilityTag = searchRequest.disabilityTag,
        area = searchRequest.area,
        isScheduled = searchRequest.isScheduled,
        paymentMethodId = mbPaymentMethod <&> (.id),
        paymentInstrument = mbPaymentMethod <&> (.paymentInstrument),
        distanceToPickup = distanceToPickup,
        stopLocationId = (.id) <$> toLocation,
        startTime = searchRequest.startTime,
        returnTime = searchRequest.returnTime,
        roundTrip = searchRequest.roundTrip,
        tollCharges = if isTollApplicable then searchRequest.tollCharges else Nothing,
        tollNames = if isTollApplicable then searchRequest.tollNames else Nothing,
        tollIds = if isTollApplicable then searchRequest.tollIds else Nothing,
        estimateId = Just $ Id bArgs.estimateId,
        paymentId = Nothing,
        isDashboardRequest = searchRequest.isDashboardRequest,
        fromLocGeohash = searchRequest.fromLocGeohash,
        toLocGeohash = searchRequest.toLocGeohash,
        hasStops = searchRequest.hasStops,
        isReferredRide = searchRequest.driverIdForSearch $> True,
        isSpotRide = isSpotRide,
        dynamicPricingLogicVersion = searchRequest.dynamicPricingLogicVersion,
        parcelType = searchRequest.parcelType,
        parcelQuantity = searchRequest.parcelQuantity,
        isSafetyPlus = DTCC.SAFETY_PLUS_CHARGES `elem` map (.chargeCategory) driverQuote.fareParams.conditionalCharges,
        bookingDeposit = (.charge) <$> (find (\cc -> cc.chargeCategory == DTCC.BOOKING_DEPOSIT) . (.conditionalCharges) =<< mbFarePolicy),
        commission = commission,
        cancellationDuesCommission = cancellationDuesCommission,
        cancellationDuesCommissionTaxBreakup = FC.calculateCancellationDuesCommissionTax searchRequest.customerCancellationDuesCommissionTaxBreakup driverQuote.fareParams,
        paymentCharge = chargeRes.paymentCharge,
        paymentStatus = bArgs.paymentStatus,
        paymentChargeBearer = chargeRes.paymentChargeBearer,
        paymentChargeDetails = bArgs.paymentChargeDetails,
        taxRates = (\tc -> driverTaxRates tc (mbFarePolicy >>= (.rideTaxConfig)) (mbFarePolicy >>= (.tollTaxConfig)) (mbFarePolicy >>= (.parkingTaxConfig)) (mbFarePolicy >>= (.commissionTaxConfig)) bArgs.paymentChargeDetails) <$> mbTransporterConfig,
        isInsured = fromMaybe False bArgs.isInsured,
        insuredAmount = bArgs.insuredAmount,
        addOnData = addOnData,
        exotelDeclinedCallStatusReceivingTime = Nothing,
        riderCallIdentity = Nothing,
        numberOfLuggages = searchRequest.numberOfLuggages,
        numberOfCheckInBags = searchRequest.numberOfCheckInBags,
        numberOfCabinBags = searchRequest.numberOfCabinBags,
        numberOfPassengers = searchRequest.numberOfPassengers,
        isPickupOrDestinationEdited = Just False,
        paymentMode = searchRequest.paymentMode,
        searchTryId = searchTryId,
        dqDurationToPickup = dqDurationToPickup,
        reconciliationStatus = Nothing,
        pickupGateId = searchRequest.pickupGateId,
        ledgerWriteMode = Nothing,
        financeInvoiceId = Nothing,
        discountAmount = mbClampedDiscount,
        fixedPriceIncludedCharges = bArgs.fixedPriceIncludedCharges,
        fixedPriceRedemptionMethod = bArgs.fixedPriceRedemptionMethod,
        selectedOfferId = bArgs.selectedOfferId,
        -- a Beckn booking is never a shared-route run; the materialiser sets these on the runs it creates
        tripId = Nothing,
        routeCode = Nothing,
        integratedBppConfigId = Nothing,
        bookingType = Just (TBooking.getBookingTypeFromTripCategory tripCategory),
        ..
      }

-- The group's counts price a quote-based booking when the quote's fare policy has the feature on:
-- the counts are stored on the search request and the luggage above the tier trunk is charged.
-- Without counts, or with the feature off, the quote is used as it is.
applyPassengerLuggageToQuote ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  InitReq ->
  DSR.SearchRequest ->
  DQ.Quote ->
  m (DSR.SearchRequest, DQ.Quote)
applyPassengerLuggageToQuote req searchRequest quote =
  case SPL.storedPassengerLuggage req.numberOfPassengers req.numberOfCheckInBags req.numberOfCabinBags of
    Just passengerLuggage | (quote.farePolicy >>= (.luggageFitEnabled)) == Just True -> do
      QSR.updatePassengerLuggage searchRequest.id searchRequest.isScheduled (Just passengerLuggage.passengers) (Just passengerLuggage.checkInBags) (Just passengerLuggage.cabinBags)
      let searchRequestWithLuggage =
            searchRequest
              { DSR.numberOfPassengers = Just passengerLuggage.passengers,
                DSR.numberOfCheckInBags = Just passengerLuggage.checkInBags,
                DSR.numberOfCabinBags = Just passengerLuggage.cabinBags
              }
      -- Without bags there is no luggage above any trunk, so the tier is not needed.
      mbExcessHalfUnits <-
        if passengerLuggage.checkInBags == 0 && passengerLuggage.cabinBags == 0
          then pure (Just 0)
          else do
            vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow quote.vehicleServiceTier searchRequest.merchantOperatingCityId (searchRequest.area >>= SL.pickupSpecialZoneIdFromArea) >>= fromMaybeM (VehicleServiceTierNotFound (show quote.vehicleServiceTier))
            pure $ SPL.excessLuggageHalfUnits vehicleServiceTierItem (Just passengerLuggage.checkInBags) (Just passengerLuggage.cabinBags)
      let mbPerLuggageCharge = DFarePolicy.perUnitLuggageCharge (Just True) (quote.farePolicy >>= (.perLuggageCharge))
          luggageCharge = SPL.excessLuggageCharge mbPerLuggageCharge mbExcessHalfUnits
          fareChange = SPL.luggageFareAdjustment mbExcessHalfUnits mbPerLuggageCharge quote.fareParams.luggageCharge
      if fareChange == 0
        then pure (searchRequestWithLuggage, quote)
        else do
          newFareParamsId <- generateGUID
          let quoteFareParams = quote.fareParams
              newFareParams = quoteFareParams {DFP.id = newFareParamsId, DFP.luggageCharge = if luggageCharge > 0 then Just luggageCharge else Nothing}
          QFP.create newFareParams
          -- The quote keeps the luggage fare, so the later driver batches, a reallocation and a fleet reassign start from it.
          let estimatedFareWithLuggage = quote.estimatedFare + fareChange
          QQuote.updateEstimatedFareAndFareParameters quote.id estimatedFareWithLuggage newFareParamsId
          pure (searchRequestWithLuggage, quote {DQ.estimatedFare = estimatedFareWithLuggage, DQ.fareParams = newFareParams})
    _ -> pure (searchRequest, quote)

makeBookingDeliveryDetails :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => DSR.SearchRequest -> DTDD.DeliveryDetails -> Id DM.Merchant -> m (Maybe TripParty, Maybe DTDPD.DeliveryPersonDetails, Maybe DTDPD.DeliveryPersonDetails)
makeBookingDeliveryDetails searchReq deliveryDetails mId = do
  --update search req locations
  merchant <- QM.findById mId >>= fromMaybeM (MerchantNotFound mId.getId)
  let senderLocationId = searchReq.fromLocation.id
      mbMerchantOperatingCityId = Just searchReq.merchantOperatingCityId
  receiverLocationId <- (searchReq.toLocation <&> (.id)) & fromMaybeM (InternalError $ "To location not found for trip category delivery search request " <> show searchReq.id)
  QLoc.updateInstructionsAndExtrasById deliveryDetails.senderDetails.address.instructions deliveryDetails.senderDetails.address.extras senderLocationId
  QLoc.updateInstructionsAndExtrasById deliveryDetails.receiverDetails.address.instructions deliveryDetails.receiverDetails.address.extras receiverLocationId

  -- update Rider details
  -- consent tag is only emitted at confirm, not init, so no consent to record yet here
  (senderRiderDetails, isNewSender) <- SRD.getRiderDetails searchReq.currency mId mbMerchantOperatingCityId (fromMaybe "+91" merchant.mobileCountryCode) deliveryDetails.senderDetails.phoneNumber searchReq.bapId False Nothing
  (receiverRiderDetails, isNewReceiver) <- SRD.getRiderDetails searchReq.currency mId mbMerchantOperatingCityId (fromMaybe "+91" merchant.mobileCountryCode) deliveryDetails.receiverDetails.phoneNumber searchReq.bapId False Nothing
  when isNewSender $ QRD.create senderRiderDetails
  when isNewReceiver $ QRD.create receiverRiderDetails

  -- update trip category of search request
  QSR.updateTripCategory (Just (DTrip.Delivery DTrip.OneWayOnDemandDynamicOffer)) searchReq.id

  -- get the sender and receiver exophone number
  senderPrimaryExophone <- findRandomExophone searchReq.merchantOperatingCityId searchReq DExophone.CALL_DELIVERY_SENDER
  receiverPrimaryExophone <- findRandomExophone searchReq.merchantOperatingCityId searchReq DExophone.CALL_DELIVERY_RECEIVER

  let senderPersonDetails =
        DTDPD.DeliveryPersonDetails
          { DTDPD.name = deliveryDetails.senderDetails.name,
            DTDPD.primaryExophone = senderPrimaryExophone.primaryPhone,
            DTDPD.id = senderRiderDetails.id
          }
      receiverPersonDetails =
        DTDPD.DeliveryPersonDetails
          { DTDPD.name = deliveryDetails.receiverDetails.name,
            DTDPD.primaryExophone = receiverPrimaryExophone.primaryPhone,
            DTDPD.id = receiverRiderDetails.id
          }
  return (Just deliveryDetails.initiatedAs, Just senderPersonDetails, Just receiverPersonDetails)

findRandomExophone :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DSR.SearchRequest -> DExophone.ExophoneType -> m DExophone.Exophone
findRandomExophone merchantOpCityId _ exoType = do
  merchantServiceUsageConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  exophones <- getConfig (ExophoneDimensions {merchantOperatingCityId = merchantOpCityId.getId, phoneNumber = Nothing, callService = Just merchantServiceUsageConfig.getExophone, exophoneType = Just exoType}) (Just (CQExophone.findByMerchantOpCityIdServiceAndExophoneType merchantOpCityId merchantServiceUsageConfig.getExophone exoType))
  nonEmptyExophones <- case exophones of
    [] -> throwError $ ExophoneNotFound merchantOpCityId.getId
    e : es -> pure $ e :| es
  getRandomElement nonEmptyExophones

validateRequest ::
  ( CacheFlow m r,
    EsqDBFlow m r
  ) =>
  Id DM.Merchant ->
  InitReq ->
  Bool ->
  m ValidatedInitReq
validateRequest _merchantId req isOndcScheduledRideSupportEnabled = do
  now <- getCurrentTime
  case req.fulfillmentId of
    DriverQuoteId driverQuoteId -> do
      driverQuote <- QDQuote.findById driverQuoteId >>= fromMaybeM (DriverQuoteNotFound driverQuoteId.getId)
      searchRequest <- QSR.findById driverQuote.requestId >>= fromMaybeM (SearchRequestNotFound driverQuote.requestId.getId)
      validatePaymentMode searchRequest
      callWithErrorHandling searchRequest.transactionId $ do
        -- Lock Description: This is a Lock held between Init and Cancel Search, if Cancel Search is OnGoing then the Driver Quote would be Marked Inactive post the lock release and Init will fail with `QuoteExpired`.
        -- Lock Release: If any errors or Post Init Beckn Action Handler is executed.
        isLockAcquired <- Redis.tryLockRedis (mkCancelSearchInitLockKey searchRequest.transactionId) 30
        logError $ "cancelSearchInitLock | Init acquire | txn=" <> searchRequest.transactionId <> " acquired=" <> show isLockAcquired
        searchTry <- QST.findById driverQuote.searchTryId >>= fromMaybeM (SearchTryNotFound driverQuote.searchTryId.getId)
        updatedDriverQuote <- runInMasterDbAndRedis $ QDQuote.findById driverQuoteId >>= fromMaybeM (DriverQuoteNotFound driverQuoteId.getId)
        when (updatedDriverQuote.validTill < now || updatedDriverQuote.status == DDQ.Inactive || not isLockAcquired) $
          throwError $ QuoteExpired updatedDriverQuote.id.getId
        -- Synchronous NACK, before any fork -- same shape as /select. The
        -- add-on selection lives on SearchTry (not DriverQuote) for the
        -- Estimate-based/dynamic-offer path. Pilot-gated, like every
        -- other add-on touchpoint.
        when isOndcScheduledRideSupportEnabled $
          SAddOn.verifyAddOnEcho searchTry.addOnData searchRequest.merchantOperatingCityId (Just updatedDriverQuote.vehicleServiceTier) req.addOns
        return $ ValidatedInitReq {searchRequest, quote = ValidatedEstimate updatedDriverQuote searchTry}
    QuoteId quoteId -> do
      quote <- QQuote.findById quoteId >>= fromMaybeM (QuoteNotFound quoteId.getId)
      when (quote.validTill < now) $
        throwError $ QuoteExpired quote.id.getId
      searchRequest <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
      validatePaymentMode searchRequest
      -- Synchronous NACK, before any fork -- same shape as /select.
      -- Pilot-gated, like every other add-on touchpoint.
      when isOndcScheduledRideSupportEnabled $
        SAddOn.verifyAddOnEcho quote.addOnData searchRequest.merchantOperatingCityId (Just quote.vehicleServiceTier) req.addOns
      quoteKind <-
        if DTrip.isSharedRouteTrip quote.tripCategory
          then -- a shared-route run's quote: the run's one booking stands for every seat (the rider platform keeps a booking
          -- per rider); made with the quote on the first seat's init (API.Beckn.Init, which points the seat's init at the
          -- live run's quote), the booking sharing the quote's id
            ValidatedSharedRun quote <$> (QRB.findById (Id quote.id.getId) >>= fromMaybeM (BookingDoesNotExist $ "shared run " <> quote.id.getId))
          else pure (ValidatedQuote quote)
      return $ ValidatedInitReq {searchRequest, quote = quoteKind}
  where
    callWithErrorHandling transactionId action = do
      exep <- withTryCatch "init:validateRequest:callWithErrorHandling" action
      case exep of
        Left e -> do
          logError $ "cancelSearchInitLock | Init release (validateRequest error) | txn=" <> transactionId
          Redis.unlockRedis (mkCancelSearchInitLockKey transactionId)
          someExceptionToAPIErrorThrow e
        Right a -> pure a
    someExceptionToAPIErrorThrow exc
      | Just (HTTPException err) <- fromException exc = throwError err
      | Just (BaseException err) <- fromException exc =
        throwError . InternalError . fromMaybe (show err) $ toMessage err
      | otherwise = throwError . InternalError $ show exc
    validatePaymentMode searchRequest = do
      let paymentMode = fromMaybe DMPM.LIVE req.paymentMode
          paymentMode' = fromMaybe DMPM.LIVE searchRequest.paymentMode
      logDebug $ "paymentMode|init|fromInit=" <> show req.paymentMode <> " fromSearch=" <> show searchRequest.paymentMode <> " resolved=" <> show paymentMode
      unless (paymentMode == paymentMode') $ throwError (InvalidRequest "Wrong payment mode")

compareMerchantPaymentMethod :: DMPM.PaymentMethodInfo -> DMPM.MerchantPaymentMethod -> Bool
compareMerchantPaymentMethod providerPaymentMethod DMPM.MerchantPaymentMethod {..} =
  paymentType == providerPaymentMethod.paymentType
    && paymentInstrument == providerPaymentMethod.paymentInstrument
    && collectedBy == providerPaymentMethod.collectedBy
