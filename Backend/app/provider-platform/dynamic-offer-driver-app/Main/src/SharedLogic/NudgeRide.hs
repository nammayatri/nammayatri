{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module SharedLogic.NudgeRide
  ( NudgePayoutConfig (..),
    nudgeRideTtlSeconds,
    getPayoutConfigFromCohort,
    createNudgeBookingAndRide,
    createNudgeBookingAndRideInDB,
    triggerNudgeRidePayout,
    StoredNudgeOffer (..),
    mkNudgeOfferKey,
  )
where

import qualified Data.Aeson as Ae
import qualified Data.Aeson.KeyMap as AKM
import qualified Domain.Action.UI.Maps as DMaps
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.FarePolicy.PlatformFeeMethods as FPM
import qualified Domain.Types.Location as DL
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Overlay as DTMO
import Domain.Types.Person hiding (DRIVER)
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Vehicle as DVeh
import Environment
import Kernel.External.Maps (LatLong (..))
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Lib.Scheduler.JobStorageType.SchedulerType as QAllJ
import SharedLogic.Allocator (AllocatorJobType (..), CompleteStaleNudgeRideJobData (..))
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import SharedLogic.GoogleMaps (Address (..), mkLocation)
import SharedLogic.NudgeRide.Payout (NudgePayoutConfig (..), getPayoutConfigFromCohort, nudgeRideTtlSeconds, triggerNudgeRidePayout)
import qualified SharedLogic.Ride as SLRide
import qualified SharedLogic.Type as SLT
import qualified Storage.Queries.BookingExtra as QBooking
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideD
import qualified Tools.Notifications as TN

-- | Server-computed nudge offer, cached in Redis when the overlay is sent and
-- consumed at /respond. It is the source of truth for the payout: the driver
-- app's echoed values are ignored, so a tampered fare/distance cannot be paid.
data StoredNudgeOffer = StoredNudgeOffer
  { nudgeId :: Text,
    hotspotLat :: Double,
    hotspotLon :: Double,
    estimatedFare :: HighPrecMoney,
    estimatedDistanceMeters :: Meters
  }
  deriving (Generic, Show, FromJSON, ToJSON)

-- | One live offer per driver; /respond rejects when the key is absent, which
-- also blocks a direct /respond call from a driver who never got an offer.
mkNudgeOfferKey :: Id Person -> Text
mkNudgeOfferKey driverId = "nudgeOffer:" <> driverId.getId

-- | How long a sent offer stays acceptable. Separate from nudgeRideTtlSeconds
-- (the stale-ride cleanup window) so the two can be tuned independently.
nudgeOfferTtlSeconds :: Int
nudgeOfferTtlSeconds = 30 * 60

-- | Send the demand-nudge overlay to the driver. Booking and Ride are NOT
-- created here — they are deferred to StartNudge when the driver accepts.
-- Estimated fare, distance and hotspot coordinates are merged into the
-- overlay's reqBody so the driver app can display the offer.
createNudgeBookingAndRide ::
  Person ->
  Id DMOC.MerchantOperatingCity ->
  LatLong ->
  LatLong ->
  DTMO.Overlay ->
  Maybe Meters ->
  Flow ()
createNudgeBookingAndRide driver merchantOpCityId driverLoc hotspotLoc overlay mbRoadDist = do
  mbPayoutCfg <- getPayoutConfigFromCohort (cast driver.id)
  let estimatedDistMeters = fromMaybe (highPrecMetersToMeters (distanceBetweenInMeters driverLoc hotspotLoc)) mbRoadDist
      routeDistanceKm = fromIntegral estimatedDistMeters.getMeters / 1000.0 :: Double
      estimatedFare = case mbPayoutCfg of
        Just cfg ->
          realToFrac (max 0.0 (routeDistanceKm - cfg.bufferDistanceKm)) * cfg.payoutAmountPerKm
        Nothing -> 0

  nudgeId <- generateGUID

  -- Cache the server-computed offer so /respond pays from this, not the client echo.
  Redis.setExp
    (mkNudgeOfferKey driver.id)
    StoredNudgeOffer
      { nudgeId = nudgeId,
        hotspotLat = hotspotLoc.lat,
        hotspotLon = hotspotLoc.lon,
        estimatedFare = estimatedFare,
        estimatedDistanceMeters = estimatedDistMeters
      }
    nudgeOfferTtlSeconds

  let baseReq = TN.mkOverlayReq overlay :: FCM.FCMOverlayReq
      baseMap = case baseReq.reqBody of
        Ae.Object o -> o
        _ -> AKM.empty
      enrichedReq =
        (baseReq :: FCM.FCMOverlayReq)
          { FCM.reqBody =
              Ae.Object $
                AKM.insert "estimatedFare" (Ae.toJSON estimatedFare) $
                  AKM.insert "estimatedDistanceMeters" (Ae.toJSON estimatedDistMeters.getMeters) $
                    AKM.insert "hotspotLat" (Ae.toJSON hotspotLoc.lat) $
                      AKM.insert
                        "hotspotLon"
                        (Ae.toJSON hotspotLoc.lon)
                        baseMap
          }

  TN.sendDemandNudgeOverlay merchantOpCityId driver enrichedReq $
    TN.DemandNudgeEntityData
      { location = hotspotLoc,
        nudgeId = nudgeId
      }

-- | Create all DB entities for a nudge ride.
-- isCancel = False → TRIP_ASSIGNED / INPROGRESS with start time (normal start)
-- isCancel = True  → COMPLETED / COMPLETED with cancel metadata (driver declined after overlay)
createNudgeBookingAndRideInDB ::
  Merchant ->
  Person ->
  DVeh.Vehicle ->
  Id DMOC.MerchantOperatingCity ->
  LatLong -> -- driverLoc (from location)
  LatLong -> -- hotspotLoc (destination)
  Id DRide.Ride -> -- pre-generated ride ID
  Maybe LatLong -> -- startPoint (Nothing for cancel)
  Bool -> -- isCancel
  HighPrecMoney -> -- estimatedFare (from overlay, pre-computed)
  Meters -> -- estimatedDistanceMeters (from overlay, pre-computed)
  Flow (DBooking.Booking, DRide.Ride)
createNudgeBookingAndRideInDB merchant driver vehicle merchantOpCityId driverLoc hotspotLoc rideId mbStartPoint isCancel estimatedFare estimatedDistMeters = do
  now <- getCurrentTime
  bookingId <- Id <$> generateGUID
  fareParamsId <- Id <$> generateGUID
  transactionId <- generateGUID
  quoteId <- generateGUID
  fromLocId <- Id <$> generateGUID
  toLocId <- Id <$> generateGUID

  let fareParams =
        DFP.FareParameters
          { id = fareParamsId,
            driverSelectedFare = Nothing,
            customerExtraFee = Nothing,
            negativeFareAdjustment = Nothing,
            serviceCharge = Nothing,
            parkingCharge = Nothing,
            stopCharges = Nothing,
            govtCharges = Nothing,
            baseFare = estimatedFare,
            waitingCharge = Nothing,
            rideExtraTimeFare = Nothing,
            nightShiftCharge = Nothing,
            nightShiftRateIfApplies = Nothing,
            fareParametersDetails =
              DFP.ProgressiveDetails $
                DFP.FParamsProgressiveDetails
                  { deadKmFare = 0,
                    extraKmFare = Nothing,
                    rideDurationFare = Nothing,
                    currency = INR
                  },
            tollCharges = Nothing,
            congestionCharge = Nothing,
            petCharges = Nothing,
            driverAllowance = Nothing,
            airportConvenienceFee = Nothing,
            businessDiscount = Nothing,
            personalDiscount = Nothing,
            priorityCharges = Nothing,
            congestionChargeViaDp = Nothing,
            insuranceCharge = Nothing,
            cardCharge = Nothing,
            luggageCharge = Nothing,
            returnFeeCharge = Nothing,
            boothCharge = Nothing,
            schedulingCharge = Nothing,
            platformFee = Nothing,
            sgst = Nothing,
            cgst = Nothing,
            tdsAmount = Nothing,
            tdsRate = Nothing,
            tdsProcessedAt = Nothing,
            platformFeeChargesBy = FPM.NoCharge,
            currency = INR,
            updatedAt = now,
            merchantId = Just merchant.id,
            merchantOperatingCityId = Just merchantOpCityId,
            conditionalCharges = [],
            customerGateFeeItems = Nothing,
            shouldApplyBusinessDiscount = False,
            shouldApplyPersonalDiscount = False,
            driverCancellationNotAllowed = Nothing,
            paymentProcessingFee = Nothing,
            paymentProcessingFeeTax = Nothing,
            isVatTaxType = Nothing,
            discountApplicableRideFareTaxExclusive = Nothing,
            discountApplicableRideFareTax = Nothing,
            nonDiscountApplicableRideFareTaxExclusive = Nothing,
            nonDiscountApplicableRideFareTax = Nothing,
            tollFareTaxExclusive = Nothing,
            tollFareTax = Nothing,
            cancellationFeeTaxExclusive = Nothing,
            cancellationTax = Nothing,
            parkingChargeTaxExclusive = Nothing,
            parkingChargeTax = Nothing,
            fareSettlementType = Nothing,
            negotiatedFareDelta = Nothing,
            bufferedFare = Nothing,
            addOnCharges = Nothing,
            rideEditCharge = Nothing,
            fareRoundOff = Nothing,
            minimumFareAddition = Nothing,
            acUpgradeCharge = Nothing,
            rideTaxCgst = Nothing,
            rideTaxSgst = Nothing,
            rideTaxIgst = Nothing,
            parkingTaxCgst = Nothing,
            parkingTaxSgst = Nothing,
            parkingTaxIgst = Nothing,
            tollTaxCgst = Nothing,
            tollTaxSgst = Nothing,
            tollTaxIgst = Nothing,
            airportEntryFee = Nothing,
            airportEntryFeeTax = Nothing,
            airportEntryFeeTaxCgst = Nothing,
            airportEntryFeeTaxSgst = Nothing,
            airportEntryFeeTaxIgst = Nothing,
            paymentChargeTaxCgst = Nothing,
            paymentChargeTaxSgst = Nothing,
            paymentChargeTaxIgst = Nothing,
            customerCancellationDues = Nothing,
            cancellationDuesTax = Nothing,
            cancellationDuesTaxCgst = Nothing,
            cancellationDuesTaxSgst = Nothing,
            cancellationDuesTaxIgst = Nothing
          }

  let emptyAddr =
        DL.LocationAddress
          { area = Nothing,
            areaCode = Nothing,
            building = Nothing,
            city = Nothing,
            country = Nothing,
            door = Nothing,
            extras = Nothing,
            fullAddress = Nothing,
            instructions = Nothing,
            state = Nothing,
            street = Nothing
          }

  fromAddr <- getHotspotAddress merchant.id merchantOpCityId driverLoc emptyAddr
  toAddr <- getHotspotAddress merchant.id merchantOpCityId hotspotLoc emptyAddr

  let fromLocation =
        DL.Location
          { id = fromLocId,
            lat = driverLoc.lat,
            lon = driverLoc.lon,
            address = fromAddr,
            createdAt = now,
            updatedAt = now,
            merchantId = Just merchant.id,
            merchantOperatingCityId = Just merchantOpCityId
          }
      toLocation =
        DL.Location
          { id = toLocId,
            lat = hotspotLoc.lat,
            lon = hotspotLoc.lon,
            address = toAddr,
            createdAt = now,
            updatedAt = now,
            merchantId = Just merchant.id,
            merchantOperatingCityId = Just merchantOpCityId
          }

  mbLocked <- DPLocks.findWithPreferenceLocks driver.id
  let vehicleServiceTier = fromMaybe DTC.AUTO_RICKSHAW (listToMaybe =<< ((.selectedServiceTiers) <$> mbLocked))
      bapId = merchant.subscriberId.getShortId
      booking =
        DBooking.Booking
          { id = bookingId,
            transactionId = transactionId,
            quoteId = quoteId,
            status = if isCancel then DBooking.COMPLETED else DBooking.TRIP_ASSIGNED,
            hasStops = Nothing,
            bookingDeposit = Nothing,
            dynamicPricingLogicVersion = Nothing,
            estimatedCongestionCharge = Nothing,
            tripCategory = DTC.OneWay DTC.OneWayRideOtp,
            specialZoneOtpCode = Nothing,
            specialLocationTag = Nothing,
            specialLocationName = Nothing,
            fareSettlementType = Nothing,
            disabilityTag = Nothing,
            area = Nothing,
            pickupGateId = Nothing,
            providerId = merchant.id,
            merchantOperatingCityId = merchantOpCityId,
            fromLocGeohash = Nothing,
            toLocGeohash = Nothing,
            primaryExophone = "NudgeRide",
            bapId = bapId,
            billingCategory = SLT.PERSONAL,
            bapUri = bapId,
            bapCity = Nothing,
            bapCountry = Nothing,
            startTime = now,
            riderId = Nothing,
            numberShareConsent = Nothing,
            fromLocation = fromLocation,
            toLocation = Just toLocation,
            stops = [],
            vehicleServiceTier = vehicleServiceTier,
            vehicleServiceTierName = show vehicleServiceTier,
            vehicleServiceTierSeatingCapacity = Nothing,
            vehicleServiceTierAirConditioned = Nothing,
            isAirConditioned = Nothing,
            estimatedDistance = Just estimatedDistMeters,
            maxEstimatedDistance = Nothing,
            estimatedFare = estimatedFare,
            currency = INR,
            estimatedDuration = Nothing,
            estimatedStaticDuration = Nothing,
            fareParams = fareParams,
            riderName = Nothing,
            paymentMethodId = Nothing,
            tollCharges = Nothing,
            tollNames = Nothing,
            tollIds = Nothing,
            createdAt = now,
            updatedAt = now,
            paymentUrl = Nothing,
            stopLocationId = Nothing,
            distanceToPickup = Nothing,
            distanceUnit = Meter,
            returnTime = Nothing,
            roundTrip = Nothing,
            isScheduled = False,
            estimateId = Nothing,
            paymentId = Nothing,
            isDashboardRequest = False,
            bookingType = Just DBooking.NudgeRide,
            senderDetails = Nothing,
            receiverDetails = Nothing,
            parcelType = Nothing,
            parcelQuantity = Nothing,
            initiatedAs = Nothing,
            isReferredRide = Nothing,
            isSafetyPlus = False,
            isPetRide = False,
            preferenceMatchScore = Nothing,
            configInExperimentVersions = [],
            coinsRewardedOnGoldTierRide = Nothing,
            isAutoAccepted = Nothing,
            isInsured = False,
            insuredAmount = Nothing,
            exotelDeclinedCallStatusReceivingTime = Nothing,
            numberOfLuggages = Nothing,
            numberOfCabinBags = Nothing,
            numberOfCheckInBags = Nothing,
            numberOfPassengers = Nothing,
            isPickupOrDestinationEdited = Nothing,
            paymentInstrument = Nothing,
            paymentMode = Nothing,
            commission = Nothing,
            cancellationDuesCommission = Nothing,
            cancellationDuesCommissionTaxBreakup = Nothing,
            paymentCharge = Nothing,
            paymentChargeBearer = Nothing,
            discountAmount = Nothing,
            displayBookingId = Nothing,
            searchTryId = Nothing,
            dqDurationToPickup = Nothing,
            reconciliationStatus = Nothing,
            ledgerWriteMode = Nothing,
            financeInvoiceId = Nothing,
            emailDomain = Nothing,
            businessEmailDomain = Nothing,
            customerLanguage = Nothing,
            addOnData = [],
            paymentChargeDetails = Nothing,
            taxRates = Nothing,
            integratedBppConfigId = Nothing,
            riderCallIdentity = Nothing,
            routeCode = Nothing,
            tripId = Nothing,
            fixedPriceIncludedCharges = Nothing,
            fixedPriceRedemptionMethod = Nothing,
            selectedOfferId = Nothing,
            isSpotRide = Nothing,
            paymentStatus = Nothing
          }

  QFP.create fareParams
  QBooking.createBooking booking

  let otp = "0000"
  rideWithAutoId <- SLRide.buildRide driver booking Nothing otp Nothing Nothing Nothing now vehicle False (Just True) Nothing Nothing Nothing Nothing Nothing Nothing
  -- Override the auto-generated ride ID with the pre-announced nudgeId so that
  -- CompleteNudge / CancelNudge can look up this ride using the same nudgeId.
  trackingUrl <- SLRide.buildTrackingUrl rideId
  let nudgeMeta =
        if isCancel
          then Ae.object ["isNudgeRide" Ae..= True, "isNudgeRideCancelled" Ae..= True]
          else Ae.object ["isNudgeRide" Ae..= True]
      ride =
        rideWithAutoId
          { DRide.id = rideId,
            DRide.trackingUrl = trackingUrl,
            DRide.nudgeRideMetadata = Just nudgeMeta,
            DRide.status = if isCancel then DRide.COMPLETED else DRide.INPROGRESS,
            DRide.tripStartTime = if isCancel then Nothing else Just now,
            DRide.tripStartPos = if isCancel then Nothing else mbStartPoint
          }
  rideDetails <- SLRide.buildRideDetails booking ride driver vehicle
  QRide.createRide ride
  QRideD.create rideDetails

  unless isCancel $ do
    let cleanupTime = addUTCTime (fromIntegral nudgeRideTtlSeconds) now
    QAllJ.createJobByTime @_ @'CompleteStaleNudgeRide (Just merchant.id) (Just merchantOpCityId) cleanupTime $
      CompleteStaleNudgeRideJobData {rideId = ride.id, driverId = driver.id}

  pure (booking, ride)

getHotspotAddress ::
  ServiceFlow m r =>
  Id Merchant ->
  Id DMOC.MerchantOperatingCity ->
  LatLong ->
  DL.LocationAddress ->
  m DL.LocationAddress
getHotspotAddress merchantId merchantOpCityId loc fallback = do
  mbAddr <- try @_ @SomeException $ do
    res <-
      DMaps.getPlaceName merchantId merchantOpCityId Nothing $
        Maps.GetPlaceNameReq
          { getBy = Maps.ByLatLong loc,
            sessionToken = Nothing,
            language = Nothing
          }
    pure $ mkLocation res
  case mbAddr of
    Left err -> do
      logError $ "getHotspotAddress: reverse geocoding failed for " <> show loc <> ": " <> show err
      pure fallback
    Right addr ->
      pure $
        DL.LocationAddress
          { area = addr.area,
            areaCode = addr.areaCode,
            building = addr.building,
            city = addr.city,
            country = addr.country,
            door = addr.door,
            extras = Nothing,
            fullAddress = addr.full_address,
            instructions = Nothing,
            state = addr.state,
            street = addr.street
          }
