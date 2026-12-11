{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module SharedLogic.NudgeRide
  ( NudgePayoutConfig (..),
    nudgeRideRedisKey,
    nudgeRidePayoutCfgKey,
    nudgeRideTtlSeconds,
    getPayoutConfigFromCohort,
    createNudgeBookingAndRide,
    createNudgeBookingAndRideInDB,
    triggerNudgeRidePayout,
  )
where

import qualified Data.Aeson as Ae
import qualified Data.Aeson.KeyMap as AKM
import Data.Aeson.Types (parseMaybe)
import qualified Domain.Action.UI.Maps as DMaps
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.FarePolicy.PlatformFeeMethods as FPM
import qualified Domain.Types.Location as DL
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Overlay as DTMO
import Domain.Types.Person
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Vehicle as DVeh
import Environment
import Kernel.External.Maps (LatLong (..))
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (CounterpartyType (DRIVER))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as IJCommon
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as DUCM
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMapping as QCJM
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCMExtra
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Scheduler.JobStorageType.SchedulerType as QAllJ
import SharedLogic.Allocator (AllocatorJobType (..), CompleteStaleNudgeRideJobData (..))
import SharedLogic.Finance.PostActions (PostActionsEnv)
import qualified SharedLogic.Finance.Wallet as SLFW
import SharedLogic.GoogleMaps (mkLocation)
import qualified SharedLogic.Ride as SLRide
import qualified SharedLogic.Type as SLT
import Storage.Beam.Finance ()
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.Payment ()
import qualified Storage.Queries.BookingExtra as QBooking
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideD
import qualified Tools.Notifications as TN

data NudgePayoutConfig = NudgePayoutConfig
  { payoutAmountPerKm :: HighPrecMoney,
    bufferDistanceKm :: Double,
    maxDeadKm :: Maybe Double
  }
  deriving (Generic, Show, FromJSON, ToJSON)

nudgeRideRedisKey :: Id Person -> Text
nudgeRideRedisKey driverId = "nudgeRide:" <> driverId.getId

nudgeRidePayoutCfgKey :: Id DRide.Ride -> Text
nudgeRidePayoutCfgKey rideId = "nudgeRidePayoutCfg:" <> rideId.getId

nudgeRideTtlSeconds :: Int
nudgeRideTtlSeconds = 2 * 60 * 60

getPayoutConfigFromCohort ::
  (EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  m (Maybe NudgePayoutConfig)
getPayoutConfigFromCohort driverId = do
  let personId = cast driverId :: Id IJCommon.Person
  now <- getCurrentTime
  ucms <- QUCMExtra.findActiveByUserId personId now
  mappings <- mapM (\(ucm :: DUCM.UserCohortMapping) -> QCJM.findById ucm.cohortMappingId) ucms
  pure $ listToMaybe $ mapMaybe parseConfig mappings
  where
    parseConfig (Just (m :: DCJM.CohortJourneyMapping)) = do
      v <- m.streakEndRewardMetadata
      parseMaybe
        ( Ae.withObject "NudgePayoutConfig" $ \obj ->
            NudgePayoutConfig
              <$> obj Ae..: "payoutAmountPerKm"
              <*> obj Ae..: "bufferDistanceKm"
        )
        v
    parseConfig Nothing = Nothing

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

-- | Create all DB entities for a nudge ride. Called from the StartNudge
-- handler once the driver accepts. The supplied rideId (the nudgeId echoed
-- back from the overlay) is used as the ride's primary key so that subsequent
-- CompleteNudge / CancelNudge calls can look up the same ride.
createNudgeBookingAndRideInDB ::
  Merchant ->
  Person ->
  DVeh.Vehicle ->
  Id DMOC.MerchantOperatingCity ->
  LatLong -> -- driverLoc (start point)
  LatLong -> -- hotspotLoc (destination)
  Id DRide.Ride -> -- pre-generated nudgeId becomes the ride ID
  Maybe Meters ->
  Flow (DBooking.Booking, DRide.Ride)
createNudgeBookingAndRideInDB merchant driver vehicle merchantOpCityId driverLoc hotspotLoc rideId mbRoadDist = do
  now <- getCurrentTime
  mbPayoutCfg <- getPayoutConfigFromCohort (cast driver.id)
  bookingId <- Id <$> generateGUID
  fareParamsId <- Id <$> generateGUID
  transactionId <- generateGUID
  quoteId <- generateGUID
  fromLocId <- Id <$> generateGUID
  toLocId <- Id <$> generateGUID

  let estimatedDistMeters = fromMaybe (highPrecMetersToMeters (distanceBetweenInMeters driverLoc hotspotLoc)) mbRoadDist
      routeDistanceKm = fromIntegral estimatedDistMeters.getMeters / 1000.0 :: Double
      estimatedFare = case mbPayoutCfg of
        Just cfg ->
          realToFrac (max 0.0 (routeDistanceKm - cfg.bufferDistanceKm)) * cfg.payoutAmountPerKm
        Nothing -> 0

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

  toAddr <- getHotspotAddress merchant.id merchantOpCityId hotspotLoc emptyAddr

  let fromLocation =
        DL.Location
          { id = fromLocId,
            lat = driverLoc.lat,
            lon = driverLoc.lon,
            address = emptyAddr,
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

  let vehicleServiceTier = fromMaybe DTC.AUTO_RICKSHAW (listToMaybe vehicle.selectedServiceTiers)
      bapId = merchant.subscriberId.getShortId
      booking =
        DBooking.Booking
          { id = bookingId,
            transactionId = transactionId,
            quoteId = quoteId,
            status = DBooking.NEW,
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
            bookingType = DBooking.NudgeRide,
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
            tripId = Nothing
          }

  QFP.create fareParams
  QBooking.createBooking booking

  let otp = "0000"
  rideWithAutoId <- SLRide.buildRide driver booking Nothing otp Nothing Nothing Nothing now vehicle False (Just True) Nothing Nothing Nothing Nothing Nothing Nothing
  -- Override the auto-generated ride ID with the pre-announced nudgeId so that
  -- CompleteNudge / CancelNudge can look up this ride using the same nudgeId.
  trackingUrl <- SLRide.buildTrackingUrl rideId
  let ride =
        rideWithAutoId
          { DRide.id = rideId,
            DRide.trackingUrl = trackingUrl,
            DRide.nudgeRideMetadata = Just (Ae.object ["isNudgeRide" Ae..= True])
          }
  rideDetails <- SLRide.buildRideDetails booking ride driver vehicle
  QRide.createRide ride
  QRideD.create rideDetails

  -- Store payout config in Redis for use at ride end
  whenJust mbPayoutCfg $ \cfg ->
    Redis.setExp (nudgeRidePayoutCfgKey ride.id) cfg nudgeRideTtlSeconds

  -- Schedule stale-ride cleanup job for 2 hours from now
  let cleanupTime = addUTCTime (fromIntegral nudgeRideTtlSeconds) now
  QAllJ.createJobByTime @_ @'CompleteStaleNudgeRide (Just merchant.id) (Just merchantOpCityId) cleanupTime $
    CompleteStaleNudgeRideJobData {rideId = ride.id, driverId = driver.id}

  pure (booking, ride)

triggerNudgeRidePayout ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r,
    FinanceBeamFlow.BeamFlow m r,
    PaymentBeamFlow.BeamFlow m r,
    CoreMetrics m,
    PostActionsEnv r
  ) =>
  DBooking.Booking ->
  DRide.Ride ->
  Id Person ->
  m ()
triggerNudgeRidePayout booking ride driverId = do
  mbPayoutCfg <- Redis.safeGet (nudgeRidePayoutCfgKey ride.id)
  let payoutAmt = case (mbPayoutCfg :: Maybe NudgePayoutConfig) of
        Just cfg ->
          let traveledKm = realToFrac ride.traveledDistance.getHighPrecMeters / 1000.0 :: Double
              chargeableKm = max 0.0 (traveledKm - cfg.bufferDistanceKm)
              rawAmt = realToFrac chargeableKm * cfg.payoutAmountPerKm
           in min booking.estimatedFare rawAmt
        Nothing -> booking.estimatedFare
  when (payoutAmt > 0) $ do
    res <-
      SLFW.createWalletEntryDelta
        DRIVER
        driverId.getId
        payoutAmt
        booking.currency
        booking.providerId.getId
        ride.merchantOperatingCityId.getId
        SLFW.walletReferenceNudgePayout
        ride.id.getId
        Nothing
    case res of
      Right _ -> logInfo $ "NudgeRide payout credited to wallet: " <> ride.id.getId
      Left err -> logError $ "NudgeRide wallet credit failed: " <> show err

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
