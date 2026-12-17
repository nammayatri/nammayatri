{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.Confirm where

import BecknV2.OnDemand.Settlement (EstimateOfferDiscount (EstimateOfferDiscount))
import qualified BecknV2.OnDemand.Types as Spec
import qualified Data.HashMap.Strict as HM
import qualified Domain.Action.UI.Driver as DDriver
import qualified Domain.Action.UI.DriverReferral as DUR
import qualified Domain.Action.UI.Ride.CancelRide.Internal as CancelRideInternal
import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import Domain.Types
import Domain.Types.Booking as DRB
import qualified Domain.Types.DriverQuote as DDQ
import qualified Domain.Types.DriverReferral as Fields
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.Quote as DQ
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderDetails as DRD
import qualified Domain.Types.SearchRequest as Fields
import qualified Domain.Types.SearchTry as Fields
import Domain.Types.SharedRoute (perSeatKey)
import qualified Domain.Types.TransporterConfig as DTMT
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.VehicleVariant as DV
import Environment
import Kernel.External.Encryption
import qualified Kernel.External.Maps as Maps
import Kernel.Prelude
import qualified Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import qualified Kernel.Types.Registry.Subscriber as Subscriber
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified SharedLogic.AddOn as SAddOn
import qualified SharedLogic.Allocator as Alloc
import SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers (sendSearchRequestToDrivers')
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.CallBAP as BP
import SharedLogic.DriverPool.Types
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.MerchantPaymentMethod
import qualified SharedLogic.MetricsLabels as SML
import SharedLogic.Ride
import qualified SharedLogic.RiderDetails as SRD
import SharedLogic.SearchTry
import qualified SharedLogic.SharedRoute.Run as Run
import qualified SharedLogic.SpecialZoneDriverDemand as SpecialZoneDriverDemand
import Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.Queries.Booking as QRB
import qualified Storage.Queries.BusinessEvent as QBE
import qualified Storage.Queries.DriverQuote as QDQ
import Storage.Queries.DriverReferral as QDR
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRD
import Storage.Queries.RiderDriverCorrelation as SQR
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchTry as QST
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import TransactionLogs.Types

data DConfirmReq = DConfirmReq
  { bookingId :: Id DRB.Booking,
    vehicleVariant :: DV.VehicleVariant,
    customerMobileCountryCode :: Text,
    customerPhoneNumber :: Text,
    fromAddress :: DL.LocationAddress,
    toAddress :: Maybe DL.LocationAddress,
    mbRiderName :: Maybe Text,
    nightSafetyCheck :: Bool,
    consentToShareMobileNumber :: Maybe Bool,
    customerCallIdentity :: Maybe Text,
    enableFrequentLocationUpdates :: Bool,
    paymentId :: Maybe Text,
    paymentStatus :: Maybe Text, -- payment.status as sent by the BAP; echoed back in on_* callbacks
    enableOtpLessRide :: Bool,
    driverPreference :: Maybe [Text],
    customerDiscountAmount :: Maybe HighPrecMoney,
    customerLanguage :: Maybe Maps.Language,
    bookingDepositSecured :: Maybe HighPrecMoney,
    -- | A BAP can select more than one add-on on the same item -- empty when
    -- none was echoed, never a single Maybe.
    addOns :: [Spec.AddOn]
  }

-- | What a confirm was validated against: a driver's quote (dynamic offer), a static quote, a shared-route run's quote
-- (one booking every seat confirms), a ride-OTP quote, or a meter ride's.
data ValidatedQuote = DriverQuote DPerson.Person DDQ.DriverQuote | StaticQuote DQ.Quote | SharedRunQuote DQ.Quote | RideOtpQuote DQ.Quote | MeterRideQuote DPerson.Person DQ.Quote

data DConfirmResp = DConfirmResp
  { booking :: DRB.Booking,
    rideInfo :: Maybe RideInfo,
    fromLocation :: DL.Location,
    toLocation :: Maybe DL.Location,
    riderDetails :: DRD.RiderDetails,
    riderMobileCountryCode :: Text,
    riderPhoneNumber :: Text,
    riderName :: Maybe Text,
    transporter :: DM.Merchant,
    vehicleVariant :: DV.VehicleVariant,
    quoteType :: ValidatedQuote,
    cancellationFee :: Maybe PriceAPIEntity,
    paymentId :: Maybe Text,
    paymentMethodInfo :: Maybe DMPM.PaymentMethodInfo,
    isAlreadyFav :: Maybe Bool,
    favCount :: Maybe Int,
    -- | Rider reschedule: the booking the confirmed one replaces, retired once on_confirm is acked.
    rescheduledFromBookingId :: Maybe Text
  }

data RideInfo = RideInfo
  { ride :: DRide.Ride,
    vehicle :: DVeh.Vehicle,
    driver :: DPerson.Person
  }

-- | What a confirm's locks are scoped to: the booking; on a shared-route run, one booking confirmed once per seat, each
-- with its own transaction, so a seat's locks are its own. Read before the lock is taken (the scope decides the lock),
-- which is why validation and the handler read the booking again under it.
confirmLockScope :: (CacheFlow m r, EsqDBFlow m r) => DConfirmReq -> Text -> m (Text -> Text)
confirmLockScope req transactionId = do
  isSharedRun <- maybe False (isSharedRouteTrip . (.tripCategory)) <$> QRB.findById req.bookingId
  pure $ \key -> perSeatKey isSharedRun key transactionId

handler :: DM.Merchant -> DConfirmReq -> ValidatedQuote -> Flow DConfirmResp
handler merchant req validatedQuote = do
  booking <- QRB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  -- a shared-route run is one booking that every seat confirms, the later seats after a driver may have taken it
  let confirmable = case validatedQuote of
        SharedRunQuote _ -> [DRB.NEW, DRB.TRIP_ASSIGNED]
        _ -> [DRB.NEW]
  unless (booking.status `elem` confirmable) $ throwError (BookingInvalidStatus $ show booking.status)
  let mbMerchantOperatingCityId = Just booking.merchantOperatingCityId

  (storedRiderDetails, isNewRider) <- SRD.getRiderDetails booking.currency merchant.id mbMerchantOperatingCityId req.customerMobileCountryCode req.customerPhoneNumber booking.bapId req.nightSafetyCheck req.consentToShareMobileNumber
  unless isNewRider $ do
    QRD.updateNightSafetyChecks req.nightSafetyCheck storedRiderDetails.id
    whenJust req.consentToShareMobileNumber $ \consent -> QRD.updateConsentToShareMobileNumber (Just consent) storedRiderDetails.id
    when (req.customerMobileCountryCode /= storedRiderDetails.mobileCountryCode) $ QRD.updateMobileCountryCode req.customerMobileCountryCode storedRiderDetails.id
  whenJust req.customerCallIdentity $ \callIdentity -> QRB.updateRiderCallIdentity (Just callIdentity) booking.id
  let riderDetails =
        storedRiderDetails
          { DRD.consentToShareMobileNumber = maybe storedRiderDetails.consentToShareMobileNumber Just req.consentToShareMobileNumber,
            DRD.mobileCountryCode = req.customerMobileCountryCode
          }

  case validatedQuote of
    DriverQuote driver driverQuote -> handleDynamicOfferFlow isNewRider driver driverQuote booking riderDetails
    StaticQuote quote -> handleStaticOfferFlow isNewRider quote booking riderDetails
    SharedRunQuote quote -> handleSharedRunFlowOnce isNewRider quote booking riderDetails
    RideOtpQuote quote -> handleRideOtpFlow isNewRider quote booking riderDetails
    MeterRideQuote driver quote -> handleMeterRideFlow isNewRider driver quote booking riderDetails
  where
    handleDynamicOfferFlow isNewRider driver driverQuote booking riderDetails = do
      updateBookingDetails isNewRider booking riderDetails
      uBooking <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
      mFleetOwnerId <- QFDA.findByDriverId driver.id True
      (ride, _, vehicle) <- initializeRide merchant driver uBooking Nothing (Just req.enableFrequentLocationUpdates) driverQuote.clientId (Just req.enableOtpLessRide) (mFleetOwnerId <&> (.fleetOwnerId) <&> Id) True False Nothing
      void $ deactivateExistingQuotes booking.merchantOperatingCityId merchant.id driver.id driverQuote.searchTryId (mkPrice (Just driverQuote.currency) driverQuote.estimatedFare) Nothing
      uBooking2 <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
      -- Booking confirmed: decrement demand at this pickup gate AND complete any
      -- Accepted pickup-zone request for this driver (supply -1). Idempotent with StartRide.
      fork "specialZoneCompletePickupZoneOnConfirm" $
        SpecialZoneDriverDemand.completePickupZoneRequestsForDriver driver.id uBooking2.id.getId uBooking2.pickupGateId (show $ DV.castServiceTierToVariant uBooking2.vehicleServiceTier)
      mkDConfirmResp (Just $ RideInfo {ride, driver, vehicle}) uBooking2 riderDetails Nothing

    handleRideOtpFlow isNewRider _ booking riderDetails = do
      now <- getCurrentTime
      let otpTtl = if booking.isScheduled then SBooking.scheduledSpecialZoneOtpTtl now booking.startTime else 3600
      otpCode <- generateRideOtp booking otpTtl (0 :: Integer)
      QRB.updateSpecialZoneOtpCode booking.id otpCode
      updateBookingDetails isNewRider booking riderDetails
      uBooking <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
      -- Special-zone OTP: customer is committed at this gate (demand fulfilled).
      -- No driver assigned yet — supply is decremented later when a driver enters the
      -- OTP and StartRide fires. SETNX-idempotent on bookingId, so safe vs StartRide.
      fork "specialZoneDemandDecrementOnOtpConfirm" $
        SpecialZoneDriverDemand.runDemandDecrementForBooking uBooking.id.getId uBooking.pickupGateId (show $ DV.castServiceTierToVariant uBooking.vehicleServiceTier)
      mkDConfirmResp Nothing uBooking riderDetails Nothing

    handleMeterRideFlow isNewRider driver _ booking riderDetails = do
      updateBookingDetails isNewRider booking riderDetails
      driverReferral <- QDR.findById driver.id
      dynamicReferralCode <-
        case driverReferral of
          Nothing -> do
            res <- DUR.generateReferralCode (Just driver.role) (driver.id, driver.merchantId, booking.merchantOperatingCityId)
            pure res.dynamicReferralCode
          Just dr -> pure dr.dynamicReferralCode
      uBooking <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
      mFleetOwnerId <- QFDA.findByDriverId driver.id True
      (ride, _, vehicle) <- initializeRide merchant driver uBooking dynamicReferralCode (Just req.enableFrequentLocationUpdates) Nothing (Just req.enableOtpLessRide) (mFleetOwnerId <&> (.fleetOwnerId) <&> Id) False False Nothing
      uBooking2 <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
      fork "specialZoneCompletePickupZoneOnMeterConfirm" $
        SpecialZoneDriverDemand.completePickupZoneRequestsForDriver driver.id uBooking2.id.getId uBooking2.pickupGateId (show $ DV.castServiceTierToVariant uBooking2.vehicleServiceTier)
      mkDConfirmResp (Just $ RideInfo {ride, driver, vehicle}) uBooking2 riderDetails Nothing

    -- A scheduled booking also claims its OTP's lookup entry; losing it means a confirm racing this one drew the same OTP.
    generateRideOtp booking otpTtl cnt = do
      otpCode <- generateUniqueOTPCode booking.merchantOperatingCityId.getId otpTtl cnt
      isClaimed <- if booking.isScheduled then SBooking.addScheduledSpecialZoneOtpBooking booking otpCode otpTtl else pure True
      if isClaimed
        then return otpCode
        else generateRideOtp booking otpTtl (cnt + 1)

    generateUniqueOTPCode merchantOperatingCityId otpTtl cnt = do
      when (cnt == 100) $ throwError (InternalError "Please try again in some time") -- Avoiding infinite loop (Todo: fix with something like LRU later)
      otpCode <- generateOTPCode
      isUnique <- checkAndStoreOTP merchantOperatingCityId otpTtl otpCode
      if isUnique
        then return otpCode
        else generateUniqueOTPCode merchantOperatingCityId otpTtl (cnt + 1)

    checkAndStoreOTP merchantOperatingCityId otpTtl otpCode = do
      let otpKey = mkSpecialZoneOtpKey merchantOperatingCityId otpCode
      isPresent :: Maybe Bool <- Redis.runInMultiCloudRedisMaybeResult $ Redis.get otpKey
      case isPresent of
        Nothing -> do
          Redis.setExp otpKey True otpTtl
          return True
        Just _ -> return False

    -- The seats of one run confirm at the same moment, each holding its own copy of the run. One seat at a time decides what
    -- the run needs, on the run as it stands: else a later seat, still holding the copy from before the first seat gave the
    -- run its driver, would give it to a second driver too.
    handleSharedRunFlowOnce isNewRider quote seatBooking riderDetails =
      Redis.withWaitAndLockRedis ("SharedRun:Handover:" <> seatBooking.id.getId) 60 50000 $ do
        booking <- QRB.findById seatBooking.id >>= fromMaybeM (BookingNotFound seatBooking.id.getId)
        handleSharedRunFlow isNewRider quote booking riderDetails

    -- A seat on a shared-route run confirms the run's booking (Domain.Action.Beckn.Init bound it to the run). The first
    -- seat gives the run its driver: the driver ops named in manual mode, else the vehicle bound to its route, else the
    -- scheduled board and the run's driver search, as any scheduled static offer. Every later seat is acknowledged on
    -- the run as it stands; when the run already has a driver, that seat is told so at once, as the first seats were.
    handleSharedRunFlow isNewRider quote booking riderDetails
      | isJust booking.searchTryId || booking.status /= DRB.NEW = do
        seatSold booking
        when isNewRider $ QRD.create riderDetails
        resp <- mkDConfirmResp Nothing booking riderDetails Nothing
        when (booking.status == DRB.TRIP_ASSIGNED) $ fork "shared run: tell the new seat its driver" $ tellSeatsTheDriver booking
        pure resp
      | otherwise = do
        seatSold booking
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist booking.merchantOperatingCityId.getId)
        -- the run goes to the driver ops named in manual mode (the search's dedicated driver), else to a driver of a vehicle
        -- bound to its route, through
        -- the accept a dashboard assignment of a scheduled booking runs (Domain.Action.UI.Driver): it closes the run's
        -- search, creates the ride and tells the rider platform, as for any scheduled booking
        searchReq <- QSRLite.findByIdLite quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
        candidates <- case searchReq.driverIdForSearch of
          Just driverId -> do
            driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
            pure [(driver, DRide.AssignedByOps)]
          Nothing -> maybe (pure []) (fmap (map (\d -> (d, DRide.AssignedByFleetOwner))) . Run.boundVehicleDrivers booking) booking.routeCode
        -- The run is handed to its driver without a broadcast, yet it keeps a search try as any accepted ride does: the accept
        -- below completes it (and the analytics read it), and a later drop of the run finds it to re-offer the run from
        unless (null candidates) $ do
          runSearchReq <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
          runPaymentMethodInfo <- resolveBookingPaymentMethodInfo booking
          runSearchTry <-
            buildSearchTry merchant.id runSearchReq [quote.id.getId] quote.id.getId booking.estimatedFare 0 Fields.INITIAL booking.tripCategory booking.billingCategory Nothing Nothing booking.fareParams.petCharges booking.id.getId (maybeToList quote.vehicleServiceTierName) booking.vehicleServiceTier booking.emailDomain booking.businessEmailDomain Nothing ((.paymentInstrument) <$> runPaymentMethodInfo) transporterConfig Nothing booking.addOnData booking.paymentChargeDetails [EstimateOfferDiscount quote.id.getId discount booking.fixedPriceIncludedCharges (show <$> booking.fixedPriceRedemptionMethod) | Just discount <- [booking.discountAmount]] Nothing
          void $ QST.create runSearchTry
          QRB.updateSearchTryId booking.id runSearchTry.id
        handed <- handTo transporterConfig candidates
        if handed
          then do
            when isNewRider $ QRD.create riderDetails
            uBooking <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
            mkDConfirmResp Nothing uBooking riderDetails Nothing
          else handleStaticOfferFlow isNewRider quote booking riderDetails
      where
        handTo _ [] = pure False
        handTo transporterConfig ((driver, mode) : rest) =
          withTryCatch "sharedRun:handToDriver" (DDriver.acceptScheduledBookingWithPreFetched merchant transporterConfig booking driver Nothing (Just booking) (Just mode)) >>= \case
            Right _ -> do
              logInfo $ "shared run " <> booking.id.getId <> " handed to driver " <> driver.id.getId
              pure True
            Left err -> do
              logError $ "shared run " <> booking.id.getId <> ": driver " <> driver.id.getId <> " could not take it: " <> show err
              handTo transporterConfig rest

    -- every seat's confirm is one more seat sold on the run: its occupancy, which prices the later seats and settles the
    -- run's fare at its end (the no-shows come off it as the run leaves their stop, Domain.Action.UI.Ride)
    seatSold booking = QRB.updateNumberOfPassengers (Just (fromMaybe 0 booking.numberOfPassengers + 1)) booking.id

    -- the run's RIDE_ASSIGNED, sent again: the rider platform applies it to every seat that has not heard it yet
    tellSeatsTheDriver booking = do
      mbRide <- QRide.findActiveByRBId booking.id
      whenJust mbRide $ \ride -> do
        driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
        vehicle <- QVehicle.findById ride.driverId >>= fromMaybeM (VehicleNotFound ride.driverId.getId)
        BP.sendRideAssignedUpdateToBAP booking ride driver vehicle

    handleStaticOfferFlow isNewRider quote booking riderDetails = do
      updateBookingDetails isNewRider booking riderDetails
      searchReq0 <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
      -- Rider reschedule: the booking this one replaces is checked and its driver becomes this search's
      -- dedicated driver. It is retired only once the BAP has acked on_confirm (API.Beckn.Confirm).
      searchReq <- CancelRideInternal.prepareRescheduledBooking searchReq0
      let mbDriverExtraFeeBounds = ((,) <$> searchReq.estimatedDistance <*> (join $ (.driverExtraFeeBounds) <$> quote.farePolicy)) <&> \(dist, driverExtraFeeBounds) -> DFP.findDriverExtraFeeBoundsByDistance dist driverExtraFeeBounds
          driverPickUpCharge = join $ USRD.extractDriverPickupCharges <$> ((.farePolicyDetails) <$> quote.farePolicy)
          driverParkingCharge = join $ (.parkingCharge) <$> quote.farePolicy
      tripQuoteDetail <- buildTripQuoteDetail searchReq booking.tripCategory booking.vehicleServiceTier quote.vehicleServiceTierName booking.estimatedFare (Just booking.isDashboardRequest) (mbDriverExtraFeeBounds <&> (.minFee)) (mbDriverExtraFeeBounds <&> (.maxFee)) (mbDriverExtraFeeBounds <&> (.stepFee)) (mbDriverExtraFeeBounds <&> (.defaultStepFee)) driverPickUpCharge driverParkingCharge quote.id.getId [] False booking.fareParams.congestionCharge booking.fareParams.petCharges booking.fareParams.priorityCharges booking.commission booking.fareParams.tollCharges booking.fareParams.govtCharges booking.fareParams.driverCancellationNotAllowed booking.fareParams.bufferedFare Nothing Nothing
      paymentMethodInfo <- resolveBookingPaymentMethodInfo booking
      let driverSearchBatchInput =
            DriverSearchBatchInput
              { sendSearchRequestToDrivers = sendSearchRequestToDrivers',
                merchant,
                searchReq,
                tripQuoteDetails = [tripQuoteDetail],
                customerExtraFee = Nothing,
                negativeFareAdjustment = Nothing,
                paymentChargeDetails = booking.paymentChargeDetails,
                estimateOfferDiscounts = [EstimateOfferDiscount tripQuoteDetail.estimateOrQuoteId discount booking.fixedPriceIncludedCharges (show <$> booking.fixedPriceRedemptionMethod) | Just discount <- [booking.discountAmount]],
                messageId = booking.id.getId,
                billingCategory = booking.billingCategory,
                isRepeatSearch = False,
                isAllocatorBatch = False,
                paymentMethodInfo = paymentMethodInfo,
                riderDetails = Just riderDetails,
                emailDomain = booking.emailDomain,
                businessEmailDomain = booking.businessEmailDomain,
                driverPreference = req.driverPreference,
                addOnData = booking.addOnData,
                betterDriverSearchForBookingId = Nothing
              }
      searchTry <- initiateDriverSearchBatch driverSearchBatchInput
      QRB.updateSearchTryId booking.id searchTry.id
      uBooking <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
      -- Listed on the driver board only once the rider has confirmed, not at init.
      when uBooking.isScheduled $ SBooking.addScheduledBookingInRedis uBooking
      -- Static offer Confirm: customer is committed at this gate (demand fulfilled).
      -- Driver gets matched later via the new search batch; supply tracking happens
      -- through that flow's StartRide. SETNX-idempotent on bookingId.
      fork "specialZoneDemandDecrementOnStaticConfirm" $
        SpecialZoneDriverDemand.runDemandDecrementForBooking uBooking.id.getId uBooking.pickupGateId (show $ DV.castServiceTierToVariant uBooking.vehicleServiceTier)
      resp <- mkDConfirmResp Nothing uBooking riderDetails paymentMethodInfo
      pure resp {rescheduledFromBookingId = searchReq.rescheduledFromBookingId}

    updateBookingDetails isNewRider booking riderDetails = do
      when isNewRider $ QRD.create riderDetails
      QRB.updateRiderIdAndConsentSnapshot booking.id riderDetails.id riderDetails.consentToShareMobileNumber
      -- a shared-route run's locations are its stops, shared by every seat: a seat's own pickup and drop never rename them
      unless (isSharedRouteTrip booking.tripCategory) $ do
        QL.updateAddress booking.fromLocation.id req.fromAddress
        whenJust booking.toLocation $ \toLocation -> do
          whenJust req.toAddress $ \toAddress -> QL.updateAddress toLocation.id toAddress
      whenJust req.mbRiderName $ QRB.updateRiderName booking.id
      whenJust req.paymentId $ QRB.updatePaymentId booking.id
      whenJust req.paymentStatus $ \status -> QRB.updatePaymentStatus (Just status) booking.id
      whenJust req.customerDiscountAmount $ QRB.updateDiscountAmount booking.id
      whenJust req.customerLanguage $ QRB.updateCustomerLanguage booking.id
      when (req.bookingDepositSecured /= booking.bookingDeposit) $
        QRB.updateBookingDeposit req.bookingDepositSecured booking.id
      QBE.logRideConfirmedEvent booking.id booking.distanceUnit

    mkDConfirmResp mbRideInfo uBooking riderDetails mbPaymentMethodInfo = do
      cityLabel <- SML.getCityLabel uBooking.merchantOperatingCityId
      metricsDistanceBucketEdges <- SML.getDistanceBucketEdges uBooking.merchantOperatingCityId
      let (pickupZone, dropZone) = SML.specialZoneLabels uBooking.area
      Metrics.incrementBookingCreatedCount merchant.shortId.getShortId cityLabel (show uBooking.vehicleServiceTier) (SML.distanceBucketLabel metricsDistanceBucketEdges uBooking.estimatedDistance) pickupZone dropZone
      mDriverStats <-
        if isNothing mbRideInfo
          then pure Nothing
          else QDriverStats.findById (fromJust mbRideInfo).driver.id
      isFav <-
        if isNothing mbRideInfo
          then pure Nothing
          else do
            let rideInfo = fromJust mbRideInfo
            isAlreadyFav' <- SQR.checkRiderFavDriver (fromMaybe "" uBooking.riderId) rideInfo.driver.id True
            case isAlreadyFav' of
              Just _ -> pure $ Just True
              Nothing -> pure $ Just False
      paymentMethodInfo <- case mbPaymentMethodInfo of
        Just info -> pure $ Just info
        Nothing -> resolveBookingPaymentMethodInfo uBooking
      pure $
        DConfirmResp
          { booking = uBooking,
            rideInfo = mbRideInfo,
            riderDetails,
            riderMobileCountryCode = riderDetails.mobileCountryCode,
            riderPhoneNumber = req.customerPhoneNumber,
            riderName = req.mbRiderName,
            transporter = merchant,
            fromLocation = uBooking.fromLocation,
            toLocation = uBooking.toLocation,
            vehicleVariant = req.vehicleVariant,
            quoteType = validatedQuote,
            cancellationFee = Nothing,
            paymentId = req.paymentId,
            paymentMethodInfo,
            isAlreadyFav = isFav,
            favCount = mDriverStats <&> (.favRiderCount),
            rescheduledFromBookingId = Nothing
          }

validateRequest ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    Metrics.HasBPPMetrics m r,
    HasPrettyLogger m r,
    HasHttpClientOptions r c,
    EncFlow m r,
    HasFlowEnv m r '["selfUIUrl" ::: BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasLongDurationRetryCfg r c,
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r,
    Alloc.SchedulerJobFlow r
  ) =>
  Subscriber.Subscriber ->
  Id DM.Merchant ->
  DConfirmReq ->
  UTCTime ->
  DTMT.TransporterConfig ->
  m (DM.Merchant, ValidatedQuote)
validateRequest subscriber transporterId req now transporterConfig = do
  booking <- QRB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  let transporterId' = booking.providerId
  transporter <- QM.findById transporterId' >>= fromMaybeM (MerchantNotFound transporterId'.getId)
  unless (transporterId' == transporterId) $ throwError AccessDenied
  let bapMerchantId = booking.bapId
  unless (subscriber.subscriber_id == bapMerchantId) $ throwError AccessDenied
  isValueAddNP <- CQVAN.isValueAddNP booking.bapId
  let isOndcScheduledRideSupportEnabled = fromMaybe False transporterConfig.enableOndcScheduledRideSupport
  -- OneWay OneWayOnDemandStaticOffer is the only category the pilot newly allows for non-value-add (external) BAPs -- everything else they were never validated for must stay blocked, even in a pilot-enabled city.
  -- This allows the two pre-existing dynamic-offer categories always, and OneWay OneWayOnDemandStaticOffer only when the city has the pilot enabled.
  let isAllowedForNonValueAddNP = case booking.tripCategory of
        OneWay OneWayOnDemandDynamicOffer -> True
        CrossCity OneWayOnDemandDynamicOffer _ -> True
        OneWay OneWayOnDemandStaticOffer -> isOndcScheduledRideSupportEnabled
        _ -> False
  when isOndcScheduledRideSupportEnabled $
    SAddOn.verifyAddOnEcho booking.addOnData booking.merchantOperatingCityId (Just booking.vehicleServiceTier) req.addOns
  when (not isValueAddNP && not isAllowedForNonValueAddNP) $
    throwError (InvalidRequest $ "Unserviceable trip category:-" <> show booking.tripCategory)
  case booking.tripCategory of
    OneWay OneWayOnDemandDynamicOffer -> getDriverQuoteDetails booking transporter
    OneWay OneWayRideOtp -> getRideOtpQuoteDetails booking transporter
    Rental RideOtp -> getRideOtpQuoteDetails booking transporter
    IntercityRental RideOtp _ -> getRideOtpQuoteDetails booking transporter
    RideShare RideOtp -> getRideOtpQuoteDetails booking transporter
    OneWay OneWayOnDemandStaticOffer -> getStaticQuoteDetails booking transporter
    Rental OnDemandStaticOffer -> getStaticQuoteDetails booking transporter
    IntercityRental OnDemandStaticOffer _ -> getStaticQuoteDetails booking transporter
    RideShare OnDemandStaticOffer -> getStaticQuoteDetails booking transporter
    InterCity OneWayOnDemandDynamicOffer _ -> getDriverQuoteDetails booking transporter
    InterCity OneWayRideOtp _ -> getRideOtpQuoteDetails booking transporter
    InterCity OneWayOnDemandStaticOffer _ -> getStaticQuoteDetails booking transporter
    CrossCity OneWayOnDemandDynamicOffer _ -> getDriverQuoteDetails booking transporter
    CrossCity OneWayRideOtp _ -> getRideOtpQuoteDetails booking transporter
    CrossCity OneWayOnDemandStaticOffer _ -> getStaticQuoteDetails booking transporter
    Ambulance OneWayOnDemandDynamicOffer -> getDriverQuoteDetails booking transporter
    Ambulance OneWayOnDemandStaticOffer -> getStaticQuoteDetails booking transporter
    Ambulance OneWayRideOtp -> getRideOtpQuoteDetails booking transporter -- should create new mode?
    Delivery OneWayOnDemandDynamicOffer -> getDriverQuoteDetails booking transporter
    Delivery OneWayOnDemandStaticOffer -> getStaticQuoteDetails booking transporter
    Delivery OneWayRideOtp -> getRideOtpQuoteDetails booking transporter
    OneWay MeterRide -> getMeterRideQuoteDetails booking transporter
    -- FIX: this case previously had no EasyBooking branch (only a catch-all), so it silently
    -- fell through to "UNSUPPORTED TYPE CATEGORY" at confirm time — same generic, static-quote
    -- handling as Rental's static-offer branch above (EasyBooking is QuoteBased just like it).
    -- RideOtp mode deliberately not handled yet (never produced at dispatch, see Search.hs).
    EasyBooking OnDemandStaticOffer -> getStaticQuoteDetails booking transporter
    SharedRoute _ -> getSharedRunQuoteDetails booking transporter
    _ -> throwError . InvalidRequest $ "UNSUPPORTED TYPE CATEGORY" <> show booking.tripCategory
  where
    getDriverQuoteDetails booking transporter = do
      driverQuote <- QDQ.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      driver <- QPerson.findById driverQuote.driverId >>= fromMaybeM (PersonNotFound driverQuote.driverId.getId)
      unless (driverQuote.validTill > now || driverQuote.status == DDQ.Active) $ do
        SBooking.cancelBooking booking (Just driver) transporter
        throwError $ QuoteExpired driverQuote.id.getId
      return (transporter, DriverQuote driver driverQuote)

    getRideOtpQuoteDetails booking transporter = do
      quote <- getQuote booking transporter
      return (transporter, RideOtpQuote quote)

    getStaticQuoteDetails booking transporter = do
      quote <- getQuote booking transporter
      return (transporter, StaticQuote quote)

    -- a seat on a shared-route run confirms the run's booking, whose quote is the run's (a static offer)
    getSharedRunQuoteDetails booking transporter = do
      quote <- getQuote booking transporter
      return (transporter, SharedRunQuote quote)

    getMeterRideQuoteDetails booking transporter = do
      quote <- getQuote booking transporter
      searchReq <- QSRLite.findByIdLite quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
      driverIdForSearch <- searchReq.driverIdForSearch & fromMaybeM (InvalidRequest $ "Driver Id for search not found for meter ride searchId: " <> quote.searchRequestId.getId)
      driver <- QPerson.findById driverIdForSearch >>= fromMaybeM (PersonNotFound driverIdForSearch.getId)
      return (transporter, MeterRideQuote driver quote)

    getQuote booking transporter = do
      quote <- QQuote.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      unless (quote.validTill > now) $ do
        SBooking.cancelBooking booking Nothing transporter
        throwError $ QuoteExpired quote.id.getId
      return quote

mkSpecialZoneOtpKey :: Text -> Text -> Text
mkSpecialZoneOtpKey merchantOperatingCityId otpCode = "SpecialZoneBooking:MerchantOperatingCityId:" <> show merchantOperatingCityId <> "Otp:" <> show otpCode
