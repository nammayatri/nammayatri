{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.Update where

import qualified API.Types.UI.EditBooking as EditBooking
import qualified Beckn.Types.Core.Taxi.Common.Location as Common
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.FareBreakup.Core as Fields
import Data.List (last)
import qualified Data.List as List
import Data.List.Split (chunksOf)
import Data.Maybe
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Action.Beckn.Search as DSearch
import qualified Domain.Action.Internal.ViolationDetection as VID
import qualified Domain.Action.UI.EditBooking as EditBooking
import qualified Domain.Action.UI.Location as DL
import qualified Domain.Action.UI.Ride.Common as RideCommon
import Domain.Action.UI.Ride.EndRide.Internal
import qualified Domain.Types as DVST
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.ConditionalCharges as Fields
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.FarePolicy as DFullFarePolicy (FullFarePolicyD (..))
import qualified "beckn-spec" Domain.Types.Invoice as BeckInvoice
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import Domain.Types.OnUpdate
import qualified Domain.Types.Overlay as DOverlay
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as Fields
import qualified Domain.Types.RideRoute as RR
import qualified Domain.Types.StopInformation as Fields
import qualified Domain.Types.TransporterConfig as DTConf
import Domain.Types.Trip (isRideOtpTrip)
import qualified Domain.Types.Trip as DTC
import qualified Domain.Types.VehicleServiceTier as Fields
import Environment
import EulerHS.Prelude hiding (drop, id, state)
import Kernel.Beam.Functions as B
import qualified Kernel.External.Maps.HasCoordinates as HC
import Kernel.External.Notification.FCM.Types as FCM
import qualified Kernel.External.Notification.FCM.Types as CallAPIDetails (CallAPIDetails (..))
import Kernel.External.Types
import Kernel.Prelude (safeInit)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import Lib.LocationUpdates (editDestinationSnapEntityIdSuffix)
import Lib.LocationUpdates.Internal
import qualified Lib.Types.SpecialLocation as SL
import qualified SharedLogic.AcUpgradeFlow as AcUpgradeFlow
import SharedLogic.CallBAP
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.ClientFeatures as SClientFeatures
import qualified SharedLogic.External.LocationTrackingService.Flow as LTS
import qualified SharedLogic.External.LocationTrackingService.Types as Fields
import SharedLogic.FareCalculator
import qualified SharedLogic.FareCalculator as FC
import SharedLogic.FarePolicy
import SharedLogic.Finance.RideInvoice (markBookingInvoicesStatus)
import qualified SharedLogic.FleetEngine as FleetEngine
import qualified SharedLogic.LocationMapping as SLM
import qualified SharedLogic.ParkingFeeExemption as SPFE
import qualified SharedLogic.PassengerLuggage as SPL
import SharedLogic.Ride
import qualified SharedLogic.RideEditCharge as SRideEditCharge
import qualified SharedLogic.Type as SLT
import Storage.Beam.Toll ()
import qualified Storage.CachedQueries.DomainDiscountConfig as CQDDC
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.Overlay as CMP
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as SQSRLite
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRD
import qualified Storage.Queries.StopInformation as QSI
import Toll.SharedLogic.TollsDetector
import qualified Tools.ActorInfo as ActorInfo
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Maps as Maps
import qualified Tools.Notifications as Notify

data DUpdateReq
  = UPaymentCompletedReq PaymentCompletedReq
  | UEditLocationReq EditLocationReq
  | UAddStopReq AddStopReq
  | UEditStopReq EditStopReq
  | UUpdateStopsReq UpdateStopsReq
  | UChangeServiceTierReq ChangeServiceTierReq
  | UAddBaggageReq AddBaggageReq
  | UAcUpgradeReq AcUpgradeFlow.AcUpgradeReq

data PaymentCompletedReq = PaymentCompletedReq
  { bookingId :: Id DBooking.Booking,
    rideId :: Id DRide.Ride,
    paymentStatus :: PaymentStatus,
    paymentMethodInfo :: DMPM.PaymentMethodInfo
  }

data EditLocationReq = EditLocationReq
  { bookingId :: Id DBooking.Booking,
    rideId :: Maybe (Id DRide.Ride),
    origin' :: Maybe DL.Location',
    destination' :: Maybe DL.Location',
    -- | Set only when the BAP sent the EDIT_STOPS tag: the stops it wants still to be reached, in order
    -- (Just [] removes them all). Nothing keeps today's destination edit.
    stops' :: Maybe [DL.Location'],
    status :: Enums.OrderStatus,
    bapBookingUpdateRequestId :: Text,
    transactionId :: Text
  }

data AddStopReq = AddStopReq
  { bookingId :: Id DBooking.Booking,
    stops' :: [DL.Location']
  }

data EditStopReq = EditStopReq
  { bookingId :: Id DBooking.Booking,
    stops' :: [DL.Location']
  }

data UpdateStopsReq = UpdateStopsReq
  { bookingId :: Id DBooking.Booking,
    stopsVersion :: Maybe Int,
    stops :: [RequestedStop DL.Location']
  }

data RequestedStop location
  = KeepStop Int
  | AddStop location
  deriving (Functor)

data ChangeServiceTierReq = ChangeServiceTierReq
  { bookingId :: Id DBooking.Booking,
    newVehicleServiceTier :: DVST.ServiceTierType,
    bppQuoteId :: Text
  }

data AddBaggageReq = AddBaggageReq
  { bookingId :: Id DBooking.Booking,
    numberOfLuggages :: Int
  }

mkLocation :: Id DMOC.MerchantOperatingCity -> DL.Location' -> DL.Location
mkLocation merchantOperatingCityId DL.Location' {..} = DL.Location {merchantOperatingCityId = Just merchantOperatingCityId, ..}

getBookingId :: DUpdateReq -> Id DBooking.Booking
getBookingId (UPaymentCompletedReq req) = req.bookingId
getBookingId (UEditLocationReq req) = req.bookingId
getBookingId (UAddStopReq req) = req.bookingId
getBookingId (UEditStopReq req) = req.bookingId
getBookingId (UUpdateStopsReq req) = req.bookingId
getBookingId (UChangeServiceTierReq req) = req.bookingId
getBookingId (UAddBaggageReq req) = req.bookingId
getBookingId (UAcUpgradeReq req) = req.bookingId

data PaymentStatus = PAID | NOT_PAID

handler :: DUpdateReq -> Flow ()
handler (UPaymentCompletedReq req@PaymentCompletedReq {}) = do
  unless (req.paymentMethodInfo.paymentType == DMPM.ON_FULFILLMENT) $
    throwError $ InvalidRequest "Payment completed update available only for ON_FULFILLMENT payments."
  unless (req.paymentMethodInfo.collectedBy == DMPM.BAP) $
    throwError $ InvalidRequest "Payment completed update available only when BAP collect payment."
  when (req.paymentMethodInfo.paymentInstrument `elem` [DMPM.Cash, DMPM.BoothOnline]) $
    throwError $ InvalidRequest "Payment completed update not available for cash"
  booking <- QRB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  ride <-
    QRide.findById req.rideId
      >>= fromMaybeM (RideNotFound booking.id.getId)
  unless (ride.status == DRide.COMPLETED) $
    throwError $ RideInvalidStatus ("Ride is not completed yet." <> Text.pack (show ride.status))
  ActorInfo.withRequestIdActorInfo $
    markBookingInvoicesStatus
      ( case req.paymentStatus of
          PAID -> FInvoice.Paid
          NOT_PAID -> FInvoice.Issued
      )
      BeckInvoice.Ride
      booking.id
  logTagInfo "Payment completed : " ("bookingId " <> req.bookingId.getId <> ", rideId " <> req.rideId.getId)
handler (UAddStopReq AddStopReq {..}) = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  let stops = mkLocation booking.merchantOperatingCityId <$> stops'
  case listToMaybe stops of
    Nothing -> throwError (InvalidRequest $ "No stop information received from rider side for booking " <> bookingId.getId)
    Just loc -> processStop booking loc False
handler (UEditStopReq EditStopReq {..}) = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  let stops = mkLocation booking.merchantOperatingCityId <$> stops'
  case listToMaybe stops of
    Nothing -> throwError (InvalidRequest $ "No stop information received from rider side for booking " <> bookingId.getId)
    Just loc -> processStop booking loc True
handler (UUpdateStopsReq UpdateStopsReq {..}) = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  updateStopsFromRider booking stopsVersion (map (fmap (mkLocation booking.merchantOperatingCityId)) stops)
handler (UChangeServiceTierReq ChangeServiceTierReq {..}) = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  unless (booking.status == DBooking.NEW) $
    throwError $ ChangeServiceTierInvalidBookingStatus (show booking.status)
  unless (isRideOtpTrip booking.tripCategory) $
    throwError ChangeServiceTierNotSupported
  when (newVehicleServiceTier == booking.vehicleServiceTier) $
    throwError ChangeServiceTierSameTier

  -- Load the quote from the original search to get pre-calculated fare
  quote <- QQuote.findById (Id bppQuoteId) >>= fromMaybeM (ChangeServiceTierQuoteNotFound bppQuoteId)
  unless (quote.vehicleServiceTier == newVehicleServiceTier) $
    throwError ChangeServiceTierQuoteTierMismatch

  -- NOTE: Ignoring quote expiry for now. The booking is already confirmed,
  -- and the quote's fare was valid at search time. If we need expiry checks
  -- later, add: unless (quote.validTill > now) $ throwError QuoteExpired

  -- Look up VehicleServiceTier config for AC/seating info
  mbVehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow newVehicleServiceTier booking.merchantOperatingCityId (booking.area >>= SL.pickupSpecialZoneIdFromArea)
  let tollApplicable = DVST.isTollApplicableForTrip newVehicleServiceTier booking.tripCategory

  -- A booking with a passenger and luggage group must fit the new tier, and the group is priced for it
  let isLuggageFitOn = (quote.farePolicy >>= (.luggageFitEnabled)) == Just True
  when isLuggageFitOn $
    unless (SPL.fitsStoredPassengerLuggage Nothing mbVehicleServiceTierItem booking.numberOfPassengers booking.numberOfCheckInBags booking.numberOfCabinBags) $
      throwError (InvalidRequest "The new service tier cannot take this booking's passengers and luggage.")
  let mbExcessHalfUnits = if isLuggageFitOn && isJust booking.numberOfPassengers then mbVehicleServiceTierItem >>= \tier -> SPL.excessLuggageHalfUnits tier booking.numberOfCheckInBags booking.numberOfCabinBags else Nothing
      mbPerLuggageCharge = DFP.perUnitLuggageCharge (Just True) (quote.farePolicy >>= (.perLuggageCharge))
      luggageFareChange = SPL.luggageFareAdjustment mbExcessHalfUnits mbPerLuggageCharge quote.fareParams.luggageCharge

  -- Use the quote's pre-calculated fare params; the quote keeps the luggage fare for later reallocation
  newFareParamsId <- generateGUID
  let luggageCharge = SPL.excessLuggageCharge mbPerLuggageCharge mbExcessHalfUnits
      quoteEstimatedFare = quote.estimatedFare + luggageFareChange
      quoteFareParams
        | luggageFareChange == 0 = quote.fareParams
        | otherwise = quote.fareParams {DFP.id = newFareParamsId, DFP.luggageCharge = if luggageCharge > 0 then Just luggageCharge else Nothing}

  mbQuoteFarePolicy <- getFarePolicyByEstOrQuoteIdWithoutFallback quote.id.getId
  commission <- FC.calculateCommission quote.fareParams mbQuoteFarePolicy
  let cancellationDuesCommission = FC.calculateCancellationDuesCommission booking.cancellationDuesCommission quote.fareParams
  refreshedDiscount <- CallBAPInternal.refreshOfferDiscount booking booking.discountAmount (Just newVehicleServiceTier) booking.fareParams quoteFareParams
  let discountAmount = FC.clampDiscountToDiscountable booking.fixedPriceIncludedCharges quoteFareParams refreshedDiscount
      chargeRes = FC.finalisePaymentCharge booking.paymentChargeDetails quoteEstimatedFare (fromMaybe 0 quote.fareParams.paymentProcessingFee + fromMaybe 0 quote.fareParams.paymentProcessingFeeTax) discountAmount quoteFareParams
      newEstimatedFare = chargeRes.adjustedFare
      newFareParams = chargeRes.adjustedFareParams

  -- Persist new fare params and update booking
  when (luggageFareChange /= 0) $ do
    QFP.create quoteFareParams
    QQuote.updateEstimatedFareAndFareParameters quote.id quoteEstimatedFare quoteFareParams.id
  QFP.updatePaymentCharge quoteFareParams newFareParams
  QRB.updateVehicleServiceTierAndFare
    booking
      { DBooking.vehicleServiceTier = newVehicleServiceTier,
        DBooking.vehicleServiceTierName = fromMaybe booking.vehicleServiceTierName quote.vehicleServiceTierName,
        DBooking.quoteId = getId quote.id,
        DBooking.fareParams = newFareParams,
        DBooking.estimatedFare = newEstimatedFare,
        DBooking.estimatedCongestionCharge = newFareParams.congestionCharge,
        DBooking.vehicleServiceTierAirConditioned = (mbVehicleServiceTierItem >>= (.airConditionedThreshold)) <|> booking.vehicleServiceTierAirConditioned,
        DBooking.vehicleServiceTierSeatingCapacity = (mbVehicleServiceTierItem >>= (.seatingCapacity)) <|> booking.vehicleServiceTierSeatingCapacity,
        DBooking.isAirConditioned = (mbVehicleServiceTierItem >>= (.isAirConditioned)) <|> booking.isAirConditioned,
        DBooking.commission = commission,
        DBooking.cancellationDuesCommission = cancellationDuesCommission,
        DBooking.cancellationDuesCommissionTaxBreakup = FC.calculateCancellationDuesCommissionTax booking.cancellationDuesCommissionTaxBreakup quote.fareParams,
        DBooking.paymentCharge = chargeRes.paymentCharge,
        DBooking.paymentChargeBearer = chargeRes.paymentChargeBearer,
        DBooking.discountAmount = discountAmount,
        DBooking.tollCharges = if tollApplicable then booking.tollCharges else Nothing,
        DBooking.tollIds = if tollApplicable then booking.tollIds else Nothing,
        DBooking.tollNames = if tollApplicable then booking.tollNames else Nothing
      }

  -- NOTE: We skip BookingUpdateRequest for now. The confirm is a single atomic
  -- operation with no driver in the loop (RideOTP: status=NEW, no driver assigned).
  -- Introduce BookingUpdateRequest when extending to Static flow where a driver IS
  -- assigned and may need to accept/reject the tier change.

  -- Send on_update to BAP to confirm the change
  sendChangeServiceTierUpdateToBAP booking newVehicleServiceTier newEstimatedFare bppQuoteId newFareParams
handler (UAddBaggageReq AddBaggageReq {..}) = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  unless (booking.status == DBooking.NEW) $
    throwError $ AddBaggageInvalidBookingStatus (show booking.status)
  unless (isRideOtpTrip booking.tripCategory) $
    throwError AddBaggageNotSupported

  -- BPP-side cap check (defense in depth; BAP already validates against riderConfig)
  transporterCfg <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  whenJust transporterCfg.maxNumberOfLuggages $ \maxN ->
    when (numberOfLuggages > maxN) $ throwError (AddBaggageExceedsMax maxN)

  -- Recover original FullFarePolicy (cached at confirm-time via cacheFarePolicyByQuoteId, long TTL)
  fullFarePolicy <-
    getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
      >>= fromMaybeM (AddBaggageFarePolicyNotFound booking.quoteId)

  -- Mirror search-time nightShiftOverlapChecking, derived from tripCategory's pricing policy
  let nightShiftOverlapChecking = case DTC.tripCategoryToPricingPolicy booking.tripCategory of
        DTC.EstimateBased nsoc -> nsoc
        DTC.QuoteBased nsoc -> nsoc

  let origFareParams = booking.fareParams
      origAdditionalCategories = (.chargeCategory) <$> origFareParams.conditionalCharges
  mbExcessLuggageHalfUnits <- SPL.findExcessLuggageHalfUnits booking.merchantOperatingCityId booking.vehicleServiceTier booking.numberOfCheckInBags booking.numberOfCabinBags
  let params =
        CalculateFareParametersParams
          { farePolicy = fullFarePolicy,
            sharing = Nothing,
            computationPhase = FCEstimate,
            mbCapConfig = Nothing,
            mbEstimateFareParams = Nothing,
            paymentChargeDetails = booking.paymentChargeDetails,
            buyerOfferDiscount = booking.discountAmount,
            actualDistance = booking.estimatedDistance,
            rideTime = booking.startTime,
            returnTime = booking.returnTime,
            roundTrip = fromMaybe False booking.roundTrip,
            waitingTime = Nothing,
            stopWaitingTimes = [],
            actualRideDuration = Nothing,
            vehicleAge = Nothing,
            driverSelectedFare = origFareParams.driverSelectedFare,
            customerExtraFee = origFareParams.customerExtraFee,
            negativeFareAdjustment = origFareParams.negativeFareAdjustment,
            petCharges = origFareParams.petCharges,
            addOnCharges = origFareParams.addOnCharges,
            negotiatedFareDelta = origFareParams.negotiatedFareDelta,
            rideEditCharge = origFareParams.rideEditCharge,
            acUpgradeCharge = origFareParams.acUpgradeCharge,
            nightShiftCharge = origFareParams.nightShiftCharge,
            customerCancellationDues = origFareParams.customerCancellationDues,
            customerCancellationDuesTaxBreakup = (FC.fareTaxesOf origFareParams).cancellationFee,
            estimatedCongestionCharge = booking.estimatedCongestionCharge,
            isScheduled = booking.isScheduled,
            nightShiftOverlapChecking = nightShiftOverlapChecking,
            estimatedDistance = booking.estimatedDistance,
            estimatedRideDuration = booking.estimatedDuration,
            estimatedRideStaticDuration = booking.estimatedStaticDuration,
            timeDiffFromUtc = Nothing,
            tollCharges = booking.tollCharges,
            isManualTollCharge = False,
            noOfStops = length booking.stops,
            currency = booking.currency,
            distanceUnit = booking.distanceUnit,
            shouldApplyBusinessDiscount = False,
            shouldApplyPersonalDiscount = False,
            merchantOperatingCityId = booking.merchantOperatingCityId,
            mbAdditonalChargeCategories = if null origAdditionalCategories then Nothing else Just origAdditionalCategories,
            numberOfLuggages = Just numberOfLuggages,
            excessLuggageHalfUnits = mbExcessLuggageHalfUnits,
            pickupGateId = booking.pickupGateId,
            fareSettlementType = booking.fareSettlementType,
            isParkingFeeExempt = False
          }

  newFareParams <- FC.calculateFareParameters params
  let newEstimatedFare = fareSum newFareParams (Just [])

  QFP.create newFareParams
  QRB.updateNumberOfLuggagesAndFare booking.id (Just numberOfLuggages) newFareParams.id newEstimatedFare

  -- Send on_update to BAP so BAP mirrors the new luggage count + fare + breakup on its booking row
  sendAddBaggageUpdateToBAP booking numberOfLuggages newEstimatedFare newFareParams
handler (UAcUpgradeReq req) = AcUpgradeFlow.requestAcUpgrade req
handler (UEditLocationReq EditLocationReq {..}) = do
  when (isNothing origin' && isNothing destination') $
    throwError PickupOrDropLocationNotFound
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  when (booking.status == DBooking.COMPLETED || booking.status == DBooking.CANCELLED) $
    throwError $ RideInvalidStatus ("Can't edit destination for completed/cancelled booking." <> Text.pack (show booking.status))
  mbRide <- traverse (\rId -> runInReplica $ QRide.findById rId >>= fromMaybeM (RideNotFound rId.getId)) rideId
  whenJust mbRide $ \ride -> unless (ride.bookingId == booking.id) $ throwError (InvalidRequest $ "Ride " <> ride.id.getId <> " does not belong to bookingId " <> booking.id.getId)
  when (isNothing mbRide) $
    unless (booking.status == DBooking.NEW) $
      throwError $ InvalidRequest ("Edit destination without ride requires NEW booking; got " <> show booking.status)
  let udf1 = maybe "RIDE_PICKUP" (\r -> if r.status == DRide.INPROGRESS then "RIDE_INPROGRESS" else "RIDE_PICKUP") mbRide
  mbPerson <- forM mbRide $ \ride -> runInReplica $ QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  let mocId = maybe booking.merchantOperatingCityId (.merchantOperatingCityId) mbPerson
  let origin = mkLocation mocId <$> origin'
  let destination = mkLocation mocId <$> destination'
  whenJust origin $ \startLocation -> do
    let merchantId = booking.providerId
    QL.create startLocation
    pickupMapForBooking <- SLM.buildPickUpLocationMapping startLocation.id bookingId.getId DLM.BOOKING (Just merchantId) (Just mocId)
    QLM.create pickupMapForBooking
    whenJust mbRide $ \ride -> do
      pickupMapForRide <- SLM.buildPickUpLocationMapping startLocation.id ride.id.getId DLM.RIDE (Just merchantId) (Just mocId)
      QLM.create pickupMapForRide
    searchReq <- SQSRLite.findByTransactionIdAndMerchantIdLite transactionId merchantId >>= fromMaybeM (SearchRequestDoesNotExist transactionId)
    pickupMapForSearchReq <- SLM.buildPickUpLocationMapping startLocation.id searchReq.id.getId DLM.SEARCH_REQUEST (Just merchantId) (Just mocId)
    QLM.create pickupMapForSearchReq
    whenJust mbPerson $ \person -> whenJust mbRide $ \ride -> do
      driverInfo <- QDI.findById person.id >>= fromMaybeM DriverInfoNotFound
      overlay <- CMP.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory person.merchantOperatingCityId "EDIT_LOCATION" (fromMaybe ENGLISH person.language) Nothing Nothing (Just booking.configInExperimentVersions) >>= fromMaybeM (InternalError "Overlay not found for EDIT_LOCATION")
      let fcmOverlayReq = Notify.mkOverlayReq overlay
      let entityData = Notify.EditPickupLocationReq {hasAdvanceBooking = driverInfo.hasAdvanceBooking, rideId = ride.id, ..}
      Notify.sendPickupLocationChangedOverlay person fcmOverlayReq entityData
    whenJust mbRide $ \ride ->
      fork "FleetEngine:notifyPickupChanged" $
        FleetEngine.notifyPickupChanged booking.merchantOperatingCityId ride.id Maps.LatLong {lat = startLocation.lat, lon = startLocation.lon}
    QRB.updateIsPickupOrDestinationEdited (Just True) bookingId

  whenJust destination $ \requestedDropLocation -> do
    --------------------TO DO ----------------------- Dependency on other people changes
    -----------1. Add a check for forward dispatch ride -----------------
    -----------2. Add a check for last location timestamp of driver ----------------- LTS dependency
    let isEditingAdvanceRide r = r.status == DRide.NEW && r.isAdvanceBooking
    hasAdvancedRide <- maybe (pure False) (\r -> if isEditingAdvanceRide r then pure False else QDI.findById (cast r.driverId) <&> maybe False (.hasAdvanceBooking)) mbRide
    if hasAdvancedRide
      then sendUpdateEditDestErrToBAP booking bapBookingUpdateRequestId Enums.DRIVER_HAS_UPCOMING_RIDE "Driver has an upcoming ride near your drop location. "
      else do
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
        now <- getCurrentTime
        -- A stop change keeps the booking's own drop and is checked once, at SOFT_UPDATE; its CONFIRM_UPDATE
        -- works from the stops saved on the booking update request.
        (dropLocation, mbStopChange) <- case stops' of
          Nothing -> do
            QL.create requestedDropLocation
            pure (requestedDropLocation, Nothing)
          Just requestedStops -> do
            currentDrop <- booking.toLocation & fromMaybeM (InternalError $ "Drop location not found for bookingId: " <> booking.id.getId)
            mbStopChange <- case status of
              Enums.SOFT_UPDATE -> Just <$> resolveStopChange booking mbRide mbPerson transporterConfig bapBookingUpdateRequestId (map (mkLocation mocId) requestedStops)
              _ -> pure Nothing
            pure (currentDrop, mbStopChange)
        let dropLatLong = Maps.LatLong {lat = dropLocation.lat, lon = dropLocation.lon}
        let srcPt = Maps.LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
        let bookedsStops = maybe booking.stops (.finalStops) mbStopChange
        let stopLatLongs = map (\stop -> Maps.LatLong {lat = stop.lat, lon = stop.lon}) bookedsStops
        merchantOperatingCity <- CQMOC.findById booking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
        case status of
          Enums.SOFT_UPDATE -> do
            (pickedWaypoints, currentPoint, snapToRoadFailed) <- case mbRide of
              Just ride | ride.status == DRide.INPROGRESS -> do
                currentLocationPointsBatch <- LTS.driverLocation ride.id merchantOperatingCity.merchantId ride.driverId
                logTagError "DebugErrorLog: EditDestSoftUpdate" $ "driver location points count: " <> show (length currentLocationPointsBatch.loc) <> ", driverId=" <> ride.driverId.getId <> ", rideId=" <> ride.id.getId
                editDestinationWaypoints <- getEditDestinationWaypoints ride.driverId
                logTagError "DebugErrorLog: EditDestSoftUpdate" $ "edit destination waypoints count: " <> show (length editDestinationWaypoints)
                alreadySnappedPoints <- getEditDestinationSnappedWaypoints ride.driverId
                let startPoint = if length alreadySnappedPoints > 0 then fst $ last alreadySnappedPoints else Maps.LatLong ride.fromLocation.lat ride.fromLocation.lon
                let (currentLocPoint :: Maps.LatLong) =
                      fromMaybe startPoint $
                        (if not $ null currentLocationPointsBatch.loc then let w = last currentLocationPointsBatch.loc in Just (Maps.LatLong w.lat w.lon) else Nothing)
                          <|> (if not $ null editDestinationWaypoints then Just (fst $ last editDestinationWaypoints) else Nothing)
                logTagError "DebugErrorLog: EditDestSoftUpdate" $ "Already snapped points count: " <> show (length alreadySnappedPoints)
                reachedStopsMap <- Redis.hGetAll (VID.mkReachedStopsKey ride.id) :: Flow [(Text, VID.ReachedStopInfo)]
                processedStopIndices <- Set.fromList <$> Redis.sMembers (VID.mkProcessedStopsKey ride.id)
                let nowTs = floor $ utcTimeToPOSIXSeconds now
                    reachedStops = sortOn (.timestamp) $ map snd reachedStopsMap
                    unprocessedReachedStops = filter (\r -> Set.notMember r.stopIndex processedStopIndices) reachedStops
                    reachedStopIndices = Set.fromList $ map (.stopIndex) reachedStops
                    pendingStops = maybe [latLong | (latLong, idx) <- zip stopLatLongs [1 ..], Set.notMember idx reachedStopIndices] (map locationLatLong . (.pendingStops)) mbStopChange
                    rawGpsTriples = map (\(ll, t) -> (ll, False, t)) (editDestinationWaypoints <> map (\w -> (Maps.LatLong w.lat w.lon, fromMaybe nowTs w.ts)) currentLocationPointsBatch.loc)
                unless (null unprocessedReachedStops) $ do
                  void $ Redis.sAddExp (VID.mkProcessedStopsKey ride.id) (map VID.stopIndex unprocessedReachedStops) 86400
                let mergedRawPath = mergeReachedStopsChronologically rawGpsTriples unprocessedReachedStops
                    segments = splitAtStopMarkers mergedRawPath
                logTagError "DebugErrorLog: EditDestSoftUpdate" $ "mergedRawPath length (before snap): " <> show (length mergedRawPath)
                logTagError "DebugErrorLog: EditDestSoftUpdate" $ "Number of segments to snap: " <> show (length segments)
                -- Invariant: each segment contains at most 1 stop point,
                -- and if present, the stop is always the last element of the segment.
                results <- forM segments $ \seg -> do
                  let stopLLs = [(ll, True) | (ll, True, _) <- seg]
                      nonStopLLs = [ll | (ll, False, _) <- seg]
                  (segFailed, snapped) <- getLatlongsViaSnapToRoad nonStopLLs merchantOperatingCity.merchantId merchantOperatingCity.id
                  return (segFailed, map (,False) snapped ++ stopLLs)

                let (failures, snappedSegList) = unzip results
                    snapToRoadFailed = or failures
                    editDestinationPoints = concat snappedSegList
                logTagError "DebugErrorLog: EditDestSoftUpdate" $ "snapped edit destination points count (after snap): " <> show (length editDestinationPoints)
                let currentPoint = if snapToRoadFailed || null editDestinationPoints then currentLocPoint else fst (last editDestinationPoints)
                    finalMergedPath = alreadySnappedPoints <> (editDestinationPoints <> [(currentPoint, True)])

                whenJust (nonEmpty finalMergedPath) $ \finalMergedPath' -> do
                  deleteAndPushEditDestinationSnappedWayPoints ride.driverId finalMergedPath' -- deletes the existing snapped points and pushes the new snapped points for future update requests
                deleteEditDestinationWaypoints ride.driverId
                case bookedsStops of
                  [] -> return (srcPt :| (pickedWaypointsForEditDestination finalMergedPath 8 ++ pendingStops ++ [dropLatLong]), Just currentPoint, Just snapToRoadFailed)
                  _ -> return (srcPt :| (pickedWaypointsForEditDestination finalMergedPath (max 0 (8 - length pendingStops)) ++ pendingStops ++ [dropLatLong]), Just currentPoint, Just snapToRoadFailed)
              _ -> return (srcPt :| (stopLatLongs ++ [dropLatLong]), Nothing, Nothing)
            logTagInfo "update Ride soft update" $ "pickedWaypoints: " <> show pickedWaypoints
            routeResponse <-
              Maps.getRoutes merchantOperatingCity.merchantId merchantOperatingCity.id (mbRide <&> ((<> editDestinationSnapEntityIdSuffix) . (.id.getId))) $
                Maps.GetRoutesReq
                  { waypoints = pickedWaypoints,
                    mode = Just Maps.CAR,
                    calcPoints = True
                  }
            shortestRoute <- getRouteInfoWithShortestDuration routeResponse & fromMaybeM (InternalError "No route found for new destination")
            let maxEstimatedDist = maybe Nothing (\route -> route.distance) (Maps.getLongestRouteDistance routeResponse)
            estimatedDistance <- shortestRoute.distance & fromMaybeM (InternalError "No distance found for new destination")
            (duration :: Seconds) <- shortestRoute.duration & fromMaybeM (InternalError "No duration found for new destination")
            logTagInfo "Dynamic Pricing debugging update Ride soft update" $ "transactionId" <> booking.transactionId <> "pickedWaypoints: " <> show duration
            let routeInfo = RR.RouteInfo {distance = Just estimatedDistance, distanceWithUnit = Just (convertMetersToDistance booking.distanceUnit estimatedDistance), duration = Just duration, points = Just shortestRoute.points, routeToken = shortestRoute.routeToken, trafficSegments = shortestRoute.trafficSegments}
            let mapsRouteReqInText = T.pack $ show Maps.GetRoutesReq {waypoints = pickedWaypoints, mode = Just Maps.CAR, calcPoints = True}
            let routeInfoInText = T.pack $ show routeInfo
            -- Read back when the driver accepts, so it must outlive the request's validTill.
            let softUpdateRouteTtl = max 600 (fromIntegral transporterConfig.editLocTimeThreshold + 60)
            Redis.setExp (bookingRequestKeySoftUpdate booking.id.getId) routeInfo softUpdateRouteTtl
            Redis.setExp (multipleRouteKeySoftUpdate booking.id.getId) (map RR.createMultipleRouteInfo routeResponse) softUpdateRouteTtl
            mbTollInfo <- getTollInfoOnRoute merchantOperatingCity.id.getId Nothing Nothing shortestRoute.points
            let isTollAllowed =
                  maybe
                    True
                    ( \tollInfo ->
                        ((booking.vehicleServiceTier == DVST.AUTO_RICKSHAW || booking.vehicleServiceTier == DVST.AUTO_PLUS) && tollInfo.isAutoRickshawAllowed)
                          || (booking.vehicleServiceTier == DVST.BIKE && fromMaybe False tollInfo.isTwoWheelerAllowed)
                          || (booking.vehicleServiceTier /= DVST.AUTO_RICKSHAW && booking.vehicleServiceTier /= DVST.AUTO_PLUS && booking.vehicleServiceTier /= DVST.BIKE)
                    )
                    mbTollInfo
                mbVehicleTollCharges =
                  join $
                    mbTollInfo <&> \tollInfo ->
                      let TollChargeDetails {..} = case booking.vehicleServiceTier of
                            DVST.AUTO_RICKSHAW -> tollInfo.autoRickshawTollChargeDetails
                            DVST.AUTO_PLUS -> tollInfo.autoRickshawTollChargeDetails
                            DVST.BIKE -> tollInfo.twoWheelerTollChargeDetails
                            _ -> TollChargeDetails tollInfo.tollCharges tollInfo.tollNames tollInfo.tollIds
                       in if tollCharges > 0 && not (null tollNames) then Just tollCharges else Nothing
            when (not isTollAllowed) $ do
              sendUpdateEditDestErrToBAP booking bapBookingUpdateRequestId Enums.TOLL_NOT_ALLOWED "Vehicle not allowed for toll route."
              throwError $ InvalidRequest "Vehicle not allowed for toll route."
            -- TODO: Currently isDashboard flagged is passed as False here, but fix it properly once we have edit destination from dashboard too
            let pricingTime = Just $ if booking.isScheduled then booking.startTime else booking.createdAt
            interStateDestination <- if DTC.isInterCityTrip booking.tripCategory then DSearch.getInterStateDestination booking.providerId srcPt dropLatLong else pure Nothing
            let farePolicyReq =
                  (farePolicyRequest merchantOperatingCity.id booking.tripCategory booking.vehicleServiceTier)
                    { fprArea = booking.area,
                      fprPricingTime = pricingTime,
                      fprFromLocation = Just srcPt,
                      fprToLocation = Just dropLatLong,
                      fprFromGeohash = booking.fromLocGeohash,
                      fprToGeohash = booking.toLocGeohash,
                      fprDistance = Just estimatedDistance,
                      fprDuration = Just duration,
                      fprBookingStartTime = Just booking.startTime,
                      fprDynamicLogicVersion = booking.dynamicPricingLogicVersion,
                      fprTransactionId = Just booking.transactionId,
                      fprConfigsInExperimentVersions = booking.configInExperimentVersions,
                      fprSpecialLocationName = booking.specialLocationName
                    }
            farePolicy <- applyStateEntryPermitCharges interStateDestination <$> getFarePolicyOnEndRide dropLatLong booking.quoteId farePolicyReq
            logTagInfo "Dynamic Pricing debugging update Ride soft update" $ "transactionId" <> booking.transactionId <> "farePolicy: " <> show farePolicy
            mbDomainDiscountPct <- CQDDC.resolveDomainDiscountPercentage booking.merchantOperatingCityId booking.emailDomain booking.businessEmailDomain booking.billingCategory farePolicy.vehicleServiceTier
            let farePolicy' =
                  farePolicy
                    { DFullFarePolicy.businessDiscountPercentage = mbDomainDiscountPct <|> farePolicy.businessDiscountPercentage,
                      DFullFarePolicy.personalDiscountPercentage = mbDomainDiscountPct <|> farePolicy.personalDiscountPercentage
                    } ::
                    DFP.FullFarePolicy
            rcParkingFeeExempt <-
              if fromMaybe False farePolicy'.parkingFeeExemptionEnabled
                then case mbRide of
                  Just r -> QRD.findById r.id >>= \mbRideDetails -> SPFE.isParkingFeeExemptByVehicleNumber ((.vehicleNumber) <$> mbRideDetails)
                  Nothing -> pure False
                else pure False
            mbExcessLuggageHalfUnits <- SPL.findExcessLuggageHalfUnits booking.merchantOperatingCityId booking.vehicleServiceTier booking.numberOfCheckInBags booking.numberOfCabinBags
            -- Worked out afresh on every edit against the accepted distance, so it replaces any earlier edit's charge.
            rideEditCharge <- SRideEditCharge.getRideEditCharge booking mbRide (if isJust mbStopChange then DBUR.STOPS else DBUR.DESTINATION) estimatedDistance
            -- A slab AC fee follows the new distance left; a flat one stays as agreed.
            acUpgradeCharge <- AcUpgradeFlow.acUpgradeChargeForEdit booking estimatedDistance
            fareParameters <-
              FC.calculateFareParameters
                CalculateFareParametersParams
                  { farePolicy = farePolicy',
                    sharing = Nothing,
                    computationPhase = FCEstimate,
                    mbCapConfig = Nothing,
                    mbEstimateFareParams = Nothing,
                    paymentChargeDetails = booking.paymentChargeDetails,
                    buyerOfferDiscount = booking.discountAmount,
                    actualDistance = Just estimatedDistance,
                    rideTime = booking.startTime,
                    returnTime = booking.returnTime,
                    vehicleAge = Nothing,
                    roundTrip = fromMaybe False booking.roundTrip,
                    waitingTime = Nothing,
                    stopWaitingTimes = [],
                    noOfStops = length bookedsStops,
                    actualRideDuration = Nothing,
                    driverSelectedFare = booking.fareParams.driverSelectedFare,
                    petCharges = booking.fareParams.petCharges,
                    addOnCharges = booking.fareParams.addOnCharges,
                    negotiatedFareDelta = booking.fareParams.negotiatedFareDelta,
                    rideEditCharge,
                    acUpgradeCharge,
                    customerExtraFee = booking.fareParams.customerExtraFee,
                    negativeFareAdjustment = booking.fareParams.negativeFareAdjustment,
                    nightShiftCharge = booking.fareParams.nightShiftCharge,
                    customerCancellationDues = booking.fareParams.customerCancellationDues,
                    customerCancellationDuesTaxBreakup = (FC.fareTaxesOf booking.fareParams).cancellationFee,
                    nightShiftOverlapChecking = False,
                    estimatedDistance = Just estimatedDistance,
                    estimatedRideDuration = Just duration,
                    estimatedRideStaticDuration = shortestRoute.staticDuration,
                    timeDiffFromUtc = Nothing,
                    shouldApplyBusinessDiscount = booking.billingCategory == SLT.BUSINESS,
                    shouldApplyPersonalDiscount = booking.billingCategory == SLT.PERSONAL,
                    tollCharges = mbVehicleTollCharges,
                    isManualTollCharge = False,
                    currency = booking.currency,
                    distanceUnit = booking.distanceUnit,
                    estimatedCongestionCharge = booking.estimatedCongestionCharge,
                    isScheduled = booking.isScheduled,
                    merchantOperatingCityId = booking.merchantOperatingCityId,
                    mbAdditonalChargeCategories = Just $ map (.chargeCategory) booking.fareParams.conditionalCharges,
                    numberOfLuggages = booking.numberOfLuggages,
                    excessLuggageHalfUnits = mbExcessLuggageHalfUnits,
                    pickupGateId = booking.pickupGateId,
                    fareSettlementType = booking.fareSettlementType,
                    isParkingFeeExempt = rcParkingFeeExempt
                  }
            QFP.create fareParameters
            let validTill = addUTCTime (fromIntegral transporterConfig.editLocTimeThreshold) now
                currentDiscount = (mbRide >>= (.discountAmount)) <|> booking.discountAmount
            rawDiscountAmount <- (.discountAmount) <$> CallBAPInternal.refreshOfferDiscountWithTerms (Just dropLatLong) booking currentDiscount Nothing booking.fareParams fareParameters
            let clampedDiscount = FC.clampDiscountToDiscountable booking.fixedPriceIncludedCharges fareParameters rawDiscountAmount
            bookingUpdateReq <- buildbookingUpdateRequest booking merchantOperatingCity.merchantId bapBookingUpdateRequestId fareParameters farePolicy.id maxEstimatedDist currentPoint estimatedDistance duration shortestRoute.staticDuration validTill mapsRouteReqInText routeInfoInText snapToRoadFailed clampedDiscount (DBUR.STOPS <$ mbStopChange)
            startLocMapping <- QLM.getLatestStartByEntityId bookingId.getId >>= fromMaybeM (InternalError $ "Latest start location mapping not found for bookingId: " <> bookingId.getId)
            startLocMap <- SLM.buildPickUpLocationMapping startLocMapping.locationId bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId)
            QLM.create startLocMap
            case mbStopChange of
              Nothing -> do
                dropLocMapping <- QLM.getLatestEndByEntityId bookingId.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingId: " <> bookingId.getId)
                dropLocMap <- SLM.buildDropLocationMapping dropLocMapping.locationId bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId)
                QLM.create dropLocMap
                destLocMapNew <- SLM.buildDropLocationMapping dropLocation.id bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId)
                QLM.create destLocMapNew
              Just stopChange -> do
                -- The whole new list on the request: stops at 1..n (reached first), the unchanged drop at n+1.
                mapM_ QL.create stopChange.newLocations
                stopLocMaps <- SLM.buildStopsLocationMapping stopChange.finalStops bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId)
                mapM_ QLM.create stopLocMaps
                dropLocMap <- SLM.buildLocationMapping' dropLocation.id bookingUpdateReq.id.getId DLM.BOOKING_UPDATE_REQUEST (Just bookingUpdateReq.merchantId) (Just bookingUpdateReq.merchantOperatingCityId) (length stopChange.finalStops + 1)
                QLM.create dropLocMap
            QBUR.create bookingUpdateReq
            cacheFarePolicyByBookingUpdateRequestId bookingUpdateReq.id.getId (fromIntegral transporterConfig.editLocTimeThreshold + 600) farePolicy
            sendUpdateEditDestToBAP booking mbRide bookingUpdateReq (Just dropLocation) currentPoint SOFT_UPDATE
          Enums.CONFIRM_UPDATE -> do
            bookingUpdateReq <- QBUR.findByBAPBUReqId bapBookingUpdateRequestId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with BAPBookingUpdateRequestId" <> bapBookingUpdateRequestId)
            unless (bookingUpdateReq.bookingId == booking.id) $ throwError (InvalidRequest $ "BookingUpdateRequest " <> bapBookingUpdateRequestId <> " does not belong to bookingId " <> booking.id.getId)
            when (bookingUpdateReq.validTill < now) $ throwError (InvalidRequest "BookingUpdateRequest is expired")
            when (bookingUpdateReq.status /= DBUR.SOFT) $ throwError (InvalidRequest "BookingUpdateRequest is not in SOFT state")
            QBUR.updateStatusById DBUR.USER_CONFIRMED bookingUpdateReq.id
            case (mbRide, mbPerson) of
              (Just ride, Just person) ->
                if transporterConfig.editLocDriverPermissionNeeded
                  then do
                    newEstimatedDistance <- bookingUpdateReq.estimatedDistance & fromMaybeM (InternalError $ "No estimated distance found for bookingUpdateReq with Id :" <> bookingUpdateReq.id.getId)
                    oldEstimatedDistance <- bookingUpdateReq.oldEstimatedDistance & fromMaybeM (InternalError $ "No estimated distance found for booking with Id :" <> booking.id.getId)
                    hasAdvanceBooking <- QDI.findById person.id <&> maybe False (.hasAdvanceBooking)
                    let isStopChange = bookingUpdateReq.changeType == Just DBUR.STOPS
                    requestStops <- if isStopChange then getBookingUpdateRequestStops bookingUpdateReq.id else pure []
                    reachedStopIds <- if isStopChange && ride.hasStops == Just True then map (.stopLocId) <$> QSI.findAllByRideId ride.id else pure []
                    let unreachedStops = filter (\stop -> stop.id `notElem` reachedStopIds) requestStops
                        -- Navigate goes to the next stop to reach, or to the drop when none is left.
                        navigateTo = fromMaybe dropLocation (listToMaybe unreachedStops)
                    let entityData =
                          Notify.UpdateLocationNotificationReq
                            { rideId = ride.id,
                              hasAdvanceBooking,
                              origin = Nothing,
                              destination = Just dropLocation,
                              stops = if isStopChange then Just requestStops else Nothing,
                              oldStops = if isStopChange then Just ride.stops else Nothing,
                              changeType = bookingUpdateReq.changeType,
                              bookingUpdateRequestId = bookingUpdateReq.id,
                              newEstimatedDistance,
                              newEstimatedDistanceWithUnit = convertHighPrecMetersToDistance bookingUpdateReq.distanceUnit newEstimatedDistance,
                              newEstimatedFare = bookingUpdateReq.estimatedFare,
                              oldEstimatedDistance,
                              oldEstimatedDistanceWithUnit = convertHighPrecMetersToDistance bookingUpdateReq.distanceUnit oldEstimatedDistance,
                              oldEstimatedFare = bookingUpdateReq.oldEstimatedFare,
                              validTill = bookingUpdateReq.validTill,
                              notifiedAt = Just now
                            }
                    let findOverlay key = CMP.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory booking.merchantOperatingCityId key (fromMaybe ENGLISH person.language) (Just udf1) Nothing Nothing
                        (reachedStops, oldUnreachedStops) = List.partition (\stop -> stop.id `elem` reachedStopIds) ride.stops
                        -- A stop reached since the fare preview is still in the request as a stop to reach.
                        newUnreachedStops = SLM.dropStaleReachedStops SLM.isSameSpot reachedStops unreachedStops
                        stopChangeKey = SLM.stopChangeOverlayKey SLM.isSameSpot oldUnreachedStops newUnreachedStops
                    -- Stop changes have their own wording, per kind of change; a city without those rows falls back to the
                    -- general stop-change overlay, then to the edit-destination one.
                    mbStopsOverlay <- if isStopChange then findOverlay (show stopChangeKey) >>= maybe (findOverlay (show SLM.UPDATE_STOPS_FCM)) (pure . Just) else pure Nothing
                    overlay <- maybe (findOverlay "UPDATE_LOC_FCM" >>= fromMaybeM (InternalError "Overlay not found for UPDATE_LOC_FCM")) pure mbStopsOverlay
                    let isRideInProgress = ride.status == DRide.INPROGRESS
                        overlayActions2 = if isRideInProgress then overlay.actions2 else map withoutNavigate overlay.actions2
                        actions2 = map (mkActions2 bookingUpdateReq.id.getId navigateTo.lat navigateTo.lon) overlayActions2
                        secondaryActions2 = fmap (map (mkSecondaryActions2 bookingUpdateReq.id.getId)) overlay.secondaryActions2
                        okButtonText = if isRideInProgress then overlay.okButtonText else Just "Accept"
                        stopAddresses = T.intercalate " \8594 " (map stopAddressText unreachedStops)
                        description = T.replace (Notify.templateText "stopAddress") stopAddresses <$> overlay.description
                        overlay' = overlay{DOverlay.actions2 = actions2, DOverlay.secondaryActions2 = secondaryActions2, DOverlay.okButtonText = okButtonText, DOverlay.description = description}
                    Notify.sendUpdateLocOverlay merchantOperatingCity.id person (Notify.mkOverlayReq overlay') entityData
                  else void $ EditBooking.postEditResult (Just person.id, merchantOperatingCity.merchantId, merchantOperatingCity.id) bookingUpdateReq.id (EditBooking.EditBookingRespondAPIReq {action = EditBooking.ACCEPT})
              _ -> EditBooking.postEditResultNoRide booking bookingUpdateReq dropLocation
          _ -> throwError (InvalidRequest "Invalid status for edit location request")
  where
    snapToRoad latlongs merchantId merchanOperatingCityId = do
      res <- Maps.snapToRoadWithFallback Nothing merchantId merchanOperatingCityId True ((<> editDestinationSnapEntityIdSuffix) . (.getId) <$> rideId) Maps.SnapToRoadReq {points = latlongs, distanceUnit = Meter, calculateDistanceFrom = Nothing}
      case res of
        (_, Left e) -> do
          logTagError "snapToRoadWithFallback failed in edit destination" $ "Error: " <> show e
          return (True, [])
        (_, Right snapToRoadResp) ->
          pure (False, snapToRoadResp.snappedPoints)

    getLatlongsViaSnapToRoad latlongs merchantId merchanOperatingCityId = do
      let batches = chunksOf 98 latlongs
      logTagError "DebugErrorLog: EditDestSnapToRoad" $ "SnapToRoad request batch count: " <> show (length batches)
      results <- forM batches $ \batch -> do
        logTagError "DebugErrorLog: EditDestSnapToRoad" $ "Processing snap chunk with point count: " <> show (length batch)
        res@(_, snappedBatch) <- snapToRoad batch merchantId merchanOperatingCityId
        logTagError "DebugErrorLog: EditDestSnapToRoad" $ "SnapToRoad snapped chunk point count: " <> show (length snappedBatch)
        return res
      let (failures, snappedBatches) = unzip results
      return (or failures, concat snappedBatches)

    mergeReachedStopsChronologically ::
      [(Maps.LatLong, Bool, Int64)] ->
      [VID.ReachedStopInfo] ->
      [(Maps.LatLong, Bool, Int64)]
    mergeReachedStopsChronologically snappedPath reachedStops =
      go snappedPath reachedStops
      where
        go [] [] = []
        go path [] = path
        go [] stops = map (\stop -> (stop.location, True, stop.timestamp)) stops
        go path@((ll, b, t) : restPath) stops@(stop : restStops)
          | stop.timestamp <= t = (stop.location, True, stop.timestamp) : go path restStops
          | otherwise = (ll, b, t) : go restPath stops

    splitAtStopMarkers :: [(Maps.LatLong, Bool, Int64)] -> [[(Maps.LatLong, Bool, Int64)]]
    splitAtStopMarkers [] = []
    splitAtStopMarkers pts = go pts []
      where
        go [] acc = [reverse acc]
        go ((ll, True, t) : rest) acc = reverse ((ll, True, t) : acc) : go rest []
        go (pt : rest) acc = go rest (pt : acc)

mkActions2 :: Text -> Double -> Double -> FCM.FCMActions -> FCM.FCMActions
mkActions2 bookingUpdateReqId lat long action = do
  let primaryAction' = case action.primaryAction of
        FCM.CALL_API details -> do
          let ep = T.replace (Notify.templateText "bookingUpdateRequestId") bookingUpdateReqId details.endPoint
          let details' = details{CallAPIDetails.endPoint = ep}
          CALL_API details'
        FCM.NAVIGATE details -> do
          let details' = details{lat, long}
          NAVIGATE details'
        _ -> action.primaryAction
  let dependentActions' = map (mkActions2 bookingUpdateReqId lat long) action.dependentActions
  FCM.FCMActions {primaryAction = primaryAction', dependentActions = dependentActions'}

-- | Drops NAVIGATE from an overlay action's dependents, so accepting a drop edit before the trip starts does not open navigation.
withoutNavigate :: FCM.FCMActions -> FCM.FCMActions
withoutNavigate action = do
  let dependentActions' = map withoutNavigate $ filter (not . isNavigate . (.primaryAction)) action.dependentActions
  FCM.FCMActions {primaryAction = action.primaryAction, dependentActions = dependentActions'}
  where
    isNavigate = \case
      FCM.NAVIGATE _ -> True
      _ -> False

mkSecondaryActions2 :: Text -> FCM.FCMActions -> FCM.FCMActions
mkSecondaryActions2 bookingUpdateReqId action = do
  let primaryAction' = case action.primaryAction of
        FCM.CALL_API details -> do
          let ep = T.replace (Notify.templateText "bookingUpdateRequestId") bookingUpdateReqId details.endPoint
          let details' = details{CallAPIDetails.endPoint = ep}
          CALL_API details'
        _ -> action.primaryAction
  let dependentActions' = map (mkSecondaryActions2 bookingUpdateReqId) action.dependentActions
  FCM.FCMActions {primaryAction = primaryAction', dependentActions = dependentActions'}

buildLocation :: MonadFlow m => Id DM.Merchant -> Maybe (Id DMOC.MerchantOperatingCity) -> Common.Location -> m DL.Location
buildLocation merchantId mbMerchantOperatingCityId location = do
  guid <- generateGUID
  now <- getCurrentTime
  return $
    DL.Location
      { id = guid,
        createdAt = now,
        updatedAt = now,
        lat = location.gps.lat,
        lon = location.gps.lon,
        address =
          DL.LocationAddress
            { street = location.address.street,
              door = location.address.door,
              city = location.address.city,
              state = location.address.state,
              country = location.address.country,
              building = location.address.building,
              areaCode = location.address.area_code,
              area = location.address.locality,
              fullAddress = mkFullAddress location.address,
              instructions = Nothing,
              extras = Nothing
            },
        merchantId = Just merchantId,
        merchantOperatingCityId = mbMerchantOperatingCityId
      }

mkFullAddress :: Common.Address -> Maybe Text
mkFullAddress Common.Address {..} = do
  let strictFields = catMaybes $ filter (not . isEmpty) [door, building, street, city, state, area_code, country]
  if null strictFields
    then Nothing
    else Just $ T.intercalate ", " strictFields

isEmpty :: Maybe Text -> Bool
isEmpty = maybe True (T.null . T.strip)

buildLocationMapping :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DL.Location -> Text -> Bool -> Maybe (Id DM.Merchant) -> Maybe (Id DMOC.MerchantOperatingCity) -> m DLM.LocationMapping
buildLocationMapping locationId entityId isEdit merchantId merchantOperatingCityId = do
  id <- generateGUID
  now <- getCurrentTime
  prevOrder <- QLM.maxOrderByEntity entityId
  when isEdit $ QLM.updatePastMappingVersions entityId prevOrder
  let version = QLM.latestTag
      tag = DLM.BOOKING
  return $
    DLM.LocationMapping
      { order = if isEdit then prevOrder else prevOrder + 1,
        createdAt = now,
        updatedAt = now,
        ..
      }

processStop :: DBooking.Booking -> DL.Location -> Bool -> Flow ()
processStop booking location isEdit = do
  validateStopReq booking isEdit
  locationMapping <- buildLocationMapping location.id booking.id.getId isEdit (Just booking.providerId) (Just booking.merchantOperatingCityId)
  QL.create location
  QLM.create locationMapping
  QRB.updateStop booking.id (Just location.id.getId)
  mbRide <- QRide.findActiveByRBId booking.id
  whenJust mbRide $ \ride -> do
    person <- runInReplica $ QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
    let entityData = Notify.StopReq {bookingId = booking.id, stop = Just (DL.makeLocationAPIEntity location), ..}
    when (ride.status `elem` [DRide.INPROGRESS, DRide.NEW]) $ Notify.notifyStopModification ride.status person entityData booking.tripCategory -- when ride.status in [INPROGRESS, NEW]
    fork "FleetEngine:notifyStopsChanged" $
      FleetEngine.notifyStopsChanged booking.merchantOperatingCityId ride.id [Maps.LatLong {lat = location.lat, lon = location.lon}]

validateStopReq :: DBooking.Booking -> Bool -> Flow ()
validateStopReq booking isEdit = do
  mbStopsVersion <- RideCommon.getRentalStopsVersion booking.id
  when (isJust mbStopsVersion) $ throwError (InvalidRequest $ "Stops of booking " <> booking.id.getId <> " are changed as a list now")
  unless (booking.status `elem` [DBooking.NEW, DBooking.TRIP_ASSIGNED]) $ throwError $ BookingInvalidStatus ("Cannot add stop in this booking " <> booking.id.getId) -- check for rental?
  if isEdit
    then unless (isJust booking.stopLocationId) $ throwError (InvalidRequest $ "Can't find stop to be edited " <> booking.id.getId) -- should we throw error or just allow?
    else unless (isNothing booking.stopLocationId) $ throwError (InvalidRequest $ "Can't add next stop before reaching previous stop " <> booking.id.getId)

updateStopsFromRider :: DBooking.Booking -> Maybe Int -> [RequestedStop DL.Location] -> Flow ()
updateStopsFromRider booking stopsVersion requestedStops = do
  unless (DTC.isRentalTrip booking.tripCategory) $
    throwError (InvalidRequest "Stops can be changed during the ride only on rentals")
  ride <- QRide.findActiveByRBId booking.id >>= fromMaybeM (RideDoesNotExist $ "BookingId:" <> booking.id.getId)
  unless (ride.status == DRide.INPROGRESS) $
    throwError (RideInvalidStatus "Stops can be changed only while the ride is in progress")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  let maxPendingStops = 5 :: Int
      nextStopLockThreshold = max (fromMaybe 1000 transporterConfig.rentalNextStopLockThreshold) (fromMaybe 500 transporterConfig.arrivedStopThreshold)
  mbDriverLocation <- getDriverLocation ride
  (newVersion, newStops, mbNextStop, hadPendingStop) <- RideCommon.withRideStopsLock 10 ride.id $ do
    currentRide <- QRide.findById ride.id >>= fromMaybeM (RideDoesNotExist ride.id.getId)
    unless (currentRide.status == DRide.INPROGRESS) $
      throwError (RideInvalidStatus "Stops can be changed only while the ride is in progress")
    currentBooking <- QRB.findById booking.id >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
    mbCurrentVersion <- RideCommon.getRentalStopsVersion booking.id
    unless (stopsVersion == mbCurrentVersion) $ do
      whenJust mbCurrentVersion $ \currentVersion -> do
        currentStops <- RideCommon.getRentalStops ride.id
        fork "rental stops: resend current list" $ sendStopsUpdatedToBAP currentBooking ride currentVersion currentStops
      throwError (InvalidRequest "The stops changed since they were loaded. Refresh and try again.")
    currentStops <- RideCommon.getCurrentRentalStops currentBooking ride
    let (reachedStops, pendingStops) = List.partition (isJust . (.reachedAt)) currentStops
        keptOrders = [keptOrder | KeepStop keptOrder <- requestedStops]
    when (null requestedStops) $
      throwError (InvalidRequest "Keep at least one stop left to reach")
    when (length requestedStops > maxPendingStops) $
      throwError (InvalidRequest $ "A rental ride can have at most " <> show maxPendingStops <> " stops left to reach")
    unless (List.nub keptOrders == keptOrders) $
      throwError (InvalidRequest "The same stop appears twice")
    resolvedStops <- forM requestedStops $ \requestedStop -> case requestedStop of
      KeepStop keptOrder -> Left <$> (find (\stop -> stop.order == keptOrder) pendingStops & fromMaybeM (InvalidRequest $ "Stop " <> show keptOrder <> " is not a stop left to reach"))
      AddStop location -> pure (Right location)
    let (mbKeptNextStop, toPlace) = case (pendingStops, resolvedStops) of
          (nextStop : _, Left keptStop : rest) | keptStop.order == nextStop.order -> (Just nextStop, rest)
          _ -> (Nothing, resolvedStops)
    whenJust (listToMaybe pendingStops) $ \nextStop ->
      when (isNothing mbKeptNextStop) $
        checkDriverFarFromNextStop ride mbDriverLocation nextStop nextStopLockThreshold
    maxOrder <- max <$> QLM.maxOrderByEntityWithKV ride.id.getId <*> QLM.maxOrderByEntityWithKV booking.id.getId
    placedStops <- forM (zip [maxOrder + 1 ..] toPlace) $ \(order, resolvedStop) -> case resolvedStop of
      Left keptStop -> pure keptStop {order}
      Right location -> do
        QL.create location
        pure RentalStop {order, location, reachedAt = Nothing}
    let newPendingStops = maybeToList mbKeptNextStop <> placedStops
        stops = reachedStops <> newPendingStops
        version = maybe 1 (+ 1) mbCurrentVersion
        mbNext = listToMaybe newPendingStops
    QRide.updateHasStops ride.id (Just True)
    RideCommon.setRentalStopsVersion booking.id version
    QRB.updateRentalStops booking.id ((.location.id.getId) <$> mbNext)
    syncStopMappings ride currentBooking stops
    logInfo $ "Rider changed the stops of booking " <> booking.id.getId <> ": version " <> show version <> ", orders " <> show (map (.order) stops)
    pure (version, stops, mbNext, not (null pendingStops))
  whenJust mbNextStop $ \nextStop ->
    fork "rental stops: driver push" $ do
      driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
      Notify.notifyStopModification ride.status driver (Notify.StopReq {bookingId = booking.id, stop = Just (DL.makeLocationAPIEntity nextStop.location), isEdit = hadPendingStop}) booking.tripCategory
  fork "rental stops: Fleet Engine" $ updateFleetEngineStops ride newStops
  fork "rental stops: send list to BAP" $ sendStopsUpdatedToBAP booking ride newVersion newStops

getDriverLocation :: DRide.Ride -> Flow (Maybe Maps.LatLong)
getDriverLocation ride = do
  driverLocations <- withTryCatch "rental stops: driver location" (LTS.driversLocation [ride.driverId])
  pure $ HC.getCoordinates <$> either (const Nothing) listToMaybe driverLocations

checkDriverFarFromNextStop :: DRide.Ride -> Maybe Maps.LatLong -> RentalStop -> HighPrecMeters -> Flow ()
checkDriverFarFromNextStop ride mbDriverLocation nextStop lockThreshold = case mbDriverLocation of
  Nothing -> do
    logWarning $ "No location for driver " <> ride.driverId.getId <> " of ride " <> ride.id.getId <> ": the next stop stays as it is"
    throwError (InvalidRequest "Couldn't check how close the driver is to the next stop. Try again in a moment.")
  Just driverLocation -> do
    let distance = distanceBetweenInMeters driverLocation (Maps.LatLong nextStop.location.lat nextStop.location.lon)
    when (distance <= lockThreshold) $
      throwError (InvalidRequest "The driver is about to reach the next stop, so it can't be changed now. You can still change the stops after it.")

syncStopMappings :: DRide.Ride -> DBooking.Booking -> [RentalStop] -> Flow ()
syncStopMappings ride booking stops = do
  syncEntity ride.id.getId DLM.RIDE ride.merchantId (Just ride.merchantOperatingCityId)
  syncEntity booking.id.getId DLM.BOOKING (Just booking.providerId) (Just booking.merchantOperatingCityId)
  where
    syncEntity entityId tag merchantId merchantOperatingCityId = do
      currentMappings <- QLM.getLatestStopsByEntityId' entityId
      forM_ stops $ \stop ->
        unless (any (\mapping -> mapping.order == stop.order && mapping.locationId == stop.location.id) currentMappings) $
          SLM.buildLocationMapping' stop.location.id entityId tag merchantId merchantOperatingCityId stop.order >>= QLM.create
      forM_ (filter (\mapping -> mapping.order `notElem` map (.order) stops) currentMappings) $ \mapping ->
        QLM.updatePastMappingVersions entityId mapping.order

updateFleetEngineStops :: DRide.Ride -> [RentalStop] -> Flow ()
updateFleetEngineStops ride stops =
  whenJust (listToMaybe (reverse stops)) $ \dropStop -> do
    let intermediateStops = safeInit stops
    FleetEngine.notifyStopsChanged ride.merchantOperatingCityId ride.id (map stopLatLong intermediateStops)
    FleetEngine.notifyDropoffChanged ride.merchantOperatingCityId ride.id (stopLatLong dropStop)
    FleetEngine.notifyStopDeparted ride.merchantOperatingCityId ride.id (List.findIndex (isNothing . (.reachedAt)) intermediateStops)
  where
    stopLatLong stop = Maps.LatLong {lat = stop.location.lat, lon = stop.location.lon}

buildbookingUpdateRequest :: MonadFlow m => DBooking.Booking -> Id DM.Merchant -> Text -> DFP.FareParameters -> Id DFP.FarePolicy -> Maybe Meters -> Maybe Maps.LatLong -> Meters -> Seconds -> Maybe Seconds -> UTCTime -> Text -> Text -> Maybe Bool -> Maybe HighPrecMoney -> Maybe DBUR.BookingUpdateRequestChangeType -> m DBUR.BookingUpdateRequest
buildbookingUpdateRequest booking merchantId bapBookingUpdateRequestId fareParams farePolicyId maxEstimatedDistance currentPoint estimatedDistance estimatedDuration estimatedStaticDuration validTill mapsRouteReqInText routeInfoInText snapToRoadFailed discountAmount changeType = do
  guid <- generateGUID
  now <- getCurrentTime
  return $
    DBUR.BookingUpdateRequest
      { id = guid,
        status = DBUR.SOFT,
        bapBookingUpdateRequestId,
        createdAt = now,
        updatedAt = now,
        bookingId = booking.id,
        merchantId,
        merchantOperatingCityId = booking.merchantOperatingCityId,
        currentPointLat = (.lat) <$> currentPoint,
        currentPointLon = (.lon) <$> currentPoint,
        estimatedFare = HighPrecMoney $ toRational $ fareSum fareParams Nothing,
        estimatedDistance = Just $ metersToHighPrecMeters estimatedDistance,
        estimatedDuration = Just estimatedDuration,
        estimatedStaticDuration,
        oldEstimatedFare = booking.estimatedFare,
        maxEstimatedDistance = metersToHighPrecMeters <$> maxEstimatedDistance,
        oldEstimatedDistance = metersToHighPrecMeters <$> booking.estimatedDistance,
        totalDistance = Nothing,
        travelledDistance = Nothing,
        fareParamsId = fareParams.id,
        oldFareParamsId = booking.fareParams.id,
        oldMaxEstimatedDistance = booking.maxEstimatedDistance,
        validTill,
        distanceUnit = booking.distanceUnit,
        getRouteReq = Just mapsRouteReqInText,
        routeInfoResp = Just routeInfoInText,
        discountAmount,
        ..
      }

-- | A rider's stop change on a one-way ride, as the BPP will price and apply it.
data StopChange = StopChange
  { -- | The ride's stops after the change: stops already reached first (unchanged), then the requested ones.
    finalStops :: [DL.Location],
    -- | The requested stops still to be reached, in order.
    pendingStops :: [DL.Location],
    -- | Locations this request brings that are not stored yet.
    newLocations :: [DL.Location]
  }

-- | Checks a stop change against the rules for one-way rides and builds the final stop list. The BAP sends
-- only the stops it wants still to be reached. If it hasn't heard yet that the driver reached a stop, it
-- still sends that stop, first in its list: requested stops at the start of the list that match reached
-- stops in order are those stops, so they are not added twice. A reached spot later in the list is a new
-- stop (the rider going back there) and is kept. On a failed check the BAP gets an edit error and the
-- request stops here.
resolveStopChange :: DBooking.Booking -> Maybe DRide.Ride -> Maybe DP.Person -> DTConf.TransporterConfig -> Text -> [DL.Location] -> Flow StopChange
resolveStopChange booking mbRide mbPerson transporterConfig bapBookingUpdateRequestId requestedStops = do
  unless (booking.tripCategory `elem` [DTC.OneWay DTC.OneWayOnDemandDynamicOffer, DTC.OneWay DTC.OneWayRideOtp]) $
    rejectStopChange booking bapBookingUpdateRequestId Enums.STOP_CHANGE_NOT_ALLOWED "Stops can be changed only on one-way rides."
  ride <- case mbRide of
    Just ride | ride.status `elem` [DRide.NEW, DRide.INPROGRESS] -> pure ride
    _ -> rejectStopChange booking bapBookingUpdateRequestId Enums.STOP_CHANGE_NOT_ALLOWED "Stops can be changed only after a driver is assigned and before the ride ends."
  unless (maybe False (SClientFeatures.supportsClientFeature SClientFeatures.STOP_EDITS) mbPerson) $
    rejectStopChange booking bapBookingUpdateRequestId Enums.DRIVER_APP_OUTDATED "The driver's app can't take stop changes yet."
  reachedStopIds <- if ride.hasStops == Just True then map (.stopLocId) <$> QSI.findAllByRideId ride.id else pure []
  let (reachedStops, currentPendingStops) = List.partition (\stop -> stop.id `elem` reachedStopIds) ride.stops
      requested = SLM.dropStaleReachedStops SLM.isSameSpot reachedStops requestedStops
      finalStops = reachedStops <> requested
      maxStops = fromMaybe 2 transporterConfig.maxStopsOnOneWayRide
  when (length finalStops > maxStops) $
    rejectStopChange booking bapBookingUpdateRequestId Enums.STOP_CHANGE_NOT_ALLOWED ("A ride can have at most " <> show maxStops <> " stops.")
  -- The stop the driver is heading to can't be swapped out from under them once they are almost there.
  when (ride.status == DRide.INPROGRESS) $
    whenJust (listToMaybe currentPendingStops) $ \nextStop ->
      unless (maybe False (SLM.isSameSpot nextStop) (listToMaybe requested)) $ do
        mbDriverLocation <- getDriverLocation ride
        case mbDriverLocation of
          Nothing -> logWarning $ "No location for driver " <> ride.driverId.getId <> " of ride " <> ride.id.getId <> ": the stop change goes to the driver unchecked"
          Just driverLocation ->
            when (distanceBetweenInMeters driverLocation (locationLatLong nextStop) <= fromMaybe 500 transporterConfig.arrivedStopThreshold) $
              rejectStopChange booking bapBookingUpdateRequestId Enums.DRIVER_NEAR_STOP "The driver is about to reach the next stop, so it can't be changed now."
  pure StopChange {finalStops, pendingStops = requested, newLocations = requested}

rejectStopChange :: DBooking.Booking -> Text -> Enums.EditDestinationError -> Text -> Flow a
rejectStopChange booking bapBookingUpdateRequestId errorCode message = do
  sendUpdateEditDestErrToBAP booking bapBookingUpdateRequestId errorCode message
  throwError (InvalidRequest message)

-- | The stops saved on a booking update request (orders 1..n; the drop at n+1 is left out).
getBookingUpdateRequestStops :: Id DBUR.BookingUpdateRequest -> Flow [DL.Location]
getBookingUpdateRequestStops bookingUpdateReqId = do
  stopMappings <- QLM.getLatestStopsByEntityId bookingUpdateReqId.getId
  forM stopMappings $ \mapping -> QL.findById mapping.locationId >>= fromMaybeM (InternalError $ "Stop location not found: " <> mapping.locationId.getId)

locationLatLong :: DL.Location -> Maps.LatLong
locationLatLong location = Maps.LatLong {lat = location.lat, lon = location.lon}

stopAddressText :: DL.Location -> Text
stopAddressText location = fromMaybe "" (location.address.fullAddress <|> location.address.area)
