{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Ride
  ( getRideInfo,
    getShareRideInfoByShortId,
    getShareRideInfoForMerchant,
    getShareRideInfoByShortIdForMerchant,
    getRideList,
    rideInfo,
    getShareRideInfo,
    postRideCancelMultiple,
    rideSync,
    getRideKaptureList,
    getRideTripRoute,
    getRidePickupRoute,
    getRideTripRouteForMerchant,
    getRidePickupRouteForMerchant,
    postRideSyncMultiple,
    getRidePendingCompletion,
    postRidePayoutOfferSync,
    validateMultipleRideSyncReq,
    cancellationChargesWaiveOff,
    cancellationChargesWaiveOffCore,
    getRideFlowDebugBap,
  )
where

import qualified "this" API.Types.RiderPlatform.Management.Ride as Common
import qualified Beckn.ACL.Common as Common
import Beckn.ACL.Status
import qualified BecknV2.OnDemand.Types as Fields
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified Dashboard.Common
import qualified "lib-dashboard" Dashboard.Common.RideDebug as ProviderCommon
import Data.Coerce (coerce)
import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.RideFlowDebug as RideFlowDebug
import Domain.Action.Dashboard.Route (mkGetLocation)
import qualified Domain.Action.UI.EstimateBP as EstimateBP
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Booking as DTB
import qualified Domain.Types.Booking.API as DBookingAPI
import qualified Domain.Types.BookingCancellationReason as DBCReason
import qualified Domain.Types.BookingStatus as DTB
import Domain.Types.CancellationReason
import Domain.Types.Common
import qualified Domain.Types.FareBreakup as DFareBreakup
import Domain.Types.Location (Location (..))
import Domain.Types.LocationAddress
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonFlowStatus as DPFS
import qualified Domain.Types.Quote as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.SearchRequest as Fields
import Domain.Types.TranslationKey (optionalTranslatedText, textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import Environment
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Payment.Interface.Types as PaymentInterface
import qualified Kernel.External.Ticket.Interface.Types as Ticket
import Kernel.External.Types (Language, SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto hiding (count, isNothing, on)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Logging
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Predicate (UniqueField (..))
import Kernel.Utils.Common
import Kernel.Utils.Validation (Validate, runRequestValidation, validateField)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Payment.Domain.Types.OfflineOffer as Fields
import qualified Lib.Payment.Domain.Types.PaymentOrder as Fields
import qualified Lib.Payment.Domain.Types.PaymentOrderOffer as Fields
import qualified Lib.Payment.Storage.Queries.OfflineOffer as QOfflineOffer
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrderOffer as QPaymentOrderOffer
import qualified Safety.Domain.Types.Sos as SafetyDSos
import qualified Safety.Storage.CachedQueries.Sos as SafetyCQSos
import qualified Safety.Storage.Queries.Sos as SafetyQSos
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import SharedLogic.DriverNumber (getDriverMobileNumber)
import qualified SharedLogic.FareBreakdown as SFareBreakdown
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.Payment as SPayment
import SharedLogic.Quote (findServiceTierText)
import qualified SharedLogic.Ride
import qualified SharedLogic.RideCompletionTracker as RideCompletionTracker
import qualified SharedLogic.RiderPayment.Charge as Charge
import Storage.CachedQueries.Merchant (findByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCReason
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.FareBreakup as QFareBreakup
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSearchRequest
import qualified Tools.Fields as Fields

mkCommonRideStatus :: DRide.RideStatus -> Common.RideStatus
mkCommonRideStatus rs = case rs of
  DRide.UPCOMING -> Common.UPCOMING_RIDE
  DRide.NEW -> Common.NEW
  DRide.INPROGRESS -> Common.INPROGRESS
  DRide.COMPLETED -> Common.COMPLETED
  DRide.CANCELLED -> Common.CANCELLED

mkCommonBookingLocation :: Location -> Common.Location
mkCommonBookingLocation Location {..} =
  Common.Location
    { id = cast @Location @Common.Location id,
      address = mkAddressRes address,
      ..
    }

mkAddressRes :: LocationAddress -> Common.LocationAddress
mkAddressRes LocationAddress {..} = Common.LocationAddress {..}

getShareRideInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Ride ->
  Flow Common.ShareRideInfoRes
getShareRideInfo merchantId _ = getShareRideInfoForMerchant merchantId

getShareRideInfoForMerchant ::
  ShortId DM.Merchant ->
  Id Common.Ride ->
  Flow Common.ShareRideInfoRes
getShareRideInfoForMerchant merchantId rideId = do
  ride <- B.runInReplica $ QRide.findById (cast rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  buildShareRideInfo merchantId ride

getShareRideInfoByShortId ::
  ShortId DM.Merchant ->
  Context.City ->
  ShortId Common.Ride ->
  Flow Common.ShareRideInfoRes
getShareRideInfoByShortId merchantId _ = getShareRideInfoByShortIdForMerchant merchantId

getShareRideInfoByShortIdForMerchant ::
  ShortId DM.Merchant ->
  ShortId Common.Ride ->
  Flow Common.ShareRideInfoRes
getShareRideInfoByShortIdForMerchant merchantId rideId = do
  let rideShortId = coerce @(ShortId Common.Ride) @(ShortId DRide.Ride) rideId
  ride <- QRide.findRideByRideShortId rideShortId >>= fromMaybeM (InvalidRequest "Ride ShortId Not Found")
  buildShareRideInfo merchantId ride

buildShareRideInfo ::
  ShortId DM.Merchant ->
  DRide.Ride ->
  Flow Common.ShareRideInfoRes
buildShareRideInfo merchantId ride = do
  booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  merchant <- findByShortId merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getShortId)
  unless (merchant.id == booking.merchantId) $ throwError (RideDoesNotExist ride.id.getId)
  case ride.status of
    DRide.COMPLETED -> throwError $ RideInvalidStatus "This ride is completed"
    DRide.CANCELLED -> throwError $ RideInvalidStatus "This ride is cancelled"
    _ -> pure ()
  person <- B.runInReplica $ QP.findById booking.riderId >>= fromMaybeM (PersonDoesNotExist booking.riderId.getId)
  let mbtoLocation = case booking.bookingDetails of
        DB.OneWayDetails locationDetail -> Just $ mkCommonBookingLocation locationDetail.toLocation
        DB.DriverOfferDetails driverOfferDetail -> Just $ mkCommonBookingLocation driverOfferDetail.toLocation
        DB.DeliveryDetails deliveryDetails -> Just $ mkCommonBookingLocation deliveryDetails.toLocation
        DB.InterCityDetails details -> Just $ mkCommonBookingLocation details.toLocation
        _ -> Nothing
  let mbDistance = case booking.bookingDetails of
        DB.OneWayDetails locationDetail -> Just $ locationDetail.distance
        DB.DriverOfferDetails driverOfferDetail -> Just $ driverOfferDetail.distance
        DB.OneWaySpecialZoneDetails oneWaySpecialZoneDetail -> Just $ oneWaySpecialZoneDetail.distance
        DB.InterCityDetails details -> Just details.distance
        DB.DeliveryDetails details -> Just details.distance
        _ -> Nothing
  mbDriverMobileNumber <- getDriverMobileNumber ride
  let driverNumber =
        ( case booking.tripCategory of
            Just (Delivery _) -> mbDriverMobileNumber
            _ -> Nothing
        )
          <&> (\number -> if ride.status `elem` [DRide.NEW, DRide.INPROGRESS] then number else "xxxx")
  cached <- SafetyCQSos.findByRideId (cast ride.id)
  sosDetails <-
    maybe
      ( do
          mbFromDb <- SafetyQSos.findByRideId (Just (cast ride.id))
          whenJust mbFromDb $ \sos -> SafetyCQSos.cacheSosIdByRideId (cast ride.id) sos
          pure mbFromDb
      )
      (pure . Just)
      cached
  let fareProductType = mkFareProductType booking.bookingDetails
  return $
    Common.ShareRideInfoRes
      { id = cast ride.id,
        bookingId = cast ride.bookingId,
        status = mkCommonRideStatus ride.status,
        driverName = ride.driverName,
        driverNumber = driverNumber,
        driverRating = ride.driverRating,
        vehicleNumber = ride.vehicleNumber,
        vehicleModel = ride.vehicleModel,
        vehicleColor = fromMaybe "NA" ride.vehicleColor, -- TODO::remove this default value
        trackingUrl = ride.trackingUrl,
        estimatedDistance = distanceToHighPrecMeters <$> mbDistance,
        estimatedDistanceWithUnit = mbDistance,
        rideStartTime = ride.rideStartTime,
        rideEndTime = ride.rideEndTime,
        userFirstName = person.firstName,
        userLastName = person.lastName,
        fromLocation = mkCommonBookingLocation booking.fromLocation,
        toLocation = mbtoLocation,
        sosStatus = castSosStatus . (.status) <$> sosDetails,
        vehicleVariant = ride.vehicleVariant,
        nextStopLocation = getStopFromBookingDetails booking.bookingDetails,
        rideScheduledAt = booking.startTime,
        fareProductType = fareProductType, -- TODO :: For backward compatibility, please do not maintain this in future. `fareProductType` is replaced with `tripCategory`.
        tripCategory = getTripCategory booking.tripCategory fareProductType,
        estimatedEndTimeRange = (\tr -> (tr.start, tr.end)) <$> ride.estimatedEndTimeRange,
        destinationReachedAt = ride.destinationReachedAt
      }

getStopFromBookingDetails :: DTB.BookingDetails -> Maybe Common.Location
getStopFromBookingDetails bookingDetails = case bookingDetails of
  DB.RentalDetails rentalDetails -> mkCommonBookingLocation <$> rentalDetails.stopLocation
  _ -> Nothing

castSosStatus :: SafetyDSos.SosStatus -> Common.SosStatus
castSosStatus = \case
  SafetyDSos.Pending -> Common.Pending
  SafetyDSos.Resolved -> Common.Resolved
  SafetyDSos.NotResolved -> Common.NotResolved
  SafetyDSos.MockPending -> Common.MockPending
  SafetyDSos.MockResolved -> Common.MockResolved

---------------------------------------------------------------------

getRideList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.BookingStatus ->
  Maybe (ShortId Common.Ride) ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Flow Common.RideListRes
getRideList merchantShortId _ mbLimit mbOffset mbBookingStatus mbReqShortRideId mbCustomerPhone mbDriverPhone mbFrom mbTo = withDynamicLogLevel "ride-list" $ do
  merchant <- findMerchantByShortId merchantShortId
  let limit_ = min maxLimit . fromMaybe defaultLimit $ mbLimit -- TODO move to common code
      offset_ = fromMaybe 0 mbOffset
  let mbShortRideId = coerce @(ShortId Common.Ride) @(ShortId DRide.Ride) <$> mbReqShortRideId
  mbCustomerPhoneDBHash <- getDbHash `traverse` mbCustomerPhone
  mbDriverPhoneHash <- getDbHash `traverse` mbDriverPhone
  now <- getCurrentTime
  when (isNothing mbShortRideId && isNothing mbCustomerPhoneDBHash && isNothing mbDriverPhone) $ throwError $ InvalidRequest "Atleast one of the filter is required"
  case (mbFrom, mbTo) of
    (Just from', Just to') -> when (from' > to') $ throwError $ InvalidRequest "from date should be less than to date"
    _ -> pure ()
  rideItems <- B.runInReplica $ QRide.findAllRideItems merchant.id limit_ offset_ mbBookingStatus mbShortRideId mbCustomerPhoneDBHash mbDriverPhoneHash mbFrom mbTo now
  logDebug (T.pack "rideItems: " <> T.pack (show $ length rideItems))
  rideListItems <- traverse buildRideListItem rideItems
  let count = length rideListItems
  let summary = Common.Summary {totalCount = 10000, count}
  pure Common.RideListRes {totalItems = count, summary, rides = rideListItems}
  where
    maxLimit = 20
    defaultLimit = 10

buildRideListItem :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => QRide.RideItem -> m Common.RideListItem
buildRideListItem QRide.RideItem {..} = do
  customerPhoneNo <- mapM decrypt person.mobileNumber
  driverPhoneNo <- fromMaybe "" <$> getDriverMobileNumber ride
  let fareProductType = mkFareProductType bookingDetails
  pure
    Common.RideListItem
      { rideShortId = coerce @(ShortId DRide.Ride) @(ShortId Common.Ride) ride.shortId,
        rideCreatedAt = ride.createdAt,
        rideId = cast @DRide.Ride @Common.Ride ride.id,
        customerName = person.firstName,
        customerPhoneNo,
        driverName = ride.driverName,
        driverPhoneNo,
        vehicleNo = ride.vehicleNumber,
        endOtp = ride.endOtp,
        nextStopLocation = getStopFromBookingDetails bookingDetails,
        fareProductType = fareProductType,
        tripCategory = getTripCategory tripCategory fareProductType,
        isSafetyPlus = ride.isSafetyPlus,
        ..
      }

getRideKaptureList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe (ShortId Common.Ride) ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Flow Common.TicketRideListRes
getRideKaptureList merchantShortId _ mbRideShortId countryCode mbPhoneNumber _ = withDynamicLogLevel "ride-kapture-list" $ do
  merchant <- findMerchantByShortId merchantShortId
  let totalRides = 5
  let mbShortId = coerce @(ShortId Common.Ride) @(ShortId DRide.Ride) <$> mbRideShortId
  let code = fromMaybe "+91" countryCode
  personId <- case (mbPhoneNumber, mbShortId) of
    (Just number, _) -> do
      no <- getDbHash number
      person <- B.runInReplica $ QP.findByMobileNumberAndMerchantId code no merchant.id >>= fromMaybeM (PersonWithPhoneNotFound number)
      return person.id
    (Nothing, Just shortId) -> do
      ride <- QRide.findRideByRideShortId shortId >>= fromMaybeM (InvalidRequest "Ride ShortId Not Found")
      booking <- QRB.findByIdAndMerchantId ride.bookingId merchant.id >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      return booking.riderId
    (Nothing, Nothing) -> throwError $ InvalidRequest "Ride Short Id or Phone Number Not Received"
  mbNumberHash <- getDbHash `traverse` mbPhoneNumber
  now <- getCurrentTime
  rideItems <- B.runInReplica $ QRide.findAllRideItems merchant.id totalRides 0 Nothing mbShortId mbNumberHash Nothing Nothing Nothing now
  let rideItem = DL.sortBy (\a b -> compare b.ride.createdAt a.ride.createdAt) rideItems
  let lastNRides = map (.ride) rideItem
      lastNBookingStatus = map (.bookingStatus) rideItem
  ridesDetail <- mapM (\ride -> rideInfo merchant.id Nothing (cast ride.id)) lastNRides
  let rdList = map (makeRequiredRideDetail personId) (zip3 lastNRides ridesDetail lastNBookingStatus)
  return Common.TicketRideListRes {rides = rdList}
  where
    makeRequiredRideDetail :: Id DP.Person -> (DRide.Ride, Common.RideInfoRes, Common.BookingStatus) -> Common.RideInfo
    makeRequiredRideDetail personId (ride, detail, bookingStatus) =
      Common.RideInfo
        { rideShortId = coerce @(ShortId DRide.Ride) @(ShortId Common.Ride) ride.shortId,
          customerName = detail.customerName,
          customerPhoneNo = detail.customerPhoneNo,
          driverName = detail.driverName,
          driverPhoneNo = detail.driverPhoneNo,
          vehicleNo = detail.vehicleNo,
          status = bookingStatus,
          rideCreatedAt = ride.createdAt,
          pickupLocationLat = Just detail.customerPickupLocation.lat,
          pickupLocationLon = Just detail.customerPickupLocation.lon,
          pickupLocationStreet = detail.customerPickupLocation.address.street,
          pickupLocationCity = detail.customerPickupLocation.address.city,
          pickupLocationState = detail.customerPickupLocation.address.state,
          pickupLocationCountry = detail.customerPickupLocation.address.country,
          pickupLocationBuilding = detail.customerPickupLocation.address.building,
          pickupLocationAreaCode = detail.customerPickupLocation.address.areaCode,
          pickupLocationArea = detail.customerPickupLocation.address.area,
          dropLocationLat = (.lat) <$> detail.customerDropLocation,
          dropLocationLon = (.lon) <$> detail.customerDropLocation,
          dropLocationStreet = (.address.street) =<< detail.customerDropLocation,
          dropLocationCity = (.address.city) =<< detail.customerDropLocation,
          dropLocationState = (.address.state) =<< detail.customerDropLocation,
          dropLocationCountry = (.address.country) =<< detail.customerDropLocation,
          dropLocationBuilding = (.address.building) =<< detail.customerDropLocation,
          dropLocationAreaCode = (.address.areaCode) =<< detail.customerDropLocation,
          dropLocationArea = (.address.area) =<< detail.customerDropLocation,
          fare = detail.actualFare,
          fareWithCurrency = detail.actualFareWithCurrency,
          personId = cast personId,
          classification = Ticket.CUSTOMER,
          nextStopLocation = detail.nextStopLocation,
          rideScheduledAt = detail.rideScheduledAt,
          fareProductType = detail.fareProductType, -- TODO :: For backward compatibility, please do not maintain this in future. `fareProductType` is replaced with `tripCategory`.
          tripCategory = detail.tripCategory,
          endOtp = ride.endOtp
        }

getRideInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Language ->
  Id Common.Ride ->
  Flow Common.RideInfoRes
getRideInfo merchantShortId _ mbDashboardLanguage rideId = do
  merchant <- findMerchantByShortId merchantShortId
  rideInfo merchant.id mbDashboardLanguage rideId

-- | The tier name and the offer title are in the given language, as stored when there is none (the
-- issue flow, the ticket ride list).
rideInfo :: Id DM.Merchant -> Maybe Language -> Id Common.Ride -> Flow Common.RideInfoRes
rideInfo merchantId mbLanguage reqRideId = do
  let rideId = cast @Common.Ride @DRide.Ride reqRideId
  ride <- B.runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  let estimatedDuration :: Maybe Seconds = booking.estimatedDuration
  mbQuote <- case booking.quoteId of
    Just quoteId -> B.runInReplica $ QQuote.findById quoteId
    Nothing -> pure Nothing
  estBreakup <- case mbQuote of
    Just q -> Just <$> EstimateBP.getEstimateBreakupFromQuote booking.estimatedDistance booking.estimatedDuration q
    Nothing -> pure Nothing
  mbSearchRequest <- case mbQuote of
    Just q -> B.runInReplica $ QSearchRequest.findById q.requestId
    Nothing -> pure Nothing
  breakdown <- SFareBreakdown.buildFareBreakdown booking (Just ride)
  fareBreakup <- SFareBreakdown.getRideFareRows breakdown ride
  unless (merchantId == booking.merchantId) $ throwError (RideDoesNotExist rideId.getId)
  person <- B.runInReplica $ QP.findById booking.riderId >>= fromMaybeM (PersonDoesNotExist booking.riderId.getId)
  mbOfferInfo <- getRideOfferInfo mbLanguage booking ride person
  translatedTierName <- forM booking.serviceTierName $ \tierName -> case mbLanguage of
    Just language -> translatedTextWithFallback tierName <$> findServiceTierText booking.merchantOperatingCityId language (ServiceTier_Name booking.vehicleServiceTierType) tierName
    Nothing -> pure (textAsReceived tierName)
  mbBCReason <-
    if ride.status == DRide.CANCELLED
      then B.runInReplica $ QBCReason.findByRideBookingId booking.id
      else -- QBCReason.findByRideBookingId booking.id
        pure Nothing
  let cancelledTime = case ride.status of
        DRide.CANCELLED -> Just ride.updatedAt
        _ -> Nothing
  let mbtoLocation = case booking.bookingDetails of
        DB.OneWayDetails locationDetail -> Just $ mkCommonBookingLocation locationDetail.toLocation
        DB.DriverOfferDetails driverOfferDetail -> Just $ mkCommonBookingLocation driverOfferDetail.toLocation
        _ -> Nothing
  let mbDistance = case booking.bookingDetails of
        DB.OneWayDetails locationDetail -> Just $ locationDetail.distance
        DB.DriverOfferDetails driverOfferDetail -> Just $ driverOfferDetail.distance
        DB.OneWaySpecialZoneDetails oneWaySpecialZoneDetail -> Just $ oneWaySpecialZoneDetail.distance
        DB.InterCityDetails details -> Just details.distance
        _ -> Nothing
  let cancelledBy = castCancellationSource <$> (mbBCReason <&> (.source))
  unencryptedMobileNumber <- mapM decrypt person.mobileNumber
  unencryptedDriverAlternateNumber <- mapM decrypt ride.driverAlternateNumber
  mbDriverPhoneNo <- getDriverMobileNumber ride
  let fareProductType = mkFareProductType booking.bookingDetails
  mbSos <- SafetyCQSos.findByRideId (cast ride.id)
  let mbSosId = (cast @SafetyDSos.Sos @Dashboard.Common.Sos . (.id)) <$> mbSos
  -- The card the ride was charged to, found the same way as for the rider's own booking screen. A cash ride has
  -- no payment order, so no card.
  mbPaymentOrder <- B.runInReplica $ QPaymentOrder.findByDomainEntityId ride.id.getId
  mbCardInfo <- B.runInReplica $ DBookingAPI.getOrderCardInfo mbPaymentOrder
  pure
    Common.RideInfoRes
      { rideId = reqRideId,
        bookingId = cast ride.bookingId,
        rideStatus = mkCommonRideStatus ride.status,
        customerName = person.firstName,
        customerPhoneNo = unencryptedMobileNumber,
        rideOtp = ride.otp,
        customerPickupLocation = mkCommonBookingLocation booking.fromLocation,
        customerDropLocation = mbtoLocation,
        driverName = ride.driverName,
        driverPhoneNo = mbDriverPhoneNo,
        driverAlternatePhoneNo = unencryptedDriverAlternateNumber,
        driverRegisteredAt = ride.driverRegisteredAt,
        vehicleNo = ride.vehicleNumber,
        vehicleModel = ride.vehicleModel,
        vehicleVariant = ride.vehicleVariant,
        vehicleServiceTierName = translatedTierName,
        rideBookingTime = booking.createdAt,
        actualDriverArrivalTime = ride.driverArrivalTime,
        rideStartTime = ride.rideStartTime,
        rideEndTime = ride.rideEndTime,
        rideDistanceEstimated = distanceToHighPrecMeters <$> mbDistance,
        rideDistanceEstimatedWithUnit = mbDistance,
        rideDistanceActual = distanceToHighPrecMeters <$> ride.traveledDistance,
        rideDistanceActualWithUnit = ride.traveledDistance,
        chargeableDistance = distanceToHighPrecMeters <$> ride.chargeableDistance,
        chargeableDistanceWithUnit = ride.chargeableDistance,
        estimatedFare = booking.estimatedFare.amountInt,
        actualFare = ride.fare <&> (.amountInt),
        estimatedFareWithCurrency = mkPriceAPIEntity booking.estimatedFare,
        actualFareWithCurrency = mkPriceAPIEntity <$> ride.fare,
        estimatedRideDuration = estimatedDuration,
        rideDuration = timeDiffInSeconds <$> ride.rideEndTime <*> ride.rideStartTime,
        cancelledTime = cancelledTime,
        cancelledBy = cancelledBy,
        nextStopLocation = getStopFromBookingDetails booking.bookingDetails,
        rideScheduledAt = booking.startTime,
        fareProductType = fareProductType, -- TODO :: For backward compatibility, please do not maintain this in future. `fareProductType` is replaced with `tripCategory`.
        tripCategory = getTripCategory booking.tripCategory fareProductType,
        endOtp = ride.endOtp,
        estimateFareBP = map EstimateBP.transformEstimate' <$> estBreakup,
        merchantOperatingCityId = getId <$> ride.merchantOperatingCityId,
        fareBreakup = transformFareBreakup <$> fareBreakup,
        estimatedDistance = distanceToHighPrecMeters <$> booking.estimatedDistance,
        computedPrice = ride.totalFare <&> (.amount),
        rideCreatedAt = ride.createdAt,
        roundTrip = booking.roundTrip,
        mobileCountryCode = person.mobileCountryCode,
        isSafetyPlus = ride.isSafetyPlus,
        isAirConditioned = fromMaybe False booking.isAirConditioned,
        rideSosId = mbSosId,
        offerInfo = mbOfferInfo,
        originalTripLocation = booking.parentSearchRequestLocationInfo,
        walkToPickupDistance = mbSearchRequest >>= (.betterPointWalkToPickup),
        walkFromDropDistance = mbSearchRequest >>= (.betterPointWalkFromDrop),
        rideDistanceSaved = mbSearchRequest >>= (.betterPointRideDistanceSaved),
        specialLocationTag = booking.specialLocationTag,
        specialLocationName = booking.specialLocationName,
        isScheduled = booking.isScheduled,
        customerId = Just (cast booking.riderId),
        paymentStatus = Just ride.paymentStatus,
        cardInfo = (\card -> Common.RideCardDetails {cardBrand = card.cardBrand, cardType = card.cardType, cardLastFourDigits = card.cardLastFourDigits}) <$> mbCardInfo
      }

getRideOfferInfo :: Maybe Language -> DB.Booking -> DRide.Ride -> DP.Person -> Flow (Maybe Common.RideOfferInfo)
getRideOfferInfo mbLanguage booking ride person =
  forM booking.selectedOfferId $ \selectedOfferId -> B.runInReplica $ do
    mbBookingOffer <- QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING
    mbRideOffer <-
      if ride.status == DRide.COMPLETED
        then QOfferEntity.findByEntityIdAndEntityType ride.id.getId DOfferEntity.RIDE
        else pure Nothing
    (offerStatus, mbPayoutEntry) <- case mbRideOffer of
      Nothing -> pure (statusWithoutRideSnapshot, Nothing)
      Just rideOffer
        | rideOffer.discountAmount <= 0 && rideOffer.payoutAmount <= 0 -> pure (Common.NOT_APPLIED, Nothing)
        | rideOffer.payoutAmount > 0 -> cashbackOfferStatus (isJust person.payoutVpa) <$> RidePaymentFinance.findCashbackPayoutEntries ride.id.getId
        | otherwise -> (,Nothing) <$> getDiscountOfferStatus ride.id rideOffer.offerId
    let mbOffer = listToMaybe $ catMaybes [mbRideOffer, mbBookingOffer]
    translatedOfferTitle <- fmap join . forM mbOffer $ \offer -> case mbLanguage of
      Just _ -> optionalTranslatedText offer.offerTitle <$> CQTranslations.findTextByKey booking.merchantOperatingCityId mbLanguage (Offer_Title offer.offerId)
      Nothing -> pure (textAsReceived <$> offer.offerTitle)
    pure
      Common.RideOfferInfo
        { offerId = maybe selectedOfferId (.offerId) mbOffer,
          offerCode = mbOffer <&> (.offerCode),
          offerTitle = translatedOfferTitle,
          status = offerStatus,
          currency = booking.estimatedFare.currency,
          discountAmount = mbRideOffer <&> (.discountAmount),
          payoutAmount = mbRideOffer <&> (.payoutAmount),
          amountSaved = mbRideOffer <&> (.amountSaved),
          estimatedAmountSaved = mbBookingOffer <&> (.amountSaved),
          payoutRequestId = mbPayoutEntry >>= (.settlementId),
          paidOutAt = mbPayoutEntry >>= (.settlementTimestamp)
        }
  where
    statusWithoutRideSnapshot = case ride.status of
      DRide.COMPLETED -> Common.UNKNOWN
      DRide.CANCELLED -> Common.NOT_APPLIED
      _ -> Common.OFFER_SELECTED

-- | No settlement status means the payout was never attempted; UNSETTLED means a reserved payout failed and was released.
cashbackOfferStatus :: Bool -> [LE.LedgerEntry] -> (Common.RideOfferStatus, Maybe LE.LedgerEntry)
cashbackOfferStatus hasPayoutVpa entries =
  case reverse . DL.sortOn (.createdAt) $ filter (\entry -> entry.status /= LE.VOIDED) entries of
    [] -> (Common.UNKNOWN, Nothing)
    entry : _ -> (statusOf entry.settlementStatus, Just entry)
  where
    statusOf = \case
      Just LE.PAID_OUT -> Common.CASHBACK_PAID
      Just LE.PROCESSING -> Common.CASHBACK_PROCESSING
      Just LE.UNSETTLED -> Common.CASHBACK_FAILED
      Just LE.EXTERNAL_PENDING -> Common.CASHBACK_PENDING
      Nothing
        | hasPayoutVpa -> Common.CASHBACK_PENDING
        | otherwise -> Common.CASHBACK_AWAITING_VPA

-- | Cash and fully discounted rides record the offer in offline_offer; card rides carry it on the ride's payment order, never the tip order.
getDiscountOfferStatus :: Id DRide.Ride -> Text -> Flow Common.RideOfferStatus
getDiscountOfferStatus rideId appliedOfferId = do
  offlineOffers <- QOfflineOffer.findByReferenceId rideId.getId
  if any (\offlineOffer -> offlineOffer.offerId == appliedOfferId && offlineOffer.status == PaymentInterface.OFFER_AVAILED) offlineOffers
    then pure Common.DISCOUNT_APPLIED
    else do
      mbOrder <- QPaymentOrder.findByDomainEntityId rideId.getId
      orderOffers <- maybe (pure []) (QPaymentOrderOffer.findByPaymentOrder . (.id)) mbOrder
      let statuses = [orderOffer.status | orderOffer <- orderOffers, orderOffer.offer_id == appliedOfferId]
      pure $
        if
            | PaymentInterface.OFFER_AVAILED `elem` statuses -> Common.DISCOUNT_APPLIED
            | PaymentInterface.OFFER_INITIATED `elem` statuses -> Common.DISCOUNT_PENDING_CAPTURE
            | otherwise -> Common.UNKNOWN

transformFareBreakup :: DFareBreakup.FareBreakup -> Common.FareBreakup
transformFareBreakup DFareBreakup.FareBreakup {..} = do
  Common.FareBreakup
    { entityType = mkEntityType entityType,
      ..
    }

mkEntityType :: DFareBreakup.FareBreakupEntityType -> Common.FareBreakupEntityType
mkEntityType = \case
  DFareBreakup.BOOKING_UPDATE_REQUEST -> Common.BOOKING_UPDATE_REQUEST
  DFareBreakup.BOOKING -> Common.BOOKING
  DFareBreakup.RIDE -> Common.RIDE
  DFareBreakup.INITIAL_BOOKING -> Common.INITIAL_BOOKING
  DFareBreakup.ESTIMATE -> Common.ESTIMATE
  DFareBreakup.QUOTE -> Common.QUOTE
  -- Mid-ride collect-payment snapshot; these screens only read RIDE/BOOKING rows, so it never reaches here.
  -- Mapped to RIDE (ride-level fare lines) rather than widening the dashboard/issue API enums.
  DFareBreakup.COLLECTED_FARE -> Common.RIDE

mkFareProductType :: DTB.BookingDetails -> FareProductType
mkFareProductType bookingDetails = case bookingDetails of
  DTB.OneWayDetails _ -> ONE_WAY
  DTB.RentalDetails _ -> RENTAL
  DTB.EasyBookingDetails _ -> EASY_BOOKING
  DTB.DriverOfferDetails _ -> DRIVER_OFFER
  DTB.OneWaySpecialZoneDetails _ -> ONE_WAY_SPECIAL_ZONE
  DTB.InterCityDetails _ -> INTER_CITY
  DTB.AmbulanceDetails _ -> AMBULANCE
  DTB.DeliveryDetails _ -> DRIVER_OFFER --Fix: Check later if this is correct
  DTB.MeterRideDetails _ -> ONE_WAY

timeDiffInSeconds :: UTCTime -> UTCTime -> Seconds
timeDiffInSeconds t1 = nominalDiffTimeToSeconds . diffUTCTime t1

castCancellationSource :: DBCReason.CancellationSource -> Common.CancellationSource
castCancellationSource = \case
  DBCReason.ByUser -> Common.ByUser
  DBCReason.ByDriver -> Common.ByDriver
  DBCReason.ByMerchant -> Common.ByMerchant
  DBCReason.ByAllocator -> Common.ByAllocator
  DBCReason.ByApplication -> Common.ByApplication

bookingCancel ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
    MonadMask m,
    SchedulerFlow r,
    Finance.HasActorInfo m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    CoreMetrics m,
    HasRequestId r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "blackListedJobs" r [Text],
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  Common.BookingCancelledReq ->
  m ()
bookingCancel Common.BookingCancelledReq {bookingId = reqBookingId} = do
  let bookingId = cast @Common.Booking @DTB.Booking reqBookingId
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId: " <> bookingId.getId)
  unless (isBookingCancellable booking) $
    throwError (BookingInvalidStatus (show booking.status))
  mbRide <- QRide.findActiveByRBId booking.id
  logTagInfo ("BookingId-" <> getId booking.id) ("Cancellation reason " <> show DBCReason.ByMerchant)
  bookingCancellationReason <- buildBookingCancellationReason booking (mbRide <&> (.id))
  _ <- QPFS.updateStatus booking.riderId DPFS.IDLE
  _ <- QRB.updateStatus booking.riderId booking.id DTB.CANCELLED
  _ <- QBPL.makeAllInactiveByBookingId booking.id
  _ <- whenJust mbRide $ \ride -> void $ QRide.updateStatus ride.id DRide.CANCELLED
  void $ QBCReason.upsert bookingCancellationReason
  void $ withTryCatch "dashboardCancelRide:unwindCharges" $ Charge.unwind booking
  where
    isBookingCancellable booking =
      booking.status `elem` [DTB.NEW, DTB.CONFIRMED, DTB.AWAITING_REASSIGNMENT, DTB.TRIP_ASSIGNED]

buildBookingCancellationReason ::
  (MonadFlow m) =>
  DTB.Booking ->
  Maybe (Id DRide.Ride) ->
  m DBCReason.BookingCancellationReason
buildBookingCancellationReason booking mbRideId = do
  now <- getCurrentTime
  return $
    DBCReason.BookingCancellationReason
      { bookingId = booking.id,
        rideId = mbRideId,
        merchantId = Just booking.merchantId,
        distanceUnit = booking.distanceUnit,
        source = DBCReason.ByMerchant,
        reasonCode = Just $ CancellationReasonCode "BOOKING_NEW_STATUS_MORE_THAN_6HRS",
        reasonStage = Nothing,
        additionalInfo = Nothing,
        driverCancellationLocation = Nothing,
        faultParty = Nothing,
        driverDistToPickup = Nothing,
        riderId = Just booking.riderId,
        riderAcknowledgedAt = Nothing,
        createdAt = now,
        updatedAt = now
      }

postRideCancelMultiple ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.MultipleRideCancelReq ->
  Flow APISuccess
postRideCancelMultiple _ _ req = do
  mapM_ bookingCancel req.multipleRideCancelInfo
  pure Success

---------------------------------------------------------------------
rideSync ::
  DM.Merchant ->
  Id Common.Ride ->
  Flow APISuccess
rideSync merchant reqRideId = withDynamicLogLevel "ride-sync-single" $ do
  withLogTag ("merchantId-" <> merchant.id.getId) $ do
    let rideId = cast @Common.Ride @DRide.Ride reqRideId
    logDebug $ "Starting ride sync for rideId: " <> rideId.getId
    withLogTag ("rideId-" <> rideId.getId) $ do
      ride <- B.runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
      booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      logDebug $ "Found booking: " <> booking.id.getId <> " with status: " <> show booking.status <> " and bppBookingId: " <> show booking.bppBookingId <> " and transactionId: " <> show booking.transactionId

      unless (merchant.id == booking.merchantId) $
        throwError (RideDoesNotExist rideId.getId)
      city <- case ride.merchantOperatingCityId of
        Nothing -> pure merchant.defaultCity
        Just merchantOperatingCityId -> CQMOC.findById merchantOperatingCityId >>= fmap (.city) . fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
      let dStatusReq = DStatusReq {booking, merchant, city}
      becknStatusReq <- buildStatusReqV2 dStatusReq
      messageId <- Utils.getMessageId becknStatusReq.statusReqContext
      logDebug $ "Sending status request to BPP with transactionId: " <> show booking.transactionId <> " and providerUrl: " <> show booking.providerUrl
      withLogTag ("messageId-" <> messageId) $ do
        let setSyncKey msgId = Hedis.setExp (Common.makeContextMessageIdStatusSyncKey msgId) True 3600
        RideCompletionTracker.markSyncRequested RideCompletionTracker.SYNC_API booking.id
        mbCompletionRecord <- RideCompletionTracker.getCompletionRecord booking.id
        RideCompletionTracker.logSyncStarted RideCompletionTracker.SYNC_API booking mbCompletionRecord
        withTryCatch "rideSync:callOnStatus" (SharedLogic.Ride.callOnStatus (Just setSyncKey) booking merchant city) >>= \case
          Right () -> pure ()
          Left err -> do
            RideCompletionTracker.logSyncRequestFailed RideCompletionTracker.SYNC_API booking err
            throwM err
        logDebug $ "Completed ride sync for rideId: " <> rideId.getId
        pure Success

getRideTripRoute ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Ride ->
  Double ->
  Double ->
  Flow Maps.GetRoutesResp
getRideTripRoute merchantShortId _ = getRideTripRouteForMerchant merchantShortId

getRideTripRouteForMerchant ::
  ShortId DM.Merchant ->
  Id Common.Ride ->
  Double ->
  Double ->
  Flow Maps.GetRoutesResp
getRideTripRouteForMerchant merchantShortId rideId pickupLocationLat pickupLocationLon =
  mkGetLocation merchantShortId rideId pickupLocationLat pickupLocationLon False

getRidePickupRoute ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Ride ->
  Double ->
  Double ->
  Flow Maps.GetRoutesResp
getRidePickupRoute merchantShortId _ = getRidePickupRouteForMerchant merchantShortId

getRidePickupRouteForMerchant ::
  ShortId DM.Merchant ->
  Id Common.Ride ->
  Double ->
  Double ->
  Flow Maps.GetRoutesResp
getRidePickupRouteForMerchant merchantShortId rideId currLocationLat currLocationLon =
  mkGetLocation merchantShortId rideId currLocationLat currLocationLon True

postRideSyncMultiple ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.MultipleRideSyncReq ->
  Flow Common.MultipleRideSyncResp
postRideSyncMultiple merchantShortId _ req = withDynamicLogLevel "ride-sync-multiple" $ do
  withLogTag ("merchantShortId-" <> merchantShortId.getShortId) $ do
    logDebug $ "Starting multiple ride sync for " <> show (length req.rides) <> " rides"
    runRequestValidation validateMultipleRideSyncReq req
    merchant <- findMerchantByShortId merchantShortId
    withLogTag ("merchantId-" <> merchant.id.getId) $ do
      logTagInfo "dashboard -> multipleRideSync : " $ show (req.rides <&> (.rideId))
      respItems <- forM req.rides $ \reqItem -> do
        withLogTag ("rideId-" <> reqItem.rideId.getId) $ do
          logDebug $ "Processing ride: " <> reqItem.rideId.getId
          info <- handle Common.listItemErrHandler $ do
            void $ rideSync merchant reqItem.rideId
            logDebug $ "Successfully synced ride: " <> reqItem.rideId.getId
            pure Common.SuccessItem
          logDebug $ "Completed processing ride: " <> reqItem.rideId.getId <> " with result: " <> show info
          pure $ Common.MultipleRideSyncRespItem {rideId = reqItem.rideId, info}
      logDebug $ "Completed multiple ride sync for " <> show (length req.rides) <> " rides"
      pure $ Common.MultipleRideSyncResp {list = respItems}

-- | The city's rides that the driver has ended but whose completion did not finish on the rider side, for a caller such
-- as the stuck rides cron to send to 'postRideSyncMultiple'. A ride whose completion is still running is left out.
getRidePendingCompletion ::
  ShortId DM.Merchant ->
  Context.City ->
  Flow Common.PendingRideCompletionRes
getRidePendingCompletion merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  stuckCompletions <- RideCompletionTracker.findStuckCompletions merchantOpCity.id
  pure $ Common.PendingRideCompletionRes {rides = mkItem <$> stuckCompletions}
  where
    mkItem (bookingId, record) =
      Common.PendingRideCompletionItem
        { rideId = cast @DRide.Ride @Common.Ride record.rideId,
          bookingId = cast @DTB.Booking @Common.Booking bookingId,
          state = case record.state of
            RideCompletionTracker.PROCESSING -> Common.PROCESSING
            RideCompletionTracker.FAILED -> Common.FAILED,
          failedStep = record.failedStep,
          receivedAt = record.receivedAt,
          startedAt = record.startedAt
        }

validateMultipleRideSyncReq :: Validate Common.MultipleRideSyncReq
validateMultipleRideSyncReq Common.MultipleRideSyncReq {..} = do
  validateField "rides" rides $ UniqueField @"rideId"

postRidePayoutOfferSync ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Common.MultipleRideSyncReq ->
  Flow Common.MultipleRideSyncResp
postRidePayoutOfferSync merchantShortId _ _mbRequestorId req = withDynamicLogLevel "ride-payout-offer-sync" $ do
  withLogTag ("merchantShortId-" <> merchantShortId.getShortId) $ do
    logDebug $ "Starting ride payout offer sync for " <> show (length req.rides) <> " rides"
    runRequestValidation validateMultipleRideSyncReq req
    merchant <- findMerchantByShortId merchantShortId
    withLogTag ("merchantId-" <> merchant.id.getId) $ do
      logTagInfo "dashboard -> ridePayoutOfferSync : " $ show (req.rides <&> (.rideId))
      respItems <- forM req.rides $ \reqItem -> do
        let rideId = cast @Common.Ride @DRide.Ride reqItem.rideId
        withLogTag ("rideId-" <> rideId.getId) $ do
          info <- handle Common.listItemErrHandler $ do
            ride <- B.runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
            booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
            unless (merchant.id == booking.merchantId) $ throwError (RideDoesNotExist rideId.getId)
            void $ syncRidePayoutOffer booking ride
            logDebug $ "Successfully synced payout offer for ride: " <> rideId.getId
            pure Common.SuccessItem
          pure $ Common.MultipleRideSyncRespItem {rideId = reqItem.rideId, info}
      pure $ Common.MultipleRideSyncResp {list = respItems}
  where
    -- Sync the payout offer for an already-completed ride. Only acts on rides
    -- whose booking-level offer is a pure payout (no discount, payout > 0).
    -- Reconstructs the offer inputs from persisted fare breakups, runs the
    -- shared offer processing (entity + apply + payout job), and backfills the
    -- settled cashback ledger leg so the payout job has an entry to drain.
    -- Idempotent — skips rides that already have a persisted ride OfferEntity.
    syncRidePayoutOffer booking ride = do
      mbBookingOfferEntity <- QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING
      case mbBookingOfferEntity of
        Just bookingOffer | bookingOffer.discountAmount <= 0 && bookingOffer.payoutAmount > 0 -> do
          mbExisting <- QOfferEntity.findByEntityIdAndEntityType ride.id.getId DOfferEntity.RIDE
          case mbExisting of
            Just existing -> pure $ Just existing
            Nothing -> do
              person <- B.runInReplica $ QP.findById booking.riderId >>= fromMaybeM (PersonDoesNotExist booking.riderId.getId)
              totalFare <- ride.totalFare & fromMaybeM (RideFieldNotPresent "totalFare")
              breakups <- QFareBreakup.findAllByEntityIdAndEntityType ride.id.getId DFareBreakup.RIDE
              let (fareCtx, discountApplicableFareAmountTaxIncl) = SOffer.offerFareCtx booking.fareSettlementType totalFare.amount breakups
                  offerBasePrice = mkPrice (Just totalFare.currency) discountApplicableFareAmountTaxIncl
              offerStatsInput <- SPayment.buildOfferStatsInput person
              mbRideOfferEntity <- SOffer.processRideOffer (Just offerStatsInput) booking person ride offerBasePrice fareCtx Nothing
              let ridePayoutAmount = maybe 0 (.payoutAmount) mbRideOfferEntity
                  cashLedgerCtx =
                    RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
                      RidePaymentFinance.buildRiderFinanceCtx person.merchantId.getId person.merchantOperatingCityId.getId totalFare.currency False person.id.getId ride.id.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
              RidePaymentFinance.createSettledCashbackPayoutLeg cashLedgerCtx ridePayoutAmount
              SOffer.scheduleCashbackPayoutJob booking ride person.id ridePayoutAmount
              pure mbRideOfferEntity
        _ -> pure Nothing

cancellationChargesWaiveOff ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Ride ->
  Flow Common.CancellationChargesWaiveOffRes
cancellationChargesWaiveOff merchantShortId _ reqRideId = do
  merchant <- findMerchantByShortId merchantShortId
  let rideId = cast @Common.Ride @DRide.Ride reqRideId
  ride <- B.runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  unless (merchant.id == booking.merchantId) $
    throwError (RideDoesNotExist rideId.getId)
  (mbAmt, success) <- cancellationChargesWaiveOffCore merchant booking ride
  return $
    Common.CancellationChargesWaiveOffRes
      { rideId = reqRideId,
        waivedOffAmount = mbAmt,
        waivedOffAmountWithCurrency = fmap (\a -> PriceAPIEntity {amount = a, currency = booking.estimatedFare.currency}) mbAmt,
        waivedOffSuccess = success
      }

cancellationChargesWaiveOffCore ::
  DM.Merchant ->
  DTB.Booking ->
  DRide.Ride ->
  Flow (Maybe HighPrecMoney, Bool)
cancellationChargesWaiveOffCore merchant booking ride = do
  case ride.cancellationChargesOnCancel of
    Just _ | ride.cancellationFeeStatus `elem` [Just DRide.CLEARED, Just DRide.WAIVED] -> do
      logInfo $ "CancellationChargesWaiveOff: Cancellation fee already " <> show ride.cancellationFeeStatus <> " for bookingId: " <> booking.id.getId
      pure (Nothing, False)
    Just charges | charges > 0 -> do
      case booking.bppBookingId of
        Just bppBookingId -> do
          logInfo $ "CancellationChargesWaiveOff: Trying to waive off cancellation charges for bookingId: " <> booking.id.getId <> " with amount: " <> show charges
          result <- withTryCatch "customerCancellationDuesWaiveOff" $ CallBPPInternal.customerCancellationDuesWaiveOff merchant.driverOfferApiKey merchant.driverOfferBaseUrl merchant.driverOfferMerchantId bppBookingId.getId ride.bppRideId.getId charges
          case result of
            Right _ -> do
              logInfo $ "CancellationChargesWaiveOff: Successfully waived off cancellation charges for bookingId: " <> booking.id.getId
              QRide.updateCancellationFeeStatus (Just DRide.WAIVED) ride.id
              pure (Just charges, True)
            Left err -> do
              logError $ "CancellationChargesWaiveOff: Failed to waive off cancellation charges for bookingId: " <> booking.id.getId <> " with error: " <> show err
              pure (Nothing, False)
        Nothing -> do
          logInfo $ "CancellationChargesWaiveOff: No bppBookingId found for bookingId: " <> booking.id.getId
          pure (Nothing, False)
    _ -> do
      logInfo $ "CancellationChargesWaiveOff: No non-zero cancellation charges found for bookingId: " <> booking.id.getId
      pure (Nothing, False)

-- After codegen, param order is alphabetical: bapBookingId, bapRideId, bapRideShortId, bapSearchRequestId, bppBookingId, transactionId
getRideFlowDebugBap :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Flow ProviderCommon.BAPSideDebug
getRideFlowDebugBap merchantShortId _opCity mbBapBookingId mbBapRideId mbBapRideShortId mbBapSearchRequestId mbBppBookingId mbTransactionId =
  RideFlowDebug.getBAPFlowDebug merchantShortId mbTransactionId mbBapBookingId mbBppBookingId mbBapSearchRequestId mbBapRideShortId mbBapRideId
