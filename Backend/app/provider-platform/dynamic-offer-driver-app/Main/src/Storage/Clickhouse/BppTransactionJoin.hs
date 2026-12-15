{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Clickhouse.BppTransactionJoin where

import qualified "this" API.Types.ProviderPlatform.Management.Ride as Common
import qualified Data.Aeson as A
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Domain.Types.DriverReferral
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity (..))
import Domain.Types.Person
import Domain.Types.Ride
import qualified Domain.Types.Ride as Ride
import Domain.Types.RideDetails as RideDetails
import Domain.Types.RiderDetails as RiderDetails
import Domain.Types.Trip
import Domain.Types.VehicleVariant
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Common
import Kernel.Types.Id
import qualified Kernel.Types.Time as Time
import Kernel.Utils.Time
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Storage.Queries.RideExtra as QRE
import qualified Text.Read as TR

data BppTransactionJoinT f = BppTransactionJoinT
  { bookingCustomerName :: C f (Maybe Text),
    bookingTripCategory :: C f TripCategory,
    bookingDisplayBookingId :: C f (Maybe Text),
    rideShortId :: C f (ShortId Ride),
    rideCurrency :: C f (Maybe Currency),
    rideCreatedAt :: C f UTCTime,
    riderDetailsCancellationDues :: C f HighPrecMoney,
    riderDetailsCreatedAt :: C f UTCTime,
    riderDetailsCurrency :: C f Currency,
    riderDetailsDisputeChancesUsed :: C f Int,
    riderDetailsFirstRideId :: C f (Maybe Text),
    riderDetailsHasTakenValidRide :: C f Bool,
    riderDetailsHasTakenValidRideAt :: C f (Maybe UTCTime),
    riderDetailsId :: C f (Id RiderDetails),
    riderDetailsBapId :: C f (Maybe Text),
    riderDetailsIsDeviceIdExists :: C f (Maybe Bool),
    riderDetailsIsFlagConfirmed :: C f (Maybe Bool),
    riderDetailsMerchantId :: C f (Id Merchant),
    riderDetailsMobileCountryCode :: C f Text,
    riderDetailsCancellationDuesPaid :: C f HighPrecMoney,
    riderDetailsNoOfTimesCanellationDuesPaid :: C f Int,
    riderDetailsNoOfTimesWaiveOffUsed :: C f Int,
    riderDetailsWaivedOffAmount :: C f HighPrecMoney,
    riderDetailsCancelledRides :: C f Int,
    riderDetailsTotalBookings :: C f Int,
    riderDetailsCompletedRides :: C f Int,
    riderDetailsValidCancellations :: C f Int,
    riderDetailsCancellationDueRides :: C f Int,
    riderDetailsMobileNumberEncrypted :: C f Text,
    riderDetailsMobileNumberHash :: C f DbHash,
    riderDetailsNightSafetyChecks :: C f Bool,
    riderDetailsOtpCode :: C f (Maybe Text),
    riderDetailsPayoutFlagReason :: C f (Maybe PayoutFlagReason),
    riderDetailsReferralCode :: C f (Maybe (Id DriverReferral)),
    riderDetailsReferredAt :: C f (Maybe UTCTime),
    riderDetailsReferredByDriver :: C f (Maybe (Id Person)),
    riderDetailsUpdatedAt :: C f UTCTime,
    rideDetailsCreatedAt :: C f (Maybe UTCTime),
    rideDetailsDefaultServiceTierName :: C f (Maybe Text),
    rideDetailsDriverCountryCode :: C f (Maybe Text),
    rideDetailsDriverName :: C f Text,
    rideDetailsDriverNumberHash :: C f (Maybe DbHash),
    rideDetailsDriverNumberEncrypted :: C f (Maybe Text),
    rideDetailsFleetOwnerId :: C f (Maybe Text),
    rideDetailsRcId :: C f (Maybe Text),
    rideDetailsId :: C f (Id Ride),
    rideDetailsVehicleAge :: C f (Maybe Time.Months),
    rideDetailsVehicleClass :: C f (Maybe Text),
    rideDetailsVehicleColor :: C f (Maybe Text),
    rideDetailsVehicleModel :: C f (Maybe Text),
    rideDetailsVehicleNumber :: C f Text,
    rideDetailsVehicleVariant :: C f (Maybe VehicleVariant),
    bookingProviderId :: C f (Id Merchant),
    bookingMerchantOperatingCityId :: C f (Id MerchantOperatingCity),
    bookingEstimatedFare :: C f (Maybe HighPrecMoney),
    bookingEstimatedDistance :: C f (Maybe Meters),
    rideTravelledDistance :: C f (Maybe HighPrecMeters),
    rideFare :: C f (Maybe HighPrecMoney),
    rideFareAmount :: C f HighPrecMoney,
    rideFleetOwnerId :: C f (Maybe Text),
    rideDriverId :: C f Text,
    rideBookingId :: C f (Maybe Text),
    rideSosId :: C f (Maybe Text),
    rideDriverDeviatedFromRoute :: C f (Maybe Bool),
    rideSafetyAlertTriggered :: C f (Maybe Bool),
    rideStatus :: C f RideStatus,
    rideTripStartTime :: C f (Maybe UTCTime),
    rideTripEndTime :: C f (Maybe UTCTime),
    rideDriverArrivalTime :: C f (Maybe UTCTime),
    ridePayoutRequestId :: C f (Maybe Text),
    bookingPaymentInstrument :: C f (Maybe DMPM.PaymentInstrument),
    bookingPaymentMethodId :: C f (Maybe Text),
    fleetName :: C f (Maybe Text),
    fleetOwnerName :: C f (Maybe Text),
    fleetMobileNumberEncrypted :: C f (Maybe Text),
    fleetMobileNumberHash :: C f (Maybe DbHash),
    vehicleManufacturer :: C f (Maybe Text),
    vehicleModel :: C f (Maybe Text),
    rideTags :: C f (Maybe [Text]),
    bookingIsDashboardRequest :: C f (Maybe Bool)
  }
  deriving (Generic)

deriving instance Show BppTransactionJoin

bppTransactionJoinTTable :: BppTransactionJoinT (FieldModification BppTransactionJoinT)
bppTransactionJoinTTable =
  BppTransactionJoinT
    { bookingCustomerName = "booking_customer_name",
      bookingTripCategory = "booking_trip_category",
      bookingDisplayBookingId = "booking_display_booking_id",
      rideShortId = "ride_short_id",
      rideCurrency = "ride_currency",
      riderDetailsCancellationDues = "rider_details_cancellation_dues",
      riderDetailsCreatedAt = "rider_details_created_at",
      riderDetailsCurrency = "rider_details_currency",
      riderDetailsDisputeChancesUsed = "rider_details_dispute_chances_used",
      riderDetailsFirstRideId = "rider_details_first_ride_id",
      riderDetailsHasTakenValidRide = "rider_details_has_taken_valid_ride",
      riderDetailsHasTakenValidRideAt = "rider_details_has_taken_valid_ride_at",
      riderDetailsId = "rider_details_id",
      riderDetailsBapId = "rider_details_bap_id",
      riderDetailsIsDeviceIdExists = "rider_details_is_device_id_exists",
      riderDetailsIsFlagConfirmed = "rider_details_is_flag_confirmed",
      riderDetailsMerchantId = "rider_details_merchant_id",
      riderDetailsMobileCountryCode = "rider_details_mobile_country_code",
      riderDetailsCancellationDuesPaid = "rider_details_cancellation_dues_paid",
      riderDetailsNoOfTimesCanellationDuesPaid = "rider_details_no_of_times_canellation_dues_paid",
      riderDetailsNoOfTimesWaiveOffUsed = "rider_details_no_of_times_waive_off_used",
      riderDetailsWaivedOffAmount = "rider_details_waived_off_amount",
      riderDetailsCancelledRides = "rider_details_cancelled_rides",
      riderDetailsTotalBookings = "rider_details_total_bookings",
      riderDetailsCompletedRides = "rider_details_completed_rides",
      riderDetailsValidCancellations = "rider_details_valid_cancellations",
      riderDetailsCancellationDueRides = "rider_details_cancellation_due_rides",
      riderDetailsMobileNumberEncrypted = "rider_details_mobile_number_encrypted",
      riderDetailsMobileNumberHash = "rider_details_mobile_number_hash",
      riderDetailsNightSafetyChecks = "rider_details_night_safety_checks",
      riderDetailsOtpCode = "rider_details_otp_code",
      riderDetailsPayoutFlagReason = "rider_details_payout_flag_reason",
      riderDetailsReferralCode = "rider_details_referral_code",
      riderDetailsReferredAt = "rider_details_referred_at",
      riderDetailsReferredByDriver = "rider_details_referred_by_driver",
      riderDetailsUpdatedAt = "rider_details_updated_at",
      rideDetailsCreatedAt = "ride_details_created_at",
      rideDetailsDefaultServiceTierName = "ride_details_default_service_tier_name",
      rideDetailsDriverCountryCode = "ride_details_driver_country_code",
      rideDetailsDriverName = "ride_details_driver_name",
      rideDetailsDriverNumberHash = "ride_details_driver_number_hash",
      rideDetailsDriverNumberEncrypted = "ride_details_driver_number_encrypted",
      rideDetailsFleetOwnerId = "ride_details_fleet_owner_id",
      rideDetailsRcId = "ride_details_rc_id",
      rideDetailsId = "ride_details_id",
      rideDetailsVehicleAge = "ride_details_vehicle_age",
      rideDetailsVehicleClass = "ride_details_vehicle_class",
      rideDetailsVehicleColor = "ride_details_vehicle_color",
      rideDetailsVehicleModel = "ride_details_vehicle_model",
      rideDetailsVehicleNumber = "ride_details_vehicle_number",
      rideDetailsVehicleVariant = "ride_details_vehicle_variant",
      rideCreatedAt = "ride_created_at",
      bookingProviderId = "booking_provider_id",
      bookingMerchantOperatingCityId = "booking_merchant_operating_city_id",
      bookingEstimatedFare = "booking_estimated_fare",
      bookingEstimatedDistance = "booking_estimated_distance",
      rideTravelledDistance = "ride_travelled_distance",
      rideFare = "ride_fare",
      rideFareAmount = "ride_fare_amount",
      rideFleetOwnerId = "ride_fleet_owner_id",
      rideDriverId = "ride_driver_id",
      rideBookingId = "ride_booking_id",
      rideSosId = "ride_sos_id",
      rideDriverDeviatedFromRoute = "ride_driver_deviated_from_route",
      rideSafetyAlertTriggered = "ride_safety_alert_triggered",
      rideTripStartTime = "ride_trip_start_time",
      rideTripEndTime = "ride_trip_end_time",
      rideDriverArrivalTime = "ride_driver_arrival_time",
      rideStatus = "ride_status",
      ridePayoutRequestId = "ride_payout_request_id",
      bookingPaymentInstrument = "booking_payment_instrument",
      bookingPaymentMethodId = "booking_payment_method_id",
      fleetName = "fleet_name",
      fleetOwnerName = "fleet_owner_name",
      fleetMobileNumberEncrypted = "fleet_mobile_number",
      fleetMobileNumberHash = "fleet_mobile_number_hash",
      vehicleManufacturer = "vehicle_manufacturer",
      vehicleModel = "vehicle_model",
      rideTags = "ride_tags",
      bookingIsDashboardRequest = "booking_is_dashboard_request"
    }

type BppTransactionJoin = BppTransactionJoinT Identity

instance ClickhouseValue RideStatus

instance ClickhouseValue Common.BookingStatus

instance ClickhouseValue Common.PaymentMode

instance ClickhouseValue Time.Months

instance ClickhouseValue TripCategory

instance ClickhouseValue DMPM.PaymentInstrument

instance CH.ClickhouseValue PayoutFlagReason

instance ClickhouseValue [Text] where
  fromClickhouseValue (String str) =
    case A.eitherDecodeStrict (TE.encodeUtf8 (Text.pack str)) of
      Right xs -> pure xs
      Left _ -> Except $ TR.readEither str
  fromClickhouseValue _ = fail "Unexpected value for [Text]"

$(TH.mkClickhouseInstances ''BppTransactionJoinT 'SELECT_FINAL_MODIFIER)

findAllRideItems ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Maybe Bool ->
  Merchant ->
  [MerchantOperatingCity] ->
  Int ->
  Int ->
  Maybe Common.BookingStatus ->
  Maybe Common.PaymentMode ->
  Maybe (ShortId Ride) ->
  Maybe (Id Ride) ->
  Maybe DbHash ->
  Maybe DbHash ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  UTCTime ->
  UTCTime ->
  UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe [Text] ->
  Maybe Bool ->
  m [QRE.RideItem]
findAllRideItems _isDashboardRequest merchant opCities limitVal offsetVal mbBookingStatus mbPaymentMode mbRideShortId mbRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbCustomerMobileCountryCode mbDriverMobileCountryCode mbDriverId now from to mbVehicleNo mbFleetOwnerId mbFromAmount mbToAmount mbPaymentMethodIds mbHasSos = do
  bppTransaction <-
    CH.findAll $
      CH.select $
        CH.limit_ limitVal $
          CH.offset_ offsetVal $
            CH.filter_
              ( \bppTransaction ->
                  do
                    bppTransaction.rideCreatedAt >=. from
                    CH.&&. bppTransaction.rideCreatedAt <=. to
                    CH.&&. bppTransaction.bookingProviderId CH.==. merchant.id
                    CH.&&. (bppTransaction.bookingMerchantOperatingCityId `CH.in_` map (.id) opCities)
                    CH.&&. CH.whenJust_ mbRideShortId (\rsid -> bppTransaction.rideShortId CH.==. rsid)
                    CH.&&. CH.whenJust_ mbRideId (\rid -> bppTransaction.rideDetailsId CH.==. rid)
                    CH.&&. CH.whenJust_ mbCustomerPhoneDBHash (\cpdh -> bppTransaction.riderDetailsMobileNumberHash CH.==. cpdh)
                    CH.&&. CH.whenJust_ mbDriverPhoneDBHash (\dpdh -> bppTransaction.rideDetailsDriverNumberHash CH.==. Just dpdh)
                    CH.&&. CH.whenJust_ mbCustomerMobileCountryCode (\ccc -> bppTransaction.riderDetailsMobileCountryCode CH.==. ccc)
                    CH.&&. CH.whenJust_ mbDriverMobileCountryCode (\dcc -> bppTransaction.rideDetailsDriverCountryCode CH.==. Just dcc)
                    CH.&&. CH.whenJust_ mbVehicleNo (\vehicleNo -> bppTransaction.rideDetailsVehicleNumber CH.==. vehicleNo)
                    CH.&&. CH.whenJust_ mbFleetOwnerId (\foid -> bppTransaction.rideFleetOwnerId CH.==. Just foid)
                    CH.&&. CH.whenJust_ mbBookingStatus (`mkBookingStatusCond` bppTransaction)
                    CH.&&. CH.whenJust_ mbFromAmount (\fa -> bppTransaction.rideFareAmount CH.>=. fa)
                    CH.&&. CH.whenJust_ mbToAmount (\ta -> bppTransaction.rideFareAmount CH.<=. ta)
                    CH.&&. CH.whenJust_ mbDriverId (\did -> bppTransaction.rideDriverId CH.==. did)
                    CH.&&. CH.whenJust_ mbPaymentMode (`mkPaymentModeCond` bppTransaction)
                    CH.&&. CH.whenJust_ mbPaymentMethodIds (\ids -> bppTransaction.bookingPaymentMethodId `CH.in_` map Just ids)
                    CH.&&. CH.whenJust_ mbHasSos (\hasSos -> if hasSos then CH.isNotNull bppTransaction.rideSosId else CH.isNull bppTransaction.rideSosId)
              )
              (CH.all_ @CH.APP_SERVICE_CLICKHOUSE bppTransactionJoinTTable)
  return $ fmap mkRideItem bppTransaction
  where
    mkBookingStatus ride
      | ride.rideStatus == Ride.COMPLETED = Common.COMPLETED
      | ride.rideStatus == Ride.NEW && (ride.rideCreatedAt) > subtract6Hrs = Common.UPCOMING
      | ride.rideStatus == Ride.NEW && ride.rideCreatedAt <= subtract6Hrs = Common.UPCOMING_6HRS
      | ride.rideStatus == Ride.INPROGRESS && ride.rideTripStartTime > Just subtract6Hrs = Common.ONGOING
      | ride.rideStatus == Ride.CANCELLED = Common.CANCELLED
      | otherwise = Common.ONGOING_6HRS

    subtract6Hrs = addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now

    mkBookingStatusCond Common.COMPLETED ride = ride.rideStatus CH.==. Ride.COMPLETED
    mkBookingStatusCond Common.UPCOMING ride = ride.rideStatus CH.==. Ride.NEW CH.&&. ride.rideCreatedAt CH.>. subtract6Hrs
    mkBookingStatusCond Common.UPCOMING_6HRS ride = ride.rideStatus CH.==. Ride.NEW CH.&&. ride.rideCreatedAt CH.<=. subtract6Hrs
    mkBookingStatusCond Common.ONGOING ride = ride.rideStatus CH.==. Ride.INPROGRESS CH.&&. ride.rideTripStartTime CH.>. Just subtract6Hrs
    mkBookingStatusCond Common.ONGOING_6HRS ride = ride.rideStatus CH.==. Ride.INPROGRESS CH.&&. ride.rideTripStartTime CH.<=. Just subtract6Hrs
    mkBookingStatusCond Common.CANCELLED ride = ride.rideStatus CH.==. Ride.CANCELLED

    mkPaymentModeCond Common.CASH ride = ride.bookingPaymentInstrument CH.==. Just DMPM.Cash
    mkPaymentModeCond Common.ONLINE ride = CH.not_ (ride.bookingPaymentInstrument CH.==. Just DMPM.Cash) CH.&&. CH.isNotNull ride.bookingPaymentInstrument

    mkRideItem bppTxn =
      QRE.RideItem
        { rideShortId = bppTxn.rideShortId,
          rideCreatedAt = bppTxn.rideCreatedAt,
          merchantOperatingCityId = bppTxn.bookingMerchantOperatingCityId,
          rideDetails =
            RideDetails.RideDetails
              { RideDetails.createdAt = bppTxn.rideDetailsCreatedAt,
                RideDetails.defaultServiceTierName = bppTxn.rideDetailsDefaultServiceTierName,
                RideDetails.driverCountryCode = bppTxn.rideDetailsDriverCountryCode,
                RideDetails.driverName = bppTxn.rideDetailsDriverName,
                RideDetails.driverNumber = EncryptedHashed <$> (Encrypted <$> bppTxn.rideDetailsDriverNumberEncrypted) <*> bppTxn.rideDetailsDriverNumberHash,
                RideDetails.fleetOwnerId = bppTxn.rideDetailsFleetOwnerId,
                RideDetails.rcId = bppTxn.rideDetailsRcId,
                RideDetails.id = bppTxn.rideDetailsId,
                RideDetails.vehicleAge = bppTxn.rideDetailsVehicleAge,
                RideDetails.vehicleClass = bppTxn.rideDetailsVehicleClass,
                RideDetails.vehicleColor = bppTxn.rideDetailsVehicleColor,
                RideDetails.vehicleModel = bppTxn.rideDetailsVehicleModel,
                RideDetails.vehicleNumber = bppTxn.rideDetailsVehicleNumber,
                RideDetails.vehicleVariant = bppTxn.rideDetailsVehicleVariant,
                RideDetails.merchantId = Just merchant.id,
                RideDetails.merchantOperatingCityId = Just bppTxn.bookingMerchantOperatingCityId
              },
          riderDetails =
            RiderDetails.RiderDetails
              { RiderDetails.cancellationDues = bppTxn.riderDetailsCancellationDues,
                RiderDetails.createdAt = bppTxn.riderDetailsCreatedAt,
                RiderDetails.currency = bppTxn.riderDetailsCurrency,
                RiderDetails.disputeChancesUsed = bppTxn.riderDetailsDisputeChancesUsed,
                RiderDetails.firstRideId = bppTxn.riderDetailsFirstRideId,
                RiderDetails.hasTakenValidRide = bppTxn.riderDetailsHasTakenValidRide,
                RiderDetails.hasTakenValidRideAt = bppTxn.riderDetailsHasTakenValidRideAt,
                RiderDetails.id = bppTxn.riderDetailsId,
                RiderDetails.isDeviceIdExists = bppTxn.riderDetailsIsDeviceIdExists,
                RiderDetails.isFlagConfirmed = bppTxn.riderDetailsIsFlagConfirmed,
                RiderDetails.merchantId = bppTxn.riderDetailsMerchantId,
                RiderDetails.mobileCountryCode = bppTxn.riderDetailsMobileCountryCode,
                RiderDetails.mobileNumber = EncryptedHashed (Encrypted bppTxn.riderDetailsMobileNumberEncrypted) bppTxn.riderDetailsMobileNumberHash,
                RiderDetails.nightSafetyChecks = bppTxn.riderDetailsNightSafetyChecks,
                RiderDetails.otpCode = bppTxn.riderDetailsOtpCode,
                RiderDetails.payoutFlagReason = bppTxn.riderDetailsPayoutFlagReason,
                RiderDetails.referralCode = bppTxn.riderDetailsReferralCode,
                RiderDetails.referredAt = bppTxn.riderDetailsReferredAt,
                RiderDetails.referredByDriver = bppTxn.riderDetailsReferredByDriver,
                RiderDetails.updatedAt = bppTxn.riderDetailsUpdatedAt,
                RiderDetails.merchantOperatingCityId = Just bppTxn.bookingMerchantOperatingCityId,
                RiderDetails.cancellationDuesPaid = bppTxn.riderDetailsCancellationDuesPaid,
                RiderDetails.cancellationDuesTaxBreakup = Nothing,
                RiderDetails.cancellationDuesCommission = Nothing,
                RiderDetails.cancellationDuesCommissionTaxBreakup = Nothing,
                RiderDetails.noOfTimesCanellationDuesPaid = bppTxn.riderDetailsNoOfTimesCanellationDuesPaid,
                RiderDetails.noOfTimesWaiveOffUsed = bppTxn.riderDetailsNoOfTimesWaiveOffUsed,
                RiderDetails.waivedOffAmount = bppTxn.riderDetailsWaivedOffAmount,
                RiderDetails.bapId = bppTxn.riderDetailsBapId,
                RiderDetails.cancelledRides = bppTxn.riderDetailsCancelledRides,
                RiderDetails.totalBookings = bppTxn.riderDetailsTotalBookings,
                RiderDetails.completedRides = bppTxn.riderDetailsCompletedRides,
                RiderDetails.validCancellations = bppTxn.riderDetailsValidCancellations,
                RiderDetails.cancellationDueRides = bppTxn.riderDetailsCancellationDueRides,
                RiderDetails.riderFlaggedForDriverIncentives = False,
                RiderDetails.consentToShareMobileNumber = Nothing,
                RiderDetails.customerRating = Nothing,
                RiderDetails.customerTotalRatings = Nothing,
                RiderDetails.customerGender = Nothing
              },
          customerName = bppTxn.bookingCustomerName,
          fareDiff = mkPrice bppTxn.rideCurrency <$> (bppTxn.rideFare - bppTxn.bookingEstimatedFare),
          fare = mkPrice bppTxn.rideCurrency <$> bppTxn.rideFare,
          estimatedFare = mkPrice bppTxn.rideCurrency <$> bppTxn.bookingEstimatedFare,
          estimatedDistance = bppTxn.bookingEstimatedDistance,
          traveledDistance = bppTxn.rideTravelledDistance,
          rideDistanceUnit = Just Meter,
          bookingDistanceUnit = Just Meter,
          paymentInstrument = bppTxn.bookingPaymentInstrument,
          bookingStatus = mkBookingStatus bppTxn,
          tripCategory = bppTxn.bookingTripCategory,
          displayBookingId = bppTxn.bookingDisplayBookingId,
          customerPickupLocation = Nothing,
          customerDropLocation = Nothing,
          payoutRequestId = Id <$> bppTxn.ridePayoutRequestId,
          vehicleServiceTierName = bppTxn.rideDetailsDefaultServiceTierName,
          driverArrivalTime = bppTxn.rideDriverArrivalTime,
          tripStartTime = bppTxn.rideTripStartTime,
          tripEndTime = bppTxn.rideTripEndTime,
          fleetOwnerId = Id <$> bppTxn.rideFleetOwnerId,
          currency = fromMaybe INR bppTxn.rideCurrency,
          fleetName = bppTxn.fleetName,
          fleetOwnerName = bppTxn.fleetOwnerName,
          fleetNumber = EncryptedHashed <$> (Encrypted <$> bppTxn.fleetMobileNumberEncrypted) <*> bppTxn.fleetMobileNumberHash,
          vehicleManufacturer = bppTxn.vehicleManufacturer,
          vehicleModel = bppTxn.vehicleModel,
          rideTags = Yudhishthira.tagsNameValueFromTType bppTxn.rideTags,
          financeInvoiceId = Nothing, -- clickhouse transaction join has no booking invoice linkage
          rideBookingId = Id <$> bppTxn.rideBookingId,
          rideDriverId = Just $ Id bppTxn.rideDriverId,
          rideSosId = Id <$> bppTxn.rideSosId,
          rideDriverDeviatedFromRoute = bppTxn.rideDriverDeviatedFromRoute,
          rideSafetyAlertTriggered = bppTxn.rideSafetyAlertTriggered,
          isDashboardRequest = bppTxn.bookingIsDashboardRequest
        }

findAllRideItemsV2 ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Merchant ->
  [MerchantOperatingCity] ->
  Int ->
  Int ->
  Maybe Ride.RideStatus ->
  Maybe Common.PaymentMode ->
  Maybe (ShortId Ride) ->
  Maybe (Id Ride) ->
  Maybe DbHash ->
  Maybe DbHash ->
  Maybe Text ->
  UTCTime ->
  UTCTime ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  m [QRE.RideItemV2]
findAllRideItemsV2 merchant opCities limitVal offsetVal mbRideStatus mbPaymentMode mbRideShortId mbRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbDriverId from to mbFromAmount mbToAmount mbFleetOwnerId = do
  bppTransaction <-
    CH.findAll $
      CH.select $
        CH.limit_ limitVal $
          CH.offset_ offsetVal $
            CH.filter_
              ( \bppTransaction ->
                  do
                    bppTransaction.rideCreatedAt >=. from
                    CH.&&. bppTransaction.rideCreatedAt <=. to
                    CH.&&. bppTransaction.bookingProviderId CH.==. merchant.id
                    CH.&&. (bppTransaction.bookingMerchantOperatingCityId `CH.in_` map (.id) opCities)
                    CH.&&. CH.whenJust_ mbRideShortId (\rsid -> bppTransaction.rideShortId CH.==. rsid)
                    CH.&&. CH.whenJust_ mbRideId (\rid -> bppTransaction.rideDetailsId CH.==. rid)
                    CH.&&. CH.whenJust_ mbCustomerPhoneDBHash (\cpdh -> bppTransaction.riderDetailsMobileNumberHash CH.==. cpdh)
                    CH.&&. CH.whenJust_ mbDriverPhoneDBHash (\dpdh -> bppTransaction.rideDetailsDriverNumberHash CH.==. Just dpdh)
                    CH.&&. CH.whenJust_ mbRideStatus (\status -> bppTransaction.rideStatus CH.==. status)
                    CH.&&. CH.whenJust_ mbFromAmount (\fa -> bppTransaction.rideFareAmount CH.>=. fa)
                    CH.&&. CH.whenJust_ mbToAmount (\ta -> bppTransaction.rideFareAmount CH.<=. ta)
                    CH.&&. CH.whenJust_ mbDriverId (\did -> bppTransaction.rideDriverId CH.==. did)
                    CH.&&. CH.whenJust_ mbFleetOwnerId (\foid -> bppTransaction.rideFleetOwnerId CH.==. Just foid)
                    CH.&&. CH.whenJust_ mbPaymentMode (`mkPaymentModeCond` bppTransaction)
              )
              (CH.all_ @CH.APP_SERVICE_CLICKHOUSE bppTransactionJoinTTable)
  return $ fmap mkRideItemV2 bppTransaction
  where
    mkPaymentModeCond Common.CASH ride = ride.bookingPaymentInstrument CH.==. Just DMPM.Cash
    mkPaymentModeCond Common.ONLINE ride = CH.not_ (ride.bookingPaymentInstrument CH.==. Just DMPM.Cash) CH.&&. CH.isNotNull ride.bookingPaymentInstrument

    mkRideItemV2 bppTxn =
      QRE.RideItemV2
        { rideShortId = bppTxn.rideShortId,
          rideCreatedAt = bppTxn.rideCreatedAt,
          rideId = bppTxn.rideDetailsId,
          driverName = bppTxn.rideDetailsDriverName,
          driverPhoneNo = EncryptedHashed <$> (Encrypted <$> bppTxn.rideDetailsDriverNumberEncrypted) <*> bppTxn.rideDetailsDriverNumberHash,
          rideStatus = bppTxn.rideStatus
        }
