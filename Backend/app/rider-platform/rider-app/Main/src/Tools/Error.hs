{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Error (module Tools.Error, SearchCancelErrors (..)) where

import qualified Data.Text as T
import EulerHS.Prelude
import Kernel.External.Types (Language)
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Error as Tools.Error
import Kernel.Types.Error.BaseError.HTTPError
import Kernel.Types.Error.BaseError.HTTPError.FromResponse
import Network.HTTP.Types (Status (statusCode))
import Servant.Client (ResponseF (responseStatusCode))

data CustomerError = PersonMobileAlreadyExists Text | DeviceTokenNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CustomerError

instance IsBaseError CustomerError where
  toMessage (PersonMobileAlreadyExists phoneNo) = Just $ "Mobile number " <> phoneNo <> " already exists with another user."
  toMessage DeviceTokenNotFound = Just "Device Token does not exist."

instance IsHTTPError CustomerError where
  toErrorCode = \case
    PersonMobileAlreadyExists _ -> "PERSON_MOBILE_ALREADY_EXISTS"
    DeviceTokenNotFound -> "DEVICE_TOKEN_NOT_FOUND"
  toHttpCode = \case
    PersonMobileAlreadyExists _ -> E400
    DeviceTokenNotFound -> E400

instance IsAPIError CustomerError

newtype DeletedPersonError = PersonHasPendingDues HighPrecMoney
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DeletedPersonError

instance IsBaseError DeletedPersonError where
  toMessage (PersonHasPendingDues dueAmount) = Just $ "Cannot delete account with pending dues: " <> show dueAmount

instance IsHTTPError DeletedPersonError where
  toErrorCode (PersonHasPendingDues _) = "PERSON_HAS_PENDING_DUES"
  toHttpCode (PersonHasPendingDues _) = E402

instance IsAPIError DeletedPersonError

data RatingError
  = InvalidRatingValue
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RatingError

instance IsBaseError RatingError

instance IsHTTPError RatingError where
  toErrorCode InvalidRatingValue = "INVALID_RATING_VALUE"
  toHttpCode InvalidRatingValue = E400

instance IsAPIError RatingError

data RideFeedbackError
  = RideFeedbackAccessDenied Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RideFeedbackError

instance IsBaseError RideFeedbackError where
  toMessage = \case
    RideFeedbackAccessDenied bookingId -> Just $ "Booking " <> bookingId <> " does not belong to this person."

instance IsHTTPError RideFeedbackError where
  toErrorCode = \case
    RideFeedbackAccessDenied _ -> "RIDE_FEEDBACK_ACCESS_DENIED"
  toHttpCode = \case
    RideFeedbackAccessDenied _ -> E403

instance IsAPIError RideFeedbackError

-- | Carries the text the rider sees, already in their language.
data StopChangeError
  = StopAlreadyReached Text
  | StopTooClose Text
  | StopNotPending Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''StopChangeError

instance IsBaseError StopChangeError where
  toMessage = \case
    StopAlreadyReached message -> Just message
    StopTooClose message -> Just message
    StopNotPending message -> Just message

instance IsHTTPError StopChangeError where
  toErrorCode = \case
    StopAlreadyReached _ -> "STOP_ALREADY_REACHED"
    StopTooClose _ -> "STOP_TOO_CLOSE"
    StopNotPending _ -> "STOP_NOT_PENDING"
  toHttpCode = \case
    StopAlreadyReached _ -> E400
    StopTooClose _ -> E400
    StopNotPending _ -> E400

instance IsAPIError StopChangeError

data EstimateError = EstimateDoesNotExist Text | EstimateStatusDoesNotExist Text | EstimateCancelled Text | EstimateNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''EstimateError

instance IsBaseError EstimateError where
  toMessage (EstimateDoesNotExist estimateId) = Just $ "No estimate matches passed data \"" <> show estimateId <> "\" not exist. "
  toMessage (EstimateStatusDoesNotExist estimateId) = Just $ "Estimate status not found with estimate id : \"" <> show estimateId
  toMessage (EstimateCancelled estimateId) = Just $ "Estimate for the estimate id : \"" <> show estimateId <> "\" has been cancelled. "
  toMessage EstimateNotFound = Just "Estimate not found. "

instance IsHTTPError EstimateError where
  toErrorCode = \case
    EstimateNotFound -> "ESTIMATE_NOT_FOUND"
    EstimateDoesNotExist _ -> "ESTIMATE_DOES_NOT_EXIST"
    EstimateCancelled _ -> "ESTIMATE_CANCELLED"
    EstimateStatusDoesNotExist _ -> "ESTIMATE_STATUS_DOES_NOT_EXIST"
  toHttpCode = \case
    EstimateNotFound -> E400
    EstimateDoesNotExist _ -> E400
    EstimateCancelled _ -> E403
    EstimateStatusDoesNotExist _ -> E400

instance IsAPIError EstimateError

data TrackUrlError
  = InvalidRideRequest
  | TrackingUrlFailed
  | BPPServerUnavailable
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TrackUrlError

instance FromResponse TrackUrlError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just InvalidRideRequest
    503 -> Just BPPServerUnavailable
    _ -> Just TrackingUrlFailed

instance IsBaseError TrackUrlError where
  toMessage = \case
    InvalidRideRequest -> Just "Tracking not available for provided ride."
    TrackingUrlFailed -> Just "Can't call tracking url"
    BPPServerUnavailable -> Just "BPP server is not available to fetch the driver location"

instance IsHTTPError TrackUrlError where
  toErrorCode = \case
    InvalidRideRequest -> "INVALID_RIDE_REQUEST"
    TrackingUrlFailed -> "TRACKING_URL_FAILED"
    BPPServerUnavailable -> "BPP_SERVER_UNAVAILABLE"

  toHttpCode = \case
    InvalidRideRequest -> E412
    TrackingUrlFailed -> E500
    BPPServerUnavailable -> E503

instance IsAPIError TrackUrlError

-- TODO move to lib
data MerchantPaymentMethodError
  = MerchantPaymentMethodNotFound Text
  | MerchantPaymentMethodDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MerchantPaymentMethodError

instance IsBaseError MerchantPaymentMethodError where
  toMessage = \case
    MerchantPaymentMethodNotFound merchantPaymentMethodId -> Just $ "Merchant payment method with id \"" <> show merchantPaymentMethodId <> "\" not found."
    MerchantPaymentMethodDoesNotExist merchantPaymentMethodId -> Just $ "No merchant payment method matches passed data \"<>" <> show merchantPaymentMethodId <> "\"."

instance IsHTTPError MerchantPaymentMethodError where
  toErrorCode = \case
    MerchantPaymentMethodNotFound _ -> "MERCHANT_PAYMENT_METHOD_NOT_FOUND"
    MerchantPaymentMethodDoesNotExist _ -> "MERCHANT_PAYMENT_METHOD_DOES_NOT_EXIST"
  toHttpCode = \case
    MerchantPaymentMethodNotFound _ -> E500
    MerchantPaymentMethodDoesNotExist _ -> E400

instance IsAPIError MerchantPaymentMethodError

newtype PersonStatsError
  = PersonStatsNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PersonStatsError

instance IsBaseError PersonStatsError where
  toMessage = \case
    PersonStatsNotFound personId -> Just $ "Person stats with personId \"" <> show personId <> "\" not found."

instance IsHTTPError PersonStatsError where
  toErrorCode = \case
    PersonStatsNotFound _ -> "PERSON_STATS_NOT_FOUND"
  toHttpCode = \case
    PersonStatsNotFound _ -> E500

instance IsAPIError PersonStatsError

data MediaFileError
  = FileSizeExceededError Text
  | FileDoNotExist Text
  | FileFormatNotSupported Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MediaFileError

instance IsHTTPError MediaFileError where
  toErrorCode = \case
    FileSizeExceededError _ -> "FILE_SIZE_EXCEEDED"
    FileDoNotExist _ -> "FILE_DO_NOT_EXIST"
    FileFormatNotSupported _ -> "FILE_FORMAT_NOT_SUPPORTED"
  toHttpCode = \case
    FileSizeExceededError _ -> E413
    FileDoNotExist _ -> E400
    FileFormatNotSupported _ -> E415

instance IsAPIError MediaFileError

instance IsBaseError MediaFileError where
  toMessage = \case
    FileSizeExceededError fileSize -> Just $ "Filesize is " <> fileSize <> " Bytes, which is more than the allowed 10MB limit."
    FileDoNotExist fileId -> Just $ "MediaFile with fileId \"" <> show fileId <> "\" do not exist."
    FileFormatNotSupported fileFormat -> Just $ "MediaFile with fileFormat \"" <> show fileFormat <> "\" not supported."

newtype DisabilityError
  = DisabilityDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DisabilityError

instance IsBaseError DisabilityError where
  toMessage = \case
    DisabilityDoesNotExist personId -> Just $ "Disability with disabilityId \"" <> show personId <> "\"not found. "

instance IsHTTPError DisabilityError where
  toErrorCode = \case
    DisabilityDoesNotExist _ -> "DISABILITY_DOES_NOT_EXIST"
  toHttpCode = \case
    DisabilityDoesNotExist _ -> E400

instance IsAPIError DisabilityError

data AadhaarError
  = AadhaarAlreadyVerified
  | TransactionIdNotFound
  | AadhaarAlreadyLinked
  | AadhaarDataAlreadyPresent
  | GenerateAadhaarOtpExceedLimit Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AadhaarError

instance IsBaseError AadhaarError where
  toMessage AadhaarAlreadyVerified = Just " aadhaar is already verified."
  toMessage TransactionIdNotFound = Just " transaction id not found for this verification"
  toMessage AadhaarAlreadyLinked = Just "aadhaar number is already linked"
  toMessage AadhaarDataAlreadyPresent = Just "aadhaar data is already present for this person"
  toMessage (GenerateAadhaarOtpExceedLimit id_) = Just $ "Generate Aadhaar otp  try limit exceeded for person \"" <> id_ <> "\"."

instance IsHTTPError AadhaarError where
  toErrorCode = \case
    AadhaarAlreadyVerified -> "AADHAAR_ALREADY_VERIFIED"
    TransactionIdNotFound -> "TRANSACTION_ID_NOT_FOUND"
    AadhaarAlreadyLinked -> "AADHAAR_ALREADY_LINKED"
    AadhaarDataAlreadyPresent -> "AADHAAR_DATA_ALREADY_PRESENT"
    GenerateAadhaarOtpExceedLimit _ -> "GENERATE_AADHAAR_OTP_EXCEED_LIMIT"
  toHttpCode = \case
    AadhaarAlreadyVerified -> E400
    TransactionIdNotFound -> E400
    AadhaarAlreadyLinked -> E400
    AadhaarDataAlreadyPresent -> E400
    GenerateAadhaarOtpExceedLimit _ -> E429

instance IsAPIError AadhaarError

data TicketBookingError
  = TicketServiceNotFound Text
  | TicketBookingNotFound Text
  | TicketBookingServiceNotFound Text
  | TicketPlaceNotFound Text
  | BusinessHourNotFound Text
  | SeatsNotFound [Text]
  | ServiceCategoryNotFound Text
  | TicketSeatManagementNotFound Text Text
  | PeopleCategoryNotFound Text
  | TicketBookingNotConfirmed Text
  | TicketBookingServiceNotConfirmed Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TicketBookingError

instance IsBaseError TicketBookingError where
  toMessage (TicketServiceNotFound serviceId) = Just $ "Ticker service not found: " <> show serviceId
  toMessage (TicketBookingNotFound bookingId) = Just $ "Ticket booking not found: " <> show bookingId
  toMessage (TicketBookingServiceNotFound bookingServiceId) = Just $ "Ticket booking service not found: " <> show bookingServiceId
  toMessage (TicketBookingNotConfirmed bookingId) = Just $ "Ticket booking not confirmed: " <> show bookingId
  toMessage (TicketBookingServiceNotConfirmed bookingServiceId) = Just $ "Ticket booking service not confirmed: " <> show bookingServiceId
  toMessage (TicketPlaceNotFound placeId) = Just $ "Ticket place not found: " <> show placeId
  toMessage (BusinessHourNotFound businessHourId) = Just $ "Business hour not found: " <> show businessHourId
  toMessage (SeatsNotFound s) = Just $ "Selected seats: " <> show s <> " not found."
  toMessage (ServiceCategoryNotFound sCategoryId) = Just $ "Service category not found: " <> show sCategoryId
  toMessage (TicketSeatManagementNotFound seatMId curDate) = Just $ "Seat management details not found for seat management id: " <> show seatMId <> " and date: " <> show curDate
  toMessage (PeopleCategoryNotFound pCatId) = Just $ "People category not found: " <> show pCatId

instance IsHTTPError TicketBookingError where
  toErrorCode = \case
    TicketServiceNotFound _ -> "TICKET_SERVICE_NOT_FOUND"
    TicketBookingNotFound _ -> "TICKET_BOOKING_NOT_FOUND"
    TicketBookingNotConfirmed _ -> "TICKET_BOOKING_NOT_CONFIRMED"
    TicketBookingServiceNotFound _ -> "TICKET_BOOKING_SERVICE_NOT_FOUND"
    TicketBookingServiceNotConfirmed _ -> "TICKET_BOOKING_SERVICE_NOT_CONFIRMED"
    TicketPlaceNotFound _ -> "TICKET_PLACE_NOT_FOUND"
    BusinessHourNotFound _ -> "BUSINESS_HOUR_NOT_FOUND"
    ServiceCategoryNotFound _ -> "SERVICE_CATEGORY_NOT_FOUND"
    TicketSeatManagementNotFound _ _ -> "TICKET_SEAT_MANAGEMENT_NOT_FOUND"
    PeopleCategoryNotFound _ -> "PEOPLE_CATEGORY_NOT_FOUND"
    SeatsNotFound _ -> "SEATS_NOT_FOUND"
  toHttpCode = \case
    TicketServiceNotFound _ -> E500
    TicketBookingNotFound _ -> E500
    TicketBookingServiceNotFound _ -> E400
    TicketBookingNotConfirmed _ -> E400
    TicketBookingServiceNotConfirmed _ -> E400
    TicketPlaceNotFound _ -> E500
    BusinessHourNotFound _ -> E500
    ServiceCategoryNotFound _ -> E500
    TicketSeatManagementNotFound _ _ -> E500
    PeopleCategoryNotFound _ -> E500
    SeatsNotFound _ -> E400

instance IsAPIError TicketBookingError

-- | Why the booking webhook of a parking vendor was refused. The vendor reads the code to tell a rider it must refund from one whose event
-- it can fix and send again, so a code is never renamed once the vendor has it.
data ParkingVendorProblem
  = BadBody
  | BadCurrency
  | BadAmount
  | BadTime
  | NoVehicleNumber
  | NoVehicleType
  | UnknownZone
  | ZoneNotOfVendor
  | UnknownCity
  | UnknownUser
  | UserNotOfMerchant
  | UnknownVehicleTypeForZone
  | UnknownParentBooking
  | ParentInOtherZone
  | VehicleTypeNotOfParent
  deriving (Eq, Show)

data ParkingVendorWebhookError
  = ParkingVendorRejected ParkingVendorProblem Text
  | ParkingVendorIpNotAllowed
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ParkingVendorWebhookError

instance IsBaseError ParkingVendorWebhookError where
  toMessage = \case
    ParkingVendorRejected _ message -> Just message
    ParkingVendorIpNotAllowed -> Just "This address is not allowed to call the webhook"

instance IsHTTPError ParkingVendorWebhookError where
  toErrorCode = \case
    ParkingVendorRejected problem _ -> case problem of
      BadBody -> "BAD_BODY"
      BadCurrency -> "BAD_CURRENCY"
      BadAmount -> "BAD_AMOUNT"
      BadTime -> "BAD_TIME"
      NoVehicleNumber -> "NO_VEHICLE_NUMBER"
      NoVehicleType -> "NO_VEHICLE_TYPE"
      UnknownZone -> "UNKNOWN_ZONE"
      ZoneNotOfVendor -> "ZONE_NOT_OF_VENDOR"
      UnknownCity -> "UNKNOWN_CITY"
      UnknownUser -> "UNKNOWN_USER"
      UserNotOfMerchant -> "USER_NOT_OF_MERCHANT"
      UnknownVehicleTypeForZone -> "UNKNOWN_VEHICLE_TYPE"
      UnknownParentBooking -> "UNKNOWN_PARENT_BOOKING"
      ParentInOtherZone -> "PARENT_IN_OTHER_ZONE"
      VehicleTypeNotOfParent -> "VEHICLE_TYPE_NOT_OF_PARENT"
    ParkingVendorIpNotAllowed -> "IP_NOT_ALLOWED"
  toHttpCode = \case
    ParkingVendorRejected _ _ -> E400
    ParkingVendorIpNotAllowed -> E403

instance IsAPIError ParkingVendorWebhookError

data PassError
  = PassNotFound Text
  | PassCategoryNotFound Text
  | PassTypeNotFound Text
  | PurchasedPassNotFound Text
  | PurchasedPassPaymentNotFound Text
  | PassDetailsNotFound Text
  | PassOrganizationNotFound Text
  | PassNotEnabled Text
  | PassActivationNotReady Text Text -- passId, reason
  | PassActivationOverlap Text -- passId
  | PassNoBusesNearby Text -- passId
  | PassInvalidVehicle Text Text -- passId, vehicleNumber
  | PassVerificationFailed Text Text -- passId, reason
  | PassAlreadyInProgress Text -- passId
  | PassOverlappingFRFSBooking Text -- purchasedPassPaymentId
  | PassNotActiveForTripDate Text Text -- purchasedPassPaymentId, reason
  | PassRequestedVehicleOnOppositeRoute Text
  | PassInvalidVehicleNumber Text
  | PassUnserviceableBetweenRequestedStops Text Text
  | PassRoundTripUnserviceable Text Text -- outbound sourceStopName, destinationStopName
  | PassUnserviceableOnServiceTier Text
  | PassRecentTicketExists Int
  | CompanyNotOnboarded Text -- work-email domain with no corporate pass organisation
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PassError

instance IsBaseError PassError where
  toMessage (PassNotFound passId) = Just $ "Pass not found: " <> show passId
  toMessage (PassCategoryNotFound categoryId) = Just $ "Pass category not found: " <> show categoryId
  toMessage (PassTypeNotFound typeId) = Just $ "Pass type not found: " <> show typeId
  toMessage (PurchasedPassNotFound purchasedPassId) = Just $ "Purchased pass not found: " <> show purchasedPassId
  toMessage (PurchasedPassPaymentNotFound purchasedPassPaymentId) = Just $ "Purchased pass payment not found: " <> show purchasedPassPaymentId
  toMessage (PassDetailsNotFound passDetailId) = Just $ "Pass details not found for the (PersonId | PassDetailId) : id" <> show passDetailId
  toMessage (PassOrganizationNotFound organizationId) = Just $ "Pass organization not found: " <> show organizationId
  toMessage (PassNotEnabled passId) = Just $ "Pass is not enabled: " <> show passId
  toMessage (PassActivationNotReady _passId reason) = Just reason
  toMessage (PassActivationOverlap _passId) = Just "Cannot activate pass: date range overlaps with another active or prebooked pass"
  toMessage (PassNoBusesNearby _passId) = Just "No nearby buses found for auto activation. Please try again when closer to a bus stop."
  toMessage (PassInvalidVehicle _passId vehicleNumber) = Just $ "Entered Bus OTP: " <> vehicleNumber <> " is invalid. Please check again."
  toMessage (PassVerificationFailed _passId reason) = Just reason
  toMessage (PassAlreadyInProgress _passId) = Just "Pass purchase already in progress, please try again."
  toMessage (PassOverlappingFRFSBooking _paymentId) = Just "You already have a ticket booked with this pass for this time period."
  toMessage (PassNotActiveForTripDate _paymentId reason) = Just reason
  toMessage (PassRequestedVehicleOnOppositeRoute vehicleNumber) = Just $ "Bus " <> vehicleNumber <> " is running in the opposite direction of your trip."
  toMessage (PassInvalidVehicleNumber vehicleNumber) = Just $ "Bus number " <> vehicleNumber <> " is invalid. Please check again."
  toMessage (PassUnserviceableBetweenRequestedStops sourceStopCode destinationStopCode) = Just $ "This pass cannot be used between " <> sourceStopCode <> " and " <> destinationStopCode
  toMessage (PassRoundTripUnserviceable sourceStopCode destinationStopCode) = Just $ "This pass works from " <> sourceStopCode <> " to " <> destinationStopCode <> ", but not the return leg (" <> destinationStopCode <> " to " <> sourceStopCode <> ")"
  toMessage (PassUnserviceableOnServiceTier serviceTier) = Just $ "This pass cannot be used on " <> serviceTier <> " buses"
  toMessage (PassRecentTicketExists windowSeconds) = Just $ "You already booked a ticket with this pass in the last " <> show (max 1 (windowSeconds `div` 60)) <> " minute(s)."
  toMessage (CompanyNotOnboarded domain) = Just $ "Your company (" <> domain <> ") is not onboarded for the corporate shuttle yet"

instance IsHTTPError PassError where
  toErrorCode = \case
    PassNotFound _ -> "PASS_NOT_FOUND"
    PassCategoryNotFound _ -> "PASS_CATEGORY_NOT_FOUND"
    PassTypeNotFound _ -> "PASS_TYPE_NOT_FOUND"
    PurchasedPassNotFound _ -> "PURCHASED_PASS_NOT_FOUND"
    PurchasedPassPaymentNotFound _ -> "PURCHASED_PASS_PAYMENT_NOT_FOUND"
    PassDetailsNotFound _ -> "PASS_DETAILS_NOT_FOUND"
    PassOrganizationNotFound _ -> "PASS_ORGANIZATION_NOT_FOUND"
    PassNotEnabled _ -> "PASS_NOT_ENABLED"
    PassActivationNotReady _ _ -> "PASS_ACTIVATION_NOT_READY"
    PassActivationOverlap _ -> "PASS_ACTIVATION_OVERLAP"
    PassNoBusesNearby _ -> "PASS_NO_BUSES_NEARBY"
    PassInvalidVehicle _ _ -> "PASS_INVALID_VEHICLE"
    PassVerificationFailed _ _ -> "PASS_VERIFICATION_FAILED"
    PassAlreadyInProgress _ -> "PASS_ALREADY_IN_PROGRESS"
    PassOverlappingFRFSBooking _ -> "PASS_OVERLAPPING_FRFS_BOOKING"
    PassNotActiveForTripDate _ _ -> "PASS_NOT_ACTIVE_FOR_TRIP_DATE"
    PassRequestedVehicleOnOppositeRoute _ -> "REQUESTED_VEHICLE_ON_OPPOSITE_ROUTE"
    PassInvalidVehicleNumber _ -> "INVALID_VEHICLE_NUMBER"
    PassUnserviceableBetweenRequestedStops _ _ -> "PASS_UNSERVICEABLE_BETWEEN_REQUESTED_STOPS"
    PassRoundTripUnserviceable _ _ -> "PASS_ROUND_TRIP_UNSERVICEABLE"
    PassUnserviceableOnServiceTier _ -> "PASS_UNSERVICEABLE_ON_SERVICE_TIER"
    PassRecentTicketExists _ -> "PASS_RECENT_TICKET_EXISTS"
    CompanyNotOnboarded _ -> "COMPANY_NOT_ONBOARDED"
  toHttpCode = \case
    PassNotFound _ -> E500
    PassCategoryNotFound _ -> E500
    PassTypeNotFound _ -> E500
    PurchasedPassNotFound _ -> E500
    PurchasedPassPaymentNotFound _ -> E500
    PassDetailsNotFound _ -> E500
    PassOrganizationNotFound _ -> E500
    PassNotEnabled _ -> E400
    PassActivationNotReady _ _ -> E400
    PassActivationOverlap _ -> E409
    PassNoBusesNearby _ -> E400
    PassInvalidVehicle _ _ -> E400
    PassVerificationFailed _ _ -> E400
    PassAlreadyInProgress _ -> E409
    PassOverlappingFRFSBooking _ -> E400
    PassNotActiveForTripDate _ _ -> E400
    PassRequestedVehicleOnOppositeRoute _ -> E400
    PassInvalidVehicleNumber _ -> E400
    PassUnserviceableBetweenRequestedStops _ _ -> E400
    PassRoundTripUnserviceable _ _ -> E400
    PassUnserviceableOnServiceTier _ -> E400
    PassRecentTicketExists _ -> E400
    CompanyNotOnboarded _ -> E400

instance IsAPIError PassError

data RiderError
  = RiderConfigNotFound Text
  | RiderConfigDoesNotExist Text
  | RiderConfigFieldIsEmpty Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RiderError

instance IsBaseError RiderError where
  toMessage (RiderConfigNotFound merchantOperatingCityId) = Just $ "Rider with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" not found."
  toMessage (RiderConfigDoesNotExist merchantOperatingCityId) = Just $ "Rider with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" does not exist."
  toMessage (RiderConfigFieldIsEmpty field merchantOperatingCityId) = Just $ "RiderConfig with merchantOperatingCityId \"" <> merchantOperatingCityId <> "\" , field \"" <> field <> "\" is empty."

instance IsHTTPError RiderError where
  toErrorCode = \case
    RiderConfigNotFound _ -> "RIDER_CONFIG_NOT_FOUND"
    RiderConfigDoesNotExist _ -> "RIDER_CONFIG_NOT_EXISTS"
    RiderConfigFieldIsEmpty _ _ -> "RIDER_CONFIG_FIELD_IS_EMPTY"
  toHttpCode = \case
    RiderConfigNotFound _ -> E500
    RiderConfigDoesNotExist _ -> E400
    RiderConfigFieldIsEmpty _ _ -> E400

instance IsAPIError RiderError

data LocationMappingError
  = FromLocationMappingNotFound Text
  | FromLocationNotFound Text
  | StopsLocationMappingNotFound Text
  | StopsLocationNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''LocationMappingError

instance IsBaseError LocationMappingError where
  toMessage = \case
    FromLocationMappingNotFound id_ -> Just $ "From location mapping not found for entity id: " <> id_ <> "."
    FromLocationNotFound id_ -> Just $ "From location not found for locationId: " <> id_ <> "."
    StopsLocationMappingNotFound id_ -> Just $ "Stops location mapping not found for entity id: " <> id_ <> "."
    StopsLocationNotFound id_ -> Just $ "Stops location not found for locationId: " <> id_ <> "."

instance IsHTTPError LocationMappingError where
  toErrorCode = \case
    FromLocationMappingNotFound _ -> "FROM_LOCATION_MAPPING_NOT_FOUND"
    FromLocationNotFound _ -> "FROM_LOCATION_NOT_FOUND"
    StopsLocationMappingNotFound _ -> "STOPS_LOCATION_MAPPING_NOT_FOUND"
    StopsLocationNotFound _ -> "STOPS_LOCATION_NOT_FOUND"

  toHttpCode _ = E500

instance IsAPIError LocationMappingError

newtype BecknSchemaError
  = InvalidBecknSchema Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''BecknSchemaError

instance IsBaseError BecknSchemaError where
  toMessage (InvalidBecknSchema msg) = Just $ "Invalid Beckn Schema:-" <> msg

instance IsHTTPError BecknSchemaError where
  toErrorCode (InvalidBecknSchema _) = "INVALID_BECKN_SCHEMA"
  toHttpCode (InvalidBecknSchema _) = E400

instance IsAPIError BecknSchemaError

newtype APIKeyError
  = InvalidAPIKey Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''APIKeyError

instance IsBaseError APIKeyError where
  toMessage = \case
    InvalidAPIKey "" -> Just "Invalid API Key"
    InvalidAPIKey msg -> Just $ "Invalid API Key:-" <> msg

instance IsHTTPError APIKeyError where
  toErrorCode = \case
    InvalidAPIKey _ -> "INVALID_API_KEY"

  toHttpCode = \case
    InvalidAPIKey _ -> E401

instance IsAPIError APIKeyError

data PartnerOrgConfigError
  = PartnerOrgConfigNotFound Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PartnerOrgConfigError

instance IsBaseError PartnerOrgConfigError where
  toMessage = \case
    PartnerOrgConfigNotFound partnerOrgId cfgType -> Just $ "PartnerOrg Config with partnerOrgId:" +|| partnerOrgId ||+ " and configType:" +|| cfgType ||+ " not found."

instance IsHTTPError PartnerOrgConfigError where
  toErrorCode = \case
    PartnerOrgConfigNotFound _ _ -> "PARTNER_ORG_CONFIG_NOT_FOUND"

  toHttpCode = \case
    PartnerOrgConfigNotFound _ _ -> E500

instance IsAPIError PartnerOrgConfigError

-- | Request errors of the partner offer enrollment API. Errors of a single rider are
-- reported inside the 200 response instead.
data PartnerEnrollmentError
  = PartnerEnrollmentDisabled
  | PartnerCityNotAllowed Text
  | PartnerOfferNotAllowed Text
  | PartnerAutoApplyNotAllowed
  | PartnerCityNotServed Text
  | PartnerOfferNotFound Text
  | PartnerOfferNotActive Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PartnerEnrollmentError

instance IsBaseError PartnerEnrollmentError where
  toMessage = \case
    PartnerEnrollmentDisabled -> Just "Offer enrollment is not enabled for this partner."
    PartnerCityNotAllowed city -> Just $ "City " <> city <> " is not enabled for this partner."
    PartnerOfferNotAllowed offerCode -> Just $ "Offer code " <> offerCode <> " is not enabled for this partner."
    PartnerAutoApplyNotAllowed -> Just "Auto apply is not enabled for this partner."
    PartnerCityNotServed city -> Just $ "City " <> city <> " is not served."
    PartnerOfferNotFound offerCode -> Just $ "No offer with code " <> offerCode <> " in this city."
    PartnerOfferNotActive offerCode -> Just $ "Offer " <> offerCode <> " is not active."

instance IsHTTPError PartnerEnrollmentError where
  toErrorCode = \case
    PartnerEnrollmentDisabled -> "PARTNER_ENROLLMENT_DISABLED"
    PartnerCityNotAllowed _ -> "PARTNER_CITY_NOT_ALLOWED"
    PartnerOfferNotAllowed _ -> "PARTNER_OFFER_NOT_ALLOWED"
    PartnerAutoApplyNotAllowed -> "PARTNER_AUTO_APPLY_NOT_ALLOWED"
    PartnerCityNotServed _ -> "PARTNER_CITY_NOT_SERVED"
    PartnerOfferNotFound _ -> "PARTNER_OFFER_NOT_FOUND"
    PartnerOfferNotActive _ -> "PARTNER_OFFER_NOT_ACTIVE"

  toHttpCode = \case
    PartnerEnrollmentDisabled -> E403
    PartnerCityNotAllowed _ -> E403
    PartnerOfferNotAllowed _ -> E403
    PartnerAutoApplyNotAllowed -> E403
    PartnerCityNotServed _ -> E404
    PartnerOfferNotFound _ -> E404
    PartnerOfferNotActive _ -> E422

instance IsAPIError PartnerEnrollmentError

data RouteError
  = RouteNotFound Text
  | RouteDoesNotExist Text
  | RouteFareNotFound Text Text Text
  | RouteMappingNotFound Text
  | RouteMappingDoesNotExist Text Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RouteError

instance IsBaseError RouteError where
  toMessage = \case
    RouteNotFound msg -> Just $ "Route Not Found:-" <> msg
    RouteDoesNotExist msg -> Just $ "Route Does Not Exist:-" <> msg
    RouteMappingNotFound msg -> Just $ "Route Mapping Not Found:-" <> msg
    RouteMappingDoesNotExist routeCode startStop integratedBppConfigId -> Just $ "Route Mapping Does Not Exist:-" <> routeCode <> ", " <> startStop <> ", " <> integratedBppConfigId
    RouteFareNotFound routeCode startStop endStop -> Just $ "Route Fare Not Found:-" <> routeCode <> ", " <> startStop <> ", " <> endStop

instance IsHTTPError RouteError where
  toErrorCode = \case
    RouteNotFound _ -> "ROUTE_NOT_FOUND"
    RouteDoesNotExist _ -> "ROUTE_DOES_NOT_EXIST"
    RouteMappingNotFound _ -> "ROUTE_MAPPING_NOT_FOUND"
    RouteMappingDoesNotExist _ _ _ -> "ROUTE_MAPPING_DOES_NOT_EXIST"
    RouteFareNotFound _ _ _ -> "ROUTE_FARE_NOT_FOUND"

  toHttpCode = \case
    RouteNotFound _ -> E404
    RouteDoesNotExist _ -> E400
    RouteFareNotFound _ _ _ -> E500
    RouteMappingDoesNotExist _ _ _ -> E500
    RouteMappingNotFound _ -> E500

instance IsAPIError RouteError

data StationError
  = StationNotFound Text
  | StationDoesNotExist Text
  | StationsNotFound Text Text
  | InvalidStationData Text -- station data issue
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''StationError

instance IsBaseError StationError where
  toMessage = \case
    StationNotFound msg -> Just $ "Station Not Found:-" <> msg
    StationDoesNotExist msg -> Just $ "Station Does Not Exist:-" <> msg
    StationsNotFound start end -> Just $ "Station Not Found:-" <> start <> ", " <> end
    InvalidStationData reason -> Just $ "Invalid station data: " <> reason

instance IsHTTPError StationError where
  toErrorCode = \case
    StationNotFound _ -> "STATION_NOT_FOUND"
    StationDoesNotExist _ -> "STATION_DOES_NOT_EXIST"
    StationsNotFound _ _ -> "STATIONS_NOT_FOUND"
    InvalidStationData _ -> "INVALID_STATION_DATA"

  toHttpCode = \case
    StationNotFound _ -> E500
    StationDoesNotExist _ -> E400
    StationsNotFound _ _ -> E500
    InvalidStationData _ -> E400

instance IsAPIError StationError

data GoogleWalletError
  = JWTSignError Text
  | FailedToCallWalletAPI Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''GoogleWalletError

instance IsBaseError GoogleWalletError where
  toMessage = \case
    JWTSignError msg -> Just $ "JWT Sign Error:-" <> msg
    FailedToCallWalletAPI msg -> Just $ "Failed To Call Wallet API:-" <> msg

instance IsHTTPError GoogleWalletError where
  toErrorCode = \case
    JWTSignError _ -> "JWT_SIGN_ERROR"
    FailedToCallWalletAPI _ -> "FAILED_TO_CALL_WALLET_API"

  toHttpCode = \case
    JWTSignError _ -> E500
    FailedToCallWalletAPI _ -> E400

instance IsAPIError GoogleWalletError

data PartnerOrgStationError
  = PartnerOrgStationNotFound Text Text
  | PartnerOrgStationNotFoundForStationId Text Text
  | PartnerOrgStationDoesNotExist Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PartnerOrgStationError

instance IsBaseError PartnerOrgStationError where
  toMessage = \case
    PartnerOrgStationNotFound pOrgId pOrgStationId -> Just $ "PartnerOrg Station for partnerOrgId:" +|| pOrgId ||+ " and partnerOrgStationId:" +|| pOrgStationId ||+ " not found."
    PartnerOrgStationNotFoundForStationId pOrgId stationId -> Just $ "PartnerOrg Station for partnerOrgId:" +|| pOrgId ||+ " and stationId:" +|| stationId ||+ " not found."
    PartnerOrgStationDoesNotExist pOrgId pOrgStationId -> Just $ "PartnerOrg Station for partnerOrgId:" +|| pOrgId ||+ " and partnerOrgStationId:" +|| pOrgStationId ||+ " does not exist."

instance IsHTTPError PartnerOrgStationError where
  toErrorCode = \case
    PartnerOrgStationNotFound _ _ -> "PARTNER_ORG_STATION_NOT_FOUND"
    PartnerOrgStationNotFoundForStationId _ _ -> "PARTNER_ORG_STATION_NOT_FOUND_FOR_STATION_ID"
    PartnerOrgStationDoesNotExist _ _ -> "PARTNER_ORG_STATION_DOES_NOT_EXIST"

  toHttpCode = \case
    PartnerOrgStationNotFound _ _ -> E500
    PartnerOrgStationNotFoundForStationId _ _ -> E500
    PartnerOrgStationDoesNotExist _ _ -> E400

instance IsAPIError PartnerOrgStationError

data FRFSConfigError
  = FRFSConfigNotFound Text
  | FRFSConfigDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSConfigError

instance IsBaseError FRFSConfigError where
  toMessage = \case
    FRFSConfigNotFound mocId -> Just $ "FRFS Config with merchantOperatingCityId:" +|| mocId ||+ " not found."
    FRFSConfigDoesNotExist mocId -> Just $ "FRFS Config with merchantOperatingCityId:" +|| mocId ||+ " does not exist."

instance IsHTTPError FRFSConfigError where
  toErrorCode = \case
    FRFSConfigNotFound _ -> "FRFS_CONFIG_NOT_FOUND"
    FRFSConfigDoesNotExist _ -> "FRFS_CONFIG_DOES_NOT_EXIST"

  toHttpCode = \case
    FRFSConfigNotFound _ -> E500
    FRFSConfigDoesNotExist _ -> E400

instance IsAPIError FRFSConfigError

data FRFSTicketError
  = FRFSTicketDoesNotExist Text
  | FRFSTicketExpired Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSTicketError

instance IsBaseError FRFSTicketError where
  toMessage = \case
    FRFSTicketDoesNotExist ticketId -> Just $ "FRFS Ticket with ticketId:" +|| ticketId ||+ " does not exist."
    FRFSTicketExpired ticketId -> Just $ "FRFS Ticket with ticketId:" +|| ticketId ||+ " has expired."

instance IsHTTPError FRFSTicketError where
  toErrorCode = \case
    FRFSTicketDoesNotExist _ -> "FRFS_TICKET_DOES_NOT_EXIST"
    FRFSTicketExpired _ -> "FRFS_TICKET_EXPIRED"

  toHttpCode = \case
    FRFSTicketDoesNotExist _ -> E400
    FRFSTicketExpired _ -> E400

instance IsAPIError FRFSTicketError

data FRFSTicketBookingError
  = FRFSTicketBookingNotFound Text
  | FRFSTicketBookingDoesNotExist Text
  | FRFSTicketsForBookingExpired Text
  | FRFSTicketsForBookingDoesNotExist Text
  | FRFSQuoteExpired Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSTicketBookingError

instance IsBaseError FRFSTicketBookingError where
  toMessage = \case
    FRFSTicketBookingNotFound bookingId -> Just $ "FRFS Ticket Booking with bookingId:" +|| bookingId ||+ " not found."
    FRFSTicketBookingDoesNotExist bookingId -> Just $ "FRFS Ticket Booking with bookingId:" +|| bookingId ||+ " does not exist."
    FRFSTicketsForBookingExpired bookingId -> Just $ "FRFS Tickets for booking with bookingId:" +|| bookingId ||+ " has expired."
    FRFSTicketsForBookingDoesNotExist bookingId -> Just $ "FRFS Tickets for booking with bookingId:" +|| bookingId ||+ " does not exist."
    FRFSQuoteExpired _ -> Just $ "Quote expired"

instance IsHTTPError FRFSTicketBookingError where
  toErrorCode = \case
    FRFSTicketBookingNotFound _ -> "FRFS_TICKET_BOOKING_NOT_FOUND"
    FRFSTicketBookingDoesNotExist _ -> "FRFS_TICKET_BOOKING_DOES_NOT_EXIST"
    FRFSTicketsForBookingExpired _ -> "FRFS_TICKETS_FOR_BOOKING_EXPIRED"
    FRFSTicketsForBookingDoesNotExist _ -> "FRFS_TICKETS_FOR_BOOKING_DOES_NOT_EXIST"
    FRFSQuoteExpired _ -> "FRFS_QUOTE_EXPIRED"

  toHttpCode = \case
    FRFSTicketBookingNotFound _ -> E500
    FRFSTicketBookingDoesNotExist _ -> E400
    FRFSTicketsForBookingExpired _ -> E400
    FRFSTicketsForBookingDoesNotExist _ -> E400
    FRFSQuoteExpired _ -> E400

instance IsAPIError FRFSTicketBookingError

newtype BecknConfigError
  = BecknConfigNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''BecknConfigError

instance IsBaseError BecknConfigError where
  toMessage = \case
    BecknConfigNotFound msg -> Just $ "Beckn Config not found:-" <> msg

instance IsHTTPError BecknConfigError where
  toErrorCode = \case
    BecknConfigNotFound _ -> "BECKN_CONFIG_NOT_FOUND"

  toHttpCode = \case
    BecknConfigNotFound _ -> E500

instance IsAPIError BecknConfigError

data IntegratedBPPConfigError
  = IntegratedBPPConfigNotFound
  | IntegratedBPPConfigNotFoundForAgency Text Text -- agency key, platform type
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''IntegratedBPPConfigError

instance IsBaseError IntegratedBPPConfigError where
  toMessage = \case
    IntegratedBPPConfigNotFound -> Just "IntegratedBPPConfig not found"
    IntegratedBPPConfigNotFoundForAgency agencyKey platform -> Just $ "IntegratedBPPConfig not found for agency " <> agencyKey <> " on platform " <> platform

instance IsHTTPError IntegratedBPPConfigError where
  toErrorCode = \case
    IntegratedBPPConfigNotFound -> "INTEGRATED_BPP_CONFIG_NOT_FOUND"
    IntegratedBPPConfigNotFoundForAgency _ _ -> "INTEGRATED_BPP_CONFIG_NOT_FOUND"

  toHttpCode = \case
    IntegratedBPPConfigNotFound -> E500
    IntegratedBPPConfigNotFoundForAgency _ _ -> E500

instance IsAPIError IntegratedBPPConfigError

data PaymentError
  = PaymentMethodRequired
  | CustomerPaymentIdNotFound Text
  | PaymentMethodIdNotFound Text
  | DriverAccountIdNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PaymentError

instance IsBaseError PaymentError where
  toMessage = \case
    PaymentMethodRequired -> Just "Payment method is required to book a ride"
    CustomerPaymentIdNotFound customerId -> Just $ "Customer payment id with id \"" <> show customerId <> "\" not found."
    PaymentMethodIdNotFound bookingId -> Just $ "Payment method for booking with id \"" <> show bookingId <> "\" not found."
    DriverAccountIdNotFound bookingId -> Just $ "Driver account for booking with id \"" <> show bookingId <> "\" not found."

instance IsHTTPError PaymentError where
  toErrorCode = \case
    PaymentMethodRequired -> "PAYMENT_METHOD_REQUIRED"
    CustomerPaymentIdNotFound _ -> "CUSTOMER_PAYMENT_ID_NOT_FOUND"
    PaymentMethodIdNotFound _ -> "PAYMENT_METHOD_ID_NOT_FOUND"
    DriverAccountIdNotFound _ -> "DRIVER_ACCOUNT_ID_NOT_FOUND"

  toHttpCode = \case
    PaymentMethodRequired -> E400
    CustomerPaymentIdNotFound _ -> E500
    PaymentMethodIdNotFound _ -> E500
    DriverAccountIdNotFound _ -> E500

instance IsAPIError PaymentError

data FRFSTicketBookingPaymentError
  = FRFSTicketBookingPaymentNotFound Text
  | FRFSTicketBookingPaymentDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSTicketBookingPaymentError

instance IsBaseError FRFSTicketBookingPaymentError where
  toMessage = \case
    FRFSTicketBookingPaymentNotFound ticketBookingId -> Just $ "FRFS Ticket Booking Payment with ticketBookingId:" +|| ticketBookingId ||+ " not found."
    FRFSTicketBookingPaymentDoesNotExist ticketBookingId -> Just $ "FRFS Ticket Booking Payment with ticketBookingId:" +|| ticketBookingId ||+ " does not exist."

instance IsHTTPError FRFSTicketBookingPaymentError where
  toErrorCode = \case
    FRFSTicketBookingPaymentNotFound _ -> "FRFS_TICKET_BOOKING_PAYMENT_NOT_FOUND"
    FRFSTicketBookingPaymentDoesNotExist _ -> "FRFS_TICKET_BOOKING_PAYMENT_DOES_NOT_EXIST"

  toHttpCode = \case
    FRFSTicketBookingPaymentNotFound _ -> E500
    FRFSTicketBookingPaymentDoesNotExist _ -> E400

instance IsAPIError FRFSTicketBookingPaymentError

data SafetyError
  = IncidentReportServiceUnavailable Text
  | CallSidNullError
  | CallRecordNotFoundError Text
  | RideIdEmptyInCallRecord Text
  | PoliceCallNotAllowed Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SafetyError

instance IsBaseError SafetyError where
  toMessage = \case
    IncidentReportServiceUnavailable merchantId -> Just ("Incident Report Service not available for merchantOperatingCityId : " <> show merchantId <> ".")
    CallSidNullError -> Just "CallSid not found in IVR response from Exotel."
    CallRecordNotFoundError sid -> Just $ "Call Record not found in DB against callSid : " <> show sid
    RideIdEmptyInCallRecord sid -> Just $ "RideId is empty in Call Record against callSid : " <> show sid
    PoliceCallNotAllowed personId -> Just $ "Police call not allowed by personId : " <> show personId

instance IsHTTPError SafetyError where
  toErrorCode = \case
    IncidentReportServiceUnavailable _ -> "INCIDENT_REPORT_SERVICE_UNAVAILABLE"
    CallSidNullError -> "CALL_SID_NULL_ERROR"
    CallRecordNotFoundError _ -> "CALL_RECORD_NOT_FOUND_ERROR"
    RideIdEmptyInCallRecord _ -> "RIDE_ID_EMPTY_IN_CALL_RECORD"
    PoliceCallNotAllowed _ -> "POLICE_CALL_NOT_ALLOWED"
  toHttpCode = \case
    IncidentReportServiceUnavailable _ -> E400
    CallSidNullError -> E500
    CallRecordNotFoundError _ -> E500
    RideIdEmptyInCallRecord _ -> E500
    PoliceCallNotAllowed _ -> E400

instance IsAPIError SafetyError

data JourneyError
  = JourneyNotFound Text
  | JourneyLegReqDataNotFound Int
  | JourneyLegSearchIdNotFound Text Int
  | JourneyLegNotFound Text
  | JourneyFarePending Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''JourneyError

instance IsBaseError JourneyError where
  toMessage = \case
    JourneyNotFound journeyId -> Just ("Journey with id: " <> journeyId <> " not found.")
    JourneyLegReqDataNotFound sequenceNumber -> Just ("Request data for journey leg number: " <> show sequenceNumber <> " not found!")
    JourneyLegSearchIdNotFound journeyId legNumber -> Just ("SearchId for JourneyLeg with id: " <> journeyId <> " and legNumber: " <> show legNumber <> " not found.")
    JourneyLegNotFound legId -> Just ("JourneyLeg with id: " <> legId <> " not found.")
    JourneyFarePending journeyId -> Just ("Fares for journey with id: " <> journeyId <> " are still being calculated.")

instance IsHTTPError JourneyError where
  toErrorCode = \case
    JourneyNotFound _ -> "JOURNEY_NOT_FOUND"
    JourneyLegReqDataNotFound _ -> "JOURNEY_LEG_REQ_DATA_NOT_FOUND"
    JourneyLegSearchIdNotFound _ _ -> "JOURNEY_LEG_SEARCH_ID_NOT_FOUND"
    JourneyLegNotFound _ -> "JOURNEY_LEG_NOT_FOUND"
    JourneyFarePending _ -> "JOURNEY_FARE_PENDING"
  toHttpCode = \case
    JourneyNotFound _ -> E400
    JourneyLegReqDataNotFound _ -> E400
    JourneyLegSearchIdNotFound _ _ -> E400
    JourneyLegNotFound _ -> E400
    JourneyFarePending _ -> E400

instance IsAPIError JourneyError

data PTCircuitBreakerError
  = PTBookingTemporarilyDisabled Text
  | PTFareCachingTemporarilyDisabled Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PTCircuitBreakerError

instance IsBaseError PTCircuitBreakerError where
  toMessage = \case
    PTBookingTemporarilyDisabled mode -> Just $ "Public transport booking for " <> mode <> " is temporarily disabled due to provider issues."
    PTFareCachingTemporarilyDisabled mode -> Just $ "Public transport fare service for " <> mode <> " is temporarily unavailable."

instance IsHTTPError PTCircuitBreakerError where
  toErrorCode = \case
    PTBookingTemporarilyDisabled _ -> "PT_BOOKING_TEMPORARILY_DISABLED"
    PTFareCachingTemporarilyDisabled _ -> "PT_FARE_CACHING_TEMPORARILY_DISABLED"
  toHttpCode = \case
    PTBookingTemporarilyDisabled _ -> E503
    PTFareCachingTemporarilyDisabled _ -> E503

instance IsAPIError PTCircuitBreakerError

data CancellationError
  = CancellationNotSupported
  | -- | Carries the seconds until the rider's next cancellation slot frees up.
    FRFSCancellationLimitReached Int
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CancellationError

instance IsBaseError CancellationError where
  toMessage = \case
    CancellationNotSupported -> Just $ "Cancellation Not Allowed"
    FRFSCancellationLimitReached retryAfterSeconds -> Just $ "Cancellation limit reached. Try again in " <> show retryAfterSeconds <> " sec."

instance IsHTTPError CancellationError where
  toErrorCode = \case
    CancellationNotSupported -> "CANCELLATION_NOT_SUPPORTED"
    FRFSCancellationLimitReached _ -> "FRFS_CANCELLATION_LIMIT_REACHED"

  toHttpCode = \case
    CancellationNotSupported -> E400
    FRFSCancellationLimitReached _ -> E400

instance IsAPIError CancellationError

data CategoryError
  = CategoriesIneligible
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CategoryError

instance IsBaseError CategoryError where
  toMessage = \case
    CategoriesIneligible -> Just $ "Category not eligible"

instance IsHTTPError CategoryError where
  toErrorCode = \case
    CategoriesIneligible -> "CATEGORIES_INELIGIBLE"

  toHttpCode = \case
    CategoriesIneligible -> E400

instance IsAPIError CategoryError

data JourneyLegError
  = JourneyLegCannotBeSwitched Text
  | JourneyLegCannotBeCancelled Text
  | JourneyLegCannotBeSkippedForMode Text
  | JourneyLegCannotBeSkippedForStatus Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''JourneyLegError

instance IsBaseError JourneyLegError where
  toMessage = \case
    JourneyLegCannotBeSwitched journeyLegId -> Just ("JourneyLeg with id: " <> journeyLegId <> " can not be switched.")
    JourneyLegCannotBeCancelled journeyLegId -> Just ("Request data for journey leg number: " <> journeyLegId <> " can not be cancelled!")
    JourneyLegCannotBeSkippedForMode journeyLegMode -> Just ("JourneyLeg cannot be switched for mode: " <> journeyLegMode)
    JourneyLegCannotBeSkippedForStatus journeyLegStatus -> Just ("JourneyLeg cannot be switched for status: " <> journeyLegStatus)

instance IsHTTPError JourneyLegError where
  toErrorCode = \case
    JourneyLegCannotBeSwitched _ -> "JOURNEY_LEG_CANNOT_SWITCH"
    JourneyLegCannotBeCancelled _ -> "JOURNEY_LEG_CANNOT_CANCELLED"
    JourneyLegCannotBeSkippedForMode _ -> "JOURNEY_LEG_CANNOT_SKIP"
    JourneyLegCannotBeSkippedForStatus _ -> "JOURNEY_LEG_CANNOT_SKIP"
  toHttpCode = \case
    JourneyLegCannotBeSwitched _ -> E400
    JourneyLegCannotBeCancelled _ -> E400
    JourneyLegCannotBeSkippedForMode _ -> E400
    JourneyLegCannotBeSkippedForStatus _ -> E400

instance IsAPIError JourneyLegError

data FRFSQuoteError
  = CachedFRFSQuoteAnomaly Text Text
  | FRFSQuoteNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSQuoteError

instance IsBaseError FRFSQuoteError where
  toMessage = \case
    CachedFRFSQuoteAnomaly quotesCreatedByCache quotesCreatedByOnSearch -> Just $ "Quotes created by cache and quotes from on_search does not match. Quotes created by Cache- " <> quotesCreatedByCache <> " Quotes created by on_search- " <> quotesCreatedByOnSearch
    FRFSQuoteNotFound quoteId -> Just $ "FRFS Quote with quoteId " <> quoteId <> " not found."

instance IsHTTPError FRFSQuoteError where
  toErrorCode = \case
    CachedFRFSQuoteAnomaly _ _ -> "FRFS_QUOTE_MISMATCH"
    FRFSQuoteNotFound _ -> "FRFS_QUOTE_NOT_FOUND"
  toHttpCode = \case
    CachedFRFSQuoteAnomaly _ _ -> E500
    FRFSQuoteNotFound _ -> E500

instance IsAPIError FRFSQuoteError

data RedisLockError
  = RedisLockStillProcessing Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RedisLockError

instance IsBaseError RedisLockError where
  toMessage = \case
    RedisLockStillProcessing lockKey -> Just $ "Thread is still processing. Redis Lock Key:- " <> lockKey

instance IsHTTPError RedisLockError where
  toErrorCode = \case
    RedisLockStillProcessing _ -> "REDIS_LOCK_STILL_PROCESSING"

  toHttpCode = \case
    RedisLockStillProcessing _ -> E500

instance IsAPIError RedisLockError

data InvalidFormatError
  = InvalidStationJson Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''InvalidFormatError

instance IsBaseError InvalidFormatError where
  toMessage = \case
    InvalidStationJson stationJson -> Just $ "Invalid stations json from db . Station Json:- " <> stationJson

instance IsHTTPError InvalidFormatError where
  toErrorCode = \case
    InvalidStationJson _ -> "INVALID_STATION_JSON"

  toHttpCode = \case
    InvalidStationJson _ -> E500

instance IsAPIError InvalidFormatError

data FRFSSearchError
  = FRFSSearchNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSSearchError

instance IsBaseError FRFSSearchError where
  toMessage = \case
    FRFSSearchNotFound searchId -> Just $ "FRFS Search with searchId:- " <> searchId <> " not found."

instance IsHTTPError FRFSSearchError where
  toErrorCode = \case
    FRFSSearchNotFound _ -> "FRFS_SEARCH_NOT_FOUND"

  toHttpCode = \case
    FRFSSearchNotFound _ -> E500

instance IsAPIError FRFSSearchError

data FRFSSBookingError
  = FRFSBookingNotMadeThroughPartnerOrg Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSSBookingError

instance IsBaseError FRFSSBookingError where
  toMessage = \case
    FRFSBookingNotMadeThroughPartnerOrg bookingId -> Just $ "This booking is not made by partnerOrg. TicketBookingId :- " <> bookingId

instance IsHTTPError FRFSSBookingError where
  toErrorCode = \case
    FRFSBookingNotMadeThroughPartnerOrg _ -> "BOOKING_NOT_MADE_THROUGH_PARTNERORG"

  toHttpCode = \case
    FRFSBookingNotMadeThroughPartnerOrg _ -> E500

instance IsAPIError FRFSSBookingError

data CustomAuthError = IpHitsLimitExceeded deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CustomAuthError

instance IsBaseError CustomAuthError where
  toMessage = \case
    IpHitsLimitExceeded -> Just "IP Rate Limit Exceed, Too Many Requests In Short Duration"

instance IsHTTPError CustomAuthError where
  toErrorCode = \case
    IpHitsLimitExceeded -> "IP_HITS_LIMIT_EXCEED"
  toHttpCode = \case
    IpHitsLimitExceeded -> E429

instance IsAPIError CustomAuthError

data SearchCancelErrors = ActiveBookingPresent Text | FailedToCancelSearch Text deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SearchCancelErrors

instance IsBaseError SearchCancelErrors where
  toMessage = \case
    ActiveBookingPresent searchId -> Just $ "Active Booking Present for searchId: " <> searchId
    FailedToCancelSearch searchId -> Just $ "Failed To Cancel for searchId: " <> searchId

instance IsHTTPError SearchCancelErrors where
  toErrorCode = \case
    ActiveBookingPresent _ -> "ACTIVE_BOOKING_PRESENT"
    FailedToCancelSearch _ -> "FAILED_TO_CANCEL"
  toHttpCode = \case
    ActiveBookingPresent _ -> E400
    FailedToCancelSearch _ -> E400

instance IsAPIError SearchCancelErrors

data MultimodalError
  = InvalidStationChange Text Text
  | NoValidMetroRoute Text Text -- source, destination
  | MetroLegNotFound Text -- reason
  | NoValidSubwayRoute Text Text -- source, destination
  | SubwayLegNotFound Text -- reason
  | InvalidLegOrder Int -- legOrder
  | OSRMFailure Text -- reason
  | OTPServiceUnavailable Text -- reason
  | UnsupportedVehicleType Text -- reason
  | VehicleUnserviceableOnRoute Text -- reason
  | VehicleServiceTierUnserviceable Text -- reason
  | InvalidVehicleNumber Text -- reason
  | FleetRouteMapMissing Text -- reason
  | PublicTransportDataUnavailable Text -- reason
  | StopNotFound Text
  | StopDoesNotHaveLocation Text
  | CategoriesAndTotalPriceMismatch Text Text
  | NoSelectedCategoryFound Text
  | NoValidBusRoute Text Text
  | BusBlocked Text -- vehicleNumber
  | BusBlockNotAllowed Text -- personId
  | BusBlockLimitExceeded Int -- maxLimit
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MultimodalError

instance IsBaseError MultimodalError where
  toMessage = \case
    InvalidStationChange stopCode reason -> Just $ "Invalid station change for stop code " <> stopCode <> ": " <> reason
    NoValidMetroRoute source dest -> Just $ "No valid metro route found between " <> source <> " and " <> dest
    MetroLegNotFound reason -> Just $ "Metro leg not found: " <> reason
    NoValidSubwayRoute source dest -> Just $ "No valid subway route found between " <> source <> " and " <> dest
    SubwayLegNotFound reason -> Just $ "Subway leg not found: " <> reason
    InvalidLegOrder legOrder -> Just $ "Invalid leg order: " <> show legOrder
    OSRMFailure reason -> Just $ "OSRM service failure: " <> reason
    OTPServiceUnavailable reason -> Just $ "OTP service unavailable: " <> reason
    UnsupportedVehicleType reason -> Just $ "Unsupported vehicle type: " <> reason
    VehicleUnserviceableOnRoute reason -> Just $ "Vehicle unserviceable on route: " <> reason
    VehicleServiceTierUnserviceable reason -> Just reason
    InvalidVehicleNumber reason -> Just $ "Invalid vehicle number: " <> reason
    FleetRouteMapMissing reason -> Just $ "Fleet route map missing: " <> reason
    PublicTransportDataUnavailable reason -> Just $ "Public transport data unavailable: " <> reason
    StopNotFound reason -> Just $ "Stop not found: " <> reason
    StopDoesNotHaveLocation reason -> Just $ "Stop does not have location: " <> reason
    CategoriesAndTotalPriceMismatch categoriesTotalPrice totalPrice -> Just $ "Categories and total price mismatch: " <> categoriesTotalPrice <> " and " <> totalPrice
    NoSelectedCategoryFound quoteId -> Just $ "No selected category found in quote categories, quoteId : " <> quoteId
    NoValidBusRoute source dest -> Just $ "No valid bus route found between " <> source <> " and " <> dest
    BusBlocked vehicleNumber -> Just $ "Bus " <> vehicleNumber <> " is currently blocked by checker"
    BusBlockNotAllowed personId -> Just $ "Person " <> personId <> " is not allowed to block or unblock buses."
    BusBlockLimitExceeded maxLimit -> Just $ "Bus block limit reached: a person can block at most " <> show maxLimit <> " buses."

instance IsHTTPError MultimodalError where
  toErrorCode = \case
    InvalidStationChange _ _ -> "INVALID_STATION_CHANGE"
    NoValidMetroRoute _ _ -> "NO_VALID_METRO_ROUTE"
    MetroLegNotFound _ -> "METRO_LEG_NOT_FOUND"
    NoValidBusRoute _ _ -> "NO_VALID_BUS_ROUTE"
    NoValidSubwayRoute _ _ -> "NO_VALID_SUBWAY_ROUTE"
    SubwayLegNotFound _ -> "SUBWAY_LEG_NOT_FOUND"
    InvalidLegOrder _ -> "INVALID_LEG_ORDER"
    OSRMFailure _ -> "OSRM_FAILURE"
    OTPServiceUnavailable _ -> "OTP_SERVICE_UNAVAILABLE"
    UnsupportedVehicleType _ -> "UNSUPPORTED_VEHICLE_TYPE"
    VehicleUnserviceableOnRoute _ -> "VEHICLE_UNSERVICEABLE_ON_ROUTE"
    VehicleServiceTierUnserviceable _ -> "VEHICLE_SERVICE_TIER_UNSERVICEABLE"
    InvalidVehicleNumber _ -> "INVALID_VEHICLE_NUMBER"
    FleetRouteMapMissing _ -> "FLEET_ROUTE_MAP_MISSING"
    PublicTransportDataUnavailable _ -> "PUBLIC_TRANSPORT_DATA_UNAVAILABLE"
    StopNotFound _ -> "STOP_NOT_FOUND"
    StopDoesNotHaveLocation _ -> "STOP_DOES_NOT_HAVE_LOCATION"
    CategoriesAndTotalPriceMismatch _ _ -> "CATEGORIES_AND_TOTAL_PRICE_MISMATCH"
    NoSelectedCategoryFound _ -> "NO_SELECTED_CATEGORY_FOUND"
    BusBlocked _ -> "BUS_BLOCKED"
    BusBlockNotAllowed _ -> "BUS_BLOCK_NOT_ALLOWED"
    BusBlockLimitExceeded _ -> "BUS_BLOCK_LIMIT_EXCEEDED"

  toHttpCode = \case
    InvalidStationChange _ _ -> E400
    NoValidMetroRoute _ _ -> E400
    MetroLegNotFound _ -> E400
    NoValidSubwayRoute _ _ -> E400
    NoValidBusRoute _ _ -> E400
    SubwayLegNotFound _ -> E400
    InvalidLegOrder _ -> E400
    OSRMFailure _ -> E500
    OTPServiceUnavailable _ -> E503
    UnsupportedVehicleType _ -> E400
    VehicleUnserviceableOnRoute _ -> E400
    VehicleServiceTierUnserviceable _ -> E400
    InvalidVehicleNumber _ -> E400
    FleetRouteMapMissing _ -> E400
    PublicTransportDataUnavailable _ -> E500
    StopNotFound _ -> E400
    StopDoesNotHaveLocation _ -> E400
    CategoriesAndTotalPriceMismatch _ _ -> E500
    NoSelectedCategoryFound _ -> E500
    BusBlocked _ -> E403
    BusBlockNotAllowed _ -> E403
    BusBlockLimitExceeded _ -> E403

instance IsAPIError MultimodalError

data DepotManagerError
  = DepotManagerNotFound Text
  | DepotFleetInfoNotFound Text
  | DepotManagerDoesNotHaveAccessToFleet Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DepotManagerError

instance IsBaseError DepotManagerError where
  toMessage = \case
    DepotManagerNotFound depotManagerId -> Just $ "Depot manager with id: " <> depotManagerId <> " not found."
    DepotManagerDoesNotHaveAccessToFleet depotManagerId fleetId -> Just $ "Depot manager with id: " <> depotManagerId <> " does not have access to fleet with id: " <> fleetId <> "."
    DepotFleetInfoNotFound fleetId -> Just $ "Depot fleet info with id: " <> fleetId <> " not found."

instance IsHTTPError DepotManagerError where
  toErrorCode = \case
    DepotManagerNotFound _ -> "DEPOT_MANAGER_NOT_FOUND"
    DepotManagerDoesNotHaveAccessToFleet _ _ -> "DEPOT_MANAGER_DOES_NOT_HAVE_ACCESS_TO_FLEET"
    DepotFleetInfoNotFound _ -> "DEPOT_FLEET_INFO_NOT_FOUND"
  toHttpCode = \case
    DepotManagerNotFound _ -> E400
    DepotManagerDoesNotHaveAccessToFleet _ _ -> E401
    DepotFleetInfoNotFound _ -> E400

instance IsAPIError DepotManagerError

data GetUserTokenError
  = GetUserIdError Text
  | UserNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''GetUserTokenError

instance IsBaseError GetUserTokenError where
  toMessage = \case
    GetUserIdError appSecretKey -> Just $ "Get user id error for app secret key: " <> appSecretKey
    UserNotFound mobileNumberHash -> Just $ "User with mobile number hash: " <> mobileNumberHash <> " not found."

instance IsHTTPError GetUserTokenError where
  toErrorCode = \case
    GetUserIdError _ -> "GET_USER_ID_ERROR"
    UserNotFound _ -> "USER_NOT_FOUND"
  toHttpCode = \case
    GetUserIdError _ -> E400
    UserNotFound _ -> E400

instance IsAPIError GetUserTokenError

data EmailError
  = InvalidEmailAddress
  | EmailServiceUnavailable
  | EmailRateLimitExceeded
  | EmailConfigurationError
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''EmailError

instance IsBaseError EmailError where
  toMessage = \case
    InvalidEmailAddress -> Just "The email address provided is invalid. Please check and try again."
    EmailServiceUnavailable -> Just "Email service is temporarily unavailable. Please try again later."
    EmailRateLimitExceeded -> Just "Too many email requests. Please wait a moment and try again."
    EmailConfigurationError -> Just "Unable to send email due to a configuration issue. Please contact support."

instance IsHTTPError EmailError where
  toErrorCode = \case
    InvalidEmailAddress -> "INVALID_EMAIL_ADDRESS"
    EmailServiceUnavailable -> "EMAIL_SERVICE_UNAVAILABLE"
    EmailRateLimitExceeded -> "EMAIL_RATE_LIMIT_EXCEEDED"
    EmailConfigurationError -> "EMAIL_CONFIGURATION_ERROR"
  toHttpCode = \case
    InvalidEmailAddress -> E400
    EmailServiceUnavailable -> E503
    EmailRateLimitExceeded -> E429
    EmailConfigurationError -> E500

instance IsAPIError EmailError

data RefundRequestError
  = RefundRequestDoesNotExist Text
  | RefundRequestAlreadyExists Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RefundRequestError

instance IsBaseError RefundRequestError where
  toMessage (RefundRequestDoesNotExist orderId) = Just $ "Refund request matches passed data \"" <> orderId <> "\" does not exist."
  toMessage (RefundRequestAlreadyExists orderId) = Just $ "Refund request \"" <> orderId <> "\" already exists."

instance IsHTTPError RefundRequestError where
  toErrorCode = \case
    RefundRequestDoesNotExist _ -> "REFUND_REQUEST_DOES_NOT_EXIST"
    RefundRequestAlreadyExists _ -> "REFUND_REQUEST_ALREADY_EXISTS"
  toHttpCode = \case
    RefundRequestDoesNotExist _ -> E400
    RefundRequestAlreadyExists _ -> E400

instance IsAPIError RefundRequestError

data ChangeServiceTierError
  = ChangeServiceTierNotSupported
  | ChangeServiceTierInvalidStatus Text
  | ChangeServiceTierSameTier
  | ChangeServiceTierOriginalQuoteNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ChangeServiceTierError

instance IsBaseError ChangeServiceTierError where
  toMessage ChangeServiceTierNotSupported = Just "Change service tier is currently supported only for RideOTP bookings."
  toMessage (ChangeServiceTierInvalidStatus status) = Just $ "Cannot change service tier in booking status: " <> status
  toMessage ChangeServiceTierSameTier = Just "New service tier is the same as the current one."
  toMessage (ChangeServiceTierOriginalQuoteNotFound bookingId) = Just $ "Original quote not found for booking: " <> bookingId

instance IsHTTPError ChangeServiceTierError where
  toErrorCode = \case
    ChangeServiceTierNotSupported -> "CHANGE_SERVICE_TIER_NOT_SUPPORTED"
    ChangeServiceTierInvalidStatus _ -> "CHANGE_SERVICE_TIER_INVALID_STATUS"
    ChangeServiceTierSameTier -> "CHANGE_SERVICE_TIER_SAME_TIER"
    ChangeServiceTierOriginalQuoteNotFound _ -> "CHANGE_SERVICE_TIER_ORIGINAL_QUOTE_NOT_FOUND"
  toHttpCode = \case
    ChangeServiceTierNotSupported -> E400
    ChangeServiceTierInvalidStatus _ -> E400
    ChangeServiceTierSameTier -> E400
    ChangeServiceTierOriginalQuoteNotFound _ -> E400

instance IsAPIError ChangeServiceTierError

data AddBaggageError
  = AddBaggageNotSupported
  | AddBaggageInvalidBookingStatus Text
  | AddBaggageSameCount
  | AddBaggageExceedsMax Int
  | AddBaggageNegativeCount
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AddBaggageError

instance IsBaseError AddBaggageError where
  toMessage AddBaggageNotSupported = Just "Add baggage is currently supported only for RideOTP bookings."
  toMessage (AddBaggageInvalidBookingStatus status) = Just $ "Cannot add baggage in booking status: " <> status
  toMessage AddBaggageSameCount = Just "Requested luggage count is the same as the current one."
  toMessage (AddBaggageExceedsMax maxN) = Just $ "Number of luggages exceeds maximum allowed: " <> show maxN
  toMessage AddBaggageNegativeCount = Just "Number of luggages must be non-negative."

instance IsHTTPError AddBaggageError where
  toErrorCode = \case
    AddBaggageNotSupported -> "ADD_BAGGAGE_NOT_SUPPORTED"
    AddBaggageInvalidBookingStatus _ -> "ADD_BAGGAGE_INVALID_BOOKING_STATUS"
    AddBaggageSameCount -> "ADD_BAGGAGE_SAME_COUNT"
    AddBaggageExceedsMax _ -> "ADD_BAGGAGE_EXCEEDS_MAX"
    AddBaggageNegativeCount -> "ADD_BAGGAGE_NEGATIVE_COUNT"
  toHttpCode = \case
    AddBaggageNotSupported -> E400
    AddBaggageInvalidBookingStatus _ -> E400
    AddBaggageSameCount -> E400
    AddBaggageExceedsMax _ -> E400
    AddBaggageNegativeCount -> E400

instance IsAPIError AddBaggageError

-- | Why the rider can't ask for AC on this ride. The app words these from the error code.
data AcUpgradeError
  = AcUpgradeNotAvailable
  | AcUpgradeInvalidRideStatus Text
  | AcUpgradeNotSupportedForJourney
  | AcUpgradePreviewExpired
  | AcUpgradeTooManyAsks
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AcUpgradeError

instance IsBaseError AcUpgradeError where
  toMessage AcUpgradeNotAvailable = Just "AC upgrade is not available for this ride."
  toMessage (AcUpgradeInvalidRideStatus status) = Just $ "AC upgrade is not available in ride status: " <> status
  toMessage AcUpgradeNotSupportedForJourney = Just "AC upgrade is not available for a ride that is part of a journey."
  toMessage AcUpgradePreviewExpired = Just "The AC price has expired. Ask for AC again."
  toMessage AcUpgradeTooManyAsks = Just "AC has been asked for too many times on this ride."

instance IsHTTPError AcUpgradeError where
  toErrorCode = \case
    AcUpgradeNotAvailable -> "AC_UPGRADE_NOT_AVAILABLE"
    AcUpgradeInvalidRideStatus _ -> "AC_UPGRADE_INVALID_RIDE_STATUS"
    AcUpgradeNotSupportedForJourney -> "AC_UPGRADE_NOT_SUPPORTED_FOR_JOURNEY"
    AcUpgradePreviewExpired -> "AC_UPGRADE_PREVIEW_EXPIRED"
    AcUpgradeTooManyAsks -> "AC_UPGRADE_TOO_MANY_ASKS"
  toHttpCode = \case
    AcUpgradeNotAvailable -> E400
    AcUpgradeInvalidRideStatus _ -> E400
    AcUpgradeNotSupportedForJourney -> E400
    AcUpgradePreviewExpired -> E400
    AcUpgradeTooManyAsks -> E400

instance IsAPIError AcUpgradeError

data SeatLayoutError
  = SeatLayoutNotFound
  | SeatNotFound [Text]
  | SeatLayoutAlreadyExists
  | SeatLayoutInUseCannotModify
  | InvalidSeatPosition [(Int, Int)]
  | DuplicateSeatPosition [(Int, Int)]
  | DuplicateSeatLabel [Text]
  | InvalidSeatLayoutDimensions
  | InvalidSleeperSeatPosition [(Int, Int)]
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SeatLayoutError

instance IsBaseError SeatLayoutError where
  toMessage = \case
    SeatLayoutNotFound -> Just "Seat layout not found."
    SeatNotFound ids -> Just $ "Seats not found in this layout: " <> T.intercalate ", " ids
    SeatLayoutAlreadyExists -> Just "A seat layout with the given ID already exists."
    SeatLayoutInUseCannotModify -> Just "Seat layout is currently assigned to vehicles and cannot be modified or deleted."
    InvalidSeatPosition positions -> Just $ "Seats out of bounds: " <> T.intercalate ", " (map show positions)
    DuplicateSeatPosition positions -> Just $ "Duplicate seat positions: " <> T.intercalate ", " (map show positions)
    DuplicateSeatLabel labels -> Just $ "Duplicate seat labels: " <> T.intercalate ", " labels
    InvalidSeatLayoutDimensions -> Just "Seat layout dimensions must be at least 1x1."
    InvalidSleeperSeatPosition positions -> Just $ "Sleeper seat overlaps/out-of-bounds at: " <> T.intercalate ", " (map show positions)

instance IsHTTPError SeatLayoutError where
  toErrorCode = \case
    SeatLayoutNotFound -> "SEAT_LAYOUT_NOT_FOUND"
    SeatNotFound _ -> "SEAT_NOT_FOUND"
    SeatLayoutAlreadyExists -> "SEAT_LAYOUT_ALREADY_EXISTS"
    SeatLayoutInUseCannotModify -> "SEAT_LAYOUT_IN_USE_CANNOT_MODIFY"
    InvalidSeatPosition _ -> "INVALID_SEAT_POSITION"
    DuplicateSeatPosition _ -> "DUPLICATE_SEAT_POSITION"
    DuplicateSeatLabel _ -> "DUPLICATE_SEAT_LABEL"
    InvalidSeatLayoutDimensions -> "INVALID_SEAT_LAYOUT_DIMENSIONS"
    InvalidSleeperSeatPosition _ -> "INVALID_SLEEPER_SEAT_POSITION"
  toHttpCode = \case
    SeatLayoutNotFound -> E400
    SeatNotFound _ -> E400
    SeatLayoutAlreadyExists -> E409
    SeatLayoutInUseCannotModify -> E409
    InvalidSeatPosition _ -> E400
    DuplicateSeatPosition _ -> E400
    DuplicateSeatLabel _ -> E400
    InvalidSeatLayoutDimensions -> E400
    InvalidSleeperSeatPosition _ -> E400

instance IsAPIError SeatLayoutError

-- | Thrown by Domain.Action.UI.MetaWhatsappWebhook. Each constructor is a
-- genuinely distinct failure with its own errorCode -- replaces 3 separate
-- @InvalidRequest "SOME_STRING"@ throws that all collapsed to the same
-- generic "INVALID_REQUEST" errorCode (InvalidRequest's toErrorCode ignores
-- its Text argument; only toMessage keeps it), making every real cause
-- indistinguishable from the response's errorCode alone.
data MetaWebhookError
  = MetaWebhookVerifyFailed
  | MetaAppSecretNotConfigured
  | MetaWebhookSignatureInvalid
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MetaWebhookError

instance IsBaseError MetaWebhookError where
  toMessage = \case
    MetaWebhookVerifyFailed -> Just "Meta webhook verification failed: hub.verify_token did not match any enabled config."
    MetaAppSecretNotConfigured -> Just "Meta webhook app secret is not configured for this phone number."
    MetaWebhookSignatureInvalid -> Just "Meta webhook X-Hub-Signature-256 did not match the computed HMAC."

instance IsHTTPError MetaWebhookError where
  toErrorCode = \case
    MetaWebhookVerifyFailed -> "META_WEBHOOK_VERIFY_FAILED"
    MetaAppSecretNotConfigured -> "META_APP_SECRET_NOT_CONFIGURED"
    MetaWebhookSignatureInvalid -> "META_WEBHOOK_SIGNATURE_INVALID"
  toHttpCode = \case
    MetaWebhookVerifyFailed -> E400
    MetaAppSecretNotConfigured -> E500
    MetaWebhookSignatureInvalid -> E400

instance IsAPIError MetaWebhookError

-- | Thrown by Domain.Action.UI.MetaXyneDeskWebhook, the relay for the Xyne
-- desk's Facebook Page and Instagram webhooks. A failed forward to Xyne is
-- an ExternalAPICallError, not one of these.
data MetaXyneDeskWebhookError
  = MetaXyneDeskVerifyFailed
  | MetaXyneDeskAppSecretNotConfigured
  | MetaXyneDeskSignatureInvalid
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MetaXyneDeskWebhookError

instance IsBaseError MetaXyneDeskWebhookError where
  toMessage = \case
    MetaXyneDeskVerifyFailed -> Just "Xyne desk Meta webhook verification failed: hub.verify_token did not match the configured token."
    MetaXyneDeskAppSecretNotConfigured -> Just "Xyne desk Meta webhook app secret is not configured for this platform."
    MetaXyneDeskSignatureInvalid -> Just "Xyne desk Meta webhook X-Hub-Signature-256 did not match the computed HMAC."

instance IsHTTPError MetaXyneDeskWebhookError where
  toErrorCode = \case
    MetaXyneDeskVerifyFailed -> "META_XYNE_DESK_WEBHOOK_VERIFY_FAILED"
    MetaXyneDeskAppSecretNotConfigured -> "META_XYNE_DESK_APP_SECRET_NOT_CONFIGURED"
    MetaXyneDeskSignatureInvalid -> "META_XYNE_DESK_WEBHOOK_SIGNATURE_INVALID"
  toHttpCode = \case
    MetaXyneDeskVerifyFailed -> E400
    MetaXyneDeskAppSecretNotConfigured -> E500
    MetaXyneDeskSignatureInvalid -> E400

instance IsAPIError MetaXyneDeskWebhookError

-- | Thrown by WhatsappBot.Adapter.Translations.resolveField when a wired
-- @wa_bot_*@ field's translation row is missing for a language, with no
-- fallback available (not even the global English row) -- see that module's
-- lookupKey for the fallback-to-English case this does NOT cover.
data WhatsappBotTranslationError
  = WhatsappBotTranslationNotFound Text Language
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''WhatsappBotTranslationError

instance IsBaseError WhatsappBotTranslationError where
  toMessage = \case
    WhatsappBotTranslationNotFound key language -> Just $ "WhatsApp bot translation not found for key: " <> key <> ", language: " <> show language

instance IsHTTPError WhatsappBotTranslationError where
  toErrorCode = \case
    WhatsappBotTranslationNotFound _ _ -> "WHATSAPP_BOT_TRANSLATION_NOT_FOUND"
  toHttpCode = \case
    WhatsappBotTranslationNotFound _ _ -> E500

instance IsAPIError WhatsappBotTranslationError

-- | Thrown by Domain.Action.UI.OpenMeter and returned by the pure transitions in
-- SharedLogic.OpenMeter. Another rider's ride is reported as not found.
data OpenMeterError
  = OpenMeterRideNotFound Text
  | OpenMeterRideAlreadyActive Text
  | OpenMeterRideBusy
  | OpenMeterRideInvalidState Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OpenMeterError

instance IsBaseError OpenMeterError where
  toMessage = \case
    OpenMeterRideNotFound rideId -> Just $ "Open meter ride not found: " <> rideId
    OpenMeterRideAlreadyActive activeRideId -> Just $ "Another open meter ride is already running: " <> activeRideId
    OpenMeterRideBusy -> Just "The open meter ride is being updated by another request. Retry shortly."
    OpenMeterRideInvalidState status -> Just $ "Not allowed while the open meter ride is " <> status

instance IsHTTPError OpenMeterError where
  toErrorCode = \case
    OpenMeterRideNotFound _ -> "OPEN_METER_RIDE_NOT_FOUND"
    OpenMeterRideAlreadyActive _ -> "OPEN_METER_RIDE_ALREADY_ACTIVE"
    OpenMeterRideBusy -> "OPEN_METER_RIDE_BUSY"
    OpenMeterRideInvalidState _ -> "OPEN_METER_RIDE_INVALID_STATE"
  toHttpCode = \case
    OpenMeterRideNotFound _ -> E400
    OpenMeterRideAlreadyActive _ -> E409
    OpenMeterRideBusy -> E409
    OpenMeterRideInvalidState _ -> E400

instance IsAPIError OpenMeterError

data PassengerLuggageError
  = PassengersExceedSeats Int Int Text
  | TooMuchLuggage Text Int Integer Integer
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PassengerLuggageError

instance IsBaseError PassengerLuggageError where
  toMessage = \case
    PassengersExceedSeats passengers seats tierName -> Just $ show passengers <> " passengers do not fit the " <> show seats <> " seats of " <> tierName
    TooMuchLuggage tierName passengers allowedHalfUnits loadHalfUnits -> Just $ "Too much luggage for " <> tierName <> " with " <> show passengers <> " passengers: at most " <> show allowedHalfUnits <> " half-bag units, got " <> show loadHalfUnits

instance IsHTTPError PassengerLuggageError where
  toErrorCode = \case
    PassengersExceedSeats {} -> "PASSENGERS_EXCEED_SEATS"
    TooMuchLuggage {} -> "TOO_MUCH_LUGGAGE"
  toHttpCode = \case
    PassengersExceedSeats {} -> E400
    TooMuchLuggage {} -> E400

instance IsAPIError PassengerLuggageError

data RescheduleError
  = RescheduleBookingNotFound Text
  | RescheduleNotScheduledBooking
  | RescheduleBookingNotActive Text
  | RescheduleNotSupportedForTripType
  | RescheduleNotAllowedInWindow
  | RescheduleTimeTooSoon
  | RescheduleTripMismatch Text
  | RescheduleInProgress
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RescheduleError

instance IsBaseError RescheduleError where
  toMessage (RescheduleBookingNotFound bookingId) = Just $ "Booking to reschedule not found: " <> bookingId
  toMessage RescheduleNotScheduledBooking = Just "Only scheduled bookings can be rescheduled."
  toMessage (RescheduleBookingNotActive status) = Just $ "Cannot reschedule a booking in status: " <> status
  toMessage RescheduleNotSupportedForTripType = Just "Reschedule is supported only for rental, intercity and one-way rides."
  toMessage RescheduleNotAllowedInWindow = Just "The pickup is too close to reschedule this ride."
  toMessage RescheduleTimeTooSoon = Just "The new pickup time is too close to now for a scheduled ride."
  toMessage (RescheduleTripMismatch what) = Just $ "Only the pickup time can be changed when rescheduling; " <> what <> " differs from the booking."
  toMessage RescheduleInProgress = Just "A reschedule of this booking is already in progress."

instance IsHTTPError RescheduleError where
  toErrorCode = \case
    RescheduleBookingNotFound _ -> "RESCHEDULE_BOOKING_NOT_FOUND"
    RescheduleNotScheduledBooking -> "RESCHEDULE_NOT_SCHEDULED_BOOKING"
    RescheduleBookingNotActive _ -> "RESCHEDULE_BOOKING_NOT_ACTIVE"
    RescheduleNotSupportedForTripType -> "RESCHEDULE_NOT_SUPPORTED_FOR_TRIP_TYPE"
    RescheduleNotAllowedInWindow -> "RESCHEDULE_NOT_ALLOWED_IN_WINDOW"
    RescheduleTimeTooSoon -> "RESCHEDULE_TIME_TOO_SOON"
    RescheduleTripMismatch _ -> "RESCHEDULE_TRIP_MISMATCH"
    RescheduleInProgress -> "RESCHEDULE_IN_PROGRESS"
  toHttpCode = \case
    RescheduleBookingNotFound _ -> E400
    RescheduleNotScheduledBooking -> E400
    RescheduleBookingNotActive _ -> E400
    RescheduleNotSupportedForTripType -> E400
    RescheduleNotAllowedInWindow -> E400
    RescheduleTimeTooSoon -> E400
    RescheduleTripMismatch _ -> E400
    RescheduleInProgress -> E409

instance IsAPIError RescheduleError

data CRISError
  = CRISMobileNumberRequired
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CRISError

instance IsBaseError CRISError where
  toMessage = \case
    CRISMobileNumberRequired -> Just "Mobile number is required to use metro tickets. Please add your mobile number."

instance IsHTTPError CRISError where
  toErrorCode = \case
    CRISMobileNumberRequired -> "MOBILE_NUMBER_REQUIRED"

  toHttpCode = \case
    CRISMobileNumberRequired -> E400

instance IsAPIError CRISError

data BBPSError
  = BBPSMobileNumberRequired
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''BBPSError

instance IsBaseError BBPSError where
  toMessage = \case
    BBPSMobileNumberRequired -> Just "Mobile number is required to use BBPS. Please add your mobile number."

instance IsHTTPError BBPSError where
  toErrorCode = \case
    BBPSMobileNumberRequired -> "MOBILE_NUMBER_REQUIRED"
  toHttpCode = \case
    BBPSMobileNumberRequired -> E400

instance IsAPIError BBPSError

data SupportRefundError
  = SupportRefundNotFound Text
  | SupportRefundSubjectNotFound Text
  | SupportRefundSubjectNotPaid Text
  | SupportRefundFormInvalid Text
  | SupportRefundNotAllowed Text
  | SupportRefundWrongStatus Text
  | SupportRefundInProgress
  | SupportRefundNotEnabled
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SupportRefundError

instance IsBaseError SupportRefundError where
  toMessage (SupportRefundNotFound requestId) = Just $ "Support refund request not found: " <> requestId
  toMessage (SupportRefundSubjectNotFound subjectId) = Just $ "No ride or ticket booking in this city with id " <> subjectId
  toMessage (SupportRefundSubjectNotPaid subjectId) = Just $ "The ticket booking " <> subjectId <> " was never paid for, so there is nothing to refund"
  toMessage (SupportRefundFormInvalid checks) = Just $ "The refund can't be submitted as it is: " <> checks
  toMessage (SupportRefundNotAllowed what) = Just $ "Not allowed: " <> what
  toMessage (SupportRefundWrongStatus status) = Just $ "Not possible while the refund is " <> status
  toMessage SupportRefundInProgress = Just "This refund request is being changed by someone else, try again."
  toMessage SupportRefundNotEnabled = Just "Support refunds are not switched on in this city."

instance IsHTTPError SupportRefundError where
  toErrorCode = \case
    SupportRefundNotFound _ -> "SUPPORT_REFUND_NOT_FOUND"
    SupportRefundSubjectNotFound _ -> "SUPPORT_REFUND_SUBJECT_NOT_FOUND"
    SupportRefundSubjectNotPaid _ -> "SUPPORT_REFUND_SUBJECT_NOT_PAID"
    SupportRefundFormInvalid _ -> "SUPPORT_REFUND_FORM_INVALID"
    SupportRefundNotAllowed _ -> "SUPPORT_REFUND_NOT_ALLOWED"
    SupportRefundWrongStatus _ -> "SUPPORT_REFUND_WRONG_STATUS"
    SupportRefundInProgress -> "SUPPORT_REFUND_IN_PROGRESS"
    SupportRefundNotEnabled -> "SUPPORT_REFUND_NOT_ENABLED"
  toHttpCode = \case
    SupportRefundNotFound _ -> E400
    SupportRefundSubjectNotFound _ -> E400
    SupportRefundSubjectNotPaid _ -> E400
    SupportRefundFormInvalid _ -> E400
    SupportRefundNotAllowed _ -> E403
    SupportRefundWrongStatus _ -> E400
    SupportRefundInProgress -> E409
    SupportRefundNotEnabled -> E400

instance IsAPIError SupportRefundError
