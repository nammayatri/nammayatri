{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Error (module Tools.Error) where

import qualified Dashboard.Common as Common
import Data.Aeson (Value (Null), decode, object, (.=))
import qualified Data.Text as T
import Kernel.External.Types (Language)
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error as Tools.Error hiding (PersonError, SosError, SosIdDoesNotExist)
import Kernel.Types.Error.BaseError.HTTPError
import Kernel.Types.Error.BaseError.HTTPError.FromResponse (FromResponse (..))
import Kernel.Utils.Common (Meters)
import qualified Network.HTTP.Types.Status as HTTP
import Servant.Client (ResponseF (Response))
import Tools.Beam.UtilsTH (mkBeamInstancesForEnum)

data RatingError
  = InvalidRatingValue
  deriving (Eq, Show, IsBecknAPIError)

instance IsBaseError RatingError

instance IsHTTPError RatingError where
  toErrorCode InvalidRatingValue = "INVALID_RATING_VALUE"
  toHttpCode InvalidRatingValue = E400

instance IsAPIError RatingError

instanceExceptionWithParent 'HTTPException ''RatingError

data ScheduledBookingError
  = ScheduledBookingWindowInvalid Text
  | ScheduledBookingOpsNoteEmpty
  | ScheduledBookingOpsNoteTooLong Int
  deriving (Eq, Show)

instance IsBaseError ScheduledBookingError where
  toMessage = \case
    ScheduledBookingWindowInvalid reason -> Just reason
    ScheduledBookingOpsNoteEmpty -> Just "Scheduled booking operations note cannot be empty"
    ScheduledBookingOpsNoteTooLong maxLength ->
      Just $ "Scheduled booking operations note cannot exceed " <> show maxLength <> " characters"

instance IsHTTPError ScheduledBookingError where
  toErrorCode = \case
    ScheduledBookingWindowInvalid _ -> "SCHEDULED_BOOKING_WINDOW_INVALID"
    ScheduledBookingOpsNoteEmpty -> "SCHEDULED_BOOKING_OPS_NOTE_EMPTY"
    ScheduledBookingOpsNoteTooLong _ -> "SCHEDULED_BOOKING_OPS_NOTE_TOO_LONG"
  toHttpCode _ = E400

instance IsAPIError ScheduledBookingError

instance IsBecknAPIError ScheduledBookingError where
  toType _ = DOMAIN_ERROR

instanceExceptionWithParent 'HTTPException ''ScheduledBookingError

data LocationServiceabilityError
  = LocationUnserviceable
  deriving (Eq, Show, IsBecknAPIError)

instance IsBaseError LocationServiceabilityError

instance IsHTTPError LocationServiceabilityError where
  toErrorCode LocationUnserviceable = "LOCATION_UNSERVICEABLE"
  toHttpCode LocationUnserviceable = E400

instance IsAPIError LocationServiceabilityError

data RideLocationError
  = InvalidRideLocation
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RideLocationError

instance IsBaseError RideLocationError where
  toMessage InvalidRideLocation = Just "Invalid location (0, 0) received. Device location is unavailable."

instance IsHTTPError RideLocationError where
  toErrorCode InvalidRideLocation = "INVALID_RIDE_LOCATION"
  toHttpCode InvalidRideLocation = E400

instance IsAPIError RideLocationError

data FarePolicyError
  = NoFarePolicy
  | NoPerExtraKmRate
  | CantCalculateDistance
  | AverageVehicleSpeedLessThanZero
  deriving (Generic, Eq, Show, FromJSON, ToJSON, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FarePolicyError

instance IsBaseError FarePolicyError where
  toMessage NoFarePolicy = Just "No fare policy matches passed data."
  toMessage _ = Nothing

instance IsHTTPError FarePolicyError where
  toErrorCode NoFarePolicy = "NO_FARE_POLICY"
  toErrorCode NoPerExtraKmRate = "NO_PER_EXTRA_KM_RATE"
  toErrorCode CantCalculateDistance = "CANT_CALCULATE_DISTANCE"
  toErrorCode AverageVehicleSpeedLessThanZero = "AVERAGE_SPEED_OF_VEHICLE LESS THAN ZERO"
  toHttpCode _ = E500

instance IsAPIError FarePolicyError

data RentalFarePolicyError
  = NoRentalFarePolicy
  deriving (Generic, Eq, Show, FromJSON, ToJSON, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RentalFarePolicyError

instance IsBaseError RentalFarePolicyError where
  toMessage NoRentalFarePolicy = Just "No rental fare policy matches passed data."

instance IsHTTPError RentalFarePolicyError where
  toErrorCode NoRentalFarePolicy = "NO_RENTAL_FARE_POLICY"
  toHttpCode _ = E500

instance IsAPIError RentalFarePolicyError

data FPDiscountError
  = FPDiscountDoesNotExist
  | FPDiscountAlreadyEnabled
  deriving (Generic, Eq, Show, FromJSON, ToJSON, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FPDiscountError

instance IsBaseError FPDiscountError where
  toMessage = \case
    FPDiscountDoesNotExist -> Just "No discount matches passed data."
    FPDiscountAlreadyEnabled -> Just "Some discount is already enabled."

instance IsHTTPError FPDiscountError where
  toErrorCode = \case
    FPDiscountDoesNotExist -> "FARE_POLICY_DISCOUNT_DOES_NOT_EXIST"
    FPDiscountAlreadyEnabled -> "FARE_POLICY_DISCOUNT_ALREADY_ENABLED"
  toHttpCode = \case
    FPDiscountDoesNotExist -> E400
    FPDiscountAlreadyEnabled -> E400

instance IsAPIError FPDiscountError

data FareProductError
  = NoFareProduct
  deriving (Generic, Eq, Show, FromJSON, ToJSON, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FareProductError

instance IsBaseError FareProductError where
  toMessage NoFareProduct = Just "No fare product matches passed data."

instance IsHTTPError FareProductError where
  toErrorCode NoFareProduct = "NO_FARE_PRODUCT"
  toHttpCode NoFareProduct = E400

instance IsAPIError FareProductError

data AllocationError
  = EmptyDriverPool
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AllocationError

instance IsBaseError AllocationError

instance IsHTTPError AllocationError where
  toErrorCode EmptyDriverPool = "EMPTY_DRIVER_POOL"

instance IsAPIError AllocationError

data DriverInformationError
  = DriverInfoNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverInformationError

instance IsBaseError DriverInformationError

instance IsHTTPError DriverInformationError where
  toErrorCode DriverInfoNotFound = "DRIVER_INFORMATON_NOT_FOUND"

instance IsAPIError DriverInformationError

data ProductsError
  = ProductsNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ProductsError

instance IsBaseError ProductsError

instance IsHTTPError ProductsError where
  toErrorCode = \case
    ProductsNotFound -> "PRODUCTS_NOT_FOUND"
  toHttpCode = \case
    ProductsNotFound -> E500

instance IsAPIError ProductsError

newtype ShardMappingError = ShardMappingError Text
  deriving (Show, Typeable)

instance IsBaseError ShardMappingError where
  toMessage (ShardMappingError msg) = Just msg

instanceExceptionWithParent 'BaseException ''ShardMappingError

data SAPDispatchError = SAPCategoryTotalsShapeMismatch Text
  deriving (Show, Typeable)

instance IsBaseError SAPDispatchError where
  toMessage = \case
    SAPCategoryTotalsShapeMismatch cat ->
      Just $ "SAP dispatch: category/totals shape mismatch for category " <> cat

instanceExceptionWithParent 'BaseException ''SAPDispatchError

data BlockReasonFlag = CancellationRateWeekly | CancellationRateDaily | CancellationRate | CancellationRateEvents | ByDashboard | ExtraFareDaily | ExtraFareWeekly | DrunkAndDriveViolation | DocumentExpiry | PickupStall | DocumentInvalid | LowRating | ExtraFareEvents deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(mkBeamInstancesForEnum ''BlockReasonFlag)

data BlockErrorPayload = BlockErrorPayload
  { blockExpiryTime :: Maybe UTCTime,
    blockReason :: Maybe BlockReasonFlag,
    -- free-form reason authored by the dashboard operator or behaviour rule
    -- (e.g. offence counts in a time window); shown to the driver as-is
    blockReasonDescription :: Maybe Text
  }
  deriving (Eq, Show, IsBecknAPIError)

instance ToJSON BlockErrorPayload where
  toJSON (BlockErrorPayload expiryTime reason reasonDescription) =
    object
      [ "blockExpiryTime" .= expiryTime,
        "blockReason" .= reason,
        "blockReasonDescription" .= reasonDescription
      ]

-- ByDashboard reasons are ops-internal (may name allegations or complainants),
-- so the driver only gets the generic operations-team copy for those.
mkBlockErrorPayload :: Maybe UTCTime -> Maybe BlockReasonFlag -> Maybe Text -> BlockErrorPayload
mkBlockErrorPayload expiryTime reason reasonDescription =
  BlockErrorPayload
    { blockExpiryTime = expiryTime,
      blockReason = reason,
      blockReasonDescription = if reason == Just ByDashboard then Nothing else reasonDescription
    }

-- | Why the wallet blocks going online. Only MIN_BALANCE (the service tier's minimum) is produced;
--   DUES_LIMIT is kept so the type still encodes as a string tag.
data WalletBlockReason = MIN_BALANCE | DUES_LIMIT
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data WalletBalanceBelowMinimumPayload = WalletBalanceBelowMinimumPayload
  { balance :: HighPrecMoney,
    requiredBalance :: HighPrecMoney,
    shortfall :: HighPrecMoney,
    reason :: WalletBlockReason,
    autopayActive :: Bool,
    nextAutopayRechargeAt :: Maybe UTCTime
  }
  deriving (Eq, Show, IsBecknAPIError)

instance ToJSON WalletBalanceBelowMinimumPayload where
  toJSON (WalletBalanceBelowMinimumPayload walletBalance required walletShortfall blockReason isAutopayActive nextRechargeAt) =
    object
      [ "balance" .= walletBalance,
        "requiredBalance" .= required,
        "shortfall" .= walletShortfall,
        "reason" .= blockReason,
        "autopayActive" .= isAutopayActive,
        "nextAutopayRechargeAt" .= nextRechargeAt
      ]

data DriverError
  = DriverAccountDisabled
  | DriverWithoutVehicle Text
  | NoPlanSelected Text
  | NoActivePrepaidPlan Text
  | DriverAccountBlocked BlockErrorPayload
  | -- | A blocked driver changing their driving license: the same code and payload, with its own message.
    DriverBlockedForLicenseChange BlockErrorPayload
  | DriverAccountAlreadyBlocked
  | DriverUnsubscribed
  | DriverNotFound Text
  | DriverEmailNotFound Text
  | DriverMobileAlreadyExists Text
  | DriverEmailAlreadyExists Text
  | DriverReferralCodeNotGenerated
  | DriverAlreadyLinkedWithVehicle Text
  | FleetOwnerAccountBlocked
  | AccountBlocked
  | DriverActivityUpdateInProgress Text
  | InsufficientAirportBalance HighPrecMoney HighPrecMoney
  | DriverNotEnabledForAirport
  | DriverAirportAlreadyBlocked
  | AvailableForRidesNotEnabled
  | AvailableForRidesDailyLimitExceeded Int
  | UnacceptedMandatoryPolicies [Common.PolicyType]
  | AvailableForRidesNotIdleEnough Int
  | WalletBalanceBelowMinimum WalletBalanceBelowMinimumPayload
  | FleetPlanNotSelected Text
  | FleetWalletBalanceBelowMinimum WalletBalanceBelowMinimumPayload
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverError

instance IsBaseError DriverError where
  toMessage DriverAccountDisabled = Just "Driver account has been disabled. He can't go online and receive ride offers in this state."
  toMessage (DriverWithoutVehicle personId) = Just $ "Driver with id = " <> personId <> " has no linked vehicle"
  toMessage (NoPlanSelected personId) = Just $ "Driver with id = " <> personId <> " has not selected any plan"
  toMessage (NoActivePrepaidPlan personId) = Just $ "Driver with id = " <> personId <> " has no active prepaid subscription with sufficient balance. Please recharge to go online."
  toMessage (DriverAccountBlocked _) = Just "Driver account has been blocked."
  toMessage (DriverBlockedForLicenseChange _) = Just "Your Account Is Blocked. Contact Support To Change Your License."
  toMessage DriverAccountAlreadyBlocked = Just "Driver account has been already blocked."
  toMessage DriverUnsubscribed = Just "Driver has been unsubscibed from platform. Pay pending amount to subscribe back."
  toMessage (DriverNotFound phoneNo) = Just $ "No Driver is found Registered  with this phone number = " <> phoneNo
  toMessage (DriverEmailNotFound personId) = Just $ "Driver email not found driverId = " <> personId
  toMessage (DriverMobileAlreadyExists phoneNo) = Just $ "Mobile number " <> phoneNo <> " already exists with another user."
  toMessage (DriverEmailAlreadyExists email) = Just $ "Email " <> email <> " already exists with another user."
  toMessage DriverReferralCodeNotGenerated = Just "Not able to generate driver referral code"
  toMessage (DriverAlreadyLinkedWithVehicle vehicleNo) = Just $ "Driver is already linked with vehicle " <> vehicleNo
  toMessage FleetOwnerAccountBlocked = Just "Fleet Owner account has been blocked."
  toMessage AccountBlocked = Just "Account has been blocked."
  toMessage (DriverActivityUpdateInProgress driverId) = Just $ "Driver activity update is already in progress for driverId: " <> driverId <> ". Please try again later."
  toMessage (InsufficientAirportBalance required available) = Just $ "Insufficient airport entry fee balance. Required: " <> show required <> ", Available: " <> show available <> ". Please recharge before starting this ride."
  toMessage DriverNotEnabledForAirport = Just "Driver is not enabled for airport rides"
  toMessage DriverAirportAlreadyBlocked = Just "Driver is already blocked for airport rides."
  toMessage AvailableForRidesNotEnabled = Just "Available for rides is not enabled for this city."
  toMessage (AvailableForRidesDailyLimitExceeded dailyLimit) = Just $ "Available for rides can be used at most " <> show dailyLimit <> " times a day."
  toMessage (UnacceptedMandatoryPolicies types) = Just $ "Cannot go online: unaccepted mandatory policies: " <> T.intercalate ", " (map (T.pack . show) types)
  toMessage (AvailableForRidesNotIdleEnough minIdleMinutes) = Just $ "Available for rides can be turned on only after " <> show minIdleMinutes <> " minutes online without a ride request."
  toMessage (WalletBalanceBelowMinimum (WalletBalanceBelowMinimumPayload walletBalance required _ _ _ _)) = Just $ "Wallet balance " <> show walletBalance <> " is below the required " <> show required <> ". Recharge your wallet to go online."
  toMessage (FleetPlanNotSelected fleetOwnerId) = Just $ "Fleet with id = " <> fleetOwnerId <> " has not selected any plan. Ask your fleet owner to choose one to go online."
  toMessage (FleetWalletBalanceBelowMinimum (WalletBalanceBelowMinimumPayload walletBalance required _ _ _ _)) = Just $ "Fleet wallet balance " <> show walletBalance <> " is below the required " <> show required <> ". Ask your fleet owner to recharge the fleet wallet to go online."

instance IsHTTPError DriverError where
  toErrorCode = \case
    DriverAccountDisabled -> "DRIVER_ACCOUNT_DISABLED"
    DriverWithoutVehicle _ -> "DRIVER_WITHOUT_VEHICLE"
    NoPlanSelected _ -> "NO_PLAN_SELECTED"
    NoActivePrepaidPlan _ -> "NO_ACTIVE_PREPAID_PLAN"
    DriverAccountBlocked _ -> "DRIVER_ACCOUNT_BLOCKED"
    DriverBlockedForLicenseChange _ -> "DRIVER_ACCOUNT_BLOCKED"
    DriverAccountAlreadyBlocked -> "DRIVER_ACCOUNT_ALREADY_BLOCKED"
    DriverUnsubscribed -> "DRIVER_UNSUBSCRIBED"
    DriverNotFound _ -> "DRIVER_NOT_FOUND"
    DriverEmailNotFound _ -> "DRIVER_EMAIL_NOT_FOUND"
    DriverReferralCodeNotGenerated -> "DRIVER_REFERRAL_CODE_NOT_GENERATED"
    DriverAlreadyLinkedWithVehicle _ -> "DRIVER_ALREADY_LINKED"
    DriverMobileAlreadyExists _ -> "DRIVER_MOBILE_ALREADY_EXISTS"
    DriverEmailAlreadyExists _ -> "DRIVER_EMAIL_ALREADY_EXISTS"
    FleetOwnerAccountBlocked -> "FLEET_OWNER_ACCOUNT_BLOCKED"
    AccountBlocked -> "ACCOUNT_BLOCKED"
    DriverActivityUpdateInProgress _ -> "DRIVER_ACTIVITY_UPDATE_IN_PROGRESS"
    InsufficientAirportBalance _ _ -> "INSUFFICIENT_AIRPORT_BALANCE"
    DriverNotEnabledForAirport -> "DRIVER_NOT_ENABLED_FOR_AIRPORT"
    DriverAirportAlreadyBlocked -> "DRIVER_AIRPORT_ALREADY_BLOCKED"
    AvailableForRidesNotEnabled -> "AVAILABLE_FOR_RIDES_NOT_ENABLED"
    AvailableForRidesDailyLimitExceeded _ -> "AVAILABLE_FOR_RIDES_DAILY_LIMIT_EXCEEDED"
    UnacceptedMandatoryPolicies _ -> "UNACCEPTED_MANDATORY_POLICIES"
    AvailableForRidesNotIdleEnough _ -> "AVAILABLE_FOR_RIDES_NOT_IDLE_ENOUGH"
    WalletBalanceBelowMinimum _ -> "WALLET_BALANCE_BELOW_MINIMUM"
    FleetPlanNotSelected _ -> "FLEET_PLAN_NOT_SELECTED"
    FleetWalletBalanceBelowMinimum _ -> "FLEET_WALLET_BALANCE_BELOW_MINIMUM"
  toHttpCode = \case
    DriverAccountDisabled -> E403
    DriverWithoutVehicle _ -> E400
    NoPlanSelected _ -> E400
    NoActivePrepaidPlan _ -> E403
    DriverAccountBlocked _ -> E403
    DriverBlockedForLicenseChange _ -> E403
    DriverAccountAlreadyBlocked -> E403
    DriverUnsubscribed -> E403
    DriverNotFound _ -> E403
    DriverEmailNotFound _ -> E500
    DriverReferralCodeNotGenerated -> E400
    DriverAlreadyLinkedWithVehicle _ -> E403
    DriverMobileAlreadyExists _ -> E400
    DriverEmailAlreadyExists _ -> E400
    FleetOwnerAccountBlocked -> E403
    AccountBlocked -> E403
    DriverActivityUpdateInProgress _ -> E409
    InsufficientAirportBalance _ _ -> E402
    DriverNotEnabledForAirport -> E403
    DriverAirportAlreadyBlocked -> E403
    AvailableForRidesNotEnabled -> E400
    AvailableForRidesDailyLimitExceeded _ -> E429
    UnacceptedMandatoryPolicies _ -> E403
    AvailableForRidesNotIdleEnough _ -> E400
    WalletBalanceBelowMinimum _ -> E402
    FleetPlanNotSelected _ -> E400
    FleetWalletBalanceBelowMinimum _ -> E402

instance IsAPIError DriverError where
  toPayload (DriverAccountBlocked errorPayload) = toJSON errorPayload
  toPayload (DriverBlockedForLicenseChange errorPayload) = toJSON errorPayload
  toPayload (WalletBalanceBelowMinimum errorPayload) = toJSON errorPayload
  toPayload (FleetWalletBalanceBelowMinimum errorPayload) = toJSON errorPayload
  toPayload _ = Null

data DriverWalletError
  = PlatformAccountNotFound
  | DriverRideCreditAccountNotFound
  | WalletLedgerEntryFailed Text
  | WalletTopupLockFailed
  | WalletAccountNotFound Text
  | WalletBalanceUpdateFailed Text
  | InstantPayoutNotAllowed
  | LedgerHistoryRangeTooLong Int
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverWalletError

instance IsBaseError DriverWalletError where
  toMessage = \case
    PlatformAccountNotFound -> Just "Platform account not found for wallet operation."
    DriverRideCreditAccountNotFound -> Just "Driver RideCredit account not found."
    WalletLedgerEntryFailed msg -> Just $ "Wallet ledger entry failed: " <> msg
    WalletTopupLockFailed -> Just "Could not acquire lock for wallet topup. Please try again."
    WalletAccountNotFound msg -> Just $ "Wallet account not found: " <> msg
    WalletBalanceUpdateFailed msg -> Just $ "Wallet balance update failed: " <> msg
    InstantPayoutNotAllowed -> Just "Instant payouts are not available for your account in this city."
    LedgerHistoryRangeTooLong maxDays -> Just $ "Date range cannot exceed " <> show maxDays <> " days."

instance IsHTTPError DriverWalletError where
  toErrorCode = \case
    PlatformAccountNotFound -> "PLATFORM_ACCOUNT_NOT_FOUND"
    DriverRideCreditAccountNotFound -> "DRIVER_RIDECREDIT_ACCOUNT_NOT_FOUND"
    WalletLedgerEntryFailed _ -> "WALLET_LEDGER_ENTRY_FAILED"
    WalletTopupLockFailed -> "WALLET_TOPUP_LOCK_FAILED"
    WalletAccountNotFound _ -> "WALLET_ACCOUNT_NOT_FOUND"
    WalletBalanceUpdateFailed _ -> "WALLET_BALANCE_UPDATE_FAILED"
    InstantPayoutNotAllowed -> "INSTANT_PAYOUT_NOT_ALLOWED"
    LedgerHistoryRangeTooLong _ -> "LEDGER_HISTORY_RANGE_TOO_LONG"
  toHttpCode = \case
    WalletTopupLockFailed -> E429
    InstantPayoutNotAllowed -> E400
    LedgerHistoryRangeTooLong _ -> E400
    _ -> E500

instance IsAPIError DriverWalletError

data AadhaarError
  = AadhaarAlreadyVerified
  | TransactionIdNotFound
  | AadhaarAlreadyLinked
  | AadhaarDataAlreadyPresent
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AadhaarError

instance IsBaseError AadhaarError where
  toMessage AadhaarAlreadyVerified = Just " Driver aadhar is already verified."
  toMessage TransactionIdNotFound = Just " transaction id not found for this verification"
  toMessage AadhaarAlreadyLinked = Just "aadhaar number is already linked"
  toMessage AadhaarDataAlreadyPresent = Just "aadhaar data is already present for this driver"

instance IsHTTPError AadhaarError where
  toErrorCode = \case
    AadhaarAlreadyVerified -> "AADHAAR_ALREADY_VERIFIED"
    TransactionIdNotFound -> "TRANSACTION_ID_NOT_FOUND"
    AadhaarAlreadyLinked -> "AADHAAR_ALREADY_LINKED"
    AadhaarDataAlreadyPresent -> "AADHAAR_DATA_ALREADY_PRESENT"
  toHttpCode = \case
    AadhaarAlreadyVerified -> E400
    TransactionIdNotFound -> E400
    AadhaarAlreadyLinked -> E400
    AadhaarDataAlreadyPresent -> E400

instance IsAPIError AadhaarError

--
newtype OfferError
  = NotAllowedExtraFee Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OfferError

instance IsBaseError OfferError where
  toMessage (NotAllowedExtraFee x) = Just $ "Not allowed extra fee: " <> x

instance IsHTTPError OfferError where
  toErrorCode = \case
    NotAllowedExtraFee {} -> "EXTRA_FEE_NOT_ALLOWED"
  toHttpCode = \case
    NotAllowedExtraFee {} -> E400

instance IsAPIError OfferError

newtype SearchRequestErrorARDU
  = SearchRequestNotRelevant Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SearchRequestErrorARDU

instance IsBaseError SearchRequestErrorARDU where
  toMessage (SearchRequestNotRelevant _) = Just "Search request no longer relevant"

instance IsHTTPError SearchRequestErrorARDU where
  toErrorCode = \case
    SearchRequestNotRelevant _ -> "SEARCH_REQUEST_NOT_RELEVANT"
  toHttpCode = \case
    SearchRequestNotRelevant _ -> E400

instance IsAPIError SearchRequestErrorARDU

--
data DriverQuoteError
  = FoundActiveQuotes
  | DriverOnRide
  | DriverQuoteNotFound Text
  | DriverQuoteExpired
  | NoSearchRequestForDriver
  | RideRequestAlreadyAccepted
  | CancelSearchLockNotAcquired
  | RideRequestAlreadyAcceptedOrCancelled Text
  | DriverAlreadyQuoted Text
  | QuoteAlreadyRejected
  | UnexpectedResponseValue
  | NoActiveRidePresent
  | RecentActiveRide
  | DriverTransactionTryAgain (Maybe Text)
  | CustomerDestinationUpdated
  | CustomerCancelled
  | ScheduledRideOverlapConflict
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverQuoteError

instance IsBaseError DriverQuoteError where
  toMessage FoundActiveQuotes = Just "Failed to offer quote, there are other active quotes from this driver"
  toMessage DriverOnRide = Just "Unable to offer a quote while being on ride"
  toMessage (DriverQuoteNotFound dqId) = Just $ "Driver quote not found with id:-" <> show dqId
  toMessage DriverQuoteExpired = Just "Driver quote expired"
  toMessage NoSearchRequestForDriver = Just "No search request for this driver"
  toMessage RideRequestAlreadyAccepted = Just "Ride request already accepted by other driver"
  toMessage CancelSearchLockNotAcquired = Just "Cancel search could not acquire the init/cancel lock; an init or another cancel is in progress."
  toMessage (RideRequestAlreadyAcceptedOrCancelled srfd) = Just $ "Ride request already accepted by other driver or cancelled:-" <> show srfd
  toMessage (DriverAlreadyQuoted stId) = Just $ "Driver already quoted for stId:-" <> show stId
  toMessage QuoteAlreadyRejected = Just "Quote Already Rejected"
  toMessage UnexpectedResponseValue = Just "The response type is unexpected"
  toMessage NoActiveRidePresent = Just "No active ride is present for this driver registered with given vehicle Number"
  toMessage RecentActiveRide = Just "Cannot End Ride before 60 seconds"
  toMessage (DriverTransactionTryAgain driverId) = Just $ "Ongoing Transaction" <> maybe "" (<> "For DriverId") driverId <> ". Please try again later."
  toMessage CustomerDestinationUpdated = Just "Customer destination updated"
  toMessage CustomerCancelled = Just "Customer cancelled the ride request"
  toMessage ScheduledRideOverlapConflict = Just "Cannot accept this scheduled ride: it conflicts with an existing ride commitment"

instance IsHTTPError DriverQuoteError where
  toErrorCode = \case
    FoundActiveQuotes -> "FOUND_ACTIVE_QUOTES"
    DriverOnRide -> "DRIVER_ON_RIDE"
    DriverQuoteNotFound _ -> "DRIVER_QUOTE_NOT_FOUND"
    DriverQuoteExpired -> "QUOTE_EXPIRED"
    NoSearchRequestForDriver -> "NO_SEARCH_REQUEST_FOR_DRIVER"
    RideRequestAlreadyAccepted -> "RIDE_REQUEST_ALREADY_ACCEPTED"
    CancelSearchLockNotAcquired -> "CANCEL_SEARCH_LOCK_NOT_ACQUIRED"
    RideRequestAlreadyAcceptedOrCancelled _ -> "RIDE_REQUEST_ALREADY_ACCEPTED_OR_CANCELLED"
    DriverAlreadyQuoted _ -> "DRIVER_ALREADY_QUOTED"
    QuoteAlreadyRejected -> "QUOTE_ALREADY_REJECTED"
    UnexpectedResponseValue -> "UNEXPECTED_RESPONSE_VALUE"
    NoActiveRidePresent -> "NO_ACTIVE_RIDE_PRESENT"
    RecentActiveRide -> "RECENT_ACTIVE_RIDE"
    DriverTransactionTryAgain _ -> "DRIVER_TRANSACTION_TRY_AGAIN"
    CustomerDestinationUpdated -> "CUSTOMER_DESTINATION_UPDATED"
    CustomerCancelled -> "CUSTOMER_CANCELLED"
    ScheduledRideOverlapConflict -> "SCHEDULED_RIDE_OVERLAP_CONFLICT"

  toHttpCode = \case
    FoundActiveQuotes -> E400
    DriverOnRide -> E400
    DriverQuoteNotFound _ -> E400
    DriverQuoteExpired -> E400
    NoSearchRequestForDriver -> E400
    RideRequestAlreadyAccepted -> E400
    CancelSearchLockNotAcquired -> E400
    RideRequestAlreadyAcceptedOrCancelled _ -> E409
    DriverAlreadyQuoted _ -> E409
    QuoteAlreadyRejected -> E400
    UnexpectedResponseValue -> E400
    NoActiveRidePresent -> E400
    RecentActiveRide -> E400
    DriverTransactionTryAgain _ -> E409
    CustomerDestinationUpdated -> E400
    CustomerCancelled -> E400
    ScheduledRideOverlapConflict -> E409

instance IsAPIError DriverQuoteError

newtype RideCancellationError
  = DriverCancellationNotAllowedOnRide Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RideCancellationError

instance IsBaseError RideCancellationError where
  toMessage (DriverCancellationNotAllowedOnRide rideId) = Just $ "Cancellation by driver is not allowed for this ride:-" <> rideId

instance IsHTTPError RideCancellationError where
  toErrorCode (DriverCancellationNotAllowedOnRide _) = "DRIVER_CANCELLATION_NOT_ALLOWED_ON_RIDE"
  toHttpCode (DriverCancellationNotAllowedOnRide _) = E403

instance IsAPIError RideCancellationError

data FleetDriverSettingsError
  = AreaPreferenceDisabledByFleet
  | NoAutoAcceptTierForVehicle
  | -- One generic code for every locked preference, carrying the driver-facing message. A new
    -- DriverPreference reuses it, so neither the backend case nor the app needs a per-preference branch.
    DriverPreferenceLocked Text
  | InvalidPreferencePolicy Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FleetDriverSettingsError

instance IsBaseError FleetDriverSettingsError where
  toMessage = \case
    AreaPreferenceDisabledByFleet -> Just "Area preference is disabled by your fleet"
    NoAutoAcceptTierForVehicle -> Just "The driver's vehicle serves no tier with auto-accept in this city"
    DriverPreferenceLocked msg -> Just msg
    InvalidPreferencePolicy reason -> Just reason

instance IsHTTPError FleetDriverSettingsError where
  toErrorCode = \case
    AreaPreferenceDisabledByFleet -> "AREA_PREFERENCE_DISABLED_BY_FLEET"
    NoAutoAcceptTierForVehicle -> "NO_AUTO_ACCEPT_TIER_FOR_VEHICLE"
    DriverPreferenceLocked _ -> "DRIVER_PREFERENCE_LOCKED"
    InvalidPreferencePolicy _ -> "INVALID_PREFERENCE_POLICY"
  toHttpCode = \case
    AreaPreferenceDisabledByFleet -> E400
    NoAutoAcceptTierForVehicle -> E400
    DriverPreferenceLocked _ -> E400
    InvalidPreferencePolicy _ -> E400

instance IsAPIError FleetDriverSettingsError

data FareParametersError
  = FareParametersNotFound Text
  | FareParametersDoNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FareParametersError

instance IsHTTPError FareParametersError where
  toErrorCode = \case
    FareParametersNotFound _ -> "FARE_PARAMETERS_NOT_FOUND"
    FareParametersDoNotExist _ -> "FARE_PARAMETERS_DO_NOT_EXIST"
  toHttpCode = \case
    FareParametersNotFound _ -> E500
    FareParametersDoNotExist _ -> E400

instance IsAPIError FareParametersError

instance IsBaseError FareParametersError where
  toMessage = \case
    FareParametersNotFound fareParamsId -> Just $ "FareParameters with fareParametersId \"" <> show fareParamsId <> "\" not found."
    FareParametersDoNotExist rideId -> Just $ "FareParameters for ride \"" <> show rideId <> "\" do not exist."

data DocumentVerificationConfigError
  = DocumentVerificationConfigNotFound Text Text
  | DocumentVerificationConfigDoesNotExist Text Text
  | DocumentVerificationConfigAlreadyExists Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DocumentVerificationConfigError

instance IsBaseError DocumentVerificationConfigError where
  toMessage (DocumentVerificationConfigNotFound merchantOperatingCityId doctype) =
    Just $
      "DocumentVerificationConfig with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" and docType \"" <> show doctype <> "\" not found."
  toMessage (DocumentVerificationConfigDoesNotExist merchantOperatingCityId doctype) =
    Just $
      "DocumentVerificationConfig with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" and docType \"" <> show doctype <> "\" does not exist."
  toMessage (DocumentVerificationConfigAlreadyExists merchantOperatingCityId doctype) =
    Just $
      "DocumentVerificationConfig with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" and docType \"" <> show doctype <> "\" already exists."

instance IsHTTPError DocumentVerificationConfigError where
  toErrorCode = \case
    DocumentVerificationConfigNotFound {} -> "ONBOARDING_DOCUMENT_CONFIG_NOT_FOUND"
    DocumentVerificationConfigDoesNotExist {} -> "ONBOARDING_DOCUMENT_CONFIG_DOES_NOT_EXIST"
    DocumentVerificationConfigAlreadyExists {} -> "ONBOARDING_DOCUMENT_CONFIG_ALREADY_EXISTS"
  toHttpCode = \case
    DocumentVerificationConfigNotFound {} -> E500
    DocumentVerificationConfigDoesNotExist {} -> E400
    DocumentVerificationConfigAlreadyExists {} -> E400

instance IsAPIError DocumentVerificationConfigError

newtype IssueReportError
  = IssueReportDoNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''IssueReportError

instance IsBaseError IssueReportError where
  toMessage = \case
    IssueReportDoNotExist issueReportId -> Just $ "IssueReport with issueReportId \"" <> show issueReportId <> "\" do not exist."

instance IsHTTPError IssueReportError where
  toErrorCode (IssueReportDoNotExist _) = "ISSUE_REPORT_DO_NOT_EXIST"
  toHttpCode (IssueReportDoNotExist _) = E400

instance IsAPIError IssueReportError

data IssueOptionError
  = IssueOptionNotFound Text
  | IssueOptionDoNotExist Text
  | IssueOptionInvalid Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''IssueOptionError

instance IsBaseError IssueOptionError where
  toMessage = \case
    IssueOptionNotFound issueOptionId -> Just $ "IssueOption with issueOptionId \"" <> show issueOptionId <> "\" not found."
    IssueOptionDoNotExist issueOptionId -> Just $ "IssueOption with issueOptionId \"" <> show issueOptionId <> "\" do not exist."
    IssueOptionInvalid issueOptionId issueCategoryId -> Just $ "IssueOption with issueOptionId \"" <> show issueOptionId <> "\" not linked to IssueCategory with issueCategoryId \"" <> show issueCategoryId <> "\"."

instance IsHTTPError IssueOptionError where
  toErrorCode = \case
    IssueOptionNotFound _ -> "ISSUE_OPTION_NOT_FOUND"
    IssueOptionDoNotExist _ -> "ISSUE_OPTION_DO_NOT_EXIST"
    IssueOptionInvalid _ _ -> "ISSUE_OPTION_INVALID"

  toHttpCode = \case
    IssueOptionNotFound _ -> E500
    IssueOptionDoNotExist _ -> E400
    IssueOptionInvalid _ _ -> E400

instance IsAPIError IssueOptionError

data IssueCategoryError
  = IssueCategoryNotFound Text
  | IssueCategoryDoNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''IssueCategoryError

instance IsBaseError IssueCategoryError where
  toMessage = \case
    IssueCategoryNotFound issueCategoryId -> Just $ "IssueCategory with issueCategoryId \"" <> show issueCategoryId <> "\" not found."
    IssueCategoryDoNotExist issueCategoryId -> Just $ "IssueCategory with issueCategoryId \"" <> show issueCategoryId <> "\" do not exist."

instance IsHTTPError IssueCategoryError where
  toErrorCode = \case
    IssueCategoryNotFound _ -> "ISSUE_CATEGORY_NOT_FOUND"
    IssueCategoryDoNotExist _ -> "ISSUE_CATEGORY_DO_NOT_EXIST"
  toHttpCode = \case
    IssueCategoryNotFound _ -> E500
    IssueCategoryDoNotExist _ -> E400

instance IsAPIError IssueCategoryError

data MediaFileError
  = FileSizeExceededError Text
  | FileDoNotExist Text
  | FileFormatNotSupported Text
  | MismatchDataError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MediaFileError

instance IsHTTPError MediaFileError where
  toErrorCode = \case
    FileSizeExceededError _ -> "FILE_SIZE_EXCEEDED"
    FileDoNotExist _ -> "FILE_DO_NOT_EXIST"
    FileFormatNotSupported _ -> "FILE_FORMAT_NOT_SUPPORTED"
    MismatchDataError _ -> "MISMATCH_DATA_ERROR"
  toHttpCode = \case
    FileSizeExceededError _ -> E400
    FileDoNotExist _ -> E400
    FileFormatNotSupported _ -> E400
    MismatchDataError _ -> E400

instance IsAPIError MediaFileError

instance IsBaseError MediaFileError where
  toMessage = \case
    FileSizeExceededError fileSize -> Just $ "Filesize is " <> fileSize <> " Bytes, which is more than the allowed 10MB limit."
    FileDoNotExist fileId -> Just $ "MediaFile with fileId \"" <> show fileId <> "\" do not exist."
    FileFormatNotSupported fileFormat -> Just $ "MediaFile with fileFormat \"" <> show fileFormat <> "\" not supported."
    MismatchDataError dataMismatch -> Just $ "Data mismatch: " <> dataMismatch

newtype SosError
  = SosIdDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SosError

instance IsBaseError SosError where
  toMessage (SosIdDoesNotExist sosId) = Just $ "SOS with id \"" <> sosId <> "\" does not exist."

instance IsHTTPError SosError where
  toErrorCode (SosIdDoesNotExist _) = "SOS_ID_DOES_NOT_EXIST"
  toHttpCode (SosIdDoesNotExist _) = E404

instance IsAPIError SosError

newtype DriverIntelligentPoolConfigError
  = DriverIntelligentPoolConfigNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverIntelligentPoolConfigError

instance IsBaseError DriverIntelligentPoolConfigError where
  toMessage (DriverIntelligentPoolConfigNotFound merchantOperatingCityId) =
    Just $
      "DriverIntelligentPoolConfig with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" not found."

instance IsHTTPError DriverIntelligentPoolConfigError where
  toErrorCode = \case
    DriverIntelligentPoolConfigNotFound {} -> "DRIVER_INTELLIGENT_POOL_CONFIG_NOT_FOUND"
  toHttpCode = \case
    DriverIntelligentPoolConfigNotFound {} -> E500

instance IsAPIError DriverIntelligentPoolConfigError

data DriverPoolConfigError
  = DriverPoolConfigDoesNotExist Text Meters
  | DriverPoolConfigAlreadyExists Text Meters
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverPoolConfigError

instance IsBaseError DriverPoolConfigError where
  toMessage (DriverPoolConfigDoesNotExist merchantOperatingCityId tripDistance) =
    Just $
      "DriverPoolConfig with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" and tripDistance " <> show tripDistance <> " does not exist."
  toMessage (DriverPoolConfigAlreadyExists merchantOperatingCityId tripDistance) =
    Just $
      "DriverPoolConfig with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" and tripDistance " <> show tripDistance <> " already exists."

instance IsHTTPError DriverPoolConfigError where
  toErrorCode = \case
    DriverPoolConfigDoesNotExist {} -> "DRIVER_POOL_CONFIG_DOES_NOT_EXIST"
    DriverPoolConfigAlreadyExists {} -> "DRIVER_POOL_CONFIG_ALREADY_EXISTS"
  toHttpCode = \case
    DriverPoolConfigDoesNotExist {} -> E400
    DriverPoolConfigAlreadyExists {} -> E400

instance IsAPIError DriverPoolConfigError

newtype VehicleRegCertError = VehicleRegCertNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''VehicleRegCertError

instance IsBaseError VehicleRegCertError where
  toMessage = \case
    VehicleRegCertNotFound vehicleNo -> Just $ "Fleet-driver association with vehicle no. \"" <> show vehicleNo <> "\"not found. "

instance IsHTTPError VehicleRegCertError where
  toErrorCode = \case
    VehicleRegCertNotFound _ -> "VEHICLE_REG_CERT_NOT_FOUND"
  toHttpCode = \case
    VehicleRegCertNotFound _ -> E400

instance IsAPIError VehicleRegCertError

data SearchTryError
  = SearchTryNotFound Text
  | SearchTryDoesNotExist Text
  | SearchTryExpired
  | SearchTryCancelled Text
  | SearchTryEstimatedFareChanged
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SearchTryError

instance IsBaseError SearchTryError where
  toMessage = \case
    SearchTryNotFound searchTryId -> Just $ "Search try with searchTryId \"" <> show searchTryId <> "\"not found. "
    SearchTryDoesNotExist searchTryId -> Just $ "No search try matches passed data \"<>" <> show searchTryId <> "\"."
    SearchTryCancelled searchTryId -> Just $ "Search try with searchTryId \"<>" <> show searchTryId <> "\" was cancelled."
    SearchTryEstimatedFareChanged -> Just "Search try estimated fare changed."
    _ -> Nothing

instance IsHTTPError SearchTryError where
  toErrorCode = \case
    SearchTryNotFound _ -> "SEARCH_TRY_NOT_FOUND"
    SearchTryDoesNotExist _ -> "SEARCH_TRY_DOES_NOT_EXIST"
    SearchTryExpired -> "SEARCH_TRY_EXPIRED"
    SearchTryCancelled _ -> "SEARCH_TRY_CANCELLED"
    SearchTryEstimatedFareChanged -> "SEARCH_TRY_ESTIMATED_FARE_CHANGED"
  toHttpCode = \case
    SearchTryNotFound _ -> E500
    SearchTryDoesNotExist _ -> E400
    SearchTryExpired -> E400
    SearchTryCancelled _ -> E403
    SearchTryEstimatedFareChanged -> E503

instance IsAPIError SearchTryError

data EstimateError
  = EstimateNotFound Text
  | EstimateDoesNotExist Text
  | EstimateCancelled Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''EstimateError

instance IsBaseError EstimateError where
  toMessage = \case
    EstimateNotFound estimateId -> Just $ "Estimate with estimateId \"" <> show estimateId <> "\"not found. "
    EstimateDoesNotExist estimateId -> Just $ "No estimate matches passed data \"<>" <> show estimateId <> "\"."
    EstimateCancelled estimateId -> Just $ "Estimate with estimateId \"<>" <> show estimateId <> "\" was cancelled. "

instance IsHTTPError EstimateError where
  toErrorCode = \case
    EstimateNotFound _ -> "ESTIMATE_NOT_FOUND"
    EstimateDoesNotExist _ -> "ESTIMATE_DOES_NOT_EXIST"
    EstimateCancelled _ -> "ESTIMATE_CANCELLED"
  toHttpCode = \case
    EstimateNotFound _ -> E500
    EstimateDoesNotExist _ -> E400
    EstimateCancelled _ -> E403

instance IsAPIError EstimateError

data NegotiatedFareError
  = -- | quoteId, offered fare, minimum acceptable, maximum acceptable
    NegotiatedFareNotAcceptable Text HighPrecMoney HighPrecMoney HighPrecMoney
  deriving (Eq, Show)

instanceExceptionWithParent 'HTTPException ''NegotiatedFareError

instance IsBaseError NegotiatedFareError where
  toMessage = \case
    NegotiatedFareNotAcceptable quoteId offered minAcceptable maxAcceptable ->
      Just $ "Negotiated fare " <> show offered <> " for quoteId \"" <> quoteId <> "\" is outside the acceptable range [" <> show minAcceptable <> ", " <> show maxAcceptable <> "]."

instance IsHTTPError NegotiatedFareError where
  toErrorCode = \case
    NegotiatedFareNotAcceptable {} -> "NEGOTIATED_FARE_NOT_ACCEPTABLE" -- TODO: swap for ONDC spec numeric code once confirmed
  toHttpCode = \case
    NegotiatedFareNotAcceptable {} -> E400

instance IsAPIError NegotiatedFareError

instance IsBecknAPIError NegotiatedFareError where
  toType _ = DOMAIN_ERROR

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

data DriverHomeLocationError
  = DriverHomeLocationNotFound Text
  | DriverHomeLocationDoesNotExist Text
  | DriverHomeLocationLimitReached
  | DriverHomeLocationUpdateWhileActiveError
  | DriverHomeLocationDeleteWhileActiveError
  | DriverHomeLocationUpdateBeforeTime
  | DriverHomeLocationOutsideServiceArea
  | NewLocationTooCloseToPreviousHomeLocation
  | DriverHomeLocationDoesNotBelongToDriver
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverHomeLocationError

instance IsBaseError DriverHomeLocationError where
  toMessage = \case
    DriverHomeLocationNotFound driverHomeLocationId -> Just $ "Driver home location with id \"" <> show driverHomeLocationId <> "\" not found."
    DriverHomeLocationDoesNotExist driverHomeLocationId -> Just $ "No driver home location matches passed data \"<>" <> show driverHomeLocationId <> "\"."
    DriverHomeLocationLimitReached -> Just "Driver home location limit already reached."
    DriverHomeLocationUpdateWhileActiveError -> Just "Cannot Update Driver Home Location while Go To feature is active."
    DriverHomeLocationDeleteWhileActiveError -> Just "Cannot Delete Driver Home Location while Go To feature is active."
    DriverHomeLocationUpdateBeforeTime -> Just "Driver trying to update home location before time."
    DriverHomeLocationOutsideServiceArea -> Just "Driver home location outside service area."
    NewLocationTooCloseToPreviousHomeLocation -> Just "New location too close to a previously added home location."
    DriverHomeLocationDoesNotBelongToDriver -> Just "Driver home location does not belong to this driver."

instance IsHTTPError DriverHomeLocationError where
  toErrorCode = \case
    DriverHomeLocationNotFound _ -> "DRIVER_HOME_LOCATION_NOT_FOUND"
    DriverHomeLocationDoesNotExist _ -> "DRIVER_HOME_LOCATION_DOES_NOT_EXIST"
    DriverHomeLocationLimitReached -> "DRIVER_HOME_LOCATION_LIMIT_REACHED"
    DriverHomeLocationUpdateWhileActiveError -> "DRIVER_HOME_LOCATION_UPDATE_WHILE_ACTIVE_ERROR"
    DriverHomeLocationDeleteWhileActiveError -> "DRIVER_HOME_LOCATION_DELETE_WHILE_ACTIVE_ERROR"
    DriverHomeLocationUpdateBeforeTime -> "DRIVER_HOME_LOCATION_UPDATE_BEFORE_TIME"
    DriverHomeLocationOutsideServiceArea -> "DRIVER_HOME_LOCATION_OUTSIDE_SERVICE_AREA"
    NewLocationTooCloseToPreviousHomeLocation -> "NEW_LOCATION_TOO_CLOSE_TO_PREVIOUS_HOME_LOCATION"
    DriverHomeLocationDoesNotBelongToDriver -> "DRIVER_HOME_LOCATION_DOES_NOT_BELONG_TO_DRIVER"
  toHttpCode = \case
    DriverHomeLocationNotFound _ -> E500
    DriverHomeLocationDoesNotExist _ -> E400
    DriverHomeLocationLimitReached -> E400
    DriverHomeLocationUpdateWhileActiveError -> E400
    DriverHomeLocationDeleteWhileActiveError -> E400
    DriverHomeLocationUpdateBeforeTime -> E400
    DriverHomeLocationOutsideServiceArea -> E400
    NewLocationTooCloseToPreviousHomeLocation -> E400
    DriverHomeLocationDoesNotBelongToDriver -> E400

instance IsAPIError DriverHomeLocationError

data DriverGoHomeRequestError
  = DriverGoHomeRequestErrorNotFound Text
  | DriverGoHomeRequestErrorDoesNotExist Text
  | DriverGoHomeRequestDailyUsageLimitReached
  | DriverGoHomeRequestAlreadyActive
  | DriverGoHomeRequestNotPresent
  | GoHomeFeaturePermanentlyDisabled
  | DriverGoHomeRequestRideInProgress
  | DriverCloseToHomeLocation
  | CannotEnableGoHomeForDifferentCity
  | GoHomeRequestInProgress
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverGoHomeRequestError

instance IsBaseError DriverGoHomeRequestError where
  toMessage = \case
    DriverGoHomeRequestErrorNotFound goHomeReqId -> Just $ "Driver GoHome request with id \"" <> show goHomeReqId <> "\" not found."
    DriverGoHomeRequestErrorDoesNotExist goHomeReqId -> Just $ "No driver GoHome request matches passed data \"<>" <> show goHomeReqId <> "\"."
    DriverGoHomeRequestDailyUsageLimitReached -> Just "GoHome feature daily usage limit reached."
    DriverGoHomeRequestAlreadyActive -> Just "GoHome feature is already active."
    DriverGoHomeRequestNotPresent -> Just "GoHome feature is not activated"
    GoHomeFeaturePermanentlyDisabled -> Just "GoHome feature is permanently disabled."
    DriverGoHomeRequestRideInProgress -> Just "A ride is already in progress for this GoHome request."
    DriverCloseToHomeLocation -> Just "Driver is close to home location."
    CannotEnableGoHomeForDifferentCity -> Just "Cannot Enable Go To For a Location outside currentCity."
    GoHomeRequestInProgress -> Just "A Go Home request is already in progress."

instance IsHTTPError DriverGoHomeRequestError where
  toErrorCode = \case
    DriverGoHomeRequestErrorNotFound _ -> "DRIVER_GO_HOME_REQUEST_NOT_FOUND"
    DriverGoHomeRequestErrorDoesNotExist _ -> "DRIVER_GO_HOME_REQUEST_DOES_NOT_EXIST"
    DriverGoHomeRequestDailyUsageLimitReached -> "DRIVER_GO_HOME_REQUEST_DAILY_USAGE_LIMIT_REACHED"
    DriverGoHomeRequestAlreadyActive -> "DRIVER_GO_HOME_REQUEST_ALREADY_ACTIVE"
    DriverGoHomeRequestNotPresent -> "DRIVER_GO_HOME_REQUEST_NOT_PRESENT"
    GoHomeFeaturePermanentlyDisabled -> "GO_HOME_FEATURE_PERMANENTLY_DISABLED"
    DriverGoHomeRequestRideInProgress -> "DRIVER_GO_HOME_REQUEST_RIDE_IN_PROGRESS"
    DriverCloseToHomeLocation -> "DRIVER_CLOSE_TO_HOME_LOCATION"
    CannotEnableGoHomeForDifferentCity -> "CANNOT_ENABLE_GO_HOME_FOR_DIFFERENT_CITY"
    GoHomeRequestInProgress -> "GO_HOME_REQUEST_IN_PROGRESS"
  toHttpCode = \case
    DriverGoHomeRequestErrorNotFound _ -> E500
    DriverGoHomeRequestErrorDoesNotExist _ -> E400
    DriverGoHomeRequestDailyUsageLimitReached -> E400
    DriverGoHomeRequestAlreadyActive -> E400
    DriverGoHomeRequestNotPresent -> E400
    GoHomeFeaturePermanentlyDisabled -> E400
    DriverGoHomeRequestRideInProgress -> E400
    DriverCloseToHomeLocation -> E400
    CannotEnableGoHomeForDifferentCity -> E400
    GoHomeRequestInProgress -> E400

instance IsAPIError DriverGoHomeRequestError

data SubscriptionError
  = PlanNotFound Text
  | MandateNotFound Text
  | ActiveMandateExists Text
  | ActiveMandateDoNotExist Text
  | InActiveMandateDoNotExist Text
  | InvalidPaymentMode
  | OngoingManualPayment
  | NoCurrentPlanForDriver Text
  | NoDriverPlanForMandate Text
  | NoSubscriptionConfigForService Text Text
  | InvalidAutoPayStatus
  | PlanMigrationNotAllowed Text
  | PlanCityMismatch Text
  | DeprecatedPlanMigration Text
  | SamePlanMigration
  | PlanServiceMismatch
  | PlanVehicleCategoryMismatch
  | EmptyDriverIdList
  | DriverIdListExceeded
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SubscriptionError

instance IsBaseError SubscriptionError where
  toMessage = \case
    PlanNotFound planId -> Just $ "Plan with planId \"" <> show planId <> "\"not found."
    MandateNotFound mandateId -> Just $ "Mandate with mandateId \"" <> show mandateId <> "\"not found."
    ActiveMandateExists driverId -> Just $ "mandate already exists for driverId \"" <> show driverId <> "\""
    ActiveMandateDoNotExist driverId -> Just $ "no mandate exist for driverId \"" <> show driverId <> "\""
    InActiveMandateDoNotExist driverId -> Just $ "no inactive mandate exist for driverId \"" <> show driverId <> "\""
    NoCurrentPlanForDriver driverId -> Just $ "No plan exists for driverId \"" <> show driverId <> "\""
    NoDriverPlanForMandate mandateId -> Just $ "No plan exists for mandateId \"" <> show mandateId <> "\""
    InvalidPaymentMode -> Just "Invalid payment method"
    InvalidAutoPayStatus -> Just "Invalid auto pay status"
    OngoingManualPayment -> Just "There is ongoing manual payment pls wait"
    NoSubscriptionConfigForService merchantOperatingCityId serviceName -> Just $ "No subscription config exists for merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" and serviceName \"" <> show serviceName <> "\""
    PlanMigrationNotAllowed reason -> Just $ "Plan migration not allowed: " <> show reason
    PlanCityMismatch planId -> Just $ "Plan does not belong to the authorized city: " <> show planId
    DeprecatedPlanMigration planId -> Just $ "Cannot migrate drivers to a deprecated plan: " <> show planId
    SamePlanMigration -> Just "Current and new plan cannot be the same"
    PlanServiceMismatch -> Just "Plans must have the same service name"
    PlanVehicleCategoryMismatch -> Just "Plans must have the same vehicle category"
    EmptyDriverIdList -> Just "Driver IDs list cannot be empty"
    DriverIdListExceeded -> Just "Driver IDs list cannot exceed 500"

instance IsHTTPError SubscriptionError where
  toErrorCode = \case
    PlanNotFound _ -> "PLAN_NOT_FOUND"
    MandateNotFound _ -> "MANDATE_NOT_FOUND"
    ActiveMandateExists _ -> "ACTIVE_MANDATE_EXISTS"
    ActiveMandateDoNotExist _ -> "NO_ACTIVE_MANDATE_EXIST"
    InActiveMandateDoNotExist _ -> "NO_INACTIVE_MANDATE_EXIST"
    NoCurrentPlanForDriver _ -> "NO_PLAN_FOR_DRIVER"
    NoDriverPlanForMandate _ -> "NO_DRIVER_PLAN_FOR_MANDATE"
    InvalidPaymentMode -> "INVALID_PAYMENT_MODE"
    InvalidAutoPayStatus -> "INVALID_AUTO_PAY_STATUS"
    OngoingManualPayment -> "ONGOING_PAYMENT_EXECUTION"
    NoSubscriptionConfigForService _ _ -> "NO_SUBSCRIPTION_CONFIG_FOR_SERVICE"
    PlanMigrationNotAllowed _ -> "PLAN_MIGRATION_NOT_ALLOWED"
    PlanCityMismatch _ -> "PLAN_CITY_MISMATCH"
    DeprecatedPlanMigration _ -> "DEPRECATED_PLAN_MIGRATION"
    SamePlanMigration -> "SAME_PLAN_MIGRATION"
    PlanServiceMismatch -> "PLAN_SERVICE_MISMATCH"
    PlanVehicleCategoryMismatch -> "PLAN_VEHICLE_CATEGORY_MISMATCH"
    EmptyDriverIdList -> "EMPTY_DRIVER_ID_LIST"
    DriverIdListExceeded -> "DRIVER_ID_LIST_EXCEEDED"
  toHttpCode = \case
    PlanNotFound _ -> E500
    MandateNotFound _ -> E500
    ActiveMandateExists _ -> E400
    ActiveMandateDoNotExist _ -> E400
    InActiveMandateDoNotExist _ -> E400
    InvalidPaymentMode -> E400
    InvalidAutoPayStatus -> E400
    NoCurrentPlanForDriver _ -> E500
    NoDriverPlanForMandate _ -> E500
    OngoingManualPayment -> E400
    NoSubscriptionConfigForService _ _ -> E500
    PlanMigrationNotAllowed _ -> E400
    PlanCityMismatch _ -> E400
    DeprecatedPlanMigration _ -> E400
    SamePlanMigration -> E400
    PlanServiceMismatch -> E400
    PlanVehicleCategoryMismatch -> E400
    EmptyDriverIdList -> E400
    DriverIdListExceeded -> E400

instance IsAPIError SubscriptionError

data FleetErrors
  = FleetOwnerVehicleMismatchError Text
  | VehicleBelongsToAnotherFleet
  | VehicleNotPartOfFleet
  | DriverNotPartOfFleet
  | DriverNotPartOfOperator
  | DriverNotActiveWithFleet
  | UserAlreadyExists Text
  | FleetSearchParamNotSupported
  | DriverNotFleetDriver
  | DriverHasNoActiveFleetAssociation
  | DriverAlreadyLinkedWithFleet
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FleetErrors

instance IsBaseError FleetErrors where
  toMessage = \case
    FleetOwnerVehicleMismatchError fleetOwnerId -> Just $ "Vehicle does not belong to fleet owner with id " <> show fleetOwnerId
    VehicleBelongsToAnotherFleet -> Just "Vehicle is already part of another fleet"
    VehicleNotPartOfFleet -> Just "Vehicle is not part of any fleet"
    DriverNotPartOfFleet -> Just "Driver is not part of the fleet"
    DriverNotPartOfOperator -> Just "Driver is not part of the operator"
    DriverNotActiveWithFleet -> Just "Driver is not active with the fleet"
    UserAlreadyExists userId -> Just $ "User with id " <> show userId <> " already exists"
    FleetSearchParamNotSupported -> Just "Fleet Owner can only search with vehicleNumber, personId, walletId or mobileNumber"
    DriverNotFleetDriver -> Just "Driver is not onboarded as a FLEET_DRIVER"
    DriverHasNoActiveFleetAssociation -> Just "Driver has no active fleet association"
    DriverAlreadyLinkedWithFleet -> Just "Driver is enabled and already linked with an active fleet association"

instance IsHTTPError FleetErrors where
  toErrorCode = \case
    FleetOwnerVehicleMismatchError _ -> "FLEET_OWNER_AND_VEHICLE_MISMATCH"
    VehicleBelongsToAnotherFleet -> "FLEET_OWNER_AND_VEHICLE_MISMATCH"
    VehicleNotPartOfFleet -> "VEHICLE_NOT_PART_OF_FLEET"
    DriverNotPartOfFleet -> "DRIVER_NOT_PART_OF_FLEET"
    DriverNotPartOfOperator -> "DRIVER_NOT_PART_OF_OPERATOR"
    DriverNotActiveWithFleet -> "DRIVER_NOT_ACTIVE_WITH_FLEET"
    UserAlreadyExists _ -> "USER_ALREADY_EXISTS"
    FleetSearchParamNotSupported -> "FLEET_SEARCH_PARAM_NOT_SUPPORTED"
    DriverNotFleetDriver -> "DRIVER_NOT_FLEET_DRIVER"
    DriverHasNoActiveFleetAssociation -> "DRIVER_HAS_NO_ACTIVE_FLEET_ASSOCIATION"
    DriverAlreadyLinkedWithFleet -> "DRIVER_ALREADY_LINKED_WITH_FLEET"
  toHttpCode = \case
    FleetOwnerVehicleMismatchError _ -> E400
    VehicleBelongsToAnotherFleet -> E400
    VehicleNotPartOfFleet -> E400
    DriverNotPartOfFleet -> E400
    DriverNotPartOfOperator -> E400
    DriverNotActiveWithFleet -> E400
    UserAlreadyExists _ -> E400
    FleetSearchParamNotSupported -> E400
    DriverNotFleetDriver -> E400
    DriverHasNoActiveFleetAssociation -> E400
    DriverAlreadyLinkedWithFleet -> E400

instance IsAPIError FleetErrors

-- | verb, detail, invariant code -- a guard refused the action on the target.
newtype OnboardingGuardError = OnboardingActionNotAllowed (Text, Text, Text)
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OnboardingGuardError

instance IsBaseError OnboardingGuardError where
  toMessage (OnboardingActionNotAllowed (verb, detail, invariant)) = Just $ verb <> " not allowed: " <> detail <> " [" <> invariant <> "]"

instance IsHTTPError OnboardingGuardError where
  toErrorCode (OnboardingActionNotAllowed _) = "ONBOARDING_ACTION_NOT_ALLOWED"
  toHttpCode _ = E400

instance IsAPIError OnboardingGuardError

data OverlayError
  = OverlayKeyAndUdfNotFound Text
  | OverlayKeyNotFound Text
  | OverlayKeyAndUdfAlreadyPresent Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OverlayError

instance IsBaseError OverlayError where
  toMessage = \case
    OverlayKeyAndUdfNotFound overlayKeyAndUdf -> Just $ "Overlay Key and Udf \"" <> show overlayKeyAndUdf <> "\" not found. "
    OverlayKeyNotFound overlayKey -> Just $ "Overlay Key\"" <> overlayKey <> "\" not found. "
    OverlayKeyAndUdfAlreadyPresent overlayKeyAndUdf -> Just $ "Overlay Key and Udf \"" <> show overlayKeyAndUdf <> "\" already present."

instance IsHTTPError OverlayError where
  toErrorCode = \case
    OverlayKeyAndUdfNotFound _ -> "OVERLAY_KEY_AND_UDF_NOT_FOUND"
    OverlayKeyNotFound _ -> "OVERLAY_KEY_NOT_FOUND"
    OverlayKeyAndUdfAlreadyPresent _ -> "OVERLAY_KEY_AND_UDF_ALREADY_PRESENT"
  toHttpCode = \case
    OverlayKeyAndUdfNotFound _ -> E400
    OverlayKeyNotFound _ -> E400
    OverlayKeyAndUdfAlreadyPresent _ -> E400

instance IsAPIError OverlayError

data DashboardSMSError
  = VolunteerMessageSendingLimitExceeded Text
  | DriverMessageReceivingLimitExceeded Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DashboardSMSError

instance IsBaseError DashboardSMSError where
  toMessage = \case
    VolunteerMessageSendingLimitExceeded channel -> Just $ "Volunteer message Sending limit exceeded for channel : " <> channel
    DriverMessageReceivingLimitExceeded channel -> Just $ "Drivers' message receiving limit exceeded for channel : " <> channel

instance IsHTTPError DashboardSMSError where
  toErrorCode = \case
    VolunteerMessageSendingLimitExceeded _ -> "VOLUNTEER_MESSAGE_SENDING_LIMIT_EXCEEDED"
    DriverMessageReceivingLimitExceeded _ -> "DRIVER_MESSAGE_RECEIVING_LIMIT_EXCEEDED"
  toHttpCode = \case
    VolunteerMessageSendingLimitExceeded _ -> E400
    DriverMessageReceivingLimitExceeded _ -> E400

instance IsAPIError DashboardSMSError

data DriverCoinError
  = CoinServiceUnavailable Text
  | InsufficientCoins Text Int
  | CoinConversionToCash Text Int Int
  | CoinUsedForConverting Text Int Int
  | NonBulkUploadCoinFunction Text
  | CoinInfoTranslationNotFound Text Text
  | NoPlanAgaintsDriver Text
  | DriverIncentiveCoinConfigNotModified
  deriving (Generic, Eq, Show, FromJSON, ToJSON, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverCoinError

instance IsBaseError DriverCoinError where
  toMessage = \case
    CoinServiceUnavailable merchantId -> Just ("Coin Service is not available for merchantId " <> show merchantId <> ".")
    InsufficientCoins driverId coins -> Just ("Insufficient coin balance for driverId : " <> show driverId <> ". Given coins value is : " <> show coins <> ".")
    CoinConversionToCash driverId coins val -> Just ("Atleast " <> show val <> " coins is required for conversion driverId : " <> show driverId <> ". Given coins value is : " <> show coins <> ".")
    CoinUsedForConverting driverId coins val -> Just ("Coins used for converting to cash should be multiple of " <> show val <> " for driverId : " <> show driverId <> ". Given coins value is : " <> show coins <> ".")
    CoinInfoTranslationNotFound key lang -> Just $ "Coin info translation not found for " <> key <> " in " <> lang <> " language."
    NonBulkUploadCoinFunction eventFunction -> Just ("Coin function " <> show eventFunction <> " is not bulk upload function.")
    NoPlanAgaintsDriver driverId -> Just ("No plan found against driverId " <> show driverId <> ".")
    DriverIncentiveCoinConfigNotModified -> Just "Driver incentive coin config is not modified."

instance IsHTTPError DriverCoinError where
  toErrorCode = \case
    CoinServiceUnavailable _ -> "COIN_SERVICE_UNAVAILABLE"
    InsufficientCoins _ _ -> "INSUFFICIENT_COINS"
    CoinConversionToCash _ _ val -> "ATLEAST_" <> show val <> "_COINS_REQUIRED_FOR_CONVERSION"
    CoinUsedForConverting _ _ val -> "COINS_USED_FOR_CONVERTING_TO_CASH_SHOULD_BE_MULTIPLE_OF_" <> show val
    NonBulkUploadCoinFunction _ -> "NON_BULK_UPLOAD_COIN_FUNCTION"
    CoinInfoTranslationNotFound _ _ -> "COIN_INFO_TRANSLATION_NOT_FOUND"
    NoPlanAgaintsDriver _ -> "NO_PLAN_AGAINST_DRIVER"
    DriverIncentiveCoinConfigNotModified -> "DRIVER_INCENTIVE_COIN_CONFIG_NOT_MODIFIED"
  toHttpCode = \case
    CoinServiceUnavailable _ -> E400
    InsufficientCoins _ _ -> E400
    CoinConversionToCash _ _ _ -> E400
    CoinUsedForConverting _ _ _ -> E400
    NonBulkUploadCoinFunction _ -> E400
    CoinInfoTranslationNotFound _ _ -> E400
    NoPlanAgaintsDriver _ -> E400
    DriverIncentiveCoinConfigNotModified -> E304

instance IsAPIError DriverCoinError

data DriverReferralError
  = InvalidReferralCode Text
  | DriverNotFoundForReferralCode Text
  deriving (Generic, Eq, Show, FromJSON, ToJSON, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverReferralError

instance IsBaseError DriverReferralError where
  toMessage = \case
    InvalidReferralCode referralCode -> Just ("Invalid referral code " <> show referralCode <> ".")
    DriverNotFoundForReferralCode referralCode -> Just ("Driver not found for referral code " <> show referralCode <> ".")

instance IsHTTPError DriverReferralError where
  toErrorCode = \case
    InvalidReferralCode _ -> "INVALID_REFERRAL_CODE"
    DriverNotFoundForReferralCode _ -> "DRIVER_NOT_FOUND_FOR_REFERRAL_CODE"
  toHttpCode = \case
    InvalidReferralCode _ -> E400
    DriverNotFoundForReferralCode _ -> E400

instance IsAPIError DriverReferralError

data RiderDetailsError
  = RiderDetailsNotFound Text
  | RiderDetailsDoNotExist Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RiderDetailsError

instance IsBaseError RiderDetailsError where
  toMessage = \case
    (RiderDetailsNotFound riderDetailId) -> Just $ "RideDetails with rideDetailsId \"" <> show riderDetailId <> "\" not found. "
    (RiderDetailsDoNotExist entity entityData) -> Just $ "RiderDetails not found for " <> entity <> " " <> entityData

instance IsHTTPError RiderDetailsError where
  toErrorCode _ = "RIDER_DETAILS_NOT_FOUND"
  toHttpCode _ = E500

instance IsAPIError RiderDetailsError

data RentalError
  = OdometerReadingRequired Text
  | EndRideOtpRequired Text
  | InvalidEndOdometerReading
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RentalError

instance IsBaseError RentalError where
  toMessage = \case
    OdometerReadingRequired tripCategory -> Just $ "Odometer Readings are required for " <> tripCategory <> " ride."
    EndRideOtpRequired tripCategory -> Just $ "End Ride OTP is required to end a " <> tripCategory <> " ride."
    InvalidEndOdometerReading -> Just "End odometer reading cannot be larger than start odometer reading."

instance IsHTTPError RentalError where
  toErrorCode = \case
    OdometerReadingRequired _ -> "ODOMETER_READING_REQUIRED"
    EndRideOtpRequired _ -> "END_RIDE_OTP_REQUIRED"
    InvalidEndOdometerReading -> "INVALID_END_ODOMETER_READING"

  toHttpCode _ = E400

instance IsAPIError RentalError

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

data LmsError
  = LmsModuleTranslationNotFound Text Language
  | LmsVideoNotFound Text Text
  | LmsVideoTranslationNotFound Text Language
  | LmsQuestionTranslationNotFound Text Language
  | LmsModuleNotFound Text
  | LmsDriverModuleCompletionEntryNotFound Text Text
  | LmsQuestionNotFound Text Language
  | LmsQuestionNotFoundForModule Text Text
  | LmsCorrectOptionNotFound Text Language
  | NotAbleToDecodeTheOptionsInLms
  | NotEnoughQuestionsForModuleCompletionCriteria Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''LmsError

instance IsBaseError LmsError where
  toMessage = \case
    LmsModuleTranslationNotFound moduleId language -> Just $ "Module Translation Not found for moduleId :" <> moduleId <> "- and Language:" <> show language
    LmsVideoNotFound videoId moduleId -> Just $ "LMS video not found with videoId " <> videoId <> "- and moduleId:" <> moduleId
    LmsVideoTranslationNotFound videoId language -> Just $ "Video Translation Not found for videoId :" <> videoId <> "- and Language:" <> show language
    LmsQuestionTranslationNotFound questionId language -> Just $ "Question Translation Not found for questionId :" <> questionId <> "- and Language:" <> show language
    LmsModuleNotFound moduleId -> Just $ "Module not found with id : " <> moduleId
    LmsDriverModuleCompletionEntryNotFound moduleId personId -> Just $ "Driver module completion entry not found with module id : " <> moduleId <> " - and driver Id : " <> personId
    LmsQuestionNotFound questionId language -> Just $ "Lms Question not found with id : " <> questionId <> " with language : " <> show language
    LmsQuestionNotFoundForModule questionId moduleId -> Just $ "Lms Question not found with id : " <> questionId <> "for module with id : " <> moduleId
    LmsCorrectOptionNotFound questionId language -> Just $ "Correct Option not found for question : " <> questionId <> " and language :" <> show language
    NotAbleToDecodeTheOptionsInLms -> Just $ "Not able to deocde the options in lms question information table"
    NotEnoughQuestionsForModuleCompletionCriteria moduleId -> Just $ "Not enough question for module completion criteria for module: " <> moduleId

instance IsHTTPError LmsError where
  toErrorCode = \case
    LmsModuleTranslationNotFound _moduleId _language -> "LMS_MODULE_TRANSLATION_NOT_FOUND"
    LmsVideoNotFound _ _ -> "LMS_VIDEO_NOT_FOUND"
    LmsVideoTranslationNotFound _videoId _language -> "LMS_VIDEO_TRANSLATION_NOT_FOUND"
    LmsQuestionTranslationNotFound _questionId _language -> "LMS_QUESTION_TRANSLATION_NOT_FOUND"
    LmsModuleNotFound _moduleId -> "LMS_MODULE_NOT_FOUND"
    LmsDriverModuleCompletionEntryNotFound _ _ -> "LMS_DRIVER_MODULE_COMPLETION_ENTRY_NOT_FOUND"
    LmsQuestionNotFound _questionId _ -> "LMS_QUESTION_NOT_FOUND"
    LmsQuestionNotFoundForModule _ _ -> "LMS_QUESTION_NOT_FOUND_FOR_MODULE"
    LmsCorrectOptionNotFound _questionid _ -> "LMS_CORRECT_OPTION_NOT_FOUND"
    NotAbleToDecodeTheOptionsInLms -> "NOT_ABLE_TO_DECODE_THE_OPTIONS_FIELD_IN_QUESTION_INFORMATION"
    NotEnoughQuestionsForModuleCompletionCriteria _ -> "NOT_ENOUGH_QUESTIONS_FOR_MOUDLE_COMPLETION_CRITERIA"

  toHttpCode _ = E400

instance IsAPIError LmsError

------------ OAuth Errors ------------

data OAuthError = FailedToVerifyIdToken Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OAuthError

instance IsBaseError OAuthError where
  toMessage = \case
    FailedToVerifyIdToken provider -> Just $ "Failed to verify identity token with " <> show provider

instance IsHTTPError OAuthError where
  toErrorCode = \case
    FailedToVerifyIdToken provider -> "OAUTH_ERROR_" <> provider
  toHttpCode = \case
    FailedToVerifyIdToken _ -> E401

instance IsAPIError OAuthError

data DriverOnboardingError
  = ImageValidationExceedLimit Text
  | ImageValidationFailed
  | ImageNotReadable
  | ImageLowQuality
  | ImageInvalidType Text Text
  | ImageDocumentNumberMismatch Text Text
  | PanGstNumberMismatch
  | GstLegalNameNotFound
  | ImageExtractionFailed
  | OCRExtractionFailed Text
  | ImageNotFound Text
  | ImageAccessDenied Text
  | ImageNotValid Text
  | DocumentArchived Text
  | ImageNotBelongsToPerson Text
  | FaceMatchFailed
  | DriverAlreadyLinked
  | DLAlreadyLinked
  | DLHolderOnRide
  | DLHolderBlocked
  | DLAlreadyUpdated
  | RCAlreadyLinked
  | RCAlreadyUpdated
  | RCLimitReached Int
  | RCDoesNotExist Text
  | RCNotFound Text
  | RCNotLinked
  | RCMandatory Text
  | ActiveRCNotFound
  | RCVehicleOnRide
  | RCBlocked
  | RCActiveOnOtherAccount
  | RCOtherDriverOnRide
  | RCOtherDriverRecentRide
  | RCOtherDriverAccountNew
  | RCActivationDriverOnRide
  | RCActivationDriverNotEnabled
  | RCActivationRCNotApproved
  | RCActivationRCNotValid
  | RCActivationRCNotLinked
  | RCActivationRCNotInFleet
  | RCTakeoverPhotoRequired
  | RCTakeoverAppUpdateRequired
  | RCTakeoverVerificationStale
  | RCTakeoverNoClash
  | RCTakeoverCheckUnavailable
  | RCTakeoverPhotoHitsLimit Int
  | RCActivationAutoTakeoverRefused
  | RCDataMismatch Text
  | VehicleIsNotRegistered
  | InvalidOperatingCity Text
  | GenerateAadhaarOtpExceedLimit Text
  | RCActivationFailedPaymentDue Text
  | RCDependentDocExpired Text
  | DLInvalid
  | PanInvalid
  | GstInvalid
  | VehicleServiceTierNotFound Text
  | DocumentUnderManualReview Text
  | DocumentVerificationInProgress Text
  | SelfieReuploadNotAllowed Text Documents.VerificationStatus
  | DocumentAlreadyValidated Text
  | InvalidWebhookPayload Text Text
  | InvalidReviewStatus Text Text
  | InvalidImageType Text Text
  | ImageNotFoundForWorkflowId Text
  | PanAlreadyLinked
  | GstAlreadyLinked
  | GstDuplicateAcrossDrivers Text
  | GstInUseBySameRoleDriver Text
  | DriverGstAlreadyVerified Text
  | UdyamAlreadyLinked
  | RCNotLinkedWithFleet
  | RCAssociationNotFound
  | DriverSSNNotFound Text
  | DriverDLNotFound Text
  | DriverBankAccountNotFound Text
  | DriverChargesDisabled Text
  | DocumentAlreadyLinkedToAnotherDriver Text
  | UniqueDocumentFieldsAlreadyLinked Text [(Text, Text, Text)]
  | UnsyncedImageNotFound
  | DocumentAlreadyInSync
  | NotValidatedUisngFrontendSDK
  | InvalidDocumentType Text
  | DriverOnboardingVehicleCategoryNotFound
  | HyperVergeWebhookPayloadRecordNotFound Text
  | DocumentNotFound Text
  | DuplicateWebhookReceived
  | WebhookAuthFailed
  | RCBlockedByAnotherAccount
  | DigiLockerVerificationInProgress
  | DigiLockerDocumentsBeingVerified
  | DigiLockerPullRequired
  | DigiLockerEmptyStateParameter
  | DigiLockerOAuthError Text Text
  | DigiLockerMissingAuthorizationCode
  | DigiLockerEmptyAuthorizationCode
  | DigiLockerInvalidStateParameter
  | DigiLockerNotEnabled
  | DigiLockerTokenExchangeFailed
  | DigiLockerNoActiveSession
  | DigiLockerSessionExpired
  | DigiLockerSessionUnauthorized
  | DigiLockerMissingAccessToken
  | DigiLockerUnsupportedDocumentType Text
  | DigiLockerMismatchedMerchantContext
  | DigiLockerOperationFailed Text
  | DigiLockerInvalidDriverAge
  | DigiLockerInvalidVehicleCategory Text
  | DigiLockerAllDocumentsVerified
  deriving (Show, Eq, Read, Ord, Generic, FromJSON, ToJSON, ToSchema, IsBecknAPIError)

instance IsBaseError DriverOnboardingError where
  toMessage = \case
    ImageValidationExceedLimit id_ -> Just $ "Number of validation try exceed for person \"" <> id_ <> "\"."
    ImageValidationFailed -> Just "Validation of Image failed."
    ImageNotReadable -> Just "Image is not readable."
    ImageLowQuality -> Just "Image quality is not good"
    ImageInvalidType provided actual ->
      if actual == ""
        then Just $ "We couldn't detect a valid " <> provided <> " in the uploaded image. Please ensure the document is clearly visible and try again."
        else Just $ "The uploaded image appears to be a " <> actual <> " instead of a " <> provided <> ". Please upload a clear photo of your " <> provided <> "."
    ImageDocumentNumberMismatch a b -> Just $ "Document number \"" <> a <> "\" in image is not matching with input \"" <> b <> "\"."
    PanGstNumberMismatch -> Just "PAN and GST do not belong to the same entity. Please re-upload the document."
    GstLegalNameNotFound -> Just "Legal name not found in the GSTIN verification response."
    ImageExtractionFailed -> Just "Image extraction failed"
    OCRExtractionFailed msg -> Just msg
    ImageNotFound id_ -> Just $ "Image with imageId \"" <> id_ <> "\" not found."
    ImageAccessDenied id_ -> Just $ "Access denied for image with imageId \"" <> id_ <> "\"."
    ImageNotValid id_ -> Just $ "Image with imageId \"" <> id_ <> "\" is not valid."
    DocumentArchived id_ -> Just $ "Document with imageId \"" <> id_ <> "\" can no longer be read. Please upload it again."
    ImageNotBelongsToPerson id_ -> Just $ "Image with imageId \"" <> id_ <> "\" belongs to another person/entity."
    FaceMatchFailed -> Just "Face match failed. The photo on this document does not match your selfie. Please re-upload."
    DriverAlreadyLinked -> Just "Document is already linked with driver."
    DLAlreadyLinked -> Just "Driver License Is Already Linked With Another Driver."
    DLHolderOnRide -> Just "Driver License Is In Use On An Active Ride. Please Try Again Later."
    DLHolderBlocked -> Just "This License Is Blocked. Contact Support."
    DLAlreadyUpdated -> Just "No action required. Driver license is already linked to driver."
    RCAlreadyLinked -> Just "Vehicle RC not available."
    RCAlreadyUpdated -> Just "No action required. Vehicle RC is already linked to driver."
    InvalidOperatingCity city -> Just $ "Operating city \"" <> city <> "\" is invalid."
    GenerateAadhaarOtpExceedLimit id_ -> Just $ "Generate Aadhaar otp  try limit exceeded for person \"" <> id_ <> "\"."
    RCLimitReached limit -> Just $ "Linked RC limit exceed. Can't link more than " <> show limit <> " RCs."
    RCDoesNotExist rcId -> Just $ "No Vehicle Registration Certificate matches passed data \"" <> rcId <> "\" not exist."
    RCNotFound rcNo -> Just $ "Vehicle Registration Certificate with registration number " <> rcNo <> " not found."
    RCNotLinked -> Just $ "Vehicle Registration Certificate is not linked with driver."
    RCMandatory docType -> Just $ "Vehicle Registration Certificate number is mandatory for document \"" <> docType <> "\"."
    ActiveRCNotFound -> Just "Vehicle Registration Certificate is not active with any driver."
    VehicleIsNotRegistered -> Just " Vehicle is not Registered "
    RCVehicleOnRide -> Just "Vehicle on ride. Please try again later."
    RCBlocked -> Just "This vehicle registration certificate is blocked. Please contact support."
    RCActiveOnOtherAccount -> Just "RC active on another driver account."
    RCOtherDriverOnRide -> Just "This vehicle is on a ride with another driver account. Try again after that ride ends."
    RCOtherDriverRecentRide -> Just "This vehicle was used for a ride on another driver account recently. Try again later."
    RCOtherDriverAccountNew -> Just "This vehicle is active on a driver account that was created recently. Try again later."
    RCActivationDriverOnRide -> Just "Finish your current ride before switching to this vehicle."
    RCActivationDriverNotEnabled -> Just "Your account is not enabled yet. Complete onboarding before activating this vehicle."
    RCActivationRCNotApproved -> Just "This vehicle is not approved yet."
    RCActivationRCNotValid -> Just "This vehicle's RC is not verified yet."
    RCActivationRCNotLinked -> Just "This RC is not linked to your account. Upload it before activating."
    RCActivationRCNotInFleet -> Just "This vehicle does not belong to you or your fleet."
    RCTakeoverPhotoRequired -> Just "Take a photo of the vehicle to switch it to your account."
    RCTakeoverAppUpdateRequired -> Just "Update the app to switch to this vehicle."
    RCTakeoverVerificationStale -> Just "This vehicle's status changed. Take a new photo to continue."
    RCTakeoverNoClash -> Just "No photo is needed to switch to this vehicle."
    RCTakeoverCheckUnavailable -> Just "The vehicle photo check is unavailable right now. Try again later."
    RCTakeoverPhotoHitsLimit retryAfterSec -> Just $ "Hits limit reached. Try again in " <> show retryAfterSec <> " sec."
    RCActivationAutoTakeoverRefused -> Just "This vehicle is active on another driver account and was not switched automatically."
    RCDataMismatch fields -> Just $ "Submitted RC data does not match the approved Vehicle Registration Certificate. Mismatched fields: " <> fields <> "."
    RCActivationFailedPaymentDue id_ -> Just $ "cannot activate RC for person \"" <> id_ <> "\" Due to paymentDue."
    RCDependentDocExpired detail -> Just $ "RC dependent doc not valid : " <> detail
    DLInvalid -> Just "Contact Customer Support, class of vehicles is not supported"
    PanInvalid -> Just "Contact Customer Support, PAN card has been rejected"
    GstInvalid -> Just "Contact Customer Support, GST certificate has been rejected"
    VehicleServiceTierNotFound serviceTier -> Just $ "Service tier config not found for vehicle service tier \"" <> serviceTier <> "\"."
    DocumentUnderManualReview docName -> Just $ "Your " <> docName <> " is under manual review."
    DocumentVerificationInProgress docName -> Just $ "Another operation is already in progress for your " <> docName <> ". Please try again."
    SelfieReuploadNotAllowed docName status ->
      let reason = case status of
            Documents.VALID -> "already validated"
            Documents.MANUAL_VERIFICATION_REQUIRED -> "under manual review"
            _ -> "under verification"
       in Just $ "You can't update your selfie because your " <> docName <> " is " <> reason <> ". Please contact support if you need to make changes."
    DocumentAlreadyValidated docName -> Just $ "Your " <> docName <> " is already validated."
    InvalidWebhookPayload svcName errMsg -> Just $ "Unable to parse webhook payload from  " <> svcName <> ". Error: " <> errMsg
    InvalidReviewStatus svcName status -> Just $ "Invalid review status from svc : " <> svcName <> ". Value : " <> status
    InvalidImageType svcName imageType -> Just $ "Invalid image type from svc : " <> svcName <> ". Value : " <> imageType
    ImageNotFoundForWorkflowId workflowId -> Just $ "Image not found for workflowId : " <> workflowId
    PanAlreadyLinked -> Just "PAN already linked with driver."
    GstAlreadyLinked -> Just "GST already linked with driver."
    GstDuplicateAcrossDrivers driverId -> Just $ "GSTIN is already linked with multiple drivers (requested by driverId \"" <> driverId <> "\")."
    GstInUseBySameRoleDriver driverId -> Just $ "GSTIN is already linked with another driver of the same role (requested by driverId \"" <> driverId <> "\")."
    DriverGstAlreadyVerified driverId -> Just $ "Driver \"" <> driverId <> "\" already has a verified GST document."
    UdyamAlreadyLinked -> Just "Udyam already linked with driver."
    RCNotLinkedWithFleet -> Just "Vehicle Registration Certificate is not linked with Fleet."
    RCAssociationNotFound -> Just "RC association not found."
    DriverSSNNotFound id_ -> Just $ "Driver SSN not found for driverId \"" <> id_ <> "\"."
    DriverDLNotFound id_ -> Just $ "Driver DL not found for driverId \"" <> id_ <> "\"."
    DriverBankAccountNotFound _ -> Just $ "Driver Bank Account not found."
    DriverChargesDisabled _ -> Just $ "Bank account is not verified."
    DocumentAlreadyLinkedToAnotherDriver docName -> Just $ "Document Already linked to another driver " <> docName
    UniqueDocumentFieldsAlreadyLinked docName fields -> Just $ "Document Already linked to another driver " <> docName <> ": " <> T.intercalate ", " (map (\(_, fieldName, heldBy) -> fieldName <> " (held by " <> heldBy <> ")") fields)
    UnsyncedImageNotFound -> Just "Unsynced image not found"
    DocumentAlreadyInSync -> Just "Document already in sync"
    NotValidatedUisngFrontendSDK -> Just "Document not validated using frontend SDK"
    InvalidDocumentType docType -> Just $ "Document type send in the query is invalid or not supported!!!! query = " <> docType
    DriverOnboardingVehicleCategoryNotFound -> Just $ "Driver Onboarding Vehicle Catgeory Not Found"
    HyperVergeWebhookPayloadRecordNotFound reqId -> Just $ "Request id in Hyperverge webhook does not match any request id in HypervergeVerification table. RequestId : " <> reqId
    DocumentNotFound docId -> Just $ "Document not found with id: " <> docId
    DuplicateWebhookReceived -> Just "Multiple webhooks received for same request id."
    WebhookAuthFailed -> Just "Auth header data mismatch ocurred!!!!!!"
    RCBlockedByAnotherAccount -> Just "RC is Blocked By another Account"
    DigiLockerVerificationInProgress -> Just "DigiLocker verification already in progress. Please complete the current session or wait for it to expire."
    DigiLockerDocumentsBeingVerified -> Just "Documents are being verified. Please check status or wait for completion."
    DigiLockerPullRequired -> Just "Some documents require manual pull. Please complete the pull operation or wait for the session to expire."
    DigiLockerEmptyStateParameter -> Just "DigiLocker callback received with empty state parameter. Cannot identify driver session."
    DigiLockerOAuthError errorCode errorMsg -> Just $ "DigiLocker OAuth Error: " <> errorCode <> " - " <> errorMsg
    DigiLockerMissingAuthorizationCode -> Just "DigiLocker callback - Missing authorization code."
    DigiLockerEmptyAuthorizationCode -> Just "DigiLocker callback received with empty authorization code."
    DigiLockerInvalidStateParameter -> Just "Invalid or expired state parameter from DigiLocker. Please initiate a new DigiLocker session."
    DigiLockerNotEnabled -> Just "DigiLocker verification is not enabled for this merchant operating city."
    DigiLockerTokenExchangeFailed -> Just "Failed to obtain access token from DigiLocker. Please try again."
    DigiLockerNoActiveSession -> Just "No active DigiLocker session found. Please initiate DigiLocker first."
    DigiLockerSessionExpired -> Just "DigiLocker session has expired. Please initiate a new session."
    DigiLockerSessionUnauthorized -> Just "DigiLocker session is not authorized. Please complete the authorization flow."
    DigiLockerMissingAccessToken -> Just "DigiLocker session not authorized. Access token missing."
    DigiLockerUnsupportedDocumentType docType -> Just $ "Document type \"" <> docType <> "\" is not supported for DigiLocker pull operation. Only Driving License is supported."
    DigiLockerMismatchedMerchantContext -> Just "DigiLocker pull requested with mismatched merchant/city context. The request context does not match the session context."
    DigiLockerOperationFailed msg -> Just $ "DigiLocker operation failed: " <> msg
    DigiLockerInvalidDriverAge -> Just "Driver age must be between 18 and 80 years."
    DigiLockerInvalidVehicleCategory category -> Just $ "Invalid vehicle category for DigiLocker: " <> category <> ". Please select a valid category."
    DigiLockerAllDocumentsVerified -> Just "All documents are already verified. You should not be calling this API."

instance IsHTTPError DriverOnboardingError where
  toErrorCode = \case
    ImageValidationExceedLimit _ -> "IMAGE_VALIDATION_EXCEED_LIMIT"
    ImageValidationFailed -> "IMAGE_VALIDATION_FAILED"
    ImageNotReadable -> "IMAGE_NOT_READABLE"
    ImageLowQuality -> "IMAGE_LOW_QUALITY"
    ImageInvalidType _ _ -> "IMAGE_INVALID_TYPE"
    ImageDocumentNumberMismatch _ _ -> "IMAGE_DOCUMENT_NUMBER_MISMATCH"
    PanGstNumberMismatch -> "PAN_GST_NUMBER_MISMATCH"
    GstLegalNameNotFound -> "GST_LEGAL_NAME_NOT_FOUND"
    ImageExtractionFailed -> "IMAGE_EXTRACTION_FAILED"
    OCRExtractionFailed _ -> "OCR_EXTRACTION_FAILED"
    ImageNotFound _ -> "IMAGE_NOT_FOUND"
    ImageAccessDenied _ -> "IMAGE_ACCESS_DENIED"
    ImageNotValid _ -> "IMAGE_NOT_VALID"
    DocumentArchived _ -> "DOCUMENT_ARCHIVED"
    ImageNotBelongsToPerson _ -> "IMAGE_NOT_BELONGS_TO_PERSON"
    FaceMatchFailed -> "FACE_MATCH_FAILED"
    DriverAlreadyLinked -> "DRIVER_ALREADY_LINKED"
    DLAlreadyLinked -> "DL_ALREADY_LINKED"
    DLHolderOnRide -> "DL_HOLDER_ON_RIDE"
    DLHolderBlocked -> "DL_HOLDER_BLOCKED"
    DLAlreadyUpdated -> "DL_ALREADY_UPDATED"
    RCAlreadyLinked -> "RC_ALREADY_LINKED"
    RCAlreadyUpdated -> "RC_ALREADY_UPDATED"
    InvalidOperatingCity _ -> "OPERATING_CITY_INVALID"
    GenerateAadhaarOtpExceedLimit _ -> "GENERATE_AADHAAR_OTP_EXCEED_LIMIT"
    RCLimitReached _ -> "MAXIMUM_RC_LIMIT_REACHED"
    RCDoesNotExist _ -> "RC_DOES_NOT_EXIST"
    RCNotFound _ -> "RC_NOT_FOUND"
    RCNotLinked -> "RC_NOT_LINKED"
    RCMandatory _ -> "RC_MANDATORY"
    ActiveRCNotFound -> "ACTIVE_RC_NOT_FOUND"
    VehicleIsNotRegistered -> "VEHICLE_IS_NOT_REGISTERED"
    RCVehicleOnRide -> "RC_Vehicle_ON_RIDE"
    RCBlocked -> "RC_BLOCKED"
    RCActiveOnOtherAccount -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    -- RC activation errors keep the codes clients already branch on; the specific reason is in errorPayload.reasonCode.
    RCOtherDriverOnRide -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    RCOtherDriverRecentRide -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    RCOtherDriverAccountNew -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    RCActivationDriverOnRide -> "RC_Vehicle_ON_RIDE"
    RCActivationDriverNotEnabled -> "INVALID_REQUEST"
    RCActivationRCNotApproved -> "INVALID_REQUEST"
    RCActivationRCNotValid -> "INVALID_REQUEST"
    RCActivationRCNotLinked -> "INVALID_REQUEST"
    RCActivationRCNotInFleet -> "INVALID_REQUEST"
    RCTakeoverPhotoRequired -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    RCTakeoverAppUpdateRequired -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    RCTakeoverVerificationStale -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    RCTakeoverNoClash -> "INVALID_REQUEST"
    RCTakeoverCheckUnavailable -> "SERVICE_UNAVAILABLE"
    -- same code and status as the kernel's HitsLimitError, so older apps still show "Try again later"
    RCTakeoverPhotoHitsLimit _ -> "HITS_LIMIT_EXCEED"
    RCActivationAutoTakeoverRefused -> "RC_ACTIVE_ON_OTHER_ACCOUNT"
    RCDataMismatch _ -> "RC_DATA_MISMATCH"
    RCActivationFailedPaymentDue _ -> "RC_ACTIVATION_FAILED_PAYMENT_DUE"
    RCDependentDocExpired _ -> "RC_DEPENDENT_DOC_EXPIRED"
    DLInvalid -> "DL_INVALID"
    PanInvalid -> "PAN_INVALID"
    GstInvalid -> "GST_INVALID"
    VehicleServiceTierNotFound _ -> "VEHICLE_SERVICE_TIER_NOT_FOUND"
    DocumentUnderManualReview _ -> "DOCUMENT_UNDER_MANUAL_REVIEW"
    DocumentVerificationInProgress _ -> "DOCUMENT_VERIFICATION_IN_PROGRESS"
    SelfieReuploadNotAllowed _ _ -> "SELFIE_REUPLOAD_NOT_ALLOWED"
    DocumentAlreadyValidated _ -> "DOCUMENT_ALREADY_VALIDATED"
    InvalidWebhookPayload _ _ -> "INVALID_WEBHOOK_PAYLOAD"
    InvalidReviewStatus _ _ -> "INVALID_REVIEW_STATUS"
    InvalidImageType _ _ -> "INVALID_IMAGE_TYPE"
    ImageNotFoundForWorkflowId _ -> "IMAGE_NOT_FOUND_FOR_WORKFLOW_ID"
    PanAlreadyLinked -> "PAN_ALREADY_LINKED"
    GstAlreadyLinked -> "GST_ALREADY_LINKED"
    GstDuplicateAcrossDrivers _ -> "GST_DUPLICATE_ACROSS_DRIVERS"
    GstInUseBySameRoleDriver _ -> "GST_IN_USE_BY_SAME_ROLE_DRIVER"
    DriverGstAlreadyVerified _ -> "DRIVER_GST_ALREADY_VERIFIED"
    UdyamAlreadyLinked -> "UDYAM_ALREADY_LINKED"
    RCNotLinkedWithFleet -> "RC_NOT_LINKED_WITH_FLEET"
    RCAssociationNotFound -> "RC_ASSOCIATION_NOT_FOUND"
    DriverSSNNotFound _ -> "DRIVER_SSN_NOT_FOUND"
    DriverDLNotFound _ -> "DRIVER_DL_NOT_FOUND"
    DriverBankAccountNotFound _ -> "DRIVER_BANK_ACCOUNT_NOT_FOUND"
    DriverChargesDisabled _ -> "DRIVER_CHARGES_DISABLED"
    DocumentAlreadyLinkedToAnotherDriver _ -> "DOCUMENT_ALREADY_LINKED_TO_ANOTHER_DRIVER"
    UniqueDocumentFieldsAlreadyLinked _ _ -> "DOCUMENT_ALREADY_LINKED_TO_ANOTHER_DRIVER"
    UnsyncedImageNotFound -> "UNSYNCED_IMAGE_NOT_FOUND"
    DocumentAlreadyInSync -> "DOCUMENT_ALREADY_IN_SYNC"
    NotValidatedUisngFrontendSDK -> "DOCUMENT_NOT_VALIDATED_USING_FRONTEND_SDK"
    InvalidDocumentType _ -> "INAVLID_DOCUMENT_TYPE"
    DriverOnboardingVehicleCategoryNotFound -> "DRIVER_ONBOARDING_VEHICLE_CATEGORY_NOT_FOUND"
    HyperVergeWebhookPayloadRecordNotFound _ -> "HYPERVERGE_WEBHOOK_PAYLOAD_RECORD_NOT_FOUND"
    DocumentNotFound _ -> "DOCUMENT_NOT_FOUND"
    DuplicateWebhookReceived -> "DUPLICATE_WEBHOOK_RECEIVED"
    WebhookAuthFailed -> "WEBHOOK_AUTH_FAILED"
    RCBlockedByAnotherAccount -> "RC_BLOCKED_BY_ANOTHER_ACCOUNT"
    DigiLockerVerificationInProgress -> "DIGILOCKER_VERIFICATION_IN_PROGRESS"
    DigiLockerDocumentsBeingVerified -> "DIGILOCKER_DOCUMENTS_BEING_VERIFIED"
    DigiLockerPullRequired -> "DIGILOCKER_PULL_REQUIRED"
    DigiLockerEmptyStateParameter -> "DIGILOCKER_EMPTY_STATE_PARAMETER"
    DigiLockerOAuthError _ _ -> "DIGILOCKER_OAUTH_ERROR"
    DigiLockerMissingAuthorizationCode -> "DIGILOCKER_MISSING_AUTHORIZATION_CODE"
    DigiLockerEmptyAuthorizationCode -> "DIGILOCKER_EMPTY_AUTHORIZATION_CODE"
    DigiLockerInvalidStateParameter -> "DIGILOCKER_INVALID_STATE_PARAMETER"
    DigiLockerNotEnabled -> "DIGILOCKER_NOT_ENABLED"
    DigiLockerTokenExchangeFailed -> "DIGILOCKER_TOKEN_EXCHANGE_FAILED"
    DigiLockerNoActiveSession -> "DIGILOCKER_NO_ACTIVE_SESSION"
    DigiLockerSessionExpired -> "DIGILOCKER_SESSION_EXPIRED"
    DigiLockerSessionUnauthorized -> "DIGILOCKER_SESSION_UNAUTHORIZED"
    DigiLockerMissingAccessToken -> "DIGILOCKER_MISSING_ACCESS_TOKEN"
    DigiLockerUnsupportedDocumentType _ -> "DIGILOCKER_UNSUPPORTED_DOCUMENT_TYPE"
    DigiLockerMismatchedMerchantContext -> "DIGILOCKER_MISMATCHED_MERCHANT_CONTEXT"
    DigiLockerOperationFailed _ -> "DIGILOCKER_OPERATION_FAILED"
    DigiLockerInvalidDriverAge -> "DIGILOCKER_INVALID_DRIVER_AGE"
    DigiLockerInvalidVehicleCategory _ -> "DIGILOCKER_INVALID_VEHICLE_CATEGORY"
    DigiLockerAllDocumentsVerified -> "DIGILOCKER_ALL_DOCUMENTS_VERIFIED"
  toHttpCode = \case
    ImageValidationExceedLimit _ -> E429
    ImageValidationFailed -> E400
    ImageNotReadable -> E400
    ImageLowQuality -> E400
    ImageInvalidType _ _ -> E400
    ImageDocumentNumberMismatch _ _ -> E400
    PanGstNumberMismatch -> E400
    GstLegalNameNotFound -> E400
    ImageExtractionFailed -> E400
    OCRExtractionFailed _ -> E400
    ImageNotFound _ -> E400
    ImageAccessDenied _ -> E403
    ImageNotValid _ -> E400
    DocumentArchived _ -> E400
    ImageNotBelongsToPerson _ -> E403
    FaceMatchFailed -> E400
    DriverAlreadyLinked -> E400
    DLAlreadyLinked -> E400
    DLHolderOnRide -> E400
    DLHolderBlocked -> E400
    DLAlreadyUpdated -> E400
    RCAlreadyLinked -> E400
    RCAlreadyUpdated -> E400
    InvalidOperatingCity _ -> E400
    GenerateAadhaarOtpExceedLimit _ -> E429
    RCLimitReached _ -> E400
    RCDoesNotExist _ -> E400
    RCNotFound _ -> E400
    RCNotLinked -> E400
    RCMandatory _ -> E400
    ActiveRCNotFound -> E400
    VehicleIsNotRegistered -> E400
    RCVehicleOnRide -> E400
    RCBlocked -> E403
    RCActiveOnOtherAccount -> E400
    RCOtherDriverOnRide -> E400
    RCOtherDriverRecentRide -> E400
    RCOtherDriverAccountNew -> E400
    RCActivationDriverOnRide -> E400
    RCActivationDriverNotEnabled -> E400
    RCActivationRCNotApproved -> E400
    RCActivationRCNotValid -> E400
    RCActivationRCNotLinked -> E400
    RCActivationRCNotInFleet -> E400
    RCTakeoverPhotoRequired -> E400
    RCTakeoverAppUpdateRequired -> E400
    RCTakeoverVerificationStale -> E400
    RCTakeoverNoClash -> E400
    RCTakeoverCheckUnavailable -> E503
    RCTakeoverPhotoHitsLimit _ -> E429
    RCActivationAutoTakeoverRefused -> E400
    RCDataMismatch _ -> E400
    RCActivationFailedPaymentDue _ -> E400
    RCDependentDocExpired _ -> E400
    DLInvalid -> E400
    PanInvalid -> E400
    GstInvalid -> E400
    VehicleServiceTierNotFound _ -> E500
    DocumentUnderManualReview _ -> E400
    DocumentVerificationInProgress _ -> E400
    SelfieReuploadNotAllowed _ _ -> E400
    DocumentAlreadyValidated _ -> E400
    InvalidWebhookPayload _ _ -> E400
    InvalidReviewStatus _ _ -> E400
    InvalidImageType _ _ -> E400
    ImageNotFoundForWorkflowId _ -> E400
    PanAlreadyLinked -> E400
    GstAlreadyLinked -> E400
    GstDuplicateAcrossDrivers _ -> E400
    GstInUseBySameRoleDriver _ -> E400
    DriverGstAlreadyVerified _ -> E400
    UdyamAlreadyLinked -> E400
    RCNotLinkedWithFleet -> E400
    RCAssociationNotFound -> E400
    DriverSSNNotFound _ -> E400
    DriverDLNotFound _ -> E400
    DriverBankAccountNotFound _ -> E400
    DriverChargesDisabled _ -> E400
    DocumentAlreadyLinkedToAnotherDriver _ -> E400
    UniqueDocumentFieldsAlreadyLinked _ _ -> E400
    UnsyncedImageNotFound -> E400
    DocumentAlreadyInSync -> E400
    NotValidatedUisngFrontendSDK -> E400
    InvalidDocumentType _ -> E400
    DriverOnboardingVehicleCategoryNotFound -> E500
    HyperVergeWebhookPayloadRecordNotFound _ -> E400
    DocumentNotFound _ -> E404
    DuplicateWebhookReceived -> E400
    WebhookAuthFailed -> E401
    RCBlockedByAnotherAccount -> E400
    DigiLockerVerificationInProgress -> E409
    DigiLockerDocumentsBeingVerified -> E409
    DigiLockerPullRequired -> E409
    DigiLockerEmptyStateParameter -> E400
    DigiLockerOAuthError _ _ -> E400
    DigiLockerMissingAuthorizationCode -> E400
    DigiLockerEmptyAuthorizationCode -> E400
    DigiLockerInvalidStateParameter -> E400
    DigiLockerNotEnabled -> E400
    DigiLockerTokenExchangeFailed -> E500
    DigiLockerNoActiveSession -> E400
    DigiLockerSessionExpired -> E400
    DigiLockerSessionUnauthorized -> E401
    DigiLockerMissingAccessToken -> E401
    DigiLockerUnsupportedDocumentType _ -> E400
    DigiLockerMismatchedMerchantContext -> E400
    DigiLockerOperationFailed _ -> E500
    DigiLockerInvalidDriverAge -> E400
    DigiLockerInvalidVehicleCategory _ -> E400
    DigiLockerAllDocumentsVerified -> E400

instance IsAPIError DriverOnboardingError where
  toPayload err@(RCTakeoverPhotoHitsLimit retryAfterSec) = object ["reasonCode" .= rcActivationReasonCode err, "retryAfterSec" .= retryAfterSec]
  toPayload (UniqueDocumentFieldsAlreadyLinked docName fields) = object ["documentType" .= docName, "fields" .= map (\(requestKey, fieldName, heldBy) -> object ["requestKey" .= requestKey, "fieldName" .= fieldName, "heldBy" .= heldBy]) fields]
  toPayload err = maybe Null (\reasonCode -> object ["reasonCode" .= reasonCode]) (rcActivationReasonCode err)

-- | Specific reason for an RC activation rejection, sent alongside the backward-compatible errorCode.
rcActivationReasonCode :: DriverOnboardingError -> Maybe Text
rcActivationReasonCode = \case
  RCOtherDriverOnRide -> Just "RC_OTHER_DRIVER_ON_RIDE"
  RCOtherDriverRecentRide -> Just "RC_OTHER_DRIVER_RECENT_RIDE"
  RCOtherDriverAccountNew -> Just "RC_OTHER_DRIVER_ACCOUNT_NEW"
  RCActivationDriverOnRide -> Just "RC_ACTIVATION_DRIVER_ON_RIDE"
  RCActivationDriverNotEnabled -> Just "RC_ACTIVATION_DRIVER_NOT_ENABLED"
  RCActivationRCNotApproved -> Just "RC_ACTIVATION_RC_NOT_APPROVED"
  RCActivationRCNotValid -> Just "RC_ACTIVATION_RC_NOT_VALID"
  RCActivationRCNotLinked -> Just "RC_ACTIVATION_RC_NOT_LINKED"
  RCActivationRCNotInFleet -> Just "RC_ACTIVATION_RC_NOT_IN_FLEET"
  RCTakeoverPhotoRequired -> Just "RC_TAKEOVER_PHOTO_REQUIRED"
  RCTakeoverAppUpdateRequired -> Just "RC_TAKEOVER_APP_UPDATE_REQUIRED"
  RCTakeoverVerificationStale -> Just "RC_TAKEOVER_VERIFICATION_STALE"
  RCTakeoverNoClash -> Just "RC_TAKEOVER_NO_CLASH"
  RCTakeoverCheckUnavailable -> Just "RC_TAKEOVER_CHECK_UNAVAILABLE"
  RCTakeoverPhotoHitsLimit _ -> Just "RC_TAKEOVER_PHOTO_HITS_LIMIT"
  RCActivationAutoTakeoverRefused -> Just "RC_AUTO_TAKEOVER_REFUSED"
  _ -> Nothing

instanceExceptionWithParent 'HTTPException ''DriverOnboardingError

$(mkBeamInstancesForEnum ''DriverOnboardingError)

-- | DL takeover answers. A type of its own, not part of DriverOnboardingError, so it is never stored as an
--   image's failure reason: a stored value an older pod can't read would break reading that image.
data DLTakeoverError
  = -- | The takeover's HyperVerge selfie was not approved.
    DLTakeoverSelfieRejected
  | -- | DL_ALREADY_LINKED with whether this city lets the driver take the license over.
    DLAlreadyLinkedWithTakeover Bool
  | -- | No other driver holds the license: it is uploaded the usual way, with all of that upload's checks.
    DLTakeoverNoClash
  deriving (Eq, Show, IsBecknAPIError)

instance IsBaseError DLTakeoverError where
  toMessage = \case
    DLTakeoverSelfieRejected -> Just "Selfie Could Not Be Verified. Please Retake Your Selfie."
    DLAlreadyLinkedWithTakeover _ -> Just "Driver License Is Already Linked With Another Driver."
    DLTakeoverNoClash -> Just "This Driver License Is Not Linked With Another Driver. Please Upload It Again."

instance IsHTTPError DLTakeoverError where
  toErrorCode = \case
    DLTakeoverSelfieRejected -> "SELFIE_REJECTED"
    DLAlreadyLinkedWithTakeover _ -> "DL_ALREADY_LINKED"
    DLTakeoverNoClash -> "DL_TAKEOVER_NO_CLASH"
  toHttpCode = \case
    DLTakeoverSelfieRejected -> E400
    DLAlreadyLinkedWithTakeover _ -> E400
    DLTakeoverNoClash -> E400

instance IsAPIError DLTakeoverError where
  toPayload = \case
    DLAlreadyLinkedWithTakeover takeoverAllowed -> object ["takeoverAllowed" .= takeoverAllowed]
    DLTakeoverSelfieRejected -> Null
    DLTakeoverNoClash -> Null

instanceExceptionWithParent 'HTTPException ''DLTakeoverError

data TokenizationResponseError
  = ServiceConfigError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TokenizationResponseError

instance IsBaseError TokenizationResponseError where
  toMessage = \case
    ServiceConfigError msg -> Just $ "Service Config Error. Error msg : " <> msg

instance IsHTTPError TokenizationResponseError where
  toErrorCode = \case
    ServiceConfigError _ -> "SERVICE_CONFIG_ERROR"
  toHttpCode = \case
    ServiceConfigError _ -> E500

instance IsAPIError TokenizationResponseError

-------- forward batching errors ------------
data ForwardBatchingErrors = CurrentRideInprogress Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ForwardBatchingErrors

instance IsBaseError ForwardBatchingErrors where
  toMessage = \case
    CurrentRideInprogress driverId -> Just $ "Can't start advanced ride till current inprogress " <> driverId

instance IsHTTPError ForwardBatchingErrors where
  toErrorCode = \case
    CurrentRideInprogress _ -> "CURRENT_RIDE_INPROGRESS"
  toHttpCode = \case
    CurrentRideInprogress _ -> E500

instance IsAPIError ForwardBatchingErrors

data DeliveryErrors = DeliveryImageNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DeliveryErrors

instance IsBaseError DeliveryErrors where
  toMessage = \case
    DeliveryImageNotFound -> Just "Delivery image not found."

instance IsHTTPError DeliveryErrors where
  toErrorCode = \case
    DeliveryImageNotFound -> "DELIVERY_IMAGE_NOT_FOUND"
  toHttpCode = \case
    DeliveryImageNotFound -> E400

instance IsAPIError DeliveryErrors

data SpecialZoneErrors
  = DriverLocationOutOfRestictionBounds
  | SpecialLocationNotModified
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SpecialZoneErrors

instance IsBaseError SpecialZoneErrors where
  toMessage = \case
    DriverLocationOutOfRestictionBounds -> Just "Driver location out of restriction bounds."
    SpecialLocationNotModified -> Just "Special location list is not modified."

instance IsHTTPError SpecialZoneErrors where
  toErrorCode = \case
    DriverLocationOutOfRestictionBounds -> "DRIVER_LOCATION_OUT_OF_RESTRICTION_BOUNDS"
    SpecialLocationNotModified -> "SPECIAL_LOCATION_NOT_MODIFIED"
  toHttpCode = \case
    DriverLocationOutOfRestictionBounds -> E400
    SpecialLocationNotModified -> E304

instance IsAPIError SpecialZoneErrors

data LlmPromptError
  = LlmPromptNotFound Text Text Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''LlmPromptError

instance IsBaseError LlmPromptError where
  toMessage (LlmPromptNotFound merchantOperatingCityId service useCase promptKey) = Just $ "LLMPrompt with merchantOperatingCityId \"" <> merchantOperatingCityId <> "\" service \"" <> service <> "\" useCase \"" <> useCase <> "\" promptKey \"" <> promptKey <> "\" not found."

instance IsHTTPError LlmPromptError where
  toErrorCode = \case
    LlmPromptNotFound {} -> "LLM_PROMPT_NOT_FOUND"

  toHttpCode = \case
    LlmPromptNotFound {} -> E500

instance IsAPIError LlmPromptError

-------- FRFS Trip Errors ------------
data FRFSTripErrors = TripInvalidStatus Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSTripErrors

instance IsBaseError FRFSTripErrors where
  toMessage = \case
    TripInvalidStatus msg -> Just $ "Attempted to do some action in wrong trip status. " <> msg

instance IsHTTPError FRFSTripErrors where
  toErrorCode = \case
    TripInvalidStatus _ -> "TRIP_INVALID_STATUS"
  toHttpCode = \case
    TripInvalidStatus _ -> E400

instance IsAPIError FRFSTripErrors

-------- FRFS Fleet Operator Trip Action Errors ------------
data FRFSFleetOperatorTripActionError
  = TripActionLockNotAcquired Text Text (Maybe Text) -- action label, waybillNo, vehicleNumber
  | NoMoreTripsAvailable Text (Maybe Text) -- waybillNo, vehicleNumber
  | NoActiveTripToEnd Text (Maybe Text) -- waybillNo, vehicleNumber
  | TripGeofenceViolation Text Text (Maybe Text) -- reason, waybillNo, vehicleNumber
  | TripStartTooEarly Text Text (Maybe Text) -- reason, waybillNo, vehicleNumber
  | NoTripToRollback Text (Maybe Text) -- waybillNo, vehicleNumber
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FRFSFleetOperatorTripActionError

instance IsBaseError FRFSFleetOperatorTripActionError where
  toMessage = \case
    TripActionLockNotAcquired label waybillNo vehicleNumber -> Just $ "Could not acquire lock for trip " <> label <> " action." <> tripActionMetadata waybillNo vehicleNumber
    NoMoreTripsAvailable waybillNo vehicleNumber -> Just $ "No more trips available for this waybill." <> tripActionMetadata waybillNo vehicleNumber
    NoActiveTripToEnd waybillNo vehicleNumber -> Just $ "No active trip to end." <> tripActionMetadata waybillNo vehicleNumber
    TripGeofenceViolation reason waybillNo vehicleNumber -> Just $ reason <> tripActionMetadata waybillNo vehicleNumber
    TripStartTooEarly reason waybillNo vehicleNumber -> Just $ reason <> tripActionMetadata waybillNo vehicleNumber
    NoTripToRollback waybillNo vehicleNumber -> Just $ "No trip to rollback." <> tripActionMetadata waybillNo vehicleNumber
    where
      tripActionMetadata waybillNo vehicleNumber = " [waybillNo: " <> waybillNo <> ", vehicleNumber: " <> fromMaybe "unknown" vehicleNumber <> "]"

instance IsHTTPError FRFSFleetOperatorTripActionError where
  toErrorCode = \case
    TripActionLockNotAcquired {} -> "TRIP_ACTION_LOCK_NOT_ACQUIRED"
    NoMoreTripsAvailable {} -> "NO_MORE_TRIPS_AVAILABLE"
    NoActiveTripToEnd {} -> "NO_ACTIVE_TRIP_TO_END"
    TripGeofenceViolation {} -> "TRIP_GEOFENCE_VIOLATION"
    TripStartTooEarly {} -> "TRIP_START_TOO_EARLY"
    NoTripToRollback {} -> "NO_TRIP_TO_ROLLBACK"
  toHttpCode = \case
    TripActionLockNotAcquired {} -> E409
    _ -> E400

instance IsAPIError FRFSFleetOperatorTripActionError

---------- WMB ERRORS --------------------

data RouteNotFoundError
  = RouteNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RouteNotFoundError

instance IsBaseError RouteNotFoundError where
  toMessage = \case
    RouteNotFound code -> Just $ "Requested Route does not exist : " <> code

instance IsHTTPError RouteNotFoundError where
  toErrorCode = \case
    RouteNotFound _ -> "ROUTE_NOT_FOUND"
  toHttpCode = \case
    RouteNotFound _ -> E400

instance IsAPIError RouteNotFoundError

data FleetOwnerNotFoundError
  = FleetOwnerNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''FleetOwnerNotFoundError

instance IsBaseError FleetOwnerNotFoundError where
  toMessage = \case
    FleetOwnerNotFound id -> Just $ "Requested Fleet Owner does not exist : " <> id

instance IsHTTPError FleetOwnerNotFoundError where
  toErrorCode = \case
    FleetOwnerNotFound _ -> "FLEET_OWNER_NOT_FOUND"
  toHttpCode = \case
    FleetOwnerNotFound _ -> E400

instance IsAPIError FleetOwnerNotFoundError

data SAPSettlementFetchError
  = RideFareITTRowsFetchFailed Text
  | SettledRsfOrderRowsFetchFailed Text
  | BaseRideOwnerLiabilityRowsFetchFailed Text
  | SubscriptionTotalsFetchFailed Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SAPSettlementFetchError

instance IsBaseError SAPSettlementFetchError where
  toMessage = \case
    RideFareITTRowsFetchFailed details -> Just $ "findRideFareITTRowsByLedgerTaxRefs failed: " <> details
    SettledRsfOrderRowsFetchFailed details -> Just $ "findSettledRsfOrderRows failed: " <> details
    BaseRideOwnerLiabilityRowsFetchFailed details -> Just $ "findBaseRideOwnerLiabilityRows failed: " <> details
    SubscriptionTotalsFetchFailed details -> Just $ "findSubscriptionTotalsByDateRange failed: " <> details

instance IsHTTPError SAPSettlementFetchError where
  toErrorCode = \case
    RideFareITTRowsFetchFailed _ -> "RIDE_FARE_ITT_ROWS_FETCH_FAILED"
    SettledRsfOrderRowsFetchFailed _ -> "SETTLED_RSF_ORDER_ROWS_FETCH_FAILED"
    BaseRideOwnerLiabilityRowsFetchFailed _ -> "BASE_RIDE_OWNER_LIABILITY_ROWS_FETCH_FAILED"
    SubscriptionTotalsFetchFailed _ -> "SUBSCRIPTION_TOTALS_FETCH_FAILED"
  toHttpCode = \case
    RideFareITTRowsFetchFailed _ -> E500
    SettledRsfOrderRowsFetchFailed _ -> E500
    BaseRideOwnerLiabilityRowsFetchFailed _ -> E500
    SubscriptionTotalsFetchFailed _ -> E500

instance IsAPIError SAPSettlementFetchError

newtype OperatorError
  = OperatorNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OperatorError

instance IsBaseError OperatorError where
  toMessage = \case
    OperatorNotFound id -> Just $ "Requested Operator not found: " <> id

instance IsHTTPError OperatorError where
  toErrorCode = \case
    OperatorNotFound _ -> "OPERATOR_NOT_FOUND"
  toHttpCode = \case
    OperatorNotFound _ -> E500

instance IsAPIError OperatorError

data WMBErrors
  = DriverNotInFleet Text Text
  | DriverNotActiveInFleet Text Text
  | VehicleLinkedToInvalidDriver
  | DriverRequestNotFound Text
  | RequestAlreadyProcessed Text
  | FleetOwnerIdRequired
  | MaxVehiclesLimitExceeded Int
  | VehicleLinkedToAnotherDriver Text
  | DriverNotLinkedToFleet Text
  | MobileNumberAlreadyLinked Text
  | EmailAlreadyLinked Text
  | DeviceTokenNotFound
  | OtpNotFound
  | InvalidOtp
  | RcNotValid
  | RoundTripNotAllowedForRoute Text
  | RoundTripFrequencyShouldBeGreaterThanZero
  | MaxDriversLimitExceeded Int
  | TripTransactionNotFound Text
  | EndRideRequestAlreadyPresent
  | RideNotEligibleForEnding
  | AlertRequestIdNotFound Text
  | NoActiveFleetAssociated Text
  | FleetConfigNotFound Text
  | InactiveFleetDriverAssociationNotFound Text
  | FleetConsentAlreadyGiven Text
  | InactiveOperatorDriverAssociationNotFound Text -- TODO separate error type
  | VehicleRouteMappingNotFound Text Text
  | InvalidTripStatus Text
  | DriverNotFoundWithId
  | StopNotFound
  | RouteTripStopMappingNotFound Text
  | VehicleRouteMappingBlocked
  | AlreadyOnActiveTripWithAnotherVehicle Text
  | AlreadyOnActiveTrip
  | FleetBadgeNotFound Text
  | FleetBadgeAlreadyLinked Text
  | AlreadyOnActiveTripWithAnotherBadge Text
  | VehicleBelongsToFleet
  | DLAlreadyExistsInFleet
  | DLLinkedToAnotherFleet
  | InvalidRequesterRole Text
  | InvalidRoleForVehicleAdd Text
  | DriverHasActiveLink Text
  | FleetNotActiveInOperator Text Text
  | VehicleAlreadyLinkedToAnotherDriver
  | InvalidFleetOwner Text
  | DriverAlreadyLinkedToAnotherVehicle
  | VehicleNotVerified Text
  | FleetOwnerOrOperatorIdRequired
  | NoUnlinkedDriverExists
  | NoSufficientVehiclesExistToBeLinked
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''WMBErrors

instance IsBaseError WMBErrors where
  toMessage = \case
    AlreadyOnActiveTripWithAnotherVehicle vehicleNumber -> Just $ "Driver is already on an Active Trip with Another Vehicle : " <> vehicleNumber
    DriverNotInFleet driverId fleetId -> Just $ "Driver :" <> driverId <> "is not part of the fleet " <> fleetId
    DriverNotActiveInFleet id fleetId -> Just $ "Driver : " <> id <> " is not active with the fleet: " <> fleetId
    VehicleLinkedToInvalidDriver -> Just "Vehicle is associated with a driver who is not part of the fleet: "
    DriverRequestNotFound id -> Just $ "DriverRequest not found" <> id
    RequestAlreadyProcessed id -> Just $ "Request already processed" <> id
    FleetOwnerIdRequired -> Just "Fleet Owner Id is required"
    MaxVehiclesLimitExceeded limit -> Just $ "Maximum " <> show limit <> " vehicles can be added in one go"
    VehicleLinkedToAnotherDriver vehicleNo -> Just $ "Vehicle" <> vehicleNo <> " is linked to some other driver"
    DriverNotLinkedToFleet id -> Just $ "Driver is not linked to the fleet, driver id :" <> id
    MobileNumberAlreadyLinked mobile -> Just $ "Mobile number is already linked with another fleet owner: " <> mobile
    EmailAlreadyLinked email -> Just $ "Email is already linked with another fleet owner: " <> email
    DeviceTokenNotFound -> Just "Device Token not found"
    OtpNotFound -> Just "OTP not found"
    InvalidOtp -> Just "Invalid OTP"
    RcNotValid -> Just "Cannot link to driver because Rc is not valid"
    RoundTripNotAllowedForRoute routeCode -> Just $ "Round trip not allowed for this route: " <> routeCode
    RoundTripFrequencyShouldBeGreaterThanZero -> Just "Round Trip Frequency should be greater than 0"
    MaxDriversLimitExceeded limit -> Just $ "Maximum " <> show limit <> " drivers can be added in one go"
    TripTransactionNotFound id -> Just $ "Trip transaction not found for :" <> id
    EndRideRequestAlreadyPresent -> Just "EndRide request already present"
    RideNotEligibleForEnding -> Just "Ride Not Eligible For Ending"
    AlertRequestIdNotFound id -> Just $ "Alert Request Id not found" <> id
    NoActiveFleetAssociated id -> Just $ "No Active Fleet Associated for driver :" <> id
    FleetConfigNotFound id -> Just $ "Fleet Config Info not found for owner id : " <> id
    InactiveFleetDriverAssociationNotFound id -> Just $ "Inactive Fleet Driver Association Not Found for driver : " <> id
    FleetConsentAlreadyGiven id -> Just $ "Fleet consent already given for driver : " <> id
    InactiveOperatorDriverAssociationNotFound id -> Just $ "Inactive Operator Driver Association Not Found for driver : " <> id
    VehicleRouteMappingNotFound vhclNo routeCode -> Just $ "Vehicle Route Mapping not found for vehicle no hash : " <> vhclNo <> " and route code :" <> routeCode
    InvalidTripStatus id -> Just $ "Invalid trip status, current status : " <> id
    DriverNotFoundWithId -> Just "Driver Not Found"
    StopNotFound -> Just "Stop Not Found"
    RouteTripStopMappingNotFound routeCode -> Just $ "Route trip stop mapping not found for route code : " <> routeCode
    VehicleRouteMappingBlocked -> Just "Vehicle Route Mapping is blocked, unblock and try again."
    AlreadyOnActiveTrip -> Just "Driver is already on an Active trip."
    FleetBadgeNotFound badgeName -> Just $ "Fleet Badge Name Not Found : " <> badgeName
    FleetBadgeAlreadyLinked driverId -> Just $ "Fleet Badge already linked to driver id : " <> driverId
    AlreadyOnActiveTripWithAnotherBadge driverName -> Just $ "Driver is already on an Active trip with another badge : " <> driverName
    VehicleBelongsToFleet -> Just "Vehicle already belongs to a fleet."
    DLAlreadyExistsInFleet -> Just "This license number is already in use by a driver in this fleet."
    DLLinkedToAnotherFleet -> Just "This license number is already in use by a driver in another fleet."
    InvalidRequesterRole role -> Just $ "Requester has invalid role: " <> show role
    InvalidRoleForVehicleAdd role -> Just $ "Invalid role for adding vehicle: " <> show role
    DriverHasActiveLink driverId ->
      Just $ "Driver: " <> driverId <> " already has active association."
    FleetNotActiveInOperator fleetOwnerId operatorId ->
      Just $ "FleetOwner: " <> fleetOwnerId <> " is not active under operator: " <> operatorId
    VehicleAlreadyLinkedToAnotherDriver -> Just "Vehicle is already linked to another driver"
    InvalidFleetOwner fleetOwnerId -> Just $ "FleetOwner: " <> fleetOwnerId <> " is not valid."
    DriverAlreadyLinkedToAnotherVehicle -> Just "Driver is already linked to another vehicle"
    VehicleNotVerified vehicleNo -> Just $ "Vehicle: " <> vehicleNo <> " is not verified"
    FleetOwnerOrOperatorIdRequired -> Just "Fleet Owner or Operator Id is required"
    NoUnlinkedDriverExists -> Just "No unlinked driver exists"
    NoSufficientVehiclesExistToBeLinked -> Just "No sufficient vehicles exist to be linked"

instance IsHTTPError WMBErrors where
  toErrorCode = \case
    AlreadyOnActiveTripWithAnotherVehicle _ -> "ALREADY_ON_ACTIVE_TRIP_WITH_ANOTHER_VEHICLE"
    DriverNotInFleet _ _ -> "DRIVER_NOT_IN_FLEET"
    DriverNotActiveInFleet _ _ -> "DRIVER_NOT_ACTIVE_IN_FLEET"
    VehicleLinkedToInvalidDriver -> "VEHICLE_LINKED_TO_INVALID_DRIVER"
    DriverRequestNotFound _ -> "DRIVER_REQUEST_NOT_FOUND"
    RequestAlreadyProcessed _ -> "REQUEST_ALREADY_PROCESSED"
    FleetOwnerIdRequired -> "FLEET_OWNER_ID_REQUIRED"
    MaxVehiclesLimitExceeded _ -> "MAX_VEHICLES_LIMIT_EXCEEDED"
    VehicleLinkedToAnotherDriver _ -> "VEHICLE_LINKED_TO_ANOTHER_DRIVER"
    DriverNotLinkedToFleet _ -> "DRIVER_NOT_LINKED_TO_FLEET"
    MobileNumberAlreadyLinked _ -> "MOBILE_NUMBER_ALREADY_LINKED"
    EmailAlreadyLinked _ -> "EMAIL_ALREADY_LINKED"
    DeviceTokenNotFound -> "DEVICE_TOKEN_NOT_FOUND"
    OtpNotFound -> "OTP_NOT_FOUND"
    InvalidOtp -> "INVALID_OTP"
    RcNotValid -> "RC_NOT_VALID"
    RoundTripNotAllowedForRoute _ -> "ROUND_TRIP_NOT_ALLOWED_FOR_ROUTE"
    RoundTripFrequencyShouldBeGreaterThanZero -> "ROUND_TRIP_FREQUENCY_SHOULD_BE_GREATER_THAN_ZERO"
    MaxDriversLimitExceeded _ -> "MAX_DRIVERS_LIMIT_EXCEEDED"
    TripTransactionNotFound _ -> "INVALID_TRIP_TRANSACTION_ID"
    EndRideRequestAlreadyPresent -> "END_RIDE_REQUEST_ALREADY_PRESENT"
    RideNotEligibleForEnding -> "RIDE_NOT_ELIGIBLE_FOR_ENDING"
    AlertRequestIdNotFound _ -> "ALERT_REQUEST_ID_NOT_FOUND"
    NoActiveFleetAssociated _ -> "NO_ACTIVE_FLEET_ASSOCIATED"
    FleetConfigNotFound _ -> "FLEET_CONFIG_NOT_FOUND"
    InactiveFleetDriverAssociationNotFound _ -> "INACTIVE_FLEET_DRIVER_ASSOCIATION_NOT_FOUND"
    FleetConsentAlreadyGiven _ -> "FLEET_CONSENT_ALREADY_GIVEN"
    InactiveOperatorDriverAssociationNotFound _ -> "INACTIVE_OPERATOR_DRIVER_ASSOCIATION_NOT_FOUND"
    VehicleRouteMappingNotFound _ _ -> "VEHICLE_ROUTE_MAPPING_NOT_FOUND"
    InvalidTripStatus _ -> "INVALID_TRIP_STATUS"
    DriverNotFoundWithId -> "DRIVER_NOT_FOUND"
    StopNotFound -> "STOP_NOT_FOUND"
    RouteTripStopMappingNotFound _ -> "ROUTE_TRIP_STOP_MAPPING_NOT_FOUND"
    VehicleRouteMappingBlocked -> "VEHICLE_ROUTE_MAPPING_BLOCKED"
    AlreadyOnActiveTrip -> "ALREADY_ON_ACTIVE_TRIP"
    FleetBadgeNotFound _ -> "FLEET_BADGE_NOT_FOUND"
    FleetBadgeAlreadyLinked _ -> "FLEET_BADGE_ALREADY_LINKED"
    AlreadyOnActiveTripWithAnotherBadge _ -> "ALREADY_ON_ACTIVE_TRIP_WITH_ANOTHER_BADGE"
    VehicleBelongsToFleet -> "VEHICLE_BELONGS_TO_FLEET"
    DLAlreadyExistsInFleet -> "DL_ALREADY_EXISTS_IN_FLEET"
    DLLinkedToAnotherFleet -> "DL_LINKED_TO_ANOTHER_FLEET"
    InvalidRequesterRole _ -> "INVALID_REQUESTER_ROLE"
    InvalidRoleForVehicleAdd _ -> "INVALID_ROLE_FOR_VEHICLE_ADD"
    DriverHasActiveLink _ -> "DRIVER_HAS_ACTIVE_LINK"
    FleetNotActiveInOperator _ _ -> "FLEET_NOT_ACTIVE_IN_OPERATOR"
    VehicleAlreadyLinkedToAnotherDriver -> "VEHICLE_ALREADY_LINKED_TO_ANOTHER_DRIVER"
    InvalidFleetOwner _ -> "INVALID_FLEET_OWNER"
    DriverAlreadyLinkedToAnotherVehicle -> "DRIVER_ALREADY_LINKED_TO_ANOTHER_VEHICLE"
    VehicleNotVerified _ -> "VEHICLE_NOT_VERIFIED"
    FleetOwnerOrOperatorIdRequired -> "FLEET_OWNER_OR_OPERATOR_ID_REQUIRED"
    NoUnlinkedDriverExists -> "NO_UNLINKED_DRIVER_EXISTS"
    NoSufficientVehiclesExistToBeLinked -> "NO_SUFFICIENT_VEHICLES_EXIST_TO_BE_LINKED"
  toHttpCode = \case
    AlreadyOnActiveTripWithAnotherVehicle _ -> E400
    DriverNotInFleet _ _ -> E400
    DriverNotActiveInFleet _ _ -> E400
    VehicleLinkedToInvalidDriver -> E400
    DriverRequestNotFound _ -> E404
    RequestAlreadyProcessed _ -> E400
    FleetOwnerIdRequired -> E400
    MaxVehiclesLimitExceeded _ -> E400
    VehicleLinkedToAnotherDriver _ -> E400
    DriverNotLinkedToFleet _ -> E400
    MobileNumberAlreadyLinked _ -> E400
    EmailAlreadyLinked _ -> E400
    DeviceTokenNotFound -> E404
    OtpNotFound -> E400
    InvalidOtp -> E400
    RcNotValid -> E400
    RoundTripNotAllowedForRoute _ -> E400
    RoundTripFrequencyShouldBeGreaterThanZero -> E400
    MaxDriversLimitExceeded _ -> E400
    TripTransactionNotFound _ -> E400
    EndRideRequestAlreadyPresent -> E400
    RideNotEligibleForEnding -> E400
    AlertRequestIdNotFound _ -> E404
    NoActiveFleetAssociated _ -> E400
    FleetConfigNotFound _ -> E404
    InactiveFleetDriverAssociationNotFound _ -> E404
    FleetConsentAlreadyGiven _ -> E400
    InactiveOperatorDriverAssociationNotFound _ -> E404
    VehicleRouteMappingNotFound _ _ -> E404
    InvalidTripStatus _ -> E400
    DriverNotFoundWithId -> E400
    StopNotFound -> E400
    RouteTripStopMappingNotFound _ -> E400
    VehicleRouteMappingBlocked -> E400
    AlreadyOnActiveTrip -> E400
    FleetBadgeNotFound _ -> E400
    FleetBadgeAlreadyLinked _ -> E400
    AlreadyOnActiveTripWithAnotherBadge _ -> E400
    VehicleBelongsToFleet -> E400
    DLAlreadyExistsInFleet -> E400
    DLLinkedToAnotherFleet -> E400
    InvalidRequesterRole _ -> E400
    InvalidRoleForVehicleAdd _ -> E400
    DriverHasActiveLink _ -> E400
    FleetNotActiveInOperator _ _ -> E400
    VehicleAlreadyLinkedToAnotherDriver -> E400
    InvalidFleetOwner _ -> E400
    DriverAlreadyLinkedToAnotherVehicle -> E400
    VehicleNotVerified _ -> E400
    FleetOwnerOrOperatorIdRequired -> E400
    NoUnlinkedDriverExists -> E400
    NoSufficientVehiclesExistToBeLinked -> E400

instance IsAPIError WMBErrors

newtype OperationHubError
  = OperationHubDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OperationHubError

instance IsBaseError OperationHubError where
  toMessage = \case
    OperationHubDoesNotExist operationHubId -> Just $ "No operation hub matches passed data \"" <> show operationHubId <> "\" not exist."

instance IsHTTPError OperationHubError where
  toErrorCode = \case
    OperationHubDoesNotExist _ -> "OPERATION_HUB_DOES_NOT_EXIST"
  toHttpCode = \case
    OperationHubDoesNotExist _ -> E400

instance IsAPIError OperationHubError

data TripAlertRequestError
  = TripAlertRequestNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TripAlertRequestError

instance IsBaseError TripAlertRequestError where
  toMessage = \case
    TripAlertRequestNotFound tripAlertRequestId -> Just $ "Trip alert request with id \"" <> show tripAlertRequestId <> "\" not found."

instance IsHTTPError TripAlertRequestError where
  toErrorCode = \case
    TripAlertRequestNotFound _ -> "TRIP_ALERT_REQUEST_NOT_FOUND"
  toHttpCode = \case
    TripAlertRequestNotFound _ -> E404

instance IsAPIError TripAlertRequestError

data ChangeServiceTierError
  = ChangeServiceTierNotSupported
  | ChangeServiceTierInvalidBookingStatus Text
  | ChangeServiceTierSameTier
  | ChangeServiceTierQuoteNotFound Text
  | ChangeServiceTierQuoteTierMismatch
  | ChangeServiceTierQuoteNoFarePolicy
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ChangeServiceTierError

instance IsBaseError ChangeServiceTierError where
  toMessage ChangeServiceTierNotSupported = Just "Change service tier is currently supported only for RideOTP bookings."
  toMessage (ChangeServiceTierInvalidBookingStatus status) = Just $ "Cannot change service tier in booking status: " <> status
  toMessage ChangeServiceTierSameTier = Just "New service tier is the same as the current one."
  toMessage (ChangeServiceTierQuoteNotFound quoteId) = Just $ "Quote not found: " <> quoteId
  toMessage ChangeServiceTierQuoteTierMismatch = Just "Quote service tier does not match requested tier."
  toMessage ChangeServiceTierQuoteNoFarePolicy = Just "Quote does not have a fare policy."

instance IsHTTPError ChangeServiceTierError where
  toErrorCode = \case
    ChangeServiceTierNotSupported -> "CHANGE_SERVICE_TIER_NOT_SUPPORTED"
    ChangeServiceTierInvalidBookingStatus _ -> "CHANGE_SERVICE_TIER_INVALID_BOOKING_STATUS"
    ChangeServiceTierSameTier -> "CHANGE_SERVICE_TIER_SAME_TIER"
    ChangeServiceTierQuoteNotFound _ -> "CHANGE_SERVICE_TIER_QUOTE_NOT_FOUND"
    ChangeServiceTierQuoteTierMismatch -> "CHANGE_SERVICE_TIER_QUOTE_TIER_MISMATCH"
    ChangeServiceTierQuoteNoFarePolicy -> "CHANGE_SERVICE_TIER_QUOTE_NO_FARE_POLICY"
  toHttpCode = \case
    ChangeServiceTierNotSupported -> E400
    ChangeServiceTierInvalidBookingStatus _ -> E400
    ChangeServiceTierSameTier -> E400
    ChangeServiceTierQuoteNotFound _ -> E400
    ChangeServiceTierQuoteTierMismatch -> E400
    ChangeServiceTierQuoteNoFarePolicy -> E500

instance IsAPIError ChangeServiceTierError

data AddBaggageError
  = AddBaggageNotSupported
  | AddBaggageInvalidBookingStatus Text
  | AddBaggageExceedsMax Int
  | AddBaggageFarePolicyNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AddBaggageError

instance IsBaseError AddBaggageError where
  toMessage AddBaggageNotSupported = Just "Add baggage is currently supported only for RideOTP bookings."
  toMessage (AddBaggageInvalidBookingStatus status) = Just $ "Cannot add baggage in booking status: " <> status
  toMessage (AddBaggageExceedsMax maxN) = Just $ "Number of luggages exceeds maximum allowed: " <> show maxN
  toMessage (AddBaggageFarePolicyNotFound quoteId) = Just $ "Fare policy not found for quoteId: " <> quoteId

instance IsHTTPError AddBaggageError where
  toErrorCode = \case
    AddBaggageNotSupported -> "ADD_BAGGAGE_NOT_SUPPORTED"
    AddBaggageInvalidBookingStatus _ -> "ADD_BAGGAGE_INVALID_BOOKING_STATUS"
    AddBaggageExceedsMax _ -> "ADD_BAGGAGE_EXCEEDS_MAX"
    AddBaggageFarePolicyNotFound _ -> "ADD_BAGGAGE_FARE_POLICY_NOT_FOUND"
  toHttpCode = \case
    AddBaggageNotSupported -> E400
    AddBaggageInvalidBookingStatus _ -> E400
    AddBaggageExceedsMax _ -> E400
    AddBaggageFarePolicyNotFound _ -> E500

instance IsAPIError AddBaggageError

data IntegratedBPPConfigError
  = IntegratedBPPConfigNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''IntegratedBPPConfigError

instance IsBaseError IntegratedBPPConfigError where
  toMessage = \case
    IntegratedBPPConfigNotFound -> Just "Integrated BPP Config not found"

instance IsHTTPError IntegratedBPPConfigError where
  toErrorCode = \case
    IntegratedBPPConfigNotFound -> "INTEGRATED_BPP_CONFIG_NOT_FOUND"
  toHttpCode = \case
    IntegratedBPPConfigNotFound -> E404

instance IsAPIError IntegratedBPPConfigError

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

data LedgerAdjustmentError
  = LedgerAdjustmentDoesNotExist Text
  | LedgerAdjustmentAlreadyExists Text
  | LedgerAdjustmentInProgress
  | LedgerAdjustmentCategoryNotSupported Text
  | LedgerAdjustmentReferenceTypeNotSupported Text Text [Text]
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''LedgerAdjustmentError

instance IsBaseError LedgerAdjustmentError where
  toMessage (LedgerAdjustmentDoesNotExist adjustmentRequestId) =
    Just $ "Ledger adjustment request \"" <> adjustmentRequestId <> "\" does not exist."
  toMessage (LedgerAdjustmentAlreadyExists referenceId) =
    Just $ "Ledger adjustment request for reference \"" <> referenceId <> "\" already exists."
  toMessage LedgerAdjustmentInProgress =
    Just "Ledger adjustment request is already in progress. Please try again."
  toMessage (LedgerAdjustmentCategoryNotSupported category) =
    Just $ "Ledger adjustment category \"" <> category <> "\" is not supported."
  toMessage (LedgerAdjustmentReferenceTypeNotSupported category referenceType supportedReferenceTypes) =
    Just $
      "Invalid reference type: "
        <> referenceType
        <> ". Supported reference types for category "
        <> category
        <> ": "
        <> T.intercalate ", " supportedReferenceTypes

instance IsHTTPError LedgerAdjustmentError where
  toErrorCode = \case
    LedgerAdjustmentDoesNotExist _ -> "LEDGER_ADJUSTMENT_DOES_NOT_EXIST"
    LedgerAdjustmentAlreadyExists _ -> "LEDGER_ADJUSTMENT_ALREADY_EXISTS"
    LedgerAdjustmentInProgress -> "LEDGER_ADJUSTMENT_IN_PROGRESS"
    LedgerAdjustmentCategoryNotSupported _ -> "LEDGER_ADJUSTMENT_CATEGORY_NOT_SUPPORTED"
    LedgerAdjustmentReferenceTypeNotSupported _ _ _ -> "LEDGER_ADJUSTMENT_REFERENCE_TYPE_NOT_SUPPORTED"
  toHttpCode = \case
    LedgerAdjustmentDoesNotExist _ -> E400
    LedgerAdjustmentAlreadyExists _ -> E400
    LedgerAdjustmentInProgress -> E409
    LedgerAdjustmentCategoryNotSupported _ -> E400
    LedgerAdjustmentReferenceTypeNotSupported _ _ _ -> E400

instance IsAPIError LedgerAdjustmentError

data ScheduledRideActivationError
  = ScheduledRideActivationTooEarly UTCTime
  | ScheduledRideDriverOnAnotherRide Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ScheduledRideActivationError

instance IsBaseError ScheduledRideActivationError where
  toMessage (ScheduledRideActivationTooEarly earliestActivationTime) =
    Just $ "Scheduled ride can be activated only after " <> show earliestActivationTime <> "."
  toMessage (ScheduledRideDriverOnAnotherRide driverId) =
    Just $ "Driver \"" <> driverId <> "\" is on another ride. Finish it before activating the scheduled ride."

instance IsHTTPError ScheduledRideActivationError where
  toErrorCode = \case
    ScheduledRideActivationTooEarly _ -> "SCHEDULED_RIDE_ACTIVATION_TOO_EARLY"
    ScheduledRideDriverOnAnotherRide _ -> "SCHEDULED_RIDE_DRIVER_ON_ANOTHER_RIDE"
  toHttpCode = \case
    ScheduledRideActivationTooEarly _ -> E400
    ScheduledRideDriverOnAnotherRide _ -> E400

instance IsAPIError ScheduledRideActivationError

data ManualTollChargeError
  = ManualTollChargeNotAllowed
  | ManualTollChargeAboveLimit HighPrecMoney
  | TollChargeApprovalRequired
  | TollChargeApprovalRejected
  | TollChargeApprovalAttemptsExhausted
  | TollChargeApprovalNotPending
  | TollChargeApprovalRequestFailed
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ManualTollChargeError

instance IsBaseError ManualTollChargeError where
  toMessage = \case
    ManualTollChargeNotAllowed -> Just "A manual toll charge is not allowed for this ride."
    ManualTollChargeAboveLimit limit -> Just $ "The toll charge cannot be more than " <> show limit <> "."
    TollChargeApprovalRequired -> Just "The customer must approve this toll charge before the ride can end."
    TollChargeApprovalRejected -> Just "The customer rejected this toll charge; the driver must declare a new amount."
    TollChargeApprovalAttemptsExhausted -> Just "The customer has rejected this toll the maximum number of times; the ride will end unsettled."
    TollChargeApprovalNotPending -> Just "There is no toll charge waiting for the customer's decision."
    TollChargeApprovalRequestFailed -> Just "The toll charge approval request could not be sent to the customer."

instance IsHTTPError ManualTollChargeError where
  toErrorCode = \case
    ManualTollChargeNotAllowed -> "MANUAL_TOLL_CHARGE_NOT_ALLOWED"
    ManualTollChargeAboveLimit _ -> "MANUAL_TOLL_CHARGE_ABOVE_LIMIT"
    TollChargeApprovalRequired -> "TOLL_CHARGE_APPROVAL_REQUIRED"
    TollChargeApprovalRejected -> "TOLL_CHARGE_APPROVAL_REJECTED"
    TollChargeApprovalAttemptsExhausted -> "TOLL_CHARGE_APPROVAL_ATTEMPTS_EXHAUSTED"
    TollChargeApprovalNotPending -> "TOLL_CHARGE_APPROVAL_NOT_PENDING"
    TollChargeApprovalRequestFailed -> "TOLL_CHARGE_APPROVAL_REQUEST_FAILED"

  toHttpCode = \case
    ManualTollChargeNotAllowed -> E400
    ManualTollChargeAboveLimit _ -> E400
    TollChargeApprovalRequired -> E400
    TollChargeApprovalRejected -> E400
    TollChargeApprovalAttemptsExhausted -> E400
    TollChargeApprovalNotPending -> E400
    TollChargeApprovalRequestFailed -> E500

instance IsAPIError ManualTollChargeError

data CollectPaymentError
  = -- | A shared-route run: each passenger pays their own fixed ticket fare, there is no single fare to collect.
    CollectPaymentNotApplicableForSharedRoute
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CollectPaymentError

instance IsBaseError CollectPaymentError where
  toMessage = \case
    CollectPaymentNotApplicableForSharedRoute -> Just "Payment can not be collected for a shared-route run: each passenger pays their own ticket fare."

instance IsHTTPError CollectPaymentError where
  toErrorCode = \case
    CollectPaymentNotApplicableForSharedRoute -> "COLLECT_PAYMENT_NOT_APPLICABLE_FOR_SHARED_ROUTE"

  toHttpCode = \case
    CollectPaymentNotApplicableForSharedRoute -> E400

instance IsAPIError CollectPaymentError

data RideFeedbackError
  = RideFeedbackConfigNotFound Text
  | RideFeedbackConfigAlreadyExists Text
  | RideFeedbackInvalidConfig [Text]
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RideFeedbackError

instance IsBaseError RideFeedbackError where
  toMessage = \case
    RideFeedbackConfigNotFound configId -> Just $ "Ride feedback question " <> configId <> " not found in this city."
    RideFeedbackConfigAlreadyExists questionKey -> Just $ "A ride feedback question with key " <> questionKey <> " already exists in this city."
    RideFeedbackInvalidConfig errors -> Just $ "Invalid ride feedback question: " <> T.intercalate "; " errors

instance IsHTTPError RideFeedbackError where
  toErrorCode = \case
    RideFeedbackConfigNotFound _ -> "RIDE_FEEDBACK_CONFIG_NOT_FOUND"
    RideFeedbackConfigAlreadyExists _ -> "RIDE_FEEDBACK_CONFIG_ALREADY_EXISTS"
    RideFeedbackInvalidConfig _ -> "RIDE_FEEDBACK_INVALID_CONFIG"
  toHttpCode = \case
    RideFeedbackConfigNotFound _ -> E404
    RideFeedbackConfigAlreadyExists _ -> E400
    RideFeedbackInvalidConfig _ -> E400

instance IsAPIError RideFeedbackError

data RideEvidenceError
  = RideEvidenceDisabled
  | RideEvidenceNotAllowed
  | RideEvidenceWindowClosed
  | RideEvidenceLimitReached
  | RideEvidenceUploadLimitReached
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RideEvidenceError

instance IsBaseError RideEvidenceError where
  toMessage = \case
    RideEvidenceDisabled -> Just "Adding proofs is no longer available."
    RideEvidenceNotAllowed -> Just "Proofs cannot be added to an upcoming ride."
    RideEvidenceWindowClosed -> Just "The time for adding proofs to this ride has passed."
    RideEvidenceLimitReached -> Just "The maximum number of proofs for this ride has been reached."
    RideEvidenceUploadLimitReached -> Just "Too many uploads. Try again later."

instance IsHTTPError RideEvidenceError where
  toErrorCode = \case
    RideEvidenceDisabled -> "RIDE_EVIDENCE_DISABLED"
    RideEvidenceNotAllowed -> "RIDE_EVIDENCE_NOT_ALLOWED"
    RideEvidenceWindowClosed -> "RIDE_EVIDENCE_WINDOW_CLOSED"
    RideEvidenceLimitReached -> "RIDE_EVIDENCE_LIMIT_REACHED"
    RideEvidenceUploadLimitReached -> "RIDE_EVIDENCE_UPLOAD_LIMIT_REACHED"

  toHttpCode = \case
    RideEvidenceDisabled -> E400
    RideEvidenceNotAllowed -> E400
    RideEvidenceWindowClosed -> E400
    RideEvidenceLimitReached -> E400
    RideEvidenceUploadLimitReached -> E429

instance IsAPIError RideEvidenceError

-- RSF verify / allocate / send for a message date whose IST day has not ended yet.
newtype RsfError = RsfDayNotClosed Text
  deriving (Eq, Show, IsBecknAPIError)

instance IsBaseError RsfError where
  toMessage (RsfDayNotClosed msg) = Just msg

instance IsHTTPError RsfError where
  toErrorCode (RsfDayNotClosed _) = "RSF_DAY_NOT_CLOSED"
  toHttpCode (RsfDayNotClosed _) = E400

instance IsAPIError RsfError

instanceExceptionWithParent 'HTTPException ''RsfError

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
    DepotManagerDoesNotHaveAccessToFleet _ _ -> E403
    DepotFleetInfoNotFound _ -> E400

instance IsAPIError DepotManagerError

data PublicTransportBlockError
  = BusBlocked Text
  | BusBlockNotAllowed Text
  | BusBlockLimitExceeded Int
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PublicTransportBlockError

instance IsBaseError PublicTransportBlockError where
  toMessage = \case
    BusBlocked vehicleNumber -> Just $ "Bus with vehicle number " <> vehicleNumber <> " is already blocked."
    BusBlockNotAllowed personId -> Just $ "Person " <> personId <> " is not allowed to block/unblock buses."
    BusBlockLimitExceeded maxLimit -> Just $ "Bus block limit exceeded (max " <> show maxLimit <> ")."

instance IsHTTPError PublicTransportBlockError where
  toErrorCode = \case
    BusBlocked _ -> "BUS_BLOCKED"
    BusBlockNotAllowed _ -> "BUS_BLOCK_NOT_ALLOWED"
    BusBlockLimitExceeded _ -> "BUS_BLOCK_LIMIT_EXCEEDED"
  toHttpCode = \case
    BusBlocked _ -> E403
    BusBlockNotAllowed _ -> E403
    BusBlockLimitExceeded _ -> E403

instance IsAPIError PublicTransportBlockError

-- Passes upstream rider-app status + APIError envelope through unchanged.
data BapProxyError = BapProxyResponseError HttpCode Text (Maybe Text) Value
  deriving (Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''BapProxyError

instance IsBaseError BapProxyError where
  toMessage (BapProxyResponseError _ _ msg _) = msg

instance IsHTTPError BapProxyError where
  toErrorCode (BapProxyResponseError _ code _ _) = code
  toHttpCode (BapProxyResponseError code _ _ _) = code

instance IsAPIError BapProxyError where
  toPayload (BapProxyResponseError _ _ _ payload) = payload

instance FromResponse BapProxyError where
  fromResponse (Response status _ _ body) = do
    APIError code message payload <- decode body
    pure $ BapProxyResponseError (codeToHttpCodeWith500Default (HTTP.statusCode status)) code message payload

data EInvoiceError
  = EInvoiceMissingTaxRecord Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''EInvoiceError

instance IsBaseError EInvoiceError where
  toMessage (EInvoiceMissingTaxRecord invoiceNumber) =
    Just $ "No GST record (indirect_tax_transaction) for invoice \"" <> invoiceNumber <> "\"; nothing to report on e-invoice."

instance IsHTTPError EInvoiceError where
  toErrorCode = \case
    EInvoiceMissingTaxRecord _ -> "E_INVOICE_MISSING_TAX_RECORD"
  toHttpCode = \case
    EInvoiceMissingTaxRecord _ -> E500

instance IsAPIError EInvoiceError

-- | Zone Live Bookings: starting an OTP ride from the dashboard with the code the rider reads out.
data ZoneLiveBookingsError
  = -- | The code does not match; how many tries are left before the booking or the agent is blocked.
    ZoneRideOtpIncorrect Int
  | -- | Too many wrong codes on this booking or by this agent; minutes until tries open again.
    ZoneRideOtpTriesBlocked Int
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ZoneLiveBookingsError

instance IsBaseError ZoneLiveBookingsError where
  toMessage = \case
    ZoneRideOtpIncorrect triesLeft -> Just $ "Wrong ride code. " <> show triesLeft <> (if triesLeft == 1 then " try left." else " tries left.")
    ZoneRideOtpTriesBlocked minutes -> Just $ "Too many wrong ride codes. Try again in " <> show minutes <> (if minutes == 1 then " minute." else " minutes.")

instance IsHTTPError ZoneLiveBookingsError where
  toErrorCode = \case
    ZoneRideOtpIncorrect _ -> "ZONE_RIDE_OTP_INCORRECT"
    ZoneRideOtpTriesBlocked _ -> "ZONE_RIDE_OTP_TRIES_BLOCKED"
  toHttpCode = \case
    ZoneRideOtpIncorrect _ -> E400
    ZoneRideOtpTriesBlocked _ -> E429

instance IsAPIError ZoneLiveBookingsError

-- | Why a ride can't take a partial-payment dispute, sent in errorPayload.reasonCode.
data PaymentDisputeIneligibility
  = RideNotCompleted
  | DisputeWindowOver
  | RidePaidOnline
  deriving (Eq, Show)

data PaymentDisputeError
  = PaymentDisputeNotEnabled
  | PaymentDisputeRideNotEligible PaymentDisputeIneligibility
  | PaymentDisputeInvalidAmount
  | PaymentDisputeAlreadyRaised
  | PaymentDisputeTryLimitReached
  | PaymentDisputeInProgress
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PaymentDisputeError

instance IsBaseError PaymentDisputeError where
  toMessage = \case
    PaymentDisputeNotEnabled -> Just "Payment disputes are not enabled in this city."
    PaymentDisputeRideNotEligible _ -> Just "A payment dispute can be raised only for a completed cash ride that ended in the last 7 days."
    PaymentDisputeInvalidAmount -> Just "The amount received must be more than zero and less than the ride fare."
    PaymentDisputeAlreadyRaised -> Just "A payment dispute is already raised for this ride."
    PaymentDisputeTryLimitReached -> Just "Too many screenshots were rejected for this ride."
    PaymentDisputeInProgress -> Just "A screenshot for this ride is already being checked."

instance IsHTTPError PaymentDisputeError where
  toErrorCode = \case
    PaymentDisputeNotEnabled -> "PAYMENT_DISPUTE_NOT_ENABLED"
    PaymentDisputeRideNotEligible _ -> "PAYMENT_DISPUTE_RIDE_NOT_ELIGIBLE"
    PaymentDisputeInvalidAmount -> "PAYMENT_DISPUTE_INVALID_AMOUNT"
    PaymentDisputeAlreadyRaised -> "PAYMENT_DISPUTE_ALREADY_RAISED"
    PaymentDisputeTryLimitReached -> "PAYMENT_DISPUTE_TRY_LIMIT_REACHED"
    PaymentDisputeInProgress -> "PAYMENT_DISPUTE_IN_PROGRESS"
  toHttpCode = \case
    PaymentDisputeNotEnabled -> E403
    PaymentDisputeRideNotEligible _ -> E400
    PaymentDisputeInvalidAmount -> E400
    PaymentDisputeAlreadyRaised -> E400
    PaymentDisputeTryLimitReached -> E429
    PaymentDisputeInProgress -> E409

instance IsAPIError PaymentDisputeError where
  toPayload = \case
    PaymentDisputeRideNotEligible reason -> object ["reasonCode" .= paymentDisputeIneligibilityCode reason]
    _ -> Null

paymentDisputeIneligibilityCode :: PaymentDisputeIneligibility -> Text
paymentDisputeIneligibilityCode = \case
  RideNotCompleted -> "RIDE_NOT_COMPLETED"
  DisputeWindowOver -> "DISPUTE_WINDOW_OVER"
  RidePaidOnline -> "RIDE_PAID_ONLINE"
