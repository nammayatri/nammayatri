{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -freduction-depth=0 #-}

module Domain.Types.Booking.API where

-- TODO:Move api entity of booking to UI

import qualified API.Types.UI.BookingDeposit as DepositAPI
import qualified API.Types.UI.SharedCabInternal as SharedCabAPI
import qualified BecknV2.OnDemand.Enums as VehicleCategory
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import Data.Aeson (eitherDecode, encode)
import qualified Data.HashMap.Strict as HM
import Data.Hashable (hash)
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import qualified Data.Text as T
import Data.Time.Calendar (Day)
import qualified Domain.Action.UI.FareBreakup as DAFareBreakup
import qualified Domain.Action.UI.Location as SLoc
import Domain.Action.UI.TollChargeApproval (TollChargeApprovalRequestRes, acknowledgeSurfacedTollChargeApproval, getPendingTollChargeApproval)
import Domain.Types
import Domain.Types.Booking
import Domain.Types.BookingCancellationReason
import qualified Domain.Types.BookingPartiesLink as Fields
import Domain.Types.BookingStatus
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.BppDetails as DBppDetails
import Domain.Types.CancellationReason
import qualified Domain.Types.Exophone as DExophone
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import Domain.Types.Extra.Ride (AcUpgradeAPIEntity (..), CollectedFareAPIEntity (..), RideAPIEntity (..))
import qualified Domain.Types.Extra.RiderCharge as RC
import Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Journey as DJourney
import Domain.Types.Location (Location, LocationAPIEntity)
import qualified Domain.Types.LocationMapping as Fields
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DOSC
import qualified Domain.Types.OfferEntity as DOfferEntity
import Domain.Types.ParcelType as DParcel
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.ServiceTierType as DVST
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.StopInformation as DSI
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import qualified Domain.Types.Trip as Trip
import Domain.Types.VehicleVariant (VehicleVariant (..))
import Environment (Flow)
import EulerHS.Prelude hiding (elem, find, id, length, map, notElem, null)
import Kernel.Beam.Functions
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.FleetEngine.Config as Fields
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (ServiceFlow)
import qualified Kernel.External.Types as Lang
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.TH (mkHttpInstancesForEnum)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQPaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified Lib.Types.SpecialLocation as SL
import Lib.Yudhishthira.Storage.Beam.BeamFlow (BeamFlow)
import qualified Safety.Domain.Types.Sos as SafetyDSos
import qualified Safety.Storage.CachedQueries.Sos as SafetyCQSos
import qualified Safety.Storage.Queries.Sos as SafetyQSos
import SharedLogic.DriverNumber (getDriverMobileNumber)
import SharedLogic.EditLocationThrottle (isWaitingForDriver)
import qualified SharedLogic.FareBreakdown as SFareBreakdown
import qualified SharedLogic.FareUpdateReason as FareUpdate
import qualified SharedLogic.Offer as SOffer
import SharedLogic.Quote (findServiceTierText)
import qualified SharedLogic.RiderPayment.Policy as ChargePolicy
import qualified SharedLogic.Settlement as Settlement
import qualified SharedLogic.SharedRoute.Passengers as Passengers
import qualified SharedLogic.Type as SLT
import Storage.Beam.Sos ()
import qualified Storage.CachedQueries.BppDetails as CQBPP
import qualified Storage.CachedQueries.Exophone as CQExophone
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantServiceConfig as QOMSC
import qualified Storage.CachedQueries.Sos as CQSos
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.JourneyLeg as QJL
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.StopInformation as QSI
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.JSON as J
import Tools.Metrics (CoreMetrics)
import qualified Tools.Schema as S
import qualified Tools.SharedRedisKeys as SharedRedisKeys

data BookingAPIEntity = BookingAPIEntity
  { id :: Id Booking,
    -- A rescheduled booking is sent as REALLOCATED (with isRescheduled), which every app version can read.
    status :: BookingStatus,
    isRescheduled :: Bool,
    agencyName :: Text,
    agencyNumber :: Maybe Text,
    riderMobileNumber :: Maybe Text,
    riderName :: Maybe Text,
    estimatedFare :: Money,
    isBookingUpdated :: Bool,
    eligibleForBetterDriverSearch :: Maybe Bool,
    -- Set after a better-driver swap: the new Booking to switch polling to.
    supersededByBookingId :: Maybe (Id Booking),
    betterDriverAbortRadiusMeters :: Maybe Int,
    discount :: Maybe Money,
    estimatedTotalFare :: Money,
    estimatedFareWithCurrency :: PriceAPIEntity,
    discountWithCurrency :: Maybe PriceAPIEntity,
    estimatedTotalFareWithCurrency :: PriceAPIEntity,
    fromLocation :: LocationAPIEntity,
    initialPickupLocation :: LocationAPIEntity,
    driversPreviousRideDropLocLat :: Maybe Double,
    driversPreviousRideDropLocLon :: Maybe Double,
    rideList :: [RideAPIEntity],
    hasNightIssue :: Bool,
    tripTerms :: [Text],
    estimatedFareBreakup :: [FareBreakupAPIEntity],
    fareBreakup :: [FareBreakupAPIEntity],
    bookingDetails :: BookingAPIDetails,
    tripCategory :: Maybe TripCategory,
    vehicleCategory :: Maybe VehicleCategory.VehicleCategory,
    rideScheduledTime :: UTCTime,
    returnTime :: Maybe UTCTime,
    rideStartTime :: Maybe UTCTime,
    rideEndTime :: Maybe UTCTime,
    duration :: Maybe Seconds,
    estimatedDuration :: Maybe Seconds,
    estimatedDistance :: Maybe HighPrecMeters,
    estimatedDistanceWithUnit :: Maybe Distance,
    merchantExoPhone :: Text,
    specialLocationTag :: Maybe Text,
    specialLocationName :: Maybe Text,
    pickupSpecialZoneInfo :: Maybe SpecialZoneGateInfo,
    paymentMethodId :: Maybe Payment.PaymentMethodId,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    paymentMode :: Maybe DMPM.PaymentMode,
    paymentUrl :: Maybe Text,
    hasDisability :: Maybe Bool,
    sosStatus :: Maybe SafetyDSos.SosStatus,
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    isPetRide :: Bool,
    isValueAddNP :: Bool,
    vehicleServiceTierType :: DVST.ServiceTierType,
    vehicleServiceTierSeatingCapacity :: Maybe Int,
    vehicleServiceTierLuggageCapacity :: Maybe Int,
    numberOfPassengers :: Maybe Int,
    numberOfCheckInBags :: Maybe Int,
    numberOfCabinBags :: Maybe Int,
    vehicleServiceTierAirConditioned :: Maybe Double,
    vehicleIconUrl :: Maybe Text,
    billingCategory :: SLT.BillingCategory,
    isAirConditioned :: Maybe Bool,
    driverCancellationNotAllowed :: Maybe Bool,
    serviceTierName :: Maybe Text,
    serviceTierShortDesc :: Maybe Text,
    isScheduled :: Bool,
    isAlreadyFav :: Maybe Bool,
    favCount :: Maybe Int,
    cancellationReason :: Maybe BookingCancellationReasonAPIEntity,
    estimatedEndTimeRange :: Maybe DRide.EstimatedEndTimeRange,
    isSafetyPlus :: Bool,
    isInsured :: Maybe Bool,
    insuredAmount :: Maybe Text,
    mbJourneyId :: Maybe (Id DJourney.Journey),
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    displayBookingId :: Maybe Text,
    driverPreference :: Maybe [Text],
    specialLocationSupportNumber :: Maybe Text,
    commissionCharge :: Maybe HighPrecMoney,
    componentGrossMultipliers :: Maybe (FB.RideTaxRates PaymentCharge.GrossMultiplier),
    taxRates :: Maybe Tax.RiderTaxRates,
    bookingDepositAmount :: Maybe HighPrecMoney,
    bookingDeposit :: Maybe BookingDepositInfo,
    refunds :: [RideRefundInfo],
    fareSettlementType :: Maybe SL.FareSettlementType,
    cardInfo :: Maybe RideCardInfo,
    -- | True while the rider is inside a silent reallocation window: the driver cancelled
    -- and a new one is being found, but the app should keep showing the trip as assigned.
    isSilentReallocation :: Maybe Bool,
    parentSearchRequestLocationInfo :: Maybe ParentSearchRequestLocationInfo,
    fleetEngineEnabled :: Maybe Bool,
    rentalStops :: Maybe [RentalStopAPIEntity],
    maxPendingRentalStops :: Maybe Int,
    stopsVersion :: Maybe Int,
    fareUpdateInfo :: Maybe FareUpdate.FareUpdateInfo,
    -- | The booked offer while the booking has no active ride; once a ride is assigned the ride carries it.
    selectedOffers :: Maybe SOffer.OffersRespAPIEntity,
    -- | A seat on a shared-route run (a rider's recurring trip on one date): its stop, trip and times, what the rider may
    -- still do with it, and the other riders on the run once it has a ride. Filled by the booking status and list
    -- actions (Domain.Action.UI.Booking.withSharedRun); Nothing for any other booking.
    sharedRun :: Maybe SharedRunAPIEntity
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | A seat's run as the rider sees it. Before its session's plan is fixed: the base trip and stop, or nothing yet
-- (routeId and tripId empty); once fixed: the final trip and times, and the plan it was confirmed on. The driver, vehicle,
-- fare and status come with the booking as for any ride. Cancel is rideBooking/{id}/cancel while the change window is
-- open; reschedule is recurringTrip/ride/reschedule onto one of rescheduleOptions.
data SharedRunAPIEntity = SharedRunAPIEntity
  { serviceDate :: Day,
    session :: DShuttleTrip.ShuttleSession,
    -- | the session's plan is fixed: trip and times are final
    finalised :: Bool,
    -- | the rider's own stop: their pickup (morning) or drop (evening)
    stopCode :: Maybe Text,
    stopName :: Maybe Text,
    stopLat :: Maybe Double,
    stopLon :: Maybe Double,
    routeId :: Maybe Text,
    tripId :: Maybe Text,
    -- | when the shuttle is at the stop the rider boards at, and when it reaches the stop they leave at
    boardingTime :: Maybe UTCTime,
    arrivalTime :: Maybe UTCTime,
    canCancel :: Bool,
    canReschedule :: Bool,
    -- | the other departures of the date and session that stop at the rider's stop with a free seat
    rescheduleOptions :: [SeatRescheduleOption],
    officeName :: Maybe Text,
    -- | FR or DR: the plan the session was confirmed on
    plan :: Maybe Text,
    -- | once the run has its ride (a driver): the other riders on it, every seat ride on the run's BPP ride but this one
    passengers :: Maybe [SharedCabAPI.SharedRunPassenger],
    -- | how long the shuttle waits at a stop before leaving (the planner's stopWaitSec): the rider's waiting time at
    -- their pickup, in place of a fare's free waiting time, with no waiting charge after it
    stopWaitSec :: Maybe Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data SeatRescheduleOption = SeatRescheduleOption
  { routeId :: Text,
    tripId :: Text,
    boardingTime :: UTCTime,
    arrivalTime :: UTCTime,
    freeSeats :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data RentalStopAPIEntity = RentalStopAPIEntity
  { location :: LocationAPIEntity,
    reachedAt :: Maybe UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data BookingDepositInfo = BookingDepositInfo
  { amount :: HighPrecMoney,
    status :: DepositAPI.BookingDepositStatus,
    refunds :: [RideRefundInfo]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data RideCardInfo = RideCardInfo
  { cardBrand :: Maybe Text,
    cardIsin :: Maybe Text,
    cardLastFourDigits :: Maybe Text,
    cardIssuer :: Maybe Text,
    cardType :: Maybe Text,
    paymentInitiatedAt :: Maybe UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | One row per refund attempt, newest first. A row exists only once a refund was approved and sent
--   to the gateway, so open and rejected requests never appear. Retries append a row; only the latest
--   of a retried chain is non-FAILURE.
data RideRefundInfo = RideRefundInfo
  { id :: Id DRefunds.Refunds,
    status :: Payment.RefundStatus,
    amount :: HighPrecMoney,
    createdAt :: UTCTime,
    -- | Bank-traceable reference, assigned up to 7 business days after the refund succeeds and Nothing
    --   forever when the payment partner has no reference scheme. Reads the refunds.arn column, which
    --   predates the non-card methods that also populate it.
    reference :: Maybe Text,
    referenceType :: Maybe Text, -- acquirer_reference_number | stan | rrn; cards only
    completedAt :: Maybe UTCTime,
    arnGeneratedAt :: Maybe UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data BookingCancellationReasonAPIEntity = BookingCancellationReasonAPIEntity
  { additionalInfo :: Maybe Text,
    reasonCode :: Maybe CancellationReasonCode,
    reasonStage :: Maybe CancellationStage,
    source :: CancellationSource,
    faultParty :: Maybe FaultParty
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | specialLocationId/gateId of the pickup special zone, parsed from Booking.pickupArea
-- (e.g. "Pickup_<specialLocationId>_Gate_<gateId>"). That string is the same value
-- driver-app's Domain.Action.Beckn.Select resolves and dispatches drivers against, copied
-- through Quote.area at on_select time, so this is guaranteed to agree with driver-app --
-- deliberately not re-derived from lat/lng on this side.
data SpecialZoneGateInfo = SpecialZoneGateInfo
  { specialLocationId :: Maybe Text,
    gateId :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

mkSpecialZoneGateInfo :: Maybe Text -> Maybe SpecialZoneGateInfo
mkSpecialZoneGateInfo mbPickupArea = do
  area <- mbPickupArea >>= Kernel.Prelude.readMaybe . T.unpack
  let specialLocationId = SL.pickupSpecialZoneIdFromArea area
      gateId = SL.pickupGateIdFromArea area
  if isNothing specialLocationId && isNothing gateId
    then Nothing
    else Just SpecialZoneGateInfo {specialLocationId, gateId}

data BookingStatusAPIEntity = BookingStatusAPIEntity
  { id :: Id Booking,
    isBookingUpdated :: Bool,
    bookingStatus :: BookingStatus,
    rideStatus :: Maybe DRide.RideStatus,
    talkedWithDriver :: Bool,
    estimatedEndTimeRange :: Maybe DRide.EstimatedEndTimeRange,
    driverArrivalTime :: Maybe UTCTime,
    driverArrivalStatus :: Maybe DRide.DriverArrivalStatus,
    destinationReachedAt :: Maybe UTCTime,
    returnStartedAt :: Maybe UTCTime,
    sosStatus :: Maybe SafetyDSos.SosStatus,
    driversPreviousRideDropLocLat :: Maybe Double,
    driversPreviousRideDropLocLon :: Maybe Double,
    stopInfo :: [DSI.StopInformation],
    batchConfig :: Maybe BatchConfig,
    isSafetyPlus :: Bool,
    cancellationReason :: Maybe BookingCancellationReasonAPIEntity,
    -- The tip is editable while the ride is running, and mid-ride it is NOT in fareBreakup (that
    -- list is rebuilt wholesale at ride completion). This is the only way the app can read back
    -- the tip it currently has set, e.g. after a restart. Mirrors RideAPIEntity.tipAmount.
    tipAmount :: Maybe PriceAPIEntity,
    bookingDepositAmount :: Maybe HighPrecMoney,
    pickupSpecialZoneInfo :: Maybe SpecialZoneGateInfo,
    isSilentReallocation :: Maybe Bool,
    tollChargeApproval :: Maybe TollChargeApprovalRequestRes,
    eligibleForBetterDriverSearch :: Maybe Bool,
    -- Set after a better-driver swap: the new Booking to switch polling to.
    supersededByBookingId :: Maybe (Id Booking),
    betterDriverAbortRadiusMeters :: Maybe Int,
    stopsVersion :: Maybe Int,
    isRescheduled :: Bool,
    -- | A scheduled ride whose driver set off to the pickup before its activation: when. The ride is still UPCOMING; the
    -- app may open its tracking from the scheduled ride.
    enrouteToPickupAt :: Maybe UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | The booking status apps are shown. RESCHEDULED is internal: older apps cannot decode it, so it
-- is sent as REALLOCATED (also a replaced booking) together with isRescheduled.
apiBookingStatus :: BookingStatus -> BookingStatus
apiBookingStatus = \case
  RESCHEDULED -> REALLOCATED
  status -> status

data FavouriteBookingAPIEntity = FavouriteBookingAPIEntity
  { id :: Id DRide.Ride,
    rideRating :: Maybe Int,
    fromLocation :: Location,
    toLocation :: Maybe Location,
    totalFare :: Maybe Money,
    startTime :: Maybe UTCTime,
    vehicleVariant :: Maybe VehicleVariant
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- do not change constructor names without changing fareProductConstructorModifier
data BookingAPIDetails
  = OneWayAPIDetails OneWayBookingAPIDetails
  | RentalAPIDetails RentalBookingAPIDetails
  | DriverOfferAPIDetails OneWayBookingAPIDetails
  | OneWaySpecialZoneAPIDetails OneWaySpecialZoneBookingAPIDetails
  | InterCityAPIDetails InterCityBookingAPIDetails
  | AmbulanceAPIDetails AmbulanceBookingAPIDetails
  | DeliveryAPIDetails DeliveryBookingAPIDetails
  | MeterRideAPIDetails MeterRideBookingAPIDetails
  | EasyBookingAPIDetails EasyBookingAPIDetails
  deriving (Show, Generic)

instance ToJSON BookingAPIDetails where
  toJSON = genericToJSON J.fareProductOptions

instance FromJSON BookingAPIDetails where
  parseJSON = genericParseJSON J.fareProductOptions

instance ToSchema BookingAPIDetails where
  declareNamedSchema = genericDeclareNamedSchema S.fareProductSchemaOptions

data RentalBookingAPIDetails = RentalBookingAPIDetails
  { stopLocation :: Maybe LocationAPIEntity,
    stops :: [LocationAPIEntity],
    otpCode :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- EasyBooking reuses Rental's wire shape (same fields), but gets its own
-- fareProductType tag ("EASY_BOOKING", see Tools/JSON.hs) instead of "RENTAL".
type EasyBookingAPIDetails = RentalBookingAPIDetails

data OneWayBookingAPIDetails = OneWayBookingAPIDetails
  { toLocation :: LocationAPIEntity,
    stops :: [LocationAPIEntity],
    estimatedDistance :: HighPrecMeters,
    estimatedDistanceWithUnit :: Distance,
    isUpgradedToCab :: Maybe Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data MeterRideBookingAPIDetails = MeterRideBookingAPIDetails
  { toLocation :: Maybe LocationAPIEntity,
    distanceCovered :: Maybe Distance
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data InterCityBookingAPIDetails = InterCityBookingAPIDetails
  { toLocation :: LocationAPIEntity,
    stops :: [LocationAPIEntity],
    estimatedDistance :: HighPrecMeters,
    otpCode :: Maybe Text,
    estimatedDistanceWithUnit :: Distance
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data AmbulanceBookingAPIDetails = AmbulanceBookingAPIDetails
  { toLocation :: LocationAPIEntity,
    estimatedDistance :: HighPrecMeters,
    estimatedDistanceWithUnit :: Distance
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data OneWaySpecialZoneBookingAPIDetails = OneWaySpecialZoneBookingAPIDetails
  { toLocation :: LocationAPIEntity,
    stops :: [LocationAPIEntity],
    estimatedDistance :: HighPrecMeters,
    estimatedDistanceWithUnit :: Distance,
    otpCode :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data DeliveryBookingAPIDetails = DeliveryBookingAPIDetails
  { toLocation :: LocationAPIEntity,
    estimatedDistance :: HighPrecMeters,
    estimatedDistanceWithUnit :: Distance,
    senderDetails :: DeliveryPersonDetailsAPIEntity,
    receiverDetails :: DeliveryPersonDetailsAPIEntity,
    requestorPartyRoles :: [Trip.PartyRole],
    parcelType :: DParcel.ParcelType,
    parcelQuantity :: Maybe Int
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data DeliveryPersonDetailsAPIEntity = DeliveryPersonDetailsAPIEntity
  { name :: Text,
    phoneNumber :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

makeBookingAPIEntity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, ServiceFlow m r, ClickhouseFlow m r, BeamFlow m r, CoreMetrics m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], HasRequestId r) =>
  Id Person.Person ->
  Booking ->
  Maybe DRide.Ride ->
  [DRide.Ride] ->
  [FareBreakup] ->
  [FareBreakup] ->
  Maybe DExophone.Exophone ->
  Maybe Payment.PaymentMethodId ->
  Bool ->
  Maybe SafetyDSos.SosStatus ->
  DBppDetails.BppDetails ->
  Bool ->
  Bool ->
  Maybe BookingCancellationReasonAPIEntity ->
  [RideRefundInfo] ->
  Maybe RideCardInfo ->
  m BookingAPIEntity
makeBookingAPIEntity requesterId booking activeRide allRides estimatedFareBreakups fareBreakups mbExophone paymentMethodId hasNightIssue mbSosStatus bppDetails isValueAddNP showPrevDropLocationLatLon mbCancellationReason refunds cardInfo =
  roundPriceByCurrency booking.estimatedFare.currency <$> do
    bookingDetails <- mkBookingAPIDetails booking requesterId
    merchant <- CQM.findById booking.merchantId
    let isOnlinePayment = maybe False (.onlinePayment) merchant
    rides <- mapM (buildRideAPIEntity (requesterId, booking, isOnlinePayment)) allRides
    person <- QP.findById requesterId >>= fromMaybeM (PersonNotFound requesterId.getId)
    riderMobile <- mapM decrypt person.mobileNumber
    let language = fromMaybe Lang.ENGLISH person.language
    -- a shuttle seat is made here, with no provider name for its tier: its tier's own name, else its type
    serviceTierName <- case booking.serviceTierName of
      Just text -> Just . fromMaybe text . storedText <$> findServiceTierText booking.merchantOperatingCityId language (ServiceTier_Name booking.vehicleServiceTierType) text
      Nothing
        | hasSharedRouteTrip booking.tripCategory ->
          Just . fromMaybe (show booking.vehicleServiceTierType) . storedText <$> findServiceTierText booking.merchantOperatingCityId language (ServiceTier_Name booking.vehicleServiceTierType) (show booking.vehicleServiceTierType)
        | otherwise -> pure Nothing
    serviceTierShortDesc <- traverse (\text -> fromMaybe text . storedText <$> findServiceTierText booking.merchantOperatingCityId language (ServiceTier_ShortDescription booking.vehicleServiceTierType) text) booking.serviceTierShortDesc
    let riderName =
          let names = catMaybes [person.firstName, person.middleName, person.lastName]
           in if null names then Nothing else Just $ T.intercalate " " names
    let providerNum = fromMaybe "+91" bppDetails.supportNumber
    mbJourneyLeg <- QJL.findByRideBooking booking
    fleetEngineEnabled <- lookupFleetEngineEnabled booking.merchantId booking.merchantOperatingCityId
    mbPaymentCharge <- Settlement.bookingPaymentChargeDetails booking
    mbRentalStops <- mkRentalStopsAPIEntity booking activeRide isValueAddNP
    mbStopsVersion <- bookingStopsVersion booking
    bookingSelectedOffers <-
      if isNothing activeRide && isJust booking.selectedOfferId && booking.status `notElem` [CANCELLED, COMPLETED, RESCHEDULED]
        then do
          mbBookingOfferEntity <- QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING
          mbShownOfferEntity <- case mbBookingOfferEntity >>= (.fixedPriceIncludedCharges) of
            Just includedCharges -> do
              dropInBookedZone <- SOffer.bookingDropInBookedZone booking includedCharges
              pure $ if dropInBookedZone then mbBookingOfferEntity else Nothing
            Nothing -> pure mbBookingOfferEntity
          pure $ mkBookingOffersResp booking <$> mbShownOfferEntity
        else pure Nothing
    bookingAPIEntity <-
      pure $
        BookingAPIEntity
          { id = booking.id,
            status = apiBookingStatus booking.status,
            isRescheduled = booking.status == RESCHEDULED,
            agencyName = bppDetails.name,
            agencyNumber = Just providerNum,
            riderMobileNumber = riderMobile,
            riderName = riderName,
            estimatedFare = booking.estimatedFare.amountInt,
            discount = booking.discount <&> (.amountInt),
            estimatedTotalFare = booking.estimatedTotalFare.amountInt,
            estimatedFareWithCurrency = mkRoundedPriceAPIEntity booking.estimatedFare,
            discountWithCurrency = mkRoundedPriceAPIEntity <$> booking.discount,
            estimatedTotalFareWithCurrency = mkRoundedPriceAPIEntity booking.estimatedTotalFare,
            fromLocation = SLoc.makeLocationAPIEntity booking.fromLocation,
            initialPickupLocation = SLoc.makeLocationAPIEntity booking.initialPickupLocation,
            rideList = rides,
            hasNightIssue = hasNightIssue,
            tripTerms = [],
            estimatedFareBreakup = DAFareBreakup.mkFareBreakupAPIEntity <$> FB.withoutHiddenLines (.description) estimatedFareBreakups,
            fareBreakup = DAFareBreakup.mkFareBreakupAPIEntity <$> FB.withoutHiddenLines (.description) fareBreakups,
            rideScheduledTime = booking.startTime,
            returnTime = booking.returnTime,
            bookingDetails,
            rideStartTime = activeRide >>= (.rideStartTime),
            rideEndTime = activeRide >>= (.rideEndTime),
            estimatedDistance = distanceToHighPrecMeters <$> booking.estimatedDistance,
            estimatedDistanceWithUnit = booking.estimatedDistance,
            estimatedDuration = booking.estimatedDuration,
            duration = getRideDuration activeRide,
            merchantExoPhone = maybe booking.primaryExophone (\exophone -> if not exophone.isPrimaryDown then exophone.primaryPhone else exophone.backupPhone) mbExophone,
            specialLocationTag = booking.specialLocationTag,
            specialLocationName = booking.specialLocationName,
            pickupSpecialZoneInfo = mkSpecialZoneGateInfo booking.pickupArea,
            paymentMethodId = paymentMethodId,
            paymentInstrument = booking.paymentInstrument,
            paymentMode = booking.paymentMode,
            paymentUrl = booking.paymentUrl,
            createdAt = booking.createdAt,
            updatedAt = booking.updatedAt,
            hasDisability = (Just . isJust) booking.disabilityTag,
            sosStatus = mbSosStatus,
            isBookingUpdated = booking.isBookingUpdated,
            eligibleForBetterDriverSearch = booking.eligibleForBetterDriverSearch,
            supersededByBookingId = Id <$> booking.supersededByBookingId,
            betterDriverAbortRadiusMeters = booking.betterDriverAbortRadiusMeters,
            isValueAddNP,
            merchantOperatingCityId = booking.merchantOperatingCityId,
            isPetRide = booking.isPetRide,
            vehicleServiceTierType = booking.vehicleServiceTierType,
            vehicleServiceTierSeatingCapacity = booking.vehicleServiceTierSeatingCapacity,
            vehicleServiceTierLuggageCapacity = booking.vehicleServiceTierLuggageCapacity,
            numberOfPassengers = booking.numberOfPassengers,
            numberOfCheckInBags = booking.numberOfCheckInBags,
            numberOfCabinBags = booking.numberOfCabinBags,
            vehicleServiceTierAirConditioned = booking.vehicleServiceTierAirConditioned,
            isAirConditioned = booking.isAirConditioned,
            driverCancellationNotAllowed = booking.driverCancellationNotAllowed,
            serviceTierName,
            serviceTierShortDesc,
            driversPreviousRideDropLocLat = if showPrevDropLocationLatLon then fmap (.lat) (activeRide >>= (.driversPreviousRideDropLoc)) else Nothing,
            driversPreviousRideDropLocLon = if showPrevDropLocationLatLon then fmap (.lon) (activeRide >>= (.driversPreviousRideDropLoc)) else Nothing,
            isScheduled = booking.isScheduled,
            cancellationReason = mbCancellationReason,
            isAlreadyFav = activeRide >>= (.isAlreadyFav),
            favCount = activeRide >>= (.favCount),
            tripCategory = booking.tripCategory,
            estimatedEndTimeRange = activeRide >>= (.estimatedEndTimeRange),
            vehicleIconUrl = fmap showBaseUrl booking.vehicleIconUrl,
            isSafetyPlus = fromMaybe False $ activeRide <&> (.isSafetyPlus),
            isInsured = Just booking.isInsured,
            insuredAmount = booking.insuredAmount,
            billingCategory = booking.billingCategory,
            vehicleCategory = booking.vehicleCategory,
            mbJourneyId = mbJourneyLeg <&> (.journeyId),
            displayBookingId = booking.displayBookingId,
            driverPreference = booking.driverPreference,
            specialLocationSupportNumber = booking.specialLocationSupportNumber,
            commissionCharge = booking.commission,
            componentGrossMultipliers = PaymentCharge.grossMultipliers mbPaymentCharge <$> booking.riderTaxRates,
            taxRates = booking.riderTaxRates,
            bookingDepositAmount = booking.bookingDepositAmount,
            bookingDeposit = Nothing,
            refunds = refunds,
            fareSettlementType = booking.fareSettlementType,
            cardInfo = cardInfo,
            isSilentReallocation = Nothing,
            parentSearchRequestLocationInfo = booking.parentSearchRequestLocationInfo,
            fleetEngineEnabled = fleetEngineEnabled,
            rentalStops = fst <$> mbRentalStops,
            maxPendingRentalStops = snd <$> mbRentalStops,
            stopsVersion = mbStopsVersion,
            fareUpdateInfo = Nothing,
            sharedRun = Nothing,
            selectedOffers = bookingSelectedOffers
          }

    mbFareUpdateInfo <- case (booking.status, zip allRides rides) of
      (COMPLETED, (domainRide, ride) : _)
        | not (null fareBreakups) ->
          FareUpdate.mkFareUpdateInfo booking.id booking.merchantOperatingCityId person.language (mkFareUpdateInput bookingAPIEntity domainRide ride)
      _ -> pure Nothing
    pure bookingAPIEntity {fareUpdateInfo = mbFareUpdateInfo}
  where
    getRideDuration :: Maybe DRide.Ride -> Maybe Seconds
    getRideDuration mbRide = do
      ride <- mbRide
      startTime <- ride.rideStartTime
      endTime <- ride.rideEndTime
      return $ nominalDiffTimeToSeconds $ diffUTCTime endTime startTime

mkFareUpdateInput :: BookingAPIEntity -> DRide.Ride -> RideAPIEntity -> FareUpdate.FareUpdateInput
mkFareUpdateInput entity domainRide ride =
  FareUpdate.FareUpdateInput
    { finalFareBreakup = entity.fareBreakup,
      estimatedFareBreakup = entity.estimatedFareBreakup,
      grossMultipliers = ride.componentGrossMultipliers <|> entity.componentGrossMultipliers,
      computedPrice = ride.computedPriceWithCurrency,
      tipInComputedPrice = (\withTip withoutTip -> max 0 (withTip.amount - withoutTip.amount)) <$> domainRide.totalFare <*> domainRide.fare,
      estimatedTotalFare = entity.estimatedTotalFareWithCurrency,
      rideStartTime = entity.rideStartTime,
      rideEndTime = entity.rideEndTime,
      estimatedDuration = entity.estimatedDuration,
      estimatedDistance = entity.estimatedDistance,
      chargeableDistance = ride.chargeableRideDistance,
      isRental = case entity.bookingDetails of
        RentalAPIDetails _ -> True
        _ -> False
    }

-- | Looks up the BAP FleetEngine service config for the city and returns its 'enabled' flag.
-- Nothing when no FE config exists for that city (consumer app treats as SDK-off).
lookupFleetEngineEnabled ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m (Maybe Bool)
lookupFleetEngineEnabled merchantId merchantOpCityId = do
  mbCfg <- QOMSC.findByMerchantOpCityIdAndService merchantId merchantOpCityId (DOSC.FleetEngineService DOSC.GoogleFleetEngine)
  pure $ case mbCfg of
    Just sc -> case sc.serviceConfig of
      DOSC.FleetEngineServiceConfig cfg -> cfg.enabled
      _ -> Nothing
    Nothing -> Nothing

mkBookingAPIDetails :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r) => Booking -> Id Person.Person -> m BookingAPIDetails
mkBookingAPIDetails booking requesterId = case booking.bookingDetails of
  OneWayDetails details -> return $ OneWayAPIDetails . mkOneWayAPIDetails $ details
  RentalDetails details -> do
    -- Only the stops picked at search: destinations reached and replaced mid-ride also end up in the
    -- booking's stops, without a stop record, and would read as not yet visited.
    searchStopsCount <- length <$> QLM.getLatestStopsByEntityId booking.transactionId
    return $ RentalAPIDetails . mkRentalAPIDetails $ keepSearchStops searchStopsCount details
  DriverOfferDetails details -> return $ DriverOfferAPIDetails . mkOneWayAPIDetails $ details
  OneWaySpecialZoneDetails details -> return $ OneWaySpecialZoneAPIDetails . mkOneWaySpecialZoneAPIDetails $ details
  InterCityDetails details -> return $ InterCityAPIDetails . mkInterCityAPIDetails $ details
  AmbulanceDetails details -> return $ AmbulanceAPIDetails . mkAmbulanceAPIDetails $ details
  DeliveryDetails details -> DeliveryAPIDetails <$> mkDeliveryAPIDetails details
  MeterRideDetails details -> return $ MeterRideAPIDetails . mkMeterRideAPIDetails $ details
  EasyBookingDetails details -> return $ EasyBookingAPIDetails . mkRentalAPIDetails $ details
  where
    mkOneWayAPIDetails OneWayBookingDetails {..} =
      OneWayBookingAPIDetails
        { toLocation = SLoc.makeLocationAPIEntity toLocation,
          estimatedDistance = distanceToHighPrecMeters distance,
          estimatedDistanceWithUnit = distance,
          isUpgradedToCab = isUpgradedToCab,
          stops = map SLoc.makeLocationAPIEntity stops
        }
    keepSearchStops n RentalBookingDetails {..} = RentalBookingDetails {stops = take n stops, ..}
    mkRentalAPIDetails RentalBookingDetails {..} =
      RentalBookingAPIDetails
        { stopLocation = SLoc.makeLocationAPIEntity <$> stopLocation,
          stops = map SLoc.makeLocationAPIEntity stops,
          ..
        }
    mkOneWaySpecialZoneAPIDetails OneWaySpecialZoneBookingDetails {..} =
      OneWaySpecialZoneBookingAPIDetails
        { toLocation = SLoc.makeLocationAPIEntity toLocation,
          estimatedDistance = distanceToHighPrecMeters distance,
          estimatedDistanceWithUnit = distance,
          stops = map SLoc.makeLocationAPIEntity stops,
          ..
        }
    mkInterCityAPIDetails InterCityBookingDetails {..} =
      InterCityBookingAPIDetails
        { toLocation = SLoc.makeLocationAPIEntity toLocation,
          estimatedDistance = distanceToHighPrecMeters distance,
          estimatedDistanceWithUnit = distance,
          stops = map SLoc.makeLocationAPIEntity stops,
          ..
        }
    mkAmbulanceAPIDetails AmbulanceBookingDetails {..} =
      AmbulanceBookingAPIDetails
        { toLocation = SLoc.makeLocationAPIEntity toLocation,
          estimatedDistance = distanceToHighPrecMeters distance,
          estimatedDistanceWithUnit = distance
        }
    mkMeterRideAPIDetails MeterRideBookingDetails {..} =
      MeterRideBookingAPIDetails
        { toLocation = SLoc.makeLocationAPIEntity <$> toLocation,
          ..
        }

    -- check later if sender info required --
    mkDeliveryAPIDetails :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r) => DeliveryBookingDetails -> m DeliveryBookingAPIDetails
    mkDeliveryAPIDetails (DeliveryBookingDetails {..}) = do
      allBookingParties <- QBPL.findAllByBookingId booking.id
      senderParty <- fromMaybeM (InternalError "No sender party found") $ find (\party -> party.partyType == Trip.DeliveryParty Trip.Sender) allBookingParties
      receiverParty <- fromMaybeM (InternalError "No receiver party found") $ find (\party -> party.partyType == Trip.DeliveryParty Trip.Receiver) allBookingParties
      senderPerson <- QP.findById senderParty.partyId >>= fromMaybeM (InternalError "No sender person found for delivery")
      receiverPerson <- QP.findById receiverParty.partyId >>= fromMaybeM (InternalError "No receiver person found for delivery")
      encSenderPhoneNumber <- fromMaybeM (InternalError "No sender phone number found") senderPerson.mobileNumber
      encReceiverPhoneNumber <- fromMaybeM (InternalError "No receiver phone number found") receiverPerson.mobileNumber
      decSenderPhoneNumber <- decrypt encSenderPhoneNumber
      decReceiverPhoneNumber <- decrypt encReceiverPhoneNumber
      -- accumulate all the party roles for this requestorId --
      let requestorPartyRoles =
            [Trip.Initiator | requesterId == booking.riderId]
              ++ [Trip.DeliveryRoleSender | requesterId == senderParty.partyId]
              ++ [Trip.DeliveryRoleReceiver | requesterId == receiverParty.partyId]
      return $
        DeliveryBookingAPIDetails
          { toLocation = SLoc.makeLocationAPIEntity toLocation,
            estimatedDistance = distanceToHighPrecMeters distance,
            estimatedDistanceWithUnit = distance,
            senderDetails = DeliveryPersonDetailsAPIEntity {name = senderParty.partyName, phoneNumber = decSenderPhoneNumber},
            receiverDetails = DeliveryPersonDetailsAPIEntity {name = receiverParty.partyName, phoneNumber = decReceiverPhoneNumber},
            ..
          }

makeFavouriteBookingAPIEntity :: DRide.Ride -> FavouriteBookingAPIEntity
makeFavouriteBookingAPIEntity ride = do
  FavouriteBookingAPIEntity
    { id = ride.id,
      rideRating = ride.rideRating,
      fromLocation = ride.fromLocation,
      toLocation = ride.toLocation,
      totalFare = (.amountInt) <$> ride.totalFare,
      startTime = ride.rideStartTime,
      vehicleVariant = Just ride.vehicleVariant
    }

getActiveSos :: (CacheFlow m r, EsqDBFlow m r) => Maybe DRide.Ride -> Id Person.Person -> m (Maybe SafetyDSos.SosStatus)
getActiveSos mbRide personId = do
  case mbRide of
    Nothing -> return Nothing
    Just ride -> do
      cached <- SafetyCQSos.findByRideId (cast ride.id)
      mbSosDetails <- case cached of
        Just x -> pure (Just x)
        Nothing -> do
          mbFromDb <- SafetyQSos.findByRideId (Just (cast ride.id))
          Kernel.Prelude.whenJust mbFromDb $ \sos -> SafetyCQSos.cacheSosIdByRideId (cast ride.id) sos
          pure mbFromDb
      case mbSosDetails of
        Nothing -> do
          mockSos :: Maybe SafetyDSos.SosMockDrill <- Redis.safeGet $ CQSos.mockSosKey personId
          return $ mockSos <&> (.status)
        Just sos -> return $ Just sos.status

getActiveSos' :: (CacheFlow m r, EsqDBFlow m r) => Maybe QRideLite.RideLite -> Id Person.Person -> m (Maybe SafetyDSos.SosStatus)
getActiveSos' mbRide personId = do
  case mbRide of
    Nothing -> return Nothing
    Just ride -> do
      cached <- SafetyCQSos.findByRideId (cast ride.id)
      mbSosDetails <- case cached of
        Just x -> pure (Just x)
        Nothing -> do
          mbFromDb <- SafetyQSos.findByRideId (Just (cast ride.id))
          Kernel.Prelude.whenJust mbFromDb $ \sos -> SafetyCQSos.cacheSosIdByRideId (cast ride.id) sos
          pure mbFromDb
      case mbSosDetails of
        Nothing -> do
          mockSos :: Maybe SafetyDSos.SosMockDrill <- Redis.safeGet $ CQSos.mockSosKey personId
          return $ mockSos <&> (.status)
        Just sos -> return $ Just sos.status

makeCancellationReasonAPIEntity :: BookingCancellationReason -> BookingCancellationReasonAPIEntity
makeCancellationReasonAPIEntity BookingCancellationReason {..} = BookingCancellationReasonAPIEntity {..}

mkRentalStopsAPIEntity :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Booking -> Maybe DRide.Ride -> Bool -> m (Maybe ([RentalStopAPIEntity], Int))
mkRentalStopsAPIEntity booking mbActiveRide isValueAddNP = case (booking.bookingDetails, mbActiveRide) of
  (RentalDetails _, Just ride) | isValueAddNP && ride.status `elem` [DRide.INPROGRESS, DRide.COMPLETED] -> do
    mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
    if maybe False (fromMaybe False . (.enableRentalStopUpdates)) mbRiderConfig
      then do
        stops <- getCurrentRentalStops booking ride
        let toAPIEntity stop = RentalStopAPIEntity {location = SLoc.makeLocationAPIEntity stop.location, reachedAt = stop.reachedAt}
        pure $ Just (map toAPIEntity stops, 5)
      else pure Nothing
  _ -> pure Nothing

data RentalStop = RentalStop
  { order :: Int,
    location :: Location,
    reachedAt :: Maybe UTCTime
  }

getRentalStops :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DRide.Ride -> m [RentalStop]
getRentalStops rideId = do
  mappings <- QLM.getLatestStopsByEntityId' rideId.getId
  stopsInfo <- QSI.findAllByRideIdFromKVAndDB rideId
  forM mappings $ \mapping -> do
    location <- QL.findById mapping.locationId >>= fromMaybeM (StopsLocationNotFound mapping.locationId.getId)
    let reachedAt = (.waitingTimeStart) <$> find (\stopInfo -> stopInfo.stopOrder == mapping.order) stopsInfo
    pure RentalStop {order = mapping.order, location, reachedAt}

getCurrentRentalStops :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Booking -> DRide.Ride -> m [RentalStop]
getCurrentRentalStops booking ride = do
  rideStops <- getRentalStops ride.id
  mbStopsVersion <- getRentalStopsVersion booking.id
  if isJust mbStopsVersion
    then pure rideStops
    else do
      searchStopsCount <- length <$> QLM.getLatestStopsByEntityId booking.transactionId
      let reachedStops = filter (isJust . (.reachedAt)) rideStops
          bookedPendingStops = if booking.hasStops == Just True then filter (isNothing . (.reachedAt)) (take searchStopsCount rideStops) else []
          mbSingleStopLocation
            | ride.status == DRide.COMPLETED = (.location) <$> listToMaybe (reverse rideStops)
            | otherwise = case booking.bookingDetails of
              RentalDetails details -> details.stopLocation
              _ -> Nothing
          isListed location = location.id `elem` map (.location.id) (reachedStops <> bookedPendingStops)
          mbSinglePendingStop = do
            singleStopLocation <- mbSingleStopLocation
            guard (not $ isListed singleStopLocation)
            find (\stop -> stop.location.id == singleStopLocation.id) rideStops
      pure $ reachedStops <> bookedPendingStops <> maybeToList mbSinglePendingStop

bookingStopsVersion :: (MonadFlow m, Redis.HedisFlow m r) => Booking -> m (Maybe Int)
bookingStopsVersion booking = case booking.bookingDetails of
  RentalDetails _ -> getRentalStopsVersion booking.id
  -- a seat on a shared-route run: the run's stops as listed now, so a stop taken off the run (its only rider left) or
  -- added to it (a rider joined there) changes the version the app's status poll compares
  OneWayDetails details | hasSharedRouteTrip booking.tripCategory -> pure (Just (hash (map (.id.getId) details.stops)))
  _ -> pure Nothing

getRentalStopsVersion :: (MonadFlow m, Redis.HedisFlow m r) => Id Booking -> m (Maybe Int)
getRentalStopsVersion bookingId = Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.get (rentalStopsVersionKey bookingId)

setRentalStopsVersion :: (MonadFlow m, Redis.HedisFlow m r) => Id Booking -> Int -> m ()
setRentalStopsVersion bookingId version = Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.setExp (rentalStopsVersionKey bookingId) version (2 * 24 * 60 * 60)

rentalStopsVersionKey :: Id Booking -> Text
rentalStopsVersionKey bookingId = "RentalStops:Version:BookingId-" <> bookingId.getId

buildBookingAPIEntity :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, ServiceFlow m r, ClickhouseFlow m r, BeamFlow m r, PaymentBeamFlow.BeamFlow m r, CoreMetrics m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], HasRequestId r) => Booking -> Id Person.Person -> Bool -> m BookingAPIEntity
buildBookingAPIEntity booking personId dontNeedFareBreakup = do
  -- mbActiveRide <- runInReplica $ QRide.findActiveByRBId booking.id
  -- While the BPP reallocates this same booking, its latest ride is the cancelled one: leave it out so
  -- the app keeps the searching screen, as it did when reallocation made a new booking without a ride.
  mbLatestRide <- runInReplica $ QRide.findOneByBookingId booking.id
  let mbRide = mfilter (\r -> not (booking.status == AWAITING_REASSIGNMENT && r.status == DRide.CANCELLED)) mbLatestRide
  let mbActiveRide = (\r -> if r.status == DRide.CANCELLED then Nothing else Just r) =<< mbRide
  -- nightIssue <- runInReplica $ QIssue.findNightIssueByBookingId booking.id
  (fareBreakups, estimatedFareBreakups) <- if dontNeedFareBreakup then pure ([], []) else (\breakdown -> (breakdown.finalRows, breakdown.estimateRows)) <$> SFareBreakdown.buildFareBreakdown booking mbRide
  mbExoPhone <- getOneConfig (ExophoneDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, phoneNumber = Just booking.primaryExophone, callService = Nothing}) (Just (maybeToList <$> CQExophone.findByPrimaryPhone booking.merchantOperatingCityId booking.primaryExophone))
  bppDetails <- CQBPP.findBySubscriberIdAndDomain booking.providerId Context.MOBILITY >>= fromMaybeM (InternalError $ "BppDetails not found for providerId:-" <> booking.providerId <> "and domain:-" <> show Context.MOBILITY)
  mbSosStatus <- getActiveSos mbActiveRide personId
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  let showPrevDropLocationLatLon = maybe False (.showDriversPreviousRideDropLoc) mbRide
  mbCancellationReason <-
    if booking.status == CANCELLED
      then QBCR.findByRideBookingId booking.id
      else return Nothing
  -- Surface refunds only when the city's policy for what this ride owes (its fare, or the fee of a
  -- cancelled ride) allows refund requests; the same rule gates refund initiation in RidePayment.
  refundsEnabled <- case (.status) <$> mbRide of
    Just DRide.COMPLETED -> ChargePolicy.refundsEnabledFor booking.merchantOperatingCityId RC.RideFare
    Just DRide.CANCELLED -> ChargePolicy.refundsEnabledFor booking.merchantOperatingCityId RC.CancellationFee
    _ -> pure False
  mbMerchant <- CQM.findById booking.merchantId
  let isOnlinePaymentBooking = maybe False (.onlinePayment) mbMerchant && booking.paymentInstrument /= Just DMPM.Cash
  (refunds, cardInfo) <-
    if not isOnlinePaymentBooking
      then pure ([], Nothing)
      else do
        mbOrder <- maybe (pure Nothing) (QPaymentOrder.findByDomainEntityId . (.getId) . (.id)) mbRide
        refunds' <- if refundsEnabled then getOrderRefunds mbOrder else pure []
        cardInfo' <- getOrderCardInfo mbOrder
        pure (refunds', cardInfo')
  makeBookingAPIEntity personId booking mbActiveRide (maybeToList mbRide) estimatedFareBreakups fareBreakups mbExoPhone booking.paymentMethodId False mbSosStatus bppDetails isValueAddNP showPrevDropLocationLatLon (makeCancellationReasonAPIEntity <$> mbCancellationReason) refunds cardInfo

makeRideRefundInfo :: DRefunds.Refunds -> RideRefundInfo
makeRideRefundInfo DRefunds.Refunds {..} = RideRefundInfo {amount = refundAmount, reference = arn, ..}

-- | Refunds hang off the order's shortId, not its id.
getOrderRefunds :: PaymentBeamFlow.BeamFlow m r => Maybe DOrder.PaymentOrder -> m [RideRefundInfo]
getOrderRefunds mbOrder = do
  refunds <- maybe (pure []) (HQRefunds.findAllByOrderId . (.shortId)) mbOrder
  pure $ sortOn (Down . (.createdAt)) $ map makeRideRefundInfo refunds

getOrderCardInfo :: PaymentBeamFlow.BeamFlow m r => Maybe DOrder.PaymentOrder -> m (Maybe RideCardInfo)
getOrderCardInfo mbOrder = runMaybeT $ do
  order <- MaybeT $ pure mbOrder
  txn <- MaybeT $ HQPaymentTransaction.findEarliestChargedTransactionByOrderId order.id
  pure
    RideCardInfo
      { cardBrand = txn.cardBrand,
        cardIsin = txn.cardIsin,
        cardLastFourDigits = txn.cardLastFourDigits,
        cardIssuer = txn.cardIssuer,
        cardType = txn.cardType,
        paymentInitiatedAt = txn.authorizationDateTime <|> txn.dateCreated
      }

--Note :- if you are adding and extra field in BookingStatusAPIEntity then add it in BookingAPIEntity as well
buildBookingStatusAPIEntity :: Booking -> Flow BookingStatusAPIEntity
buildBookingStatusAPIEntity booking = do
  mbActiveRide <- runInReplica $ QRideLite.findActiveByRBIdLite booking.id
  -- A better-driver stand-by search runs while the ride is active and writes its schedule under
  -- the same key, so the app can tell when that search runs out.
  batchConfig <-
    if isNothing mbActiveRide || (booking.eligibleForBetterDriverSearch == Just True && booking.status == TRIP_ASSIGNED)
      then SharedRedisKeys.getBatchConfig booking.transactionId
      else pure Nothing
  -- a seat on a shared-route run reads the run's stop progress, kept once under the run's BPP booking id (while it rides)
  stopsInfo <-
    if hasSharedRouteTrip booking.tripCategory
      then maybe (pure []) (\_ -> Passengers.runProgress booking <$> maybe (pure []) (QSI.findAllByRideId . cast) booking.bppBookingId) mbActiveRide
      else if (fromMaybe False booking.hasStops) then maybe (pure []) (\ride -> QSI.findAllByRideId ride.id) mbActiveRide else return []
  let showPrevDropLocationLatLon = maybe False (.showDriversPreviousRideDropLoc) mbActiveRide
      driversPreviousRideDropLocLat = if showPrevDropLocationLatLon then fmap (.lat) (mbActiveRide >>= (.driversPreviousRideDropLoc)) else Nothing
      driversPreviousRideDropLocLon = if showPrevDropLocationLatLon then fmap (.lon) (mbActiveRide >>= (.driversPreviousRideDropLoc)) else Nothing
      rideStatus = fmap (.status) mbActiveRide
      estimatedEndTimeRange = mbActiveRide >>= (.estimatedEndTimeRange)
      driverArrivalTime = mbActiveRide >>= (.driverArrivalTime)
      driverArrivalStatus = mbActiveRide >>= (.driverArrivalStatus)
      destinationReachedTime = mbActiveRide >>= (.destinationReachedAt)
      returnStartedAt = mbActiveRide >>= (.returnStartedAt)
      talkedWithDriver = fromMaybe False (mbActiveRide >>= (.talkedWithDriver))
      isSafetyPlus = fromMaybe False $ mbActiveRide <&> (.isSafetyPlus)
      tipAmount = mkPriceAPIEntity <$> (mbActiveRide >>= (.tipAmount))
  sosStatus <- getActiveSos' mbActiveRide booking.riderId
  mbCancellationReason <-
    if booking.status == CANCELLED
      then QBCR.findByRideBookingId booking.id
      else return Nothing
  -- This response is already polled continuously for the ride's whole duration, so a pending toll
  -- approval rides along here instead of needing its own poll. Only an in-progress ride can have one.
  tollChargeApproval <- case mbActiveRide of
    Just ride | ride.status == DRide.INPROGRESS -> do
      mbPending <- getPendingTollChargeApproval booking ride.id
      -- Surfacing the prompt here is what acknowledges it to the driver side.
      case mbPending of
        Just _ -> acknowledgeSurfacedTollChargeApproval booking ride.id
        Nothing -> pure ()
      pure mbPending
    _ -> pure Nothing
  mbStopsVersion <- bookingStopsVersion booking
  return $ BookingStatusAPIEntity booking.id booking.isBookingUpdated (apiBookingStatus booking.status) rideStatus talkedWithDriver estimatedEndTimeRange driverArrivalTime driverArrivalStatus destinationReachedTime returnStartedAt sosStatus driversPreviousRideDropLocLat driversPreviousRideDropLocLon stopsInfo batchConfig isSafetyPlus (makeCancellationReasonAPIEntity <$> mbCancellationReason) tipAmount booking.bookingDepositAmount (mkSpecialZoneGateInfo booking.pickupArea) Nothing tollChargeApproval booking.eligibleForBetterDriverSearch (Id <$> booking.supersededByBookingId) booking.betterDriverAbortRadiusMeters mbStopsVersion (booking.status == RESCHEDULED) (mbActiveRide >>= (.enrouteToPickupAt))

favouritebuildBookingAPIEntity :: DRide.Ride -> FavouriteBookingAPIEntity
favouritebuildBookingAPIEntity ride = makeFavouriteBookingAPIEntity ride

mkBookingOffersResp :: Booking -> DOfferEntity.OfferEntity -> SOffer.OffersRespAPIEntity
mkBookingOffersResp booking offerEntity =
  SOffer.OffersRespAPIEntity
    { offers =
        [ SOffer.OfferRespAPIEntity
            { offerId = offerEntity.offerId,
              offerTitle = offerEntity.offerTitle,
              offerDescription = offerEntity.offerDescription,
              offerTnc = offerEntity.offerTnc,
              offerSponsoredBy = offerEntity.offerSponsoredBy,
              offerCode = offerEntity.offerCode,
              autoApply = offerEntity.autoApply,
              isHidden = offerEntity.isHidden,
              amountSaved = offerEntity.amountSaved,
              postOfferAmount = offerEntity.postOfferAmount,
              estimatedAmountSaved = offerEntity.amountSaved,
              estimatedPostOfferAmount = offerEntity.postOfferAmount,
              offerType = Just (if offerEntity.payoutAmount > 0 then DOffer.CASHBACK else DOffer.DISCOUNT),
              minimumAmount = Nothing,
              frequencyType = offerEntity.frequencyType,
              appliedCount = offerEntity.appliedCount,
              maxApplyCount = offerEntity.maxApplyCount,
              showMilestoneCard = offerEntity.showMilestoneCard
            }
        ],
      totalAmountSaved = offerEntity.amountSaved,
      totalPostOfferAmount = offerEntity.postOfferAmount,
      totalAmountSavedV2 = mkPriceEntity offerEntity.amountSaved,
      totalPostOfferAmountV2 = mkPriceEntity offerEntity.postOfferAmount,
      estimatedTotalAmountSaved = mkPriceEntity offerEntity.amountSaved,
      estimatedPostOfferAmount = mkPriceEntity offerEntity.postOfferAmount
    }
  where
    mkPriceEntity = mkRoundedPriceAPIEntity . mkPrice (Just booking.estimatedFare.currency)

-- | The discount of the booking's latest edit the driver accepted, if any (0 when that edit kept none).
acceptedEditDiscount :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id Booking -> m (Maybe HighPrecMoney)
acceptedEditDiscount bookingId = do
  requests <- QBUR.findAllByBookingId bookingId
  -- An AC upgrade leaves the discount as it was and stores none: only an edit re-prices it.
  let accepted = filter (\r -> r.bppStatus == Just DBUR.DRIVER_ACCEPTED && r.changeType /= Just DBUR.AC_UPGRADE) requests
  pure $ fromMaybe 0 . (.discountAmount) <$> listToMaybe (reverse (sortOn (.createdAt) accepted))

buildRideAPIEntity ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  (Id Person.Person, Booking, Bool) ->
  DRide.Ride ->
  m RideAPIEntity
buildRideAPIEntity (_requesterId, booking, _isOnlinePayment) ride@DRide.Ride {..} = do
  mbDriverNumber <- getDriverMobileNumber ride
  stopsInfo <-
    if hasSharedRouteTrip booking.tripCategory
      then Passengers.runProgress booking <$> maybe (pure []) (QSI.findAllByRideId . cast) booking.bppBookingId
      else if (fromMaybe False hasStops) then QSI.findAllByRideId id else return []
  let oneYearAgo = - (365 * 24 * 60 * 60)
      driverRegisteredAt' = fromMaybe (addUTCTime oneYearAgo createdAt) driverRegisteredAt
      driverRating' = driverRating <|> Just (toCentesimal 500) -- TODO::remove this default value
      vehicleColor' = fromMaybe "NA" vehicleColor -- TODO::remove this default value
  selectedOffers <- case booking.selectedOfferId of
    Nothing -> pure Nothing
    Just _ -> do
      -- Future this can be a findAll query too, if supporting more than one offer per booking/ride
      mbBookingOfferEntity <- QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING
      mbOfferEntity <-
        if status `notElem` [DRide.COMPLETED, DRide.CANCELLED]
          then case mbBookingOfferEntity >>= (.fixedPriceIncludedCharges) of
            -- A fixed price is not shown once the destination has moved out of the drop it was booked to.
            Just includedCharges -> do
              dropInBookedZone <- SOffer.bookingDropInBookedZone booking includedCharges
              pure $ if dropInBookedZone then mbBookingOfferEntity else Nothing
            Nothing -> pure mbBookingOfferEntity
          else -- A fixed price holds only for a completed ride that kept it, so the booked one is not shown otherwise.
            QOfferEntity.findByEntityIdAndEntityType id.getId DOfferEntity.RIDE |<|>| pure (mfilter (isNothing . (.fixedPriceIncludedCharges)) mbBookingOfferEntity)
      let currency = booking.estimatedFare.currency
          mkPriceEntity = mkRoundedPriceAPIEntity . mkPrice (Just currency)
      -- An edit the driver accepted (a new drop or stops) re-prices the ride: the fare and discount are the BPP's from
      -- that edit, while the booking's offer row keeps its booking-time amounts.
      mbEditDiscount <-
        if status `notElem` [DRide.COMPLETED, DRide.CANCELLED] && maybe False ((> 0) . (.discountAmount)) mbOfferEntity
          then acceptedEditDiscount booking.id
          else pure Nothing
      let withEditDiscount entity = case mbEditDiscount of
            Just discount -> entity {DOfferEntity.discountAmount = discount, DOfferEntity.amountSaved = discount, DOfferEntity.postOfferAmount = booking.estimatedFare.amount - discount}
            Nothing
              -- An accepted AC fee changes the fare and keeps the discount: the price after it is worked out again.
              | status `notElem` [DRide.COMPLETED, DRide.CANCELLED] && isJust acUpgradeCharge ->
                entity {DOfferEntity.postOfferAmount = booking.estimatedFare.amount - entity.discountAmount}
              | otherwise -> entity
      case withEditDiscount <$> mbOfferEntity of
        Just offerEntity -> do
          let estimatedOfferEntity = maybe offerEntity withEditDiscount mbBookingOfferEntity
          return $
            Just $
              SOffer.OffersRespAPIEntity
                { offers =
                    [ SOffer.OfferRespAPIEntity
                        { offerId = offerEntity.offerId,
                          offerTitle = offerEntity.offerTitle,
                          offerDescription = offerEntity.offerDescription,
                          offerTnc = offerEntity.offerTnc,
                          offerSponsoredBy = offerEntity.offerSponsoredBy,
                          offerCode = offerEntity.offerCode,
                          autoApply = offerEntity.autoApply,
                          isHidden = offerEntity.isHidden,
                          amountSaved = offerEntity.amountSaved,
                          postOfferAmount = offerEntity.postOfferAmount,
                          estimatedAmountSaved = estimatedOfferEntity.amountSaved,
                          estimatedPostOfferAmount = estimatedOfferEntity.postOfferAmount,
                          offerType = Just (if offerEntity.payoutAmount > 0 then DOffer.CASHBACK else DOffer.DISCOUNT),
                          minimumAmount = Nothing,
                          frequencyType = offerEntity.frequencyType,
                          appliedCount = offerEntity.appliedCount,
                          maxApplyCount = offerEntity.maxApplyCount,
                          showMilestoneCard = offerEntity.showMilestoneCard
                        }
                    ],
                  totalAmountSaved = offerEntity.amountSaved,
                  totalPostOfferAmount = offerEntity.postOfferAmount,
                  totalAmountSavedV2 = mkPriceEntity offerEntity.amountSaved,
                  totalPostOfferAmountV2 = mkPriceEntity offerEntity.postOfferAmount,
                  estimatedTotalAmountSaved = mkPriceEntity estimatedOfferEntity.amountSaved,
                  estimatedPostOfferAmount = mkPriceEntity estimatedOfferEntity.postOfferAmount
                }
        Nothing -> return Nothing
  tollChargeApproval <-
    if status == DRide.INPROGRESS
      then do
        mbPending <- getPendingTollChargeApproval booking id
        Kernel.Prelude.whenJust mbPending $ \_ -> acknowledgeSurfacedTollChargeApproval booking id
        pure mbPending
      else pure Nothing
  mbPaymentCharge <- Settlement.bookingPaymentChargeDetails booking
  -- Collect payment: served only while the ride is in progress and the driver has collected (the lines are
  -- read only then). The payable takes the current tip, so a tip added after the snapshot is counted.
  collectedFareRows <- SFareBreakdown.getCollectedFareRows (Just ride)
  let collectedFareDetails = do
        guard (status == DRide.INPROGRESS)
        snapshotFare <- collectedFare
        snapshotAt <- collectedFareAt
        pure
          CollectedFareAPIEntity
            { fare = mkPriceAPIEntity snapshotFare,
              fareBreakup = DAFareBreakup.mkFareBreakupAPIEntity <$> FB.withoutHiddenLines (.description) collectedFareRows,
              discount = mkPriceAPIEntity <$> collectedFareDiscount,
              tip = mkPriceAPIEntity <$> tipAmount,
              payable = mkPriceAPIEntity $ SFareBreakdown.collectedFarePayable snapshotFare ((.amount) <$> collectedFareDiscount) tipAmount,
              tollPendingConfirmation = fromMaybe False collectedFareTollPendingConfirmation,
              computedAt = snapshotAt
            }
  -- The AC offer comes with the assignment, and is shown once the ride has started: AC can be asked for from then.
  let shownAcOffer = if status == DRide.INPROGRESS && isNothing acUpgradeCharge then acUpgradeOffer else Nothing
  -- Asking is refused while another change waits for the driver. The requests are read only for a ride with an offer.
  canAskForAc <-
    if isNothing shownAcOffer
      then pure False
      else do
        now <- getCurrentTime
        not . Kernel.Prelude.any (isWaitingForDriver now) <$> QBUR.findAllByBookingId booking.id
  return $
    RideAPIEntity
      { shortRideId = shortId,
        componentGrossMultipliers = PaymentCharge.grossMultipliers mbPaymentCharge <$> booking.riderTaxRates,
        taxRates = booking.riderTaxRates,
        driverNumber = mbDriverNumber,
        driverRatings = driverRating',
        driverRegisteredAt = Just driverRegisteredAt',
        rideOtp = otp,
        computedPrice = totalFare <&> (.amountInt),
        computedPriceWithCurrency = mkRoundedPriceAPIEntity <$> totalFare,
        chargeableRideDistance = distanceToHighPrecMeters <$> chargeableDistance,
        chargeableRideDistanceWithUnit = chargeableDistance,
        traveledRideDistance = traveledDistance,
        vehicleColor = vehicleColor',
        allowedEditLocationAttempts = fromMaybe 0 allowedEditLocationAttempts,
        allowedEditPickupLocationAttempts = fromMaybe 0 allowedEditPickupLocationAttempts,
        talkedWithDriver = fromMaybe False talkedWithDriver,
        isInsured = Just isInsured,
        tipAmount = mkPriceAPIEntity <$> tipAmount,
        collectedFareDetails,
        acUpgrade =
          let toPrice = mkPriceAPIEntity . mkPrice (Just booking.estimatedFare.currency)
              acOffer = toPrice <$> shownAcOffer
              acCharge = toPrice <$> acUpgradeCharge
           in if isNothing acOffer && isNothing acCharge then Nothing else Just AcUpgradeAPIEntity {available = canAskForAc, offer = acOffer, charge = acCharge},
        ..
      }

-- BOOKING REQUEST TYPE in ListV2 API
data BookingRequestType = BookingRequest | JourneyRequest | RequestBoth
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

$(mkHttpInstancesForEnum ''BookingRequestType)
