{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module Domain.Action.Beckn.OnUpdate
  ( onUpdate,
    isAlreadyApplied,
    validateRequest,
    OnUpdateReq (..),
    OnUpdateFareBreakup (..),
    EstimateRepetitionEstimateInfo (..),
    NightShiftInfo (..),
    WaitingChargesInfo (..),
    DEstimate.FareRange (..),
    EstimateBreakupInfo (..),
    BreakupPriceInfo (..),
    EstimateRepetitionReq (..),
    QuoteRepetitionReq (..),
    BookingReallocationReq (..),
    NewMessageReq (..),
    SafetyAlertReq (..),
    StopArrivedReq (..),
    StopsUpdatedReq (..),
    UpdatedStop (..),
    stashRequestedStops,
    ValidatedOnUpdateReq (..),
    EditDestSoftUpdateReq (..),
    EditDestConfirmUpdateReq (..),
    EditDestErrorReq (..),
    TollCrossedEventReq (..),
    PhoneCallRequestEventReq (..),
    PhoneCallCompletedEventReq (..),
    DestinationReachedReq (..),
    DriverNearPickupReq (..),
    RideFareUpdatedReq (..),
    ReturnTripStartedReq (..),
    EstimatedEndTimeRangeReq (..),
    ParcelImageFileUploadReq (..),
    ChangeServiceTierReq (..),
    AddBaggageReq (..),
    AcUpgradeUpdateReq (..),
    ValidatedBookingReallocationReq (..),
    ValidatedEstimateRepetitionReq (..),
    ValidatedQuoteRepetitionReq (..),
    ValidatedNewMessageReq (..),
    ValidatedSafetyAlertReq (..),
    ValidatedPhoneCallRequestEventReq (..),
    ValidatedPhoneCallCompletedEventReq (..),
    ValidatedStopArrivedReq (..),
    ValidatedStopsUpdatedReq (..),
    ValidatedEditDestSoftUpdateReq (..),
    ValidatedEditDestConfirmUpdateReq (..),
    ValidatedTollCrossedEventReq (..),
    ValidatedDestinationReachedReq (..),
    ValidatedDriverNearPickupReq (..),
    ValidatedRideFareUpdatedReq (..),
    ValidatedEditDestErrorReq (..),
    ValidatedReturnTripStartedReq (..),
    ValidatedEstimatedEndTimeRangeReq (..),
    ValidatedParcelImageFileUploadReq (..),
    ValidatedChangeServiceTierReq (..),
    ValidatedAddBaggageReq (..),
    ValidatedAcUpgradeUpdateReq (..),
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.HashMap.Strict as HM
import Data.List (nub, sortOn)
import qualified Data.Text as Text
import Data.Time hiding (getCurrentTime)
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.SharedLogic.Cancel as SharedCancel
import qualified Domain.Types.Booking as DRB
import Domain.Types.Booking.API (RentalStop (..), getRentalStops, getRentalStopsVersion, setRentalStopsVersion)
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingPartiesLink as DBookingPartiesLink
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.BookingStatus as SRB
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.Estimate as DEstimate
import qualified Domain.Types.EstimateStatus as DEstimate
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.FareBreakupInfo as DFareBreakupInfo
import qualified Domain.Types.Location as DL
import Domain.Types.LocationAddress (LocationAddress)
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.MerchantPushNotification as Fields
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.PersonFlowStatus as DPFS
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.StopInformation as DSI
import Domain.Types.TranslationKeys (RiderPushKey (..))
import Domain.Types.VehicleVariant
import Environment
import EulerHS.Prelude (whenNothingM_)
import Kernel.Beam.Functions
import Kernel.External.Maps.Google.MapsClient.Types as Maps
import Kernel.External.Types as DLanguage
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Flow
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.JourneyModule.Base as JM
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.SessionizerMetrics.Types.Event
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Storage.Queries.SafetySettingsExtra as Lib
import SharedLogic.AcUpgradeLock (acUpgradeChargeOnBooking, dropAcUpgradeOnReallocation, withAcUpgradeLock, withoutAcUpgrade)
import qualified SharedLogic.FareBreakdown as SFareBreakdown
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import SharedLogic.JobScheduler
import qualified SharedLogic.LocationMapping as SLM
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.Person as SLP
import qualified SharedLogic.PickupEtaNotification as PickupEta
import qualified SharedLogic.RiderPayment.BeforeConfirm as BeforeConfirm
import qualified SharedLogic.RiderPayment.Charge as Charge
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified SharedLogic.SilentReallocation as SilentRealloc
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingExtra as QEBooking
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.FareBreakup as QFareBreakup
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Quote as SQQ
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.StopInformation as QSI
import qualified Storage.Queries.Transformers.Booking as STB
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Maps (LatLong)
import Tools.Metrics (HasBAPMetrics)
import qualified Tools.Notifications as Notify
import qualified Tools.Notifications as TN
import TransactionLogs.Types
import qualified UrlShortner.Common as UrlShortner

data OnUpdateReq
  = OUScheduledRideAssignedReq Common.RideAssignedReq
  | OURideAssignedReq Common.RideAssignedReq
  | OURideStartedReq Common.RideStartedReq
  | OURideCompletedReq Common.RideCompletedReq
  | OUBookingCancelledReq Common.BookingCancelledReq
  | OUBookingReallocationReq BookingReallocationReq
  | OUDriverArrivedReq Common.DriverArrivedReq
  | OUEstimateRepetitionReq EstimateRepetitionReq
  | OUQuoteRepetitionReq QuoteRepetitionReq
  | OUNewMessageReq NewMessageReq
  | OUSafetyAlertReq SafetyAlertReq
  | OUStopArrivedReq StopArrivedReq
  | OUStopsUpdatedReq StopsUpdatedReq
  | OUEditDestSoftUpdateReq EditDestSoftUpdateReq
  | OUEditDestConfirmUpdateReq EditDestConfirmUpdateReq
  | OUTollCrossedEventReq TollCrossedEventReq
  | OUPhoneCallRequestEventReq PhoneCallRequestEventReq
  | OUPhoneCallCompletedEventReq PhoneCallCompletedEventReq
  | OUEditDestError EditDestErrorReq
  | OUDestinationReachedReq DestinationReachedReq
  | OUDriverNearPickupReq DriverNearPickupReq
  | OURideFareUpdatedReq RideFareUpdatedReq
  | OUReturnTripStartedReq ReturnTripStartedReq
  | OUEstimatedEndTimeRangeReq EstimatedEndTimeRangeReq
  | OUParcelImageFileUploadReq ParcelImageFileUploadReq
  | OUChangeServiceTierReq ChangeServiceTierReq
  | OUAddBaggageReq AddBaggageReq
  | OUAcUpgradeUpdateReq AcUpgradeUpdateReq

data ValidatedOnUpdateReq
  = OUValidatedScheduledRideAssignedReq Common.ValidatedRideAssignedReq
  | OUValidatedRideAssignedReq Common.ValidatedRideAssignedReq
  | OUValidatedRideStartedReq Common.ValidatedRideStartedReq
  | OUValidatedRideCompletedReq Common.ValidatedRideCompletedReq
  | OUValidatedFarePaidReq Common.ValidatedFarePaidReq
  | OUValidatedBookingCancelledReq Common.ValidatedBookingCancelledReq
  | OUValidatedBookingReallocationReq ValidatedBookingReallocationReq
  | OUValidatedDriverArrivedReq Common.ValidatedDriverArrivedReq
  | OUValidatedEstimateRepetitionReq ValidatedEstimateRepetitionReq
  | OUValidatedQuoteRepetitionReq ValidatedQuoteRepetitionReq
  | OUValidatedNewMessageReq ValidatedNewMessageReq
  | OUValidatedSafetyAlertReq ValidatedSafetyAlertReq
  | OUValidatedStopArrivedReq ValidatedStopArrivedReq
  | OUValidatedStopsUpdatedReq ValidatedStopsUpdatedReq
  | OUValidatedEditDestSoftUpdateReq ValidatedEditDestSoftUpdateReq
  | OUValidatedEditDestConfirmUpdateReq ValidatedEditDestConfirmUpdateReq
  | OUValidatedTollCrossedEventReq ValidatedTollCrossedEventReq
  | OUValidatedPhoneCallRequestEventReq ValidatedPhoneCallRequestEventReq
  | OUValidatedPhoneCallCompletedEventReq ValidatedPhoneCallCompletedEventReq
  | OUValidatedEditDestError ValidatedEditDestErrorReq
  | OUValidatedDestinationReachedReq ValidatedDestinationReachedReq
  | OUValidatedDriverNearPickupReq ValidatedDriverNearPickupReq
  | OUValidatedRideFareUpdatedReq ValidatedRideFareUpdatedReq
  | OUValidatedReturnTripStartedReq ValidatedReturnTripStartedReq
  | OUValidatedEstimatedEndTimeRangeReq ValidatedEstimatedEndTimeRangeReq
  | OUValidatedParcelImageFileUploadReq ValidatedParcelImageFileUploadReq
  | OUValidatedChangeServiceTierReq ValidatedChangeServiceTierReq
  | OUValidatedAddBaggageReq ValidatedAddBaggageReq
  | OUValidatedAcUpgradeUpdateReq ValidatedAcUpgradeUpdateReq

data BookingReallocationReq = BookingReallocationReq
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    reallocationSource :: DBCR.CancellationSource,
    transactionId :: Text
  }

data EditDestErrorReq = EditDestErrorReq
  { errorMessage :: Text,
    errorCode :: Text,
    messageId :: Text
  }

data ValidatedEditDestErrorReq = ValidatedEditDestErrorReq
  { errorMessage :: Text,
    errorCode :: Text,
    bookingUpdateReqDetails :: DBUR.BookingUpdateRequest,
    bookingUpdateReqId :: Id DBUR.BookingUpdateRequest,
    booking :: DRB.Booking,
    ride :: Maybe DRide.Ride
  }

data EditDestSoftUpdateReq = EditDestSoftUpdateReq
  { bppBookingId :: Id DRB.BPPBooking,
    fare :: Price,
    -- | The offer discount on the new fare; Nothing when the offer no longer applies or from an older BPP.
    discountAmount :: Maybe HighPrecMoney,
    fareBreakups :: [Common.DFareBreakup],
    newEstimatedDistance :: HighPrecMeters,
    currentPoint :: Maybe LatLong,
    validTill :: Maybe UTCTime,
    bookingUpdateRequestId :: Id DBUR.BookingUpdateRequest,
    transactionId :: Text
  }

data EditDestConfirmUpdateReq = EditDestConfirmUpdateReq
  { bppBookingId :: Id DRB.BPPBooking,
    bookingUpdateRequestId :: Id DBUR.BookingUpdateRequest,
    -- | The discount the ride keeps after the edit (0 when none); Nothing from an older BPP that does not send it.
    finalDiscountAmount :: Maybe HighPrecMoney,
    -- | The stops the BPP applied, or why they couldn't be read; only a stop change needs them.
    confirmedStops :: Either Text [UpdatedStop],
    transactionId :: Text
  }

data ValidatedEditDestSoftUpdateReq = ValidatedEditDestSoftUpdateReq
  { fare :: Price,
    discountAmount :: Maybe HighPrecMoney,
    fareBreakups :: [Common.DFareBreakup],
    newEstimatedDistance :: HighPrecMeters,
    currentPoint :: Maybe LatLong,
    validTill :: Maybe UTCTime,
    bookingUpdateRequestId :: Id DBUR.BookingUpdateRequest,
    booking :: DRB.Booking,
    ride :: Maybe DRide.Ride,
    bookingUpdateRequest :: DBUR.BookingUpdateRequest
  }

data ValidatedEditDestConfirmUpdateReq = ValidatedEditDestConfirmUpdateReq
  { bookingUpdateRequestId :: Id DBUR.BookingUpdateRequest,
    finalDiscountAmount :: Maybe HighPrecMoney,
    confirmedStops :: Either Text [UpdatedStop],
    booking :: DRB.Booking,
    ride :: Maybe DRide.Ride,
    bookingUpdateRequest :: DBUR.BookingUpdateRequest
  }

data ValidatedBookingReallocationReq = ValidatedBookingReallocationReq
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    reallocationSource :: DBCR.CancellationSource,
    booking :: DRB.Booking,
    ride :: DRide.Ride
  }

data EstimateRepetitionReq = EstimateRepetitionReq
  { searchRequestId :: Id DSR.SearchRequest,
    bppEstimateId :: Id DEstimate.BPPEstimate,
    bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    cancellationSource :: DBCR.CancellationSource
  }

data ValidatedEstimateRepetitionReq = ValidatedEstimateRepetitionReq
  { searchRequestId :: Id DSR.SearchRequest,
    bppEstimateId :: Id DEstimate.BPPEstimate,
    bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    cancellationSource :: DBCR.CancellationSource,
    booking :: DRB.Booking,
    ride :: DRide.Ride,
    searchReq :: QSRLite.SearchRequestLite,
    estimate :: DEstimate.Estimate
  }

data QuoteRepetitionReq = QuoteRepetitionReq
  { searchRequestId :: Id DSR.SearchRequest,
    newBppBookingId :: Id DRB.BPPBooking,
    bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    cancellationSource :: DBCR.CancellationSource
  }

data ValidatedQuoteRepetitionReq = ValidatedQuoteRepetitionReq
  { searchRequestId :: Id DSR.SearchRequest,
    newBppBookingId :: Id DRB.BPPBooking,
    bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    cancellationSource :: DBCR.CancellationSource,
    booking :: DRB.Booking,
    ride :: DRide.Ride
  }

data NewMessageReq = NewMessageReq
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    message :: Text,
    transactionId :: Text
  }

data ValidatedNewMessageReq = ValidatedNewMessageReq
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    message :: Text,
    booking :: DRB.Booking,
    ride :: DRide.Ride
  }

data SafetyAlertReq = SafetyAlertReq
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    reason :: Text,
    code :: Text,
    transactionId :: Text
  }

data ValidatedSafetyAlertReq = ValidatedSafetyAlertReq
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    reason :: Text,
    code :: Text,
    booking :: DRB.Booking,
    ride :: DRide.Ride
  }

data StopArrivedReq = StopArrivedReq
  { bppRideId :: Id DRide.BPPRide,
    transactionId :: Text
  }

data ValidatedStopArrivedReq = ValidatedStopArrivedReq
  { bppRideId :: Id DRide.BPPRide,
    booking :: DRB.Booking,
    ride :: DRide.Ride
  }

data StopsUpdatedReq = StopsUpdatedReq
  { bppRideId :: Id DRide.BPPRide,
    stopsVersion :: Int,
    stops :: [UpdatedStop]
  }

data ValidatedStopsUpdatedReq = ValidatedStopsUpdatedReq
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    stopsVersion :: Int,
    stops :: [UpdatedStop]
  }

data UpdatedStop = UpdatedStop
  { order :: Int,
    gps :: LatLong,
    address :: LocationAddress,
    reachedAt :: Maybe UTCTime
  }

data OnUpdateFareBreakup = OnUpdateFareBreakup
  { amount :: HighPrecMoney,
    description :: Text
  }

data EstimateRepetitionEstimateInfo = EstimateRepetitionEstimateInfo
  { vehicleVariant :: VehicleVariant,
    estimatedFare :: Money,
    discount :: Maybe Money,
    estimatedTotalFare :: Money,
    totalFareRange :: DEstimate.FareRange,
    descriptions :: [Text],
    estimateBreakupList :: [EstimateBreakupInfo],
    nightShiftInfo :: Maybe NightShiftInfo,
    waitingCharges :: WaitingChargesInfo,
    driversLocation :: [LatLong]
  }

data NightShiftInfo = NightShiftInfo
  { nightShiftCharge :: Money,
    nightShiftStart :: TimeOfDay,
    nightShiftEnd :: TimeOfDay
  }

data WaitingChargesInfo = WaitingChargesInfo
  { waitingTimeEstimatedThreshold :: Maybe Seconds,
    waitingChargePerMin :: Maybe HighPrecMoney
  }

data EstimateBreakupInfo = EstimateBreakupInfo
  { title :: Text,
    price :: BreakupPriceInfo
  }

data BreakupPriceInfo = BreakupPriceInfo
  { currency :: Text,
    value :: Money
  }

newtype TollCrossedEventReq = TollCrossedEventReq
  { transactionId :: Text
  }

data ValidatedTollCrossedEventReq = ValidatedTollCrossedEventReq
  { booking :: DRB.Booking,
    person :: DPerson.Person
  }

data PhoneCallRequestEventReq = PhoneCallRequestEventReq
  { transactionId :: Text
  }

data PhoneCallCompletedEventReq = PhoneCallCompletedEventReq
  { transactionId :: Text
  }

data ValidatedPhoneCallRequestEventReq = ValidatedPhoneCallRequestEventReq
  { booking :: DRB.Booking,
    person :: DPerson.Person
  }

newtype ValidatedPhoneCallCompletedEventReq = ValidatedPhoneCallCompletedEventReq
  { booking :: DRB.Booking
  }

data DestinationReachedReq = DestinationReachedReq
  { bppRideId :: Id DRide.BPPRide,
    destinationReachedTime :: UTCTime,
    mbReturnOtp :: Maybe Text
  }

data ValidatedDestinationReachedReq = ValidatedDestinationReachedReq
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    destinationReachedTime :: UTCTime,
    mbReturnOtp :: Maybe Text
  }

newtype DriverNearPickupReq = DriverNearPickupReq
  { bppRideId :: Id DRide.BPPRide
  }

data ValidatedDriverNearPickupReq = ValidatedDriverNearPickupReq
  { booking :: DRB.Booking,
    ride :: DRide.Ride
  }

-- | Collect payment: fare the rider would pay if the ride ended at 'computedAt' (from the BPP's RIDE_FARE_UPDATED).
data RideFareUpdatedReq = RideFareUpdatedReq
  { bppRideId :: Id DRide.BPPRide,
    fare :: Price,
    computedAt :: UTCTime,
    -- | The toll in 'fare' still awaits the rider's confirmation and may change at ride end.
    tollPendingConfirmation :: Bool,
    -- | The lines that add up to 'fare', as the driver sees them.
    fareBreakups :: [Common.DFareBreakup],
    -- | Offer discount on 'fare' (not taken off it). Nothing: none, or an older BPP that doesn't send it.
    discount :: Maybe Price
  }

data ValidatedRideFareUpdatedReq = ValidatedRideFareUpdatedReq
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    fare :: Price,
    computedAt :: UTCTime,
    tollPendingConfirmation :: Bool,
    fareBreakups :: [Common.DFareBreakup],
    discount :: Maybe Price
  }

data ReturnTripStartedReq = ReturnTripStartedReq
  { bppRideId :: Id DRide.BPPRide,
    returnStartedAt :: Maybe UTCTime
  }

data ValidatedReturnTripStartedReq = ValidatedReturnTripStartedReq
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    returnStartedAt :: Maybe UTCTime
  }

data EstimatedEndTimeRangeReq = EstimatedEndTimeRangeReq
  { bppRideId :: Id DRide.BPPRide,
    estimatedEndTimeRangeStart :: UTCTime,
    estimatedEndTimeRangeEnd :: UTCTime
  }

data ValidatedEstimatedEndTimeRangeReq = ValidatedEstimatedEndTimeRangeReq
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    estimatedEndTimeRange :: DRide.EstimatedEndTimeRange
  }

data ParcelImageFileUploadReq = ParcelImageFileUploadReq
  { bppRideId :: Id DRide.BPPRide,
    isParcelImageUploaded :: Bool
  }

data ValidatedParcelImageFileUploadReq = ValidatedParcelImageFileUploadReq
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    isParcelImageUploaded :: Bool
  }

data ChangeServiceTierReq = ChangeServiceTierReq
  { bppBookingId :: Id DRB.BPPBooking,
    newVehicleServiceTier :: Domain.Types.ServiceTierType.ServiceTierType,
    newEstimatedFare :: Maybe HighPrecMoney,
    newQuoteId :: Maybe Text,
    fareBreakups :: [Common.DFareBreakup],
    finalDiscountAmount :: Maybe HighPrecMoney,
    transactionId :: Text
  }

data ValidatedChangeServiceTierReq = ValidatedChangeServiceTierReq
  { booking :: DRB.Booking,
    newVehicleServiceTier :: Domain.Types.ServiceTierType.ServiceTierType,
    newEstimatedFare :: Maybe HighPrecMoney,
    newQuoteId :: Maybe Text,
    fareBreakups :: [Common.DFareBreakup],
    finalDiscountAmount :: Maybe HighPrecMoney
  }

data AddBaggageReq = AddBaggageReq
  { bppBookingId :: Id DRB.BPPBooking,
    numberOfLuggages :: Int,
    newEstimatedFare :: Maybe HighPrecMoney,
    fareBreakups :: [Common.DFareBreakup],
    transactionId :: Text
  }

-- | The provider's answer to a rider's AC upgrade (the request's id is the message id): the fee and the fare it makes,
-- as a fare preview, or once the driver accepted ('isConfirmed').
data AcUpgradeUpdateReq = AcUpgradeUpdateReq
  { bookingUpdateRequestId :: Id DBUR.BookingUpdateRequest,
    isConfirmed :: Bool,
    fare :: Price,
    acUpgradeCharge :: HighPrecMoney,
    fareBreakups :: [Common.DFareBreakup],
    validTill :: Maybe UTCTime
  }

data ValidatedAcUpgradeUpdateReq = ValidatedAcUpgradeUpdateReq
  { bookingUpdateRequestId :: Id DBUR.BookingUpdateRequest,
    isConfirmed :: Bool,
    fare :: Price,
    acUpgradeCharge :: HighPrecMoney,
    fareBreakups :: [Common.DFareBreakup],
    validTill :: Maybe UTCTime,
    booking :: DRB.Booking,
    ride :: Maybe DRide.Ride
  }

data ValidatedAddBaggageReq = ValidatedAddBaggageReq
  { booking :: DRB.Booking,
    numberOfLuggages :: Int,
    newEstimatedFare :: Maybe HighPrecMoney,
    fareBreakups :: [Common.DFareBreakup]
  }

onUpdate ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    ClickhouseFlow m r,
    SchedulerFlow r,
    -- HasShortDurationRetryCfg r c, -- uncomment for test update api
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance),
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "storeRidesTimeLimit" r Int,
    HasBAPMetrics m r,
    EventStreamFlow m r,
    HasField "hotSpotExpiry" r Seconds,
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  ValidatedOnUpdateReq ->
  m ()
onUpdate validated
  | not (Seats.isSeat booking) = do
    onUpdate' validated
    case validated of
      OUValidatedScheduledRideAssignedReq req | req.isScheduledRideActivated -> startEtaJob req
      OUValidatedRideAssignedReq req | req.isScheduledRideActivated -> startEtaJob req
      _ -> pure ()
  -- a shared-route run's callback (one BPP booking and ride; a booking and ride per seat here) reaches every seat it
  -- concerns, each seat's request being the run's retargeted, and then does what the run itself owes
  | otherwise = case runDispatch booking validated of
    ToSeats concern afterwards -> do
      let (mbRide, mbBppRideId) = validatedRide validated
      Seats.deliver "on_update" concern booking mbRide mbBppRideId $ \seat seatRide -> retarget seat seatRide validated >>= mapM_ onUpdate'
      afterwards
    NotForSeats why -> logInfo $ "shared-route run " <> Seats.runKey booking <> ": " <> why
  where
    booking = validatedBooking validated
    -- the BPP activated the scheduled ride (its buffer before the pickup): the rider hears of the driver on their way
    -- through the assignment push (Common.rideAssignedReqHandler), and their pickup ETA starts. A reminder ahead of
    -- that is a RideRelatedNotificationConfig row on PICKUP_TIME (ScheduledRideNotificationsToRider).
    startEtaJob req =
      withTryCatch "PickupEta:start" (PickupEta.startPickupEtaJob booking req.bookingDetails.bppRideId) >>= \case
        Left err -> logError $ "pickup ETA: job not started for booking " <> booking.id.getId <> ": " <> show err
        Right () -> pure ()

onUpdate' ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    ClickhouseFlow m r,
    SchedulerFlow r,
    -- HasShortDurationRetryCfg r c, -- uncomment for test update api
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance),
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "storeRidesTimeLimit" r Int,
    HasBAPMetrics m r,
    EventStreamFlow m r,
    HasField "hotSpotExpiry" r Seconds,
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  ValidatedOnUpdateReq ->
  m ()
onUpdate' = \case
  OUValidatedScheduledRideAssignedReq req -> Common.rideAssignedReqHandler req
  OUValidatedRideAssignedReq req -> Common.rideAssignedReqHandler req
  OUValidatedRideStartedReq req -> Common.rideStartedReqHandler req
  OUValidatedRideCompletedReq req -> Common.rideCompletedReqHandler req
  OUValidatedFarePaidReq req -> Common.farePaidReqHandler req
  OUValidatedBookingCancelledReq req -> Common.bookingCancelledReqHandler req
  OUValidatedBookingReallocationReq ValidatedBookingReallocationReq {..} -> bookingReallocated booking ride reallocationSource
  OUValidatedDriverArrivedReq req -> Common.driverArrivedReqHandler req
  OUValidatedNewMessageReq ValidatedNewMessageReq {..} -> Notify.notifyOnNewMessage booking message
  OUValidatedEstimateRepetitionReq ValidatedEstimateRepetitionReq {..} -> do
    when (cancellationSource /= DBCR.ByUser) $ do
      -- in case cancellation is by user, we don't need to create a new booking cancellation reason as already created in the previous step
      bookingCancellationReason <- mkBookingCancellationReason booking (Just ride.id) cancellationSource
      void $ QBCR.upsert bookingCancellationReason
    logTagInfo ("EstimateId-" <> getId estimate.id) "Estimate repetition."

    void $ QEstimate.updateStatus DEstimate.DRIVER_QUOTE_REQUESTED estimate.id
    void $ QRB.updateStatus booking.riderId booking.id DRB.REALLOCATED
    void $ QRide.updateStatus ride.id DRide.CANCELLED
    void $ QPFS.updateStatus searchReq.riderId DPFS.WAITING_FOR_DRIVER_OFFERS {estimateId = estimate.id, otherSelectedEstimates = Nothing, validTill = searchReq.validTill, providerId = Just estimate.providerId, tripCategory = estimate.tripCategory, searchRequestId = Just searchReq.id}
    -- make all the booking parties inactive during rellocation
    QBPL.makeAllInactiveByBookingId booking.id
    SharedCancel.releaseCancellationLock booking.transactionId
    fork "estimateRepetition: unwind the booking's charges" $
      Charge.unwind booking
    -- Silent reallocation window: for a driver-initiated cancel before arrival on an
    -- auto-assign search whose client opted in at search time, hold the reallocation push for the configured window so a new
    -- driver can pick the trip up while the rider still sees a driver on the way.
    -- ride/list keeps returning the old booking (flagged) while the Redis key lives; the
    -- expiry job sends the held push if nobody was assigned in time.
    let windowSeconds = fromMaybe (Seconds 0) searchReq.silentReallocationWindowSeconds
        silentWindowEligible =
          windowSeconds.getSeconds > 0
            && cancellationSource == DBCR.ByDriver
            && isNothing ride.driverArrivalTime
            && searchReq.autoAssignEnabledV2 == Just True
            && searchReq.isSilentReallocationEnabled == Just True
    if silentWindowEligible
      then do
        now <- getCurrentTime
        -- job first, then key: a job without a key is a no-op, a key without a job would
        -- leave the rider with no push at all
        createJobIn @_ @'SilentReallocationExpiry (Just booking.merchantId) (Just booking.merchantOperatingCityId) (fromIntegral windowSeconds.getSeconds) $
          SilentReallocationExpiryJobData
            { merchantId = booking.merchantId,
              merchantOperatingCityId = booking.merchantOperatingCityId,
              personId = booking.riderId,
              bookingId = booking.id
            }
        SilentRealloc.setSilentReallocation
          booking.riderId
          SilentRealloc.SilentReallocationCtx
            { bookingId = booking.id,
              rideId = ride.id,
              estimateId = estimate.id,
              cancellationSource = cancellationSource,
              expiresAt = addUTCTime (fromIntegral windowSeconds.getSeconds) now
            }
          windowSeconds
        logInfo $ "Silent reallocation window of " <> show windowSeconds <> " opened for booking " <> booking.id.getId
      else fork "estimateRepetition: notify customer" $ Notify.notifyOnEstOrQuoteReallocated cancellationSource booking estimate.id.getId
  OUValidatedQuoteRepetitionReq ValidatedQuoteRepetitionReq {..} -> do
    when (cancellationSource /= DBCR.ByUser) $ do
      -- in case cancellation is by user, we don't need to create a new booking cancellation reason as already created in the previous step
      bookingCancellationReason <- mkBookingCancellationReason booking (Just ride.id) cancellationSource
      void $ QBCR.upsert bookingCancellationReason

    quote <- case booking.quoteId of
      Just quoteId -> SQQ.findById quoteId >>= fromMaybeM (QuoteNotFound quoteId.getId)
      _ -> throwError $ InvalidRequest ("Quote not found for bookingId: " <> booking.id.getId)
    now <- getCurrentTime
    bookingId <- generateGUID
    quoteId_ <- generateGUID
    -- the replacement is the ride the old booking was: whether it is still upcoming is the BPP's assignment to say
    let newIsScheduled = booking.isScheduled
    let newQuote = quote{DQuote.id = Id quoteId_, DQuote.createdAt = now, DQuote.updatedAt = now}
        newBooking0 = booking{DRB.id = bookingId, DRB.quoteId = Just (Id quoteId_), DRB.status = SRB.CONFIRMED, DRB.isScheduled = newIsScheduled, DRB.bppBookingId = Just newBppBookingId, DRB.startTime = max now booking.startTime, DRB.createdAt = now, DRB.updatedAt = now}
        flowStatus = if newIsScheduled then DPFS.IDLE else DPFS.WAITING_FOR_DRIVER_ASSIGNMENT {bookingId = bookingId, validTill = addUTCTime 180 now, fareProductType = Just $ STB.getFareProductType booking.bookingDetails, tripCategory = booking.tripCategory}
    -- The provider made the new booking without the AC fee (the new driver's car may have no AC): so does the rider.
    -- The fee comes off the fare it is part of, so both are read here: an edit saved since the booking was loaded may
    -- have changed them. Only when the booking is AC, so its fare has the fee in it.
    mbFareWithoutAc <- withAcUpgradeLock booking.id $ do
      latestRide <- QRide.findById ride.id <&> fromMaybe ride
      latestBooking <- QRB.findById booking.id <&> fromMaybe booking
      if latestBooking.isAirConditioned == Just True
        then fmap (withoutAcUpgrade latestBooking) <$> acUpgradeChargeOnBooking latestBooking latestRide
        else pure Nothing
    let newBooking = case mbFareWithoutAc of
          Just withoutAc -> newBooking0 {DRB.estimatedFare = withoutAc.estimatedFare, DRB.estimatedTotalFare = withoutAc.estimatedTotalFare, DRB.isAirConditioned = withoutAc.isAirConditioned}
          Nothing -> newBooking0
    void $ SQQ.createQuote newQuote
    -- make all the booking parties inactive during rellocation
    oldBookingParties <- QBPL.findAllActiveByBookingId booking.id
    newBookingParties <-
      mapM
        ( \bp -> do
            partyId <- generateGUID
            return bp{DBookingPartiesLink.id = partyId, DBookingPartiesLink.bookingId = bookingId}
        )
        oldBookingParties
    QBPL.makeAllInactiveByBookingId booking.id
    -- The new booking keeps the booked offer: the BPP's copy of the booking still carries its discount.
    whenJust booking.selectedOfferId $ \_ -> do
      mbBookingOffer <- QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING
      whenJust mbBookingOffer $ \bookingOffer -> do
        bookingOfferId <- generateGUID
        QOfferEntity.create bookingOffer{DOfferEntity.id = bookingOfferId, DOfferEntity.entityId = bookingId.getId, DOfferEntity.createdAt = now, DOfferEntity.updatedAt = now}
    void $ QRB.createBooking newBooking
    QRB.addActiveBookingAvailableInCache newBooking.riderId newBooking.id
    void $ QBPL.createMany newBookingParties
    BeforeConfirm.retireReplacedBooking BeforeConfirm.BestEffort DRB.REALLOCATED booking newBooking (Just ride)
    void $ QPFS.updateStatus booking.riderId flowStatus
    SharedCancel.releaseCancellationLock booking.transactionId
    fork "quoteRepetition: notify customer" $
      Notify.notifyOnEstOrQuoteReallocated cancellationSource booking quote.id.getId
  OUValidatedSafetyAlertReq ValidatedSafetyAlertReq {..} -> do
    logDebug $ "Safety alert triggered for rideId: " <> ride.id.getId
    merchantOperatingCityId <- maybe (QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId) >>= pure . (.merchantOperatingCityId)) pure ride.merchantOperatingCityId
    riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
    void $ QRide.updateSafetyJourneyStatus ride.id (DRide.UnexpectedCondition DRide.DriverDeviated)
    rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
    safetySettings <- Lib.findSafetySettingsWithFallback (cast booking.riderId) (Lib.getDefaultSafetySettings (cast booking.riderId) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults rider))
    let triggerIVRFlow
          | riderConfig.useUserSettingsForSafetyIVR = safetySettings.informPoliceSos || safetySettings.notifySafetyTeamForSafetyCheckFailure
          | otherwise = True
    when triggerIVRFlow $ do
      logDebug $ "Safety alert triggered for merchantOperatingCityId : " <> show merchantOperatingCityId <> " with config : " <> show riderConfig
      let scheduleAfter = riderConfig.ivrTriggerDelay
          safetyIvrJobData = SafetyIVRJobData {rideId = ride.id, personId = booking.riderId}
      logDebug $ "Exotel Safety alert scheduleAfter : " <> show scheduleAfter
      createJobIn @_ @'SafetyIVR (Just booking.merchantId) (Just merchantOperatingCityId) scheduleAfter (safetyIvrJobData :: SafetyIVRJobData)
    Notify.notifySafetyAlert booking code
  OUValidatedStopArrivedReq ValidatedStopArrivedReq {..} -> do
    QRB.updateStop booking Nothing Nothing
    Notify.notifyOnStopReached booking ride
  OUValidatedStopsUpdatedReq ValidatedStopsUpdatedReq {..} ->
    applyStopsUpdated booking ride stopsVersion stops
  OUValidatedEditDestSoftUpdateReq ValidatedEditDestSoftUpdateReq {..} -> do
    let currentPointLat = (.lat) <$> currentPoint
        currentPointLon = (.lon) <$> currentPoint
    breakups <- traverse (Common.buildFareBreakupV2 bookingUpdateRequestId.getId DFareBreakup.BOOKING_UPDATE_REQUEST) fareBreakups
    SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) breakups
    QBUR.updateMultipleById Nothing (Just newEstimatedDistance) (Just fare.amount) discountAmount Nothing currentPointLat currentPointLon bookingUpdateRequestId
    whenJust validTill $ \validTill' -> QBUR.updateValidTillById (Just validTill') bookingUpdateRequestId
  OUValidatedEditDestConfirmUpdateReq ValidatedEditDestConfirmUpdateReq {..} -> do
    -- A stop change needs the stops the BPP applied; checked before anything is saved.
    mbStops <-
      if bookingUpdateRequest.changeType == Just DBUR.STOPS
        then Just <$> either (throwError . InvalidRequest) pure confirmedStops
        else pure Nothing
    dropLocMapping <- QLM.getLatestEndByEntityId bookingUpdateRequest.id.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingUpdateRequestId: " <> bookingUpdateRequest.id.getId)
    case mbStops of
      Just stops -> applyConfirmedStops booking ride bookingUpdateRequest.id stops
      Nothing -> do
        prevOrder <- QLM.maxOrderByEntity booking.id.getId
        dropLocMap <- SLM.buildLocationMapping' dropLocMapping.locationId booking.id.getId DLM.BOOKING (Just bookingUpdateRequest.merchantId) (Just bookingUpdateRequest.merchantOperatingCityId) prevOrder
        QLM.create dropLocMap
    fareBreakupsBUR <- SFareBreakupInfo.getFareBreakupsWithFallback bookingUpdateRequest.id.getId DFareBreakup.BOOKING_UPDATE_REQUEST (QFareBreakup.findAllByEntityIdAndEntityType bookingUpdateRequest.id.getId DFareBreakup.BOOKING_UPDATE_REQUEST)
    fareBreakups <-
      mapM
        ( \fareBreakup -> do
            id <- generateGUID
            return fareBreakup{DFareBreakup.id = id, DFareBreakup.entityType = DFareBreakup.BOOKING, DFareBreakup.entityId = booking.id.getId}
        )
        fareBreakupsBUR
    SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) fareBreakups
    -- A slab AC fee follows the edit's distance: the ride keeps the fee the new fare lines carry.
    whenJust ride $ \ride' -> whenJust ride'.acUpgradeCharge $ \_ ->
      whenJust (find ((== show Enums.AC_UPGRADE_CHARGE) . (.description)) fareBreakups) $ \acLine ->
        QRide.updateAcUpgradeById ride'.acUpgradeOffer (Just acLine.amount.amount) ride'.id
    estimatedFare <- bookingUpdateRequest.estimatedFare & fromMaybeM (InternalError "Estimated fare not found for bookingUpdateRequestId")
    QRB.updateMultipleById True estimatedFare estimatedFare (convertHighPrecMetersToDistance bookingUpdateRequest.distanceUnit <$> bookingUpdateRequest.estimatedDistance) bookingUpdateRequest.bookingId
    whenJust finalDiscountAmount $ \finalDiscount -> QBUR.updateDiscountAmountById (mfilter (> 0) (Just finalDiscount)) bookingUpdateRequest.id
    -- Only once the booking has the new stops (or drop), fare and discount, so the app never sees "accepted" without them.
    QBUR.updateBppStatusById (Just DBUR.DRIVER_ACCEPTED) bookingUpdateRequest.id
    whenJust ride $ \_ride -> do
      mbJourneyLeg <- QJourneyLeg.findByRideBooking booking
      whenJust mbJourneyLeg $ \journeyLeg -> do
        let journeyId = journeyLeg.journeyId
        newDropLocation <- QL.findById dropLocMapping.locationId >>= fromMaybeM (InternalError $ "New drop location not found for locationId: " <> dropLocMapping.locationId.getId)
        QJourneyLeg.updateAfterEditLocation Nothing (convertHighPrecMetersToDistance bookingUpdateRequest.distanceUnit <$> bookingUpdateRequest.estimatedDistance) (Maps.LatLngV2 {latitude = newDropLocation.lat, longitude = newDropLocation.lon}) journeyLeg.id
        JM.updateJourneyChangeLogCounter journeyId
    Notify.notifyOnTripUpdate booking ride Nothing
  OUValidatedTollCrossedEventReq ValidatedTollCrossedEventReq {..} -> do
    mbMerchantPN <- CPN.findMatchingMerchantPNByKey booking.merchantOperatingCityId RiderPush_Ride_TollCrossed Nothing Nothing person.language (Just booking.configInExperimentVersions)
    whenJust mbMerchantPN $ \merchantPN -> do
      let entityData = TN.NotifReq {title = merchantPN.title, message = merchantPN.body}
      TN.notifyPersonOnEvents person entityData merchantPN.fcmNotificationType (Just merchantPN.notificationCategory)
  OUValidatedPhoneCallRequestEventReq ValidatedPhoneCallRequestEventReq {..} -> do
    mbMerchantPN <- CPN.findMatchingMerchantPNByKey booking.merchantOperatingCityId RiderPush_Ride_MissedCall Nothing Nothing person.language (Just booking.configInExperimentVersions)
    whenJust mbMerchantPN $ \merchantPN -> do
      let entityData = TN.NotifReq {title = merchantPN.title, message = merchantPN.body}
      TN.notifyPersonOnEvents person entityData merchantPN.fcmNotificationType (Just merchantPN.notificationCategory)
  OUValidatedPhoneCallCompletedEventReq ValidatedPhoneCallCompletedEventReq {..} -> do
    mbRide <- QRide.findActiveByRBId booking.id
    whenJust mbRide $ \ride -> QRide.updateTalkedWithDriver (Just True) ride.id
  OUValidatedEditDestError ValidatedEditDestErrorReq {..} -> do
    let isAcUpgrade = bookingUpdateReqDetails.changeType == Just DBUR.AC_UPGRADE
    -- A refusal that holds for the rest of the ride (e.g. no attempts left, or a slab fee once the ride started): the
    -- ride stops offering AC, so the rider isn't shown an option that can only be refused.
    when (isAcUpgrade && errorCode `elem` finalAcRefusals) $
      whenJust ride $ \ride' -> QRide.updateAcUpgradeById Nothing ride'.acUpgradeCharge ride'.id
    if bookingUpdateReqDetails.status == DBUR.SOFT
      then do
        mbPerson <- runInReplica $ QPerson.findById booking.riderId
        (title, body) <- maybe (pure (errorCode, errorMessage)) (\person -> Notify.editDestErrorContent isAcUpgrade person errorCode errorMessage) mbPerson
        QBUR.updateErrorObjById (Just DBUR.ErrorObj {errorCode = title, errorMessage = body}) bookingUpdateReqId
      else do
        -- The driver's answer after the rider confirmed: keep it on the request so the app can read it
        -- without depending on the push below.
        mbPerson <- runInReplica $ QPerson.findById booking.riderId
        (title, body) <- maybe (pure (errorCode, errorMessage)) (\person -> Notify.editDestErrorContent isAcUpgrade person errorCode errorMessage) mbPerson
        QBUR.updateErrorObjById (Just DBUR.ErrorObj {errorCode = title, errorMessage = body}) bookingUpdateReqId
        QBUR.updateBppStatusById (Just $ bppStatusFromEditDestError errorCode) bookingUpdateReqId
        Notify.notifyOnTripUpdate booking ride (Just (isAcUpgrade, errorCode, errorMessage))
  OUValidatedDestinationReachedReq ValidatedDestinationReachedReq {..} -> do
    QRide.updateDestinationReachedAt (Just destinationReachedTime) ride.id
    whenJust mbReturnOtp $ \otp -> QRide.updateReturnOtp (Just otp) ride.id
    allBookingParty <- QBPL.findAllActiveByBookingId booking.id
    let allBookingPartyIds = map (.partyId) allBookingParty
    allParty <- catMaybes <$> mapM QPerson.findById (nub $ booking.riderId : allBookingPartyIds)
    mapM_ QPFS.clearCache (nub $ booking.riderId : allBookingPartyIds)
    Notify.notifyToAllBookingParties allParty booking.tripCategory RiderPush_Driver_ReachedDestination
  OUValidatedDriverNearPickupReq ValidatedDriverNearPickupReq {..} ->
    -- Near pickup only tells the rider; driverArrivalTime (and waiting charges) wait for the arrival event.
    -- The arrival status only moves forward, so the later arrival does not send this push again.
    unless (isJust ride.driverArrivalTime) $ do
      QPFS.clearCache booking.riderId
      Common.updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_REACHED
  OUValidatedRideFareUpdatedReq ValidatedRideFareUpdatedReq {..} ->
    -- Two guards keep the final fare authoritative and the snapshot monotonic:
    --   * only an in-progress ride: a RIDE_FARE_UPDATED that arrives after RIDE_ENDED must not show a
    --     mid-ride fare on a completed ride (the update query is also conditional on INPROGRESS);
    --   * only a newer snapshot: on_update calls can arrive out of order.
    if ride.status /= DRide.INPROGRESS
      then logInfo $ "Ignoring RIDE_FARE_UPDATED for ride not in progress: " <> ride.id.getId <> ", status: " <> show ride.status
      else
        if maybe False (>= computedAt) ride.collectedFareAt
          then logInfo $ "Ignoring stale RIDE_FARE_UPDATED for ride: " <> ride.id.getId
          else do
            QRide.updateCollectedFare (Just fare) discount (Just computedAt) (Just tollPendingConfirmation) ride.id DRide.INPROGRESS
            -- One fare_breakup_info row per ride: the upsert replaces the previous snapshot's lines, so only
            -- the latest breakup is kept. It is served as the ride's collectedFareDetails.fareBreakup while the ride
            -- is in progress; after ride end the RIDE breakup takes over and this row is left for disputes.
            SFareBreakupInfo.upsertFareBreakupInfo
              ride.id.getId
              DFareBreakup.COLLECTED_FARE
              (map (\fb -> DFareBreakupInfo.FareBreakupInfoItem {description = fb.description, amount = fb.amount.amount, currency = fb.amount.currency}) fareBreakups)
              (Just booking.merchantId)
              (Just booking.merchantOperatingCityId)
            QPFS.clearCache booking.riderId
            -- Push is config driven (merchant PN "RIDE_FARE_UPDATED" with a {#fare#} placeholder); no config
            -- means no push, the app still shows the new fare on its next booking refresh. {#fare#} is what the
            -- rider pays (offer discount off, tip on), the same number the API serves as collectedFarePayable.
            TN.notifyOnRideFareUpdated booking ride (SFareBreakdown.collectedFarePayable fare (discount <&> (.amount)) ride.tipAmount)
  OUValidatedReturnTripStartedReq ValidatedReturnTripStartedReq {..} -> do
    QRide.updateReturnStartedAt returnStartedAt ride.id
    allBookingParty <- QBPL.findAllActiveByBookingId booking.id
    let allBookingPartyIds = map (.partyId) allBookingParty
    allParty <- catMaybes <$> mapM QPerson.findById (nub $ booking.riderId : allBookingPartyIds)
    Notify.notifyToAllBookingParties allParty booking.tripCategory RiderPush_Driver_StartedReturnTrip
  OUValidatedEstimatedEndTimeRangeReq ValidatedEstimatedEndTimeRangeReq {..} -> do
    QRide.updateEstimatedEndTimeRange (Just estimatedEndTimeRange) ride.id
  OUValidatedParcelImageFileUploadReq ValidatedParcelImageFileUploadReq {..} ->
    when isParcelImageUploaded $ do
      allBookingParty <- QBPL.findAllActiveByBookingId booking.id
      let allBookingPartyIds = map (.partyId) allBookingParty
      allParty <- catMaybes <$> mapM QPerson.findById (nub $ booking.riderId : allBookingPartyIds)
      Notify.notifyToAllBookingParties allParty booking.tripCategory RiderPush_Parcel_ImageUploaded
  -- Tier changes of a booking with an offer apply one at a time, so its tier, fare and offer come from the same change.
  OUValidatedChangeServiceTierReq ValidatedChangeServiceTierReq {..} -> (if isJust booking.selectedOfferId then Hedis.withWaitAndLockRedis ("ChangeServiceTier:OnUpdate:BookingId-" <> booking.id.getId) 10 50000 else identity) $ do
    logInfo $ "Change service tier confirmed for booking: " <> booking.id.getId <> " to tier: " <> show newVehicleServiceTier
    -- Find the BAP quote matching the new tier from the same search request
    mbCurrentQuote <- maybe (pure Nothing) (runInReplica . SQQ.findById) booking.quoteId
    mbNewQuote <- case mbCurrentQuote of
      Just currentQuote -> do
        allQuotes <- runInReplica $ SQQ.findAllBySRId currentQuote.requestId
        pure $ find (\q -> q.vehicleServiceTierType == newVehicleServiceTier) allQuotes
      Nothing -> pure Nothing
    let mbServiceTierName = mbNewQuote >>= (.serviceTierName)
        mbServiceTierShortDesc = mbNewQuote >>= (.serviceTierShortDesc)
        mbBapQuoteId = (.id.getId) <$> mbNewQuote
        mbIsAirConditioned = mbNewQuote >>= (.isAirConditioned)
        mbVehicleServiceTierAC = mbNewQuote >>= (.vehicleServiceTierAirConditioned)
        mbSeatingCapacity = mbNewQuote >>= (.vehicleServiceTierSeatingCapacity)
        mbLuggageCapacity = mbNewQuote >>= (.vehicleServiceTierLuggageCapacity)
    -- Single DB update with all changed fields after BPP confirms
    QEBooking.updateServiceTierOnChange booking.id newVehicleServiceTier newEstimatedFare mbBapQuoteId mbServiceTierName mbServiceTierShortDesc mbIsAirConditioned mbVehicleServiceTierAC mbSeatingCapacity mbLuggageCapacity
    unless (null fareBreakups) $ do
      newBreakups <- traverse (Common.buildFareBreakupV2 booking.id.getId DFareBreakup.BOOKING) fareBreakups
      SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) newBreakups
    -- The offer carries the discount the driver side applied on the new tier. A zero discount keeps it only when the new
    -- tier takes it, as a cashback-only offer does; an older driver side sends no discount, so the offer is kept as it was.
    whenJust booking.selectedOfferId $ \offerId -> case finalDiscountAmount of
      Nothing -> logInfo $ "Offer " <> offerId <> " kept on booking " <> booking.id.getId <> ": no applied discount sent for tier " <> show newVehicleServiceTier
      Just discount -> do
        let newFare = mkPrice (Just booking.estimatedTotalFare.currency) (fromMaybe booking.estimatedTotalFare.amount newEstimatedFare)
        takesOffer <-
          if discount > 0
            then pure True
            else
              withTryCatch "offerTakenByTier" (SOffer.offerTakenByTier booking offerId newVehicleServiceTier newFare) >>= \case
                Left err -> True <$ logError ("Offer " <> offerId <> " kept on booking " <> booking.id.getId <> ": could not check tier " <> show newVehicleServiceTier <> ": " <> show err)
                Right takes -> pure takes
        if takesOffer
          then
            QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING
              >>= mapM_
                ( \bookingOffer ->
                    let postOfferAmount = maybe (bookingOffer.postOfferAmount + bookingOffer.discountAmount - discount) (subtract discount) newEstimatedFare
                     in QOfferEntity.updateOfferAmounts discount bookingOffer.payoutAmount (discount + bookingOffer.payoutAmount) (max 0 postOfferAmount) bookingOffer.id
                )
          else do
            logInfo $ "Offer " <> offerId <> " dropped from booking " <> booking.id.getId <> ": tier " <> show newVehicleServiceTier <> " does not take it"
            QEBooking.updateSelectedOfferId Nothing booking.id
    Notify.notifyOnServiceTierChange booking newVehicleServiceTier mbServiceTierName
  OUValidatedAcUpgradeUpdateReq ValidatedAcUpgradeUpdateReq {..} ->
    withAcUpgradeLock booking.id $ do
      -- Read again under the lock: a reallocation, the app's "unanswered" mark or a repeat of this callback may have
      -- come in since it was checked. A repeat is acknowledged and changes nothing.
      current <- QBUR.findById bookingUpdateRequestId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with Id:-" <> bookingUpdateRequestId.getId)
      currentRide <- QRide.findActiveByRBId booking.id
      -- The ride it was checked for is still the booking's active ride: after a reallocation the booking may have no
      -- active ride, and a late callback must not apply to it.
      let sameRide = isJust currentRide && ((.id) <$> currentRide) == ((.id) <$> ride)
          stillOpen
            | isConfirmed = current.status `elem` [DBUR.CONFIRM, DBUR.SOFT] && current.bppStatus `notElem` [Just DBUR.DRIVER_ACCEPTED, Just DBUR.DRIVER_REJECTED]
            | otherwise = current.status == DBUR.SOFT
      if not (sameRide && stillOpen)
        then logInfo $ "AC upgrade update for " <> bookingUpdateRequestId.getId <> " skipped: already applied, or the ride changed"
        else
          if not isConfirmed
            then do
              -- The fare preview: the app shows the fee and the new fare from the request before the rider confirms.
              breakups <- traverse (Common.buildFareBreakupV2 bookingUpdateRequestId.getId DFareBreakup.BOOKING_UPDATE_REQUEST) fareBreakups
              SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) breakups
              QBUR.updateMultipleById Nothing Nothing (Just fare.amount) Nothing Nothing Nothing Nothing bookingUpdateRequestId
              QBUR.updateAcUpgradeChargeById (Just acUpgradeCharge) bookingUpdateRequestId
              whenJust validTill $ \validTill' -> QBUR.updateValidTillById (Just validTill') bookingUpdateRequestId
            else do
              -- The driver accepted: the booking takes the provider's fare and fare lines (the AC fee among them) and is AC
              -- from now on; the ride keeps the fee and no longer offers the upgrade.
              unless (null fareBreakups) $ do
                newBreakups <- traverse (Common.buildFareBreakupV2 booking.id.getId DFareBreakup.BOOKING) fareBreakups
                SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) newBreakups
              QEBooking.updateAcUpgradeFare booking.id fare.amount True
              whenJust ride $ \ride' -> QRide.updateAcUpgradeById Nothing (Just acUpgradeCharge) ride'.id
              QBUR.updateAcUpgradeChargeById (Just acUpgradeCharge) bookingUpdateRequestId
              when (current.status == DBUR.SOFT) $ QBUR.updateStatusById DBUR.CONFIRM bookingUpdateRequestId
              -- An accept that came just after the app marked the request unanswered.
              QBUR.updateErrorObjById Nothing bookingUpdateRequestId
              -- Last: once it is saved, a repeat of this callback is skipped, so a write that failed before it is retried.
              QBUR.updateBppStatusById (Just DBUR.DRIVER_ACCEPTED) bookingUpdateRequestId
              -- The accept is saved: a failed push (e.g. no push row for the city) must not fail the callback, or the
              -- provider would take it for an accept that never arrived.
              void . withTryCatch "acUpgrade:notifyAccepted" $ Notify.notifyOnAcUpgradeAccepted booking {DRB.estimatedFare = fare} ride
  OUValidatedAddBaggageReq ValidatedAddBaggageReq {..} -> do
    logInfo $ "Add baggage confirmed for booking: " <> booking.id.getId <> " to count: " <> show numberOfLuggages <> ", newFare: " <> show newEstimatedFare
    whenJust newEstimatedFare $ \fare ->
      QEBooking.updateEstimatedFare booking.id fare
    -- Replace BOOKING-scoped FareBreakup rows with the recalculated breakdown from BPP.
    unless (null fareBreakups) $ do
      newBreakups <- traverse (Common.buildFareBreakupV2 booking.id.getId DFareBreakup.BOOKING) fareBreakups
      SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) newBreakups

-- | The booking a validated callback was resolved to: for a shared-route run, one of its seats.
validatedBooking :: ValidatedOnUpdateReq -> DRB.Booking
validatedBooking = \case
  OUValidatedScheduledRideAssignedReq req -> req.booking
  OUValidatedRideAssignedReq req -> req.booking
  OUValidatedRideStartedReq req -> req.booking
  OUValidatedRideCompletedReq req -> req.booking
  OUValidatedFarePaidReq req -> req.booking
  OUValidatedBookingCancelledReq req -> req.booking
  OUValidatedBookingReallocationReq req -> req.booking
  OUValidatedDriverArrivedReq req -> req.booking
  OUValidatedEstimateRepetitionReq req -> req.booking
  OUValidatedQuoteRepetitionReq req -> req.booking
  OUValidatedNewMessageReq req -> req.booking
  OUValidatedSafetyAlertReq req -> req.booking
  OUValidatedStopArrivedReq req -> req.booking
  OUValidatedStopsUpdatedReq req -> req.booking
  OUValidatedEditDestSoftUpdateReq req -> req.booking
  OUValidatedEditDestConfirmUpdateReq req -> req.booking
  OUValidatedTollCrossedEventReq req -> req.booking
  OUValidatedPhoneCallRequestEventReq req -> req.booking
  OUValidatedPhoneCallCompletedEventReq req -> req.booking
  OUValidatedEditDestError req -> req.booking
  OUValidatedDestinationReachedReq req -> req.booking
  OUValidatedDriverNearPickupReq req -> req.booking
  OUValidatedRideFareUpdatedReq req -> req.booking
  OUValidatedReturnTripStartedReq req -> req.booking
  OUValidatedEstimatedEndTimeRangeReq req -> req.booking
  OUValidatedParcelImageFileUploadReq req -> req.booking
  OUValidatedChangeServiceTierReq req -> req.booking
  OUValidatedAddBaggageReq req -> req.booking
  OUValidatedAcUpgradeUpdateReq req -> req.booking

-- | The driver left the run's booking; the booking waits for the next driver (the BPP searches again on the same
-- booking). For a shared-route run, every seat.
bookingReallocated :: DRB.Booking -> DRide.Ride -> DBCR.CancellationSource -> Flow ()
bookingReallocated booking ride reallocationSource = do
  now <- getCurrentTime
  mbRide <- QRide.findActiveByRBId booking.id
  bookingCancellationReason <- mkBookingCancellationReason booking (mbRide <&> (.id)) reallocationSource
  void $ QRB.updateStatus booking.riderId booking.id DRB.AWAITING_REASSIGNMENT
  void $ QRide.updateStatus ride.id DRide.CANCELLED
  QBCR.upsert bookingCancellationReason
  -- the booking is reused, so the rider is waiting for a driver on it again; otherwise the flow status keeps pointing at the departed driver's assignment
  let flowStatus = if booking.isScheduled then DPFS.IDLE else DPFS.WAITING_FOR_DRIVER_ASSIGNMENT {bookingId = booking.id, validTill = addUTCTime 180 now, fareProductType = Just $ STB.getFareProductType booking.bookingDetails, tripCategory = booking.tripCategory}
  void $ QPFS.updateStatus booking.riderId flowStatus
  SharedCancel.releaseCancellationLock booking.transactionId
  -- the booking is reused: the departed ride's fare goes back, the booking's deposit stays
  Charge.unwind booking
  void $ dropAcUpgradeOnReallocation booking ride
  Notify.notifyOnBookingReallocated booking

-- | AC refusals that hold for the rest of the ride; the others (a pending request, a declined or unanswered ask, an
-- expired price, a new driver) leave the offer up.
finalAcRefusals :: [Text]
finalAcRefusals =
  map
    show
    [ Enums.NOT_ENABLED,
      Enums.TIER_ALREADY_AC_OR_UNKNOWN,
      Enums.TRIP_NOT_SUPPORTED,
      Enums.RIDE_STATUS_NOT_ALLOWED,
      Enums.VEHICLE_HAS_NO_AC,
      Enums.AC_RESTRICTED,
      Enums.DRIVER_APP_NOT_SUPPORTED,
      Enums.NO_ATTEMPTS_LEFT,
      Enums.PAYMENT_NOT_SUPPORTED,
      Enums.MULTIMODAL_NOT_SUPPORTED
    ]

-- | What a callback does on a shared-route run: the seats it concerns, and what the run owes once they have it; or
-- nobody, with the reason (the run's stops, and everything about a single ride's destination, are followed through the
-- run's stop events instead).
data RunDispatch = ToSeats Seats.Concern (Flow ()) | NotForSeats Text

runDispatch :: DRB.Booking -> ValidatedOnUpdateReq -> RunDispatch
runDispatch booking = \case
  OUValidatedScheduledRideAssignedReq req -> rideAssigned req
  OUValidatedRideAssignedReq req -> rideAssigned req
  -- the run left its first stop: the seats boarding there are on board, and the stop's progress is written (the driver
  -- platform sends no stop event for the first stop, its arrival and departure being the ride's own)
  OUValidatedRideStartedReq _ -> ToSeats Seats.Boarding (Seats.firstStopLeft booking)
  -- the run ended: the seats still waiting for it did not show up
  OUValidatedRideCompletedReq req -> ToSeats Seats.OnBoard (Seats.cancelWaitingSeats booking req.bookingDetails.bppRideId)
  OUValidatedFarePaidReq _ -> toSeats Seats.Everyone
  OUValidatedBookingCancelledReq _ -> toSeats Seats.Everyone
  OUValidatedBookingReallocationReq _ -> toSeats Seats.Everyone
  OUValidatedDriverArrivedReq _ -> ToSeats Seats.Boarding (Seats.firstStopReached booking)
  OUValidatedDriverNearPickupReq _ -> toSeats Seats.Boarding
  -- the run is at the office: the riders on board are told, as on any ride
  OUValidatedDestinationReachedReq _ -> toSeats Seats.OnBoard
  OUValidatedNewMessageReq _ -> toSeats Seats.Everyone
  OUValidatedSafetyAlertReq _ -> toSeats Seats.OnBoard
  _ -> NotForSeats "callback not applied to seats (the run's stops are followed through its stop events)"
  where
    toSeats concern = ToSeats concern (pure ())
    -- the run's driver is activated: its waiting riders start getting ETA pushes
    rideAssigned :: Common.ValidatedRideAssignedReq -> RunDispatch
    rideAssigned req =
      ToSeats (Seats.Unassigned req.isScheduledRideActivated) $
        when req.isScheduledRideActivated $ Seats.safely "pickup ETA job" (PickupEta.startPickupEtaJob booking req.bookingDetails.bppRideId)

-- | The ride a callback was validated with, and the BPP ride it names.
validatedRide :: ValidatedOnUpdateReq -> (Maybe DRide.Ride, Maybe (Id DRide.BPPRide))
validatedRide = \case
  OUValidatedScheduledRideAssignedReq req -> (Nothing, Just req.bookingDetails.bppRideId)
  OUValidatedRideAssignedReq req -> (Nothing, Just req.bookingDetails.bppRideId)
  OUValidatedRideStartedReq req -> (Just req.ride, Just req.bookingDetails.bppRideId)
  OUValidatedRideCompletedReq req -> (Just req.ride, Just req.bookingDetails.bppRideId)
  OUValidatedBookingCancelledReq req -> (req.mbRide, (.bppRideId) <$> req.bookingDetails)
  OUValidatedBookingReallocationReq req -> (Just req.ride, Just req.bppRideId)
  OUValidatedDriverArrivedReq req -> (Just req.ride, Just req.bookingDetails.bppRideId)
  OUValidatedDriverNearPickupReq req -> (Just req.ride, Just req.ride.bppRideId)
  OUValidatedDestinationReachedReq req -> (Just req.ride, Just req.ride.bppRideId)
  OUValidatedNewMessageReq req -> (Just req.ride, Just req.bppRideId)
  OUValidatedSafetyAlertReq req -> (Just req.ride, Just req.bppRideId)
  _ -> (Nothing, Nothing)

-- | The callback as it reads for another booking and its ride (a seat of the run it was validated against): the same
-- event, this booking's. Nothing when the event needs a ride this booking has not got. A seat completes at the fare it
-- was booked at: the BPP's fare is the run's.
retarget :: DRB.Booking -> Maybe DRide.Ride -> ValidatedOnUpdateReq -> Flow (Maybe ValidatedOnUpdateReq)
retarget seat mbSeatRide = \case
  OUValidatedScheduledRideAssignedReq Common.ValidatedRideAssignedReq {..} -> pure . Just $ OUValidatedScheduledRideAssignedReq Common.ValidatedRideAssignedReq {booking = seat, ..}
  OUValidatedRideAssignedReq Common.ValidatedRideAssignedReq {..} -> pure . Just $ OUValidatedRideAssignedReq Common.ValidatedRideAssignedReq {booking = seat, ..}
  OUValidatedRideStartedReq Common.ValidatedRideStartedReq {..} -> pure $ mbSeatRide <&> \seatRide -> OUValidatedRideStartedReq Common.ValidatedRideStartedReq {booking = seat, ride = seatRide, ..}
  OUValidatedRideCompletedReq Common.ValidatedRideCompletedReq {..} -> forM mbSeatRide $ \seatRide -> do
    seatPerson <- QPerson.findById seat.riderId >>= fromMaybeM (PersonNotFound seat.riderId.getId)
    pure $ OUValidatedRideCompletedReq Common.ValidatedRideCompletedReq {booking = seat, ride = seatRide, person = seatPerson, fare = seat.estimatedFare, totalFare = seat.estimatedTotalFare, fareBreakups = [], paymentUrl = Nothing, ..}
  OUValidatedFarePaidReq Common.ValidatedFarePaidReq {..} -> pure . Just $ OUValidatedFarePaidReq Common.ValidatedFarePaidReq {booking = seat, ..}
  OUValidatedBookingCancelledReq Common.ValidatedBookingCancelledReq {..} -> pure . Just $ OUValidatedBookingCancelledReq Common.ValidatedBookingCancelledReq {booking = seat, mbRide = mbSeatRide, ..}
  OUValidatedBookingReallocationReq ValidatedBookingReallocationReq {..} -> pure $ mbSeatRide <&> \seatRide -> OUValidatedBookingReallocationReq ValidatedBookingReallocationReq {booking = seat, ride = seatRide, ..}
  OUValidatedDriverArrivedReq Common.ValidatedDriverArrivedReq {..} -> pure $ mbSeatRide <&> \seatRide -> OUValidatedDriverArrivedReq Common.ValidatedDriverArrivedReq {booking = seat, ride = seatRide, ..}
  OUValidatedDriverNearPickupReq ValidatedDriverNearPickupReq {} -> pure $ mbSeatRide <&> \seatRide -> OUValidatedDriverNearPickupReq ValidatedDriverNearPickupReq {booking = seat, ride = seatRide}
  OUValidatedDestinationReachedReq ValidatedDestinationReachedReq {..} -> pure $ mbSeatRide <&> \seatRide -> OUValidatedDestinationReachedReq ValidatedDestinationReachedReq {booking = seat, ride = seatRide, ..}
  OUValidatedNewMessageReq ValidatedNewMessageReq {..} -> pure . Just $ OUValidatedNewMessageReq ValidatedNewMessageReq {booking = seat, ride = fromMaybe ride mbSeatRide, ..}
  OUValidatedSafetyAlertReq ValidatedSafetyAlertReq {..} -> pure $ mbSeatRide <&> \seatRide -> OUValidatedSafetyAlertReq ValidatedSafetyAlertReq {booking = seat, ride = seatRide, ..}
  other -> pure (Just other)

-- | The update is already applied (booking already cancelled, or ride already completed with no payment change), so it is acked without an error.
isAlreadyApplied :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => OnUpdateReq -> m Bool
isAlreadyApplied = \case
  OUBookingCancelledReq req -> Common.isBookingAlreadyCancelled req.bppBookingId
  OURideCompletedReq req ->
    QRB.findByBPPBookingId req.bookingDetails.bppBookingId >>= \case
      Just booking | booking.status == DRB.COMPLETED -> do
        mbRide <- QRide.findOneByBookingId booking.id
        pure $
          (mbRide <&> (.status)) == Just DRide.COMPLETED
            && (booking.paymentStatus == Just DRB.PAID || req.paymentStatus /= Just DRB.PAID)
      _ -> pure False
  _ -> pure False

validateRequest ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance)
  ) =>
  OnUpdateReq ->
  m ValidatedOnUpdateReq
validateRequest = \case
  OUScheduledRideAssignedReq req -> do
    validatedRequest <- Common.validateRideAssignedReq req
    return $ OUValidatedScheduledRideAssignedReq validatedRequest
  OURideAssignedReq req -> do
    validatedRequest <- Common.validateRideAssignedReq req
    return $ OUValidatedRideAssignedReq validatedRequest
  OURideStartedReq req -> do
    validatedRequest <- Common.validateRideStartedReq req
    return $ OUValidatedRideStartedReq validatedRequest
  OURideCompletedReq req -> do
    vRequest <- Common.validateRideCompletedReq req
    case vRequest of
      Left validatedRequest -> return $ OUValidatedRideCompletedReq validatedRequest
      Right validatedRequest -> return $ OUValidatedFarePaidReq validatedRequest
  OUBookingCancelledReq req -> do
    validatedRequest <- Common.validateBookingCancelledReq req
    return $ OUValidatedBookingCancelledReq validatedRequest
  OUBookingReallocationReq BookingReallocationReq {..} -> do
    (ride, booking) <- Common.getRideAndBooking bppBookingId transactionId
    return $ OUValidatedBookingReallocationReq ValidatedBookingReallocationReq {..}
  OUDriverArrivedReq req -> do
    validatedRequest <- Common.validateDriverArrivedReq req
    return $ OUValidatedDriverArrivedReq validatedRequest
  OUNewMessageReq NewMessageReq {..} -> do
    (ride, booking) <- Common.getRideAndBooking bppBookingId transactionId
    unless (isValidRideStatus ride.status) $ throwError $ RideInvalidStatus ("The ride has already started." <> Text.pack (show ride.status))
    return $ OUValidatedNewMessageReq ValidatedNewMessageReq {..}
    where
      isValidRideStatus status = status `elem` [DRide.NEW, DRide.INPROGRESS]
  OUEstimateRepetitionReq EstimateRepetitionReq {..} -> do
    (ride, booking) <- Common.getRideAndBooking bppBookingId searchRequestId.getId
    searchReq <- QSRLite.findByIdLite searchRequestId >>= fromMaybeM (SearchRequestNotFound searchRequestId.getId)
    estimate <- QEstimate.findByBPPEstimateId bppEstimateId >>= fromMaybeM (EstimateDoesNotExist bppEstimateId.getId)
    return $ OUValidatedEstimateRepetitionReq ValidatedEstimateRepetitionReq {..}
  OUQuoteRepetitionReq QuoteRepetitionReq {..} -> do
    (ride, booking) <- Common.getRideAndBooking bppBookingId searchRequestId.getId
    return $ OUValidatedQuoteRepetitionReq ValidatedQuoteRepetitionReq {..}
  OUSafetyAlertReq SafetyAlertReq {..} -> do
    (ride, booking) <- Common.getRideAndBooking bppBookingId transactionId
    unless (booking.status == DRB.TRIP_ASSIGNED) $ throwError (BookingInvalidStatus $ show booking.status)
    unless (ride.status == DRide.INPROGRESS) $ throwError (BookingInvalidStatus "$ show booking.status")
    return $ OUValidatedSafetyAlertReq ValidatedSafetyAlertReq {..}
  OUStopArrivedReq StopArrivedReq {..} -> do
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> ride.bookingId.getId)
    unless (ride.status == DRide.INPROGRESS) $ throwError $ RideInvalidStatus ("This ride-(" <> ride.id.getId <> ") is not in progress")
    case booking.bookingDetails of
      DRB.OneWayDetails _ -> throwError $ InvalidRequest "Stops are not present in static offer on demand rides"
      DRB.DriverOfferDetails _ -> throwError $ InvalidRequest "Stops are not present in dynamic offer on demand rides"
      DRB.OneWaySpecialZoneDetails _ -> throwError $ InvalidRequest "Stops are not present in on ride otp rides"
      DRB.InterCityDetails _ -> throwError $ InvalidRequest "Stops are not present in intercity rides"
      DRB.AmbulanceDetails _ -> throwError $ InvalidRequest "Stops are not present in ambulance rides"
      DRB.DeliveryDetails _ -> throwError $ InvalidRequest "Stops are not present in delivery rides"
      DRB.MeterRideDetails _ -> throwError $ InvalidRequest "Stops are not present in meter rides"
      -- Unlike Rental, EasyBooking has no mid-ride "planned stop" concept — reject like the others.
      DRB.EasyBookingDetails _ -> throwError $ InvalidRequest "Stops are not present in easy booking rides"
      DRB.RentalDetails DRB.RentalBookingDetails {..} -> do
        unless (isJust stopLocation) $ throwError (InvalidRequest $ "Can't find stop to be reached for bpp ride " <> bppRideId.getId)
        return $ OUValidatedStopArrivedReq ValidatedStopArrivedReq {..}
  OUStopsUpdatedReq StopsUpdatedReq {..} -> do
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
    unless (ride.status `elem` [DRide.INPROGRESS, DRide.COMPLETED]) $
      throwError $ RideInvalidStatus ("Stops can't be updated for ride " <> ride.id.getId <> " in status " <> show ride.status)
    return $ OUValidatedStopsUpdatedReq ValidatedStopsUpdatedReq {..}
  OUEditDestSoftUpdateReq EditDestSoftUpdateReq {..} -> do
    bookingUpdateRequest <- runInReplica $ QBUR.findById bookingUpdateRequestId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with Id:-" <> bookingUpdateRequestId.getId)
    booking <- QRB.findById bookingUpdateRequest.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateRequest.bookingId.getId)
    when (booking.status == DRB.COMPLETED || booking.status == DRB.CANCELLED) $ throwError $ RideInvalidStatus "Can't edit the destination of a completed or cancelled booking."
    ride <- QRide.findActiveByRBId booking.id
    return $ OUValidatedEditDestSoftUpdateReq ValidatedEditDestSoftUpdateReq {..}
  OUEditDestConfirmUpdateReq EditDestConfirmUpdateReq {..} -> do
    bookingUpdateRequest <- runInReplica $ QBUR.findById bookingUpdateRequestId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with Id:-" <> bookingUpdateRequestId.getId)
    booking <- QRB.findById bookingUpdateRequest.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateRequest.bookingId.getId)
    when (booking.status == DRB.COMPLETED || booking.status == DRB.CANCELLED) $ throwError $ RideInvalidStatus "Can't edit the destination of a completed or cancelled booking."
    ride <- QRide.findActiveByRBId booking.id
    return $ OUValidatedEditDestConfirmUpdateReq ValidatedEditDestConfirmUpdateReq {..}
  OUTollCrossedEventReq TollCrossedEventReq {..} -> do
    booking <- QEBooking.findByTransactionId transactionId >>= fromMaybeM (BookingDoesNotExist $ "transactionId - " <> transactionId)
    person <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
    return $ OUValidatedTollCrossedEventReq ValidatedTollCrossedEventReq {..}
  OUPhoneCallRequestEventReq PhoneCallRequestEventReq {..} -> do
    booking <- QEBooking.findByTransactionId transactionId >>= fromMaybeM (BookingDoesNotExist $ "transactionId - " <> transactionId)
    person <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
    return $ OUValidatedPhoneCallRequestEventReq ValidatedPhoneCallRequestEventReq {..}
  OUPhoneCallCompletedEventReq PhoneCallCompletedEventReq {..} -> do
    booking <- QEBooking.findByTransactionId transactionId >>= fromMaybeM (BookingDoesNotExist $ "transactionId - " <> transactionId)
    return $ OUValidatedPhoneCallCompletedEventReq ValidatedPhoneCallCompletedEventReq {..}
  OUEditDestError EditDestErrorReq {..} -> do
    bookingUpdateReqDetails <- runInReplica $ QBUR.findById (Id messageId) >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with Id:-" <> messageId)
    booking <- runInReplica $ QRB.findById bookingUpdateReqDetails.bookingId >>= fromMaybeM (BookingDoesNotExist $ "bookingUpdateReq bookingId:- " <> bookingUpdateReqDetails.bookingId.getId)
    ride <- runInReplica $ QRide.findOneByBookingId bookingUpdateReqDetails.bookingId
    return $ OUValidatedEditDestError ValidatedEditDestErrorReq {bookingUpdateReqId = Id messageId, ..}
  OUDestinationReachedReq DestinationReachedReq {..} -> do
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    unless (ride.status == DRide.INPROGRESS) $ throwError $ RideInvalidStatus "This ride is not in progress"
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> ride.bookingId.getId)
    return $ OUValidatedDestinationReachedReq ValidatedDestinationReachedReq {..}
  OUDriverNearPickupReq DriverNearPickupReq {..} -> do
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    unless (ride.status == DRide.NEW) $ throwError $ RideInvalidStatus "This ride has already started"
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> ride.bookingId.getId)
    return $ OUValidatedDriverNearPickupReq ValidatedDriverNearPickupReq {..}
  OURideFareUpdatedReq RideFareUpdatedReq {..} -> do
    -- Status is checked in the handler, not here: a late update for a completed ride is an expected
    -- race (collect payment and end ride back to back), so it is ignored rather than failed.
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> ride.bookingId.getId)
    return $ OUValidatedRideFareUpdatedReq ValidatedRideFareUpdatedReq {..}
  OUReturnTripStartedReq ReturnTripStartedReq {..} -> do
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    unless (ride.status == DRide.INPROGRESS) $ throwError $ RideInvalidStatus "This ride is not in progress"
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> ride.bookingId.getId)
    return $ OUValidatedReturnTripStartedReq ValidatedReturnTripStartedReq {..}
  OUEstimatedEndTimeRangeReq EstimatedEndTimeRangeReq {..} -> do
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    unless (ride.status == DRide.INPROGRESS) $ throwError $ RideInvalidStatus "This ride is not in progress"
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> ride.bookingId.getId)
    let estimatedEndTimeRange = DRide.EstimatedEndTimeRange {start = estimatedEndTimeRangeStart, end = estimatedEndTimeRangeEnd}
    return $ OUValidatedEstimatedEndTimeRangeReq ValidatedEstimatedEndTimeRangeReq {..}
  OUParcelImageFileUploadReq ParcelImageFileUploadReq {..} -> do
    ride <- QRide.findByBPPRideId bppRideId >>= fromMaybeM (RideDoesNotExist $ "BppRideId" <> bppRideId.getId)
    unless (ride.status == DRide.NEW) $ throwError $ RideInvalidStatus "This ride is not in progress"
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> ride.bookingId.getId)
    return $ OUValidatedParcelImageFileUploadReq ValidatedParcelImageFileUploadReq {..}
  OUChangeServiceTierReq ChangeServiceTierReq {..} -> do
    booking <- runInReplica $ QRB.findByBPPBookingId bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> bppBookingId.getId)
    return $ OUValidatedChangeServiceTierReq ValidatedChangeServiceTierReq {..}
  OUAcUpgradeUpdateReq AcUpgradeUpdateReq {..} -> do
    -- Not from a replica: the checks below need the request's latest status.
    bookingUpdateRequest <- QBUR.findById bookingUpdateRequestId >>= fromMaybeM (InternalError $ "BookingUpdateRequest not found with Id:-" <> bookingUpdateRequestId.getId)
    unless (bookingUpdateRequest.changeType == Just DBUR.AC_UPGRADE) $ throwError (InvalidRequest $ "BookingUpdateRequest " <> bookingUpdateRequestId.getId <> " is not an AC upgrade")
    booking <- QRB.findById bookingUpdateRequest.bookingId >>= fromMaybeM (BookingDoesNotExist bookingUpdateRequest.bookingId.getId)
    when (booking.status == DRB.COMPLETED || booking.status == DRB.CANCELLED) $ throwError $ RideInvalidStatus "Can't upgrade a completed or cancelled booking to AC."
    ride <- QRide.findActiveByRBId booking.id
    -- A late callback must not undo what came after it: a preview only while the request is unconfirmed, an accept
    -- only for a confirmed request the driver didn't decline (the app's own "unanswered" mark gives way to a real
    -- accept, and a repeated accept is acknowledged and skipped when applied), and neither for a request made before
    -- the ride's current driver was assigned.
    let declined = bookingUpdateRequest.bppStatus == Just DBUR.DRIVER_REJECTED
        -- The rider's confirm call may have failed after the provider got it, putting the request back in preview.
        sentOrPreview = bookingUpdateRequest.status `elem` [DBUR.CONFIRM, DBUR.SOFT]
        stale
          | isConfirmed = not sentOrPreview || declined
          | otherwise = bookingUpdateRequest.status /= DBUR.SOFT
        predatesRide = maybe False (\r -> bookingUpdateRequest.createdAt < r.createdAt) ride
    when (stale || predatesRide) $ throwError (InvalidRequest $ "AC upgrade update for " <> bookingUpdateRequestId.getId <> " is out of date")
    return $ OUValidatedAcUpgradeUpdateReq ValidatedAcUpgradeUpdateReq {..}
  OUAddBaggageReq AddBaggageReq {..} -> do
    booking <- runInReplica $ QRB.findByBPPBookingId bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> bppBookingId.getId)
    return $ OUValidatedAddBaggageReq ValidatedAddBaggageReq {..}

mkBookingCancellationReason ::
  (MonadFlow m) =>
  DRB.Booking ->
  Maybe (Id DRide.Ride) ->
  DBCR.CancellationSource ->
  m DBCR.BookingCancellationReason
mkBookingCancellationReason booking mbRideId cancellationSource = do
  now <- getCurrentTime
  return $
    DBCR.BookingCancellationReason
      { bookingId = booking.id,
        rideId = mbRideId,
        merchantId = Just booking.merchantId,
        distanceUnit = booking.distanceUnit,
        source = cancellationSource,
        reasonCode = Nothing,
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

requestedStopsKey :: Id DRB.Booking -> Text
requestedStopsKey bookingId = "RentalStops:Requested:BookingId-" <> bookingId.getId

stashRequestedStops :: Id DRB.Booking -> [DL.Location] -> Flow ()
stashRequestedStops bookingId locations =
  Hedis.runInMasterCloudRedisCellWithCrossAppRedis $
    forM_ locations $ \location -> Hedis.hSetExp (requestedStopsKey bookingId) location.id.getId location 3600

-- | Applies a stop change the driver accepted: the booking's (and ride's) stops become the BPP's list, in its
-- order (so stop events keep matching), with the unchanged drop after them. A stop at the spot of a current one
-- keeps its location, so stops already reached keep their stop records; a new stop takes the location the rider
-- sent with the request (its structured address), and only a stop matching neither is built from the Beckn
-- address, which arrives as one line.
applyConfirmedStops :: DRB.Booking -> Maybe DRide.Ride -> Id DBUR.BookingUpdateRequest -> [UpdatedStop] -> Flow ()
applyConfirmedStops booking mbRide bookingUpdateRequestId confirmedStops =
  Hedis.withWaitAndLockMasterCloudCrossAppRedis "oneWayStops" "waitForStopsConfirmedLock" ("OneWayStops:Confirmed:BookingId-" <> booking.id.getId) 10 100000 $ do
    let locationsOf entityId = do
          mappings <- QLM.getLatestStopsByEntityId entityId
          forM mappings $ \mapping -> QL.findById mapping.locationId >>= fromMaybeM (InternalError $ "Stop location not found: " <> mapping.locationId.getId)
    currentStops <- locationsOf booking.id.getId
    requestedStops <- locationsOf bookingUpdateRequestId.getId
    dropMapping <- QLM.getLatestEndByEntityId booking.id.getId >>= fromMaybeM (InternalError $ "Latest drop location mapping not found for bookingId: " <> booking.id.getId)
    now <- getCurrentTime
    -- Each location is used once. The BPP's list starts with the reached stops, so they take their own
    -- locations first, and a later stop at a reached spot (a revisit) gets a location of its own.
    let pickLocation unused stop =
          case break (`SLM.isSameSpot` stop.gps) unused of
            (before, location : after) -> pure (before <> after, location.id)
            (_, []) ->
              (unused,) <$> do
                locationId <- generateGUID
                QL.create
                  DL.Location
                    { id = locationId,
                      lat = stop.gps.lat,
                      lon = stop.gps.lon,
                      address = stop.address,
                      createdAt = now,
                      updatedAt = now,
                      merchantId = Just booking.merchantId,
                      merchantOperatingCityId = Just booking.merchantOperatingCityId
                    }
                pure locationId
    (_, stopLocationIds) <- mapAccumM pickLocation (currentStops <> requestedStops) (sortOn (.order) confirmedStops)
    SLM.syncStopMappings' booking.id.getId DLM.BOOKING (Just booking.merchantId) (Just booking.merchantOperatingCityId) stopLocationIds dropMapping.locationId
    QRB.updateHasStops booking.id (Just True)
    whenJust mbRide $ \ride -> do
      SLM.syncStopMappings' ride.id.getId DLM.RIDE (Just booking.merchantId) (Just booking.merchantOperatingCityId) stopLocationIds dropMapping.locationId
      QRide.updateHasStops ride.id (Just True)

-- | What the BPP's edit error code (BecknV2.OnDemand.Enums.EditDestinationError, sent as its constructor name)
-- means for a request the rider already confirmed. Unknown codes from newer BPPs count as not possible.
bppStatusFromEditDestError :: Text -> DBUR.BookingUpdateRequestBppStatus
bppStatusFromEditDestError = \case
  "DECLINED_BY_DRIVER" -> DBUR.DRIVER_REJECTED
  "UNANSWERED_BY_DRIVER" -> DBUR.DRIVER_UNANSWERED
  "AC_DECLINED_BY_DRIVER" -> DBUR.DRIVER_REJECTED
  "AC_UNANSWERED_BY_DRIVER" -> DBUR.DRIVER_UNANSWERED
  _ -> DBUR.NOT_POSSIBLE

applyStopsUpdated :: DRB.Booking -> DRide.Ride -> Int -> [UpdatedStop] -> Flow ()
applyStopsUpdated booking ride stopsVersion updatedStops =
  Hedis.withWaitAndLockMasterCloudCrossAppRedis "rentalStops" "waitForStopsUpdatedLock" ("RentalStops:StopsUpdated:BookingId-" <> booking.id.getId) 10 100000 $ do
    currentBooking <- QRB.findById booking.id >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
    mbCurrentVersion <- getRentalStopsVersion booking.id
    if maybe False (>= stopsVersion) mbCurrentVersion
      then logInfo $ "Skipping stops version " <> show stopsVersion <> " of booking " <> booking.id.getId <> ", already at " <> show mbCurrentVersion
      else do
        currentStops <- getRentalStops ride.id
        requestedLocations <- map snd <$> Hedis.runInMasterCloudRedisCellWithCrossAppRedis (Hedis.hGetAll (requestedStopsKey booking.id))
        stops <- resolveStops currentBooking currentStops requestedLocations updatedStops
        syncStopMappings currentBooking ride stops
        stopsInfo <- QSI.findAllByRideIdFromKVAndDB ride.id
        let newlyReachedStops = [(stop, reachedAt) | stop <- stops, Just reachedAt <- [stop.reachedAt], stop.order `notElem` map (.stopOrder) stopsInfo]
        forM_ newlyReachedStops $ \(stop, reachedAt) -> do
          stopInfoId <- generateGUID
          now <- getCurrentTime
          QSI.create
            DSI.StopInformation
              { id = stopInfoId,
                rideId = ride.id,
                stopId = stop.location.id,
                stopOrder = stop.order,
                waitingTimeStart = reachedAt,
                waitingTimeEnd = Just reachedAt,
                createdAt = now,
                updatedAt = now,
                merchantId = ride.merchantId,
                merchantOperatingCityId = ride.merchantOperatingCityId
              }
        QRB.updateRentalStops booking.id ((.location.id) <$> find (isNothing . (.reachedAt)) stops)
        setRentalStopsVersion booking.id stopsVersion
        unless (null newlyReachedStops) $ Notify.notifyOnStopReached currentBooking ride

resolveStops :: DRB.Booking -> [RentalStop] -> [DL.Location] -> [UpdatedStop] -> Flow [RentalStop]
resolveStops booking currentStops = go []
  where
    go _ _ [] = pure []
    go usedLocationIds requestedLocations (updatedStop : rest) = do
      let isAt location =
            abs (location.lat - updatedStop.gps.lat) < 1.0e-6
              && abs (location.lon - updatedStop.gps.lon) < 1.0e-6
              && location.id `notElem` usedLocationIds
          mbCurrentStop =
            listToMaybe $
              [stop | stop <- currentStops, stop.order == updatedStop.order, isAt stop.location]
                <> [stop | stop <- currentStops, isNothing stop.reachedAt, isAt stop.location]
      (location, remainingRequested) <- case (mbCurrentStop, find isAt requestedLocations) of
        (Just currentStop, _) -> pure (currentStop.location, requestedLocations)
        (Nothing, Just requestedLocation) -> do
          whenNothingM_ (QL.findById requestedLocation.id) $ QL.create requestedLocation
          pure (requestedLocation, filter (\requested -> requested.id /= requestedLocation.id) requestedLocations)
        (Nothing, Nothing) -> do
          location <- buildLocation updatedStop
          QL.create location
          pure (location, requestedLocations)
      (RentalStop {order = updatedStop.order, location, reachedAt = updatedStop.reachedAt} :) <$> go (location.id : usedLocationIds) remainingRequested rest
    buildLocation updatedStop = do
      locationId <- generateGUID
      now <- getCurrentTime
      pure
        DL.Location
          { id = locationId,
            lat = updatedStop.gps.lat,
            lon = updatedStop.gps.lon,
            address = updatedStop.address,
            createdAt = now,
            updatedAt = now,
            merchantId = Just booking.merchantId,
            merchantOperatingCityId = Just booking.merchantOperatingCityId
          }

syncStopMappings :: DRB.Booking -> DRide.Ride -> [RentalStop] -> Flow ()
syncStopMappings booking ride stops = do
  syncEntity booking.id.getId DLM.BOOKING (Just booking.merchantId) (Just booking.merchantOperatingCityId)
  syncEntity ride.id.getId DLM.RIDE ride.merchantId ride.merchantOperatingCityId
  where
    syncEntity entityId tag merchantId merchantOperatingCityId = do
      currentMappings <- QLM.getLatestStopsByEntityId' entityId
      forM_ stops $ \stop ->
        unless (any (\mapping -> mapping.order == stop.order && mapping.locationId == stop.location.id) currentMappings) $
          SLM.buildLocationMapping' stop.location.id entityId tag merchantId merchantOperatingCityId stop.order >>= QLM.create
      forM_ (filter (\mapping -> mapping.order `notElem` map (.order) stops) currentMappings) $ \mapping ->
        QLM.updatePastMappingVersions entityId mapping.order
