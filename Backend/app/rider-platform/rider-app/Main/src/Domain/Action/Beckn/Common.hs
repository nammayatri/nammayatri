{-# OPTIONS_GHC -Wno-deprecations #-}

{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.Common
  ( module Domain.Action.Beckn.Common,
    module Reexport,
  )
where

import qualified BecknV2.OnDemand.Enums as BecknEnums
import qualified BecknV2.OnDemand.FareBreakup.Core as Fields
import qualified BecknV2.OnDemand.FareBreakup.Tax as Fields
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import qualified BecknV2.OnDemand.Utils.Common as Utils
import Control.Applicative ((<|>))
import Control.Monad.Extra (mapMaybeM)
import Data.Either.Extra (eitherToMaybe)
import qualified Data.Geohash as Geohash
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as Text
import Data.Time hiding (getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Action.Rewards.Consumer as RewardsConsumer
import Domain.Action.UI.Cancel (makeCustomerBlockingKey)
import Domain.Action.UI.HotSpot
import Domain.Action.UI.RidePayment as Reexport
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingPartiesLink as Fields
import qualified Domain.Types.BookingStatus as BT
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.CancellationReason as DCR
import qualified Domain.Types.Client as DC
import qualified Domain.Types.ClientPersonInfo as DPCI
import qualified Domain.Types.CustomerBlockTransactions as DCBT
import qualified Domain.Types.Exophone as Fields
import qualified Domain.Types.FareBreakup as DFareBreakup
import Domain.Types.HotSpot
import qualified Domain.Types.Journey as DJourney
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantConfig as Fields
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.MerchantPushNotification as Fields
import qualified Domain.Types.OfferEntity as DOfferEntity
import Domain.Types.PaymentChargeBearer (PaymentChargeBearer (..))
import qualified Domain.Types.PayoutConfig as Fields
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.PersonFlowStatus as DPFS
import qualified Domain.Types.PersonStats as DPS
import qualified Domain.Types.RecentLocation as DTRL
import qualified Domain.Types.RewardContext as DRewardCtx
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SearchRequest as Fields
import Domain.Types.TranslationKeys (RiderPushKey (..))
import qualified Domain.Types.Trip as Trip
import qualified Domain.Types.VehicleVariant as DV
import qualified Domain.Types.Yudhishthira as Y
import Environment
import qualified IssueManagement.Common as Fields
import Kernel.Beam.Functions as B
import Kernel.Beam.Lib.Utils (pushToKafka)
import Kernel.External.Encryption
import Kernel.External.Payment.Interface.Types as Payment
import qualified Kernel.External.Payout.Interface as Payout
import qualified Kernel.External.Ticket.Interface.Types as TIT
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Confidence
import qualified Kernel.Types.Flow
import Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters as SW
import Kernel.Types.Version
import Kernel.Utils.Common
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import qualified Kernel.Utils.Time as KUT
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.FinanceM (FinanceCtx (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import Lib.Finance.Transfer.Rail (RailSubmitResult (..))
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.JourneyModule.State.Types as JMState
import qualified Lib.JourneyModule.State.Utils as JMState
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Action as Payout
import qualified Lib.Payment.Domain.Types.Common as DLP
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PayoutOrder as Fields
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.SessionizerMetrics.Types.Event
import qualified Lib.Yudhishthira.Tools.DebugLog as LYDL
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types as Yudhishthira
import qualified Safety.Domain.Action.UI.Sos as SafetySos
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Domain.Types.Sos as SafetyDSos
import qualified Safety.Storage.CachedQueries.Sos as SafetyCQSos
import qualified Safety.Storage.Queries.SafetySettings as QSafetySettings
import qualified Safety.Storage.Queries.Sos as SafetyQSos
import qualified SharedLogic.BehaviourManagement.CustomerCancellationRate as CCR
import SharedLogic.Booking
import qualified SharedLogic.BookingDeposit as BookingDeposit
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.CancellationFee as CancellationFee
import SharedLogic.DriverNumber (getDriverMobileNumber)
import qualified SharedLogic.EarlyRideEndSafetyCheck as EarlyRideEndSafetyCheck
import qualified SharedLogic.EditLocationThrottle as EditLocationThrottle
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.IncentiveJourney as SLJourney
import qualified SharedLogic.Insurance as SI
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import SharedLogic.JobScheduler
import qualified SharedLogic.MerchantConfig as SMC
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.Offer as SOffer
import SharedLogic.Payment as SPayment
import SharedLogic.PayoutStatusCheck (afterPayoutOrderCreated)
import qualified SharedLogic.Referral as Referral
import qualified SharedLogic.RideCompletionTracker as RideCompletionTracker
import qualified SharedLogic.ScheduledNotifications as SN
import qualified SharedLogic.Scheduler.Jobs.SafetyCSAlert as SIVR
import qualified SharedLogic.SharedRoute.Passengers as Passengers
import qualified SharedLogic.SilentReallocation as SilentRealloc
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.BppDetails as CQBPP
import qualified Storage.CachedQueries.Exophone as CQExophone
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CMM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.Person as CQPerson
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.MerchantConfig (MerchantConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingExtra as QRBE
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.CallStatus as QCallStatus
import qualified Storage.Queries.ClientPersonInfo as QCP
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyLeg as QJL
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonStats as QPersonStats
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite
import qualified Storage.Queries.RecentLocation as SQRL
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideExtra as QERIDE
import qualified Storage.Queries.SearchRequest as QSearchRequest
import System.Random (randomRIO)
import Tools.Constants
import Tools.Error
import Tools.Event
import qualified Tools.EventTracking as ET
import qualified Tools.Fields as Fields
import Tools.Maps (LatLong (..))
import Tools.Metrics (HasBAPMetrics, incrementRideCreatedRequestCount)
import qualified Tools.Notifications as Notify
import qualified Tools.Payout as TP
import qualified Tools.SMS as Sms
import qualified Tools.Ticket as Ticket
import qualified Tools.Whatsapp as Whatsapp
import TransactionLogs.Types
import qualified UrlShortner.Common as UrlShortner

data BookingDetails = BookingDetails
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    driverName :: Text,
    driverImage :: Maybe Text,
    driverMobileNumber :: Text,
    driverAlternatePhoneNumber :: Maybe Text,
    driverMobileCountryCode :: Maybe Text,
    driverRating :: Maybe Centesimal,
    driverRegisteredAt :: Maybe UTCTime,
    vehicleNumber :: Text,
    vehicleColor :: Maybe Text,
    vehicleModel :: Text,
    -- | Actual variant of the assigned vehicle, as sent by the provider in fulfillment.vehicle.
    -- Nothing when the provider did not send it or it could not be parsed.
    assignedVehicleVariant :: Maybe DV.VehicleVariant,
    otp :: Text,
    isInitiatedByCronJob :: Bool,
    -- | Better-driver swap: the customer notification says "better driver found",
    -- not "driver assigned". False on every other path.
    isBetterDriverSwap :: Bool,
    isTierUpgrade :: Bool,
    assignedServiceTierName :: Maybe Text,
    betterDriverAbortRadiusMeters :: Maybe Meters,
    -- | Driver's per-person Twilio call identity (DRIVER_CALL_IDENTITY tag); Nothing for older BPPs.
    driverCallIdentity :: Maybe Text
  }

data RideAssignedReq = RideAssignedReq
  { bookingDetails :: BookingDetails,
    transactionId :: Text,
    bppUri :: Maybe BaseUrl,
    isDriverBirthDay :: Bool,
    vehicleAge :: Maybe Months,
    isFreeRide :: Bool,
    driverAccountId :: Maybe Payment.AccountId,
    previousRideEndPos :: Maybe LatLong,
    isAlreadyFav :: Bool,
    favCount :: Maybe Int,
    fareBreakups :: Maybe [DFareBreakup],
    mbUpdatedFare :: Maybe Price,
    driverTrackingUrl :: Maybe BaseUrl,
    isSafetyPlus :: Bool,
    isScheduledRideActivated :: Bool
  }

data OnlinePaymentParameters = OnlinePaymentParameters
  { paymentMethodId :: Payment.PaymentMethodId,
    customerPaymentId :: Payment.CustomerId,
    driverAccountId :: Payment.AccountId,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    email :: Maybe Text
  }

data ValidatedRideAssignedReq = ValidatedRideAssignedReq
  { bookingDetails :: BookingDetails,
    isDriverBirthDay :: Bool,
    isFreeRide :: Bool,
    vehicleAge :: Maybe Months,
    onlinePaymentParameters :: Maybe OnlinePaymentParameters,
    driverAccountId :: Maybe Payment.AccountId,
    previousRideEndPos :: Maybe LatLong,
    booking :: DRB.Booking,
    bppUri :: Maybe BaseUrl,
    fareBreakups :: Maybe [DFareBreakup],
    driverTrackingUrl :: Maybe BaseUrl,
    isAlreadyFav :: Bool,
    favCount :: Maybe Int,
    isSafetyPlus :: Bool,
    isSynchronousOnUpdateProcessing :: Bool,
    bppInvoiceProviderFields :: QRBE.BPPInvoiceProviderFields,
    -- | One-shot assignment (internal oneShotAssign API): the booking row was created
    -- directly in its final state (TRIP_ASSIGNED, bppBookingId set), so the two
    -- corresponding writes here must be skipped. False on every Beckn path.
    bookingPrePersisted :: Bool,
    -- | The BPP activated this scheduled ride (its ride is NEW), so it is no longer upcoming.
    isScheduledRideActivated :: Bool
  }
  deriving stock (Generic)

data RideStartedReq = RideStartedReq
  { bookingDetails :: BookingDetails,
    transactionId :: Text,
    tripStartLocation :: Maybe LatLong,
    endOtp_ :: Maybe Text,
    startOdometerReading :: Maybe Centesimal,
    rideStartTime :: Maybe UTCTime,
    driverArrivalTime :: Maybe UTCTime,
    estimatedEndTimeRangeStart :: Maybe UTCTime,
    estimatedEndTimeRangeEnd :: Maybe UTCTime
  }

data ValidatedRideStartedReq = ValidatedRideStartedReq
  { bookingDetails :: BookingDetails,
    tripStartLocation :: Maybe LatLong,
    endOtp_ :: Maybe Text,
    startOdometerReading :: Maybe Centesimal,
    rideStartTime :: Maybe UTCTime,
    driverArrivalTime :: Maybe UTCTime,
    ride :: DRide.Ride,
    booking :: DRB.Booking,
    estimatedEndTimeRange :: Maybe DRide.EstimatedEndTimeRange
  }

data RideCompletedReq = RideCompletedReq
  { bookingDetails :: BookingDetails,
    transactionId :: Text,
    fare :: Price,
    totalFare :: Price,
    fareBreakups :: [DFareBreakup],
    chargeableDistance :: Maybe HighPrecMeters,
    traveledDistance :: Maybe HighPrecMeters,
    tollConfidence :: Maybe Confidence,
    paymentUrl :: Maybe Text,
    tripEndLocation :: Maybe LatLong,
    endOdometerReading :: Maybe Centesimal,
    rideEndTime :: Maybe UTCTime,
    paymentStatus :: Maybe DRB.PaymentStatus,
    isValidRide :: Maybe Bool,
    commission :: Maybe HighPrecMoney,
    paymentCharge :: Maybe HighPrecMoney,
    paymentChargeBearer :: Maybe Text
  }

data ValidatedRideCompletedReq = ValidatedRideCompletedReq
  { bookingDetails :: BookingDetails,
    fare :: Price,
    totalFare :: Price,
    fareBreakups :: [DFareBreakup],
    chargeableDistance :: Maybe HighPrecMeters,
    traveledDistance :: Maybe HighPrecMeters,
    tollConfidence :: Maybe Confidence,
    paymentUrl :: Maybe Text,
    tripEndLocation :: Maybe LatLong,
    endOdometerReading :: Maybe Centesimal,
    rideEndTime :: Maybe UTCTime,
    booking :: DRB.Booking,
    ride :: DRide.Ride,
    person :: DPerson.Person,
    paymentStatus :: Maybe DRB.PaymentStatus,
    isValidRide :: Maybe Bool,
    commission :: Maybe HighPrecMoney,
    paymentCharge :: Maybe HighPrecMoney,
    paymentChargeBearer :: Maybe Text
  }

data ValidatedFarePaidReq = ValidatedFarePaidReq
  { booking :: DRB.Booking,
    paymentStatus :: DRB.PaymentStatus
  }

data BookingCancelledReq = BookingCancelledReq
  { bookingDetails :: Maybe BookingDetails,
    bppBookingId :: Id DRB.BPPBooking,
    cancellationSource :: DBCR.CancellationSource,
    transactionId :: Text
  }

data ValidatedBookingCancelledReq = ValidatedBookingCancelledReq
  { bookingDetails :: Maybe BookingDetails,
    bppBookingId :: Id DRB.BPPBooking,
    cancellationSource :: DBCR.CancellationSource,
    transactionId :: Text,
    booking :: DRB.Booking,
    mbRide :: Maybe DRide.Ride
  }

data BookingReallocationReq = BookingReallocationReq ----need to use in future
  { bookingDetails :: BookingDetails,
    reallocationSource :: DBCR.CancellationSource,
    transactionId :: Text
  }

data ValidatedBookingReallocationReq = ValidatedBookingReallocationReq ----need to use in future
  { bookingDetails :: BookingDetails,
    reallocationSource :: DBCR.CancellationSource,
    booking :: DRB.Booking,
    ride :: DRide.Ride
  }

data DriverArrivedReq = DriverArrivedReq
  { bookingDetails :: BookingDetails,
    arrivalTime :: Maybe UTCTime,
    transactionId :: Text
  }

data ValidatedDriverArrivedReq = ValidatedDriverArrivedReq
  { bookingDetails :: BookingDetails,
    arrivalTime :: Maybe UTCTime,
    ride :: DRide.Ride,
    booking :: DRB.Booking
  }

buildRide :: (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r, HasFlowEnv m r '["version" ::: DeploymentVersion], HasFlowEnv m r '["isMetroTestTransaction" ::: Bool], HasFlowEnv m r '["cloudType" ::: Maybe CloudType]) => ValidatedRideAssignedReq -> Maybe DMerchant.Merchant -> UTCTime -> DRide.RideStatus -> m DRide.Ride
buildRide req@ValidatedRideAssignedReq {..} mbMerchant now status = do
  let BookingDetails {..} = bookingDetails
  guid <- generateGUID
  shortId <- generateShortId
  deploymentVersion <- asks (.version)
  driverPhoneNumber <- mapM encrypt (Just bookingDetails.driverMobileNumber)
  driverAlternateNumber <- mapM encrypt bookingDetails.driverAlternatePhoneNumber
  let fromLocation = booking.fromLocation
      (toLocation, stops) = case booking.bookingDetails of
        DRB.OneWayDetails details -> (Just details.toLocation, DRB.ownStops booking.tripCategory details.stops)
        -- The drop must be written whenever stops are: stops are read back as every non-pickup
        -- mapping except the last, so without a drop the last stop would be taken as the drop.
        DRB.RentalDetails details -> (details.stopLocation, details.stops)
        -- EasyBooking is destination-less: no toLocation, no stops.
        DRB.EasyBookingDetails _ -> (Nothing, [])
        DRB.DriverOfferDetails details -> (Just details.toLocation, details.stops)
        DRB.OneWaySpecialZoneDetails details -> (Just details.toLocation, details.stops)
        DRB.InterCityDetails details -> (Just details.toLocation, [])
        DRB.AmbulanceDetails details -> (Just details.toLocation, [])
        DRB.DeliveryDetails details -> (Just details.toLocation, [])
        DRB.MeterRideDetails details -> (details.toLocation, [])
      allowedEditLocationAttempts = Just $ maybe 0 (.numOfAllowedEditPickupLocationAttemptsThreshold) mbMerchant
      allowedEditPickupLocationAttempts = Just $ maybe 0 (.numOfAllowedEditPickupLocationAttemptsThreshold) mbMerchant
      onlinePayment = SPayment.isOnlinePayment mbMerchant booking
  mfuPattern <- fromMaybeM (MerchantDoesNotExist ("BuildRide merchant:" <> booking.merchantId.getId)) (fmap DMerchant.mediaFileUrlPattern mbMerchant)
  let fileUrl =
        ( mfuPattern
            & Text.replace "<DOMAIN>" "driver/photo"
            & flip (Text.replace "<FILE_PATH>")
        )
          <$> bookingDetails.driverImage
  isMetroTestTransaction <- asks (.isMetroTestTransaction)
  cloudType <- asks (.cloudType)
  mbSafetySettings <- QSafetySettings.findByPersonId (cast booking.riderId)
  let isMeterRide = case booking.bookingDetails of
        DRB.MeterRideDetails _ -> True
        _ -> False
      enableOtpLessRide = Just $ isMeterRide || fromMaybe False (mbSafetySettings >>= (.enableOtpLessRide))
  return
    DRide.Ride
      { id = guid,
        -- Still written so pods on releases where driverMobileNumber is non-null can read the row.
        driverMobileNumber = Just bookingDetails.driverMobileNumber,
        bookingId = booking.id,
        shortId = ShortId $ DPayment.updateShortId Nothing isMetroTestTransaction shortId.getShortId,
        merchantId = Just booking.merchantId,
        merchantOperatingCityId = Just booking.merchantOperatingCityId,
        clientId = booking.clientId,
        trackingUrl = req.driverTrackingUrl,
        fare = Nothing,
        totalFare = Nothing,
        pickupSpeedInMPS = Nothing,
        chargeableDistance = Nothing,
        traveledDistance = Nothing,
        driverArrivalTime = Nothing,
        driverArrivalStatus = Nothing,
        -- Prefer the real variant of the assigned vehicle; fall back to the booked tier's default
        -- variant only when the provider did not send one (e.g. non value-add NPs).
        vehicleVariant = fromMaybe (DV.castServiceTierToVariant booking.vehicleServiceTierType) bookingDetails.assignedVehicleVariant,
        vehicleServiceTierType = Just booking.vehicleServiceTierType,
        createdAt = now,
        updatedAt = now,
        rideStartTime = Nothing,
        rideEndTime = Nothing,
        rideRating = Nothing,
        safetyCheckStatus = Nothing,
        isFreeRide = Just isFreeRide,
        endOtp = Nothing,
        isPetRide = booking.isPetRide,
        startOdometerReading = Nothing,
        endOdometerReading = Nothing,
        clientBundleVersion = booking.clientBundleVersion,
        clientSdkVersion = booking.clientSdkVersion,
        clientDevice = booking.clientDevice,
        clientConfigVersion = booking.clientConfigVersion,
        backendConfigVersion = booking.backendConfigVersion,
        backendAppVersion = Just deploymentVersion.getDeploymentVersion,
        driversPreviousRideDropLoc = previousRideEndPos,
        showDriversPreviousRideDropLoc = isJust previousRideEndPos,
        feedbackSkipped = False,
        tollConfidence = Nothing,
        distanceUnit = booking.distanceUnit,
        driverAccountId = req.driverAccountId,
        paymentStatus = DRide.NotInitiated,
        refundRequestStatus = Nothing,
        vehicleAge = req.vehicleAge,
        cancellationFeeIfCancelled = Nothing,
        cancellationFeeImmediateCapture = Nothing,
        cancellationFeeStatus = Nothing,
        isAlreadyFav = Just isAlreadyFav,
        safetyJourneyStatus = Nothing,
        driverImage = fileUrl,
        destinationReachedAt = Nothing,
        returnOtp = Nothing,
        returnStartedAt = Nothing,
        estimatedEndTimeRange = Nothing,
        tipAmount = Nothing,
        hasStops = booking.hasStops,
        billingCategory = booking.billingCategory,
        wasRideSafe = Nothing,
        pickupRouteCallCount = Just 0,
        talkedWithDriver = Nothing,
        isSafetyPlus = isSafetyPlus,
        offersFraudCheckFailureReason = Nothing,
        isInsured = booking.isInsured,
        insuredAmount = booking.insuredAmount,
        cancellationChargesOnCancel = Nothing,
        cancellationPaymentCharge = Nothing,
        cancellationPaymentChargeTaxBreakup = Nothing,
        pickupEtaLogicVersion = Nothing,
        -- Commission is provider-side data, calculated on BPP. On BAP side, it remains Nothing.
        -- If commission is needed on BAP, it should be calculated here or received from BPP.
        commission = booking.commission,
        paymentCharge = booking.paymentCharge,
        paymentChargeBearer = booking.paymentChargeBearer,
        cloudType = cloudType,
        sosId = Nothing,
        isTierUpgrade = Just isTierUpgrade,
        assignedServiceTierName = assignedServiceTierName,
        rideTags = Nothing,
        -- Collect-payment snapshot: set only by RIDE_FARE_UPDATED during the ride.
        collectedFare = Nothing,
        collectedFareAt = Nothing,
        collectedFareTollPendingConfirmation = Nothing,
        collectedFareDiscount = Nothing,
        ..
      }

rideAssignedReqHandler ::
  ( HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl, "nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig, "version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "storeRidesTimeLimit" r Int,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    SchedulerFlow r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasBAPMetrics m r,
    EventStreamFlow m r,
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasKafkaProducer r,
    HasFlowEnv m r '["isMetroTestTransaction" ::: Bool],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "blackListedJobs" r [Text],
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r
  ) =>
  ValidatedRideAssignedReq ->
  m ()
rideAssignedReqHandler req = do
  let BookingDetails {..} = req.bookingDetails
  unless req.bookingPrePersisted $
    void $ QRBE.updateBPPBookingIdAndProviderUrl req.booking.id bppBookingId req.bppUri req.bppInvoiceProviderFields
  let bppInfo = req.bppInvoiceProviderFields
      booking =
        req.booking
          { DRB.bppBookingId = Just bppBookingId,
            DRB.providerUrl = fromMaybe req.booking.providerUrl req.bppUri,
            DRB.issuedById = bppInfo.issuedById <|> req.booking.issuedById,
            DRB.issuedByName = bppInfo.issuedByName <|> req.booking.issuedByName,
            DRB.issuedByAddress = bppInfo.issuedByAddress <|> req.booking.issuedByAddress,
            DRB.supplierName = bppInfo.supplierName <|> req.booking.supplierName,
            DRB.supplierAddress = bppInfo.supplierAddress <|> req.booking.supplierAddress,
            DRB.supplierGSTIN = bppInfo.supplierGSTIN <|> req.booking.supplierGSTIN,
            DRB.supplierTaxNo = bppInfo.supplierTaxNo <|> req.booking.supplierTaxNo,
            DRB.supplierId = bppInfo.supplierId <|> req.booking.supplierId,
            DRB.issuedByGstin = bppInfo.issuedByGstin <|> req.booking.issuedByGstin,
            DRB.issuedByTaxNo = bppInfo.issuedByTaxNo <|> req.booking.issuedByTaxNo,
            DRB.issuedByLogoUrl = bppInfo.issuedByLogoUrl <|> req.booking.issuedByLogoUrl
          }
  mbMerchant <- CQM.findById booking.merchantId
  now <- getCurrentTime
  let rideStatus = case mbMerchant of
        _ | req.isScheduledRideActivated -> DRide.NEW
        Just merchant | (maybe True not booking.isMultimodalSearch) && diffUTCTime booking.startTime now > merchant.scheduleRideBufferTime -> DRide.UPCOMING
        _ -> DRide.NEW
  -- this booking's ride on the BPP ride: a shared-route run's seats all share the BPP ride, each with a ride of its own.
  -- A run's assignment reaches every seat once per callback, and the driver platform can send two at once (scheduled,
  -- then activated): a seat's ride is looked up and made under a lock of the seat's own on the BPP ride, so the second
  -- finds the first's ride and updates it instead of making another. A plain booking is handled as it always was.
  withSeatRideLock booking bppRideId $ do
    mbRide <- listToMaybe . filter ((== bppRideId) . (.bppRideId)) <$> QRide.findAllByRBId booking.id
    case mbRide of
      Just ride -> do
        QERIDE.updateStatus ride.id rideStatus
        QERIDE.updateIsSafetyPlus ride.id req.isSafetyPlus
        -- a real driver is assigned: close any silent reallocation window for this rider
        SilentRealloc.clearSilentReallocation booking.riderId
        unless isInitiatedByCronJob $ do
          Notify.notifyOnRideAssigned booking ride
          when req.isDriverBirthDay $
            Notify.notifyDriverBirthDay booking.riderId booking.tripCategory driverName
        withLongRetry $ CallBPP.callTrack booking ride
      Nothing -> assignRideUpdate (req & field' @"booking" .~ booking) mbMerchant rideStatus now
  where
    withSeatRideLock booking bppRideId' action
      | Trip.hasSharedRouteTrip booking.tripCategory = Redis.withWaitAndLockRedis (seatRideLockKey booking.id bppRideId') 60 50000 action
      | otherwise = action
    notifyRideRelatedNotificationOnEvent booking ride now timeDiffEvent = do
      rideRelatedNotificationConfigList <- getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, timeDiffEvent = Just timeDiffEvent}) Nothing
      forM_ rideRelatedNotificationConfigList (SN.pushReminderUpdatesInScheduler booking ride now)
    assignRideUpdate ::
      ( HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl, "nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig, "version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType],
        HasFlowEnv m r '["maxNotificationShards" ::: Int],
        HasField "storeRidesTimeLimit" r Int,
        CacheFlow m r,
        EsqDBFlow m r,
        Finance.HasActorInfo m r,
        EncFlow m r,
        EsqDBReplicaFlow m r,
        HasLongDurationRetryCfg r c,
        HasShortDurationRetryCfg r c,
        HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
        SchedulerFlow r,
        HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
        HasBAPMetrics m r,
        EventStreamFlow m r,
        HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
        HasKafkaProducer r,
        HasFlowEnv m r '["isMetroTestTransaction" ::: Bool],
        HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
        HasField "blackListedJobs" r [Text],
        FinanceBeamFlow.BeamFlow m r
      ) =>
      ValidatedRideAssignedReq ->
      Maybe DMerchant.Merchant ->
      DRide.RideStatus ->
      UTCTime ->
      m ()
    assignRideUpdate req'@ValidatedRideAssignedReq {..} mbMerchant rideStatus now = do
      let BookingDetails {..} = req'.bookingDetails
      ride <- buildRide req' mbMerchant now rideStatus
      -- One-shot runs this handler synchronously inside the BPP's callback — the BPP
      -- holds the connection (and its retry timer) until we answer, so every inline
      -- second here back-pressures the whole assignment path. Post-ride side effects
      -- therefore run forked for one-shot, each isolated with its own catch + log:
      -- a failure loses only that side effect, mirroring the handler's existing
      -- late-failure tolerance (ride exists => assignment stands). Beckn flows keep
      -- them inline: there a failure NACKs and the BPP's on_update retry replays them.
      let deferPostAssignmentWork name action =
            if req'.bookingPrePersisted
              then fork name $ do
                result <- withTryCatch name action
                case result of
                  Left err -> logError $ "one-shot post-assignment step '" <> name <> "' failed for ride " <> ride.id.getId <> ": " <> show err
                  Right _ -> pure ()
              else action
      let bookingPaymentChargeAmount = SPayment.paymentChargeForAppFee booking.paymentCharge booking.paymentChargeBearer
          applicationFeeAmount = fromMaybe 0 booking.commission + bookingPaymentChargeAmount
      -- An OfferEntity row only exists when an offer was applied at confirm, which is
      -- exactly when selectedOfferId is set — skip the lookup otherwise (always for
      -- one-shot, which carries no BAP-side offer).
      mbBookingOfferEntity <-
        if isNothing booking.selectedOfferId
          then pure Nothing
          else QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING
      let bookingDiscountAmount = maybe 0 (.discountAmount) mbBookingOfferEntity
          -- What Stripe must take off is larger than the offer's face value:
          -- discounting the fare also removes the payment charge that sat on it.
          -- amountSaved carries that combined reduction (payoutAmount is a separate
          -- payout, not a discount). The face value still drives the fare maths
          -- below, so the two must not be conflated.
          bookingCaptureDiscount = maybe bookingDiscountAmount (\e -> max 0 (e.amountSaved - e.payoutAmount)) mbBookingOfferEntity
          bookingPayoutAmount = maybe 0 (.payoutAmount) mbBookingOfferEntity
      -- Create payment intent for online payments, capture orderId for invoice creation
      _mbPaymentIntentResp <- case req'.onlinePaymentParameters of
        Just OnlinePaymentParameters {driverAccountId = onlineDriverAccountId, ..} -> do
          let createPaymentIntentServiceReq =
                DPayment.CreatePaymentIntentServiceReq
                  { amount = booking.estimatedFare.amount,
                    discountAmount = bookingCaptureDiscount,
                    offerId = Id <$> booking.selectedOfferId,
                    applicationFeeAmount,
                    currency = booking.estimatedFare.currency,
                    customer = customerPaymentId,
                    paymentMethod = paymentMethodId,
                    receiptEmail = email,
                    driverAccountId = onlineDriverAccountId
                  }
          -- Lookup existing order for retry handling via Redis-stored ledger entry IDs
          mbExistingOrderId <- SPayment.getOrderIdForRide ride.id
          estimatedBreakups <- traverse (buildFareBreakupV2 booking.id.getId DFareBreakup.BOOKING) (fromMaybe [] req'.fareBreakups)
          -- Online Ride Assigned branch (inside Just OnlinePaymentParameters case) → isOnline=True.
          -- Same recipient/supplier resolution the ride-end paths do. Without it this ctx
          -- carries the buildRiderFinanceCtx defaults (issuedToName = Nothing), and since a
          -- re-price here voids the ride-end invoice and writes a fresh one, the invoice the
          -- PDF actually renders ends up with no recipient and no supplier.
          riderPerson <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
          let assignedRiderName = riderPerson.firstName
              ledgerCtx =
                RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
                  (RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId merchantOperatingCityId.getId booking.estimatedFare.currency True booking.riderId.getId ride.id.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]))
                    { issuedToName = assignedRiderName
                    }
          let ledgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType booking.estimatedFare.amount estimatedBreakups bookingDiscountAmount (SOffer.offerEntityIncludedCharges mbBookingOfferEntity) bookingPayoutAmount applicationFeeAmount ledgerCtx
          logDebug $ "makePaymentIntent (ride-assigned): breakups=" <> show estimatedBreakups <> " discount=" <> show bookingDiscountAmount <> " payout=" <> show bookingPayoutAmount <> " platformFee=" <> show applicationFeeAmount <> " -> ledgerInfo=" <> show ledgerInfo
          -- Wrap makePaymentIntent in retry, capture result for orderId
          mbPaymentResp <-
            handle (\e -> SPayment.paymentErrorHandler booking e >> throwError (InvalidRequest "Payment failed, booking cancelled")) $
              withShortRetry $
                SPayment.makePaymentIntent booking.merchantId merchantOperatingCityId booking.paymentMode booking.riderId (Just ride.id) mbExistingOrderId DOrder.RideHailing createPaymentIntentServiceReq (Just ledgerInfo) False
          -- Check if PI is in a capturable state — only STARTED (requires_capture) and CHARGED (already captured) are valid
          whenJust mbPaymentResp $ \paymentResp -> do
            mbOrder <- QPaymentOrder.findById paymentResp.orderId
            whenJust mbOrder $ \order ->
              when (order.status `notElem` [Payment.STARTED, Payment.CHARGED]) $ do
                let reason = case order.status of
                      Payment.PENDING_VBV -> "Your card requires additional authentication. Please use a different payment method."
                      Payment.CANCELLED -> "Payment was cancelled. Please try again."
                      Payment.AUTHENTICATION_FAILED -> "Card authentication failed. Please use a different payment method."
                      Payment.AUTHORIZATION_FAILED -> "Card authorization failed. Please use a different payment method."
                      Payment.JUSPAY_DECLINED -> "Payment was declined. Please use a different payment method."
                      _ -> "Payment could not be processed. Please try again with a different payment method."
                logError $ "Payment intent in non-capturable status " <> show order.status <> ", cancelling ride. PI: " <> paymentResp.paymentIntentId
                handle (\(e :: SomeException) -> logError $ "cancelPaymentIntent failed for ride: " <> ride.id.getId <> ", booking: " <> booking.id.getId <> ", error: " <> show e) $
                  SPayment.cancelPaymentIntent booking.merchantId merchantOperatingCityId booking.paymentMode ride.id
                let paymentError = toException (Payment.CardError (Payment.StripeErrorInfo {errorCode = Just (show order.status), errorMessage = Just reason}))
                SPayment.paymentErrorHandler booking paymentError
                throwError $ InvalidRequest "Payment non-capturable, booking cancelled"
          pure mbPaymentResp
        Nothing -> do
          let pickupAddress = listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]
          -- Deferred: ~15 serial ledger/invoice DB ops; its failure was already
          -- swallowed inline (logged, assignment proceeds), so forking loses nothing.
          deferPostAssignmentWork "assign:cashRideLedger" $ do
            cashRiderPerson <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
            let ledgerCtx =
                  RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
                    (RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId booking.estimatedFare.currency False booking.riderId.getId ride.id.getId Nothing Nothing pickupAddress)
                      { issuedToName = cashRiderPerson.firstName
                      }
            estimatedBreakups <- traverse (buildFareBreakupV2 booking.id.getId DFareBreakup.BOOKING) (fromMaybe [] req'.fareBreakups)
            let ledgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType booking.estimatedFare.amount estimatedBreakups bookingDiscountAmount (SOffer.offerEntityIncludedCharges mbBookingOfferEntity) bookingPayoutAmount applicationFeeAmount ledgerCtx
            result <- RidePaymentFinance.createRidePaymentLedger ledgerCtx ledgerInfo.taxRegime ledgerInfo.gstRates ledgerInfo.rideFare ledgerInfo.gstAmount ledgerInfo.tollFare ledgerInfo.tollVatAmount ledgerInfo.parkingCharge ledgerInfo.parkingChargeVat (ledgerInfo.airportEntryFee, ledgerInfo.airportEntryFeeTax) ledgerInfo.platformFee ledgerInfo.offerDiscountAmount ledgerInfo.offerChargesDiscount ledgerInfo.cashbackPayoutAmount (ledgerInfo.paymentCharge, ledgerInfo.paymentChargeVat) (ledgerInfo.cancellationCharge, ledgerInfo.cancellationTax)
            case result of
              Right _ -> logInfo $ "Cash ride assigned: created PENDING BAP ledger + invoice for ride: " <> ride.id.getId
              Left err -> logError $ "Cash ride ledger create failed at assign: " <> show err
          pure Nothing
      triggerRideCreatedEvent RideEventData {ride = ride, personId = booking.riderId, merchantId = booking.merchantId}
      fork "event_tracking: driver_assigned" $
        ET.trackEvent booking.merchantId booking.merchantOperatingCityId (ET.DriverAssigned (getId booking.riderId))
      let category = case booking.specialLocationTag of
            Just _ -> "specialLocation"
            Nothing -> "normal"
      incrementRideCreatedRequestCount booking.merchantId.getId booking.merchantOperatingCityId.getId category
      -- A pre-persisted booking (one-shot assign) is born TRIP_ASSIGNED, so it never
      -- goes through QRB.updateStatus — the only writer of the ACBL active-booking
      -- cache that getBookingList serves active rides from. Register it directly.
      if req'.bookingPrePersisted
        then QRB.addActiveBookingAvailableInCache booking.riderId booking.id
        else QRB.updateStatus booking.riderId booking.id DRB.TRIP_ASSIGNED
      -- "find a better driver" rollout gate: rolled once per booking at assignment time and
      -- never re-rolled (Domain.Action.UI.BetterDriverSearch enforces the persisted value).
      -- Gated on the city switch too, not just the probability: this value is what the app
      -- shows the button from, so marking a booking eligible in a disabled city would show a
      -- button whose trigger always errors. Same for the minimum trip distance: the Find API
      -- rejects shorter trips, so they are never marked eligible.
      -- A swap does NOT re-roll - one search per original booking, so a rider cannot chain
      -- swaps and cancel a driver on each hop. To allow repeats later, drop this branch.
      -- A scheduled booking is never eligible: its driver is not on the way at assignment time.
      eligibleForBetterDriverSearch <-
        if isBetterDriverSwap || booking.isScheduled
          then pure False
          else do
            riderConfigForBetterDriverSearch <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
            let mbEnabledProbability = case riderConfigForBetterDriverSearch of
                  Just riderConfig'
                    | riderConfig'.betterDriverSearchEnabled == Just True,
                      fromMaybe 0 (distanceToMeters <$> booking.estimatedDistance) >= fromMaybe 0 riderConfig'.minTripDistanceForBetterDriverSearch ->
                      riderConfig'.betterDriverSearchEligibilityProbability
                  _ -> Nothing
            case mbEnabledProbability of
              Nothing -> pure False
              Just probability -> do
                draw <- randomRIO (0 :: Double, 1)
                pure (draw < probability)
      QRBE.updateEligibleForBetterDriverSearch booking.id eligibleForBetterDriverSearch now
      whenJust betterDriverAbortRadiusMeters $ \radius -> QRBE.updateBetterDriverAbortRadiusMeters booking.id radius.getMeters
      QRide.createRide ride
      QPFS.clearCache booking.riderId
      fork "Increment assigned count for customer cancellation rate" $ do
        windowSize <- CCR.getWindowSize booking.merchantOperatingCityId
        void $ CCR.incrementAssignedCount booking.riderId windowSize
      unless isInitiatedByCronJob $
        -- Deferred: the FCM POST is forked deep inside, but its prelude is ~6-8 blocking
        -- config/DB reads plus a possible synchronous APNS call. Best-effort already:
        -- the app also learns of the assignment by polling the TRIP_ASSIGNED booking.
        deferPostAssignmentWork "assign:customerNotify" $ do
          if isBetterDriverSwap
            then Notify.notifyOnBetterDriverAssigned booking ride
            else
              if rideStatus == DRide.UPCOMING
                then Notify.notifyOnScheduledRideAccepted booking ride
                else Notify.notifyOnRideAssigned booking ride
          when req'.isDriverBirthDay $ do
            Notify.notifyDriverBirthDay booking.riderId booking.tripCategory driverName
      -- One-shot already carries the BPP tracking URL in its payload (set on the ride at
      -- build), and for a value-add NP the track/on_track round trip's only effect is
      -- copying that same URL — so skip the call. Beckn flows (driverTrackingUrl from an
      -- optional tag, non-VANP live-location caching) keep the existing behavior.
      unless (req'.bookingPrePersisted && isJust req'.driverTrackingUrl) $
        withLongRetry $ CallBPP.callTrack booking ride

      -- Deferred independently so one event's scheduling failure can't lose the other.
      deferPostAssignmentWork "assign:rideAssignedReminders" $
        notifyRideRelatedNotificationOnEvent booking ride now DRN.RIDE_ASSIGNED
      deferPostAssignmentWork "assign:pickupTimeReminders" $
        notifyRideRelatedNotificationOnEvent booking ride now DRN.PICKUP_TIME

      -- RiderConfig is only consumed by the two conditional branches below, so it is
      -- fetched inside them instead of unconditionally on the handler's hot path.
      when (booking.isDashboardRequest == Just True) $ do
        riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
        when (riderConfig.autoSendBookingDetailsViaWhatsapp == Just True) $ do
          fork "Sending Dashboard Ride Flow Booking Details" $ do
            sendRideBookingDetailsViaWhatsapp booking.riderId ride booking riderConfig

      -- Notify sender of delivery booking
      when (booking.tripCategory == Just (Trip.Delivery Trip.OneWayOnDemandDynamicOffer)) $ do
        fork "Sending Delivery Details SMS to Sender And Receiver" $ do
          riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
          mbExoPhone <- getOneConfig (ExophoneDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, phoneNumber = Just booking.primaryExophone, callService = Nothing}) (Just (maybeToList <$> CQExophone.findByPrimaryPhone booking.merchantOperatingCityId booking.primaryExophone))
          senderParty <- QBPL.findOneActiveByBookingIdAndTripParty booking.id (Trip.DeliveryParty Trip.Sender) >>= fromMaybeM (InternalError $ "Sender booking party not found for " <> booking.id.getId)
          receiverParty <- QBPL.findOneActiveByBookingIdAndTripParty booking.id (Trip.DeliveryParty Trip.Receiver) >>= fromMaybeM (InternalError $ "Receiver booking party not found for " <> booking.id.getId)
          senderPerson <- QP.findById senderParty.partyId >>= fromMaybeM (PersonDoesNotExist senderParty.partyId.getId)
          receiverPerson <- QP.findById receiverParty.partyId >>= fromMaybeM (PersonDoesNotExist receiverParty.partyId.getId)
          encSenderMobileNumber <- senderPerson.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber")
          encReceiverMobileNumber <- receiverPerson.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber")
          let exophoneNumber =
                maybe booking.primaryExophone (\exophone -> if not exophone.isPrimaryDown then exophone.primaryPhone else exophone.backupPhone) mbExoPhone
          let trackLink = Notify.buildTrackingUrl ride.id [("vp", "delivery")] riderConfig.trackingShortUrlPattern
          let senderSmsReq =
                MessageBuilder.BuildDeliveryMessageReq
                  { MessageBuilder.driverName = ride.driverName,
                    MessageBuilder.driverNumber = exophoneNumber,
                    MessageBuilder.appUrl = riderConfig.appUrl,
                    MessageBuilder.senderName = senderParty.partyName,
                    MessageBuilder.receiverName = receiverParty.partyName,
                    MessageBuilder.trackingUrl = Just trackLink,
                    MessageBuilder.otp = if fromMaybe False ride.enableOtpLessRide then "" else ride.otp,
                    MessageBuilder.hasEnded = False,
                    MessageBuilder.pickedUp = False,
                    MessageBuilder.deliveryMessageType = MessageBuilder.SenderReq
                  }
              receiverSmsReq = senderSmsReq {MessageBuilder.deliveryMessageType = MessageBuilder.ReceiverReq}
          sbuildSmsReq <- MessageBuilder.buildDeliveryDetailsMessage booking.merchantOperatingCityId senderPerson.language senderSmsReq
          rbuildSmsReq <- MessageBuilder.buildDeliveryDetailsMessage booking.merchantOperatingCityId receiverPerson.language receiverSmsReq
          senderMobileNumber <- decrypt encSenderMobileNumber
          receiverMobileNumber <- decrypt encReceiverMobileNumber
          let sphoneNumber = (fromMaybe "+91" senderPerson.mobileCountryCode) <> senderMobileNumber
              rphoneNumber = (fromMaybe "+91" receiverPerson.mobileCountryCode) <> receiverMobileNumber
          Sms.sendSMS booking.merchantId booking.merchantOperatingCityId (sbuildSmsReq sphoneNumber) >>= Sms.checkSmsResult
          Sms.sendSMS booking.merchantId booking.merchantOperatingCityId (rbuildSmsReq rphoneNumber) >>= Sms.checkSmsResult

rideStartedReqHandler ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasBAPMetrics m r,
    EventStreamFlow m r,
    HasField "hotSpotExpiry" r Seconds,
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasField "blackListedJobs" r [Text]
  ) =>
  ValidatedRideStartedReq ->
  m ()
rideStartedReqHandler ValidatedRideStartedReq {..} = do
  let BookingDetails {..} = bookingDetails
  fork "ride start geohash frequencyUpdater" $ do
    case tripStartLocation of
      Just location -> frequencyUpdator booking.merchantId location Nothing TripStart Nothing
      Nothing -> return ()
  let updRideForStartReq =
        ride{DRide.status = DRide.INPROGRESS,
             DRide.rideStartTime,
             DRide.rideEndTime = Nothing,
             DRide.endOtp = endOtp_,
             DRide.driverArrivalTime,
             DRide.startOdometerReading,
             DRide.estimatedEndTimeRange
            }
  triggerRideStartedEvent RideEventData {ride = updRideForStartReq, personId = booking.riderId, merchantId = booking.merchantId}
  _ <- QRide.updateMultiple updRideForStartReq.id updRideForStartReq
  QPFS.clearCache booking.riderId
  when (updRideForStartReq.isInsured) $ fork "create insurance" $ SI.createInsurance updRideForStartReq
  now <- getCurrentTime
  rideRelatedNotificationConfigList <- getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, timeDiffEvent = Just DRN.START_TIME}) Nothing
  forM_ rideRelatedNotificationConfigList (SN.pushReminderUpdatesInScheduler booking updRideForStartReq (fromMaybe now rideStartTime))
  person <- QP.findById booking.riderId >>= fromMaybeM (PersonDoesNotExist booking.riderId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
  fork "convert pending non-ride sos to ride sos on ride start" $ convertNonRideSosToRide person riderConfig
  unless isInitiatedByCronJob $ do
    fork "notify emergency contacts" $ Notify.notifyRideStartToEmergencyContacts booking ride
    Notify.notifyOnRideStarted booking ride
  case booking.bookingDetails of
    DRB.RentalDetails _ -> when (booking.isDashboardRequest == Just True) $ sendRideEndOTPMessage person
    DRB.InterCityDetails _ -> when (booking.isDashboardRequest == Just True) $ sendRideEndOTPMessage person
    DRB.DeliveryDetails _ -> do
      deliveryInitiatedAs <- fromMaybeM (InternalError "DeliveryInitiatedBy not found") booking.initiatedBy
      when (deliveryInitiatedAs /= Trip.DeliveryParty Trip.Receiver) $ sendDeliveryDetailsToReceiver riderConfig
    _ -> pure ()
  where
    sendDeliveryDetailsToReceiver riderConfig = fork "Sending Delivery Details SMS to Receiver" $ do
      mbExoPhone <- getOneConfig (ExophoneDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, phoneNumber = Just booking.primaryExophone, callService = Nothing}) (Just (maybeToList <$> CQExophone.findByPrimaryPhone booking.merchantOperatingCityId booking.primaryExophone))
      senderParty <- QBPL.findOneActiveByBookingIdAndTripParty booking.id (Trip.DeliveryParty Trip.Sender) >>= fromMaybeM (InternalError $ "Sender booking party not found for " <> booking.id.getId)
      receiverParty <- QBPL.findOneActiveByBookingIdAndTripParty booking.id (Trip.DeliveryParty Trip.Receiver) >>= fromMaybeM (InternalError $ "Receiver booking party not found for " <> booking.id.getId)
      receiverPerson <- QP.findById receiverParty.partyId >>= fromMaybeM (PersonDoesNotExist receiverParty.partyId.getId)
      receiverMobileNumber <- mapM decrypt receiverPerson.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
      let countryCode = fromMaybe "+91" receiverPerson.mobileCountryCode
      let phoneNumber = countryCode <> receiverMobileNumber
      endOtp <- fromMaybeM (InternalError "EndOtp not found to be send in sms for delivery receiver") endOtp_
      let trackLink = Notify.buildTrackingUrl ride.id [("vp", "delivery")] riderConfig.trackingShortUrlPattern
      let exophoneNumber =
            maybe booking.primaryExophone (\exophone -> if not exophone.isPrimaryDown then exophone.primaryPhone else exophone.backupPhone) mbExoPhone
      let receiverSmsReq =
            MessageBuilder.BuildDeliveryMessageReq
              { MessageBuilder.driverName = ride.driverName,
                MessageBuilder.driverNumber = exophoneNumber,
                MessageBuilder.trackingUrl = Just trackLink,
                MessageBuilder.appUrl = riderConfig.appUrl,
                MessageBuilder.senderName = senderParty.partyName,
                MessageBuilder.receiverName = receiverParty.partyName,
                MessageBuilder.otp = endOtp,
                MessageBuilder.hasEnded = False,
                MessageBuilder.pickedUp = True,
                MessageBuilder.deliveryMessageType = MessageBuilder.ReceiverReq
              }
      buildSmsReq <- MessageBuilder.buildDeliveryDetailsMessage booking.merchantOperatingCityId receiverPerson.language receiverSmsReq
      Sms.sendSMS booking.merchantId booking.merchantOperatingCityId (buildSmsReq phoneNumber) >>= Sms.checkSmsResult

    sendRideEndOTPMessage person = fork "sending ride end otp sms" $ do
      let merchantOperatingCityId = booking.merchantOperatingCityId
      merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
      if merchantConfig.enableDashboardSms
        then do
          case endOtp_ of
            Just endOtp' -> do
              mobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
              let countryCode = fromMaybe "+91" person.mobileCountryCode
              let phoneNumber = countryCode <> mobileNumber
              buildSmsReq <-
                MessageBuilder.buildSendRideEndOTPMessage merchantOperatingCityId person.language $
                  MessageBuilder.BuildSendRideEndOTPMessageReq
                    { otp = show endOtp'
                    }
              Sms.sendSMS booking.merchantId merchantOperatingCityId (buildSmsReq phoneNumber) >>= Sms.checkSmsResult
            _ -> pure ()
        else do
          logInfo "Merchant not configured to send dashboard sms"
          pure ()

    convertNonRideSosToRide person riderConfig = do
      mbNonRideSos <- SafetyQSos.findPendingNonRideSosByPersonId (cast booking.riderId) SafetyDSos.Pending (Just SafetyDSos.NonRide)
      whenJust mbNonRideSos $ \sos ->
        case sos.sosState of
          Just SafetyDSos.SosActive -> do
            SafetySos.updateSosFromNonRideToRide sos (cast ride.id)
            QRide.updateSosId (Just $ cast sos.id) ride.id
            when riderConfig.enableSupportForSafety $ do
              phoneNumber <- mapM decrypt person.mobileNumber
              rideInfo <- SIVR.buildRideInfo ride person phoneNumber
              case sos.ticketId of
                Just existingTicketId ->
                  void $
                    withTryCatch "updateTicket:autoConvertSos" $
                      Ticket.updateSosTicket person.merchantId person.merchantOperatingCityId sos.id.getId TIT.UpdateTicketReq {comment = "SOS converted from non-ride to ride", ticketId = existingTicketId, status = TIT.Pending, rideDescription = Just rideInfo, issueDetails = Nothing, requesterId = sos.requesterId, ticketContext = Just TIT.SOSAlert, name = Nothing, phoneNo = Nothing, xyneChannelId = Nothing, xyneExternalId = Nothing}
                Nothing -> do
                  let trackLink = case riderConfig.sosTrackingLink of
                        Just sosLink -> Text.replace "{#vp#}" "sosTracking" sosLink <> sos.id.getId
                        Nothing -> Text.replace "{#vp#}" "shareRide" riderConfig.trackingShortUrlPattern <> ride.id.getId
                      kaptureQueue = fromMaybe riderConfig.kaptureConfig.queue riderConfig.kaptureConfig.sosQueue
                  ticketResponse <-
                    withTryCatch "createTicket:autoConvertSos" $
                      Ticket.createSosTicket person.merchantId person.merchantOperatingCityId sos.id.getId $
                        SIVR.mkTicket person phoneNumber [trackLink] (Just rideInfo) SafetyDSos.SafetyFlow riderConfig.kaptureConfig.disposition kaptureQueue
                  whenJust (either (const Nothing) (Just . (.ticketId)) ticketResponse) $ \newTicketId ->
                    void $ SafetySos.updateSosTicketId sos (Just newTicketId)
          Just SafetyDSos.LiveTracking -> do
            SafetyQSos.updateStatus SafetyDSos.Resolved sos.id
            SafetyCQSos.clearAllCacheKeys sos
          Nothing -> pure ()

data RideEndOffersKafkaData = RideEndOffersKafkaData
  { rideId :: Id DRide.Ride,
    personId :: Id DPerson.Person,
    tags :: [LYT.TagNameValueExpiry],
    createdAt :: UTCTime
  }
  deriving (Generic, Show, ToJSON)

rideCompletedReqHandler ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    ClickhouseFlow m r,
    MonadMask m,
    SchedulerFlow r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance),
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasBAPMetrics m r,
    EventStreamFlow m r,
    HasField "hotSpotExpiry" r Seconds,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text],
    FinanceBeamFlow.BeamFlow m r
  ) =>
  ValidatedRideCompletedReq ->
  m ()
rideCompletedReqHandler ValidatedRideCompletedReq {..} = RideCompletionTracker.trackRideCompletion bookingDetails.isInitiatedByCronJob booking ride $ \RideCompletionTracker.CompletionTracker {..} -> do
  let BookingDetails {..} = bookingDetails
  fork "ride end geohash frequencyUpdater" $ do
    case tripEndLocation of
      Just location -> frequencyUpdator booking.merchantId location Nothing TripEnd Nothing
      Nothing -> return ()
  fork "updating total rides count" $ SMC.updateTotalRidesCounters person isValidRide
  atStep "ride_counters"
  merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
  SMC.updateTotalRidesInWindowCounters booking.riderId merchantConfigs
  atStep "previous_ride_drop"
  mbDriverPhoneNumber <- mapM decrypt ride.driverPhoneNumber
  let driverPhoneNumber = fromMaybe driverMobileNumber mbDriverPhoneNumber
  mbAdvRide <- QRide.findLatestByDriverPhoneNumber driverPhoneNumber
  mbMerchant <- CQM.findById booking.merchantId
  whenJust mbAdvRide $ do \advRide -> when (advRide.id /= ride.id) $ QRide.updateshowDriversPreviousRideDropLoc False advRide.id
  let distanceUnit = ride.distanceUnit
  breakups <- traverse (buildFareBreakup ride.id) fareBreakups
  -- Offer is applied against the discount-applicable ride fare inclusive of
  -- its VAT (same basis as /getOfferDiscount and the quote-list offer
  -- basket). Fall back to the aggregate totalFare when the BPP didn't emit
  -- the ten-tag summary.
  let (fareCtx, discountApplicableFareAmountTaxIncl) = SOffer.offerFareCtx booking.fareSettlementType totalFare.amount breakups
      offerBasePrice = mkPrice (Just totalFare.currency) discountApplicableFareAmountTaxIncl
  -- A tip added while the ride was running is not part of the fare (it never enters the BPP's
  -- fare params, so it carries no commission or tax) but it is part of what the rider owes.
  -- `fare` stays the fare the policy computed; `totalFare` is what is actually collected.
  let totalFareWithTip = mkPrice (Just totalFare.currency) (totalFare.amount + maybe 0 (.amount) ride.tipAmount)
  let rideCommission = maybe booking.commission Just commission
      ridePaymentCharge = maybe booking.paymentCharge Just paymentCharge
      ridePaymentChargeBearer = maybe booking.paymentChargeBearer Just paymentChargeBearer
      updRide =
        ride{DRide.status = DRide.COMPLETED,
             DRide.fare = Just fare,
             DRide.totalFare = Just totalFareWithTip,
             DRide.chargeableDistance = convertHighPrecMetersToDistance distanceUnit <$> chargeableDistance,
             DRide.traveledDistance = convertHighPrecMetersToDistance distanceUnit <$> traveledDistance,
             DRide.tollConfidence,
             DRide.rideEndTime,
             DRide.paymentStatus = if SPayment.isOnlinePayment mbMerchant booking then DRide.NotInitiated else DRide.Completed,
             DRide.endOdometerReading,
             DRide.rideTags = ride.rideTags <> ((\valid -> ["ValidRide#" <> if valid then "Yes" else "No"] :: [Text]) <$> isValidRide),
             DRide.commission = rideCommission,
             DRide.paymentCharge = ridePaymentCharge,
             DRide.paymentChargeBearer = ridePaymentChargeBearer
            }
  -- Persist offer details in Ride OfferEntity table for fast lookup in rideList,
  -- apply the offer for cash rides, and schedule the cashback-payout job when
  -- the offer carries a payout.
  let onlinePayment = SPayment.isOnlinePayment mbMerchant booking
  atStep "offer"
  mbOfferStatsInput <- if onlinePayment then pure Nothing else Just <$> SPayment.buildOfferStatsInput person
  mbRideOfferEntity <- SOffer.processRideOffer mbOfferStatsInput booking person updRide offerBasePrice fareCtx tripEndLocation
  let rideDiscountAmount = maybe 0 (.discountAmount) mbRideOfferEntity
      -- What Stripe must take off is larger than the offer's face value:
      -- discounting the fare also removes the payment charge that sat on it.
      -- amountSaved carries that combined reduction (payoutAmount is a separate
      -- payout, not a discount). The face value still drives the fare maths
      -- below, so the two must not be conflated.
      rideCaptureDiscount = maybe rideDiscountAmount (\e -> max 0 (e.amountSaved - e.payoutAmount)) mbRideOfferEntity
      ridePayoutAmount = maybe 0 (.payoutAmount) mbRideOfferEntity
  atStep "rider_config"
  minTripDistanceForReferralCfg <- asks (.minTripDistanceForReferralCfg)
  let shouldUpdateRideComplete =
        case minTripDistanceForReferralCfg of
          Just distance -> updRide.chargeableDistance >= Just distance && not person.hasTakenValidRide
          Nothing -> True
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound booking.merchantOperatingCityId.getId)
  let vehicleCat = Utils.mapServiceTierToCategory booking.vehicleServiceTierType
  fork "update first ride info" $ do
    mbPersonFirstRideInfo <- QCP.findByPersonIdAndVehicleCategory booking.riderId $ Just vehicleCat
    -- Per-category count incl. this ride; reuses the cached count (O(N) query only on cache miss).
    catRideCount <- case mbPersonFirstRideInfo of
      Just personFirstRideInfo -> do
        let newCount = personFirstRideInfo.rideCount + 1
        QCP.updateHasTakenValidRideCount newCount booking.riderId $ Just vehicleCat
        pure newCount
      Nothing -> do
        totalCount <- B.runInReplica $ QRB.findCountByRideIdStatusAndVehicleServiceTierType booking.riderId BT.COMPLETED (Utils.getListOfServiceTireTypes vehicleCat)
        personClientInfo <- buildPersonClientInfo booking.riderId booking.clientId booking.merchantOperatingCityId booking.merchantId vehicleCat (totalCount + 1)
        QCP.create personClientInfo
        when (totalCount == 0) $ do
          Notify.notifyFirstRideEvent booking.riderId vehicleCat booking.tripCategory
          fork ("processing referral payouts for ride: " <> ride.id.getId) $ do
            customerReferralPayout ride totalFare.currency isValidRide riderConfig person booking.merchantId booking.merchantOperatingCityId
        pure (totalCount + 1)
    ET.trackVehicleRideCompletedEvents booking.merchantId booking.merchantOperatingCityId booking.riderId vehicleCat catRideCount totalFare.amount

  when (not person.hasTakenValidRide && fromMaybe 0 person.totalRidesCount == 0) $
    fork "event_tracking: first_ride_completed" $
      ET.trackEvent booking.merchantId booking.merchantOperatingCityId (ET.FirstRideCompleted (getId booking.riderId))

  fork "remove new user namma tag" $
    CQPerson.removeNewUserTag person

  when (riderConfig.enableRideEndOffers) $ do
    fork "computing offers namma tag" $
      addOffersNammaTags updRide person

  -- we should create job for collecting money from customer
  let ridePaymentChargeAmount = SPayment.paymentChargeForAppFee ridePaymentCharge ridePaymentChargeBearer
      applicationFeeAmount' = fromMaybe 0 rideCommission + ridePaymentChargeAmount

  if not onlinePayment
    then do
      let riderName = person.firstName
          cashLedgerCtx =
            RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
              (RidePaymentFinance.buildRiderFinanceCtx person.merchantId.getId person.merchantOperatingCityId.getId totalFare.currency False person.id.getId ride.id.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]))
                { issuedToName = riderName
                }
      let cashLedgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType totalFare.amount breakups rideDiscountAmount (SOffer.offerEntityIncludedCharges mbRideOfferEntity) ridePayoutAmount applicationFeeAmount' cashLedgerCtx
      atStep "cash_ledger"
      upsertRes <-
        RidePaymentFinance.upsertCoreRidePaymentLedger
          cashLedgerCtx
          cashLedgerInfo.taxRegime
          cashLedgerInfo.gstRates
          cashLedgerInfo.rideFare
          cashLedgerInfo.gstAmount
          cashLedgerInfo.tollFare
          cashLedgerInfo.tollVatAmount
          cashLedgerInfo.parkingCharge
          cashLedgerInfo.parkingChargeVat
          (cashLedgerInfo.airportEntryFee, cashLedgerInfo.airportEntryFeeTax)
          cashLedgerInfo.platformFee
          cashLedgerInfo.offerDiscountAmount
          cashLedgerInfo.offerChargesDiscount
          cashLedgerInfo.fixedPriceIncludedCharges
          cashLedgerInfo.cashbackPayoutAmount
          cashLedgerInfo.cancellationCharge
          cashLedgerInfo.cancellationTax
          (cashLedgerInfo.paymentCharge, cashLedgerInfo.paymentChargeVat)
      -- Cash settles the ids given to it, where the online capture re-queries every unsettled entry
      -- on the ride. So the carried cancellation entries must be listed here or they stay PENDING.
      let settleableIds = upsertRes.coreEntryIds <> upsertRes.cancellationEntryIds
      unless (null settleableIds) $ do
        settleResult <- RidePaymentFinance.settleRidePaymentLedger cashLedgerCtx settleableIds RidePaymentFinance.settledReasonRidePayment
        case settleResult of
          Right () -> do
            paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid ride.id.getId
            SInvoiceEmailSchedule.schedulePaidInvoiceEmails booking.merchantId booking.merchantOperatingCityId ride.id paidInvoiceTypes
            logInfo $ "Cash ride BAP ledger settled for ride: " <> ride.id.getId <> " invoiceId=" <> show upsertRes.invoiceId
          Left err -> logError $ "Cash ride settle failed: " <> show err
    else do
      -- Online Ride End branch → isOnline=True.
      let riderNameOnline = person.firstName
          ledgerCtx =
            RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
              (RidePaymentFinance.buildRiderFinanceCtx person.merchantId.getId person.merchantOperatingCityId.getId totalFare.currency True person.id.getId ride.id.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]))
                { issuedToName = riderNameOnline
                }
      let ledgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType totalFare.amount breakups rideDiscountAmount (SOffer.offerEntityIncludedCharges mbRideOfferEntity) ridePayoutAmount applicationFeeAmount' ledgerCtx
      logDebug $ "makePaymentIntent (ride-completed): breakups=" <> show breakups <> " discount=" <> show rideDiscountAmount <> " payout=" <> show ridePayoutAmount <> " platformFee=" <> show applicationFeeAmount' <> " -> ledgerInfo=" <> show ledgerInfo
      let scheduleAfter = riderConfig.executePaymentDelay
          executePaymentIntentJobData = ExecutePaymentIntentJobData {personId = person.id, rideId = ride.id, fare = totalFare, applicationFeeAmount = applicationFeeAmount'}
      atStep "payment_intent"
      logDebug $ "Update payment intent for order: " <> ride.id.getId
      (customerPaymentId, paymentMethodId) <- SPayment.getCustomerAndPaymentMethod booking person
      driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
      email <- mapM decrypt person.email
      let createPaymentIntentServiceReq =
            DPayment.CreatePaymentIntentServiceReq
              { amount = totalFare.amount + maybe 0.0 (.amount) ride.tipAmount,
                discountAmount = rideCaptureDiscount,
                offerId = Id <$> booking.selectedOfferId,
                applicationFeeAmount = applicationFeeAmount',
                currency = totalFare.currency,
                customer = customerPaymentId,
                paymentMethod = paymentMethodId,
                receiptEmail = email,
                driverAccountId
              }
      -- Lookup existing order for retry handling via Redis ledger entry IDs
      mbExistingOrderId <- SPayment.getOrderIdForRide ride.id
      eitherResp <- withTryCatch "makePaymentIntent:rideCompleted" $ withShortRetry (SPayment.makePaymentIntent person.merchantId person.merchantOperatingCityId booking.paymentMode person.id (Just ride.id) mbExistingOrderId DOrder.RideHailing createPaymentIntentServiceReq (Just ledgerInfo) False)
      case eitherResp of
        Left err -> do
          logError $ "makePaymentIntent failed, scheduling job so that it can mark this as Dues: " <> show err
          createJobIn @_ @'ExecutePaymentIntent (Just booking.merchantId) (Just booking.merchantOperatingCityId) scheduleAfter (executePaymentIntentJobData :: ExecutePaymentIntentJobData)
        Right Nothing -> SPayment.zeroEffectivePaymentDueToOffer booking.merchantId booking.merchantOperatingCityId ride.id person booking.selectedOfferId totalFare.currency discountApplicableFareAmountTaxIncl rideDiscountAmount ledgerInfo booking
        Right (Just _paymentIntentResp) -> do
          logDebug $ "Scheduling execute payment intent job for order: " <> show scheduleAfter
          createJobIn @_ @'ExecutePaymentIntent (Just booking.merchantId) (Just booking.merchantOperatingCityId) scheduleAfter (executePaymentIntentJobData :: ExecutePaymentIntentJobData)

  -- Schedule the cashback-payout job after the ledger leg has been created above.
  atStep "cashback_payout_job"
  SOffer.scheduleCashbackPayoutJob booking updRide person.id ridePayoutAmount

  atStep "ride_end_events"
  triggerRideEndEvent RideEventData {ride = updRide, personId = booking.riderId, merchantId = booking.merchantId}
  triggerBookingCompletedEvent BookingEventData {booking = booking{DRB.status = DRB.COMPLETED}}
  whenJust person.totalRidesCount $ \rideCount ->
    fork "event_tracking: ride_completed" $
      ET.trackEvent booking.merchantId booking.merchantOperatingCityId (ET.RideCompleted (getId booking.riderId) (rideCount + 1) totalFare.amount)
  atStep "valid_ride_flag"
  when shouldUpdateRideComplete $ void $ QP.updateHasTakenValidRide booking.riderId
  atStep "booking_parties"
  otherParties <- Notify.getAllOtherRelatedPartyPersons booking
  unless (booking.status == DRB.COMPLETED) $
    void $ do
      atStep "ride_end_sms"
      sendRideEndMessage booking
      atStep "booking_status_update"
      QRB.updateStatus booking.riderId booking.id DRB.COMPLETED
      atStep "booking_parties_inactive"
      QBPL.makeAllInactiveByBookingId booking.id
  now <- getCurrentTime
  atStep "ride_end_reminders"
  rideRelatedNotificationConfigList <- getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, timeDiffEvent = Just DRN.END_TIME}) Nothing
  forM_ rideRelatedNotificationConfigList (SN.pushReminderUpdatesInScheduler booking updRide (fromMaybe now rideEndTime))
  atStep "booking_payment_update"
  when (isJust paymentStatus && booking.paymentStatus /= Just DRB.PAID) $ QRB.updatePaymentStatus booking.id (fromJust paymentStatus)
  whenJust paymentUrl $ QRB.updatePaymentUrl booking.id
  atStep "ride_status_update"
  QRide.updateMultiple updRide.id updRide
  markCompleted
  -- A completed ride returns the deposit; only a fee-bearing cancellation captures it.
  void $ withTryCatch "rideCompleted:refundBookingDeposit" $ BookingDeposit.refundBookingDeposit booking
  fork "Increment completed count + evaluate rewards" $ do
    void $ CCR.incrementCompletedCount booking.riderId 1
    RewardsConsumer.recordValidRideAndEvaluateRewardsIfEnabled
      booking.riderId
      booking.merchantOperatingCityId
      updRide.id
      (fromMaybe now rideEndTime)
      DRewardCtx.RewardRideInput
        { isValid = isValidRide,
          vehicleVariant = Just updRide.vehicleVariant,
          serviceTier = Just booking.vehicleServiceTierType
        }
  fork "Evaluate rider incentive journey" $ do
    let validRideTaken = fromMaybe True isValidRide
    when validRideTaken $ do
      hasJourneys <- SLJourney.hasAssignedJourneys person.id
      when hasJourneys $
        IJ.withJourneyEvalIdempotency IJ.RiderActor ride.id.getId $ do
          mbSearchRequest <- B.runInReplica $ QSearchRequest.findById (Id booking.transactionId)
          let earningsDelta = roundToIntegral totalFare.amount
              distanceDelta = maybe 0 (getMeters . distanceToMeters) updRide.chargeableDistance
              rideTimeDelta =
                fromMaybe 0 $
                  (\start end -> max 0 (roundToIntegral (diffUTCTime end start)))
                    <$> ride.rideStartTime
                    <*> (updRide.rideEndTime <|> rideEndTime)
              timeBoundReferenceUtc = fromMaybe ride.createdAt ride.rideStartTime
              rideDeltas =
                IJ.RideDeltas
                  { ridesDelta = 1,
                    earningsDelta,
                    -- Rider path has no MG net-earnings tracking.
                    netEarningsDelta = 0,
                    parkingChargeDelta = 0,
                    distanceMetersDelta = distanceDelta,
                    rideTimeSecondsDelta = rideTimeDelta
                  }
          void $
            withTryCatch "IncentiveJourney:evaluateRiderJourney" $
              SLJourney.evaluateRiderJourney
                person.id
                booking.merchantId
                booking.merchantOperatingCityId
                riderConfig.timeDiffFromUtc
                (mbSearchRequest >>= (.fromSpecialLocationId))
                (mbSearchRequest >>= (.toSpecialLocationId))
                timeBoundReferenceUtc
                rideDeltas
  -- The tip rides in on the Beckn quote breakup as BUYER_ADDITIONAL_AMOUNT — the BPP emits that line
  -- whenever ride.tipAmount > 0. We store it as-is, so the fare breakup the rider app shows is exactly
  -- the one the driver sent: single source on the wire, no local reconstruction. (Tips added after the
  -- ride has already completed don't arrive on a fresh quote; those are written directly in
  -- Domain.Action.UI.RidePayment under the same title.)
  atStep "fare_breakup"
  SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) breakups
  atStep "flow_status_cache"
  QPFS.clearCache booking.riderId
  atStep "recent_location"
  createRecentLocationForTaxi booking
  atStep "journey_status"
  checkAndUpdateJourneyTerminalStatusForNormalRide booking DJourney.COMPLETED

  -- uncomment for update api test; booking.paymentMethodId should be present
  -- whenJust booking.paymentMethodId $ \paymentMethodId -> do
  --   merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
  --   paymentMethod <-
  --     CQMPM.findByIdAndMerchantId paymentMethodId booking.merchantId
  --       >>= fromMaybeM (MerchantPaymentMethodDoesNotExist paymentMethodId.getId)
  --   let dUpdateReq = ACL.PaymentCompletedBuildReq
  --         { bppBookingId,
  --           bppRideId = ride.bppRideId,
  --           paymentMethodInfo = DMPM.mkPaymentMethodInfo paymentMethod,
  --           bppId = booking.providerId,
  --           bppUrl = booking.providerUrl,
  --           transactionId = booking.transactionId,
  --           merchant
  --         }
  --   becknUpdateReq <- ACL.buildUpdateReq dUpdateReq
  --   void . withShortRetry $ CallBPP.update booking.providerUrl becknUpdateReq
  fork "mark pending sos as not resolved on ride end" $ do
    SafetyCQSos.updateStatusToNotResolvedIfPendingByRideId (cast ride.id)
  unless isInitiatedByCronJob $ do
    atStep "ride_end_push"
    Notify.notifyOnRideCompleted booking updRide otherParties rideDiscountAmount
    -- Forked so the distance lookup never delays the rest of ride completion
    fork "early ride end safety check" $
      EarlyRideEndSafetyCheck.notifyIfRideEndedEarly riderConfig person booking updRide tripEndLocation
  atStep "edit_location_attempts"
  EditLocationThrottle.clearBookingEditAttempts booking.id
  where
    buildFareBreakup :: MonadFlow m => Id DRide.Ride -> DFareBreakup -> m DFareBreakup.FareBreakup
    buildFareBreakup rideId DFareBreakup {..} = do
      guid <- generateGUID
      pure
        DFareBreakup.FareBreakup
          { id = guid,
            entityId = rideId.getId,
            entityType = DFareBreakup.RIDE,
            ..
          }

addOffersNammaTags ::
  ( MonadFlow m,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CoreMetrics m,
    EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    ClickhouseFlow m r
  ) =>
  DRide.Ride ->
  DPerson.Person ->
  m ()
addOffersNammaTags ride person = do
  decryptedMobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (InternalError "Customer has no mobile number")
  now <- getCurrentTime
  mbBooking <- QRB.findById ride.bookingId
  let mbTransactionId = (.transactionId) <$> mbBooking
  let rideData = mkRideData ride
      customerData = Y.CustomerData {mobileNumber = decryptedMobileNumber, gender = person.gender}
  tags <- LYDL.computeNammaTagsWithExpiryAndDebugLog LYDL.Rider (cast person.merchantOperatingCityId) Yudhishthira.RideEndOffers mbTransactionId (Y.EndRideOffersTagData customerData rideData)
  newTags <- modifiedNewNammaTags tags (fromMaybe [] person.customerNammaTags) now
  when (not $ null newTags) $ do
    CQPerson.updateCustomerTags (Just $ (fromMaybe [] person.customerNammaTags) <> newTags) person.id
    pushToKafka (RideEndOffersKafkaData ride.id person.id newTags now) "customer-ride-end-offers" person.id.getId
    Notify.notifyOnRideEndOffer person
  where
    modifiedNewNammaTags newTags currTags now = do
      let currValidParsedTags =
            foldr
              ( \tag acc ->
                  case Yudhishthira.parseTag tag now of
                    Just (tagName, tagValue, validity) ->
                      case validity of
                        Just (Hours val) ->
                          if val > 0
                            then (tagName, tagValue, validity) : acc
                            else acc
                        Nothing -> (tagName, tagValue, validity) : acc
                    Nothing -> acc
              )
              []
              currTags
          newParsedTags = mapMaybe (\tag -> Yudhishthira.parseTag tag now) newTags
          newParsedTagsNotInCurrTags = filter (\(tagName, _, _) -> tagName `notElem` (currValidParsedTags <&> (\(tagName', _, _) -> tagName'))) newParsedTags
      modifiedParsedTags <-
        mapMaybeM
          ( \(LYT.TagName tagName, tagValue, validity) -> do
              case tagValue of
                LYT.TextValue tagValueText -> getOfferCodeModifiedTag tagName validity [tagValueText]
                LYT.ArrayValue tagValueTextArray -> getOfferCodeModifiedTag tagName validity tagValueTextArray
                _ -> pure Nothing
          )
          newParsedTagsNotInCurrTags
      return $
        map
          (\(tagName, tagValue, tagValidity) -> Yudhishthira.mkTagNameValueExpiry tagName tagValue tagValidity now)
          modifiedParsedTags

    getOfferCodeModifiedTag _ _ [] = pure Nothing
    getOfferCodeModifiedTag tagName validity tags@(tagValue : _) = do
      if tagValue == "Valid"
        then do
          mbOfferCode :: Maybe Text <- Redis.withCrossAppRedis $ Redis.rPop ("offerCodesPool-" <> tagName)
          case mbOfferCode of
            Just offerCode -> pure $ Just (LYT.TagName tagName, LYT.ArrayValue (tags <> [offerCode]), validity)
            Nothing -> pure Nothing
        else pure Nothing

    mkRideData DRide.Ride {updatedAt = updatedAt', ..} = Y.RideData {updatedAt = updatedAt', ..}

buildFareBreakupV2 :: MonadFlow m => Text -> DFareBreakup.FareBreakupEntityType -> DFareBreakup -> m DFareBreakup.FareBreakup
buildFareBreakupV2 entityId entityType DFareBreakup {..} = do
  guid <- generateGUID
  pure
    DFareBreakup.FareBreakup
      { id = guid,
        entityId,
        entityType,
        ..
      }

farePaidReqHandler :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => ValidatedFarePaidReq -> m ()
farePaidReqHandler req = void $ QRB.updatePaymentStatus req.booking.id req.paymentStatus

driverArrivedReqHandler ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasBAPMetrics m r,
    EventStreamFlow m r,
    ServiceFlow m r
  ) =>
  ValidatedDriverArrivedReq ->
  m ()
driverArrivedReqHandler ValidatedDriverArrivedReq {..} = do
  unless (isJust ride.driverArrivalTime) $ do
    void $ QRide.updateDriverArrival ride.id arrivalTime
    QPFS.clearCache booking.riderId
    updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_REACHED

bookingCancelledReqHandler ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    EsqDBFlow m r,
    ClickhouseFlow m r,
    MonadFlow m,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasBAPMetrics m r,
    EventStreamFlow m r,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    Finance.HasActorInfo m r,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  ValidatedBookingCancelledReq ->
  m ()
bookingCancelledReqHandler (ValidatedBookingCancelledReq {..}) = do
  logTagInfo ("BookingId-" <> getId booking.id) ("Cancellation reason:-" <> show cancellationSource)
  cancellationTransaction booking mbRide cancellationSource Nothing Nothing Nothing Nothing Nothing False False (PaymentCharge.settlementFromTags Nothing)

cancellationTransaction ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    EsqDBFlow m r,
    ClickhouseFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasBAPMetrics m r,
    EventStreamFlow m r,
    MonadMask m,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text]
  ) =>
  DRB.Booking ->
  Maybe DRide.Ride ->
  DBCR.CancellationSource ->
  -- | Who the BPP blames for a driver cancel; the rider app shows the customer-fault popup from it.
  Maybe DBCR.FaultParty ->
  -- | The BPP's reason code, kept only when the customer is at fault.
  Maybe Text ->
  Maybe PriceAPIEntity ->
  Maybe PriceAPIEntity ->
  Maybe PriceAPIEntity ->
  Bool ->
  Bool ->
  PaymentCharge.SettlementTags ->
  m ()
cancellationTransaction booking mbRide cancellationSource mbFaultParty mbReasonCode cancellationFee cancellationFeeTax cancellationFeeTotal immediateCharge bapCollectsFee cancellationSettlement = do
  -- Before the deposit settlement below releases any hold.
  abandonedPayScreen <- BookingDeposit.isUnpaidDepositAbandon booking cancellationSource
  bookingCancellationReason <- mkBookingCancellationReason booking (mbRide <&> (.id)) cancellationSource mbFaultParty mbReasonCode
  merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
  fork "incrementing fraud counters" $ do
    case mbRide of
      Just ride -> do
        case cancellationSource of
          DBCR.ByUser -> do
            handleUpgradedToCabRideCancellation
            SMC.updateCustomerFraudCounters booking.riderId merchantConfigs
          DBCR.ByDriver -> SMC.updateCancelledByDriverFraudCounters booking.riderId merchantConfigs
          _ -> pure ()
        triggerRideCancelledEvent RideEventData {ride = ride{DRide.status = DRide.CANCELLED}, personId = booking.riderId, merchantId = booking.merchantId}
      Nothing -> do
        logDebug "No ride found for the booking."
    let merchantOperatingCityId = booking.merchantOperatingCityId
    mFraudDetected <- SMC.anyFraudDetected booking.riderId merchantOperatingCityId merchantConfigs Nothing
    whenJust mFraudDetected $ \mc -> SMC.blockCustomer booking.riderId (Just mc.id) (Just "Blocked by fraud detection") DCBT.Application Nothing
  triggerBookingCancelledEvent BookingEventData {booking = booking{DRB.status = DRB.CANCELLED}}
  -- Saved before the booking turns CANCELLED, so a flowStatus call in between never sees a
  -- cancelled booking without its reason (it would miss CANCELLATION_INFO).
  unless (cancellationSource == DBCR.ByUser) $
    QBCR.upsert bookingCancellationReason
  QPFS.updateStatus booking.riderId DPFS.IDLE
  otherParties <- Notify.getAllOtherRelatedPartyPersons booking
  unless (booking.status == DRB.CANCELLED) $
    void $ do
      QRB.updateStatus booking.riderId booking.id DRB.CANCELLED
      QBPL.makeAllInactiveByBookingId booking.id
      checkAndUpdateJourneyTerminalStatusForNormalRide booking DJourney.CANCELLED
  depositApplied <-
    if isJust booking.bookingDepositAmount
      then case cancellationFee of
        Just _ -> BookingDeposit.captureBookingDeposit booking
        Nothing -> do
          void $ withTryCatch "cancellationTransaction:refundBookingDeposit" $ BookingDeposit.refundBookingDeposit booking
          pure (0 :: HighPrecMoney)
      else pure 0
  let cancellationBearer = (.bearer) <$> cancellationSettlement.paymentChargeDetails
      cancellationPaymentChargeTax = maybe 0 (.total) cancellationSettlement.paymentChargeTaxBreakup
      bppPaymentCharge = (fromMaybe 0 cancellationSettlement.paymentCharge - cancellationPaymentChargeTax, cancellationPaymentChargeTax)
      customerPaymentCharge = if cancellationBearer == Just PAYMENT_CUSTOMER then bppPaymentCharge else (0, 0)
      cancellationApplicationFee = fromMaybe 0 cancellationSettlement.commission + (if cancellationBearer `elem` [Just PAYMENT_CUSTOMER, Just PAYMENT_DRIVER] then uncurry (+) bppPaymentCharge else 0)
  whenJust mbRide $ \ride -> void $ do
    whenJust cancellationFee $ \fee -> do
      let netCharges = max 0 (maybe (fee.amount + maybe 0 (.amount) cancellationFeeTax + uncurry (+) customerPaymentCharge) (.amount) cancellationFeeTotal - depositApplied)
      QRide.updateCancellationChargesOnCancel (Just netCharges) (subtract cancellationPaymentChargeTax <$> cancellationSettlement.paymentCharge) cancellationSettlement.paymentChargeTaxBreakup ride.id
      QRide.updateCancellationFeeStatus (Just (if netCharges <= 0 then DRide.CLEARED else DRide.PENDING)) ride.id
    unless (ride.status == DRide.CANCELLED) $ void $ QRide.updateStatus ride.id DRide.CANCELLED
    fork "mark pending sos as not resolved on ride cancel" $
      SafetyCQSos.updateStatusToNotResolvedIfPendingByRideId (cast ride.id)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (InternalError "RiderConfig not found")
  fork "Cancellation Settlement" $ do
    whenJust cancellationFee $ \fee -> do
      logDebug $ "[CancellationSettlement] cancellationFee present: " <> show fee.amount <> " immediateCharge=" <> show immediateCharge <> " bapCollectsFee=" <> show bapCollectsFee <> " mbRide=" <> show (fmap (.id) mbRide)
      personD <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
      merchantD <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
      merchantOpCity <- CQMOC.findById booking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
      case (bapCollectsFee, mbRide) of
        (True, Just ride) -> do
          -- creating cancellation execution payment intent which charges cancellation fee from users stripe account
          let currentPaymentInstrument = fromMaybe DMPM.Cash booking.paymentInstrument
              pickupAddress = listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]
              ledgerCtx =
                RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
                  (RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId fee.currency True booking.riderId.getId ride.id.getId Nothing Nothing pickupAddress)
                    { issuedToName = personD.firstName
                    }
              cancellationTaxRegime = RidePaymentFinance.ledgerTaxRegime booking.riderTaxRates [] ledgerCtx
              cancellationGstRates = RidePaymentFinance.gstRatesFromConfig (booking.riderTaxRates >>= (.riderPayable.cancellationFee))
          logDebug $ "[CancellationSettlement] immediateCharge=" <> show immediateCharge <> " paymentInstrument=" <> show currentPaymentInstrument
          mobileNumber <- mapM decrypt personD.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
          let countryCode = fromMaybe "+91" personD.mobileCountryCode
              syncCancellationLedger action =
                void $
                  withTryCatch "syncCancellationLedger" $
                    CallBPPInternal.customerCancellationDuesSync
                      merchantD.driverOfferApiKey
                      merchantD.driverOfferBaseUrl
                      merchantD.driverOfferMerchantId
                      mobileNumber
                      countryCode
                      merchantOpCity.city
                      action
                      ride.bppRideId.getId
          -- Only the slice the deposit did not cover is collected externally. The deposit is
          -- applied to the base first, then to the tax.
          let cancellationTaxFull = maybe 0 (.amount) cancellationFeeTax
              cancellationBaseFull = fee.amount
              cancellationBase = max 0 (cancellationBaseFull - depositApplied)
              cancellationTax = max 0 (cancellationTaxFull - max 0 (depositApplied - cancellationBaseFull))
          if cancellationBase + cancellationTax <= 0
            then do
              logInfo $ "[CancellationSettlement] cancellation charge fully covered by booking deposit for rideId=" <> ride.id.getId
              -- Nothing left to collect: clear any pending ride-payment entries, mark the fee
              -- settled, and sync the settlement so the BPP does not track it as dues.
              if ride.onlinePayment
                then void $ SPayment.cancelPaymentIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode ride.id
                else void $ RidePaymentFinance.voidRidePaymentEntriesAndInvoice ride.id.getId
              QRide.updateCancellationFeeStatus (Just DRide.CLEARED) ride.id
              syncCancellationLedger CallBPPInternal.SettleCancellationLedger
            else
              if immediateCharge
                then case currentPaymentInstrument of
                  DMPM.Card _ ->
                    CancellationFee.settleCancellationFeeViaStripe booking ride personD cancellationBase cancellationTax customerPaymentCharge cancellationApplicationFee fee.currency syncCancellationLedger
                  _ -> do
                    -- Cash/UPI: void any unsettled ride-fare entries before creating cancellation entries
                    void $ RidePaymentFinance.voidRidePaymentEntriesAndInvoice ride.id.getId
                    -- Create pending cancellation entries then mark as DUE for later collection
                    cashLedgerResp <- RidePaymentFinance.createPendingCancellationFeeLedger ledgerCtx cancellationTaxRegime cancellationGstRates cancellationBase cancellationTax customerPaymentCharge
                    case cashLedgerResp of
                      Right (_mbInvoiceId, pendingEntryIds) ->
                        RidePaymentFinance.markEntriesAsDue pendingEntryIds
                      _ -> return ()
                    syncCancellationLedger CallBPPInternal.DueCancellationLedger
                else do
                  -- Manual due: do NOT capture. Cancel/void the ride payment, create a pending
                  -- cancellation due and sync it to the BPP; the rider clears it before the next ride.
                  logDebug $ "[CancellationSettlement] immediateCharge=false, creating manual cancellation due for rideId=" <> ride.id.getId
                  if ride.onlinePayment
                    then void $ SPayment.cancelPaymentIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode ride.id
                    else void $ RidePaymentFinance.voidRidePaymentEntriesAndInvoice ride.id.getId
                  dueLedgerResp <- RidePaymentFinance.createPendingCancellationFeeLedger ledgerCtx cancellationTaxRegime cancellationGstRates cancellationBase cancellationTax customerPaymentCharge
                  case dueLedgerResp of
                    Right (_mbInvoiceId, pendingEntryIds) ->
                      RidePaymentFinance.markEntriesAsDue pendingEntryIds
                    _ -> return ()
                  syncCancellationLedger CallBPPInternal.DueCancellationLedger
        (_, Just ride) -> do
          when ride.onlinePayment $ do
            logInfo $ "Cancel payment intent due to rider configs: rideId: " <> ride.id.getId
            void $ SPayment.cancelPaymentIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode ride.id
        -- Ledger entries are voided inside cancelPaymentIntent
        _ -> pure ()
    when (isNothing cancellationFee) $
      whenJust mbRide $ \ride -> do
        if ride.onlinePayment
          then do
            logInfo $ "Cancel payment intent as no cancellation fees found: rideId: " <> ride.id.getId
            void $ SPayment.cancelPaymentIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode ride.id
          else void $ RidePaymentFinance.voidRidePaymentEntriesAndInvoice ride.id.getId
  -- Ledger entries are voided inside cancelPaymentIntent (online) or voidRidePaymentEntriesAndInvoice (cash)

  fork "Update namma tags and cancellation rate for customer cancellation" $ do
    when (cancellationSource == DBCR.ByUser) $ do
      case mbRide of
        Just ride -> do
          now <- getCurrentTime
          mbCallStatus <- QCallStatus.findOneByRideId (Just $ ride.id.getId)
          let callAtemptByDriver = isJust mbCallStatus
              currentTime = floor $ utcTimeToPOSIXSeconds now
              rideCreatedTime = floor $ utcTimeToPOSIXSeconds ride.createdAt
              bookingCreatedTime = floor $ utcTimeToPOSIXSeconds booking.createdAt
              driverArrivalTime = floor . utcTimeToPOSIXSeconds <$> ride.driverArrivalTime
              tagData =
                Y.CancelRideTagData
                  { ride = ride{DRide.status = DRide.CANCELLED},
                    booking = booking{DRB.status = DRB.CANCELLED},
                    cancellationReason = bookingCancellationReason,
                    callAtemptByDriver,
                    currentTime,
                    rideCreatedTime,
                    bookingCreatedTime,
                    merchantOperatingCityId = booking.merchantOperatingCityId,
                    driverArrivalTime
                  }
          nammaTags <- withTryCatch "computeNammaTags:RideCancel" (LYDL.computeNammaTagsWithDebugLog LYDL.Rider (cast booking.merchantOperatingCityId) Yudhishthira.RideCancel (Just booking.transactionId) tagData)
          logDebug $ "Tags for cancelled ride, rideId: " <> ride.id.getId <> " tagresults:" <> show (eitherToMaybe nammaTags)
          let mbNammaTags = eitherToMaybe nammaTags
          tagsWithExpiry <- forM (fromMaybe [] mbNammaTags) $ \tag -> Yudhishthira.fetchNammaTagExpiry (cast booking.merchantOperatingCityId) tag
          person <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
          let existingTags = fromMaybe [] person.customerNammaTags
          let updatedTags = existingTags <> tagsWithExpiry
          CQPerson.updateCustomerTags (Just updatedTags) booking.riderId
          let tags = fromMaybe [] mbNammaTags
          when (validCustomerCancellation `elem` tags) $ do
            windowSize <- CCR.getWindowSize booking.merchantOperatingCityId
            void $ CCR.incrementCancelledCount booking.riderId windowSize
            logDebug $ "Incremented cancellation count for customer: " <> booking.riderId.getId
        Nothing -> logError "No ride found for customer cancellation, skipping namma tags and cancellation rate update"
  fork "Checking lifetime blocking condition for customer based on cancellation rate" $ do
    val :: Maybe Bool <- Redis.safeGet $ makeCustomerBlockingKey booking.id.getId
    when (val == Just True) $ do
      Redis.del $ makeCustomerBlockingKey booking.id.getId
      personStats <- QPersonStats.findByPersonId booking.riderId
      case (personStats, riderConfig.minRidesToBlock, riderConfig.thresholdCancellationPercentageToBlock) of
        (Just stats, Just minRides, Just threshold) -> do
          let totalRides = stats.completedRides + stats.driverCancelledRides + stats.userCancelledRides
          let rate = (stats.userCancelledRides * 100) `div` max 1 totalRides
          when (totalRides > minRides && rate > threshold) $ do
            SMC.blockCustomer booking.riderId Nothing (Just "Blocked due to high cancellation rate") DCBT.Application Nothing
        _ -> logDebug "Configs or person stats doesnt not exist for checking blocking condition"
  -- notify customer
  bppDetails <- CQBPP.findBySubscriberIdAndDomain booking.providerId Context.MOBILITY >>= fromMaybeM (InternalError $ "BPP details not found for providerId:-" <> booking.providerId <> "and domain:-" <> show Context.MOBILITY)
  if abandonedPayScreen
    then logInfo $ "Skipping cancel push for booking " <> booking.id.getId <> ": rider left the deposit pay screen without paying"
    else
      if isJust booking.supersededByBookingId
        then logInfo $ "Skipping cancel push for booking " <> booking.id.getId <> ": swapped out for a closer driver"
        else Notify.notifyOnBookingCancelled booking cancellationSource bppDetails mbRide otherParties
  when (booking.isDashboardRequest == Just True && riderConfig.autoSendBookingDetailsViaWhatsapp == Just True) $ do
    fork "Sending Dashboard Cancelled Ride Message" $ do
      sendBookingCancelledMessageViaWhatsapp booking.riderId riderConfig
  where
    handleUpgradedToCabRideCancellation =
      case booking.bookingDetails of
        DRB.OneWayDetails details ->
          when (details.isUpgradedToCab == Just True) $ do
            person <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
            let personTags = fromMaybe [] person.customerNammaTags
            unless (rejectUpgradeTag `Yudhishthira.elemTagNameValue` personTags) $ do
              rejectUpgradeTagWithExpiry <- Yudhishthira.fetchNammaTagExpiry (cast booking.merchantOperatingCityId) rejectUpgradeTag
              CQPerson.updateCustomerTags (Just $ personTags <> [rejectUpgradeTagWithExpiry]) person.id
        _ -> pure ()

checkAndUpdateJourneyTerminalStatusForNormalRide :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => DRB.Booking -> DJourney.JourneyStatus -> m ()
checkAndUpdateJourneyTerminalStatusForNormalRide booking journeyStatus = do
  mbJourneyId <- getJourneyIdFromBooking booking
  whenJust mbJourneyId $ \journeyId -> do
    journeyLegs <- QJL.getJourneyLegs journeyId
    case journeyLegs of
      [_] -> QJourney.updateStatus journeyStatus journeyId -- only one element here means just taxi leg i.e. normal ride flow, so updating journeyStatus
      _ -> pure ()

mkBookingCancellationReason ::
  (MonadFlow m) =>
  DRB.Booking ->
  Maybe (Id DRide.Ride) ->
  DBCR.CancellationSource ->
  Maybe DBCR.FaultParty ->
  Maybe Text ->
  m DBCR.BookingCancellationReason
mkBookingCancellationReason booking mbRideId cancellationSource mbFaultParty mbReasonCode = do
  now <- getCurrentTime
  return $
    DBCR.BookingCancellationReason
      { bookingId = booking.id,
        merchantId = Just booking.merchantId,
        distanceUnit = booking.distanceUnit,
        rideId = mbRideId,
        source = cancellationSource,
        faultParty = mbFaultParty,
        reasonCode = if mbFaultParty == Just DBCR.CustomerAtFault then DCR.CancellationReasonCode <$> mbReasonCode else Nothing,
        reasonStage = Nothing,
        additionalInfo = Nothing,
        driverCancellationLocation = Nothing,
        driverDistToPickup = Nothing,
        riderId = Just booking.riderId,
        riderAcknowledgedAt = Nothing,
        createdAt = now,
        updatedAt = now
      }

validateRideAssignedReq ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance)
  ) =>
  RideAssignedReq ->
  m ValidatedRideAssignedReq
validateRideAssignedReq RideAssignedReq {..} = do
  -- a run's assignment names the run (its BPP booking and its own transaction, which no seat has): a seat still to be
  -- assigned stands for it, and the run's update then assigns every seat it concerns (Domain.Action.Beckn.OnUpdate)
  bookingRaw <-
    QRB.findByTransactionId transactionId
      >>= maybe (Passengers.runSeatFor bookingDetails.bppBookingId isAssignable) (pure . Just)
      >>= fromMaybeM (BookingDoesNotExist $ "transactionId:-" <> transactionId)
  mbMerchant <- CQM.findById bookingRaw.merchantId
  isValueAddNP <- CQVAN.isValueAddNP bookingRaw.providerId
  -- Dynamic ad-hoc reallocation re-prices per driver, so the payment intent / ledger below bill the new
  -- driver's fare. Scheduled keeps the fare the rider already agreed to, and a non-value-add BPP reaches
  -- AWAITING_REASSIGNMENT through generic ONDC reallocation, which must not re-price either. A shared-route seat keeps
  -- its own fare too: the fare on the run's assignment is the run's, the driver's, not any seat's.
  let repricedOnReassignment = isValueAddNP && not bookingRaw.isScheduled && not (Trip.hasSharedRouteTrip bookingRaw.tripCategory) && bookingRaw.status == DRB.AWAITING_REASSIGNMENT
  booking <- case mbUpdatedFare of
    Just updatedFare
      | repricedOnReassignment && updatedFare.amount /= bookingRaw.estimatedFare.amount -> do
        QRB.updateEstimatedFare bookingRaw.id updatedFare.amount
        pure bookingRaw {DRB.estimatedFare = updatedFare, DRB.estimatedTotalFare = updatedFare}
    _ -> pure bookingRaw
  let isSynchronousOnUpdateProcessing =
        isValueAddNP
          && case booking.tripCategory of
            Just (Trip.OneWay Trip.OneWayRideOtp) -> True
            Just (Trip.InterCity Trip.OneWayRideOtp _) -> True
            Just (Trip.Rental Trip.RideOtp) -> True
            Just (Trip.CrossCity Trip.OneWayRideOtp _) -> True
            Just (Trip.Ambulance Trip.OneWayRideOtp) -> True
            Just (Trip.Delivery Trip.OneWayRideOtp) -> True
            _ -> False
  let onlinePayment = SPayment.isOnlinePayment mbMerchant booking
  -- TODO: Should we put 'TRIP_ASSIGNED' status check in the 'isAssignable' function for normal booking Or Handle for crone Job in Different Way?
  unless (isAssignable booking) $ throwError (BookingInvalidStatus $ show booking.status)
  onlinePaymentParameters <-
    if onlinePayment
      then do
        person <- runInReplica $ QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
        (customerPaymentId, paymentMethodId) <- SPayment.getCustomerAndPaymentMethod booking person
        driverAccountId_ <- driverAccountId & fromMaybeM (DriverAccountIdNotFound booking.id.getId)
        let merchantOperatingCityId = person.merchantOperatingCityId
        email <- mapM decrypt person.email
        return $ Just OnlinePaymentParameters {driverAccountId = driverAccountId_, ..}
      else return Nothing
  let bppInvoiceProviderFields = QRBE.BPPInvoiceProviderFields Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
  return $ ValidatedRideAssignedReq {bookingPrePersisted = False, ..}
  where
    isAssignable booking = booking.status `elem` (if booking.isScheduled then [DRB.CONFIRMED, DRB.AWAITING_REASSIGNMENT, DRB.NEW, DRB.TRIP_ASSIGNED] else [DRB.CONFIRMED, DRB.AWAITING_REASSIGNMENT, DRB.NEW])

validateRideStartedReq ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance)
  ) =>
  RideStartedReq ->
  m ValidatedRideStartedReq
validateRideStartedReq RideStartedReq {..} = do
  let BookingDetails {..} = bookingDetails
  (ride, booking) <- getRideAndBooking bppBookingId transactionId
  unless (booking.status == DRB.TRIP_ASSIGNED) $ throwError (BookingInvalidStatus $ show booking.status)
  unless (ride.status == DRide.NEW || ride.status == DRide.UPCOMING) $ throwError (RideInvalidStatus $ show ride.status)
  let estimatedEndTimeRange = mkEstimatedEndTimeRange <$> estimatedEndTimeRangeStart <*> estimatedEndTimeRangeEnd
  return $ ValidatedRideStartedReq {..}
  where
    mkEstimatedEndTimeRange start end = DRide.EstimatedEndTimeRange {start, end}

validateDriverArrivedReq ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance)
  ) =>
  DriverArrivedReq ->
  m ValidatedDriverArrivedReq
validateDriverArrivedReq DriverArrivedReq {..} = do
  let BookingDetails {..} = bookingDetails
  (ride, booking) <- getRideAndBooking bppBookingId transactionId
  unless (isValidRideStatus ride.status) $ throwError $ RideInvalidStatus ("The ride has already started." <> Text.pack (show ride.status))
  return $ ValidatedDriverArrivedReq {..}
  where
    isValidRideStatus status = status == DRide.NEW

validateRideCompletedReq ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance)
  ) =>
  RideCompletedReq ->
  m (Either ValidatedRideCompletedReq ValidatedFarePaidReq)
validateRideCompletedReq RideCompletedReq {..} = do
  let BookingDetails {..} = bookingDetails
  (ride, booking) <- getRideAndBooking bppBookingId transactionId
  let bookingCanBeCompleted = booking.status == DRB.TRIP_ASSIGNED
      rideIsNew = ride.status == DRide.NEW
      rideCanBeCompleted = ride.status == DRide.INPROGRESS
      bookingAlreadyCompleted = booking.status == DRB.COMPLETED
      rideAlreadyCompleted = ride.status == DRide.COMPLETED
  if bookingAlreadyCompleted && rideAlreadyCompleted
    then validateFarePaidReq booking
    else do
      unless (isInitiatedByCronJob || bookingCanBeCompleted || (bookingAlreadyCompleted && rideCanBeCompleted)) $
        throwError (BookingInvalidStatus $ show booking.status)
      unless (isInitiatedByCronJob || rideCanBeCompleted || ((rideAlreadyCompleted || rideIsNew) && bookingCanBeCompleted)) $
        throwError (RideInvalidStatus $ show ride.status)
      person <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
      return . Left $ ValidatedRideCompletedReq {..}
  where
    validateFarePaidReq booking = do
      when (booking.paymentStatus == Just DRB.PAID) $ do
        throwError . InvalidRequest $ "payment_status is already PAID for bookingId:-" <> show booking.id.getId
      when (paymentStatus /= Just DRB.PAID) $ do
        throwError . InvalidRequest $ "Invalid payment status change:-" <> show paymentStatus <> " for bookingId:-" <> show booking.id.getId <> ", which is already completed."
      return . Right $ ValidatedFarePaidReq {booking, paymentStatus = fromJust paymentStatus} -- fromJust is safe here because of above check.

validateBookingCancelledReq ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance)
  ) =>
  BookingCancelledReq ->
  m ValidatedBookingCancelledReq
validateBookingCancelledReq BookingCancelledReq {..} = do
  let isInitiatedByCronJob = maybe False (.isInitiatedByCronJob) bookingDetails
  mBooking <- QRB.findByBPPBookingId bppBookingId
  booking <- case mBooking of
    Nothing -> do
      logInfo $ "Booking not found for bppBookingId: " <> bppBookingId.getId
      QRB.findByTransactionId transactionId >>= fromMaybeM (BookingDoesNotExist $ "TransactionId: " <> transactionId)
    Just booking -> return booking
  mbRide <- QRide.findActiveByRBId booking.id
  let isRideCancellable = maybe False (\ride -> ride.status `notElem` [DRide.INPROGRESS, DRide.CANCELLED]) mbRide
      bookingAlreadyCancelled = booking.status == DRB.CANCELLED
  unless (isInitiatedByCronJob || isBookingCancellable booking || (isRideCancellable && bookingAlreadyCancelled)) $
    throwError (BookingInvalidStatus (show booking.status))
  return $ ValidatedBookingCancelledReq {..}
  where
    isBookingCancellable booking =
      booking.status `elem` [DRB.NEW, DRB.CONFIRMED, DRB.AWAITING_REASSIGNMENT, DRB.TRIP_ASSIGNED]

buildPersonClientInfo :: MonadFlow m => Id DPerson.Person -> Maybe (Id DC.Client) -> Id DMOC.MerchantOperatingCity -> Id DMerchant.Merchant -> BecknEnums.VehicleCategory -> Int -> m DPCI.ClientPersonInfo
buildPersonClientInfo personId clientId cityId merchantId vehicleCategory rideCount = do
  now <- getCurrentTime
  id <- generateGUID
  return
    DPCI.ClientPersonInfo
      { id = id,
        personId = personId,
        clientId = clientId,
        merchantOperatingCityId = cityId,
        merchantId = merchantId,
        vehicleCategory = Just vehicleCategory,
        rideCount = rideCount,
        createdAt = now,
        updatedAt = now
      }

sendRideEndMessage ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    HasKafkaProducer r
  ) =>
  DRB.Booking ->
  m ()
sendRideEndMessage bk = case bk.tripCategory of
  Just (Trip.Delivery _) -> do
    senderParty <- QBPL.findOneActiveByBookingIdAndTripParty bk.id (Trip.DeliveryParty Trip.Sender) >>= fromMaybeM (InternalError $ "Sender booking party not found for " <> bk.id.getId)
    receiverParty <- QBPL.findOneActiveByBookingIdAndTripParty bk.id (Trip.DeliveryParty Trip.Receiver) >>= fromMaybeM (InternalError $ "Receiver booking party not found for " <> bk.id.getId)
    senderPerson <- QP.findById senderParty.partyId >>= fromMaybeM (PersonDoesNotExist senderParty.partyId.getId)
    senderMobileNumber <- mapM decrypt senderPerson.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
    fork "Sending end delivery message to sender" $ do
      let countryCode = fromMaybe "+91" senderPerson.mobileCountryCode
          phoneNumber = countryCode <> senderMobileNumber
          senderSmsReq =
            MessageBuilder.BuildDeliveryMessageReq
              { MessageBuilder.driverName = "",
                MessageBuilder.driverNumber = "",
                MessageBuilder.trackingUrl = Nothing,
                MessageBuilder.appUrl = "",
                MessageBuilder.senderName = senderParty.partyName,
                MessageBuilder.receiverName = receiverParty.partyName,
                MessageBuilder.otp = "",
                MessageBuilder.hasEnded = True,
                MessageBuilder.pickedUp = True,
                MessageBuilder.deliveryMessageType = MessageBuilder.SenderReq
              }
      buildSmsReq <- MessageBuilder.buildDeliveryDetailsMessage bk.merchantOperatingCityId senderPerson.language senderSmsReq
      Sms.sendSMS bk.merchantId bk.merchantOperatingCityId (buildSmsReq phoneNumber) >>= Sms.checkSmsResult
  _ -> pure ()

customerReferralPayout ::
  ( CacheFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  DRide.Ride ->
  Currency ->
  Maybe Bool ->
  DRC.RiderConfig ->
  DPerson.Person ->
  Id DMerchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m ()
customerReferralPayout ride currency isValidRide riderConfig person_ merchantId merchantOperatingCityId = do
  let vehicleCategory = DV.castVehicleVariantToVehicleCategory ride.vehicleVariant
  logDebug $ "Ride End referral payout : vehicleCategory : " <> show vehicleCategory <> " isValidRide: " <> show isValidRide
  mbPayoutConfig <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, vehicleCategory = Just vehicleCategory, isPayoutEnabled = Nothing, payoutEntity = Nothing}) Nothing
  case mbPayoutConfig of
    Just payoutConfig -> do
      whenJust person_.referredByCustomer $ \referredByCustomerId -> do
        referredByPersonStats <- getPersonStats (Id referredByCustomerId)
        personsWithSameDeviceId <- QP.findAllByDeviceId person_.deviceId
        let dailyPayoutCountKey = getDailyPayoutCountKey referredByCustomerId
            monthlyPayoutCountKey = getMonthlyPayoutKey referredByCustomerId
        dailyPayoutCount_ <- Redis.get dailyPayoutCountKey
        monthlyPayoutCount <- fromIntegral <$> SWC.getCurrentWindowCount monthlyPayoutCountKey SW.SlidingWindowOptions {period = 1, periodType = SW.Months}
        let dailyPayoutCount = fromMaybe 0 dailyPayoutCount_ -- for referredBy customer
            isDeviceIdValid = length personsWithSameDeviceId == 1 -- deviceId of new customer should be unique
            deviceIdCheck = fromMaybe False riderConfig.isDeviceIdCheckDisabled || isDeviceIdValid
            isConsideredForPayout = maybe False (\referredAt -> referredAt >= riderConfig.payoutReferralStartDate) person_.referredAt
            payoutProgramThresholdChecks = (dailyPayoutCount < riderConfig.payoutReferralThresholdPerDay) && (monthlyPayoutCount < riderConfig.payoutReferralThresholdPerMonth) && deviceIdCheck
        when (isConsideredForPayout && payoutProgramThresholdChecks && fromMaybe False isValidRide && riderConfig.payoutReferralProgram && payoutConfig.isPayoutEnabled) $ do
          personStats <- getPersonStats person_.id
          let shouldProcessRefereePayout = payoutConfig.referredByRewardAmount > 0.0
              shouldProcessReferrerPayout = payoutConfig.referralRewardAmountPerRide > 0.0
          when shouldProcessRefereePayout $ do
            QPersonStats.updateReferredByEarning (personStats.referredByEarnings + payoutConfig.referredByRewardAmount) person_.id
            sendPNToPerson person_ False
            handlePayout person_ payoutConfig.referredByRewardAmount payoutConfig False referredByPersonStats DLP.REFERRED_BY_AWARD dailyPayoutCount
          when shouldProcessReferrerPayout $ do
            referredByPerson <- QP.findById (Id referredByCustomerId) >>= fromMaybeM (PersonNotFound referredByCustomerId)
            sendPNToPerson referredByPerson True
            handlePayout referredByPerson payoutConfig.referralRewardAmountPerRide payoutConfig True referredByPersonStats DLP.REFERRAL_AWARD_RIDE dailyPayoutCount
      when isDriverReferee $ driverReferredRiderPayout payoutConfig
    Nothing -> logTagError "Payout Config Error" $ "PayoutConfig Not Found for cityId: " <> merchantOperatingCityId.getId <> " and category: " <> show vehicleCategory
  where
    -- One code per account: a saved driver code with no referring customer means the rider was referred by a driver (D2R).
    isDriverReferee = isNothing person_.referredByCustomer && maybe False (not . Referral.isCustomerReferralCode) person_.referralCode

    -- D2R: the rider who applied a driver's code is paid once, on their first completed ride ever.
    driverReferredRiderPayout payoutConfig = do
      let amount = fromMaybe 0 payoutConfig.d2rReferredByRewardAmount
      when (amount > 0 && fromMaybe False isValidRide && riderConfig.payoutReferralProgram && payoutConfig.isPayoutEnabled) $ do
        -- person_ is read before this ride sets hasTakenValidRide, so False here means no earlier valid ride
        personsWithSameDeviceId <- QP.findAllByDeviceId person_.deviceId
        let isFirstRideEver = not person_.hasTakenValidRide
            deviceIdCheck = fromMaybe False riderConfig.isDeviceIdCheckDisabled || length personsWithSameDeviceId == 1
            isConsideredForPayout = maybe False (\referredAt -> referredAt >= riderConfig.payoutReferralStartDate) person_.referredAt
            isNotFlaggedAsDriver = person_.referralFlaggedAsDriver /= Just True
        logDebug $ "D2R rider payout checks, personId: " <> person_.id.getId <> " firstRideEver: " <> show isFirstRideEver <> " deviceIdCheck: " <> show deviceIdCheck <> " considered: " <> show isConsideredForPayout <> " notFlaggedAsDriver: " <> show isNotFlaggedAsDriver
        when (isFirstRideEver && deviceIdCheck && isConsideredForPayout && isNotFlaggedAsDriver) $ do
          -- guards against a duplicate ride-completed event paying twice; the PersonStats check below is the lasting guard
          gotLock <- Redis.tryLockRedis (driverReferredRiderPayoutLockKey person_.id.getId) 86400
          when gotLock $ do
            personStats <- getPersonStats person_.id
            let notPaidYet = personStats.referredByEarnings == 0 && isNothing personStats.referredByEarningsPayoutStatus
            when notPaidYet $ do
              QPersonStats.updateReferredByEarning amount person_.id
              sendPNToPerson person_ False
              handlePayout person_ amount payoutConfig False personStats DLP.REFERRED_BY_AWARD 0

    handlePayout person amount payoutConfig isReferredByPerson referredByPersonStats entity dailyPayoutCount = do
      case person.payoutVpa of
        Just vpa -> do
          Redis.withWaitAndLockRedisWithTimeout (payoutProcessingLockKey person.id.getId) 5 5 50000 $ do
            case isReferredByPerson of
              True -> do
                QPersonStats.updateReferralEarningsAndValidActivations (referredByPersonStats.referralEarnings + payoutConfig.referralRewardAmountPerRide) (referredByPersonStats.validActivations + 1) person.id
                setPayoutCountForReferree person.id.getId dailyPayoutCount
              False -> QPersonStats.updateReferredByEarningsPayoutStatus (Just DPS.Processing) person.id
            phoneNo <- mapM decrypt person.mobileNumber
            emailId <- mapM decrypt person.email
            merchantOperatingCity <- CQMOC.findById merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
            uid <- generateGUID
            let entityName = entity
                payoutServiceFlow = Payout.JuspayFlow -- Stripe payouts are not supported
                createPayoutOrderReq = Payout.mkCreatePayoutServiceReq uid amount currency phoneNo emailId person.id.getId payoutConfig.remark person.firstName (Just vpa) payoutConfig.orderType payoutServiceFlow Nothing Nothing
            logDebug $ "create payoutOrder with riderId: " <> person.id.getId <> " | amount: " <> show amount <> " | orderId: " <> show uid
            let createPayoutOrderCall = TP.createPayoutOrder person.clientSdkVersion merchantId merchantOperatingCityId (Just person.id.getId)

            -- Award accrues into the rider's ledger wallet and pays out through a kernel
            -- transfer — the only money path. A not-submitted outcome just logs: the
            -- PersonStats status stays Processing, same as a failed direct call before.
            let submitViaKernel =
                  Payout.createPayoutServiceWithStatusCheck (cast merchantId) (Just $ cast merchantOperatingCityId) (cast person.id) (Just [ride.id.getId]) (Just entityName) (show merchantOperatingCity.city) createPayoutOrderReq createPayoutOrderCall Nothing afterPayoutOrderCreated <&> \case
                    (_, Just payoutOrder) -> RailAccepted {railOrderId = payoutOrder.orderId, railStatus = show payoutOrder.status}
                    (Just _, Nothing) -> RailAmbiguous "payout order missing after create"
                    (Nothing, Nothing) -> RailAmbiguous "no response from payout service"
            FinanceRails.runAwardPayoutTransfer
              merchantId.getId
              merchantOperatingCityId.getId
              currency
              person.id.getId
              uid
              uid
              amount
              RidePaymentFinance.ridePaymentRefReferralAward
              RidePaymentFinance.ridePaymentRefReferralAwardPayout
              RidePaymentFinance.referralAwardPayoutLedgerRefs
              submitViaKernel
              (\reason -> logError $ "referral award payout not submitted, rideId: " <> show ride.id.getId <> " orderId: " <> show uid <> " reason: " <> reason)
              (\reason -> logError $ "referral award payout parked for review, rideId: " <> show ride.id.getId <> " orderId: " <> show uid <> " reason: " <> reason)
        Nothing -> do
          when isReferredByPerson $ do
            setPayoutCountForReferree person.id.getId dailyPayoutCount
            QPersonStats.updateEarningsAndActivations (referredByPersonStats.referralEarnings + amount) (referredByPersonStats.backlogPayoutAmount + amount) (referredByPersonStats.validActivations + 1) person.id

    getPersonStats personId = do
      mbPersonStats <- QPersonStats.findByPersonId personId
      case mbPersonStats of
        Just personStats -> pure personStats
        Nothing -> do
          pStats <- mkPersonStats personId
          QPersonStats.create pStats
          pure pStats

    mkPersonStats personId = do
      now <- getCurrentTime
      return
        DPS.PersonStats
          { personId = personId,
            userCancelledRides = 0,
            driverCancelledRides = 0,
            completedRides = 0,
            weekendRides = 0,
            weekdayRides = 0,
            offPeakRides = 0,
            eveningPeakRides = 0,
            morningPeakRides = 0,
            weekendPeakRides = 0,
            referralCount = 0,
            createdAt = now,
            updatedAt = now,
            ticketsBookedInEvent = Just 0,
            referralAmountPaid = 0,
            referralEarnings = 0,
            referredByEarnings = 0,
            validActivations = 0,
            referredByEarningsPayoutStatus = Nothing,
            backlogPayoutStatus = Nothing,
            backlogPayoutAmount = 0,
            isBackfilled = Just False
          }

    getExpirationSeconds timeDiffFromUtc = do
      currentUtcTime <- getCurrentTime
      let localTime = addUTCTime (KUT.secondsToNominalDiffTime timeDiffFromUtc) currentUtcTime
          nextLocalMidnight = UTCTime (addDays 1 (utctDay localTime)) 0
          secondsUntilExpiration = round $ diffUTCTime nextLocalMidnight localTime
      pure secondsUntilExpiration

    setPayoutCountForReferree personId dailyPayoutCount = do
      expirationPeriodForDay <- getExpirationSeconds riderConfig.timeDiffFromUtc
      let dailyPayoutCountKey = getDailyPayoutCountKey personId
          monthlyPayoutCountKey = getMonthlyPayoutKey personId
      Redis.setExp dailyPayoutCountKey (dailyPayoutCount + 1) expirationPeriodForDay
      SWC.incrementByValue 1 monthlyPayoutCountKey SW.SlidingWindowOptions {period = 1, periodType = SW.Months}

    sendPNToPerson person oldCustomer =
      when (isNothing person.payoutVpa) $ do
        let pnKey =
              if oldCustomer
                then RiderPush_Referral_RewardAddVpa
                else RiderPush_Referral_ReferredByRewardAddVpa
        mbMerchantPN <- CPN.findMatchingMerchantPNInRideFlowByKey merchantOperatingCityId pnKey Nothing Nothing person.language []
        whenJust mbMerchantPN $ \merchantPN -> do
          let entityData = Notify.NotifReq {title = merchantPN.title, message = merchantPN.body}
          Notify.notifyPersonOnEvents person entityData merchantPN.fcmNotificationType (Just merchantPN.notificationCategory)

payoutProcessingLockKey :: Text -> Text
payoutProcessingLockKey personId = "Payout:Processing:PersonId" <> personId

getDailyPayoutCountKey :: Text -> Text
getDailyPayoutCountKey personId = "Payout:Daily:PId" <> personId

driverReferredRiderPayoutLockKey :: Text -> Text
driverReferredRiderPayoutLockKey personId = "Payout:D2RReferredBy:PId-" <> personId

getMonthlyPayoutKey :: Text -> Text
getMonthlyPayoutKey personId = "Payout:Monthly:PId-" <> personId

sendRideBookingDetailsViaWhatsapp ::
  ( CacheFlow m r,
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    HasKafkaProducer r
  ) =>
  Id DPerson.Person ->
  DRide.Ride ->
  DRB.Booking ->
  DRC.RiderConfig ->
  m ()
sendRideBookingDetailsViaWhatsapp personId ride booking riderConfig = do
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
  countryCode <- person.mobileCountryCode & fromMaybeM (PersonFieldNotPresent "mobileCountryCode")
  bookings <- QRB.findAllByTransactionId booking.transactionId
  let phoneNumber = countryCode <> mobileNumber
      trackLink = Notify.buildTrackingUrl ride.id [("vp", "shareRide")] riderConfig.trackingShortUrlPattern
      messageKey = bool DMM.WHATSAPP_CALL_BOOKING_FLOW_DETAILS_MESSAGE DMM.WHATSAPP_CALL_BOOKING_REALLOCATED_RIDE_DETAILS_MESSAGE (length bookings > 1)
  trackingUrl <- MessageBuilder.shortenTrackingUrl Nothing trackLink
  merchantMessage <- CMM.findByMerchantOperatingCityIdAndMessageKeyLanguage person.merchantOperatingCityId messageKey person.language (Just booking.configInExperimentVersions) >>= fromMaybeM (MerchantMessageNotFound person.merchantOperatingCityId.getId (show messageKey))
  rideDriverMobileNumber <- getDriverMobileNumber ride >>= fromMaybeM (RideFieldNotPresent "driverMobileNumber")
  let driverNumber = (fromMaybe "+91" ride.driverMobileCountryCode) <> rideDriverMobileNumber
      fare = show booking.estimatedTotalFare.amount
  result <- Whatsapp.whatsAppSendMessageWithTemplateIdAPI person.merchantId person.merchantOperatingCityId (Whatsapp.SendWhatsAppMessageWithTemplateIdApIReq phoneNumber merchantMessage.templateId [Just driverNumber, Just ride.vehicleNumber, Just fare, Just ride.otp, Just trackingUrl, Just riderConfig.appUrl] Nothing Nothing merchantMessage.mediaUrl) -- Accepts at most 7 variables using GupShup
  when (result._response.status /= "success") $ throwError (InternalError "Unable to send Dashboard Ride Booking Details Whatsapp message")

sendBookingCancelledMessageViaWhatsapp ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    HasKafkaProducer r
  ) =>
  Id DPerson.Person ->
  DRC.RiderConfig ->
  m ()
sendBookingCancelledMessageViaWhatsapp personId riderConfig = do
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
  countryCode <- person.mobileCountryCode & fromMaybeM (PersonFieldNotPresent "mobileCountryCode")
  let phoneNumber = countryCode <> mobileNumber
      messageKey = DMM.WHATSAPP_CALL_BOOKING_CANCELLED_RIDE_MESSAGE
  merchantMessage <- CMM.findByMerchantOperatingCityIdAndMessageKeyLanguage person.merchantOperatingCityId messageKey person.language Nothing >>= fromMaybeM (MerchantMessageNotFound person.merchantOperatingCityId.getId (show messageKey))
  result <- Whatsapp.whatsAppSendMessageWithTemplateIdAPI person.merchantId person.merchantOperatingCityId (Whatsapp.SendWhatsAppMessageWithTemplateIdApIReq phoneNumber merchantMessage.templateId [Just riderConfig.appUrl] Nothing Nothing merchantMessage.mediaUrl) -- Accepts at most 7 variables using GupShup
  when (result._response.status /= "success") $ throwError (InternalError "Unable to send Dashboard Cancelled Booking Whatsapp message")

updateAndNotifyDriverArrivalStatus :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r, MonadFlow m, ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => DRB.Booking -> DRide.Ride -> DRide.DriverArrivalStatus -> m ()
updateAndNotifyDriverArrivalStatus booking ride newStatus =
  Redis.withWaitAndLockRedisWithTimeout (driverArrivalStatusLockKey ride.id.getId) 5 30 50000 $ do
    freshRide <- QRideLite.findByIdLite ride.id >>= fromMaybeM (RideDoesNotExist ride.id.getId)
    let isHigherStatus = maybe True (newStatus >) freshRide.driverArrivalStatus
    when (freshRide.status /= DRide.INPROGRESS && isHigherStatus) $ do
      void $ QRide.updateDriverArrivalStatus (Just newStatus) ride.id
      -- Both LTS's automatic arrival and the BPP's arrival on_update land here, so the multimodal leg follows either.
      -- Caught so a leg failure can't cost the rider the notification below: the status is already saved, so a redelivery wouldn't send it.
      let trackingStatus = case newStatus of
            DRide.DRIVER_ON_THE_WAY -> JMState.Arriving
            DRide.DRIVER_REACHING -> JMState.AlmostArrived
            DRide.DRIVER_REACHED -> JMState.Arrived
      legResult <- withTryCatch "updateAndNotifyDriverArrivalStatus:journeyLeg" $ do
        now <- getCurrentTime
        mbJourneyLeg <- QJL.findByLegSearchId (Just booking.transactionId)
        whenJust mbJourneyLeg $ \journeyLeg -> JMState.setJourneyLegTrackingStatus journeyLeg Nothing trackingStatus now
      case legResult of
        Left err -> logError $ "journey leg arrival status update failed for ride " <> ride.id.getId <> ": " <> show err
        Right _ -> pure ()
      case newStatus of
        DRide.DRIVER_ON_THE_WAY -> Notify.notifyDriverOnTheWay booking.riderId booking.tripCategory ride
        DRide.DRIVER_REACHING -> Notify.notifyDriverReaching booking.riderId booking.tripCategory ride
        DRide.DRIVER_REACHED -> Notify.notifyDriverHasReached booking.riderId booking.tripCategory ride

driverArrivalStatusLockKey :: Text -> Text
driverArrivalStatusLockKey rideId = "Ride:DriverArrivalStatus:Lock:" <> rideId

-- | A shared-route seat's ride on a BPP ride is looked up and made under this lock ('rideAssignedReqHandler').
seatRideLockKey :: Id DRB.Booking -> Id DRide.BPPRide -> Text
seatRideLockKey bookingId bppRideId = "SharedRoute:SeatRide:Lock:" <> bookingId.getId <> ":" <> bppRideId.getId

createRecentLocationForTaxi :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> m ()
createRecentLocationForTaxi booking = do
  now <- getCurrentTime
  let mbToLocation = case booking.bookingDetails of
        DRB.OneWayDetails details -> Just details.toLocation
        DRB.RentalDetails _ -> Nothing
        -- No recent-location entry for EasyBooking either — no destination to record.
        DRB.EasyBookingDetails _ -> Nothing
        DRB.DriverOfferDetails details -> Just details.toLocation
        DRB.OneWaySpecialZoneDetails details -> Just details.toLocation
        DRB.InterCityDetails details -> Just details.toLocation
        DRB.AmbulanceDetails details -> Just details.toLocation
        DRB.DeliveryDetails details -> Just details.toLocation
        DRB.MeterRideDetails details -> details.toLocation

  whenJust mbToLocation $ \toLocation -> do
    let address' =
          Text.intercalate ", " $
            catMaybes
              [ toLocation.address.title,
                toLocation.address.building,
                toLocation.address.street,
                toLocation.address.city,
                toLocation.address.state,
                toLocation.address.country
              ]
        -- Generate geohash with precision of ~100 meters (precision level 6)
        toGeohash = Text.pack <$> Geohash.encode 6 (toLocation.lat, toLocation.lon)
        fromGeohash = Text.pack <$> Geohash.encode 6 (booking.fromLocation.lat, booking.fromLocation.lon)

    -- Search for existing recent location with same geohash and entity type
    mbExistingLocation <- SQRL.findByRiderIdAndGeohashAndEntityType booking.riderId toGeohash fromGeohash DTRL.TAXI
    case mbExistingLocation of
      Just existingLocation -> do
        -- If found, increase frequency
        SQRL.increaceFrequencyById existingLocation.id booking.estimatedTotalFare.amount
      Nothing -> do
        -- If not found, create new recent location
        uuid <- generateGUID
        let recentLocation =
              DTRL.RecentLocation
                { DTRL.address = Just address',
                  DTRL.entityType = DTRL.TAXI,
                  DTRL.frequency = 1,
                  DTRL.fromStopCode = Nothing,
                  DTRL.id = uuid,
                  DTRL.toLatLong = LatLong toLocation.lat toLocation.lon,
                  DTRL.merchantOperatingCityId = booking.merchantOperatingCityId,
                  DTRL.riderId = booking.riderId,
                  DTRL.routeCode = Nothing,
                  DTRL.toStopCode = Nothing,
                  DTRL.fromLatLong = Just $ LatLong booking.fromLocation.lat booking.fromLocation.lon,
                  DTRL.createdAt = now,
                  DTRL.updatedAt = now,
                  DTRL.fare = Just booking.estimatedTotalFare.amount,
                  DTRL.toGeohash = toGeohash,
                  DTRL.fromGeohash = fromGeohash
                }
        SQRL.create recentLocation

getRideAndBooking :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, CoreMetrics m) => Id DRB.BPPBooking -> Text -> m (DRide.Ride, DRB.Booking)
getRideAndBooking bppBookingId transactionId = do
  mBooking <- QRB.findByBPPBookingId bppBookingId
  booking <- case mBooking of
    Nothing -> do
      logInfo $ "Booking not found for bppBookingId: " <> bppBookingId.getId
      QRB.findByTransactionId transactionId >>= fromMaybeM (BookingDoesNotExist $ "TransactionId: " <> transactionId)
    Just booking -> return booking
  -- findOneByBookingId (createdAt DESC, limit 1) not findByRBId (unordered): a BPP single-booking reallocation reuses one booking across multiple rides, and the unordered pick was nondeterministic between the cancelled old ride and the live new one.
  ride <- QRide.findOneByBookingId booking.id >>= fromMaybeM (RideDoesNotExist $ "bookingId: " <> bppBookingId.getId)
  return (ride, booking)
