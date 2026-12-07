{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Ride
  ( DriverRideListRes (..),
    OTPRideReq (..),
    ArrivedAtPickupReq (..),
    ArrivalStage (..),
    UploadOdometerReq (..),
    UploadOdometerResp (..),
    DeliveryImageUploadReq (..),
    StopAction (..),
    listDriverRides,
    getDriverRideById,
    resolveCallingNumber,
    effectiveCallingOption,
    mayDialDirectly,
    arrivedAtPickup,
    activateScheduledRideAtPickup,
    ScheduledRideActivator (..),
    arrivedAtDestination,
    startReturnTrip,
    otpRideCreate,
    arrivedAtStop,
    stopAction,
    uploadOdometerReading,
    uploadDeliveryImage,
    setDriverGpsTurnedOff,
  )
where

import qualified AWS.S3 as S3
import qualified Data.ByteString as BS
import qualified Data.HashMap.Strict as HM hiding (filter)
import Data.List (findIndex, sortOn)
import Data.Ord
import qualified Data.Text as T hiding (count, map)
import qualified Data.Text as Text
import Data.Time (Day)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Action.Internal.RideRun as RideRunInternal
import qualified Domain.Action.Internal.ViolationDetection as VID
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Action.UI.RideDetails as RD
import qualified Domain.Types as DTrip
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.DriverInformation as DDI
import qualified Domain.Types.FarePolicy as Fields
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.OnUpdate (RentalStop (..))
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.StopInformation as DSI
import qualified Domain.Types.TransporterConfig as DTC
import Domain.Types.Trip (isInterCityTrip, isRentalTrip, isRideOtpTrip)
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.VehicleServiceTier as Fields
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude (withFile)
import EulerHS.Types (base64Encode)
import GHC.IO.Handle (hFileSize)
import GHC.IO.IOMode (IOMode (..))
import qualified IssueManagement.Domain.Types.MediaFile as MediaFile
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.External.Maps (HasCoordinates (getCoordinates))
import Kernel.External.Maps.Types
import qualified Kernel.External.Types as L
import Kernel.Prelude
import Kernel.ServantMultipart
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Domain as Domain
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Types.SpecialLocation as SL
import qualified SharedLogic.AirportEntryFee as AirportEntryFee
import qualified SharedLogic.Allocator as Alloc
import qualified SharedLogic.Allocator.Jobs.ScheduledRides.ScheduledRideAssignedOnUpdate as ScheduledRideAssignedOnUpdate
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.CallBAP as BP
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.FleetEngine as FleetEngine
import SharedLogic.Ride
import qualified SharedLogic.SharedRun.Corporate as CorporateRun
import qualified SharedLogic.SharedRun.Session as RunSession
import SharedLogic.Subscription.BillingModel (isExemptFromPostpaidDuesFlag)
import Storage.Beam.IssueManagement ()
import qualified Storage.CachedQueries.BapMetadata as CQSM
import qualified Storage.CachedQueries.Exophone as CQExophone
import Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.Overlay as CMP
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FleetDriverAssociation as FDV
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.Location as QLoc
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Rating as QR
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRD
import Storage.Queries.RiderDetails as QRID
import qualified Storage.Queries.StopInformation as QSI
import Storage.Queries.Vehicle as QVeh
import qualified Text.Read as TR (read)
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as TN
import TransactionLogs.Types

data DeliveryImageUploadReq = DeliveryImageUploadReq
  { file :: FilePath,
    reqContentType :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance FromMultipart Tmp DeliveryImageUploadReq where
  fromMultipart form = do
    DeliveryImageUploadReq
      <$> fmap fdPayload (lookupFile "file" form)
      <*> fmap fdFileCType (lookupFile "file" form)

instance ToMultipart Tmp DeliveryImageUploadReq where
  toMultipart deliveryImageUploadReq =
    MultipartData
      []
      [FileData "file" (T.pack deliveryImageUploadReq.file) "" (deliveryImageUploadReq.file)]

newtype DeliveryImageUploadRes = DeliveryImageUploadRes
  { fileId :: Id MediaFile.MediaFile
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StopAction = DEPART | ARRIVE
  deriving stock (Eq, Show, Generic, Ord)

data UploadOdometerReq = UploadOdometerReq
  { file :: FilePath,
    reqContentType :: Text,
    fileType :: S3.FileType
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance FromMultipart Tmp UploadOdometerReq where
  fromMultipart form = do
    UploadOdometerReq
      <$> fmap fdPayload (lookupFile "file" form)
      <*> fmap fdFileCType (lookupFile "file" form)
      <*> fmap (TR.read . T.unpack) (lookupInput "fileType" form)

instance ToMultipart Tmp UploadOdometerReq where
  toMultipart uploadOdometerReq =
    MultipartData
      [Input "fileType" (show uploadOdometerReq.fileType)]
      [FileData "file" (T.pack uploadOdometerReq.file) "" (uploadOdometerReq.file)]

newtype UploadOdometerResp = UploadOdometerResp
  { fileId :: Id MediaFile.MediaFile
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CoinsEarned = CoinsEarned
  { coins :: Int,
    eventType :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data OTPRideReq = OTPRideReq
  { specialZoneOtpCode :: Text,
    point :: LatLong,
    odometer :: Maybe DRide.OdometerReading
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- NEAR tells the rider the driver is at pickup without starting waiting charges;
-- ARRIVED (or no stage, from older apps) is the arrival that records driverArrivalTime.
data ArrivalStage = NEAR | ARRIVED
  deriving (Eq, Show, Generic, FromJSON, ToJSON, ToSchema)

data ArrivedAtPickupReq = ArrivedAtPickupReq
  { lat :: Double,
    lon :: Double,
    stage :: Maybe ArrivalStage
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DriverRideListRes = DriverRideListRes
  { list :: [RideCommon.DriverRideRes]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

listDriverRides ::
  Id DP.Person ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  Maybe Integer ->
  Maybe Integer ->
  Maybe Bool ->
  [DRide.RideStatus] ->
  Maybe Day ->
  Maybe Text ->
  Maybe Int ->
  Maybe Bool ->
  Flow DriverRideListRes
listDriverRides driverId mocId mbLimit mbOffset mbOnlyActive rideStatuses mbDay mbFleetOwnerId mbNumOfDays mbFinanceData = do
  driverInfo <- runInReplica $ QDI.findById driverId >>= fromMaybeM (DriverNotFound driverId.getId)
  driverPerson <- runInReplica $ QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let driverLanguage = fromMaybe L.ENGLISH driverPerson.language
      rideEarningsEnabled = mbFinanceData == Just True
  transporterConfig <- case mocId of
    Just id -> getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = id.getId}) Nothing
    Nothing -> pure Nothing
  mbEarningsLabels <- if rideEarningsEnabled then Just <$> RideCommon.fetchEarningsLabels driverPerson.merchantOperatingCityId driverLanguage else pure Nothing
  cityTransporterConfig <- maybe (getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = driverPerson.merchantOperatingCityId.getId}) Nothing) (pure . Just) transporterConfig
  let timeDiffFromUtc = maybe 19800 (.timeDiffFromUtc) cityTransporterConfig
  rides <- case (driverInfo.onRide, mbOnlyActive) of
    (True, Just True) -> QRide.getActiveBookingAndRideByDriverId driverId
    (False, Just True) -> return []
    _ -> QRide.findAllByDriverId driverId mbLimit mbOffset mbOnlyActive rideStatuses mbDay mbNumOfDays timeDiffFromUtc

  driverRideLis <- forM rides $ buildDriverRideResItem (mbOnlyActive == Just True) driverId driverInfo driverLanguage mbEarningsLabels transporterConfig
  filteredRides <- case mbFleetOwnerId of
    Just fleetOwnerId -> do
      isFleetDriver <- FDV.findByDriverIdAndFleetOwnerId driverId fleetOwnerId True
      unless (isJust isFleetDriver) $ throwError (InvalidRequest "Driver is not the  part of this fleet")
      return $ filter (\ride -> ride.fleetOwnerId == (Just fleetOwnerId)) driverRideLis
    Nothing -> return driverRideLis
  pure DriverRideListRes {list = sortOn (Down . (.bookingType)) filteredRides}

getDriverRideById ::
  Id DP.Person ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  Id DRide.Ride ->
  Maybe Bool ->
  Flow RideCommon.DriverRideRes
getDriverRideById driverId mocId rideId mbFinanceData = do
  driverInfo <- runInReplica $ QDI.findById driverId >>= fromMaybeM (DriverNotFound driverId.getId)
  driverPerson <- runInReplica $ QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let driverLanguage = fromMaybe L.ENGLISH driverPerson.language
      rideEarningsEnabled = mbFinanceData == Just True
  transporterConfig <- case mocId of
    Just id -> getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = id.getId}) Nothing
    Nothing -> pure Nothing
  mbEarningsLabels <- if rideEarningsEnabled then Just <$> RideCommon.fetchEarningsLabels driverPerson.merchantOperatingCityId driverLanguage else pure Nothing
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (ride.driverId == driverId) $ throwError (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  buildDriverRideResItem True driverId driverInfo driverLanguage mbEarningsLabels transporterConfig (ride, booking)

buildDriverRideResItem ::
  Bool ->
  Id DP.Person ->
  DDI.DriverInformation ->
  L.Language ->
  Maybe RideCommon.EarningsLabels ->
  Maybe DTC.TransporterConfig ->
  (DRide.Ride, DRB.Booking) ->
  Flow RideCommon.DriverRideRes
buildDriverRideResItem fetchSharedRunPassengers driverId driverInfo driverLanguage mbEarningsLabels transporterConfig (ride, booking) = do
  rideDetail <- runInReplica $ QRD.findById ride.id >>= fromMaybeM (VehicleNotFound driverId.getId)
  rideRating <- runInReplica $ QR.findRatingForRide ride.id
  driverNumber <- RD.getDriverNumber rideDetail
  mbExophone <- listToMaybe <$> getConfig (ExophoneDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, phoneNumber = Just booking.primaryExophone, callService = Nothing, exophoneType = Nothing}) (Just (maybeToList <$> CQExophone.findByPrimaryPhone booking.merchantOperatingCityId booking.primaryExophone))
  bapMetadata <- CQSM.findBySubscriberIdAndDomain (Id booking.bapId) Domain.MOBILITY
  callingOption <- maybe (pure DTC.AnonymousCall) effectiveCallingOption transporterConfig
  resolvedCalling <- resolveCallingNumber booking ride callingOption (RideCommon.mkExoPhone mbExophone booking)
  isValueAddNP <- CQVAN.isValueAddNP booking.bapId
  stopsInfo <- if (fromMaybe False ride.hasStops) then QSI.findAllByRideId ride.id else return []
  let goHomeReqId = ride.driverGoHomeRequestId
  -- arrivedAtPickup decides with the booking city's config, so the flag shown for this ride must come from there too, not the city the request came from.
  bookingCityConfig <-
    if ((.merchantOperatingCityId) <$> transporterConfig) == Just booking.merchantOperatingCityId
      then pure transporterConfig
      else getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
  RideCommon.mkDriverRideRes driverLanguage mbEarningsLabels rideDetail driverNumber rideRating mbExophone (ride, booking) bapMetadata goHomeReqId (Just driverInfo) isValueAddNP stopsInfo resolvedCalling (transporterConfig >>= DTC.showRoutePerRequest) (bookingCityConfig >>= DTC.enableManualArrival)
    >>= RideCommon.withSharedRunPassengers fetchSharedRunPassengers ride booking
    >>= RideCommon.withRideRunPassengers fetchSharedRunPassengers ride booking

arrivedAtPickup :: (EncFlow m r, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, HasShortDurationRetryCfg r c, HasFlowEnv m r '["nwAddress" ::: BaseUrl], HasHttpClientOptions r c, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools], HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig], HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl], Hedis.HedisLTSFlowEnv r, Alloc.SchedulerJobFlow r) => Id DRide.Ride -> ArrivedAtPickupReq -> m APISuccess
arrivedAtPickup rideId req = do
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (isValidRideStatus (ride.status)) $ throwError $ RideInvalidStatus ("The ride has already started." <> Text.pack (show ride.status))
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  let pickupLoc = getCoordinates booking.fromLocation
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  let distance = distanceBetweenInMeters (LatLong req.lat req.lon) pickupLoc
      isManualArrival = fromMaybe False transporterConfig.enableManualArrival
  -- With manual arrival the driver's slide is the source of truth: the customer may have walked to the driver, who is then outside the threshold but must still be able to arrive and start the ride. NEAR still means "within the pickup radius", so it keeps the check.
  unless ((isManualArrival && req.stage /= Just NEAR) || distance < transporterConfig.arrivedPickupThreshold) $ throwError $ DriverNotAtPickupLocation ride.driverId.getId
  let markArrived = do
        now <- getCurrentTime
        -- Notify the BAP BEFORE committing driverArrivalTime: with the write first, a
        -- failed on_update makes the driver's retry a silent no-op (flag already set)
        -- and the customer never learns the driver arrived. Notify-then-write keeps the
        -- retry meaningful; the BAP-side arrival handler is idempotent on redelivery.
        BP.sendDriverArrivalUpdateToBAP booking ride (Just now)
        QRide.updateArrival rideId now
        -- Extra Fare Mitigation warning --
        -- DEPRECATED, do not set: the flag is set only by the old extra-fare system, which runs only if
        -- transporter_config.issue_breach_config is set (it must stay unset). Extra fare now sends its
        -- overlays from its events rulebook. To be removed after the events window is live.
        driverInfo <- runInReplica $ QDI.findById ride.driverId >>= fromMaybeM (DriverNotFound ride.driverId.getId)
        when (fromMaybe False driverInfo.extraFareMitigationFlag) $ fork "Extra Fare Mitigation Warning" $ notifyDriverOnExtraFareWarning ride.driverId ride.merchantOperatingCityId
  unless (isJust ride.driverArrivalTime) $
    case req.stage of
      -- Tells the rider only: driverArrivalTime (and so waiting charges) waits for the ARRIVED call.
      Just NEAR -> fork "Driver Near Pickup Update To BAP" $ BP.sendDriverNearPickupUpdateToBAP booking ride
      Just ARRIVED -> markArrived
      Nothing -> markArrived

  pure Success
  where
    isValidRideStatus status = status == DRide.NEW

    notifyDriverOnExtraFareWarning driverId moCityId = do
      driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      mbVehicle <- QVeh.findById driverId
      let mbVehicleCategory = mbVehicle >>= (.category)
      overlay <- CMP.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory moCityId "EXTRA_FARE_MITIGATION_WARNING" L.ENGLISH Nothing mbVehicleCategory Nothing >>= fromMaybeM (OverlayKeyNotFound "EXTRA_FARE_MITIGATION_WARNING")
      TN.sendOverlay moCityId driver $ TN.mkOverlayReq overlay
      QDI.updateExtraFareMitigation (Just False) driverId

data ScheduledRideActivator
  = DriverActivator (Id DP.Person)
  | DashboardActivator (Id DM.Merchant) (Id DMOC.MerchantOperatingCity)

activateScheduledRideAtPickup ::
  ScheduledRideActivator ->
  Id DRide.Ride ->
  LatLong ->
  Flow APISuccess
activateScheduledRideAtPickup activator rideId driverLocation = do
  (ride', booking, driver, vehicle, transporterConfig) <- validateScheduledRideActivationAtPickup activator rideId driverLocation
  -- a ride run takes back the OTP-less choice its anchor made at confirm; any other ride is unchanged
  ride <- RideCommon.applyRideRunOtpLessAtActivation ride'
  ScheduledRideAssignedOnUpdate.activateScheduledRide ride.driverId booking.id booking ride driver vehicle transporterConfig
  pure Success

validateScheduledRideActivationAtPickup ::
  ScheduledRideAssignedOnUpdate.ScheduledRideAssignedOnUpdateFlow m r c =>
  ScheduledRideActivator ->
  Id DRide.Ride ->
  LatLong ->
  m (DRide.Ride, DRB.Booking, DP.Person, DVeh.Vehicle, DTC.TransporterConfig)
validateScheduledRideActivationAtPickup activator rideId driverLocation = do
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  -- ownership before status, so a ride outside the caller's scope reads as missing instead of leaking its state
  case activator of
    DriverActivator driverId ->
      unless (ride.driverId == driverId) $ throwError (RideDoesNotExist rideId.getId)
    DashboardActivator merchantId merchantOpCityId ->
      unless (booking.providerId == merchantId && booking.merchantOperatingCityId == merchantOpCityId) $ throwError (RideDoesNotExist rideId.getId)
  unless (ride.status == DRide.UPCOMING) $ throwError $ RideInvalidStatus ("Scheduled ride should be upcoming. Current status: " <> Text.pack (show ride.status))
  unless booking.isScheduled $ throwError $ InvalidRequest "Only scheduled rides can be activated"
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  -- no window configured means the driver may activate any time they are at pickup
  whenJust transporterConfig.scheduledRideConfig.driverActivationWindow $ \activationWindow -> do
    now <- getCurrentTime
    let earliestActivationTime = addUTCTime (negate $ secondsToNominalDiffTime activationWindow) booking.startTime
    when (now < earliestActivationTime) $ throwError $ ScheduledRideActivationTooEarly earliestActivationTime
  let pickupLoc = getCoordinates booking.fromLocation
      distance = distanceBetweenInMeters driverLocation pickupLoc
  unless (distance < transporterConfig.arrivedPickupThreshold) $ throwError $ DriverNotAtPickupLocation ride.driverId.getId
  driverInfo <- QDI.findById ride.driverId >>= fromMaybeM (DriverNotFound ride.driverId.getId)
  when driverInfo.onRide $ throwError $ ScheduledRideDriverOnAnotherRide ride.driverId.getId
  driver <- runInReplica $ QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  vehicle <- runInReplica $ QVeh.findById ride.driverId >>= fromMaybeM (VehicleNotFound ride.driverId.getId)
  pure (ride, booking, driver, vehicle, transporterConfig)

otpRideCreate :: DP.Person -> Text -> DRB.Booking -> Maybe Text -> Flow RideCommon.DriverRideRes
otpRideCreate driver otpCode booking clientId = do
  transporter <-
    QM.findById booking.providerId
      >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  vehicle <- QVeh.findById driver.id >>= fromMaybeM (VehicleNotFound driver.id.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  vehicleServiceTierItem <- getBookingVehicleServiceTierItem booking.vehicleServiceTier
  -- Only a spot ride (an OTP quote derived by 'addSpotRidePolicies') gets the spot checks; a native
  -- OTP ride keeps the normal ones. The quote's fare policy cached at search carries isDerived; a
  -- missing cache entry is taken as a spot ride.
  mbQuoteFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  let isSpotRide = isRideOtpTrip booking.tripCategory && maybe True (\fp -> fp.isDerived == Just True) mbQuoteFarePolicy
  if isSpotRide
    then do
      let isVehicleVariantNotAllowedForSpotRide = case vehicleServiceTierItem.spotRideAllowedVariants of
            Just spotAllowedVariants | not (null spotAllowedVariants) -> vehicle.variant `notElem` spotAllowedVariants
            _ -> vehicle.variant `notElem` vehicleServiceTierItem.allowedVehicleVariant
      when isVehicleVariantNotAllowedForSpotRide $ throwError $ InvalidRequest "Vehicle variant not allowed for spot ride"
    else do
      let isVehicleVariantNotAllowed = vehicle.variant `notElem` vehicleServiceTierItem.allowedVehicleVariant
      when isVehicleVariantNotAllowed $ throwError $ InvalidRequest "Wrong Vehicle Variant"
      let isVehicleServiceNotAllowed = booking.vehicleServiceTier `notElem` vehicle.selectedServiceTiers
      when isVehicleServiceNotAllowed $ throwError $ InvalidRequest "Wrong Vehicle Service Tier"
  when (booking.status `elem` [DRB.COMPLETED, DRB.CANCELLED]) $ throwError (BookingInvalidStatus $ show booking.status)
  driverInfo <- QDI.findById (cast driver.id) >>= fromMaybeM DriverInfoNotFound
  mFleetOwnerId <- QFDA.findByDriverId driver.id True
  mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwnerId driver.id ((.fleetOwnerId) <$> mFleetOwnerId)
  -- Postpaid-only dues gate: `subscribed` is never set for a prepaid driver, so applying it
  -- to them would block every OTP ride. Prepaid solvency is enforced by the wallet hold in
  -- initializeRide below, which is the authority for this ride's funding.
  -- Uses the same exemption as pooling rather than the explicit model alone, so a fleet
  -- driver under a prepaid merchant with a YATRI or null model is not admitted to the pool
  -- and then refused here. The live association is the right one to read: the ride does not
  -- exist yet, and initializeRide below is handed this very value.
  let isPrepaidEnabled = fromMaybe False transporter.prepaidSubscriptionAndWalletEnabled
  unless (isExemptFromPostpaidDuesFlag isPrepaidEnabled mbFinanceFleetOwnerId driverInfo.rideBillingModel) $
    unless (driverInfo.subscribed || isKaaliPeeliBooking booking) $ throwError DriverUnsubscribed
  unless (driverInfo.enabled || fromMaybe False transporterConfig.allowDisableDriverToTakeSpecialZoneRide) $ throwError DriverAccountDisabled
  when driverInfo.blocked $ throwError (DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason))
  unless booking.isDashboardRequest $ throwErrorOnRide transporterConfig.includeDriverCurrentlyOnRide driverInfo False
  now <- getCurrentTime
  AirportEntryFee.ensureDriverEnabledForAirportPickup booking.area now driverInfo
  -- Verify the driver has enough liability balance to cover the airport entry
  -- fee BEFORE creating the ride entity. Doing it here (instead of at StartRide)
  -- ensures we don't leave an orphan ride row when the balance is insufficient.
  AirportEntryFee.checkAirportEntryFeeBalanceBeforeStartRide (fromMaybe False transporterConfig.airportEntryFeeEnabled) driver.id booking
  (ride, rideDetails, _) <- initializeRide transporter driver booking (Just otpCode) Nothing clientId Nothing (mFleetOwnerId <&> (.fleetOwnerId) <&> Id) False False Nothing
  uBooking <- runInReplica $ QBooking.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId) -- in replica db we can have outdated value
  handle (errHandler uBooking transporter) $ BP.sendRideAssignedUpdateToBAP uBooking ride driver vehicle

  driverNumber <- RD.getDriverNumber rideDetails
  stopsInfo <- if (fromMaybe False ride.hasStops) then QSI.findAllByRideId ride.id else return []
  mbExophone <- listToMaybe <$> getConfig (ExophoneDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, phoneNumber = Just booking.primaryExophone, callService = Nothing, exophoneType = Nothing}) (Just (maybeToList <$> CQExophone.findByPrimaryPhone booking.merchantOperatingCityId booking.primaryExophone))
  bapMetadata <- CQSM.findBySubscriberIdAndDomain (Id booking.bapId) Domain.MOBILITY
  callingOption <- effectiveCallingOption transporterConfig
  resolvedCalling <- resolveCallingNumber booking ride callingOption (RideCommon.mkExoPhone mbExophone booking)
  isValueAddNP <- CQVAN.isValueAddNP booking.bapId
  RideCommon.mkDriverRideRes (fromMaybe L.ENGLISH driver.language) Nothing rideDetails driverNumber Nothing mbExophone (ride, booking) bapMetadata ride.driverGoHomeRequestId Nothing isValueAddNP stopsInfo resolvedCalling transporterConfig.showRoutePerRequest transporterConfig.enableManualArrival
  where
    errHandler uBooking transporter exc
      | Just BecknAPICallError {} <- fromException @BecknAPICallError exc = SBooking.cancelBooking uBooking (Just driver) transporter >> throwM exc
      | Just ExternalAPICallError {} <- fromException @ExternalAPICallError exc = SBooking.cancelBooking uBooking (Just driver) transporter >> throwM exc
      | otherwise = throwM exc

    getBookingVehicleServiceTierItem bookingServiceTier =
      CQVST.findByServiceTierTypeAndCityIdInRideFlow bookingServiceTier booking.merchantOperatingCityId (booking.area >>= SL.pickupSpecialZoneIdFromArea) >>= fromMaybeM (VehicleServiceTierNotFound (show bookingServiceTier))

arrivedAtStop :: Id DRide.Ride -> LatLong -> Flow APISuccess
arrivedAtStop rideId pt = do
  mbStopListRide <- findStopListRide rideId
  case mbStopListRide of
    Just (ride, booking) -> Success <$ arriveAtRentalStop ride booking Nothing pt
    Nothing -> arrivedAtBookedStop rideId pt

arrivedAtBookedStop :: Id DRide.Ride -> LatLong -> Flow APISuccess
arrivedAtBookedStop rideId pt = do
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  unless (isValidRideStatus ride.status) $ throwError $ RideInvalidStatus ("This ride " <> ride.id.getId <> " is not in progress" <> Text.pack (show ride.status))
  let ensureDriverAt stopLocId = do
        stopLoc <- runInReplica $ QLoc.findById stopLocId >>= fromMaybeM (InvalidRequest $ "Stop location doesn't exist for ride " <> ride.id.getId)
        let distance = distanceBetweenInMeters pt (LatLong stopLoc.lat stopLoc.lon)
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
        unless (distance < fromMaybe 500 transporterConfig.arrivedStopThreshold) $ throwError $ InvalidRequest ("Driver is not at stop location for ride " <> ride.id.getId)
  mbPendingBookedStop <- if isRentalTrip booking.tripCategory && ride.hasStops == Just True then findPendingBookedStop else pure Nothing
  case mbPendingBookedStop of
    -- Rentals have no per-stop waiting: arriving at a booked stop also departs it, so the driver moves straight to the next one.
    Just (stopLM, mbStopInfo) -> do
      when (isNothing mbStopInfo) $ do
        ensureDriverAt stopLM.locationId
        void $ bookedStopAction rideId pt stopLM.locationId ARRIVE
      bookedStopAction rideId pt stopLM.locationId DEPART
    Nothing -> do
      unless (isJust booking.stopLocationId) $ throwError (InvalidRequest $ "Can't find stop to be reached for ride " <> ride.id.getId)
      case booking.stopLocationId of
        Nothing -> throwError $ InvalidRequest ("No stop present to be reached for ride " <> ride.id.getId)
        Just nextStopId -> do
          ensureDriverAt nextStopId
          -- Notify BEFORE the write: updateStopArrival nulls stopLocationId, so with the
          -- old order a failed on_update made the driver's retry throw "No stop present"
          -- forever and the customer never learned the stop was reached.
          BP.sendStopArrivalUpdateToBAP booking ride driver vehicle
          QBooking.updateStopArrival booking.id
          pure Success
  where
    isValidRideStatus status = status == DRide.INPROGRESS

    findPendingBookedStop = do
      stopsLM <- QLM.getLatestStopsByEntityId rideId.getId
      stopsInfo <- QSI.findAllByRideId rideId
      let stopInfoOf lm = find (\stopInfo -> stopInfo.stopLocId == lm.locationId) stopsInfo
          isDeparted lm = maybe False (isJust . (.waitingTimeEnd)) (stopInfoOf lm)
      pure $ (\lm -> (lm, stopInfoOf lm)) <$> find (not . isDeparted) stopsLM

stopAction :: Id DRide.Ride -> LatLong -> Id DLoc.Location -> StopAction -> Flow APISuccess
stopAction rideId pt stopLocId action = do
  mbStopListRide <- findStopListRide rideId
  case (mbStopListRide, action) of
    (Just (ride, booking), ARRIVE) -> Success <$ arriveAtRentalStop ride booking (Just stopLocId) pt
    (Just (ride, _), DEPART) -> do
      isDeparted <- isRentalStopDeparted ride stopLocId
      if isDeparted then pure Success else bookedStopAction rideId pt stopLocId DEPART
    (Nothing, _) -> bookedStopAction rideId pt stopLocId action

findStopListRide :: Id DRide.Ride -> Flow (Maybe (DRide.Ride, DRB.Booking))
findStopListRide rideId = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  mbStopsVersion <- if isRentalTrip ride.tripCategory then RideCommon.getRentalStopsVersion ride.bookingId else pure Nothing
  if isJust mbStopsVersion
    then do
      booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      pure (Just (ride, booking))
    else pure Nothing

arriveAtRentalStop :: DRide.Ride -> DRB.Booking -> Maybe (Id DLoc.Location) -> LatLong -> Flow ()
arriveAtRentalStop ride booking mbStopLocationId point = do
  unless (ride.status == DRide.INPROGRESS) $
    throwError (RideInvalidStatus $ "This ride " <> ride.id.getId <> " is not in progress")
  stops <- RideCommon.getRentalStops ride.id
  (stopIndex, nextStop) <- find (isNothing . (.reachedAt) . snd) (zip [0 :: Int ..] stops) & fromMaybeM (InvalidRequest $ "No stop present to be reached for ride " <> ride.id.getId)
  whenJust mbStopLocationId $ \stopLocationId ->
    unless (stopLocationId == nextStop.location.id) $
      throwError (InvalidRequest $ "Only the next stop can be reached for ride " <> ride.id.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  let distance = distanceBetweenInMeters point (LatLong nextStop.location.lat nextStop.location.lon)
  unless (distance < fromMaybe 500 transporterConfig.arrivedStopThreshold) $
    throwError (InvalidRequest $ "Driver is not at stop location for ride " <> ride.id.getId)
  now <- getCurrentTime
  stopInfoId <- generateGUID
  QSI.create
    DSI.StopInformation
      { id = stopInfoId,
        stopLocId = nextStop.location.id,
        stopOrder = nextStop.order,
        waitingTimeStart = now,
        waitingTimeEnd = Just now,
        stopStartLatLng = point,
        stopEndLatLng = Just point,
        rideId = ride.id,
        createdAt = now,
        updatedAt = now,
        merchantOperatingCityId = Just ride.merchantOperatingCityId,
        merchantId = ride.merchantId
      }
  mbStopsVersion <- RideCommon.getRentalStopsVersion booking.id
  let newStops = map (\stop -> if stop.order == nextStop.order then stop {reachedAt = Just now} else stop) stops
      mbNext = find (isNothing . (.reachedAt)) newStops
      version = maybe 1 (+ 1) mbStopsVersion
  RideCommon.setRentalStopsVersion booking.id version
  QBooking.updateRentalStops booking.id ((.location.id.getId) <$> mbNext)
  let lastIntermediateIndex = length stops - 2
  when (stopIndex <= lastIntermediateIndex) $
    fork "rental stops: Fleet Engine arrival" $ do
      FleetEngine.notifyStopArrived ride.merchantOperatingCityId ride.id stopIndex
      FleetEngine.notifyStopDeparted ride.merchantOperatingCityId ride.id (if stopIndex < lastIntermediateIndex then Just (stopIndex + 1) else Nothing)
  fork "rental stops: send list to BAP" $ BP.sendStopsUpdatedToBAP booking ride version newStops

isRentalStopDeparted :: DRide.Ride -> Id DLoc.Location -> Flow Bool
isRentalStopDeparted ride stopLocationId = do
  unless (ride.status == DRide.INPROGRESS) $
    throwError (RideInvalidStatus $ "This ride " <> ride.id.getId <> " is not in progress")
  stopsInfo <- QSI.findAllByRideIdFromKVAndDB ride.id
  stopInfo <- find (\info -> info.stopLocId == stopLocationId) stopsInfo & fromMaybeM (InvalidRequest $ "Stop " <> stopLocationId.getId <> " has not been reached for ride " <> ride.id.getId)
  pure (isJust stopInfo.waitingTimeEnd)

bookedStopAction :: Id DRide.Ride -> LatLong -> Id DLoc.Location -> StopAction -> Flow APISuccess
bookedStopAction rideId pt stopLocId action = do
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  stopsLM <- QLM.getLatestStopsByEntityId rideId.getId
  unless (isValidRideStatus ride.status) $ throwError $ RideInvalidStatus ("This ride " <> ride.id.getId <> " is not in progress" <> Text.pack (show ride.status))
  when (null stopsLM) $ throwError $ InvalidRequest ("No stop present to be reached for ride " <> ride.id.getId)
  stopLM <- find (\lm -> lm.locationId == stopLocId) stopsLM & fromMaybeM (InvalidRequest $ "Stop location with Id " <> stopLocId.getId <> "doesn't exist for ride " <> ride.id.getId)
  stopsInfo <- QSI.findAllByRideId rideId
  now <- getCurrentTime
  appBackendBapInternal <- asks (.appBackendBapInternal)
  let currentStopFEIndex = fromMaybe 0 (findIndex (\lm -> lm.locationId == stopLocId) stopsLM)
  case action of
    DEPART -> do
      stopInfo <- find (\stop -> stop.stopLocId == stopLocId) stopsInfo & fromMaybeM (InvalidRequest ("Invalid Stop depart request with stopLocId" <> stopLocId.getId <> "for ride " <> ride.id.getId))
      QSI.updateByStopLocIdAndRideId (Just now) (Just pt) stopLocId rideId
      let request = CallBAPInternal.StopEventsReq CallBAPInternal.Depart rideId stopLM.order stopInfo.waitingTimeStart (Just now)
      -- a shared-route run has no rider-platform ride; its passengers follow the run through the manifest
      unless (DTrip.isSharedRouteTrip ride.tripCategory) $ void $ CallBAPInternal.stopEvents appBackendBapInternal.apiKey appBackendBapInternal.url request
      corporateStopEvent ride "STOP_DEPARTED"
      let mbNextStopFEIndex = if currentStopFEIndex + 1 < length stopsLM then Just (currentStopFEIndex + 1) else Nothing
      fork "FleetEngine:notifyStopDeparted" $
        FleetEngine.notifyStopDeparted ride.merchantOperatingCityId ride.id mbNextStopFEIndex
      pure Success
    ARRIVE -> do
      unless (isValidStopArrivedAction stopLM stopsInfo) $ throwError $ InvalidRequest ("Invalid Stop arrived request with stopLocId " <> stopLocId.getId <> "for ride " <> ride.id.getId)
      id <- generateGUID
      let stopInfo =
            DSI.StopInformation
              { stopLocId = stopLocId,
                stopOrder = stopLM.order,
                waitingTimeStart = now,
                waitingTimeEnd = Nothing,
                stopStartLatLng = pt,
                rideId = rideId,
                stopEndLatLng = Nothing,
                createdAt = now,
                updatedAt = now,
                id,
                merchantOperatingCityId = Just ride.merchantOperatingCityId,
                merchantId = ride.merchantId
              }
      QSI.create stopInfo
      let nowTs = floor $ utcTimeToPOSIXSeconds now
      VID.addReachedStop rideId stopLM.order pt nowTs
      let request = CallBAPInternal.StopEventsReq CallBAPInternal.Arrive rideId stopLM.order now Nothing
      unless (DTrip.isSharedRouteTrip ride.tripCategory) $ void $ CallBAPInternal.stopEvents appBackendBapInternal.apiKey appBackendBapInternal.url request
      corporateStopEvent ride "STOP_ARRIVED"
      fork "FleetEngine:notifyStopArrived" $
        FleetEngine.notifyStopArrived ride.merchantOperatingCityId ride.id currentStopFEIndex
      -- a shared-route run departs at once from a stop where nobody boards or alights: its passengers are read as the
      -- run's session; the first and last stops are the run's pickup and drop and never come through here
      when (DTrip.isSharedRouteTrip ride.tripCategory) $ do
        booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
        if CorporateRun.isCorporateRun booking
          then do
            -- a corporate run's employees are its ride run on the rider app: a stop none of them boards or alights at
            -- is departed at once; with nobody listed (or the rider app not answering) the driver handles the stop
            mbStop <- QLoc.findById stopLocId
            passengers <- RideCommon.fetchRideRunPassengers ride.id
            whenJust mbStop $ \stop ->
              unless (null passengers || any (usesStop stop) passengers) $
                void $ stopAction rideId pt stopLocId DEPART
          else do
            mbStopCode <- (>>= RunSession.stopCodeOf) <$> QLoc.findById stopLocId
            session <- RunSession.runSession ride
            whenJust mbStopCode $ \stopCode ->
              unless (RunSession.boardingAt stopCode session || RunSession.alightingAt stopCode session) $
                void $ stopAction rideId pt stopLocId DEPART
      pure Success
  where
    -- a stop skipped because a shared-run passenger left may lie ahead of the one being reached; it never blocks it
    isValidStopArrivedAction stopLM stopsInfo' =
      not (any (\stopInfo -> stopInfo.stopLocId == stopLM.locationId) stopsInfo')
        && all (\stopInfo -> RideRunInternal.isSkippedStop stopInfo || (stopInfo.stopOrder < stopLM.order && isJust stopInfo.waitingTimeEnd && isJust stopInfo.stopEndLatLng)) stopsInfo'
    -- isValidStopDepartedAction stopsInfo = do
    --   let stopInfo = find (\stop -> stop.stopLocId == stopLocId) stopsInfo
    --   isJust stopInfo
    isValidRideStatus status = status == DRide.INPROGRESS
    -- a corporate run's employees follow its stops on the rider app (SharedLogic.SharedRun.Corporate)
    corporateStopEvent ride event =
      when (DTrip.isSharedRouteTrip ride.tripCategory) $ do
        booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
        mbStop <- QLoc.findById stopLocId
        whenJust mbStop $ \stop -> CorporateRun.queueRunEvent booking (Just ride.id) event (Just (stop.lat, stop.lon)) Nothing
    -- an employee boards or alights at a stop when their pickup or drop is that GIMS stop (both come from GIMS)
    usesStop stop p =
      let near lat lon = distanceBetweenInMeters (LatLong stop.lat stop.lon) (LatLong lat lon) <= 50
       in near p.pickupLat p.pickupLon || near p.dropLat p.dropLon

uploadOdometerReading ::
  Id DMOC.MerchantOperatingCity ->
  Id DRide.Ride ->
  UploadOdometerReq ->
  Flow UploadOdometerResp
uploadOdometerReading merchantOpCityId rideId UploadOdometerReq {..} = do
  contentType <- validateContentType
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  fileSize <- L.runIO $ withFile file ReadMode hFileSize
  when (fileSize > fromIntegral config.mediaFileSizeUpperLimit) $
    throwError $ FileSizeExceededError (show fileSize)
  mediaFile <- L.runIO $ base64Encode <$> BS.readFile file
  filePath <- S3.createFilePath "odometer-reading/" ("rideId-" <> rideId.getId) fileType contentType
  let fileUrl =
        config.mediaFileUrlPattern
          & T.replace "<DOMAIN>" "issue"
          & T.replace "<FILE_PATH>" filePath
  fileEntity <- mkOdometerMediaEntry fileUrl filePath
  QMediaFile.create fileEntity
  fork "S3 Put Odometer Reading File" $
    ( do
        S3.put (T.unpack filePath) mediaFile
        QMediaFile.updateStatusById MediaFile.COMPLETED fileEntity.id
    )
      `catch` \(e :: SomeException) -> do
        logError $ "S3 upload failed for odometer media file " <> fileEntity.id.getId <> ": " <> show e
        QMediaFile.updateStatusById MediaFile.FAILED fileEntity.id
  return $ UploadOdometerResp {fileId = cast fileEntity.id}
  where
    validateContentType = do
      case fileType of
        S3.Audio | reqContentType == "audio/wave" -> pure "wav"
        S3.Audio | reqContentType == "audio/mpeg" -> pure "mp3"
        S3.Audio | reqContentType == "audio/mp4" -> pure "mp4"
        S3.Image | reqContentType == "image/png" -> pure "png"
        S3.Image | reqContentType == "image/jpeg" -> pure "jpg"
        _ -> throwError $ FileFormatNotSupported reqContentType

    mkOdometerMediaEntry url fp = do
      id <- generateGUID
      now <- getCurrentTime
      return $
        MediaFile.MediaFile
          { id,
            _type = fileType,
            url = url,
            s3FilePath = Just fp,
            status = Just MediaFile.PENDING,
            fileHash = Nothing,
            name = Nothing,
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }

uploadDeliveryImage ::
  Id DMOC.MerchantOperatingCity ->
  Id DRide.Ride ->
  DeliveryImageUploadReq ->
  Flow APISuccess
uploadDeliveryImage merchantOpCityId rideId DeliveryImageUploadReq {..} = do
  contentType <- validateContentType
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (ride.status == DRide.NEW) $ throwError $ InvalidRequest "Cannot upload image due to unexpected ride status"
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  fileSize <- L.runIO $ withFile file ReadMode hFileSize
  when (fileSize > fromIntegral config.mediaFileSizeUpperLimit) $
    throwError $ FileSizeExceededError (show fileSize)
  mediaFile <- L.runIO $ base64Encode <$> BS.readFile file
  filePath <- S3.createFilePath "delivery/" ("rideId-" <> rideId.getId) S3.Image contentType
  let fileUrl =
        config.mediaFileUrlPattern
          & T.replace "<DOMAIN>" "issue"
          & T.replace "<FILE_PATH>" filePath
  now <- getCurrentTime
  fileEntity <- mkDeliveryMediaEntry fileUrl filePath now
  QMediaFile.create fileEntity
  fork "S3 Put Delivery Image File" $
    ( do
        S3.put (T.unpack filePath) mediaFile
        QMediaFile.updateStatusById MediaFile.COMPLETED fileEntity.id
    )
      `catch` \(e :: SomeException) -> do
        logError $ "S3 upload failed for delivery media file " <> fileEntity.id.getId <> ": " <> show e
        QMediaFile.updateStatusById MediaFile.FAILED fileEntity.id
  let deliveryFileIds = fromMaybe [fileEntity.id] (ride.deliveryFileIds <&> (\dFileIds -> dFileIds ++ [fileEntity.id]))
  QRide.updateDeliveryFileIds rideId deliveryFileIds now
  BP.notfyDeliveryImageUploadedToBAP booking ride
  return Success
  where
    validateContentType = do
      case reqContentType of
        "image/png" -> pure "png"
        "image/jpeg" -> pure "jpg"
        _ -> throwError $ FileFormatNotSupported reqContentType

    mkDeliveryMediaEntry url fp now = do
      id <- generateGUID
      return $
        MediaFile.MediaFile
          { id,
            _type = S3.Image,
            url = url,
            s3FilePath = Just fp,
            status = Just MediaFile.PENDING,
            fileHash = Nothing,
            name = Nothing,
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }

arrivedAtDestination :: Id DRide.Ride -> LatLong -> Flow APISuccess
arrivedAtDestination rideId pt = do
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  unless (isValidRideStatus ride.status) $ throwError $ RideInvalidStatus ("This ride " <> ride.id.getId <> " is not in progress" <> Text.pack (show ride.status))
  destLoc <- booking.toLocation & fromMaybeM (InvalidRequest "To location doesn't exist for ride")
  let curPt = LatLong destLoc.lat destLoc.lon
      distance = distanceBetweenInMeters pt curPt
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  let dropLocThreshold =
        if isInterCityTrip booking.tripCategory
          then metersToHighPrecMeters (fromMaybe transporterConfig.dropLocThreshold transporterConfig.interCityDropLocThreshold)
          else metersToHighPrecMeters transporterConfig.dropLocThreshold
  unless (distance < dropLocThreshold) $ throwError $ InvalidRequest ("Driver is not at destination location for ride " <> ride.id.getId)
  unless (isJust ride.destinationReachedAt) $ do
    now <- getCurrentTime
    mbReturnOtp <-
      if booking.roundTrip == Just True && isInterCityTrip booking.tripCategory
        then case ride.returnOtp of
          Just existingOtp -> pure (Just existingOtp)
          Nothing -> do
            otp <- generateOTPCode
            QRide.updateReturnOtp (Just otp) ride.id
            pure (Just otp)
        else pure Nothing
    let updatedRide = ride {DRide.returnOtp = mbReturnOtp}
    BP.sendDestinationArrivalUpdateToBAP booking updatedRide (Just now)
    QRide.updateDestinationArrival ride.id now
  pure Success
  where
    isValidRideStatus status = status == DRide.INPROGRESS

startReturnTrip :: Id DRide.Ride -> Text -> Flow APISuccess
startReturnTrip rideId enteredOtp = do
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  unless (booking.roundTrip == Just True && isInterCityTrip booking.tripCategory) $
    throwError (InvalidRequest "Return trip is not applicable for this booking")
  unless (isJust ride.destinationReachedAt) $
    throwError (InvalidRequest "Destination has not been reached yet")
  unless (isJust ride.returnStartedAt) $ do
    unless (Just enteredOtp == ride.returnOtp) $ throwError IncorrectOTP
    now <- getCurrentTime
    BP.sendReturnTripStartedUpdateToBAP booking ride (Just now)
    QRide.updateReturnStartedAt (Just now) ride.id
  pure Success

-- callingMode wins when it names a known option; when it is unset the older columns decide. It is plain text
-- so that a value this code does not know is read as AnonymousCall instead of failing the row, and never
-- shares a rider's number.
effectiveCallingOption :: (Monad m, Log m) => DTC.TransporterConfig -> m DTC.CallingOption
effectiveCallingOption transporterConfig = case transporterConfig.callingMode of
  Nothing -> pure legacyOption
  Just mode -> case readMaybe (T.unpack mode) of
    Just option -> pure option
    Nothing -> do
      logWarning $ "Unknown calling_mode " <> mode <> ", using AnonymousCall, merchantOperatingCityId: " <> transporterConfig.merchantOperatingCityId.getId
      pure DTC.AnonymousCall
  where
    legacyOption
      | transporterConfig.forceDirectCalling == Just True = DTC.ForceDirectCall
      | otherwise = fromMaybe DTC.AnonymousCall transporterConfig.driverCallingOption

mayDialDirectly :: DTC.CallingOption -> Maybe Bool -> Maybe Bool -> Bool
mayDialDirectly option snapshot live = case option of
  DTC.ForceDirectCall -> True
  DTC.DirectCall -> snapshot == Just True && live == Just True
  DTC.DualCall -> snapshot == Just True && live == Just True
  DTC.AnonymousCall -> False

allowsDirectCalling :: DTC.CallingOption -> Bool
allowsDirectCalling option = case option of
  DTC.AnonymousCall -> False
  DTC.DirectCall -> True
  DTC.DualCall -> True
  DTC.ForceDirectCall -> True

getRiderNumbers ::
  (EsqDBReplicaFlow m r, EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  DRB.Booking ->
  DTC.CallingOption ->
  m (Maybe (Text, Text, Bool))
getRiderNumbers booking option
  | not (allowsDirectCalling option) = pure Nothing
  | otherwise =
    case booking.riderId of
      Nothing -> pure Nothing
      Just riderId -> do
        mbRider <- QRID.findById riderId
        case mbRider of
          Nothing -> pure Nothing
          Just rider -> do
            bareNumber <- decrypt rider.mobileNumber
            when (option == DTC.ForceDirectCall && rider.consentToShareMobileNumber == Just False) $
              logWarning $ "ForceDirectCall overriding rider opt-out, merchantOperatingCityId: " <> booking.merchantOperatingCityId.getId
            pure $ Just (bareNumber, rider.mobileCountryCode, mayDialDirectly option booking.numberShareConsent rider.consentToShareMobileNumber)

resolveCallingNumber ::
  (EsqDBReplicaFlow m r, EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  DRB.Booking ->
  DRide.Ride ->
  DTC.CallingOption ->
  Text ->
  m RideCommon.ResolvedCalling
resolveCallingNumber booking ride option exoPhone = do
  let activeRide = ride.status `notElem` [DRide.COMPLETED, DRide.CANCELLED]
  mbNumbers <-
    if activeRide
      then getRiderNumbers booking option
      else pure Nothing
  let anonymous = RideCommon.CallingNumberAPIEntity {number = exoPhone, countryCode = Nothing, numberType = RideCommon.ANONYMOUS}
  pure $ case mbNumbers of
    Nothing ->
      RideCommon.ResolvedCalling {riderMobileNumber = Nothing, callingNumber = anonymous}
    Just (bareNumber, riderCountryCode, dialDirectly) ->
      RideCommon.ResolvedCalling
        { riderMobileNumber = Just bareNumber,
          callingNumber =
            if dialDirectly
              then RideCommon.CallingNumberAPIEntity {number = bareNumber, countryCode = Just riderCountryCode, numberType = RideCommon.DIRECT}
              else anonymous
        }

setDriverGpsTurnedOff :: Id DRide.Ride -> Flow APISuccess
setDriverGpsTurnedOff rideId = do
  ride <- runInReplica (QRide.findById rideId) >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (ride.status == DRide.INPROGRESS) $ throwError $ RideInvalidStatus ("This ride " <> ride.id.getId <> " is not in progress")
  when (not $ fromMaybe False ride.driverGpsTurnedOff) $ void $ QRide.updateDriverGpsTurnedOff (Just True) rideId
  logInfo $ "Driver GPS turned off flag set for rideId: " <> rideId.getId
  pure Success
