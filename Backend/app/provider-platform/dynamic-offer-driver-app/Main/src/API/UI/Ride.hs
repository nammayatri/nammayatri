{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.Ride
  ( StartRideReq (..),
    EndRideReq (..),
    CancelRideReq (..),
    DRide.DriverRideListRes (..),
    DRide.OTPRideReq (..),
    API,
    handler,
    otpRideCreateAndStart,
    cancelRide,
    startRide',
    endRide,
    endRideRequirements,
    endRideChargeApproval,
  )
where

import Data.Aeson as DA
import Data.Text as Text
import Data.Time (Day)
import qualified Domain.Action.UI.Call as DCall
import qualified Domain.Action.UI.Ride as DRide
import qualified Domain.Action.UI.Ride.CancelRide as RideCancel
import qualified Domain.Action.UI.Ride.CollectPayment as RideCollectPayment
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Action.UI.Ride.EndRide as RideEnd
import qualified Domain.Action.UI.Ride.EndRideRequirements as RideEndRequirements
import qualified Domain.Action.UI.Ride.StartRide as RideStart
import qualified Domain.Types.Booking as Fields
import Domain.Types.CancellationReason (CancellationReasonCode (..))
import qualified Domain.Types.DriverLocation as Fields
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as SP
import qualified Domain.Types.Ride as Ride
import Environment
import Kernel.Beam.Functions
import Kernel.External.Maps.Types
import Kernel.Prelude
import Kernel.ServantMultipart
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess)
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Servant hiding (throwError)
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.External.LocationTrackingService.Flow as LTF
import SharedLogic.Person (findPerson)
import SharedLogic.Ride (validateRideLocation)
import Storage.Beam.SystemConfigs ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.Ride as QRide
import qualified Tools.ActorInfo as ActorInfo
import Tools.Auth
import Tools.Error
import qualified Tools.Fields as Fields

type API =
  "driver"
    :> "otpRide"
    :> TokenAuth
    :> Header "x-package" Text
    :> "start"
    :> ReqBody '[JSON] DRide.OTPRideReq
    :> Post '[JSON] RideCommon.DriverRideRes
    :<|> "driver"
      :> ( "ride"
             :> ( "list"
                    :> TokenAuth
                    :> QueryParam "limit" Integer
                    :> QueryParam "offset" Integer
                    :> QueryParam "onlyActive" Bool
                    :> QueryParams "status" Ride.RideStatus
                    :> QueryParam "day" Day
                    :> QueryParam "numOfDay" Int
                    :> QueryParam "financeData" Bool
                    :> Get '[JSON] DRide.DriverRideListRes
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> QueryParam "financeData" Bool
                    :> Get '[JSON] RideCommon.DriverRideRes
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "arrived"
                    :> "pickup"
                    :> ReqBody '[JSON] DRide.ArrivedAtPickupReq
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "scheduled"
                    :> "activate"
                    :> ReqBody '[JSON] LatLong
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "start"
                    :> ReqBody '[JSON] StartRideReq
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "end"
                    :> ReqBody '[JSON] EndRideReq
                    :> Post '[JSON] RideEnd.EndRideResp
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "end-ride"
                    :> "requirements"
                    :> QueryParam "lat" Double
                    :> QueryParam "lon" Double
                    :> Get '[JSON] RideEndRequirements.EndRideRequirementsRes
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "end-ride"
                    :> "charge-approval"
                    :> ReqBody '[JSON] RideEndRequirements.RequestTollChargeApprovalReq
                    :> Post '[JSON] APISuccess
                    -- Collect payment: fare the rider would pay if the ride ended now. Does NOT end the ride.
                    -- POST, not GET: it stores a fare snapshot on the ride and notifies the rider app.
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "collectPayment"
                    :> ReqBody '[JSON] RideCollectPayment.CollectPaymentReq
                    :> Post '[JSON] RideCollectPayment.CollectPaymentResp
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "cancel"
                    :> ReqBody '[JSON] CancelRideReq
                    :> Post '[JSON] RideCancel.CancelRideResp
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "arrived"
                    :> "stop"
                    :> ReqBody '[JSON] LatLong
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "uploadOdometer"
                    :> MultipartForm Tmp DRide.UploadOdometerReq
                    :> Post '[JSON] DRide.UploadOdometerResp
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "uploadDeliveryImage"
                    :> MultipartForm Tmp DRide.DeliveryImageUploadReq
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "arrived"
                    :> "destination"
                    :> ReqBody '[JSON] LatLong
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "returnTrip"
                    :> "start"
                    :> ReqBody '[JSON] StartReturnTripReq
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "arrived"
                    :> Capture "stopId" (Id DL.Location)
                    :> "stop"
                    :> ReqBody '[JSON] LatLong
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "departed"
                    :> Capture "stopId" (Id DL.Location)
                    :> "stop"
                    :> ReqBody '[JSON] LatLong
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "rideRun"
                    :> "confirmPickup"
                    :> ReqBody '[JSON] CallBAPInternal.ConfirmRunPickupReq
                    :> Post '[JSON] APISuccess
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "rideRun"
                    :> "passenger"
                    :> Capture "bookingId" Text
                    :> "call"
                    :> Post '[JSON] DCall.CallRes
                    :<|> TokenAuth
                    :> Capture "rideId" (Id Ride.Ride)
                    :> "driverGpsTurnedOff"
                    :> Post '[JSON] APISuccess
                )
         )

data StartRideReq = StartRideReq
  { rideOtp :: Text,
    point :: LatLong,
    odometer :: Maybe Ride.OdometerReading
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data StartReturnTripReq = StartReturnTripReq
  { returnOtp :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data EndRideReq = EndRideReq
  { endRideOtp :: Maybe Text,
    point :: LatLong,
    uiDistanceCalculationWithAccuracy :: Maybe Int,
    uiDistanceCalculationWithoutAccuracy :: Maybe Int,
    odometer :: Maybe Ride.OdometerReading,
    driverGpsTurnedOff :: Maybe Bool,
    manualTollCharge :: Maybe HighPrecMoney
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data CancelRideReq = CancelRideReq
  { reasonCode :: CancellationReasonCode,
    additionalInfo :: Maybe Text,
    doCancellationRateBasedBlocking :: Maybe Bool
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

handler :: FlowServer API
handler =
  otpRideCreateAndStart
    :<|> ( listDriverRides
             :<|> getDriverRideById
             :<|> arrivedAtPickup
             :<|> activateScheduledRide
             :<|> startRide
             :<|> endRide
             :<|> endRideRequirements
             :<|> endRideChargeApproval
             :<|> collectPayment
             :<|> cancelRide
             :<|> arrivedAtStop
             :<|> uploadOdometerReading
             :<|> uploadDeliveryImage
             :<|> arrivedAtDestination
             :<|> startReturnTrip
             :<|> arrivedStop
             :<|> departedStop
             :<|> confirmRideRunPickup
             :<|> callRideRunPassenger
             :<|> markDriverGpsTurnedOff
         )

startRide :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> StartRideReq -> FlowHandler APISuccess
startRide (requestorId, merchantId, merchantOpCityId) rideId = withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId . startRide' (requestorId, merchantId, merchantOpCityId) rideId

activateScheduledRide :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> LatLong -> FlowHandler APISuccess
activateScheduledRide (requestorId, _, _) rideId = withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId . DRide.activateScheduledRideAtPickup (DRide.DriverActivator requestorId) rideId

startRide' :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> StartRideReq -> Flow APISuccess
startRide' (requestorId, merchantId, merchantOpCityId) rideId StartRideReq {..} = do
  requestor <- findPerson requestorId
  let driverReq = RideStart.DriverStartRideReq {requestor, ..}
  shandle <- withTimeAPI "startRide" "buildStartRideHandle" $ RideStart.buildStartRideHandle merchantId merchantOpCityId (Just rideId)
  withTimeAPI "startRide" "driverStartRide" $ RideStart.driverStartRide shandle rideId driverReq

otpRideCreateAndStart :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> DRide.OTPRideReq -> FlowHandler RideCommon.DriverRideRes
otpRideCreateAndStart (requestorId, merchantId, merchantOpCityId) clientId DRide.OTPRideReq {..} = withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId $ do
  validateRideLocation point
  requestor <- findPerson requestorId
  now <- getCurrentTime
  driverInfo <- QDI.findById (cast requestor.id) >>= fromMaybeM (PersonNotFound requestor.id.getId)
  -- No `subscribed` gate here on purpose: it is a postpaid-only dues flag, and both
  -- calls this handler makes already apply it with the prepaid/fleet exemption --
  -- DRide.otpRideCreate (Ride.hs) and RideStart.driverStartRide (StartRide.hs). A bare
  -- check here would reject every prepaid OTP ride before either of them ran.
  let rideOtp = specialZoneOtpCode
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  booking <-
    runInReplica $
      QBooking.findBookingBySpecialZoneOTPAndCity merchantOpCityId.getId rideOtp now transporterConfig.specialZoneBookingOtpExpiry
        |<|>| SBooking.findScheduledBookingBySpecialZoneOtp merchantOpCityId rideOtp
        |<|>| QBooking.findBookingBySpecialZoneOTP merchantId.getId rideOtp now transporterConfig.specialZoneBookingOtpExpiry -- TODO :: Fix properly, when driver goes from one city to another, he should see the booking.
        >>= fromMaybeM (BookingNotFoundForSpecialZoneOtp rideOtp)
  -- A scheduled booking starts no earlier than an assigned scheduled ride may be activated.
  when booking.isScheduled $
    whenJust transporterConfig.scheduledRideConfig.driverActivationWindow $ \activationWindow -> do
      let earliestStartTime = addUTCTime (negate $ secondsToNominalDiffTime activationWindow) booking.startTime
      when (now < earliestStartTime) $ throwError $ ScheduledRideActivationTooEarly earliestStartTime
  void $ validateOtpRideStartRestriction driverInfo transporterConfig.otpRideStartRestrictionRadius booking.fromLocation
  isLocked <- Redis.tryLockRedis (mkOtpRideLockKey booking.id) 30
  if isLocked
    then
      finally
        ( do
            mbExistingRide <- QRide.findActiveByRBId booking.id
            whenJust mbExistingRide $ \_ -> throwError (InvalidRequest "Ride already exists for this booking")
            ride <- DRide.otpRideCreate requestor rideOtp booking clientId
            let driverReq = RideStart.DriverStartRideReq {rideOtp, requestor, ..}
            shandle <- RideStart.buildStartRideHandle merchantId merchantOpCityId (Just ride.id)
            void $ RideStart.driverStartRide shandle ride.id driverReq
            return ride
        )
        (Redis.unlockRedis (mkOtpRideLockKey booking.id))
    else throwError (InvalidRequest "Ride creation already in progress for this OTP booking")
  where
    validateOtpRideStartRestriction driverInfo mbOtpRideStartRestrictionRadius pickupLocation = do
      case mbOtpRideStartRestrictionRadius of
        Just otpRideStartRestrictionRadius -> do
          driverLocation <- withTryCatch "driversLocation:validateOtpRideStartRestriction" $ LTF.driversLocation [driverInfo.driverId]
          case driverLocation of
            Left _ -> throwError DriverLocationOutOfRestictionBounds
            Right locations -> do
              case listToMaybe locations of
                Just location -> do
                  let driverToPickupDistance = distanceBetweenInMeters (LatLong location.lat location.lon) (LatLong pickupLocation.lat pickupLocation.lon)
                  if Meters (round driverToPickupDistance) > otpRideStartRestrictionRadius
                    then throwError DriverLocationOutOfRestictionBounds
                    else return ()
                Nothing -> throwError DriverLocationOutOfRestictionBounds
        Nothing -> return ()
    mkOtpRideLockKey bookingId = "OtpRideCreate:BookingId:" <> bookingId.getId

endRideRequirements :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> Maybe Double -> Maybe Double -> FlowHandler RideEndRequirements.EndRideRequirementsRes
endRideRequirements (requestorId, merchantId, merchantOpCityId) rideId mbLat mbLon =
  withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId $
    RideEndRequirements.getEndRideRequirements (requestorId, merchantId, merchantOpCityId) rideId (LatLong <$> mbLat <*> mbLon)

endRideChargeApproval :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> RideEndRequirements.RequestTollChargeApprovalReq -> FlowHandler APISuccess
endRideChargeApproval (requestorId, merchantId, merchantOpCityId) rideId req =
  withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId $
    RideEndRequirements.requestManualTollChargeApproval (requestorId, merchantId, merchantOpCityId) rideId req

endRide :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> EndRideReq -> FlowHandler RideEnd.EndRideResp
endRide (requestorId, merchantId, merchantOpCityId) rideId EndRideReq {..} = withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId $ do
  requestor <- findPerson requestorId
  mbRide <- QRide.findById rideId
  -- using ride's merchantOperatingCityId instead of the token's cityId for consistency
  let rideMerchantOpCityId = maybe merchantOpCityId (.merchantOperatingCityId) mbRide
  let driverReq = RideEnd.DriverEndRideReq {..}
  shandle <- withTimeAPI "endRide" "buildEndRideHandle" $ RideEnd.buildEndRideHandle merchantId rideMerchantOpCityId (Just rideId) False
  withTimeAPI "endRide" "driverEndRide" $ RideEnd.driverEndRide shandle rideId driverReq

collectPayment :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> RideCollectPayment.CollectPaymentReq -> FlowHandler RideCollectPayment.CollectPaymentResp
collectPayment (requestorId, merchantId, merchantOpCityId) rideId req =
  withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId $
    RideCollectPayment.collectPayment (requestorId, merchantId, merchantOpCityId) rideId req

cancelRide :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> CancelRideReq -> FlowHandler RideCancel.CancelRideResp
cancelRide (personId, _, _) rideId CancelRideReq {reasonCode, additionalInfo, doCancellationRateBasedBlocking} = withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo personId $ do
  let driverReq = RideCancel.CancelRideReq {reasonCode, additionalInfo, doCancellationRateBasedBlocking}
  RideCancel.driverCancelRideHandler RideCancel.cancelRideHandle personId rideId driverReq

listDriverRides ::
  (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Integer ->
  Maybe Integer ->
  Maybe Bool ->
  [Ride.RideStatus] ->
  Maybe Day ->
  Maybe Int ->
  Maybe Bool ->
  FlowHandler DRide.DriverRideListRes
listDriverRides (driverId, _, mocId) mbLimit mbOffset mbOnlyActive rideStatuses mbDay mbNumOfDay mbFinanceData = withFlowHandlerAPI $ DRide.listDriverRides driverId (Just mocId) mbLimit mbOffset mbOnlyActive rideStatuses mbDay Nothing mbNumOfDay mbFinanceData

getDriverRideById ::
  (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) ->
  Id Ride.Ride ->
  Maybe Bool ->
  FlowHandler RideCommon.DriverRideRes
getDriverRideById (driverId, _, mocId) rideId mbFinanceData = withFlowHandlerAPI $ DRide.getDriverRideById driverId (Just mocId) rideId mbFinanceData

arrivedAtPickup :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> DRide.ArrivedAtPickupReq -> FlowHandler APISuccess
arrivedAtPickup (_, _, _) rideId req = withFlowHandlerAPI $ DRide.arrivedAtPickup rideId req

arrivedAtStop :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> LatLong -> FlowHandler APISuccess
arrivedAtStop (_, _, _) rideId req = withFlowHandlerAPI . withStopLock rideId $ DRide.arrivedAtStop rideId req

arrivedStop :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> Id DL.Location -> LatLong -> FlowHandler APISuccess
arrivedStop (_, _, _) rideId stopId req = withFlowHandlerAPI . withStopLock rideId $ DRide.stopAction rideId req stopId DRide.ARRIVE

departedStop :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> Id DL.Location -> LatLong -> FlowHandler APISuccess
departedStop (_, _, _) rideId stopId req = withFlowHandlerAPI . withStopLock rideId $ DRide.stopAction rideId req stopId DRide.DEPART

-- | Shared ride run: the driver confirms who got in at this pickup (sent before start / depart-stop).
confirmRideRunPickup :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> CallBAPInternal.ConfirmRunPickupReq -> FlowHandler APISuccess
confirmRideRunPickup (requestorId, _, _) rideId req = withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId $ RideCommon.confirmRideRunPickup (cast requestorId) rideId req

-- | Shared ride run: the driver calls one passenger, bridged through the masked-call provider (the number stays hidden).
callRideRunPassenger :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> Text -> FlowHandler DCall.CallRes
callRideRunPassenger (requestorId, _, _) rideId bookingId = withFlowHandlerAPI . ActorInfo.withPersonIdActorInfo requestorId $ RideCommon.callRideRunPassenger (cast requestorId) rideId bookingId

-- One stop update per ride at a time: concurrent taps would otherwise both see a stop as unreached and record it twice.
withStopLock :: Id Ride.Ride -> Flow APISuccess -> Flow APISuccess
withStopLock = RideCommon.withRideStopsLock 1

uploadOdometerReading :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> DRide.UploadOdometerReq -> FlowHandler DRide.UploadOdometerResp
uploadOdometerReading (_, _, cityId) rideId req = withFlowHandlerAPI $ DRide.uploadOdometerReading cityId rideId req

uploadDeliveryImage :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> DRide.DeliveryImageUploadReq -> FlowHandler APISuccess
uploadDeliveryImage (_, _, cityId) rideId req = withFlowHandlerAPI $ DRide.uploadDeliveryImage cityId rideId req

arrivedAtDestination :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> LatLong -> FlowHandler APISuccess
arrivedAtDestination (_, _, _) rideId req = withFlowHandlerAPI $ DRide.arrivedAtDestination rideId req

startReturnTrip :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> StartReturnTripReq -> FlowHandler APISuccess
startReturnTrip (_, _, _) rideId StartReturnTripReq {..} = withFlowHandlerAPI $ DRide.startReturnTrip rideId returnOtp

markDriverGpsTurnedOff :: (Id SP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Id Ride.Ride -> FlowHandler APISuccess
markDriverGpsTurnedOff (_, _, _) rideId = withFlowHandlerAPI $ DRide.setDriverGpsTurnedOff rideId
