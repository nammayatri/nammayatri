module Domain.Action.Internal.DriverArrivalNotf where

import Data.Aeson
import Data.Text (pack)
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Action.Internal.PickupInstructionHandler as PIHandler
import qualified Domain.Types.Ride as DRide
import Domain.Types.RideStatus
import Environment
import Kernel.Beam.Functions as B
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.RideRun.Flow as RideRun
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify

data RideNotificationStatus
  = IDLE
  | DRIVER_ON_THE_WAY
  | DRIVER_PICKUP_INSTRUCTION
  | DRIVER_REACHING
  | DRIVER_REACHED
  | DRIVER_REACHING_DESTINATION
  deriving (Show, Eq, Generic, ToSchema, ToJSON, FromJSON)

data DANTypeValidationReq = DANTypeValidationReq
  { rideId :: Text,
    driverId :: Value,
    rideNotificationStatus :: RideNotificationStatus
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

driverArrivalNotfHandler :: DANTypeValidationReq -> Flow APISuccess
driverArrivalNotfHandler (DANTypeValidationReq bppRideId driverIdValue status) = do
  mbRide <- B.runInReplica $ QRide.findAnchorByBPPRideId (Id bppRideId)
  case mbRide of
    -- the location tracking service reports every BPP ride it tracks; one with no ride here (e.g. a corporate-shuttle
    -- run nobody has been linked to yet): nothing to notify. A linked corporate run has its anchor ride, and its
    -- employees boarding at the run's pickup are told below (RideRun.onRunDriverArrivedAtPickup)
    Nothing -> do
      logInfo $ "driverArrivalNotification: no ride here for BPP ride " <> bppRideId <> " (" <> show status <> "); nothing to notify"
      pure Kernel.Types.APISuccess.Success
    Just ride -> notifyArrival ride
  where
    notifyArrival ride = do
      when (ride.status == COMPLETED || ride.status == CANCELLED) $
        throwError $ RideInvalidStatus ("Cannot track this ride: " <> pack (show ride.status))
      booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
      case status of
        DRIVER_ON_THE_WAY -> do
          Common.updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_ON_THE_WAY
          RideRun.safely "arrival notification" $ RideRun.onRunDriverArrivedAtPickup (Id bppRideId) DRide.DRIVER_ON_THE_WAY
        DRIVER_PICKUP_INSTRUCTION -> PIHandler.handlePickupInstruction ride booking driverIdValue
        DRIVER_REACHING -> do
          Common.updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_REACHING
          RideRun.safely "arrival notification" $ RideRun.onRunDriverArrivedAtPickup (Id bppRideId) DRide.DRIVER_REACHING
        DRIVER_REACHED -> do
          Common.updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_REACHED
          RideRun.safely "arrival notification" $ RideRun.onRunDriverArrivedAtPickup (Id bppRideId) DRide.DRIVER_REACHED
        DRIVER_REACHING_DESTINATION ->
          when (ride.status == INPROGRESS) $ do
            isFirst <- Redis.tryLockRedis (driverReachingDestinationKey ride.id.getId) 21600
            when isFirst $ Notify.notifyDriverReachingDestination booking.riderId booking.tripCategory
        _ -> throwError $ InvalidRequest "Unexpected ride notification status"
      pure Kernel.Types.APISuccess.Success

driverReachingDestinationKey :: Text -> Text
driverReachingDestinationKey rideId = "Ride:DriverReachingDestination:Notified:" <> rideId
