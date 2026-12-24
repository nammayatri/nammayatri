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
import qualified SharedLogic.SharedRoute.Seats as Seats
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
  ride <- B.runInReplica $ QRide.findByBPPRideId (Id bppRideId) >>= fromMaybeM (RideDoesNotExist bppRideId)
  when (ride.status == COMPLETED || ride.status == CANCELLED) $
    throwError $ RideInvalidStatus ("Cannot track this ride: " <> pack (show ride.status))
  booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  -- the location service reports the ride's way to its pickup and its destination: on a shared-route run, the driver
  -- setting off concerns every seat still waiting (each sees the driver coming), reaching the first stop the seats
  -- boarding there (the others are told at their own stop, through the run's stop events), the way to the last stop
  -- those on board; a pickup instruction is a single rider's
  case arrivalConcern of
    Just concern -> Seats.deliver "driver arrival" concern booking (Just ride) (Just ride.bppRideId) $ \b mbR -> whenJust mbR (`rideArrival` b)
    Nothing -> unless (Seats.isSeat booking) $ rideArrival ride booking
  pure Kernel.Types.APISuccess.Success
  where
    rideArrival ride booking = case status of
      DRIVER_ON_THE_WAY -> Common.updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_ON_THE_WAY
      DRIVER_PICKUP_INSTRUCTION -> PIHandler.handlePickupInstruction ride booking driverIdValue
      DRIVER_REACHING -> Common.updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_REACHING
      DRIVER_REACHED -> Common.updateAndNotifyDriverArrivalStatus booking ride DRide.DRIVER_REACHED
      DRIVER_REACHING_DESTINATION ->
        when (ride.status == INPROGRESS) $ do
          isFirst <- Redis.tryLockRedis (driverReachingDestinationKey ride.id.getId) 21600
          when isFirst $ Notify.notifyDriverReachingDestination booking.riderId booking.tripCategory
      _ -> throwError $ InvalidRequest "Unexpected ride notification status"
    arrivalConcern = case status of
      DRIVER_ON_THE_WAY -> Just Seats.Waiting
      DRIVER_REACHING_DESTINATION -> Just Seats.OnBoard
      DRIVER_PICKUP_INSTRUCTION -> Nothing
      _ -> Just Seats.Boarding

driverReachingDestinationKey :: Text -> Text
driverReachingDestinationKey rideId = "Ride:DriverReachingDestination:Notified:" <> rideId
