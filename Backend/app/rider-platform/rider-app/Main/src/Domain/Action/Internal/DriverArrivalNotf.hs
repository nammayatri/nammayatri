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
  if Seats.isSeat booking then runArrival booking else rideArrival ride booking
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
    -- a shared-route run: the location service reports the run's way to its first stop, which concerns the seats
    -- boarding there (the others are told at their own stop, through the run's stop events); the way to the last stop
    -- concerns the seats on board
    runArrival seat = do
      seats <- Seats.fellowSeats seat
      atFirstStop <- Seats.seatsAtFirstStop seat
      let tell arrival = forM_ atFirstStop $ \s -> Seats.safely "run arrival" $ do
            mbSeatRide <- Seats.seatRide s (Id bppRideId)
            whenJust (mfilter ((== NEW) . (.status)) mbSeatRide) $ \seatRide -> Seats.notifySeatArrival s seatRide arrival
      case status of
        DRIVER_ON_THE_WAY -> tell DRide.DRIVER_ON_THE_WAY
        DRIVER_REACHING -> tell DRide.DRIVER_REACHING
        DRIVER_REACHED -> tell DRide.DRIVER_REACHED
        DRIVER_PICKUP_INSTRUCTION -> pure ()
        DRIVER_REACHING_DESTINATION -> forM_ seats $ \s -> Seats.safely "run reaching destination" $ do
          mbSeatRide <- Seats.seatRide s (Id bppRideId)
          when (maybe False ((== INPROGRESS) . (.status)) mbSeatRide) $ Notify.notifyDriverReachingDestination s.riderId s.tripCategory
        _ -> throwError $ InvalidRequest "Unexpected ride notification status"

driverReachingDestinationKey :: Text -> Text
driverReachingDestinationKey rideId = "Ride:DriverReachingDestination:Notified:" <> rideId
