module Domain.Action.UI.SharedCab
  ( getSharedCabBookingFellowRiders,
  )
where

import qualified API.Types.UI.SharedCabInternal as API
import qualified Domain.Action.UI.SharedCabInternal as SharedCabInternal
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.RideExtra as QRide
import Tools.Error

-- | The rider's fellow riders on their shared-route run: the run's passengers (as the driver platform sees them,
-- 'SharedCabInternal.runPassengers') on the ride the rider's seat is on, without the rider's own seat.
getSharedCabBookingFellowRiders :: (Maybe (Id DP.Person), Id DM.Merchant) -> Id DRB.Booking -> Environment.Flow [API.SharedRunPassenger]
getSharedCabBookingFellowRiders (mbPersonId, _) bookingId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  unless (booking.riderId == personId) $ throwError (InvalidRequest "Booking does not belong to the person")
  unless (Seats.isSeat booking) $ throwError (InvalidRequest "Booking is not a shared cab seat")
  mbRide <- QRide.findActiveByRBId booking.id
  case mbRide of
    Nothing -> pure []
    Just ride -> filter ((/= bookingId.getId) . (.ticketBookingId)) <$> SharedCabInternal.runPassengers ride.bppRideId
