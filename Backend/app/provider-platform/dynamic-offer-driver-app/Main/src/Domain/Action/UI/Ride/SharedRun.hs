{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The driver's verbs on the seats of their shared-route run. The seats live on the rider platform (one booking per
-- rider), which lists them for the ride screen (Domain.Action.UI.Ride.Common.withSharedRunPassengers). Boarding and
-- no-shows need no verb of their own: the ordinary depart-stop call carries the no-shows and boards everyone else
-- waiting there. A call to a seat is bridged through the masked-call provider as a call to any rider is; the rider's
-- number comes with the seat list and never reaches the driver app.
module Domain.Action.UI.Ride.SharedRun
  ( callRideRunPassenger,
  )
where

import qualified Domain.Action.UI.Call as DCall
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Types as DTrip
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Vehicle as DVeh
import Environment
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.CallStatus as QCallStatus
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Tools.Call as TCall

callRideRunPassenger :: Id DP.Person -> Id DRide.Ride -> Text -> Flow DCall.CallRes
callRideRunPassenger driverId rideId bookingId = do
  (ride, _) <- activeRunOfDriver driverId rideId
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  passengers <- RideCommon.fetchSharedRunPassengers ride.id
  passenger <- find ((== bookingId) . (.ticketBookingId)) passengers & fromMaybeM (InvalidRequest $ "Booking " <> bookingId <> " is not a seat of this run")
  when passenger.dropped $ throwError (InvalidRequest "This rider has left the run")
  mobileNumber <- passenger.mobileNumber & fromMaybeM (InvalidRequest "The rider platform gave no number for this seat")
  driverPhone <- DCall.getDriverPhone ride
  callStatusId <- generateGUID
  callResp <- TCall.initiateCall booking.providerId booking.merchantOperatingCityId (DCall.driverCallReq driverPhone (fromMaybe "+91" passenger.mobileCountryCode <> mobileNumber) callStatusId rideId.getId)
  logTagInfo ("RideId: " <> rideId.getId) ("Call initiated from driver to run seat " <> bookingId)
  callStatus <- DCall.buildDriverCallStatus callStatusId rideId.getId booking.providerId booking.merchantOperatingCityId callResp
  QCallStatus.create callStatus
  pure $ DCall.CallRes callStatusId

-- | The driver's own shared-route run, still to be or being driven, and their vehicle.
activeRunOfDriver :: Id DP.Person -> Id DRide.Ride -> Flow (DRide.Ride, DVeh.Vehicle)
activeRunOfDriver driverId rideId = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  when (ride.driverId /= driverId) $ throwError (InvalidRequest "This ride belongs to another driver")
  unless (DTrip.isSharedRouteTrip ride.tripCategory) $ throwError (InvalidRequest "Only a shared-route run has seats")
  when (ride.status `notElem` [DRide.NEW, DRide.INPROGRESS]) $ throwError (RideInvalidStatus ("The run is not active: " <> show ride.status))
  vehicle <- QVehicle.findById ride.driverId >>= fromMaybeM (VehicleNotFound ride.driverId.getId)
  pure (ride, vehicle)
