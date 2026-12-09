module Domain.Action.UI.SharedCabInternal
  ( getSharedCabRidePassengers,
    runPassengers,
  )
where

import qualified API.Types.UI.SharedCabInternal as API
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (decrypt)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.Queries.PersonExtra as QPersonExtra
import Tools.Error

checkToken :: Maybe Text -> Environment.Flow ()
checkToken mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"

-- | The seats of a shared-route run, for the driver platform's ride screen and its verbs on them: every rider booking
-- on the run's ride (SharedLogic.SharedRoute.Seats), with where each one boards and alights (the stop codes of their
-- pickup and drop), where they stand and their fare. Cancelled seats are off the list.
getSharedCabRidePassengers :: Text -> Maybe Text -> Environment.Flow [API.SharedRunPassenger]
getSharedCabRidePassengers rideId mbToken = do
  checkToken mbToken
  runPassengers (Id rideId)

-- | The passengers on this ride of the run: what the driver platform's list and the rider's fellow riders both show.
runPassengers :: Id DRide.BPPRide -> Environment.Flow [API.SharedRunPassenger]
runPassengers bppRideId = do
  seats <- runSeats bppRideId
  persons <- QPersonExtra.findAllByIds (map ((.riderId) . snd) seats)
  forM seats $ \(ride, seat) -> do
    let mbPerson = find ((== seat.riderId) . (.id)) persons
    mobileNumber <- maybe (pure Nothing) (mapM decrypt . DP.mobileNumber) mbPerson
    pure
      API.SharedRunPassenger
        { ticketBookingId = seat.id.getId,
          firstName = fromMaybe "Rider" (mbPerson >>= (.firstName) >>= listToMaybe . T.words),
          seats = 1,
          boardStopCode = fromMaybe "" (Seats.stopCodeOf (Seats.seatPickup seat)),
          dropStopCode = fromMaybe "" (Seats.seatDrop seat >>= Seats.stopCodeOf),
          boarded = ride.status == DRide.INPROGRESS,
          dropped = ride.status == DRide.COMPLETED,
          fare = seat.estimatedFare.amount,
          mobileNumber,
          mobileCountryCode = mbPerson >>= (.mobileCountryCode)
        }

-- | The seats on this ride of the run that did not leave it: each seat's ride on the run's BPP ride with its booking.
runSeats :: Id DRide.BPPRide -> Environment.Flow [(DRide.Ride, DRB.Booking)]
runSeats bppRideId =
  filter (\(ride, seat) -> ride.status /= DRide.CANCELLED && (seat.status == DRB.COMPLETED || not (Seats.seatEnded seat.status))) <$> Seats.ridesOnRun bppRideId
