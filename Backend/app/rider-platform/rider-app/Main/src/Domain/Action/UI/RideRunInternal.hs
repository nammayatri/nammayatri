module Domain.Action.UI.RideRunInternal
  ( postRideRunAttachPassengers,
    getRideRunPassengers,
    postRideRunPassengerLeave,
    postRideRunConfirmPickup,
  )
where

import qualified API.Types.UI.RideRunInternal as API
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.RideRun.Flow as RideRun
import Storage.Beam.SystemConfigs ()
import qualified Storage.Queries.Booking as QRB

checkToken :: Maybe Text -> Environment.Flow ()
checkToken mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid internal api key"

postRideRunAttachPassengers :: Id DRB.Booking -> Maybe Text -> API.AttachRunPassengersReq -> Environment.Flow API.AttachRunPassengersRes
postRideRunAttachPassengers anchorBookingId mbToken req = do
  checkToken mbToken
  RideRun.attachPassengers anchorBookingId req

getRideRunPassengers :: Text -> Maybe Text -> Environment.Flow [API.RideRunPassenger]
getRideRunPassengers bppRideId mbToken = do
  checkToken mbToken
  RideRun.listPassengers (Id bppRideId)

postRideRunPassengerLeave :: Id DRB.Booking -> Maybe Text -> Environment.Flow APISuccess.APISuccess
postRideRunPassengerLeave bookingId mbToken = do
  checkToken mbToken
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  RideRun.passengerLeave booking DBCR.ByUser
  pure APISuccess.Success

-- | The driver confirmed who got in at a pickup: ticked passengers are on board, unticked ones are no-shows and cancelled.
postRideRunConfirmPickup :: Text -> Maybe Text -> API.ConfirmRunPickupReq -> Environment.Flow APISuccess.APISuccess
postRideRunConfirmPickup bppRideId mbToken req = do
  checkToken mbToken
  RideRun.confirmPickup (Id bppRideId) req.boardedBookingIds req.noShowBookingIds
  pure APISuccess.Success
