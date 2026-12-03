module SharedLogic.SharedCab.Seats
  ( SeatFlow,
    takeSeats,
    markDropped,
  )
where

import qualified Domain.Types.FRFSTicket as Fields
import qualified Domain.Types.FRFSTicketBooking as DFTB
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicket
import qualified Domain.Types.Journey as DJourney
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.FRFSCancelJourney (endJourneyIfOnlyTransitLeg)
import SharedLogic.SharedCab.Booking (withBookingLock)
import SharedLogic.SharedCab.SessionState (Session)
import qualified Storage.Queries.FRFSTicket as QFRFSTicket

type SeatFlow m r = (MonadFlow m, Redis.HedisFlow m r, CacheFlow m r, EsqDBFlow m r, HasShortDurationRetryCfg r ())

takeSeats :: SeatFlow m r => Session -> Id DFTB.FRFSTicketBooking -> Text -> Text -> Int -> m Bool
takeSeats _ _ _ _ _ = pure False

-- | "I got down": boarded tickets go USED, which ends the booking's seats; a ticket that never boarded is a cancel, not consumed here.
-- Once no ticket is left to board or drop the ride is over, so a journey whose only leg this is ends too: the app's "journey complete"
-- may never come.
markDropped :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m, MonadMask m) => DFTB.FRFSTicketBooking -> m ()
markDropped booking = do
  rideOver <- withBookingLock booking.id $ do
    tickets <- QFRFSTicket.findAllByTicketBookingId booking.id
    let droppable = filter ((== DFRFSTicket.INPROGRESS) . (.status)) tickets
    forM_ droppable $ \ticket ->
      QFRFSTicket.updateStatusByTBookingIdAndTicketNumber DFRFSTicket.USED ticket.scannedByVehicleNumber booking.id ticket.ticketNumber
    pure $ not (null droppable) && notElem DFRFSTicket.ACTIVE (map (.status) tickets)
  when rideOver $
    withTryCatch "sharedCab:markDropped:endJourney" (endJourneyIfOnlyTransitLeg DJourney.FEEDBACK_PENDING booking.searchId.getId)
      >>= either (\e -> logError $ "shared-cab journey not ended for dropped booking " <> booking.id.getId <> ": " <> show e) pure
