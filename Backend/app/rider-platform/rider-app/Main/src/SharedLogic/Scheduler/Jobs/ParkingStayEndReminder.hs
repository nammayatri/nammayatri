module SharedLogic.Scheduler.Jobs.ParkingStayEndReminder (parkingStayEndReminder) where

import qualified Domain.Action.UI.TicketService as TicketService
import qualified Domain.Types.RiderConfig as DRC
import qualified "this" Domain.Types.TicketBooking as DTTB
import qualified Domain.Types.TicketBookingService as DTBS
import qualified Domain.Types.TicketPlace as DTP
import Domain.Types.TranslationKeys (RiderPushKey (..))
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import SharedLogic.JobScheduler
import qualified SharedLogic.ParkingNotification as PN
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.TicketBooking as QTB
import qualified Storage.Queries.TicketBookingService as QTBS
import qualified Storage.Queries.TicketPlace as QTP
import qualified Tools.Notifications as TNotifications

-- | Reminds the rider to extend a stay that is about to end, unless it was extended or stopped since the reminder was queued.
parkingStayEndReminder :: Job 'ParkingStayEndReminder -> Environment.Flow ExecutionResult
parkingStayEndReminder Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let ParkingStayEndReminderJobData {bookingServiceId, stayEnd} = jobInfo.jobData
  now <- getCurrentTime
  mbRow :: Maybe DTBS.TicketBookingService <- QTBS.findById bookingServiceId
  whenJust mbRow $ \row -> do
    chain@(root, _) <- TicketService.parkingChain row
    let unchanged = maybe False (\(_, end) -> abs (diffUTCTime end stayEnd) < 1) (TicketService.parkingChainWindow chain)
    when (unchanged && stayEnd > now) $ do
      booking :: DTTB.TicketBooking <- QTB.findById root.ticketBookingId >>= fromMaybeM (InvalidRequest "Parking booking not found")
      person <- QPerson.findById booking.personId >>= fromMaybeM (PersonNotFound booking.personId.getId)
      place :: Maybe DTP.TicketPlace <- QTP.findById booking.ticketPlaceId
      config :: DRC.RiderConfig <- PN.riderConfigOf booking.merchantOperatingCityId
      PN.notifyRider
        person
        RiderPush_Parking_StayEndingSoon
        PN.ParkingPushEntity {notificationKey = "PARKING", violationId = Nothing, bookingServiceId = Just root.id.getId}
        [ ("vehicleNumber", fromMaybe "" root.vehicleNumber),
          ("endTime", TNotifications.showLocalTime config.timeDiffFromUtc stayEnd),
          ("placeName", maybe "" (.name) place)
        ]
  pure Complete
