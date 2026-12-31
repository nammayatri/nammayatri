{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The rider's reminders of a ride (RideRelatedNotificationConfig rows): a row at the event is sent in the event's own
-- handling, as the ride's push is; a row at a time after the event is queued for then (ScheduledRideNotificationsToRider).
module SharedLogic.ScheduledNotifications where

import qualified Data.HashMap.Strict as HM
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Ride as DR
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import Domain.Types.RiderConfig
import Domain.Types.Trip (TripCategory)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.JobScheduler
import SharedLogic.Scheduler.Jobs.ScheduledRideNotificationsToRider (ScheduleNotificationFlow, SendCommunicationToCustomerReq (..), formatMessageTransformer, sendCommunicationToCustomer)
import Storage.Beam.SchedulerJob ()
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Tools.Error

-- | What sending or queueing a reminder needs: the sender's flow, and the scheduler's job list.
type ReminderFlow m r = (ScheduleNotificationFlow m r, HasField "blackListedJobs" r [Text])

-- | The rows for the trip category, or the rows without a trip category when it has none.
forTripCategory :: HasField "tripCategory" a (Maybe TripCategory) => Maybe TripCategory -> [a] -> [a]
forTripCategory tripCategory rows =
  case filter (\row -> isJust tripCategory && row.tripCategory == tripCategory) rows of
    [] -> filter (isNothing . (.tripCategory)) rows
    own -> own

-- | A row's reminder for this ride: the row's time around its event (ride assigned, pickup, start, end). At the event
-- (the time is now or past): sent here, no job. After it: queued for then. A PreEvent row whose time has passed is not
-- sent. PICKUP_ETA rows are the pickup ETA job's. A send that fails here is logged and dropped: a reminder must never
-- fail the ride event it is sent from.
pushReminderUpdatesInScheduler :: ReminderFlow m r => DB.Booking -> DR.Ride -> UTCTime -> DRN.RideRelatedNotificationConfig -> m ()
pushReminderUpdatesInScheduler booking ride now row@DRN.RideRelatedNotificationConfig {..} = whenJust mbEventAt $ \eventAt -> do
  let currentTimeDiffFromEventTime = diffUTCTime eventAt now
      toSchedule = if onScheduledBooking then booking.isScheduled else True
      scheduleAfter = if eventTime == DRN.PostEvent then (currentTimeDiffFromEventTime + timeDiff) else (currentTimeDiffFromEventTime - timeDiff)
  when (toSchedule && (eventTime /= DRN.PreEvent || currentTimeDiffFromEventTime >= timeDiff)) do
    if scheduleAfter <= 0
      then
        withTryCatch "sendRiderReminderNow" (sendRiderReminderNow booking ride row) >>= \case
          Left err -> logError $ "rider reminder " <> notificationKey <> " not sent for booking " <> booking.id.getId <> ": " <> show err
          Right () -> pure ()
      else
        createJobIn @_ @'ScheduledRideNotificationsToRider (Just booking.merchantId) (Just booking.merchantOperatingCityId) (max 2 scheduleAfter) $
          ScheduledRideNotificationsToRiderJobData
            { merchantId = booking.merchantId,
              merchantOperatingCityId = booking.merchantOperatingCityId,
              timeDiffEvent = timeDiffEvent,
              bookingStatus = onBookingStatus,
              notificationType = notificationType,
              notificationKey = notificationKey,
              bookingId = booking.id,
              personId = booking.riderId
            }
  where
    mbEventAt = case timeDiffEvent of
      DRN.RIDE_ASSIGNED -> Just ride.createdAt -- gives the time of TRIP_ASSIGNED
      DRN.PICKUP_TIME -> Just booking.startTime -- scheduled time
      DRN.START_TIME -> Just $ fromMaybe now ride.rideStartTime
      DRN.END_TIME -> Just $ fromMaybe now ride.rideEndTime
      DRN.PICKUP_ETA -> Nothing -- sent by the pickup ETA job

-- | A row's reminder to the booking's rider, now: by the row's channel and key, the text filled for this ride.
sendRiderReminderNow :: ScheduleNotificationFlow m r => DB.Booking -> DR.Ride -> DRN.RideRelatedNotificationConfig -> m ()
sendRiderReminderNow booking ride row = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
  let maybeAppId = (HM.lookup RentalAppletID . exotelMap) =<< riderConfig.exotelAppIdMapping
  sendCommunicationToCustomer $
    SendCommunicationToCustomerReq
      { notificationType = row.notificationType,
        notificationKey = row.notificationKey,
        maybeAppId,
        rideId = Just ride.id,
        messageTransformer = formatMessageTransformer riderConfig booking ride,
        merchantId = booking.merchantId,
        merchantOperatingCityId = booking.merchantOperatingCityId,
        configInExperimentVersions = booking.configInExperimentVersions,
        personId = booking.riderId
      }
