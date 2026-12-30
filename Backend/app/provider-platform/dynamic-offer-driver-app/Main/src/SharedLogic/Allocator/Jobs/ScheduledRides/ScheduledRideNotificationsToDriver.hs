{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.ScheduledRides.ScheduledRideNotificationsToDriver where

import qualified Data.HashMap.Strict as HM
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Common as DInfo
import qualified Domain.Types.DriverInformation as Fields
import Domain.Types.TransporterConfig hiding (PickupNudgeChannel (..))
import Kernel.Prelude
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Error
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Scheduler
import SharedLogic.Allocator
import qualified SharedLogic.Booking as SBooking
import SharedLogic.ScheduledNotifications
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.DriverInformation as QDI
import Tools.Error
import qualified Tools.Fields as Fields

sendScheduledRideNotificationsToDriver ::
  (ScheduleNotificationFlow m r, HasKafkaProducer r) =>
  Job 'ScheduledRideNotificationsToDriver ->
  m ExecutionResult
sendScheduledRideNotificationsToDriver Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      merchantOpCityId = jobData.merchantOperatingCityId
      bookingId = jobData.bookingId
      driverId = jobData.driverId
      notificationType = jobData.notificationType
      notificationKey = jobData.notificationKey
      onlyIfOffline = jobData.onlyIfOffline
      merchantId = jobData.merchantId
  booking <- QB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  driverInfo <- QDI.findById driverId >>= fromMaybeM DriverInfoNotFound
  let isNotificationRequired = not onlyIfOffline || (driverInfo.mode /= Just DInfo.ONLINE)
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  if booking.status `elem` (DB.CANCELLED : SBooking.replacedBookingStatuses)
    then return Complete
    else do
      when isNotificationRequired do
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
        let maybeAppId = (HM.lookup RentalAppletID . exotelMap) =<< transporterConfig.exotelAppIdMapping
        sendCommunicationToDriver $ SendCommunicationToDriverReq {entityId = Just booking.id.getId, messageTransformer = formatMessageTransformer booking merchant.shortId, ..}
      -- one row, one reminder: several reminders before the pickup are several rows, never a repeat of one (a job queued
      -- before this change with an interval runs once too)
      return Complete

sendTagActionNotification ::
  (ScheduleNotificationFlow m r, HasKafkaProducer r) =>
  Job 'ScheduleTagActionNotification ->
  m ExecutionResult
sendTagActionNotification Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      merchantOpCityId = jobData.merchantOperatingCityId
      driverId = jobData.driverId
      notificationType = jobData.notificationType
      notificationKey = jobData.notificationKey
      merchantId = jobData.merchantId
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  sendCommunicationToDriver $ SendCommunicationToDriverReq {maybeAppId = Nothing, entityId = Nothing, messageTransformer = identity, ..}
  return Complete
