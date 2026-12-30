{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.WaybillTripReminder
  ( runWaybillTripReminder,
  )
where

import BecknV2.FRFS.Enums (VehicleCategory (..))
import qualified Data.HashMap.Strict as HM
import Domain.Action.UI.FRFSFleetOperator (makeTripIdFromWaybillNoAndTripNo)
import Domain.Types.CallStatus (CallEntityType (WaybillTrip))
import qualified Domain.Types.IntegratedBPPConfig as Fields
import Domain.Types.Merchant (Merchant)
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Domain.Types.RideRelatedNotificationConfig (NotificationType (CALL))
import Domain.Types.TransporterConfig (AppletKey (WaybillTripReminderAppletID), ExotelMapping (..), TransporterConfig, WaybillTripReminderConfig (..))
import Domain.Utils (mapConcurrentlyInChunks)
import Kernel.Prelude
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.GtfsDataServer.Flow as NandiFlow
import Lib.GtfsDataServer.Types (GimsStartingTrip (..))
import Lib.Scheduler
import SharedLogic.Allocator
import SharedLogic.Allocator.Jobs.ScheduledRides.ScheduledRideNotificationsToDriver (ScheduleNotificationFlow, SendCommunicationToDriverReq (..), sendCommunicationToDriver)
import SharedLogic.IntegratedBPPConfig (findFirstIbppConfigByCityAndVehicle, getGimsBaseUrl)
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.CallStatusExtra as QCallStatus
import qualified Storage.Queries.PersonExtra as QPerson
import qualified Tools.Fields as Fields
import Tools.Metrics (CoreMetrics)

type WaybillTripReminderFlow m r c =
  ( ScheduleNotificationFlow m r,
    HasKafkaProducer r,
    CoreMetrics m,
    HasShortDurationRetryCfg r c,
    HasRequestId r
  )

configLookupRetryDelay :: NominalDiffTime
configLookupRetryDelay = 300

data ReminderSettings = ReminderSettings
  { leadTime :: NominalDiffTime,
    scanInterval :: NominalDiffTime,
    callConcurrency :: Int,
    appletId :: Text
  }

reminderSettings :: TransporterConfig -> Maybe ReminderSettings
reminderSettings config = do
  WaybillTripReminderConfig {leadTime, scanInterval, callConcurrency} <- config.waybillTripReminderConfig
  appletId <- HM.lookup WaybillTripReminderAppletID . exotelMap =<< config.exotelAppIdMapping
  guard (scanInterval.getSeconds > 0 && leadTime.getSeconds > scanInterval.getSeconds && callConcurrency > 0)
  pure
    ReminderSettings
      { leadTime = secondsToNominalDiffTime leadTime,
        scanInterval = secondsToNominalDiffTime scanInterval,
        callConcurrency,
        appletId
      }

runWaybillTripReminder :: WaybillTripReminderFlow m r c => Job 'WaybillTripReminder -> m ExecutionResult
runWaybillTripReminder Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
  configResult <-
    withTryCatch "WaybillTripReminder:config" $
      getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = jobData.merchantOperatingCityId.getId}) Nothing
        >>= fromMaybeM (TransporterConfigNotFound jobData.merchantOperatingCityId.getId)
  case configResult of
    Left err -> do
      logError $ "WaybillTripReminder: config lookup failed, retrying: " <> show err
      now <- getCurrentTime
      pure (ReSchedule (addUTCTime configLookupRetryDelay now))
    Right config -> runWithConfig jobData config

runWithConfig :: WaybillTripReminderFlow m r c => WaybillTripReminderJobData -> TransporterConfig -> m ExecutionResult
runWithConfig jobData config =
  case reminderSettings config of
    Nothing -> do
      logError "WaybillTripReminder: waybillTripReminderConfig or WaybillTripReminderAppletID not configured, or lead time not greater than scan interval, stopping"
      pure Complete
    Just settings -> do
      now <- getCurrentTime
      result <- withTryCatch "WaybillTripReminder:run" $ remindTripsStartingSoon jobData settings now
      either (\err -> logError $ "WaybillTripReminder: run failed: " <> show err) pure result
      pure (ReSchedule (addUTCTime settings.scanInterval now))

remindTripsStartingSoon :: WaybillTripReminderFlow m r c => WaybillTripReminderJobData -> ReminderSettings -> UTCTime -> m ()
remindTripsStartingSoon jobData settings now = do
  integratedBPPConfig <- findFirstIbppConfigByCityAndVehicle jobData.merchantOperatingCityId (show BUS)
  baseUrl <- getGimsBaseUrl integratedBPPConfig
  merchant <- CQM.findById jobData.merchantId >>= fromMaybeM (MerchantDoesNotExist jobData.merchantId.getId)
  let from = addUTCTime settings.scanInterval now
      to = addUTCTime (settings.leadTime + settings.scanInterval) now
  trips <- NandiFlow.getFleetOperatorTrips baseUrl integratedBPPConfig.feedKey from to
  void $ mapConcurrentlyInChunks settings.callConcurrency "WaybillTripReminder:call" (callDriver merchant jobData.merchantOperatingCityId settings.appletId) trips
  logInfo $ "WaybillTripReminder: " <> show (length trips) <> " trip(s) starting in (" <> show from <> ", " <> show to <> "]"

callDriver :: WaybillTripReminderFlow m r c => Merchant -> Id MerchantOperatingCity -> Text -> GimsStartingTrip -> m ()
callDriver merchant merchantOpCityId appletId trip = do
  let entityId = makeTripIdFromWaybillNoAndTripNo trip.waybill_no trip.trip_number
  result <- withTryCatch ("WaybillTripReminder:" <> entityId) $ do
    alreadyCalled <- isJust <$> QCallStatus.findOneByEntityId (Just entityId)
    case trip.driver_token_no of
      _ | alreadyCalled -> pure ()
      Nothing -> logError $ "WaybillTripReminder: no driver token for " <> entityId
      Just driverToken ->
        QPerson.findByOperatorBadgeTokenAndMerchantId (Just driverToken) merchant.id >>= \case
          Nothing -> logError $ "WaybillTripReminder: no driver found for " <> entityId
          Just driver ->
            sendCommunicationToDriver
              SendCommunicationToDriverReq
                { notificationType = CALL,
                  notificationKey = "",
                  maybeAppId = Just appletId,
                  entityId = Just entityId,
                  entityType = Just WaybillTrip,
                  messageTransformer = identity,
                  merchant,
                  merchantOpCityId,
                  driverId = driver.id
                }
  either (\err -> logError $ "WaybillTripReminder: calling driver for " <> entityId <> " failed: " <> show err) pure result
