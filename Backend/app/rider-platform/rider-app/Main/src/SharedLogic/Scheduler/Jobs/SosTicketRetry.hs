{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Retries creating the support ticket of a non-ride SOS after the first attempt failed.
-- Each run makes one attempt. On failure it schedules the next run with a longer wait;
-- after the last wait has been used it stops and logs an error.
module SharedLogic.Scheduler.Jobs.SosTicketRetry where

import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as Fields
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Safety.Domain.Types.Sos as SafetyDSos
import qualified Safety.Storage.Queries.Sos as SafetyQSos
import SharedLogic.JobScheduler
import SharedLogic.SosTicket (tryCreateNonRideSupportTicket)
import Storage.Beam.SchedulerJob ()
import Storage.Beam.Sos ()
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import Tools.Error

-- | Wait before each retry (retry 1 to 5). After the first failed attempt the
-- retries run about 5 s, 20 s, 1 min 20 s, 3 min 20 s and 8 min 20 s later.
sosTicketRetryDelays :: [NominalDiffTime]
sosTicketRetryDelays = [5, 15, 60, 120, 300]

-- | Schedule retry number @attempt@ (1 to 5). Past the last one it only logs.
scheduleSosTicketRetry :: (JobCreator r m, MonadFlow m) => DP.Person -> Id SafetyDSos.Sos -> Int -> m ()
scheduleSosTicketRetry person sosId attempt =
  case drop (attempt - 1) sosTicketRetryDelays of
    delay : _ -> do
      createJobIn @_ @'SosTicketRetry (Just person.merchantId) (Just person.merchantOperatingCityId) delay SosTicketRetryJobData {sosId, personId = person.id, attempt}
      logInfo $ "Scheduled SOS ticket retry " <> show attempt <> " for sosId=" <> sosId.getId <> " in " <> show delay
    [] -> logError $ "SOS ticket retries exhausted, sosId=" <> sosId.getId <> " has no ticket"

sendSosTicketRetry ::
  ( EncFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EsqDBFlow m r,
    SchedulerFlow r,
    JobCreator r m
  ) =>
  Job 'SosTicketRetry ->
  m ExecutionResult
sendSosTicketRetry Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      attempt = jobData.attempt
  sos <- SafetyQSos.findById jobData.sosId >>= fromMaybeM (InvalidRequest $ "SOS not found for ticket retry: " <> jobData.sosId.getId)
  if isJust sos.ticketId || isJust sos.rideId
    then logInfo $ "SOS ticket retry " <> show attempt <> " skipped (already has a ticket, or is ride based) sosId=" <> sos.id.getId
    else do
      person <- QPerson.findById jobData.personId >>= fromMaybeM (PersonDoesNotExist jobData.personId.getId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
      if not riderConfig.enableSupportForSafety
        then logInfo $ "SOS ticket retry " <> show attempt <> " skipped (support for safety is off) sosId=" <> sos.id.getId
        else do
          mbTicketId <- tryCreateNonRideSupportTicket ("createTicket:sosRetry:" <> show attempt) sos.flow person sos.id riderConfig
          case mbTicketId of
            Just ticketId -> SafetyQSos.updateTicketId (Just ticketId) sos.id
            Nothing -> scheduleSosTicketRetry person sos.id (attempt + 1)
  pure Complete
