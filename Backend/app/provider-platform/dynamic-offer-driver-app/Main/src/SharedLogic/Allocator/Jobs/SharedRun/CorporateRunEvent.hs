{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Delivers one corporate-shuttle run event to the rider app (SharedLogic.SharedRun.Corporate.queueRunEvent). A failed
-- call (the rider app down, or the run not linked there yet) is tried again in 30 s, until 3 h after it was queued.
module SharedLogic.Allocator.Jobs.SharedRun.CorporateRunEvent
  ( deliverCorporateRunEvent,
  )
where

import qualified Data.HashMap.Strict as HM
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import SharedLogic.Allocator
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.SharedRun.Corporate as CorporateRun
import Tools.Metrics (CoreMetrics)

deliverCorporateRunEvent ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r CallBAPInternal.AppBackendBapInternal,
    HasRequestId r
  ) =>
  Job 'CorporateRunEvent ->
  m ExecutionResult
deliverCorporateRunEvent Job {id, jobInfo, createdAt} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      what = "corporate run " <> jobData.bookingId.getId <> " (ride " <> maybe "-" (.getId) jobData.rideId <> "): " <> jobData.event
  bap <- asks (.appBackendBapInternal)
  res <-
    withTryCatch "corporateRunEvent" $
      CallBAPInternal.corporateRunEvent bap.apiKey bap.url $
        CallBAPInternal.CorporateRunEventReq
          { bppBookingId = jobData.bookingId.getId,
            bppRideId = (.getId) <$> jobData.rideId,
            event = jobData.event,
            stopLat = jobData.stopLat,
            stopLon = jobData.stopLon,
            cancelledBy = jobData.cancelledBy,
            message = jobData.message
          }
  case res of
    Left err -> CorporateRun.retryOrGiveUp what createdAt err
    Right _ -> do
      logInfo $ what <> " sent to the rider app"
      pure Complete
