{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The daily clock of one city's shared-run engine: turns the city's timetables into runs, queues each new run's
-- driver search (SharedLogic.SharedRun.Materialise, in-process), logs the pass and re-arms itself. Started once per city from the
-- dashboard's scheduler trigger (MaterialiseSharedRunsTrigger).
module SharedLogic.Allocator.Jobs.SharedRun.MaterialiseSharedRuns
  ( materialiseSharedRuns,
  )
where

import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import SharedLogic.Allocator
import qualified SharedLogic.SharedRun.Materialise as Materialise
import qualified Storage.CachedQueries.Merchant as CQM

materialiseSharedRuns :: Materialise.MaterialiseFlow m r c => Job 'MaterialiseSharedRuns -> m ExecutionResult
materialiseSharedRuns Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
  ranAt <- getCurrentTime
  res <- withTryCatch "sharedRun:materialiseRuns" $ do
    merchant <- CQM.findById jobData.merchantId >>= fromMaybeM (MerchantNotFound jobData.merchantId.getId)
    Materialise.materialiseRuns merchant $
      Materialise.MaterialiseReq
        { merchantId = jobData.merchantId,
          merchantOperatingCityId = jobData.merchantOperatingCityId,
          serviceDate = Nothing,
          lookaheadDays = jobData.lookaheadDays
        }
  now <- getCurrentTime
  let nextRunAt = addUTCTime (fromIntegral (fromMaybe 86400 jobData.intervalSeconds)) now
  case res of
    Right resp -> logInfo $ "shared runs materialised for city " <> jobData.merchantOperatingCityId.getId <> ": " <> show resp
    Left err -> logError $ "shared runs: materialising city " <> jobData.merchantOperatingCityId.getId <> " failed: " <> show err
  Materialise.recordMaterialiseRun jobData.merchantOperatingCityId $
    Materialise.MaterialiseRunLog
      { ranAt,
        nextRunAt,
        passError = either (Just . show) (const Nothing) res,
        days = either (const []) (.days) res
      }
  pure $ ReSchedule nextRunAt
