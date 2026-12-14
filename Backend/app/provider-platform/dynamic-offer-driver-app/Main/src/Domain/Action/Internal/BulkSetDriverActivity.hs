{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Bulk driver status change started by Plasma (for example "set this cohort ONLINE at 8 PM").
--
-- It replaces the FCM @UPDATE_STORAGE update_driver_status@ push, after which every app called
-- @POST /ui/driver/setActivity@ within seconds of the others. Here Plasma sends the driver ids,
-- and the backend runs the same 'Domain.Action.UI.Driver.setActivity' for each of them in the
-- allocator, at a rate the backend chooses ('driversPerJob' every 'jobStartSpacing').
module Domain.Action.Internal.BulkSetDriverActivity
  ( BulkSetDriverActivityReq (..),
    BulkSetDriverActivityRes (..),
    bulkSetDriverActivity,
  )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List.Split (chunksOf)
import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.Allocator (AllocatorJobType (..), BulkSetDriverActivityJobData (..))
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant as CQM

data BulkSetDriverActivityReq = BulkSetDriverActivityReq
  { -- | The merchant whose 'internalApiKey' is the @token@ header. Each driver keeps their own
    -- city, read from their Person row, as the app's login token gave it.
    merchantId :: Id DM.Merchant,
    -- | At most 'maxDriversPerRequest'; a bigger audience is sent as several requests (one per
    -- Plasma cohort page). Drivers of another merchant are skipped by the job.
    driverIds :: [Id DP.Person],
    -- | ONLINE or SILENT turn the driver active, OFFLINE turns them inactive, as the app's
    -- @update_driver_status@ storage value did.
    mode :: DCommon.DriverMode
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data BulkSetDriverActivityRes = BulkSetDriverActivityRes
  { -- | Distinct driver ids queued.
    queuedDrivers :: Int,
    -- | Seconds from now until the first and the last job of this request starts. The last one
    -- grows with every request already queued for the merchant, since the merchant shares one queue.
    firstJobStartsInSeconds :: Int,
    lastJobStartsInSeconds :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | Same size as one Plasma cohort page.
maxDriversPerRequest :: Int
maxDriversPerRequest = 1000

-- | Drivers handled one after another by one allocator job.
driversPerJob :: Int
driversPerJob = 50

-- | Gap between two job start times for one merchant. With 'driversPerJob' it sets the rate the
-- backend takes: 50 drivers every 0.25 s = 200 drivers/s, so 1 lakh drivers take about 8.3 min.
-- This is the one dial to turn after measuring the driver app and its Redis/DB under that load.
jobStartSpacing :: NominalDiffTime
jobStartSpacing = 0.25

bulkSetDriverActivity :: Maybe Text -> BulkSetDriverActivityReq -> Flow BulkSetDriverActivityRes
bulkSetDriverActivity mbInternalApiKey req = do
  merchant <- CQM.findById req.merchantId >>= fromMaybeM (MerchantNotFound req.merchantId.getId)
  unless (Just merchant.internalApiKey == mbInternalApiKey) $
    throwError (AuthBlocked "Invalid internal api key")
  let distinctDriverIds = nubOrd req.driverIds
      driverIdsPerJob = chunksOf driversPerJob distinctDriverIds
      jobCount = length driverIdsPerJob
  when (null distinctDriverIds) $ throwError (InvalidRequest "driverIds is empty")
  when (length distinctDriverIds > maxDriversPerRequest) $
    throwError (InvalidRequest $ "At most " <> show maxDriversPerRequest <> " driverIds per request")
  firstJobSlot <- reserveJobStartSlots merchant.id jobCount
  forM_ (zip [firstJobSlot ..] driverIdsPerJob) $ \(jobSlot, jobDriverIds) ->
    createJobIn @_ @'BulkSetDriverActivity
      (Just merchant.id)
      Nothing
      (jobStartDelay jobSlot)
      BulkSetDriverActivityJobData
        { merchantId = merchant.id,
          driverIds = jobDriverIds,
          mode = req.mode
        }
  let lastJobSlot = firstJobSlot + fromIntegral jobCount - 1
  logInfo $
    "BulkSetDriverActivity: queued " <> show (length distinctDriverIds) <> " drivers in " <> show jobCount
      <> " jobs for merchant "
      <> merchant.id.getId
      <> ", mode "
      <> show req.mode
      <> ", job slots "
      <> show firstJobSlot
      <> ".."
      <> show lastJobSlot
  pure
    BulkSetDriverActivityRes
      { queuedDrivers = length distinctDriverIds,
        firstJobStartsInSeconds = ceiling (jobStartDelay firstJobSlot),
        lastJobStartsInSeconds = ceiling (jobStartDelay lastJobSlot)
      }
  where
    jobStartDelay :: Integer -> NominalDiffTime
    jobStartDelay jobSlot = fromIntegral jobSlot * jobStartSpacing

-- | Takes the next @jobCount@ job start slots of the merchant's queue and returns the first one.
-- Concurrent requests get disjoint slots (one INCRBY), so pages Plasma sends at the same moment
-- still run one after another instead of together. The key lives until shortly after its last
-- slot: once the queue has drained, a new run starts again at slot 0.
reserveJobStartSlots :: Id DM.Merchant -> Int -> Flow Integer
reserveJobStartSlots merchantId jobCount = do
  let nextJobSlotKey = "BulkSetDriverActivity:NextSlot:" <> merchantId.getId
  totalSlotsReserved <- Redis.incrby nextJobSlotKey (fromIntegral jobCount)
  Redis.expire nextJobSlotKey (ceiling (fromIntegral totalSlotsReserved * jobStartSpacing) + 60)
  pure (totalSlotsReserved - fromIntegral jobCount)
