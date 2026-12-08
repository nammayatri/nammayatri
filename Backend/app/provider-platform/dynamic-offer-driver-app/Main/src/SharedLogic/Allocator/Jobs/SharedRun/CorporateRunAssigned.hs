{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Tells the rider app a driver took a corporate-shuttle run (SharedLogic.SharedRun.Corporate.queueRunAssigned), so it
-- puts the trip's employees on the ride. The ride is read when the job runs, so the rider app gets its current state
-- (still waiting for activation or not). A failed call is tried again until the rider app has linked the run; a ride
-- that is already over (the driver dropped it, or it ended) is not linked any more.
module SharedLogic.Allocator.Jobs.SharedRun.CorporateRunAssigned
  ( deliverCorporateRunAssigned,
  )
where

import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Scheduler
import SharedLogic.Allocator
import qualified SharedLogic.Allocator.Jobs.ScheduledRides.ScheduledRideAssignedOnUpdate as ScheduledRide
import qualified SharedLogic.SharedRun.Corporate as CorporateRun
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.Vehicle as QVeh

deliverCorporateRunAssigned ::
  ScheduledRide.ScheduledRideAssignedOnUpdateFlow m r c =>
  Job 'CorporateRunAssigned ->
  m ExecutionResult
deliverCorporateRunAssigned Job {id, jobInfo, createdAt} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      what = "corporate run " <> jobData.bookingId.getId <> " (ride " <> jobData.rideId.getId <> ") assigned"
  QRide.findById jobData.rideId >>= \case
    Nothing -> pure $ Terminate "ride not found"
    Just ride
      | ride.status `elem` [DRide.CANCELLED, DRide.COMPLETED] -> do
        -- cancelled: the driver dropped it and the next driver's own job links the run; completed: too late to matter
        logInfo $ what <> ": the ride is already " <> show ride.status <> "; not linked"
        pure Complete
      | otherwise -> do
        res <- withTryCatch "corporateRunAssigned" $ do
          booking <- QBooking.findById jobData.bookingId >>= fromMaybeM (BookingNotFound jobData.bookingId.getId)
          driver <- QP.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
          vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (VehicleNotFound ride.driverId.getId)
          transporterConfig :: DTC.TransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound ride.merchantOperatingCityId.getId)
          merchant :: DM.Merchant <- CQM.findById (booking :: DRB.Booking).providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
          CorporateRun.sendRunAssigned transporterConfig.timeDiffFromUtc merchant.subscriberId.getShortId booking ride driver vehicle
        either (CorporateRun.retryOrGiveUp what createdAt) (const $ pure Complete) res
