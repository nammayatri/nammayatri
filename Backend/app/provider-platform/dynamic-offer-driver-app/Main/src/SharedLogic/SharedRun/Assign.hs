{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Handing a corporate-shuttle run to a driver without an offer. The allocator's batch for a SharedRoute search
-- tries this first for the NYOwned-tagged drivers in the pool, best stop score first; everyone else gets the
-- ordinary scheduled ride-request popup.
module SharedLogic.SharedRun.Assign
  ( nyOwnedTag,
    isNyOwnedTagged,
    runStopCodes,
    runLocations,
    stopScores,
    assignRun,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Map.Strict as Map
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.DriverStopPickupCount as Fields
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.Allocator (AllocatorJobType (..), ScheduledRideAssignedOnUpdateJobData (..))
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.Ride as SRide
import qualified SharedLogic.ScheduledBooking.OverlapCheck as SBOC
import qualified SharedLogic.SearchTryLocker as CS
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.DriverStopPickupCount as QDSPC
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import qualified Storage.Queries.SearchTry as QST
import Tools.Error

-- | The driver tag of the NY-owned fleet ("NYOwned#true" on person.driver_tag).
nyOwnedTag :: Text
nyOwnedTag = "NYOwned"

-- | Whether a pool result's tags (the JSON object convertTags builds) carry the NYOwned tag, with any value but false.
isNyOwnedTagged :: A.Value -> Bool
isNyOwnedTagged = \case
  A.Object keymap -> case AKM.lookup (AK.fromText nyOwnedTag) keymap of
    Nothing -> False
    Just (A.Bool False) -> False
    Just (A.String v) -> v /= "false"
    Just _ -> True
  _ -> False

-- | The stop codes of a run, first stop to last; the materialiser keeps each stop's code in its Location's address extras.
runStopCodes :: DRB.Booking -> [Text]
runStopCodes booking = mapMaybe (.address.extras) (runLocations booking)

runLocations :: DRB.Booking -> [DLoc.Location]
runLocations booking = booking.fromLocation : booking.stops <> maybeToList booking.toLocation

-- | Each driver's pickups over these stops, summed; a driver with none is absent.
stopScores :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Id DP.Person] -> [Text] -> m (Map.Map (Id DP.Person) Int)
stopScores driverIds stopCodes = do
  rows <- QDSPC.findAllByDriverIdsAndStopCodes driverIds stopCodes
  pure $ Map.fromListWith (+) [(row.driverId, row.pickupCount) | row <- rows]

-- | The scheduled accept, step for step with the scheduled branch of
-- Domain.Action.UI.Driver.acceptStaticOfferDriverRequest (the two must move together; that one runs only in the
-- driver app's Flow, so the allocator cannot call it): the overlap guard, off the scheduled board, the assignment
-- claim, the search try closed, ride creation and the driver's gate under the driver's hold lock, then the pre-ride
-- job. The checks on a driver choosing a ride for themselves (wallet floor, prepaid credits) do not apply: the run is
-- handed to the driver, never offered. No BAP is told (a shared run has none, see CallBAP.unlessSharedRun).
assignRun ::
  SRide.InitializeRideFlow m r c =>
  DM.Merchant ->
  DTC.TransporterConfig ->
  DRB.Booking ->
  DP.Person ->
  Maybe (Id DP.Person) ->
  Maybe DST.SearchTry ->
  DRide.ScheduledAcceptanceMode ->
  m DRide.Ride
assignRun merchant transporterConfig booking driver mbFleetOwnerId mbSearchTry acceptanceMode = do
  unless (booking.status == DRB.NEW) $ throwError RideRequestAlreadyAccepted
  SBOC.ensureNoScheduledOverlap merchant.id driver.id transporterConfig booking
  SBooking.removeBookingFromRedis booking
  claimed <- CS.tryMarkBookingAssignmentInprogress booking.id
  unless claimed $ do
    void $ SBooking.addScheduledBookingInRedis booking
    throwError RideRequestAlreadyAccepted
  (ride, _, _) <-
    CS.withDriverScheduledHoldLock driver.id $ do
      -- authoritative re-check under the lock; on a lost race, put the run back on the board before rejecting
      recheck <- withTryCatch "sharedRun:assignOverlapLocked" $ SBOC.ensureNoScheduledOverlap merchant.id driver.id transporterConfig booking
      case recheck of
        Right _ -> pure ()
        Left exc -> do
          CS.markBookingAssignmentCompleted booking.id
          void $ SBooking.addScheduledBookingInRedis booking
          throwM exc
      whenJust mbSearchTry $ \searchTry -> do
        QST.updateStatus DST.COMPLETED searchTry.id
        -- earlier batches' popups for this run must not stay acceptable
        QSRD.setInactiveBySTId Nothing searchTry.id.getId
      res <- SRide.initializeRide merchant driver booking Nothing Nothing Nothing Nothing mbFleetOwnerId False False (Just acceptanceMode)
      SBOC.updateLatestScheduledAsMin driver.id booking
      pure res
  now <- getCurrentTime
  let jobScheduledTime = max 2 (diffUTCTime booking.startTime now - transporterConfig.scheduleRideBufferTime)
  createJobIn @_ @'ScheduledRideAssignedOnUpdate (Just merchant.id) (Just booking.merchantOperatingCityId) jobScheduledTime $
    ScheduledRideAssignedOnUpdateJobData {driverId = driver.id, bookingId = booking.id, rideId = ride.id}
  CS.markBookingCancellationCompleted booking.id
  CS.markBookingAssignmentCompleted booking.id
  logInfo $ "shared run " <> booking.id.getId <> " assigned to NYOwned driver " <> driver.id.getId
  pure ride
