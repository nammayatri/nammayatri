{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Handing a corporate-shuttle run to a driver without an offer. Every batch of a SharedRoute search tries this first
-- for the city's free NYOwned-tagged drivers, wherever they are and online or not: the vehicle that fits the run's
-- riders best first, then the most pickups at its stops. If none takes it, the batch's drivers whose vehicle has the
-- seats get the ordinary scheduled ride-request popup.
module SharedLogic.SharedRun.Assign
  ( nyOwnedTag,
    isNyOwnedTagged,
    runStopCodes,
    runLocations,
    stopScores,
    runSeats,
    NyOwnedCandidate (..),
    rankNyOwnedCandidates,
    nyOwnedCandidates,
    vehicleSeats,
    ensureSeatsFit,
    assignRun,
    pinnedRouteAllows,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import Data.List (partition, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.DriverInformation as Fields
import qualified Domain.Types.DriverStopPickupCount as Fields
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleServiceTier as Fields
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import SharedLogic.Allocator (AllocatorJobType (..), ScheduledRideAssignedOnUpdateJobData (..))
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.PassengerLuggage as SPL
import qualified SharedLogic.Ride as SRide
import qualified SharedLogic.ScheduledBooking.OverlapCheck as SBOC
import qualified SharedLogic.SearchTryLocker as CS
import SharedLogic.SharedRun.Corporate (isCorporateRun)
import Storage.Beam.SchedulerJob ()
import Storage.CachedQueries.NyOwnedDrivers (nyOwnedTag)
import qualified Storage.CachedQueries.NyOwnedDrivers as CQNyOwnedDrivers
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverStopPickupCount as QDSPC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import qualified Storage.Queries.SearchTry as QST
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error

-- | Whether a pool result's tags (the JSON object convertTags builds) carry the NYOwned tag, with any value but false.
isNyOwnedTagged :: A.Value -> Bool
isNyOwnedTagged = \case
  A.Object keymap -> case AKM.lookup (AK.fromText nyOwnedTag) keymap of
    Nothing -> False
    Just (A.Bool False) -> False
    Just (A.String v) -> v /= "false"
    Just _ -> True
  _ -> False

-- | A driver tagged ShuttleRoute#<route code> (kept to one route, e.g. for a demo) is offered only that route's runs;
-- a driver without the tag is offered any run.
pinnedRouteAllows :: Maybe Text -> A.Value -> Bool
pinnedRouteAllows mbRouteCode = \case
  A.Object keymap -> case AKM.lookup (AK.fromText "ShuttleRoute") keymap of
    Just (A.String pinned) -> Just (T.toUpper pinned) == (T.toUpper <$> mbRouteCode)
    _ -> True
  _ -> True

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

-- | The seats the run needs: its confirmed riders (numberOfPassengers, from the rider app's plan). Nothing for a run
-- made without a count, which any vehicle may take.
runSeats :: DRB.Booking -> Maybe Int
runSeats = (.numberOfPassengers)

-- | A vehicle's seats: its own capacity, else its run tier's seating capacity (as the driver pool counts them).
vehicleSeats :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> Maybe DV.Vehicle -> m (Maybe Int)
vehicleSeats booking mbVehicle = case mbVehicle >>= (.capacity) of
  Just seats -> pure (Just seats)
  Nothing -> (>>= (.seatingCapacity)) <$> CQVST.findByServiceTierTypeAndCityId booking.vehicleServiceTier booking.merchantOperatingCityId Nothing

-- | A corporate-shuttle run goes only to a vehicle with a seat for every rider: assigned silently, taken from the
-- scheduled list or assigned by ops alike. Any other booking passes.
ensureSeatsFit :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => DRB.Booking -> Id DP.Person -> m ()
ensureSeatsFit booking driverId =
  when (isCorporateRun booking) $
    whenJust (runSeats booking) $ \needed -> do
      seats <- QVehicle.findById driverId >>= vehicleSeats booking
      unless (SPL.seatsFit (Just needed) seats) $ throwError (VehicleSeatsTooFew needed seats)

-- | An NYOwned driver free to take a run: their vehicle's seats and their pickups at the run's stops.
data NyOwnedCandidate = NyOwnedCandidate
  { driverId :: Id DP.Person,
    seats :: Maybe Int,
    stopScore :: Int
  }
  deriving (Show, Eq)

-- | The order NYOwned drivers are offered a run in, distance aside: only those whose vehicle has the seats, the
-- smallest such vehicle first (so a small run does not take a big vehicle), then the most pickups at the run's
-- stops, then the driver id so the order is stable. A run with no seat count goes by pickups alone.
rankNyOwnedCandidates :: Maybe Int -> [NyOwnedCandidate] -> [NyOwnedCandidate]
rankNyOwnedCandidates needed = sortOn rank . filter (SPL.seatsFit needed . (.seats))
  where
    rank c = (if isJust needed then fromMaybe maxBound c.seats else 0, Down c.stopScore, c.driverId.getId)

-- | The city's NY-fleet drivers, from the city's Redis set (one read; kept by updateDriverTag) and their rows by id.
-- Only when the set is missing (first use, the daily expiry, a Redis flush) is person scanned for the tag, and the set
-- filled from it. Members that are no longer drivers of the city with an NYOwned tag are dropped from the set.
nyOwnedDriversOfCity :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => Id DMOC.MerchantOperatingCity -> m [DP.Person]
nyOwnedDriversOfCity cityId =
  CQNyOwnedDrivers.getCityMembers cityId >>= \case
    Just [] -> pure []
    Just memberIds -> do
      persons <- QPerson.getDriversByIdIn memberIds
      let stillTagged p = p.merchantOperatingCityId == cityId && p.role == DP.DRIVER && CQNyOwnedDrivers.hasNyOwnedTag p.driverTag
          (tagged, stale) = partition stillTagged persons
          gone = filter (`notElem` map (.id) persons) memberIds
      CQNyOwnedDrivers.dropMembers cityId (map (.id) stale <> gone)
      pure tagged
    Nothing -> do
      tagged <- QPerson.findAllDriversWithTagNameInCity cityId nyOwnedTag
      CQNyOwnedDrivers.fillCity cityId (map (.id) tagged)
      pure tagged

-- | The city's NYOwned drivers free for this run, ranked (rankNyOwnedCandidates). Free: tagged NYOwned (the tag
-- unexpired, its value not false), enabled, not blocked and not on a ride now; online or offline alike, wherever they
-- are. A driver who already lost this run (cancelled it, or dropped by the activation check, e.g. still offline when it
-- came due) is not handed it again, or every new search would give it back to them. A driver holding an overlapping
-- run is refused later by assignRun's overlap guard.
nyOwnedCandidates :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => DRB.Booking -> m [NyOwnedCandidate]
nyOwnedCandidates booking = do
  now <- getCurrentTime
  tagged <- nyOwnedDriversOfCity booking.merchantOperatingCityId
  let nyOwned = [p.id | p <- tagged, isNyOwnedTagged (Yudhishthira.convertTags (Yudhishthira.filterExpiredTags' now (fromMaybe [] p.driverTag)))]
  if null nyOwned
    then pure []
    else do
      infos <- QDI.findAllByDriverIds (getId <$> nyOwned)
      lostIt <- map (.driverId) . filter ((== DRide.CANCELLED) . (.status)) <$> QRide.findRidesByBookingId [booking.id]
      let free = [di.driverId | di <- infos, di.enabled, not di.blocked, not di.onRide, di.driverId `notElem` lostIt]
      vehicles <- QVehicle.findAllByDriverIds free
      let vehicleOf = Map.fromList [(v.driverId, v) | v <- vehicles]
      scores <- stopScores free (runStopCodes booking)
      candidates <- forM free $ \did -> do
        seats <- vehicleSeats booking (Map.lookup did vehicleOf)
        pure NyOwnedCandidate {driverId = did, seats, stopScore = Map.findWithDefault 0 did scores}
      pure (rankNyOwnedCandidates (runSeats booking) candidates)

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
  ensureSeatsFit booking driver.id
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
