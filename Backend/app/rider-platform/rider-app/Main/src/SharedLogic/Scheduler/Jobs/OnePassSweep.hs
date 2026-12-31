{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | One Pass's self-healing pass over reservations that outlived their booking. It does not retry
-- grants.
--
-- Everything One Pass does is idempotent, which is what makes a sweep sufficient rather than a
-- liability. A pod that dies between reserving points and confirming a ticket leaves a PENDING
-- ledger entry; one that dies between the ticket and the settle leaves the same entry with a
-- confirmed booking behind it. The difference is visible in the booking's own status, so that is
-- what this reads — no finance-kernel query to add, and the decision is made from the state that
-- actually matters.
--
-- Driven off bookings rather than off the ledger for the same reason: a stale reservation always has
-- a booking, and a booking is bounded by city and time in a way a purse's redemption history is not.
module SharedLogic.Scheduler.Jobs.OnePassSweep where

import qualified Data.Set as Set
import qualified Domain.Types.FRFSTicketBooking as Fields
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBookingStatus
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import SharedLogic.JobScheduler
import qualified SharedLogic.OnePass as OnePass
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.FRFSTicketBookingExtra as QFRFSTicketBookingExtra

-- | How far back a sweep looks. Wide enough to cover a pod restart and a BPP callback arriving late,
-- narrow enough that one run reads a bounded slice.
sweepWindowSeconds :: NominalDiffTime
sweepWindowSeconds = 6 * 60 * 60

-- | How long a reservation is left alone before it counts as stale. A booking still inside its own
-- confirm window is in flight, not stranded, and releasing its points would let the rider spend
-- value a ticket is about to consume.
staleReservationSeconds :: NominalDiffTime
staleReservationSeconds = 30 * 60

-- | Bookings read per page; a run pages past this via 'sweepPages' instead of stopping here.
sweepBatchSize :: Int
sweepBatchSize = 500

-- | Pages one run will follow before giving up for the next run -- a circuit breaker, not an expected limit.
maxSweepPages :: Int
maxSweepPages = 200

-- | Between runs. Points are not stranded in a way the rider notices within minutes — a reservation
-- only withholds balance — so this is paced for cost, not latency.
sweepIntervalSeconds :: NominalDiffTime
sweepIntervalSeconds = 15 * 60

onePassSweep ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EncFlow m r,
    SchedulerFlow r,
    Hedis.HedisFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Job 'OnePassSweep ->
  m ExecutionResult
onePassSweep Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      merchantId = jobData.merchantId
      merchantOpCityId = jobData.merchantOperatingCityId
  now <- getCurrentTime
  let changedAfter = addUTCTime (negate sweepWindowSeconds) now
  -- A run that throws must still schedule the next one: an uncaught error ends the chain, and the next run's window re-reads what this one missed.
  withTryCatch "OnePassSweep:sweep" (sweepPages merchantOpCityId now changedAfter (0 :: Int) Set.empty (0 :: Int, 0 :: Int, 0 :: Int, 0 :: Int)) >>= \case
    Right (settled, released, skipped, total) ->
      logInfo $
        "OnePassSweep: read " <> show total <> " pass-funded booking(s), settled=" <> show settled
          <> " released="
          <> show released
          <> " skipped="
          <> show skipped
    Left err -> logError $ "OnePassSweep: run failed, left to the next run err=" <> show err
  scheduled <- scheduleNext merchantId merchantOpCityId
  -- A chain that loses its successor stops sweeping that city for good, and nothing else creates
  -- one -- so let the scheduler retry this run rather than reporting a success that ends the chain.
  pure (if scheduled then Complete else Retry)
  where
    -- Keyset-paginates on updatedAt past more than sweepBatchSize rows; seenIds drops the inclusive
    -- bound's boundary duplicates and stops us if a tie cluster is too big to advance past.
    sweepPages merchantOpCityId now changedAfter page seenIds acc@(settled, released, skipped, total)
      | page >= maxSweepPages = do
        logError $ "OnePassSweep: hit the page cap, stopping early changedAfter=" <> show changedAfter
        pure acc
      | otherwise = do
        bookings <- QFRFSTicketBookingExtra.findPassFundedChangedAfter merchantOpCityId changedAfter (Just sweepBatchSize)
        let newBookings = filter (\b -> not (Set.member b.id seenIds)) bookings
        case bookings of
          [] -> pure acc
          _
            | null newBookings -> do
              logError $ "OnePassSweep: a tie cluster at one instant can't be paginated past, stopping early changedAfter=" <> show changedAfter
              pure acc
          _ -> do
            (settled', released', skipped') <- foldM (resolveOne now) (settled, released, skipped) newBookings
            let total' = total + length newBookings
                seenIds' = foldr (Set.insert . (.id)) seenIds bookings
            if length bookings < sweepBatchSize
              then pure (settled', released', skipped', total')
              else sweepPages merchantOpCityId now (maximum (map (.updatedAt) bookings)) (page + 1) seenIds' (settled', released', skipped', total')

    resolveOne now (settled, released, skipped) booking
      -- A confirmed ticket's points are spent. Settling is a no-op once it already has been, so this
      -- costs nothing on the overwhelming majority of rows and repairs the one where the pod died
      -- between the ticket and the settle.
      | booking.status == DFRFSTicketBookingStatus.CONFIRMED = do
        void . withTryCatch "OnePassSweep:settle" $ OnePass.settleRedemptionForBooking booking
        pure (settled + 1, released, skipped)
      -- No ticket, and none coming: the reservation is dead weight on the purse.
      | booking.status `elem` OnePass.terminalWithoutTicketStatuses = do
        -- A COUNTER_CANCELLED booking is normally just released (rider travelled, no refund), unless
        -- an operator-cancel's own reversal (FRFSCancel.hs) failed and left this marker set.
        reverseOwed <-
          if booking.status == DFRFSTicketBookingStatus.COUNTER_CANCELLED
            then FRFSPassOverride.hasPendingPointsRefund booking.id
            else pure True
        if not reverseOwed
          then void . withTryCatch "OnePassSweep:release" $ OnePass.releaseRedemption booking "One Pass sweep: booking ended without a ticket"
          else -- With the rider's cancellation charge, or a retry after a failed charge would hand the charge back.

            withTryCatch "OnePassSweep:reverse" (OnePass.reverseRedemptionCharging booking "One Pass sweep: booking ended without a ticket" (OnePass.riderCancellationCharge booking)) >>= \case
              Right (Right ()) -> when (booking.status == DFRFSTicketBookingStatus.COUNTER_CANCELLED) $ FRFSPassOverride.clearPendingPointsRefund booking.id
              _ -> pure ()
        pure (settled, released + 1, skipped)
      -- Still in flight, or stuck past every window it had. Past the window it is stranded, and the
      -- rider is owed their points back; inside it, a ticket may still arrive and the reservation is
      -- doing its job.
      | isStranded now booking = do
        logInfo $ "OnePassSweep: releasing a stranded reservation bookingId=" <> booking.id.getId <> " status=" <> show booking.status
        void . withTryCatch "OnePassSweep:releaseStranded" $ OnePass.releaseRedemption booking "One Pass sweep: booking never reached a ticket"
        pure (settled, released + 1, skipped)
      | otherwise = pure (settled, released, skipped + 1)

    -- Past its own confirm deadline AND past the grace period, so a booking whose callback is merely
    -- slow is left alone.
    isStranded now booking =
      booking.validTill < now
        && addUTCTime staleReservationSeconds booking.updatedAt < now

    scheduleNext merchantId merchantOpCityId =
      withTryCatch "OnePassSweep:scheduleNext" (createJobIn @_ @'OnePassSweep (Just merchantId) (Just merchantOpCityId) sweepIntervalSeconds (OnePassSweepJobData {merchantId = merchantId, merchantOperatingCityId = merchantOpCityId})) >>= \case
        Right _ -> pure True
        Left err -> do
          logError $ "OnePassSweep: could not schedule the next run, asking the scheduler to retry this one err=" <> show err
          pure False
