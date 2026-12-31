-- | What a cancelled FRFS booking gives back: the pass trip, the segmentation counters and the rider's cached stats. One copy,
-- for the BPP cancel callback and for the system cancels (shared-cab no-show, finding timeout), so they cannot drift.
module SharedLogic.FRFSCancelEffects (releaseCancelledBooking) where

import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonPTStats as DPUS
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.OnePass as OnePass
import qualified SharedLogic.PersonPTStats as SPUS
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Person as CQP
import qualified Storage.Queries.PersonStats as QPS

-- | @refundTrip@: the pass trip went out at confirm and comes back (the caller decides whether the booking ever spent it).
-- @decrementTicketsBooked@: the rider's tickets-booked counter is reversed (a rescheduled child never counted its own).
-- @pointsCharge@: what a One Pass purse keeps of the fare as the cancellation charge; 0 returns all of it.
-- Each step but the last is tried alone, so one failure skips nothing after it. Not crash-idempotent for the counters.
releaseCancelledBooking ::
  (CacheFlow m r, EsqDBFlow m r, MonadFlow m, EncFlow m r, FinanceBeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Bool ->
  Bool ->
  DFRFSTicketBooking.FRFSTicketBooking ->
  Maybe DP.Person ->
  Int ->
  HighPrecMoney ->
  m ()
releaseCancelledBooking refundTrip decrementTicketsBooked booking mbPerson quantity pointsCharge = do
  whenJust booking.overrideAppliedEntityId $ \entityId -> do
    when refundTrip $ do
      void . withTryCatch "FRFSCancelEffects:refundPassOverrideTrip" $
        FRFSPassOverride.refundPassOverrideTrip booking (Id entityId) quantity
      -- One Pass: the points, not a trip, come back. A no-op for every other kind of pass, and
      -- 'reverseRedemption' itself picks a reversal or a plain release by the entry's own state, so a
      -- cancellation landing before the settle is handled too.
      void . withTryCatch "FRFSCancelEffects:reverseRedemption" $ do
        FRFSPassOverride.claimPendingPointsRefund booking.id
        result <- OnePass.reverseRedemptionCharging booking "FRFS booking cancelled" pointsCharge
        -- Only on success: a refused reversal must stay marked, so a replayed cancel retries it.
        case result of
          Left _ -> pure ()
          Right () -> FRFSPassOverride.clearPendingPointsRefund booking.id
    void . withTryCatch "FRFSCancelEffects:releaseBookedTrip" $
      whenJust mbPerson $ \person ->
        FRFSPassOverride.releaseBookedTrip person (Id entityId) booking.id.getId (fromMaybe booking.createdAt booking.startTime)
  void . withTryCatch "FRFSCancelEffects:clearPSCache" $ CQP.clearPSCache booking.riderId
  case mbPerson of
    Nothing -> logError $ "FRFSCancelEffects: person " <> booking.riderId.getId <> " not found, stats reversal skipped"
    Just person ->
      withTryCatch "FRFSCancelEffects:reversePersonPTStats" (reverseStats person)
        >>= either (\e -> logError $ "Failed to reverse PersonPTStats for booking " <> booking.id.getId <> ": " <> show e) pure
  when decrementTicketsBooked . void $ QPS.incrementTicketsBookedInEvent booking.riderId (negate quantity)
  where
    reverseStats person = do
      purchaseEvent <- SPUS.mkPurchaseEvent person (Just booking.vehicleType) booking.serviceTierType DPUS.TICKET Nothing (Just quantity) booking.merchantId booking.merchantOperatingCityId
      SPUS.reversePurchase purchaseEvent
