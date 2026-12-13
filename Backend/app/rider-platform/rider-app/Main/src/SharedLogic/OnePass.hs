{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | One Pass, where the pass domain meets the points purse.
--
-- 'SharedLogic.FRFSPassOverride' decides which passes apply to a leg and what they do to a fare, and
-- knows nothing about the ledger. 'SharedLogic.Finance.PassPoints' owns the purse, and knows nothing
-- about FRFS. This module is the only place that holds both, which is what keeps the finance-ledger
-- constraints off every FRFS search and confirm path that would otherwise have to carry them.
module SharedLogic.OnePass
  ( -- * Offering
    applicablePassesWithPoints,
    purseBalancesFor,
    availablePointsForTermId,
    hasReservationForSearch,
    terminalWithoutTicketStatuses,

    -- * Redemption, reached from a booking
    termForBooking,
    settleRedemption,
    settleRedemptionForBooking,
    releaseRedemption,
    reverseRedemption,
  )
where

import qualified BecknV2.FRFS.Enums as Spec
import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBookingStatus
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPPP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.Finance.PassPoints as PassPoints
import Storage.Beam.Payment ()
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment

-- | Constraints a One Pass purse read or posting needs, on top of what the FRFS paths already carry.
type OnePassFlow m r =
  ( CacheFlow m r,
    EsqDBFlow m r,
    Redis.HedisFlow m r,
    FinanceBeamFlow.BeamFlow m r
  )

-- ---------------------------------------------------------------------------
-- Offering
-- ---------------------------------------------------------------------------

-- | The passes that apply to one leg, with every One Pass purse's balance attached.
--
-- 'FRFSPassOverride.getFRFSOverrideApplicablePassesByPersonId' with the purse read folded in: a
-- points candidate whose balance is unknown is never offered, so a failed purse read withholds the
-- pass rather than handing out a free ticket.
applicablePassesWithPoints ::
  (OnePassFlow m r) =>
  DIBC.IntegratedBPPConfig ->
  DP.Person ->
  Spec.VehicleCategory ->
  UTCTime ->
  Maybe Bool ->
  m [FRFSPassOverride.ApplicablePass]
applicablePassesWithPoints integratedBPPConfig person vehicleType tripTime mbClientHasPasses
  | integratedBPPConfig.passOverrideApplicable /= Just True = pure []
  | otherwise = do
    tripDay <- FRFSPassOverride.localTripDay person tripTime
    candidates <- FRFSPassOverride.loadPassCandidates person mbClientHasPasses tripDay
    balances <- purseBalancesFor person (FRFSPassOverride.pointsPassIds candidates)
    pure $ FRFSPassOverride.filterCandidatesForLeg (FRFSPassOverride.withPointsBalances balances candidates) vehicleType tripDay

-- | Spendable balance of each named purse. Reads go through the per-pass cache, so a journey asking
-- for the same purse once per leg costs one ledger read, not one per leg.
--
-- A purse that cannot be read is simply absent from the result: the caller treats that as "not
-- offerable", which is the safe direction.
purseBalancesFor ::
  (OnePassFlow m r) =>
  DP.Person ->
  [Id DPurchasedPass.PurchasedPass] ->
  m [(Id DPurchasedPass.PurchasedPass, HighPrecMoney)]
purseBalancesFor _ [] = pure []
purseBalancesFor person purchasedPassIds =
  fmap catMaybes . forM purchasedPassIds $ \purchasedPassId ->
    withTryCatch "OnePass:purseBalancesFor" (readOne purchasedPassId) >>= \case
      Right balance -> pure balance
      Left err -> do
        logError $ "OnePass:purseBalancesFor could not read a purse, the pass will not be offered passId=" <> purchasedPassId.getId <> " err=" <> show err
        pure Nothing
  where
    readOne purchasedPassId =
      PassPoints.findPointsAccount person.merchantId.getId person.id purchasedPassId >>= \case
        Nothing -> pure Nothing
        Just account -> Just . (purchasedPassId,) <$> PassPoints.availablePoints person.merchantOperatingCityId purchasedPassId account

-- | Spendable balance of the purse behind one pass purchase, for callers that hold a term id — the
-- journey-level affordability check. 'Nothing' when the term or its purse does not exist, which that
-- check reads as "no purse to weigh against".
availablePointsForTermId ::
  (OnePassFlow m r) =>
  Id DPPP.PurchasedPassPayment ->
  m (Maybe HighPrecMoney)
availablePointsForTermId termId =
  QPurchasedPassPayment.findByPrimaryKey termId >>= \case
    Nothing -> pure Nothing
    Just term ->
      PassPoints.findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
        Nothing -> pure Nothing
        Just account -> Just <$> PassPoints.availablePoints term.merchantOperatingCityId term.purchasedPassId account

-- ---------------------------------------------------------------------------
-- Redemption
-- ---------------------------------------------------------------------------

-- | The pass purchase a booking was funded by, which is what @overrideAppliedEntityId@ names.
termForBooking ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  m (Maybe DPPP.PurchasedPassPayment)
termForBooking booking =
  case booking.overrideAppliedEntityId of
    Nothing -> pure Nothing
    Just entityId -> QPurchasedPassPayment.findByPrimaryKey (Id entityId)

-- | Commit the points a booking reserved, now that its ticket exists.
--
-- Takes the term id the spend path resolved rather than re-reading it off the booking: the caller is
-- acting on 'FRFSPassOverride.PointsRedemptionToSettle', which already named it.
settleRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  Id DPPP.PurchasedPassPayment ->
  Id DFRFSSearch.FRFSSearch ->
  m ()
settleRedemption termId searchId =
  QPurchasedPassPayment.findByPrimaryKey termId >>= \case
    Nothing -> logError $ "OnePass:settleRedemption term not found termId=" <> termId.getId <> " searchId=" <> searchId.getId
    Just term -> PassPoints.settleHold term searchId

-- | 'settleRedemption' reached from a booking, for callers holding one rather than a resolved term.
settleRedemptionForBooking ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  m ()
settleRedemptionForBooking booking =
  termForBooking booking >>= \case
    Nothing -> pure ()
    Just term -> PassPoints.settleHold term booking.searchId

-- | Return the points a booking reserved, because no ticket was issued.
releaseRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m ()
releaseRedemption booking reason =
  termForBooking booking >>= \case
    Nothing -> pure ()
    Just term -> PassPoints.voidHold term booking.searchId reason

-- | Credit back the points a booking spent, because its ticket went away.
--
-- 'PassPoints.reverseSettled' decides between a reversal and a plain release by the entry's own
-- state, so a cancellation that lands before the settle is handled correctly too.
reverseRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m ()
reverseRedemption booking reason =
  termForBooking booking >>= \case
    Nothing -> pure ()
    Just term -> PassPoints.reverseSettled term booking.searchId reason

-- | Re-exported so the FRFS confirm path can ask the purse question without importing the ledger
-- layer directly.
hasReservationForSearch :: (OnePassFlow m r) => DPPP.PurchasedPassPayment -> Id DFRFSSearch.FRFSSearch -> m Bool
hasReservationForSearch = PassPoints.hasReservationForSearch

-- | Booking states that ended with no ticket, so the points reserved for them are owed back.
--
-- One definition for both readers -- the booking handler, which sees a terminal status returned
-- rather than thrown, and the sweep, which finds it later -- so they cannot disagree about which
-- bookings release their reservation.
terminalWithoutTicketStatuses :: [DFRFSTicketBookingStatus.FRFSTicketBookingStatus]
terminalWithoutTicketStatuses =
  [ DFRFSTicketBookingStatus.FAILED,
    DFRFSTicketBookingStatus.CANCELLED,
    DFRFSTicketBookingStatus.COUNTER_CANCELLED
  ]
