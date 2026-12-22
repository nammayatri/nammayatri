{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Where the pass domain meets the points purse, so 'SharedLogic.FRFSPassOverride' stays free of
-- finance-ledger constraints.
module SharedLogic.OnePass
  ( -- * Offering
    applicablePassesWithPoints,
    purseBalancesFor,
    availablePointsForTermId,
    hasReservationForSearch,
    heldPointsForSearches,
    terminalWithoutTicketStatuses,

    -- * Redemption, reached from a booking
    HoldError (..),
    reserveForSearches,
    termForBooking,
    settleRedemption,
    settleRedemptionForBooking,
    releaseRedemption,
    reverseRedemption,
    reverseGrant,
  )
where

import qualified BecknV2.FRFS.Enums as Spec
import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBookingStatus
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.PassOverrideConfig as DPassOverrideConfig
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPPP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Error.Types (FinanceError)
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import SharedLogic.Finance.PassPoints (HoldError (..))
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

-- | Spendable balance of each named purse. A purse that cannot be read is absent from the result,
-- which the caller treats as "not offerable".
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
      fmap (purchasedPassId,) <$> PassPoints.purseAvailable person.merchantId.getId person.id person.merchantOperatingCityId purchasedPassId

-- | Spendable balance of the purse behind one term; 'Nothing' when the term or its purse does not exist.
availablePointsForTermId ::
  (OnePassFlow m r) =>
  Id DPPP.PurchasedPassPayment ->
  m (Maybe HighPrecMoney)
availablePointsForTermId termId =
  QPurchasedPassPayment.findByPrimaryKey termId
    >>= maybe (pure Nothing) (\term -> PassPoints.purseAvailable term.merchantId.getId term.personId term.merchantOperatingCityId term.purchasedPassId)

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

reserveForSearches ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  [(Id DFRFSSearch.FRFSSearch, HighPrecMoney)] ->
  m (Either HoldError ())
reserveForSearches term legs = do
  ensureGranted term
  void <$> PassPoints.holdForSearches term legs

-- | A term's grant can fail silently and never be retried. Retried here, safe to repeat since the
-- kernel's own reference-id idempotency makes an already-landed grant a no-op.
ensureGranted :: (OnePassFlow m r, Finance.HasActorInfo m r) => DPPP.PurchasedPassPayment -> m ()
ensureGranted term
  | not (PassPoints.isTermGranted term.status) = pure ()
  | otherwise =
    FRFSPassOverride.pointsConfigForPayment term >>= \case
      Nothing -> pure ()
      Just pointsConfig ->
        void . withTryCatch "OnePass:ensureGranted" $
          PassPoints.grantPoints term (DPassOverrideConfig.grantedPoints pointsConfig)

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
settleRedemptionForBooking booking = withBookingTerm booking $ \term -> PassPoints.settleHold term booking.searchId

-- | Return the points a booking reserved, because no ticket was issued.
releaseRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m ()
releaseRedemption booking reason = withBookingTerm booking $ \term -> PassPoints.voidHold term booking.searchId reason

-- | Credit back the points a booking spent, because its ticket went away. Voids instead when the
-- redemption was only reserved. Returns the ledger's refusal rather than swallowing it; see
-- 'PassPoints.reverseSettled'.
reverseRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m (Either FinanceError ())
reverseRedemption booking reason =
  termForBooking booking >>= maybe (pure (Right ())) (\term -> PassPoints.reverseSettled term booking.searchId reason)

-- | Claw back a refunded term's grant. A safe no-op for any non-points term, since it never had a purse.
reverseGrant ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Text ->
  m (Either FinanceError ())
reverseGrant = PassPoints.reverseGrant

withBookingTerm :: (CacheFlow m r, EsqDBFlow m r) => DFRFSTicketBooking.FRFSTicketBooking -> (DPPP.PurchasedPassPayment -> m ()) -> m ()
withBookingTerm booking f = termForBooking booking >>= maybe (pure ()) f

hasReservationForSearch :: (OnePassFlow m r) => DPPP.PurchasedPassPayment -> Id DFRFSSearch.FRFSSearch -> m Bool
hasReservationForSearch = PassPoints.hasReservationForSearch

heldPointsForSearches :: (OnePassFlow m r) => Id DPPP.PurchasedPassPayment -> [Id DFRFSSearch.FRFSSearch] -> m HighPrecMoney
heldPointsForSearches termId searchIds =
  QPurchasedPassPayment.findByPrimaryKey termId
    >>= maybe (pure 0) (\term -> PassPoints.heldAmountForSearches term searchIds)

-- | Booking states that ended with no ticket, so the points reserved for them are owed back. Shared
-- by the booking handler and the sweep so they cannot disagree.
terminalWithoutTicketStatuses :: [DFRFSTicketBookingStatus.FRFSTicketBookingStatus]
terminalWithoutTicketStatuses =
  [ DFRFSTicketBookingStatus.FAILED,
    DFRFSTicketBookingStatus.CANCELLED,
    DFRFSTicketBookingStatus.COUNTER_CANCELLED
  ]
