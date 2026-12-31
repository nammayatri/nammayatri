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
    pointsConfigForTermId,
    hasReservationForBooking,
    heldPointsForBookings,
    heldPointsForSearches,
    terminalWithoutTicketStatuses,

    -- * Redemption, reached from a booking
    HoldError (..),
    reserveForBooking,
    termForBooking,
    settleRedemption,
    settleRedemptionForBooking,
    releaseRedemption,
    reverseRedemption,
    reverseRedemptionCharging,
    riderCancellationCharge,
    reverseGrant,
    grantUnspent,
    refundingTermWithPoints,
  )
where

import qualified BecknV2.FRFS.Enums as Spec
import Control.Monad.Extra (findM, mapMaybeM)
import Data.Time (addDays, utctDay)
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
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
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

-- | The points config behind one term; 'Nothing' for a non-existent term or a non-points one.
pointsConfigForTermId ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DPPP.PurchasedPassPayment ->
  m (Maybe DPassOverrideConfig.PointsBenefitConfig)
pointsConfigForTermId termId =
  QPurchasedPassPayment.findByPrimaryKey termId
    >>= maybe (pure Nothing) FRFSPassOverride.pointsConfigForPayment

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

reserveForBooking ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  HighPrecMoney ->
  m (Either HoldError ())
reserveForBooking term bookingId amount =
  refundingTermWithPoints term.personId >>= \case
    Just refunding -> do
      logError $ "OnePass:reserveForBooking purse frozen by a refund in progress termId=" <> refunding.id.getId <> " bookingId=" <> bookingId.getId
      pure . Left $ TermNotSpendable refunding.status
    Nothing -> do
      ensureGranted term
      PassPoints.holdForBooking term bookingId amount

-- | A refund takes its points back only when it succeeds, so until then nothing may spend from or add to the purse.
refundingTermWithPoints :: (OnePassFlow m r) => Id DP.Person -> m (Maybe DPPP.PurchasedPassPayment)
refundingTermWithPoints personId =
  QPurchasedPassPayment.findAllByPersonIdAndStatuses Nothing Nothing personId [DPurchasedPass.RefundPending, DPurchasedPass.RefundInitiated]
    >>= findM PassPoints.grantLive

-- | How recently a sibling must have started to still be worth a grant retry, on startDate rather
-- than endDate -- a long-validity term stays Active for months after any retry would have landed.
grantRetryWindowDays :: Integer
grantRetryWindowDays = 7

-- | A term's grant can fail silently and never be retried. Retries 'term' itself unconditionally,
-- plus every recent granted-status sibling, queried directly with no row cap to drop rows by.
ensureGranted :: (OnePassFlow m r, Finance.HasActorInfo m r) => DPPP.PurchasedPassPayment -> m ()
ensureGranted term = do
  today <- utctDay <$> getCurrentTime
  let cutoff = addDays (negate grantRetryWindowDays) today
      forStatus status = QPurchasedPassPayment.findAllByPurchasedPassIdAndStatusStartDateGreaterThan Nothing Nothing term.purchasedPassId status cutoff
  windowed <- concat <$> mapM forStatus PassPoints.grantedStatuses
  let siblings = term : filter ((/= term.id) . (.id)) windowed
  forM_ (filter (PassPoints.isTermGranted . (.status)) siblings) $ \t ->
    FRFSPassOverride.pointsConfigForPayment t >>= \case
      Nothing -> pure ()
      Just pointsConfig ->
        void . withTryCatch "OnePass:ensureGranted" $
          FRFSPassOverride.grantBonusPercentage t.merchantOperatingCityId pointsConfig >>= PassPoints.grantPoints t . Just

-- | Commit the points a booking reserved, now that its ticket exists.
--
-- Takes the term id the spend path resolved rather than re-reading it off the booking: the caller is
-- acting on 'FRFSPassOverride.PointsRedemptionToSettle', which already named it.
settleRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  Id DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m ()
settleRedemption termId bookingId =
  QPurchasedPassPayment.findByPrimaryKey termId >>= \case
    Nothing -> logError $ "OnePass:settleRedemption term not found termId=" <> termId.getId <> " bookingId=" <> bookingId.getId
    Just term -> PassPoints.settleHold term bookingId

-- | 'settleRedemption' reached from a booking, for callers holding one rather than a resolved term.
settleRedemptionForBooking ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  m ()
settleRedemptionForBooking booking = withBookingTerm booking $ \term -> PassPoints.settleHold term booking.id

-- | Return the points a booking reserved, because no ticket was issued.
releaseRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m ()
releaseRedemption booking reason = withBookingTerm booking $ \term -> PassPoints.voidHold term booking.id reason

-- | Credit back the points a booking spent, because its ticket went away. Voids instead when the
-- redemption was only reserved; a no-op for a non-points pass-covered booking, which has no purse.
reverseRedemption ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m (Either FinanceError ())
reverseRedemption booking reason = reverseRedemptionCharging booking reason 0

-- | 'reverseRedemption' that keeps a cancellation charge: the fare comes back and the charge is taken as its own ledger entry.
reverseRedemptionCharging ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  HighPrecMoney ->
  m (Either FinanceError ())
reverseRedemptionCharging booking reason cancellationCharge =
  termForBooking booking >>= \case
    Nothing -> pure (Right ())
    Just term ->
      FRFSPassOverride.isPointsTerm term >>= \case
        False -> pure (Right ())
        True -> PassPoints.reverseSettled term booking.id reason cancellationCharge

-- | What a cancelled booking's own row says the rider's cancellation costs; nothing for a booking that ended any other way.
riderCancellationCharge :: DFRFSTicketBooking.FRFSTicketBooking -> HighPrecMoney
riderCancellationCharge booking
  | booking.status == DFRFSTicketBookingStatus.CANCELLED && booking.customerCancelled = maybe 0 abs booking.cancellationCharges
  | otherwise = 0

-- | Claw back a refunded term's grant. A safe no-op for any non-points term, since it never had a purse.
reverseGrant ::
  (OnePassFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Text ->
  m (Either FinanceError ())
reverseGrant = PassPoints.reverseGrant

-- | Whether a term's granted points are all still in its purse; always true for a non-points term.
grantUnspent :: (OnePassFlow m r) => DPPP.PurchasedPassPayment -> m Bool
grantUnspent = PassPoints.grantUnspent

-- | Only act when the term resolves to an actual points purse -- most pass-covered bookings are a
-- trip-count or route-ticket benefit, which has no purse and nothing for 'PassPoints' to do.
withBookingTerm :: (CacheFlow m r, EsqDBFlow m r) => DFRFSTicketBooking.FRFSTicketBooking -> (DPPP.PurchasedPassPayment -> m ()) -> m ()
withBookingTerm booking f =
  termForBooking booking >>= \case
    Nothing -> pure ()
    Just term ->
      FRFSPassOverride.isPointsTerm term >>= \case
        False -> pure ()
        True -> f term

hasReservationForBooking :: (OnePassFlow m r) => DPPP.PurchasedPassPayment -> Id DFRFSTicketBooking.FRFSTicketBooking -> m Bool
hasReservationForBooking = PassPoints.hasReservationForBooking

heldPointsForBookings :: (OnePassFlow m r) => Id DPPP.PurchasedPassPayment -> [Id DFRFSTicketBooking.FRFSTicketBooking] -> m HighPrecMoney
heldPointsForBookings _ [] = pure 0
heldPointsForBookings termId bookingIds =
  QPurchasedPassPayment.findByPrimaryKey termId
    >>= maybe (pure 0) (\term -> PassPoints.heldAmountForBookings term bookingIds)

-- | What the bookings already made for these searches hold; a search with no booking yet holds nothing.
heldPointsForSearches :: (OnePassFlow m r) => Id DPPP.PurchasedPassPayment -> [Id DFRFSSearch.FRFSSearch] -> m HighPrecMoney
heldPointsForSearches termId searchIds =
  mapMaybeM QFRFSTicketBooking.findBySearchId searchIds >>= heldPointsForBookings termId . map (.id)

-- | Booking states that ended with no ticket, so the points reserved for them are owed back. Shared
-- by the booking handler and the sweep so they cannot disagree.
terminalWithoutTicketStatuses :: [DFRFSTicketBookingStatus.FRFSTicketBookingStatus]
terminalWithoutTicketStatuses =
  [ DFRFSTicketBookingStatus.FAILED,
    DFRFSTicketBookingStatus.CANCELLED,
    DFRFSTicketBookingStatus.COUNTER_CANCELLED
  ]
