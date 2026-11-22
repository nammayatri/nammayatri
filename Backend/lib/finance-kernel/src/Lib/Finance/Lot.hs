-- | Expiring lots: a LiabilityCreated credit with expiresAt; consuming entries name the lot via ExpiringLot.
--   Reads and allocates only; callers post.
module Lib.Finance.Lot
  ( LotView (..),
    openLots,
    lapsedLots,
    partitionByExpiry,
    allocateInExpiryOrder,
  )
where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id (Id (..))
import Lib.Finance.Domain.Types.Account (Account)
import Lib.Finance.Domain.Types.LedgerEntry (LedgerEntry (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra

-- | A lot with what is left of it.
data LotView = LotView
  { lot :: LedgerEntry,
    remaining :: HighPrecMoney
  }
  deriving (Generic)

-- | Unretired lots with their remaining amount (may be <= 0).
openLots ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  m [LotView]
openLots accountId = do
  lots <- QLedgerExtra.findOpenLotsByToAccount accountId
  consumptions <- QLedgerExtra.findLotConsumptions (map (.id.getId) lots)
  let spentByLot = Map.fromListWith (+) [(lotId, e.amount) | e <- consumptions, Just lotId <- [e.entityReferenceId]]
  pure [LotView {lot = l, remaining = l.amount - Map.findWithDefault 0 l.id.getId spentByLot} | l <- lots]

-- | Lapsed lots with something left.
lapsedLots ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  UTCTime ->
  m [LotView]
lapsedLots accountId now = do
  lots <- QLedgerExtra.findLapsedOpenLotsByToAccount accountId now
  consumptions <- QLedgerExtra.findLotConsumptions (map (.id.getId) lots)
  let spentByLot = Map.fromListWith (+) [(lotId, e.amount) | e <- consumptions, Just lotId <- [e.entityReferenceId]]
  pure [v | l <- lots, let v = LotView {lot = l, remaining = l.amount - Map.findWithDefault 0 l.id.getId spentByLot}, v.remaining > 0]

-- | (live in spending order: earliest expiry, then oldest, never-expiring last; lapsed) at the given instant.
partitionByExpiry :: UTCTime -> [LotView] -> ([LotView], [LotView])
partitionByExpiry now views =
  (sortOn spendingOrder live, lapsed)
  where
    withRemaining = filter (\v -> v.remaining > 0) views
    isLapsed v = maybe False (< now) v.lot.expiresAt
    lapsed = filter isLapsed withRemaining
    live = filter (not . isLapsed) withRemaining
    spendingOrder v = (isNothing v.lot.expiresAt, v.lot.expiresAt, v.lot.timestamp)

-- | Splits an amount over lots in spending order; returns the takes and the uncovered rest.
allocateInExpiryOrder :: HighPrecMoney -> [LotView] -> ([(LotView, HighPrecMoney)], HighPrecMoney)
allocateInExpiryOrder = go []
  where
    go acc toTake [] = (reverse acc, max 0 toTake)
    go acc toTake (v : vs)
      | toTake <= 0 = (reverse acc, 0)
      | v.remaining <= 0 = go acc toTake vs
      | otherwise =
        let taken = min toTake v.remaining
         in go ((v, taken) : acc) (toTake - taken) vs
