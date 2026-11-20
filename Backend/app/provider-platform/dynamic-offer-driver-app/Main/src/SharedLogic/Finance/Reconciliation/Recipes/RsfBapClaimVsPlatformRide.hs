{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module SharedLogic.Finance.Reconciliation.Recipes.RsfBapClaimVsPlatformRide
  ( recipe,
  )
where

import Data.Aeson ((.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as A
import qualified Data.HashSet as HS
import qualified Data.Map.Strict as Map
import Data.Time (nominalDay)
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.RsfReconLedgerEntry as L
import Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.Finance.Reconciliation.Recipe (Recipe (..))
import qualified Lib.Finance.Reconciliation.Types as ReconT
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified SharedLogic.RSFLedger as RSFLedger
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RsfReconLedgerEntry as QLedger

-- Phase 2, stage B: check 3 (claimed fare == our ride fare) as a recon-framework pass over the
-- orders whose BAP_CLAIM rows are still PENDING. The write-back settles only the failures; a
-- claim that passes stays PENDING for stage C.
-- Check 4 (buyer app finder fee) is not implemented yet.
recipe ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  Recipe m
recipe =
  Recipe
    { spec = ReconT.ReconciliationSpec ReconT.ONDC_RSF ReconT.RSF_CLAIM ReconT.RIDE,
      chunkPlan = ReconT.ByDay,
      settlementBuffer = 2 * nominalDay,
      grouping = ReconT.GroupByTargetKey,
      entryKeying = ReconT.PerSource,
      fetchSourceChunk = fetchSources,
      fetchTargetsById = fetchTargets,
      fetchSourcesByIds = fetchSourcesById,
      sweepInterval = 4 * nominalDay,
      maxOpenAge = 30 * nominalDay,
      fetchOrphanTargets = Nothing,
      classify = rsfClassify,
      syncSourceStatus = Just syncClaimStatus
    }

fetchSources ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  ReconT.DateRange ->
  m [ReconT.SourceRecord]
fetchSources scope range = do
  QLedger.findClaimsByMerchantStatusAndCreatedAtRange (Id scope.merchantId) L.PENDING range.from range.to Nothing >>= claimsToSourceRecords scope

fetchSourcesById ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  [Text] ->
  m [ReconT.SourceRecord]
fetchSourcesById scope orderIds =
  QLedger.findClaimsByMerchantStatusAndOrderIds (Id scope.merchantId) L.PENDING orderIds >>= claimsToSourceRecords scope

-- One source per order: srcAmount is our fare, and both checks' inputs ride on srcMeta
-- (persisted verbatim as the recon entry's entityMeta).
claimsToSourceRecords ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  [L.RsfReconLedgerEntry] ->
  m [ReconT.SourceRecord]
claimsToSourceRecords _scope claims = do
  let grouped = Map.fromListWith (flip (<>)) [(orderId, [c]) | c <- claims, Just orderId <- [c.orderId]]
      orderIds = Map.keys grouped
  rideByOrderId <- RSFLedger.latestRideByBooking <$> B.runInReplica (QRide.findRidesByBookingId (map Id orderIds))
  pure
    [ ReconT.SourceRecord
        { srcId = orderId,
          srcEntityId = Just orderId,
          srcPartyId = (.driverId.getId) <$> mbRide,
          srcAmount = fromMaybe 0 mbFare,
          srcMatchKey = Just orderId,
          srcComponent = Nothing,
          srcMeta = Just meta,
          srcTimestamp = firstClaim.createdAt,
          srcLifecycle = if isJust mbFare then ReconT.Settled else ReconT.InFlight
        }
      | (orderId, rows@(firstClaim : _)) <- Map.toList grouped,
        let mbRide = Map.lookup orderId rideByOrderId
            mbFare = mbRide >>= RSFLedger.rideFare
            meta =
              A.object
                [ "totalClaimed" .= fromMaybe 0 firstClaim.orderPaymentAmount,
                  "rideFare" .= fromMaybe 0 mbFare,
                  "bffClaimed" .= firstClaim.bffAmount,
                  "bffType" .= firstClaim.bffType,
                  "rideId" .= ((.id.getId) <$> mbRide),
                  "driverId" .= ((.driverId.getId) <$> mbRide),
                  "claimIds" .= map (.id.getId) rows
                ]
    ]

-- The target is the collector's claim: payment.params.amount as carried on the order's PENDING legs.
fetchTargets ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  HS.HashSet Text ->
  m [ReconT.TargetRecord]
fetchTargets scope orderIds = do
  claims <- QLedger.findClaimsByMerchantStatusAndOrderIds (Id scope.merchantId) L.PENDING (HS.toList orderIds)
  let grouped = Map.fromListWith (flip (<>)) [(orderId, [c]) | c <- claims, Just orderId <- [c.orderId]]
  pure
    [ ReconT.TargetRecord
        { tgtId = orderId,
          tgtMatchKey = orderId,
          tgtAmount = fromMaybe 0 firstClaim.orderPaymentAmount,
          tgtMeta = Nothing,
          tgtSettlementId = firstClaim.settlementId,
          tgtSettlementDate = Just firstClaim.effectiveAt,
          tgtSettlementMode = Nothing,
          tgtRrn = firstClaim.utr,
          tgtTransactionDate = Just firstClaim.createdAt
        }
      | (orderId, firstClaim : _) <- Map.toList grouped
    ]

-- Check 3 only.
rsfClassify :: [ReconT.SourceRecord] -> [ReconT.TargetRecord] -> ReconT.ReconResult
rsfClassify srcs tgts
  | any ((== ReconT.InFlight) . (.srcLifecycle)) srcs =
    ReconT.ReconResult ReconT.AWAITING_SETTLEMENT (Just "Booking/ride not found yet")
  | null srcs && null tgts =
    ReconT.ReconResult ReconT.MATCHED Nothing
  | null srcs =
    ReconT.ReconResult ReconT.MISSING_IN_SOURCE (Just "No platform record for this claim")
  | null tgts =
    ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "Claim not found")
  | otherwise =
    let fareDiff = sum (map (.srcAmount) srcs) - sum (map (.tgtAmount) tgts)
     in if fareDiff > 0
          then ReconT.ReconResult ReconT.LOWER_IN_TARGET (Just "FARE_MISMATCH: underpaid")
          else
            if fareDiff < 0
              then ReconT.ReconResult ReconT.HIGHER_IN_TARGET (Just "FARE_MISMATCH: overpaid")
              else ReconT.ReconResult ReconT.MATCHED Nothing

-- Write-back: a mismatch settles the claim as REJECTED_FARE_MISMATCH with a signed
-- rejectionDiff (ours − theirs).
syncClaimStatus ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.SourceRecord ->
  ReconT.ReconciliationStatus ->
  m ()
syncClaimStatus src status =
  when (status `elem` [ReconT.LOWER_IN_TARGET, ReconT.HIGHER_IN_TARGET]) $ do
    let money key = fromMaybe 0 (src.srcMeta >>= extractMoney key)
        claimIds = fromMaybe [] (src.srcMeta >>= extractField "claimIds") :: [Text]
        fareDiff = money "rideFare" - money "totalClaimed"
    QLedger.updateClaimStatusByIds (map Id claimIds) L.REJECTED_FARE_MISMATCH (Just fareDiff)

extractField :: (A.FromJSON a) => Text -> A.Value -> Maybe a
extractField key (A.Object o) = AKM.lookup (AK.fromText key) o >>= A.parseMaybe A.parseJSON
extractField _ _ = Nothing

extractMoney :: Text -> A.Value -> Maybe HighPrecMoney
extractMoney = extractField
