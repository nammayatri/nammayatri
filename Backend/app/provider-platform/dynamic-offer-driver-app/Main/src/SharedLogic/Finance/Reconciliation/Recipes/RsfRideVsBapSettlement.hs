{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module SharedLogic.Finance.Reconciliation.Recipes.RsfRideVsBapSettlement
  ( recipe,
  )
where

import Data.Aeson ((.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as A
import qualified Data.HashSet as HS
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (nominalDay)
import qualified Domain.Types.BapMetadata as Fields
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Extra.MerchantPaymentMethod as MP
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.RsfReconLedgerEntry as L
import Kernel.Beam.Functions as B
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.Finance.Reconciliation.Recipe (Recipe (..), toPaise)
import qualified Lib.Finance.Reconciliation.Types as ReconT
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified SharedLogic.RSFLedger as RSFLedger
import qualified Storage.CachedQueries.BapMetadata as CQBapMetadata
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RsfReconLedgerEntry as QLedger

-- Buyer App Settlement Summary vs RSF settlement outcome: every completed ride against what its buyer app
-- settled in receiver_recon (the order's BAP_CLAIM rows), with the misses on both sides.
recipe ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  Recipe m
recipe =
  Recipe
    { spec = ReconT.ReconciliationSpec ReconT.ONDC_RSF ReconT.RIDE ReconT.RSF_CLAIM,
      chunkPlan = ReconT.ByHour,
      settlementBuffer = nominalDay,
      grouping = ReconT.Individual,
      entryKeying = ReconT.PerSource,
      fetchSourceChunk = fetchSources,
      fetchTargetsById = fetchTargets,
      fetchSourcesByIds = fetchSourcesById,
      sweepInterval = nominalDay,
      maxOpenAge = 60 * nominalDay,
      fetchOrphanTargets = Just fetchOrphans,
      classify = settlementClassify,
      syncSourceStatus = Nothing
    }

-- How long a buyer app has to send a ride's settlement before the ride counts as missing from its file.
bapSettlementWindow :: NominalDiffTime
bapSettlementWindow = 3 * nominalDay

fetchSources ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  ReconT.DateRange ->
  m [ReconT.SourceRecord]
fetchSources scope range =
  QBooking.findAllByStatusAndDateRange (Id scope.merchantOperatingCityId) [DB.COMPLETED] range.from range.to >>= rideSources

fetchSourcesById ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  [Text] ->
  m [ReconT.SourceRecord]
fetchSourcesById _scope bookingIds =
  QBooking.findAllByIds (map Id bookingIds) >>= rideSources

-- One source per booking (the order id the buyer app settles against). The buyer app owes what it
-- collected: the final fare for a ride it collected, nothing for a cash ride.
rideSources ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  [DB.Booking] ->
  m [ReconT.SourceRecord]
rideSources bookings = do
  now <- getCurrentTime
  rideByBookingId <- RSFLedger.latestRideByBooking <$> B.runInReplica (QRide.findRidesByBookingId (map (.id) bookings))
  bapNames <- bapNamesOf (map (.bapId) bookings)
  pure
    [ ReconT.SourceRecord
        { srcId = bookingId,
          srcEntityId = Just bookingId,
          srcPartyId = Just booking.bapId,
          srcAmount = if bapCollected then fromMaybe 0 mbFare else 0,
          srcMatchKey = Just bookingId,
          srcComponent = Nothing,
          srcMeta =
            Just $
              A.object
                [ "bapId" .= booking.bapId,
                  "bapName" .= Map.lookup booking.bapId bapNames,
                  "rideId" .= ((.id.getId) <$> mbRide),
                  "rideEndTime" .= endedAt,
                  "rideFare" .= mbFare,
                  "mode" .= paymentMode booking.paymentInstrument
                ],
          srcTimestamp = booking.createdAt,
          srcLifecycle =
            if bapCollected && maybe True (\t -> diffUTCTime now t < bapSettlementWindow) endedAt
              then ReconT.InFlight
              else ReconT.Settled
        }
      | booking <- bookings,
        let bookingId = booking.id.getId
            mbRide = Map.lookup bookingId rideByBookingId
            mbFare = mbRide >>= RSFLedger.rideFare
            endedAt = mbRide >>= (.tripEndTime)
            bapCollected = maybe False (/= MP.Cash) booking.paymentInstrument
    ]

paymentMode :: Maybe MP.PaymentInstrument -> Maybe Text
paymentMode = fmap (\instrument -> if instrument == MP.Cash then "CASH" else "ONLINE")

-- The settlement file's side: every leg the buyer app sent for the order, as one target.
fetchTargets ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  HS.HashSet Text ->
  m [ReconT.TargetRecord]
fetchTargets scope orderIds =
  QLedger.findAllByMerchantEntryTypeAndOrderIds (Id scope.merchantId) L.BAP_CLAIM (HS.toList orderIds) >>= settlementTargets

-- Orders the buyer app settled in the range that have no ride on our side at all. An order whose ride
-- exists belongs to that ride's own entry, whichever hour the ride falls in.
fetchOrphans ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  ReconT.MerchantScope ->
  ReconT.DateRange ->
  HS.HashSet Text ->
  m [ReconT.TargetRecord]
fetchOrphans scope range seenOrderIds = do
  claims <- QLedger.findAllByMerchantEntryTypeAndCreatedAtRange (Id scope.merchantId) L.BAP_CLAIM range.from range.to
  let candidates =
        nub
          [ orderId
            | c <- claims,
              c.merchantOperatingCityId.getId == scope.merchantOperatingCityId,
              Just orderId <- [c.orderId],
              not (HS.member orderId seenOrderIds)
          ]
  if null candidates
    then pure []
    else do
      rides <- B.runInReplica (QRide.findRidesByBookingId (map Id candidates))
      let withRide = HS.fromList (map (.bookingId.getId) rides)
          orphanOrderIds = filter (not . (`HS.member` withRide)) candidates
      QLedger.findAllByMerchantEntryTypeAndOrderIds (Id scope.merchantId) L.BAP_CLAIM orphanOrderIds >>= settlementTargets

-- A claim whose payment the buyer app itself reports as not PAID is not a settlement. The order's amount is
-- payment.params.amount from its latest claim; the first claim's id keeps the target's identity stable as
-- re-sends arrive.
settlementTargets ::
  (CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  [L.RsfReconLedgerEntry] ->
  m [ReconT.TargetRecord]
settlementTargets claims = do
  let settled = [c | c <- claims, c.claimStatus /= Just L.REJECTED_NOT_PAID]
      byOrder = Map.fromListWith (flip (<>)) [(orderId, [c]) | c <- settled, Just orderId <- [c.orderId]]
  bapNames <- bapNamesOf (mapMaybe (.bapId) settled)
  pure
    [ ReconT.TargetRecord
        { tgtId = firstClaim.id.getId,
          tgtMatchKey = orderId,
          tgtAmount = fromMaybe 0 latest.orderPaymentAmount,
          tgtMeta =
            Just $
              A.object
                [ "bapId" .= latest.bapId,
                  "bapName" .= (latest.bapId >>= (`Map.lookup` bapNames)),
                  "rideId" .= latest.rideId,
                  "settlementReferenceIds" .= srefs,
                  "utrs" .= nub (mapMaybe (.utr) legs),
                  "claimStatus" .= ((show :: L.RsfClaimStatus -> Text) <$> latest.claimStatus)
                ],
          tgtSettlementId = if null srefs then Nothing else Just (T.intercalate ", " srefs),
          tgtSettlementDate = Just (foldl' (\t c -> max t c.effectiveAt) firstClaim.effectiveAt legs),
          tgtSettlementMode = Nothing,
          tgtRrn = latest.utr,
          tgtTransactionDate = Just latest.createdAt
        }
      | (orderId, legs@(firstClaim : rest)) <- Map.toList byOrder,
        let latest = foldl' (\a c -> if c.createdAt >= a.createdAt then c else a) firstClaim rest
            srefs = nub (mapMaybe (.settlementId) legs)
    ]

bapNamesOf :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => [Text] -> m (Map.Map Text Text)
bapNamesOf bapIds =
  Map.fromList . catMaybes
    <$> forM (nub bapIds) (\bapId -> fmap (\metadata -> (bapId, metadata.name)) <$> CQBapMetadata.findBySubscriberIdAndDomain (Id bapId) Context.MOBILITY)

-- BRD statuses: Matched, Overpaid, Underpaid, Pending, Missing in BAP settlement file, Missing in SmartRide
-- internal ride table.
settlementClassify :: [ReconT.SourceRecord] -> [ReconT.TargetRecord] -> ReconT.ReconResult
settlementClassify srcs tgts
  | null srcs =
    ReconT.ReconResult ReconT.MISSING_IN_SOURCE (Just "Missing in SmartRide internal ride table")
  | any (isNothing . rideFare) srcs =
    ReconT.ReconResult ReconT.AWAITING_SETTLEMENT (Just "Ride fare not final yet")
  | null tgts && any ((== ReconT.InFlight) . (.srcLifecycle)) srcs =
    ReconT.ReconResult ReconT.AWAITING_SETTLEMENT (Just "Buyer app settlement not received yet")
  | null tgts && totalSrc == 0 =
    ReconT.ReconResult ReconT.MATCHED Nothing
  | null tgts =
    ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "Missing in BAP settlement file")
  | totalTgt == totalSrc =
    ReconT.ReconResult ReconT.MATCHED Nothing
  | totalTgt > totalSrc =
    ReconT.ReconResult ReconT.HIGHER_IN_TARGET (Just "Overpaid by buyer app")
  | otherwise =
    ReconT.ReconResult ReconT.LOWER_IN_TARGET (Just "Underpaid by buyer app")
  where
    totalSrc = toPaise $ sum (map (.srcAmount) srcs)
    totalTgt = toPaise $ sum (map (.tgtAmount) tgts)
    rideFare :: ReconT.SourceRecord -> Maybe HighPrecMoney
    rideFare s = case s.srcMeta of
      Just (A.Object o) -> AKM.lookup (AK.fromText "rideFare") o >>= A.parseMaybe A.parseJSON
      _ -> Nothing
