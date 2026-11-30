{-
  Prepaid Subscription :: DSR ↔ Net Earnings Ledger.

  Multi-component recon. For each COMPLETED / CANCELLED booking in the
  chunk we compare a bag of sub-components between DSR-derived expected
  values and the ledger's actual entries + tax transactions.

  Ports doReconciliationDsrVsLedger + runDsrVsLedgerComparison from the
  retired SharedLogic.Finance.Reconciliation module.

  Sub-component comparison logic (processOnlineCompleted / processCashCompleted
  / processCancelled) is preserved verbatim, restated here in local pure
  helpers that consume the JSON blobs packed into srcMeta / tgtMeta by
  the fetchers.

  The entry's expectedAmount / actualAmount is the driver's net take home
  for the booking, built the same way from the DSR side and from the
  ledger postings, so its variance means the same thing for every row.
-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module SharedLogic.Finance.Reconciliation.Recipes.PrepaidDsrVsLedger
  ( recipe,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.Time (nominalDay)
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Extra.MerchantPaymentMethod as MP
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.Ride as DR
import Kernel.Prelude
import qualified Kernel.Types.Common as KTC
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.DirectTaxTransaction as DirectTax
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as IndirectTax
import qualified Lib.Finance.Domain.Types.LedgerEntry as LedgerEntry
import Lib.Finance.Reconciliation.Recipe (Recipe (..), toPaise)
import qualified Lib.Finance.Reconciliation.Types as ReconT
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.DirectTaxTransactionExtra as QDirectTaxExtra
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransactionExtra as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.Finance.Reconciliation.EntitySync as EntitySync
import SharedLogic.Finance.Wallet
  ( cancellationDuesCarriedVoidReason,
    walletReferenceBaseRide,
    walletReferenceCommission,
    walletReferenceCustomerCancellationCharges,
    walletReferenceCustomerCancellationTax,
    walletReferenceDriverCancellationCharges,
    walletReferenceParkingCharges,
    walletReferenceRideTax,
    walletReferenceTDSDeduction,
    walletReferenceTDSDeductionCancellation,
    walletReferenceTollCharges,
  )
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FareParameters as QFareParams
import qualified Storage.Queries.Ride as QRide

-- ─── Sub-component payload ────────────────────────────────────────────────

data BookingMode = ONLINE | CASH
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data BookingStatusTag = COMPLETED | CANCELLED
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | Source-side breakdown packed into 'ReconT.srcMeta'.
data ExpectedComponents = ExpectedComponents
  { bookingStatus :: BookingStatusTag,
    mode :: Maybe BookingMode,
    expectedGross :: Maybe KTC.HighPrecMoney,
    expectedTax :: Maybe KTC.HighPrecMoney,
    expectedToll :: Maybe KTC.HighPrecMoney,
    expectedParking :: Maybe KTC.HighPrecMoney,
    expectedTds :: Maybe KTC.HighPrecMoney,
    expectedCustCancelTotal :: Maybe KTC.HighPrecMoney,
    expectedDriverCancelPenalty :: Maybe KTC.HighPrecMoney,
    rideId :: Maybe Text,
    fleetOwnerId :: Maybe Text,
    rideEndTime :: Maybe UTCTime
  }
  deriving (Show, Generic, ToJSON, FromJSON)

-- | Target-side breakdown packed into 'ReconT.tgtMeta'.
data ActualComponents = ActualComponents
  { baseRide :: Maybe KTC.HighPrecMoney,
    rideTax :: Maybe KTC.HighPrecMoney,
    custCancel :: Maybe KTC.HighPrecMoney,
    driverCancel :: Maybe KTC.HighPrecMoney,
    custCancelGst :: Maybe KTC.HighPrecMoney,
    toll :: Maybe KTC.HighPrecMoney,
    parking :: Maybe KTC.HighPrecMoney,
    tds :: Maybe KTC.HighPrecMoney,
    tdsCancel :: Maybe KTC.HighPrecMoney,
    referenceTypes :: [Text]
  }
  deriving (Show, Generic, ToJSON, FromJSON)

-- ─── Recipe ────────────────────────────────────────────────────────────────

recipe ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  Recipe m
recipe =
  Recipe
    { spec = mySpec,
      chunkPlan = ReconT.ByHour,
      -- Internal-only recon: ledger posts happen inline with the booking.
      settlementBuffer = nominalDay,
      grouping = ReconT.Individual,
      entryKeying = ReconT.PerSource,
      fetchSourceChunk = fetchSources,
      fetchTargetsById = fetchTargets,
      -- Sweep re-fetch not yet implemented: internal recon on completed
      -- bookings, which never revert. Sweep still force-closes on age.
      -- TODO: implement to catch late-arriving ledger writes.
      fetchSourcesByIds = \_ _ -> pure [],
      sweepInterval = 4 * nominalDay,
      maxOpenAge = 30 * nominalDay,
      fetchOrphanTargets = Nothing,
      classify = classifyMultiComponent,
      syncSourceStatus = Just (EntitySync.syncBookingStatus mySpec)
    }
  where
    mySpec = ReconT.ReconciliationSpec ReconT.PREPAID_SUBSCRIPTION ReconT.DSR ReconT.LEDGER

-- ─── Sources ───────────────────────────────────────────────────────────────

fetchSources ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  ReconT.MerchantScope ->
  ReconT.DateRange ->
  m [ReconT.SourceRecord]
fetchSources scope range = do
  bookings <-
    QBooking.findAllByStatusAndDateRange
      (Id scope.merchantOperatingCityId)
      [DB.COMPLETED, DB.CANCELLED]
      range.from
      range.to

  -- Bulk-fetch every intermediate table in one shot; index everything by the
  -- key the per-booking lambda needs so the actual computation stays pure.
  let bookingIds = map (.id) bookings
      bookingIdTexts = map (.getId) bookingIds
  allRides <- QRide.findRidesByBookingId bookingIds
  let ridesByBookingId = HM.fromListWith preferRide [(r.bookingId.getId, r) | r <- allRides]
      fareParamIds = mapMaybe (.fareParametersId) allRides
  allFareParams <- QFareParams.findAllIn fareParamIds
  let fareParamsById = HM.fromList [(fp.id.getId, fp) | fp <- allFareParams]
  allIndirectTax <- QIndirectTaxExtra.findByReferenceIds bookingIdTexts
  let indirectByBooking = HM.fromListWith (<>) [(t.referenceId, [t]) | t <- allIndirectTax]
  allDirectTax <- QDirectTaxExtra.findByReferenceIds bookingIdTexts
  let directByBooking = HM.fromListWith (<>) [(t.referenceId, [t]) | t <- allDirectTax]

  pure $
    flip map bookings $ \booking ->
      let bId = booking.id.getId
          mbRide = HM.lookup bId ridesByBookingId
          mbFareParams = mbRide >>= (.fareParametersId) >>= \fpId -> HM.lookup fpId.getId fareParamsById
          indirectTaxTxns = fromMaybe [] (HM.lookup bId indirectByBooking)
          directTaxTxns = fromMaybe [] (HM.lookup bId directByBooking)
          expected = computeExpected booking mbRide mbFareParams indirectTaxTxns directTaxTxns
          expStored = pickExpectedStored expected
          dcoId = (\r -> r.driverId.getId) <$> mbRide
       in ReconT.SourceRecord
            { srcId = bId,
              srcEntityId = Just bId,
              srcPartyId = dcoId,
              srcAmount = expStored,
              srcMatchKey = Just bId,
              srcComponent = Just (financeComponentLabel booking expected),
              srcMeta = Just (A.toJSON expected),
              srcTimestamp = booking.createdAt,
              srcLifecycle = ReconT.Settled -- COMPLETED / CANCELLED bookings are terminal.
            }

-- ─── Targets ───────────────────────────────────────────────────────────────

fetchTargets ::
  ( BeamFlow m r,
    MonadFlow m
  ) =>
  ReconT.MerchantScope ->
  HS.HashSet Text ->
  m [ReconT.TargetRecord]
fetchTargets _scope bookingIds = do
  -- Single indexed query for the whole chunk instead of one per booking.
  allEntries <-
    QLedgerExtra.findByReferenceTypesAndReferenceIds ledgerRefTypes (HS.toList bookingIds)
  let byBooking :: HM.HashMap Text [LedgerEntry.LedgerEntry]
      byBooking = HM.fromListWith (<>) [(e.referenceId, [e]) | e <- allEntries]
  pure
    [ let postings = effectivePostings entries
          actual = computeActualFromLedger postings
          actStored = pickActualStored actual
       in ReconT.TargetRecord
            { tgtId = bId,
              tgtMatchKey = bId,
              tgtAmount = actStored,
              tgtMeta = Just (A.toJSON actual),
              tgtSettlementId = Nothing,
              tgtSettlementDate = Nothing,
              tgtSettlementMode = Nothing,
              tgtRrn = Nothing,
              tgtTransactionDate = earliestTimestamp postings
            }
      | bId <- HS.toList bookingIds,
        let entries = fromMaybe [] (HM.lookup bId byBooking)
    ]
  where
    earliestTimestamp postings = case map (.timestamp) postings of
      [] -> Nothing
      ts -> Just (minimum ts)

-- | Postings that still stand: not voided, not a reversal, not reversed. A cancellation's legs voided because its
--   dues moved to the rider's next ride still record this booking's charge, so they stay.
effectivePostings :: [LedgerEntry.LedgerEntry] -> [LedgerEntry.LedgerEntry]
effectivePostings entries =
  let stands e = e.status /= LedgerEntry.VOIDED || e.voidReason == Just cancellationDuesCarriedVoidReason
      live = filter stands entries
      reversed = HS.fromList [originalId.getId | e <- live, Just originalId <- [e.reversalOf]]
   in [e | e <- live, isNothing e.reversalOf, not (HS.member e.id.getId reversed)]

ledgerRefTypes :: [Text]
ledgerRefTypes =
  [ walletReferenceBaseRide,
    walletReferenceRideTax Tax.GST,
    walletReferenceRideTax Tax.VAT,
    walletReferenceCustomerCancellationCharges,
    walletReferenceDriverCancellationCharges,
    walletReferenceCustomerCancellationTax Tax.GST,
    walletReferenceCustomerCancellationTax Tax.VAT,
    walletReferenceTollCharges,
    walletReferenceParkingCharges,
    walletReferenceTDSDeduction,
    walletReferenceTDSDeductionCancellation,
    walletReferenceCommission
  ]

-- ─── Classifier (multi-component) ─────────────────────────────────────────

-- Only Individual grouping is used for this recipe, so we look at the
-- first source + first target. In-flight sources short-circuit as with
-- 'defaultClassify'.
classifyMultiComponent ::
  [ReconT.SourceRecord] ->
  [ReconT.TargetRecord] ->
  ReconT.ReconResult
classifyMultiComponent srcs _
  | any ((== ReconT.InFlight) . ReconT.srcLifecycle) srcs =
    ReconT.ReconResult ReconT.AWAITING_SETTLEMENT Nothing
classifyMultiComponent [] [] = ReconT.ReconResult ReconT.MATCHED Nothing
classifyMultiComponent [] _ =
  ReconT.ReconResult ReconT.MISSING_IN_SOURCE (Just "Source record missing")
classifyMultiComponent (_ : _) [] =
  ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "Target record missing")
classifyMultiComponent (s : _) (t : _) =
  let expE = decodeMeta s.srcMeta :: Maybe ExpectedComponents
      actE = decodeMeta t.tgtMeta :: Maybe ActualComponents
   in case (expE, actE) of
        (Just expected, Just actual) -> compareComponents expected actual
        -- Fail closed: a decode failure means the classifier can't do its
        -- job. Reporting MATCHED here would let a change to the meta JSON
        -- shape turn the whole recipe silently green.
        _ -> ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "Per-component metadata missing or malformed")

decodeMeta :: (FromJSON a) => Maybe A.Value -> Maybe a
decodeMeta = (>>= A.parseMaybe A.parseJSON)

-- | Per-component comparison. Mirrors processOnlineCompleted /
--   processCashCompleted / processCancelled from the retired
--   SharedLogic.Finance.Reconciliation module.
compareComponents :: ExpectedComponents -> ActualComponents -> ReconT.ReconResult
compareComponents expected actual =
  case (expected.bookingStatus, expected.mode) of
    (COMPLETED, Just ONLINE) ->
      firstMismatchOfPairs
        [ ("BaseRide", expected.expectedGross, actual.baseRide),
          ("RideTax", expected.expectedTax, actual.rideTax),
          ("TollCharges", expected.expectedToll, actual.toll),
          ("ParkingCharges", expected.expectedParking, actual.parking),
          ("TDSDeduction", expected.expectedTds, actual.tds)
        ]
    (COMPLETED, Just CASH) ->
      firstMismatchOfPairs
        [ ("RideTax", expected.expectedTax, actual.rideTax),
          ("TDSDeduction", expected.expectedTds, actual.tds)
        ]
    (COMPLETED, Nothing) ->
      ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "Unknown ride mode")
    (CANCELLED, _) -> compareCancellation expected actual
  where
    compareCancellation e a =
      case (a.custCancel, a.driverCancel) of
        (Just custAmt, _) ->
          let actualTotal = custAmt + fromMaybe 0 a.custCancelGst
           in firstMismatchOfPairs
                [ ("CustomerCancellationTotal", e.expectedCustCancelTotal, Just actualTotal),
                  ("CustomerCancellationGST", e.expectedTax, a.custCancelGst),
                  ("TDSCancellation", e.expectedTds, a.tdsCancel),
                  ("DriverCancellationCharges", e.expectedDriverCancelPenalty, a.driverCancel)
                ]
        (_, Just driverAmt) ->
          firstMismatchOfPairs
            [ ("DriverCancellationCharges", e.expectedDriverCancelPenalty, Just driverAmt),
              ("TDSCancellation", e.expectedTds, a.tdsCancel)
            ]
        _
          | all ((== 0) . paise) [e.expectedCustCancelTotal, e.expectedDriverCancelPenalty] -> ReconT.ReconResult ReconT.MATCHED Nothing
          | otherwise -> ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "No cancellation entry found")

firstMismatchOfPairs :: [(Text, Maybe KTC.HighPrecMoney, Maybe KTC.HighPrecMoney)] -> ReconT.ReconResult
firstMismatchOfPairs [] = ReconT.ReconResult ReconT.MATCHED Nothing
firstMismatchOfPairs ((label, expV, actV) : rest) =
  case compareMaybe label expV actV of
    Nothing -> firstMismatchOfPairs rest
    Just r -> r

-- | A component compared in paise. An absent amount counts as zero: a zero leg is never posted.
compareMaybe :: Text -> Maybe KTC.HighPrecMoney -> Maybe KTC.HighPrecMoney -> Maybe ReconT.ReconResult
compareMaybe label expV actV
  | e == a = Nothing
  | a == 0 = Just (ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just (label <> " missing")))
  | a > e = Just (ReconT.ReconResult ReconT.HIGHER_IN_TARGET (Just (label <> " mismatch")))
  | otherwise = Just (ReconT.ReconResult ReconT.LOWER_IN_TARGET (Just (label <> " mismatch")))
  where
    e = paise expV
    a = paise actV

paise :: Maybe KTC.HighPrecMoney -> KTC.HighPrecMoney
paise = toPaise . fromMaybe 0

-- ─── Expected-side computation ────────────────────────────────────────────

computeExpected ::
  DB.Booking ->
  Maybe DR.Ride ->
  Maybe DFP.FareParameters ->
  [IndirectTax.IndirectTaxTransaction] ->
  [DirectTax.DirectTaxTransaction] ->
  ExpectedComponents
computeExpected booking mbRide mbFareParams indirectTaxTxns directTaxTxns =
  let bookingStatusTag = case booking.status of
        DB.COMPLETED -> COMPLETED
        _ -> CANCELLED
      modeTag = determineMode booking.ledgerWriteMode booking.paymentInstrument
      relevantIndirect = case booking.status of
        DB.COMPLETED -> IndirectTax.RideFare
        _ -> IndirectTax.Cancellation
      mbIndirectTxn = find (\t -> t.transactionType == relevantIndirect) indirectTaxTxns
      expectedTax = do
        txn <- mbIndirectTxn
        txn.totalTaxAmount <|> Just txn.totalGstAmount
      relevantDirect = case booking.status of
        DB.COMPLETED -> DirectTax.RideFare
        _ -> DirectTax.Cancellation
      expectedTds = (.tdsAmount) <$> find (\t -> t.transactionType == relevantDirect) directTaxTxns
      fareParams = fromMaybe booking.fareParams mbFareParams
      baseFare = fromMaybe booking.estimatedFare (mbRide >>= (.fare))
      tollCharges = fromMaybe 0 $ (mbRide >>= (.tollCharges)) <|> booking.tollCharges
      parkingCharges = fromMaybe 0 fareParams.parkingCharge
      expectedGross = Just (FC.netRideFare fareParams baseFare)
      expectedToll = Just tollCharges
      expectedParking = Just parkingCharges
      expectedCust = mbRide >>= (.cancellationChargesOnCancel)
      expectedDriverPen = mbRide >>= (.driverCancellationPenaltyAmount)
   in ExpectedComponents
        { bookingStatus = bookingStatusTag,
          mode = modeTag,
          expectedGross = expectedGross,
          expectedTax = expectedTax,
          expectedToll = expectedToll,
          expectedParking = expectedParking,
          expectedTds = expectedTds,
          expectedCustCancelTotal = expectedCust,
          expectedDriverCancelPenalty = expectedDriverPen,
          rideId = (\r -> r.id.getId) <$> mbRide,
          fleetOwnerId = (.getId) <$> (mbRide >>= (.fleetOwnerId)),
          rideEndTime = mbRide >>= (.tripEndTime)
        }

-- | A reallocated booking has several rides; the completed one, else the latest, speaks for it.
preferRide :: DR.Ride -> DR.Ride -> DR.Ride
preferRide a b
  | isCompleted a /= isCompleted b = if isCompleted a then a else b
  | otherwise = if a.createdAt >= b.createdAt then a else b
  where
    isCompleted r = r.status == DR.COMPLETED

determineMode :: Maybe Bool -> Maybe MP.PaymentInstrument -> Maybe BookingMode
determineMode (Just True) _ = Just ONLINE
determineMode (Just False) _ = Just CASH
determineMode Nothing (Just MP.Cash) = Just CASH
determineMode Nothing (Just (MP.Card _)) = Just ONLINE
determineMode Nothing (Just (MP.Wallet _)) = Just ONLINE
determineMode Nothing (Just MP.UPI) = Just ONLINE
determineMode Nothing (Just MP.BoothOnline) = Just ONLINE
determineMode Nothing (Just MP.NetBanking) = Just ONLINE
determineMode Nothing (Just MP.Online) = Just ONLINE
determineMode _ _ = Nothing

-- | DSR net driver take home: fare + toll + parking − TDS on a completed ride; on a cancelled one the
--   customer's charge excluding GST − TDS, less the driver's penalty, which one matrix row can apply alongside it.
pickExpectedStored :: ExpectedComponents -> KTC.HighPrecMoney
pickExpectedStored e = case e.bookingStatus of
  COMPLETED -> amt e.expectedGross + amt e.expectedToll + amt e.expectedParking - amt e.expectedTds
  CANCELLED
    | paise e.expectedCustCancelTotal /= 0 -> amt e.expectedCustCancelTotal - amt e.expectedTax - amt e.expectedTds - amt e.expectedDriverCancelPenalty
    | otherwise -> negate (amt e.expectedDriverCancelPenalty)
  where
    amt = fromMaybe 0

-- | The same take home from the ledger. A fully discounted fare posts no BaseRide, so any completed-ride leg marks a
--   completed ride; a cancellation posts only cancellation legs.
pickActualStored :: ActualComponents -> KTC.HighPrecMoney
pickActualStored a
  | any isJust [a.baseRide, a.rideTax, a.toll, a.parking, a.tds] = amt a.baseRide + amt a.toll + amt a.parking - amt a.tds
  | otherwise = amt a.custCancel - amt a.tdsCancel - amt a.driverCancel
  where
    amt = fromMaybe 0

financeComponentLabel :: DB.Booking -> ExpectedComponents -> Text
financeComponentLabel booking _e = case booking.status of
  DB.COMPLETED -> "GROSS_RIDE_FARE"
  DB.CANCELLED -> "CANCELLATION"
  _ -> "GROSS_RIDE_FARE"

-- ─── Actual-side computation ──────────────────────────────────────────────

computeActualFromLedger :: [LedgerEntry.LedgerEntry] -> ActualComponents
computeActualFromLedger postings =
  let byType = HM.fromListWith const [(e.referenceType, e.amount) | e <- postings]
      look k = HM.lookup k byType
   in ActualComponents
        { baseRide = look walletReferenceBaseRide,
          rideTax = look (walletReferenceRideTax Tax.GST) <|> look (walletReferenceRideTax Tax.VAT),
          custCancel = look walletReferenceCustomerCancellationCharges,
          driverCancel = look walletReferenceDriverCancellationCharges,
          custCancelGst = look (walletReferenceCustomerCancellationTax Tax.GST) <|> look (walletReferenceCustomerCancellationTax Tax.VAT),
          toll = look walletReferenceTollCharges,
          parking = look walletReferenceParkingCharges,
          tds = look walletReferenceTDSDeduction,
          tdsCancel = look walletReferenceTDSDeductionCancellation,
          referenceTypes = filter (`HM.member` byType) ledgerRefTypes
        }
