{-
  Prepaid Subscription :: Net Earnings Ledger (NETR) ↔ DSR.

  For each DSR ride (a booking whose DSR row is COMPLETED or CANCELLED) the net impact of its NETR
  postings is reconciled with the DSR figure that matches the ride:
    * online completed: Net Driver Take Home
    * cash completed:   GST on Ride Fare + TDS on Ride Fare, a debit on the driver wallet
    * cancelled:        Net Driver Take Home of the cancellation

  NETR is the source and DSR the target: expected = NETR net, actual = DSR. Both are signed from the
  driver / fleet owner wallet's side, so a match has zero variance. The NETR net is every posting of
  the booking that moves a driver or fleet owner wallet (Liability account), credits positive and
  debits negative, as the NETR report shows them, summed and then rounded once. The DSR figures follow
  the Daily Sales Report, from the tax rows of the booking's live invoices.

  The spec key stays DSR ↔ LEDGER so existing schedules, sweeps and the dashboard slug keep working.
-}

module SharedLogic.Finance.Reconciliation.Recipes.PrepaidDsrVsLedger
  ( recipe,
    BookingStatusTag (..),
    BookingMode (..),
    DsrBasis (..),
    DsrFare (..),
    DsrInput (..),
    DsrSide (..),
    NetrLeg (..),
    classifyNetrVsDsr,
    classifyNets,
    dsrMode,
    dsrSide,
    effectivePostings,
    mkDsrInput,
    netrNet,
    pickDsrRide,
    signedLeg,
    walletCancellationPenalty,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import Data.Containers.ListUtils (nubOrd)
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.List (partition, sortOn)
import Data.Ord (Down (..))
import Data.Time (nominalDay)
import qualified Domain.Types.Extra.MerchantPaymentMethod as MP
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.Ride as DR
import Kernel.Prelude
import qualified Kernel.Types.Common as KTC
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.Account as FinAccount
import qualified Lib.Finance.Domain.Types.DirectTaxTransaction as DirectTax
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as IndirectTax
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import qualified Lib.Finance.Domain.Types.LedgerEntry as LedgerEntry
import Lib.Finance.Reconciliation.Recipe (Recipe (..), toPaise)
import qualified Lib.Finance.Reconciliation.Types as ReconT
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.DirectTaxTransactionExtra as QDirectTaxExtra
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransactionExtra as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.InvoiceExtra as QInvoiceExtra
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import Lib.Finance.Utils.GstBreakdown (summariseInvoiceTaxTxns)
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.Finance.Reconciliation.EntitySync as EntitySync
import SharedLogic.Finance.Wallet
  ( cancellationDuesCarriedVoidReason,
    walletReferenceAirportEntryFee,
    walletReferenceAirportEntryFeeCharges,
    walletReferenceAirportEntryFeeChargesTax,
    walletReferenceAirportEntryFeeTax,
    walletReferenceBaseRide,
    walletReferenceCancellationCommission,
    walletReferenceCancellationCommissionTax,
    walletReferenceCancellationFeeRefund,
    walletReferenceCancellationFeeRefundTax,
    walletReferenceCancellationRefundCommission,
    walletReferenceCancellationRefundCommissionTax,
    walletReferenceCommission,
    walletReferenceCommissionTax,
    walletReferenceCustomerCancellationCharges,
    walletReferenceCustomerCancellationTax,
    walletReferenceDeductedAtPaymentByPlatform,
    walletReferenceDiscounts,
    walletReferenceDiscountsRefund,
    walletReferenceDriverCancellationCharges,
    walletReferenceGateDriverFee,
    walletReferencePGPaymentCharges,
    walletReferencePGPaymentChargesTax,
    walletReferenceParkingCharges,
    walletReferenceParkingChargesTax,
    walletReferenceParkingRefund,
    walletReferenceParkingRefundTax,
    walletReferencePaymentChargePaidByCustomer,
    walletReferencePaymentChargeRefund,
    walletReferencePaymentChargeRefundVAT,
    walletReferencePaymentChargeTaxPaidByCustomer,
    walletReferenceRideFareRefund,
    walletReferenceRideFareRefundCommission,
    walletReferenceRideFareRefundCommissionTax,
    walletReferenceRideFareRefundTax,
    walletReferenceRideTax,
    walletReferenceTDSDeduction,
    walletReferenceTDSDeductionCancellation,
    walletReferenceTips,
    walletReferenceTollCharges,
    walletReferenceTollChargesTax,
    walletReferenceTollRefund,
    walletReferenceTollRefundTax,
  )
import SharedLogic.Finance.WalletAccount (findWalletAccountsByOwners)
import qualified Storage.Queries.FareParameters as QFareParams
import qualified Storage.Queries.QueriesExtra.BookingFinanceLite as QBookingFinanceLite
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite

-- ─── Payloads ──────────────────────────────────────────────────────────────

data BookingMode = ONLINE | CASH
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data BookingStatusTag = COMPLETED | CANCELLED
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | Which DSR figure a ride is reconciled on.
data DsrBasis = NET_DRIVER_TAKE_HOME | GST_AND_TDS_ON_RIDE_FARE | CANCELLATION_TAKE_HOME
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | One NETR row of the booking, signed from the wallet's side.
data NetrLeg = NetrLeg
  { legType :: Text,
    legAmount :: KTC.HighPrecMoney,
    legAt :: UTCTime
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | Source side, packed into 'ReconT.srcMeta'. The dashboard reads rideId, fleetOwnerId, mode, rideEndTime, referenceTypes and netrTxnDate from it.
data NetrSide = NetrSide
  { bookingStatus :: BookingStatusTag,
    mode :: BookingMode,
    rideId :: Maybe Text,
    fleetOwnerId :: Maybe Text,
    rideEndTime :: Maybe UTCTime,
    ledgerWriteMode :: Maybe Bool,
    referenceTypes :: [Text],
    netrTxnDate :: Maybe UTCTime,
    legs :: [NetrLeg]
  }
  deriving (Show, Generic, ToJSON, FromJSON)

-- | The fare figures of a booking's DSR row.
data DsrFare = DsrFare
  { -- | The fare less GST, toll, parking and airport fee.
    netFare :: KTC.HighPrecMoney,
    govtCharges :: Maybe KTC.HighPrecMoney,
    toll :: KTC.HighPrecMoney,
    parking :: KTC.HighPrecMoney,
    -- | The cancellation charge applied to the rider, not the fee quoted before the cancel.
    cancellationCharged :: Maybe KTC.HighPrecMoney,
    -- | Driver cancellation penalties of the booking's rides debited from the wallet.
    walletPenalty :: KTC.HighPrecMoney
  }
  deriving (Show, Generic)

-- | The DSR row's figures for one booking, as the Daily Sales Report computes them.
data DsrInput = DsrInput
  { rowStatus :: BookingStatusTag,
    rowMode :: BookingMode,
    fare :: DsrFare,
    -- | Taxable value of the ride-side tax rows; Nothing when the booking has none (no GST), so the fare is used.
    rideTaxable :: Maybe KTC.HighPrecMoney,
    -- | GST of the ride-side tax rows; Nothing when the booking has none, so the fare's GST is used.
    rideGst :: Maybe KTC.HighPrecMoney,
    rideTds :: KTC.HighPrecMoney,
    cancelTaxable :: KTC.HighPrecMoney,
    cancelGst :: KTC.HighPrecMoney,
    cancelTds :: KTC.HighPrecMoney,
    -- | A taxed toll or parking has its own tax row, so its amount is in the taxable value already.
    tollTaxed :: Bool,
    parkingTaxed :: Bool
  }
  deriving (Show, Generic)

-- | Target side, packed into 'ReconT.tgtMeta'.
data DsrSide = DsrSide
  { basis :: DsrBasis,
    comparedAmount :: KTC.HighPrecMoney,
    netDriverTakeHome :: Maybe KTC.HighPrecMoney,
    gstOnRideFare :: Maybe KTC.HighPrecMoney,
    tdsOnRideFare :: Maybe KTC.HighPrecMoney,
    tdsOnCancellation :: Maybe KTC.HighPrecMoney,
    driverCancellationPenalty :: Maybe KTC.HighPrecMoney
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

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
      fetchSourcesByIds = fetchSourcesByIds',
      sweepInterval = 4 * nominalDay,
      maxOpenAge = 30 * nominalDay,
      fetchOrphanTargets = Nothing,
      classify = classifyNetrVsDsr,
      syncSourceStatus = Just (EntitySync.syncBookingStatus mySpec)
    }
  where
    mySpec = ReconT.ReconciliationSpec ReconT.PREPAID_SUBSCRIPTION ReconT.DSR ReconT.LEDGER

-- ─── Bookings as the DSR sees them ────────────────────────────────────────

data BookingRides = BookingRides
  { booking :: QBookingFinanceLite.BookingFinanceLite,
    rides :: [QRideLite.RideLite],
    picked :: QRideLite.RideLite,
    status :: BookingStatusTag
  }

loadDsrRows ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  [QBookingFinanceLite.BookingFinanceLite] ->
  m [BookingRides]
loadDsrRows bookings = do
  allRides <- QRideLite.findAllByRBIdsLite (map (.id) bookings)
  let ridesByBooking = HM.fromListWith (<>) [(r.bookingId.getId, [r]) | r <- allRides]
  pure
    [ BookingRides b rs r st
      | b <- bookings,
        let rs = fromMaybe [] (HM.lookup b.id.getId ridesByBooking),
        Just (r, st) <- [pickDsrRide rs]
    ]

-- | The DSR's ride for a booking: a completed one, else a cancelled one, ties broken by ride id descending. A booking
--   without one is not on a city's DSR: the DSR filters by the ride's city.
pickDsrRide :: [QRideLite.RideLite] -> Maybe (QRideLite.RideLite, BookingStatusTag)
pickDsrRide rs = listToMaybe (sortOn (\(r, st) -> (st /= COMPLETED, Down r.id.getId)) [(r, st) | r <- rs, Just st <- [dsrStatusOf r.status]])
  where
    dsrStatusOf :: DR.RideStatus -> Maybe BookingStatusTag
    dsrStatusOf DR.COMPLETED = Just COMPLETED
    dsrStatusOf DR.CANCELLED = Just CANCELLED
    dsrStatusOf _ = Nothing

-- | Penalties of a booking's rides debited from the wallet: one charged as a driver fee has no ledger posting.
walletCancellationPenalty :: [QRideLite.RideLite] -> KTC.HighPrecMoney
walletCancellationPenalty rs = sum [p | r <- rs, isNothing r.driverCancellationPenaltyFeeId, Just p <- [r.driverCancellationPenaltyAmount]]

-- | The mode the ledger was written in, since it shapes the NETR postings; else the DSR's cash/online rule.
dsrMode :: QBookingFinanceLite.BookingFinanceLite -> BookingMode
dsrMode b = case b.ledgerWriteMode of
  Just writtenOnline -> if writtenOnline then ONLINE else CASH
  Nothing -> if b.paymentInstrument == Just MP.Cash then CASH else ONLINE

componentLabel :: BookingStatusTag -> Text
componentLabel COMPLETED = "GROSS_RIDE_FARE"
componentLabel CANCELLED = "CANCELLATION"

-- ─── Sources: NETR net impact ─────────────────────────────────────────────

fetchSources ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  ReconT.MerchantScope ->
  ReconT.DateRange ->
  m [ReconT.SourceRecord]
fetchSources scope range =
  -- Any status: a booking is on the DSR by its ride's status, so a REALLOCATED booking can be a cancelled DSR row.
  QBookingFinanceLite.findAllByDateRange (Id scope.merchantOperatingCityId) range.from range.to
    >>= buildSources

fetchSourcesByIds' ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  ReconT.MerchantScope ->
  [Text] ->
  m [ReconT.SourceRecord]
fetchSourcesByIds' scope bookingIds = do
  bookings <- QBookingFinanceLite.findAllByIds (map Id bookingIds)
  buildSources (filter ((== Just scope.merchantOperatingCityId) . (.merchantOperatingCityId)) bookings)

buildSources ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  [QBookingFinanceLite.BookingFinanceLite] ->
  m [ReconT.SourceRecord]
buildSources bookings = do
  dsrRows <- loadDsrRows bookings
  let allRides = concatMap (.rides) dsrRows
  driverWallets <- findWalletAccountsByOwners FinAccount.DRIVER (nubOrd (map (.driverId.getId) allRides))
  fleetWallets <- findWalletAccountsByOwners FinAccount.FLEET_OWNER (nubOrd (mapMaybe (fmap (.getId) . (.fleetOwnerId)) allRides))
  let wallets = HS.fromList [a.id.getId | a <- driverWallets <> fleetWallets]
  entries <- QLedgerExtra.findByReferenceTypesAndReferenceIds netrRefTypes (map (.booking.id.getId) dsrRows)
  let entriesByBooking = HM.fromListWith (<>) [(e.referenceId, [e]) | e <- entries]
  pure $
    flip map dsrRows $ \br ->
      let b = br.booking
          bId = b.id.getId
          netrLegs =
            sortOn (.legAt) $
              mapMaybe
                (\e -> signedLeg (`HS.member` wallets) e.referenceType e.fromAccountId.getId e.toAccountId.getId e.amount e.timestamp)
                (effectivePostings (fromMaybe [] (HM.lookup bId entriesByBooking)))
          netrSide =
            NetrSide
              { bookingStatus = br.status,
                mode = dsrMode b,
                rideId = Just br.picked.id.getId,
                fleetOwnerId = (.getId) <$> br.picked.fleetOwnerId,
                rideEndTime = br.picked.tripEndTime,
                ledgerWriteMode = b.ledgerWriteMode,
                referenceTypes = nubOrd (map (.legType) netrLegs),
                netrTxnDate = (.legAt) <$> listToMaybe netrLegs,
                legs = netrLegs
              }
       in ReconT.SourceRecord
            { srcId = bId,
              srcEntityId = Just bId,
              srcPartyId = Just br.picked.driverId.getId,
              srcAmount = netrNet netrLegs,
              srcMatchKey = Just bId,
              srcComponent = Just (componentLabel br.status),
              srcMeta = Just (A.toJSON netrSide),
              srcTimestamp = b.createdAt,
              srcLifecycle = ReconT.Settled -- COMPLETED / CANCELLED DSR rows are terminal.
            }

-- | The posting moved into or out of a wallet, signed as the NETR row shows it; Nothing when it touches none.
signedLeg :: (Text -> Bool) -> Text -> Text -> Text -> KTC.HighPrecMoney -> UTCTime -> Maybe NetrLeg
signedLeg isWallet refType fromAccount toAccount amount postedAt
  | into || outOf = Just (NetrLeg refType signed postedAt)
  | otherwise = Nothing
  where
    into = isWallet toAccount
    outOf = isWallet fromAccount
    signed = (if into then amount else 0) - (if outOf then amount else 0)

-- | The NETR net of a booking: postings carry fractions of a paisa (TDS is a rate of the fare), so they are summed and
--   rounded once, as the DSR rounds its figure.
netrNet :: [NetrLeg] -> KTC.HighPrecMoney
netrNet = toPaise . sum . map (.legAmount)

-- | Postings that still stand: not voided, not a reversal, not reversed. A cancellation's legs voided because its
--   dues moved to the rider's next ride still record this booking's charge, so they stay.
effectivePostings :: [LedgerEntry.LedgerEntry] -> [LedgerEntry.LedgerEntry]
effectivePostings entries =
  let stands e = e.status /= LedgerEntry.VOIDED || e.voidReason == Just cancellationDuesCarriedVoidReason
      live = filter stands entries
      reversed = HS.fromList [originalId.getId | e <- live, Just originalId <- [e.reversalOf]]
   in [e | e <- live, isNothing e.reversalOf, not (HS.member e.id.getId reversed)]

-- | The ride and cancellation postings the NETR report lists, under their current and pre-unification names.
netrRefTypes :: [Text]
netrRefTypes =
  [ walletReferenceBaseRide,
    walletReferenceTollCharges,
    walletReferenceParkingCharges,
    walletReferenceAirportEntryFeeCharges,
    walletReferenceAirportEntryFee,
    walletReferenceGateDriverFee,
    walletReferenceTDSDeduction,
    walletReferenceTDSDeductionCancellation,
    walletReferenceTips,
    walletReferenceDiscounts,
    walletReferenceDiscountsRefund,
    walletReferenceCommission,
    walletReferenceCancellationCommission,
    walletReferenceDeductedAtPaymentByPlatform,
    walletReferencePGPaymentCharges,
    walletReferencePaymentChargePaidByCustomer,
    walletReferencePaymentChargeRefund,
    walletReferencePaymentChargeRefundVAT,
    walletReferenceCustomerCancellationCharges,
    walletReferenceDriverCancellationCharges,
    walletReferenceRideFareRefund,
    walletReferenceRideFareRefundCommission,
    walletReferenceTollRefund,
    walletReferenceParkingRefund,
    walletReferenceCancellationFeeRefund,
    walletReferenceCancellationRefundCommission
  ]
    <> concatMap
      ( \regime ->
          map
            ($ regime)
            [ walletReferenceRideTax,
              walletReferenceTollChargesTax,
              walletReferenceParkingChargesTax,
              walletReferenceAirportEntryFeeChargesTax,
              walletReferenceAirportEntryFeeTax,
              walletReferenceCommissionTax,
              walletReferenceCancellationCommissionTax,
              walletReferencePGPaymentChargesTax,
              walletReferencePaymentChargeTaxPaidByCustomer,
              walletReferenceCustomerCancellationTax,
              walletReferenceRideFareRefundTax,
              walletReferenceRideFareRefundCommissionTax,
              walletReferenceTollRefundTax,
              walletReferenceParkingRefundTax,
              walletReferenceCancellationFeeRefundTax,
              walletReferenceCancellationRefundCommissionTax
            ]
      )
      [Tax.GST, Tax.VAT]
    <> ["GSTOnline", "GSTCash", "TDSDeductionOnline", "TDSDeductionCash", "CommissionOnline", "CommissionCash", "DiscountsOnline", "DiscountsCash", "DriverCancellationCharges", "driverCancellation", "UserCancellation", "BuyerDiscount", "RiderRefunds"]

-- ─── Targets: the DSR figure ──────────────────────────────────────────────

fetchTargets ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m
  ) =>
  ReconT.MerchantScope ->
  HS.HashSet Text ->
  m [ReconT.TargetRecord]
fetchTargets _scope bookingIds = do
  bookings <- QBookingFinanceLite.findAllByIds (map Id (HS.toList bookingIds))
  dsrRows <- loadDsrRows bookings
  let bookingIdTexts = map (.booking.id.getId) dsrRows
      fareParamsIdOf (br :: BookingRides) = fromMaybe br.booking.fareParametersId br.picked.fareParametersId
  -- Only a completed row's DSR figure reads the fare parameters.
  fareParams <- QFareParams.findAllIn [fareParamsIdOf br | br <- dsrRows, br.status == COMPLETED]
  let fareParamsById = HM.fromList [(fp.id.getId, fp) | fp <- fareParams]
  indirectTax <- QIndirectTaxExtra.findByReferenceIds bookingIdTexts
  let indirectByBooking = HM.fromListWith (<>) [(t.referenceId, [t]) | t <- indirectTax]
  directTax <- QDirectTaxExtra.findByReferenceIds bookingIdTexts
  let directByBooking = HM.fromListWith (<>) [(t.referenceId, [t]) | t <- directTax]
  inactive <- QInvoiceExtra.findByNumbersAndStatuses (nubOrd (mapMaybe (.invoiceNumber) indirectTax <> mapMaybe (.invoiceNumber) directTax)) [FInvoice.Voided, FInvoice.Cancelled]
  let inactiveInvoices = HS.fromList (map (.invoiceNumber) inactive)
  pure $
    flip map dsrRows $ \br ->
      let b = br.booking
          bId = b.id.getId
          mbFareParams = HM.lookup (fareParamsIdOf br).getId fareParamsById
          rideFare = fromMaybe b.estimatedFare br.picked.fare
          dsrFare =
            DsrFare
              { netFare = maybe rideFare (`FC.netRideFare` rideFare) mbFareParams,
                govtCharges = mbFareParams >>= (.govtCharges),
                toll = fromMaybe 0 (mbFareParams >>= (.tollCharges)),
                parking = fromMaybe 0 (mbFareParams >>= (.parkingCharge)),
                cancellationCharged = br.picked.cancellationChargesOnCancel,
                walletPenalty = walletCancellationPenalty br.rides
              }
          side =
            dsrSide $
              mkDsrInput
                br.status
                (dsrMode b)
                dsrFare
                inactiveInvoices
                (fromMaybe [] (HM.lookup bId indirectByBooking))
                (fromMaybe [] (HM.lookup bId directByBooking))
       in ReconT.TargetRecord
            { tgtId = bId,
              tgtMatchKey = bId,
              tgtAmount = side.comparedAmount,
              tgtMeta = Just (A.toJSON side),
              tgtSettlementId = Nothing,
              tgtSettlementDate = Nothing,
              tgtSettlementMode = Nothing,
              tgtRrn = Nothing,
              tgtTransactionDate = Nothing
            }

-- | The DSR row from the booking's tax rows: cancellation rows on the cancellation side, the rest on the ride side.
--   A tip re-issues the ride invoice and the voided invoice keeps its rows, so rows of a voided or cancelled invoice
--   are left out. A taxed charge has its own row, so its amount is already in the taxable value.
mkDsrInput ::
  BookingStatusTag ->
  BookingMode ->
  DsrFare ->
  HS.HashSet Text ->
  [IndirectTax.IndirectTaxTransaction] ->
  [DirectTax.DirectTaxTransaction] ->
  DsrInput
mkDsrInput dsrStatus bookingMode dsrFare inactiveInvoices indirectTax directTax =
  let live = maybe True (not . (`HS.member` inactiveInvoices))
      (cancelRows, rideRows) = partition ((== IndirectTax.Cancellation) . (.transactionType)) (filter (live . (.invoiceNumber)) indirectTax)
      (cancelTdsRows, rideTdsRows) = partition ((== DirectTax.Cancellation) . (.transactionType)) (filter (live . (.invoiceNumber)) directTax)
      taxedBy taxRef = any (\t -> t.referenceType `elem` map (Just . taxRef) [Tax.GST, Tax.VAT]) rideRows
   in DsrInput
        { rowStatus = dsrStatus,
          rowMode = bookingMode,
          fare = dsrFare,
          rideTaxable = if null rideRows then Nothing else Just (taxableOf rideRows),
          rideGst = if null rideRows then Nothing else Just (sum (map (.totalGstAmount) rideRows)),
          rideTds = sum (map (.tdsAmount) rideTdsRows),
          cancelTaxable = taxableOf cancelRows,
          cancelGst = sum (map (.totalGstAmount) cancelRows),
          cancelTds = sum (map (.tdsAmount) cancelTdsRows),
          tollTaxed = taxedBy walletReferenceTollChargesTax,
          parkingTaxed = taxedBy walletReferenceParkingChargesTax
        }

-- | Taxable value of tax rows, per invoice as 'summariseInvoiceTaxTxns' reads it: older rows each repeat their
--   invoice's taxable value, newer ones hold their own charge's.
taxableOf :: [IndirectTax.IndirectTaxTransaction] -> KTC.HighPrecMoney
taxableOf rows =
  sum [maybe 0 (.taxableValue) (summariseInvoiceTaxTxns invoiceRows) | invoiceRows <- HM.elems (HM.fromListWith (flip (<>)) [(t.invoiceNumber, [t]) | t <- rows])]

-- | The DSR figure a ride is reconciled on, signed from the wallet's side and rounded once, like the NETR net. A
--   penalty's wallet debit is in NETR but the DSR has no column for it, so it is taken off the compared figure.
dsrSide :: DsrInput -> DsrSide
dsrSide i = lessPenalty $ case (i.rowStatus, i.rowMode) of
  (CANCELLED, _) ->
    let takeHome = toPaise (max 0 (cancelGross - i.cancelTds))
     in DsrSide CANCELLATION_TAKE_HOME takeHome (Just takeHome) Nothing Nothing (Just (toPaise i.cancelTds)) Nothing
  (COMPLETED, CASH) ->
    let gst = fromMaybe (fromMaybe 0 i.fare.govtCharges) i.rideGst
     in DsrSide GST_AND_TDS_ON_RIDE_FARE (negate (toPaise (gst + i.rideTds))) Nothing (Just (toPaise gst)) (Just (toPaise i.rideTds)) Nothing Nothing
  (COMPLETED, ONLINE) ->
    let untaxedToll = if i.tollTaxed then 0 else i.fare.toll
        untaxedParking = if i.parkingTaxed then 0 else i.fare.parking
        takeHome = toPaise (max 0 (fromMaybe i.fare.netFare i.rideTaxable + untaxedToll + untaxedParking - i.rideTds))
     in DsrSide NET_DRIVER_TAKE_HOME takeHome (Just takeHome) Nothing (Just (toPaise i.rideTds)) Nothing Nothing
  where
    penalty = toPaise i.fare.walletPenalty
    lessPenalty side
      | penalty == 0 = side
      | otherwise = side {comparedAmount = side.comparedAmount - penalty, driverCancellationPenalty = Just penalty}
    cancelGross
      | i.cancelTaxable > 0 || i.cancelGst > 0 = i.cancelTaxable
      | otherwise = fromMaybe 0 i.fare.cancellationCharged

-- ─── Classifier ───────────────────────────────────────────────────────────

-- Individual grouping: the first source against the first target.
classifyNetrVsDsr ::
  [ReconT.SourceRecord] ->
  [ReconT.TargetRecord] ->
  ReconT.ReconResult
classifyNetrVsDsr srcs _
  | any ((== ReconT.InFlight) . ReconT.srcLifecycle) srcs =
    ReconT.ReconResult ReconT.AWAITING_SETTLEMENT Nothing
classifyNetrVsDsr [] [] = ReconT.ReconResult ReconT.MATCHED Nothing
classifyNetrVsDsr [] _ =
  ReconT.ReconResult ReconT.MISSING_IN_SOURCE (Just "Source record missing")
classifyNetrVsDsr (_ : _) [] =
  ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "Ride missing in the DSR")
classifyNetrVsDsr (s : _) (t : _) =
  case (decodeMeta s.srcMeta :: Maybe NetrSide, decodeMeta t.tgtMeta :: Maybe DsrSide) of
    (Just netr, Just dsr) -> classifyNets (not (null netr.legs)) dsr.basis s.srcAmount t.tgtAmount
    -- Fail closed: reporting MATCHED here would let a change to the meta JSON shape turn the recipe silently green.
    _ -> ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just "Reconciliation metadata missing or malformed")

decodeMeta :: (FromJSON a) => Maybe A.Value -> Maybe a
decodeMeta = (>>= A.parseMaybe A.parseJSON)

-- | NETR net against the DSR figure, in paise.
classifyNets :: Bool -> DsrBasis -> KTC.HighPrecMoney -> KTC.HighPrecMoney -> ReconT.ReconResult
classifyNets hasNetrLegs dsrBasis netr dsr
  | n == d = ReconT.ReconResult ReconT.MATCHED Nothing
  | not hasNetrLegs = ReconT.ReconResult ReconT.MISSING_IN_SOURCE (Just "No NETR transactions for the ride")
  | d == 0 = ReconT.ReconResult ReconT.MISSING_IN_TARGET (Just (basisLabel dsrBasis <> " is 0 in the DSR"))
  | d > n = ReconT.ReconResult ReconT.HIGHER_IN_TARGET (Just (basisLabel dsrBasis <> " mismatch"))
  | otherwise = ReconT.ReconResult ReconT.LOWER_IN_TARGET (Just (basisLabel dsrBasis <> " mismatch"))
  where
    n = toPaise netr
    d = toPaise dsr

basisLabel :: DsrBasis -> Text
basisLabel NET_DRIVER_TAKE_HOME = "Net Driver Take Home"
basisLabel GST_AND_TDS_ON_RIDE_FARE = "GST and TDS on Ride Fare"
basisLabel CANCELLATION_TAKE_HOME = "Net Driver Take Home on Cancellation"
