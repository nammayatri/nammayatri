{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | DSR vs Net Earnings Ledger recon: the DSR figure a ride is reconciled on, how the booking's tax rows make it up,
-- how a posting counts towards the ride's NETR net, and the verdict. Amounts are from MSIL UAT rides.
module DsrVsNetrReconTests (tests) where

import qualified "unordered-containers" Data.HashSet as HS
import "text" Data.Text (Text)
import "time" Data.Time (UTCTime (..), fromGregorian)
import qualified "dynamic-offer-driver-app" Domain.Types.Extra.MerchantPaymentMethod as MP
import qualified "dynamic-offer-driver-app" Domain.Types.Ride as DR
import "mobility-core" Kernel.Types.Common (Currency (..), HighPrecMoney)
import "mobility-core" Kernel.Types.Id (Id (..), ShortId (..))
import qualified "finance-kernel" Lib.Finance.Domain.Types.DirectTaxTransaction as DirectTax
import qualified "finance-kernel" Lib.Finance.Domain.Types.IndirectTaxTransaction as IndirectTax
import qualified "finance-kernel" Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified "finance-kernel" Lib.Finance.Reconciliation.Types as ReconT
import "dynamic-offer-driver-app" SharedLogic.Finance.Reconciliation.Recipes.PrepaidDsrVsLedger
import "dynamic-offer-driver-app" SharedLogic.Finance.Wallet (cancellationDuesCarriedVoidReason)
import qualified "dynamic-offer-driver-app" Storage.Queries.QueriesExtra.BookingFinanceLite as BookingFinanceLite
import qualified "dynamic-offer-driver-app" Storage.Queries.QueriesExtra.RideLite as RideLite
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "DSR vs NETR recon"
    [ testCase "online ride: Net Driver Take Home is the taxable value + toll + parking - TDS" $
        dsrOf completed {rideTaxable = Just 528.31, rideTds = 0.53} @?= (NET_DRIVER_TAKE_HOME, 527.78),
      testCase "online ride with toll and parking" $
        dsrOf completed {rideTaxable = Just 500, fare = fare0 {toll = 50, parking = 30}, rideTds = 5.8} @?= (NET_DRIVER_TAKE_HOME, 574.2),
      testCase "online take home never goes below 0" $
        dsrOf completed {rideTaxable = Just 0, rideTds = 10} @?= (NET_DRIVER_TAKE_HOME, 0),
      testCase "online ride without GST rows is taken at its fare" $
        dsrOf completed {fare = fare0 {netFare = 600, toll = 50}, rideTds = 0.65} @?= (NET_DRIVER_TAKE_HOME, 649.35),
      testCase "a taxed toll is in the taxable value already" $
        dsrOf completed {rideTaxable = Just 550, tollTaxed = True, fare = fare0 {toll = 50, parking = 30}, rideTds = 0.58} @?= (NET_DRIVER_TAKE_HOME, 579.42),
      testCase "cash ride: GST and TDS on the ride fare, as a debit" $
        dsrOf completed {rowMode = CASH, rideGst = Just 5506.45, rideTds = 110.13} @?= (GST_AND_TDS_ON_RIDE_FARE, -5616.58),
      testCase "cash ride without GST rows uses the fare's GST" $
        dsrOf completed {rowMode = CASH, fare = fare0 {govtCharges = Just 31.5}} @?= (GST_AND_TDS_ON_RIDE_FARE, -31.5),
      testCase "cash ride's take home is not what is compared" $
        dsrOf completed {rowMode = CASH, rideTaxable = Just 630, rideGst = Just 31.5} @?= (GST_AND_TDS_ON_RIDE_FARE, -31.5),
      testCase "cash ride's GST and TDS are added before rounding" $
        dsrOf completed {rowMode = CASH, rideGst = Just 31.504, rideTds = 0.104} @?= (GST_AND_TDS_ON_RIDE_FARE, -31.61),
      testCase "cancelled ride: cancellation taxable value - TDS on cancellation" $
        dsrOf
          ( mkDsrInput
              CANCELLED
              ONLINE
              fare0
              HS.empty
              [(rideRow "INV-1" Nothing 52.95 2.65) {IndirectTax.transactionType = IndirectTax.Cancellation}]
              [(tdsRow "INV-1" 0.05) {DirectTax.transactionType = DirectTax.Cancellation}]
          )
          @?= (CANCELLATION_TAKE_HOME, 52.9),
      testCase "cancelled ride without a cancellation tax row uses the charge applied" $
        dsrOf cancelled {fare = fare0 {cancellationCharged = Just 40}} @?= (CANCELLATION_TAKE_HOME, 40),
      testCase "free cancellation is 0" $
        dsrOf cancelled @?= (CANCELLATION_TAKE_HOME, 0),
      testCase "a driver's cancellation penalty is taken off the cancellation take home, as NETR debits it" $
        dsrOf cancelled {fare = fare0 {walletPenalty = 25}} @?= (CANCELLATION_TAKE_HOME, -25),
      testCase "a penalty alongside the rider's cancellation charge is taken off the take home" $
        dsrOf cancelled {fare = fare0 {cancellationCharged = Just 40, walletPenalty = 25}, cancelTds = 0.4} @?= (CANCELLATION_TAKE_HOME, 14.6),
      testCase "a penalty from a reallocated booking's earlier ride is taken off the completed ride's figure" $
        dsrOf completed {fare = fare0 {netFare = 600, walletPenalty = 25}} @?= (NET_DRIVER_TAKE_HOME, 575),
      testCase "only a penalty debited from the wallet counts, not one charged as a driver fee" $
        walletCancellationPenalty
          [ (ride "r1" DR.CANCELLED) {RideLite.driverCancellationPenaltyAmount = Just 25},
            (ride "r2" DR.CANCELLED) {RideLite.driverCancellationPenaltyAmount = Just 30, RideLite.driverCancellationPenaltyFeeId = Just "fee"},
            ride "r3" DR.COMPLETED
          ]
          @?= 25,
      testCase "a tip's voided invoice is left out" $
        dsrOf (rowsOf ONLINE (HS.singleton "INV-1") [rideRow "INV-1" Nothing 600 30, rideRow "INV-2" Nothing 600 30] [tdsRow "INV-1" 0.6, tdsRow "INV-2" 0.6])
          @?= (NET_DRIVER_TAKE_HOME, 599.4),
      testCase "a tip's voided invoice is left out of a cash ride's GST and TDS" $
        dsrOf (rowsOf CASH (HS.singleton "INV-1") [rideRow "INV-1" Nothing 600 30, rideRow "INV-2" Nothing 600 30] [tdsRow "INV-1" 0.6, tdsRow "INV-2" 0.6])
          @?= (GST_AND_TDS_ON_RIDE_FARE, -30.6),
      testCase "each taxed charge has its own row, so a taxed toll is counted once" $
        dsrOf
          ( rowsOf'
              fare0 {toll = 50, parking = 30}
              HS.empty
              [rideRow "INV-1" (Just "RideGST") 500 25, rideRow "INV-1" (Just "TollChargesGST") 50 2.5]
              [tdsRow "INV-1" 0.58]
          )
          @?= (NET_DRIVER_TAKE_HOME, 579.42),
      testCase "a taxed parking charge has its own row too, so it is counted once" $
        dsrOf
          ( rowsOf'
              fare0 {toll = 50, parking = 30}
              HS.empty
              [rideRow "INV-1" (Just "RideGST") 500 25, rideRow "INV-1" (Just "ParkingChargesGST") 30 1.5]
              [tdsRow "INV-1" 0.58]
          )
          @?= (NET_DRIVER_TAKE_HOME, 579.42),
      testCase "older rows each repeat their invoice's taxable value" $
        dsrOf (rowsOf' fare0 {toll = 50} HS.empty [rideRow "INV-1" Nothing 600 30, rideRow "INV-1" Nothing 600 2.5] [tdsRow "INV-1" 0.65])
          @?= (NET_DRIVER_TAKE_HOME, 649.35),
      testCase "a booking without tax rows is taken at its fare" $
        dsrOf (rowsOf' fare0 {netFare = 600} HS.empty [] []) @?= (NET_DRIVER_TAKE_HOME, 600),
      testCase "a posting into the wallet is a credit" $
        legOf "BaseRide" "buyer-external" "wallet" 630 @?= Just 630,
      testCase "a posting out of the wallet is a debit" $
        legOf "RideGST" "wallet" "govt-indirect" 31.5 @?= Just (-31.5),
      testCase "a posting that never touches the wallet is not in NETR" $
        legOf "BaseRide" "buyer-asset" "buyer-external" 657.92 @?= Nothing,
      testCase "a posting between two wallets nets to 0 but is still a NETR row" $
        legOf "BaseRide" "wallet" "wallet" 630 @?= Just 0,
      testCase "a cash ride's earnings sit on the control account, outside NETR" $
        legOf "BaseRide" "buyer-control" "owner-control" 630 @?= Nothing,
      testCase "a voided posting is not in NETR, unless its dues moved to the rider's next ride" $
        postingIds [(posting "e1") {LE.status = LE.VOIDED, LE.voidReason = Just cancellationDuesCarriedVoidReason}, (posting "e2") {LE.status = LE.VOIDED}] @?= ["e1"],
      testCase "a reversed posting and its reversal are both left out of NETR" $
        postingIds [posting "e1", posting "e2", (posting "e3") {LE.reversalOf = Just (Id "e1")}] @?= ["e2"],
      testCase "the NETR net is summed before it is rounded, as the DSR figure is" $
        (netrNet [leg 100.006, leg (-0.1046)], snd (dsrOf completed {rideTaxable = Just 100.006, rideTds = 0.1046})) @?= (99.9, 99.9),
      testCase "a completed online ride with no tax rows and no NETR postings is missing in NETR" $
        verdictOf False (rowsOf' fare0 {netFare = 600} HS.empty [] []) 0 @?= ReconT.MISSING_IN_SOURCE,
      testCase "a ride whose NETR net equals its DSR figure matches" $
        verdictOf True completed {rideTaxable = Just 528.31, rideTds = 0.53} 527.78 @?= ReconT.MATCHED,
      testCase "a DSR figure above the NETR net is higher in the DSR" $
        verdictOf True completed {rideTaxable = Just 528.31, rideTds = 0.53} 500 @?= ReconT.HIGHER_IN_TARGET,
      testCase "a DSR figure below the NETR net is lower in the DSR" $
        verdictOf True completed {rideTaxable = Just 528.31, rideTds = 0.53} 530 @?= ReconT.LOWER_IN_TARGET,
      testCase "NETR postings against a DSR figure of 0 are missing in the DSR" $
        verdictOf True cancelled 40 @?= ReconT.MISSING_IN_TARGET,
      testCase "a free cancellation with no NETR postings matches" $
        verdictOf False cancelled 0 @?= ReconT.MATCHED,
      testCase "a penalty-only cancellation matches its NETR debit" $
        verdictOf True cancelled {fare = fare0 {walletPenalty = 25}} (-25) @?= ReconT.MATCHED,
      testCase "a ride without its recon metadata is an exception even when the amounts agree" $
        (classifyNetrVsDsr [metalessSource] [metalessTarget]).reconStatus @?= ReconT.MISSING_IN_TARGET,
      testCase "the DSR takes a completed ride over a cancelled one with a higher id" $
        pickedId [ride "r1" DR.COMPLETED, ride "r2" DR.CANCELLED] @?= Just "r1",
      testCase "between two cancelled rides the DSR takes the higher ride id" $
        pickedId [ride "r1" DR.CANCELLED, ride "r2" DR.CANCELLED] @?= Just "r2",
      testCase "a booking is reconciled in the mode its ledger was written in" $
        map dsrMode [booking (Just True) (Just MP.Cash), booking (Just False) (Just MP.UPI)] @?= [ONLINE, CASH],
      testCase "a booking without a ledger write mode is cash only when paid in cash, as the DSR files it" $
        map (dsrMode . booking Nothing) [Just MP.Cash, Just MP.UPI, Just MP.BoothOnline] @?= [CASH, ONLINE, ONLINE]
    ]
  where
    dsrOf input = let side = dsrSide input in (side.basis, side.comparedAmount)
    legOf refType from to amount = (.legAmount) <$> signedLeg (== "wallet") refType from to amount at
    leg amount = NetrLeg "BaseRide" amount at
    verdictOf hasLegs input netr = let side = dsrSide input in (classifyNets hasLegs side.basis netr side.comparedAmount).reconStatus
    rowsOf mode = mkDsrInput COMPLETED mode fare0
    rowsOf' = mkDsrInput COMPLETED ONLINE
    postingIds = map (.id.getId) . effectivePostings
    pickedId = fmap ((.id.getId) . fst) . pickDsrRide

at :: UTCTime
at = UTCTime (fromGregorian 2026 12 10) 0

fare0 :: DsrFare
fare0 =
  DsrFare
    { netFare = 0,
      govtCharges = Nothing,
      toll = 0,
      parking = 0,
      cancellationCharged = Nothing,
      walletPenalty = 0
    }

completed :: DsrInput
completed =
  DsrInput
    { rowStatus = COMPLETED,
      rowMode = ONLINE,
      fare = fare0,
      rideTaxable = Nothing,
      rideGst = Nothing,
      rideTds = 0,
      cancelTaxable = 0,
      cancelGst = 0,
      cancelTds = 0,
      tollTaxed = False,
      parkingTaxed = False
    }

cancelled :: DsrInput
cancelled = completed {rowStatus = CANCELLED}

metalessSource :: ReconT.SourceRecord
metalessSource =
  ReconT.SourceRecord
    { srcId = "booking",
      srcEntityId = Just "booking",
      srcPartyId = Nothing,
      srcAmount = 527.78,
      srcMatchKey = Just "booking",
      srcComponent = Nothing,
      srcMeta = Nothing,
      srcTimestamp = at,
      srcLifecycle = ReconT.Settled
    }

metalessTarget :: ReconT.TargetRecord
metalessTarget =
  ReconT.TargetRecord
    { tgtId = "booking",
      tgtMatchKey = "booking",
      tgtAmount = 527.78,
      tgtMeta = Nothing,
      tgtSettlementId = Nothing,
      tgtSettlementDate = Nothing,
      tgtSettlementMode = Nothing,
      tgtRrn = Nothing,
      tgtTransactionDate = Nothing
    }

-- | A booking's ride with the id and status the DSR picks by.
ride :: Text -> DR.RideStatus -> RideLite.RideLite
ride rid rideStatus =
  RideLite.RideLite
    { bookingId = Id "booking",
      id = Id rid,
      driverId = Id "driver",
      merchantId = Nothing,
      merchantOperatingCityId = Nothing,
      shortId = ShortId rid,
      status = rideStatus,
      driverArrivalTime = Nothing,
      tripCategory = Nothing,
      deliveryFileIds = Nothing,
      fare = Nothing,
      tripStartTime = Nothing,
      cancellationFeeIfCancelled = Nothing,
      driverCancellationPenaltyAmount = Nothing,
      driverCancellationPenaltyFeeId = Nothing,
      driverCancellationPenaltyWaivedReason = Nothing,
      fleetOwnerId = Nothing,
      tripEndTime = Nothing,
      fareParametersId = Nothing,
      cancellationChargesOnCancel = Nothing
    }

booking :: Maybe Bool -> Maybe MP.PaymentInstrument -> BookingFinanceLite.BookingFinanceLite
booking written instrument =
  BookingFinanceLite.BookingFinanceLite
    { id = Id "booking",
      merchantOperatingCityId = Just "city",
      fareParametersId = Id "fare-parameters",
      estimatedFare = 0,
      ledgerWriteMode = written,
      paymentInstrument = instrument,
      createdAt = at
    }

-- | A settled ledger posting of the booking into the driver wallet.
posting :: Text -> LE.LedgerEntry
posting entryId =
  LE.LedgerEntry
    { amount = 100,
      concernedIndividualId = Nothing,
      createdAt = at,
      createdBy = Nothing,
      createdById = Nothing,
      currency = INR,
      entityReferenceId = Nothing,
      entityReferenceType = Nothing,
      entryType = LE.LiabilityCreated,
      fromAccountId = Id "buyer-external",
      fromEndingBalance = Nothing,
      fromStartingBalance = Nothing,
      id = Id entryId,
      isOnline = Nothing,
      merchantId = "merchant",
      merchantOperatingCityId = "city",
      metadataV2 = Nothing,
      reconciliationStatus = Nothing,
      referenceId = "booking",
      referenceType = "BaseRide",
      reversalOf = Nothing,
      reversedBy = Nothing,
      settledAt = Nothing,
      settlementId = Nothing,
      settlementStatus = Nothing,
      settlementTimestamp = Nothing,
      status = LE.SETTLED,
      timestamp = at,
      toAccountId = Id "wallet",
      toEndingBalance = Nothing,
      toStartingBalance = Nothing,
      updatedBy = Nothing,
      updatedById = Nothing,
      voidReason = Nothing,
      updatedAt = at
    }

-- | A ride-side GST row of an invoice, for the ledger posting type it taxes (Nothing on rows written before that was kept).
rideRow :: Text -> Maybe Text -> HighPrecMoney -> HighPrecMoney -> IndirectTax.IndirectTaxTransaction
rideRow invoice postingType taxable gst =
  IndirectTax.IndirectTaxTransaction
    { cgstAmount = gst / 2,
      counterpartyId = "driver",
      createdAt = at,
      createdBy = Nothing,
      createdById = Nothing,
      creditOrDebitNoteNumber = Nothing,
      externalCharges = Nothing,
      gstCreditType = IndirectTax.Output,
      gstRate = 5,
      gstinOfParty = Nothing,
      id = Id "itt",
      igstAmount = 0,
      invoiceNumber = Just invoice,
      issuedByTaxNo = Nothing,
      issuedToTaxNo = Nothing,
      merchantId = "merchant",
      merchantOperatingCityId = "city",
      referenceId = "booking",
      referenceType = postingType,
      sacCode = Nothing,
      saleType = Nothing,
      sgstAmount = gst / 2,
      taxCreditType = Nothing,
      taxRate = Nothing,
      taxableValue = taxable,
      totalGstAmount = gst,
      totalTaxAmount = Just gst,
      transactionDate = at,
      transactionType = IndirectTax.RideFare,
      updatedBy = Nothing,
      updatedById = Nothing,
      updatedAt = at
    }

tdsRow :: Text -> HighPrecMoney -> DirectTax.DirectTaxTransaction
tdsRow invoice tds =
  DirectTax.DirectTaxTransaction
    { counterpartyId = "driver",
      createdAt = at,
      createdBy = Nothing,
      createdById = Nothing,
      grossAmount = 0,
      id = Id "dtt",
      invoiceNumber = Just invoice,
      merchantId = "merchant",
      merchantOperatingCityId = "city",
      netAmountPaid = 0,
      panOfParty = Nothing,
      panType = Nothing,
      paymentDate = Nothing,
      referenceId = "booking",
      tanOfDeductee = Nothing,
      tdsAmount = tds,
      tdsRate = 0.001,
      tdsRateReason = Nothing,
      tdsSection = Nothing,
      tdsTreatment = DirectTax.Deducted,
      transactionDate = at,
      transactionType = DirectTax.RideFare,
      updatedBy = Nothing,
      updatedById = Nothing,
      updatedAt = at
    }
