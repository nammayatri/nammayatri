{-# LANGUAGE OverloadedStrings #-}

-- | The pure rules of the rider payment model: what a Charge policy row may say, how a negative wallet
--   balance is itemised, and how long a pay-now order may stay payable.
module RiderPaymentTests (tests) where

import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.RiderChargePolicy as DT
import Kernel.Prelude
import Kernel.Types.Common (Currency (INR), HighPrecMoney)
import Kernel.Types.Id (Id (..))
import Lib.Finance.Balance (exceedsAvailable)
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import SharedLogic.RiderPayment.Policy (ChargePolicy (..), applyRow, capturesNow, defaultPolicy, riderChargePolicyErrors, withFundingMode)
import SharedLogic.RiderPayment.TopUp (payWindowMinutes)
import SharedLogic.RiderPayment.Wallet (DuesBreakdown (..), duesBreakdownFrom, duesOf)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "rider payments"
    [ policyRules,
      policyDefaults,
      duesItemisation,
      payWindow,
      roundingGuards
    ]

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 1 1) 0

depositRow :: DT.RiderChargePolicy
depositRow =
  DT.RiderChargePolicy
    { id = Id "p1",
      merchantId = Id "m",
      merchantOperatingCityId = Id "c",
      purpose = RC.BookingDeposit,
      vehicleCategory = Nothing,
      isScheduled = Just True,
      paymentInstrument = Nothing,
      enabled = True,
      fundingMode = Just RC.ViaWallet,
      timing = RC.BeforeConfirm,
      shortfall = RC.TopUpBeforeHold,
      driverCancelShortfall = Nothing,
      topUpShape = Just RC.PayNowOrder,
      graceSeconds = Just 1200,
      holdGraceSeconds = Just 600,
      settleDelaySec = Nothing,
      orderExpiryMinutes = Just 30,
      autoRefundUnspentTopUp = True,
      refundsEnabled = False,
      createdAt = epoch,
      updatedAt = epoch
    }

fareRow :: DT.RiderChargePolicy
fareRow =
  depositRow
    { DT.purpose = RC.RideFare,
      DT.timing = RC.AtAssign,
      DT.shortfall = RC.TopUpAlongsideHold,
      DT.topUpShape = Just RC.CardIntent,
      DT.graceSeconds = Nothing,
      DT.holdGraceSeconds = Nothing,
      DT.settleDelaySec = Just 60,
      DT.autoRefundUnspentTopUp = False
    }

feeRow :: DT.RiderChargePolicy
feeRow =
  fareRow
    { DT.purpose = RC.CancellationFee,
      DT.timing = RC.OnEvent,
      DT.driverCancelShortfall = Just RC.AllowNegative
    }

policyRules :: TestTree
policyRules =
  testGroup
    "riderChargePolicyErrors"
    [ testCase "the default deposit row is valid" $ riderChargePolicyErrors depositRow @?= [],
      testCase "the default fare row is valid" $ riderChargePolicyErrors fareRow @?= [],
      testCase "a deposit cannot be lent" $
        assertBool "AllowNegative on a deposit is rejected" (not (null (riderChargePolicyErrors depositRow {DT.shortfall = RC.AllowNegative}))),
      testCase "before confirm needs a grace window" $
        assertBool "graceSeconds required" (not (null (riderChargePolicyErrors depositRow {DT.graceSeconds = Nothing}))),
      testCase "before confirm waits for the money" $
        assertBool "TopUpAlongsideHold before confirm is rejected" (not (null (riderChargePolicyErrors depositRow {DT.shortfall = RC.TopUpAlongsideHold}))),
      testCase "a card intent is not a pay-now sheet" $
        assertBool "CardIntent before confirm is rejected" (not (null (riderChargePolicyErrors depositRow {DT.topUpShape = Just RC.CardIntent}))),
      testCase "cash never tops the wallet up" $
        assertBool "Cash with a top-up shape is rejected" (not (null (riderChargePolicyErrors fareRow {DT.fundingMode = Just RC.Cash}))),
      testCase "a fee is charged when it happens" $
        assertBool "CancellationFee at assign is rejected" (not (null (riderChargePolicyErrors fareRow {DT.purpose = RC.CancellationFee}))),
      testCase "a fee row may treat a driver cancel differently" $ riderChargePolicyErrors feeRow @?= [],
      testCase "only a fee cares who cancelled" $
        assertBool "driverCancelShortfall on a fare is rejected" (not (null (riderChargePolicyErrors fareRow {DT.driverCancelShortfall = Just RC.AllowNegative}))),
      testCase "a fee never waits for a top-up first" $
        assertBool "TopUpBeforeHold as driverCancelShortfall is rejected" (not (null (riderChargePolicyErrors feeRow {DT.driverCancelShortfall = Just RC.TopUpBeforeHold}))),
      testCase "refund requests exist for fares and fees only" $ do
        riderChargePolicyErrors fareRow {DT.refundsEnabled = True} @?= []
        assertBool "refundsEnabled on a deposit is rejected" (not (null (riderChargePolicyErrors depositRow {DT.refundsEnabled = True}))),
      testCase "negative pacing is rejected" $
        assertBool "negative settle delay" (not (null (riderChargePolicyErrors fareRow {DT.settleDelaySec = Just (-1)})))
    ]

policyDefaults :: TestTree
policyDefaults =
  testGroup
    "defaults and row overrides"
    [ testCase "an online fare is wallet-funded, a cash fare is cash" $ do
        (defaultPolicy RC.RideFare True Nothing Nothing).fundingMode @?= RC.ViaWallet
        (defaultPolicy RC.RideFare False Nothing Nothing).fundingMode @?= RC.Cash,
      testCase "the fare and fee keep the old RiderConfig defaults" $ do
        let fare = defaultPolicy RC.RideFare True Nothing Nothing
            fee = defaultPolicy RC.CancellationFee True Nothing Nothing
        fare.settleDelay @?= 60
        fare.refundsEnabled @?= False
        fee.settleDelay @?= 60
        -- settleCancellationFeeBeforeNextRide defaulted to off: the platform did not collect when the BPP sent no mode
        fee.enabled @?= False
        -- immediateCapture*CancellationFee defaulted to on
        capturesNow fee DBCR.ByUser @?= True
        capturesNow fee DBCR.ByDriver @?= True,
      testCase "a fee row decides capture by who cancelled" $ do
        let p = applyRow (defaultPolicy RC.CancellationFee True Nothing Nothing) feeRow
        capturesNow p DBCR.ByUser @?= True
        capturesNow p DBCR.ByDriver @?= False
        capturesNow p DBCR.ByApplication @?= False,
      testCase "a booth rider prepays the platform's slice before confirm" $ do
        let p = defaultPolicy RC.RideFare True Nothing (Just DMPM.BoothOnline)
        p.timing @?= RC.BeforeConfirm
        p.shortfall @?= RC.TopUpBeforeHold
        p.topUpShape @?= RC.PayNowOrder
        p.fundingMode @?= RC.ViaWallet
        (defaultPolicy RC.RideFare True Nothing (Just (DMPM.Card DMPM.DefaultCardType))).timing @?= RC.AtAssign,
      testCase "a deposit is taken on scheduled rides only" $ do
        (defaultPolicy RC.BookingDeposit True (Just True) Nothing).enabled @?= True
        (defaultPolicy RC.BookingDeposit True (Just False) Nothing).enabled @?= False,
      testCase "the deposit keeps the pre-table behaviour" $ do
        let p = defaultPolicy RC.BookingDeposit True (Just True) Nothing
        p.timing @?= RC.BeforeConfirm
        p.graceSeconds @?= 1200
        p.holdGraceSeconds @?= 600
        p.orderExpiryMinutes @?= 30
        p.autoRefundUnspentTopUp @?= True,
      testCase "a row's Maybe fields fall through to the base" $ do
        let base = defaultPolicy RC.RideFare True Nothing Nothing
            applied = applyRow base fareRow {DT.fundingMode = Nothing, DT.topUpShape = Nothing, DT.orderExpiryMinutes = Nothing}
        applied.fundingMode @?= base.fundingMode
        applied.topUpShape @?= base.topUpShape
        applied.orderExpiryMinutes @?= base.orderExpiryMinutes
        applied.settleDelay @?= 60
        applied.driverCancelShortfall @?= applied.shortfall,
      testCase "a cash fare settles at ride end whatever the row's delay, an online one keeps it" $ do
        let p = applyRow (defaultPolicy RC.RideFare False Nothing Nothing) fareRow {DT.settleDelaySec = Just 3600}
        (withFundingMode RC.Cash p).settleDelay @?= 0
        (withFundingMode RC.Cash p).fundingMode @?= RC.Cash
        (withFundingMode RC.ViaWallet p).settleDelay @?= 3600
        (withFundingMode RC.ViaWallet p).fundingMode @?= RC.ViaWallet
    ]

debit :: Text -> Text -> HighPrecMoney -> Int -> LE.LedgerEntry
debit refType refId amount secondsAgo =
  LE.LedgerEntry
    { amount = amount,
      concernedIndividualId = Nothing,
      createdAt = epoch,
      createdBy = Nothing,
      createdById = Nothing,
      currency = INR,
      entityReferenceId = Nothing,
      entityReferenceType = Nothing,
      entryType = LE.Expense,
      fromAccountId = Id "wallet",
      fromEndingBalance = Nothing,
      fromStartingBalance = Nothing,
      id = Id (refType <> refId),
      isOnline = Just True,
      merchantId = "m",
      merchantOperatingCityId = "c",
      metadataV2 = Nothing,
      reconciliationStatus = Nothing,
      referenceId = refId,
      referenceType = refType,
      reversalOf = Nothing,
      reversedBy = Nothing,
      settledAt = Just (addUTCTime (fromIntegral (negate secondsAgo)) epoch),
      settlementId = Nothing,
      settlementStatus = Nothing,
      settlementTimestamp = Nothing,
      status = LE.SETTLED,
      timestamp = epoch,
      toAccountId = Id "external",
      toEndingBalance = Nothing,
      toStartingBalance = Nothing,
      updatedBy = Nothing,
      updatedById = Nothing,
      voidReason = Nothing,
      updatedAt = epoch
    }

duesItemisation :: TestTree
duesItemisation =
  testGroup
    "duesBreakdownFrom"
    [ testCase "nothing owed, nothing itemised" $ do
        let b = duesBreakdownFrom 0 [debit "RideFare" "r1" 100 10]
        b.total @?= 0
        b.items @?= [],
      testCase "the newest debits cover the dues, the one crossing the line only in part" $ do
        let older = debit "RideFare" "r1" 100 100
            newerFare = debit "RideFare" "r2" 80 10
            newerGst = debit "RideGST" "r2" 20 10
            b = duesBreakdownFrom 150 [older, newerFare, newerGst]
        b.total @?= 150
        sum (map (\(_, amt, _) -> amt) b.items) @?= 150
        -- both r2 lines are counted in full, r1 only for the remaining 50
        lookup "RideFare" b.byReferenceType @?= Just 130
        lookup "RideGST" b.byReferenceType @?= Just 20
        b.referenceIds @?= ["r2", "r1"]
    ]

payWindow :: TestTree
payWindow =
  testGroup
    "payWindowMinutes"
    [ testCase "no deadline: the policy's expiry" $ payWindowMinutes 30 Nothing epoch @?= Just 30,
      testCase "a far deadline is capped by the policy" $ payWindowMinutes 30 (Just (addUTCTime 7200 epoch)) epoch @?= Just 30,
      testCase "a near deadline closes a minute early, at least one minute" $ do
        payWindowMinutes 30 (Just (addUTCTime 600 epoch)) epoch @?= Just 9
        payWindowMinutes 30 (Just (addUTCTime 100 epoch)) epoch @?= Just 1,
      testCase "past the deadline no order is minted" $ payWindowMinutes 30 (Just (addUTCTime 30 epoch)) epoch @?= Nothing
    ]

-- | Money read back from the ledger is a sum of fractional lines and can sit a floating-point hair
--   off the amount those lines add up to. Neither the kernel's balance check nor the dues view may
--   turn that hair into a refusal or a debt.
roundingGuards :: TestTree
roundingGuards =
  testGroup
    "rounding guards"
    [ testCase "a balance a float hair short of the requested amount is enough" $
        exceedsAvailable 6.81 (6.809999999999998 :: HighPrecMoney) @?= False,
      testCase "half a cent or more short is a real shortfall" $
        exceedsAvailable 6.82 (6.81 :: HighPrecMoney) @?= True,
      testCase "a wallet a float hair below zero owes nothing" $
        duesOf (-1.7763568394002506e-16 :: HighPrecMoney) @?= 0,
      testCase "a wallet 6.20 below zero owes 6.20" $
        duesOf (-6.2 :: HighPrecMoney) @?= 6.2,
      testCase "a positive wallet owes nothing" $
        duesOf (12.5 :: HighPrecMoney) @?= 0
    ]
