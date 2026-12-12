{-# LANGUAGE OverloadedStrings #-}

-- | The pure rules of the rider payment model: what a Charge policy row may say, how a negative wallet
--   balance is itemised, and how long a pay-now order may stay payable.
module RiderPaymentTests (tests) where

import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.RiderChargePolicy as DT
import Kernel.Prelude
import Kernel.Types.Common (Currency (INR), HighPrecMoney)
import Kernel.Types.Id (Id (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import SharedLogic.RiderPayment.Policy (ChargePolicy (..), applyRow, defaultPolicy, riderChargePolicyErrors)
import SharedLogic.RiderPayment.TopUp (payWindowMinutes)
import SharedLogic.RiderPayment.Wallet (DuesBreakdown (..), duesBreakdownFrom)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "rider payments"
    [ policyRules,
      policyDefaults,
      duesItemisation,
      payWindow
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
      enabled = True,
      fundingMode = Just RC.ViaWallet,
      timing = RC.BeforeConfirm,
      shortfall = RC.TopUpBeforeHold,
      topUpShape = Just RC.PayNowOrder,
      graceSeconds = Just 1200,
      holdGraceSeconds = Just 600,
      settleDelaySec = Nothing,
      orderExpiryMinutes = Just 30,
      autoRefundUnspentTopUp = True,
      blockNewRidesWhenNegative = False,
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
      DT.autoRefundUnspentTopUp = False,
      DT.blockNewRidesWhenNegative = True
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
      testCase "negative pacing is rejected" $
        assertBool "negative settle delay" (not (null (riderChargePolicyErrors fareRow {DT.settleDelaySec = Just (-1)})))
    ]

policyDefaults :: TestTree
policyDefaults =
  testGroup
    "defaults and row overrides"
    [ testCase "an online fare is wallet-funded, a cash fare is cash" $ do
        (defaultPolicy RC.RideFare True Nothing).fundingMode @?= RC.ViaWallet
        (defaultPolicy RC.RideFare False Nothing).fundingMode @?= RC.Cash,
      testCase "the deposit keeps the pre-table behaviour" $ do
        let p = defaultPolicy RC.BookingDeposit True Nothing
        p.timing @?= RC.BeforeConfirm
        p.graceSeconds @?= 1200
        p.holdGraceSeconds @?= 600
        p.orderExpiryMinutes @?= 30
        p.autoRefundUnspentTopUp @?= True,
      testCase "a row's Maybe fields fall through to the base" $ do
        let base = defaultPolicy RC.RideFare True Nothing
            applied = applyRow base fareRow {DT.fundingMode = Nothing, DT.topUpShape = Nothing, DT.orderExpiryMinutes = Nothing}
        applied.fundingMode @?= base.fundingMode
        applied.topUpShape @?= base.topUpShape
        applied.orderExpiryMinutes @?= base.orderExpiryMinutes
        applied.settleDelay @?= 60
        applied.blockNewRidesWhenNegative @?= True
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
