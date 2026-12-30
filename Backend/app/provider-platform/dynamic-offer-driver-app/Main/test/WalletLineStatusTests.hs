{-# LANGUAGE OverloadedStrings #-}

-- | What the driver is told about a wallet history line ('displayStatus'): a reversed entry's money
--   came back whatever its payment says; a top-up, AutoPay or withdrawal goes by its payment; any
--   other line goes by its ledger status.
module WalletLineStatusTests (tests) where

import qualified API.Types.UI.DriverWallet as DriverWallet
import Data.Time (UTCTime (..), fromGregorian)
import Domain.Action.UI.DriverWallet (lineStatus)
import Kernel.Prelude
import Kernel.Types.Common (Currency (INR))
import Kernel.Types.Id (Id (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "wallet line status"
    [ testCase "a reversed debit is money returned, even when its payment succeeded" $
        lineStatus debit (entry LE.SETTLED) {LE.reversedBy = Just (Id "reversal-1")} (Just (payment DriverWallet.SUCCESS)) @?= DriverWallet.MONEY_RETURNED,
      testCase "the reversal that credits a returned withdrawal back is money returned, not its failed payout" $
        lineStatus credit (entry LE.SETTLED) {LE.entryType = LE.Reversal, LE.reversalOf = Just (Id "withdrawal-1")} (Just (payment DriverWallet.FAILED)) @?= DriverWallet.MONEY_RETURNED,
      testCase "a reversed credit is not money returned: the money was taken back" $
        lineStatus credit (entry LE.SETTLED) {LE.reversedBy = Just (Id "reversal-1")} Nothing @?= DriverWallet.DONE,
      testCase "the reversal that takes a credit back is not money returned" $
        lineStatus debit (entry LE.SETTLED) {LE.entryType = LE.Reversal, LE.reversalOf = Just (Id "earning-1")} Nothing @?= DriverWallet.DONE,
      testCase "a payment that succeeded is done" $
        lineStatus credit (entry LE.PENDING) (Just (payment DriverWallet.SUCCESS)) @?= DriverWallet.DONE,
      testCase "a payment that failed is payment failed" $
        lineStatus credit (entry LE.SETTLED) (Just (payment DriverWallet.FAILED)) @?= DriverWallet.PAYMENT_FAILED,
      testCase "a payment that started or is processing is waiting, whatever the ledger says" $
        map (\stage -> lineStatus credit (entry LE.SETTLED) (Just (payment stage))) [DriverWallet.INITIATED, DriverWallet.PROCESSING]
          @?= [DriverWallet.WAITING, DriverWallet.WAITING],
      testCase "a line with no payment goes by its ledger status" $
        map (\status -> lineStatus debit (entry status) Nothing) [LE.SETTLED, LE.VOIDED, LE.PENDING, LE.DUE]
          @?= [DriverWallet.DONE, DriverWallet.PAYMENT_FAILED, DriverWallet.WAITING, DriverWallet.WAITING]
    ]
  where
    credit = True
    debit = False

payment :: DriverWallet.WalletPaymentStage -> DriverWallet.WalletPaymentInfo
payment stage =
  DriverWallet.WalletPaymentInfo
    { kind = DriverWallet.TOPUP,
      stage,
      referenceId = "order-1",
      initiatedAt = Nothing,
      scheduledAt = Nothing,
      completedAt = Nothing,
      payoutVpa = Nothing,
      transactionId = Nothing
    }

entry :: LE.EntryStatus -> LE.LedgerEntry
entry status =
  LE.LedgerEntry
    { amount = 100,
      concernedIndividualId = Nothing,
      createdAt = day,
      createdBy = Nothing,
      createdById = Nothing,
      currency = INR,
      entityReferenceId = Nothing,
      entityReferenceType = Nothing,
      entryType = LE.Revenue,
      fromAccountId = Id "control-1",
      fromEndingBalance = Nothing,
      fromStartingBalance = Nothing,
      id = Id "entry-1",
      isOnline = Nothing,
      merchantId = "merchant-1",
      merchantOperatingCityId = "city-1",
      metadataV2 = Nothing,
      reconciliationStatus = Nothing,
      referenceId = "order-1",
      referenceType = "WalletTopup",
      reversalOf = Nothing,
      reversedBy = Nothing,
      settledAt = Nothing,
      settlementId = Nothing,
      settlementStatus = Nothing,
      settlementTimestamp = Nothing,
      status,
      timestamp = day,
      toAccountId = Id "wallet-1",
      toEndingBalance = Nothing,
      toStartingBalance = Nothing,
      updatedBy = Nothing,
      updatedById = Nothing,
      voidReason = Nothing,
      updatedAt = day
    }
  where
    day = UTCTime (fromGregorian 2026 12 16) 0
