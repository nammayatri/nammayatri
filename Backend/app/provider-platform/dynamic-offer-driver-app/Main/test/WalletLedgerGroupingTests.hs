{-# LANGUAGE OverloadedStrings #-}

-- | The driver wallet's ledger history folds the legs of one configured item group (a base leg and
--   its VAT leg) into one line. The fold must never cross status: a refund attempt that was voided
--   and the retry that settled are two lines, or the history shows one voided line worth both.
module WalletLedgerGroupingTests (tests) where

import qualified API.Types.UI.DriverWallet as DriverWallet
import Data.Time (UTCTime (..), fromGregorian)
import Domain.Action.UI.DriverWallet (groupLedgerItems)
import Domain.Types.TranslationKey (TranslatedText, textAsReceived)
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id (Id (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "wallet ledger grouping"
    [ testCase "a voided first attempt and the settled retry stay two lines" $ do
        let grouped = groupLedgerItems fareRefundGroup [leg "e1" "RideFareRefund" 5.685 LE.VOIDED, leg "e2" "RideFareRefundVAT" 0.795 LE.VOIDED, leg "e3" "RideFareRefund" 5.685 LE.SETTLED, leg "e4" "RideFareRefundVAT" 0.795 LE.SETTLED]
        map (\i -> (i.itemReference, i.status, i.itemValue)) grouped
          @?= [("WALLET_FARE_REFUND", Just LE.VOIDED, 6.48), ("WALLET_FARE_REFUND", Just LE.SETTLED, 6.48)],
      testCase "legs of one status fold into one grouped line" $ do
        let grouped = groupLedgerItems fareRefundGroup [leg "e1" "RideFareRefund" 5.685 LE.SETTLED, leg "e2" "RideFareRefundVAT" 0.795 LE.SETTLED]
        map (\i -> (i.itemReference, i.itemValue, i.isDisplayOnly)) grouped @?= [("WALLET_FARE_REFUND", 6.48, Just True)],
      testCase "a credit and a debit of the same group never fold" $ do
        let grouped = groupLedgerItems fareRefundGroup [leg "e1" "RideFareRefund" 5.685 LE.SETTLED, (leg "e2" "RideFareRefund" 1.0 LE.SETTLED) {DriverWallet.isCredit = True}]
        length grouped @?= 2,
      testCase "a reference outside every group is passed through untouched" $ do
        let grouped = groupLedgerItems fareRefundGroup [leg "e1" "PayoutCharge" 1.23 LE.SETTLED]
        map (\i -> (i.itemReference, i.itemValue, i.isDisplayOnly)) grouped @?= [("PayoutCharge", 1.23, Nothing)]
    ]

-- | The Dec 2026 bridge: the base and VAT legs of a ride-fare refund are one wallet item.
fareRefundGroup :: Text -> Maybe (Text, TranslatedText)
fareRefundGroup ref
  | ref `elem` ["RideFareRefund", "RideFareRefundVAT"] = Just ("WALLET_FARE_REFUND", textAsReceived "Fare refund (incl. VAT)")
  | otherwise = Nothing

leg :: Text -> Text -> HighPrecMoney -> LE.EntryStatus -> DriverWallet.WalletLedgerEntryItem
leg entryId ref amount status =
  DriverWallet.WalletLedgerEntryItem
    { account = Nothing,
      date = UTCTime (fromGregorian 2026 12 16) 0,
      entityReferenceId = Just "refund-request-1",
      entityReferenceType = Nothing,
      entryId = Id entryId,
      isCredit = False,
      isDisplayOnly = Nothing,
      isReversal = False,
      itemName = textAsReceived ref,
      itemReference = ref,
      itemValue = amount,
      reason = Nothing,
      reversalOf = Nothing,
      settlementStatus = Nothing,
      status = Just status
    }
