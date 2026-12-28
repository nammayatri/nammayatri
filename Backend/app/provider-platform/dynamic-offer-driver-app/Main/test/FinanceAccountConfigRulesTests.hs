{-# LANGUAGE OverloadedStrings #-}

-- | The row checks of the finance account config rows ops manage through Config Pilot.
module FinanceAccountConfigRulesTests (tests) where

import Data.Time (UTCTime (..), fromGregorian)
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Lib.Finance.AccountConfig (defaultAccountConfig, toResolved)
import Lib.Finance.Domain.Types.Account (AccountType (..), CounterpartyType (..))
import Lib.Finance.Domain.Types.FinanceAccountConfig
import SharedLogic.Finance.AccountConfigRules (driverWalletClass, duplicateClassErrors, financeAccountConfigErrors)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "finance account config rules"
    [ testCase "a plain driver wallet row is fine" $
        financeAccountConfigErrors row @?= [],
      testCase "a subscription-from-balance row that allows a negative balance is fine" $
        financeAccountConfigErrors row {subscriptionFromBalance = Just True} @?= [],
      testCase "subscription from balance without allowNegativeBalance is refused" $
        length (financeAccountConfigErrors row {subscriptionFromBalance = Just True, allowNegativeBalance = False}) @?= 1,
      testCase "an instant payout needs payouts on" $
        length (financeAccountConfigErrors row {transferOutEnabled = False, instantTransferOutEnabled = True}) @?= 1,
      testCase "limits must be positive" $
        length (financeAccountConfigErrors row {maxTransferOutPerDay = Just 0, pointsConversionRate = Just (-1), statusCheckIntervalSec = Just 0, statusCheckMaxAttempts = Just 0}) @?= 4,
      testCase "amounts can't be negative" $
        length (financeAccountConfigErrors row {minTransferOutAmount = -1, minRetainedBalance = -5}) @?= 2,
      testCase "an empty city is refused; '*' is the merchant-wide row" $ do
        length (financeAccountConfigErrors row {merchantOperatingCityId = " "}) @?= 1
        financeAccountConfigErrors row {merchantOperatingCityId = "*"} @?= [],
      testCase "two rows of the same class are a duplicate; a different counterparty is not" $ do
        length (duplicateClassErrors [row, row {id = Id "b"}]) @?= 1
        duplicateClassErrors [row, row {id = Id "b", counterpartyType = Just FLEET_OWNER}] @?= [],
      testCase "the driver wallet class is the city row over a merchant-wide one, else the merchant-wide one" $ do
        let merchantWide = row {id = Id "w", merchantOperatingCityId = "*", subscriptionFromBalance = Just True}
        driverWalletClass "merchant" "city" [merchantWide, row] @?= toResolved row
        driverWalletClass "merchant" "city" [merchantWide] @?= toResolved merchantWide
        driverWalletClass "merchant" "city" [row {counterpartyType = Just FLEET_OWNER}] @?= defaultAccountConfig
    ]

row :: FinanceAccountConfig
row =
  FinanceAccountConfig
    { id = Id "a",
      merchantId = "merchant",
      merchantOperatingCityId = "city",
      accountType = Liability,
      counterpartyType = Just DRIVER,
      subLedger = Nothing,
      allowNegativeBalance = True,
      minRetainedBalance = 0,
      redeemableCutoff = Nothing,
      transferOutEnabled = True,
      instantTransferOutEnabled = True,
      minTransferOutAmount = 100,
      maxTransferOutPerDay = Nothing,
      transferOutFee = Nothing,
      transferInEnabled = True,
      statusCheckIntervalSec = Nothing,
      statusCheckMaxAttempts = Nothing,
      pointsConversionRate = Nothing,
      autoTransferOut = Nothing,
      subscriptionFromBalance = Nothing,
      enforceMinBalance = Nothing,
      createdAt = UTCTime (fromGregorian 2026 1 1) 0,
      updatedAt = UTCTime (fromGregorian 2026 1 1) 0
    }
