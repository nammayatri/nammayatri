{-# LANGUAGE OverloadedStrings #-}

-- | The old-dues discount campaign: which dues it takes off, until when, and by how much.
module OldDuesDiscountTests (tests) where

import Data.Time (UTCTime (..), fromGregorian)
import Domain.Types.TransporterConfig (OldDuesDiscount (..))
import Kernel.Prelude
import SharedLogic.Finance.OldDuesDiscount (activeOldDuesDiscount, discountedAmount, oldDuesDiscountErrors, oldDuesDiscountFor)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "old dues discount"
    [ testCase "a due from before duesBefore gets the discount; a later one does not" $ do
        oldDuesDiscountFor (Just campaign) now (day 2025 6 1) @?= Just 20
        oldDuesDiscountFor (Just campaign) now (day 2026 1 1) @?= Just 20
        oldDuesDiscountFor (Just campaign) now (day 2026 1 2) @?= Nothing,
      testCase "past validTill nothing is discounted; with no validTill the campaign never ends" $ do
        oldDuesDiscountFor (Just campaign) (day 2027 2 1) (day 2025 6 1) @?= Nothing
        oldDuesDiscountFor (Just campaign {validTill = Nothing}) (day 2030 1 1) (day 2025 6 1) @?= Just 20
        activeOldDuesDiscount (Just campaign) now @?= Just campaign
        activeOldDuesDiscount (Just campaign) (day 2027 2 1) @?= Nothing,
      testCase "no campaign, or a zero one, takes nothing off" $ do
        oldDuesDiscountFor Nothing now (day 2020 1 1) @?= Nothing
        oldDuesDiscountFor (Just campaign {discountPercentage = 0}) now (day 2020 1 1) @?= Nothing,
      testCase "the amount is taken at the percentage off, to the paisa" $ do
        discountedAmount (Just 20) 100 @?= 80
        discountedAmount (Just 20) 10.17 @?= 8.14
        discountedAmount (Just 90) 0.15 @?= 0.02
        discountedAmount Nothing 10.1694 @?= 10.1694,
      testCase "the percentage must be in (0, 100) and validTill not before duesBefore" $ do
        oldDuesDiscountErrors Nothing @?= []
        oldDuesDiscountErrors (Just campaign) @?= []
        length (oldDuesDiscountErrors (Just campaign {discountPercentage = 0})) @?= 1
        length (oldDuesDiscountErrors (Just campaign {discountPercentage = 120})) @?= 1
        length (oldDuesDiscountErrors (Just campaign {discountPercentage = 100})) @?= 1
        length (oldDuesDiscountErrors (Just campaign {validTill = Just (day 2025 12 1)})) @?= 1
    ]

-- | 20% off dues from before 2026-01-01, cleared by 2027-01-31.
campaign :: OldDuesDiscount
campaign = OldDuesDiscount {duesBefore = day 2026 1 1, discountPercentage = 20, validTill = Just (day 2027 1 31)}

now :: UTCTime
now = day 2026 12 22

day :: Integer -> Int -> Int -> UTCTime
day y m d = UTCTime (fromGregorian y m d) 0
