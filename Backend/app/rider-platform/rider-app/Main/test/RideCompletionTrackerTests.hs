{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module RideCompletionTrackerTests (tests) where

import Data.Maybe (fromJust)
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Kernel.Types.Id (Id (..))
import "rider-app" SharedLogic.RideCompletionTracker
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

t0 :: UTCTime
t0 = fromJust $ iso8601ParseM "2026-01-01T10:00:00Z"

after :: Integer -> UTCTime
after s = addUTCTime (fromInteger s) t0

rec :: CompletionState -> CompletionRecord
rec st = CompletionRecord {rideId = Id "ride", state = st, receivedAt = t0, startedAt = t0, failedStep = Nothing}

tests :: TestTree
tests =
  testGroup
    "RideCompletionTracker"
    [ testCase "a running handler is left alone" $ isStuck (after 119) (rec PROCESSING) @?= False,
      testCase "a handler that never finished is stuck" $ isStuck (after 121) (rec PROCESSING) @?= True,
      testCase "a failed handler is stuck at once" $ isStuck (after 1) (rec FAILED) @?= True,
      testCase "a new record lives 7 days" $ recordTtl t0 (rec PROCESSING) @?= 604800,
      testCase "a retry does not extend the 7 days" $ recordTtl (after 86400) (rec FAILED) @?= 518400,
      testCase "the ttl stays positive" $ recordTtl (after 700000) (rec FAILED) @?= 60,
      testCase "the BPP's message is the normal flow" $ completionSource False Nothing Nothing @?= NORMAL,
      testCase "a resend after a failure is not the normal flow" $ completionSource False Nothing (Just $ rec FAILED) @?= OTHER,
      testCase "a sync reply is credited to who asked" $ completionSource True (Just FLOW_STATUS) (Just $ rec FAILED) @?= FLOW_STATUS,
      testCase "a sync reply nobody claimed" $ completionSource True Nothing Nothing @?= OTHER
    ]
