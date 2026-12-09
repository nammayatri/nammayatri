{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module SupportRefundPolicyTests (tests) where

import Control.Monad (forM_)
import "rider-app" Domain.Types.SupportRefundRequest
import "rider-app" SharedLogic.SupportRefund.Policy
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "SupportRefundPolicy"
    [ testCase "the policy keeps its fixed rules" $ policyErrors @?= [],
      testCase "bands at their edges" $ do
        bandFor 0 @?= Nothing
        bandFor 1 @?= Just B1
        bandFor 300 @?= Just B1
        bandFor 301 @?= Just B2
        bandFor 1000 @?= Just B2
        bandFor 1001 @?= Just B3
        bandFor 2500 @?= Just B3
        bandFor 2501 @?= Just B4
        bandFor 10000 @?= Just B4
        bandFor 10001 @?= Nothing,
      testCase "each band's range is the amounts it covers" $ do
        bandRange B1 @?= (1, 300)
        bandRange B2 @?= (301, 1000)
        bandRange B3 @?= (1001, 2500)
        bandRange B4 @?= (2501, 10000)
        forM_ [B1, B2, B3, B4] $ \b -> do
          let (lo, hi) = bandRange b
          bandFor lo @?= Just b
          bandFor hi @?= Just b,
      testCase "approvers by band" $ do
        stepsFor B1 @?= [TL]
        stepsFor B2 @?= [TL]
        stepsFor B3 @?= [TL, OPS_OR_FINANCE]
        stepsFor B4 @?= [FINANCE_MANAGER],
      testCase "proof is optional only in B1" $
        map proofRequiredFor [B1, B2, B3, B4] @?= [False, True, True, True],
      testCase "a driver-caused refund above 300 is held, 300 is paid" $ do
        holdAppliesFor DRIVER_CHARGED_EXTRA DRIVER 301 @?= True
        holdAppliesFor DRIVER_CHARGED_EXTRA DRIVER 300 @?= False
        holdAppliesFor DRIVER_CHARGED_EXTRA COMPANY 5000 @?= False
        holdAppliesFor TOLL DRIVER 400 @?= True,
      testCase "reasons by mode" $ do
        reasonAllowedForMode TICKET_REFUND TICKET_ISSUE @?= True
        reasonAllowedForMode TICKET_REFUND DRIVER_CHARGED_EXTRA @?= False
        reasonAllowedForMode RIDE_REFUND TICKET_ISSUE @?= False
        reasonAllowedForMode RIDE_REFUND TOLL @?= True,
      testCase "whole rupees" $ do
        isWholeRupees 450 @?= True
        isWholeRupees 450.5 @?= False,
      testCase "UPI ids" $ do
        isValidVpa "ravi.kumar-1@okaxis" @?= True
        isValidVpa "9876543210@ybl" @?= True
        isValidVpa "ravi@ok@axis" @?= False
        isValidVpa "ravi" @?= False
        isValidVpa "r@okaxis" @?= False
        isValidVpa "ravi@ok1" @?= False,
      testCase "blocked emails" $ do
        isBlockedEmail "ravi@gmail.com" @?= False
        isBlockedEmail "test@gmail.com" @?= True
        isBlockedEmail "ravi@nammayatri.in" @?= True
        isBlockedEmail "ravi@ops.juspay.in" @?= True
        isBlockedEmail "ravi@example.com" @?= True
        isBlockedEmail "ravi" @?= True
        isBlockedEmail "ravi@localhost" @?= True
        isBlockedEmail "ravi@." @?= True
        isBlockedEmail "ravi@gmail." @?= True
        isBlockedEmail "ravi@.com" @?= True
        isBlockedEmail "ravi@mail..com" @?= True
        isBlockedEmail "ravi.k@mail.co.in" @?= False,
      testCase "escalation" $ do
        escalationTarget TL @?= CITY_OPS
        escalationTarget OPS_OR_FINANCE @?= OPS_MANAGER
        escalationTarget FINANCE_MANAGER @?= OPS_MANAGER
        escalationTarget OPS_MANAGER @?= OPS_MANAGER,
      testCase "every pool has someone who can approve it" $
        assertBool "a pool without capabilities" (not (any (null . poolCapabilities) [TL, CITY_OPS, OPS_OR_FINANCE, FINANCE_MANAGER, OPS_MANAGER])),
      testCase "a TL alone can't approve a Finance step" $
        assertBool "TL capability reaches a Finance step" (capApproveTl `notElem` poolCapabilities FINANCE_MANAGER)
    ]
