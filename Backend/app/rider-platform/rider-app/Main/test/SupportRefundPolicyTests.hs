{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RecordWildCards #-}

module SupportRefundPolicyTests (tests) where

import qualified "rider-app" API.Types.RiderPlatform.Management.SupportRefund as API
import Control.Monad (forM_)
import "rider-app" Dashboard.RiderPlatform.Management.SupportRefund ()
import Data.Aeson (Value (Object), decode, encode, toJSON)
import qualified Data.Aeson.KeyMap as KM
import Data.Text (Text)
import Data.Time (UTCTime (..), addDays, fromGregorian)
import qualified "beckn-spec" Domain.Types.FRFSTicketBookingStatus as FRFSStatus
import qualified "rider-app" Domain.Types.RefundRequest as DRR
import "rider-app" Domain.Types.SupportRefund
import "rider-app" Domain.Types.SupportRefundConfig
import qualified "rider-app" Domain.Types.SupportRefundEvent as DEvent
import "mobility-core" Kernel.Types.Common (Currency (INR), HighPrecMoney)
import "mobility-core" Kernel.Types.HideSecrets (hideSecrets)
import "mobility-core" Kernel.Types.Id (Id (..))
import "rider-app" SharedLogic.SupportRefund.Evaluate (payoutVpaFor)
import "rider-app" SharedLogic.SupportRefund.Policy
import "rider-app" SharedLogic.SupportRefund.View (stepsOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

-- | The rules the seed gives every city.
defaults :: SupportRefundConfig
defaults =
  SupportRefundConfig
    { id = Id "config",
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      enabled = True,
      bands =
        [ SupportRefundBandRule {band = B1, upTo = 300, steps = [TL], proofRequired = False, raisedByOpsManager = False},
          SupportRefundBandRule {band = B2, upTo = 1000, steps = [TL], proofRequired = True, raisedByOpsManager = False},
          SupportRefundBandRule {band = B3, upTo = 2500, steps = [TL, OPS_OR_FINANCE], proofRequired = True, raisedByOpsManager = False},
          SupportRefundBandRule {band = B4, upTo = 10000, steps = [FINANCE_MANAGER], proofRequired = True, raisedByOpsManager = True}
        ],
      stepTimerHours = 72,
      holdThreshold = 300,
      heldMaxDays = 30,
      createdAt = epoch,
      updatedAt = epoch
    }

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 1 1) 0

-- | The defaults with one band's rule changed.
withBand :: SupportRefundBand -> (SupportRefundBandRule -> SupportRefundBandRule) -> SupportRefundConfig
withBand b change = let SupportRefundConfig {..} = defaults in SupportRefundConfig {bands = [if ruleBand r == b then change r else r | r <- bands], ..}

ruleBand :: SupportRefundBandRule -> SupportRefundBand
ruleBand SupportRefundBandRule {..} = band

bandFor :: HighPrecMoney -> Maybe SupportRefundBand
bandFor = fmap ruleBand . bandRuleFor defaults

rejected :: SupportRefundConfig -> IO ()
rejected cfg = assertBool "the config should be refused" (not (null (supportRefundConfigErrors cfg)))

ridePayment :: SupportRefund
ridePayment =
  SupportRefund
    { id = Id "request",
      subjectId = "ride",
      purpose = DRR.CANCELLATION_FEE,
      customerId = Id "rider",
      reason = DRIVER_CHARGED_EXTRA,
      amount = 120,
      amountCollected = 250,
      currency = INR,
      status = DRAFT,
      raisedById = "agent",
      currentPool = Just TL,
      currentDeadline = Just epoch,
      details =
        DRR.SupportRefundDetails
          { source = Just CALL,
            issueType = Just "Fare",
            costBearer = Just DRIVER,
            band = Just B3,
            approvalSteps = [TL, OPS_OR_FINANCE],
            cumulativeAtSubmit = Just 1120,
            proofRequired = True,
            holdApplies = True,
            currentStepNo = Just 1,
            heldAt = Just epoch,
            xyneTicketId = Just "ticket",
            noTicketReason = Nothing,
            notes = Just "note",
            customerMessage = Nothing,
            payoutVpa = Just "asha.rao@okbank",
            paidSameReasonNote = Nothing,
            raisedByName = "Agent",
            idempotencyKey = Just "key",
            paidUtr = Nothing,
            paidOn = Just epoch,
            reraisedFromId = Just (Id "older"),
            proofFileIds = [Id "proof"]
          },
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      createdAt = epoch,
      updatedAt = epoch
    }

formWithVpa :: Maybe Text -> API.RefundForm
formWithVpa payoutVpa =
  API.RefundForm
    { mode = RIDE_REFUND,
      subjectId = "ride",
      reason = TOLL,
      source = Nothing,
      issueType = Nothing,
      amount = 100,
      costBearer = Nothing,
      xyneTicketId = Nothing,
      noTicketReason = Nothing,
      notes = Nothing,
      customerMessage = Nothing,
      payoutVpa
    }

withStatus :: SupportRefundStatus -> SupportRefund
withStatus s = let SupportRefund {..} = ridePayment in SupportRefund {status = s, ..}

event :: DEvent.SupportRefundEventType -> Maybe Int -> Integer -> DEvent.SupportRefundEvent
event eventType stepNo day =
  DEvent.SupportRefundEvent
    { id = Id "event",
      requestId = Id "request",
      eventType,
      actorId = Nothing,
      actorName = Nothing,
      stepNo,
      pool = Nothing,
      deadline = Just epoch,
      decisionReason = Nothing,
      band = Nothing,
      cumulativeAmount = Nothing,
      holdOn = Nothing,
      utr = Nothing,
      linkedRequestId = Nothing,
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      createdAt = at day,
      updatedAt = at day
    }
  where
    at n = UTCTime (addDays n (fromGregorian 2026 1 1)) 0

stepView :: API.SupportRefundStepItem -> (Int, SupportRefundPool, API.SupportRefundStepStatus, Bool)
stepView API.SupportRefundStepItem {..} = (stepNo, pool, status, deadline == Just epoch)

tests :: TestTree
tests =
  testGroup
    "SupportRefundPolicy"
    [ testCase "the default config keeps the fixed rules" $ supportRefundConfigErrors defaults @?= [],
      testCase "a config that breaks a fixed rule is refused" $ do
        let SupportRefundConfig {..} = defaults
        rejected SupportRefundConfig {bands = take 3 bands, ..}
        rejected SupportRefundConfig {bands = reverse bands, ..}
        rejected SupportRefundConfig {bands = [], ..}
        rejected SupportRefundConfig {stepTimerHours = 73, ..}
        rejected SupportRefundConfig {stepTimerHours = 0, ..}
        rejected SupportRefundConfig {holdThreshold = -1, ..}
        rejected SupportRefundConfig {heldMaxDays = 0, ..}
        rejected (withBand B1 (\r -> r {steps = []}))
        rejected (withBand B1 (\r -> r {upTo = 300.5}))
        rejected (withBand B1 (\r -> r {upTo = 1000}))
        rejected (withBand B4 (\r -> r {upTo = 10001})),
      testCase "above 1000 takes two people" $ do
        rejected (withBand B2 (\r -> r {upTo = 1001}))
        rejected (withBand B3 (\r -> r {steps = [TL]}))
        rejected (withBand B3 (\r -> r {steps = [TL, TL]}))
        rejected (withBand B4 (\r -> r {raisedByOpsManager = False}))
        supportRefundConfigErrors (withBand B4 (\r -> r {steps = [TL, FINANCE_MANAGER], raisedByOpsManager = False})) @?= [],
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
        map (bandRange defaults) [B1, B2, B3, B4] @?= [Just (1, 300), Just (301, 1000), Just (1001, 2500), Just (2501, 10000)]
        forM_ [B1, B2, B3, B4] $ \b ->
          fmap (\(lo, hi) -> (bandFor lo, bandFor hi)) (bandRange defaults b) @?= Just (Just b, Just b),
      testCase "a UPI id is name@handle" $ do
        map isValidVpa ["asha.rao@okbank", "9876500011@ybl", "a-b_c@s2b"] @?= [True, True, True]
        map isValidVpa ["", "asha", "asha@", "@ybl", "a@ybl", "asha@ybl@ybl", "asha rao@ybl", "asha@bank.com", "asha@1bank"] @?= replicate 9 False,
      testCase "a form that leaves the UPI id out keeps the saved one, a blank one removes it" $ do
        payoutVpaFor (formWithVpa Nothing) (Just "asha@ybl") @?= Just "asha@ybl"
        payoutVpaFor (formWithVpa (Just " new@ybl ")) (Just "asha@ybl") @?= Just "new@ybl"
        payoutVpaFor (formWithVpa (Just " ")) (Just "asha@ybl") @?= Nothing
        payoutVpaFor (formWithVpa Nothing) Nothing @?= Nothing,
      testCase "the cap is the highest band's limit" $ formCap defaults @?= 10000,
      testCase "a driver-caused refund above the threshold is held, one at it is paid" $ do
        holdAppliesFor defaults DRIVER 301 @?= True
        holdAppliesFor defaults DRIVER 300 @?= False
        holdAppliesFor defaults COMPANY 5000 @?= False,
      testCase "open and paid refunds count, closed ones don't" $ do
        map isLive [PENDING_APPROVAL, HELD, PAYOUT_PENDING] @?= [True, True, True]
        map isLive [DRAFT, REJECTED, CANCELLED, PAID, PAYOUT_FAILED] @?= [False, False, False, False, False]
        countsTowardsCumulative PAID @?= True
        countsTowardsCumulative PAYOUT_FAILED @?= False
        countsTowardsCumulative REJECTED @?= False,
      testCase "the paid amount caps all refunds on it" $ do
        exceedsPaidAmount (Just 250) 0 250 @?= False
        exceedsPaidAmount (Just 250) 0 251 @?= True
        exceedsPaidAmount (Just 250) 100 150 @?= False
        exceedsPaidAmount (Just 250) 100 151 @?= True
        exceedsPaidAmount Nothing 0 1 @?= True,
      testCase "without a payment only an issued ticket counts as paid" $ do
        map ticketIssued [FRFSStatus.CONFIRMED, FRFSStatus.CANCELLED, FRFSStatus.COUNTER_CANCELLED] @?= [True, True, True]
        map ticketIssued [FRFSStatus.NEW, FRFSStatus.PAYMENT_PENDING, FRFSStatus.CONFIRMING, FRFSStatus.FAILED] @?= [False, False, False, False],
      testCase "reasons by mode" $ do
        reasonAllowedForMode TICKET_REFUND TICKET_ISSUE @?= True
        reasonAllowedForMode TICKET_REFUND DRIVER_CHARGED_EXTRA @?= False
        reasonAllowedForMode RIDE_REFUND TICKET_ISSUE @?= False
        reasonAllowedForMode RIDE_REFUND TOLL @?= True,
      testCase "whole rupees" $ do
        isWholeRupees 450 @?= True
        isWholeRupees 450.5 @?= False,
      testCase "every pool has someone who can approve it" $
        assertBool "a pool without capabilities" (not (any (null . poolCapabilities) [TL, CITY_OPS, OPS_OR_FINANCE, FINANCE_MANAGER, OPS_MANAGER])),
      testCase "a TL alone can't approve a Finance step" $
        assertBool "TL capability reaches a Finance step" (capApproveTl `notElem` poolCapabilities FINANCE_MANAGER),
      testCase "each approval step shows where it stands, with its deadline" $ do
        let steps s events = stepView <$> stepsOf (withStatus s) events
            submitted = event DEvent.SUBMITTED Nothing 0
        steps PENDING_APPROVAL [submitted] @?= [(1, TL, API.PENDING, True), (2, OPS_OR_FINANCE, API.WAITING, False)]
        steps REJECTED [submitted, event DEvent.STEP_APPROVED (Just 1) 1, event DEvent.REJECTED (Just 2) 2] @?= [(1, TL, API.APPROVED, True), (2, OPS_OR_FINANCE, API.REJECTED, True)]
        steps CANCELLED [submitted, event DEvent.CANCELLED (Just 1) 1] @?= [(1, TL, API.CANCELLED, True), (2, OPS_OR_FINANCE, API.CANCELLED, False)],
      testCase "a support refund reads back from its row unchanged, in every status" $
        forM_ [minBound .. maxBound] $ \s ->
          fromRefundRequest (toRefundRequest (withStatus s)) @?= Just (withStatus s),
      testCase "its row has no payment order and can't be taken for a gateway refund" $ do
        let DRR.RefundRequest {..} = toRefundRequest (withStatus PAYOUT_PENDING)
        requestType @?= Just DRR.SUPPORT
        orderId @?= Nothing
        refundsId @?= Nothing
        fromRefundRequest DRR.RefundRequest {requestType = Nothing, ..} @?= Nothing
        fromRefundRequest DRR.RefundRequest {requestType = Just DRR.STANDARD, ..} @?= Nothing,
      testCase "the stored details survive JSON" $
        let SupportRefund {..} = ridePayment in decode (encode details) @?= Just details,
      testCase "details stored before the UPI id existed still load" $ do
        let SupportRefund {details} = ridePayment
            withoutVpa = case toJSON details of
              Object o -> Object (KM.delete "payoutVpa" o)
              v -> v
        decode (encode withoutVpa) @?= Just details {DRR.payoutVpa = Nothing},
      testCase "the request log never keeps the UPI id" $ do
        let form = formWithVpa (Just "asha@ybl")
            masked = toJSON (formWithVpa (Just "***"))
            formOf v = case v of
              Object o -> KM.lookup "form" o
              _ -> Nothing
        toJSON (hideSecrets form) @?= masked
        formOf (toJSON $ hideSecrets API.SaveDraftReq {draftId = Nothing, form}) @?= Just masked
        formOf (toJSON $ hideSecrets API.SubmitReq {draftId = Nothing, form, idempotencyKey = "key", paidSameReasonNote = Nothing}) @?= Just masked
    ]
