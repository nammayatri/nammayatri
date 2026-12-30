{-# LANGUAGE OverloadedStrings #-}

-- | The wallet help rules: which doubts a history line offers, and what each answer says from the
--   line's own facts.
module WalletHelpTests (tests) where

import qualified API.Types.UI.DriverWallet as DW
import qualified API.Types.UI.WalletHelp as WH
import Data.List (nub, sort)
import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Domain.Types.TranslationKeys (WalletHelpAnswerText (..), WalletHelpQuestionText)
import qualified Domain.Types.WalletHelpRequest as DWHR
import qualified IssueManagement.Common as IssueCommon
import Kernel.Prelude
import Kernel.Types.Common (Currency (INR))
import SharedLogic.Finance.WalletHelp
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "wallet help"
    [ testGroup "line kinds" lineKindTests,
      testGroup "questions" questionTests,
      testGroup "answers" answerTests,
      testGroup "more than once" duplicateTests,
      testGroup "send to support" supportTests,
      testGroup "texts" textTests
    ]

lineKindTests :: [TestTree]
lineKindTests =
  [ testCase "a plan fee's tax and penalty are plan fee lines" $
      map lineKindOf ["WalletSubscriptionFee", "WalletSubscriptionGST", "WalletSubscriptionPenalty"] @?= [PlanFee, PlanFee, PlanFee],
    testCase "the dues moved in at launch are old dues" $
      map lineKindOf ["WalletMigratedDues", "WalletMigratedDuesGST"] @?= [OldDues, OldDues],
    testCase "top-ups, AutoPay and withdrawals are told apart" $
      map lineKindOf ["WalletTopup", "WalletAutopayRecharge", "WalletPayout"] @?= [TopUp, AutoPay, Withdrawal],
    testCase "a reference the help flow does not know is another line" $
      lineKindOf "SomethingNew" @?= OtherLine
  ]

questionTests :: [TestTree]
questionTests =
  [ testCase "a plan fee offers the plan fee doubts" $
      lineQuestions planFeeLine
        @?= [WH.DEDUCTED_WHY, WH.TOWARDS_SUBSCRIPTION_DUES, WH.DEDUCTED_MORE_THAN_ONCE, WH.AMOUNT_DIFFERENT, WH.DEBITED_DUES_STILL_SHOWING, WH.DONT_RECOGNISE, WH.NOT_IN_LIST],
    testCase "a debit that took the balance below zero asks why it is negative" $
      assertBool "BALANCE_NEGATIVE" (WH.BALANCE_NEGATIVE `elem` lineQuestions planFeeLine {balanceAfter = Just (-5)}),
    testCase "old dues ask about the launch" $
      assertBool "REDUCED_AFTER_LAUNCH" (WH.REDUCED_AFTER_LAUNCH `elem` lineQuestions planFeeLine {kind = OldDues}),
    testCase "a waiting top-up asks first when the money will come, and never about less credit" $ do
      let questions = lineQuestions topUpLine {status = DW.WAITING}
      take 1 questions @?= [WH.WHEN_WILL_MONEY_COME]
      assertBool "no LESS_CREDIT_THAN_PAID" (WH.LESS_CREDIT_THAN_PAID `notElem` questions),
    testCase "a failed top-up asks why it failed" $
      take 1 (lineQuestions topUpLine {status = DW.PAYMENT_FAILED}) @?= [WH.WHY_PAYMENT_FAILED],
    testCase "a withdrawal asks first about the UPI account" $
      take 1 (lineQuestions withdrawalLine) @?= [WH.MONEY_NOT_REACHED_UPI],
    testCase "a refund asks why it came to the wallet" $
      assertBool "REFUND_TO_WALLET" (WH.REFUND_TO_WALLET `elem` lineQuestions topUpLine {kind = Refund}),
    testCase "every line ends with the doubt that is not in the list" $
      for_ sampleLines $ \f -> lastMay (lineQuestions f) @?= Just WH.NOT_IN_LIST,
    testCase "the general questions are general, the line ones are not" $ do
      assertBool "general" (all isGeneralQuestion generalQuestions)
      assertBool "line" (not (any isGeneralQuestion (concatMap lineQuestions sampleLines)))
  ]

answerTests :: [TestTree]
answerTests =
  [ testCase "a daily plan fee says its date, plan and daily cost" $ do
      let plan = answerForLine WH.DEDUCTED_WHY planFeeLine
      plan.headline @?= HelpText PlanFeeHeadline [("date", "16 Dec")]
      plan.body @?= [HelpText PlanFeeDailyBody [("planName", "Daily Unlimited"), ("amount", "₹25")]],
    testCase "a plan fee paid partly by coins says so, with its parts" $ do
      let plan = answerForLine WH.AMOUNT_DIFFERENT planFeeLine {planFee = Just dailyPlan {paidByCoins = 5}, amount = 20}
      plan.headline @?= HelpText AmountWithCoinsHeadline []
      map (\d -> (d.label, d.amount, d.isTotal)) plan.details
        @?= [ (HelpText LabelPlanFee [], Just 25, False),
              (HelpText LabelPaidByCoins [], Just (-5), False),
              (HelpText LabelTakenFromWallet [], Just 20, True)
            ],
    testCase "a top-up into a minus balance shows the part that cleared it" $ do
      let plan = answerForLine WH.LESS_CREDIT_THAN_PAID topUpLine {balanceBefore = Just (-45), balanceAfter = Just 55}
      plan.headline @?= HelpText LessCreditHeadline []
      map (.amount) plan.details @?= [Just 100, Just 45, Just 55],
    testCase "a top-up into a plus balance was added in full" $
      (answerForLine WH.LESS_CREDIT_THAN_PAID topUpLine).headline @?= HelpText FullCreditHeadline [("amount", "₹100")],
    testCase "a waiting top-up asks not to pay again and offers to check again" $ do
      let plan = answerForLine WH.WHEN_WILL_MONEY_COME topUpLine {status = DW.WAITING}
      plan.headline @?= HelpText WaitingHeadline []
      assertBool "do not pay again" (HelpText DoNotPayAgain [] `elem` plan.body)
      (.action) <$> plan.nextStep @?= Just WH.CHECK_AGAIN,
    testCase "a failed top-up gives the city's return days, else none" $ do
      (answerForLine WH.WHY_PAYMENT_FAILED topUpLine {status = DW.PAYMENT_FAILED, failedRefundWorkingDays = Just 5}).body @?= [HelpText FailedReturnDaysBody [("days", "5")]]
      (answerForLine WH.WHY_PAYMENT_FAILED topUpLine {status = DW.PAYMENT_FAILED}).body @?= [HelpText FailedReturnBody []],
    testCase "a scheduled AutoPay says when it will be taken" $
      (answerForLine WH.WHEN_WILL_MONEY_COME topUpLine {kind = AutoPay, status = DW.WAITING, scheduledAt = Just "17 Dec, 9:00 AM"}).headline
        @?= HelpText AutopayScheduledHeadline [("amount", "₹100"), ("time", "17 Dec, 9:00 AM")],
    testCase "a done withdrawal says when the bank got it and where it went" $ do
      let plan = answerForLine WH.MONEY_NOT_REACHED_UPI withdrawalLine
      plan.headline @?= HelpText WithdrawalDoneHeadline [("time", "6:07 PM")]
      plan.body @?= [HelpText WithdrawalSentBody [("amount", "₹295"), ("upiId", "driver1243@oksbi"), ("date", "12 Dec")]]
      map (.label) plan.details @?= map plainText [LabelUpiId, LabelBankReference, LabelAmountSent, LabelWithdrawalFee, LabelTakenFromWallet]
      plan.unsure @?= False,
    testCase "a withdrawal waiting past the limit goes to support" $ do
      let plan = answerForLine WH.MONEY_NOT_REACHED_UPI withdrawalLine {status = DW.WAITING, waitingTooLong = True}
      plan.headline @?= HelpText TakingLongerHeadline []
      plan.unsure @?= True
      (.action) <$> plan.nextStep @?= Just WH.SEND_TO_SUPPORT,
    testCase "a withdrawal waiting within the limit offers to check again" $
      ((.action) <$> (answerForLine WH.MONEY_NOT_REACHED_UPI withdrawalLine {status = DW.WAITING}).nextStep) @?= Just WH.CHECK_AGAIN,
    testCase "a returned withdrawal shows what happened next" $ do
      let plan = answerForLine WH.MONEY_NOT_REACHED_UPI withdrawalLine {status = DW.MONEY_RETURNED, reversalRef = Just "entry-2"}
      plan.headline @?= HelpText MoneyReturnedHeadline []
      plan.relatedTitle @?= Just (HelpText RelatedWhatHappenedNext [])
      plan.relatedRefs @?= ["entry-2"],
    testCase "the money that came back shows the first entry" $
      (answerForLine WH.CREDITED_WHY withdrawalLine {isCredit = True, status = DW.MONEY_RETURNED, reversalRef = Just "entry-1"}).relatedTitle
        @?= Just (HelpText RelatedFirstEntry []),
    testCase "a line the driver does not recognise offers support" $ do
      let plan = answerForLine WH.DONT_RECOGNISE planFeeLine
      plan.unsure @?= True
      (.action) <$> plan.nextStep @?= Just WH.SEND_TO_SUPPORT,
    testCase "dues still below zero say how much is left" $
      (answerForLine WH.DEBITED_DUES_STILL_SHOWING planFeeLine {balanceAfter = Just (-30)}).body @?= [HelpText StillBelowZeroBody [("left", "₹30")]],
    testCase "the balance strip notes a balance below the enforced minimum" $ do
      let strip = (answerForLine WH.DEDUCTED_WHY planFeeLine {balanceBefore = Just 206, balanceAfter = Just 181}).balance
      fmap (\b -> (b.before, b.change, b.amount, b.after, b.note)) strip
        @?= Just (206, WH.WENT_OUT, 25, 181, Just (HelpText BalanceBelowMinimumNote [("minimum", "₹200")])),
    testCase "no minimum note when the minimum is not enforced" $
      ((.note) =<< (answerForLine WH.DEDUCTED_WHY planFeeLine {balanceAfter = Just 181, minimumEnforced = False}).balance) @?= Nothing,
    testCase "no balance strip without both balances" $
      isNothing (answerForLine WH.DEDUCTED_WHY planFeeLine {balanceBefore = Nothing}).balance @?= True,
    testCase "below the minimum now, the answer offers to add what is missing" $
      fmap (\s -> (s.action, s.amount)) (answerForLine WH.DEDUCTED_WHY planFeeLine {currentBalance = Just 181}).nextStep
        @?= Just (WH.ADD_MONEY, Just 19),
    testCase "below zero with no minimum, it offers to bring the balance to zero" $
      fmap (\s -> (s.action, s.amount)) (answerForLine WH.DEDUCTED_WHY planFeeLine {currentBalance = Just (-40), minimumBalance = Nothing}).nextStep
        @?= Just (WH.ADD_MONEY, Just 40),
    testCase "above the minimum, nothing to add" $
      isNothing (answerForLine WH.DEDUCTED_WHY planFeeLine {currentBalance = Just 250}).nextStep @?= True,
    testCase "the withdraw minimum is left out when the city has none" $
      (answerForGeneral WH.HOW_WITHDRAW (GeneralFacts INR Nothing Nothing)).body @?= [HelpText GeneralWithdrawBody []],
    testCase "the insufficient-balance answer names the minimum when there is one" $
      (answerForGeneral WH.BALANCE_INSUFFICIENT (GeneralFacts INR (Just 200) Nothing)).headline
        @?= HelpText GeneralInsufficientMinimumHeadline [("minimum", "₹200")],
    testCase "every general question has its own answer" $
      for_ generalQuestions $ \q ->
        assertBool (show q) ((answerForGeneral q (GeneralFacts INR (Just 200) (Just 100))).headline /= HelpText NotInListHeadline [])
  ]

duplicateTests :: [TestTree]
duplicateTests =
  [ testCase "an entry of the same kind, direction and amount within the window is a duplicate" $
      map (.ref) (findDuplicates 10 (candidate "a" 0) [candidate "a" 0, candidate "b" 120, candidate "c" 900, (candidate "d" 60) {amount = 30}, (candidate "e" 60) {isCredit = True}, (candidate "f" 60) {counts = False}, (candidate "g" 60) {referenceType = "ParkingCharges"}])
        @?= ["b"],
    testCase "it says how far apart and whether it was for the same thing" $
      findDuplicates 10 (candidate "a" 0) [(candidate "b" 120) {referenceId = "ride-2"}, candidate "c" 180]
        @?= [DuplicateFacts "b" 2 False, DuplicateFacts "c" 3 True],
    testCase "a line that was voided or reversed has no duplicates" $
      findDuplicates 10 (candidate "a" 0) {counts = False} [candidate "b" 60] @?= [],
    testCase "a duplicate puts the doubt first; without one it stays in its place" $ do
      take 1 (lineQuestions planFeeLine {duplicates = [DuplicateFacts "entry-1" 2 False]}) @?= [WH.DEDUCTED_MORE_THAN_ONCE]
      take 3 (lineQuestions planFeeLine) @?= [WH.DEDUCTED_WHY, WH.TOWARDS_SUBSCRIPTION_DUES, WH.DEDUCTED_MORE_THAN_ONCE],
    testCase "without the city's window the doubt is not offered" $ do
      assertBool "debit" (WH.DEDUCTED_MORE_THAN_ONCE `notElem` lineQuestions planFeeLine {duplicateCheck = False})
      assertBool "credit" (WH.CREDITED_MORE_THAN_ONCE `notElem` lineQuestions topUpLine {duplicateCheck = False}),
    testCase "only a done top-up or AutoPay asks if it was added twice" $ do
      assertBool "top-up" (WH.CREDITED_MORE_THAN_ONCE `elem` lineQuestions topUpLine)
      assertBool "waiting" (WH.CREDITED_MORE_THAN_ONCE `notElem` lineQuestions topUpLine {status = DW.WAITING})
      assertBool "bonus" (WH.CREDITED_MORE_THAN_ONCE `notElem` lineQuestions topUpLine {kind = Bonus}),
    testCase "a top-up paid twice was added twice, and that is sure" $ do
      let plan = answerForLine WH.CREDITED_MORE_THAN_ONCE topUpLine {duplicates = [DuplicateFacts "entry-1" 3 False]}
      plan.headline @?= HelpText PaidTwiceHeadline [("count", "2")]
      plan.unsure @?= False
      plan.relatedRefs @?= ["entry-0", "entry-1"],
    testCase "the same airport trip charged twice looks like a mistake and goes to support" $ do
      let plan = answerForLine WH.DEDUCTED_MORE_THAN_ONCE planFeeLine {kind = AirportFee, planFee = Nothing, duplicates = [DuplicateFacts "entry-1" 2 True, DuplicateFacts "entry-2" 9 False]}
      plan.headline @?= HelpText DuplicateTripHeadline []
      take 1 plan.body @?= [HelpText DuplicateTripBody [("count", "2"), ("minutes", "2")]]
      plan.relatedRefs @?= ["entry-0", "entry-1"]
      plan.unsure @?= True
      (.action) <$> plan.nextStep @?= Just WH.SEND_TO_SUPPORT,
    testCase "another debit taken twice goes to support with both entries" $ do
      let plan = answerForLine WH.DEDUCTED_MORE_THAN_ONCE planFeeLine {kind = Penalty, planFee = Nothing, duplicates = [DuplicateFacts "entry-1" 4 False]}
      plan.headline @?= HelpText DuplicateDebitHeadline [("count", "2")]
      plan.relatedTitle @?= Just (HelpText RelatedBothEntries [])
      plan.unsure @?= True,
    testCase "a plan fee found once says it is taken once a day" $
      (answerForLine WH.DEDUCTED_MORE_THAN_ONCE planFeeLine).body @?= [HelpText PlanFeeOncePerDay []],
    testCase "without the city's window the answer goes to support" $
      (answerForLine WH.DEDUCTED_MORE_THAN_ONCE planFeeLine {duplicateCheck = False}).unsure @?= True
  ]
  where
    candidate ref seconds =
      DuplicateCandidate
        { ref,
          referenceType = "AirportEntryFee",
          referenceId = "ride-1",
          amount = 50,
          time = addUTCTime seconds start,
          isCredit = False,
          counts = True
        }
    start = UTCTime (fromGregorian 2026 12 16) 36000

supportTests :: [TestTree]
supportTests =
  [ testCase "a request is sent, being checked, or replied to, from its issue's status" $ do
      map requestStage [IssueCommon.OPEN, IssueCommon.REOPENED] @?= [WH.SENT, WH.SENT]
      map requestStage [IssueCommon.PENDING_INTERNAL, IssueCommon.PENDING_EXTERNAL, IssueCommon.IN_PROGRESS] @?= replicate 3 WH.CHECKING
      map requestStage [IssueCommon.RESOLVED, IssueCommon.CLOSED, IssueCommon.NOT_APPLICABLE] @?= replicate 3 WH.REPLIED,
    testCase "only a replied request lets the line be sent again" $
      map isOpenStage [WH.SENT, WH.CHECKING, WH.REPLIED] @?= [True, True, False],
    testCase "the note is trimmed, kept to 500 characters, and dropped when blank" $ do
      cleanNote (Just "  wrong amount  ") @?= Just "wrong amount"
      cleanNote (Just "   ") @?= Nothing
      cleanNote Nothing @?= Nothing
      T.length <$> cleanNote (Just (T.replicate 600 "a")) @?= Just 500,
    testCase "the ticket says the doubt, the problem, the line, how to reply and the note" $ do
      let ticket = supportDescription SupportFacts {question = WH.DEDUCTED_MORE_THAN_ONCE, problem = DWHR.AMOUNT_WRONG, replyChannel = DWHR.CALL, note = Just "Charged twice at the airport", line = planFeeLine {duplicates = [DuplicateFacts "entry-1" 2 True]}}
      mapM_
        (\part -> assertBool (T.unpack part) (part `T.isInfixOf` ticket))
        [ "Doubt: " <> englishQuestion (questionKey WH.DEDUCTED_MORE_THAN_ONCE),
          "What is wrong: The amount is wrong",
          "Line reference: entry-0",
          "Reply by: Call the driver",
          "Possible duplicates: entry-1",
          "Driver note: Charged twice at the airport"
        ],
    testCase "the ticket is never empty, even without a note" $ do
      let ticket = supportDescription SupportFacts {question = WH.NOT_IN_LIST, problem = DWHR.SOMETHING_ELSE, replyChannel = DWHR.IN_APP, note = Nothing, line = topUpLine}
      assertBool "has the line" ("Line reference: " `T.isInfixOf` ticket)
      assertBool "no note line" (not ("Driver note" `T.isInfixOf` ticket)),
    testCase "a line with a request asks about it first" $ do
      take 1 (lineQuestions planFeeLine {request = Just sentRequest}) @?= [WH.REQUEST_STATUS]
      take 1 (lineQuestions topUpLine {request = Just sentRequest}) @?= [WH.REQUEST_STATUS]
      assertBool "no request" (WH.REQUEST_STATUS `notElem` lineQuestions planFeeLine),
    testCase "a sent request says when it was sent and when the reply is due" $ do
      let plan = answerForLine WH.REQUEST_STATUS planFeeLine {request = Just sentRequest}
      plan.headline @?= HelpText RequestSentHeadline []
      plan.body @?= [HelpText RequestSentBody [("date", "16 Dec, 10:00 AM")], HelpText RequestReplyBy [("due", "17 Dec, 10:00 AM")]]
      (.action) <$> plan.nextStep @?= Just WH.SEE_REQUEST,
    testCase "a replied request says to open it" $
      (answerForLine WH.REQUEST_STATUS planFeeLine {request = Just sentRequest {stage = WH.REPLIED}}).headline @?= HelpText RequestRepliedHeadline [],
    testCase "while a request is open, send to support becomes see my request" $ do
      (.action) <$> (answerForLine WH.NOT_IN_LIST planFeeLine {request = Just sentRequest}).nextStep @?= Just WH.SEE_REQUEST
      (.action) <$> (answerForLine WH.NOT_IN_LIST planFeeLine {request = Just sentRequest {stage = WH.REPLIED}}).nextStep @?= Just WH.SEND_TO_SUPPORT
      (.action) <$> (answerForLine WH.NOT_IN_LIST planFeeLine).nextStep @?= Just WH.SEND_TO_SUPPORT
  ]

textTests :: [TestTree]
textTests =
  [ testCase "every answer fills exactly the placeholders its English uses" $
      for_ allPlans $ \plan -> for_ (planTexts plan) $ \(HelpText k values) ->
        sort (map fst values) @?= sort (nub (placeholders (englishAnswer k))),
    testCase "every question and answer key has English" $ do
      assertBool "questions" (all (not . T.null . englishQuestion) ([minBound .. maxBound] :: [WalletHelpQuestionText]))
      assertBool "answers" (all (not . T.null . englishAnswer) ([minBound .. maxBound] :: [WalletHelpAnswerText])),
    testCase "money is shown whole when it is whole" $
      map (moneyText INR) [25, 12.5, -45, 0.05] @?= ["₹25", "₹12.50", "-₹45", "₹0.05"]
  ]
  where
    allPlans =
      [answerForLine q f | f <- sampleLines, q <- allQuestions]
        <> [answerForGeneral q g | q <- allQuestions, g <- [GeneralFacts INR Nothing Nothing, GeneralFacts INR (Just 200) (Just 100)]]
    allQuestions = nub (concatMap lineQuestions sampleLines <> generalQuestions <> [WH.DEDUCTED_MORE_THAN_ONCE, WH.CREDITED_MORE_THAN_ONCE, WH.REQUEST_STATUS])
    planTexts plan =
      [plan.headline]
        <> plan.body
        <> maybeToList plan.unsureText
        <> map (.label) plan.details
        <> map (.text) (maybeToList plan.nextStep)
        <> concatMap (maybeToList . (.note)) (maybeToList plan.balance)
        <> maybeToList plan.relatedTitle

-- | The names between {# and #}.
placeholders :: Text -> [Text]
placeholders t = case T.breakOn "{#" t of
  (_, rest)
    | T.null rest -> []
    | otherwise ->
      let (name, after) = T.breakOn "#}" (T.drop 2 rest)
       in name : placeholders (T.drop 2 after)

plainText :: WalletHelpAnswerText -> HelpText
plainText k = HelpText k []

dailyPlan :: PlanFeeFacts
dailyPlan = PlanFeeFacts {forDate = Just "16 Dec", planName = Just "Daily Unlimited", isDaily = True, fee = 25, tax = 0, paidByCoins = 0}

planFeeLine :: LineFacts
planFeeLine =
  LineFacts
    { lineRef = "entry-0",
      kind = PlanFee,
      isCredit = False,
      status = DW.DONE,
      amount = 25,
      currency = INR,
      itemName = "Plan fee",
      lineDate = "16 Dec",
      balanceBefore = Just 225,
      balanceAfter = Just 200,
      currentBalance = Just 200,
      minimumBalance = Just 200,
      minimumEnforced = True,
      rideIsOnline = Nothing,
      planFee = Just dailyPlan,
      payout = Nothing,
      paidAt = Nothing,
      scheduledAt = Nothing,
      waitingTooLong = False,
      failedRefundWorkingDays = Nothing,
      reversalRef = Nothing,
      duplicateCheck = True,
      duplicates = [],
      request = Nothing
    }

topUpLine :: LineFacts
topUpLine =
  planFeeLine
    { kind = TopUp,
      isCredit = True,
      amount = 100,
      itemName = "Top-up",
      balanceBefore = Just 150,
      balanceAfter = Just 250,
      currentBalance = Just 250,
      planFee = Nothing
    }

withdrawalLine :: LineFacts
withdrawalLine =
  planFeeLine
    { kind = Withdrawal,
      amount = 300,
      itemName = "Withdrawal",
      lineDate = "12 Dec",
      balanceBefore = Just 600,
      balanceAfter = Just 300,
      currentBalance = Just 300,
      planFee = Nothing,
      payout = Just PayoutFacts {upiId = Just "driver1243@oksbi", bankReference = Just "434622075180", amountSent = Just 295, withdrawalFee = Just 5},
      paidAt = Just "6:07 PM"
    }

sampleLines :: [LineFacts]
sampleLines =
  [ planFeeLine,
    planFeeLine {kind = OldDues, balanceAfter = Just (-20), planFee = Nothing},
    planFeeLine {kind = Penalty, planFee = Nothing},
    planFeeLine {kind = Ride, rideIsOnline = Just False, planFee = Nothing},
    planFeeLine {kind = AirportFee, planFee = Nothing},
    planFeeLine {kind = OtherLine, planFee = Nothing, status = DW.MONEY_RETURNED, reversalRef = Just "entry-9"},
    topUpLine,
    topUpLine {status = DW.WAITING},
    topUpLine {status = DW.PAYMENT_FAILED, failedRefundWorkingDays = Just 5},
    topUpLine {balanceBefore = Just (-45), balanceAfter = Just 55},
    topUpLine {kind = AutoPay, status = DW.WAITING, scheduledAt = Just "17 Dec, 9:00 AM"},
    topUpLine {kind = AutoPay},
    topUpLine {kind = Refund},
    topUpLine {kind = Bonus},
    topUpLine {kind = Ride, rideIsOnline = Just True},
    withdrawalLine,
    withdrawalLine {status = DW.WAITING},
    withdrawalLine {status = DW.WAITING, waitingTooLong = True},
    withdrawalLine {status = DW.MONEY_RETURNED, reversalRef = Just "entry-2"},
    withdrawalLine {isCredit = True, status = DW.MONEY_RETURNED, reversalRef = Just "entry-1"},
    planFeeLine {currentBalance = Just (-40), minimumBalance = Nothing},
    planFeeLine {kind = AirportFee, planFee = Nothing, duplicates = [DuplicateFacts "entry-1" 2 True]},
    planFeeLine {kind = Penalty, planFee = Nothing, duplicates = [DuplicateFacts "entry-1" 4 False]},
    topUpLine {duplicates = [DuplicateFacts "entry-1" 3 False]},
    planFeeLine {duplicateCheck = False},
    planFeeLine {request = Just sentRequest},
    planFeeLine {request = Just sentRequest {replyBy = Nothing}},
    topUpLine {request = Just sentRequest {stage = WH.CHECKING}},
    withdrawalLine {request = Just sentRequest {stage = WH.REPLIED, replyBy = Nothing}}
  ]

sentRequest :: RequestFacts
sentRequest = RequestFacts {stage = WH.SENT, sentOn = "16 Dec, 10:00 AM", replyBy = Just "17 Dec, 10:00 AM"}
