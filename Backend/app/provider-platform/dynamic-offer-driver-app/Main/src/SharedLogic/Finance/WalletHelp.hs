{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The rules of the wallet help flow: which doubts a history line offers, and the answer to each,
--   built from the line's own facts. Pure, so every rule has a unit test; the handler reads the
--   facts and the translations.
module SharedLogic.Finance.WalletHelp
  ( LineKind (..),
    LineFacts (..),
    PlanFeeFacts (..),
    PayoutFacts (..),
    DuplicateFacts (..),
    DuplicateCandidate (..),
    RequestFacts (..),
    SupportFacts (..),
    GeneralFacts (..),
    HelpText (..),
    AnswerPlan (..),
    DetailPlan (..),
    NextStepPlan (..),
    BalancePlan (..),
    lineKindOf,
    findDuplicates,
    requestStage,
    isOpenStage,
    cleanNote,
    supportDescription,
    lineQuestions,
    generalQuestions,
    isGeneralQuestion,
    questionKey,
    answerForLine,
    answerForGeneral,
    englishQuestion,
    englishAnswer,
    renderHelpText,
    moneyText,
  )
where

import qualified API.Types.UI.DriverWallet as DW
import qualified API.Types.UI.WalletHelp as WH
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Control.Applicative ((<|>))
import qualified Data.Text as T
import Data.Time (diffUTCTime)
import Domain.Types.TranslationKey (KeyText, TranslatedText, textAsReceived, translatedTextToText, translatedTextWithFallback)
import Domain.Types.TranslationKeys (TranslationKey (..), WalletHelpAnswerText (..), WalletHelpQuestionText (..))
import qualified Domain.Types.WalletHelpRequest as DWHR
import qualified IssueManagement.Common as IssueCommon
import Kernel.Prelude
import Kernel.Types.Common (Currency (..), HighPrecMoney (..))
import qualified SharedLogic.Finance.Wallet as Wallet
import qualified SharedLogic.Finance.WalletSubscription as WalletSubscription
import qualified SharedLogic.MessageBuilder as MessageBuilder

-- | What a history line is for, as the help flow tells them apart.
data LineKind = PlanFee | OldDues | Penalty | TopUp | AutoPay | Withdrawal | Refund | Bonus | AirportFee | Ride | OtherLine
  deriving stock (Eq, Show)

lineKindOf :: Text -> LineKind
lineKindOf ref
  | ref `elem` [WalletSubscription.walletReferenceSubscriptionFee, WalletSubscription.walletReferenceSubscriptionPenalty] = PlanFee
  | ref `elem` map WalletSubscription.walletReferenceSubscriptionTax [Tax.GST, Tax.VAT] = PlanFee
  | ref `elem` [WalletSubscription.walletReferenceMigratedDues, WalletSubscription.walletReferenceMigratedDuesPenalty] = OldDues
  | ref `elem` map WalletSubscription.walletReferenceMigratedDuesTax [Tax.GST, Tax.VAT] = OldDues
  | ref == WalletSubscription.walletReferenceBehaviourPenalty = Penalty
  | ref == Wallet.walletReferenceTopup = TopUp
  | ref == WalletSubscription.walletReferenceAutopayRecharge = AutoPay
  | ref == Wallet.walletReferencePayout = Withdrawal
  | ref `elem` [Wallet.walletReferenceRideFareRefund, Wallet.walletReferenceTollRefund, Wallet.walletReferenceParkingRefund] = Refund
  | ref
      `elem` [ Wallet.walletReferenceWalletIncentive,
               Wallet.walletReferenceMinimumGuaranteeBonus,
               Wallet.walletReferenceIncentiveBonus,
               Wallet.walletReferenceNudgePayout,
               Wallet.walletReferenceOfferAmount,
               Wallet.walletReferenceDriverCancellationCharges,
               Wallet.walletReferenceTips,
               WalletSubscription.walletReferenceLatePaymentCredit
             ] =
    Bonus
  | ref `elem` [Wallet.walletReferenceAirportEntryFee, Wallet.walletReferenceAirportEntryFeeCharges, Wallet.walletReferenceParkingCharges, Wallet.walletReferenceGateDriverFee] = AirportFee
  | ref == Wallet.walletReferenceBaseRide = Ride
  | otherwise = OtherLine

-- | The plan fee a line paid: its driver fee.
data PlanFeeFacts = PlanFeeFacts
  { forDate :: Maybe Text,
    planName :: Maybe Text,
    isDaily :: Bool,
    fee :: HighPrecMoney,
    tax :: HighPrecMoney,
    paidByCoins :: HighPrecMoney
  }

-- | A withdrawal's payout.
data PayoutFacts = PayoutFacts
  { upiId :: Maybe Text,
    bankReference :: Maybe Text,
    amountSent :: Maybe HighPrecMoney,
    withdrawalFee :: Maybe HighPrecMoney
  }

-- | Another entry like the line's: same kind, direction and amount, close in time.
data DuplicateFacts = DuplicateFacts
  { ref :: Text,
    minutesApart :: Int,
    -- | Posted for the same thing (the same ride, the same fee) as the line.
    sameReference :: Bool
  }
  deriving stock (Eq, Show)

-- | What the duplicate check reads of a ledger entry.
data DuplicateCandidate = DuplicateCandidate
  { ref :: Text,
    referenceType :: Text,
    referenceId :: Text,
    amount :: HighPrecMoney,
    time :: UTCTime,
    isCredit :: Bool,
    -- | Not voided or reversed: money that really moved.
    counts :: Bool
  }

-- | The entries like the line within the city's window, in minutes. A line that was voided or
--   reversed has none: its money did not stay moved.
findDuplicates :: Int -> DuplicateCandidate -> [DuplicateCandidate] -> [DuplicateFacts]
findDuplicates windowMinutes line others
  | not line.counts = []
  | otherwise =
    [ DuplicateFacts {ref = o.ref, minutesApart = round (gap o / 60), sameReference = o.referenceId == line.referenceId}
      | o <- others,
        o.ref /= line.ref,
        o.counts,
        o.referenceType == line.referenceType,
        o.isCredit == line.isCredit,
        o.amount == line.amount,
        gap o <= fromIntegral (windowMinutes * 60)
    ]
  where
    gap o = abs (diffUTCTime o.time line.time)

-- | A request the driver sent to support about the line. Times come formatted in city time.
data RequestFacts = RequestFacts
  { stage :: WH.WalletHelpRequestStage,
    sentOn :: Text,
    -- | When the reply is due, while support has not replied and the city sets reply hours.
    replyBy :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Where a request is, from its issue report. Reopened counts as sent again.
requestStage :: IssueCommon.IssueStatus -> WH.WalletHelpRequestStage
requestStage = \case
  IssueCommon.OPEN -> WH.SENT
  IssueCommon.REOPENED -> WH.SENT
  IssueCommon.PENDING_INTERNAL -> WH.CHECKING
  IssueCommon.PENDING_EXTERNAL -> WH.CHECKING
  IssueCommon.IN_PROGRESS -> WH.CHECKING
  IssueCommon.RESOLVED -> WH.REPLIED
  IssueCommon.CLOSED -> WH.REPLIED
  IssueCommon.NOT_APPLICABLE -> WH.REPLIED

-- | Support has not replied yet: a new request for the line would be a second ticket.
isOpenStage :: WH.WalletHelpRequestStage -> Bool
isOpenStage = (/= WH.REPLIED)

-- | The driver's note as the ticket keeps it: trimmed, at most 500 characters, none when blank.
cleanNote :: Maybe Text -> Maybe Text
cleanNote mbNote = do
  note <- T.take 500 . T.strip . T.filter (/= '\NUL') <$> mbNote
  guard (not (T.null note))
  pure note

-- | What the ticket says, for the agent: the doubt, what the driver says is wrong, the line, how to
--   reply and the driver's note. Built here, so it is never empty.
data SupportFacts = SupportFacts
  { question :: WH.WalletHelpQuestion,
    problem :: DWHR.WalletHelpProblem,
    replyChannel :: DWHR.WalletHelpReplyChannel,
    note :: Maybe Text,
    line :: LineFacts
  }

supportDescription :: SupportFacts -> Text
supportDescription s =
  T.intercalate "\n" $
    [ "Wallet help request",
      "Doubt: " <> englishQuestion (questionKey s.question),
      "What is wrong: " <> problemText,
      "Line: " <> s.line.itemName <> ", " <> (if s.line.isCredit then "+" else "-") <> money s.line.currency s.line.amount <> ", " <> s.line.lineDate <> ", " <> show s.line.status,
      "Line reference: " <> s.line.lineRef,
      "Reply by: " <> replyText
    ]
      <> ["Balance after: " <> money s.line.currency b | Just b <- [s.line.balanceAfter]]
      <> ["Balance now: " <> money s.line.currency b | Just b <- [s.line.currentBalance]]
      <> ["Possible duplicates: " <> T.intercalate ", " (map (.ref) s.line.duplicates) | not (null s.line.duplicates)]
      <> ["Driver note: " <> n | Just n <- [s.note]]
  where
    problemText = case s.problem of
      DWHR.AMOUNT_WRONG -> "The amount is wrong"
      DWHR.DID_NOT_DO_THIS -> "I did not do this"
      DWHR.MONEY_NOT_COME -> "The money has not come"
      DWHR.SOMETHING_ELSE -> "Something else"
    replyText = case s.replyChannel of
      DWHR.CALL -> "Call the driver"
      DWHR.IN_APP -> "Message in the app"

-- | What the answers to one line are built from. Dates and times come formatted in city time.
data LineFacts = LineFacts
  { lineRef :: Text,
    kind :: LineKind,
    isCredit :: Bool,
    status :: DW.WalletLineStatus,
    amount :: HighPrecMoney,
    currency :: Currency,
    itemName :: Text,
    lineDate :: Text,
    balanceBefore :: Maybe HighPrecMoney,
    balanceAfter :: Maybe HighPrecMoney,
    currentBalance :: Maybe HighPrecMoney,
    minimumBalance :: Maybe HighPrecMoney,
    minimumEnforced :: Bool,
    rideIsOnline :: Maybe Bool,
    planFee :: Maybe PlanFeeFacts,
    payout :: Maybe PayoutFacts,
    -- | When the bank confirmed the payment.
    paidAt :: Maybe Text,
    -- | When AutoPay will take the money.
    scheduledAt :: Maybe Text,
    -- | A withdrawal still waiting after the city's delay limit.
    waitingTooLong :: Bool,
    failedRefundWorkingDays :: Maybe Int,
    -- | The entry that reversed this one, or the one this one reversed.
    reversalRef :: Maybe Text,
    -- | The city has a duplicate window, so "more than once" can be checked.
    duplicateCheck :: Bool,
    duplicates :: [DuplicateFacts],
    -- | The latest request the driver sent about the line.
    request :: Maybe RequestFacts
  }

-- | What the general answers are built from: the city's numbers, left out when unset.
data GeneralFacts = GeneralFacts
  { currency :: Currency,
    minimumBalance :: Maybe HighPrecMoney,
    autopayTrigger :: Maybe HighPrecMoney
  }

-- | A piece of an answer: its key and the values of its placeholders.
data HelpText = HelpText WalletHelpAnswerText [(Text, Text)]
  deriving stock (Eq, Show)

data DetailPlan = DetailPlan
  { label :: HelpText,
    amount :: Maybe HighPrecMoney,
    value :: Maybe Text,
    isTotal :: Bool
  }

data NextStepPlan = NextStepPlan
  { action :: WH.WalletHelpAction,
    text :: HelpText,
    amount :: Maybe HighPrecMoney
  }

data BalancePlan = BalancePlan
  { before :: HighPrecMoney,
    change :: WH.WalletHelpChange,
    amount :: HighPrecMoney,
    after :: HighPrecMoney,
    note :: Maybe HelpText
  }

data AnswerPlan = AnswerPlan
  { headline :: HelpText,
    body :: [HelpText],
    unsure :: Bool,
    unsureText :: Maybe HelpText,
    details :: [DetailPlan],
    nextStep :: Maybe NextStepPlan,
    balance :: Maybe BalancePlan,
    relatedTitle :: Maybe HelpText,
    relatedRefs :: [Text]
  }

--------------------------------------------------------------------------------
-- Questions
--------------------------------------------------------------------------------

-- | The doubts a line offers, the likeliest first; "not in the list" always last. "More than once"
--   is offered where the city has a duplicate window, first when a duplicate was found.
lineQuestions :: LineFacts -> [WH.WalletHelpQuestion]
lineQuestions f
  | f.isCredit =
    [WH.REQUEST_STATUS | isJust f.request]
      <> [WH.CREDITED_MORE_THAN_ONCE | creditTwice && found]
      <> [WH.WHEN_WILL_MONEY_COME | isPayIn && f.status == DW.WAITING]
      <> [WH.WHY_PAYMENT_FAILED | isPayIn && f.status == DW.PAYMENT_FAILED]
      <> [WH.MONEY_NOT_REACHED_UPI | f.kind == Withdrawal]
      <> [WH.CREDITED_WHY]
      <> [WH.PAYMENT_NOT_UPDATED | isPayIn]
      <> [WH.LESS_CREDIT_THAN_PAID | isPayIn && f.status == DW.DONE]
      <> [WH.REFUND_TO_WALLET | f.kind == Refund]
      <> [WH.CREDIT_DUES_NOT_REDUCED | f.kind `elem` [TopUp, AutoPay, Bonus] && f.status == DW.DONE]
      <> [WH.CREDITED_MORE_THAN_ONCE | creditTwice && not found]
      <> [WH.NOT_IN_LIST]
  | otherwise =
    [WH.REQUEST_STATUS | isJust f.request]
      <> [WH.DEDUCTED_MORE_THAN_ONCE | f.duplicateCheck && found]
      <> [WH.MONEY_NOT_REACHED_UPI | f.kind == Withdrawal]
      <> [WH.DEDUCTED_WHY]
      <> [WH.TOWARDS_SUBSCRIPTION_DUES | f.kind `elem` [PlanFee, OldDues, Penalty]]
      <> [WH.DEDUCTED_MORE_THAN_ONCE | f.duplicateCheck && not found]
      <> [WH.AMOUNT_DIFFERENT | f.kind == PlanFee]
      <> [WH.DEBITED_DUES_STILL_SHOWING | f.kind `elem` [PlanFee, OldDues]]
      <> [WH.DONT_RECOGNISE]
      <> [WH.BALANCE_NEGATIVE | f.kind == OldDues || maybe False (< 0) f.balanceAfter]
      <> [WH.REDUCED_AFTER_LAUNCH | f.kind == OldDues]
      <> [WH.NOT_IN_LIST]
  where
    isPayIn = f.kind `elem` [TopUp, AutoPay]
    found = not (null f.duplicates)
    creditTwice = f.duplicateCheck && isPayIn && f.status == DW.DONE

-- | The questions of "Know about wallet".
generalQuestions :: [WH.WalletHelpQuestion]
generalQuestions =
  [ WH.HOW_BALANCE_CALCULATED,
    WH.HOW_ADD_MONEY,
    WH.HOW_WITHDRAW,
    WH.HOW_DUES_ADJUSTED,
    WH.WALLET_PAYS_DUES,
    WH.BALANCE_INSUFFICIENT,
    WH.WHAT_IF_NEGATIVE,
    WH.HOW_CHECK_TRANSACTIONS,
    WH.PARTIAL_PAYMENT,
    WH.HOW_AUTOPAY_WORKS
  ]

isGeneralQuestion :: WH.WalletHelpQuestion -> Bool
isGeneralQuestion = (`elem` generalQuestions)

questionKey :: WH.WalletHelpQuestion -> WalletHelpQuestionText
questionKey = \case
  WH.DEDUCTED_WHY -> DeductedWhy
  WH.DEDUCTED_MORE_THAN_ONCE -> DeductedMoreThanOnce
  WH.DONT_RECOGNISE -> DontRecognise
  WH.DEBITED_DUES_STILL_SHOWING -> DebitedDuesStillShowing
  WH.AMOUNT_DIFFERENT -> AmountDifferent
  WH.TOWARDS_SUBSCRIPTION_DUES -> TowardsSubscriptionDues
  WH.BALANCE_NEGATIVE -> BalanceNegative
  WH.REDUCED_AFTER_LAUNCH -> ReducedAfterLaunch
  WH.CREDITED_WHY -> CreditedWhy
  WH.PAYMENT_NOT_UPDATED -> PaymentNotUpdated
  WH.LESS_CREDIT_THAN_PAID -> LessCreditThanPaid
  WH.REFUND_TO_WALLET -> RefundToWallet
  WH.CREDIT_DUES_NOT_REDUCED -> CreditDuesNotReduced
  WH.CREDITED_MORE_THAN_ONCE -> CreditedMoreThanOnce
  WH.MONEY_NOT_REACHED_UPI -> MoneyNotReachedUpi
  WH.WHEN_WILL_MONEY_COME -> WhenWillMoneyCome
  WH.WHY_PAYMENT_FAILED -> WhyPaymentFailed
  WH.REQUEST_STATUS -> RequestStatus
  WH.NOT_IN_LIST -> NotInList
  WH.HOW_BALANCE_CALCULATED -> HowBalanceCalculated
  WH.HOW_ADD_MONEY -> HowAddMoney
  WH.HOW_WITHDRAW -> HowWithdraw
  WH.HOW_DUES_ADJUSTED -> HowDuesAdjusted
  WH.WALLET_PAYS_DUES -> WalletPaysDues
  WH.BALANCE_INSUFFICIENT -> BalanceInsufficient
  WH.WHAT_IF_NEGATIVE -> WhatIfNegative
  WH.HOW_CHECK_TRANSACTIONS -> HowCheckTransactions
  WH.PARTIAL_PAYMENT -> PartialPayment
  WH.HOW_AUTOPAY_WORKS -> HowAutopayWorks

--------------------------------------------------------------------------------
-- Line answers
--------------------------------------------------------------------------------

-- | The answer to a doubt about one line. Every answer shows the line's balance strip when both
--   balances are known, and when the answer sets no step of its own and the balance now is below
--   the minimum (or zero), it offers to add the money missing.
answerForLine :: WH.WalletHelpQuestion -> LineFacts -> AnswerPlan
answerForLine question f = withLineDefaults f $ case question of
  WH.DEDUCTED_WHY -> reasonAnswer f
  WH.CREDITED_WHY -> reasonAnswer f
  WH.DONT_RECOGNISE ->
    (reasonAnswer f)
      { unsure = True,
        unsureText = Just (plain DontRecogniseUnsure),
        nextStep = Just (step WH.SEND_TO_SUPPORT NextSendToSupport)
      }
  WH.TOWARDS_SUBSCRIPTION_DUES ->
    let reason = reasonAnswer f
     in if f.kind `elem` [PlanFee, OldDues, Penalty]
          then answer (plain TowardsDuesYesHeadline) [reason.headline]
          else answer (plain TowardsDuesNoHeadline) [reason.headline]
  WH.AMOUNT_DIFFERENT -> amountAnswer f
  WH.DEBITED_DUES_STILL_SHOWING -> duesAnswer f
  WH.CREDIT_DUES_NOT_REDUCED -> duesAnswer f
  WH.BALANCE_NEGATIVE
    | f.kind == OldDues -> answer (plain NegativeFromOldDuesHeadline) [plain OldDuesBody, plain OldDuesClearedBody]
    | otherwise -> answer (plain NegativeHeadline) [HelpText NegativeBody [("balance", money f.currency after) | after <- maybeToList f.balanceAfter]]
  WH.REDUCED_AFTER_LAUNCH -> answer (plain OldDuesHeadline) [plain OldDuesBody, plain OldDuesClearedBody]
  WH.PAYMENT_NOT_UPDATED -> paymentAnswer f
  WH.WHEN_WILL_MONEY_COME -> paymentAnswer f
  WH.WHY_PAYMENT_FAILED -> paymentAnswer f
  WH.LESS_CREDIT_THAN_PAID -> lessCreditAnswer f
  WH.REFUND_TO_WALLET -> answer (plain RefundToWalletHeadline) (withdrawAboveMinimum f.currency f.minimumBalance)
  WH.MONEY_NOT_REACHED_UPI -> withdrawalAnswer f
  WH.NOT_IN_LIST -> notInListAnswer
  WH.DEDUCTED_MORE_THAN_ONCE -> duplicateAnswer f
  WH.CREDITED_MORE_THAN_ONCE -> duplicateAnswer f
  WH.REQUEST_STATUS -> requestAnswer f
  generalQuestion -> answerForGeneral generalQuestion (GeneralFacts f.currency f.minimumBalance Nothing)

-- | What the line was for.
reasonAnswer :: LineFacts -> AnswerPlan
reasonAnswer f
  | f.status == DW.MONEY_RETURNED = moneyReturnedAnswer f
  | otherwise = case f.kind of
    PlanFee -> answer planHeadline planBody
    OldDues -> answer (plain OldDuesHeadline) [plain OldDuesBody]
    Penalty -> answer (plain PenaltyHeadline) [plain PenaltyBody]
    TopUp -> paymentAnswer f
    AutoPay -> paymentAnswer f
    Withdrawal -> withdrawalAnswer f
    Refund -> answer (plain RefundHeadline) [nameHeadline]
    Bonus -> answer nameHeadline [plain BonusBody]
    AirportFee -> answer nameHeadline [plain AirportFeeBody]
    Ride -> answer nameHeadline [plain (if online then OnlineRideBody else CashRideBody) | online <- maybeToList f.rideIsOnline]
    OtherLine -> answer nameHeadline []
  where
    nameHeadline = HelpText (if f.isCredit then CreditHeadline else DebitHeadline) [("amount", money f.currency f.amount), ("name", f.itemName)]
    planHeadline = case f.planFee >>= (.forDate) of
      Just date -> HelpText PlanFeeHeadline [("date", date)]
      Nothing -> plain PlanFeeHeadlineNoDate
    planBody = case f.planFee of
      Just pf | pf.isDaily, Just name <- pf.planName -> [HelpText PlanFeeDailyBody [("planName", name), ("amount", money f.currency (pf.fee + pf.tax))]]
      _ -> [plain PlanFeeBody]

-- | A top-up or AutoPay recharge, by where its payment is.
paymentAnswer :: LineFacts -> AnswerPlan
paymentAnswer f = case f.status of
  DW.MONEY_RETURNED -> moneyReturnedAnswer f
  DW.PAYMENT_FAILED ->
    (answer (plain FailedHeadline) [maybe (plain FailedReturnBody) (\days -> HelpText FailedReturnDaysBody [("days", show days)]) f.failedRefundWorkingDays])
      { nextStep = Just (step WH.ADD_MONEY NextAddMoney)
      }
  status
    | status `elem` [DW.WAITING, DW.BEING_CHECKED] ->
      if f.kind == AutoPay
        then case f.scheduledAt of
          Just atTime -> answer (HelpText AutopayScheduledHeadline [("amount", amountText), ("time", atTime)]) [plain AutopayScheduledBody]
          Nothing -> answer (HelpText AutopayScheduledSoonHeadline [("amount", amountText)]) [plain AutopayScheduledBody]
        else (answer (plain WaitingHeadline) [plain WaitingBody, plain DoNotPayAgain]) {nextStep = Just (step WH.CHECK_AGAIN NextCheckAgain)}
  _
    | f.kind == AutoPay -> answer (HelpText AutopayDoneHeadline [("amount", amountText)]) [plain AutopayBody]
    | otherwise -> answer (HelpText TopUpDoneHeadline [("amount", amountText)]) [HelpText TopUpDoneBody [("date", f.lineDate)]]
  where
    amountText = money f.currency f.amount

-- | A withdrawal: done, on its way, slow, or returned.
withdrawalAnswer :: LineFacts -> AnswerPlan
withdrawalAnswer f = case f.status of
  DW.DONE
    | not f.isCredit ->
      (answer headline [HelpText WithdrawalSentBody [("amount", money f.currency sent), ("upiId", upi), ("date", f.lineDate)] | upi <- maybeToList (f.payout >>= (.upiId))])
        { details = payoutDetails
        }
  status
    | status `elem` [DW.WAITING, DW.BEING_CHECKED] && f.waitingTooLong ->
      (answer (plain TakingLongerHeadline) [plain TakingLongerBody])
        { unsure = True,
          unsureText = Just (plain UnsureSendToSupport),
          details = payoutDetails,
          nextStep = Just (step WH.SEND_TO_SUPPORT NextSendToSupport)
        }
    | status `elem` [DW.WAITING, DW.BEING_CHECKED] ->
      (answer (plain WithdrawalWaitingHeadline) [plain WithdrawalWaitingBody]) {details = payoutDetails, nextStep = Just (step WH.CHECK_AGAIN NextCheckAgain)}
  _ -> moneyReturnedAnswer f
  where
    headline = maybe (plain WithdrawalDoneNoTimeHeadline) (\atTime -> HelpText WithdrawalDoneHeadline [("time", atTime)]) f.paidAt
    sent = fromMaybe f.amount (f.payout >>= (.amountSent))
    payoutDetails = case f.payout of
      Nothing -> []
      Just p ->
        [DetailPlan (plain LabelUpiId) Nothing (Just upi) False | upi <- maybeToList p.upiId]
          <> [DetailPlan (plain LabelBankReference) Nothing (Just ref) False | ref <- maybeToList p.bankReference]
          <> [DetailPlan (plain LabelAmountSent) (Just a) Nothing False | a <- maybeToList p.amountSent]
          <> [DetailPlan (plain LabelWithdrawalFee) (Just fee) Nothing False | fee <- maybeToList p.withdrawalFee, fee > 0]
          <> [DetailPlan (plain LabelTakenFromWallet) (Just f.amount) Nothing True | not f.isCredit]

-- | Money taken or added more than once. A top-up paid twice was added twice, and that is sure; a
--   debit taken twice may be a mistake, so the answer offers support first, with both entries. The
--   same airport trip charged twice says plainly that it looks like a mistake.
duplicateAnswer :: LineFacts -> AnswerPlan
duplicateAnswer f
  | not f.duplicateCheck = notInListAnswer
  | null f.duplicates = answer (plain NoDuplicateHeadline) [plain (if f.kind == PlanFee then PlanFeeOncePerDay else NoDuplicateBody)]
  | f.isCredit =
    (answer (HelpText PaidTwiceHeadline [("count", countOf f.duplicates)]) [plain PaidTwiceBody])
      { relatedTitle = Just (plain RelatedBothEntries),
        relatedRefs = f.lineRef : map (.ref) f.duplicates
      }
  | f.kind == AirportFee,
    sameTrip@(_ : _) <- filter (.sameReference) f.duplicates =
    toSupport sameTrip (answer (plain DuplicateTripHeadline) [HelpText DuplicateTripBody [("count", countOf sameTrip), ("minutes", show (nearest sameTrip))], plain NoProofNeeded])
  | otherwise = toSupport f.duplicates (answer (HelpText DuplicateDebitHeadline [("count", countOf f.duplicates)]) [plain DuplicateDebitBody])
  where
    countOf dups = show (length dups + 1)
    nearest dups = foldr (min . (.minutesApart)) maxBound dups
    toSupport dups plan =
      plan
        { unsure = True,
          unsureText = Just (plain UnsureSendToSupport),
          relatedTitle = Just (plain RelatedBothEntries),
          relatedRefs = f.lineRef : map (.ref) dups,
          nextStep = Just (step WH.SEND_TO_SUPPORT NextSendToSupport)
        }

-- | A line that was reversed, or the reversal itself: the other entry is shown with it.
moneyReturnedAnswer :: LineFacts -> AnswerPlan
moneyReturnedAnswer f =
  (answer (plain MoneyReturnedHeadline) [plain MoneyReturnedBody | f.kind == Withdrawal])
    { relatedTitle = Just (plain (if f.isCredit then RelatedFirstEntry else RelatedWhatHappenedNext)) <* f.reversalRef,
      relatedRefs = maybeToList f.reversalRef,
      nextStep = Just (step WH.WITHDRAW NextWithdraw) <* guard (f.kind == Withdrawal)
    }

-- | Why a plan fee was not the amount the driver expected: its parts.
amountAnswer :: LineFacts -> AnswerPlan
amountAnswer f = case f.planFee of
  Nothing -> reasonAnswer f
  Just pf ->
    (answer (headlineFor pf) [plain AmountBreakdownBody])
      { details =
          [DetailPlan (plain LabelPlanFee) (Just pf.fee) Nothing False]
            <> [DetailPlan (plain LabelTax) (Just pf.tax) Nothing False | pf.tax > 0]
            <> [DetailPlan (plain LabelPaidByCoins) (Just (negate pf.paidByCoins)) Nothing False | pf.paidByCoins > 0]
            <> [DetailPlan (plain LabelTakenFromWallet) (Just f.amount) Nothing True]
      }
  where
    headlineFor pf
      | pf.paidByCoins > 0 = plain AmountWithCoinsHeadline
      | pf.tax > 0 = plain AmountWithTaxHeadline
      | otherwise = plain AmountFullFeeHeadline

-- | Dues still showing after money moved: the balance after the line against zero and the minimum.
duesAnswer :: LineFacts -> AnswerPlan
duesAnswer f = case f.balanceAfter of
  Nothing -> reasonAnswer f
  Just after
    | after < 0 -> answer (plain StillBelowZeroHeadline) [HelpText StillBelowZeroBody [("left", money f.currency (negate after))]]
    | otherwise ->
      answer
        (plain DuesClearedHeadline)
        ( HelpText DuesClearedBody [("balance", money f.currency after)] :
            [HelpText BelowMinimumBody [("minimum", money f.currency minBal)] | f.minimumEnforced, Just minBal <- [f.minimumBalance], after < minBal]
        )

-- | Less added than paid: a balance below zero took its part first.
lessCreditAnswer :: LineFacts -> AnswerPlan
lessCreditAnswer f = case (f.balanceBefore, f.balanceAfter) of
  (Just before, Just after)
    | before < 0 ->
      let cleared = min f.amount (negate before)
       in (answer (plain LessCreditHeadline) [HelpText LessCreditBody [("before", money f.currency before), ("cleared", money f.currency cleared)]])
            { details =
                [ DetailPlan (plain LabelPaid) (Just f.amount) Nothing False,
                  DetailPlan (plain LabelClearedMinus) (Just cleared) Nothing False,
                  DetailPlan (plain LabelAddedToWallet) (Just after) Nothing True
                ]
            }
    | otherwise -> answer (HelpText FullCreditHeadline [("amount", money f.currency f.amount)]) [HelpText FullCreditBody [("before", money f.currency before), ("after", money f.currency after)]]
  _ -> answer (HelpText FullCreditHeadline [("amount", money f.currency f.amount)]) []

notInListAnswer :: AnswerPlan
notInListAnswer =
  (answer (plain NotInListHeadline) [plain NotInListBody])
    { unsure = True,
      unsureText = Just (plain UnsureSendToSupport),
      nextStep = Just (step WH.SEND_TO_SUPPORT NextSendToSupport)
    }

-- | Where the driver's request about the line is.
requestAnswer :: LineFacts -> AnswerPlan
requestAnswer f = case f.request of
  Nothing -> notInListAnswer
  Just r ->
    let replyBy = [HelpText RequestReplyBy [("due", due)] | Just due <- [r.replyBy]]
        plan = case r.stage of
          WH.SENT -> answer (plain RequestSentHeadline) (HelpText RequestSentBody [("date", r.sentOn)] : replyBy)
          WH.CHECKING -> answer (plain RequestCheckingHeadline) (plain RequestCheckingBody : replyBy)
          WH.REPLIED -> answer (plain RequestRepliedHeadline) [plain RequestRepliedBody]
     in plan {nextStep = Just (step WH.SEE_REQUEST NextSeeRequest)}

-- | The balance strip and the default step of every line answer. While a request about the line is
--   open, "send to support" becomes "see my request": the line has a ticket already.
withLineDefaults :: LineFacts -> AnswerPlan -> AnswerPlan
withLineDefaults f plan =
  plan
    { balance = balanceStrip,
      nextStep = (toOpenRequest <$> plan.nextStep) <|> addMoneyStep
    }
  where
    toOpenRequest s
      | s.action == WH.SEND_TO_SUPPORT, maybe False (isOpenStage . (.stage)) f.request = step WH.SEE_REQUEST NextSeeRequest
      | otherwise = s
    balanceStrip = do
      before <- f.balanceBefore
      after <- f.balanceAfter
      let change = case f.status of
            DW.WAITING -> WH.WAITING
            DW.BEING_CHECKED -> WH.WAITING
            DW.PAYMENT_FAILED -> WH.FAILED
            _ -> if f.isCredit then WH.CAME_IN else WH.WENT_OUT
          note = do
            minBal <- f.minimumBalance
            guard (f.minimumEnforced && after < minBal)
            pure (HelpText BalanceBelowMinimumNote [("minimum", money f.currency minBal)])
      pure BalancePlan {before, change, amount = f.amount, after, note}
    addMoneyStep = do
      now <- f.currentBalance
      case f.minimumBalance of
        Just minBal
          | f.minimumEnforced && now < minBal ->
            Just (NextStepPlan WH.ADD_MONEY (HelpText NextAddForMinimum [("balance", money f.currency now), ("minimum", money f.currency minBal)]) (Just (minBal - now)))
        _
          | now < 0 ->
            Just (NextStepPlan WH.ADD_MONEY (HelpText NextAddForZero [("balance", money f.currency now), ("amount", money f.currency (negate now))]) (Just (negate now)))
          | otherwise -> Nothing

--------------------------------------------------------------------------------
-- General answers
--------------------------------------------------------------------------------

-- | The answer to a "Know about wallet" question. A line question asked without its line goes to
--   support.
answerForGeneral :: WH.WalletHelpQuestion -> GeneralFacts -> AnswerPlan
answerForGeneral question g = case question of
  WH.HOW_BALANCE_CALCULATED -> (answer (plain GeneralBalanceHeadline) [plain GeneralBalanceBody]) {nextStep = Just (step WH.OPEN_HISTORY NextOpenHistory)}
  WH.HOW_ADD_MONEY -> (answer (plain GeneralAddMoneyHeadline) [plain GeneralAddMoneyBody]) {nextStep = Just (step WH.ADD_MONEY NextAddMoney)}
  WH.HOW_WITHDRAW -> (answer (plain GeneralWithdrawHeadline) (plain GeneralWithdrawBody : withdrawAboveMinimum g.currency g.minimumBalance)) {nextStep = Just (step WH.WITHDRAW NextWithdraw)}
  WH.HOW_DUES_ADJUSTED -> answer (plain GeneralDuesHeadline) [plain GeneralDuesBody]
  WH.WALLET_PAYS_DUES -> answer (plain GeneralPaysDuesHeadline) [plain GeneralPaysDuesBody]
  WH.BALANCE_INSUFFICIENT ->
    (answer (maybe (plain GeneralInsufficientHeadline) (\minBal -> HelpText GeneralInsufficientMinimumHeadline [("minimum", money g.currency minBal)]) g.minimumBalance) [plain GeneralInsufficientBody])
      { nextStep = Just (step WH.ADD_MONEY NextAddMoney)
      }
  WH.WHAT_IF_NEGATIVE -> (answer (plain GeneralNegativeHeadline) [plain GeneralNegativeBody]) {nextStep = Just (step WH.ADD_MONEY NextAddMoney)}
  WH.HOW_CHECK_TRANSACTIONS -> (answer (plain GeneralHistoryHeadline) [plain GeneralHistoryBody]) {nextStep = Just (step WH.OPEN_HISTORY NextOpenHistory)}
  WH.PARTIAL_PAYMENT -> answer (plain GeneralPartialHeadline) [plain GeneralPartialBody]
  WH.HOW_AUTOPAY_WORKS ->
    answer
      (plain GeneralAutopayHeadline)
      ([HelpText GeneralAutopayTriggerBody [("trigger", money g.currency trigger)] | trigger <- maybeToList g.autopayTrigger] <> [plain GeneralAutopayBody])
  _ -> notInListAnswer

withdrawAboveMinimum :: Currency -> Maybe HighPrecMoney -> [HelpText]
withdrawAboveMinimum cur mbMinimum = [HelpText WithdrawAboveMinimum [("minimum", money cur minBal)] | minBal <- maybeToList mbMinimum]

--------------------------------------------------------------------------------
-- Building blocks
--------------------------------------------------------------------------------

answer :: HelpText -> [HelpText] -> AnswerPlan
answer headline body =
  AnswerPlan
    { headline,
      body,
      unsure = False,
      unsureText = Nothing,
      details = [],
      nextStep = Nothing,
      balance = Nothing,
      relatedTitle = Nothing,
      relatedRefs = []
    }

plain :: WalletHelpAnswerText -> HelpText
plain k = HelpText k []

step :: WH.WalletHelpAction -> WalletHelpAnswerText -> NextStepPlan
step action k = NextStepPlan action (plain k) Nothing

money :: Currency -> HighPrecMoney -> Text
money = moneyText

-- | "₹25", "₹12.50", "-₹45": whole amounts without decimals.
moneyText :: Currency -> HighPrecMoney -> Text
moneyText cur m =
  let cents = round (getHighPrecMoney m * 100) :: Integer
      (whole, part) = abs cents `divMod` 100
   in (if cents < 0 then "-" else "") <> symbol <> show whole <> (if part == 0 then "" else "." <> T.justifyRight 2 '0' (show part))
  where
    symbol = case cur of
      INR -> "₹"
      USD -> "$"
      EUR -> "€"
      JOD -> "JD "

-- | A piece of an answer in the driver's language, its placeholders filled.
renderHelpText :: (TranslationKey -> KeyText) -> HelpText -> TranslatedText
renderHelpText texts (HelpText k values) =
  textAsReceived $ foldl' (\t (name, v) -> T.replace (MessageBuilder.templateText name) v t) template values
  where
    template = translatedTextToText (translatedTextWithFallback (englishAnswer k) (texts (WalletHelp_Answer k)))

--------------------------------------------------------------------------------
-- English
--------------------------------------------------------------------------------

englishQuestion :: WalletHelpQuestionText -> Text
englishQuestion = \case
  DeductedWhy -> "Why was this amount deducted from my wallet?"
  DeductedMoreThanOnce -> "Why was money deducted more than once?"
  DontRecognise -> "I don't recognise this transaction. Why was it deducted?"
  DebitedDuesStillShowing -> "My wallet was debited, but my dues are still showing."
  AmountDifferent -> "Why was the deducted amount different from what I expected?"
  TowardsSubscriptionDues -> "Was this amount deducted towards my subscription dues?"
  BalanceNegative -> "Why is my wallet balance negative?"
  ReducedAfterLaunch -> "Why was my wallet balance reduced after the wallet launch?"
  CreditedWhy -> "Why was this amount credited to my wallet?"
  PaymentNotUpdated -> "My payment was successful, but the wallet balance wasn't updated."
  LessCreditThanPaid -> "Why did I receive less credit than the amount I paid?"
  RefundToWallet -> "Why was my refund credited to my wallet instead of my bank account?"
  CreditDuesNotReduced -> "I received a credit, but my outstanding dues haven't reduced."
  CreditedMoreThanOnce -> "Why was this amount credited more than once?"
  MoneyNotReachedUpi -> "The money has not reached my UPI account."
  WhenWillMoneyCome -> "When will this money come to my wallet?"
  WhyPaymentFailed -> "Why did this payment fail?"
  RequestStatus -> "What is happening with my request?"
  NotInList -> "My doubt is not in the list."
  HowBalanceCalculated -> "How is my wallet balance calculated?"
  HowAddMoney -> "How do I add money to my wallet?"
  HowWithdraw -> "How do I withdraw?"
  HowDuesAdjusted -> "How are my old dues adjusted?"
  WalletPaysDues -> "Is my plan fee paid from the wallet?"
  BalanceInsufficient -> "What happens if my wallet balance is insufficient?"
  WhatIfNegative -> "What if my balance is negative?"
  HowCheckTransactions -> "How do I check my past transactions?"
  PartialPayment -> "Can I pay part of my dues?"
  HowAutopayWorks -> "How does AutoPay work?"

englishAnswer :: WalletHelpAnswerText -> Text
englishAnswer = \case
  PlanFeeHeadline -> "This is your plan fee for {#date#}."
  PlanFeeHeadlineNoDate -> "This is your plan fee."
  PlanFeeDailyBody -> "Your {#planName#} plan costs {#amount#} a day. It is taken from your wallet once every day."
  PlanFeeBody -> "Your plan fee is taken from your wallet."
  OldDuesHeadline -> "These are your old plan dues."
  OldDuesBody -> "When the wallet started, the plan dues you had not paid yet were moved into it."
  OldDuesClearedBody -> "The money that comes into your wallet clears them first."
  PenaltyHeadline -> "This is a penalty."
  PenaltyBody -> "It was taken from your wallet when the penalty was decided."
  DebitHeadline -> "{#amount#} was taken for {#name#}."
  CreditHeadline -> "{#amount#} was added for {#name#}."
  CashRideBody -> "The rider paid you in cash, so this was settled from your wallet."
  OnlineRideBody -> "The rider paid online, so the money came to your wallet."
  AirportFeeBody -> "This is a charge for the airport trip."
  BonusBody -> "This is extra money given to you."
  TopUpDoneHeadline -> "This {#amount#} is in your wallet."
  TopUpDoneBody -> "You added it on {#date#}."
  WaitingHeadline -> "Your bank has not confirmed this payment yet."
  WaitingBody -> "When it does, the money will show in your wallet."
  DoNotPayAgain -> "Please do not pay again."
  FailedHeadline -> "Your bank did not finish this payment."
  FailedReturnDaysBody -> "If money left your bank account, the bank usually returns it within {#days#} working days."
  FailedReturnBody -> "If money left your bank account, the bank returns it."
  AutopayDoneHeadline -> "AutoPay added this {#amount#} to your wallet."
  AutopayBody -> "AutoPay adds money when your balance goes low."
  AutopayScheduledHeadline -> "AutoPay will add {#amount#} on {#time#}."
  AutopayScheduledSoonHeadline -> "AutoPay will add {#amount#} soon."
  AutopayScheduledBody -> "Keep enough money in your bank account for it."
  WithdrawalDoneHeadline -> "Your bank received it at {#time#}."
  WithdrawalDoneNoTimeHeadline -> "Your bank received it."
  WithdrawalSentBody -> "{#amount#} went to {#upiId#} on {#date#}."
  WithdrawalWaitingHeadline -> "Your withdrawal is on its way."
  WithdrawalWaitingBody -> "Your bank has not confirmed it yet. It will show here when it does."
  TakingLongerHeadline -> "This is taking longer than usual."
  TakingLongerBody -> "We cannot settle this here. A support agent should check it."
  MoneyReturnedHeadline -> "This money came back to your wallet."
  MoneyReturnedBody -> "The withdrawal did not go through, so the money was returned to your wallet."
  RefundHeadline -> "This is a refund."
  RefundToWalletHeadline -> "It was taken from your wallet, so it came back to your wallet."
  RefundToWalletBody -> "You can use it like any other money in your wallet."
  WithdrawAboveMinimum -> "Withdraw opens when your balance is above {#minimum#}."
  TowardsDuesYesHeadline -> "Yes. This went towards your plan dues."
  TowardsDuesYesBody -> "It is part of what you pay for your plan."
  TowardsDuesNoHeadline -> "No. This was not for your plan dues."
  StillBelowZeroHeadline -> "Your balance is still below zero."
  StillBelowZeroBody -> "{#left#} of your dues is still left to pay."
  DuesClearedHeadline -> "Your dues were cleared."
  DuesClearedBody -> "Your balance after this was {#balance#}."
  BelowMinimumBody -> "You need {#minimum#} or more to go online."
  AmountWithCoinsHeadline -> "You paid less because you had coins."
  AmountWithTaxHeadline -> "The amount includes tax."
  AmountFullFeeHeadline -> "This is the full plan fee."
  AmountBreakdownBody -> "Here is how the amount was made."
  NegativeFromOldDuesHeadline -> "Your old dues took the balance below zero."
  NegativeHeadline -> "This entry took your balance below zero."
  NegativeBody -> "Your balance after it was {#balance#}. Add money to bring it back above zero."
  LessCreditHeadline -> "Nothing was cut. Part of it cleared your minus balance."
  LessCreditBody -> "Your balance was {#before#} before this, so {#cleared#} went to clear it."
  FullCreditHeadline -> "The full {#amount#} was added."
  FullCreditBody -> "Your balance went from {#before#} to {#after#}."
  AlreadyInWalletHeadline -> "This money is already in your wallet."
  NotInListHeadline -> "Tell us what is wrong."
  NotInListBody -> "Send this entry to support. Its details are filled in for you."
  DontRecogniseUnsure -> "If you still don't recognise it, send it to support. We will check it for you."
  UnsureSendToSupport -> "A support agent should check this."
  BalanceBelowMinimumNote -> "Below {#minimum#}, so you could not go online."
  NextAddForMinimum -> "Your balance now is {#balance#}. You need {#minimum#} to go online."
  NextAddForZero -> "Your balance now is {#balance#}. Add {#amount#} to bring it to zero."
  NextCheckAgain -> "Check again in a few minutes."
  NextSendToSupport -> "Send this to support. An agent will check it."
  NextOpenHistory -> "Open your wallet history to see every entry."
  NextAddMoney -> "Add money to your wallet."
  NextWithdraw -> "Withdraw from your wallet."
  LabelPlanFee -> "Plan fee"
  LabelTax -> "Tax"
  LabelPaidByCoins -> "Paid by coins"
  LabelTakenFromWallet -> "Taken from wallet"
  LabelUpiId -> "UPI ID"
  LabelBankReference -> "UPI number"
  LabelAmountSent -> "Sent to UPI"
  LabelWithdrawalFee -> "Withdrawal fee"
  LabelPaid -> "You paid"
  LabelClearedMinus -> "Cleared minus balance"
  LabelAddedToWallet -> "Balance after"
  RelatedWhatHappenedNext -> "What happened next"
  RelatedFirstEntry -> "The first entry"
  RelatedBothEntries -> "Both entries"
  DuplicateTripHeadline -> "This looks like a mistake."
  DuplicateTripBody -> "The same airport trip was charged {#count#} times, {#minutes#} minutes apart. One trip should have one parking fee."
  NoProofNeeded -> "You do not need to prove anything. Send it to support and an agent will check it."
  DuplicateDebitHeadline -> "This amount was taken {#count#} times."
  DuplicateDebitBody -> "The entries are below. If you did not expect this, send it to support."
  PaidTwiceHeadline -> "You paid {#count#} times, so it was added {#count#} times."
  PaidTwiceBody -> "The extra money stays in your wallet. You can use it like any other money."
  NoDuplicateHeadline -> "We found this amount only once around this time."
  NoDuplicateBody -> "If you see another entry, it is for something else. Tap it to see what it was for."
  PlanFeeOncePerDay -> "Your plan fee is taken once a day, so there is one entry for each day."
  RequestSentHeadline -> "Your request has reached support."
  RequestSentBody -> "You sent it on {#date#}. An agent will look at it soon."
  RequestReplyBy -> "You will get a reply by {#due#}."
  RequestCheckingHeadline -> "An agent is checking your request."
  RequestCheckingBody -> "You do not need to do anything now. We will tell you when it is done."
  RequestRepliedHeadline -> "Support has replied to your request."
  RequestRepliedBody -> "Open your request to see the reply."
  NextSeeRequest -> "See your request."
  GeneralBalanceHeadline -> "Your balance is the money that came in minus the money that went out."
  GeneralBalanceBody -> "Online rides, top-ups and AutoPay add money. Plan fees, dues and withdrawals take money out."
  GeneralAddMoneyHeadline -> "Tap Add money in your wallet."
  GeneralAddMoneyBody -> "Pay by UPI. The money shows in your wallet when your bank confirms it."
  GeneralWithdrawHeadline -> "Tap Withdraw in your wallet."
  GeneralWithdrawBody -> "The money goes to your UPI ID."
  GeneralDuesHeadline -> "Your old dues were moved into the wallet."
  GeneralDuesBody -> "They are cleared from the money that comes into your wallet."
  GeneralPaysDuesHeadline -> "Yes. Your plan fee is taken from your wallet."
  GeneralPaysDuesBody -> "Keep money in your wallet so the fee can be paid on time."
  GeneralInsufficientHeadline -> "Your plan fee cannot be paid from the wallet."
  GeneralInsufficientMinimumHeadline -> "You cannot go online when your balance is below {#minimum#}."
  GeneralInsufficientBody -> "Add money to your wallet to go online again."
  GeneralNegativeHeadline -> "A balance below zero means you have dues to pay."
  GeneralNegativeBody -> "Add money to bring it above zero. The money that comes in clears the dues first."
  GeneralHistoryHeadline -> "Open your wallet history."
  GeneralHistoryBody -> "Each entry shows what it was for and when. Tap an entry to ask about it."
  GeneralPartialHeadline -> "Yes, you can add any amount."
  GeneralPartialBody -> "It clears your dues first. The rest stays in your wallet."
  GeneralAutopayHeadline -> "AutoPay adds money when your balance is low."
  GeneralAutopayTriggerBody -> "When your balance goes below {#trigger#}, AutoPay takes money from your bank account."
  GeneralAutopayBody -> "You get a message before the money is taken."
