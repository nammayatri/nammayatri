-- | The approval policy for support refunds, as pure functions of the city's 'SupportRefundConfig'
-- (Config Pilot). A submitted request keeps its band and approval steps, so a config change only
-- affects what is raised after it.
module SharedLogic.SupportRefund.Policy
  ( formCap,
    maxProofFiles,
    bandRuleFor,
    bandRange,
    reasonAllowedForMode,
    holdAppliesFor,
    exceedsPaidAmount,
    ticketRefundsEnabled,
    ticketIssued,
    isWholeRupees,
    isValidVpa,
    poolCapabilities,
    capRaise,
    capRead,
    capApproveTl,
    capApproveOps,
    capApproveFinance,
    capOpsManager,
    capPayoutRecord,
    capPiiRead,
    holdReleaseCapabilities,
    isLive,
    countsTowardsCumulative,
    supportRefundConfigErrors,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (nub)
import qualified Data.Text as T
import qualified Domain.Types.FRFSTicketBookingStatus as FRFSStatus
import Domain.Types.SupportRefund (SupportRefundBand (..), SupportRefundCostBearer (..), SupportRefundMode (..), SupportRefundPool (..), SupportRefundReason (..), SupportRefundStatus (..))
import Domain.Types.SupportRefundConfig (SupportRefundBandRule (..), SupportRefundConfig (..))
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney (..))

-- | Above this cumulative amount a refund is handled outside the tool.
formCap :: SupportRefundConfig -> HighPrecMoney
formCap cfg = foldl' max 0 (map (.upTo) cfg.bands)

maxProofFiles :: Int
maxProofFiles = 5

-- | The band of a cumulative amount: the first whose upper limit covers it; Nothing below 1 or
--   above the cap.
bandRuleFor :: SupportRefundConfig -> HighPrecMoney -> Maybe SupportRefundBandRule
bandRuleFor cfg c
  | c < 1 = Nothing
  | otherwise = find (\rule -> c <= rule.upTo) cfg.bands

-- | The whole-rupee cumulative amounts a band covers, for screens to show (B2: 301 to 1000).
bandRange :: SupportRefundConfig -> SupportRefundBand -> Maybe (HighPrecMoney, HighPrecMoney)
bandRange cfg b = do
  rule <- find ((== b) . (.band)) cfg.bands
  let below = takeWhile ((/= b) . (.band)) cfg.bands
  pure (maybe 1 ((+ 1) . (.upTo)) (listToMaybe (reverse below)), rule.upTo)

reasonAllowedForMode :: SupportRefundMode -> SupportRefundReason -> Bool
reasonAllowedForMode TICKET_REFUND r = r `elem` [TICKET_ISSUE, DUPLICATE_PAYMENT, TECH_ISSUE, OTHER]
reasonAllowedForMode RIDE_REFUND r = r /= TICKET_ISSUE

-- | A driver-caused refund above the city's threshold is held until the driver pays (or a TL releases it).
--   Exactly the threshold is paid straight away.
holdAppliesFor :: SupportRefundConfig -> SupportRefundCostBearer -> HighPrecMoney -> Bool
holdAppliesFor cfg costBearer amount = costBearer == DRIVER && amount > cfg.holdThreshold

-- | What the customer paid caps everything refunded on it. With no paid amount known, nothing can be refunded.
exceedsPaidAmount :: Maybe HighPrecMoney -> HighPrecMoney -> HighPrecMoney -> Bool
exceedsPaidAmount mbPaid alreadyRefunded amount = maybe True (\paid -> amount > paid - alreadyRefunded) mbPaid

-- | Off until automatic ticket refunds and support refunds count each other.
ticketRefundsEnabled :: Bool
ticketRefundsEnabled = False

-- | The booking got as far as a ticket, whatever happened to it after.
ticketIssued :: FRFSStatus.FRFSTicketBookingStatus -> Bool
ticketIssued = (`elem` [FRFSStatus.CONFIRMED, FRFSStatus.CANCEL_INITIATED, FRFSStatus.TECHNICAL_CANCEL_REJECTED, FRFSStatus.CANCELLED, FRFSStatus.COUNTER_CANCELLED])

-- | A UPI id as NPCI writes them, name\@handle. Only its shape: whether it exists is known when it is paid.
isValidVpa :: Text -> Bool
isValidVpa vpa = case T.splitOn "@" vpa of
  [name, psp] ->
    T.length name >= 2 && T.length vpa <= 255 && T.all (\c -> isAlphaNumAscii c || c == '.' || c == '-' || c == '_') name
      && T.length psp >= 2
      && isAsciiAlpha (T.head psp)
      && T.all isAlphaNumAscii psp
  _ -> False
  where
    isAsciiAlpha c = isAsciiLower c || isAsciiUpper c
    isAlphaNumAscii c = isAsciiAlpha c || isDigit c

isWholeRupees :: HighPrecMoney -> Bool
isWholeRupees (HighPrecMoney r) = r == fromInteger (round r)

capRaise, capRead, capApproveTl, capApproveOps, capApproveFinance, capOpsManager, capPayoutRecord, capPiiRead :: Text
capRaise = "city-operations.support_refund.raise"
capRead = "city-operations.support_refund.read"
capApproveTl = "city-operations.support_refund.approve_tl"
capApproveOps = "city-operations.support_refund.approve_ops"
capApproveFinance = "city-operations.support_refund.approve_finance"
capOpsManager = "city-operations.support_refund.ops_manager"
capPayoutRecord = "city-operations.support_refund.payout_record"
capPiiRead = "city-operations.support_refund.pii_read"

-- | Holding any one of these makes the caller a member of the pool.
poolCapabilities :: SupportRefundPool -> [Text]
poolCapabilities = \case
  TL -> [capApproveTl]
  CITY_OPS -> [capApproveOps, capOpsManager]
  OPS_OR_FINANCE -> [capApproveOps, capApproveFinance, capOpsManager]
  FINANCE_MANAGER -> [capApproveFinance]
  OPS_MANAGER -> [capOpsManager]

holdReleaseCapabilities :: [Text]
holdReleaseCapabilities = [capApproveTl, capApproveOps, capOpsManager]

-- | A refund that may still reach the customer; a subject has one per reason.
isLive :: SupportRefundStatus -> Bool
isLive = (`elem` [PENDING_APPROVAL, HELD, PAYOUT_PENDING])

-- | Support refunds that count towards a subject's cumulative band amount.
countsTowardsCumulative :: SupportRefundStatus -> Bool
countsTowardsCumulative status = status == PAID || isLive status

-- | The rules a city's config must keep, whatever its values: every band once, in order and with no
--   gaps, a human step on each, and two people (approvers, or the Ops manager raising and one
--   approver) on a band that goes above 1,000.
supportRefundConfigErrors :: SupportRefundConfig -> [Text]
supportRefundConfigErrors cfg =
  concat
    [ ["the bands must be B1, B2, B3 and B4, each once and in that order" | map (.band) cfg.bands /= [B1, B2, B3, B4]],
      ["each band must go higher than the one before it, from at least 1" | or (zipWith (>=) (0 : uppers) uppers)],
      ["a band limit must be a whole amount" | not (all isWholeRupees uppers)],
      ["no approver for " <> show rule.band | rule <- cfg.bands, null rule.steps],
      ["the same approver pool twice in " <> show rule.band | rule <- cfg.bands, length (nub rule.steps) /= length rule.steps],
      ["a single approver above 1000 for " <> show rule.band | rule <- cfg.bands, people rule < 2, rule.upTo > 1000],
      ["the highest band can't go above 10000" | formCap cfg > 10000],
      ["stepTimerHours must be from 1 to 72" | cfg.stepTimerHours < 1 || cfg.stepTimerHours > 72],
      ["holdThreshold can't be negative" | cfg.holdThreshold < 0],
      ["heldMaxDays must be positive" | cfg.heldMaxDays < 1]
    ]
  where
    uppers = map (.upTo) cfg.bands
    people rule = length rule.steps + (if rule.raisedByOpsManager then 1 else 0)
