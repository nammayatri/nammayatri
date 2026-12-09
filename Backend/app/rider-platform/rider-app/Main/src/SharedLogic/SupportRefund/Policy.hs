-- | The approval policy for support refunds (phase 1), as pure functions.
--
-- The values are the product note's defaults, fixed in code as policy "v1". Each request
-- stores the version it was submitted under. When ops get a settings page (phase 2), these
-- values move to a Config Pilot table and the version comes from the row.
module SharedLogic.SupportRefund.Policy
  ( policyVersion,
    formCap,
    stepTimerHours,
    heldMaxDays,
    maxProofFiles,
    bandFor,
    bandRange,
    stepsFor,
    proofRequiredFor,
    needsOpsManagerToRaise,
    reasonAllowedForMode,
    holdThreshold,
    holdAppliesFor,
    isWholeRupees,
    isValidVpa,
    isBlockedEmail,
    escalationTarget,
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
    openStatuses,
    countsTowardsCumulative,
    policyErrors,
  )
where

import qualified Data.Char as Char
import qualified Data.Text as T
import Domain.Types.SupportRefundRequest (SupportRefundBand (..), SupportRefundCostBearer (..), SupportRefundMode (..), SupportRefundPool (..), SupportRefundReason (..), SupportRefundStatus (..))
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney (..))

policyVersion :: Text
policyVersion = "v1"

-- | Above this cumulative amount a refund is handled outside the tool.
formCap :: HighPrecMoney
formCap = 10000

stepTimerHours :: Int
stepTimerHours = 72

-- | A refund held this long becomes an Ops/Finance task. It stays held.
heldMaxDays :: Int
heldMaxDays = 30

maxProofFiles :: Int
maxProofFiles = 5

-- | Band of a cumulative amount: the first band whose upper limit covers it; Nothing below ₹1 or
--   above the cap.
bandFor :: HighPrecMoney -> Maybe SupportRefundBand
bandFor c
  | c < 1 = Nothing
  | otherwise = find (\b -> c <= bandUpper b) allBands

allBands :: [SupportRefundBand]
allBands = [B1, B2, B3, B4]

-- | The highest cumulative amount a band covers.
bandUpper :: SupportRefundBand -> HighPrecMoney
bandUpper = \case
  B1 -> 300
  B2 -> 1000
  B3 -> 2500
  B4 -> formCap

-- | The whole-rupee cumulative amounts a band covers, for screens to show (B2: 301 to 1000).
bandRange :: SupportRefundBand -> (HighPrecMoney, HighPrecMoney)
bandRange b = (maybe 1 ((+ 1) . bandUpper) (listToMaybe (reverse (takeWhile (/= b) allBands))), bandUpper b)

-- | Approver pools, in order. B4 is raised by the Ops manager, so it has one step.
stepsFor :: SupportRefundBand -> [SupportRefundPool]
stepsFor = \case
  B1 -> [TL]
  B2 -> [TL]
  B3 -> [TL, OPS_OR_FINANCE]
  B4 -> [FINANCE_MANAGER]

proofRequiredFor :: SupportRefundBand -> Bool
proofRequiredFor = (/= B1)

needsOpsManagerToRaise :: SupportRefundBand -> Bool
needsOpsManagerToRaise = (== B4)

reasonAllowedForMode :: SupportRefundMode -> SupportRefundReason -> Bool
reasonAllowedForMode TICKET_REFUND r = r `elem` [TICKET_ISSUE, DUPLICATE_PAYMENT, TECH_ISSUE, OTHER]
reasonAllowedForMode RIDE_REFUND r = r /= TICKET_ISSUE

-- | A driver-caused refund above this is held until the driver pays (or a TL releases it).
--   Exactly the threshold is paid straight away.
holdThreshold :: SupportRefundReason -> HighPrecMoney
holdThreshold _ = 300

holdAppliesFor :: SupportRefundReason -> SupportRefundCostBearer -> HighPrecMoney -> Bool
holdAppliesFor reason costBearer amount = costBearer == DRIVER && amount > holdThreshold reason

isWholeRupees :: HighPrecMoney -> Bool
isWholeRupees (HighPrecMoney r) = r == fromInteger (round r)

-- | name@bank: 2-256 of [A-Za-z0-9._-], then 2-64 letters.
isValidVpa :: Text -> Bool
isValidVpa vpa = case T.splitOn "@" (T.strip vpa) of
  [name, bank] ->
    T.length name >= 2 && T.length name <= 256 && T.all (\c -> Char.isAsciiUpper c || Char.isAsciiLower c || Char.isDigit c || c `elem` ("._-" :: String)) name
      && T.length bank >= 2
      && T.length bank <= 64
      && T.all (\c -> Char.isAsciiUpper c || Char.isAsciiLower c) bank
  _ -> False

-- | Not an address (needs one '@' and a domain of two or more non-empty labels, so "ravi@." and
--   "ravi@gmail" are refused), a placeholder, or a company address.
isBlockedEmail :: Text -> Bool
isBlockedEmail email = case T.splitOn "@" (T.toLower $ T.strip email) of
  [localPart, domain] ->
    T.null localPart
      || length labels < 2
      || any T.null labels
      || domain `elem` blockedDomains
      || any (\company -> ("." <> company) `T.isSuffixOf` domain) companyDomains
      || localPart `elem` placeholderLocals
    where
      labels = T.splitOn "." domain
  _ -> True
  where
    companyDomains = ["nammayatri.in", "juspay.in", "moving.tech"]
    blockedDomains = companyDomains <> ["example.com", "test.com", "email.com", "mailinator.com"]
    placeholderLocals = ["test", "na", "none", "noemail", "no-email", "dummy", "abc", "xyz", "null"]

-- | Who gets a step when its deadline passes: a TL step goes to city Ops, every other step to
--   the Ops manager.
escalationTarget :: SupportRefundPool -> SupportRefundPool
escalationTarget = \case
  TL -> CITY_OPS
  _ -> OPS_MANAGER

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

-- | Statuses the one-open-request-per-subject-and-reason rule covers (also the DB index).
openStatuses :: [SupportRefundStatus]
openStatuses = [PENDING_APPROVAL, HELD, PAYOUT_PENDING]

-- | Support refunds that count towards a subject's cumulative band amount.
countsTowardsCumulative :: SupportRefundStatus -> Bool
countsTowardsCumulative s = s `elem` (PAID : openStatuses)

-- | The rules the policy must keep, whatever its values: bands with no gaps or overlaps up to
--   the cap, at most ₹1,000 on a single approver, two people (approvers, or the Ops manager
--   raising and one approver) above ₹2,500, and a human step on every band.
policyErrors :: [Text]
policyErrors =
  concat
    [ ["no band at " <> show a | a <- rupees, isNothing (bandFor (fromIntegral a))],
      ["bands out of order at " <> show a | a <- rupees, a < 10000, rank (bandFor (fromIntegral (a + 1))) < rank (bandFor (fromIntegral a))],
      ["no approver for " <> show b | b <- allBands, null (stepsFor b)],
      ["single approver above 1000 for " <> show b | b <- allBands, length (stepsFor b) == 1, not (needsOpsManagerToRaise b), bandUpper b > 1000],
      ["fewer than two people above 2500 for " <> show b | b <- allBands, bandUpper b > 2500, length (stepsFor b) + (if needsOpsManagerToRaise b then 1 else 0) < 2],
      ["form cap above 10000" | formCap > 10000],
      ["step timer above 72 hours" | stepTimerHours > 72]
    ]
  where
    rupees = [1 .. 10000 :: Int]
    rank :: Maybe SupportRefundBand -> Int
    rank = maybe 0 (\b -> 1 + length (takeWhile (/= b) allBands))
