-- | Checking a support refund form against the policy and the subject's other refunds.
module SharedLogic.SupportRefund.Evaluate
  ( Evaluation (..),
    evaluate,
    costBearerFor,
    payoutVpaFor,
  )
where

import qualified API.Types.RiderPlatform.Management.SupportRefund as API
import qualified Domain.Types.RefundRequest as DRR
import Domain.Types.SupportRefund (SupportRefundCostBearer (..), SupportRefundMode (..), SupportRefundStatus (..))
import qualified Domain.Types.SupportRefund as Fields
import Domain.Types.SupportRefundConfig (SupportRefundBandRule (..), SupportRefundConfig)
import Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.SupportRefund.Policy as Policy
import SharedLogic.SupportRefund.Subject (Subject (..))
import qualified Storage.Queries.SupportRefund as QSR
import Utils.Common.Text (nonBlank)

data Evaluation = Evaluation
  { rule :: Maybe SupportRefundBandRule,
    cumulative :: HighPrecMoney,
    holdApplies :: Bool,
    checks :: [API.SupportRefundCheck],
    paidSameReason :: Bool
  }

-- | Everything about a form that doesn't depend on uploaded proof or the submit note. The request
--   being edited or submitted from a draft (@mbSelf@) is left out of the subject's totals.
evaluate :: SupportRefundConfig -> (Text -> Bool) -> Subject -> Maybe (Id DRR.RefundRequest) -> API.RefundForm -> Flow Evaluation
evaluate cfg hasCap subject mbSelf form = do
  others <- filter (\r -> Just r.id /= mbSelf) <$> QSR.findAllBySubjectId subject.subjectId
  let supportRefunded = sum [r.amount | r <- others, Policy.countsTowardsCumulative r.status]
      alreadyRefunded = subject.gatewayRefunded + supportRefunded
      cumulative = alreadyRefunded + form.amount
      rule = Policy.bandRuleFor cfg cumulative
      costBearer = costBearerFor form
      duplicateOpen = any (\r -> r.reason == form.reason && Policy.isLive r.status) others
      paidSameReason = any (\r -> r.reason == form.reason && r.status == PAID) others
      exceedsPaid = Policy.exceedsPaidAmount subject.amountCollected alreadyRefunded form.amount
      checks =
        concat
          [ [API.NOT_WHOLE_RUPEES | form.amount < 1 || not (Policy.isWholeRupees form.amount)],
            [API.OVER_CAP | cumulative > Policy.formCap cfg],
            [API.NEEDS_OPS_MANAGER | maybe False (.raisedByOpsManager) rule, not (hasCap Policy.capOpsManager)],
            [API.REASON_NOT_ALLOWED_FOR_MODE | not (Policy.reasonAllowedForMode form.mode form.reason)],
            [API.DUPLICATE_OPEN | duplicateOpen],
            [API.CUSTOMER_REQUEST_OPEN | subject.customerRequestOpen],
            [API.TICKET_AMOUNT_EXCEEDED | form.mode == TICKET_REFUND, exceedsPaid],
            [API.RIDE_FARE_EXCEEDED | form.mode == RIDE_REFUND, exceedsPaid],
            [API.TICKET_OR_REASON_REQUIRED | isNothing (nonBlank form.xyneTicketId), isNothing (nonBlank form.noTicketReason)],
            [API.SOURCE_REQUIRED | isNothing form.source],
            [API.ISSUE_TYPE_REQUIRED | isNothing (nonBlank form.issueType)],
            [API.COST_BEARER_REQUIRED | isNothing costBearer]
          ]
  pure
    Evaluation
      { rule,
        cumulative,
        holdApplies = maybe False (\bearer -> Policy.holdAppliesFor cfg bearer form.amount) costBearer,
        checks,
        paidSameReason
      }

-- | A ticket refund is always the company's cost; for a ride the agent picks, with no default.
costBearerFor :: API.RefundForm -> Maybe SupportRefundCostBearer
costBearerFor form
  | form.mode == TICKET_REFUND = Just COMPANY
  | otherwise = form.costBearer

-- | The UPI id a form leaves on a request: the one it gives, none when it is blank, and the saved one
--   when it is left out (a screen only has that one masked).
payoutVpaFor :: API.RefundForm -> Maybe Text -> Maybe Text
payoutVpaFor form saved = maybe saved (nonBlank . Just) form.payoutVpa
