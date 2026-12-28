-- | Support refund requests and their events as the dashboard API returns them.
module SharedLogic.SupportRefund.View
  ( toItem,
    statusRes,
    submitRes,
    buildPrefill,
    stepsOf,
    toEventItem,
    bandRangeOf,
  )
where

import qualified API.Types.RiderPlatform.Management.SupportRefund as API
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RefundRequest as Fields
import Domain.Types.SupportRefund (SupportRefundStatus (..))
import qualified Domain.Types.SupportRefund as DSR
import Domain.Types.SupportRefundConfig (SupportRefundConfig)
import qualified Domain.Types.SupportRefundConfig as Fields
import qualified Domain.Types.SupportRefundEvent as DEvent
import Domain.Types.TranslationKey (textAsReceived)
import Environment
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Text as KText
import SharedLogic.SupportRefund.Core (currentRound, isDecision)
import qualified SharedLogic.SupportRefund.Policy as Policy
import SharedLogic.SupportRefund.Subject (Subject (..))
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SupportRefund as QSR
import Tools.Error

statusRes :: DSR.SupportRefund -> API.StatusRes
statusRes req = API.StatusRes {requestId = req.id.getId, status = req.status}

-- | A submitted request and its approver pools in order.
submitRes :: MonadFlow m => SupportRefundConfig -> DSR.SupportRefund -> m API.SubmitRes
submitRes cfg req = do
  band <- req.details.band & fromMaybeM (InternalError $ "Support refund " <> req.id.getId <> ": submitted without a band")
  bandRange <- bandRangeOf cfg band & fromMaybeM (InternalError $ "Support refund config has no band " <> show band)
  cumulative <- req.details.cumulativeAtSubmit & fromMaybeM (InternalError $ "Support refund " <> req.id.getId <> ": submitted without a cumulative amount")
  pure
    API.SubmitRes
      { requestId = req.id.getId,
        status = req.status,
        band,
        bandRange,
        cumulativeAmount = cumulative,
        currency = req.currency,
        steps = req.details.approvalSteps,
        stepTimerHours = cfg.stepTimerHours,
        holdApplies = req.details.holdApplies
      }

toItem :: SupportRefundConfig -> UTCTime -> DSR.SupportRefund -> API.SupportRefundItem
toItem cfg now req =
  API.SupportRefundItem
    { id = req.id.getId,
      mode = DSR.modeOf req,
      subjectId = req.subjectId,
      reason = req.reason,
      amount = req.amount,
      currency = req.currency,
      status = req.status,
      band = req.details.band,
      approvers = req.details.approvalSteps,
      costBearer = req.details.costBearer,
      raisedByName = req.details.raisedByName,
      xyneTicketId = req.details.xyneTicketId,
      activePool = req.currentPool,
      activeDeadline = req.currentDeadline,
      heldPastMax = req.status == HELD && maybe False (\heldAt -> diffUTCTime now heldAt >= fromIntegral (cfg.heldMaxDays * 86400)) req.details.heldAt,
      createdAt = req.createdAt,
      updatedAt = req.updatedAt
    }

buildPrefill :: SupportRefundConfig -> Subject -> Flow API.PrefillRes
buildPrefill cfg subject = do
  person :: Maybe DP.Person <- QPerson.findById subject.customerId
  phone <- maybe (pure Nothing) (mapM decrypt . (.mobileNumber)) person
  existing <- QSR.findAllBySubjectId subject.subjectId
  -- Money that has gone back to the customer; open requests are listed on their own.
  let open = filter (\r -> Policy.isLive r.status) existing
      supportRefunded = sum [r.amount | r <- existing, r.status == PAID]
  now <- getCurrentTime
  pure
    API.PrefillRes
      { mode = subject.mode,
        subjectId = subject.subjectId,
        rideId = (.getId) <$> subject.rideId,
        bookingId = subject.bookingId,
        customerId = subject.customerId.getId,
        customerPhoneMasked = KText.maskText <$> phone,
        estimatedFare = subject.estimatedFare,
        actualFare = subject.actualFare,
        amountCollected = subject.amountCollected,
        currency = subject.currency,
        alreadyRefunded = subject.gatewayRefunded + supportRefunded,
        openRequests = toItem cfg now <$> open
      }

-- | The request's approval steps of the latest round, in order: APPROVED or REJECTED, PENDING
--   (waiting now), WAITING (a later step) or CANCELLED.
stepsOf :: DSR.SupportRefund -> [DEvent.SupportRefundEvent] -> [API.SupportRefundStepItem]
stepsOf req events = zipWith stepRow [1 ..] req.details.approvalSteps
  where
    latestApproval = currentRound events
    open = req.status == PENDING_APPROVAL
    stepRow stepNo pool =
      let ofStep = filter ((== Just stepNo) . (.stepNo)) latestApproval
       in case find isDecision (reverse ofStep) of
            Just d ->
              item (if d.eventType == DEvent.REJECTED then API.REJECTED else API.APPROVED) d.deadline d.actorName (Just d.createdAt) d.decisionReason
            Nothing
              | open && req.details.currentStepNo == Just stepNo -> item API.PENDING req.currentDeadline Nothing Nothing Nothing
              | open -> item API.WAITING Nothing Nothing Nothing Nothing
              | otherwise -> item API.CANCELLED (find ((== DEvent.CANCELLED) . (.eventType)) ofStep >>= (.deadline)) Nothing Nothing Nothing
      where
        item status deadline decidedByName decidedAt decisionReason =
          API.SupportRefundStepItem {stepNo, pool, status, deadline, decidedByName, decidedAt, decisionReason = textAsReceived <$> decisionReason}

bandRangeOf :: SupportRefundConfig -> DSR.SupportRefundBand -> Maybe API.SupportRefundBandRange
bandRangeOf cfg b = (\(lo, hi) -> API.SupportRefundBandRange {band = b, minAmount = lo, maxAmount = hi}) <$> Policy.bandRange cfg b

toEventItem :: DEvent.SupportRefundEvent -> API.SupportRefundEventItem
toEventItem e =
  API.SupportRefundEventItem
    { eventType = e.eventType,
      actorName = e.actorName,
      stepNo = e.stepNo,
      pool = e.pool,
      band = e.band,
      cumulativeAmount = e.cumulativeAmount,
      holdOn = e.holdOn,
      utr = e.utr,
      linkedRequestId = (.getId) <$> e.linkedRequestId,
      reason = textAsReceived <$> e.decisionReason,
      createdAt = e.createdAt
    }
