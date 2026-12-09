-- | State changes of a support refund shared by the dashboard handlers and the scheduler jobs:
-- the per-request lock, the event log, and opening and escalating approval steps.
--
-- The request holds only the step waiting now (current_step_no, current_pool, current_deadline).
-- Every decision on a step (approved, rejected, escalated) is an event carrying the step's number,
-- pool and deadline, so the steps' history is read back from the events.
--
-- The request and its events are separate writes with no transaction joining them, so a decision
-- writes its event first and moves the request after: a failure in between leaves the request
-- where it was with the decision on record, and the retry moves it on without logging it twice.
-- The rules on who may act read the events, so they never miss a decision the request shows.
module SharedLogic.SupportRefund.Core
  ( SupportRefundFlow,
    StepRef (..),
    withRequestLock,
    logEvent,
    logStepEvent,
    openStep,
    clearStep,
    currentStepOf,
    escalateStep,
    currentRound,
    sortedEvents,
    recordedDecision,
    applyRecordedDecision,
    outcomeOnFinalApproval,
    logOutcome,
    holdDetail,
    recordedHold,
  )
where

import Data.List (sortOn)
import qualified Domain.Types.SupportRefundEvent as DEvent
import Domain.Types.SupportRefundRequest (SupportRefundPool)
import qualified Domain.Types.SupportRefundRequest as DSR
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobByTime)
import SharedLogic.JobScheduler
import qualified SharedLogic.SupportRefund.Policy as Policy
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.SupportRefundEvent as QEvent
import qualified Storage.Queries.SupportRefundRequest as QSR
import Tools.Error

type SupportRefundFlow m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    JobCreator r m
  )

-- | An approval step as an event records it.
data StepRef = StepRef
  { stepNo :: Int,
    pool :: SupportRefundPool,
    escalatedFromPool :: Maybe SupportRefundPool,
    deadline :: Maybe UTCTime
  }

-- | Every state change of a request runs under this lock and re-reads the request inside it,
--   so two approvers (or an approver and a job) can't both act on the same state.
withRequestLock :: (MonadFlow m, CacheFlow m r) => Id DSR.SupportRefundRequest -> m a -> m a
withRequestLock requestId action =
  Redis.whenWithLockRedisAndReturnValue ("SupportRefund:Lock:" <> requestId.getId) 60 action
    >>= either (\() -> throwError SupportRefundInProgress) pure

logEvent ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  DSR.SupportRefundRequest ->
  DEvent.SupportRefundEventType ->
  Maybe (Text, Text) -> -- actor id and name; Nothing for the system
  Maybe Text ->
  m ()
logEvent req eventType mbActor = logStepEvent req eventType mbActor Nothing Nothing

-- | An event with the step it is about and the reason given for a decision.
logStepEvent ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  DSR.SupportRefundRequest ->
  DEvent.SupportRefundEventType ->
  Maybe (Text, Text) ->
  Maybe StepRef ->
  Maybe Text -> -- decision reason
  Maybe Text -> -- details
  m ()
logStepEvent req eventType mbActor mbStep decisionReason details = do
  eventId <- generateGUID
  now <- getCurrentTime
  QEvent.create
    DEvent.SupportRefundEvent
      { id = eventId,
        requestId = req.id,
        eventType,
        actorId = fst <$> mbActor,
        actorName = snd <$> mbActor,
        stepNo = (.stepNo) <$> mbStep,
        pool = (.pool) <$> mbStep,
        escalatedFromPool = mbStep >>= (.escalatedFromPool),
        deadline = mbStep >>= (.deadline),
        decisionReason,
        details,
        merchantId = req.merchantId,
        merchantOperatingCityId = req.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

-- | The request with the given step waiting now, its deadline set and an escalation job scheduled
--   at the deadline. The caller writes the request.
openStep :: SupportRefundFlow m r => DSR.SupportRefundRequest -> Int -> SupportRefundPool -> m DSR.SupportRefundRequest
openStep req stepNo pool = do
  now <- getCurrentTime
  let deadline = addUTCTime (fromIntegral $ Policy.stepTimerHours * 3600) now
  createJobByTime @_ @'SupportRefundStepEscalation (Just req.merchantId) (Just req.merchantOperatingCityId) deadline $
    SupportRefundStepEscalationJobData {requestId = req.id, stepNo, pool}
  pure req {DSR.currentStepNo = Just stepNo, DSR.currentPool = Just pool, DSR.currentDeadline = Just deadline, DSR.updatedAt = now}

-- | No approval is pending any more (approved to the end, rejected or cancelled).
clearStep :: DSR.SupportRefundRequest -> DSR.SupportRefundRequest
clearStep req = req {DSR.currentStepNo = Nothing, DSR.currentPool = Nothing, DSR.currentDeadline = Nothing}

-- | The step waiting now, if any.
currentStepOf :: DSR.SupportRefundRequest -> Maybe StepRef
currentStepOf req = do
  stepNo <- req.currentStepNo
  pool <- req.currentPool
  pure StepRef {stepNo, pool, escalatedFromPool = Nothing, deadline = req.currentDeadline}

-- | The deadline passed with the step still waiting: the same step moves to the next pool (a TL
--   step goes to city Ops, any other step to the Ops manager) with a fresh deadline. An Ops
--   manager step has nobody above it: it stays as it is and is logged for Ops.
--
--   The ESCALATED event is written first (see the module note). If the request write then
--   fails, the job's retry finds the event of this escalation and only moves the request.
escalateStep :: SupportRefundFlow m r => DSR.SupportRefundRequest -> StepRef -> m ()
escalateStep req step = do
  let target = Policy.escalationTarget step.pool
  if target == step.pool
    then logError $ "Support refund " <> req.id.getId <> ": step " <> show step.stepNo <> " is past its deadline with the Ops manager pool, nobody to escalate to"
    else do
      events <- currentRound . sortedEvents <$> QEvent.findAllByRequestId req.id
      let alreadyLogged = any (\e -> e.eventType == DEvent.ESCALATED && e.stepNo == Just step.stepNo && e.escalatedFromPool == Just step.pool) events
      unless alreadyLogged $
        logStepEvent
          req
          DEvent.ESCALATED
          Nothing
          (Just step {pool = target, escalatedFromPool = Just step.pool})
          Nothing
          (Just $ "Step " <> show step.stepNo <> ": " <> show step.pool <> " -> " <> show target)
      escalated <- openStep req step.stepNo target
      QSR.updateByPrimaryKey escalated

-- | A decision on the step waiting now that is on record but not applied: the event was written
--   and the request write after it failed. Applying a decision always moves the request off the
--   step and pool it was made on (to the next step, or closed), and an escalation moves the pool,
--   so an event on the request's current step and pool can only be one not applied yet.
recordedDecision :: DSR.SupportRefundRequest -> [DEvent.SupportRefundEvent] -> Maybe DEvent.SupportRefundEvent
recordedDecision req events
  | req.status /= DSR.PENDING_APPROVAL = Nothing
  | otherwise = do
    step <- currentStepOf req
    find (\e -> e.eventType `elem` [DEvent.STEP_APPROVED, DEvent.REJECTED] && e.stepNo == Just step.stepNo && e.pool == Just step.pool) (currentRound (sortedEvents events))

-- | What a HOLD_OVERRIDDEN event says the hold became.
holdDetail :: Bool -> Text
holdDetail hold = if hold then "Hold on" else "Hold off"

-- | The hold as the latest override of this approval round set it, if any was made.
recordedHold :: [DEvent.SupportRefundEvent] -> Maybe Bool
recordedHold events =
  listToMaybe
    [ e.details == Just (holdDetail True)
      | e <- reverse (currentRound (sortedEvents events)),
        e.eventType == DEvent.HOLD_OVERRIDDEN
    ]

-- | Moves the request as a decision already on record says (see 'recordedDecision'), with the
--   hold an approval recorded. Returns the request as written; a PAYOUT_PENDING one still needs
--   its ledger entry, which the caller posts (or Mark paid / Mark failed does).
applyRecordedDecision :: SupportRefundFlow m r => DSR.SupportRefundRequest -> [DEvent.SupportRefundEvent] -> DEvent.SupportRefundEvent -> m DSR.SupportRefundRequest
applyRecordedDecision req events decision = do
  now <- getCurrentTime
  step <- currentStepOf req & fromMaybeM (SupportRefundWrongStatus "without a pending approval step")
  final <-
    if decision.eventType == DEvent.REJECTED
      then pure $ clearStep req {DSR.status = DSR.REJECTED, DSR.updatedAt = now}
      else do
        band <- req.band & fromMaybeM (InternalError $ "Support refund " <> req.id.getId <> ": awaiting approval without a band")
        let req' = req {DSR.holdApplies = fromMaybe req.holdApplies (recordedHold events)}
        case listToMaybe (drop step.stepNo (Policy.stepsFor band)) of
          Just pool -> openStep req' (step.stepNo + 1) pool
          Nothing -> pure $ outcomeOnFinalApproval (clearStep req') now
  QSR.updateByPrimaryKey final
  when (final.status `elem` [DSR.HELD, DSR.PAYOUT_PENDING]) $ logOutcome final
  pure final

-- | What the last approval leads to: HELD, or PAYOUT_PENDING (its ledger entry is posted once
--   the request is written).
outcomeOnFinalApproval :: DSR.SupportRefundRequest -> UTCTime -> DSR.SupportRefundRequest
outcomeOnFinalApproval req now
  | req.holdApplies = req {DSR.status = DSR.HELD, DSR.heldAt = Just now, DSR.updatedAt = now}
  | otherwise = req {DSR.status = DSR.PAYOUT_PENDING, DSR.updatedAt = now}

logOutcome :: SupportRefundFlow m r => DSR.SupportRefundRequest -> m ()
logOutcome req = case req.status of
  DSR.HELD -> logEvent req DEvent.HELD Nothing (Just $ "Driver-caused above " <> show (Policy.holdThreshold req.reason))
  _ -> logEvent req DEvent.PAYOUT_PENDING Nothing Nothing

-- | A request's events, oldest first.
sortedEvents :: [DEvent.SupportRefundEvent] -> [DEvent.SupportRefundEvent]
sortedEvents = sortOn (.createdAt)

-- | The events of the latest approval round (oldest first in, oldest first out). An edit starts
--   approval again from the first step, so earlier rounds' step events don't count.
currentRound :: [DEvent.SupportRefundEvent] -> [DEvent.SupportRefundEvent]
currentRound = reverse . takeWhile (\e -> e.eventType `notElem` [DEvent.SUBMITTED, DEvent.EDITED]) . reverse
