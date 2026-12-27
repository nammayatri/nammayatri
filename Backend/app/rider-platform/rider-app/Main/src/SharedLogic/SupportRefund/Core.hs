-- | State changes of a support refund shared by the dashboard handlers:
-- the city's config, the per-request lock, the event log, and opening approval steps.
--
-- The request holds only the step waiting now (its number, pool and deadline).
-- Every decision on a step (approved or rejected) is an event carrying the step's number,
-- pool and deadline, so the steps' history is read back from the events.
--
-- The request and its events are separate writes with no transaction joining them, so a decision
-- writes its event first and moves the request after: a failure in between leaves the request
-- where it was with the decision on record, and the retry moves it on without logging it twice.
-- The rules on who may act read the events, so they never miss a decision the request shows.
module SharedLogic.SupportRefund.Core
  ( SupportRefundFlow,
    configFor,
    enabledConfigFor,
    Actor (..),
    StepRef (..),
    EventFields (..),
    noEventFields,
    stepFields,
    withSupportRefundLock,
    withRequestLock,
    logEvent,
    openStep,
    clearStep,
    currentStepOf,
    currentRound,
    sortedEvents,
    recordedDecision,
    applyRecordedDecision,
    outcomeOnFinalApproval,
    logOutcome,
    isDecision,
    anyDecided,
  )
where

import Data.List (sortOn)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RefundRequest as DRR
import Domain.Types.SupportRefund (SupportRefundPool)
import qualified Domain.Types.SupportRefund as DSR
import Domain.Types.SupportRefundConfig (SupportRefundConfig)
import qualified Domain.Types.SupportRefundConfig as Fields
import qualified Domain.Types.SupportRefundEvent as DEvent
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Storage.ConfigPilot.Config.SupportRefundConfig (SupportRefundConfigDimensions (..))
import qualified Storage.Queries.SupportRefund as QSR
import qualified Storage.Queries.SupportRefundEvent as QEvent
import Tools.Error

type SupportRefundFlow m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r
  )

-- | The city's support refund rules; a city without them has no support refunds.
configFor :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m SupportRefundConfig
configFor mocId =
  getOneConfig (SupportRefundConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing
    >>= fromMaybeM SupportRefundNotEnabled

-- | 'configFor' for raising a refund: the city must have support refunds switched on.
enabledConfigFor :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m SupportRefundConfig
enabledConfigFor mocId = do
  cfg <- configFor mocId
  unless cfg.enabled $ throwError SupportRefundNotEnabled
  pure cfg

-- | The dashboard user acting on a request.
data Actor = Actor
  { actorId :: Text,
    actorName :: Text
  }

-- | An approval step as an event records it.
data StepRef = StepRef
  { stepNo :: Int,
    pool :: SupportRefundPool,
    deadline :: Maybe UTCTime
  }

-- | What an event records besides its type and actor.
data EventFields = EventFields
  { eventStep :: Maybe StepRef,
    eventReason :: Maybe Text,
    eventBand :: Maybe DSR.SupportRefundBand,
    eventCumulative :: Maybe HighPrecMoney,
    eventHoldOn :: Maybe Bool,
    eventUtr :: Maybe Text,
    eventLinkedRequest :: Maybe (Id DRR.RefundRequest)
  }

noEventFields :: EventFields
noEventFields = EventFields Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | An event about a step, with the reason given for it.
stepFields :: Maybe StepRef -> Maybe Text -> EventFields
stepFields step reason = noEventFields {eventStep = step, eventReason = reason}

-- | Runs under a Redis lock on the key, or refuses with 'SupportRefundInProgress' while someone holds it.
withSupportRefundLock :: (MonadFlow m, CacheFlow m r) => Text -> m a -> m a
withSupportRefundLock key action =
  Redis.whenWithLockRedisAndReturnValue ("SupportRefund:" <> key) 60 action
    >>= either (\() -> throwError SupportRefundInProgress) pure

-- | Every state change of a request runs under this lock and re-reads the request inside it.
withRequestLock :: (MonadFlow m, CacheFlow m r) => Id DRR.RefundRequest -> m a -> m a
withRequestLock requestId = withSupportRefundLock ("Lock:" <> requestId.getId)

logEvent ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  DSR.SupportRefund ->
  DEvent.SupportRefundEventType ->
  Maybe Actor -> -- Nothing for the system
  EventFields ->
  m ()
logEvent req eventType mbActor fields = do
  eventId <- generateGUID
  now <- getCurrentTime
  let mbStep = fields.eventStep
  QEvent.create
    DEvent.SupportRefundEvent
      { id = eventId,
        requestId = req.id,
        eventType,
        actorId = (.actorId) <$> mbActor,
        actorName = (.actorName) <$> mbActor,
        stepNo = (.stepNo) <$> mbStep,
        pool = (.pool) <$> mbStep,
        deadline = mbStep >>= (.deadline),
        decisionReason = fields.eventReason,
        band = fields.eventBand,
        cumulativeAmount = fields.eventCumulative,
        holdOn = fields.eventHoldOn,
        utr = fields.eventUtr,
        linkedRequestId = fields.eventLinkedRequest,
        merchantId = req.merchantId,
        merchantOperatingCityId = req.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

-- | The request with the given step waiting now, its deadline set. The caller writes
--   the request.
openStep :: SupportRefundFlow m r => DSR.SupportRefund -> Int -> SupportRefundPool -> m DSR.SupportRefund
openStep req stepNo pool = do
  cfg <- configFor req.merchantOperatingCityId
  now <- getCurrentTime
  let deadline = addUTCTime (fromIntegral $ cfg.stepTimerHours * 3600) now
  pure req {DSR.details = req.details {DRR.currentStepNo = Just stepNo}, DSR.currentPool = Just pool, DSR.currentDeadline = Just deadline, DSR.updatedAt = now}

-- | No approval is pending any more (approved to the end, rejected or cancelled).
clearStep :: DSR.SupportRefund -> DSR.SupportRefund
clearStep req = req {DSR.details = req.details {DRR.currentStepNo = Nothing}, DSR.currentPool = Nothing, DSR.currentDeadline = Nothing}

-- | The step waiting now, if any.
currentStepOf :: DSR.SupportRefund -> Maybe StepRef
currentStepOf req = do
  stepNo <- req.details.currentStepNo
  pool <- req.currentPool
  pure StepRef {stepNo, pool, deadline = req.currentDeadline}

-- | A decision on the step waiting now that is on record but not applied: the event was written
--   and the request write after it failed. Applying a decision always moves the request off the
--   step and pool it was made on (to the next step, or closed), so an event on the request's current step and pool can only be one not applied yet.
recordedDecision :: DSR.SupportRefund -> [DEvent.SupportRefundEvent] -> Maybe DEvent.SupportRefundEvent
recordedDecision req events
  | req.status /= DSR.PENDING_APPROVAL = Nothing
  | otherwise = do
    step <- currentStepOf req
    find (\e -> isDecision e && e.stepNo == Just step.stepNo && e.pool == Just step.pool) (currentRound (sortedEvents events))

-- | Moves the request as a decision already on record says (see 'recordedDecision'), with the
--   hold the approval was given with. Returns the request as written.
applyRecordedDecision :: SupportRefundFlow m r => DSR.SupportRefund -> DEvent.SupportRefundEvent -> m DSR.SupportRefund
applyRecordedDecision req decision = do
  now <- getCurrentTime
  step <- currentStepOf req & fromMaybeM (SupportRefundWrongStatus "without a pending approval step")
  final <-
    if decision.eventType == DEvent.REJECTED
      then pure $ clearStep req {DSR.status = DSR.REJECTED, DSR.updatedAt = now}
      else do
        let req' = req {DSR.details = req.details {DRR.holdApplies = fromMaybe req.details.holdApplies decision.holdOn}}
        case listToMaybe (drop step.stepNo req.details.approvalSteps) of
          Just pool -> openStep req' (step.stepNo + 1) pool
          Nothing -> pure $ outcomeOnFinalApproval (clearStep req') now
  QSR.update final
  when (final.status `elem` [DSR.HELD, DSR.PAYOUT_PENDING]) $ logOutcome final
  pure final

-- | What the last approval leads to: HELD, or PAYOUT_PENDING: to be paid outside and recorded here.
outcomeOnFinalApproval :: DSR.SupportRefund -> UTCTime -> DSR.SupportRefund
outcomeOnFinalApproval req now
  | req.details.holdApplies = req {DSR.status = DSR.HELD, DSR.details = req.details {DRR.heldAt = Just now}, DSR.updatedAt = now}
  | otherwise = req {DSR.status = DSR.PAYOUT_PENDING, DSR.updatedAt = now}

logOutcome :: SupportRefundFlow m r => DSR.SupportRefund -> m ()
logOutcome req = case req.status of
  DSR.HELD -> logEvent req DEvent.HELD Nothing noEventFields
  _ -> logEvent req DEvent.PAYOUT_PENDING Nothing noEventFields

-- | A request's events, oldest first.
sortedEvents :: [DEvent.SupportRefundEvent] -> [DEvent.SupportRefundEvent]
sortedEvents = sortOn (.createdAt)

-- | The events of the latest approval round (oldest first in, oldest first out). An edit starts
--   approval again from the first step, so earlier rounds' step events don't count.
currentRound :: [DEvent.SupportRefundEvent] -> [DEvent.SupportRefundEvent]
currentRound = reverse . takeWhile (\e -> e.eventType `notElem` [DEvent.SUBMITTED, DEvent.EDITED]) . reverse

isDecision :: DEvent.SupportRefundEvent -> Bool
isDecision e = e.eventType `elem` [DEvent.STEP_APPROVED, DEvent.REJECTED]

anyDecided :: [DEvent.SupportRefundEvent] -> Bool
anyDecided = any isDecision
