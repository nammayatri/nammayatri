module SharedLogic.Scheduler.Jobs.SupportRefund
  ( supportRefundStepEscalation,
  )
where

import qualified Domain.Types.SupportRefundRequest as DSR
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import SharedLogic.JobScheduler
import SharedLogic.SupportRefund.Core
import qualified Storage.Queries.SupportRefundEvent as QEvent
import qualified Storage.Queries.SupportRefundRequest as QSR
import Tools.Error

-- | A no-op unless the request is still waiting on the step and pool the job was scheduled for:
--   someone may have acted, or the request may have been edited (approval starts again) or
--   cancelled since.
--
--   Nothing else looks for overdue steps, so a run that fails is tried again rather than dropped:
--   in a minute when someone else holds the request (an approver acting at the deadline), and
--   through the scheduler's retries (up to the job's error limit) on any other error.
supportRefundStepEscalation :: SupportRefundFlow m r => Job 'SupportRefundStepEscalation -> m ExecutionResult
supportRefundStepEscalation Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      requestId = jobData.requestId
  withTryCatch "supportRefundStepEscalation" (escalateIfDue jobData) >>= \case
    Right () -> pure Complete
    Left err
      | Just SupportRefundInProgress <- fromException err -> do
        logInfo $ "Support refund " <> requestId.getId <> " is being changed, escalation check again in a minute"
        ReSchedule . addUTCTime 60 <$> getCurrentTime
      | otherwise -> do
        logError $ "Support refund " <> requestId.getId <> ": escalation check failed, will retry: " <> show err
        pure Retry

escalateIfDue :: SupportRefundFlow m r => SupportRefundStepEscalationJobData -> m ()
escalateIfDue jobData = do
  let requestId = jobData.requestId
  withRequestLock requestId $
    QSR.findById requestId >>= \case
      Just req
        | req.status == DSR.PENDING_APPROVAL,
          Just step <- currentStepOf req,
          step.stepNo == jobData.stepNo && step.pool == jobData.pool -> do
          now <- getCurrentTime
          -- A deadline moved later (approval started again) schedules its own job; this one is stale.
          events <- QEvent.findAllByRequestId req.id
          if maybe False (> now) step.deadline
            then logInfo $ "Support refund " <> requestId.getId <> " step " <> show step.stepNo <> " deadline not reached, skipping"
            else case recordedDecision req events of
              -- Decided in time, but the request write failed: finish that decision, don't escalate it.
              Just decision -> do
                logWarning $ "Support refund " <> requestId.getId <> ": finishing the decision recorded on step " <> show step.stepNo <> " instead of escalating"
                void $ applyRecordedDecision req events decision
              Nothing -> escalateStep req step
      _ -> logInfo $ "Support refund " <> requestId.getId <> " is no longer waiting on step " <> show jobData.stepNo <> " (" <> show jobData.pool <> "), nothing to escalate"
