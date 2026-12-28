module Lib.Payment.Payout.Retry
  ( Handle (..),
    runPayoutRetryJob,
    payoutRetryInterval,
    parkPayoutForRetry,
    retryPayoutNow,
    stripeLedgerTransferMade,
  )
where

import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.Finance.Balance (withOwnerLock, withOwnerLockOrSkip)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.ScheduledTransferRule as STR
import qualified Lib.Finance.Domain.Types.Transfer as DTransfer
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import qualified Lib.Finance.Transfer.Outcome as TransferOutcome
import qualified Lib.Finance.Transfer.Rail as Rail
import Lib.Payment.Domain.Types.Common (EntityName)
import qualified Lib.Payment.Domain.Types.PayoutOrder as DPayoutOrder
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import Lib.Payment.Payout.Request (ExecutionOutcome (..), retryPayoutWith)
import Lib.Payment.Payout.RequestStatus (recordHistory)
import Lib.Payment.Payout.StatusCheck (isPayoutOrderFailed)
import Lib.Payment.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPR
import qualified Lib.Payment.Storage.Queries.PayoutRequestExtra as QPRE
import Lib.Scheduler.Types (ExecutionResult (..))

data Handle m = Handle
  { transferReferenceType :: Text,
    executePayout :: PR.PayoutRequest -> m ExecutionOutcome
  }

type RetryFlow m r = (BeamFlow m r, FinanceBeamFlow.BeamFlow m r, Finance.HasActorInfo m r)

runPayoutRetryJob :: RetryFlow m r => Handle m -> EntityName -> Text -> Maybe STR.ScheduledTransferRule -> m ExecutionResult
runPayoutRetryJob h entityName merchantOperatingCityId mbRule = do
  let maxRetries = maybe 3 (.maxRetries) mbRule
      batchSize = maybe 50 (.batchSize) mbRule
      retryFrom mbAfterId = do
        page <- QPRE.findRetryingByCityAndEntity merchantOperatingCityId entityName mbAfterId batchSize Nothing
        for_ page (retryParkedPayout h maxRetries)
        when (length page == batchSize) $
          whenJust (listToMaybe (reverse page)) (retryFrom . Just . (.id.getId))
  retryFrom Nothing
  ReSchedule . addUTCTime (payoutRetryInterval mbRule) <$> getCurrentTime

payoutRetryInterval :: Maybe STR.ScheduledTransferRule -> NominalDiffTime
payoutRetryInterval mbRule = fromIntegral (60 * fromMaybe 1440 (mbRule >>= (.payoutRetryIntervalMinutes)))

payoutRetryPendingPrefix :: Text
payoutRetryPendingPrefix = "PAYOUT_RETRY_PENDING: "

payoutRetryExhaustedReason :: Text
payoutRetryExhaustedReason = "PAYOUT_RETRY_EXHAUSTED"

parkPayoutForRetry :: RetryFlow m r => Id PR.PayoutRequest -> Text -> m ()
parkPayoutForRetry prId reason = do
  logInfo $ "Parking payout " <> prId.getId <> " for a payout-only retry: " <> reason
  QPR.findById prId >>= mapM_ (setStatusWithReason PR.RETRYING (payoutRetryPendingPrefix <> reason))

setStatusWithReason :: RetryFlow m r => PR.PayoutRequestStatus -> Text -> PR.PayoutRequest -> m ()
setStatusWithReason status reason pr = do
  QPR.updateStatusWithReasonById status (Just reason) pr.id
  recordHistory (Just pr.status) status (Just reason) pr

retryParkedPayout :: RetryFlow m r => Handle m -> Int -> PR.PayoutRequest -> m ()
retryParkedPayout h maxRetries parked =
  withOwnerLockOrSkip parked.beneficiaryId $
    QPR.findById parked.id >>= mapM_ \pr ->
      when (pr.status == PR.RETRYING) $
        if fromMaybe 0 pr.retryCount >= maxRetries
          then exhaustParkedPayout h pr
          else retryPayoutWith (== PR.RETRYING) (executeParkedPayout h) pr

executeParkedPayout :: RetryFlow m r => Handle m -> PR.PayoutRequest -> m ()
executeParkedPayout h pr =
  h.executePayout pr >>= \case
    ConfirmedFailure msg -> parkPayoutForRetry pr.id msg
    AmbiguousFailure msg ->
      logError $ "Payout-only retry for " <> pr.id.getId <> " is ambiguous; the status check resolves it: " <> msg
    Executed sent -> do
      mbOrder <- QPayoutOrder.findByOrderId sent.orderId
      case mbOrder of
        Just order
          | isPayoutOrderFailed order.status ->
            parkPayoutForRetry pr.id (fromMaybe (show order.status) order.responseMessage)
        _ -> logInfo $ "Payout-only retry for " <> pr.id.getId <> " sent as order " <> sent.orderId
    NotExecutable status ->
      logInfo $ "Payout-only retry for " <> pr.id.getId <> " skipped, request is " <> show status

exhaustParkedPayout :: RetryFlow m r => Handle m -> PR.PayoutRequest -> m ()
exhaustParkedPayout h pr = do
  logError $ "Payout " <> pr.id.getId <> " ran out of payout-only retries; parking its transfer for review"
  mbTransfer <- QTransfer.findByReference h.transferReferenceType pr.id.getId
  whenJust mbTransfer $ \transfer ->
    TransferOutcome.bumpNonLedgerStatus transfer Nothing (Rail.OutcomeNeedsReview payoutRetryExhaustedReason)
      >>= either (\err -> logError ("Could not park transfer " <> transfer.id.getId <> " for review: " <> show err)) (const (pure ()))
  setStatusWithReason PR.AUTO_PAY_FAILED payoutRetryExhaustedReason pr

stripeLedgerTransferMade :: DTransfer.Transfer -> PR.PayoutRequest -> DPayoutOrder.PayoutOrder -> Bool
stripeLedgerTransferMade transfer pr order =
  transfer.railKey == Just DTransfer.STRIPE_PAYOUT && (isJust order.transferId || isJust pr.retryCount)

retryPayoutNow :: RetryFlow m r => Handle m -> Text -> PR.PayoutRequest -> m ()
retryPayoutNow h reason parked =
  withOwnerLock parked.beneficiaryId $ do
    QPR.updateRetryCountById (Just 0) parked.id
    parkPayoutForRetry parked.id reason
    QPR.findById parked.id >>= mapM_ (retryPayoutWith (== PR.RETRYING) (executeParkedPayout h))
