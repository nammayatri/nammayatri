module Lib.Payment.Payout.Bulk.Journal
  ( eventsFor,
    recordInitiated,
    recordItemEvents,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as AKeyMap
import qualified Kernel.External.Payout.Interface.Types as Payout
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.UUID (generateStaticUUID)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.StateTransition as ST
import Lib.Finance.Error.Types (FinanceError (..), StateErrorCode (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.StateTransition as QTransition
import qualified Lib.Payment.Domain.Types.PayoutBatch as DPayoutBatch
import qualified Lib.Payment.Domain.Types.PayoutOrder as DPayoutOrder

eventsFor :: Payout.PayoutOrderStatus -> Maybe Payout.TransferStatus -> [ST.PaymentEvent]
eventsFor appliedStatus mbSettleStatus = case appliedStatus of
  Payout.SUCCESS -> [ST.SETTLE_AT_BANK]
  Payout.FAILURE
    | mbSettleStatus == Just Payout.TRANSFER_FAILED ->
      [ST.SETTLE_AT_BANK, ST.REVERSE]
    | otherwise -> [ST.FAIL]
  _ -> []

recordInitiated ::
  (FinanceBeamFlow.BeamFlow m r, MonadFlow m, Finance.HasActorInfo m r) =>
  DPayoutBatch.PayoutBatch ->
  [DPayoutOrder.PayoutOrder] ->
  m ()
recordInitiated batch orders =
  forM_ orders $ \order ->
    when (order.status /= Payout.FAILURE) $ do
      seen <- map (.event) <$> QTransition.findByEntity ST.PayoutOrder order.id.getId
      writeOnce seen order.id ST.INITIATE $
        mkEntry batch.partnerBatchRef batch order ST.INITIATE (Just "P/-")

recordItemEvents ::
  (FinanceBeamFlow.BeamFlow m r, MonadFlow m, Finance.HasActorInfo m r) =>
  DPayoutBatch.PayoutBatch ->
  DPayoutOrder.PayoutOrder ->
  Payout.PayoutOrderStatus ->
  Payout.BulkItemOutcome ->
  Maybe Payout.TransferStatus ->
  m ()
recordItemEvents batch order appliedStatus outcome mbSettleStatus = do
  let events = eventsFor appliedStatus mbSettleStatus
      partnerCode = codeOf outcome
      allEvents = ST.INITIATE : events
  seen <- map (.event) <$> QTransition.findByEntity ST.PayoutOrder order.id.getId
  forM_ allEvents $ \event -> do
    let conflicting = filter (`elem` seen) (conflictingTerminals event)
    unless (null conflicting) $
      logWarning $
        "payout_terminal_state_conflict: orderId=" <> order.id.getId
          <> " existing="
          <> show conflicting
          <> " attempted="
          <> show event
          <> " outcome="
          <> show outcome
          <> " appliedStatus="
          <> show appliedStatus
          <> " settleStatus="
          <> show mbSettleStatus
    let partnerCodeFor = if event == ST.INITIATE then Just "P/-" else partnerCode
    writeOnce seen order.id event $
      mkEntry batch.partnerBatchRef batch order event partnerCodeFor
  where
    conflictingTerminals ST.FAIL = [ST.SETTLE_AT_BANK]
    conflictingTerminals ST.SETTLE_AT_BANK = [ST.FAIL]
    conflictingTerminals _ = []

writeOnce ::
  (FinanceBeamFlow.BeamFlow m r, MonadFlow m) =>
  [ST.PaymentEvent] ->
  Id DPayoutOrder.PayoutOrder ->
  ST.PaymentEvent ->
  m ST.StateTransition ->
  m ()
writeOnce seen orderId event mkRow = do
  result <- try @_ @SomeException $
    unless (event `elem` seen) $ do
      row <- mkRow
      QTransition.create row
  case result of
    Right () -> pure ()
    Left err -> logError $ "payout_state_transition_write_failed: orderId=" <> orderId.getId <> " event=" <> show event <> " error=" <> show err

mkEntry ::
  (MonadFlow m, Finance.HasActorInfo m r) =>
  Maybe Text ->
  DPayoutBatch.PayoutBatch ->
  DPayoutOrder.PayoutOrder ->
  ST.PaymentEvent ->
  Maybe Text ->
  m ST.StateTransition
mkEntry mbBatchNo batch order event partnerCode = do
  now <- getCurrentTime
  actor <- asks (.actorInfo)
  fromState <- priorStateFor event
  toState <- targetStateFor event
  let entryId = mkPayoutOrderTransitionId order.id event
  pure
    ST.StateTransition
      { id = entryId,
        entityType = ST.PayoutOrder,
        entityId = order.id.getId,
        fromState = fromState,
        toState = toState,
        event = event,
        eventData = Just $ mkEventData mbBatchNo batch order partnerCode,
        actorType = actor.actorType,
        actorId = actor.actorId,
        merchantId = batch.merchantId,
        merchantOperatingCityId = batch.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

mkPayoutOrderTransitionId :: Id DPayoutOrder.PayoutOrder -> ST.PaymentEvent -> Id ST.StateTransition
mkPayoutOrderTransitionId orderId event =
  Id $ generateStaticUUID $ "PayoutOrder|" <> orderId.getId <> "|" <> show event

targetStateFor :: (MonadFlow m) => ST.PaymentEvent -> m ST.PaymentState
targetStateFor = \case
  ST.INITIATE -> pure ST.INITIATED
  ST.SETTLE_AT_BANK -> pure ST.SETTLED_AT_BANK
  ST.FAIL -> pure ST.FAILED
  ST.REVERSE -> pure ST.REVERSED
  e -> throwError $ StateError InvalidTransition $ "Journal.targetStateFor: unexpected event for PayoutOrder: " <> show e

priorStateFor :: (MonadFlow m) => ST.PaymentEvent -> m ST.PaymentState
priorStateFor = \case
  ST.INITIATE -> pure ST.INITIATED
  ST.SETTLE_AT_BANK -> pure ST.INITIATED
  ST.FAIL -> pure ST.INITIATED
  ST.REVERSE -> pure ST.SETTLED_AT_BANK
  e -> throwError $ StateError InvalidTransition $ "Journal.priorStateFor: unexpected event for PayoutOrder: " <> show e

mkEventData :: Maybe Text -> DPayoutBatch.PayoutBatch -> DPayoutOrder.PayoutOrder -> Maybe Text -> A.Value
mkEventData mbBatchNo batch order partnerCode =
  A.Object $
    AKeyMap.fromList
      [ (AKey.fromText "batchNo", maybe A.Null A.String mbBatchNo),
        (AKey.fromText "batchId", A.String batch.id.getId),
        (AKey.fromText "driverId", A.String order.customerId),
        (AKey.fromText "payoutRequestId", maybe A.Null A.String (listToMaybe =<< order.entityIds)),
        (AKey.fromText "partnerCode", maybe A.Null A.String partnerCode),
        (AKey.fromText "submittedAt", maybe A.Null A.toJSON batch.submittedAt)
      ]

codeOf :: Payout.BulkItemOutcome -> Maybe Text
codeOf = \case
  Payout.ItemInterim {code} -> code
  Payout.ItemPendingApproval {code} -> code
  Payout.ItemProcessed {code} -> code
  Payout.ItemRejected {code} -> code
