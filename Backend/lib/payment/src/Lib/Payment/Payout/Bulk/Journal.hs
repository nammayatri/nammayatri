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
recordInitiated batch orders = do
  let mbBatchNo = batch.partnerBatchRef
  case mbBatchNo of
    Nothing -> pure ()
    Just batchNo ->
      forM_ orders $ \order ->
        when (order.status /= Payout.FAILURE) $
          writeOnce order.id ST.INITIATE $
            mkEntry batchNo batch order ST.INITIATE (Just "P/-")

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
      mbBatchNo = batch.partnerBatchRef
      partnerCode = codeOf outcome
  case mbBatchNo of
    Nothing -> pure ()
    Just batchNo ->
      forM_ events $ \event ->
        writeOnce order.id event $
          mkEntry batchNo batch order event partnerCode

writeOnce ::
  (FinanceBeamFlow.BeamFlow m r, MonadFlow m) =>
  Id DPayoutOrder.PayoutOrder ->
  ST.PaymentEvent ->
  m ST.StateTransition ->
  m ()
writeOnce orderId event mkRow = do
  result <- try @_ @SomeException $ do
    existing <- QTransition.findByEntityAndEvent ST.PayoutOrder orderId.getId event
    when (isNothing existing) $ do
      row <- mkRow
      QTransition.create row
  case result of
    Right () -> pure ()
    Left err -> logError $ "payout_state_transition_write_failed: orderId=" <> orderId.getId <> " event=" <> show event <> " error=" <> show err

mkEntry ::
  (MonadFlow m, Finance.HasActorInfo m r) =>
  Text ->
  DPayoutBatch.PayoutBatch ->
  DPayoutOrder.PayoutOrder ->
  ST.PaymentEvent ->
  Maybe Text ->
  m ST.StateTransition
mkEntry batchNo batch order event partnerCode = do
  entryId <- generateGUID
  now <- getCurrentTime
  actor <- asks (.actorInfo)
  fromState <- priorStateFor event
  toState <- targetStateFor event
  pure
    ST.StateTransition
      { id = Id entryId,
        entityType = ST.PayoutOrder,
        entityId = order.id.getId,
        fromState = fromState,
        toState = toState,
        event = event,
        eventData = Just $ mkEventData batchNo batch order partnerCode,
        actorType = actor.actorType,
        actorId = actor.actorId,
        merchantId = batch.merchantId,
        merchantOperatingCityId = batch.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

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

mkEventData :: Text -> DPayoutBatch.PayoutBatch -> DPayoutOrder.PayoutOrder -> Maybe Text -> A.Value
mkEventData batchNo batch order partnerCode =
  A.Object $
    AKeyMap.fromList
      [ (AKey.fromText "batchNo", A.String batchNo),
        (AKey.fromText "batchId", A.String batch.id.getId),
        (AKey.fromText "driverId", A.String order.customerId),
        (AKey.fromText "payoutRequestId", maybe A.Null A.String (listToMaybe =<< order.entityIds)),
        (AKey.fromText "partnerCode", maybe A.Null A.String partnerCode)
      ]

codeOf :: Payout.BulkItemOutcome -> Maybe Text
codeOf = \case
  Payout.ItemInterim {code} -> code
  Payout.ItemPendingApproval {code} -> code
  Payout.ItemProcessed {code} -> code
  Payout.ItemRejected {code} -> code
