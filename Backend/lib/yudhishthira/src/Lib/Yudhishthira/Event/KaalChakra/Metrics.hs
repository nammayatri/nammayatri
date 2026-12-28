module Lib.Yudhishthira.Event.KaalChakra.Metrics
  ( withChakraQueryMetric,
    ChakraQueryFailure (..),
    ChakraBatchResult (..),
    incrementChakraBatchCounter,
    addTaggedUsersCount,
    withChakraBatchTimer,
  )
where

import GHC.Clock (getMonotonicTime)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types.ChakraQueries as DCQ
import qualified Lib.Yudhishthira.Types.KaalChakraJobRun as DKCJR
import qualified Prometheus as P

-- Wraps a query failure with the query's name, so the caller (kaalChakraEvent's
-- errHandler) can record which query broke a run, not just that one did.
data ChakraQueryFailure = ChakraQueryFailure
  { queryName :: Text,
    errorText :: Text
  }
  deriving (Show)

instance Exception ChakraQueryFailure

-- | KaalChakra query executions, labelled by query_name from chakra_queries so a failing query can be identified.
{-# NOINLINE chakraQueryCounter #-}
chakraQueryCounter :: P.Vector P.Label4 P.Counter
chakraQueryCounter =
  P.unsafeRegister . P.vector ("chakra", "query_name", "query_type", "result") . P.counter $
    P.Info "chakra_query_counter" "KaalChakra query executions by chakra, query_name, query_type and result (success/empty/failed)"

{-# NOINLINE chakraQueryDuration #-}
chakraQueryDuration :: P.Vector P.Label3 P.Histogram
chakraQueryDuration =
  P.unsafeRegister . P.vector ("chakra", "query_name", "query_type") . P.histogram (P.Info "chakra_query_duration_seconds" "Time taken by one KaalChakra query for one batch, failed queries included") $
    [0.1, 0.5, 1, 2.5, 5, 10, 20, 30, 60, 120, 300]

{-# NOINLINE chakraBatchCounter #-}
chakraBatchCounter :: P.Vector P.Label4 P.Counter
chakraBatchCounter =
  P.unsafeRegister . P.vector ("chakra", "phase", "merchant_operating_city_id", "result") . P.counter $
    P.Info "chakra_batch_counter" "KaalChakra batches by chakra, phase, city and result (success/retried/failed)"

{-# NOINLINE chakraBatchDuration #-}
chakraBatchDuration :: P.Vector P.Label2 P.Histogram
chakraBatchDuration =
  P.unsafeRegister . P.vector ("chakra", "phase") . P.histogram (P.Info "chakra_batch_duration_seconds" "Time taken by one KaalChakra batch, failed batches included") $
    [1, 2.5, 5, 10, 15, 20, 30, 60, 120, 300, 600, 1200, 1800]

{-# NOINLINE chakraTaggedUsersCounter #-}
chakraTaggedUsersCounter :: P.Vector P.Label3 P.Counter
chakraTaggedUsersCounter =
  P.unsafeRegister . P.vector ("chakra", "merchant_operating_city_id", "result") . P.counter $
    P.Info "chakra_tagged_users_counter" "Users handled by the KaalChakra update tags step, by chakra, city and result (tagged/skipped)"

data ChakraBatchResult
  = BatchSucceeded
  | -- | the batch failed and will be tried again
    BatchRetried
  | -- | the batch failed on its last try, so the run ended
    BatchFailed

batchResultLabel :: ChakraBatchResult -> Text
batchResultLabel = \case
  BatchSucceeded -> "success"
  BatchRetried -> "retried"
  BatchFailed -> "failed"

cityLabel :: Maybe (Id LYT.MerchantOperatingCity) -> Text
cityLabel = maybe "unknown" (.getId)

incrementChakraBatchCounter ::
  MonadIO m =>
  LYT.Chakra ->
  DKCJR.KaalChakraJobRunPhase ->
  Maybe (Id LYT.MerchantOperatingCity) ->
  ChakraBatchResult ->
  m ()
incrementChakraBatchCounter chakra phase mbCityId result =
  liftIO $ P.withLabel chakraBatchCounter (show chakra, show phase, cityLabel mbCityId, batchResultLabel result) P.incCounter

addTaggedUsersCount :: MonadIO m => LYT.Chakra -> Maybe (Id LYT.MerchantOperatingCity) -> LYT.RunKaalChakraJobRes -> m ()
addTaggedUsersCount chakra mbCityId eventResult = do
  addUsers "tagged" eventResult.batchUsersCount
  addUsers "skipped" eventResult.skippedUsersCount
  where
    addUsers result mbCount =
      whenJust mbCount $ \count ->
        liftIO $ P.withLabel chakraTaggedUsersCounter (show chakra, cityLabel mbCityId, result) (\c -> void $ P.addCounter c (fromIntegral count))

withChakraBatchTimer :: MonadIO m => LYT.Chakra -> DKCJR.KaalChakraJobRunPhase -> m a -> m a
withChakraBatchTimer chakra phase action = do
  startedAt <- liftIO getMonotonicTime
  res <- action
  endedAt <- liftIO getMonotonicTime
  liftIO $ P.withLabel chakraBatchDuration (show chakra, show phase) (`P.observe` (endedAt - startedAt))
  pure res

-- | Times a single chakra query run and counts it as success/empty/failed. The error is rethrown, so job behaviour is unchanged.
withChakraQueryMetric ::
  (MonadIO m, MonadCatch m, Log m) =>
  LYT.Chakra ->
  DCQ.ChakraQueries ->
  (a -> Bool) ->
  m a ->
  m a
withChakraQueryMetric chakra chakraQuery isEmpty action = do
  let queryType = maybe "UNKNOWN" show chakraQuery.queryType
      incrementQueryCounter result =
        liftIO $ P.withLabel chakraQueryCounter (show chakra, chakraQuery.queryName, queryType, result) P.incCounter
  startedAt <- liftIO getMonotonicTime
  res <- try @_ @SomeException action
  endedAt <- liftIO getMonotonicTime
  liftIO $ P.withLabel chakraQueryDuration (show chakra, chakraQuery.queryName, queryType) (`P.observe` (endedAt - startedAt))
  case res of
    Left err -> do
      logError $ "Chakra query failed: chakra=" <> show chakra <> "; query_name=" <> chakraQuery.queryName <> "; error=" <> show err
      incrementQueryCounter "failed"
      throwM $ ChakraQueryFailure chakraQuery.queryName (show err)
    Right queryResult -> do
      incrementQueryCounter (if isEmpty queryResult then "empty" else "success")
      pure queryResult
