module Lib.Yudhishthira.Event.KaalChakra.Internal
  ( Handle (..),
    kaalChakraEvent,
    clearRunState,
    clearTestRunState,
    getChakraBatchNumber,
    registerFailedTry,
    resetRetryCounter,
    updateUserTagsHandler,
    runQueryRequestTemplate,
    validateChakraQueryForSave,
    BatchFailures (..),
    shouldFailBatch,
    runEachWithRetries,
    ruleUsesQueries,
    emptyPageMeansFinished,
    ChakraEvent,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as A
import qualified Data.Aeson.KeyMap as A
import qualified Data.Aeson.Types as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Char as Char
import Data.List (nub, partition)
import qualified Data.Map as M
import Data.Scientific (fromFloatDigits, toRealFloat)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time.Clock as Time
import qualified Data.Vector as V
import qualified Database.Redis as Redis
import qualified JsonLogic
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters as SWCTypes
import Kernel.Utils.Common
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import Lib.Yudhishthira.Event.KaalChakra.Metrics (ChakraQueryFailure (..), withChakraQueryMetric)
import qualified Lib.Yudhishthira.Event.KaalChakra.Parse as Parse
import qualified Lib.Yudhishthira.Event.KaalChakra.Template as Template
import Lib.Yudhishthira.Storage.Beam.BeamFlow
import Lib.Yudhishthira.Storage.Queries.ChakraQueries as QChakraQueries
import qualified Lib.Yudhishthira.Storage.Queries.NammaTagV2 as QNammaTagV2
import qualified Lib.Yudhishthira.Storage.Queries.UserData as QUserData
import qualified Lib.Yudhishthira.Storage.Queries.UserDataExtra as QUserDataE
import Lib.Yudhishthira.Tools.Error
import Lib.Yudhishthira.Tools.Utils
import qualified Lib.Yudhishthira.Types as YT
import qualified Lib.Yudhishthira.Types as Yudhishthira
import qualified Lib.Yudhishthira.Types.ChakraQueries
import qualified Lib.Yudhishthira.Types.NammaTagV2 as DNTv2
import qualified Lib.Yudhishthira.Types.UserData as DUserData

data Handle m action = Handle
  { getUserTags :: Id Yudhishthira.User -> m (Maybe [Yudhishthira.TagNameValueExpiry]), -- Nothing if user not found
    getUserTagsBatch :: [Id Yudhishthira.User] -> m [(Id Yudhishthira.User, [Yudhishthira.TagNameValueExpiry])], -- users not found are left out
    updateUserTags :: Id Yudhishthira.User -> [Yudhishthira.TagNameValueExpiry] -> m (),
    createFetchUserDataJob :: Yudhishthira.Chakra -> Yudhishthira.KaalChakraJobData -> UTCTime -> m (),
    createUpdateUserTagDataJob :: Yudhishthira.Chakra -> Yudhishthira.UpdateKaalBasedTagsData -> UTCTime -> m (),
    action :: Id Yudhishthira.User -> Maybe action -> Text -> m (),
    merchantOperatingCityId :: Maybe (Id Yudhishthira.MerchantOperatingCity),
    merchantId :: Maybe (Id Yudhishthira.Merchant)
  }

type ChakraEvent m r action =
  ( BeamFlow m r,
    CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m,
    CacheFlow m r,
    Read action,
    Show action
  )

--  which is log level in PROD?
skipUpdateUserTagsHandler :: forall m action. (Monad m, Log m, MonadThrow m, Read action, Show action) => Handle m action
skipUpdateUserTagsHandler =
  Handle
    { getUserTags = \userId -> logInfo ("Skip update user tags in DB selected: userId: " <> show userId) >> pure (Just []),
      getUserTagsBatch = \userIds -> logInfo ("Skip update user tags in DB selected: users: " <> show (length userIds)) >> pure ((,[]) <$> userIds),
      updateUserTags = \userId updatedTags -> logInfo $ "Skip update user tags in DB selected: userId: " <> show userId <> "; updated tags: " <> show updatedTags,
      createFetchUserDataJob = \chakra updateTagData _scheduledTime -> logInfo $ "Skip generateUserData job for: " <> show updateTagData <> "; chakra: " <> show chakra,
      createUpdateUserTagDataJob = \chakra kaalChakraData _scheduledTime -> logInfo $ "Skip updateTag job for: " <> show kaalChakraData <> "; chakra: " <> show chakra,
      action = \userId action _ -> logInfo $ "Skip action: " <> show action <> "; userId: " <> show userId,
      merchantOperatingCityId = Nothing,
      merchantId = Nothing
    }

isTestRunAction :: Yudhishthira.KaalChakraAction -> Bool
isTestRunAction Yudhishthira.RUN = True
isTestRunAction (Yudhishthira.SCHEDULE _) = False

kaalChakraEvent ::
  forall m r action.
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  Handle m action ->
  Yudhishthira.RunKaalChakraJobReq ->
  m Yudhishthira.RunKaalChakraJobRes
kaalChakraEvent h req = do
  let isTestRun = isTestRunAction req.action
  eventId <- getEventId isTestRun h.merchantId h.merchantOperatingCityId req.chakra
  handle (errHandler eventId) (kaalChakraEventInternal h eventId req)
  where
    errHandler eventId err = case req.action of
      Yudhishthira.RUN -> throwM @m @SomeException err
      Yudhishthira.SCHEDULE _ -> do
        logError $ "Fetch user data job failed: " <> show err
        let (failedQueryName, failureReason) = extractChakraFailureDetail err
        pure Yudhishthira.RunKaalChakraJobRes {eventId = Just eventId, tags = Nothing, users = Nothing, chakraBatchState = Yudhishthira.Failed, failedQueryName, failureReason, batchUsersCount = Nothing, skippedUsersCount = Nothing, failedQueries = Nothing}

-- Picks out the query name when the failure came from withChakraQueryMetric;
-- otherwise just keeps the generic error text (e.g. a Redis/DB failure
-- outside any single query).
extractChakraFailureDetail :: SomeException -> (Maybe Text, Maybe Text)
extractChakraFailureDetail err = case fromException err of
  Just (ChakraQueryFailure queryName errorText) -> (Just queryName, Just errorText)
  Nothing -> (Nothing, Just (show err))

kaalChakraEventInternal ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, CacheFlow m r) =>
  Handle m action ->
  Id Yudhishthira.Event ->
  Yudhishthira.RunKaalChakraJobReq ->
  m Yudhishthira.RunKaalChakraJobRes
kaalChakraEventInternal h eventId req = withLogTag ("EventId-" <> eventId.getId) do
  startTime <- getCurrentTime
  logInfo $
    "Running kaal-chakra event: chakra: "
      <> show req.chakra
      <> "; update user tags: "
      <> show req.updateUserTags
      <> "; parse query results: "
      <> show req.parseQueryResults
      <> "; users set: "
      <> show req.usersSet
      <> "; users in batch: "
      <> show req.usersInBatch
      <> "; max batches: "
      <> show req.maxBatches
  chakraQueries <- QChakraQueries.findAllByChakra req.chakra
  let isTestRun = isTestRunAction req.action
  batchesNumber <- getChakraBatchNumber isTestRun h.merchantId h.merchantOperatingCityId req.chakra
  batchedUserData <- fetchUserDataBatch h req eventId chakraQueries batchesNumber
  case batchedUserData.chakraBatchState of
    Yudhishthira.Continue _ -> setChakraBatchNumber isTestRun h.merchantId h.merchantOperatingCityId req.chakra (batchesNumber + 1)
    -- the update tags job uses the same counter and has to start from batch 0
    Yudhishthira.Completed -> do
      -- If the job dies after this, it runs again from batch 0, where finished queries have data again. Left out there,
      -- their saved rows would be deleted and not written again. So the list goes first, and only then the batch number.
      unless isTestRun $ clearFinishedQueries h.merchantId h.merchantOperatingCityId eventId
      setChakraBatchNumber isTestRun h.merchantId h.merchantOperatingCityId req.chakra 0
    Yudhishthira.Failed -> pure ()
  let usersNumber = length batchedUserData.userIds
  endTime <- getCurrentTime
  let durationInSeconds = Time.nominalDiffTimeToSeconds $ diffUTCTime endTime startTime
  logInfo $ "User data fetched successfully: batches number: " <> show batchesNumber <> "; users number: " <> show usersNumber
  logDebug $ "took time: " <> show durationInSeconds
  pure $ Yudhishthira.RunKaalChakraJobRes {eventId = Just eventId, tags = Nothing, users = Nothing, chakraBatchState = batchedUserData.chakraBatchState, failedQueryName = Nothing, failureReason = batchedUserData.stopReason, batchUsersCount = Just usersNumber, skippedUsersCount = Nothing, failedQueries = if null batchedUserData.failedQueries then Nothing else Just batchedUserData.failedQueries}

updateUserTagsHandler ::
  forall m r action.
  ChakraEvent m r action =>
  Handle m action ->
  Yudhishthira.UpdateKaalBasedTagsJobReq ->
  m Yudhishthira.RunKaalChakraJobRes
updateUserTagsHandler h req = do
  handle (errHandler req.eventId) $
    if req.updateUserTags
      then updateUserTagsHandlerInternal h req
      else updateUserTagsHandlerInternal (skipUpdateUserTagsHandler @m @action) req
  where
    errHandler eventId (err :: SomeException) = do
      logError $ "Update user tags job failed: " <> show err
      let (failedQueryName, failureReason) = extractChakraFailureDetail err
      pure Yudhishthira.RunKaalChakraJobRes {eventId = Just eventId, tags = Nothing, users = Nothing, chakraBatchState = Yudhishthira.Failed, failedQueryName, failureReason, batchUsersCount = Nothing, skippedUsersCount = Nothing, failedQueries = Nothing}

updateUserTagsHandlerInternal ::
  ChakraEvent m r action =>
  Handle m action ->
  Yudhishthira.UpdateKaalBasedTagsJobReq ->
  m Yudhishthira.RunKaalChakraJobRes
updateUserTagsHandlerInternal h req = withLogTag ("EventId-" <> req.eventId.getId) do
  merchantOpCityId <- fromMaybeM (InvalidRequest "MerchantOperatingCity required for tag operations") h.merchantOperatingCityId
  let eventId = req.eventId
  startTime <- getCurrentTime
  chakraQueries <- QChakraQueries.findAllByChakra req.chakra
  tags <- QNammaTagV2.findAllByChakra merchantOpCityId req.chakra
  -- used only for update tags expiry in DailyUpdateTag job
  mbAllTags <- case req.chakra of
    Yudhishthira.Daily -> Just <$> QNammaTagV2.findAllByMerchantOperatingCityId merchantOpCityId
    _ -> pure Nothing

  -- Skip LLM tags instead of throwing error
  supportedTags <- flip filterM tags $ \tag -> case tag.rule of
    Yudhishthira.RuleEngine _ -> pure True
    Yudhishthira.LLM _ -> do
      logError $ "LLM is not implemented: tag: " <> tag.name <> "; skipping."
      pure False

  -- A failed query has no data, and default values would give wrong tags, so users keep the old value of these tags.
  let failedQueries = fromMaybe [] req.failedQueries
      (tagsWithoutData, filteredTags) = flip partition supportedTags $ \tag -> case tag.rule of
        Yudhishthira.RuleEngine rule -> ruleUsesQueries failedQueries rule
        Yudhishthira.LLM _ -> False
      tagsWithoutDataReason
        | null tagsWithoutData = Nothing
        | otherwise = Just $ "Tags not updated, because a query failed (" <> T.intercalate ", " failedQueries <> "): " <> T.intercalate ", " (tagsWithoutData <&> (.name))
  whenJust tagsWithoutDataReason logError

  batchNumber <- getChakraBatchNumber False h.merchantId h.merchantOperatingCityId req.chakra
  let limit = Just $ req.usersInBatch
  let offset = Just $ batchNumber * req.usersInBatch
  batchedUserData <- QUserDataE.findAllByEventIdWithLimitOffset eventId limit offset
  logDebug $ "Running update user tags batch: " <> show batchNumber <> "; users found: " <> show (length batchedUserData)
  -- getting this, but maybe limit offset will leave some part of the data of trailing guyz begind so using this just as a medium to get the userIds to do tagging for.

  let defaultUserDataMap = Parse.mkDefaultUserDataMap chakraQueries
  now <- getCurrentTime
  res <- case req.usersSet of
    Yudhishthira.ALL_USERS -> do
      if null batchedUserData
        then pure $ Yudhishthira.RunKaalChakraJobRes {eventId = Just eventId, tags = Nothing, users = Nothing, chakraBatchState = Yudhishthira.Completed, failedQueryName = Nothing, failureReason = tagsWithoutDataReason, batchUsersCount = Just 0, skippedUsersCount = Nothing, failedQueries = Nothing}
        else do
          if batchNumber > req.maxBatches
            then do
              logError $ "Reached max batch size: " <> show batchNumber <> "; for updateTags job."
              pure $ Yudhishthira.RunKaalChakraJobRes {eventId = Just eventId, tags = Nothing, users = Nothing, chakraBatchState = Yudhishthira.Completed, failedQueryName = Nothing, failureReason = Just (T.intercalate "; " $ ("Stopped at maxBatches = " <> show req.maxBatches <> "; users from this batch onward were not tagged") : maybeToList tagsWithoutDataReason), batchUsersCount = Just 0, skippedUsersCount = Nothing, failedQueries = Nothing}
            else do
              -- a user can have several rows here, but has to be handled once: the tags loaded for the group are old after the first time
              let userIds = S.toList . S.fromList $ batchedUserData <&> (.userId)
              skippedUsers <-
                tagBatchUsers startTime userIds (loadUsers h eventId) $ \loadedUsers ->
                  void . kaalChakraEventUser h filteredTags mbAllTags eventId defaultUserDataMap now loadedUsers
              setChakraBatchNumber False h.merchantId h.merchantOperatingCityId req.chakra (batchNumber + 1)
              pure $ Yudhishthira.RunKaalChakraJobRes {eventId = Just eventId, tags = Nothing, users = Nothing, chakraBatchState = Yudhishthira.Continue req.batchDelayInSec, failedQueryName = Nothing, failureReason = Nothing, batchUsersCount = Just (length userIds - skippedUsers), skippedUsersCount = Just skippedUsers, failedQueries = Nothing}
    _ -> do
      usersAPIEntity <- forM batchedUserData $ \(DUserData.UserData {userId}) -> do
        kaalChakraEventUser h filteredTags mbAllTags eventId defaultUserDataMap now noLoadedUsers userId
      let tagsAPIEntity = mkTagAPIEntity <$> filteredTags
      pure $ Yudhishthira.RunKaalChakraJobRes {eventId = Just eventId, tags = Just tagsAPIEntity, users = Just usersAPIEntity, chakraBatchState = Yudhishthira.Completed, failedQueryName = Nothing, failureReason = Nothing, batchUsersCount = Just (length batchedUserData), skippedUsersCount = Nothing, failedQueries = Nothing}
  endTime <- getCurrentTime
  let durationInSeconds = Time.nominalDiffTimeToSeconds $ diffUTCTime endTime startTime
  logInfo $ "User tags updated successfully in " <> show durationInSeconds <> " seconds; batches number: " <> show batchNumber
  pure res

data BatchFailures = BatchFailures
  { failedUsers :: Int,
    failedInARow :: Int
  }
  deriving (Show, Eq)

-- A few failed users are skipped. When many fail, the cause is shared (e.g. Redis is down), so the whole batch has to be retried.
-- The limit is 10% of the batch, but at least 5, so that one broken user cannot fail a small last batch.
shouldFailBatch :: Int -> BatchFailures -> Bool
shouldFailBatch totalUsers BatchFailures {..} =
  failedInARow >= 20
    || failedUsers > max 5 (totalUsers `div` 10)
    || (totalUsers > 1 && failedUsers >= totalUsers)

-- The scheduler's lock on a running job expires after 30 minutes, and then a second copy of the job can start.
-- Retries can make a batch slow, so it has to stop before that. Users who are already tagged are quick on the next try.
maxTagBatchDuration :: NominalDiffTime
maxTagBatchDuration = 25 * 60

-- Small, because a tag that something else changes between our read and our save gets overwritten.
usersInGroup :: Int
usersInGroup = 50

-- Loads users in small groups, tags them one by one and returns how many were skipped because of an error.
-- Throws when the batch as a whole should be retried.
tagBatchUsers ::
  MonadFlow m =>
  UTCTime ->
  [Id Yudhishthira.User] ->
  ([Id Yudhishthira.User] -> m loaded) ->
  (loaded -> Id Yudhishthira.User -> m ()) ->
  m Int
tagBatchUsers batchStartedAt userIds loadGroup tagUser = do
  finalFailures <- foldlM tagGroup (BatchFailures 0 0) (chunksOf usersInGroup userIds)
  pure finalFailures.failedUsers
  where
    totalUsers = length userIds

    tagGroup failures groupUserIds = do
      loaded <- loadGroup groupUserIds
      foldlM (tagOne loaded) failures groupUserIds

    tagOne loaded BatchFailures {failedUsers, failedInARow} userId = do
      now <- getCurrentTime
      when (diffUTCTime now batchStartedAt > maxTagBatchDuration) $
        throwError $ InternalError $ "Update tags batch ran for too long; users in batch: " <> show totalUsers
      -- try does not catch async exceptions, so the server can still shut down
      try @_ @SomeException (tagUser loaded userId) >>= \case
        Right () -> pure BatchFailures {failedUsers, failedInARow = 0}
        Left err -> do
          logError $ "Could not update tags, skipping user: userId: " <> userId.getId <> "; error: " <> show err
          let newFailures = BatchFailures {failedUsers = failedUsers + 1, failedInARow = failedInARow + 1}
          when (shouldFailBatch totalUsers newFailures) $
            throwError $ InternalError $ "Too many users failed in update tags batch: " <> show newFailures.failedUsers <> " of " <> show totalUsers <> "; last error: " <> show err
          pure newFailures

-- User data and old tags of a group of users, by user id. kaalChakraEventUser reads a user who is missing here from the database.
data LoadedUsers = LoadedUsers
  { userDataRows :: M.Map (Id Yudhishthira.User) [DUserData.UserData],
    oldTags :: M.Map (Id Yudhishthira.User) [Yudhishthira.TagNameValueExpiry]
  }

noLoadedUsers :: LoadedUsers
noLoadedUsers = LoadedUsers M.empty M.empty

-- Reads the user data and old tags of a group of users at once.
-- If a read fails, this returns noLoadedUsers, and kaalChakraEventUser then reads each user alone.
loadUsers :: BeamFlow m r => Handle m action -> Id Yudhishthira.Event -> [Id Yudhishthira.User] -> m LoadedUsers
loadUsers h eventId userIds =
  handle (\(err :: SomeException) -> logWarning ("Could not read a group of users at once, each user will be read alone: " <> show err) $> noLoadedUsers) $ do
    userData <- QUserDataE.findAllByUserIdsAndEventId userIds eventId
    tags <- h.getUserTagsBatch userIds
    pure
      LoadedUsers
        { userDataRows = M.fromListWith (<>) $ userData <&> \row -> (row.userId, [row]),
          oldTags = M.fromList tags
        }

-- For short problems, like a busy Redis connection pool: up to 4 tries. The last error is thrown.
withRetries :: MonadFlow m => Text -> m a -> m a
withRetries description action = go [200, 1000, 3000]
  where
    go [] = action
    go (delay : restDelays) =
      try @_ @SomeException action >>= \case
        Right res -> pure res
        Left err -> do
          logWarning $ description <> " failed, trying again: " <> show err
          threadDelayMilliSec delay
          go restDelays

-- Runs every item once, and only then tries the failed ones again, after each of the given delays.
-- Returns the results, and the items that failed every time with their last error.
runEachWithRetries :: Monad m => (delay -> m ()) -> [delay] -> (a -> m (Either err b)) -> [a] -> m ([b], [(a, err)])
runEachWithRetries wait delays run items = do
  attempts <- forM items $ \item -> (item,) <$> run item
  let results = [res | (_, Right res) <- attempts]
      failures = [(item, err) | (item, Left err) <- attempts]
  case delays of
    delay : restDelays | not (null failures) -> do
      wait delay
      (laterResults, stillFailing) <- runEachWithRetries wait restDelays run (fst <$> failures)
      pure (results <> laterResults, stillFailing)
    _ -> pure (results, failures)

-- Rules read query data with {"var": "queryName.field"}. Every text in the rule is checked, because some operations take
-- the name without "var". A "var" whose name is not a plain text cannot be understood, so it counts as using the queries.
ruleUsesQueries :: [Text] -> A.Value -> Bool
ruleUsesQueries [] _ = False
ruleUsesQueries queryNames rule = go rule
  where
    go = \case
      A.String text -> any (\queryName -> text == queryName || (queryName <> ".") `T.isPrefixOf` text) queryNames
      A.Array values -> any go values
      A.Object obj -> any (\(key, value) -> (T.dropWhileEnd (== '\'') (A.toText key) == "var" && not (hasPlainName value)) || go value) (A.toList obj)
      _ -> False

    hasPlainName = \case
      A.String name -> not (T.null name)
      A.Array values | Just (A.String name) <- values V.!? 0 -> not (T.null name)
      _ -> False

-- True when the query pages over its final rows, so that nothing can follow an empty page. A query that pages inside a
-- subquery and filters afterwards can return an empty page in the middle, and has to be asked in every batch.
emptyPageMeansFinished :: Text -> Bool
emptyPageMeansFinished queryText =
  "limit {limit} offset {offset}" `T.isSuffixOf` normalizedText
    && T.count "{offset}" normalizedText == 1
    && not ("union" `T.isInfixOf` normalizedText)
  where
    normalizedText = T.strip . T.dropWhileEnd (\c -> c == ';' || Char.isSpace c) . T.unwords . T.words $ T.toLower queryText

data ChakraBatchedUserData = ChakraBatchedUserData
  { userIds :: S.Set (Id Yudhishthira.User),
    chakraBatchState :: Yudhishthira.ChakraBatchState,
    stopReason :: Maybe Text,
    failedQueries :: [Text]
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

fetchUserDataBatch ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, CacheFlow m r) =>
  Handle m action ->
  Yudhishthira.RunKaalChakraJobReq ->
  Id Yudhishthira.Event ->
  [Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries] ->
  Int ->
  m ChakraBatchedUserData
fetchUserDataBatch h req eventId chakraQueries batchNumber = do
  logInfo $ "Running batch: " <> show batchNumber
  when (req.usersInBatch < 1) $ throwError (InvalidRequest "Quantity of users in batch should be more than 0")

  -- 1. Separate queries by type (only run Redis path for queryType == Just REDIS, not for Nothing)
  -- Queries given up on in an earlier batch are not run again: their data would be incomplete anyway
  earlierFailedQueries <- getFailedQueries h.merchantId h.merchantOperatingCityId eventId
  -- Queries that already returned their last page have nothing for this batch
  finishedQueries <- getFinishedQueries h.merchantId h.merchantOperatingCityId eventId
  let workingQueries = filter (\q -> q.queryName `notElem` (earlierFailedQueries <> finishedQueries)) chakraQueries
      (clickhouseQueries, nonClickhouseQueries) = partition (\q -> q.queryType == Just YT.CLICKHOUSE) workingQueries
      redisQueries = filter (\q -> q.queryType == Just YT.REDIS) nonClickhouseQueries
  logInfo $
    "Chakra batch " <> show batchNumber <> ": ClickHouse queries=" <> show (length clickhouseQueries)
      <> ", Redis queries="
      <> show (length redisQueries)
      <> if null redisQueries then " (no Redis queries; check query_type=REDIS in DB)" else ""

  -- 2. Execute ClickHouse queries first (to get userIds)
  let limit = Yudhishthira.QLimit req.usersInBatch
  let offset = Yudhishthira.QOffset $ batchNumber * req.usersInBatch
  let template = Template.Template {limit, offset, usersSet = req.usersSet, merchantOperatingCityId = h.merchantOperatingCityId}

  (clickhouseResults, clickhouseFailures) <- runQueries clickhouseQueries $ \chakraQuery -> runQueryRequestTemplate chakraQuery template
  -- When every ClickHouse query fails there are no users, so the whole batch has to be tried again
  case clickhouseFailures of
    (_, err) : _ | null clickhouseResults && null finishedQueries -> throwM err
    _ -> pure ()

  -- 3. Extract userIds from ClickHouse results
  let userIds = S.toList $ extractUserIdsFromClickHouseResults clickhouseResults
  when (null clickhouseQueries && null finishedQueries && not (null redisQueries)) $
    logError "No ClickHouse queries: Redis queries will run with 0 userIds; need at least one ClickHouse query to define cohort"

  -- 4. Execute Redis queries using extracted userIds
  (redisResults, redisFailures) <- runQueries redisQueries $ \chakraQuery -> do
    queryResultObjects <- runRedisQueryRequest chakraQuery userIds
    pure ChakraQueryResult {queryName = chakraQuery.queryName, queryText = chakraQuery.queryText, queryResultObjects}

  let newFailedQueries = fst <$> (clickhouseFailures <> redisFailures) <&> (.queryName)
      failedQueries = earlierFailedQueries <> newFailedQueries
      failedQueriesReason
        | null failedQueries = Nothing
        | otherwise = Just $ "Completed without the queries that kept failing: " <> T.intercalate ", " failedQueries
  unless (null newFailedQueries) $ do
    logError $ "Giving up on chakra queries for the rest of this run: " <> T.intercalate ", " newFailedQueries <> "; batch: " <> show batchNumber
    saveFailedQueries h.merchantId h.merchantOperatingCityId eventId failedQueries

  let newFinishedQueries = [q.queryName | q <- clickhouseQueries, emptyPageMeansFinished q.queryText, res <- clickhouseResults, res.queryName == q.queryName, isEmptyQueryResult res]
  unless (isTestRunAction req.action || null newFinishedQueries) $ do
    logInfo $ "Chakra queries finished: " <> T.intercalate ", " newFinishedQueries <> "; batch: " <> show batchNumber
    saveFinishedQueries h.merchantId h.merchantOperatingCityId eventId newFinishedQueries

  -- 5. Combine ClickHouse and Redis results
  let allResults = clickhouseResults ++ redisResults

  -- 6. Continue with existing logic
  let notEmptyResults = filter (\res -> not (null res.queryResultObjects)) allResults
  case notEmptyResults of
    [] -> do
      logError $ "Got empty result for the batchNumber:" <> show batchNumber <> ", chakra successfully finished, rescheduling for the next chakra"
      pure $ ChakraBatchedUserData S.empty Yudhishthira.Completed failedQueriesReason failedQueries
    _ -> do
      if batchNumber > req.maxBatches
        then do
          logError $ "Exceeded number of batched, reached:" <> show batchNumber <> ", finishing job"
          pure $ ChakraBatchedUserData S.empty Yudhishthira.Completed (Just . T.intercalate "; " $ ("Stopped at maxBatches = " <> show req.maxBatches <> "; users from this batch onward were not fetched") : maybeToList failedQueriesReason) failedQueries
        else do
          userDataList <- buildUserDataList req.chakra eventId batchNumber notEmptyResults
          -- an earlier try of this batch may have saved some of its rows; a user with two rows would get no tags
          QUserDataE.deleteByEventIdAndBatchNumber eventId batchNumber
          QUserDataE.createManyInBulk userDataList
          let newUserIds = S.fromList $ userDataList <&> (.userId)
          pure $ ChakraBatchedUserData newUserIds (Yudhishthira.Continue req.batchDelayInSec) Nothing failedQueries
  where
    -- A dashboard RUN is a test by a person who wants to see the error at once, so there nothing is retried or left out.
    runQueries queries getResults = case req.action of
      Yudhishthira.RUN -> (,[]) <$> mapM (runQuery getResults) queries
      Yudhishthira.SCHEDULE _ -> runEachWithRetries threadDelaySec [5, 15, 30, 60] (try @_ @SomeException . runQuery getResults) queries

    runQuery getResults chakraQuery =
      withChakraQueryMetric req.chakra chakraQuery isEmptyQueryResult $ do
        queryResults :: ChakraQueryResult <- getResults chakraQuery
        objects <-
          if req.parseQueryResults
            then parseQueryResultOrFail chakraQuery queryResults.queryResultObjects
            else pure queryResults.queryResultObjects
        -- checked here, so that rows without a user count as a failure of this query and not of the batch
        mapM_ parseUserId objects
        pure $ queryResults{queryResultObjects = objects}

-- Rows came back but none matched the declared results; failing here keeps a broken query from looking like the end of the data
parseQueryResultOrFail :: (MonadThrow m, Log m) => Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries -> [A.Object] -> m [A.Object]
parseQueryResultOrFail chakraQuery objects = do
  parsedObjects <- Parse.parseQueryResult chakraQuery objects
  when (null parsedObjects && not (null objects)) $
    throwError $ InvalidRequest $ "All " <> show (length objects) <> " rows of query " <> chakraQuery.queryName <> " failed to parse against its declared results; check the result names and types"
  pure parsedObjects

kaalChakraEventUser ::
  forall m r action.
  (BeamFlow m r, Monad m, Log m, Read action, Show action) =>
  Handle m action ->
  [DNTv2.NammaTagV2] ->
  Maybe [DNTv2.NammaTagV2] ->
  Id Yudhishthira.Event ->
  [Parse.DefaultDataMap] ->
  UTCTime ->
  LoadedUsers ->
  Id Yudhishthira.User ->
  m Yudhishthira.RunKaalChakraJobResForUser
kaalChakraEventUser h filteredTags mbAllTags eventId defaultUserDataMap now loadedUsers userId = withLogTag ("UserId-" <> userId.getId) do
  userDataList <- case M.lookup userId loadedUsers.userDataRows of
    Just rows -> pure rows
    Nothing -> withRetries "Reading user data" $ QUserData.findAllByUserIdAndEventId userId eventId
  -- Skip current user instead of throwing error
  let eUserData = do
        userData <- foldlM appendUserDataValue (A.Object A.empty) $ userDataList <&> (.userDataValue)
        case userData of
          A.Object userDataObj -> pure . first A.Object $ Parse.appendDefaultValues userId userDataObj defaultUserDataMap
          _ -> Left $ "Object expected in user data: " <> show userData -- should never occur because appendUserDataValue always returns Object
  (userDataValue, tagValuesTuple) <- case eUserData of
    Right (userDataValue, accQueries) -> do
      unless (null accQueries) $ do
        logDebug $ "Used default objects for userId: " <> show userId <> "; query names: " <> show accQueries

      logDebug $ "Processing tags for userId: " <> show userId <> "; userData: " <> show userDataValue

      let eTagValuesTuple = applyRule userId userDataValue <$> filteredTags
      -- Skip current tag for current user instead of throwing error
      tagValuesTuple <- (catMaybes <$>) $
        forM eTagValuesTuple $ \case
          Right tagValueTuple@(t, v) -> do
            logDebug $ "User " <> show userId <> ": Tag " <> show t.name <> " calculated as " <> show v
            pure $ Just tagValueTuple
          Left err -> do
            logDebug $ "User " <> show userId <> ": Tag Rule Failed -> " <> err
            logError err
            pure Nothing
      pure (userDataValue, tagValuesTuple)
    Left err -> do
      logError err
      pure (A.Object A.empty, [])

  -- The new tags and their actions for the given old tags. Nothing: no tag got a value, so only the expiry is updated.
  let calculateTags mbTags
        | null tagValuesTuple = Right Nothing
        | otherwise = Just <$> updateUserTagValues userId tagValuesTuple mbTags now
      wouldSave mbTags =
        let mbNewTags = case calculateTags mbTags of
              Right (Just (newTags, _)) -> Just newTags
              _ -> mbAllTags >> mbTags
         in maybe False (\newTags -> Just (showRawTags $ mkFinalTags now mbAllTags newTags) /= (showRawTags <$> mbTags)) mbNewTags
  -- The group read can be minutes old. If it leads to a write, the tags are read again, so that the write does not undo
  -- a change made in between, like NewUser#No.
  mbOldTagsText <- case M.lookup userId loadedUsers.oldTags of
    Just tags | not (wouldSave (Just tags)) -> pure $ Just tags
    _ -> withRetries "Reading user tags" $ h.getUserTags userId
  logDebug $ "Old tags of userId: " <> show userId <> ": " <> show mbOldTagsText

  finalTagsText <- case calculateTags mbOldTagsText of
    Right (Just (updTagsText, actionDataList)) -> do
      logDebug $ "User " <> show userId <> ": Final New Tags List -> " <> show updTagsText
      updateUserTagsWithExtraAction h userId now mbAllTags mbOldTagsText (Just updTagsText) $ do
        forM_ actionDataList $ \actionData -> do
          runTagAction h userId actionData
    Right Nothing -> do
      logDebug ("No tags should be applied for current user: " <> show userId)
      updateUserTagsExpiry h userId now mbAllTags mbOldTagsText
    -- Skip current user instead of throwing error
    Left err -> do
      logError err
      updateUserTagsExpiry h userId now mbAllTags mbOldTagsText
  pure $ mkRunKaalChakraJobResForUser userId userDataValue mbOldTagsText finalTagsText

updateUserTagsExpiry ::
  MonadFlow m =>
  Handle m action ->
  Id Yudhishthira.User ->
  UTCTime ->
  Maybe [DNTv2.NammaTagV2] ->
  Maybe [Yudhishthira.TagNameValueExpiry] ->
  m (Maybe [Yudhishthira.TagNameValueExpiry])
updateUserTagsExpiry _ _ _ Nothing mbOldTagsText = logDebug "User tags expiry updated only in DailyUpdateTag job" >> pure mbOldTagsText
updateUserTagsExpiry h userId now (Just allTags) mbOldTagsText =
  updateUserTagsWithExtraAction h userId now (Just allTags) mbOldTagsText mbOldTagsText (pure ())

updateUserTagsWithExtraAction ::
  MonadFlow m =>
  Handle m action ->
  Id Yudhishthira.User ->
  UTCTime ->
  Maybe [DNTv2.NammaTagV2] ->
  Maybe [Yudhishthira.TagNameValueExpiry] ->
  Maybe [Yudhishthira.TagNameValueExpiry] ->
  m () ->
  m (Maybe [Yudhishthira.TagNameValueExpiry])
updateUserTagsWithExtraAction h userId now mbAllTags mbOldTagsText mbNewTagsText extraAction = do
  when (isNothing mbAllTags) $ do
    logDebug "User tags expiry updated only in DailyUpdateTag job"
  let mbFinalTagsText = mkFinalTags now mbAllTags <$> mbNewTagsText
  -- compare raw String, because we need to update changed value in db, even if only expiry changed
  if (showRawTags <$> mbFinalTagsText) /= (showRawTags <$> mbOldTagsText)
    then do
      -- Nothing means that user not found, so no actions required
      whenJust mbFinalTagsText $ \finalTagsText -> do
        -- retried here and not only with the batch: a half-done update has already saved the tags on the person, so the next batch try would see no change and skip the rest
        withRetries "Updating user tags" $ h.updateUserTags userId finalTagsText
        extraAction
    else logDebug $ "Tags did not changed for current user: " <> show userId
  pure mbFinalTagsText

-- The tags as they are saved: without the expired ones, and with an expiry where one is missing
mkFinalTags ::
  UTCTime ->
  Maybe [DNTv2.NammaTagV2] ->
  [Yudhishthira.TagNameValueExpiry] ->
  [Yudhishthira.TagNameValueExpiry]
mkFinalTags now mbAllTags = addExpiryIfNotPresent now mbAllTags . filterExpiredTags' now

-- backfilling: here we make sure that expiry is present for all tags, and add it if not present
-- it will work for all users with userData in DailyUpdateTag job
addExpiryIfNotPresent ::
  UTCTime ->
  Maybe [DNTv2.NammaTagV2] ->
  [Yudhishthira.TagNameValueExpiry] ->
  [Yudhishthira.TagNameValueExpiry]
addExpiryIfNotPresent _now Nothing oldTags = oldTags
addExpiryIfNotPresent now (Just allNammaTags) oldTags =
  oldTags <&> \tagValue ->
    if isNothing (parseTagExpiry tagValue)
      then fromMaybe tagValue $ do
        tagName <- parseTagName tagValue
        nammaTag <- find (\nammaTag -> Yudhishthira.TagName nammaTag.name == tagName) allNammaTags
        tagValidity <- nammaTag.validity
        pure $ addTagExpiry (removeTagExpiry tagValue) (Just tagValidity) now
      else tagValue

-- action would not run if tag expired, only when tag was changed by rule engine
runTagAction ::
  forall m action.
  (MonadFlow m, Read action, Show action) =>
  Handle m action ->
  Id Yudhishthira.User ->
  ActionData ->
  m ()
runTagAction h userId actionData = do
  let tagName = Yudhishthira.TagName actionData.tag.name
  let tagValueNew = actionData.tagValueNew
  -- here we do not run action if expiry changed, only if tag value changed
  if (compareTagNameValue actionData.tagNameValueNew <$> actionData.tagNameValueOld) == Just True
    then logDebug $ "Tag " <> show tagName <> " did not changed for user; skipping."
    else whenJust actionData.tag.actionEngine $ \tagActionEngine -> do
      case forM actionData.tagNameValueOld (parseTagValueFromText actionData.tag) of
        Left err -> do
          logError $ "Could not parse old tag value: tagName: " <> show tagName <> "; tagValue: " <> show actionData.tagNameValueOld <> "; error: " <> show err <> "; skipping."
        Right mbTagValueOld -> do
          let actionDataObject = mkActionDataObject tagValueNew mbTagValueOld
          let eTagActionObj = JsonLogic.jsonLogicEither tagActionEngine actionDataObject
          case eTagActionObj of
            Left err -> do
              logError $ "Could not apply extra tag action rule to data: tagName: " <> show tagName <> "; data: " <> show actionDataObject <> "; error: " <> show err <> "; skipping."
            Right (A.String actionTxt) -> case readMaybe @action (T.unpack actionTxt) of
              Just action -> do
                logInfo $ "Run extra tag action: tagName: " <> show tagName <> "; action: " <> show action <> "; tagValueOld: " <> show mbTagValueOld <> "; tagValueNew: " <> show tagValueNew
                handle (errHandler action) $
                  h.action userId (Just action) actionTxt
              Nothing -> do
                logError $ "Could not parse action: tagName: " <> show tagName <> "; action: " <> actionTxt <> "; tagValueOld: " <> show mbTagValueOld <> "; tagValueNew: " <> show tagValueNew <> "; skipping."
                h.action userId Nothing actionTxt
            Right A.Null ->
              logInfo $ "Empty extra tag action determined: tagName:" <> show tagName <> "; tagValueOld: " <> show mbTagValueOld <> "; tagValueNew: " <> show tagValueNew
            Right val -> do
              -- only String or Null value supported for now, we can add Array later
              logError $ "String or Null expected for extra tag action: tagName: " <> show tagName <> "; data: " <> show val <> "; skipping."
  where
    errHandler action exc = logError $ "Extra tag action " <> show action <> " interrupted with error: " <> show @Text @SomeException exc

mkActionDataObject :: Yudhishthira.TagValue -> Maybe Yudhishthira.TagValue -> A.Value
mkActionDataObject tagValueNew mbTagValueOld = do
  A.object ["newValue" A..= convertTagValueToJSON tagValueNew, "oldValue" A..= (convertTagValueToJSON <$> mbTagValueOld)]

appendUserDataValue :: A.Value -> A.Value -> Either Text A.Value
appendUserDataValue (A.Object obj1) (A.Object obj2) | null (A.intersection obj1 obj2) = Right $ A.Object (A.union obj1 obj2)
appendUserDataValue (A.Object obj1) (A.Object obj2) = Left $ "User data for the same user should not intersect: object1: " <> show obj1 <> "; object2: " <> show obj2 <> "; skipping."
appendUserDataValue (A.Object _) val2 = Left $ "User data should be object: " <> show val2 <> "; skipping."
appendUserDataValue val1 _ = Left $ "User data should be object: " <> show val1 <> "; skipping."

mkTagAPIEntity :: DNTv2.NammaTagV2 -> Yudhishthira.TagAPIEntity
mkTagAPIEntity DNTv2.NammaTagV2 {..} = Yudhishthira.TagAPIEntity {..}

mkRunKaalChakraJobResForUser ::
  Id Yudhishthira.User ->
  A.Value ->
  Maybe [Yudhishthira.TagNameValueExpiry] ->
  Maybe [Yudhishthira.TagNameValueExpiry] ->
  Yudhishthira.RunKaalChakraJobResForUser
mkRunKaalChakraJobResForUser userId userDataValue userOldTags userUpdatedTags = do
  Yudhishthira.RunKaalChakraJobResForUser {..}

applyRule ::
  Id Yudhishthira.User ->
  A.Value ->
  DNTv2.NammaTagV2 ->
  Either Text (DNTv2.NammaTagV2, Yudhishthira.TagValue)
applyRule userId userDataValue tag = case tag.rule of
  Yudhishthira.RuleEngine logic -> do
    let eTagValueObj = JsonLogic.jsonLogicEither logic userDataValue
    case eTagValueObj of
      Left err -> do
        Left $ "Could not apply rule to data: userId: " <> show userId <> "; tag: " <> show tag.name <> "; data: " <> show userDataValue <> "; error: " <> show err <> "; skipping."
      Right tagValueObj -> do
        case parseTagValue tagValueObj tag.possibleValues of
          Nothing -> Left $ "Value is not allowed: " <> show tagValueObj <> "; userId: " <> show userId <> "; tag: " <> tag.name <> "; skipping."
          Just tagValue -> Right (tag, tagValue)
  Yudhishthira.LLM _ -> Left $ "LLM is not implemented: tag: " <> tag.name <> "; skipping."

type TagsMap = M.Map Yudhishthira.TagName

updateUserTagValues ::
  Id Yudhishthira.User ->
  [(DNTv2.NammaTagV2, Yudhishthira.TagValue)] ->
  Maybe [Yudhishthira.TagNameValueExpiry] ->
  UTCTime ->
  Either Text ([Yudhishthira.TagNameValueExpiry], [ActionData])
updateUserTagValues userId _ Nothing _ = Left $ "User with userId: " <> show userId <> " did not found; skipping."
updateUserTagValues userId updatedTags (Just oldTagsText) now = do
  oldTagsMap <- (M.fromList <$>) $
    forM oldTagsText $ \oldTagText -> do
      case parseTagName oldTagText of
        Nothing -> Left $ "Could not parse tag name: " <> show oldTagText <> "; userId: " <> show userId <> "; skipping."
        Just oldTagName -> Right (oldTagName, oldTagText)
  let (updTagsMap, actionDataMap) = foldl foldFunc (oldTagsMap, M.empty :: TagsMap ActionData) updatedTags
  Right (snd <$> M.toList updTagsMap, snd <$> M.toList actionDataMap)
  where
    foldFunc ::
      (TagsMap Yudhishthira.TagNameValueExpiry, TagsMap ActionData) ->
      (DNTv2.NammaTagV2, Yudhishthira.TagValue) ->
      (TagsMap Yudhishthira.TagNameValueExpiry, TagsMap ActionData)
    foldFunc (tagNameValueMapOld, actionDataMapOld) (tag, tagValueNew) = do
      let tagName = Yudhishthira.TagName tag.name
          tagNameValueOld = M.lookup tagName tagNameValueMapOld
          tagNameValueNew = mkTagNameValueExpiry tagName tagValueNew tag.validity now
          tagNameValueMapNew = M.insert tagName tagNameValueNew tagNameValueMapOld
          actionData = ActionData {tag, tagValueNew, tagNameValueNew, tagNameValueOld}
          actionDataMapNew = M.insert tagName actionData actionDataMapOld
      (tagNameValueMapNew, actionDataMapNew)

data ActionData = ActionData
  { tag :: DNTv2.NammaTagV2,
    tagValueNew :: Yudhishthira.TagValue,
    tagNameValueNew :: Yudhishthira.TagNameValueExpiry,
    tagNameValueOld :: Maybe Yudhishthira.TagNameValueExpiry -- only if it was present earlier
  }
  deriving (Show)

parseTagValue :: A.Value -> Yudhishthira.TagValues -> Maybe Yudhishthira.TagValue
parseTagValue (A.String txt) possibleValues = case possibleValues of
  Yudhishthira.Tags possibleTxt | txt `elem` possibleTxt -> Just $ Yudhishthira.TextValue txt
  Yudhishthira.Tags _ -> Nothing
  Yudhishthira.AnyText -> Just $ Yudhishthira.TextValue txt
  Yudhishthira.Range minDouble maxDouble -> case readMaybe @Double (T.unpack txt) of
    Just d | d >= minDouble && d <= maxDouble -> Just $ Yudhishthira.NumberValue d
    _ -> Nothing
parseTagValue (A.Number sci) possibleValues = do
  let d = toRealFloat sci
  case possibleValues of
    Yudhishthira.Range minDouble maxDouble | d >= minDouble && d <= maxDouble -> Just $ Yudhishthira.NumberValue d
    _ -> Nothing
parseTagValue (A.Array arr') _ = Yudhishthira.ArrayValue <$> mapM extractText (toList arr') -- Add possible value checks
parseTagValue _ _ = Nothing

-- inverse conversion for parseTagValue
convertTagValueToJSON :: Yudhishthira.TagValue -> A.Value
convertTagValueToJSON (Yudhishthira.TextValue txt) = A.String txt
convertTagValueToJSON (Yudhishthira.NumberValue d) = A.Number $ fromFloatDigits @Double d
convertTagValueToJSON (Yudhishthira.ArrayValue arr') = A.Array $ V.fromList $ A.String <$> arr'

extractText :: A.Value -> Maybe Text
extractText (A.String txt) = Just txt
extractText _ = Nothing

buildUserDataList ::
  (MonadFlow m) =>
  Yudhishthira.Chakra ->
  Id Yudhishthira.Event ->
  Int ->
  [ChakraQueryResult] ->
  m [DUserData.UserData]
buildUserDataList chakra eventId batchNumber chakraQueriesResults = do
  queryResultsMapping :: [(Id Yudhishthira.User, Text, A.Object)] <-
    (concat <$>) $
      forM chakraQueriesResults $ \ChakraQueryResult {queryName, queryResultObjects} -> do
        forM queryResultObjects $ \chakraQueryResultForUser -> do
          userId <- parseUserId chakraQueryResultForUser
          pure (userId, queryName, chakraQueryResultForUser)
  let userIds = nub $ map (\(userId, _, _) -> userId) queryResultsMapping

  forM userIds $ \userId -> do
    let queryResultsForUser = filter (\(userId', _, _) -> userId' == userId) queryResultsMapping
    let userDataValue = A.Object $ A.fromList $ queryResultsForUser <&> \(_userId, queryName, obj) -> A.fromText queryName A..= obj
    id <- generateGUID
    now <- getCurrentTime
    pure $ DUserData.UserData {id, chakra, eventId, batchNumber, userDataValue, userId, createdAt = now, updatedAt = now}

parseUserId :: (MonadThrow m, Log m) => A.Object -> m (Id Yudhishthira.User)
parseUserId obj = do
  let mbUserId = flip A.parseMaybe obj $ \obj' ->
        obj' A..: A.fromText userIdField
  mbUserId & fromMaybeM (InternalError $ "userId not found in chakra query response: " <> show obj)

data ChakraQueryResult = ChakraQueryResult
  { queryName :: Text,
    queryText :: Text,
    queryResultObjects :: [A.Object]
  }

isEmptyQueryResult :: ChakraQueryResult -> Bool
isEmptyQueryResult queryResult = null queryResult.queryResultObjects

-- Runs the query the way the job would and rejects it when a returned row does not fit the declared results
validateChakraQueryForSave ::
  (CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, CacheFlow m r) =>
  Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries ->
  Template.Template ->
  m ()
validateChakraQueryForSave chakraQuery template = do
  queryResult <- runQueryRequestTemplate chakraQuery template
  case mapM (Parse.parseQueryResultObject chakraQuery) queryResult.queryResultObjects of
    -- The parse error quotes result values, so it stays in the logs.
    Left err -> do
      logError err
      throwError $ InvalidRequest $ "Chakra query " <> show chakraQuery.queryName <> " returned results that could not be parsed; see server logs"
    Right _ -> pure ()

runQueryRequestTemplate ::
  (CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, CacheFlow m r) =>
  Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries ->
  Template.Template ->
  m ChakraQueryResult
runQueryRequestTemplate chakraQuery template = do
  let queryType = fromMaybe YT.CLICKHOUSE chakraQuery.queryType
  case queryType of
    YT.CLICKHOUSE -> do
      case Template.replaceTemplateUnits (Template.RawQuery chakraQuery.queryText) template of
        Right (Template.RawQuery rawQuery) -> do
          res <- runClickhouseQueryRequest chakraQuery{Lib.Yudhishthira.Types.ChakraQueries.queryText = rawQuery}
          pure
            ChakraQueryResult
              { queryName = chakraQuery.queryName,
                queryText = rawQuery,
                queryResultObjects = res
              }
        Left err -> throwError $ InvalidRequest err
    YT.REDIS -> do
      -- Redis queries don't use template system - they're handled in fetchUserDataBatch
      throwError $ InvalidRequest "Redis queries should be handled in fetchUserDataBatch"

runClickhouseQueryRequest ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries ->
  m [A.Object]
runClickhouseQueryRequest queryRequest = do
  logDebug $ "Run ClickHouse query request: name:" <> show queryRequest.queryName <> "; raw query: '" <> queryRequest.queryText <> "'"
  whenJust (chakraQueryProblem queryRequest.queryText) $ \problem ->
    throwError $ InvalidRequest $ "Chakra query rejected: " <> problem
  eQueryResult :: Either String [A.Object] <- CH.runRawQuery (Proxy @CH.APP_SERVICE_CLICKHOUSE) $ CH.RawQuery $ T.unpack queryRequest.queryText
  case eQueryResult of
    Right queryResult -> do
      checkForMissingFieldsInQueryResponse (queryRequest.queryResults <&> (.resultName)) queryResult
      pure queryResult
    -- ClickHouse error text can carry data the query pulled out, so it stays in the logs.
    Left err -> do
      logError $ "ClickHouse chakra query " <> show queryRequest.queryName <> " failed: " <> T.pack err <> "; query: " <> queryRequest.queryText
      throwError (InvalidRequest $ "Error while running ClickHouse query " <> show queryRequest.queryName <> "; see server logs")

-- | Static checks before a chakra query reaches ClickHouse. Chakra queries are free-form SQL written in
-- the dashboard and run with the app's ClickHouse credentials, so they are held to one read statement that
-- cannot call out of the cluster or read ClickHouse's own system tables. These are text checks, not a
-- parser; the real sandbox is a read-only ClickHouse user with table functions disabled.
chakraQueryProblem :: Text -> Maybe Text
chakraQueryProblem queryText
  | not (startsWithKeyword "select" || startsWithKeyword "with") = Just "only a single SELECT (or WITH ... SELECT) statement is allowed"
  | T.any (== ';') (T.dropWhileEnd (\c -> c == ';' || Char.isSpace c) normalisedSql) = Just "only a single statement is allowed"
  | Just fn <- find (`isFollowedBy` '(') forbiddenTableFunctions = Just $ "table function " <> fn <> "() is not allowed"
  | "system" `isFollowedBy` '.' = Just "system tables are not allowed"
  | "into outfile" `T.isInfixOf` T.unwords (T.words normalisedSql) = Just "INTO OUTFILE is not allowed"
  | otherwise = Nothing
  where
    -- Lower-cased, comments removed and identifier quotes dropped, so `url`( or /**/ can't hide a name.
    normalisedSql = T.strip . T.toLower . T.filter (\c -> c /= '`' && c /= '"') $ stripSqlComments queryText
    isIdentChar c = Char.isAlphaNum c || c == '_'
    startsWithKeyword kw = case T.stripPrefix kw (T.dropWhile (\c -> c == '(' || Char.isSpace c) normalisedSql) of
      Just rest -> maybe True (not . isIdentChar . fst) (T.uncons rest)
      Nothing -> False
    -- Whether the whole word @word@ appears followed (after optional spaces) by @nextChar@.
    isFollowedBy word nextChar = any matches (T.breakOnAll word normalisedSql)
      where
        matches (before, rest) =
          maybe True (not . isIdentChar . snd) (T.unsnoc before)
            && maybe False ((== nextChar) . fst) (T.uncons (T.dropWhile Char.isSpace (T.drop (T.length word) rest)))
    forbiddenTableFunctions =
      [ "url",
        "urlcluster",
        "remote",
        "remotesecure",
        "cluster",
        "clusterallreplicas",
        "s3",
        "s3cluster",
        "gcs",
        "hdfs",
        "hdfscluster",
        "azureblobstorage",
        "azureblobstoragecluster",
        "file",
        "filecluster",
        "input",
        "mysql",
        "postgresql",
        "mongodb",
        "redis",
        "sqlite",
        "jdbc",
        "odbc",
        "executable",
        "iceberg",
        "deltalake",
        "hudi"
      ]

stripSqlComments :: Text -> Text
stripSqlComments = T.pack . go . T.unpack
  where
    go ('-' : '-' : rest) = ' ' : go (dropWhile (/= '\n') rest)
    go ('/' : '*' : rest) = ' ' : go (afterBlock rest)
    go (c : rest) = c : go rest
    go [] = []
    afterBlock ('*' : '/' : rest) = rest
    afterBlock (_ : rest) = afterBlock rest
    afterBlock [] = []

-- Helper type for userId-key mapping
type UserIdKeyMapping = [(Id Yudhishthira.User, Text)]

-- Extract User IDs from ClickHouse Results
extractUserIdsFromClickHouseResults :: [ChakraQueryResult] -> S.Set (Id Yudhishthira.User)
extractUserIdsFromClickHouseResults results =
  S.fromList $ concatMap extractUserIdsFromResult results
  where
    extractUserIdsFromResult :: ChakraQueryResult -> [Id Yudhishthira.User]
    extractUserIdsFromResult ChakraQueryResult {queryResultObjects} =
      mapMaybe extractUserId queryResultObjects

    extractUserId :: A.Object -> Maybe (Id Yudhishthira.User)
    extractUserId obj = do
      userIdValue <- A.lookup (A.fromText userIdField) obj
      userIdText <- case userIdValue of
        A.String txt -> Just txt
        _ -> Nothing
      Just $ Id userIdText

-- Parse Redis Query Config
parseRedisQueryConfig :: Text -> Either Text YT.RedisQueryConfig
parseRedisQueryConfig queryText =
  case A.eitherDecode (encodeUtf8 queryText) of
    Left err -> Left $ "Failed to parse Redis query config: " <> T.pack err
    Right config -> Right config

-- Build Redis Keys with Mapping
buildRedisKeysWithMapping ::
  YT.RedisQueryConfig ->
  [Id Yudhishthira.User] ->
  (UserIdKeyMapping, [Text])
buildRedisKeysWithMapping config userIds =
  let mappings = map buildKeyMapping userIds
      keys = map snd mappings
   in (mappings, keys)
  where
    buildKeyMapping :: Id Yudhishthira.User -> (Id Yudhishthira.User, Text)
    buildKeyMapping userId =
      (userId, T.replace "{userId}" userId.getId config.key)

-- Group Keys by Redis Slot
groupKeysBySlot :: [Text] -> M.Map Int [Text]
groupKeysBySlot keys =
  foldl' insertKeyBySlot M.empty keys
  where
    insertKeyBySlot :: M.Map Int [Text] -> Text -> M.Map Int [Text]
    insertKeyBySlot acc key =
      let hashSlot = Redis.keyToSlot $ TE.encodeUtf8 key
          slot = fromIntegral hashSlot :: Int
       in M.insertWith (++) slot [key] acc

-- Chunks helper (if not available)
chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- Execute MGET Batch
executeMgetBatch ::
  (CacheFlow m r, MonadThrow m, Log m) =>
  Int ->
  M.Map Int [Text] ->
  m [Maybe BS.ByteString]
executeMgetBatch batchSize slotGroupedKeys = do
  -- Execute GET per slot, batching within each slot
  -- Since Redis.mget doesn't work with Hedis.withCrossAppRedis, we use multiple GET calls
  -- Collect all results from all slots and batches
  slotResultsList <- forM (M.toList slotGroupedKeys) $ \(_slot, keys) -> do
    let batches = chunksOf batchSize keys
    -- For each batch, execute GET for each key
    batchResultsList <- forM batches $ \batchKeys -> do
      -- Execute GET for each key in the batch using raw Redis commands
      forM batchKeys $ \key -> do
        -- Use Hedis.runHedis with Database.Redis.get to get raw ByteString
        Hedis.withCrossAppRedis . Hedis.readWithFallback "kaalChakraGet" isNothing $ Hedis.runHedis $ Redis.get (TE.encodeUtf8 key)
    -- batchResultsList is [[Maybe BS.ByteString]], concat to [Maybe BS.ByteString] for this slot
    pure $ concat batchResultsList

  -- slotResultsList is [[Maybe BS.ByteString]] (one list per slot), concat to [Maybe BS.ByteString]
  pure $ concat slotResultsList

-- Execute GET Single
executeGetSingle ::
  (CacheFlow m r, MonadThrow m, Log m) =>
  [Text] ->
  m [Maybe BS.ByteString]
executeGetSingle keys =
  forM keys $ \key -> Hedis.withCrossAppRedis . Hedis.readWithFallback "kaalChakraGet" isNothing $ Hedis.runHedis $ Redis.get (TE.encodeUtf8 key)

-- Execute HGET
executeHget ::
  (CacheFlow m r, MonadThrow m, Log m) =>
  Text ->
  Text ->
  m (Maybe BS.ByteString)
executeHget hashKey fieldName =
  Hedis.withCrossAppRedis . Hedis.readWithFallback "kaalChakraHget" isNothing $ Hedis.runHedis $ Redis.hget (TE.encodeUtf8 hashKey) (TE.encodeUtf8 fieldName)

-- Execute HGETALL
executeHgetall ::
  (CacheFlow m r, MonadThrow m, Log m) =>
  [Text] ->
  m [[(Text, BS.ByteString)]]
executeHgetall keys =
  forM keys $ \key -> do
    -- Use raw Redis hgetall command, Hedis.runHedis unwraps Either Reply
    result <- Hedis.withCrossAppRedis . Hedis.readWithFallback "kaalChakraHgetall" null $ Hedis.runHedis $ Redis.hgetall (TE.encodeUtf8 key)
    -- Convert [(BS.ByteString, BS.ByteString)] to [(Text, BS.ByteString)]
    pure $ map (\(k, v) -> (TE.decodeUtf8 k, v)) result

-- Execute SMEMBERS
executeSmembers ::
  (CacheFlow m r, MonadThrow m, Log m) =>
  [Text] ->
  m [[BS.ByteString]]
executeSmembers keys =
  forM keys $ \key -> Hedis.withCrossAppRedis . Hedis.readWithFallback "kaalChakraSmembers" null $ Hedis.runHedis $ Redis.smembers (TE.encodeUtf8 key)

-- Execute ZRANGE
executeZrange ::
  (CacheFlow m r, MonadThrow m, Log m) =>
  [Text] ->
  Int ->
  Int ->
  m [[BS.ByteString]]
executeZrange keys start stop =
  forM keys $ \key -> Hedis.withCrossAppRedis . Hedis.readWithFallback "kaalChakraZrange" null $ Hedis.runHedis $ Redis.zrange (TE.encodeUtf8 key) (fromIntegral start) (fromIntegral stop)

-- Parse window period type from config text (for SLIDING_WINDOW_COUNT).
-- TODO: TEMPORARY – remove with Chakra cancellation-rate SWC query. See docs/backend/chakra-cancellation-rate-plan.md
parseWindowPeriodType :: Text -> Either Text SWCTypes.PeriodType
parseWindowPeriodType "Minutes" = Right SWCTypes.Minutes
parseWindowPeriodType "Hours" = Right SWCTypes.Hours
parseWindowPeriodType "Days" = Right SWCTypes.Days
parseWindowPeriodType "Months" = Right SWCTypes.Months
parseWindowPeriodType "Years" = Right SWCTypes.Years
parseWindowPeriodType t = Left $ "Invalid windowPeriodType: " <> t <> ". Use Minutes, Hours, Days, Months or Years."

-- Execute SLIDING_WINDOW_COUNT: for each user, build base key and call SWC.getCurrentWindowCount,
-- return results as [Maybe ByteString] (JSON number) for formatRedisResults.
-- TODO: TEMPORARY – remove with Chakra cancellation-rate SWC query. See docs/backend/chakra-cancellation-rate-plan.md
executeSlidingWindowCount ::
  (CacheFlow m r, MonadThrow m, Log m, MonadFlow m) =>
  YT.RedisQueryConfig ->
  UserIdKeyMapping ->
  m [Maybe BS.ByteString]
executeSlidingWindowCount config userIdMapping = do
  period <- maybe (throwError $ InvalidRequest "SLIDING_WINDOW_COUNT requires windowPeriod") pure config.windowPeriod
  periodTypeText <- maybe (throwError $ InvalidRequest "SLIDING_WINDOW_COUNT requires windowPeriodType") pure config.windowPeriodType
  periodType <- either (throwError . InvalidRequest) pure $ parseWindowPeriodType periodTypeText
  let opts = SWCTypes.SlidingWindowOptions period periodType
  logInfo $
    "SLIDING_WINDOW_COUNT: keyTemplate=" <> config.key
      <> ", windowPeriod="
      <> show period
      <> ", windowPeriodType="
      <> periodTypeText
      <> ", usersCount="
      <> show (length userIdMapping)
  results <- forM (zip [1 :: Int ..] userIdMapping) $ \(idx, (userId, baseKey)) -> do
    count <- Hedis.withCrossAppRedis $ SWC.getCurrentWindowCount baseKey opts
    when (idx <= 3) $
      logDebug $
        "SLIDING_WINDOW_COUNT user " <> show idx <> ": userId=" <> userId.getId <> ", baseKey=" <> baseKey <> ", count=" <> show count
    pure $ Just $ BS.toStrict $ A.encode (A.Number $ fromIntegral count)
  logInfo $ "SLIDING_WINDOW_COUNT: completed, returned " <> show (length results) <> " results"
  pure results

-- Format Redis Results
formatRedisResults ::
  YT.RedisQueryConfig ->
  UserIdKeyMapping ->
  [Maybe BS.ByteString] ->
  Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries ->
  Either Text [A.Object]
formatRedisResults config userIdMapping redisResponses chakraQuery = do
  let pairedResults = zip userIdMapping redisResponses

  formattedResults <- forM pairedResults $ \((userId, _key), mbResponse) -> do
    formatSingleResult config userId mbResponse chakraQuery

  pure formattedResults

formatSingleResult ::
  YT.RedisQueryConfig ->
  Id Yudhishthira.User ->
  Maybe BS.ByteString ->
  Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries ->
  Either Text A.Object
formatSingleResult config userId mbResponse chakraQuery = do
  let baseObj = A.singleton (A.fromText userIdField) (A.String userId.getId)
  let effectiveQueryResults = filter (\qr -> qr.resultName /= userIdField) chakraQuery.queryResults

  parsedFields <- case mbResponse of
    Nothing ->
      pure $ mkDefaultFields effectiveQueryResults
    Just response -> do
      parseRedisResponse config.operation response effectiveQueryResults

  pure $ foldl' (\obj (key, value) -> A.insert key value obj) baseObj parsedFields

parseRedisResponse ::
  YT.RedisOp ->
  BS.ByteString ->
  [YT.QueryResult] ->
  Either Text [(A.Key, A.Value)]
parseRedisResponse op response queryResults =
  case op of
    YT.GET -> parseGetResponse response queryResults
    YT.MGET -> parseGetResponse response queryResults
    YT.HGET -> parseHgetResponse response queryResults
    YT.HGETALL -> parseGetResponse response queryResults -- HGETALL converted to JSON object
    YT.SMEMBERS -> parseGetResponse response queryResults -- SMEMBERS converted to JSON array
    YT.ZRANGE -> parseGetResponse response queryResults -- ZRANGE converted to JSON array
    YT.SLIDING_WINDOW_COUNT -> parseSlidingWindowCountResponse response queryResults

parseSlidingWindowCountResponse ::
  BS.ByteString ->
  [YT.QueryResult] ->
  Either Text [(A.Key, A.Value)]
parseSlidingWindowCountResponse response queryResults =
  case queryResults of
    [singleResult] -> do
      let val = case A.eitherDecodeStrict response of
            Right (A.Number n) -> A.Number n
            _ -> A.Number 0
      parsedValue <- parseValueForQueryResult singleResult val
      pure [(A.fromText singleResult.resultName, parsedValue)]
    _ -> Left "SLIDING_WINDOW_COUNT requires exactly one queryResult"

parseGetResponse ::
  BS.ByteString ->
  [YT.QueryResult] ->
  Either Text [(A.Key, A.Value)]
parseGetResponse response queryResults = do
  case A.eitherDecodeStrict response of
    Right (A.Object obj) -> do
      extractFieldsFromObject obj queryResults
    Right otherValue ->
      case queryResults of
        [singleResult] -> do
          parsedValue <- parseValueForQueryResult singleResult otherValue
          pure [(A.fromText singleResult.resultName, parsedValue)]
        _ -> Left "GET operation with non-object JSON requires exactly one queryResult"
    Left _ -> do
      case queryResults of
        [singleResult] -> do
          let textValue = A.String $ TE.decodeUtf8 response
          parsedValue <- parseValueForQueryResult singleResult textValue
          pure [(A.fromText singleResult.resultName, parsedValue)]
        _ -> Left "GET operation with plain text requires exactly one queryResult"

parseHgetResponse ::
  BS.ByteString ->
  [YT.QueryResult] ->
  Either Text [(A.Key, A.Value)]
parseHgetResponse response queryResults = do
  case queryResults of
    [singleResult] -> do
      let textValue = A.String $ TE.decodeUtf8 response
      parsedValue <- parseValueForQueryResult singleResult textValue
      pure [(A.fromText singleResult.resultName, parsedValue)]
    _ -> Left "HGET operation requires exactly one queryResult"

extractFieldsFromObject ::
  A.Object ->
  [YT.QueryResult] ->
  Either Text [(A.Key, A.Value)]
extractFieldsFromObject obj queryResults =
  forM queryResults $ \queryResult -> do
    let fieldKey = A.fromText queryResult.resultName
    case A.lookup fieldKey obj of
      Just value -> do
        parsedValue <- parseValueForQueryResult queryResult value
        pure (fieldKey, parsedValue)
      Nothing ->
        pure (fieldKey, mkDefaultValue queryResult.resultDefault)

parseValueForQueryResult ::
  YT.QueryResult ->
  A.Value ->
  Either Text A.Value
parseValueForQueryResult queryResult value =
  Parse.parseQueryResultField queryResult.resultDefault value

mkDefaultFields ::
  [YT.QueryResult] ->
  [(A.Key, A.Value)]
mkDefaultFields = map $ \queryResult ->
  (A.fromText queryResult.resultName, mkDefaultValue queryResult.resultDefault)

mkDefaultValue :: YT.QueryResultDefault -> A.Value
mkDefaultValue (YT.BOOL v) = A.Bool v
mkDefaultValue (YT.INT v) = A.Number $ fromIntegral v
mkDefaultValue (YT.DOUBLE v) = A.toJSON v
mkDefaultValue (YT.TEXT v) = A.String v

-- Main Redis Query Execution
runRedisQueryRequest ::
  (CacheFlow m r, MonadThrow m, Log m, MonadFlow m) =>
  Lib.Yudhishthira.Types.ChakraQueries.ChakraQueries ->
  [Id Yudhishthira.User] ->
  m [A.Object]
runRedisQueryRequest chakraQuery userIds = do
  logDebug $ "Run Redis query request: name:" <> show chakraQuery.queryName <> "; userIds count: " <> show (length userIds)

  -- 1. Parse Redis query config
  redisConfig <- case parseRedisQueryConfig chakraQuery.queryText of
    Left err -> throwError $ InvalidRequest $ "Invalid Redis query config: " <> err
    Right config -> pure config

  -- 2. Build Redis keys with mapping (for SLIDING_WINDOW_COUNT only userIdMapping is used)
  let (userIdMapping, keys) = buildRedisKeysWithMapping redisConfig userIds
  when (redisConfig.operation == YT.SLIDING_WINDOW_COUNT) $
    logInfo $ "Run Redis query: SLIDING_WINDOW_COUNT queryName=" <> show chakraQuery.queryName

  -- 3. Execute Redis operation based on config
  redisResponses <- case redisConfig.operation of
    YT.MGET -> case redisConfig.batch of
      YT.Batch -> do
        let batchSize = fromMaybe 100 redisConfig.batchSize
        let slotGroupedKeys = groupKeysBySlot keys
        executeMgetBatch batchSize slotGroupedKeys
      YT.Single -> executeGetSingle keys
    YT.GET -> executeGetSingle keys
    YT.HGET -> do
      let hashField = fromMaybe "" redisConfig.hashField
      forM keys $ \key -> executeHget key hashField
    YT.HGETALL -> do
      hashMaps <- executeHgetall keys
      -- Convert hash maps to JSON ByteString
      pure $ map (Just . BL.toStrict . A.encode . A.object . map (\(k, v) -> (A.fromText k, A.String $ TE.decodeUtf8 v))) hashMaps
    YT.SMEMBERS -> do
      sets <- executeSmembers keys
      -- Convert sets to JSON array ByteString
      pure $ map (Just . BL.toStrict . A.encode . A.Array . V.fromList . map (A.String . TE.decodeUtf8)) sets
    YT.ZRANGE -> do
      let start = fromMaybe 0 redisConfig.zrangeStart
      let stop = fromMaybe (-1) redisConfig.zrangeStop
      sortedSets <- executeZrange keys start stop
      -- Convert sorted sets to JSON array ByteString
      pure $ map (Just . BL.toStrict . A.encode . A.Array . V.fromList . map (A.String . TE.decodeUtf8)) sortedSets
    YT.SLIDING_WINDOW_COUNT ->
      executeSlidingWindowCount redisConfig userIdMapping

  -- 4. Format results
  case formatRedisResults redisConfig userIdMapping redisResponses chakraQuery of
    Left err -> throwError $ InvalidRequest $ "Failed to format Redis results: " <> err
    Right formattedResults -> pure formattedResults

checkForMissingFieldsInQueryResponse :: (Log m, MonadThrow m) => [Text] -> [A.Object] -> m ()
checkForMissingFieldsInQueryResponse _ [] = pure ()
checkForMissingFieldsInQueryResponse queryResults (obj : _) = do
  let missingResults = flip mapMaybe queryResults $ \queryResult -> do
        case A.lookup (A.fromText queryResult) obj of
          Nothing -> Just queryResult
          Just _ -> Nothing
  case missingResults of
    [] -> pure ()
    _ : _ -> throwError (InvalidRequest $ "Missing fields in clickhouse response: " <> show missingResults)

-- Drops everything an abandoned (cancelled/deleted) scheduled run left behind, so
-- the next scheduled run of this chakra starts from batch 0 with a fresh eventId.
clearRunState ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  Maybe (Id Yudhishthira.Merchant) ->
  Maybe (Id Yudhishthira.MerchantOperatingCity) ->
  Yudhishthira.Chakra ->
  Maybe (Id Yudhishthira.Event) ->
  m ()
clearRunState merchantId merchantOperatingCityId chakra mbEventId = do
  resetChakraBatchNumber False merchantId merchantOperatingCityId chakra
  resetRetryCounter False merchantId merchantOperatingCityId chakra
  delChakraEventId False merchantId merchantOperatingCityId chakra
  whenJust mbEventId QUserDataE.deleteUserDataWithEventId

-- A dashboard RUN (test) keeps its own test: keys across calls while it returns
-- Continue; once it ends, they and its user data are dropped so the next test
-- starts from batch 0 instead of skipping past its users.
clearTestRunState ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  Maybe (Id Yudhishthira.Merchant) ->
  Maybe (Id Yudhishthira.MerchantOperatingCity) ->
  Yudhishthira.Chakra ->
  m ()
clearTestRunState merchantId merchantOperatingCityId chakra = do
  mbEventId :: Maybe Text <- Hedis.withCrossAppRedis $ Hedis.get (mkChakraEventIdKey True merchantId merchantOperatingCityId chakra)
  resetChakraBatchNumber True merchantId merchantOperatingCityId chakra
  resetRetryCounter True merchantId merchantOperatingCityId chakra
  delChakraEventId True merchantId merchantOperatingCityId chakra
  whenJust mbEventId (QUserDataE.deleteUserDataWithEventId . Id)

-- keeping chakra event in redis
getEventId ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  Bool ->
  Maybe (Id Yudhishthira.Merchant) ->
  Maybe (Id Yudhishthira.MerchantOperatingCity) ->
  Yudhishthira.Chakra ->
  m (Id Yudhishthira.Event)
getEventId isTestRun merchantId merchantOperatingCityId chakra = do
  mbOngoingEventId <- Hedis.withCrossAppRedis $ Hedis.get $ mkChakraEventIdKey isTestRun merchantId merchantOperatingCityId chakra
  case mbOngoingEventId of
    Just ongoingEventId -> pure $ Id ongoingEventId
    Nothing -> do
      eventId <- Id <$> generateGUID
      cacheChakraEventId isTestRun merchantId merchantOperatingCityId chakra eventId
      pure eventId

cacheChakraEventId ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  Bool ->
  Maybe (Id Yudhishthira.Merchant) ->
  Maybe (Id Yudhishthira.MerchantOperatingCity) ->
  Yudhishthira.Chakra ->
  Id Yudhishthira.Event ->
  m ()
cacheChakraEventId isTestRun merchantId merchantOperatingCityId chakra eventId =
  Hedis.withCrossAppRedis $ Hedis.setExp (mkChakraEventIdKey isTestRun merchantId merchantOperatingCityId chakra) eventId.getId 64800

-- Shared by all three chakra Redis keys below: isolates RUN (test) runs from
-- SCHEDULE (real) runs, and scopes by merchant+city so different
-- cities/merchants never share a batch counter, event id or retry count.
-- These keys are read and written via withCrossAppRedis: the dashboard API and
-- the job runner are separate processes with different key prefixes (rider-app
-- vs rider-app-scheduler), and both must see the same run state.
chakraKeyPrefix :: Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Text
chakraKeyPrefix isTestRun merchantId merchantOperatingCityId =
  (if isTestRun then "test:" else "")
    <> maybe "" (\i -> i.getId) merchantId
    <> ":"
    <> maybe "" (\i -> i.getId) merchantOperatingCityId
    <> ":"

mkChakraEventIdKey :: Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> Text
mkChakraEventIdKey isTestRun merchantId merchantOperatingCityId chakra =
  chakraKeyPrefix isTestRun merchantId merchantOperatingCityId <> "chakra_event_id:" <> show chakra

delChakraEventId ::
  (BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  Bool ->
  Maybe (Id Yudhishthira.Merchant) ->
  Maybe (Id Yudhishthira.MerchantOperatingCity) ->
  Yudhishthira.Chakra ->
  m ()
delChakraEventId isTestRun merchantId merchantOperatingCityId chakra =
  Hedis.withCrossAppRedis $ Hedis.del (mkChakraEventIdKey isTestRun merchantId merchantOperatingCityId chakra)

-- resetting chakra batchNumber for next days chakra as all users are exhausted
batchNumberKey :: Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> Text
batchNumberKey isTestRun merchantId merchantOperatingCityId chakra =
  chakraKeyPrefix isTestRun merchantId merchantOperatingCityId <> "kaal_chkra_batch_number:" <> show chakra

maxRetriesAllowedKey :: Text
maxRetriesAllowedKey = "maxRetriesAllowedKeyForChakraJobs"

retryCounter :: Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> Text
retryCounter isTestRun merchantId merchantOperatingCityId chakra =
  chakraKeyPrefix isTestRun merchantId merchantOperatingCityId <> "retryCounter:" <> show chakra

resetChakraBatchNumber :: (CacheFlow m r, Monad m, Log m, MonadFlow m) => Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> m ()
resetChakraBatchNumber isTestRun merchantId merchantOperatingCityId = Hedis.withCrossAppRedis . Hedis.del . batchNumberKey isTestRun merchantId merchantOperatingCityId

-- The batch to run now (0 for a new run).
-- Adding 0 (incrby) is used only to read the number. Unlike Hedis.get, it throws when Redis is down, so we retry instead of wrongly starting again from batch 0.
getChakraBatchNumber :: (CacheFlow m r, Monad m, Log m, MonadFlow m) => Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> m Int
getChakraBatchNumber isTestRun merchantId merchantOperatingCityId chakra =
  fmap fromIntegral . Hedis.withCrossAppRedis $ Hedis.incrby Hedis.ApproxCounter (batchNumberKey isTestRun merchantId merchantOperatingCityId chakra) 0

-- Called only after the batch's work is done, so a pod that dies or an error in the middle repeats the batch instead of skipping it.
-- Hedis.setExp only logs a failed write, so the value is read back.
setChakraBatchNumber :: (CacheFlow m r, Monad m, Log m, MonadFlow m) => Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> Int -> m ()
setChakraBatchNumber isTestRun merchantId merchantOperatingCityId chakra batchNumber = do
  Hedis.withCrossAppRedis $ Hedis.setExp (batchNumberKey isTestRun merchantId merchantOperatingCityId chakra) batchNumber 64800
  storedBatchNumber <- getChakraBatchNumber isTestRun merchantId merchantOperatingCityId chakra
  when (storedBatchNumber /= batchNumber) $
    throwError $ InternalError $ "Could not move the chakra batch number to " <> show batchNumber <> "; stored: " <> show storedBatchNumber

-- Names of queries that later batches of this run leave out. The key holds the event id, so every run starts without them.
leftOutQueriesKey :: Text -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Id Yudhishthira.Event -> Text
leftOutQueriesKey kind merchantId merchantOperatingCityId eventId =
  chakraKeyPrefix False merchantId merchantOperatingCityId <> "chakra_" <> kind <> "_queries:" <> eventId.getId

getFailedQueries, getFinishedQueries :: (CacheFlow m r, MonadFlow m) => Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Id Yudhishthira.Event -> m [Text]
getFailedQueries merchantId merchantOperatingCityId = getLeftOutQueries . leftOutQueriesKey "failed" merchantId merchantOperatingCityId
getFinishedQueries merchantId merchantOperatingCityId = getLeftOutQueries . leftOutQueriesKey "finished" merchantId merchantOperatingCityId

saveFailedQueries, saveFinishedQueries :: (CacheFlow m r, MonadFlow m) => Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Id Yudhishthira.Event -> [Text] -> m ()
saveFailedQueries merchantId merchantOperatingCityId = saveLeftOutQueries . leftOutQueriesKey "failed" merchantId merchantOperatingCityId
saveFinishedQueries merchantId merchantOperatingCityId = saveLeftOutQueries . leftOutQueriesKey "finished" merchantId merchantOperatingCityId

-- Hedis.del only logs a failed delete, so the value is read back.
clearFinishedQueries :: (CacheFlow m r, MonadFlow m) => Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Id Yudhishthira.Event -> m ()
clearFinishedQueries merchantId merchantOperatingCityId eventId = do
  let key = leftOutQueriesKey "finished" merchantId merchantOperatingCityId eventId
  Hedis.withCrossAppRedis $ Hedis.del key
  storedNames <- getLeftOutQueries key
  unless (null storedNames) $
    throwError $ InternalError $ "Could not clear chakra query names: " <> key

-- Hedis.sMembers throws when Redis is down, so a failed query is never taken for a working one.
getLeftOutQueries :: (CacheFlow m r, MonadFlow m) => Text -> m [Text]
getLeftOutQueries = Hedis.withCrossAppRedis . Hedis.sMembers

-- Hedis.sAddExp only logs a failed write, so the value is read back.
saveLeftOutQueries :: (CacheFlow m r, MonadFlow m) => Text -> [Text] -> m ()
saveLeftOutQueries key queryNames = do
  Hedis.withCrossAppRedis $ Hedis.sAddExp key queryNames 64800
  storedNames <- getLeftOutQueries key
  unless (all (`elem` storedNames) queryNames) $
    throwError $ InternalError $ "Could not save chakra query names: " <> key

resetRetryCounter :: (CacheFlow m r, Monad m, Log m, MonadFlow m) => Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> m ()
resetRetryCounter isTestRun merchantId merchantOperatingCityId = Hedis.withCrossAppRedis . Hedis.del . retryCounter isTestRun merchantId merchantOperatingCityId

-- Counts a failed batch. Just n: this was failure number n, and the batch may be tried again. Nothing: no tries left.
-- When Redis is down the failure cannot be counted. Giving up then would end the whole run, so the batch is tried again.
registerFailedTry :: (CacheFlow m r, Monad m, Log m, MonadFlow m) => Bool -> Maybe (Id Yudhishthira.Merchant) -> Maybe (Id Yudhishthira.MerchantOperatingCity) -> Yudhishthira.Chakra -> m (Maybe Int)
registerFailedTry isTestRun merchantId merchantOperatingCityId chakra =
  handle countingFailed $ do
    failedTimes :: Integer <- (\a -> Hedis.withCrossAppRedis $ Hedis.incr Hedis.ApproxCounter a <* Hedis.expire a 64800) $ retryCounter isTestRun merchantId merchantOperatingCityId chakra
    maxRetriesAllowed :: Integer <- fromMaybe 5 <$> Hedis.safeGet maxRetriesAllowedKey
    pure $ if failedTimes < maxRetriesAllowed then Just (fromIntegral failedTimes) else Nothing
  where
    countingFailed (err :: SomeException) = do
      logError $ "Could not count the failed chakra batch, trying it again: " <> show err
      pure $ Just 1
