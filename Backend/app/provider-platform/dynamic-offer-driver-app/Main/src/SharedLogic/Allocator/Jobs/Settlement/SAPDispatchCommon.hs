module SharedLogic.Allocator.Jobs.Settlement.SAPDispatchCommon
  ( -- * Job constraints / lock / idempotency
    SAPJobConstraints,
    lockTTLSeconds,
    mkIdempotencyKey,
    isAlreadyDispatched,
    markAsDispatched,
    categoryClaimTTLSeconds,
    categoryClaimKey,
    tryClaimCategoryDispatch,
    releaseCategoryDispatch,
    refreshCategoryClaim,
    withCategoryClaim,
    localDispatchDay,

    -- * Dispatch job shell (unused by callers yet — optional refactor target)
    SAPDispatchShellCfg (..),
    SAPDispatchJobParams (..),
    runSAPDispatchShell,
    NextSAPDispatchSchedule (..),
    buildNextSAPDispatchJobParams,

    -- * Config / token / API
    getSAPConfig,
    fetchSAPTokenWithRetry,
    callSAPWithRetry,
    handleSAPResponse,

    -- * Journal building
    PostingDirection (..),
    toShkzg,
    toKostl,
    toPrctr,
    getNextBatchId,
    mkItem,
    filterZeroItems,
    parseItemAmount,
    computeDebitCreditTotals,
    assertDebitEqualsCredit,
    buildJournalRequestFromItems,
    saveSapJournalEntries,
    formatSAPDate,
    formatSAPTime,

    -- * Declarative JV posting
    JVHeaderAttrs (..),
    noHeaderAttrs,
    JVLeg (..),
    JVSpec (..),
    postJV,
    skipJvIfAlreadyPostedSuccess,

    -- * Account mapping keys (must match MerchantServiceConfig SAP_Journal seed)
    pgClearingAcct,
    buyerAppReceivableAcct,
    buyerAppPoolAcct,
    rideFareRevenueAcct,
    driverBalanceAcct,
    payoutClearingAcct,
    tdsPayableAcct,
    tdsReceivableAcct,
    bankAcctIncoming,
    bankAcctOutgoing,
    cgstPayableAcct,
    sgstPayableAcct,
    igstPayableAcct,
    deferredRevenueAcct,
    subscriptionRevenueAcct,

    -- * Journal entry transaction writer
    JournalTxnRowFields (..),
    saveJournalEntryTransactions,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time (timeOfDayToTime)
import Data.Time.Calendar (addDays, toGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Data.Time.LocalTime (TimeOfDay (..), timeToTimeOfDay)
import qualified Database.Redis as RawRedis
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.MerchantServiceConfig as DMSC
import qualified EulerHS.Language as L
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.External.Encryption ()
import qualified Kernel.External.SAP.Config as SAPConfig
import qualified Kernel.External.SAP.Interface as SAP
import Kernel.External.SAP.Types (SAPJournalHeader (..), SAPJournalItem (..), SAPJournalRequest (..), SAPJournalResponse (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.JournalEntryTransaction as JET
import qualified Lib.Finance.Domain.Types.SapJournalEntry as SJE
import Lib.Finance.SapJournalEntry.Interface (SapJournalEntryInput (..))
import qualified Lib.Finance.SapJournalEntry.Service as SapJournalEntryService
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.JournalEntryTransaction as QJETExtra
import qualified Lib.Finance.Storage.Queries.SapJournalEntry as QSJE
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.DB.Table (SchedulerJobT)
import qualified SharedLogic.Allocator.Jobs.Settlement.Lua as Lua
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Tools.Error

-- ---------------------------------------------------------------------------
-- Shared constants / idempotency
-- ---------------------------------------------------------------------------

lockTTLSeconds :: Int
lockTTLSeconds = 600

idempotencyTTLSeconds :: Int
idempotencyTTLSeconds = 86400

mkIdempotencyKey :: Text -> Text -> Text -> Text
mkIdempotencyKey jobType mocId dateStr = "SAP:Idempotency:" <> jobType <> ":" <> mocId <> ":" <> dateStr

isAlreadyDispatched :: (CacheFlow m r) => Text -> m Bool
isAlreadyDispatched key = do
  mbVal <- Hedis.get key
  pure $ isJust (mbVal :: Maybe Text)

markAsDispatched :: (CacheFlow m r) => Text -> m ()
markAsDispatched key = Hedis.setExp key ("1" :: Text) idempotencyTTLSeconds

categoryClaimTTLSeconds :: Int
categoryClaimTTLSeconds = 900

categoryClaimKey :: Text -> Text -> Text -> Text
categoryClaimKey mocId dayStr cat =
  "SAP:CategoryClaim:" <> mocId <> ":" <> dayStr <> ":" <> cat

tryClaimCategoryDispatch :: (CacheFlow m r, MonadFlow m) => Text -> Text -> Text -> m (Maybe Text)
tryClaimCategoryDispatch mocId dayStr cat = do
  token <- generateGUID
  acquired <- Hedis.setNxExpire (categoryClaimKey mocId dayStr cat) categoryClaimTTLSeconds token
  pure $ if acquired then Just token else Nothing

releaseCategoryDispatch :: (CacheFlow m r) => Text -> Text -> Text -> Text -> m ()
releaseCategoryDispatch mocId dayStr cat token = do
  prefKey <- Hedis.buildKey (categoryClaimKey mocId dayStr cat)
  void $
    Hedis.runHedis
      ( RawRedis.eval Lua.cmpAndDelScript [prefKey] [BL.toStrict (Aeson.encode token)] ::
          RawRedis.Redis (Either RawRedis.Reply Integer)
      )

refreshCategoryClaim :: (CacheFlow m r) => Text -> Text -> Text -> Text -> m Bool
refreshCategoryClaim mocId dayStr cat token = do
  prefKey <- Hedis.buildKey (categoryClaimKey mocId dayStr cat)
  res <-
    Hedis.runHedis
      ( RawRedis.eval
          Lua.cmpAndExpireScript
          [prefKey]
          [BL.toStrict (Aeson.encode token), BL.toStrict (Aeson.encode categoryClaimTTLSeconds)] ::
          RawRedis.Redis (Either RawRedis.Reply Integer)
      )
  pure (res == 1)

withCategoryClaim ::
  (CacheFlow m r, MonadFlow m, MonadMask m) =>
  Text ->
  Text ->
  Text ->
  a ->
  (Text -> m a) ->
  m a
withCategoryClaim mocId dayStr cat skipValue action = do
  mbToken <- tryClaimCategoryDispatch mocId dayStr cat
  case mbToken of
    Nothing -> do
      logInfo $ "SAP dispatch: category " <> cat <> " already claimed for mocId=" <> mocId <> " day=" <> dayStr <> ", skipping"
      pure skipValue
    Just token ->
      action token `finally` releaseCategoryDispatch mocId dayStr cat token

localDispatchDay :: SAPDispatchJobParams -> Text
localDispatchDay params =
  show $ utctDay (addUTCTime (secondsToNominalDiffTime params.timeDiffFromUtc) params.startTime)

-- ---------------------------------------------------------------------------
-- Common job constraints (allocator SAP dispatch jobs)
-- ---------------------------------------------------------------------------

type SAPJobConstraints m r c =
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    MonadIO m,
    CoreMetrics m,
    L.MonadFlow m,
    HasRequestId r,
    MonadReader r m,
    HasShortDurationRetryCfg r c,
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "blackListedJobs" r [Text],
    JobCreatorEnv r,
    HasSchemaName SchedulerJobT
  )

-- ---------------------------------------------------------------------------
-- Dispatch job shell (shared control flow for subscription / PG / ride jobs)
-- ---------------------------------------------------------------------------

-- | Per-job string labels. Domain fetch/dispatch stays in the caller callback.
data SAPDispatchShellCfg = SAPDispatchShellCfg
  { lockKeyPrefix :: Text,
    idempotencyJobType :: Text,
    jobLabel :: Text
  }

-- | Fields shared by SAPSubscription / SAPPG / SAPRide job data records.
data SAPDispatchJobParams = SAPDispatchJobParams
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    scheduledTime :: TimeOfDay,
    timeDiffFromUtc :: Seconds,
    maxApiRetries :: Int,
    startTime :: UTCTime,
    endTime :: UTCTime,
    scheduleNextJob :: Maybe Bool
  }

-- | Pure next-run window for daily SAP dispatch jobs (no scheduler createJobIn).
-- Callers map 'jobParams' into their concrete *JobData and pass 'scheduleAfter' to JC.createJobIn.
data NextSAPDispatchSchedule = NextSAPDispatchSchedule
  { scheduleAfter :: NominalDiffTime,
    jobParams :: SAPDispatchJobParams,
    minScheduleTime :: UTCTime,
    maxScheduleTime :: UTCTime
  }

-- | Idempotency → lock → config → token → domain callback → mark → schedule next.
runSAPDispatchShell ::
  (SAPJobConstraints m r c) =>
  Text ->
  SAPDispatchShellCfg ->
  SAPDispatchJobParams ->
  (NextSAPDispatchSchedule -> m ()) ->
  (SAPConfig.SAPServiceConfig -> Text -> SAPDispatchJobParams -> m Bool) ->
  m ExecutionResult
runSAPDispatchShell jobId cfg params scheduleNext runDomain = withLogTag ("JobId-" <> jobId) do
  let merchantId = params.merchantId
      merchantOperatingCityId = params.merchantOperatingCityId
      lockKey = cfg.lockKeyPrefix <> ":" <> merchantId.getId <> ":" <> merchantOperatingCityId.getId
      fromTime = params.startTime
      toTime = params.endTime
      localFromTime = addUTCTime (secondsToNominalDiffTime params.timeDiffFromUtc) fromTime
      idempotencyKey = mkIdempotencyKey cfg.idempotencyJobType merchantOperatingCityId.getId (show $ utctDay localFromTime)
      shouldScheduleNext = fromMaybe True params.scheduleNextJob
      scheduleNext' = do
        jobParams <- buildNextSAPDispatchJobParams merchantId merchantOperatingCityId params.scheduledTime params.timeDiffFromUtc params.maxApiRetries
        logInfo $ "Scheduling next SAP " <> cfg.jobLabel <> "dispatch in " <> show jobParams.scheduleAfter
        scheduleNext jobParams

  dispatched <- isAlreadyDispatched idempotencyKey
  if dispatched
    then do
      logInfo $ "SAP " <> cfg.jobLabel <> " already dispatched for " <> show (utctDay fromTime) <> ", skipping"
      when shouldScheduleNext scheduleNext'
      pure Complete
    else do
      mbResult <- Hedis.whenWithLockRedisAndReturnValue lockKey lockTTLSeconds $ do
        logInfo $
          "Starting SAP "
            <> cfg.jobLabel
            <> " dispatch merchantId="
            <> merchantId.getId
            <> " mocId="
            <> merchantOperatingCityId.getId
            <> " from="
            <> show fromTime
            <> " to="
            <> show toTime

        mbSAPConfig <- getSAPConfig merchantOperatingCityId
        case mbSAPConfig of
          Nothing -> do
            logWarning "No SAP config found in MerchantServiceConfig"
            pure True
          Just sapCfg -> do
            let retries = params.maxApiRetries
            tokenResult <- fetchSAPTokenWithRetry sapCfg merchantOperatingCityId retries
            case tokenResult of
              Left err -> do
                logError $ "SAP token fetch failed after " <> show retries <> " retries: " <> err
                pure False
              Right token -> do
                result <-
                  try @_ @SomeException $
                    runDomain sapCfg token params
                case result of
                  Left err -> do
                    logError $ "SAP " <> cfg.jobLabel <> " dispatch failed with exception: " <> show err
                    pure False
                  Right ok -> do
                    when ok $ markAsDispatched idempotencyKey
                    pure ok

      case mbResult of
        Left () -> do
          logWarning $ "SAP " <> cfg.jobLabel <> " dispatch lock contention, will retry: " <> lockKey
          pure Retry
        Right succeeded -> do
          when shouldScheduleNext scheduleNext'
          if succeeded
            then pure Complete
            else do
              logWarning $ "SAP " <> cfg.jobLabel <> " dispatch had failures, scheduling next run anyway"
              pure Complete

-- | Compute tomorrow's run delay and today's IST day window as next job params.
buildNextSAPDispatchJobParams ::
  (MonadFlow m) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  TimeOfDay ->
  Seconds ->
  Int ->
  m NextSAPDispatchSchedule
buildNextSAPDispatchJobParams mId mocid scheduledTime' utcOffset maxRetries = do
  now <- getCurrentTime
  let istOffset = secondsToNominalDiffTime utcOffset
      nowIST = addUTCTime istOffset now
      todayDayIST = utctDay nowIST
      tomorrowDayIST = addDays 1 todayDayIST
      tomorrowRunTime = addUTCTime (negate istOffset) $ UTCTime tomorrowDayIST (timeOfDayToTime scheduledTime')
      scheduleAfter' = diffUTCTime tomorrowRunTime now
      nextStartTime = addUTCTime (negate istOffset) $ UTCTime todayDayIST 0
      nextEndTime = addUTCTime (negate istOffset) $ UTCTime todayDayIST (secondsToDiffTime 86399)
      minScheduleTime = addUTCTime (-3600) tomorrowRunTime
      maxScheduleTime = addUTCTime 3600 tomorrowRunTime
  pure
    NextSAPDispatchSchedule
      { scheduleAfter = scheduleAfter',
        minScheduleTime,
        maxScheduleTime,
        jobParams =
          SAPDispatchJobParams
            { merchantId = mId,
              merchantOperatingCityId = mocid,
              scheduledTime = scheduledTime',
              timeDiffFromUtc = utcOffset,
              maxApiRetries = maxRetries,
              startTime = nextStartTime,
              endTime = nextEndTime,
              scheduleNextJob = Just True
            }
      }

-- ---------------------------------------------------------------------------
-- Config
-- ---------------------------------------------------------------------------

getSAPConfig ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m (Maybe SAPConfig.SAPServiceConfig)
getSAPConfig mocid = do
  mbConfig <-
    getOneConfig
      (MerchantServiceConfigDimensions {merchantOperatingCityId = mocid.getId, merchantId = Nothing, serviceName = Just (DMSC.SAPService DMSC.Journal)})
      Nothing
  pure $ case mbConfig of
    Just cfg -> case cfg.serviceConfig of
      DMSC.SAPServiceConfig sapCfg -> Just sapCfg
      _ -> Nothing
    Nothing -> Nothing

-- ---------------------------------------------------------------------------
-- Posting direction / GL item helpers
-- ---------------------------------------------------------------------------

data PostingDirection = Debit | Credit

toShkzg :: PostingDirection -> Text
toShkzg Debit = "S"
toShkzg Credit = "H"

toKostl :: PostingDirection -> Maybe SAPConfig.SAPAccountConfig -> Maybe Text
toKostl Debit mbAcct = mbAcct >>= (.kostl)
toKostl Credit _ = Nothing

toPrctr :: PostingDirection -> Maybe SAPConfig.SAPAccountConfig -> Maybe Text
toPrctr Credit mbAcct = mbAcct >>= (.prctr)
toPrctr Debit _ = Nothing

-- ---------------------------------------------------------------------------
-- Single item helper
-- ---------------------------------------------------------------------------

mkItem ::
  (MonadFlow m) =>
  Text ->
  Text ->
  Text ->
  M.Map Text SAPConfig.SAPAccountConfig ->
  PostingDirection ->
  HighPrecMoney ->
  Currency ->
  m SAPJournalItem
mkItem bId itemNum acctKey acctMap direction amount currency = do
  acct <- M.lookup acctKey acctMap & fromMaybeM (InternalError $ "SAP account config missing for: " <> acctKey)
  pure
    SAPJournalItem
      { batchId = bId,
        batchItem = itemNum,
        itemdesc = acctKey,
        hkont = acct.hkont,
        amount = show amount,
        shkzg = toShkzg direction,
        kostl = toKostl direction (Just acct),
        prctr = toPrctr direction (Just acct),
        waers = show currency,
        attrName1 = Nothing,
        attrValue1 = Nothing,
        attrName2 = Nothing,
        attrValue2 = Nothing,
        attrName3 = Nothing,
        attrValue3 = Nothing,
        attrName4 = Nothing,
        attrValue4 = Nothing,
        attrName5 = Nothing,
        attrValue5 = Nothing
      }

filterZeroItems :: [SAPJournalItem] -> [SAPJournalItem]
filterZeroItems = filter (\item -> parseItemAmount item /= 0)

parseItemAmount :: SAPJournalItem -> HighPrecMoney
parseItemAmount item = fromMaybe 0 (readMaybe (T.unpack item.amount) :: Maybe HighPrecMoney)

computeDebitCreditTotals :: [SAPJournalItem] -> (HighPrecMoney, HighPrecMoney)
computeDebitCreditTotals items =
  let debitTotal = sum [parseItemAmount item | item <- items, item.shkzg == "S"]
      creditTotal = sum [parseItemAmount item | item <- items, item.shkzg == "H"]
   in (debitTotal, creditTotal)

assertDebitEqualsCredit :: (MonadThrow m, Log m) => Text -> Text -> HighPrecMoney -> HighPrecMoney -> m ()
assertDebitEqualsCredit label batchId debit credit =
  when (roundTo2 debit /= roundTo2 credit) $
    throwError
      ( InternalError $
          "SAP "
            <> label
            <> " debit/credit mismatch: debit="
            <> show debit
            <> " credit="
            <> show credit
            <> " batchId="
            <> batchId
      )

roundTo2 :: HighPrecMoney -> HighPrecMoney
roundTo2 x = fromIntegral (round (x * 100) :: Integer) / 100

-- ---------------------------------------------------------------------------
-- Journal request builder
-- ---------------------------------------------------------------------------

-- | Generic JV request from pre-built items (ride-revenue / shared builders).
buildJournalRequestFromItems ::
  (BeamFlow m r, CacheFlow m r) =>
  SAPConfig.SAPServiceConfig ->
  Text ->
  UTCTime ->
  Seconds ->
  [SAPJournalItem] ->
  m SAPJournalRequest
buildJournalRequestFromItems sapCfg headerDesc fromTime utcOffset items = do
  now <- getCurrentTime
  let istOffset = secondsToNominalDiffTime utcOffset
      localNow = addUTCTime istOffset now
      reqDate = formatSAPDate localNow
      reqTime = formatSAPTime localNow
      localFromTime = addUTCTime istOffset fromTime
      postingDate = formatSAPDate localFromTime
      filteredItems = filterZeroItems items
      (debit, credit) = computeDebitCreditTotals filteredItems
  bId <-
    case filteredItems of
      (firstItem : _) -> pure firstItem.batchId
      [] -> getNextBatchId
  assertDebitEqualsCredit headerDesc bId debit credit
  let header =
        SAPJournalHeader
          { msgtyp = Nothing,
            batchId = bId,
            requestDate = reqDate,
            requestTime = reqTime,
            headerdesc = headerDesc,
            bukrs = sapCfg.bukrs,
            blart = sapCfg.blart,
            budat = postingDate,
            bldat = postingDate,
            attrName1 = Nothing,
            attrValue1 = Nothing,
            attrName2 = Nothing,
            attrValue2 = Nothing,
            attrName3 = Nothing,
            attrValue3 = Nothing,
            attrName4 = Nothing,
            attrValue4 = Nothing,
            attrName5 = Nothing,
            attrValue5 = Nothing,
            belnr = Nothing,
            gjahr = Nothing,
            message = Nothing,
            items = filteredItems
          }
  pure SAPJournalRequest {headers = [header]}

formatSAPDate :: UTCTime -> Text
formatSAPDate utcTime =
  let (y, m, d) = toGregorian (utctDay utcTime)
   in T.pack $ show y <> padTwo m <> padTwo d

formatSAPTime :: UTCTime -> Text
formatSAPTime utcTime =
  let tod = timeToTimeOfDay (utctDayTime utcTime)
   in T.pack $ padTwo (todHour tod) <> padTwo (todMin tod) <> padTwo (floor (todSec tod) :: Int)

padTwo :: Int -> String
padTwo n
  | n < 10 = "0" <> show n
  | otherwise = show n

-- ---------------------------------------------------------------------------
-- AccountMapping keys (must match MerchantServiceConfig SAP_Journal seed)
-- ---------------------------------------------------------------------------

pgClearingAcct :: Text
pgClearingAcct = "PG_CLEARING A/C"

buyerAppReceivableAcct :: Text
buyerAppReceivableAcct = "BUYER_APP_RECEIVABLE A/C"

buyerAppPoolAcct :: Text
buyerAppPoolAcct = "BUYER_APP_POOL A/C"

rideFareRevenueAcct :: Text
rideFareRevenueAcct = "RIDE_FARE_REVENUE A/C"

driverBalanceAcct :: Text
driverBalanceAcct = "DRIVER/FO_BALANCE A/C"

payoutClearingAcct :: Text
payoutClearingAcct = "PAYOUT_CLEARING A/C"

tdsPayableAcct :: Text
tdsPayableAcct = "TDS_PAYABLE A/C"

tdsReceivableAcct :: Text
tdsReceivableAcct = "TDS_RECEIVABLE A/C"

bankAcctIncoming :: Text
bankAcctIncoming = "BANK_INCOMING A/C"

bankAcctOutgoing :: Text
bankAcctOutgoing = "BANK_OUTGOING A/C"

cgstPayableAcct :: Text
cgstPayableAcct = "CGST_PAYABLE A/C"

sgstPayableAcct :: Text
sgstPayableAcct = "SGST_PAYABLE A/C"

igstPayableAcct :: Text
igstPayableAcct = "IGST_PAYABLE A/C"

deferredRevenueAcct :: Text
deferredRevenueAcct = "DEFERRED_REVENUE A/C"

subscriptionRevenueAcct :: Text
subscriptionRevenueAcct = "SUBSCRIPTION_REVENUE A/C"

-- ---------------------------------------------------------------------------
-- Redis batch-id counter
-- ---------------------------------------------------------------------------

sapBatchIdCounterKey :: Text
sapBatchIdCounterKey = "SAPReportDispatch:BatchIdCounter"

getNextBatchId :: (BeamFlow m r, CacheFlow m r) => m Text
getNextBatchId = do
  prefKey <- Hedis.buildKey sapBatchIdCounterKey
  mbVal <-
    Hedis.dualWriteCounter "getNextBatchId" sapBatchIdCounterKey $
      Hedis.runHedis
        ( RawRedis.eval Lua.incrIfExistsScript [prefKey] [] ::
            RawRedis.Redis (Either RawRedis.Reply (Maybe Integer))
        )
  case mbVal of
    Just n -> pure $ show n
    Nothing -> do
      seedVal <- getSeedFromDb
      void $ Hedis.setNx sapBatchIdCounterKey seedVal
      show <$> Hedis.incr Hedis.StrictCounter sapBatchIdCounterKey

getSeedFromDb :: (BeamFlow m r) => m Integer
getSeedFromDb = do
  mbLatestBatchId <- QSJE.findLatestBatchId
  pure $ fromMaybe 0 (mbLatestBatchId >>= (readMaybe . T.unpack))

-- ---------------------------------------------------------------------------
-- Persist + SAP API
-- ---------------------------------------------------------------------------

saveSapJournalEntries ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  SAPJournalRequest ->
  Maybe SAPJournalResponse ->
  SJE.JournalEntryStatus ->
  SJE.TransactionType ->
  Int ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  Maybe Text ->
  Currency ->
  Maybe Text ->
  Maybe Text ->
  m (Id SJE.SapJournalEntry, Text)
saveSapJournalEntries req mbResp entryStatus txnType txnCount mId mocid periodStart periodEnd mbErrMsg currency mbBapId mbBapName = do
  let reqHeaders = req.headers
      respHeaders = maybe [] (.responseHeaders) mbResp
  results <- forM reqHeaders $ \reqHeader -> do
    let mbRespHeader = find (\rh -> rh.batchId == Just reqHeader.batchId) respHeaders
    let (totalDebit, totalCredit) = computeDebitCreditTotals reqHeader.items
    sapEntryId <-
      SapJournalEntryService.createSapJournalEntry
        SapJournalEntryInput
          { belnr = mbRespHeader >>= (.belnr),
            batchId = reqHeader.batchId,
            blart = reqHeader.blart,
            transactionType = txnType,
            description = reqHeader.headerdesc,
            budat = reqHeader.budat,
            bldat = reqHeader.bldat,
            gjahr = mbRespHeader >>= (.gjahr),
            totalDebitAmount = totalDebit,
            totalCreditAmount = totalCredit,
            currency,
            transactionCount = txnCount,
            glNumber = Just $ map (.hkont) reqHeader.items,
            glName = Just $ map (.itemdesc) reqHeader.items,
            sapMessage = (mbRespHeader >>= (.message)) <|> mbErrMsg,
            status = entryStatus,
            periodStartTime = periodStart,
            periodEndTime = periodEnd,
            rawResponse = (.rawXml) <$> mbResp,
            bapId = mbBapId,
            bapName = mbBapName,
            merchantId = mId.getId,
            merchantOperatingCityId = mocid.getId
          }
    pure (sapEntryId, reqHeader.batchId)
  listToMaybe results & fromMaybeM (InternalError "SAP journal entry creation returned no entry ID")

-- ---------------------------------------------------------------------------
-- SAP API call with retry
-- ---------------------------------------------------------------------------

sapTokenCacheKey :: Id DMOC.MerchantOperatingCity -> Text
sapTokenCacheKey mocId = "SAP:CachedToken:" <> mocId.getId

fetchSAPTokenWithRetry ::
  ( EncFlow m r,
    CacheFlow m r,
    CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  SAPConfig.SAPServiceConfig ->
  Id DMOC.MerchantOperatingCity ->
  Int ->
  m (Either Text Text)
fetchSAPTokenWithRetry sapCfg mocId maxRetries = do
  cachedToken <- Hedis.get cacheKey
  case (cachedToken :: Maybe Text) of
    Just token -> do
      logInfo "Using cached SAP token"
      pure $ Right token
    Nothing -> go 0
  where
    cacheKey = sapTokenCacheKey mocId
    go attempt = do
      result <- try @_ @SomeException $ SAP.fetchSAPToken sapCfg
      case result of
        Right resp -> do
          Hedis.setExp cacheKey resp.access_token resp.expires_in
          pure $ Right resp.access_token
        Left err -> do
          let attemptsLeft = maxRetries - attempt - 1
          if attemptsLeft > 0
            then do
              logWarning $ "SAP token fetch attempt " <> show (attempt + 1) <> " failed: " <> show err <> ", retrying (" <> show attemptsLeft <> " left)"
              go (attempt + 1)
            else pure $ Left (show err)

callSAPWithRetry ::
  ( EncFlow m r,
    CacheFlow m r,
    CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  SAPConfig.SAPServiceConfig ->
  Text ->
  SAPJournalRequest ->
  Text ->
  Int ->
  m (Either Text SAPJournalResponse)
callSAPWithRetry sapCfg token req label maxRetries = go 0
  where
    go attempt = do
      result <- try @_ @SomeException $ SAP.postJournalEntry sapCfg token req
      case result of
        Right resp -> pure $ Right resp
        Left err -> do
          let attemptsLeft = maxRetries - attempt - 1
          if attemptsLeft > 0
            then do
              logWarning $ "SAP " <> label <> " attempt " <> show (attempt + 1) <> " failed: " <> show err <> ", retrying (" <> show attemptsLeft <> " left)"
              go (attempt + 1)
            else pure $ Left (show err)

hasErrorResponse :: SAPJournalResponse -> Bool
hasErrorResponse resp = any (\hdr -> hdr.msgtyp == Just "E") resp.responseHeaders

handleSAPResponse ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Text ->
  SAPJournalRequest ->
  Either Text SAPJournalResponse ->
  SJE.TransactionType ->
  Int ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  Currency ->
  Maybe Text ->
  Maybe Text ->
  (Id SJE.SapJournalEntry -> Text -> m ()) ->
  m Bool
handleSAPResponse label req result txnType txnCount mId mocid periodStart periodEnd currency mbBapId mbBapName saveTransactionAction =
  case result of
    Left err -> do
      logError $ "SAP " <> label <> " dispatch failed: " <> err
      _ <- saveSapJournalEntries req Nothing SJE.FAILED txnType txnCount mId mocid periodStart periodEnd (Just err) currency mbBapId mbBapName
      pure False
    Right resp
      | hasErrorResponse resp -> do
        logError $ "SAP " <> label <> " dispatch returned error response"
        _ <- saveSapJournalEntries req (Just resp) SJE.FAILED txnType txnCount mId mocid periodStart periodEnd (Just "SAP returned error msgtyp=E") currency mbBapId mbBapName
        pure False
      | otherwise -> do
        forM_ resp.responseHeaders $ \hdr ->
          logInfo $ "SAP " <> label <> " response: batchId=" <> fromMaybe "" hdr.batchId <> " msgtyp=" <> fromMaybe "" hdr.msgtyp
        (sapEntryId, sapBatchId) <- saveSapJournalEntries req (Just resp) SJE.SUCCESS txnType txnCount mId mocid periodStart periodEnd Nothing currency mbBapId mbBapName
        saveTransactionAction sapEntryId sapBatchId
        pure True

-- ---------------------------------------------------------------------------
-- Declarative JV posting
-- ---------------------------------------------------------------------------

-- | Optional header-level attributes for a JV (mirrors SAPJournalHeader attr slots).
data JVHeaderAttrs = JVHeaderAttrs
  { attrName1 :: Maybe Text,
    attrValue1 :: Maybe Text,
    attrName2 :: Maybe Text,
    attrValue2 :: Maybe Text,
    attrName3 :: Maybe Text,
    attrValue3 :: Maybe Text,
    attrName4 :: Maybe Text,
    attrValue4 :: Maybe Text,
    attrName5 :: Maybe Text,
    attrValue5 :: Maybe Text
  }

noHeaderAttrs :: JVHeaderAttrs
noHeaderAttrs = JVHeaderAttrs Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | One GL leg of a journal voucher.
data JVLeg = JVLeg
  { accountKey :: Text,
    direction :: PostingDirection,
    amount :: HighPrecMoney
  }

-- | One JV event: legs + label + txn type + txn count + success callback.
data JVSpec m = JVSpec
  { label :: Text,
    legs :: [JVLeg],
    transactionType :: SJE.TransactionType,
    txnCount :: Int,
    headerAttrs :: JVHeaderAttrs,
    bapId :: Maybe Text,
    bapName :: Maybe Text,
    saveRows :: Id SJE.SapJournalEntry -> Text -> m () -- called on SUCCESS with (sapEntryId, batchId)
  }

-- | Skip SAP POST when this JV label already has SUCCESS for the same period (partial re-run dedup).
skipJvIfAlreadyPostedSuccess ::
  (BeamFlow m r, MonadFlow m) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  Text ->
  SJE.TransactionType ->
  Maybe Text ->
  m Bool
skipJvIfAlreadyPostedSuccess mocid fromTime toTime label txnType mbBapId = do
  mbExisting <-
    QSJE.findSuccessForPeriod
      mocid.getId
      fromTime
      toTime
      label
      txnType
      mbBapId
  case mbExisting of
    Nothing -> pure False
    Just existing -> do
      logWarning $
        "SAP JV duplicate dispatch skipped: existing SUCCESS entry for label="
          <> label
          <> " txnType="
          <> show txnType
          <> " batchId="
          <> existing.batchId
          <> " sapJournalEntryId="
          <> existing.id.getId
          <> " mocId="
          <> mocid.getId
          <> " periodStart="
          <> show fromTime
          <> " periodEnd="
          <> show toTime
      pure True

-- | Build items for each leg, skip if all zero, post to SAP and persist.
postJV ::
  ( BeamFlow m r,
    EncFlow m r,
    CacheFlow m r,
    CoreMetrics m,
    Finance.HasActorInfo m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  SAPConfig.SAPServiceConfig ->
  Text ->
  SAPDispatchJobParams ->
  Currency ->
  JVSpec m ->
  m Bool
postJV sapCfg token params currency spec = do
  let SAPDispatchJobParams
        { merchantId = mId,
          merchantOperatingCityId = mocid,
          maxApiRetries = maxRetries,
          startTime = fromTime,
          endTime = toTime
        } = params
      txnType = spec.transactionType
  if not (any ((/= 0) . (.amount)) spec.legs)
    then do
      logInfo $ "No non-zero items for " <> spec.label <> ", skipping"
      pure True
    else do
      alreadyPosted <- skipJvIfAlreadyPostedSuccess mocid fromTime toTime spec.label txnType spec.bapId
      if alreadyPosted
        then pure True
        else do
          bId <- getNextBatchId
          items <-
            forM (zip [1 :: Int ..] spec.legs) $ \(itemNum, leg) ->
              mkItem bId (show itemNum) leg.accountKey sapCfg.accountMapping leg.direction leg.amount currency
          let filtered = filterZeroItems items
          logInfo $ "Dispatching " <> spec.label <> " to SAP, txnCount=" <> show spec.txnCount
          reqBase <- buildJournalRequestFromItems sapCfg spec.label fromTime params.timeDiffFromUtc filtered
          let req = applyJVHeaderAttrs spec.headerAttrs reqBase
          logInfo $ "SAP journal entry request body = " <> show req
          result <- callSAPWithRetry sapCfg token req spec.label maxRetries
          handleSAPResponse spec.label req result txnType spec.txnCount mId mocid fromTime toTime currency spec.bapId spec.bapName spec.saveRows

applyJVHeaderAttrs :: JVHeaderAttrs -> SAPJournalRequest -> SAPJournalRequest
applyJVHeaderAttrs attrs req = req {headers = map setAttrs req.headers}
  where
    setAttrs :: SAPJournalHeader -> SAPJournalHeader
    setAttrs SAPJournalHeader {..} =
      SAPJournalHeader
        { attrName1 = attrs.attrName1,
          attrValue1 = attrs.attrValue1,
          attrName2 = attrs.attrName2,
          attrValue2 = attrs.attrValue2,
          attrName3 = attrs.attrName3,
          attrValue3 = attrs.attrValue3,
          attrName4 = attrs.attrName4,
          attrValue4 = attrs.attrValue4,
          attrName5 = attrs.attrName5,
          attrValue5 = attrs.attrValue5,
          ..
        }

-- ---------------------------------------------------------------------------
-- Journal Entry Transaction persistence (individual source transactions)
-- ---------------------------------------------------------------------------

-- | Per-row fields that vary between journal_entry_transaction writers.
data JournalTxnRowFields = JournalTxnRowFields
  { debitAmount :: HighPrecMoney,
    creditAmount :: HighPrecMoney,
    description :: Text,
    referenceId :: Maybe Text,
    referenceType :: Maybe JET.ReferenceType,
    transactionType :: SJE.TransactionType,
    status :: Text
  }

saveJournalEntryTransactions ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id SJE.SapJournalEntry ->
  Text ->
  Currency ->
  (row -> JournalTxnRowFields) ->
  [row] ->
  m ()
saveJournalEntryTransactions mId mocId sapEntryId batchId currency projectRow rows = do
  now <- getCurrentTime
  aInfo <- asks (.actorInfo)
  forM_ rows $ \row -> do
    let fields = projectRow row
    txnId <- generateGUID
    QJETExtra.create
      JET.JournalEntryTransaction
        { id = Id txnId,
          debitAmount = fields.debitAmount,
          creditAmount = fields.creditAmount,
          currency,
          description = fields.description,
          referenceId = fields.referenceId,
          referenceType = fields.referenceType,
          sapJournalEntryId = sapEntryId,
          sapBatchId = batchId,
          transactionType = fields.transactionType,
          status = fields.status,
          merchantId = mId.getId,
          merchantOperatingCityId = mocId.getId,
          createdAt = now,
          updatedAt = now,
          createdBy = aInfo.actorType,
          createdById = aInfo.actorId,
          updatedBy = aInfo.actorType,
          updatedById = aInfo.actorId
        }
