module SharedLogic.Scheduler.Jobs.DailyPassStatusUpdate where

import Data.List (nub)
import qualified Data.Time as Time
import qualified Domain.Action.UI.Pass as DActionPass
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Pass as DPass
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.RiderConfig as Fields
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import SharedLogic.JobScheduler
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Pass as CQPass
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.PurchasedPass as QPurchasedPass
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment

dailyPassStatusUpdate ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EncFlow m r,
    SchedulerFlow r,
    Hedis.HedisFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Job 'DailyPassStatusUpdate ->
  m ExecutionResult
dailyPassStatusUpdate Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      merchantId' = jobData.merchantId
      merchantOpCityId = jobData.merchantOperatingCityId
      autoSchedule = jobData.autoSchedule

  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
      batchSize = max 1 $ fromMaybe 1000 (mbRiderConfig >>= (.passStatusUpdateBatchSize))

  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = Time.utctDay istTime

  expiredCount <- expireBatch merchantOpCityId today batchSize
  let remainingBudget = batchSize - expiredCount
  activatedCount <-
    if remainingBudget > 0
      then activateBatch merchantOpCityId today remainingBudget
      else pure 0

  logInfo $
    "DailyPassStatusUpdate: expired="
      <> show expiredCount
      <> " activated="
      <> show activatedCount
      <> " budget="
      <> show batchSize

  when autoSchedule $
    if expiredCount + activatedCount < batchSize
      then scheduleTomorrow merchantId' merchantOpCityId timeDiffFromUtc istTime
      else createJobIn @_ @'DailyPassStatusUpdate (Just merchantId') (Just merchantOpCityId) 0 jobData

  pure Complete

expireBatch ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Time.Day ->
  Int ->
  m Int
expireBatch merchantOpCityId today batchSize = do
  passes <-
    QPurchasedPass.findAllByStatusesAndEndDateLessThan
      merchantOpCityId
      [DPurchasedPass.Active, DPurchasedPass.PreBooked]
      today
      (Just batchSize)
      (Just 0)
  let passIds = map (.id) passes
  QPurchasedPass.updateStatusByIds DPurchasedPass.Expired passIds
  QPurchasedPassPayment.expireOlderPaymentsByPurchasedPassIds passIds today
  pure (length passes)

activateBatch ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Hedis.HedisFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Time.Day ->
  Int ->
  m Int
activateBatch merchantOpCityId today budget = do
  passes <-
    QPurchasedPass.findAllPreBookedByStartDateRange
      merchantOpCityId
      today
      (Just budget)
      (Just 0)
  let passIds = map (.id) passes
  QPurchasedPass.updateStatusByIds DPurchasedPass.Active passIds
  QPurchasedPassPayment.activatePreBookedPaymentsByPurchasedPassIds passIds today
  photoPassCodes <- passCodesRequiringPhoto passes
  QPurchasedPass.updateStatusToPhotoPendingByIds passIds photoPassCodes today
  QPurchasedPassPayment.updateStatusToPhotoPendingByPurchasedPassIds passIds photoPassCodes today
  grantOnePassPointsForActivated passes today
  pure (length passes)

-- | Credit the purses of One Pass terms that have just started.
--
-- A pre-booked term is deliberately NOT granted at purchase (see 'passOrderStatusHandler'): its
-- points share a purse with the term running today, so crediting early would let today's term spend
-- next month's allowance. This is where that credit lands.
--
-- Narrowed to One Pass passes before any term is read, so a batch of ordinary passes costs one
-- cached catalog lookup and no term reads. Each grant is tried alone: one rider's failure must not
-- stop the rest, and the One Pass sweep retries whatever is left.
grantOnePassPointsForActivated ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Hedis.HedisFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r
  ) =>
  [DPurchasedPass.PurchasedPass] ->
  Time.Day ->
  m ()
grantOnePassPointsForActivated purchasedPasses today = do
  onePassCodes <- onePassPassCodes purchasedPasses
  let onePasses = filter (\purchasedPass -> purchasedPass.passCode `elem` onePassCodes) purchasedPasses
  unless (null onePasses) $ do
    logInfo $ "DailyPassStatusUpdate: crediting " <> show (length onePasses) <> " One Pass purse(s) for terms starting today"
    forM_ onePasses $ \purchasedPass -> do
      -- Every term already due, not only one starting exactly today: if this job misses a day it
      -- activates a pass that started earlier, and an equality match would leave that term
      -- uncredited with no later run selecting it again. Re-granting is a no-op.
      terms <- QPurchasedPassPayment.findAllByPurchasedPassIdAndStatus Nothing Nothing purchasedPass.id [DPurchasedPass.Active] today
      forM_ (filter (\term -> term.startDate <= today) terms) $ \term ->
        void . withTryCatch "DailyPassStatusUpdate:grantOnePassPoints" $ DActionPass.grantOnePassPointsIfApplicable term

-- | Codes of the passes in this batch that are One Pass purses. Enabled and disabled alike: a
-- retired product must still credit the riders still holding it.
onePassPassCodes ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  [DPurchasedPass.PurchasedPass] ->
  m [Text]
onePassPassCodes purchasedPasses = do
  let passTypeIds = nub $ map (.passTypeId) purchasedPasses
  passes <-
    concat
      <$> mapM
        (\passTypeId -> (<>) <$> CQPass.findAllByPassTypeIdAndEnabled passTypeId True <*> CQPass.findAllByPassTypeIdAndEnabled passTypeId False)
        passTypeIds
  fmap (map fst . filter snd) . forM passes $ \pass ->
    (pass.code,) . isJust . (FRFSPassOverride.entryPoints =<<) <$> FRFSPassOverride.entryFromPass pass

-- Codes of the passes in this batch that actually ask for a photo. Enabled and disabled
-- passes both count: retiring a product must not stop collecting photos from the riders
-- still holding it.
passCodesRequiringPhoto ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  [DPurchasedPass.PurchasedPass] ->
  m [Text]
passCodesRequiringPhoto purchasedPasses = do
  passes <- catalogPassesOf purchasedPasses
  pure [pass.code | pass <- passes, DPass.ProfilePicture `elem` pass.documentsRequired]

-- Catalog rows behind a batch, enabled and disabled alike: retiring a product must not stop
-- serving the riders still holding it.
catalogPassesOf ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  [DPurchasedPass.PurchasedPass] ->
  m [DPass.Pass]
catalogPassesOf purchasedPasses =
  concat
    <$> mapM
      (\passTypeId -> (<>) <$> CQPass.findAllByPassTypeIdAndEnabled passTypeId True <*> CQPass.findAllByPassTypeIdAndEnabled passTypeId False)
      (nub $ map (.passTypeId) purchasedPasses)

scheduleTomorrow ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Seconds ->
  UTCTime ->
  m ()
scheduleTomorrow merchantId' merchantOpCityId timeDiffFromUtc istTime = do
  let tzMinutes = getSeconds timeDiffFromUtc `div` 60
      tz = Time.minutesToTimeZone tzMinutes
      tomorrow = Time.addDays 1 (Time.utctDay istTime)
      localTime0100 = Time.LocalTime tomorrow (Time.TimeOfDay 1 0 0)
      tomorrowAt0100UTC = Time.localTimeToUTC tz localTime0100
  now <- getCurrentTime
  let delay = diffUTCTime tomorrowAt0100UTC now
      -- Date-keyed guard: any same-day re-trigger (cron + dashboard, or repeated dashboard
      -- presses) targets the same lock and is dropped, preventing the tomorrow-01:00 queue
      -- from accumulating duplicates.
      lockKey = "DailyPassStatusUpdate:nextRun:" <> merchantOpCityId.getId <> ":" <> show tomorrow
      lockTtlSeconds = max 60 (round delay + 1800)
      nextJobData =
        DailyPassStatusUpdateJobData
          { merchantId = merchantId',
            merchantOperatingCityId = merchantOpCityId,
            autoSchedule = True
          }
  claimed <- Hedis.tryLockRedis lockKey lockTtlSeconds
  if claimed
    then do
      createJobIn @_ @'DailyPassStatusUpdate (Just merchantId') (Just merchantOpCityId) delay nextJobData
      logInfo "DailyPassStatusUpdate: drained, scheduled next run at tomorrow 01:00 local"
    else logInfo "DailyPassStatusUpdate: drained, next-day run already enqueued — skipping reschedule"
