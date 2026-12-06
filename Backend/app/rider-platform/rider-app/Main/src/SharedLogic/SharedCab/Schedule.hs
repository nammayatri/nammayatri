{-# LANGUAGE AllowAmbiguousTypes #-}

module SharedLogic.SharedCab.Schedule
  ( ChainVerdict (..),
    chainVerdict,
    claimedTick,
    ensureDemandNudgeJob,
    ownDemandNudgeChain,
    claimDemandNudgeRun,
    scheduleNextDemandNudge,
  )
where

import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.JobScheduler
import SharedLogic.SharedCab.Booking (shared)
import Storage.Beam.SchedulerJob ()

data Chain m = Chain Text Int (Text -> m ())

chain ::
  forall (e :: RiderJobType) m r.
  (JobFlow RiderJobType e, JobCreator r m) =>
  Text ->
  Int ->
  Int ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  (Text -> JobContent e) ->
  Chain m
chain guardKey guardTtlSec intervalSec merchantId mocId jobData =
  Chain guardKey guardTtlSec $ createJobIn @_ @e (Just merchantId) (Just mocId) (intToNominalDiffTime intervalSec) . jobData

setNx :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Int -> m Bool
setNx key ttl = shared $ Redis.setNxExpire key ttl ()

ensureChain :: (Redis.HedisFlow m r, MonadFlow m) => Chain m -> m ()
ensureChain (Chain guardKey guardTtlSec enqueue) = do
  chainId <- generateGUIDText
  whenM (shared $ Redis.setNxExpire guardKey guardTtlSec chainId) $
    withTryCatch "sharedCab:ensureChain" (enqueue chainId) >>= \case
      Right () -> pure ()
      Left err -> do
        -- no job carries this id: free the guard, unless a newer chain already holds it, so the next seed is not blocked for its TTL
        live <- shared $ Redis.safeGet guardKey
        when (live == Just chainId) $ shared $ Redis.del guardKey
        throwM err

scheduleNext :: (Redis.HedisFlow m r, MonadFlow m) => Chain m -> Text -> m ()
scheduleNext = scheduleNextWith True

-- | The next tick either refreshes the guard with its chain id and enqueues, or only enqueues. A tick that could not read the guard
-- must not write it: it does not know the guard still names its chain, and a stale chain would take it over from the live one.
scheduleNextWith :: (Redis.HedisFlow m r, MonadFlow m) => Bool -> Chain m -> Text -> m ()
scheduleNextWith refreshGuard (Chain guardKey guardTtlSec enqueue) chainId = do
  when refreshGuard $ shared $ Redis.setExp guardKey chainId guardTtlSec
  enqueue chainId

-- | What a tick does with the guard it finds: its own chain's id (go on), none (the guard lapsed: take it back, unless a seed
-- wins the race), or another chain's id (stop).
data ChainVerdict = Mine | Adopt | Foreign
  deriving (Eq, Show)

chainVerdict :: Maybe Text -> Maybe Text -> ChainVerdict
chainVerdict Nothing _ = Adopt
chainVerdict (Just live) mine = if mine == Just live then Mine else Foreign

-- | Runs a tick's body only if its chain still holds the guard; the body gets the chain id to hand to its next tick. A tick of
-- a chain that a lapse and a re-seed replaced finds the new id and ends here.
ownChain :: (Redis.HedisFlow m r, MonadFlow m) => Chain m -> Maybe Text -> (Text -> m ()) -> m ()
ownChain chain'@(Chain guardKey guardTtlSec _) mbChainId body = do
  fresh <- generateGUIDText
  let chainId = fromMaybe fresh mbChainId
  -- a guard that cannot be read leaves the chain's fate unknown: keep it going, a duplicate dies at its next tick
  withTryCatch "sharedCab:ownChain" (shared $ Redis.safeGet guardKey) >>= \case
    Left err -> logError ("sharedCab chain " <> guardKey <> ": guard unreadable, keeping the chain: " <> show err) >> scheduleNextWith False chain' chainId
    Right live -> case chainVerdict live mbChainId of
      Mine -> body chainId
      Adopt -> whenM (shared $ Redis.setNxExpire guardKey guardTtlSec chainId) (body chainId)
      Foreign -> logInfo $ "sharedCab chain " <> guardKey <> ": guard names another chain; this one ends"

guardTickMultiple :: Int
guardTickMultiple = 2

-- | A tick's run claim and body, then the next tick even when either throws, or one Redis or DB hiccup ends the city's chain for
-- good. A tick whose run was already claimed (the producer dispatched its job twice) ends without scheduling.
claimedTick :: (MonadMask m, MonadIO m) => m Bool -> m () -> m () -> m ()
claimedTick claim body next = do
  dropped <- liftIO (newIORef False)
  (claim >>= \claimed -> if claimed then body else liftIO (writeIORef dropped True))
    `finally` (liftIO (readIORef dropped) >>= \isDropped -> unless isDropped next)

demandNudgeChain :: JobCreator r m => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Int -> Chain m
demandNudgeChain merchantId mocId intervalSec =
  chain @'SharedCabDemandNudge (nudgeJobGuardKey mocId) (guardTickMultiple * intervalSec) intervalSec merchantId mocId $
    \chainId -> SharedCabDemandNudgeJobData {merchantId, merchantOperatingCityId = mocId, chainId = Just chainId}

ensureDemandNudgeJob :: JobCreator r m => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Int -> m ()
ensureDemandNudgeJob merchantId mocId = ensureChain . demandNudgeChain merchantId mocId

ownDemandNudgeChain :: JobCreator r m => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Int -> Maybe Text -> (Text -> m ()) -> m ()
ownDemandNudgeChain merchantId mocId = ownChain . demandNudgeChain merchantId mocId

claimDemandNudgeRun :: (Redis.HedisFlow m r, MonadFlow m) => Id DMOC.MerchantOperatingCity -> Int -> m Bool
claimDemandNudgeRun mocId intervalSec = setNx (nudgeTickKey mocId) (max 1 (intervalSec - 5))

scheduleNextDemandNudge :: JobCreator r m => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Int -> Text -> m ()
scheduleNextDemandNudge merchantId mocId = scheduleNext . demandNudgeChain merchantId mocId

nudgeJobGuardKey :: Id DMOC.MerchantOperatingCity -> Text
nudgeJobGuardKey cityId = "sharedcab:nudgeJob:" <> cityId.getId

nudgeTickKey :: Id DMOC.MerchantOperatingCity -> Text
nudgeTickKey cityId = "sharedcab:nudgeTick:" <> cityId.getId
