{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.MerchantConfig
  ( updateCustomerFraudCounters,
    updateCancelledByDriverFraudCounters,
    updateSearchFraudCounters,
    updateTotalRidesCounters,
    updateTotalRidesInWindowCounters,
    anyFraudDetected,
    mkCancellationKey,
    mkCancellationByDriverKey,
    blockCustomer,
    getRidesCountInWindow,
    checkAuthFraudByIP,
    customerAuthBlock,
    blockCustomerByIP,
    updateCustomerAuthCountersByIP,
    decrementCustomerAuthCountersByIP,
    isIPBlocked,
    updateCustomerAuthCountersByPhone,
    checkAuthLimitExceededByPhone,
    checkPersonAuthNotBlocked,
    trackAuthAttemptByIP,
  )
where

import Data.Foldable.Extra
import qualified Domain.Types.BookingStatus as BT
import qualified Domain.Types.CustomerBlockTransactions as DCBT
import qualified Domain.Types.MerchantConfig as DMC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceUsageConfig as Fields
import qualified Domain.Types.Person as Person
import qualified Domain.Types.RegistrationToken as Fields
import qualified Domain.Types.SearchRequest as DSR
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto hiding (isNothing)
import Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters as Fields
import Kernel.Utils.Common
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Storage.Clickhouse.Booking as CHB
import qualified Storage.Clickhouse.Person as CHP
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.RegistrationToken as RT
import Tools.Auth (authTokenCacheKey)
import Tools.Error (CustomAuthError (..))

data Factors = MoreCancelling | MoreSearching | MoreCancelledByDriver | TotalRides | TotalRidesInWindow

mkCancellationKey :: Text -> Text -> Text
mkCancellationKey ind idtxt = "Customer:CancellationCount:" <> idtxt <> ":" <> ind

mkCancellationByDriverKey :: Text -> Text -> Text
mkCancellationByDriverKey ind idtxt = "Customer:CancellationByDriverCount:" <> idtxt <> ":" <> ind

mkSearchCounterKey :: Text -> Text -> Text
mkSearchCounterKey ind idtxt = "Customer:SearchCounter:" <> idtxt <> ":" <> ind

mkRideWindowCountKey :: Text -> Text -> Text
mkRideWindowCountKey ind idtxt = "Customer:RidesCount:" <> idtxt <> ":" <> ind

mkAuthCounterKey :: Text -> Text -> Text
mkAuthCounterKey ind idtxt = "Customer:AuthCount: " <> idtxt <> ":" <> ind

updateSearchFraudCounters :: (CacheFlow m r, MonadFlow m) => Id Person.Person -> [DMC.MerchantConfig] -> m ()
updateSearchFraudCounters riderId merchantConfigs = Redis.withNonCriticalCrossAppRedis $ do
  mapM_ (\mc -> incrementCount mc.id.getId mc.fraudSearchCountWindow) merchantConfigs
  where
    incrementCount ind = SWC.incrementWindowCount (mkSearchCounterKey ind riderId.getId)

updateCancelledByDriverFraudCounters :: (CacheFlow m r, MonadFlow m) => Id Person.Person -> [DMC.MerchantConfig] -> m ()
updateCancelledByDriverFraudCounters riderId merchantConfigs = Redis.withNonCriticalCrossAppRedis $ do
  mapM_ (\mc -> incrementCount mc.id.getId mc.fraudBookingCancelledByDriverCountWindow) merchantConfigs
  where
    incrementCount ind = SWC.incrementWindowCount (mkCancellationByDriverKey ind riderId.getId)

updateCustomerFraudCounters :: (CacheFlow m r, MonadFlow m) => Id Person.Person -> [DMC.MerchantConfig] -> m ()
updateCustomerFraudCounters riderId merchantConfigs = Redis.withNonCriticalCrossAppRedis $ do
  mapM_ (\mc -> incrementCount mc.id.getId mc.fraudBookingCancellationCountWindow) merchantConfigs
  where
    incrementCount ind = SWC.incrementWindowCount (mkCancellationKey ind riderId.getId)

updateCustomerAuthCountersByIP :: (CacheFlow m r, MonadFlow m) => Text -> [DMC.MerchantConfig] -> m ()
updateCustomerAuthCountersByIP clientIP merchantConfigs = Redis.withNonCriticalCrossAppRedis $ do
  mapM_ (\mc -> whenJust mc.fraudAuthCountWindow $ \window -> incrementCount mc.id.getId window) merchantConfigs
  where
    incrementCount ind = SWC.incrementWindowCount (mkAuthCounterKey ind clientIP)

decrementCustomerAuthCountersByIP :: (CacheFlow m r, MonadFlow m) => Text -> [DMC.MerchantConfig] -> m ()
decrementCustomerAuthCountersByIP clientIP merchantConfigs = Redis.withNonCriticalCrossAppRedis $ do
  mapM_ (\mc -> whenJust mc.fraudAuthCountWindow $ \window -> decrementCount mc.id.getId window) merchantConfigs
  where
    decrementCount ind = SWC.decrementWindowCount (mkAuthCounterKey ind clientIP)

updateTotalRidesCounters :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r, CacheFlow m r, EsqDBReplicaFlow m r, ClickhouseFlow m r) => Person.Person -> Maybe Bool -> m ()
updateTotalRidesCounters rider isValidRide = do
  totalRidesCount <- getTotalRidesCountForEndRide rider
  -- the valid count goes up only when the BPP marked the ride valid; a missing flag (non value-add NP) is not counted
  -- a NULL count (rider created before the column) starts at 0, past rides are not backfilled
  let isValid = isValidRide == Just True
      updTotalValidRidesCount
        | isValid || isNothing rider.totalValidRidesCount = Just (fromMaybe 0 rider.totalValidRidesCount + if isValid then 1 else 0)
        | otherwise = Nothing
  QP.updateTotalRidesCounts rider.id ((+ 1) <$> totalRidesCount) updTotalValidRidesCount

updateTotalRidesInWindowCounters :: (CacheFlow m r, MonadFlow m) => Id Person.Person -> [DMC.MerchantConfig] -> m ()
updateTotalRidesInWindowCounters riderId merchantConfigs = Redis.withNonCriticalCrossAppRedis $ do
  mapM_ (\mc -> incrementCount mc.id.getId mc.fraudRideCountWindow) merchantConfigs
  where
    incrementCount ind = SWC.incrementWindowCount (mkRideWindowCountKey ind riderId.getId)

getTotalRidesCountForEndRide :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r, EsqDBReplicaFlow m r, ClickhouseFlow m r) => Person.Person -> m (Maybe Int)
getTotalRidesCountForEndRide rider
  | Just totalRidesCount <- rider.totalRidesCount = pure (Just totalRidesCount)
  | otherwise = do
    totalCount <- CHP.findTotalRidesCountByPersonId rider.id
    maybe (pure Nothing) (pure $ CHB.findCountByRiderIdAndStatus rider.id BT.COMPLETED rider.createdAt) totalCount

getRidesCountInWindow ::
  (HedisFlow m r, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, ClickhouseFlow m r) =>
  Id Person.Person ->
  Int ->
  Int ->
  UTCTime ->
  m Int
getRidesCountInWindow riderId start window currTime =
  Redis.withNonCriticalCrossAppRedis $ do
    let startTime = addUTCTime (fromIntegral (- start)) currTime
        endTime = addUTCTime (fromIntegral window) startTime
    CHB.findCountByRideIdStatusAndTime riderId BT.COMPLETED startTime endTime

anyFraudDetected :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r, EsqDBReplicaFlow m r, ClickhouseFlow m r) => Id Person.Person -> Id DMOC.MerchantOperatingCity -> [DMC.MerchantConfig] -> Maybe DSR.SearchRequest -> m (Maybe DMC.MerchantConfig)
anyFraudDetected riderId merchantOperatingCityId mSearchReq = checkFraudDetected riderId merchantOperatingCityId [MoreCancelling, MoreCancelledByDriver, MoreSearching, TotalRides, TotalRidesInWindow] mSearchReq

checkFraudDetected :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, ClickhouseFlow m r) => Id Person.Person -> Id DMOC.MerchantOperatingCity -> [Factors] -> [DMC.MerchantConfig] -> Maybe DSR.SearchRequest -> m (Maybe DMC.MerchantConfig)
checkFraudDetected riderId merchantOperatingCityId factors merchantConfigs mSearchReq = Redis.withNonCriticalCrossAppRedis $ do
  useFraudDetection <- maybe False (.useFraudDetection) <$> getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  if useFraudDetection
    then findM (\mc -> and <$> mapM (getFactorResult mc) factors) merchantConfigs
    else pure Nothing
  where
    getFactorResult mc factor =
      case factor of
        MoreCancelling -> do
          cancelledBookingCount :: Int <- sum . catMaybes <$> SWC.getCurrentWindowValues (mkCancellationKey mc.id.getId riderId.getId) mc.fraudBookingCancellationCountWindow
          pure $ cancelledBookingCount >= mc.fraudBookingCancellationCountThreshold
        MoreCancelledByDriver -> do
          cancelledBookingByDriverCount :: Int <- sum . catMaybes <$> SWC.getCurrentWindowValues (mkCancellationByDriverKey mc.id.getId riderId.getId) mc.fraudBookingCancelledByDriverCountWindow
          pure $ cancelledBookingByDriverCount >= mc.fraudBookingCancelledByDriverCountThreshold
        MoreSearching -> do
          searchCount :: Int <- sum . catMaybes <$> SWC.getCurrentWindowValues (mkSearchCounterKey mc.id.getId riderId.getId) mc.fraudSearchCountWindow
          pure $ searchCount >= mc.fraudSearchCountThreshold
        TotalRides -> pure $ maybe False (\count' -> count' <= mc.fraudBookingTotalCountThreshold && count' > 0) (mSearchReq >>= DSR.totalRidesCount)
        TotalRidesInWindow -> do
          windowValueList <- SWC.getCurrentWindowValues (mkRideWindowCountKey mc.id.getId riderId.getId) mc.fraudRideCountWindow
          let timeInterval = SWC.convertPeriodTypeToSeconds mc.fraudRideCountWindow.periodType
          let intervals = [0, (fromIntegral timeInterval) .. ((length windowValueList -1) * fromIntegral timeInterval)]
          currTime <- getCurrentTime
          let roundedTime = SWC.incrementPeriod mc.fraudRideCountWindow.periodType currTime
              actualTime = addUTCTime (- fromIntegral timeInterval) roundedTime
              swo = mc.fraudRideCountWindow
              keyList = SWC.getkeysForLastPeriods swo actualTime $ SWC.makeSlidingWindowKey mc.fraudRideCountWindow.periodType (mkRideWindowCountKey mc.id.getId riderId.getId)
              list = zip3 windowValueList intervals keyList
          rideCount <-
            mapM
              ( \(key, _, _) -> case key of
                  Just res -> return res
                  Nothing -> return 0
              )
              list

          let totalRideCount = sum rideCount
          return $ totalRideCount <= mc.fraudRideCountThreshold

checkAuthFraudByIP :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, ClickhouseFlow m r) => [DMC.MerchantConfig] -> Text -> m (Bool, Maybe (Id DMC.MerchantConfig))
checkAuthFraudByIP mc clientIP = Redis.withNonCriticalCrossAppRedis $ do
  let configsWithThreshold = filter (\mc' -> isJust mc'.fraudAuthCountThreshold) mc

  results <- forM configsWithThreshold $ \selectedMc -> do
    fraudDetected <- case selectedMc.fraudAuthCountWindow of
      Nothing -> pure False
      Just window -> do
        authCount :: Int <- sum . catMaybes <$> SWC.getCurrentWindowValues (mkAuthCounterKey selectedMc.id.getId clientIP) window
        let threshold = selectedMc.fraudAuthCountThreshold
        let isOverThreshold = maybe False (authCount >=) threshold

        when isOverThreshold $ do
          logInfo $ "Auth fraud detected for IP " <> clientIP <> " with count " <> show authCount
          SWC.deleteCurrentWindowValues (mkAuthCounterKey selectedMc.id.getId clientIP) window

        pure isOverThreshold

    pure (fraudDetected, if fraudDetected then Just selectedMc.id else Nothing)

  let authFraudDetected = any fst results
  let fraudMerchantConfigId = listToMaybe [mcId | (True, Just mcId) <- results]

  pure (authFraudDetected, fraudMerchantConfigId)

blockCustomer :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r) => Id Person.Person -> Maybe (Id DMC.MerchantConfig) -> Maybe Text -> DCBT.BlockedBy -> Maybe Text -> m ()
blockCustomer riderId mcId blockedReason blockedBy requestorId = do
  regTokens <- RT.findAllByPersonId riderId
  for_ regTokens $ \regToken -> do
    let key = authTokenCacheKey regToken.token
    void $ Redis.del key
  _ <- RT.deleteByPersonId riderId
  void $ QP.updatingEnabledAndBlockedState riderId mcId True blockedReason blockedBy requestorId

customerAuthBlock :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r) => Id Person.Person -> Maybe (Id DMC.MerchantConfig) -> Maybe Minutes -> m ()
customerAuthBlock riderId mcId blockDurationMinutes = do
  regTokens <- RT.findAllByPersonId riderId
  for_ regTokens $ \regToken -> do
    let key = authTokenCacheKey regToken.token
    void $ Redis.del key

  blockedUntil <- case blockDurationMinutes of
    Nothing -> pure Nothing
    Just mins -> Just . addUTCTime (fromIntegral (mins * 60)) <$> getCurrentTime
  _ <- RT.deleteByPersonId riderId
  void $ QP.updatingAuthEnabledAndBlockedState riderId mcId (Just True) blockedUntil

blockCustomerByIP :: (CacheFlow m r, MonadFlow m) => Text -> Maybe (Id DMC.MerchantConfig) -> Maybe Minutes -> m ()
blockCustomerByIP clientIP _mcId blockDurationMinutes = Redis.withNonCriticalCrossAppRedis $ do
  let blockKey = "Customer:IPBlocked:" <> clientIP
  case blockDurationMinutes of
    Nothing -> return ()
    Just mins -> do
      let ttlSeconds = fromIntegral mins * 60
      void $ Redis.setExp blockKey ("true" :: Text) ttlSeconds
  logInfo $ "IP " <> clientIP <> " has been blocked for " <> show blockDurationMinutes <> " minutes"

isIPBlocked :: (CacheFlow m r, MonadFlow m) => Text -> m Bool
isIPBlocked clientIP = Redis.withNonCriticalCrossAppRedis $ do
  let whitelistKey = "whitelisted_ip:" <> clientIP
  whitelistResult <- Redis.get whitelistKey
  case whitelistResult of
    Just (_ :: Text) -> return False
    Nothing -> do
      let blockKey = "Customer:IPBlocked:" <> clientIP
      blockResult <- Redis.get blockKey
      return $ isJust (blockResult :: Maybe Text)

-- | Redis key for the phone-number-hashed auth sliding-window counter.
-- The phone number is passed as a hash (never the raw number) so no PII is stored in Redis.
mkPhoneAuthCounterKey :: Text -> Text -> Text
mkPhoneAuthCounterKey windowTag phoneNumberHash = "Customer:PhoneAuthCount:" <> phoneNumberHash <> ":" <> windowTag

-- | Increment both configured phone-number auth sliding windows using the first
-- merchant config (if any). No-op for a window that is not configured (Nothing).
updateCustomerAuthCountersByPhone :: (CacheFlow m r, MonadFlow m) => Text -> [DMC.MerchantConfig] -> m ()
updateCustomerAuthCountersByPhone phoneNumberHash merchantConfigs = Redis.withNonCriticalCrossAppRedis $
  whenJust (listToMaybe merchantConfigs) $ \mc -> do
    whenJust mc.authPhoneNumberCountWindow1 $ SWC.incrementWindowCount (mkPhoneAuthCounterKey "W1" phoneNumberHash)
    whenJust mc.authPhoneNumberCountWindow2 $ SWC.incrementWindowCount (mkPhoneAuthCounterKey "W2" phoneNumberHash)

-- | Returns @Just resetSeconds@ (the tripped window's length in seconds) when the phone
-- number has already reached a configured sliding-window auth limit; @Nothing@ otherwise.
-- Only the first merchant config (if any) is consulted.
-- A window is enforced only when BOTH its threshold and window options are configured.
checkAuthLimitExceededByPhone :: (CacheFlow m r, MonadFlow m) => [DMC.MerchantConfig] -> Text -> m (Maybe Int)
checkAuthLimitExceededByPhone merchantConfigs phoneNumberHash = Redis.withNonCriticalCrossAppRedis $
  case listToMaybe merchantConfigs of
    Nothing -> pure Nothing
    Just mc -> do
      r1 <- windowExceeded "W1" mc.authPhoneNumberCountWindow1 mc.authPhoneNumberCountThreshold1
      case r1 of
        Just _ -> pure r1
        Nothing -> windowExceeded "W2" mc.authPhoneNumberCountWindow2 mc.authPhoneNumberCountThreshold2
  where
    windowExceeded windowTag mbWindow mbThreshold =
      case (mbWindow, mbThreshold) of
        (Just window, Just threshold) -> do
          authCount <- SWC.getCurrentWindowCount (mkPhoneAuthCounterKey windowTag phoneNumberHash) window
          if authCount >= fromIntegral threshold
            then do
              logInfo $ "Phone-number auth rate limit hit for window " <> windowTag <> " with count " <> show authCount
              pure $ Just (fromIntegral window.period * fromIntegral (SWC.convertPeriodTypeToSeconds window.periodType) :: Int)
            else pure Nothing
        _ -> pure Nothing

-- | App login's rider check, shared with the partner account link page: a rider whose
-- auth block is still running is refused.
checkPersonAuthNotBlocked :: MonadFlow m => UTCTime -> Person.Person -> m ()
checkPersonAuthNotBlocked now person =
  when (fromMaybe False person.authBlocked && maybe False (now <) person.blockedUntil) $ throwError IpHitsLimitExceeded

-- | App login's background bookkeeping, shared with the partner account link page: lift
-- a rider block that has run out, count this IP towards the fraud threshold, and block
-- the IP once it crosses it.
trackAuthAttemptByIP ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, ClickhouseFlow m r) =>
  UTCTime ->
  Person.Person ->
  Maybe Text ->
  [DMC.MerchantConfig] ->
  Maybe Minutes ->
  m ()
trackAuthAttemptByIP now person mbClientIP merchantConfigs blockedUntilInMins =
  fork "Fraud Auth Check Processing" $ do
    when (fromMaybe False person.authBlocked || maybe False (now >) person.blockedUntil) $ QP.updatingAuthEnabledAndBlockedState person.id Nothing (Just False) Nothing
    whenJust mbClientIP $ \clientIP -> do
      updateCustomerAuthCountersByIP clientIP merchantConfigs
      (isFraudDetected, mbMerchantConfigId) <- checkAuthFraudByIP merchantConfigs clientIP
      when isFraudDetected $
        whenJust mbMerchantConfigId $ \mcId ->
          blockCustomerByIP clientIP (Just mcId) blockedUntilInMins
