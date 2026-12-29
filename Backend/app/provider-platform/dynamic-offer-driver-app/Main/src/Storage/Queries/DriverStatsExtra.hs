module Storage.Queries.DriverStatsExtra where

import qualified Database.Beam as B
import Domain.Types.DriverInformation
import Domain.Types.DriverStats as Domain
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person
import Domain.Types.Vehicle
import qualified EulerHS.Language as L
import GHC.Float (int2Double)
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import SharedLogic.DriverFee (mkCachedKeyTotalRidesByDriverId)
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.DriverStats as BeamDS
import Storage.Queries.OrphanInstances.DriverStats ()
import Storage.Queries.Person (DriverWithRidesCount (..), fetchDriverInfo)
import Tools.Error

-- Extra code goes here --

findById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> m (Maybe DriverStats)
findById (Id driverId) = findOneWithKV [Se.Is BeamDS.driverId $ Se.Eq driverId]

createInitialDriverStats :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Currency -> DistanceUnit -> Id Driver -> m ()
createInitialDriverStats currency distanceUnit driverId = do
  now <- getCurrentTime
  let dStats =
        DriverStats
          { driverId = driverId,
            idleSince = now,
            totalRides = 0,
            totalEarnings = 0.0,
            totalGrossEarnings = 0.0,
            bonusEarned = 0.0,
            lateNightTrips = 0,
            earningsMissed = 0.0,
            totalDistance = 0,
            ridesCancelled = Just 0,
            totalRidesAssigned = Just 0,
            coinCovertedToCashLeft = 0.0,
            totalCoinsConvertedCash = 0.0,
            currency,
            distanceUnit,
            favRiderCount = 0,
            rating = Nothing,
            totalRatings = Just 0,
            totalRatingScore = Just 0,
            isValidRating = Just False,
            totalPayoutEarnings = 0.0,
            totalIncentiveJourneyEarnings = 0.0,
            totalTipAmount = 0.0,
            totalPayoutAmountPaid = Nothing,
            totalValidActivatedRides = 0,
            totalReferralCounts = 0,
            d2cReferralCount = 0,
            d2dReferralCount = 0,
            updatedAt = now,
            validCustomerCancellationTagCount = 0,
            validDriverCancellationTagCount = 0,
            validCancellationTagsStatsStartDate = Just now,
            numDriversOnboarded = 0,
            numFleetsOnboarded = 0,
            safetyPlusEarnings = 0.0,
            safetyPlusRideCount = 0,
            onlineDuration = Seconds 0,
            blacklistCoinEvents = Nothing,
            coinsConvertedToDirectPayoutCash = 0.0
          }
  createWithKV dStats

updateIdleTime :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> m ()
updateIdleTime (Id driverId) = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamDS.idleSince now
    ]
    [Se.Is BeamDS.driverId (Se.Eq driverId)]

findAllByDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Driver] -> m [DriverStats]
findAllByDriverIds person = findAllWithKV [Se.Is BeamDS.driverId $ Se.In (getId <$> (person <&> (.id)))]

findAllByDriverIdList :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Driver] -> m [DriverStats]
findAllByDriverIdList driverIds =
  if null driverIds
    then pure []
    else findAllWithKV [Se.Is BeamDS.driverId $ Se.In (getId <$> driverIds)]

-- | Sum of online_duration (seconds) for the given drivers. Postgres only, so seconds still in Redis are not included.
-- Nothing is a query failure. Just 0 is a successful sum, including an empty driver list.
sumOnlineDurationSeconds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Id Driver] ->
  m (Maybe Int)
sumOnlineDurationSeconds driverIds =
  if null driverIds
    then pure (Just 0)
    else do
      dbConf <- getReplicaBeamConfig
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.aggregate_
                ( \stats ->
                    B.as_ @(Maybe Seconds) $ B.sum_ (B.coalesce_ [BeamDS.onlineDuration stats] (B.val_ (Seconds 0)))
                )
                $ B.filter_'
                  (\stats -> B.sqlBool_ (BeamDS.driverId stats `B.in_` (B.val_ . getId <$> driverIds)))
                  $ B.all_ (BeamCommon.driverStats BeamCommon.atlasDB)
      case res of
        Right rows ->
          pure $ Just $ maybe 0 (maybe 0 (.getSeconds)) (listToMaybe rows)
        Left err -> do
          logTagError "DriverStats" $ "sumOnlineDurationSeconds failed: " <> show err
          pure Nothing

-- | Same rows as 'findAllByDriverIdList', but Redis is read once and Postgres is queried only for
-- the drivers with no stats row in Redis. driverId is the primary key, so a driver found in Redis is complete.
findAllByDriverIdListInBatch :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Driver] -> m [DriverStats]
findAllByDriverIdListInBatch driverIds =
  if null driverIds
    then pure []
    else findAllWithKVInBatch (clauseFor ids) BeamDS.driverId ids clauseFor
  where
    ids = getId <$> driverIds
    clauseFor driverIdTexts = [Se.Is BeamDS.driverId $ Se.In driverIdTexts]

findAllByDriverIdListFromDb :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Driver] -> m [DriverStats]
findAllByDriverIdListFromDb driverIds =
  if null driverIds
    then pure []
    else findAllWithDb [Se.Is BeamDS.driverId $ Se.In (getId <$> driverIds)]

-- | The driver is idle from now on, or from the given time when this runs later than the ride's end; a later
-- idle time that is stored already (of the driver's next ride) is then kept.
incrementTotalRidesAndTotalDistAndIdleTime :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) => Id Driver -> Meters -> Maybe UTCTime -> m Int
incrementTotalRidesAndTotalDistAndIdleTime (Id driverId') rideDist mbIdleFrom = do
  now <- getCurrentTime
  mbDriverStats <- findOneWithKV [Se.Is BeamDS.driverId (Se.Eq driverId')]
  let (rides, distance) = maybe (0, 0) (Domain.totalRides &&& Domain.totalDistance) mbDriverStats
      newIdleSince = maybe now (\idleFrom -> maybe idleFrom (max idleFrom . Domain.idleSince) mbDriverStats) mbIdleFrom
  updateOneWithKV
    [ Se.Set (\BeamDS.DriverStatsT {..} -> totalRides) (rides + 1),
      Se.Set BeamDS.totalDistance $ (\(Meters m) -> int2Double m) (rideDist + distance),
      Se.Set BeamDS.idleSince newIdleSince,
      Se.Set BeamDS.updatedAt now
    ]
    [Se.Is BeamDS.driverId (Se.Eq driverId')]
  totalRideKey :: (Maybe Int) <- Redis.safeGet $ mkCachedKeyTotalRidesByDriverId (Id driverId')
  case totalRideKey of
    Nothing -> Redis.setExp (mkCachedKeyTotalRidesByDriverId (Id driverId')) (rides + 1) 86400
    Just _ -> void $ Redis.incr Redis.ApproxCounter (mkCachedKeyTotalRidesByDriverId (Id driverId'))
  pure (rides + 1)

findTotalRides :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> m (Int, Meters)
findTotalRides (Id driverId) = maybe (pure (0, 0)) (pure . (Domain.totalRides &&& Domain.totalDistance)) =<< findOneWithKV [Se.Is BeamDS.driverId (Se.Eq driverId)]

findTotalRidesAssigned :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> m (Maybe Int)
findTotalRidesAssigned (Id driverId) = (Domain.totalRidesAssigned =<<) <$> findOneWithKV [Se.Is BeamDS.driverId (Se.Eq driverId)]

incrementTotalRidesAssigned :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> Int -> m ()
incrementTotalRidesAssigned (Id driverId') number = do
  findTotalRidesAssigned (Id driverId') >>= \case
    Nothing -> updateOneWithKV [Se.Set BeamDS.totalRidesAssigned (Just number)] [Se.Is BeamDS.driverId (Se.Eq driverId')]
    Just newRides -> do
      updateOneWithKV [Se.Set BeamDS.totalRidesAssigned (Just (newRides + number))] [Se.Is BeamDS.driverId (Se.Eq driverId')]

setDriverStats :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> Int -> Int -> HighPrecMoney -> m ()
setDriverStats (Id driverId') totalRides cancelledCount missedEarning = do
  now <- getCurrentTime
  res <- findOneWithKV [Se.Is BeamDS.driverId (Se.Eq driverId')]
  case res of
    Nothing -> pure ()
    Just ds ->
      updateOneWithKV
        [ Se.Set BeamDS.updatedAt now,
          Se.Set BeamDS.totalRidesAssigned (liftA2 (+) (Just totalRides) ds.totalRidesAssigned),
          Se.Set BeamDS.ridesCancelled (Just cancelledCount),
          Se.Set BeamDS.earningsMissed $ roundToIntegral missedEarning,
          Se.Set BeamDS.earningsMissedAmount $ Just missedEarning
        ]
        [Se.Is BeamDS.driverId (Se.Eq driverId')]

getDriversSortedOrder :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Integer -> m [DriverStats]
getDriversSortedOrder mbLimitVal = findAllWithOptionsDb [] (Se.Desc BeamDS.totalRides) (Just $ maybe 10 fromInteger mbLimitVal) Nothing

setCancelledRidesCountAndIncrementEarningsMissed :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> Int -> HighPrecMoney -> m ()
setCancelledRidesCountAndIncrementEarningsMissed (Id driverId') cancelledCount missedEarning = do
  now <- getCurrentTime
  res <- findOneWithKV [Se.Is BeamDS.driverId (Se.Eq driverId')]
  case res of
    Nothing -> pure ()
    Just ds ->
      updateOneWithKV
        [ Se.Set BeamDS.updatedAt now,
          Se.Set BeamDS.ridesCancelled (Just cancelledCount),
          Se.Set BeamDS.earningsMissed $ roundToIntegral (ds.earningsMissed + missedEarning),
          Se.Set BeamDS.earningsMissedAmount $ Just (ds.earningsMissed + missedEarning)
        ]
        [Se.Is BeamDS.driverId (Se.Eq driverId')]

updateTotalTipAmountByDelta :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> m ()
updateTotalTipAmountByDelta (Id driverId') tipAmountDelta = do
  now <- getCurrentTime
  res <- findOneWithKV [Se.Is BeamDS.driverId (Se.Eq driverId')]
  whenJust res $ \ds ->
    updateOneWithKV
      [ Se.Set BeamDS.updatedAt now,
        Se.Set BeamDS.totalTipAmount $ Just (max 0 (ds.totalTipAmount + tipAmountDelta))
      ]
      [Se.Is BeamDS.driverId (Se.Eq driverId')]

incrementTotalEarningsAndBonusEarnedAndLateNightTrip :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> HighPrecMoney -> HighPrecMoney -> Int -> m ()
incrementTotalEarningsAndBonusEarnedAndLateNightTrip (Id driverId') increasedEarning increasedGrossEarning increasedBonus tripCount = do
  now <- getCurrentTime
  res <- findOneWithKV [Se.Is BeamDS.driverId (Se.Eq driverId')]
  case res of
    Nothing -> pure ()
    Just ds ->
      updateOneWithKV
        [ Se.Set BeamDS.updatedAt now,
          Se.Set BeamDS.totalEarnings $ roundToIntegral (ds.totalEarnings + increasedEarning),
          Se.Set BeamDS.totalEarningsAmount $ Just (ds.totalEarnings + increasedEarning),
          Se.Set BeamDS.totalGrossEarnings $ Just (ds.totalGrossEarnings + increasedGrossEarning),
          Se.Set BeamDS.bonusEarned $ roundToIntegral (ds.bonusEarned + increasedBonus),
          Se.Set BeamDS.bonusEarnedAmount $ Just (ds.bonusEarned + increasedBonus),
          Se.Set BeamDS.lateNightTrips (ds.lateNightTrips + tripCount)
        ]
        [Se.Is BeamDS.driverId (Se.Eq driverId')]

updateCoinToCashByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> m ()
updateCoinToCashByDriverId driverId amountToAdd = do
  now <- getCurrentTime
  mbDriverStat <- findById driverId
  case mbDriverStat of
    Just driverStat -> do
      updateWithKV
        [ Se.Set BeamDS.coinCovertedToCashLeft $ Just (driverStat.coinCovertedToCashLeft + amountToAdd),
          Se.Set BeamDS.updatedAt now
        ]
        [Se.Is BeamDS.driverId (Se.Eq (getId driverId))]
    Nothing -> pure ()

-- | Bump lifetime IJ reward ₹ (Cash/NetOff/Coins→cash/SWO estimate). No-op when amount <= 0 or row missing.
incrementTotalIncentiveJourneyEarnings :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> m ()
incrementTotalIncentiveJourneyEarnings driverId amountToAdd = do
  when (amountToAdd > 0) $ do
    now <- getCurrentTime
    mbDriverStat <- findById driverId
    case mbDriverStat of
      Just driverStat ->
        updateWithKV
          [ Se.Set BeamDS.totalIncentiveJourneyEarnings $ Just (driverStat.totalIncentiveJourneyEarnings + amountToAdd),
            Se.Set BeamDS.updatedAt now
          ]
          [Se.Is BeamDS.driverId (Se.Eq (getId driverId))]
      Nothing -> pure ()

updateCoinFieldsByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> m ()
updateCoinFieldsByDriverId driverId amount = do
  now <- getCurrentTime
  mbDriverStat <- findById driverId
  case mbDriverStat of
    Just driverStat -> do
      updateWithKV
        [ Se.Set BeamDS.coinCovertedToCashLeft $ Just (driverStat.coinCovertedToCashLeft + amount),
          Se.Set BeamDS.totalCoinsConvertedCash $ Just (driverStat.totalCoinsConvertedCash + amount),
          Se.Set BeamDS.updatedAt now
        ]
        [Se.Is BeamDS.driverId (Se.Eq (getId driverId))]
    Nothing -> pure ()

updateCoinsFieldsForDirectPayout :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> m ()
updateCoinsFieldsForDirectPayout driverId amount = do
  now <- getCurrentTime
  mbDriverStat <- findById driverId
  case mbDriverStat of
    Just driverStat -> do
      updateWithKV
        [ Se.Set BeamDS.totalCoinsConvertedCash $ Just (driverStat.totalCoinsConvertedCash + amount),
          Se.Set BeamDS.coinsConvertedToDirectPayoutCash $ Just (driverStat.coinsConvertedToDirectPayoutCash + amount),
          Se.Set BeamDS.updatedAt now
        ]
        [Se.Is BeamDS.driverId (Se.Eq (getId driverId))]
    Nothing -> pure ()

setMissedEarnings :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> m ()
setMissedEarnings (Id driverId') missedEarnings = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDS.updatedAt now,
      Se.Set BeamDS.earningsMissedAmount $ Just missedEarnings,
      Se.Set BeamDS.earningsMissed $ roundToIntegral missedEarnings
    ]
    [Se.Is BeamDS.driverId (Se.Eq driverId')]

decFavouriteRiderCount :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> m ()
decFavouriteRiderCount driverId = do
  mbDriverDetail <- findById driverId
  case mbDriverDetail of
    Just driverDetail -> updateOneWithKV [Se.Set BeamDS.favRiderCount (driverDetail.favRiderCount - 1)] [Se.Is BeamDS.driverId (Se.Eq driverId.getId)]
    Nothing -> pure ()

incFavouriteRiderCount :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> m ()
incFavouriteRiderCount driverId = do
  mbDriverDetail <- findById driverId
  case mbDriverDetail of
    Just driverDetail -> updateOneWithKV [Se.Set BeamDS.favRiderCount (driverDetail.favRiderCount + 1)] [Se.Is BeamDS.driverId (Se.Eq driverId.getId)]
    Nothing -> pure ()

updateAverageRating :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> Maybe Int -> Maybe Int -> Maybe Bool -> m ()
updateAverageRating (Id driverId') totalRatingsCount' totalRatingScore' isValidRating' = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set (\BeamDS.DriverStatsT {..} -> totalRatings) totalRatingsCount',
      Se.Set (\BeamDS.DriverStatsT {..} -> totalRatingScore) totalRatingScore',
      Se.Set BeamDS.isValidRating isValidRating',
      Se.Set BeamDS.updatedAt now
    ]
    [Se.Is BeamDS.driverId (Se.Eq driverId')]

fetchDriverInfoWithRidesCount :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> Maybe (DbHash, Text) -> Maybe Text -> Maybe DbHash -> Maybe DbHash -> Maybe Text -> Maybe (Id Person) -> Maybe Text -> m (Maybe DriverWithRidesCount)
fetchDriverInfoWithRidesCount merchant moCity mbMobileNumberDbHashWithCode mbVehicleNumber mbDlNumberHash mbRcNumberHash email mbDriverId mbOperatorBadgeToken = do
  mbDriverInfo <- fetchDriverInfo merchant moCity mbMobileNumberDbHashWithCode mbVehicleNumber mbDlNumberHash mbRcNumberHash email mbDriverId mbOperatorBadgeToken
  addRidesCount `mapM` mbDriverInfo
  where
    addRidesCount :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => (Person, DriverInformation, Maybe Vehicle) -> m DriverWithRidesCount
    addRidesCount (person, info, vehicle) = do
      driverStats <- findById person.id >>= fromMaybeM DriverInfoNotFound
      let ridesCount = Just driverStats.totalRides
      pure (mkDriverWithRidesCount (person, info, vehicle, ridesCount))

mkDriverWithRidesCount :: (Person, DriverInformation, Maybe Vehicle, Maybe Int) -> DriverWithRidesCount
mkDriverWithRidesCount (person, info, vehicle, ridesCount) = DriverWithRidesCount {..}

incSafetyPlusRiderCountAndEarnings :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Driver -> HighPrecMoney -> m ()
incSafetyPlusRiderCountAndEarnings driverId safetyPlusEarnings = do
  mbDriverDetail <- findById driverId
  case mbDriverDetail of
    Just driverDetail -> do
      updateOneWithKV
        [ Se.Set BeamDS.safetyPlusRideCount $ Just (driverDetail.safetyPlusRideCount + 1),
          Se.Set BeamDS.safetyPlusEarnings $ Just (driverDetail.safetyPlusEarnings + safetyPlusEarnings)
        ]
        [Se.Is BeamDS.driverId (Se.Eq driverId.getId)]
    Nothing -> pure ()
