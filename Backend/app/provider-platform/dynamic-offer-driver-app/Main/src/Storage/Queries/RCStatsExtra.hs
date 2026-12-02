module Storage.Queries.RCStatsExtra where

import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.RCStats as Domain
import qualified Domain.Types.VehicleRegistrationCertificate as DRC
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.RCStats as BeamRS
import qualified Storage.Queries.RCStats as QRCStats

-- Extra code goes here --

findById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DRC.VehicleRegistrationCertificate -> m (Maybe RCStats)
findById = QRCStats.findById

findTotalRides :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DRC.VehicleRegistrationCertificate -> m Int
findTotalRides rcId = maybe (pure 0) (pure . Domain.totalRides) =<< QRCStats.findById rcId

incrementTotalRides :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DRC.VehicleRegistrationCertificate -> m Int
incrementTotalRides rcId@(Id rcId') = do
  mbStats <- findById rcId
  case mbStats of
    Nothing -> do
      -- Create entry with totalRides = 1 directly
      now <- getCurrentTime
      let rcStats =
            RCStats
              { rcId = rcId,
                totalRides = 1,
                riderVehicleRatingCount = Nothing,
                riderVehicleRatingSum = Nothing,
                updatedAt = now,
                merchantId = Nothing,
                merchantOperatingCityId = Nothing,
                createdAt = now
              }
      QRCStats.create rcStats
      pure 1
    Just stats -> do
      -- Entry exists, increment it
      let currentRides = stats.totalRides
          newTotalRides = currentRides + 1
      now <- getCurrentTime
      updateOneWithKV
        [ Se.Set (\BeamRS.RCStatsT {BeamRS.totalRides = tr} -> tr) newTotalRides,
          Se.Set BeamRS.updatedAt now
        ]
        [Se.Is BeamRS.rcId (Se.Eq rcId')]
      pure newTotalRides

-- | Adds a rider's rating of the vehicle to the RC's totals: (1, stars) for a ride's first vehicle rating,
-- (0, new - old) when the rider changes it. Reads the row and writes absolute values, so the caller must
-- hold the per-RC lock: two rides of one RC can be rated at the same moment.
addRiderVehicleRating ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Maybe (Id DM.Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  Id DRC.VehicleRegistrationCertificate ->
  Int ->
  Int ->
  m ()
addRiderVehicleRating merchantId merchantOperatingCityId rcId@(Id rcId') countDelta sumDelta = do
  now <- getCurrentTime
  findById rcId >>= \case
    Nothing ->
      -- a change to a rating whose first value never reached the totals has nothing to correct
      when (countDelta > 0) $
        QRCStats.create
          RCStats
            { rcId = rcId,
              totalRides = 0,
              riderVehicleRatingCount = Just countDelta,
              riderVehicleRatingSum = Just sumDelta,
              updatedAt = now,
              merchantId = merchantId,
              merchantOperatingCityId = merchantOperatingCityId,
              createdAt = now
            }
    Just stats ->
      updateOneWithKV
        [ Se.Set (\BeamRS.RCStatsT {BeamRS.riderVehicleRatingCount = c} -> c) (Just $ fromMaybe 0 stats.riderVehicleRatingCount + countDelta),
          Se.Set (\BeamRS.RCStatsT {BeamRS.riderVehicleRatingSum = t} -> t) (Just $ fromMaybe 0 stats.riderVehicleRatingSum + sumDelta),
          Se.Set BeamRS.updatedAt now
        ]
        [Se.Is BeamRS.rcId (Se.Eq rcId')]
