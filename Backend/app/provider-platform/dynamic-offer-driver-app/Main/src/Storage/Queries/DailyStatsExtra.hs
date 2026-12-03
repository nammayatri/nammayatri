module Storage.Queries.DailyStatsExtra where

import Data.Time (Day)
import qualified Database.Beam as B
import Domain.Types.DailyStats
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as SP
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.DailyStats as Beam
import Storage.Queries.OrphanInstances.DailyStats ()

-- Extra code goes here --

-- | Per-driver online seconds for the 30/60/90 windows in one scan of [fromDate, toDate].
-- Each sum only includes days on or after its own start. Postgres only, so unflushed Redis rows are not included.
-- Nothing is a query failure. Just [] is a successful query with no matching rows.
sumOnlineDurationSecondsByDriverForWindows ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Id SP.Person] ->
  Day ->
  Day ->
  Day ->
  Day ->
  m (Maybe [(Id SP.Person, Int, Int, Int)])
sumOnlineDurationSecondsByDriverForWindows driverIds fromDate toDate from30 from60 =
  if null driverIds
    then pure (Just [])
    else do
      let sumFrom fromDay stats =
            B.as_ @(Maybe Seconds) $
              B.sum_ $
                B.ifThenElse_
                  (Beam.merchantLocalDate stats B.>=. B.val_ fromDay)
                  (B.coalesce_ [Beam.onlineDuration stats] (B.val_ (Seconds 0)))
                  (B.val_ (Seconds 0))
      dbConf <- getReplicaBeamConfig
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.aggregate_
                ( \stats ->
                    ( B.group_ (Beam.driverId stats),
                      sumFrom from30 stats,
                      sumFrom from60 stats,
                      sumFrom fromDate stats
                    )
                )
                $ B.filter_'
                  ( \stats ->
                      B.sqlBool_ (Beam.driverId stats `B.in_` (B.val_ . getId <$> driverIds))
                        B.&&?. B.sqlBool_ (Beam.merchantLocalDate stats B.>=. B.val_ fromDate)
                        B.&&?. B.sqlBool_ (Beam.merchantLocalDate stats B.<=. B.val_ toDate)
                  )
                  $ B.all_ (BeamCommon.dailyStats BeamCommon.atlasDB)
      case res of
        Right rows ->
          pure $
            Just $
              map
                ( \(driverId, s30, s60, sFull) ->
                    (Id driverId, maybe 0 (.getSeconds) s30, maybe 0 (.getSeconds) s60, maybe 0 (.getSeconds) sFull)
                )
                rows
        Left err -> do
          logTagError "DailyStats" $ "sumOnlineDurationSecondsByDriverForWindows failed: " <> show err
          pure Nothing

findAllInRangeByDriverId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id SP.Person -> Day -> Day -> m [DailyStats]
findAllInRangeByDriverId (Id driverId) from to = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.driverId $ Se.Eq driverId,
          Se.Is Beam.merchantLocalDate $ Se.GreaterThanOrEq from,
          Se.Is Beam.merchantLocalDate $ Se.LessThan to
        ]
    ]

findAllByDatesInAndPayoutStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Day] -> PayoutStatus -> m [DailyStats]
findAllByDatesInAndPayoutStatus dates payoutStatus = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantLocalDate $ Se.In dates,
          Se.Is Beam.payoutStatus $ Se.Eq (Just payoutStatus)
        ]
    ]

findAllByPayoutStatusAndReferralEarningsAndDriver :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => PayoutStatus -> Id SP.Person -> m [DailyStats]
findAllByPayoutStatusAndReferralEarningsAndDriver status (Id driverId) = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.payoutStatus $ Se.Eq (Just status),
          Se.Is Beam.driverId $ Se.Eq driverId,
          Se.Is Beam.referralEarnings $ Se.GreaterThan (Just 0.0)
        ]
    ]

findAllByDateAndPayoutStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Int -> Maybe Int -> Day -> PayoutStatus -> Id DMOC.MerchantOperatingCity -> m [DailyStats]
findAllByDateAndPayoutStatus limit offset merchantLocalDate payoutStatus merchantOpCityId = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.merchantLocalDate $ Se.Eq merchantLocalDate,
          Se.Is Beam.payoutStatus $ Se.Eq (Just payoutStatus),
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just $ getId merchantOpCityId),
          Se.Or
            [ Se.Is Beam.referralEarnings $ Se.GreaterThan (Just 0.0),
              Se.Is Beam.d2dReferralEarnings $ Se.GreaterThan (Just 0.0)
            ]
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findAllInRangeByDriverId_ :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id SP.Person -> Day -> Day -> m [DailyStats]
findAllInRangeByDriverId_ (Id driverId) from to = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.driverId $ Se.Eq driverId,
          Se.Is Beam.merchantLocalDate $ Se.GreaterThanOrEq from,
          Se.Is Beam.merchantLocalDate $ Se.LessThanOrEq to
        ]
    ]

updateOnlineDurationByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id SP.Person ->
  Day ->
  Seconds ->
  m ()
updateOnlineDurationByDriverId driverId merchantLocalDate onlineDuration = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.updatedAt _now,
      Se.Set Beam.onlineDuration $ Just onlineDuration
    ]
    [Se.And [Se.Is Beam.driverId $ Se.Eq (getId driverId), Se.Is Beam.merchantLocalDate $ Se.Eq merchantLocalDate]]

deleteAllByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id SP.Person ->
  m ()
deleteAllByDriverId driverId = do
  deleteWithKV [Se.Is Beam.driverId $ Se.Eq (getId driverId)]

-- | Update only d2d (driver-to-driver) referral fields for payout. Customer referral uses updateReferralStatsByDriverId.
updateD2dReferralStatsByDriverId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  HighPrecMoney ->
  Int ->
  PayoutStatus ->
  Id SP.Person ->
  Day ->
  m ()
updateD2dReferralStatsByDriverId d2dReferralEarnings d2dActivatedValidRides payoutStatus driverId merchantLocalDate = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.d2dReferralEarnings (Just d2dReferralEarnings),
      Se.Set Beam.d2dActivatedValidRides (Just d2dActivatedValidRides),
      Se.Set Beam.payoutStatus (Just payoutStatus),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.driverId $ Se.Eq (getId driverId), Se.Is Beam.merchantLocalDate $ Se.Eq merchantLocalDate]]
