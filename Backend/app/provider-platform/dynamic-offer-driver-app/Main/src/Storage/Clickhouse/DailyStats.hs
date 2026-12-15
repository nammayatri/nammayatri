module Storage.Clickhouse.DailyStats where

import Data.Time.Calendar
import qualified Domain.Types.DailyStats as DStats
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Common
import Kernel.Types.Id

data DailyStatsT f = DailyStatsT
  { id :: C f (Id DStats.DailyStats),
    driverId :: C f (Id DP.Person),
    merchantLocalDate :: C f Data.Time.Calendar.Day,
    totalEarnings :: C f Kernel.Types.Common.HighPrecMoney,
    totalGrossEarnings :: C f (Maybe Kernel.Types.Common.HighPrecMoney),
    totalDistance :: C f Kernel.Types.Common.Meters,
    numRides :: C f Int,
    cancellationCharges :: C f Kernel.Types.Common.HighPrecMoney,
    bonusEarnings :: C f Kernel.Types.Common.HighPrecMoney,
    tipAmount :: C f (Maybe Kernel.Types.Common.HighPrecMoney),
    -- CH stores seconds as Int; helpers return Int (avoids ClickhouseValue Seconds orphan).
    onlineDuration :: C f (Maybe Int)
  }
  deriving (Generic)

deriving instance Show DailyStats

dailyStatsTTable :: DailyStatsT (FieldModification DailyStatsT)
dailyStatsTTable =
  DailyStatsT
    { id = "id",
      driverId = "driver_id",
      merchantLocalDate = "merchant_local_date",
      totalEarnings = "total_earnings",
      totalGrossEarnings = "total_gross_earnings",
      totalDistance = "total_distance",
      numRides = "num_rides",
      cancellationCharges = "cancellation_charges",
      bonusEarnings = "bonus_earnings",
      tipAmount = "tip_amount",
      onlineDuration = "online_duration"
    }

type DailyStats = DailyStatsT Identity

$(TH.mkClickhouseInstances ''DailyStatsT 'SELECT_FINAL_MODIFIER)

data EarningsBar = EarningsBar
  { driverId' :: Id DP.Person,
    periodStartDate :: Day,
    earnings :: Kernel.Types.Common.HighPrecMoney,
    distance :: Kernel.Types.Common.Meters,
    rides :: Int,
    cancellationChargesReceived :: Kernel.Types.Common.HighPrecMoney,
    bonusEarningsReceived :: Kernel.Types.Common.HighPrecMoney
  }
  deriving (Show, Generic)

mkEarningsBar ::
  (Id DP.Person, Day, Kernel.Types.Common.HighPrecMoney, Kernel.Types.Common.Meters, Int, Kernel.Types.Common.HighPrecMoney, Kernel.Types.Common.HighPrecMoney) ->
  EarningsBar
mkEarningsBar (driverId, periodStartDate, earnings, distance, rides, cancellationChargesReceived, bonusEarningsReceived) =
  EarningsBar
    { driverId' = driverId,
      periodStartDate = periodStartDate,
      earnings = earnings,
      distance = distance,
      rides = rides,
      cancellationChargesReceived = cancellationChargesReceived,
      bonusEarningsReceived = bonusEarningsReceived
    }

data StatsPeriod
  = WeeklyStats Int
  | MonthlyStats

aggregatePeriodStatsWithBoundaries ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DP.Person ->
  Day ->
  Day ->
  StatsPeriod ->
  Bool ->
  m [EarningsBar]
aggregatePeriodStatsWithBoundaries driverId' fromDateU toDateU period showGrossFares = do
  res <-
    CH.findAll $
      CH.select_
        ( \ds ->
            let periodStart' = case period of
                  WeeklyStats weekStartMode -> CH.toStartOfWeek ds.merchantLocalDate (CH.valColumn weekStartMode)
                  MonthlyStats -> CH.toStartOfMonth ds.merchantLocalDate
                earnings = CH.sum_ (if showGrossFares then CH.ifNull_ ds.totalGrossEarnings ds.totalEarnings else ds.totalEarnings)
                distance = CH.sum_ ds.totalDistance
                rides = CH.sum_ ds.numRides
                cancellationCharges = CH.sum_ ds.cancellationCharges
                bonusEarnings = CH.sum_ ds.bonusEarnings
                tips = CH.sum_ (CH.ifNull_ ds.tipAmount (CH.valColumn 0))
             in CH.groupBy (ds.driverId, periodStart') $ \(driverId, periodStart) ->
                  (driverId, periodStart, earnings, distance, rides, cancellationCharges, bonusEarnings, tips)
        )
        $ CH.filter_
          ( \ds ->
              ds.driverId ==. driverId'
                CH.&&. ds.merchantLocalDate >=. fromDateU
                CH.&&. ds.merchantLocalDate <=. toDateU
          )
          (CH.all_ @CH.APP_SERVICE_CLICKHOUSE dailyStatsTTable)
  pure $ (\(driverId, periodStart, earnings, distance, rides, cancellationCharges, bonusEarnings, tips) -> mkEarningsBar (driverId, periodStart, earnings + tips, distance, rides, cancellationCharges, bonusEarnings)) <$> res

-- | Per-driver total rides in [fromDate, toDate] (one scan; bucket in memory).
sumNumRidesByDriverBetween ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  Day ->
  Day ->
  m [(Id DP.Person, Int)]
sumNumRidesByDriverBetween driverIds fromDateU toDateU =
  if null driverIds
    then pure []
    else
      CH.findAll $
        CH.select_
          ( \ds ->
              CH.groupBy ds.driverId $ \driverId ->
                (driverId, CH.sum_ ds.numRides)
          )
          $ CH.filter_
            ( \ds ->
                ds.driverId `CH.in_` driverIds
                  CH.&&. ds.merchantLocalDate >=. fromDateU
                  CH.&&. ds.merchantLocalDate <=. toDateU
            )
            (CH.all_ @CH.APP_SERVICE_CLICKHOUSE dailyStatsTTable)

-- Count drivers whose total rides in [fromDate, toDate] exceeds a threshold
countDriversWithNumRidesGreaterThanBetween ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  Day ->
  Day ->
  Int ->
  m Int
countDriversWithNumRidesGreaterThanBetween driverIds fromDateU toDateU threshold = do
  totals <- sumNumRidesByDriverBetween driverIds fromDateU toDateU
  pure $ length [ridesSum | (_, ridesSum) <- totals, ridesSum > threshold]

countDriversWithNumRidesGreaterThan1Between ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  Day ->
  Day ->
  m Int
countDriversWithNumRidesGreaterThan1Between driverIds fromDateU toDateU =
  countDriversWithNumRidesGreaterThanBetween driverIds fromDateU toDateU 1

countDriversWithNumRidesGreaterThan10Between ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  Day ->
  Day ->
  m Int
countDriversWithNumRidesGreaterThan10Between driverIds fromDateU toDateU =
  countDriversWithNumRidesGreaterThanBetween driverIds fromDateU toDateU 10

countDriversWithNumRidesGreaterThan50Between ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  Day ->
  Day ->
  m Int
countDriversWithNumRidesGreaterThan50Between driverIds fromDateU toDateU =
  countDriversWithNumRidesGreaterThanBetween driverIds fromDateU toDateU 50

-- | Buckets: rides > 0 / > 9 / > 49 (lifetime ≥1 / ≥10 / ≥50).
countDriversInRideBuckets :: [(Id DP.Person, Int)] -> (Int, Int, Int)
countDriversInRideBuckets totals =
  ( length [() | (_, n) <- totals, n > 0],
    length [() | (_, n) <- totals, n > 9],
    length [() | (_, n) <- totals, n > 49]
  )

-- | Total online duration (seconds) across all daily_stats rows for the given drivers.
sumOnlineDurationSeconds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  m Int
sumOnlineDurationSeconds driverIds =
  if null driverIds
    then pure 0
    else do
      res <-
        CH.findAll $
          CH.select_ (\ds -> CH.aggregate $ CH.sum_ ds.onlineDuration) $
            CH.filter_
              (\ds -> ds.driverId `CH.in_` driverIds)
              (CH.all_ @CH.APP_SERVICE_CLICKHOUSE dailyStatsTTable)
      pure $ maybe 0 (fromMaybe 0) (listToMaybe res)

-- | Per-driver online seconds for the 30/60/90 windows in one scan of [fromDate, toDate].
-- The third sum is the whole scanned range, so fromDate must be the oldest window being used.
sumOnlineDurationSecondsByDriverForWindows ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  Day ->
  Day ->
  Day ->
  Day ->
  m [(Id DP.Person, Int, Int, Int)]
sumOnlineDurationSecondsByDriverForWindows driverIds fromDateU toDateU from30 from60 =
  if null driverIds
    then pure []
    else do
      let sumFrom fromDay ds =
            CH.sum_ $ CH.if_ (ds.merchantLocalDate >=.. CH.valColumn fromDay) ds.onlineDuration (CH.valColumn (Just 0))
      res <-
        CH.findAll $
          CH.select_
            ( \ds ->
                CH.groupBy ds.driverId $ \driverId ->
                  (driverId, sumFrom from30 ds, sumFrom from60 ds, CH.sum_ ds.onlineDuration)
            )
            $ CH.filter_
              ( \ds ->
                  ds.driverId `CH.in_` driverIds
                    CH.&&. ds.merchantLocalDate >=. fromDateU
                    CH.&&. ds.merchantLocalDate <=. toDateU
              )
              (CH.all_ @CH.APP_SERVICE_CLICKHOUSE dailyStatsTTable)
      pure $
        map
          ( \(driverId, s30, s60, sFull) ->
              (driverId, fromMaybe 0 s30, fromMaybe 0 s60, fromMaybe 0 sFull)
          )
          res
