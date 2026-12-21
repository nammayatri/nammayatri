{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Writes the fare-policy change log, @app_monitor.fare_policy_logs@ in
-- ClickHouse. control-center reads this table for its Change Logs and History
-- panels; it writes through this module because it may only write Cosmos
-- tables directly.
module Storage.Clickhouse.FarePolicyLog
  ( FarePolicyLogRow (..),
    insertFarePolicyLogs,
    escapeChString,
  )
where

import qualified Data.Text as T
import qualified Data.Time.Format as Time
import Kernel.Prelude
import qualified Kernel.Storage.Clickhouse.Config as CHConfig
import qualified Kernel.Storage.Clickhouse.Queries as CHQueries
import Kernel.Storage.Clickhouse.Types (ClickhouseExpr (..))
import Kernel.Types.Error
import Kernel.Utils.Common

-- | One row, in the table's column order.
data FarePolicyLogRow = FarePolicyLogRow
  { merchantId :: Text,
    merchantOperatingCityId :: Text,
    dateAndTime :: UTCTime,
    vehicleVariant :: Text,
    searchSource :: Text,
    area :: Text,
    tripCategory :: Text,
    peakTimings :: Text,
    peakDays :: Text,
    farePolicyType :: Text,
    farePolicy :: Text,
    oldNewValuePairs :: Text,
    userId :: Text,
    comments :: Text
  }

-- | A ClickHouse single-quoted string literal body: backslash first, then the
-- quote, then control characters as escapes so a raw newline in a comment
-- cannot break the statement.
escapeChString :: Text -> Text
escapeChString =
  T.replace "\t" "\\t"
    . T.replace "\r" "\\r"
    . T.replace "\n" "\\n"
    . T.replace "'" "\\'"
    . T.replace "\\" "\\\\"

-- | Inserts every row in one statement, so a batch lands whole or not at all.
-- Unlike the fire-and-forget debug log, a failure is an error: the caller is
-- told its change log was not written.
insertFarePolicyLogs :: (MonadFlow m, CHConfig.ClickhouseFlow m r) => [FarePolicyLogRow] -> m ()
insertFarePolicyLogs [] = pure ()
insertFarePolicyLogs rows = do
  let query =
        "INSERT INTO app_monitor.fare_policy_logs (merchant_id, merchant_operating_city_id, date_and_time, vehicle_variant, search_source, area, trip_category, peak_timings, peak_days, fare_policy_type, fare_policy, old_new_value_pairs, user_id, comments) VALUES "
          <> T.intercalate ", " (map rowValues rows)
  result <- CHQueries.runExecQuery' (ExprStr (T.unpack query)) CHConfig.APP_SERVICE_CLICKHOUSE
  case result of
    Right _ -> logInfo $ "fare_policy_logs: inserted " <> show (length rows) <> " row(s)"
    Left err -> throwError $ InternalError ("fare_policy_logs insert failed: " <> T.pack err)

rowValues :: FarePolicyLogRow -> Text
rowValues row =
  "("
    <> T.intercalate
      ", "
      ( map
          quote
          [ row.merchantId,
            row.merchantOperatingCityId,
            T.pack (Time.formatTime Time.defaultTimeLocale "%Y-%m-%d %H:%M:%S" row.dateAndTime),
            row.vehicleVariant,
            row.searchSource,
            row.area,
            row.tripCategory,
            row.peakTimings,
            row.peakDays,
            row.farePolicyType,
            row.farePolicy,
            row.oldNewValuePairs,
            row.userId,
            row.comments
          ]
      )
    <> ")"
  where
    quote value = "'" <> escapeChString value <> "'"
