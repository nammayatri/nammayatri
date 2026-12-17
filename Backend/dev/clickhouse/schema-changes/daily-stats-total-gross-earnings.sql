-- ClickHouse: atlas_driver_offer_bpp.daily_stats — total_gross_earnings (ride fare before deductions) and tip_amount
--
-- Read by Storage/Clickhouse/DailyStats.hs (weekly / monthly driver earnings: gross when
-- transporter_config.show_gross_fares is on, tips added on top). Postgres atlas_driver_offer_bpp.daily_stats
-- already has both; NULL total_gross_earnings falls back to total_earnings, NULL tip_amount counts as 0.
--
-- Kafka engine tables do not pick up ADD COLUMN for new JSON fields reliably —
-- drop + recreate queue and MV after altering the destination table.
-- On a replicated/distributed setup, run with ON CLUSTER <cluster>.

ALTER TABLE atlas_driver_offer_bpp.daily_stats
    ADD COLUMN IF NOT EXISTS `total_gross_earnings` Nullable(Float64),
    ADD COLUMN IF NOT EXISTS `tip_amount` Nullable(Float64);

DROP VIEW IF EXISTS atlas_driver_offer_bpp.daily_stats_mv;
DROP TABLE IF EXISTS atlas_driver_offer_bpp.daily_stats_queue;

CREATE TABLE IF NOT EXISTS atlas_driver_offer_bpp.daily_stats_queue (
    `id` String,
    `driver_id` String,
    `merchant_local_date` Date,
    `total_earnings` Float64,
    `total_gross_earnings` Nullable(Float64),
    `total_distance` Int64,
    `num_rides` Int64,
    `cancellation_charges` Float64,
    `bonus_earnings` Float64,
    `tip_amount` Nullable(Float64),
    `online_duration` Nullable(Int64),
    `updated_at` Nullable(DateTime)
) ENGINE = Kafka
SETTINGS kafka_broker_list='localhost:29092', kafka_topic_list='adob-sessionizer-daily_stats', kafka_group_name='ch-atlas_driver_offer_bpp-daily_stats', kafka_format='JSONEachRow', kafka_num_consumers=1, kafka_skip_broken_messages=100;

CREATE MATERIALIZED VIEW IF NOT EXISTS atlas_driver_offer_bpp.daily_stats_mv
TO atlas_driver_offer_bpp.daily_stats AS
SELECT id, driver_id, merchant_local_date, total_earnings, total_gross_earnings, total_distance, num_rides, cancellation_charges, bonus_earnings, tip_amount, online_duration, updated_at AS version
FROM atlas_driver_offer_bpp.daily_stats_queue;

-- Historical CH rows stay NULL (read as total_earnings) until re-drained; new rows
-- carry total_gross_earnings and tip_amount once they are in the Postgres → Kafka sessionizer payload.
