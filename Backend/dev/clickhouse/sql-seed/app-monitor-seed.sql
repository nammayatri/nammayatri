CREATE TABLE app_monitor.json_logic_transactions (
    `transactionId` String,
    `domain` String,
    `timestamp` DateTime,
    `inputData` String,
    `logic` String,
    `outputData` String,
    `caller_app` String,
    `entityTransactionId` Nullable(String) DEFAULT NULL
) ENGINE = MergeTree()
ORDER BY (timestamp, domain, transactionId);

-- Fare-policy change log. Written by dynamic-offer-driver-app's
-- POST /farePolicyV2/changeLogs; read by control-center. Prod is
-- ReplicatedMergeTree with the same columns and ORDER BY.
CREATE TABLE app_monitor.fare_policy_logs (
    `merchant_id` String,
    `merchant_operating_city_id` String,
    `date_and_time` DateTime,
    `vehicle_variant` String,
    `search_source` String,
    `area` String,
    `trip_category` String,
    `fare_policy_type` String,
    `fare_policy` String,
    `old_new_value_pairs` String,
    `user_id` String,
    `peak_days` String DEFAULT '',
    `peak_timings` String DEFAULT '',
    `comments` String DEFAULT ''
) ENGINE = MergeTree()
ORDER BY (merchant_id, merchant_operating_city_id, date_and_time, vehicle_variant, search_source, area);
