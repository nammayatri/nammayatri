-- Local-testing seed for dynamic-offer-driver-app (atlas_driver_offer_bpp).
--
-- Inserts ONE seed driver Person + RegistrationToken + DriverInformation +
-- Vehicle + VehicleRegistrationCertificate + DriverLicense per merchant
-- present in atlas_driver_offer_bpp.merchant. Adds a DriverBankAccount only
-- for the BRIDGE_FINLAND merchant (international flow needs Stripe-style
-- bank-account linkage).
--
-- All seed drivers share the same mobile number; the same encrypted blob
-- + hash is reused across merchants. Encrypted values are produced by
-- passetto /encrypt; hashes are sha256(SALT || value) where
-- SALT = "How wonderful it is that nobody need wait a single moment before
-- starting to improve the world".
--
-- Idempotent via NOT EXISTS — safe to re-apply.

-- ────────────────────────────────────────────────────────────────────────
-- 1. Person (driver)
-- ────────────────────────────────────────────────────────────────────────

-- unencrypted: 9999900002
-- total_ratings / total_rating_score / is_valid_rating are added by a later
-- migration and are nullable in the latest schema; omit them so the seed
-- applies on a freshly-migrated dev DB regardless of feature-migration order.
INSERT INTO atlas_driver_offer_bpp.person
  ( id
  , first_name
  , last_name
  , gender
  , identifier_type
  , is_new
  , merchant_id
  , onboarded_from_dashboard
  , role
  , total_earned_coins
  , used_coins
  , mobile_country_code
  , mobile_number_encrypted
  , mobile_number_hash
  , unencrypted_mobile_number
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-person')::uuid::text
  , 'seed_driver'
  , m.short_id
  , 'UNKNOWN'
  , 'MOBILENUMBER'
  , false
  , m.id
  , false
  , 'DRIVER'
  , 0
  , 0
  , '+91'
    -- unencrypted: 9999900002
  , '0.1.0|0|LrtmhWFOUgWcOe/iKCDi4NMKtwGF5qRvs2H4J+b4XnsPFEbe5CTnqXf5qibMMj571UTQyJNF3g+92aMvXQ=='
  , decode('490d8b0e5644d68edb5e586b98a97444e3e54fcf778a2d627e2451e386d56269', 'hex')
  , '9999900002'
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.person p
  WHERE p.id = md5(m.id || ':seed-driver-person')::uuid::text
);

-- ────────────────────────────────────────────────────────────────────────
-- 2. RegistrationToken (driver)
-- entity_id is character(36) — pad/extend the UUID-text to exactly 36 chars
-- (UUID with dashes is already 36 chars, so the cast suffices).
-- ────────────────────────────────────────────────────────────────────────
INSERT INTO atlas_driver_offer_bpp.registration_token
  ( id
  , attempts
  , auth_expiry
  , auth_medium
  , auth_type
  , auth_value_hash
  , entity_id
  , entity_type
  , merchant_id
  , token
  , token_expiry
  , verified
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-token')::uuid::text
  , 0
  , 365
  , 'SMS'
  , 'OTP'
  , '7891'
  , md5(m.id || ':seed-driver-person')::uuid::text
  , 'USER                              '
  , m.id
  , 'seed-driver-token-' || m.short_id
  , 365
  , true
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.registration_token rt
  WHERE rt.id = md5(m.id || ':seed-driver-token')::uuid::text
);

-- ────────────────────────────────────────────────────────────────────────
-- 3. DriverInformation
-- driver_id is the PK; one row per driver. All other NOT NULL columns have
-- defaults (active, blocked, enabled, etc.) so we only insert driver_id +
-- merchant_id + the two cities/IDs.
-- ────────────────────────────────────────────────────────────────────────
INSERT INTO atlas_driver_offer_bpp.driver_information
  ( driver_id
  , merchant_id
  , enabled
  , verified
  , active
  , subscribed
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-person')::uuid::text
  , m.id
  , true
  , true
  , true
  , true
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.driver_information di
  WHERE di.driver_id = md5(m.id || ':seed-driver-person')::uuid::text
);

-- ────────────────────────────────────────────────────────────────────────
-- 3b. DriverStats
-- PK = driver_id; only driver_id and idle_since are NOT NULL without
-- defaults. All counters/earnings default to 0.
-- ────────────────────────────────────────────────────────────────────────
INSERT INTO atlas_driver_offer_bpp.driver_stats
  ( driver_id
  , idle_since
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-person')::uuid::text
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.driver_stats ds
  WHERE ds.driver_id = md5(m.id || ':seed-driver-person')::uuid::text
);

-- ────────────────────────────────────────────────────────────────────────
-- 4. Vehicle (PK = driver_id, so one per driver)
-- registration_no is unique per merchant via short_id concatenation.
-- ────────────────────────────────────────────────────────────────────────
INSERT INTO atlas_driver_offer_bpp.vehicle
  ( driver_id
  , merchant_id
  , color
  , model
  , registration_no
  , variant
  , vehicle_class
  , category
  , make
  , capacity
  , selected_service_tiers
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-person')::uuid::text
  , m.id
  , 'White'
  , 'Swift Dzire'
  , 'SEED-' || m.short_id || '-0001'
  , 'SEDAN'
  , 'M1'
  , 'CAR'
  , 'Maruti'
  , 4
  -- Every tier a SEDAN can serve. Left empty, the app falls back to the
  -- tier marked default_for SEDAN (BLACK), which most cities don't offer,
  -- so the seed driver never lands in the driver pool.
  , ARRAY['COMFY', 'ECO', 'TAXI', 'PREMIUM_SEDAN', 'HATCHBACK', 'BLACK']
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.vehicle v
  WHERE v.driver_id = md5(m.id || ':seed-driver-person')::uuid::text
);

-- ────────────────────────────────────────────────────────────────────────
-- 5. VehicleRegistrationCertificate
-- One RC per driver. certificate_number_encrypted is a fixed passetto blob
-- (decrypts to "KA01SD0001"). certificate_number_hash is the precomputed
-- sha256(salt || "KA01SD0001") — same fixed value across all merchants;
-- there is no UNIQUE constraint on the hash so collisions are fine.
-- (Inline pgcrypto.digest() was tried first, but pgcrypto is not installed
-- in the dev DB; precomputed bytea literals avoid the dependency.)
-- ────────────────────────────────────────────────────────────────────────
-- The plaintext `certificate_number` column was removed in a later
-- migration (current schema keeps only `*_encrypted` + `*_hash`).
-- Omit it so this seed applies on a freshly-migrated dev DB regardless
-- of feature-migration order.
INSERT INTO atlas_driver_offer_bpp.vehicle_registration_certificate
  ( id
  , document_image_id
  , fitness_expiry
  , verification_status
  , certificate_number_hash
  , certificate_number_encrypted
  , failed_rules
  , vehicle_class
  , vehicle_manufacturer
  , vehicle_model
  , vehicle_variant
  , vehicle_color
  , vehicle_capacity
  , merchant_id
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-rc')::uuid::text
  , md5(m.id || ':seed-driver-rc-img')::uuid::text
  , now() + interval '365 days'
  , 'VALID'
    -- Unique-per-merchant hash via md5(salt || "<short_id>-RC0001"). md5 is
    -- a Postgres builtin (pgcrypto isn't installed on this dev DB) and the
    -- per-merchant short_id makes the hash unique across merchants, satisfying
    -- the UNIQUE constraint `unique_rc_id` on certificate_number_hash.
  , decode(md5('How wonderful it is that nobody need wait a single moment before starting to improve the world' || (m.short_id || '-RC0001')), 'hex')
    -- unencrypted: KA01SD0001 (placeholder; same blob reused across merchants)
  , '0.1.0|1|/tDOHKVLfkdl6kbUbX7vIh1Zv3UC6CuFID4XaTA83DmFvcXp+QS6Om8oCE436e/4HRK4YpV+8uh5ZJi+Nw=='
  , ARRAY[]::text[]
  , 'M1'
  , 'Maruti'
  , 'Swift Dzire'
  , 'SEDAN'
  , 'White'
  , 4
  , m.id
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.vehicle_registration_certificate rc
  WHERE rc.id = md5(m.id || ':seed-driver-rc')::uuid::text
);

-- ────────────────────────────────────────────────────────────────────────
-- 6. DriverLicense
-- license_number_encrypted is a fixed passetto blob (decrypts to
-- "DLSEED000000001"); license_number_hash is the precomputed
-- sha256(salt || "DLSEED000000001"). No UNIQUE constraint, so a shared
-- hash across merchants is fine.
-- ────────────────────────────────────────────────────────────────────────
-- Same migration-skew pattern as RC: plaintext `license_number` column
-- was removed; only `license_number_encrypted` + `_hash` remain. Omit
-- the plaintext column so the seed applies on fresh DBs.
INSERT INTO atlas_driver_offer_bpp.driver_license
  ( id
  , consent
  , consent_timestamp
  , document_image_id1
  , driver_id
  , license_expiry
  , verification_status
  , license_number_hash
  , license_number_encrypted
  , failed_rules
  , class_of_vehicles
  , merchant_id
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-license')::uuid::text
  , true
  , now()
  , md5(m.id || ':seed-driver-license-img')::uuid::text
  , md5(m.id || ':seed-driver-person')::uuid::text
  , now() + interval '730 days'
  , 'VALID'
    -- Unique-per-merchant hash via md5(salt || "<short_id>-DL0001") — same
    -- pattern as the RC hash; md5 is a Postgres builtin so this avoids the
    -- pgcrypto dependency. Likely UNIQUE constraint on license_number_hash.
  , decode(md5('How wonderful it is that nobody need wait a single moment before starting to improve the world' || (m.short_id || '-DL0001')), 'hex')
    -- unencrypted: DLSEED000000001 (placeholder; same blob reused across merchants)
  , '0.1.0|2|ivjDC2BFw3unP35pPtau/rj5xYl3XVldjgPK6fUISWhJTgg6MhL57KTwcEbJ/1R4JdNUfKJ2DIRhxYXhkxmpaWJc'
  , ARRAY[]::text[]
  , ARRAY['LMV']::text[]
  , m.id
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.driver_license dl
  WHERE dl.id = md5(m.id || ':seed-driver-license')::uuid::text
);

-- ────────────────────────────────────────────────────────────────────────
-- 7. DriverBankAccount — merchants with online payment (Bridge)
-- These merchants (Stripe-Connect-style) require a bank account linked to the
-- driver; the others don't. Gated by merchant.online_payment, which covers
-- every Bridge merchant the data source has (BRIDGE_CABS / BRIDGE_FINLAND on
-- master, BRIDGE_FINLAND / BRIDGE_NETHERLANDS on prod_international).
-- payment_mode is LIVE because ride requests ask for a LIVE account
-- (GetNearestDrivers.hs onlinePayment check): a TEST account is never offered rides.
-- ────────────────────────────────────────────────────────────────────────
INSERT INTO atlas_driver_offer_bpp.driver_bank_account
  ( driver_id
  , account_id
  , charges_enabled
  , details_submitted
  , merchant_id
  , payment_mode
  , name_at_bank
  , ifsc_code
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-driver-person')::uuid::text
  , 'acct_seed_' || m.short_id
  , true
  , true
  , m.id
  , 'LIVE'
  , 'Seed Driver'
  , 'NDEAFIHH'
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE m.online_payment
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.driver_bank_account dba
    WHERE dba.driver_id = md5(m.id || ':seed-driver-person')::uuid::text
  );

-- Seed accounts made before LIVE was used here.
UPDATE atlas_driver_offer_bpp.driver_bank_account
SET payment_mode = 'LIVE', updated_at = now()
WHERE account_id LIKE 'acct_seed\_%'
  AND payment_mode = 'TEST';

-- ────────────────────────────────────────────────────────────────────────
-- 8. Seed fleet owner, fleet-driver association, and test images
--    (for driver-image integration tests)
-- ────────────────────────────────────────────────────────────────────────

-- 8a. Fleet-owner Person (one per merchant)
INSERT INTO atlas_driver_offer_bpp.person
  ( id
  , first_name
  , gender
  , identifier_type
  , is_new
  , merchant_id
  , onboarded_from_dashboard
  , role
  , total_earned_coins
  , used_coins
  , mobile_country_code
  , mobile_number_encrypted
  , mobile_number_hash
  , unencrypted_mobile_number
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-fleet-owner')::uuid::text
  , 'seed_fleet_owner'
  , 'UNKNOWN'
  , 'MOBILENUMBER'
  , false
  , m.id
  , true
  , 'FLEET_OWNER'
  , 0
  , 0
  , '+91'
    -- unencrypted: 9999900003 (a prepaid plan purchase needs the owner's mobile number for the payment order)
  , '0.1.0|2|A7xQpNvLoATG4J1srSLKZ7TVNAGxrIM0tnKXz/xXgW2kPvMuegzHI68WIB6kETRVe1XVXQPWSAe47L4/tg=='
  , decode('9ac801ab2200634f7745f780cc67340804e55cad95e2d54c1f252e5c2e144685', 'hex')
  , '9999900003'
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.person p
  WHERE p.id = md5(m.id || ':seed-fleet-owner')::uuid::text
);

-- Fleet owners seeded before the mobile number was added: backfill it once.
UPDATE atlas_driver_offer_bpp.person p
SET mobile_country_code = '+91'
  , mobile_number_encrypted = '0.1.0|2|A7xQpNvLoATG4J1srSLKZ7TVNAGxrIM0tnKXz/xXgW2kPvMuegzHI68WIB6kETRVe1XVXQPWSAe47L4/tg=='
  , mobile_number_hash = decode('9ac801ab2200634f7745f780cc67340804e55cad95e2d54c1f252e5c2e144685', 'hex')
  , unencrypted_mobile_number = '9999900003'
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant m
WHERE p.id = md5(m.id || ':seed-fleet-owner')::uuid::text
  AND p.mobile_number_hash IS NULL;

-- 8b. Fleet-owner RegistrationToken (one per merchant)
INSERT INTO atlas_driver_offer_bpp.registration_token
  ( id
  , attempts
  , auth_expiry
  , auth_medium
  , auth_type
  , auth_value_hash
  , entity_id
  , entity_type
  , merchant_id
  , token
  , token_expiry
  , verified
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-fleet-owner-token')::uuid::text
  , 0
  , 365
  , 'SMS'
  , 'OTP'
  , '7891'
  , md5(m.id || ':seed-fleet-owner')::uuid::text
  , 'USER                              '
  , m.id
  , 'seed-fleet-owner-token-' || m.short_id
  , 365
  , true
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.registration_token rt
  WHERE rt.id = md5(m.id || ':seed-fleet-owner-token')::uuid::text
);

-- 8b2. FleetOwnerInformation (one per merchant): setActivity refuses a fleet driver
-- whose fleet has no enabled fleet_owner_information row.
INSERT INTO atlas_driver_offer_bpp.fleet_owner_information
  ( fleet_owner_person_id
  , merchant_id
  , merchant_operating_city_id
  , fleet_type
  , enabled
  , verified
  , blocked
  , is_eligible_for_subscription
  , fleet_name
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-fleet-owner')::uuid::text
  , m.id
  , (SELECT c.id FROM atlas_driver_offer_bpp.merchant_operating_city c WHERE c.merchant_id = m.id ORDER BY c.id LIMIT 1)
  , 'NORMAL_FLEET'
  , true
  , true
  , false
  , true
  , 'seed_fleet'
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.fleet_owner_information f
  WHERE f.fleet_owner_person_id = md5(m.id || ':seed-fleet-owner')::uuid::text
);

-- 8b3. Fleet owner DriverBankAccount (merchants with online payment): the seed
-- driver drives for the seed fleet owner (8c), and setActivity checks the fleet
-- owner's bank account for a fleet driver (Domain/Action/UI/Driver.hs), so
-- without this the driver can't go online (DRIVER_BANK_ACCOUNT_NOT_FOUND).
INSERT INTO atlas_driver_offer_bpp.driver_bank_account
  ( driver_id
  , account_id
  , charges_enabled
  , details_submitted
  , merchant_id
  , payment_mode
  , name_at_bank
  , ifsc_code
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-fleet-owner')::uuid::text
  , 'acct_seed_fleet_' || m.short_id
  , true
  , true
  , m.id
  , 'LIVE'
  , 'Seed Fleet'
  , 'NDEAFIHH'
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE m.online_payment
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.driver_bank_account dba
    WHERE dba.driver_id = md5(m.id || ':seed-fleet-owner')::uuid::text
  );

-- 8c. FleetDriverAssociation (seed driver ↔ seed fleet owner, per merchant)
INSERT INTO atlas_driver_offer_bpp.fleet_driver_association
  ( id
  , driver_id
  , fleet_owner_id
  , is_active
  , associated_on
  , associated_till
  , created_at
  , updated_at
  )
SELECT
    md5(m.id || ':seed-fleet-driver-assoc')::uuid::text
  , md5(m.id || ':seed-driver-person')::uuid::text
  , md5(m.id || ':seed-fleet-owner')::uuid::text
  , true
  , now()
  , '2099-12-31T00:00:00Z'
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant m
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.fleet_driver_association fda
  WHERE fda.id = md5(m.id || ':seed-fleet-driver-assoc')::uuid::text
);


-- During-ride feedback (driver platform): example questions (AC check + follow-up, overcharging). Which rides get them is decided
-- by the RIDE-FEEDBACK logic below (app_dynamic_logic_element), whose version app_dynamic_logic_rollout picks.
INSERT INTO atlas_driver_offer_bpp.ride_feedback_config
  (id, merchant_id, merchant_operating_city_id, question_key, question_type, title, options, acknowledgement, ui_config,
   is_follow_up_only, stages, display_trigger, action_rules, priority, enabled)
SELECT md5(moc.id || ':rf-ac-on-check')::uuid::text, moc.merchant_id, moc.id, 'AC_ON_CHECK', 'YES_NO',
  '[{"language":"ENGLISH","translation":"Is the AC switched on?"}]',
  '[{"key":"YES","label":[{"language":"ENGLISH","translation":"Yes"}]},{"key":"NO","label":[{"language":"ENGLISH","translation":"No"}],"nextQuestionKey":"AC_OFF_REASON"}]',
  '[{"language":"ENGLISH","translation":"Thanks! We''ll look into it."}]',
  '{"layout":"bottom_sheet"}',
  false, '{RIDE_IN_PROGRESS}',
  '{"showAfterSecondsFromRideStart":180,"autoDismissAfterSeconds":60}',
  '[]', 10, true
FROM atlas_driver_offer_bpp.merchant_operating_city moc WHERE moc.city = 'Bangalore'
ON CONFLICT (merchant_operating_city_id, question_key) DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.ride_feedback_config
  (id, merchant_id, merchant_operating_city_id, question_key, question_type, title, options, acknowledgement,
   is_follow_up_only, stages, display_trigger, action_rules, priority, enabled)
SELECT md5(moc.id || ':rf-ac-off-reason')::uuid::text, moc.merchant_id, moc.id, 'AC_OFF_REASON', 'SINGLE_SELECT',
  '[{"language":"ENGLISH","translation":"What happened?"}]',
  '[{"key":"DRIVER_REFUSED","label":[{"language":"ENGLISH","translation":"Driver refused to switch on"}]},{"key":"NOT_WORKING","label":[{"language":"ENGLISH","translation":"AC not working"}]},{"key":"OTHER","label":[{"language":"ENGLISH","translation":"Other"}],"requiresText":true}]',
  '[{"language":"ENGLISH","translation":"Thanks! We''ll look into it."}]',
  true, '{RIDE_IN_PROGRESS}', NULL,
  '[{"ruleId":"ac_report","condition":{"in":[{"var":"answer.primaryOptionKey"},["DRIVER_REFUSED","NOT_WORKING"]]},"actions":[{"actionType":"REPORT_ISSUE_TO_BPP","params":{"issueType":"AC_RELATED_ISSUE"}}]},{"ruleId":"ac_other_text","condition":{"!=":[{"var":"answer.text"},null]},"actions":[{"actionType":"L0_SENSITIVE_WORD_CHECK"}]}]',
  11, true
FROM atlas_driver_offer_bpp.merchant_operating_city moc WHERE moc.city = 'Bangalore'
ON CONFLICT (merchant_operating_city_id, question_key) DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.ride_feedback_config
  (id, merchant_id, merchant_operating_city_id, question_key, question_type, title, options, ui_config,
   is_follow_up_only, stages, display_trigger, action_rules, priority, enabled)
SELECT md5(moc.id || ':rf-extra-fare-asked')::uuid::text, moc.merchant_id, moc.id, 'EXTRA_FARE_ASKED', 'SINGLE_SELECT',
  '[{"language":"ENGLISH","translation":"Did the driver ask for more than the app fare?"}]',
  '[{"key":"NO","label":[{"language":"ENGLISH","translation":"No"}]},{"key":"ASKED_EXTRA","label":[{"language":"ENGLISH","translation":"Yes, asked extra"}]},{"key":"ASKED_TOLL","label":[{"language":"ENGLISH","translation":"Yes, for toll"}]}]',
  '{"layout":"poll"}',
  false, '{RIDE_ASSIGNED,RIDE_IN_PROGRESS}',
  '{"showAfterSecondsFromAssign":60,"showAfterSecondsFromRideStart":120}',
  '[{"ruleId":"extra_fare","condition":{"==":[{"var":"answer.primaryOptionKey"},"ASKED_EXTRA"]},"actions":[{"actionType":"REPORT_ISSUE_TO_BPP","params":{"issueType":"EXTRA_FARE_MITIGATION"}}]},{"ruleId":"toll","condition":{"==":[{"var":"answer.primaryOptionKey"},"ASKED_TOLL"]},"actions":[{"actionType":"REPORT_ISSUE_TO_BPP","params":{"issueType":"DRIVER_TOLL_RELATED_ISSUE"}}]}]',
  20, true
FROM atlas_driver_offer_bpp.merchant_operating_city moc WHERE moc.city = 'Chennai'
ON CONFLICT (merchant_operating_city_id, question_key) DO NOTHING;

-- RIDE-FEEDBACK logic v1: returns the question keys for the ride ({"questions": [...]}).
INSERT INTO atlas_driver_offer_bpp.app_dynamic_logic_element (domain, version, "order", description, logic)
VALUES ('RIDE-FEEDBACK', 1, 0, 'AC check on AC rides; overcharging question in Chennai',
  '{"questions":{"merge":[{"if":[{"==":[{"var":"booking.isAirConditioned"},true]},["AC_ON_CHECK"],[]]},{"if":[{"==":[{"var":"city.cityName"},"Chennai"]},["EXTRA_FARE_ASKED"],[]]}]}}')
ON CONFLICT DO NOTHING;

-- v1 for every city without its own rollout row.
INSERT INTO atlas_driver_offer_bpp.app_dynamic_logic_rollout (domain, merchant_operating_city_id, version, percentage_rollout, time_bounds, version_description)
VALUES ('RIDE-FEEDBACK', 'default', 1, 100, 'Unbounded', 'During-ride feedback v1')
ON CONFLICT DO NOTHING;


-- ────────────────────────────────────────────────────────────────────────
-- 10. Whitelist the ONDC workbench BAP (dev/integration-tests/collections/OndcRideFlow).
-- validateSubscriber switches a city to whitelist-only mode as soon as it has one
-- white_list_org row, so only cities that already keep a whitelist get the entry;
-- cities with no rows stay in blacklist mode and already accept the workbench.
-- ────────────────────────────────────────────────────────────────────────
INSERT INTO atlas_driver_offer_bpp.white_list_org
  ( id
  , subscriber_id
  , domain
  , merchant_id
  , merchant_operating_city_id
  , created_at
  , updated_at
  )
SELECT
    md5(c.id || ':seed-workbench-whitelist')::uuid::text
  , 'workbench.ondc.tech'
  , 'MOBILITY'
  , c.merchant_id
  , c.id
  , now()
  , now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.white_list_org w
  WHERE w.merchant_operating_city_id = c.id AND w.domain = 'MOBILITY'
)
AND NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.white_list_org w
  WHERE w.merchant_operating_city_id = c.id AND w.subscriber_id = 'workbench.ondc.tech' AND w.domain = 'MOBILITY'
);

-- ────────────────────────────────────────────────────────────────────────
-- 11. ONDC scheduled-ride support for the seed merchant cities (OndcRideFlow collection).
-- A scheduled search answers with Quotes, and select/init only resolve a Quote item when
-- transporter_config.enable_ondc_scheduled_ride_support is on for the city.
-- ────────────────────────────────────────────────────────────────────────
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET enable_ondc_scheduled_ride_support = true
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE tc.merchant_operating_city_id = c.id
  AND c.merchant_id IN (SELECT id FROM atlas_driver_offer_bpp.merchant WHERE short_id = 'MSIL_PARTNER')
  AND coalesce(tc.enable_ondc_scheduled_ride_support, false) = false;

-- 10b. Whitelist the local collector BAP too (OndcRideFlow "BAP" dropdown, RSF receiver_recon by hand),
-- in the same cities as the workbench.
INSERT INTO atlas_driver_offer_bpp.white_list_org
  ( id, subscriber_id, domain, merchant_id, merchant_operating_city_id, created_at, updated_at )
SELECT
    md5(w.merchant_operating_city_id || ':seed-local-collector-whitelist')::uuid::text
  , 'local.collector'
  , 'MOBILITY'
  , w.merchant_id
  , w.merchant_operating_city_id
  , now()
  , now()
FROM atlas_driver_offer_bpp.white_list_org w
WHERE w.subscriber_id = 'workbench.ondc.tech' AND w.domain = 'MOBILITY'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.white_list_org x
    WHERE x.merchant_operating_city_id = w.merchant_operating_city_id
      AND x.subscriber_id = 'local.collector' AND x.domain = 'MOBILITY'
  );

-- ────────────────────────────────────────────────────────────────────────
-- 12. BAP-collected fares wait for BAP settlement confirmation (RSF): end ride posts the buyer
-- asset as EXTERNAL_PENDING only when driver_wallet_config.requireBapSettlementConfirmation is on.
-- ────────────────────────────────────────────────────────────────────────
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET driver_wallet_config = jsonb_set(tc.driver_wallet_config::jsonb, '{requireBapSettlementConfirmation}', 'true'::jsonb)::json
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE tc.merchant_operating_city_id = c.id
  AND c.merchant_id IN (SELECT id FROM atlas_driver_offer_bpp.merchant WHERE short_id = 'MSIL_PARTNER')
  AND coalesce((tc.driver_wallet_config::jsonb ->> 'requireBapSettlementConfirmation')::boolean, false) = false;

-- ────────────────────────────────────────────────────────────────────────
-- 13. No payout cut-off window for local testing: earnings become redeemable as soon as they are
-- UNSETTLED (e.g. right after an RSF 01 Paid releases the EXTERNAL_PENDING hold), not after 7 days.
-- ────────────────────────────────────────────────────────────────────────
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET driver_wallet_config = jsonb_set(tc.driver_wallet_config::jsonb, '{payoutCutOffDays}', '-1'::jsonb)::json
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE tc.merchant_operating_city_id = c.id
  AND c.merchant_id IN (SELECT id FROM atlas_driver_offer_bpp.merchant WHERE short_id = 'MSIL_PARTNER')
  AND coalesce((tc.driver_wallet_config::jsonb ->> 'payoutCutOffDays')::int, 7) <> -1;

-- ────────────────────────────────────────────────────────────────────────
-- 14. IJ Cash/NetOff wallet for NAMMA_YATRI_PARTNER Bangalore (Local_NY_Bangalore).
-- Local-only: S3 master_to_local often ships enableDriverWallet=false and omits
-- finance_account_config. sync_config re-applies this file after import.
-- ────────────────────────────────────────────────────────────────────────
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET driver_wallet_config = jsonb_set(
      COALESCE(tc.driver_wallet_config::jsonb, '{}'::jsonb),
      '{enableDriverWallet}',
      'true'::jsonb
    )::json
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE tc.merchant_operating_city_id = c.id
  AND c.merchant_short_id = 'NAMMA_YATRI_PARTNER'
  AND c.city = 'Bangalore'
  AND coalesce((tc.driver_wallet_config::jsonb ->> 'enableDriverWallet')::boolean, false) = false;

INSERT INTO atlas_driver_offer_bpp.finance_account_config
  (id, merchant_id, merchant_operating_city_id, account_type, counterparty_type, sub_ledger,
   allow_negative_balance, min_retained_balance, redeemable_cutoff,
   transfer_out_enabled, instant_transfer_out_enabled, min_transfer_out_amount,
   max_transfer_out_per_day, transfer_out_fee, transfer_in_enabled, auto_transfer_out,
   created_at, updated_at)
SELECT
  md5('local-ij-wallet:' || tc.merchant_operating_city_id || ':DRIVER')::uuid::text,
  tc.merchant_id,
  tc.merchant_operating_city_id,
  'Liability',
  'DRIVER',
  NULL,
  true,
  0,
  json_build_object(
    'days', COALESCE((tc.driver_wallet_config::jsonb ->> 'payoutCutOffDays')::int, 7),
    'timeOfDay', NULL,
    'tzOffsetSeconds', tc.time_diff_from_utc
  ),
  false,
  false,
  0,
  NULL,
  NULL,
  true,
  NULL,
  now(),
  now()
FROM atlas_driver_offer_bpp.transporter_config tc
JOIN atlas_driver_offer_bpp.merchant_operating_city c
  ON c.id = tc.merchant_operating_city_id
WHERE c.merchant_short_id = 'NAMMA_YATRI_PARTNER'
  AND c.city = 'Bangalore'
  AND NOT EXISTS (
    SELECT 1
    FROM atlas_driver_offer_bpp.finance_account_config fac
    WHERE fac.merchant_operating_city_id = tc.merchant_operating_city_id
      AND fac.account_type = 'Liability'
      AND fac.counterparty_type = 'DRIVER'
      AND fac.sub_ledger IS NULL
  );

UPDATE atlas_driver_offer_bpp.finance_account_config fac
SET transfer_in_enabled = true
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE fac.merchant_operating_city_id = c.id
  AND c.merchant_short_id = 'NAMMA_YATRI_PARTNER'
  AND c.city = 'Bangalore'
  AND fac.account_type = 'Liability'
  AND fac.counterparty_type = 'DRIVER'
  AND fac.sub_ledger IS NULL
  AND fac.transfer_in_enabled = false;

INSERT INTO atlas_driver_offer_bpp.subscription_config (service_name, merchant_id, merchant_operating_city_id, payment_service_name, payout_service_name, allow_driver_fee_calc_schedule, allow_due_addition, allow_manual_payment_links, deep_link_expiry_time_in_minutes, generic_batch_size_for_jobs, generic_job_reschedule_time, is_triggered_at_end_ride, max_retry_count, payment_link_channel, payment_link_job_time, send_deep_link, send_in_app_fcm_notifications, use_overlay_service, default_city_vehicle_category, subscription_enabled_for_vehicle_categories, number_of_free_trial_rides, free_trial_rides_applicable, execution_enabled_for_vehicle_categories, is_subscription_enabled_at_category_level, enable_city_based_fee_switch, is_vendor_split_enabled, subscription_down, is_ui_enabled, is_free_trial_days_applicable, enable_service_usage_charge_default, autopay_enabled, show_manual_plans_in_ui, created_at, updated_at) VALUES ('PREPAID_SUBSCRIPTION', 'a7f3c8e2-4b5d-4c9a-8f6e-2d1a3b4c5d6e', 'beabba6a-c817-43d2-93b2-a916f5cf2ceb', 'Payment_Stripe', 'RidePayout_Stripe', false, false, false, 15, 30, 60, false, 4, 'WHATSAPP', 21600, false, false, false, 'AUTO_CATEGORY', '{}', 20, false, '{}', false, false, false, false, false, false, false, false, false, now(), now()) ON CONFLICT DO NOTHING;
INSERT INTO atlas_driver_offer_bpp.merchant_service_config (merchant_id, merchant_operating_city_id, service_name, config_json, created_at, updated_at) VALUES ('a7f3c8e2-4b5d-4c9a-8f6e-2d1a3b4c5d6e', 'beabba6a-c817-43d2-93b2-a916f5cf2ceb', 'RidePayout_Stripe', '{"url": "http://localhost:8080/stripe/", "apiKey": "0.1.0|2|5ZL4MNhQ2ynjgp/RjacXY6Sd8Bl2SV0k3TFvu/VHPGvjK/lX16LumiEn4z/iR/k9/jsvCvtjD2ifKI2mrz0=", "serviceMode": "Live"}', now(), now()) ON CONFLICT DO NOTHING;
INSERT INTO atlas_driver_offer_bpp.merchant_service_config (merchant_id, merchant_operating_city_id, service_name, config_json, created_at, updated_at) VALUES ('a7f3c8e2-4b5d-4c9a-8f6e-2d1a3b4c5d6e', 'beabba6a-c817-43d2-93b2-a916f5cf2ceb', 'Payout_StripeTest', '{"apiKey": "0.1.0|0|hMiwf44YibY/N5esKqfgy97pr+nB6zbGnr/HY4+iIAhihc+2d21CA4mrcCHnVvBPe5zlt5VLerKCiKhyl0k=", "returnUrl": "https://www.nammayatri.in/return", "refreshUrl": "https://www.nammayatri.in/refresh", "url": "http://localhost:8080/stripe/", "chargeDestination": "Platform", "serviceMode": "Test"}', now(), now()) ON CONFLICT DO NOTHING;

-- ────────────────────────────────────────────────────────────────────────
-- 15. Cash rides with an empty wallet (prod_international Bridge data)
-- The DRIVER-CONFIG_TransporterConfig dynamic logic synced from
-- prod_international sets driverWalletConfig.minWalletAmountForCashRides to 1,
-- and it overrides transporter_config, so a fresh test driver (wallet 0) is
-- filtered out of every cash ride (GetNearestDrivers filterByWalletBalance).
-- Allow cash rides on a dev box by lowering that minimum in the synced rules.
-- The cash wallet minimum flow itself is still covered by the
-- InternationalRideBookingFlow collection, which sets its own minimum.
-- ────────────────────────────────────────────────────────────────────────
UPDATE atlas_driver_offer_bpp.app_dynamic_logic_element
SET logic = regexp_replace(logic, '"minWalletAmountForCashRides":\s*[0-9.]+', '"minWalletAmountForCashRides":-1000', 'g')
  , updated_at = now()
WHERE domain = 'DRIVER-CONFIG_TransporterConfig'
  AND logic ~ '"minWalletAmountForCashRides":\s*[0-9]';

-- ────────────────────────────────────────────────────────────────────────
-- 16. Cash rides with an empty wallet (master_to_local config)
-- Since master_to_local v21, transporter_config.driver_wallet_config for
-- NAMMA_YATRI_PARTNER Bangalore has minWalletAmountForCashRides = 1 (v20: null).
-- That turns on the cash wallet check (WalletAccount.cashWalletCheckEnabled), so
-- every fresh test driver (wallet 0) is dropped from the nearby pool
-- (GetNearestDrivers filterByWalletBalance) and no ride request reaches a driver.
-- Section 15 only lowers the value in the dynamic logic rules; this clears it
-- in transporter_config itself. InternationalRideBookingFlow still covers the
-- cash wallet minimum flow with its own city config.
-- ────────────────────────────────────────────────────────────────────────
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET driver_wallet_config = (tc.driver_wallet_config::jsonb - 'minWalletAmountForCashRides')::json
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE tc.merchant_operating_city_id = c.id
  AND c.merchant_short_id = 'NAMMA_YATRI_PARTNER'
  AND c.city = 'Bangalore'
  AND tc.driver_wallet_config::jsonb ? 'minWalletAmountForCashRides';

-- ────────────────────────────────────────────────────────────────────────
-- 17. A fleet may take a self-employed driver who is not live yet (BRIDGE_CABS_PARTNER Amsterdam)
-- Since #18141 a fleet (rental fleets included) may move a self-employed driver into the fleet only
-- when transporter_config.allow_fleet_to_link_individual_driver is true; otherwise it is refused with
-- OA-ADMIN (OnboardingFlags/Checks.hs driverOnboardingSettableByFleet). master_to_local leaves it NULL
-- for Amsterdam, so the rental fleet invite in 04-RentalFleetJoinRequests (JC-12) is refused.
-- ────────────────────────────────────────────────────────────────────────
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET allow_fleet_to_link_individual_driver = true
  , updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city c
WHERE tc.merchant_operating_city_id = c.id
  AND c.merchant_short_id = 'BRIDGE_CABS_PARTNER'
  AND c.city = 'Amsterdam'
  AND tc.allow_fleet_to_link_individual_driver IS DISTINCT FROM true;

-- ────────────────────────────────────────────────────────────────────────
-- 18. Driver extra fee bounds for NY Bangalore auto dynamic-offer fare policies
-- 04-AutoRideWithCustomerTipAndDriverAddition expects the driver to be offered an extra fee
-- step. Its "Allow Driver Extra Fee (BPP)" step creates these bounds through the dashboard
-- right before the ride search, and the search sometimes still reads the fare policy without
-- them (driverMaxExtraFee 0, no step fee), so the test failed at random. Seeding them here,
-- before the apps restart after config-sync, makes them present from the start; the test's
-- own step then finds them and only updates. Policies that already have bounds are left alone.
-- id is given explicitly (config-sync loads rows with fixed ids, so the serial may be behind),
-- then the serial is moved past the highest id so later dashboard inserts don't collide.
-- ────────────────────────────────────────────────────────────────────────
INSERT INTO atlas_driver_offer_bpp.fare_policy_driver_extra_fee_bounds
  (id, fare_policy_id, start_distance, min_fee, max_fee, step_fee, default_step_fee,
   min_fee_amount, max_fee_amount, step_fee_amount, default_step_fee_amount)
SELECT (SELECT COALESCE(max(id), 0) FROM atlas_driver_offer_bpp.fare_policy_driver_extra_fee_bounds)
         + row_number() OVER (ORDER BY p.fare_policy_id),
       p.fare_policy_id, 0, 0, 30, 10, 10, 0, 30, 10, 10
FROM (
  SELECT DISTINCT fp.fare_policy_id
  FROM atlas_driver_offer_bpp.fare_product fp
  JOIN atlas_driver_offer_bpp.merchant_operating_city c ON c.id = fp.merchant_operating_city_id
  WHERE c.merchant_short_id = 'NAMMA_YATRI_PARTNER'
    AND c.city = 'Bangalore'
    AND fp.vehicle_variant = 'AUTO_RICKSHAW'
    AND fp.trip_category = 'OneWay_OneWayOnDemandDynamicOffer'
    AND NOT EXISTS (
      SELECT 1 FROM atlas_driver_offer_bpp.fare_policy_driver_extra_fee_bounds b
      WHERE b.fare_policy_id = fp.fare_policy_id
    )
) p;
SELECT setval(pg_get_serial_sequence('atlas_driver_offer_bpp.fare_policy_driver_extra_fee_bounds', 'id'),
              (SELECT max(id) FROM atlas_driver_offer_bpp.fare_policy_driver_extra_fee_bounds));
