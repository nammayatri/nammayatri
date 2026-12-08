-- The launch reset (the owner, 2026-12-07): every record from before launch is
-- DELETED, so the console starts at zero and everything in it from now on is
-- real. Only the accounts on the keep list stay, with their papers, approval,
-- sessions, saved places and wallet balance. Run by launch-reset.sh, never alone:
-- the script puts the keep list in front of this file, and COMMIT or ROLLBACK
-- after it, so a dry run does exactly this and then takes it back.
--
-- Not in db/ on purpose: a release applies every new db/*.sql to the live
-- database, and this file deletes.
--
-- What the script has already put in front, in the same transaction:
--   _keep_num (cc, num, review, d, r)  the numbers to keep, both forms of an
--                        Algerian one; d / r: it keeps its driver / its passenger
--                        account (both unless the list named one side); the
--                        store-review numbers are always among them, both sides.
--
-- ── Who stays and who goes ────────────────────────────────────────────────
-- By number, on either side: a kept number keeps its driver AND its passenger,
-- unless the list named one side (the other is then deleted like anyone's).
-- DISTINCT: a number may be listed twice (once as a review number too).
-- Only DRIVER and USER rows are considered: the two ADMIN rows of the driver
-- side are the platform's own and are never touched.
CREATE TEMP TABLE _keep_driver ON COMMIT DROP AS
  SELECT DISTINCT p.id::text AS id FROM atlas_driver_offer_bpp.person p
    JOIN _keep_num k ON k.cc = p.mobile_country_code AND k.num = p.unencrypted_mobile_number AND k.d
   WHERE p.role = 'DRIVER';
CREATE TEMP TABLE _keep_rider ON COMMIT DROP AS
  SELECT DISTINCT p.id::text AS id FROM atlas_app.person p
    JOIN _keep_num k ON k.cc = p.mobile_country_code AND k.num = p.unencrypted_mobile_number AND k.r
   WHERE p.role = 'USER';
CREATE TEMP TABLE _gone_driver ON COMMIT DROP AS
  SELECT p.id::text AS id FROM atlas_driver_offer_bpp.person p
   WHERE p.role = 'DRIVER' AND p.id::text NOT IN (SELECT id FROM _keep_driver);
CREATE TEMP TABLE _gone_rider ON COMMIT DROP AS
  SELECT p.id::text AS id FROM atlas_app.person p
   WHERE p.role = 'USER' AND p.id::text NOT IN (SELECT id FROM _keep_rider);

-- The review accounts, counted before, must all be there after.
CREATE TEMP TABLE _review_before ON COMMIT DROP AS
  SELECT (SELECT count(DISTINCT p.id) FROM atlas_driver_offer_bpp.person p JOIN _keep_num k
            ON k.cc = p.mobile_country_code AND k.num = p.unencrypted_mobile_number AND k.review)
       + (SELECT count(DISTINCT p.id) FROM atlas_app.person p JOIN _keep_num k
            ON k.cc = p.mobile_country_code AND k.num = p.unencrypted_mobile_number AND k.review) AS n;

-- ── The report: every table this touches, before and after ───────────────
CREATE OR REPLACE FUNCTION pg_temp.n(t text) RETURNS bigint LANGUAGE plpgsql AS $$
DECLARE c bigint; BEGIN EXECUTE 'SELECT count(*) FROM ' || t INTO c; RETURN c; END $$;
CREATE TEMP TABLE _report (ord serial, tbl text, before bigint, after bigint) ON COMMIT DROP;
INSERT INTO _report (tbl) VALUES
  ('atlas_app.person'), ('atlas_app.registration_token'), ('atlas_app.saved_location'),
  ('atlas_app.person_flow_status'),
  ('atlas_app.ride'), ('atlas_app.booking'), ('atlas_app.booking_location'),
  ('atlas_app.booking_cancellation_reason'), ('atlas_app.fare_breakup'), ('atlas_app.call_status'),
  ('atlas_app.quote'), ('atlas_app.driver_offer'), ('atlas_app.estimate'), ('atlas_app.estimate_breakup'),
  ('atlas_app.search_request'), ('atlas_app.search_request_location'),
  ('atlas_app.on_search_event'), ('atlas_app.beckn_request'),
  ('atlas_driver_offer_bpp.person'), ('atlas_driver_offer_bpp.registration_token'),
  ('atlas_driver_offer_bpp.driver_information'), ('atlas_driver_offer_bpp.driver_stats'),
  ('atlas_driver_offer_bpp.driver_location'), ('atlas_driver_offer_bpp.vehicle'),
  ('atlas_driver_offer_bpp.driver_license'), ('atlas_driver_offer_bpp.image'),
  ('atlas_driver_offer_bpp.driver_rc_association'), ('atlas_driver_offer_bpp.idfy_verification'),
  ('atlas_driver_offer_bpp.driver_flow_status'),
  ('atlas_driver_offer_bpp.ride'), ('atlas_driver_offer_bpp.ride_details'), ('atlas_driver_offer_bpp.booking'),
  ('atlas_driver_offer_bpp.booking_location'), ('atlas_driver_offer_bpp.booking_cancellation_reason'),
  ('atlas_driver_offer_bpp.call_status'), ('atlas_driver_offer_bpp.rider_details'),
  ('atlas_driver_offer_bpp.driver_quote'), ('atlas_driver_offer_bpp.search_request_for_driver'),
  ('atlas_driver_offer_bpp.search_request'), ('atlas_driver_offer_bpp.search_request_location'),
  ('atlas_driver_offer_bpp.fare_parameters'), ('atlas_driver_offer_bpp.rating'),
  ('atlas_driver_offer_bpp.business_event'), ('atlas_driver_offer_bpp.beckn_request'),
  ('atlas_driver_offer_bpp.allocator_job'),
  ('atlas_driver_offer_bpp.message'), ('atlas_driver_offer_bpp.message_translation'),
  ('atlas_driver_offer_bpp.message_report'),
  ('movin.wallet'), ('movin.wallet_entry'), ('movin.wallet_topup'), ('movin.welcome_credit'),
  ('movin.driver_document'), ('movin.driver_validation'), ('movin.driver_declaration'),
  ('movin.driver_declaration_correction'), ('movin.driver_sanction'), ('movin.ride_report'),
  ('movin.driver_rider_rating'), ('movin.deletion_request'), ('movin.suggested_place'),
  ('movin.suggested_place_photo'), ('movin.suggested_place_decision'), ('movin.message_send'),
  ('movin.admin_audit');
UPDATE _report SET before = pg_temp.n(tbl);

-- ── 1. The history: every row, whoever it belongs to ─────────────────────
-- Children before parents: no foreign key here cascades.
DELETE FROM atlas_app.call_status;
DELETE FROM atlas_app.booking_cancellation_reason;
DELETE FROM atlas_app.fare_breakup;
DELETE FROM atlas_app.ride;
DELETE FROM atlas_app.booking;
DELETE FROM atlas_app.booking_location;
DELETE FROM atlas_app.quote;
DELETE FROM atlas_app.driver_offer;
DELETE FROM atlas_app.estimate_breakup;
DELETE FROM atlas_app.estimate;
DELETE FROM atlas_app.search_request;
DELETE FROM atlas_app.search_request_location;
DELETE FROM atlas_app.on_search_event;
DELETE FROM atlas_app.beckn_request;

DELETE FROM atlas_driver_offer_bpp.call_status;
DELETE FROM atlas_driver_offer_bpp.booking_cancellation_reason;
DELETE FROM atlas_driver_offer_bpp.ride_details;
DELETE FROM atlas_driver_offer_bpp.ride;
DELETE FROM atlas_driver_offer_bpp.booking;
DELETE FROM atlas_driver_offer_bpp.booking_location;
-- What drivers made of each passenger, by number: rebuilt at the next booking.
DELETE FROM atlas_driver_offer_bpp.rider_details;
DELETE FROM atlas_driver_offer_bpp.driver_quote;
DELETE FROM atlas_driver_offer_bpp.search_request_for_driver;
DELETE FROM atlas_driver_offer_bpp.search_request;
DELETE FROM atlas_driver_offer_bpp.search_request_location;
DELETE FROM atlas_driver_offer_bpp.fare_parameters;
-- The trigger rating_maintains_person_rating puts each kept driver back to no rating.
DELETE FROM atlas_driver_offer_bpp.rating;
DELETE FROM atlas_driver_offer_bpp.business_event;
DELETE FROM atlas_driver_offer_bpp.beckn_request;
-- Only SendSearchRequestToDriver jobs, for the searches above.
DELETE FROM atlas_driver_offer_bpp.allocator_job;
-- The agency's messages to drivers (and who read them): the test messages.
DELETE FROM atlas_driver_offer_bpp.message_report;
DELETE FROM atlas_driver_offer_bpp.message_translation;
DELETE FROM atlas_driver_offer_bpp.message;

DELETE FROM movin.driver_sanction;
DELETE FROM movin.ride_report;
DELETE FROM movin.driver_rider_rating;
-- None open (checked by the script first): the done ones are recorded in admin_audit.
DELETE FROM movin.deletion_request;
DELETE FROM movin.suggested_place_decision;
DELETE FROM movin.suggested_place;            -- its photos go with it (ON DELETE CASCADE)
DELETE FROM movin.message_send;
-- The console's « Décisions » history, the kept drivers' too (the owner,
-- 2026-12-07). Approval itself is driver_information.enabled and stays.
DELETE FROM movin.driver_validation;

-- Whatever a kept person was in the middle of pointed at the rows above.
UPDATE atlas_app.person_flow_status SET flow_status = '{"status":"IDLE"}', updated_at = now()
 WHERE flow_status::text <> '{"status":"IDLE"}';
UPDATE atlas_driver_offer_bpp.driver_flow_status SET flow_status = '{"status":"IDLE"}', updated_at = now()
 WHERE flow_status::text <> '{"status":"IDLE"}';

-- ── 2. The accounts not on the keep list: deleted, not erased ─────────────
DELETE FROM atlas_driver_offer_bpp.driver_information WHERE driver_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.driver_stats       WHERE driver_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.driver_location    WHERE driver_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.vehicle            WHERE driver_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.driver_license     WHERE driver_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.image              WHERE person_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.driver_rc_association WHERE driver_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.idfy_verification  WHERE driver_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.driver_flow_status WHERE person_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.registration_token WHERE entity_id::text IN (SELECT id FROM _gone_driver);
DELETE FROM atlas_driver_offer_bpp.person             WHERE id::text IN (SELECT id FROM _gone_driver);

DELETE FROM atlas_app.saved_location     WHERE rider_id::text IN (SELECT id FROM _gone_rider);
DELETE FROM atlas_app.person_flow_status WHERE person_id::text IN (SELECT id FROM _gone_rider);
DELETE FROM atlas_app.registration_token WHERE entity_id::text IN (SELECT id FROM _gone_rider);
DELETE FROM atlas_app.person             WHERE id::text IN (SELECT id FROM _gone_rider);

DELETE FROM movin.driver_document               WHERE driver_id IN (SELECT id FROM _gone_driver);
DELETE FROM movin.driver_declaration_correction WHERE driver_id IN (SELECT id FROM _gone_driver);
DELETE FROM movin.driver_declaration            WHERE driver_id IN (SELECT id FROM _gone_driver);
DELETE FROM movin.welcome_credit                WHERE driver_id IN (SELECT id FROM _gone_driver);
-- Every wallet row of an account that no longer exists, the two negative
-- September ones included: nobody is left to owe or be owed.
DELETE FROM movin.wallet_entry WHERE driver_id NOT IN (SELECT id FROM _keep_driver);
DELETE FROM movin.wallet_topup WHERE driver_id NOT IN (SELECT id FROM _keep_driver);
DELETE FROM movin.wallet       WHERE driver_id NOT IN (SELECT id FROM _keep_driver);

-- ── 3. A kept driver keeps his money, as one opening line ────────────────
-- The balance is the sum of the ledger and must stay so (launch-gate checks
-- the drift). The history goes; the balance does not. A welcome gift's own row
-- stays, because take-back.sql finds the gift by it; checkouts never paid go.
DELETE FROM movin.wallet_entry e
 WHERE e.driver_id IN (SELECT id FROM _keep_driver)
   AND e.id NOT IN (SELECT entry_id FROM movin.welcome_credit WHERE entry_id IS NOT NULL);
INSERT INTO movin.wallet_entry (driver_id, kind, amount, note)
SELECT w.driver_id, 'adjustment',
       w.balance - coalesce((SELECT sum(e.amount) FROM movin.wallet_entry e WHERE e.driver_id = w.driver_id), 0),
       'opening balance at launch (pre-launch history deleted, 2026-12-07)'
  FROM movin.wallet w
 WHERE w.driver_id IN (SELECT id FROM _keep_driver)
   AND w.balance - coalesce((SELECT sum(e.amount) FROM movin.wallet_entry e WHERE e.driver_id = w.driver_id), 0) <> 0;
DELETE FROM movin.wallet_topup
 WHERE driver_id IN (SELECT id FROM _keep_driver) AND status NOT IN ('paid', 'completed');

-- ── 4. What must be true, or nothing of this is kept ─────────────────────
DO $$
DECLARE r bigint; kd bigint; kr bigint; drift bigint;
BEGIN
  SELECT (SELECT count(DISTINCT p.id) FROM atlas_driver_offer_bpp.person p JOIN _keep_num k
            ON k.cc = p.mobile_country_code AND k.num = p.unencrypted_mobile_number AND k.review)
       + (SELECT count(DISTINCT p.id) FROM atlas_app.person p JOIN _keep_num k
            ON k.cc = p.mobile_country_code AND k.num = p.unencrypted_mobile_number AND k.review) INTO r;
  IF r <> (SELECT n FROM _review_before) THEN
    RAISE EXCEPTION 'a store-review account would be lost (% before, % after): nothing done', (SELECT n FROM _review_before), r;
  END IF;
  SELECT count(*) INTO kd FROM atlas_driver_offer_bpp.person WHERE id::text IN (SELECT id FROM _keep_driver);
  SELECT count(*) INTO kr FROM atlas_app.person WHERE id::text IN (SELECT id FROM _keep_rider);
  IF kd <> (SELECT count(*) FROM _keep_driver) OR kr <> (SELECT count(*) FROM _keep_rider) THEN
    RAISE EXCEPTION 'a kept account would be lost: nothing done';
  END IF;
  IF EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.person WHERE role = 'DRIVER' AND id::text NOT IN (SELECT id FROM _keep_driver))
     OR EXISTS (SELECT 1 FROM atlas_app.person WHERE role = 'USER' AND id::text NOT IN (SELECT id FROM _keep_rider)) THEN
    RAISE EXCEPTION 'an account that is not on the keep list is still there: nothing done';
  END IF;
  SELECT count(*) INTO drift FROM movin.wallet w
   WHERE w.balance <> coalesce((SELECT sum(e.amount) FROM movin.wallet_entry e WHERE e.driver_id = w.driver_id), 0);
  IF drift <> 0 THEN
    RAISE EXCEPTION '% wallet(s) would no longer equal their ledger: nothing done', drift;
  END IF;
END $$;

UPDATE _report SET after = pg_temp.n(tbl);
SELECT 'report', tbl, before, after FROM _report ORDER BY ord;
SELECT 'kept', (SELECT count(*) FROM _keep_driver), (SELECT count(*) FROM _keep_rider), (SELECT n FROM _review_before);
