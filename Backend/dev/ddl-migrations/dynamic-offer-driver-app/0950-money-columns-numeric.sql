-- DO NOT RUN IN PROD AT PEAK TIME.
-- Changing double precision to numeric rewrites the whole table under an ACCESS EXCLUSIVE lock:
-- every read and write on the table waits until the rewrite finishes. Run each statement off-peak,
-- one table at a time, with a lock_timeout so it gives up instead of queueing traffic behind it.
-- Going from numeric(p,s) to plain numeric does not rewrite the table and is quick.
--
-- Why money is always numeric:
-- double precision is binary floating point and cannot hold most decimal amounts exactly
-- (7.945 is stored as 7.94499999999999984...), and numeric(p,2) rounds every write to 2 places.
-- Either way the stored parts no longer add up to the stored total: a 7.00 fare plus 0.945 tax
-- reads back as 7.00 + 0.94 against a 7.95 total, and the rider sees a 0.01 cash remainder.
-- numeric keeps the exact value, so every part and total is stored at full precision and the
-- arithmetic between them stays exact.
-- Rounding happens only at the edges: on external calls (payment gateway, Beckn messages) and when
-- sending an amount to the UI, by the currency's accuracy (roundAmountByCurrency' / PriceAPIEntity).
-- Comparisons such as "> 0" also use the amount rounded by currency, while the unrounded amount
-- is what gets stored and passed on.

SET lock_timeout = '5s';

ALTER TABLE atlas_driver_offer_bpp.booking
  ALTER COLUMN booking_deposit TYPE numeric,
  ALTER COLUMN cancellation_dues_commission TYPE numeric,
  ALTER COLUMN commission TYPE numeric,
  ALTER COLUMN discount_amount TYPE numeric,
  ALTER COLUMN estimated_congestion_charge TYPE numeric,
  ALTER COLUMN estimated_fare TYPE numeric,
  ALTER COLUMN payment_charge TYPE numeric,
  ALTER COLUMN toll_charges TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.ride
  ALTER COLUMN cancellation_charges_on_cancel TYPE numeric,
  ALTER COLUMN cancellation_dues_commission TYPE numeric,
  ALTER COLUMN cancellation_fee_if_cancelled TYPE numeric,
  ALTER COLUMN cancellation_fee_tax_if_cancelled TYPE numeric,
  ALTER COLUMN collected_fare TYPE numeric,
  ALTER COLUMN commission TYPE numeric,
  ALTER COLUMN discount_amount TYPE numeric,
  ALTER COLUMN driver_cancellation_penalty_amount TYPE numeric,
  ALTER COLUMN estimated_toll_charges TYPE numeric,
  ALTER COLUMN fare_amount TYPE numeric,
  ALTER COLUMN payment_charge TYPE numeric,
  ALTER COLUMN tip_amount TYPE numeric,
  ALTER COLUMN toll_charges TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.driver_quote
  ALTER COLUMN commission_charges TYPE numeric,
  ALTER COLUMN estimated_fare_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.estimate
  ALTER COLUMN business_discount TYPE numeric,
  ALTER COLUMN commission_charges TYPE numeric,
  ALTER COLUMN driver_extra_fee_default_step_fee TYPE numeric,
  ALTER COLUMN driver_extra_fee_max_fee TYPE numeric,
  ALTER COLUMN driver_extra_fee_min_fee TYPE numeric,
  ALTER COLUMN driver_extra_fee_step_fee TYPE numeric,
  ALTER COLUMN max_fare_amount TYPE numeric,
  ALTER COLUMN min_fare_amount TYPE numeric,
  ALTER COLUMN negative_fare_suggestion TYPE numeric,
  ALTER COLUMN personal_discount TYPE numeric,
  ALTER COLUMN smart_tip_suggestion TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.fare_parameters
  ALTER COLUMN add_on_charges TYPE numeric,
  ALTER COLUMN airport_convenience_fee TYPE numeric,
  ALTER COLUMN airport_entry_fee TYPE numeric,
  ALTER COLUMN airport_entry_fee_tax TYPE numeric,
  ALTER COLUMN airport_entry_fee_tax_cgst TYPE numeric,
  ALTER COLUMN airport_entry_fee_tax_igst TYPE numeric,
  ALTER COLUMN airport_entry_fee_tax_sgst TYPE numeric,
  ALTER COLUMN base_fare_amount TYPE numeric,
  ALTER COLUMN booth_charge TYPE numeric,
  ALTER COLUMN buffered_fare TYPE numeric,
  ALTER COLUMN business_discount TYPE numeric,
  ALTER COLUMN cancellation_dues_tax TYPE numeric,
  ALTER COLUMN cancellation_dues_tax_cgst TYPE numeric,
  ALTER COLUMN cancellation_dues_tax_igst TYPE numeric,
  ALTER COLUMN cancellation_dues_tax_sgst TYPE numeric,
  ALTER COLUMN cancellation_fee_tax_exclusive TYPE numeric,
  ALTER COLUMN cancellation_tax TYPE numeric,
  ALTER COLUMN card_charge_on_fare TYPE numeric,
  ALTER COLUMN cgst TYPE numeric,
  ALTER COLUMN commission TYPE numeric,
  ALTER COLUMN congestion_charge_amount TYPE numeric,
  ALTER COLUMN congestion_charge_via_dp TYPE numeric,
  ALTER COLUMN customer_cancellation_dues TYPE numeric,
  ALTER COLUMN customer_extra_fee_amount TYPE numeric,
  ALTER COLUMN discount_applicable_ride_fare_tax TYPE numeric,
  ALTER COLUMN discount_applicable_ride_fare_tax_exclusive TYPE numeric,
  ALTER COLUMN driver_allowance TYPE numeric,
  ALTER COLUMN driver_selected_fare_amount TYPE numeric,
  ALTER COLUMN fixed_card_charge TYPE numeric,
  ALTER COLUMN govt_charges_amount TYPE numeric,
  ALTER COLUMN insurance_charge TYPE numeric,
  ALTER COLUMN luggage_charge TYPE numeric,
  ALTER COLUMN negative_fare_adjustment_amount TYPE numeric,
  ALTER COLUMN negotiated_fare_delta TYPE numeric,
  ALTER COLUMN night_shift_charge_amount TYPE numeric,
  ALTER COLUMN non_discount_applicable_ride_fare_tax TYPE numeric,
  ALTER COLUMN non_discount_applicable_ride_fare_tax_exclusive TYPE numeric,
  ALTER COLUMN parking_charge TYPE numeric,
  ALTER COLUMN parking_charge_tax TYPE numeric,
  ALTER COLUMN parking_charge_tax_exclusive TYPE numeric,
  ALTER COLUMN parking_tax_cgst TYPE numeric,
  ALTER COLUMN parking_tax_igst TYPE numeric,
  ALTER COLUMN parking_tax_sgst TYPE numeric,
  ALTER COLUMN payment_charge_tax_cgst TYPE numeric,
  ALTER COLUMN payment_charge_tax_igst TYPE numeric,
  ALTER COLUMN payment_charge_tax_sgst TYPE numeric,
  ALTER COLUMN payment_processing_fee TYPE numeric,
  ALTER COLUMN payment_processing_fee_vat TYPE numeric,
  ALTER COLUMN personal_discount TYPE numeric,
  ALTER COLUMN pet_charges TYPE numeric,
  ALTER COLUMN platform_fee TYPE numeric,
  ALTER COLUMN priority_charges TYPE numeric,
  ALTER COLUMN return_fee_charge TYPE numeric,
  ALTER COLUMN ride_edit_charge TYPE numeric,
  ALTER COLUMN ride_extra_time_fare_amount TYPE numeric,
  ALTER COLUMN ride_tax_cgst TYPE numeric,
  ALTER COLUMN ride_tax_igst TYPE numeric,
  ALTER COLUMN ride_tax_sgst TYPE numeric,
  ALTER COLUMN scheduling_charge TYPE numeric,
  ALTER COLUMN service_charge_amount TYPE numeric,
  ALTER COLUMN sgst TYPE numeric,
  ALTER COLUMN stop_charges TYPE numeric,
  ALTER COLUMN tds_amount TYPE numeric,
  ALTER COLUMN toll_charges TYPE numeric,
  ALTER COLUMN toll_fare_tax_exclusive TYPE numeric,
  ALTER COLUMN toll_tax_cgst TYPE numeric,
  ALTER COLUMN toll_tax_igst TYPE numeric,
  ALTER COLUMN toll_tax_sgst TYPE numeric,
  ALTER COLUMN toll_vat TYPE numeric,
  ALTER COLUMN waiting_charge_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.fare_parameters_ambulance_details
  ALTER COLUMN cgst TYPE numeric,
  ALTER COLUMN dist_based_fare TYPE numeric,
  ALTER COLUMN platform_fee TYPE numeric,
  ALTER COLUMN sgst TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.fare_parameters_progressive_details
  ALTER COLUMN dead_km_fare_amount TYPE numeric,
  ALTER COLUMN extra_km_fare_amount TYPE numeric,
  ALTER COLUMN ride_duration_fare TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.fare_parameters_shared_route_details
  ALTER COLUMN distance_fare TYPE numeric,
  ALTER COLUMN occupancy_discount TYPE numeric,
  ALTER COLUMN seats_fare TYPE numeric,
  ALTER COLUMN time_fare TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.fare_parameters_slab_details
  ALTER COLUMN cgst TYPE numeric,
  ALTER COLUMN platform_fee TYPE numeric,
  ALTER COLUMN sgst TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.fare_parameters_inter_city_details
  ALTER COLUMN distance_fare TYPE numeric,
  ALTER COLUMN extra_distance_fare TYPE numeric,
  ALTER COLUMN extra_time_fare TYPE numeric,
  ALTER COLUMN pickup_charge TYPE numeric,
  ALTER COLUMN state_entry_permit_charges TYPE numeric,
  ALTER COLUMN time_fare TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.fare_parameters_rental_details
  ALTER COLUMN dead_km_fare TYPE numeric,
  ALTER COLUMN dist_based_fare_amount TYPE numeric,
  ALTER COLUMN time_based_fare_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_account
  ALTER COLUMN balance TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.direct_tax_transaction
  ALTER COLUMN gross_amount TYPE numeric,
  ALTER COLUMN net_amount_paid TYPE numeric,
  ALTER COLUMN tds_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_account_config
  ALTER COLUMN min_retained_balance TYPE numeric,
  ALTER COLUMN min_transfer_out_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_tds_reimbursement_invoice_mapping
  ALTER COLUMN revenue_recognised_snapshot TYPE numeric,
  ALTER COLUMN tds_amount TYPE numeric,
  ALTER COLUMN tds_credit_receivable TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_tds_reimbursement_request
  ALTER COLUMN cert_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.indirect_tax_transaction
  ALTER COLUMN cgst_amount TYPE numeric,
  ALTER COLUMN external_charges TYPE numeric,
  ALTER COLUMN igst_amount TYPE numeric,
  ALTER COLUMN sgst_amount TYPE numeric,
  ALTER COLUMN taxable_value TYPE numeric,
  ALTER COLUMN total_gst_amount TYPE numeric,
  ALTER COLUMN total_tax_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_invoice
  ALTER COLUMN subtotal TYPE numeric,
  ALTER COLUMN total_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.journal_entry_transaction
  ALTER COLUMN credit_amount TYPE numeric,
  ALTER COLUMN debit_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry
  ALTER COLUMN amount TYPE numeric,
  ALTER COLUMN from_ending_balance TYPE numeric,
  ALTER COLUMN from_starting_balance TYPE numeric,
  ALTER COLUMN to_ending_balance TYPE numeric,
  ALTER COLUMN to_starting_balance TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.pg_payment_settlement_report
  ALTER COLUMN chargeback_amount TYPE numeric,
  ALTER COLUMN pg_base_fee TYPE numeric,
  ALTER COLUMN pg_tax TYPE numeric,
  ALTER COLUMN refund_amount TYPE numeric,
  ALTER COLUMN refund_base_fee TYPE numeric,
  ALTER COLUMN refund_tax TYPE numeric,
  ALTER COLUMN settlement_amount TYPE numeric,
  ALTER COLUMN txn_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.pg_payout_settlement_report
  ALTER COLUMN fulfillment_amount TYPE numeric,
  ALTER COLUMN settlement_amount TYPE numeric,
  ALTER COLUMN txn_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.pg_settlement_batch
  ALTER COLUMN adjustment_amount TYPE numeric,
  ALTER COLUMN chargeback_amount TYPE numeric,
  ALTER COLUMN chargeback_reversal_amount TYPE numeric,
  ALTER COLUMN charges TYPE numeric,
  ALTER COLUMN other_adjustments TYPE numeric,
  ALTER COLUMN payout_amount TYPE numeric,
  ALTER COLUMN refund_amount TYPE numeric,
  ALTER COLUMN refund_reversal_amount TYPE numeric,
  ALTER COLUMN settlement_amount TYPE numeric,
  ALTER COLUMN taxes TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_reconciliation_entry
  ALTER COLUMN actual_amount TYPE numeric,
  ALTER COLUMN expected_amount TYPE numeric,
  ALTER COLUMN group_source_total TYPE numeric,
  ALTER COLUMN group_target_amount TYPE numeric,
  ALTER COLUMN variance TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_reconciliation_summary
  ALTER COLUMN dispute_amount_total TYPE numeric,
  ALTER COLUMN source_total TYPE numeric,
  ALTER COLUMN target_total TYPE numeric,
  ALTER COLUMN variance_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.sap_journal_entry
  ALTER COLUMN total_credit_amount TYPE numeric,
  ALTER COLUMN total_debit_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_scheduled_transfer_rule
  ALTER COLUMN minimum_amount TYPE numeric;

ALTER TABLE atlas_driver_offer_bpp.finance_transfer
  ALTER COLUMN amount TYPE numeric,
  ALTER COLUMN fee_amount TYPE numeric,
  ALTER COLUMN requested_amount TYPE numeric;
