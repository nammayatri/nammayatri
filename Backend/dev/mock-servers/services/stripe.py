"""Full Stripe API mock — customers, payment intents, setup intents, refunds, accounts.

Supports form-urlencoded bodies (real Stripe SDK format) and JSON.

Response shapes match shared-kernel Stripe types exactly:
  - PaymentIntentObject: id, amount, client_secret, latest_charge, status,
    customer_id, description, payment_method, receipt_email,
    application_fee_amount, on_behalf_of, use_stripe_sdk
  - CustomerObject: id, email, name, default_source, phone
  - RefundObject: id, object, amount, status, currency, created, payment_intent, ...
  - SetupIntentObject: id, client_secret, latest_charge, status, customer, ...
  - AccountResp: id, object, charges_enabled, details_submitted
  - CardObject: id, name, brand, country, customer, cvc_check, exp_month, exp_year,
    funding, fingerprint, last4
  - StripeErrorResp: {error: {type, code, message}}

Test card behaviors:
  pm_card_visa           → requires_capture (success)
  pm_card_mastercard     → requires_capture (success)
  pm_card_authRequired   → requires_action (3DS)
  pm_card_declined       → card_declined (402)
  pm_card_insufficient   → insufficient_funds (402)
  pm_card_captureFail    → capture returns card_declined
  pm_card_noIncremental  → auth OK, incremental auth fails (issuer unsupported)
"""

import json
import uuid
import time
import os
from urllib.parse import unquote_plus, urlsplit, urlunsplit

from ._env import MOCK_SERVER_PORT
from status_store import deep_merge, register_body_decoder


# ── In-memory state ──

customers = {}
payment_intents = {}
setup_intents = {}
refunds = {}
accounts = {}
account_persons = {}  # account id -> [person]
payment_methods = {
    "pm_card_visa": {"id": "pm_card_visa", "type": "card", "card": {"brand": "visa", "last4": "4242", "exp_month": 12, "exp_year": 2030, "country": None}},
    "pm_card_mastercard": {"id": "pm_card_mastercard", "type": "card", "card": {"brand": "mastercard", "last4": "5556", "exp_month": 6, "exp_year": 2029, "country": None}},
    "pm_card_authRequired": {"id": "pm_card_authRequired", "type": "card", "card": {"brand": "visa", "last4": "3220", "exp_month": 12, "exp_year": 2030, "country": None}},
    "pm_card_declined": {"id": "pm_card_declined", "type": "card", "card": {"brand": "visa", "last4": "0002", "exp_month": 12, "exp_year": 2030, "country": None}},
    "pm_card_insufficient": {"id": "pm_card_insufficient", "type": "card", "card": {"brand": "visa", "last4": "9995", "exp_month": 12, "exp_year": 2030, "country": None}},
    "pm_card_captureFail": {"id": "pm_card_captureFail", "type": "card", "card": {"brand": "visa", "last4": "1881", "exp_month": 3, "exp_year": 2028, "country": None}},
    "pm_card_noIncremental": {"id": "pm_card_noIncremental", "type": "card", "card": {"brand": "visa", "last4": "7777", "exp_month": 9, "exp_year": 2029, "country": None}},
}


def _gen_id(prefix):
    return f"{prefix}_{uuid.uuid4().hex[:24]}"


def _now():
    return int(time.time())


def _parse_form(body):
    """Parse form-urlencoded body (Stripe SDK sends this format)."""
    if not body:
        return {}
    text = body.decode("utf-8") if isinstance(body, bytes) else body
    try:
        return json.loads(text)
    except (json.JSONDecodeError, ValueError):
        pass
    params = {}
    for pair in text.split("&"):
        if "=" in pair:
            k, v = pair.split("=", 1)
            params[unquote_plus(k)] = unquote_plus(v)
    return params


# Register the form-decoder so the /mock/override middleware can extract fields
# (e.g. body.payment_intent) from Stripe's form-urlencoded request bodies — the
# default middleware only json.loads() the body. Mirrors cmrl.py / cris.py.
register_body_decoder("stripe", _parse_form)


def _stripe_error(error_type, code=None, message=None, http_status=400, param=None):
    body = {"type": error_type}
    if code:
        body["code"] = code
    if message:
        body["message"] = message
    if param:
        body["param"] = param
    return {"error": body}, http_status


# Connected accounts that real Stripe would refuse to pay out to (fraud review, disabled transfers).
# Use these in tests to exercise the platform-only collection path.
BLOCKED_DESTINATION_ACCOUNTS = {"acct_blocked_test", "acct_rejected_test"}


def _is_destination_charge(pi):
    """True when the intent was created with a transfer leg, i.e. it can carry an application fee."""
    return bool(pi.get("transfer_data")) or bool(pi.get("on_behalf_of"))


def _reject_fee_without_transfer(pi, params, action):
    """Stripe rejects application_fee_amount on an intent that has no transfer leg — even when 0.
    This is the failure that makes a platform-only charge die at capture, so the mock must reproduce
    it or the tests pass on a build that breaks in production."""
    if params.get("application_fee_amount") is not None and not _is_destination_charge(pi):
        return _stripe_error(
            "invalid_request_error", None,
            f"Can only apply an application_fee_amount when {action} a PaymentIntent that is "
            "attempting a destination charge or has on_behalf_of set.",
            400, param="application_fee_amount")
    return None


# ── Response shape builders (match shared-kernel Haskell types) ──


def _mk_pi_resp(pi):
    """PaymentIntentObject shape."""
    return {
        "id": pi["id"],
        "amount": pi.get("amount"),
        "client_secret": pi.get("client_secret", ""),
        "latest_charge": pi.get("latest_charge"),
        "status": pi["status"],
        "customer_id": pi.get("customer"),
        "description": pi.get("description"),
        "payment_method": pi.get("payment_method"),
        "receipt_email": pi.get("receipt_email"),
        "application_fee_amount": pi.get("application_fee_amount"),
        "on_behalf_of": pi.get("on_behalf_of"),
        "use_stripe_sdk": pi.get("use_stripe_sdk"),
    }


def _mk_card_object(card_data, customer_id=None):
    """CardObject shape (flat, not nested under card)."""
    return {
        "id": card_data.get("id", _gen_id("card")),
        "name": None,
        "brand": card_data.get("brand", "unknown"),
        "country": card_data.get("country"),
        "customer": customer_id,
        "cvc_check": None,
        "exp_month": card_data.get("exp_month", 12),
        "exp_year": card_data.get("exp_year", 2030),
        "funding": None,
        "fingerprint": None,
        "last4": card_data.get("last4", "0000"),
    }


def _pm_to_card_object(pm, customer_id=None):
    """Convert a payment_method dict to CardObject shape."""
    card = pm.get("card", {})
    return _mk_card_object({
        "id": pm.get("id", _gen_id("card")),
        "brand": card.get("brand", "unknown"),
        "country": card.get("country"),
        "exp_month": card.get("exp_month", 12),
        "exp_year": card.get("exp_year", 2030),
        "last4": card.get("last4", "0000"),
    }, customer_id)


# ── Builders ──

def _mk_customer(params):
    cid = _gen_id("cus")
    cust = {
        "id": cid,
        "email": params.get("email") or None,
        "name": params.get("name") or None,
        "default_source": None,
        "phone": params.get("phone") or None,
    }
    customers[cid] = cust
    return cust, 200


def _mk_payment_intent(params):
    pm_id = params.get("payment_method", "")
    amount = int(params.get("amount", 0))
    currency = params.get("currency", "usd")
    capture_method = params.get("capture_method", "manual")

    if pm_id == "pm_card_declined":
        return _stripe_error("card_error", "card_declined", "Your card was declined.", 402)
    if pm_id == "pm_card_insufficient":
        return _stripe_error("card_error", "insufficient_funds", "Your card has insufficient funds.", 402)

    # A restricted connected account cannot receive a transfer, so the whole intent is refused —
    # the rider's card is irrelevant. This is the prod failure that strands riders with unpayable dues.
    destination = params.get("transfer_data[destination]")
    if destination in BLOCKED_DESTINATION_ACCOUNTS:
        return _stripe_error(
            "invalid_request_error", "insufficient_capabilities_for_transfer",
            "The destination account needs to have at least one of the following capabilities "
            "enabled: transfers, crypto_transfers, legacy_payments.",
            400, param="transfer_data[destination]")
    if params.get("application_fee_amount") is not None and not destination and not params.get("on_behalf_of"):
        return _stripe_error(
            "invalid_request_error", None,
            "Can only apply an application_fee_amount when the PaymentIntent is attempting a "
            "destination charge or has on_behalf_of set.",
            400, param="application_fee_amount")

    sfu = params.get("setup_future_usage", "")
    if pm_id == "pm_card_authRequired" and sfu != "off_session":
        status = "requires_action"
    else:
        status = "requires_capture"

    pi_id = _gen_id("pi")
    pi = {
        "id": pi_id,
        "amount": amount,
        "currency": currency,
        "status": status,
        "capture_method": capture_method,
        "payment_method": pm_id,
        "client_secret": f"{pi_id}_secret_{uuid.uuid4().hex[:12]}",
        "customer": params.get("customer", ""),
        # Real Stripe reports null (not 0) when the intent carries no application fee, so callers
        # that assume a fee is always present are caught here rather than in production.
        "application_fee_amount": int(params["application_fee_amount"]) if params.get("application_fee_amount") else None,
        "on_behalf_of": params.get("on_behalf_of") or None,
        "receipt_email": params.get("receipt_email") or None,
        "description": params.get("description") or None,
        "latest_charge": None,
        "use_stripe_sdk": None,
        "metadata": {},
        "transfer_data": {"destination": params.get("transfer_data[destination]", "")} if params.get("transfer_data[destination]") else None,
    }
    for k, v in params.items():
        if k.startswith("metadata["):
            pi["metadata"][k[9:-1]] = v

    payment_intents[pi_id] = pi
    return _mk_pi_resp(pi), 200


def _mk_capture(pi_id, params):
    pi = payment_intents.get(pi_id)
    if not pi:
        return _stripe_error("invalid_request_error", None, f"No such payment_intent: '{pi_id}'", 404)
    if pi["status"] != "requires_capture":
        return _stripe_error("invalid_request_error", None,
                             f"This PaymentIntent's status is {pi['status']}, which is not a capturable status.", 400)

    fee_err = _reject_fee_without_transfer(pi, params, "capturing")
    if fee_err:
        return fee_err

    if pi.get("payment_method") == "pm_card_captureFail":
        pi["latest_charge"] = _gen_id("ch")
        return _stripe_error("card_error", "card_declined",
                             "The card was declined when attempting to capture the payment. "
                             "The customer's bank refused the charge.", 402)

    pi["status"] = "succeeded"
    pi["latest_charge"] = _gen_id("ch")
    if params.get("amount_to_capture"):
        pi["amount"] = int(params["amount_to_capture"])
    return _mk_pi_resp(pi), 200


def _mk_cancel(pi_id):
    pi = payment_intents.get(pi_id)
    if not pi:
        return _stripe_error("invalid_request_error", None, f"No such payment_intent: '{pi_id}'", 404)
    if pi["status"] in ("succeeded", "canceled"):
        return _stripe_error("invalid_request_error", None,
                             f"You cannot cancel this PaymentIntent because it has a status of {pi['status']}.", 400)
    pi["status"] = "canceled"
    return _mk_pi_resp(pi), 200


def _mk_confirm(pi_id, params):
    pi = payment_intents.get(pi_id)
    if not pi:
        return _stripe_error("invalid_request_error", None, f"No such payment_intent: '{pi_id}'", 404)
    pm_id = params.get("payment_method", pi.get("payment_method", ""))
    if pm_id == "pm_card_authRequired":
        pi["status"] = "requires_action"
    elif pm_id in ("pm_card_declined", "pm_card_insufficient"):
        return _stripe_error("card_error", "card_declined", "Your card was declined.", 402)
    else:
        pi["status"] = "requires_capture" if pi.get("capture_method") == "manual" else "succeeded"
    return _mk_pi_resp(pi), 200


def _mk_increment_authorization(pi_id, params):
    pi = payment_intents.get(pi_id)
    if not pi:
        return _stripe_error("invalid_request_error", None, f"No such payment_intent: '{pi_id}'", 404)
    if pi["status"] != "requires_capture":
        return _stripe_error("invalid_request_error", "payment_intent_unexpected_state",
                             f"This PaymentIntent's status is {pi['status']}. "
                             "Incremental authorization requires status requires_capture.", 400)
    fee_err = _reject_fee_without_transfer(pi, params, "incrementing the authorization on")
    if fee_err:
        return fee_err

    pm_id = pi.get("payment_method", "")
    if pm_id in ("pm_card_noIncremental", "pm_card_declined", "pm_card_insufficient"):
        return _stripe_error("card_error", "card_declined",
                             "The card issuer does not support incremental authorization.", 402)
    new_amount = int(params.get("amount", pi["amount"]))
    if new_amount > 100000:
        return _stripe_error("card_error", "amount_too_large",
                             "The charge amount exceeds the maximum amount allowed for the card.", 402)
    pi["amount"] = new_amount
    if params.get("application_fee_amount"):
        pi["application_fee_amount"] = int(params["application_fee_amount"])
    return _mk_pi_resp(pi), 200


def _mk_refund(params):
    pi_id = params.get("payment_intent", "")
    pi = payment_intents.get(pi_id)

    # Refunding a platform-only charge must not mention a transfer or an application fee: there is
    # neither. Real Stripe errors on both, which would flip the refund to REFUND_FAILURE and reverse
    # the BAP/BPP ledgers, so the mock has to be just as strict.
    if pi and not _is_destination_charge(pi):
        if params.get("reverse_transfer") is not None:
            return _stripe_error(
                "invalid_request_error", None,
                "No such transfer to reverse: this charge has no associated transfer.",
                400, param="reverse_transfer")
        if params.get("refund_application_fee") is not None:
            return _stripe_error(
                "invalid_request_error", None,
                "No application fee to refund on this charge.",
                400, param="refund_application_fee")

    amount = int(params.get("amount", 0))
    if amount == 0 and pi:
        amount = pi.get("amount", 0)
    currency = pi.get("currency", "usd") if pi else "usd"

    ref_id = _gen_id("re")
    ref = {
        "id": ref_id,
        "object": "refund",
        "amount": amount,
        "balance_transaction": None,
        "charge": pi.get("latest_charge") if pi else None,
        "created": _now(),
        "currency": currency.upper(),
        "metadata": None,
        "payment_intent": pi_id or None,
        "reason": None,
        "receipt_number": None,
        "source_transfer_reversal": None,
        "status": "succeeded",
        "failure_balance_transaction": None,
        "failure_reason": None,
        "transfer_reversal": None,
    }
    refunds[ref_id] = ref
    return ref, 200


def _mk_setup_intent(params):
    si_id = _gen_id("seti")
    si = {
        "id": si_id,
        "client_secret": f"{si_id}_secret_{uuid.uuid4().hex[:12]}",
        "latest_charge": None,
        "status": "requires_payment_method",
        "confirm": None,
        "customer": params.get("customer") or None,
        "description": params.get("description") or None,
        "payment_method": params.get("payment_method") or None,
    }
    setup_intents[si_id] = si
    return si, 200


def _mk_ephemeral_key(params):
    return {
        "id": _gen_id("ephkey"),
        "object": "ephemeral_key",
        "secret": f"ek_test_{uuid.uuid4().hex[:24]}",
        "created": _now(),
        "expires": _now() + 3600,
    }, 200


def _mk_account(params):
    acc_id = _gen_id("acct")
    acc = {
        "id": acc_id,
        "object": "account",
        "country": params.get("country", "FI"),
        "business_type": params.get("business_type", "individual"),
        "charges_enabled": False,
        "details_submitted": False,
        "payouts_enabled": False,
        "requirements": {"currently_due": [], "eventually_due": [], "past_due": [], "pending_verification": [], "disabled_reason": None},
        "future_requirements": {"currently_due": [], "eventually_due": [], "past_due": [], "pending_verification": [], "disabled_reason": None},
        "capabilities": {"card_payments": "active", "transfers": "active"},
    }
    accounts[acc_id] = acc
    return acc, 200


def _public_cc_base():
    """The Control Centre's public address when this mock runs on a dev-box.

    A phone or laptop reaches a dev-box only through hopper's gateway, which
    passes the testers' apps (control centre included) and nothing else, so
    a link to this mock (localhost:<port>) never opens there. The dev-box
    writes its gateway path prefix to data/cc-prefix; MOCK_PUBLIC_CC_URL
    overrides. None off a dev-box (a laptop), where localhost is fine.
    """
    explicit = os.environ.get("MOCK_PUBLIC_CC_URL", "").strip()
    if explicit:
        return explicit.rstrip("/")
    root = os.environ.get("FLAKE_ROOT") or ".."
    try:
        with open(os.path.join(root, "data", "cc-prefix")) as f:
            prefix = f.read().strip().rstrip("/")
    except OSError:
        return None
    if not prefix:
        return None
    gateway = os.environ.get("HOPPER_GATEWAY_URL", "https://service-discovery.devenv.movingtech.net").rstrip("/")
    return f"{gateway}{prefix}/control-centre"


def _account_link_url(return_url):
    """Where the onboarding link sends the person.

    Real Stripe shows its own page, then sends them to return_url. This mock
    marks the account done when the link is made, so there is nothing to fill
    in: send them straight to return_url, moved from localhost onto the
    dev-box's public Control Centre address when there is one (the configured
    return URLs are Control Centre paths: /onboard/app, /fleet/dashboard, ...).
    """
    base = _public_cc_base()
    if base and return_url:
        parts = urlsplit(return_url)
        if parts.hostname in ("localhost", "127.0.0.1"):
            pub = urlsplit(base)
            return urlunsplit((pub.scheme, pub.netloc, pub.path + parts.path, parts.query, parts.fragment))
    return f"http://localhost:{MOCK_SERVER_PORT}/stripe/connect/mock/{uuid.uuid4().hex[:8]}"


# ── Router ──

def handle(handler, path, body):
    """Route Stripe requests. Path arrives as /stripe/v1/... — strip /stripe prefix."""
    method = handler.command
    params = _parse_form(body)

    stripped = path
    for prefix in ("/stripe/", "/stripe"):
        if stripped.startswith(prefix):
            stripped = stripped[len(prefix):]
            break

    parts = [p for p in stripped.split("/") if p]
    if parts and parts[0] == "v1":
        parts = parts[1:]

    if not parts:
        handler._json({"status": "ok", "service": "stripe-mock"})
        return

    resource = parts[0]

    # ── Customers ──
    if resource == "customers":
        if method == "POST" and len(parts) == 1:
            resp, st = _mk_customer(params)
            return handler._json(resp, st)
        if method == "GET" and len(parts) == 2:
            cid = parts[1]
            cust = customers.get(cid, {"id": cid, "email": None, "name": None, "default_source": None, "phone": None})
            return handler._json(cust)
        if method == "POST" and len(parts) == 2:
            cid = parts[1]
            cust = customers.get(cid, {"id": cid, "email": None, "name": None, "default_source": None, "phone": None})
            cust.update({k: v for k, v in params.items() if v})
            customers[cid] = cust
            return handler._json(cust)
        if method == "GET" and len(parts) >= 3 and parts[2] == "payment_methods":
            pms = [{"id": pm["id"], "card": pm["card"]} for pm in payment_methods.values()]
            return handler._json({"data": pms, "has_more": False})
        if method == "GET" and len(parts) >= 3 and parts[2] == "cards":
            if len(parts) == 3:
                cards = [_pm_to_card_object(pm, parts[1]) for pm in payment_methods.values()]
                return handler._json({"data": cards, "has_more": False})
            pm = payment_methods.get(parts[3])
            if pm:
                return handler._json(_pm_to_card_object(pm, parts[1]))
            return handler._json(_mk_card_object({"id": parts[3]}, parts[1]))
        if method == "POST" and len(parts) >= 3 and parts[2] == "sources":
            card_id = _gen_id("card")
            card = _mk_card_object({
                "id": card_id,
                "brand": "visa",
                "last4": params.get("source[number]", "0000")[-4:],
                "exp_month": int(params.get("source[exp_month]", 12)),
                "exp_year": int(params.get("source[exp_year]", 2030)),
            }, parts[1])
            payment_methods[card_id] = {"id": card_id, "type": "card", "card": {
                "brand": card["brand"], "last4": card["last4"],
                "exp_month": card["exp_month"], "exp_year": card["exp_year"], "country": None
            }}
            return handler._json(card)
        if method == "DELETE" and len(parts) >= 4 and parts[2] == "sources":
            payment_methods.pop(parts[3], None)
            return handler._json({"id": parts[3], "deleted": True})

    # ── Payment Intents ──
    if resource == "payment_intents":
        if method == "POST" and len(parts) == 1:
            resp, st = _mk_payment_intent(params)
            return handler._json(resp, st)
        if method == "GET" and len(parts) == 2:
            override_status, extra = handler._get_override("stripe", parts[1])
            pi = payment_intents.get(parts[1])
            if not pi:
                if override_status:
                    return handler._json({"id": parts[1], "object": "payment_intent", "status": override_status, **extra})
                return handler._json({"error": {"message": f"No such payment_intent: '{parts[1]}'"}}, 404)
            if override_status:
                pi["status"] = override_status
            return handler._json(_mk_pi_resp(pi))
        if method == "POST" and len(parts) == 3:
            if parts[2] == "capture":
                resp, st = _mk_capture(parts[1], params)
                return handler._json(resp, st)
            if parts[2] == "cancel":
                resp, st = _mk_cancel(parts[1])
                return handler._json(resp, st)
            if parts[2] == "confirm":
                resp, st = _mk_confirm(parts[1], params)
                return handler._json(resp, st)
            if parts[2] == "increment_authorization":
                resp, st = _mk_increment_authorization(parts[1], params)
                return handler._json(resp, st)

    # ── Setup Intents ──
    if resource == "setup_intents" and method == "POST" and len(parts) == 1:
        resp, st = _mk_setup_intent(params)
        return handler._json(resp, st)

    # ── Ephemeral Keys ──
    if resource == "ephemeral_keys" and method == "POST" and len(parts) == 1:
        resp, st = _mk_ephemeral_key(params)
        return handler._json(resp, st)

    # ── Payment Methods ──
    if resource == "payment_methods":
        if method == "POST" and len(parts) == 3 and parts[2] == "detach":
            pm = payment_methods.pop(parts[1], None)
            if pm:
                return handler._json({"id": pm["id"], "card": pm["card"]})
            return handler._json({"id": parts[1], "card": {"brand": "unknown", "last4": "0000", "exp_month": 1, "exp_year": 2030, "country": None}})
        if method == "POST" and len(parts) == 1:
            src_pm = params.get("payment_method", "")
            src = payment_methods.get(src_pm, {"type": "card", "card": {"brand": "visa", "last4": "4242", "exp_month": 12, "exp_year": 2030, "country": None}})
            cloned_id = _gen_id("pm")
            cloned = {"id": cloned_id, "card": src.get("card", {"brand": "visa", "last4": "4242", "exp_month": 12, "exp_year": 2030, "country": None})}
            payment_methods[cloned_id] = {"id": cloned_id, "type": "card", "card": cloned["card"]}
            return handler._json(cloned)

    # ── Refunds ──
    if resource == "refunds":
        if method == "POST" and len(parts) == 1:
            # /mock/override on the create: {"status":"pending"} | {"status":"failed","failure_reason":...}
            # | {"error":{...},"http_status":402} for the no-re_ create-failure. Default = succeeded.
            override_status, extra = handler._get_override("stripe", params.get("payment_intent", ""))
            if extra.get("error") or override_status == "error":
                err = extra.get("error") or {"type": "card_error", "code": "card_declined", "message": "Your card was declined."}
                return handler._json({"error": err}, extra.get("http_status", 402))
            resp, st = _mk_refund(params)
            if override_status:
                resp["status"] = override_status
                if "failure_reason" in extra:
                    resp["failure_reason"] = extra["failure_reason"]
            return handler._json(resp, st)
        if method == "GET" and len(parts) == 2:
            # /mock/override on the poll: {"status":"succeeded"} | {"status":"failed","failure_reason":...}
            override_status, extra = handler._get_override("stripe", parts[1])
            ref = refunds.get(parts[1])
            if not ref:
                if override_status:
                    return handler._json({"id": parts[1], "object": "refund", "status": override_status, **extra})
                return handler._json({"error": {"message": f"No such refund: '{parts[1]}'"}}, 404)
            if override_status:
                ref["status"] = override_status
                if "failure_reason" in extra:
                    ref["failure_reason"] = extra["failure_reason"]
            return handler._json(ref)
        if method == "POST" and len(parts) == 3 and parts[2] == "cancel":
            ref = refunds.get(parts[1])
            if not ref:
                return handler._json({"error": {"message": f"No such refund: '{parts[1]}'"}}, 404)
            ref["status"] = "canceled"
            return handler._json(ref)

    # ── Accounts ──
    if resource == "accounts":
        if method == "POST" and len(parts) == 1:
            resp, st = _mk_account(params)
            return handler._json(resp, st)
        if method == "GET" and len(parts) == 2:
            acc = accounts.get(parts[1], {
                "id": parts[1],
                "object": "account",
                "country": "FI",
                "business_type": "individual",
                "charges_enabled": True,
                "details_submitted": True,
                "payouts_enabled": True,
                "requirements": {"currently_due": [], "eventually_due": [], "past_due": [], "pending_verification": [], "disabled_reason": None},
                "future_requirements": {"currently_due": [], "eventually_due": [], "past_due": [], "pending_verification": [], "disabled_reason": None},
                "capabilities": {"card_payments": "active", "transfers": "active"},
            })
            # Ensure requirements always present on retrieve (overrides via _get_override may
            # have set charges_enabled etc. but not these nested objects)
            _, extra = handler._get_override("stripe", parts[1])
            if extra:
                acc = deep_merge(dict(acc), extra)
            acc.setdefault("requirements", {"currently_due": [], "eventually_due": [], "past_due": [], "pending_verification": [], "disabled_reason": None})
            acc.setdefault("future_requirements", {"currently_due": [], "eventually_due": [], "past_due": [], "pending_verification": [], "disabled_reason": None})
            return handler._json(acc)
        # Persons on a connected account: a company account (a fleet) registers its
        # representative / owner here after the account is created.
        if len(parts) == 3 and parts[2] == "persons":
            persons = account_persons.setdefault(parts[1], [])
            if method == "POST":
                person = {
                    "id": _gen_id("person"),
                    "object": "person",
                    "account": parts[1],
                    "first_name": params.get("first_name"),
                    "last_name": params.get("last_name"),
                    "email": params.get("email"),
                    "phone": params.get("phone"),
                    "relationship": {
                        "representative": params.get("relationship[representative]", "true") == "true",
                        "owner": params.get("relationship[owner]", "true") == "true",
                        "director": params.get("relationship[director]") == "true",
                        "executive": params.get("relationship[executive]") == "true",
                        "title": params.get("relationship[title]"),
                    },
                    "verification": {"status": "verified", "details": None, "details_code": None},
                    "created": _now(),
                }
                persons.append(person)
                return handler._json(person)
            if method == "GET":
                return handler._json({"object": "list", "data": persons, "has_more": False,
                                      "url": f"/v1/accounts/{parts[1]}/persons"})

    # ── Account Links ──
    if resource == "account_links" and method == "POST":
        linked = accounts.get(params.get("account", ""))
        if linked is not None:
            linked.update({"charges_enabled": True, "details_submitted": True, "payouts_enabled": True})
        return handler._json({
            "object": "account_link",
            "url": _account_link_url(params.get("return_url")),
            "expires_at": _now() + 3600,
            "created": _now(),
        })

    # ── Transfers (ride payouts) ──
    if resource == "transfers" and method == "POST":
        return handler._json({
            "id": _gen_id("tr"),
            "object": "transfer",
            "amount": int(params.get("amount", 0)),
            "currency": params.get("currency", "eur"),
            "destination": params.get("destination", ""),
            "created": _now(),
        })

    # ── Payouts ──
    if resource == "payouts" and method == "POST":
        return handler._json({
            "id": _gen_id("po"),
            "object": "payout",
            "amount": int(params.get("amount", 0)),
            "currency": params.get("currency", "eur"),
            "arrival_date": _now() + 86400,
            "status": "paid",
            "created": _now(),
        })

    # ── Balance ──
    # Default: 1,000 EUR available (sufficient for any caller).
    #
    # Two override shapes are supported:
    #
    # 1. Direct balance response (legacy):
    #      {"object": "balance", "available": [...], "pending": [...]}
    #    Returned as-is when matched (e.g. keyed on header.Stripe-Account=<id>).
    #
    # 2. Split fleet/platform shape (preferred for top-up tests):
    #      {"fleet_balance": {<BalanceResp>}, "platform_balance": {<BalanceResp>}}
    #    The handler routes by whether a Stripe-Account header is present:
    #      - header present  → fleet_balance  (connected-account / fleet VA call)
    #      - header absent   → platform_balance (platform account call)
    #    Key the override on path.2=balance so it always fires for /v1/balance calls
    #    without needing to know the specific connected-account ID.
    if resource == "balance" and method == "GET":
        is_connected = handler.headers.get("Stripe-Account") is not None

        default_resp = {
            "object": "balance",
            "available": [{"amount": 100000, "currency": "eur", "source_types": {"card": 100000}}],
            "pending": [{"amount": 0, "currency": "eur", "source_types": {"card": 0}}],
        }

        _, extra = handler._get_override("stripe")

        # Shape 1: direct BalanceResp override (keyed on specific Stripe-Account value)
        if extra and extra.get("object") == "balance":
            return handler._json(extra)

        # Shape 2: split fleet/platform override (keyed on path.2=balance)
        if extra and ("fleet_balance" in extra or "platform_balance" in extra):
            if is_connected and "fleet_balance" in extra:
                return handler._json(extra["fleet_balance"])
            if not is_connected and "platform_balance" in extra:
                return handler._json(extra["platform_balance"])
            # Fall through to default if the required key is absent
        return handler._json(default_resp)

    handler._json({"error": {"message": f"Unknown route: {method} /{'/'.join(parts)}"}}, 404)
