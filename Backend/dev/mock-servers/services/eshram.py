"""Mock eShram: its site for a third-party (Platform Aggregator) UAN registration.

The driver's browser posts client_id, state and request_jwe here, as it does to the real site. The mock
checks the request against the rules of eShram's user guide, shows what was sent, and lets the tester
choose the result that goes back to our callback.

  POST /eshram/federated/onboard   the page the backend's launch page posts to (onboardUrl)
  POST /eshram/federated/finish    the tester's choice; sends the browser back to redirect_uri
  POST /mock/eshram/setup          makes test keys and writes the city's SocialSecurity_EShram config

The keys are made by the first setup, kept in dev/mock-servers/eshram-keys/ (not in git) and are only
for this mock. It proves that both sides follow the guide as we read it, not that eShram accepts us.
"""

import base64
import html
import json
import os
import threading
import time
import urllib.request
import uuid
from urllib.parse import parse_qs, urlencode, urlsplit, urlunsplit

from ._env import DRIVER_APP_PORT, MOCK_SERVER_PORT

IDENTITY = "https://register.eshram.gov.in"
ESHRAM_KEY_ID = "eshram-key-1"
AGGREGATOR_KEY_ID = "bt-key-1"
AGGREGATOR_ID = "99999"
SERVICE_NAME = "SocialSecurity_EShram"

_KEYS_DIR = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "eshram-keys")
_PASSETTO_URL = os.environ.get("PASSETTO_SERVICE_URL", f"http://localhost:{os.environ.get('PASSETTO_SERVICE_PORT', '8079')}")

_LOCK = threading.Lock()
_USED_NONCES = set()

# The outcomes the tester can choose: (name, button text).
_OUTCOMES = [
    ("success", "UAN issued"),
    ("failure", "Registration failed"),
    ("wrong_key", "Signed with a wrong key"),
    ("wrong_session", "For another session"),
    ("expired", "Expired result"),
    ("no_result", "Come back without a result"),
]


class Rejected(Exception):
    pass


# ── Keys ──

def _new_key():
    from cryptography.hazmat.primitives.asymmetric import rsa
    return rsa.generate_private_key(public_exponent=65537, key_size=2048)


def _private_pem(key):
    from cryptography.hazmat.primitives import serialization
    return key.private_bytes(serialization.Encoding.PEM, serialization.PrivateFormat.PKCS8, serialization.NoEncryption())


def _public_pem(key):
    from cryptography.hazmat.primitives import serialization
    return key.public_key().public_bytes(serialization.Encoding.PEM, serialization.PublicFormat.SubjectPublicKeyInfo)


def _load_key(name, create=False):
    from cryptography.hazmat.primitives import serialization
    path = os.path.join(_KEYS_DIR, f"{name}.pem")
    with _LOCK:
        if not os.path.exists(path):
            if not create:
                raise Rejected("The mock has no keys yet. Call POST /mock/eshram/setup first.")
            os.makedirs(_KEYS_DIR, exist_ok=True)
            with open(path, "wb") as key_file:
                key_file.write(_private_pem(_new_key()))
        with open(path, "rb") as key_file:
            return serialization.load_pem_private_key(key_file.read(), password=None)


# ── Tokens: signed (RS256), then encrypted (RSA-OAEP-256 + A256GCM) ──

def _b64(data):
    return base64.urlsafe_b64encode(data).rstrip(b"=").decode()


def _unb64(text):
    return base64.urlsafe_b64decode(text + "=" * (-len(text) % 4))


def _oaep():
    from cryptography.hazmat.primitives import hashes
    from cryptography.hazmat.primitives.asymmetric import padding
    return padding.OAEP(mgf=padding.MGF1(algorithm=hashes.SHA256()), algorithm=hashes.SHA256(), label=None)


def seal(claims, signing_key, signing_kid, recipient_public_key, recipient_kid):
    from cryptography.hazmat.primitives import hashes
    from cryptography.hazmat.primitives.asymmetric import padding
    from cryptography.hazmat.primitives.ciphers.aead import AESGCM
    jws_input = _b64(json.dumps({"typ": "JWT", "alg": "RS256", "kid": signing_kid}).encode()) + "." + _b64(json.dumps(claims).encode())
    signature = signing_key.sign(jws_input.encode(), padding.PKCS1v15(), hashes.SHA256())
    jws = f"{jws_input}.{_b64(signature)}"

    header = _b64(json.dumps({"alg": "RSA-OAEP-256", "enc": "A256GCM", "cty": "JWT", "kid": recipient_kid}).encode())
    content_key, iv = AESGCM.generate_key(bit_length=256), os.urandom(12)
    sealed = AESGCM(content_key).encrypt(iv, jws.encode(), header.encode())
    return ".".join([header, _b64(recipient_public_key.encrypt(content_key, _oaep())), _b64(iv), _b64(sealed[:-16]), _b64(sealed[-16:])])


def open_token(token, private_key, kid, sender_public_key):
    """Returns the claims. The checks are eShram's, so each one names what our side got wrong."""
    from cryptography.exceptions import InvalidSignature, InvalidTag
    from cryptography.hazmat.primitives import hashes
    from cryptography.hazmat.primitives.asymmetric import padding
    from cryptography.hazmat.primitives.ciphers.aead import AESGCM
    try:
        header, wrapped_key, iv, ciphertext, tag = token.split(".")
        jwe_header = json.loads(_unb64(header))
    except ValueError as exc:
        raise Rejected("request_jwe is not a compact JWE") from exc
    expected = {"alg": "RSA-OAEP-256", "enc": "A256GCM", "cty": "JWT", "kid": kid}
    if jwe_header != expected:
        raise Rejected(f"JWE header is {jwe_header}, expected {expected}")
    try:
        content_key = private_key.decrypt(_unb64(wrapped_key), _oaep())
        jws = AESGCM(content_key).decrypt(_unb64(iv), _unb64(ciphertext) + _unb64(tag), header.encode()).decode()
    except (ValueError, InvalidTag) as exc:
        raise Rejected("request_jwe can't be decrypted: is it encrypted to eshramPublicKey from the setup?") from exc
    try:
        signed_header, payload, signature = jws.split(".")
        algorithm = json.loads(_unb64(signed_header)).get("alg")
        claims = json.loads(_unb64(payload))
    except ValueError as exc:
        raise Rejected("the decrypted token is not a compact JWS") from exc
    if algorithm != "RS256":
        raise Rejected(f"JWS alg is {algorithm}, expected RS256")
    try:
        sender_public_key.verify(_unb64(signature), f"{signed_header}.{payload}".encode(), padding.PKCS1v15(), hashes.SHA256())
    except InvalidSignature as exc:
        raise Rejected("the signature doesn't match the aggregator's public key") from exc
    return claims


def _check_request(client_id, state, request_jwe):
    if not state or len(state) > 256 or not state.isprintable():
        raise Rejected("state must be 1 to 256 printable characters")
    if not request_jwe or len(request_jwe) >= 16 * 1024:
        raise Rejected("request_jwe must be present and under 16 KB")
    settings = _load_settings()
    claims = open_token(request_jwe, _load_key("eshram"), ESHRAM_KEY_ID, _load_key("aggregator").public_key())
    now = time.time()
    issued_at, expires_at = claims.get("iat"), claims.get("exp")
    nonce = claims.get("nonce")
    if client_id != AGGREGATOR_ID or claims.get("iss") != client_id:
        raise Rejected(f"client_id and iss must both be {AGGREGATOR_ID}; got {client_id} and {claims.get('iss')}")
    if claims.get("aud") != IDENTITY:
        raise Rejected(f"aud must be {IDENTITY}; got {claims.get('aud')}")
    if not claims.get("sub") or len(claims["sub"]) > 128:
        raise Rejected("sub must be 1 to 128 characters")
    if not isinstance(issued_at, int) or not isinstance(expires_at, int):
        raise Rejected("iat and exp must be numbers")
    if issued_at > now or expires_at <= now or expires_at - issued_at > 300:
        raise Rejected("iat must not be in the future, exp must be, and they must be at most 300 seconds apart")
    if claims.get("redirect_uri") != settings["redirectUri"]:
        raise Rejected(f"redirect_uri must be exactly the registered {settings['redirectUri']}; got {claims.get('redirect_uri')}")
    if not nonce or len(nonce) > 128:
        raise Rejected("nonce must be 1 to 128 characters")
    with _LOCK:
        if nonce in _USED_NONCES:
            raise Rejected("this nonce was already used: start again from the app")
        _USED_NONCES.add(nonce)
    return claims


# ── Pages ──

def _page(title, body):
    return (
        '<!DOCTYPE html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">'
        f"<title>{html.escape(title)}</title><style>body{{font-family:sans-serif;max-width:32rem;margin:2rem auto;padding:0 1rem}}"
        "td{padding:.25rem 1rem .25rem 0}button{display:block;width:100%;margin:.5rem 0;padding:.75rem;font-size:1rem}"
        "input[type=text]{padding:.5rem;font-size:1rem}</style></head>"
        f"<body><h1>{html.escape(title)}</h1>{body}</body></html>"
    )


def _hidden(fields):
    return "".join(f'<input type="hidden" name="{html.escape(k)}" value="{html.escape(v)}">' for k, v in fields.items())


def _send_page(handler, page, status=200):
    handler._raw(status, "text/html; charset=utf-8", page, {"Cache-Control": "no-store"})


def _onboard(handler, form):
    client_id, state, request_jwe = (form.get(name, "") for name in ("client_id", "state", "request_jwe"))
    claims = _check_request(client_id, state, request_jwe)
    profile = claims.get("worker_profile") or {}
    rows = "".join(f"<tr><td>{html.escape(str(k))}</td><td>{html.escape(str(v))}</td></tr>" for k, v in profile.items())
    buttons = "".join(f'<button name="outcome" value="{name}">{html.escape(text)}</button>' for name, text in _OUTCOMES)
    hidden = _hidden({"state": state, "session": claims["sub"], "nonce": claims["nonce"]})
    uan = f"{uuid.uuid4().int % 10**12:012d}"
    _send_page(handler, _page("Mock eShram", (
        f"<p>The request is valid. Details prefilled by the aggregator:</p><table>{rows or '<tr><td>none</td></tr>'}</table>"
        f'<form method="post" action="/eshram/federated/finish">{hidden}'
        f'<p><label>UAN to issue <input type="text" name="uan" value="{uan}"></label></p>'
        '<p>Send the result by <label><input type="radio" name="method" value="GET" checked> GET</label> '
        '<label><input type="radio" name="method" value="POST"> POST</label></p>'
        f"{buttons}</form>"
    )))


def _result_claims(outcome, session, nonce, uan):
    now = int(time.time())
    issued_at = now - 3600 if outcome == "expired" else now
    claims = {
        "iss": IDENTITY,
        "aud": [AGGREGATOR_ID],
        "sub": str(uuid.uuid4()) if outcome == "wrong_session" else session,
        "nonce": nonce,
        "jti": str(uuid.uuid4()),
        "iat": issued_at,
        "exp": issued_at + 300,
        "timestamp": issued_at,
    }
    if outcome == "failure":
        return {**claims, "status": "FAILED", "status_code": "MOCK_FAILURE"}
    return {
        **claims,
        "status": "SUCCESS",
        "status_code": "EKYC_200_UAN_ISSUED",
        "uan_status": "NEWLY_GENERATED",
        "uan_number": uan,
        "kyc_verified_name": "Mock Worker",
        "kyc_verified_dob": "1995-06-01",
        "kyc_verified_gender": "M",
    }


def _finish(handler, form):
    outcome = form.get("outcome", "")
    if outcome not in dict(_OUTCOMES):
        raise Rejected(f"unknown outcome {outcome}")
    redirect_uri = _load_settings()["redirectUri"]
    fields = {"state": form.get("state", "")}
    if outcome != "no_result":
        signing_key = _new_key() if outcome == "wrong_key" else _load_key("eshram")
        claims = _result_claims(outcome, form.get("session", ""), form.get("nonce", ""), form.get("uan", ""))
        fields["response_jwe"] = seal(claims, signing_key, ESHRAM_KEY_ID, _load_key("aggregator").public_key(), AGGREGATOR_KEY_ID)
    if form.get("method") == "POST":
        _send_page(handler, _page("Returning to the app", (
            f'<form method="post" action="{html.escape(redirect_uri)}">{_hidden(fields)}<button>Continue</button></form>'
            "<script>document.forms[0].submit();</script>"
        )))
    else:
        parts = urlsplit(redirect_uri)
        handler._raw(303, "text/plain", "", {"Location": urlunsplit(parts._replace(query=urlencode(fields))), "Cache-Control": "no-store"})


def handle(handler, path, body):
    pages = {"/eshram/federated/onboard": _onboard, "/eshram/federated/finish": _finish}
    page = pages.get(path)
    if page is None or handler.command != "POST":
        return _send_page(handler, _page("Mock eShram", "<p>Nothing here. A registration arrives as a form POST to /eshram/federated/onboard.</p>"), 404)
    form = {name: values[0] for name, values in parse_qs(body.decode(), keep_blank_values=True).items()}
    try:
        return page(handler, form)
    except Rejected as exc:
        # The first sentence is what the real site shows. It never says why.
        return _send_page(handler, _page("The registration request could not be verified", f"<p>Reason, shown only by this mock: {html.escape(str(exc))}</p>"), 400)


# ── Setup ──

def _load_settings():
    path = os.path.join(_KEYS_DIR, "settings.json")
    if not os.path.exists(path):
        raise Rejected("The mock is not set up. Call POST /mock/eshram/setup first.")
    with open(path, encoding="utf-8") as settings_file:
        return json.load(settings_file)


def _encrypt(plaintext):
    # Passetto takes the text as Haskell shows it: S"...", with newlines as \n. json.dumps gives the same for ASCII.
    request = urllib.request.Request(
        f"{_PASSETTO_URL}/encrypt",
        data=json.dumps({"value": "S" + json.dumps(plaintext), "keyId": 1}).encode(),
        headers={"Content-Type": "application/json"},
    )
    with urllib.request.urlopen(request, timeout=5) as response:
        return json.load(response)["value"]


def build_config(backend_url, mock_url, app_return_url, encrypt=_encrypt):
    eshram_key, aggregator_key = _load_key("eshram", create=True), _load_key("aggregator", create=True)
    unused = encrypt("unused")
    return {
        "eshram": {
            "url": f"{mock_url}/eshram",
            "subscriptionKey": unused,
            "userEmail": "unused@example.com",
            "password": unused,
            "tokenSecretCode": unused,
            "tokenSaltValue": unused,
            "secretCode": unused,
            "saltValue": unused,
            "registrationConfig": {
                "onboardUrl": f"{mock_url}/eshram/federated/onboard",
                "aggregatorId": AGGREGATOR_ID,
                "aggregatorKeyId": AGGREGATOR_KEY_ID,
                "aggregatorPrivateKey": encrypt(_private_pem(aggregator_key).decode()),
                "eshramPublicKey": _public_pem(eshram_key).decode(),
                "eshramKeyId": ESHRAM_KEY_ID,
                "eshramIdentity": IDENTITY,
                "redirectUri": f"{backend_url}/verify/callback/eshram",
            },
        },
        "launchBaseUrl": backend_url,
        "appReturnUrl": app_return_url,
    }


def _setup(handler, data):
    backend_url = data.get("backendUrl", f"http://localhost:{DRIVER_APP_PORT}").rstrip("/")
    mock_url = data.get("mockUrl", f"http://localhost:{MOCK_SERVER_PORT}").rstrip("/")
    merchant, city = data.get("merchantShortId", "BHARAT_TAXI_PARTNER"), data.get("city")
    config = build_config(backend_url, mock_url, data.get("appReturnUrl", "https://www.bharattaxiapp.com/p?vp=eshram"))

    connection = handler._pg_connect(data.get("db_name", "atlas_dev"))
    try:
        with connection, connection.cursor() as cursor:
            cursor.execute(
                "SELECT id, merchant_id, city FROM atlas_driver_offer_bpp.merchant_operating_city"
                " WHERE merchant_short_id = %s AND (%s::text IS NULL OR city = %s)",
                (merchant, city, city),
            )
            cities = cursor.fetchall()
            for city_id, merchant_id, _ in cities:
                cursor.execute(
                    "DELETE FROM atlas_driver_offer_bpp.merchant_service_config WHERE service_name = %s AND merchant_operating_city_id = %s",
                    (SERVICE_NAME, city_id),
                )
                cursor.execute(
                    "INSERT INTO atlas_driver_offer_bpp.merchant_service_config"
                    " (merchant_id, merchant_operating_city_id, service_name, config_json, created_at, updated_at) VALUES (%s, %s, %s, %s, now(), now())",
                    (merchant_id, city_id, SERVICE_NAME, json.dumps(config)),
                )
    finally:
        connection.close()
    if not cities:
        return handler._json({"error": f"no operating city for merchant {merchant}" + (f" and city {city}" if city else "")}, status=404)

    redirect_uri = config["eshram"]["registrationConfig"]["redirectUri"]
    with open(os.path.join(_KEYS_DIR, "settings.json"), "w", encoding="utf-8") as settings_file:
        json.dump({"redirectUri": redirect_uri}, settings_file)
    return handler._json({
        "ok": True,
        "merchantShortId": merchant,
        "cities": [name for _, _, name in cities],
        "redirectUri": redirect_uri,
        "next": "The driver app caches its config: call POST /flush-redis and restart it.",
    })


def handle_admin(handler, path, body):
    if path != "/mock/eshram/setup" or handler.command != "POST":
        return handler._json({"error": "only POST /mock/eshram/setup"}, status=404)
    try:
        return _setup(handler, json.loads(body) if body else {})
    except Exception as exc:  # shown to the tester: a missing table, passetto down, no cryptography package
        return handler._json({"error": f"{type(exc).__name__}: {exc}"}, status=500)
