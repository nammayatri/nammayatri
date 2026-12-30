# Mock Servers

Unified mock server for NammaYatri merchant service providers.

## Architecture

| Server | Port | Language | Providers |
|--------|------|----------|-----------|
| mock-google | 8019 | Haskell | Maps, Places, Directions, Roads |
| mock-fcm | 4545 | Haskell | Firebase Cloud Messaging |
| mock-sms | 4343 | Haskell | GupShup, Exotel, Karix, MyValueFirst, Pingbix, Twilio |
| mock-idfy | 6235 | Haskell | Document verification (Idfy, HyperVerge) |
| mock-registry | 8020 | Haskell | Beckn registry |
| **mock-server** | **8080** | **Python** | **Everything else** (Juspay, PayTM, Acko, SOS, WhatsApp, etc.) |

## Usage

```bash
# Started automatically by , run-mobility-stack-dev
# Or manually:
python dev/mock-servers/server.py --port 8080
```

## Endpoints (mock-server :8080)

| Path | Service |
|------|---------|
| `/juspay/*` | Juspay Payment/Payout |
| `/paytm/*` | PayTM EDC/Notifications |
| `/acko/*` | Acko Insurance |
| `/erss/*`, `/sos/*` | SOS/ERSS/Trinity |
| `/kapture/*` | Kapture Ticketing |
| `/mmi/*` | MapMyIndia/Mappls |
| `/nextbillion/*` | NextBillion |
| `/gridline/*` | Gridline (Aadhaar) |
| `/nandi/*`, `/gtfs/*` | OTP Transit |
| `/hyperverge/*` | HyperVerge verification |
| `/gullak/*` | Gullak tokenization |
| `/openai/*` | Azure OpenAI LLM |
| `/health` | Health check |
| `/eshram/*` | eShram UAN registration site; set up with `POST /mock/eshram/setup` (see below) |
| `POST /mock/s3/put-text` | Write a text object into `Backend/s3/local/test-bucket/<key>` for the local mock bucket |
| `X-Amz-Target: TrentService.*` | AWS KMS; control via `/mock/kms/{state,reset,config,alias,open-archive}` (dev-only keys in `kms/`) |

## eShram (UAN registration)

Tests `POST /ui/driver/eshram/initiate` to the saved UAN, without eShram.

1. Start the stack (`, run-mobility-stack-dev`), then write the config and the test keys:

   ```bash
   curl -X POST http://localhost:8080/mock/eshram/setup
   ```

   It sets every city of `BHARAT_TAXI_PARTNER`. To change that, send any of `merchantShortId`, `city`, `backendUrl`,
   `mockUrl`, `appReturnUrl` as JSON. For a phone on the same network, `backendUrl` and `mockUrl` must use this machine's IP.
2. The driver app caches its config: `curl -X POST http://localhost:8080/flush-redis`, then restart the driver app.
3. Give consent (`POST /ui/driver/govtScheme/consent`), call initiate, and open `launchUrl` in a browser. The mock checks
   the request, shows what was prefilled, and offers a button for each result: success, failure, wrong signature,
   wrong session, expired, or none.

The keys are in `eshram-keys/` (not in git) and are for this mock only. The mock follows our reading of eShram's guide,
so passing here doesn't prove that eShram accepts the request.
