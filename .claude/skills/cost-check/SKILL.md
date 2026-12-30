---
name: cost-check
description: Analyze a change for unnecessary or expensive S3, Redis, DB, external API and logging cost. Mandatory when a change adds or changes any of those calls.
---

# Cost check

Review the diff and every caller of the changed functions. A cheap call on a rare path can be expensive on a polled one, so first state how often the path runs: per request, per driver location or poll, per search, per ride, scheduled, or manual.

## S3
Search: `S3.get`, `S3.put`, `S3.putRaw`, `generateUploadUrl`, `generateDownloadUrl`.

- A `get` of the same object on every request: cache it, or return a presigned URL so the client downloads it directly.
- S3 calls inside `mapM` / `forM` over a list.
- A `put` that rewrites unchanged content, or writes the same file twice.
- A `get` whose result is unused on some branches: move it into the branch that needs it.
- Large base64 payloads passed through the app or written to logs.

## Redis
- Keys with no expiry, or hashes and sets that grow without bound.
- Large values rewritten on every request.
- One call per item where a single bulk read would do.
- `KEYS` or scans on a request path.

## DB and KV
- A query inside a loop (N+1): fetch once by a list of ids.
- The same row read twice in one request: pass it down.
- `findAll*` without a limit on a table that grows. Load `kv-findall` too.

## External APIs
Maps, SMS, WhatsApp, verification and payment calls are billed per call. Check for calls in loops, retries without a cap, missing caching, and calls made before the validation that could reject the request.

## Logs and metrics
- `logInfo` of full payloads or lists on a hot path.
- Metric labels with unbounded values such as ids or phone numbers.

## Report
For every finding give: `file:line`, how often it runs, calls per run before and after, and a fix. Do not invent a money figure; give one only from measured volume and a known price. If nothing is found, say which call types you checked.
