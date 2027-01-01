---
name: kv-findall
description: Write or review findAll queries so they go through KV and use keys correctly. Mandatory for any new or changed findAll*, in spec/Storage YAML or in Storage/Queries Extra files.
---

# findAll through KV

## Rule
Use a KV function. `findAllWithDb` and `findAllWithOptionsDb` skip Redis, so they miss writes the drainer has not yet applied. Do not add new uses. If a query truly cannot be served by KV, stop and ask the user, giving the reason. Existing uses are not changed unless asked.

## Choose the function

| Function | Behaviour | Use when |
|---|---|---|
| `findAllWithKV` | Reads Redis and always queries the DB, then merges | The result must be complete |
| `findAllWithOptionsKV` | Same, with sort, limit and offset | Lists and pagination |
| `findAllWithKVAndConditionalDB` | Queries the DB only if Redis returns nothing | All matching rows are sure to be in Redis together; otherwise a partial result is returned as complete |

## Keys
Redis can only look up rows by a primary or secondary key.

- The `where` clause must contain an equality or `In` filter on a primary or secondary key. Without one, Redis finds nothing and recently written rows come back stale or missing.
- Add the key under `constraints` in the Storage YAML. Quote it when the query is hand-written: `"!SecondaryKey"`.
- `merchantId`, `merchantOperatingCityId` and `status` cannot be secondary keys.
- A new key does not index rows already in Redis.
- With `Se.Or`, every branch needs its own key.

## Size
- Give a limit on anything that can grow, such as rides or bookings per person.
- An `In` list costs a Redis lookup per id: batch long lists.
- Do not fetch all rows to filter, count or take the first in Haskell. Use a narrower `where`, or `findOneWithKV`.
- Never call a `findAll` inside a loop.

## Check
Read the generated `enableKVPG` line in `src-read-only/Storage/Beam/<Table>.hs` to confirm the key is there. Report, for each query: the function, the key it uses, and the expected row count.
