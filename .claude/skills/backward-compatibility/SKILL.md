---
name: backward-compatibility
description: Check whether a change to an existing DB table or stored type is backward compatible. Mandatory for edits to migrations, spec/Storage YAML, Beam types, and enums or JSON types saved in a column or in Redis.
---

# Backward compatibility check

Old and new pods run side by side during a rollout, on more than one cloud, and a release can be rolled back. Rows written by either version, in Postgres, in KV Redis and in the drainer stream, must stay readable and writable by both.

## 1. Find what changed

Run `git diff` against the merge base with `main` for `spec/Storage/`, `Backend/dev/ddl-migrations/`, `Backend/dev/migrations-read-only/`, `Backend/dev/feature-migrations/`, `Backend/dev/migrations-after-release/`, `src/**/Domain/Types/` and `src/**/Storage/Beam/`. Read the generated SQL and Beam diff, not only the YAML.

Where SQL goes:
- `Backend/dev/migrations-read-only/`: generated, never edited by hand.
- `Backend/dev/ddl-migrations/<service>/`: hand-written schema changes only, no INSERT, UPDATE or DELETE, with an unused 4-digit number.
- `Backend/dev/feature-migrations/`: config and feature toggle data.
- `Backend/dev/migrations-after-release/`: runs after the other folders at local startup.

## 2. Judge each change

| Change | Verdict | Safe way |
|---|---|---|
| New nullable column, `Maybe` in Haskell | Safe | |
| New non-`Maybe` field, even with a DB default | Breaks: old KV rows and cached values lack it | Make it `Maybe` and default it in `fromTType` |
| `NOT NULL` column without a default | Breaks: old pods' inserts fail | Add nullable first |
| Drop or rename a column or table | Breaks old pods and pending drainer writes | Add the new one, write both, backfill, drop in a later release |
| Change a column type | Breaks unless both versions read both forms | New column, same steps as a rename |
| New enum constructor | Breaks old pods that read it | Ship the reader first, write the value in a later release |
| Remove or rename an enum constructor or JSON field | Breaks on existing rows | Keep decoding the old value |
| New unique constraint or index on existing data | Breaks if duplicates exist or old pods write them | Check the data first |
| Change primary or secondary keys | Rows already in Redis are not indexed under the new key | State how long the DB fallback must cover it |

## 3. Also check

- Index creation on a large table uses `CONCURRENTLY`.
- A backfill is batched and is not inside a DDL migration.
- Both apps, the drainer, the allocator and the dashboards that read the table still decode it.
- A rollback after new rows are written still works.

## 4. Report

For every change give: `file:line`, verdict (`safe`, `breaking`, `needs two releases`), what fails and when, and the rollout order. If something depends on production data you have not seen, say it is unverified. Do not apply a breaking change without telling the user first.
