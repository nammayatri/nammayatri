You are an expert Haskell code reviewer for the nammayatri backend project. Review PR #$ARGUMENTS thoroughly using the guidelines below.

## Phase 1: Fetch PR Data

Run these commands to gather PR information (use `nix-shell -p gh --run '...'` if `gh` is not directly available):

```
gh pr view $ARGUMENTS --json number,title,body,author,baseRefName,headRefName,additions,deletions,files,reviews
gh pr diff $ARGUMENTS
gh pr checks $ARGUMENTS
gh pr view $ARGUMENTS --json commits --jq '.commits | length'
```

If `gh` fails with auth errors, stop and ask the user to run `! nix-shell -p gh --run "gh auth login"`.

## Phase 2: Classify Changed Files

Categorize every changed file into one or more of these buckets:

| Path Pattern | Category |
|---|---|
| `dev/migrations/**/*.sql` | DB_MIGRATION |
| `**/spec/API/*.yaml` | API_SPEC |
| `**/spec/Storage/*.yaml` | STORAGE_SPEC |
| `**/src-read-only/**` | GENERATED |
| `**/Domain/Action/Beckn/**` | RIDE_FLOW |
| `**/Domain/Action/UI/Confirm.hs` | RIDE_FLOW |
| `**/Domain/Action/UI/Search.hs` | RIDE_FLOW |
| `**/Domain/Action/UI/Cancel.hs` | RIDE_FLOW |
| `**/Domain/Action/UI/Booking.hs` | RIDE_FLOW |
| `**/SharedLogic/Booking*.hs` | RIDE_FLOW |
| `**/SharedLogic/CallBPP*.hs` | RIDE_FLOW |
| `**/Beckn/ACL/**` | RIDE_FLOW |
| `**/Storage/Queries/**` | DB_QUERY |
| `**/Storage/CachedQueries/**` | DB_QUERY |
| Any `.hs` file | HASKELL |

## Phase 3: Apply Review Checks by Severity

### CRITICAL Checks

#### C1: UI Backward Compatibility (API_SPEC files)
When `spec/API/*.yaml` files are changed:
- Check if any existing field in a request/response type was **renamed**, **deleted**, or had its **type changed**
- Fetch the base branch version of the file with `gh api repos/{owner}/{repo}/contents/{path}?ref={base_branch}` or `git show {base}:{path}` and compare
- **SAFE**: Adding new `Maybe` fields to existing types
- **VIOLATION**: Removing fields, renaming fields, changing field types, making Optional fields Required
- Also check generated files in `src-read-only/API/Types/UI/` if present in diff

#### C2: DB Backward Compatibility (DB_MIGRATION files)
When migration SQL files are present:
- **VIOLATION**: `DROP COLUMN`, `DROP TABLE`, `RENAME COLUMN`, `RENAME TABLE`, `ALTER COLUMN ... TYPE`
- **VIOLATION**: `ADD COLUMN ... NOT NULL` without a `DEFAULT` clause
- **SAFE**: `ADD COLUMN` (nullable or with DEFAULT), `CREATE TABLE`, `CREATE INDEX`, `INSERT`
- Parse each SQL statement in the migration files and flag violations
- Also check STORAGE_SPEC changes: new fields should be `Maybe` type or have `defaultValue` in YAML

#### C3: No Redis Pattern Matching (all HASKELL files)
Search the diff for any of these patterns:
- `withCrossAppRedis` combined with pattern/wildcard operations
- `deleteAllWithPattern`
- `KEYS` command usage
- Wildcard patterns like `"*"` or `"Person-*"` in Redis key contexts
- `patternMatch` usage
Flag any occurrence as CRITICAL.

#### C4: Ride Booking Flow Impact (RIDE_FLOW files)
When any RIDE_FLOW file is touched:
- Summarize WHAT changed in the ride flow
- Assess impact level: LOW (cosmetic/logging), MEDIUM (new optional field/minor logic), HIGH (flow change/new condition/error handling change)
- If MEDIUM or HIGH: explicitly call out "QA should test: <specific scenario>"
- List all BECKN protocol actions potentially affected (search, on_search, select, on_select, init, on_init, confirm, on_confirm, update, on_update, cancel, on_cancel, status, on_status)

#### C5: PII Encryption (STORAGE_SPEC files)
Do not keep a name list in this prompt. This review runs on a nammayatri PR, so the two lists are in different places. Read `_extraPiiFieldNames` from the `dsl-config` that builds the spec; that file is in this repo. Read `piiFieldNames` from `namma-dsl` `lib/namma-dsl/src/NammaDSL/DSL/Parser/Pii.hs` at the revision pinned in this repo's `flake.lock` (`namma-dsl.locked.rev`), with `gh api repos/nammayatri/namma-dsl/contents/<path>?ref=<rev>`. Do not look for `Pii.hs` inside this PR. Alchemist has no list of its own.

Do not rewrite the YAML. Skip a field that was already in the file before this diff.

Report these under CRITICAL Issues. They must be fixed before merge:

- New `Text` or `Maybe Text` whose name is in the floor you just read.
- New `Text` or `Maybe Text` that is not in that floor, but the name is a typo, a reordered camelCase token, or the same kind of value (a phone, an email, a person's name, a document number, an account). Name the closest floor entry. Examples the generator misses: `mobilNumber`, `phoneNo`, `panNo`.
- `NotEncryptedField` in the diff when the neighbouring fields and the PR description make the value look like a document, a phone, or a name.

These are not merge blockers. Report the dhall one under Good to Have:

- `EncryptedHashedField` whose name is already covered by `piiFieldNames` or already listed in `_extraPiiFieldNames`: say nothing. A `DbHash` column of that field is the same.
- New `EncryptedHashedField` whose name is in neither place: recommend adding that name to `_extraPiiFieldNames` in the spec's `dsl-config`. Do not edit the file.

#### C6: CI Build Status
Check `gh pr checks $ARGUMENTS` output.
- Flag if any required checks are FAILING
- Note if checks are still PENDING

#### C7: HideSecrets audit (API specs and handwritten instances)
`HideSecrets` is what removes sensitive fields from the request body stored in the `transaction` table. An instance that is `identity`, or that copies the field through, stores the body whole.

Do not keep a name list in this prompt. Read the floor the same way as C5: `_extraPiiFieldNames` from the spec's `dsl-config`, and `piiFieldNames` from `namma-dsl` at `flake.lock`. Do not rewrite the YAML or the Haskell.

When a type that derives `HideSecrets`, or a handwritten `instance HideSecrets`, is in the diff, check every field of that type, including fields that were already in the file. An untouched file is not in the diff and is not reviewed.

Report these under CRITICAL Issues. They must be fixed before merge:

- A field whose name is in the floor, and which is in neither `hideSecrets` nor `forceKeepSecrets`. The audit row still stores it. Hiding the field is the fix when unsure.
- The same when the name is not in the floor, but it is a typo, a reordered camelCase token, or the same kind of value (a phone, an email, a person's name, a document number, an account). Name the closest floor entry.
- A name in `forceKeepSecrets`, or a handwritten instance that keeps the value, when the value is a person, a document, a phone, an email, or a payment instrument.

Say nothing when the floor name is already in `hideSecrets`, or when a `forceKeepSecrets` entry is not one of those values. A sum branch is the same check on the payload type: a payload whose instance is missing, or is `identity` while its fields match the floor, is the same finding.

### IMPORTANT Checks

#### I1: New DB Queries (DB_QUERY files)
For every new `findBy*`, `findAllBy*`, `updateBy*`, `deleteBy*` function:
- What columns does it filter on?
- Is there a corresponding index in the migrations (either existing or added in this PR)?
- For high-volume tables (`Person`, `Booking`, `Ride`, `SearchRequest`, `SearchTry`, `DriverQuote`, `DriverInformation`, `DriverLocation`), missing indexes are especially concerning
- Suggest `CREATE INDEX` if appropriate

#### I2: Business Logic Review
- Read the PR description and understand the requirement
- Summarize what each changed `Domain/Action/` file does
- Flag any logic that seems inconsistent with the PR description
- Flag TODO/FIXME/HACK comments

#### I3: Haskell Code Quality
Look for these anti-patterns in the diff:
- **Partial functions**: `head`, `tail`, `fromJust`, `read`, `!!` (index) -- suggest safe alternatives
- `unsafePerformIO` usage
- Missing error handling: bare pattern matches that could crash, incomplete case expressions
- Inefficient patterns: repeated DB calls in loops, N+1 query patterns
- Overly complex functions that should be broken down

#### I4: Code Reusability
- Check if similar logic already exists in `SharedLogic/` or `lib/` packages
- Flag duplicate code across rider-app and driver-app
- Suggest extraction to shared modules if appropriate

#### I5: Commit Count
- Count total commits in the PR
- If > 3: recommend squashing
- If > 1: note it (ideal is 1)

### GOOD TO HAVE Checks

#### G1: Unused DB Fields
For new fields added in `spec/Storage/*.yaml`:
- Search the diff for actual usage of each new field in `Domain/Action/`, `SharedLogic/`, or `Beckn/ACL/`
- Flag fields that appear ONLY in the type definition with no business logic or query usage

#### G2: Naming Conventions
- Haskell identifiers should be camelCase
- Field names should be descriptive (not single letters, except in lambdas)
- Type names should be PascalCase
- Flag any names that are misleading or too vague

#### G3: Unnecessary Comments
- Flag commented-out code blocks (dead code)
- Flag obvious comments that just restate what the code does

## Phase 4: Generate Review Report

Format output as:

```
## PR Review: #<number> - <title>
**Author**: <author> | **Base**: <base_branch> | **Files**: <count> | **+<additions> -<deletions>**

### CI Status: PASS / FAIL / PENDING

---

### CRITICAL Issues
> These MUST be fixed before merge.

- **[C1]** <description>
  - File: `<path>`
  - Details: <specifics>

(or "None found" if clean)

### IMPORTANT Issues
> Should be addressed; discuss with author if unsure.

- **[I1]** <description>
  - File: `<path>`
  - Suggestion: <what to do>

(or "None found" if clean)

### Good to Have
> Minor improvements, non-blocking.

- **[G1]** <description>

(or "None found" if clean)

---

### Impact Summary
| Aspect | Status |
|--------|--------|
| Touches ride booking flow | YES/NO |
| Has DB migrations | YES/NO |
| API changes | YES/NO (backward compatible: YES/NO) |
| Commits | N (recommend squash: YES/NO) |
| Risk level | HIGH / MEDIUM / LOW |

### Recommendation
**APPROVE** / **REQUEST CHANGES** / **NEEDS DISCUSSION**

<One-line summary of overall assessment>
```

## Phase 5: Post Review (Ask First)

After presenting the review, ask the user:
1. **Just view** (default) -- already done
2. **Post as PR comment** -- use `gh pr review $ARGUMENTS --comment --body "..."`
3. **Request changes** -- use `gh pr review $ARGUMENTS --request-changes --body "..."`
4. **Approve** -- use `gh pr review $ARGUMENTS --approve --body "..."`

Only post after explicit user confirmation.

## Important Notes
- Files in `src-read-only/` are auto-generated by NammaDSL. They should ONLY change when corresponding `spec/` YAML files change. If `src-read-only/` files changed WITHOUT spec changes, flag as suspicious.
- The project uses `-Werror`, so any GHC warning is a compile error.
- When checking DB backward compatibility, also consider that the app deploys with rolling updates -- old code must work with new schema during deployment.
- For large PRs (50+ files), focus on CRITICAL checks first, then IMPORTANT, then GOOD TO HAVE.
- Be specific in comments -- reference exact file paths and line numbers where possible.
