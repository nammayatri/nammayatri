---
name: debug-issue
description: Investigate a reported bug or unexpected behaviour before changing code.
---

# Debug an issue

1. Restate the symptom: who, which city, since when, what was expected.
2. Read the code path end to end before guessing. See `docs/backend/14-testing-and-debugging.md`.
3. Consider stale cache, a second cloud's Redis, and writes the drainer has not applied yet.
4. Separate what the code or data shows from what you infer. Name the evidence for the cause.
5. Do not change production data, config or infrastructure. Give the command or query for the engineer to run.
6. Fix only after the plan is approved. Add a test when the logic is pure.
