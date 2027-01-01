---
name: finish-check
description: Checklist before saying a change is done. Mandatory at the end of every task that changed files.
---

# Finish check

1. `git diff`: every changed line belongs to the approved plan. Nothing in `src-read-only/` was edited by hand.
2. YAML changed: the generator ran (`yaml-codegen`).
3. Haskell changed: `cabal build all` passed. The project uses `-Werror`. The pre-push hook does not build for you.
4. A `.hs` file was added or removed: `, hpack` ran.
5. Run the tests that cover the change, if any.
6. Every skill that applied was loaded and followed.
7. Do not commit or push unless asked.

Report:
- What changed and its effect
- Files changed
- What was checked, with the result
- What was NOT checked
- What to review before release
