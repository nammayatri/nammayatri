#!/usr/bin/env python3
"""
Turn beckn-gateway, mock-registry and shared-kernel into *project* packages of
the Namma Yatri stack project, and point stack at the package store that answers.

    ./prepare-stack-yaml.py <source-root>

Prints the commit stack.yaml pinned for each repository to clone, as
`<name> <url> <sha>`, so the caller clones exactly those revisions into
<source-root>/<name>.

WHY THIS IS NEEDED
------------------
Backend/stack.yaml lists the two repositories under `extra-deps:`:

    - git: https://github.com/nammayatri/beckn-gateway.git
      commit: 7094d2af...
      subdirs: [app/gateway, app/mock-registry]
    - git: https://github.com/nammayatri/shared-kernel.git
      commit: 28bae0f3...
      subdirs: [lib/mobility-core]

beckn-gateway: stack builds *dependency* packages library-only. It builds
executables only for project packages, the ones under `packages:`. So as an
extra-dep we would get libbeckn-gateway and no `beckn-gateway-exe`, the one
thing we need: without the gateway the rider side (BAP) cannot reach the driver
side (BPP), a search comes back with a route and no price, and the driver never
sees the request.

shared-kernel: stack fetches a dependency by itself, out of reach of our
patches. As a project package it is a folder like the rest, and closed_engine.py
can edit it. It holds the function every HTTP call of the engine goes through,
the notifications and the log lines.

Both at the commit already pinned, so nothing else changes. beckn-gateway's own
stack.yaml pins shared-kernel at 296681fc; here it compiles against 28bae0f3,
the combination nammayatri's own stack.yaml declares, and one dependency build
for all four executables.

THE PACKAGE STORE
-----------------
stack 2.3.3 takes every package source from casa.fpcomplete.com, a name that no
longer exists (seen 2026-12-30). The same store answers at casa.stackage.org.
Checked on 2026-12-31 against this very stack.yaml.lock: the 39 Hackage packages
and their 1565 files are there, and the 2488 packages of lts-16.31.
"""

import re
import sys
from pathlib import Path

# name of the clone -> (url, subdirs). The clone is a sibling of Backend/.
REPOS = {
    "beckn-gateway": ("https://github.com/nammayatri/beckn-gateway.git",
                      ["app/gateway", "app/mock-registry"]),
    "shared-kernel": ("https://github.com/nammayatri/shared-kernel.git",
                      ["lib/mobility-core"]),
}
CASA = "casa-repo-prefix: https://casa.stackage.org"


def main() -> int:
    if len(sys.argv) != 2:
        print(__doc__.strip(), file=sys.stderr)
        return 2

    root = Path(sys.argv[1]).resolve()
    path = root / "Backend" / "stack.yaml"
    if not path.is_file():
        fail(f"{path} not found — is the source ref the pinned 2023 baseline?")
    lines = path.read_text(encoding="utf-8").splitlines()

    if CASA in lines:
        for name, (url, _) in REPOS.items():
            print(f"{name} {url} {commit_of_clone(root, name)}")
        print("stack.yaml already prepared", file=sys.stderr)
        return 0

    commits, entries = {}, []
    for name, (url, subdirs) in REPOS.items():
        lines, commits[name] = take_out(lines, url, subdirs)
        entries += [f"  - ../{name}/{s}" for s in subdirs]

    # `packages:` is a flat list; append after its last entry rather than
    # anywhere inside, so we cannot land in the middle of extra-deps.
    if lines.count("packages:") != 1:
        fail("no single `packages:` key in Backend/stack.yaml.")
    start = end = lines.index("packages:") + 1
    while end < len(lines) and lines[end].startswith("  - "):
        end += 1
    if end == start:
        fail("`packages:` in Backend/stack.yaml has no entries — refusing to "
             "guess where to insert.")
    if any(re.match(r"casa", line) for line in lines):
        fail("Backend/stack.yaml already sets a casa address; re-check by hand.")
    lines = lines[:end] + entries + lines[end:] + [
        "", "# Mova: see prepare-stack-yaml.py", CASA]

    path.write_text("\n".join(lines) + "\n", encoding="utf-8")

    for name, (url, _) in REPOS.items():
        print(f"{name} {url} {commits[name]}")
        print(f"{name}: extra-dep -> project package at {commits[name][:7]}",
              file=sys.stderr)
    return 0


def take_out(lines, url, subdirs):
    """The extra-deps entry of `url`: (the other lines, the commit it pinned)."""
    first = f"  - git: {url}"
    if lines.count(first) != 1:
        fail(f"{lines.count(first)} extra-deps entries for {url}, expected 1. "
             "Upstream changed Backend/stack.yaml; re-check by hand.")
    start = lines.index(first)
    end = start + 1
    while end < len(lines) and lines[end].startswith("    "):
        end += 1
    block = lines[start:end]
    m = re.search(r"^    commit:\s*([0-9a-f]{40})\s*$", "\n".join(block), re.M)
    if not m:
        fail("no 40-character commit in:\n" + "\n".join(block))
    listed = [line.strip()[2:] for line in block if line.startswith("      - ")]
    if listed != subdirs:
        fail(f"expected the subdirs {subdirs}, found {listed}")
    return lines[:start] + lines[end:], m.group(1)


def commit_of_clone(root: Path, name: str) -> str:
    """On a second run the commit is no longer in stack.yaml; take it from the
    clone we made the first time."""
    head = root / name / ".git" / "HEAD"
    if head.is_file():
        v = head.read_text(encoding="utf-8").strip()
        if re.fullmatch(r"[0-9a-f]{40}", v):
            return v
    fail(f"stack.yaml is already prepared but ./{name} is not a clone at a "
         "known commit — clean the source tree and start over.")


def fail(msg: str):
    print(f"\nFAILED: {msg}", file=sys.stderr)
    sys.exit(1)


if __name__ == "__main__":
    sys.exit(main())
