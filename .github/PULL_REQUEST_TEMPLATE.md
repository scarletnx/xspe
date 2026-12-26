<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

## Summary

<!-- Describe what changed and why. -->

## Sector compliance

<!-- Name `AGENTS.md` (or `CLAUDE.md`), `docs/design.md`, `docs/direction.md`, each `README.md` from each touched directory up to the root (or note that touched directories have no `README.md`), how the change obeys their rules, and confirm nothing was written by hand where a declarative form, solver, or generator applies (`docs/design.md`, `docs/landing.md`, `tools/ci/check-by-hand.py`). -->

## Verification

<!--
Paste the exact commands run and their observed results/counts (build, ctest, affected-tests.py, or tools/ci checks).
Example:
- `cmake --build build --target ctil kit` — exit 0
- `ctest --test-dir build -j12 -R '^(...)$' --output-on-failure` — 12/12 passed, 0 failed, 0 timeouts
- `python3 tools/ci/check-by-hand.py` — exit 0
- `python3 tools/ci/check-pr-contract.py --body-file <pr.md>` — exit 0
-->

## Unverified / Skipped

<!-- List any skipped tests or unverified paths (e.g. hardware GPUs/consoles), or write `None.`. -->

## Sign-off checklist

Check every box (`- [x]`) before merge. Enforced by `.github/workflows/pr-contract.yml`.
If an item does not apply, check it and append `— N/A: <concrete reason>` (never bare `N/A`). The `[sectors]` and `[declarative]` items apply to every PR.

- [ ] **[sectors]** Read `AGENTS.md`, `docs/design.md`, `docs/direction.md`, and every touched sector `README.md` (up to the root), and recorded how the change obeys their rules in `## Sector compliance`.
- [ ] **[declarative]** Complies with `docs/design.md` and `docs/landing.md` ("Written by hand"): nothing hand-written where a declarative form, the solver, or a generator applies (`AGENTS.md`), and `tools/ci/check-by-hand.py` passes.

- [ ] **[build]** Affected targets build cleanly with no new warnings.
- [ ] **[tests]** Ran affected tests (`ctest` / `tools/ci` suites) with zero new failures and zero timeouts.
- [ ] **[goldens]** Updated and verified every affected golden file (and restored `XSPE_ACCEPT=OFF`).
- [ ] **[track]** PR uses a `[Phase 3]` / `[Track A..E]` / `[Phase 2]` title prefix and touches only its track's owned paths in `docs/plan.md` (or cites cross-track owner ack in `Summary`).
