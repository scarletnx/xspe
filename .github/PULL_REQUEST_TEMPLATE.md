<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

## Summary

<!-- Describe what changed and why. -->
<!--
Keep one of these lines. The plan is the pinned issue #6078, its tasks are the sub-issues of the tracks.
Plan: closes #N
Plan: part of #N
Feature: #N, extends FORM
Small: REASON
-->

## Verification

<!--
Keep one of these lines: what compiled the kit and the build's own tools (ctil, xcc) for the results below. xcc is the
default of both (#6851); another compiler takes its version and why it was needed. `none` is for a change that builds nothing.
Compiler: xcc
Compiler: clang 23.1.6 (WHY)
Compiler: xcc kit, clang 23.1.6 tools (WHY)
Compiler: none (WHY)
-->

<!--
Paste the exact commands run and their observed results/counts (build, ctest, affected-tests.py, or tools/ci checks).
If this PR adds or changes a search, proof, or AST/IR walk, state its cold run time before and after with an empty search cache.
Example:
- `cmake --build build --target ctil kit` — exit 0
- `ctest --test-dir build -j12 -R '^(...)$' --output-on-failure` — 12/12 passed, 0 failed, 0 timeouts
-->

## Unverified / Skipped

<!-- List any skipped tests or unverified paths (e.g. missing optional tools, hardware GPUs/consoles), or write `None.`. -->

## Sign-off checklist

Check every box (`- [x]`) before merge. Enforced by `.github/workflows/pr-contract.yml`.
If an item does not apply, check it and append `— N/A: <concrete reason>` (never bare `N/A`).

- [ ] **[build]** Affected targets build cleanly with no new warnings, and no broken target stops unrelated tests.
- [ ] **[tests]** Ran affected tests (`ctest` / `tools/ci` suites, using CI `tests.yml` at the commit and merge base for non-GPU tests and local hardware only for what CI cannot run) with zero new failures, zero timeouts, no test over 5 min cold, explicit skipped status for missing tools (never silent pass), and cold before/after times reported for any added or changed search, proof, or walk.
- [ ] **[goldens]** Updated and verified every golden file moved by this PR with reasons (and restored `XSPE_ACCEPT=OFF`), leaving `main` green.
