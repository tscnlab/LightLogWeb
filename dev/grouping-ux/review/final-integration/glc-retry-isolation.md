# Independent isolation of the package retry failure

Date: 2026-12-01. Read-only reviewer: `/root/m9_vision_review`.

The final R5 package test failure at `test-glc-preview.R:4501` reproduces when the single test “bounded preview workers release for immediate repeated retries” runs by itself. The same unmodified test also fails on a temporary checkout of baseline `a13bce7`. The GLC module, task/runtime files and test are unchanged by Milestone 9. This is an inherited test-fixture mismatch, not a new grouping regression or evidence of slow worker startup.

The diagnostic run preserves the original 2-second startup deadline and 6-second wait. It shows the full-import worker reaches a terminal validation error, “The full import handoff no longer matches its reviewed contract”, and releases its worker slot. `apply_pending` and `apply_active` are false, and the active-worker count is zero. The test only waits for `complete`, so it reports the terminal error as a timeout.

The test prepares its injected `apply_box$value` using the preview transfer review, whose row budget is four. The actual module canonicalizes the full-import review with `glc_full_import_contract_review()` before invoking its worker. The injected worker ignores that payload and returns the precomputed result with a different review fingerprint. The validator correctly rejects it.

A temporary diagnostic test variant changes only the mock-result construction to the canonical full-import review and the full-result fingerprint expectation to the same review. With runtime code and both timing limits unchanged, all 34 assertions pass. This does not alter application code or relax validation. The programmer should make these two test corrections and preserve the original failed package logs.

Commands use the existing project library:

```text
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla isolate-glc-retry.R <source> <label> [diagnostic|fixture-review]
```

Sources were exact R5 `/private/tmp/llw-m9-final-r5-9m8e6olf/source` and a temporary `git archive a13bce7` checkout. Versions: R4.6.1, Shiny1.15.0, mirai2.7.2, promises1.5.0, later1.4.8 and testthat3.3.2. Runs were sequential after the browser timing sample and package suite ended, with authorized local worker sockets. No dependency was changed.

Raw evidence beside this note:

- `r5-isolated-glc-retry.log`: original exact-candidate failure.
- `baseline-isolated-glc-retry.log`: same original failure on the baseline.
- `r5-diagnostic-glc-retry.log`: terminal-state and released-worker diagnosis.
- `r5-canonical-fixture-glc-retry.log`: 34 passing assertions with canonical mock review. Its generic “Isolated unmodified expression” path label refers to the extracted test file; the preceding line explicitly identifies the temporary fixture variant, which is the authoritative interpretation.
- `isolate-glc-retry.R`: the review-only runner. The canonical variant is not treated as an unchanged test pass.

The old Dashboard expectation of `empty` for an uninitialized legacy record is a separate test-contract mismatch. R6 changes it to `legacy`, matching the independently reviewed readiness behavior; no runtime path changes.
