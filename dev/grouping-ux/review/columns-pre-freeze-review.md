# Independent source review: Prepare column operations and cache

Date: 2026-12-01. This records the bounded source/R review that preceded the combined R7 freeze. The owner explicitly brought the three measurement operations into the current Slice 6 checkpoint. No implementation was edited by the reviewer, and no mutable browser build was accepted.

The review covered `preparation-columns.R`, its UI adapter, prefix variable catalogs and metadata identities, plus the worker/session comparison cache in `preparation.R`, `preparation-values.R` and `m_prepare.R`. It reused the existing local R library and synthetic column fixture. The programmer made the fixes below; the reviewer reran the original counterexamples and nearby cases.

| Finding | Confirmed behavior before correction | Source/R disposition |
|---|---|---|
| M9-S6-UX-R09 | Adding metadata to zero rows failed in the public join, instead of retaining a typed empty column. | Closed. Empty and wholly unmatched inputs retain typed NA values and the original row count. |
| M9-S6-UX-R10 | A permitted output named `.identity` collided with an internal join key. | Closed. The internal key is generated independently of the output name. |
| M9-S6-UX-R11 | After a semantic Set replaced legacy raw grouping, its old grouping column remained protected from deletion. | Closed. Raw grouping protection applies only until an explicit semantic definition replaces it. |
| M9-S6-UX-R12 | Two nested metadata leaves sharing an outer source and reused recording IDs could each attach a different value without an inner-source discriminator. | Closed. Both unresolved candidates are marked ambiguous and blocked. Explicitly missing row-source identities remain unmatched. |
| M9-S6-UX-R13 | Metadata search used only the compact label and its first two examples, although full search text had been prepared. | Source/R closed. A structured native server-side Selectize catalog carries the full search text separately from its label. Frozen browser typing remains a required check. |
| M9-S6-UX-R14 | Generated names containing spaces lost their type information because the sample data frame repaired the name. The actual numeric output then failed as a later Calibrate input. | Closed. Exact names are retained; the spaced output has a numeric catalog and the following Calibrate step succeeds. A spaced photoperiod prefix also retains its state schema. |

The source-qualified coordinate adapter uses a disposable timestamp-only input to the public photoperiod helper, avoiding damage to an existing `date.for.photoperiod` column. A zero-row photoperiod input retains typed outputs. A missing or unresolved location requires explicit fallback; it cannot select the first competing source.

The comparison cache passed independent equality checks. Participant changes reused a view equal to fresh computation. Changing focus, Only-step comparison, recipe or metadata invalidated the cache and still produced the same view as a fresh computation. The cache remains session-owned and bounded, and the controller clears it on invalidation and dataset change. Final performance and visible settlement are assessed against the frozen candidate, not these mutable runs.

## Evidence

The scripts and raw outputs are preserved in `columns-pre-freeze-evidence/`. Each run records the relevant source hashes. The `adjacent.R` harness was corrected once to include the required Calibrate `reference` argument; that first harness error is preserved and is not an app finding. The search harness was corrected to respect the existing lowercase search normalization. Its initial case-sensitive assertion is likewise not an app failure.

Command pattern:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla /private/tmp/llw-m9-s6-columns-review/adjacent.R
```

Runtime: R 4.6.1, Shiny 1.15.0, dplyr 1.2.1, lubridate 1.9.5, LightLogR 0.10.3, jsonlite 2.0.0 and glcdp 1.1.0. Probe inputs came from `dev/grouping-ux/column-fixtures.R`; modified fixtures and outputs existed only in R memory or temporary review files. No source data or metadata were repaired by the reviewer.

No unresolved source blocker remains from this bounded pre-freeze pass. This is not a browser or Slice 6 acceptance decision. The exact combined build, new controls, search, Save/Apply boundaries, two-row group strip, and populated participant/day switching still require the frozen review.
