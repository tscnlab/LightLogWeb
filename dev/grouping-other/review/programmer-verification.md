# Milestone 9 Slice 5 verification

2026-11-26. Candidate `m9-s5-r4-e2a7d9cf8822`, port 7512. Slice 5 passed independent
review and is ready for owner review; owner acceptance is pending. Slice 6,
production integration and post-M9 measurement operations have not started.

## Calculation and reactive checks

All analytical work and numerical verification used R. Python only copied
files, recorded evidence and checked source hashes. R 4.6.1; LightLogR 0.10.3;
dplyr 1.2.1; lubridate 1.9.5; shiny 1.14.0; bslib 0.11.0; sortable 0.6.0;
testthat 3.3.2; jsonlite 2.0.0. The offline IZTECH input and its SHA256 are
recorded in the verification logs. All other edge fixtures are declared
synthetic data in `dev/grouping-other/fixtures.R`.

The earlier workspace related gate passed 2,952 assertions with no failures,
errors or skips. It covered grouping, Prepare, preparation and session-model
tests, including real worker execution. Three operation-canceled warnings are
expected cancellation tests. This gate preceded the final source-unit
refinements and is not claimed as a complete test of the final build.

Frozen R1 passed 331 focused assertions. Frozen R2 passed 908 assertions across
grouping-other, grouping, grouping-temporal, preparation-derived, prepare-module
and prepare-flow, with no failures, errors or skips and the same three expected
worker-cancellation warnings. All eight fixture previews and the app constructor
passed. R2 includes prefix-aware units and derived-variable context.

R3 and R4 only narrow the provenance condition used to resolve units from file
identity. Explicit missing row-source identifiers cannot discard other source
candidates. When no row-source column exists, file-specific narrowing requires
one known namespace and one known dataset identity. Missing or blank typed
dataset identities do not satisfy that condition. Known-source filtering and
file-specific units retain their supported behavior. The relevant focused
checks passed 77 assertions on R3 and 80 on R4, with no failures, errors or
skips. Every fixture preview and the app constructor passed on both builds;
their raw payloads remain identical. Counts across gates overlap.

Final command, from `/private/tmp/llw-m9-s5-r4-ph173q2b/source`, with the existing
project `R_LIBS_USER` recorded in `../handoff.json`:

```sh
Rscript --vanilla /Users/zauner/Documents/Arbeit/12-TUM/LightLogR/LightLogWeb/dev/grouping-other/review/r4-focused.R
```

The full related runner is `dev/grouping-other/verify.R`; the exact final focused
runner is retained beside this report. No dependency, export or package metadata
changed. Full R CMD check was not run. `git diff --check` passed. The independent
reviewer's separate counterexamples and final disposition are separate evidence.

## User-visible checks

The independent reviewer directed the journeys. The programmer operated the
in-app browser and supplied unedited screenshots, AX/DOM snapshots and
build/URL/action/actual-viewport metadata. The reviewer assessed those artifacts
independently. R2 captures are in `r2-browser/`; R3/R4 have no UI changes.

- Saving numeric cuts updates only the recipe preview. Group and Metrics retain
  the applied grouping until a single main Apply. Invalid cuts preserve the
  last applied data and recover after correction.
- Missing and infinite values, literal category labels, empty categories,
  overlapping/unknown state tuples and source-qualified recording labels are
  visibly distinct. Captures 25, 38 and 41 show the actual result tables.
- Empty state selection gives a named error; keyboard restoration recovers.
  Empty sources show zero groups and preserve Prepare's disabled Apply.
- Disabling a variable-producing step invalidates a dependent grouping preview;
  recipe Undo recovers. Applying a valid recipe that removes the copied plot
  variable leaves main grouping visible, names the unavailable variable and
  disables invalid plot Apply. Participant-only plus its single Apply recovers
  (captures 42 and 43).
- Custom plot keys copy all applied settings and retain that copy through
  deselection/reselection, main edits and dataset returns. Deliberate mode
  re-entry copies the current main settings. Plot preferences retain one Apply.
- Filtering to a known source resolves `lx` at the grouping step; disabling
  that filter rejects conflicting units, and recipe Undo restores the valid
  two-row preview. The independent R probes cover missing provenance that the
  ordinary UI fixture does not reproduce.
- Actual CSS widths 1366, 1024, 2200 and 320 were checked at height 768. Narrow
  keyboard cut editing, validation and Save worked. The state table scrolls
  internally, with keyboard Right revealing further content. Temporary viewport
  overrides were reset. Existing key grips retain their pointer-only ordering
  path; broader editor presentation remains Slice 6.

Some controller actions attempted during Shiny re-rendering did not change a
radio selection or reported a focus mismatch. Their first-attempt evidence is
retained. The settled UI was inspected before a direct native retry; Save and
Apply were not repeated to compensate. These are not claimed as first-action
passes. One text wait matched both visible and hidden copies; the visible state
confirmed the outcome without repeating Apply.

Browser logs contain five existing bundled datepicker deprecation warnings and
no errors. R2 server output is clean. R05 remains a nonblocking Slice 6 task:
align the comparison plot's unit labels with its actual subset and recipe stage.
The bin calculation's resolved unit context passed. Gear controls, key-specific
information/pictograms and automatic Show groups remain required Slice 6 work.

## Limits

One numeric variable and one categorical variable can be configured per
grouping definition. Attached states use existing logical or numeric 0/1
columns. This slice does not attach new metadata/states or convert units.
Unknown provenance remains explicit and may pool unidentified recordings.
Visualize and Metrics expose applied grouping context; their full downstream
engines remain outside this slice. No commit, push or release was performed.
