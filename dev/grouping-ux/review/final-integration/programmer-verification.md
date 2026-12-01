# Milestone 9 production closeout verification

Date: 2026-12-01. Owner authorization: Slice 6 accepted; wrap up the milestone,
stop running instances, commit and push. The final package result and independent
verdict are recorded separately alongside this report.

## Reviewed implementation

Final candidate `m9-final-r7-7ebb4ad619f9` contains 182 indexed files. Its source
index SHA256 is
`7ebb4ad619f9b7ca890274a9631ef67b1a5b357920d747a3e3115311606ffebb`.
The immutable source directory is
`/private/tmp/llw-m9-final-r7-b8suufxy/source`. Runtime files are byte-identical
to the browser-reviewed `m9-final-r5-12de90fd6c4e`; only two test fixtures changed
after that review. The production integration harness
preloads offline fixtures but calls the actual application, session store,
navigation, Prepare, Group, Dashboard and Metadata modules. Its build identity
is visible in the browser. The index and launch metadata are retained here.

The production Group tab reads applied grouping from the selected dataset.
Fresh records start with Participant + Local date for metrics and Participant
for plotting. Existing recipes, drafts, source grouping and explicit pooling
retain their contracts. A legacy record without an explicit semantic grouping
shows readiness guidance instead of invented metric groups. The Prepare link
opens the relevant grouping step and preserves unsaved forms.

Plot preferences have one Apply action and a content-bound store update. They
do not change measurements, recipe/history, dataset revision or metric
references. Prepare Apply and Undo preserve the latest plotting preference.
Dashboard reports the same applied main definition. The per-metric resolver
supports inherited grouping or explicit pooling; later metric and visualization
engines remain Milestones 10–12.

The accepted Slice 6 editor and group preview are integrated, including the
three additional operations: Choose variables, Add photoperiod and Add metadata.
Metadata field changes update the suggested output name. Prepared variable
counts update after Apply. Only-step visible and accessible plot descriptions
now follow Show groups. Metadata identity checks use the saved prepared-column
schema rather than decoding all measurements during ordinary metadata edits.

## R verification

R 4.6.1 and the existing project library were used, including Shiny 1.15.0,
LightLogR 0.10.3, glcdp 1.1.0 and dplyr 1.2.1. No dependency was installed or
updated for this closeout. The library is
`/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23`.

The final focused run passed 62 integration, 87 other-grouping and 87
group-preview assertions, with no failures, warnings or skips. Earlier focused
column, recipe, module and metadata checks are retained in the slice records.
Independent exact-candidate verification passed 27 boundary checks and 10
actual-app simulated-session checks. These include stale bindings, legacy
defaults, explicit pooling, two datasets, fresh-session isolation, no dataset,
Prepare Apply/Undo and display preference ownership.

The full R5 package test run passed 8,739 assertions and reported two failures,
five nonfatal test warnings and three absent optional-fixture skips. Both
failures were corrected in R7 test code. The Dashboard case expected an empty
grouping for an uninitialized legacy fixture; it now expects legacy readiness.
The GLC retry test constructed a preview contract for its mocked full-import
result. The real runtime correctly rejected that fingerprint, and the test's
complete-only wait hid the validation error as a timeout. Independent replay on
baseline `a13bce7` reproduced it. The fixture and expected fingerprint now use
the canonical full-import review. The runtime and original 2 s startup / 6 s
test deadlines remain unchanged.

On exact R7, all 40 Dashboard tests and all 34 isolated retry assertions pass,
with no warnings or skips. The full unchanged suite was not rerun after these
two test-only corrections. The package was rebuilt from R7 and
`R CMD check --no-tests --no-manual --no-build-vignettes` finished with
`Status: OK`, zero errors, warnings or notes. Tests were verified separately as
described above; this result is not described as an unrestricted full-suite
package pass. R3 and R5 failed-check logs remain in the evidence directory.

The full check's three skips were the provided and synthetic ActLumus fixtures
and an optional development snapshot absent from the source package. The check
reporter counted five test warnings without enumerating them. The independent
reviewer replayed the three known warning-producing cases on exact R7: all 35
assertions pass and reproduce five expected warnings, one deliberate worker
failure, one deliberately malformed import and three worker cancellations.
This verifies the known warning sources without claiming that the original
reporter supplied individual warning messages. The runner and raw results are
retained in `r7-warning-cases.log` and the accompanying files.

## Browser evidence and limits

The review uses an independent reviewer directing a separate browser session
operated by the programmer, plus independently executed R/source probes. The
reviewer's available browser inventory was empty. No browser check below is
described as direct reviewer operation.

R4 captures 01–10 and 13–16 cover real-data main grouping Save/Apply, Dashboard
consistency, dirty-form return, explicit plot Apply and dataset return, and
legacy recovery. Runtime code for those paths is unchanged in R5. Capture11 is
a transition immediately after plot Apply; capture13 establishes the settled
applied state. R4 capture12 only loads the DST fixture, so the hourly result is
verified separately in R5. R4 capture14's screenshot is scrolled below the
legacy guard; R5 capture16 supplies the visible guard.

Final R5 browser evidence:

- 01: explicit Participant → Local date entering the first grouping step.
- 02–06: stored public IZTECH metadata, required variables 7 → 5, metadata
  coordinates adding four photoperiod variables, metadata field selection
  changing `participant_age` to `participant_sex`, then Apply yielding 192 rows
  and 10 prepared variables while source stays at seven.
- 07–08 and 17–18: group-colored Overlay/Split and Only-step On/Off wording,
  including the accessible image description.
- 09–10 and 19–20: Dashboard committed recipe and grouping, Metadata return
  with immutable source facts, and generated-variable history with creator
  operations and photoperiod's hours unit.
- 12: adding Local hour on the 25-hour Europe/Berlin day yields 25 groups and
  retains all 1,500 observations.
- 13–15 and 21–22: Group route containment at measured CSS widths 320, 390,
  768, 1024, 1200, 1440 and 1920, light/dark mode, keyboard plot choice and
  Enter on Group → Prepare. The first mobile captures show the expanded
  dataset drawer; captures21 show the actual Group controls with it closed.

The exact CSS widths were measured in the DOM. The browser's existing 90% zoom
was accounted for when setting viewport sizes, and the override was reset.
There were no browser console errors. Five bootstrap-datepicker locale
deprecation messages are pre-existing dependency warnings. A few CDP locator
deadlines occurred during reactive transitions; subsequent snapshots verified
the settled state. No intermediate image change alone is treated as completion.

Capture23 records one populated real-data day change after other package work
stopped: by 1.833 s, the requested 2024-12-25 selection was shown and both updated
plot images were loaded, nonempty and no longer recalculating. The full-page
screenshot confirms the plotted dates. An unavailable status-role predicate
caused the bounded sampler to continue, so 1.833 s is a warm-run upper bound,
not an exact first-settle time or latency distribution.

Accepted unchanged numerical, factor-level, repeated/dense grouping, source-unit
and detailed form matrices carry forward from the slice reports. Coverage still
requires an intended recording window; grouping alone does not establish one.
Grouping-key reorder retains its documented pointer-only interaction. The
compact step-action layout uses the accepted 28rem container-width proxy.
Independent review also records subdued group-count badges in dark mode as a
nonblocking cosmetic follow-up, M9-FINAL-R05.

## Delivery boundary

The commit includes Milestone 9 implementation, tests, fixtures, current plan and
its historical review records. Existing unrelated changes to `manifest.json`,
`renv.lock`, `dev/brand/candidates/`, `Rplots.pdf` and `man/man.Rproj` are excluded.
The runtime cleanup record identifies each stopped server by its observed
Milestone 9 command and port. No unrelated R process or application is stopped.
The authorized delivery is a commit and push to `origin/dev`, with no deployment
or start of the next milestone.
