# Milestone 9 Slice 4 verification

2026-11-25. Candidate `m9-s4-r5-62443de9ecef`.

Slice 3 was approved and closed by the owner. Slice 4 adds temporal grouping
to the retained Prepare/Group development composition. Owner acceptance of
Slice 4 is pending. No later slice, production integration, commit or release
is included.

## Calculation and reactive checks

R 4.6.1; LightLogR 0.10.3; dplyr 1.2.1; lubridate 1.9.5; shiny 1.14.0;
bslib 0.11.0; sortable 0.6.0; testthat 3.3.2. All calculations and numerical
checks used R. Python only copied files, indexed evidence and checked hashes.

The exact frozen R2 related gate passed 2,863 assertions with zero failures,
errors or skips, plus the retained showcase constructor and all nine fixtures.
Its three worker-cancellation warnings are expected tests of cancellation.
Command: `Rscript --vanilla dev/grouping-temporal/verify.R` from the frozen
R2 source with the project R library. Input fixture SHA256 and versions are in
`r2-verification.log`. R1's three integration timeouts remain in its historical
log; the cause was R partial matching `grouping` to `grouping_coordinates`.
Exact lookups resolved them. The integration tests then passed all 79 assertions.

Only `R/preparation-preview.R` and `test-grouping-temporal.R` changed from R2
to R3. R3 corrects comparison-chart limits and ticks when a civil midnight is
unavailable. It uses the observed time range for that chart while preserving
the stricter analytical grouping validation. The matching R3 source passed
543 focused assertions: temporal 128, gap preview 32, preparation time 229,
and owner-review plotting 154. There were zero failures, errors or skips.
The full related gate was not repeated for these two bounded changes.

R4 hides the previous populated dataset's editor when the source is empty,
keeps its recipe/result visible, and preserves each populated dataset's draft.
Only the flow UI/navigation and its regression test changed. The exact R4
source passed 512 focused assertions: flow 65, Prepare module 263,
preparation grouping 56, and temporal 128.

R5 aligns empty-source guidance and disables its sortable grip. It preserves
edit/disable/remove advice when a populated source's recipe removes all rows.
Four files changed: the Prepare module, flow UI, shared recipe UI, and three
assertions in the existing module recovery test. The exact R5 source passed
331 focused assertions: flow 65 and Prepare module 266. All R4/R5 checks had
zero failures, errors or skips, with the three expected worker-cancellation
warnings in each module run. These successive checks overlap earlier gates;
their assertion counts are not a unique combined total.

All 169 indexed workspace files match the frozen R5 files. Full R CMD check
was not run; dependencies, exports and package metadata are unchanged.

The focused command loaded the package and existing test helpers, then ran
`testthat::test_file()` on those four files. Its output is
`r3-targeted-verification.log`. The independent reviewer also ran separate
physical-period and chart probes, retained beside this record.
R4 and R5 command records are `r4-targeted-verification.log` and
`r5-targeted-verification.log`; the final runner is `r5-focused.R`.

## Browser evidence

The independent reviewer directed bounded journeys. The programmer operated
the in-app browser and provided unedited screenshots, full AX/DOM snapshots,
and build/URL/action/actual-viewport metadata. The reviewer assessed those
artifacts separately. The capture inventories identify every file by hash.

R2 Batch B protects copied plot settings, dataset returns, empty selections,
deliberate Custom re-entry, main/plot Apply boundaries, interval validation,
23/25-hour and fractional clock changes, and historical midnight rejection.
R3 Batch C covers the corrected chart, window validation/recovery, solar
coordinates and depression, removing Participant, Honolulu physical periods,
polar Unknown groups, unsaved draft returns, empty data, and keyboard Save.
R4 Batch D confirms empty-state routing and draft recovery. R5 Batch E checks
the corrected empty guidance, the distinct filtered-empty recovery controls,
and settled applied solar context after a dataset round trip. Its fresh owner
entry has the initial 06:00 recording-day step open, with 22 preview groups
and all 27,360 rows. No owner-session settings were changed or applied.

Actual CSS sizes: 1365×768, 320×800, 390×800, 1024×768 and 2200×1000.
At 320 pixels the retained desktop sidebar was closed using its normal control.
The group table uses internal scrolling; keyboard Right exposed its Rows column
without page overflow. Tab and Shift+Tab traverse the new solar fields and
boundary help to Save. Temporary viewport overrides were reset; light mode was
unchanged. The final browser console contains five bundled datepicker
deprecation warnings and no errors. The R3 server log has no runtime warnings
or errors during these journeys. R4 and R5 retain the same five bundled
datepicker deprecations and no browser errors; their server logs are clean.

Two R2 controller-timing observations are retained without assigning an
unverified cause: immediate synthetic numeric fill/Save left the new input
unsaved, and a Custom selection immediately following main Apply was reset.
They do not establish first-action passes. The R3 ordinary native numeric
entry, one native Save, visibly settled main state and one native Custom
selection all succeeded on their first action. A navigation tool error was
resolved by observing current state and retrying only navigation, never Apply.
R4 d01/d08 are transition frames, not settled Apply/Group passes; d08's action
metadata overstates its state. d11 demonstrates narrow dataset recovery while
the preview is still updating. R5 e02/e03 provide the settled 6-degree,
Honolulu, seven-group applied confirmation, including return from Empty with
no extra Apply. An R4 selectOption attempt targeted a selectize input and
failed without changing it; the visible dropdown then worked. An R5 wait
matched a hidden duplicate; inspecting the visible DOM resolved the check
without repeating Save or Apply.

## Scope limits

- A solar key uses one explicit coordinate pair and one shared calendar for
  all observations. Uniform effective metadata can prefill the pair.
- Unknown solar spans stay explicit; they do not receive invented ordinals.
- Visualize and Metrics display applied grouping context. Their downstream
  analysis engines are outside this slice.
- Prepare keeps its existing block on applying an empty result.
- Key reordering retains the existing pointer grips; deletion, form controls,
  Save/Apply and recipe reordering have keyboard paths.
- Other grouping keys remain Slice 5; production integration remains Slice 6.
  Measurement selection, add_photoperiod and add_metadata remain queued after
  Milestone 9 formal completion.
