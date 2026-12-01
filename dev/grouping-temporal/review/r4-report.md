# Slice 4 R4 focused review

2026-11-25. Reviewer `/root/m9_vision_review`.

**Decision: one final correction required under M9-S4-R07.** Empty-source navigation now hides the unrelated editor and retains each populated dataset's own draft. Its action-specific guidance still asks users to edit or apply when those actions are unavailable. A bounded copy correction is sufficient; analytical and broad UX passes remain protected.

Exact candidate `m9-s4-r4-3fdbff2a14cc`, origin `http://127.0.0.1:7506/`, source `/private/tmp/llw-m9-s4-r4-mm8acq9l/source`. Independent audit confirms all 169 indexed files, index SHA256 `3fdbff2a14cc82fc57f61a9f5d3c482e9ce2f2ebf5b5b104c09c89c5365cf9b8`. Only `R/preparation-flow.R` and `tests/testthat/test-prepare-flow.R` differ from R3. The inspected diff changes flow navigation, visibility and availability for zero-source-row data; no temporal computation or chart code changes.

## R07 behavior correction

Reviewer-directed, operator-assisted captures d01–d11 use the dedicated URL `http://127.0.0.1:7506/?session=review-s4-r4-empty`, at actual 1365×768 and 320×800 CSS pixels. d03 hides the solar editor, keeps the Empty dataset's Time interval recipe/result and disables Add and Apply. Selecting its saved step and Review result in d04 cannot expose the editor. Group→Prepare return in d05/d06 remains read-only. d07 returns to the solar dataset's unsaved 9°/Honolulu form, and d09 confirms Discard/Edit restores its saved 6° form and applied recipe. The 320px sidebar control and dataset selector allow recovery to the populated source in d10/d11.

The remaining issue is visible in d03, d04, d06 and d10. The recipe guidance says “Select a step to edit” and offers Earlier/Later instructions, while those actions are hidden. The preview says “No rows remain. Edit, disable or remove a recipe step before Apply,” and the result prompt tells the user to apply. The top source-empty message correctly says to choose a dataset containing observations. The action-specific guidance should agree with that state. Preserve editing/recovery guidance for a source that has observations but whose recipe removes all of them.

This is the remaining readiness component of R07, not a new calculation or layout finding. Retest the corrected Empty text plus one nonempty-source/zero-result neighbor on the next frozen build. No broad replay is needed.

## Evidence qualifications and retained checks

d01 was captured while its Apply transition was not yet settled; d02 shows the applied 6° recipe with a 9° draft. d08's metadata describes settled applied solar context, but its AX still contains Empty's zero-group Participant→Local date context. It is a transition observation, not the claimed pass. d09 supplies the applied-recipe confirmation. d11 proves dataset selection/recovery at 320px, not preview completion, because the preview was still updating. The next bounded check should observe the final Group context after all visible dataset and grouping labels agree, without another Apply.

An attempted selectOption call on a selectize input failed without mutation; the programmer then used its visible dropdown. This is a controller event, not an app defect. The console contains the same five bundled datepicker deprecation warnings and no errors. Viewport overrides were reset according to the operator record.

Separate programmer checks in `/private/tmp/llw-s4-r4-empty-regression.log` report 65 flow, 263 Prepare-module, 56 preparation-grouping and 128 temporal assertions, all with zero failures/errors/skips. The module emits the three established cancellation-test warnings. These checks overlap earlier gates and are not added as a unique grand total. Scientific audit and R01–R06 closure remain protected as recorded in `/private/tmp/llw-m9-s4-r3-review/report.md`.

Owner acceptance of Slice 4 remains the next gate after final independent closure. Slice 5, production integration and post-M9 operations are outside this disposition.
