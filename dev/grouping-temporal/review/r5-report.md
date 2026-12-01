# Milestone 9 Slice 4 final independent review

2026-11-25. Reviewer `/root/m9_vision_review`.

**Decision: accepted for owner final check.** Exact candidate **`m9-s4-r5-62443de9ecef`** at **`http://127.0.0.1:7507/`** has no open in-scope acceptance defects. M9-S4-R01 through R07 are closed. The fresh untouched owner entry and final handoff metadata check passed, as recorded in `owner-entry-status-addendum.md`. Owner acceptance of Slice 4 remains pending.

Source: `/private/tmp/llw-m9-s4-r5-ve80w3dh/source`. Independent audit verifies all 169 indexed files and source-index SHA256 **`62443de9ecefa4ffcf71d90f79c8a741fb7f83814ea961d2884792c4000d337d`**. R5 differs from R4 only in `R/m_prepare.R`, `R/preparation-flow.R`, `R/preparation-ui.R` and `tests/testthat/test-prepare-module.R`. The inspected change aligns empty-source guidance, labels and control availability. Temporal calculations and chart code are unchanged.

## Scope and method

The owner accepted Slice 3 and authorized Slice 4 temporal grouping. The reviewed development composition supports elapsed-minute intervals, recording-day anchors, recurring Inside/Outside windows, solar Day/Night labels and recording-qualified consecutive physical periods. Prepare retains Save → preview → Apply; plot defaults retain one separate Apply. Visualize and Metrics expose applied grouping context.

The explicit source/scientific review used independent R counterexamples and actual ggplot builds. UX acceptance used **reviewer-directed, operator-assisted browser evidence**. The programmer operated dedicated in-app browser sessions; I independently assessed unedited JPEGs, visible AX/DOM records, action notes and measured geometry. I did not directly control those browser sessions or use hidden reactive state to establish a UI pass.

The main real fixture contains 27,360 rows from three complete IZTECH recordings. Labelled local synthetic fixtures isolate DST, fractional clock changes, unavailable midnight, solar calendar offsets, polar Unknown periods and empty data. No uploads, downloads, live external data or dependency installation were needed. The approved Slice 3 source and owner session remained protected.

## Consolidated findings

| ID | Closed outcome and evidence |
|---|---|
| M9-S4-R01 | Required local midnights, including the next boundary, reject ambiguous/nonexistent times with an actionable alternative. Independent probes and R2 b09–b11 cover legacy Local hour, analytical rejection and UTC recovery. |
| M9-S4-R02 | Exact recording identity and Unknown-section semantics are explicit. Independent R probes cover unseen polar spans and separate recording/date keys; R3 c14/c15 display dated Unknown groups without ordinals. |
| M9-S4-R03 | Outside-window assignment validates its next start as well as the preceding boundaries. The independently reproduced DST counterexample now rejects the nonexistent next start. R3 c04–c07 protect ordinary cross-midnight windows and endpoint recovery. |
| M9-S4-R04 | Solar membership uses actual chronological Day/Night intervals across adjacent civil dates. Independent R2 probes agree with public solar boundaries in Berlin, Honolulu, Kiritimati and New York. R3 c11 visibly shows the physical dated Honolulu sequence and all 4,320 observations. |
| M9-S4-R05 | Custom plot parameters survive key deselection/reselection, zero selected keys and dataset return. Deliberate Custom re-entry reseeds; Follow main tracks later applied main definitions. R2 b14–b18 verify the visible boundaries. |
| M9-S4-R06 | Comparison charts render on skipped and repeated civil-midnight dates. Five independent actual ggplot builds preserve source-point ranges; R3 c02/c03 visibly render the repaired chart. Analytical boundary rejection is preserved. |
| M9-S4-R07 | Empty sources show their own saved recipe/result without another dataset's editable form, and guidance now points to a populated dataset. Populated drafts survive return. R4 d03–d07/d09 and R5 e01–e05 close navigation, retention, guidance and adjacent recovery. |

R1–R4 remain historical revision records. Their unsuccessful and transitional captures are preserved and qualified rather than converted into passes. The final acceptance carries only unaffected evidence forward after independent changed-file audits.

## Final R07 retest

R4 replaced the stale empty-source solar editor with a result-only state. Ordinary step selection, Review result and Group→Prepare return cannot reopen it. Returning to Solar preserves its unsaved 9°/Honolulu form; Discard/Edit restores saved 6°. At 320px the normal sidebar controls and dataset selector support recovery.

R5 e01 now consistently identifies an empty source, keeps its Time interval recipe available for inspection, disables Add/Apply and directs the user to choose a dataset containing observations. It no longer instructs the user to use hidden edit actions. R5 e02/e03 show settled Solar Group at 6°, Pacific/Honolulu, seven groups and 4,320 rows before and after an Empty round trip, with no additional Apply on return. This replaces R4 d08's transitional Group evidence.

For the adjacent distinction, e04 uses a nonempty solar source with an all-removing numeric filter. Its zero-row preview retains available Edit/Enable-disable/Remove controls and the matching recovery advice; Apply is blocked. Disabling that filter in e05 restores a ready preview with 4,320 rows and seven groups while leaving the applied data unchanged. The change therefore distinguishes an empty source from a recipe-created empty result.

## Verification and protected journeys

The independent R scripts and output in the R1/R2 review directories document the meaningful temporal counterexamples. R3 `plot-probes.R` and `plot-probes-output.txt` cover both sides of São Paulo's skipped midnight, Havana's repeated midnight and ordinary Berlin spring/autumn dates. Exceptional chart dates use the observed range and explicit elapsed-hour ticks; ordinary dates retain civil-day limits. Input rows and finite point ranges are preserved.

Separate programmer evidence reports:

- Exact frozen R2 related gate: **2,863 assertions**, no failures/errors/skips, nine fixture previews and constructor.
- R3 matching-source chart regression: **543 assertions**, no failures/errors/skips.
- R4 focused flow/module/grouping regression: **512 assertions**, no failures/errors/skips.
- Exact frozen R5 flow/module regression: **331 assertions**, no failures/errors/skips, in `/private/tmp/llw-s4-r5-focused.log`.

These overlapping checks are separate gates, not a cumulative unique assertion total. Prepare-module logs include three expected worker-cancellation warnings. Full R CMD check was not run. Consequential versions are R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, lubridate 1.9.5, Shiny 1.14.0, bslib 0.11.0, sortable 0.6.0 and ggplot2 4.0.3. Independent scientific probes used R; Python was confined to hashes and evidence inventories.

Protected browser journeys cover real-data repeat editing, Save/Apply isolation, exact downstream parameters, interval validation, 23/25-hour and half-hour clock changes, missing-coordinate recovery, optional Participant, physical solar periods, polar Unknown presentation, dataset/draft return, separate plot Apply and native keyboard Save/Apply. R3 ordinary native numeric entry and one Save succeeded; one Custom selection after visibly settled main state also succeeded.

## Layout and remaining limits

Measured CSS samples across the protected pass are 1365×768, 320×800, 390×800, 1024×768 and 2200×1000, plus final R5 at 1422×800. This was the agreed proportional matrix for new controls with unchanged shared styles. The laptop journey included the normal sidebar; 1024px and wide captures had it collapsed. Narrow controls and validation are reachable; the long period table scrolls internally, including keyboard Right, without page overflow. Tab/Shift+Tab reach solar fields, help and Save. Viewport overrides were reset; light mode was retained. No dark-theme or screen-reader pass is claimed.

R3 c19 is an expanded-sidebar context frame, not a main-content layout pass; c20 supplies the corrected sample. R4 d01/d08 are Apply/source-transition frames, and d11 proves narrow dataset recovery while its preview was still updating. The inventory records these qualifications. Earlier immediate synthetic-input timing observations do not establish either an app defect or a first-action pass. Controller selector/navigation errors caused no duplicate Apply. The R5 console contains only five bundled datepicker deprecation warnings, and no errors.

Current limits remain one shared calendar and one explicit solar location; known recording identity for consecutive periods; explicit Unknown spans; a bounded calendar span; no implied Coverage denominator; and pointer-only main-key reordering under the owner's current direction. Native deletion, form controls, Save/Apply and existing recipe reordering have keyboard paths. Prepare blocks applying empty results. Visualize and Metrics demonstrate applied context, not complete downstream calculation engines.

Reviewer acceptance authorizes the **Slice 4 owner final check only**. Other keys remain Slice 5, production integration Slice 6, and queued measurement operations post-M9. No commit, push, deployment or later-slice start is included. The final owner entry must use this unchanged build in a fresh session without replacing an existing owner draft.

## Artifacts

- This report and `source-audit.json`: `/private/tmp/llw-m9-s4-r5-review/`.
- Consolidated raw-capture hashes and evidence qualifications: `evidence-inventory.json` in that directory.
- Independent R2 probes: `/private/tmp/llw-m9-s4-r2-review/`.
- Independent R3 chart probes and historical findings: `/private/tmp/llw-m9-s4-r3-review/`.
- R4 focused historical record: `/private/tmp/llw-m9-s4-r4-review/`.
- Fresh owner entry and status disposition: `/private/tmp/llw-m9-s4-r5-review/owner-entry-status-addendum.md`.
