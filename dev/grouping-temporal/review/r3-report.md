# Milestone 9 Slice 4 R3 independent review

2026-11-25. Reviewer: `/root/m9_vision_review`.

**Decision: revision required.** The temporal calculations, chart repair and bounded interaction checks passed. One settled empty-source editor defect, **M9-S4-R07**, remains open. Do not invite the owner to this candidate as an accepted build.

Candidate: `m9-s4-r3-23e0d54976a8`, `http://127.0.0.1:7505/`, source `/private/tmp/llw-m9-s4-r3-c00rbfly/source`. The independently checked 169-file index has SHA256 `23e0d54976a8d91e62bffc2a50ed5606afeb38400d5143d502b5bd135ba32c50`. Only `R/preparation-preview.R` and `tests/testthat/test-grouping-temporal.R` differ from R2. See `source-audit.json`.

## Review boundary

The owner accepted Slice 3 and authorized Slice 4 temporal grouping in the retained development composition. This review covers elapsed-minute intervals, recording-day anchors, recurring windows, solar labels and consecutive physical periods, shared calendar and explicit location parameters, their Prepare lifecycle and applied grouping context. Owner acceptance is still the next gate. Other keys remain Slice 5, production integration Slice 6, and the queued measurement operations remain post-M9.

The review has two separate evidence streams. The explicitly requested source and scientific audit used R counterexamples and actual plot builds. User-facing acceptance used reviewer-directed, operator-assisted journeys: the programmer operated a dedicated in-app browser and supplied unedited screenshots, full AX/DOM records, action notes and measured geometry. I independently inspected the visible evidence. I did not directly control the browser or use reactive internals to declare a UX pass.

The primary real fixture contains 27,360 rows from three complete IZTECH recordings. Labelled synthetic fixtures isolate clock changes, solar boundaries, polar Unknown periods and empty data. No upload, download or external/live data call was needed. The approved Slice 3 owner session and frozen source remained protected.

## Finding status

| ID | Status at R3 | Evidence and outcome |
|---|---|---|
| M9-S4-R01 | Closed | The contract rejects unavailable or repeated required local midnights, including the next boundary. Independent probes and R2 b09–b11 exercise unchanged Local hour, explicit Time interval error and UTC recovery. |
| M9-S4-R02 | Closed | The exact recording identity and Unknown-section policy are explicit. Independent probes cover unseen polar spans and identity-qualified Unknown keys. R3 c14/c15 visibly show dated Unknown groups without invented ordinals. |
| M9-S4-R03 | Closed | Independent R2 reprobe rejects an Outside segment whose next window start is nonexistent. The correction validates the full assigned segment. R3 c04–c07 protect ordinary cross-midnight windows and invalid-endpoint recovery. |
| M9-S4-R04 | Closed | Independent R2 interval-membership probes agree with the public solar boundaries in Berlin, Honolulu, Kiritimati and New York. R3 c11 visibly shows physical dated Honolulu periods, explicit recording identity without Participant, and all 4,320 observations. |
| M9-S4-R05 | Closed | R2 b14/b15 preserve copied custom parameters through deselection, an empty selection and dataset return. Deliberate Custom re-entry reseeds from the current applied main definition; b16–b18 protect the separate plot Apply boundary. |
| M9-S4-R06 | Closed | R3 independent actual ggplot builds preserve source-point ranges across missing and repeated civil midnight. R3 c02/c03 visibly render the corrected comparison chart. The analytical grouping boundary policy remains unchanged. |
| M9-S4-R07 | **Open** | R3 c18 and the settled c28 confirmation show the previous dataset's solar editor beside the Empty dataset's Time interval recipe and result. |

### M9-S4-R07: Empty dataset retains an unrelated editable solar form

**Importance:** acceptance defect. **Scope:** shared Prepare flow in the development composition, intended to inform integration.

**Journey and reproduction:** In the consecutive-solar fixture, edit the temporal grouping and use the Honolulu calendar. Switch through the ordinary dataset selector to Empty prepared dataset, then view Prepare after all outputs settle. The final reproduction used a 1422×800 CSS viewport and no editing or Apply on the Empty source.

**Observed:** c28 visibly identifies Empty prepared dataset and zero source/current rows. The saved recipe and grouping entering the next step are Time interval. The editable next-step form still contains Consecutive solar period, Pacific/Honolulu and 8°. It also says “Ready to add a new step.” The source-empty warning and disabled Apply are correct. c18 first exposed the mismatch; c28 establishes it persists after settling. The programmer confirms no operation-template carry policy is intended.

**Expected and impact:** An empty source should present one coherent non-editable result state and an obvious dataset recovery route. Values belonging to another dataset should not appear as an actionable next step. The conflicting form undermines confidence that edits and scientific settings belong to the selected source, even though Apply currently prevents publishing an empty result.

**Requested outcome:** Keep the zero-row recipe/result visible, prevent entry into an editable operation while the source is empty, and preserve the populated dataset's own draft for return. The programmer's proposed result-only empty view, hidden editor/selected-step actions and unavailable Add meet this outcome if verified.

**Proportional regression:** Solar unsaved 9°/Honolulu → Empty; step selection and ordinary Group/Prepare return cannot expose stale editing; return to Solar retains its draft; Discard/Edit restores saved values. Include one 320px empty-state sample with the sidebar closed and dataset recovery reachable. No repeated analytical suite or full responsive matrix is required for a flow-only correction.

## Protected passes

R1's real-data recording-day journey established Save → preview → Apply isolation, repeat edits and downstream applied context. R2 preserves intervals on 23-hour, 25-hour and fractional clock-change days; invalid interval recovery; copied custom plot definitions; ordinary dataset returns; and keyboard main/plot Apply. R3 adds window equality validation and recovery, missing-coordinate recovery, optional Participant, a nonlocal solar calendar, polar Unknown presentation, unsaved draft return, native Save and successful first native Custom selection after settled main Apply.

The R3 chart fix is distinct from analytical policy. If a chart day's civil midnight is unavailable or ambiguous, the chart uses the observed range and explicit elapsed-hour ticks. Temporal definitions that require that boundary still reject it. Five independent actual plot builds cover the days before and after São Paulo's skipped midnight, Havana's repeated midnight and ordinary Berlin spring/autumn transitions. They preserve finite source-point ranges and input rows.

Separate programmer evidence reports the exact frozen R2 full related gate: 2,863 assertions, zero failures/errors/skips, nine fixture previews and constructor, with three expected cancellation warnings. R3's matching source passed 543 focused assertions across temporal, gap-preview, preparation-time and owner-review tests. These overlap the R2 gate and are not an additive unique total. Full R CMD check was not run. Independent probe commands, synthetic inputs and consequential versions are retained in the R2/R3 probe scripts and outputs. R3 plot probes used R 4.6.1, LightLogR 0.10.3, lubridate 1.9.5, dplyr 1.2.1, ggplot2 4.0.3 and pkgload 1.5.3.

## Keyboard, layout and evidence limits

Actual CSS samples were 1365×768, 320×800, 390×800, 1024×768 and 2200×1000, plus c28 at 1422×800. The new temporal controls fit, validation is visible and Save is reachable. Tab/Shift+Tab traverse solar fields, help and Save; native Return saves a changed angle on the first action at 320px. The dense period table scrolls internally, including keyboard Right, without page overflow. The 1024px and wide samples had the sidebar collapsed; the laptop journey included the normal desktop sidebar. Shared unchanged layout evidence at other widths remains protected under the agreed proportional matrix.

c19 retained the expanded desktop sidebar after resizing and is context only, not a main-content layout pass. c20 closes it normally and supplies the valid narrow form sample. Light mode was retained and viewport overrides were reset. No dark-theme or screen-reader result is claimed. Main-key reordering remains pointer-only under the current owner direction; native deletion, fields, Save/Apply and existing recipe reordering have keyboard paths.

The R2 immediate synthetic numeric fill/Save and immediate Custom selection around source rebinding are recorded timing observations, not proven app failures or first-action passes. R3's ordinary native numeric entry, single Save, settled main state and single native Custom selection passed. A navigation-controller error required only navigation to be retried, never Apply. The final R3 console evidence contains five bundled datepicker deprecation warnings and no errors.

Known contract limits remain one shared calendar and one explicit solar location, required known recording identities for consecutive numbering, explicit Unknown spans and a bounded calendar span. Grouping supplies no Coverage denominator. Visualize and Metrics show applied grouping context rather than completed downstream analysis engines. Prepare continues to block applying empty previews.

## Required next step

Freeze the focused R07 correction and provide its exact identity, changed-file list and targeted verification. Retain all unchanged R2/R3 calculation, chart and interaction evidence. After visible R07 closure, a fresh untouched owner entry and consistent handoff metadata are the final review gate before owner acceptance of Slice 4.
