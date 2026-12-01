# Milestone 9 Slice 2 independent acceptance

**Decision: accepted for the owner's final review of Slice 2.** No in-scope acceptance defects remain open.

Reviewed on 2026-11-23. Exact candidate: `m9-s2-r3-a8b6803c1ded` at [the local showcase](http://127.0.0.1:7495/). Frozen source: `/private/tmp/llw-m9-s2-r3-0ecj31ny/source`. The 153-file source-index SHA256 is `a8b6803c1ded646c83833fc8b5784a492921c3434167422c1c9710a693e5f5e6`. Independent checks before and after the visible pass found zero file mismatches. See [source audit](/private/tmp/llw-m9-s2-r3-review/independent-source-audit.json).

This acceptance permits the Slice 2 owner handover. It does not grant owner approval, start Slice 3, establish full main-app integration, or authorize transfers, dependencies, commit, push or deployment.

## Method and evidence

The active [review-shiny-ux skill](/Users/zauner/.codex/skills/review-shiny-ux/SKILL.md) and its repeat-use walkthrough were applied. The reviewer had no available in-app browser surface. Browser review was **reviewer-directed and operator-assisted**: the programmer used ordinary mouse/keyboard actions in dedicated review sessions and supplied unedited JPEGs, full visible AX state, action records and measured CSS dimensions. The reviewer independently inspected that evidence and made the findings and acceptance decision.

Read-only code, contract and test inspection was separately requested. It was kept distinct from UX acceptance. No app source, configuration or fixture was edited by the reviewer. No hidden reactive state or injected browser values were used to establish a visible pass.

The final pass carries valid r2 state/fixture evidence because the independently verified r3 diff changes only readiness text/conditions, grid containment CSS, and associated tests. Core grouping definitions, state transitions and data are unchanged.

- R2 visible evidence: `/private/tmp/llw-m9-s2-r2-p5w4l35f/browser/`.
- R3 proportional retest: `/private/tmp/llw-m9-s2-r3-0ecj31ny/browser/`.
- Original coherent findings: `/private/tmp/llw-m9-s2-r2-review/r2-findings.md`.

The first purported r2 captures were misrouted to r1 and are excluded. R2 files 49–52 are excluded as main-layout evidence because the mobile sidebar overlay was still open; valid replacement evidence starts at 53. R2's file labelled 768 measured 769; r3 supplies an exact 768 sample. A 157-second controller batch delay and the unsuccessful horizontal-wheel attempt are not app-performance evidence. The table was subsequently scrolled successfully with ordinary ArrowRight keys. Viewport overrides were reset after review.

## Findings disposition

| ID | Finding | Final state and visible evidence |
|---|---|---|
| M9-S2-UX-R01 | Consecutive custom display-key edits could be lost in r1. | **Closed in r2, protected in r3.** Consecutive unchecks persist without Save/navigation, settle to one pooled draft group, retain main 19, and survive return. Keyboard editing, dataset return, Restore and Undo were also exercised. R2 01–06, 23–35. The original failure was programmer-reported; the closure was reviewer-directed. |
| M9-S2-UX-R02 | A dirty form's saved preview instructed Apply while Apply was disabled. | **Closed in r3.** Dirty-on-saved-unapplied state now says Save or Discard first, without the contradictory ready instruction. Discard restores ready guidance with enabled Apply; Apply and recipe Undo preserve the preview/applied distinction. R3 01–05. |
| M9-S2-UX-R03 | At 320 px, grid content clipped controls, summaries and table columns. | **Closed in r3.** Trash, inline Add, Save and Apply remain visible; summaries wrap within the page. A focused table scrolls internally to expose Rows, without widening the page. Prepare/Group at 320/390 and intermediate/desktop/laptop/wide samples remain usable. R3 07–18, especially 10, 11 and 12b. |

The previous Slice 1 narrow Apply-label wrap does not recur in the tested Slice 2 module. Historical frozen Slice 1 evidence is unchanged.

## Meaningful passes

The populated real-data journey covers entry from Group into Prepare, optional Participant, adding and dragging keys, date nested within weekday/weekend, one Save, unchanged downstream applied context before Apply, one Apply, a second edit and return without loss, Discard, recipe Undo, and explicit separation of form, saved preview and applied main. Order-only edits preserve the visible calculation reference while changing the presentation reference.

Plot controls seed custom keys from applied main, including when the saved Prepare preview differs. Consecutive and keyboard edits, an empty key selection, Apply, Restore, Follow main, Undo and per-dataset return behave coherently. Plot changes preserve the main definition and its calculation reference. Development exposes applied JSON, TRUE roundtrip status and separate references.

Visible data cases matched the stated R fixture expectations:

| Input | Visible result |
|---|---|
| IZTECH, three complete recordings | 27,360 retained rows; 3 known participants; 13 dates; 19 default participant-date groups; participant days 7/6/6. Removing Participant yields 13 date groups while retaining all rows. |
| S001 complete recording | 10,080 rows and 7 default groups. Removing all keys and applying yields one pooled group. Custom plot entry seeds no keys from the pooled applied main. |
| Empty prepared data | Zero observed groups, including a pooled main and pooled plot draft, with an explicit no-observations explanation. |
| Labelled missing/calendar fixture | 8 rows, 5 default groups, 2 known participants, 3 known dates, 3 participant-days, 2 missing identities and 1 missing timestamp. Missing-key rows remain visible with a pooling warning. Expanded details show retained missing measurements; added weekday/week keys show calendar values and the Europe/Berlin basis. |

Coverage is explicitly unavailable without an intended recording window. No fixture-derived 100% assumption is presented as a general data property.

Native keyboard checks include Tab/Shift+Tab, Space on a checkbox, Enter on the labelled trash after reordering, local Tab recovery after the deleted control disappears, and ArrowRight within the table. Main key reorder remains pointer-only by explicit owner direction.

Responsive acceptance uses desktop widths of at least 1024 as usable-core and smaller widths as severe-failure inspection. Final coverage includes actual 320, 390, 768, 1024, 1366×768 and 2200×1000 in r3, plus protected 1200 and 1440 samples in r2. Desktop sidebars were open; the mobile overlay was closed before evaluating main content. Light theme was reviewed. No theme switch is exposed, so no dark-state claim is made.

## Separate R evidence and limits

The reviewer inspected `grouping.R`, `grouping-state.R`, `m_grouping.R`, `grouping-ui.R`, `test-grouping.R`, the frozen core-contract document, and supplied verification logs. The contract/tests cover ordered optional keys, missing keys, empty data, local dates and ISO week years, content-bound references, strict JSON settings, payload preservation and changed-content invalidation. These API-only cases were not represented as browser journeys when no such controls exist.

Programmer evidence reports 110 grouping assertions on the exact r3 candidate, including the constructor, with prior 141 session-model, 79 Prepare-integration and 78 design-system assertions. Tests were inspected, not independently rerun by the UX reviewer. Supplied timings for the unchanged R core are helper timings, not measured end-to-end browser latency.

The recorded verification environment is R 4.6.1, Shiny 1.14.0, bslib 0.11.0, dplyr 1.2.1, sortable 0.6.0, jsonlite 2.0.0, testthat 3.3.2 and LightLogR 0.10.3. The offline input is `dev/fixtures/melidos-iztech-light-glasses-1minute.rds`, source SHA256 `939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`. Numerical expectations and timing checks came from the programmer's R verification. The reviewer's Python use was limited to file-integrity and evidence-metadata infrastructure.

This is the isolated core grouping module and final-step adapter. Ordered grouping/filter execution and intended-window filtering remain Slice 3; full main-app integration remains Slice 6. Visualize and Metrics currently show applied grouping context, not calculated charts or exposure metrics. No screen-reader, touch-input or production readiness claim is made.

The final r3 evidence shows a healthy loaded build and populated results. For owner inspection, use the normal Group entry, then **Edit grouping step in Prepare**. Keep the owner's existing Slice 1 session intact and use a separate Slice 2 session.
