# Milestone 9 Slice 2: r2 independent findings batch

Decision: **revision required** for `m9-s2-r2-81c569a749eb` at `http://127.0.0.1:7494/`. Findings R02 and R03 block acceptance. R3 is frozen for proportional retest; it is not yet accepted.

Review method: reviewer-directed, operator-assisted browser review. The reviewer has no available browser surface and independently inspected the programmer-operated session's unedited JPEGs, visible AX state, actual viewport metadata and action ledger. Separate read-only code/contract/test inspection does not establish a UX pass. All 153 r2 source files and its supplied index digest were independently verified.

## M9-S2-UX-R01: consecutive display-key edits could be lost

Importance: acceptance defect in the grouping controls. Original r1 failure was programmer-reported; r1 was held and superseded without acceptance.

State: **closed by r2 visible evidence**. From default Participant + Local date, custom entry seeds both keys. Consecutive unchecks without Save or navigation leave both unchecked, automatically settle to one pooled draft group, keep the applied main at 19 groups, and survive tab return. Adjacent keyboard toggle, dataset return, Restore, Follow main and Undo also retain the intended controls and definitions.

Evidence: r2 browser files 01–06 and 23–35. No precision timing claim is made.

## M9-S2-UX-R02: preview asks for Apply while Apply is disabled

Importance: **acceptance defect**, production-bound readiness feedback.

Reproduction: on the real three-participant fixture, save an unapplied Weekday/weekend → Local date preview with 13 groups. Add Participant to the form without saving. Switch to S001 and return.

Observed at 1366×768: Apply is disabled. The screen correctly labels unsaved changes and the prior saved preview, but simultaneously says “Preview ready. Apply to use this grouping in Group and Metrics.” The top status asks for Save. The contradictory instructions appear in the repeat-edit journey.

Expected outcome: when unsaved form edits exist, instruct Save or Discard first. Show the direct Apply instruction only when the preview is ready and Apply is available.

Evidence: `browser/26-unsaved-form-return.jpg` and full AX. Regression surface: dirty saved-preview state, Save, Discard, recipe Undo, dataset/tab return and unchanged applied output.

State: **open in r2**, addressed in r3 pending visible retest.

## M9-S2-UX-R03: narrow grid clips essential controls and results

Importance: **acceptance defect**, production-bound layout at the 320 px severe-failure tier.

Reproduction: populate Group/Prepare with the real three-participant hierarchy, resize to 320×800, and close the mobile sidebar through its visible toggle. Inspect the actual main content and group table.

Observed: Group's summary, coverage text and table right columns are clipped. In Prepare, the right-side trash and Add controls are off-screen, and most of Apply plus preview content is clipped. This exceeds ordinary density or long scrolling because essential controls and result interpretation are lost.

Expected outcome: keep essential controls, status, counts and summary text visible within the page. Put unavoidable table overflow inside a keyboard-reachable scrolling table region with readable rows and columns.

Evidence: `browser/53-layout320-sidebar-closed.jpg`, `54-layout320-controls-visible.jpg`, `55-layout320-prepare-editor.jpg`, and `56-layout320-prepare-preview.jpg`. Diagnostic lead, separately supplied after the visible symptom: the grid track/table was wider than its workspace, without a usable internal table overflow range.

Regression surface: Group and Prepare at 320/390, the intermediate breakpoint, usable desktop at 1024, laptop height and wide layout.

State: **open in r2**, addressed in r3 pending visible retest.

## Protected evidence and limits

R2 established the real-data Save → preview → Apply and recipe Undo distinction; optional Participant; order-only versus calculation references; independent plot Apply/Restore/Undo; custom seed from applied main; saved and unsaved per-dataset retention; native keyboard deletion with local Tab recovery; real/S001/empty/missing-key fixtures; and explicit unavailable coverage without an intended-window contract. Visualize/Metrics remain context surfaces, not production chart or metric engines.

Inspected widths: 320, 390, actual 769, 1024, 1200, 1366×768, 1422, 1440 and 2200×1000. Desktop samples were usable; 320 fails as recorded. The file labelled 768 actually measures 769 and must not be reported as an exact 768 pass. Light theme was tested; no theme control is exposed, so dark mode is untested.

The initial purported r2 batch was misrouted to r1 and is excluded. R2 files 49–52 are excluded as main-layout evidence because the mobile sidebar overlay remained open; their action notes do not establish successful Restore. The valid replacement evidence is 53–54. A controller batch returned after 157 seconds; completed captures and actions are valid, but that duration is not app performance evidence.

Main key reorder remains pointer-only by explicit owner direction; native keyboard deletion and local recovery were exercised. This does not establish a screen-reader or full accessibility audit. API-only timezone overrides, malformed JSON, changed-content invalidation and payload preservation are supported by inspected R definitions/tests, not fabricated browser controls.

Next gate after exact-candidate acceptance remains owner final approval for Slice 2. No Slice 3, full main-app integration, new data transfer, commit, push or deployment is authorized by this review.
