# Milestone 9 Slice 1 r5 independent review

**Disposition: revision required for M9-UX-R06; superseded by the reviewed r5b correction.** The changed owner journeys were coherent in the visible pass. The pooled-plot explanation was not always true after making Participant optional. Do not hand over r5 as the final accepted candidate.

Date: 2026-11-23. Build: `m9-s1-r5-102d234249af`. Origin: http://127.0.0.1:7488/.
Supplied source: `/private/tmp/llw-m9-s1-r5-mesoeuby/source`.
Supplied source-index SHA256: `102d234249af85127ed2000d2ced5e7f4011c5d56ccfe7656685b5cfa559008d`.

This was reviewer-directed, operator-assisted review on dedicated tab 11. The independent reviewer inspected unedited screenshots, full visible AX and measured CSS geometry. Programmer tests and pre-freeze code inspection for scope mapping did not substitute for visible acceptance. The frozen candidate was not edited during the pass.

The pass covered shared grip drag and selected-item Earlier/Later controls; edit → Save → recipe preview → Apply; second edits and Discard; recipe Undo without silently changing applied groups; removal and repositioning of Participant; the empty-key boundary; unsaved and saved-preview retention through S001 and return; plot Apply while main changes were pending; metric-instance ungrouping; and isolated synthetic recipe reordering. Evidence 01–42 and action notes are in `/private/tmp/llw-m9-review-r5/`. Exact frozen programmer evidence reports 395 assertions and constructor smoke pass, separately from these journeys.

## M9-UX-R06: pooled plot wording contradicts pooled main units

Importance: small acceptance defect in the meaning of plot overrides.

On the three-participant dataset, remove all main grouping keys, Save and Apply. On Group select Follow main grouping. The main card visibly says All observations pooled and 1 group, but the plot explanation says, “Metrics stay separate.” This remains ambiguous after plot Apply. Evidence 18–19.

The explanation must say that the main grouping is unchanged without promising separated metric units when that definition is already pooled. Retest grouped and pooled main definitions with Follow main, custom-empty and explicit pooled display rules. No unintended data mutation was observed. r5b supplies this correction and its visible closure.

## M9-UX-R05: narrowed nonblocking focus improvement

The replacement static move controls retain focus through a move that leaves the button enabled. Moving to the first position disables Earlier and releases focus; the next Tab reaches Later locally. Keyboard activation and recovery work. Evidence 32–36. Keep this as a nonblocking boundary-focus improvement, not a full closure or keyboard failure.

R04's truthful duplicate/action feedback remains protected on the changed surfaces. Duplicate Add does not enable Save or Apply. Evidence 38.

## Evidence limits

The first grip attempt after resize/scroll left the list unchanged and subsequent clicks had no effect until Escape. Ordinary tab clicks then worked and one retry from fresh grip geometry succeeded. The failed attempt is retained with an `attempt-no-effect` suffix; its cause is unclassified. No acceptance pass rests on that attempt.

Capture 17 is an intermediate Apply state. The operator confirmed one Apply, with no repeat. Later captures show the settled pooled main. Some captures 14–19 measured 1139×640 and are functional evidence rather than the intended laptop sample. r5b directly fills the settled main1/plot3 and changed-layout gaps. Use recorded CSS geometry, not JPEG backing-surface dimensions.

The r5b review is the final gate for this revision. See [r5b-report.md](r5b-report.md) for the exact accepted candidate, remaining nonblocking findings and owner-only handoff scope.
