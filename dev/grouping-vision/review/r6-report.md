# Milestone 9 Slice 1 r6 focused independent review

**Accepted for owner direction: `m9-s1-r6-c3e0bf0086c4`.** No new acceptance defect was established in the bounded changed surface. R05 is superseded for the removed main move-control row. R07 remains a protected nonblocking small-width presentation note.

Date: 2026-11-23. Ready link: [frozen r6 prototype](http://127.0.0.1:7491/).
Supplied frozen source: `/private/tmp/llw-m9-s1-r6-3p8qng5b/source`.
Source-index SHA256: `c3e0bf0086c4ad3b04815004c602faab2aedfa63fd159120b090956b7ec0c3bb`.

The gate authorizes owner direction only. Slice 2, production implementation and integration remain unauthorized. Any change after exact-candidate acceptance requires proportional independent re-review before handover.

## Scope and method

The owner requested an inline Add selector/button, a trash button on each main grouping key, removal of the standalone Earlier/Later/Remove row, custom display keys preselected from main grouping, and removal of the technical revision label beside the Prepare link. Main reordering becomes grip-only under the agreed scope; native trash buttons retain keyboard deletion. The separate synthetic recipe and its Earlier/Later controls are unchanged.

This was **reviewer-directed, operator-assisted** review. The coordinator operated a fresh dedicated tab 14 at `http://127.0.0.1:7491/?session=independent-r6`; the independent reviewer inspected unedited JPEGs, full visible AX and actual CSS geometry. The owner's existing tab and draft were left untouched. No source, hidden reactive state or injected values established UX acceptance. The running candidate stayed frozen.

The exact frozen programmer record reports 403 R assertions, including 37 reactive assertions, plus constructor smoke. Its file is explicitly labelled a transcription of executed command output with emoji omitted. The final source audit records 105 indexed files and zero checksum mismatches. These are separate programmer evidence, not substitutes for browser journeys. No scientific fixture/model was changed or regenerated for this refinement, and no analytical rerun was performed by the reviewer.

## Visible outcomes

**Compact key editor.** At measured 1366×768, Add key sits beside its selector. Each row has a key-specific trash button. The old selection radio surface, standalone action row and Earlier/Later main-list help are absent. Help now describes the available grip action. Visible AX identifies buttons such as Remove Participant grouping key and Remove Local date grouping key. Evidence 01–02.

**Targeted deletion after drag.** Weekday/weekend was moved ahead of Participant. Clicking Participant's named trash button then removed only Participant, preserving Weekday/weekend → Local date. The saved Participant → Local date preview remained explicitly unsaved until one Save updated the recipe preview. The new preview was left unapplied. Evidence 04–06.

Capture 03 shows an initial drag that moved the key only to second position, despite its optimistic filename. The action ledger preserves that result honestly. A subsequent drag from freshly observed geometry put it first, recorded in 04. The pass rests on the observed final order rather than the filename or intended drag destination.

**Custom display defaults and retention.** Group still showed applied Participant → Local date while Prepare had saved Weekday/weekend → Local date. Entering Choose display keys preselected Participant and Local date, establishing that it used the applied main definition. Unchecking Participant created a date-only plot draft. Visualize continued to show the saved participant plot, with pending-change notices. Returning to Group and switching S001/back preserved the custom date-only draft. Deliberately changing to Participant-only mode and back to custom re-seeded the applied main keys. No main or plot Apply was used to conceal or force these transitions. Evidence 07–14.

**Group link.** The Prepare edit button stands on its own line without the adjacent revision-code label. Applied grouping and pending-state explanations remain visible. Evidence 07 and 23.

**Keyboard deletion and empty recovery.** Native Tab reached the named Local date trash button with visible focus; Space removed Local date. Focus then became the page body, but the first following Tab reached the remaining Weekday/weekend trash button locally. The inline selector re-added Local date. Removing all keys exposed the explicit pooled empty state; the first Tab then reached the Add selector. Participant and Local date were re-added in the editor. Evidence 15–21. This proves editor recovery, not a second Save or Apply that was never performed.

**Narrow layout.** At measured 320×800, the populated rows, trash controls, selector, Add button and Save are reachable through ordinary scrolling. Selector and Add remain in the same row. The additional three-key sample keeps long key labels and trash buttons visible. The long selected Weekday/weekend text wraps within its field; no inaccessible control or horizontal overflow hiding an essential action was established. Evidence 22 and 24. The agreed severe-failure tier permits this compact presentation.

## Finding and capability disposition

- **M9-UX-R05: superseded for the removed main move-control surface.** The old Earlier/Later focus finding is not falsely marked fixed through a keyboard reorder pass. Main-key reordering now requires a pointer, explicitly under the current owner-directed contract. Keyboard deletion works with local Tab recovery. The separate synthetic recipe's previously accepted keyboard controls remain protected and were not rerun.
- **M9-UX-R07: protected nonblocking improvement.** The existing Apply word-wrap at 320 remains visible below the changed controls. This revision does not claim to fix it or broaden mobile acceptance.
- **M9-UX-R04 and R06: protected prior dispositions.** The bounded pass establishes no recurrence requiring reopening them.
- No new M9-UX-R08 finding was required.

This is not a full keyboard-accessibility pass: main reordering has no keyboard route in the accepted revision. That changed capability is disclosed rather than carried forward from r5b.

## Protected evidence and handoff

The [r5b lifecycle, data and recipe acceptance](r5b-report.md) remains protected under the supplied unchanged-model/fixture contract. This review did not repeat the full responsive matrix, scientific checks, recipe engine illustrations or production integration. It sampled only the agreed laptop and narrow layouts and the adjacent state transitions affected by these controls.

The frozen owner-facing README and vision text reflect the compact key controls, pointer-only main reorder, native keyboard deletion, custom-key seed/retention rules and standalone Prepare link. They retain the finite Slice 1 and deferred production boundaries.

Final visible Group evidence shows the exact r6 build still reachable. The operator reports no error/warning console entries, light mode retained and viewport override cleared with `reset()`. The existing owner session was not reset or replaced. No uploads, downloads, data generation or production actions occurred.

Owner route: open the [frozen prototype](http://127.0.0.1:7491/), follow **Edit grouping step in Prepare**, use the inline Add row, drag a key and remove it with its own trash button. On Group, **Choose display keys** begins with the applied main keys and leaves subsequent checkbox edits as a separate draft.

**The exact r6 candidate is ready for owner direction. Stop at that gate.** Preserve the frozen server for a fresh owner session and retain the evidence before clearing temporary files.

Evidence: `/private/tmp/llw-m9-r6-review/`, including captures 01–24, `actions.md`, geometry and review contract. Separate records: [programmer checks](r6-programmer-checks.txt), [source audit](r6-source-audit.json), [candidate identity](r6-candidate.json).
