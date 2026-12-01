# Milestone 9 Slice 1 r5b final independent UX review

**Accepted for owner direction: `m9-s1-r5b-cc29dd3115c6`.** All six owner comments are addressed within the reviewed vision scope. M9-UX-R06 is closed by visible evidence. No acceptance defect remains open. M9-UX-R05 and M9-UX-R07 remain nonblocking improvements.

Date: 2026-11-23. Ready link: [frozen r5b prototype](http://127.0.0.1:7489/).
Supplied source snapshot: `/private/tmp/llw-m9-s1-r5b-233gq8od/source`.
Supplied source-index SHA256: `cc29dd3115c61ed9379bad9a0229e9f9017f43efc464c0f79d0745a2b3df401d`.

This acceptance authorizes the owner handover only. Slice 2, production implementation, integration, commit, push and deployment remain outside this gate. Owner acceptance is still required. Any change after this exact-candidate acceptance requires proportional independent re-review before another handover.

## Method and candidate boundary

The review was **reviewer-directed, operator-assisted**. The reviewer agent had no available browser surface. The coordinator followed specified ordinary mouse/keyboard journeys on fresh dedicated tabs 11 and 12, saving unedited JPEGs, full visible AX and measured CSS geometry. The independent reviewer inspected those records. No hidden state, injected values, reactive internals or source code established the UX verdict.

At the coordinator's request, pre-freeze implementation inspection mapped scope and regression risk, including the references to existing Milestone 8 UI helpers. It was not used as proof that a user journey worked. The programmer reported consultation with Milestone 8 and reuse of its actual selection/drag component, static Earlier/Later controls, Save/Discard helper and installed sortable dependency. The visible drag, selection and lifecycle journeys were then tested independently through the operator.

The substantive r5 pass is preserved under the supplied r5b change contract: the only runtime change is the empty-plot explanation, replacing “Metrics stay separate” with “Main grouping is unchanged.” There are no supplied lifecycle, CSS, grouping-rule or computational changes between those frozen revisions. Public programmer documentation was updated. The [r5 report](r5-report.md) records its revision-required disposition and R06 reproduction.

Both exact frozen candidates passed 395 programmer assertions plus constructor smoke, separately from browser acceptance. The programmer's final source audit reports zero mismatches across all 105 indexed files in each frozen candidate. Reported versions: R 4.6.1, Shiny 1.14.0, bslib 0.11.0, sortable 0.6.0 and SortableJS 1.15.6. No package installation or production-file change formed part of this review. The operator reported healthy frozen servers and no error/warning console entries. Final r5b capture 26 remains connected with the exact visible build; light mode is restored and the operator confirms viewport reset.

## Owner comments and observed outcomes

| Owner request | Observed outcome |
| --- | --- |
| Reuse Milestone 8 drag and drop | Grip drag reorders both the main key hierarchy and the synthetic recipe. Selected items stay aligned with the moved row. Static Earlier/Later provides a working keyboard route. Actual helper reuse is separately documented by the programmer and scope inspection. |
| Participant is optional, only a default | Participant can be removed, moved to another position and added again. Removing all keys explicitly gives one pooled group. A saved main definition without Participant reaches Group and Metrics. |
| Remove grouping-specific Restore, Daily default and Undo | The old family is absent. Discard restores unsaved settings; Recipe actions contains Undo recipe edit. Undo changes the saved preview while applied groups remain unchanged until Apply. |
| Remove grouping-specific Apply main grouping | The editor uses Save changes and preview; Apply belongs to Recipe preview. Unsaved settings disable Apply and explain the prerequisite. Save alone does not publish downstream groups. |
| Remove View grouping summary | The extra editor button is absent. Ordinary app navigation remains available. |
| Remove presets and edit current grouping | No common-hierarchy preset is presented. A fresh context starts with Participant + local date; return and dataset switching retain the current form or saved preview rather than resetting it. |

Evidence: r5 01–09, 10–28 and 32–42; r5b 04, 09 and populated layout captures. The finite preview supports the stated 32 key subsets, but the browser pass exercises representative and boundary choices rather than claiming an exhaustive journey through all 32.

## Meaningful state and recovery passes

Adding weekday/weekend and dragging it between Participant and local date changes the form while the old recipe preview remains explicitly unsaved. One Save updates the preview. Group and Metrics retain the applied M0 definition with a pending-edit notice until one Apply publishes the new hierarchy. Returning preserves the edit. The populated second-edit flow remains usable. Evidence r5 03–09.

Removing Participant produces the stated 13-group preview and explains participant pooling and summed participant-time. Apply reaches Group and Metrics while the participant plot default stays separate. Empty keys explicitly preview one pooled group. The r5b settled main1/plot3 capture supplies direct evidence that main pooling does not force plot pooling. Evidence r5 10–15 and r5b 04.

Recipe Undo restores a saved 13-group preview while Group still uses the applied one-group definition. Apply publishes the restored preview. Unsaved Participant edits and saved-but-unapplied 19-group previews each survive S001 and return; Discard restores the saved step. S001 without Participant does not falsely describe multiple participants being combined. Evidence r5 20–28 and r5b 09.

Applying a plot default leaves the pending main preview intact. An explicit threshold-instance Ungrouped choice affects only that instance while Mean MEDI inherits the main grouping. Duplicate Add reports no change and does not enable Save or Apply. Same-key order Apply reports unchanged membership/result references. Evidence r5 29–38. R04's truthful action-feedback result remains protected on these changed surfaces.

The isolated synthetic example keeps its input grouping and intended-duration explanation visible. Dragging the coverage step after daily regrouping changes the recorded 50% illustration from 2,820 retained rows to 2,880. Keyboard Earlier restores the original order and 2,820 result, with focus retained. Real Group remains 19/plot3. Evidence r5 39–42. These are visible examples checked against supplied expectations, not an independent scientific recalculation or production recipe-engine validation.

## Finding dispositions

### M9-UX-R06: pooled plot explanation

**Closed in r5b.** With grouped main units, explicit pooled and custom-empty plot drafts state that the main grouping is unchanged. With fully pooled main units, Follow main before and after Apply, custom-empty and explicit pooled display all use the same true explanation. The sentence no longer contradicts the adjacent one-group main card. Evidence r5b 02–08.

### M9-UX-R05: focus when a move action becomes disabled

**Open improvement, nonblocking; narrowed by the replacement controls.** Space on Earlier moves Participant from last to middle and preserves selection and a visible button focus outline. A second Space moves it first, disables Earlier and releases focus to the web area. One Tab reaches Later locally; Space moves it back and retains focus. Evidence r5 32–36.

A future improvement should retain a clear logical focus when a move control becomes unavailable. This does not block the vision: repeated activation works while enabled, recovery is local, and no trap or unreachable action was established. It is not marked fully closed or owner-deferred. No full assistive-technology audit is claimed.

### M9-UX-R07: Apply label at small widths

**Open presentation improvement, nonblocking under the severe-failure tier.** At 320×800 and 390×800, ordinary scrolling to Recipe preview shows Apply wrapping within the word as Ap/ply or Appl/y. The button remains visible. Evidence r5b 17 and 20.

Later layout work should reserve enough width or stack the heading/action so the word remains intact, checking enabled and disabled states. No inaccessible essential control, operational collision or misleading result was established. The agreed small-width tier does not require this polish correction before owner direction.

R01–R03 retain their historical dispositions. The retired linked/relink design and its acceptance are not used as truth for this revised model.

## Responsive coverage and evidence limits

The changed populated editor was inspected at measured widths 320, 390, 768, 1024, 1366 and 2200. Small widths use the severe-failure tier; desktop widths at least 1024 must be usable. The compact matrix was agreed for this revision instead of repeating 1200/1440 samples from the broader prior task.

| Sample | Evidence and outcome |
| --- | --- |
| 320×800 and 390×800 | Keys and static move/remove controls remain accessible; Save/Discard and readiness are reachable by ordinary scrolling. Apply wrapping is R07. Evidence 16–20. |
| 320×800 synthetic controls | Selected coverage step, Earlier/Later, Restore hourly example and retained-row feedback are visible. Evidence 25. |
| 768×800 | Denser editor/preview arrangement remains usable; wide tables scroll inside their container. Evidence 21. |
| 1024×800 | Normal open sidebar, key controls and preview remain readable. Evidence 24 is exact; earlier capture 22 measured 1023 and is not used as the exact sample. |
| 1366×768 | Populated keys, preview, lower actions and synthetic controls inspected. Light/dark samples remain readable. Evidence 11–14. |
| 2200×1000 | Open-sidebar editor and preview use the available workspace; no control collision observed. Evidence 23. |

Some r5 functional captures measured 1139×640 rather than the intended laptop size. Exact later samples fill that layout boundary. JPEG backing surfaces can be larger than the CSS viewport; recorded geometry, not bitmap dimensions, defines this report.

The initial r5 drag attempt after resize/scroll did not change the list and later clicks also had no effect until Escape. Ordinary tab clicks then worked, and one grip retry from freshly observed geometry succeeded. The unsuccessful attempt is retained separately with cause unclassified. A later native multi-page scrolling call took about 276 seconds before returning. Its cause is also unclassified; the eventual connected UI establishes no observed app crash, not a proved reason for the delay.

r5 capture 17 was intermediate before a single Apply settled. It is not counted as a completed outcome; r5b 04 supplies that outcome. r5b captures 15 and 18 do not show the synthetic list despite their filenames; capture 25 is the valid small-width synthetic evidence. No pass is manufactured from unavailable or mislabelled evidence.

## Documentation and handoff

The owner-facing vision and README are coherent with optional keys, current-group defaults, the shared Prepare lifecycle, M8 UI reuse, plot independence and the isolated synthetic recipe. The map retains six total slices, with Slice 1 current. The production recipe executor, arbitrary-data grouping, generalized temporal policies, charts, metric values and daily-result summaries remain later work.

The review uses the authorized offline IZTECH complete-recording subset and S001 context. Their disclosed lack of missing MEDI and absent timestamp minutes limits any production missingness claim. No live transfer, new service or independent scientific audit occurred.

Owner route: open [the frozen prototype](http://127.0.0.1:7489/), follow **Edit grouping step in Prepare**, remove Participant, **Save changes and preview**, then **Apply**. Use the shared grip or Earlier/Later to revise the current hierarchy, and open Recipe actions for Undo. The separately labelled synthetic example demonstrates recipe order effects.

**The exact r5b candidate is ready for owner direction. Stop at this gate.** Keep the frozen server available for a fresh owner session; do not replace an owner's existing draft. Reviewer-only tabs may be closed after cleanup. Preserve raw evidence before clearing temporary directories.

Raw evidence and action notes: `/private/tmp/llw-m9-review-r5/` and `/private/tmp/llw-m9-review-r5b/`, with a durable [evidence archive](r5-r5b-review-evidence.tar.gz). Programmer checks: [r5b-programmer-checks.txt](r5b-programmer-checks.txt). Review planning and intermediate observations are in the corresponding evidence directories.
