# Milestone 9 Slice 2 R4 independent review

Date: 2026-11-24. Reviewer: independent task `/root/m9_vision_review`, using the active `review-shiny-ux` skill.

**Decision: accepted for the owner's authorized Slice 2 closure.** Both final corrections are satisfied. No new acceptance defect was found. The final closure-document coherence check and healthy owner-entry check are complete. This decision does not start Slice 3.

## Exact candidate and evidence

- Build: `m9-s2-r4-c5337ffac95b`.
- Reviewed origin: `http://127.0.0.1:7496/?session=review-s2-r4`.
- Frozen source: `/private/tmp/llw-m9-s2-r4-t2dwvr0e/source`.
- Source-index SHA256: `c5337ffac95b0f9cc1773be217fb587a30f456acd8abaf66a55ff5294eb82ee6`.
- Independent integrity checks before and after review matched all 153 indexed files, with zero mismatches. See `independent-source-audit.json` beside this report.
- Browser evidence: `/private/tmp/llw-m9-s2-r4-t2dwvr0e/browser`, captures 01–23, including 20b, plus the gap measurements.

The browser review was **reviewer-directed and operator-assisted**. The reviewer's browser inventory had no browser surface. The programmer operated a separate review session through ordinary visible controls and supplied unedited screenshots, full visible AX state and action/viewport metadata. The independent reviewer judged those artifacts. Hidden reactive state was not used to establish a UX pass. This was not direct reviewer browser control or a screen-reader audit.

## Accepted changes and adjacent journeys

1. **Prepare spacing:** the Apply header and following summary have a clear visual gap at the populated laptop and narrow layouts. Captures 03 and 16 show the saved 13-group preview awaiting main Apply; 20 shows the narrow layout. Supplemental geometry measured approximately 12.8 and 16.1 CSS pixels respectively. Save, Discard, Apply and the summary remain reachable.
2. **Immediate plot preferences:** Participant only, Follow main, custom display keys and pooled display update the visible plot context directly. The former plot Apply/Restore/Undo controls and draft wording are absent. The visible explanation accurately says plot changes take effect immediately and leave the main grouping and prepared observations unchanged.
3. **Repeat use and rapid edits:** with an unapplied local-date main preview of 13 groups, entering custom display keys seeded the applied Participant plus local-date main definition of 19 groups. Consecutive unchecks produced one pooled plot group without another action. Native Tab and Space then selected Local date, immediately producing 13 plot groups. The focused checkbox remained usable.
4. **Downstream and dataset state:** Visualize showed 13 plot groups while Metrics retained 19 main groups. The visible Development JSON and reference panel agreed, with unchanged prepared/main references. Returning between the three-participant dataset and S001 retained each plot preference. Explicit mode changes preserved the pending main preview. Applying that main preview then changed Metrics to 13 while the Participant plot preference remained at 3.
5. **Narrow use:** at measured 320 × 800, the key editor, trash controls, inline Add, Apply and status remain accessible with the sidebar closed. Group radios and immediate-change copy fit the stack. Selecting Follow main directly yielded the visible 13-group Plot default card in captures 21–22. No essential control was clipped. Ordinary label wrapping remains a minor density limitation.

The functional pass was measured at 1365 × 768 CSS pixels after calibration; initial capture 01 was 1518 × 853. These are not claimed as exact 1366 measurements. The prior accepted responsive matrix remains protected for unchanged layout. The operator reset the viewport after the pass. No theme control is exposed, so no dark-state claim is made.

## Protected findings and separate technical evidence

M9-S2-UX-R01, R02 and R03 remain closed. Rapid checkbox changes and the changed narrow surfaces were sampled again. Main Save → preview → Apply and recipe Undo acceptance remain protected. The previous plot draft/Apply/Restore/Undo contract is intentionally superseded by the owner's immediate-setting requirement.

The six changed files were inspected read-only as a separate implementation/scope review. The supplied exact-frozen R verification log reports 121 grouping assertions, 141 session-model, 79 Prepare-integration and 78 design-system assertions, plus constructor, fixture and payload checks. These are programmer computational evidence, not independently rerun calculations or substitutes for the visible journeys. Reported helper timings are not end-to-end browser performance measurements.

## Remaining boundary and next gate

Main key reordering remains pointer-only by the owner's explicit direction; native keyboard deletion is protected. Intended-window coverage and ordered preparation execution remain Slice 3 work. Full main-app integration remains Slice 6. Visualize and Metrics demonstrate grouping context, not completed exposure-chart or metric engines. This local fixture shell and the supplied offline data do not establish production readiness or final visual polish.

Capture 23 independently confirms a healthy fresh owner entry at `http://127.0.0.1:7496/?session=owner-closed-s2-r4`, measured 1422 × 800: exact R4 identity, 27,360 prepared rows, 19 main groups, 3 Participant plot groups, and the immediate plot controls. No state from the reviewer session is staged as the owner's default.

No source, fixture, dependency or permission setting was changed by the reviewer. No transfer was needed. The protected R3 owner session and earlier Slice 1 source/session were not used for this pass. Slice 2 is accepted and closed under the owner's existing authorization. No additional owner approval or later-slice work is implied.

## Closure-document coherence check

The stable Milestone 9 section of `project-plan.md`, `dev/grouping-core/README.md`, `dev/grouping-core/handoff.json`, and the final R4 section of `dev/grouping-core/programmer-verification.md` were read independently after their closure update. The unchanged `dev/milestone-9-core-grouping.md` was checked for contract consistency.

**Pass, no correction required.** The records agree on closure dated 2026-11-24, exact R4 identity and index, port 7496 and fresh owner URL, the two implemented corrections, 121 grouping plus 298 related assertions, and the independent review's operator-assisted method. They preserve historical R3 evidence and the earlier owner sessions. The immediate plot setting is distinguished from the unchanged main Save/preview/Apply lifecycle. Slice 3 remains unstarted, full integration remains Slice 6, and neither final visual polish nor production readiness is claimed. The frozen runtime was not changed by these documentation updates.
