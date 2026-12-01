# Milestone 9 Slice 2 R5 independent correction review

Date: 2026-11-24. Reviewer: independent task `/root/m9_vision_review`, using the active `review-shiny-ux` skill.

**Final decision: accepted.** R5 implements the owner's clarified requirement: plot choices have a preview and one Apply button, with no plot Restore or Undo. No new acceptance defect was found. The closure-document coherence check and fresh owner-entry check also pass. The Slice 2 correction is complete.

## Identity and review method

- Build: `m9-s2-r5-09964fa354db`.
- Reviewed URL: `http://127.0.0.1:7497/?session=review-s2-r5`.
- Frozen source: `/private/tmp/llw-m9-s2-r5-4q44aa90/source`.
- Source-index SHA256: `09964fa354dbdf17f5bd47fc582c6707a2c560267db62f8520957bf99c2f0170`.
- Independent checks before and after the functional pass matched all 153 indexed files, with zero mismatches. The audit is `independent-source-audit.json` beside this report.
- Evidence: `/private/tmp/llw-m9-s2-r5-4q44aa90/browser`, captures 01–20.

This was a **reviewer-directed, operator-assisted** browser pass. The programmer operated a separate review session with ordinary controls and supplied unedited JPEGs, full visible AX state, action records and measured viewport metadata. The independent reviewer inspected that evidence. The reviewer had no direct browser surface; no hidden reactive state established a UX pass. Source and test-log inspection were separate evidence.

## Accepted journeys

1. **One explicit plot Apply:** default Group shows main Participant plus Local date with 19 groups, Participant plot with 3 groups, and one disabled Apply plot default. Plot Restore and Undo are absent. Editing enables Apply, names the result Plot default preview, and warns that Visualize still uses the applied default.
2. **Draft versus applied destinations:** a saved but unapplied main Local date preview with 13 groups does not seed custom display keys. Custom starts from the applied main Participant plus Local date. Consecutively unchecking both keys creates a one-group pooled preview without another action. Visualize and visible JSON retain Participant grouping until plot Apply; Metrics remains at 19 groups (03–07).
3. **Keyboard commit and isolation:** native Space selects Local date and Enter activates the single plot Apply. Group changes to Plot default with 13 groups, the notice clears, and Apply disables. Visualize and JSON then use Local date. The displayed prepared/main references stay unchanged, and Prepare retains its saved 13-group preview awaiting main Apply (08–11).
4. **Second edit and dataset return:** a second pooled draft is left unapplied. S001 receives its own Follow main preference and Apply, producing 7 plot groups. Returning to the three-participant dataset restores the pooled draft, while Visualize still uses its previously applied 13-group Local date preference (12–15).
5. **Narrow operation and retained spacing:** at measured 320 × 800, with the sidebar closed, the single Apply is reachable and keyboard activation commits the pooled draft. Its disabled settled state is visible in the screenshot, and the final AX observation confirms Plot default with one group. Prepare's header gap and pending main preview remain intact (16–19). Desktop checks were measured at 1422 × 800. The operator reset the viewport afterward.

Capture 17 spans a render transition: its AX snapshot precedes the update while its JPEG shows the disabled button afterward. Its AX is excluded as settled-state proof. Capture 19 supplies the settled confirmation without another Apply or reload. This is an evidence-timing limitation, not an application finding.

## Protected evidence and limits

M9-S2-UX-R01, R02 and R03 remain closed. The unchanged main Save/preview/Apply/recipe Undo behavior, grouping computations, prior responsive matrix and R4 Prepare spacing remain protected. R4's immediate plot-setting interpretation is superseded by the owner's correction, not carried forward as an acceptance requirement.

The five-file diff matches the released scope; core computations, fixtures and CSS are unchanged. The exact-frozen R5 focused grouping suite reports **132 passing assertions**, including module checks. The 298 related assertions and broader fixture/constructor evidence are retained from R4; they were not rerun for this correction. The reviewer did not independently rerun scientific calculations or a full R CMD check.

Main key reordering remains pointer-only by owner direction. No theme toggle is exposed. Visualize and Metrics remain grouping-context surfaces, not complete analytical engines. Ordered preparation execution and intended-window filtering belong to Slice 3; production application integration remains Slice 6. Ordinary narrow label wrapping does not block the reviewed actions. No production-readiness or final visual-polish claim is made.

No implementation, fixture, dependency or permission setting was changed by the reviewer. No transfer was needed. The R4 owner session/source remain protected. Slice 2 closure remains authorized. The owner has now explicitly authorized Slice 3 after this correction is complete; that authorization is recorded as the next gate rather than inferred from reviewer acceptance.

## Closure and healthy entry

The stable Milestone 9 block of `project-plan.md`, `dev/grouping-core/README.md`, `dev/grouping-core/handoff.json`, and the R5 appendix in `dev/grouping-core/programmer-verification.md` agree with the frozen core contract and this review. They identify exact R5 on port 7497, the single plot Apply requirement, preserved main spacing, 132 fresh focused assertions and 298 related assertions retained from R4. R4 immediacy is explicitly historical and superseded. No contradictory current lifecycle, production-completion claim or test-rerun claim was found.

Capture 20 confirms a healthy fresh owner entry at `http://127.0.0.1:7497/?session=owner-corrected-s2-r5`, measured 1422 × 800: exact R5 identity, 27,360 rows, main 19 groups, Participant plot 3 groups, and one disabled plot Apply. The review draft was not staged as the owner's initial state.

Closure coherence passes with no correction required. Slice 2 remains closed with this correction complete. The owner's explicit authorization permits Slice 3 implementation next; its eventual handover still requires its own exact-candidate independent review.
