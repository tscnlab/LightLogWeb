# Programmer verification, 2026-11-23

Candidate: `m9-s1-r4-59829f187a54`.
Frozen source: `/private/tmp/llw-m9-s1-r4-mgriphwn/source`.
Source-index SHA-256:
`59829f187a545133a7fde513e91e49307203c2cfcb6005b5d628041e95c9b0ac`.

This is a revision of Slice 1 from owner feedback, with main grouping in
Prepare and Group as an overview plus plot-default control. It supersedes the
r3 linked/unlinked design. The existing r3 reports remain historical evidence
for that candidate; they are not acceptance of r4.

`Rscript --vanilla dev/grouping-vision/build-previews.R` regenerated finite
recorded real-data previews and separately labelled synthetic recipe examples.
The source checksum, R version and consequential package versions are in
`data-provenance.md` and `session-info.txt`. All analytical work used R.

`Rscript --vanilla dev/grouping-vision/check-prototype.R` passed **249 assertions**
and the constructor smoke check, both in the working tree and exact frozen
source. The checks cover 17 recorded key sets for both complete-recording
examples; row, duration and key-count agreement with source rows; 19 actual
participant-days versus 13 dates; 3 → 6 → 19 hierarchical units; separate main
and plot Apply; main inheritance and plot-only references; reorder semantics;
Undo; dataset retention; per-instance overrides; and all 18 synthetic
order/threshold combinations, including threshold equality and empty output.

The first run exposed a locale-dependent key identifier: ordinary character
sorting differed under the test locale. The key identifier now uses fixed
registry order. Recorded previews were regenerated and the complete focused
checks passed. Browser inspection found a vertically wrapping Step heading in
the synthetic recipe table; its minimum width and nowrap rule were corrected
before freezing. No analytical or reactive change followed the passing tests.

Programmer browser checks exercised initial Group summary (19 main / 3 plot),
Group → Prepare, weekday/weekend-with-date draft and Apply, retained plot default,
return to Group, synthetic hourly filtering and moving coverage after daily
regrouping. Displayed values matched the recorded R outputs. No browser console
errors or warnings were observed in that session.

Independent user-visible review is recorded separately in `review/r4-report.md`
when complete. It uses the disclosed reviewer-directed, operator-assisted
method because the independent agent has no available browser binding.

No production source, exports, package metadata, dependencies, raw input or
lockfile were changed. Full package checks were not run for this development
shell. The same unrelated app dependencies and shinytest2 remain unavailable;
none were installed. Native Shiny/bslib controls and existing assets are used.
No bespoke JavaScript or drag-and-drop dependency was added.

The operator-assisted r4 review requested one consolidated feedback correction:
accurate duplicate-key and draft-edit messages, and visible no-op/Undo feedback
on Group. The r4b follow-up adds labelled polite last-action messages on both
edit surfaces and explicit no-change, restore and reset feedback. It changes
no scientific derivation or grouping membership rule. Keyboard activation of a
move control succeeds; the dynamic list rerender briefly loses focus, with the
next Tab returning to a move control in that hierarchy. Preserved focus is not
claimed; this remains an implementation-slice improvement.

Final handoff: `m9-s1-r4b-8dd5d9c92cce`, frozen at
`/private/tmp/llw-m9-s1-r4b-kyo0kxgn/source`, index SHA-256
`8dd5d9c92cce88e6d4bd6670cb9910d7c43d4c183d804aacf193088f8f0720db`.
The exact frozen source passes the same 249 assertions and constructor smoke.
Independent operator-assisted review accepted it for owner direction, closed
R04 and retained R05 as a nonblocking focus-continuity improvement. See
`review/r4b-report.md`. Frozen source integrity was rechecked after review.
Only these handoff notes and README were updated after freezing; runtime files
are unchanged. Slice 2 and production integration remain unauthorized.

## Owner-comment revision r5, 2026-11-23

The six comments request M8 drag reuse, optional Participant, removal of the
separate grouping lifecycle and summary link, and current-grouping initialization
instead of presets. The existing M8 task was consulted read-only. `prepare-reuse.R`
sources its actual `preparation_recipe_choices_ui()` and
`preparation_editor_actions_ui()` helpers without modifying production code.
Existing sortable 0.6.0 and its bundled SortableJS 1.15.6 are reused; no package
was installed. The standard capture callback validates stable-ID permutations.
Static selected-key action buttons replace per-row dynamic buttons.

The new form/saved-recipe/applied states follow Prepare's Save, automatic
preview, Apply and recipe Undo boundary. All 32 key subsets are recorded in R,
including date-only and fully pooled groups. Participant-duration denominators
are summed when Participant is removed. All real rows and source values remain.
No production grouping engine or integration is claimed.

The project R library has R 4.6.1, shiny 1.14.0, bslib 0.11.0, dplyr 1.2.1,
LightLogR 0.10.3, testthat 3.3.2 and sortable 0.6.0. The existing renv environment
can be activated with RENV_CONFIG_SANDBOX_ENABLED=FALSE in that process.
Recorded data were rebuilt with `Rscript --vanilla dev/grouping-vision/build-previews.R`.
Focused checks ran with the existing project R library, both in the workspace
and the frozen candidate, passing 395 assertions and the constructor smoke test.
See `review/r5-programmer-checks.txt`. Input checksum and consequential data
package versions remain in data-provenance.md and session-info.txt.

Programmer browser checks: Participant removal preserves the old preview until
Save, then shows 13 local-date groups; Apply updates Group while the saved plot
rule still shows three participant groups. Re-adding Participant, grip drag,
keyboard Earlier/Later and next-Tab continuation were exercised. Independent
acceptance is recorded separately. A boundary move disables its activated
button, so uninterrupted focus is not claimed without the review's disposition.

During the independent pass, a pooled-group copy edge case was identified:
“Metrics stay separate” could be false when main grouping is pooled. The r5b
candidate changes this sentence to “Main grouping is unchanged.” R5 is kept
frozen and does not carry final acceptance across that correction.

Final r5b handoff: `m9-s1-r5b-cc29dd3115c6`, source
`/private/tmp/llw-m9-s1-r5b-233gq8od/source`, index SHA-256
`cc29dd3115c61ed9379bad9a0229e9f9017f43efc464c0f79d0745a2b3df401d`.
Exact frozen checks passed 395 assertions and the app constructor. The final
105-file source audit has zero checksum mismatches. The independent final
report accepts this build for owner direction, closes R06, and retains R05
boundary focus and R07 narrow Apply-label wrapping as nonblocking improvements.
Raw screenshots, full AX, actual viewport geometry and unsuccessful attempts
are archived in `review/r5-r5b-review-evidence.tar.gz`. Runtime files stayed
frozen throughout review. README and these handoff notes were finalized after
acceptance; production integration and Slice 2 remain unauthorized.

## R6 compact-editor refinement, 2026-11-23

Four owner comments are addressed: inline Add key, per-key native trash buttons
instead of the selected-key action row, custom display keys seeded from applied
main grouping, and removal of the Group revision label beside the Prepare link.
The M8 sortable component and capture callback remain unchanged. No bespoke
JavaScript, dependency, recorded preview or production file was added or changed.
Main-key keyboard reordering is no longer offered; synthetic recipe Earlier/Later
is retained. The old move-button focus finding is superseded by surface removal.

The existing check file passes 403 assertions, including 37 server assertions,
and the app constructor. Server checks cover targeted deletion after reordering,
stale deletion, custom preselection from applied rather than draft grouping,
intentional re-entry seeding, custom draft retention, and empty-group recovery.
These are programmer checks; independent browser acceptance is recorded separately.

Final r6 handoff: `m9-s1-r6-c3e0bf0086c4`, source
`/private/tmp/llw-m9-s1-r6-3p8qng5b/source`, index SHA-256
`c3e0bf0086c4ad3b04815004c602faab2aedfa63fd159120b090956b7ec0c3bb`.
Exact frozen checks passed 403 assertions and constructor smoke; the final
105-file audit found zero checksum mismatches. The independent reviewer accepted
the bounded changes for owner direction using recorded ordinary browser actions,
screenshots, full AX and CSS geometry. See `review/r6-report.md` and
`review/r6-review-evidence.tar.gz`. No new acceptance defect; R05 is superseded,
R07 remains nonblocking. Runtime files remained frozen; README and these handoff
notes were finalized afterwards. The old r5b owner draft was preserved.

## Owner acceptance, 2026-11-23

The owner accepted Slice 1 on build `m9-s1-r6-c3e0bf0086c4` and explicitly
deferred final visual implementation to the implementation slices. The vision
slice is closed. Slice 2, the core grouping contract, is next in the plan.
This acceptance update changes planning and handoff records only; the frozen
runtime, data, source index and historical review evidence are unchanged.
