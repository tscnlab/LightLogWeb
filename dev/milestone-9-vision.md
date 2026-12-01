# Milestone 9, Slice 1: grouping vision

Status: owner accepted Slice 1 on 2026-11-23; vision slice closed.
Accepted build: `m9-s1-r6-c3e0bf0086c4`. The workflow and grouping direction are
accepted. The visual implementation is provisional and will be refined in the
implementation slices, as the owner explicitly requested.
Baseline: `dev`, `a13bce7`, accepted Prepare workspace. Production is unchanged.

## One main grouping, with plot display overrides

The main grouping belongs to the preparation recipe and supplies the default
analysis units for metrics. Group is an overview, with group summaries, a direct
link to edit the grouping step in Prepare, and a default display rule for plots.
It is no longer a second editor for an independent metric grouping specification.

Defaults are **Participant + local date** for the main grouping and
**Participant only** for plots. A plot can follow the main grouping, combine
across selected keys, split by additional available keys, or explicitly pool all
observations. These are display overrides on the prepared observations. They
never change preparation, main grouping or metric references. A future plot
instance may override the saved plot default. Actual aggregation within a plot
must be a separately named operation with its own weighting and missingness rules.

Prepare owns the step form, saved recipe preview, Apply and recipe Undo.
A step edit becomes a saved recipe only after Save changes and preview.
Apply publishes that matching preview. Undo recipe edit changes the saved recipe
and refreshes its preview; it does not silently change applied groups.
Group owns plot-default drafts and Apply/Undo. Applying a plot choice cannot commit an unfinished preparation
edit. Group and downstream workbenches keep showing applied main groups until
Prepare applies the new definition. Each dataset retains its own state.

## Summaries and hierarchy

The example contains **19 observed participant-day groups**: 7 dates for S001,
6 for S002 and 6 for S003. There are **3 participants and 13 distinct calendar
dates**. Marginal key counts are not multiplied: not every participant occurs on
every date. Show marginal counts, cumulative observed combinations through the
hierarchy, and the per-participant date counts alongside rows, duration,
coverage and size summaries.

An ordered list of keys makes the hierarchy explicit. The prototype supports
participant, local date, weekday/weekend, named day of week, and ISO calendar
week. Every key is optional. Participant can move to any position, be removed,
and be added again. An empty key list means all observations are pooled.
The editor starts from the grouping entering the step, initially Participant +
local date. Reopening it preserves its saved order. There is no preset picker.
Drag grips reuse Milestone 8's sortable component. Each key has a small trash
button, and Add key sits beside its selector. The standalone selected-key action
row is removed at the owner's request; main-key reordering now requires a pointer.
Native trash buttons remain keyboard-operable. Reordering the same
keys changes nesting, not group membership or numerical result references.
Removing a key combines units without aggregating observations. Adding an
already-present key is idempotent.

Entering Choose display keys preselects the applied main grouping. Checkbox
edits are retained across tab returns and dataset switches. Switching to another
plot mode and back deliberately starts from the applied main grouping again.
The Group overview's Prepare link stands alone without a technical revision label.

For daily metrics later summarized by day type, use:

`Participant → Weekday/weekend → Local date`

The recorded hierarchy has 3 participant units, 6 participant/day-type units,
and 19 daily units. Date is retained so each daily metric can later contribute
to an explicit weekday/weekend summary. Pooling all weekday observations is a
different analysis unit from averaging daily metric values. Equal-day versus
other weighting belongs to that later summary operation. Named weekdays can
likewise organize daily results without silently merging dates.

After consultation with Milestone 8, the prototype reuses its actual
`preparation_recipe_choices_ui()` helper and installed `sortable` 0.6.0 package.
Both key nesting and the isolated recipe example use the same drag component,
with separate namespaced inputs, stable IDs and exact permutation checks.
The synthetic recipe also retains its selection and Earlier/Later controls.
No new dependency or bespoke browser code is introduced. The ordinary form
Save/Discard buttons are also taken from the existing Prepare UI helper.
Grouping-specific Apply/Restore/Daily default/Undo controls and the extra
View grouping summary button are removed. Apply belongs to Recipe preview;
Undo recipe edit belongs to Recipe actions.

## Grouping inside the preparation recipe

Grouping is meaningful at the point where a group-aware operation executes.
The accepted preparation module already exposes operations using current
groups, including duration and coverage controls; Milestone 9 must provide an
explicit ordered grouping contract for those operations.

The proposed recipe operations are **set grouping**, **add keys**, and
**remove keys**. Every step records its input and output grouping, source and
prepared revisions, intended time windows, parameters, row changes and
invalidation dependencies. The final grouping is the main grouping inherited by
metrics. A grouping action alone does not filter, aggregate or modify values.
A filter or aggregation must remain a separate visible step.

For the owner's example:

1. Set groups to participant + local date + hourly interval.
2. Keep groups whose coverage is at least 50% of the intended hourly duration.
3. Remove the hour key, retaining participant + local date.

This regroups the surviving observations into days. It does not restore failed
hours, aggregate rows or reset daily coverage to 100%. Coverage denominators
retain the intended windows before filtering. A later daily-coverage rule is an
additional step. Reordering steps can change results, and must invalidate every
dependent preview and result. Grouping by an hourly interval is distinct from
pooling the same clock hour across different dates. Date, zone and offset must
prevent accidental merging of repeated DST hours.

The Slice 1 Prepare page includes an isolated synthetic demonstration: one
participant, two intended UTC days, one-minute epochs and 2,880 rows. One hour
of day 1 has 29 recorded minutes; all its other hours are complete. Every hour
of day 2 has exactly 30 recorded minutes. The remaining readings are missing.
The 50% hourly filter keeps 47 of 48 hours, removes 60 rows and retains 2,820
rows; exactly 50% passes. Grouping back to days retains those same rows. Daily
coverage is 95.83% and 50%, using the original full days. Moving the filter after
daily regrouping retains all 2,880 rows instead. All six step orders at 50%, 80%
and 100% were recorded in R; an empty result is also represented.

This example never modifies the real IZTECH data or the main-group editor.
It communicates the preparation contract without implementing a production
recipe executor in Slice 1.

## Implemented and proposed boundaries

Working in the development shell: main-group hierarchy, recorded real-data
previews for all 32 subsets of the five optional keys, including date-only and
fully pooled groups, key-count decomposition, the shared Prepare form/recipe
lifecycle, separate plot drafts/Apply/Undo, dataset retention, main inheritance by metrics, explicit
per-instance ungrouping, downstream references, and the isolated recipe sketch.

Proposed: production recipe integration, arbitrary data, hourly and recording-day
keys, cross-midnight windows, solar periods and consecutive counters, numeric
bins, categories, attached states, per-plot instance overrides, and actual chart,
metric and daily-result summary engines. No new dependency, live data transfer,
production edit, commit, push or deployment is part of this revision.

The real-data previews retain complete recordings for the first three sorted
IDs in the authorized offline IZTECH one-minute snapshot, plus an S001-only
context. No cleaning, filtering, interpolation or value changes are introduced.
The source has no missing MEDI or absent timestamp minutes, so the synthetic
recipe is explicitly separate. See `grouping-vision/data-provenance.md` for the
R commands, input checksum, versions, durations and denominators.

## Planned slices

| Slice | User-visible outcome | Important boundaries and checks |
|---|---|---|
| **1. Vision and app-context showcase, accepted** | Group overview, main grouping in Prepare, plot defaults, key decomposition, hierarchical daily keys, ordered recipe illustration | Owner accepted 2026-11-23; visual implementation provisional; finite recorded previews; no production integration |
| **2. Core grouping contract** | Serializable key definitions for participant, local date, weekday/weekend, named weekday and calendar week; main groups and plot overrides; existing Prepare lifecycle and provenance | Distinct dates versus observed combinations; key reordering versus membership; explicit pooling; missing identifiers; dataset state and references |
| **3. Grouping within Prepare** | Set/add/remove-key recipe steps around existing group-aware filters; hourly coverage example executable on prepared observations; visible rows and groups at every step | Include the minimal date-qualified hourly interval needed by the example; inclusive threshold, intended-window denominators, removed and empty units, regrouping without restoring rows, step reordering, repeat apply and stale-work cancellation |
| **4. Temporal grouping** | General interval settings, recording-day anchors, cross-midnight windows, solar labels and consecutive periods | Date/offset-aware hour identity; 23/25-hour days; mixed zones; explicit anchors; missing solar coordinates; configurable 6° depression; derivation after its preparation dependencies |
| **5. Other grouping keys** | Numeric bins, source/recording identity, categories and attached states combined with temporal keys | Units and boundaries; unknown and missing labels; overlapping states; no implicit exclusions; group warnings appropriate to the operation |
| **6. App integration and acceptance** | Accepted grouping behavior in the production Prepare and Group workspaces; inherited metric context and plot defaults; provenance and stale-result handling | Preserve accepted preparation behavior; independent numerical checks in R; repeated cross-tab and dataset workflows; responsive and keyboard review; downstream engines consume explicit references |

Slice 3 uses the smallest hourly interval definition needed for the coverage
workflow. Slice 4 generalizes temporal policies instead of blocking the core
recipe test on all solar and DST capabilities. Each slice remains runnable and
reviewable before advancing; full app integration is last. Plot and metric
engines remain in their later milestones.

## Owner acceptance and implementation follow-up

On 2026-11-23 the owner accepted this slice and explicitly deferred final visual
implementation to the implementation slices. The accepted direction includes
the Group overview, main grouping in Prepare, plotting defaults and overrides,
key-count decomposition, and ordered grouping/filtering examples.

Refine the presentation with the real implementation rather than treating the
prototype layout as final. Carry the open R07 narrow Apply-label wrapping note
into that work. The main key list's pointer-only reordering remains a documented
capability limitation for the implementation's accessibility review.

The next planned slice is **Slice 2: core grouping contract**. This closure
records acceptance and follow-up; it does not add implementation or production
integration. Each later slice retains independent review and owner acceptance.
