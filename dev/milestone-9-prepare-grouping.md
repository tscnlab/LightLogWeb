# Milestone 9, Slice 3: ordered grouping in Prepare

Authorized on 2026-11-24 after the Slice 2 Apply correction. Revised on
2026-11-25 at the owner's request: one Coverage operation, with an optional
manual sampling interval. Slice 3 still awaits owner acceptance.

The existing Prepare recipe editor, sortable recipe list, Save/Preview/Apply,
draft persistence, cancellation and Undo own the operations. Group remains
an applied summary with a link to Prepare and a separate single plot Apply.

- Group observations sets, adds or removes semantic keys at that recipe position.
  The initial grouping is Participant + Local date. Every key is optional.
  A new grouping form starts from the current grouping. Key nesting and recipe
  execution order are separate. Each grouping key reuses the M8 drag grip and
  Slice 2 trash button. No new browser JavaScript is introduced.
- Initial grouping belongs to the source contract. Later grouping steps cannot
  change execution of an earlier prefix. Legacy records retain their source
  grouping until an explicit grouping operation is reached.
- Local hour is a dated local hour with its UTC offset, so the repeated autumn
  hour remains separate. Other advanced temporal keys remain Slice 4.
- Coverage remains under filters. The separate Group coverage operation and its
  fixed-original-calendar engine are retired. Old development recipes using it
  receive an explicit replacement message, never a silent denominator conversion.
- Automatic remains the default and delegates to LightLogR::remove_partial_data.
  Stored automatic mapping versions 1, 2 and 3 retain their behavior, including
  legacy version 1 identity grouping. Manual interval uses mapping version 4.
  It follows LightLogR's non-NA row count times interval definition; missing rows
  contribute the same interval. Duplicate and off-grid rows count separately.
  A finite positive interval is required. No timestamp or measurement is changed.
- Daily bases subdivide the current groups by local date. Including-gaps bases
  use LightLogR::gap_handler with full.days=TRUE on a temporary view, using either
  automatic inference or the manual interval. They expand even an hourly group
  to full-day boundaries. Observed bases assess rows reaching this step.
  Original rows alone are returned, including NA rows in passing groups.
- Both interval modes remove groups with only one observation. Manual also
  removes groups containing only duplicates of one timestamp. Automatic preserves
  the installed LightLogR behavior: including-gaps coverage on duplicate-only
  groups can fail in grid generation, leaving a recoverable preview error.
  Manual interval cannot turn a singleton into full-day coverage. Temporary grids
  are bounded before expansion using the chosen interval.
- Gap filling is an explicit recipe operation when missing time must remain
  represented through later steps. Added NA rows must survive intervening filters.
  Coverage does not recover wholly removed dates or groups. Regrouping changes
  the assessment units, so its position and the coverage basis matter.
- Coverage reports show each assessed group before filtering, with available and
  missing hours, interval, percentage, and Keep/Remove/unevaluable decisions.
  Automatic reports come from the public function; manual reports come from the
  same counts that decide retention.

The retained preparation_grouping_app() composes the actual Prepare and Group
modules. It is an offline development showcase. Production shell integration
remains Slice 6. The starting synthetic recipe adds Local hour, runs Coverage
at 50% with Whole observed group and Automatic, then removes Local hour.
The 10:00 hour has 25% availability and 11:00 has exactly 50%. The preview keeps
1,380 of 1,440 rows. Moving regrouping before Coverage retains all 1,440 rows.

To assess the resulting day against 24 hours, add Gaps after regrouping with a
60-second interval and complete-day bounds, then add daily Coverage. The gap step
restores 60 explicit missing rows for the removed hour; 1,350 available minutes
out of 1,440 gives 93.75%, so a 94% threshold removes the day. This denominator
requires the stated Gaps/basis configuration. It is not a fixed source denominator.

R checks cover public Automatic parity, manual duration/percentage boundaries,
daily subdivision, interval validation and persistence, resource bounds,
singletons, duplicates, grouping order, raw immutability, and the explicit Gaps
example. Independent review precedes owner handover. Later slices and the
post-M9 measurement extensions are recorded in project-plan.md.
