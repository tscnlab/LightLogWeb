# Milestone 9: completed grouping journey

The owner accepted Slice 6 on 2026-12-01 and authorized milestone closeout,
shutdown, commit and push. The final implementation runs in the production
application. The exact final source, verification boundaries, independent report
and runtime cleanup are in `review/final-integration/` and `handoff.json`.

This checkpoint uses the real Prepare recipe flow. Key rows own their settings
and illustrated help. Save refreshes the recipe preview; Apply publishes it.
Recipe steps now own their edit, reorder, delete and enabled controls. Their
category icon reuses the established sortable handle. The selected step
shows its full action strip; other steps show category icon and enabled state. Remove / Set / Add
is a segmented control. The grouping summary opens after grouping edits and
otherwise starts folded; its count diagram shows cumulative observed groups.

Show groups colors the measurement preview and adds before/after membership
strips computed before line sampling. The strip has one Before and one After
row, following Comparison and day. Simultaneous groups stack within those rows;
recordings do not introduce extra rows. Both sides have searchable identities.
Selections belong to the current dataset and membership definition; changing
either clears a highlight instead of reusing its group number.
Dense displays use five-minute group counts and a bounded focus control. With
Show groups on, split panels use the same time window as the strips. Turning it
off preserves the established split timezone behavior. Stage-specific unit
labels also address M9-S5-R05.

The checkpoint narratives below preserve the accepted design history. Former
review URLs and statements about awaiting owner acceptance are historical.

Run from the package root with the existing renv library:
`Rscript --vanilla dev/milestone-9-integration-app.R 7538`.
All milestone servers were stopped at the owner's request. `handoff.json`
retains the final frozen source identity for reproducibility.
No new dependencies or bespoke browser JavaScript are introduced.

Local fixtures cover recording days, several keys together, repeated/overlapping
groups, 720 short groups, DST, shared solar settings, numeric bins, factors with
optional empty groups, unit resolution and empty data.

## Expanded Slice 6 checkpoint, 1 December 2026

The owner brought the three queued measurement operations forward into this
review. They use the existing Save, preview and Apply lifecycle:

- Choose variables offers Keep selected, Drop selected and required-only selection.
  Required variables are explained at the current recipe position, and later
  consumers are validated after edits or reordering.
- Add photoperiod uses source-qualified effective metadata coordinates, explicit
  fallback coordinates or one entered location. The public LightLogR helper runs
  on a disposable timestamp table so user columns cannot be overwritten.
- Add metadata uses the Milestone 7 source/overlay catalogue and relationship
  boundaries. Search includes all values with compact example labels. A safe
  glcdp join retains row order, unmatched NA values and column provenance.
  The search starts empty and has a clear control for another search. Effective
  edits to factor values extend the available levels while preserving unused
  levels and the original source layer.
  Nested sources without a retained inner-source discriminator remain unresolved.

Use the new Synthetic · variables and metadata example for these checks.
Original data and source metadata stay available. Effective variable metadata and
preview samples follow retained and added columns.

Participant/day changes reuse one bounded, session-owned comparison snapshot.
Changing data, recipe, comparison, focus or effective metadata invalidates it.
The current snapshot includes full group membership before display sampling.
The Show groups control has independent vertical spacing, and the strip uses
only Before and After rows from Comparison and day.

## Preview and metadata refinement, 1 December 2026

The latest review candidate keeps the preview shell stable during participant/day
updates, places the membership strip before the Source/After cards, and removes
the divider beneath the preview tabs. Variables now have source/prepared and
recipe impact summaries, including added/removed names.

The initial example is **IZTECH · stored participant metadata**, reusing the
Milestone 7 public excerpt and its original values, identities and attribution.
Add metadata suggests the raw field name whenever a different field is selected,
including after saving a preceding metadata step. A custom name stays with the
same field during layer changes, clearing/reselecting that field and reopening
its saved step. Selecting a different field replaces it with the new raw name.
This owner correction supersedes the earlier across-field name-preservation rule.
The prepared-variable total refreshes on Apply, alongside the prepared-row total.
Saving a preview leaves that committed count unchanged.
The exact candidate and independent review are recorded in `handoff.json`.


The subsequent compact-action refinement pairs the selected step's controls in
three rows on recipe cards at least 28rem wide. Narrow rails keep one column,
and unselected steps retain category and enabled state only. Available width is
the responsive proxy for avoiding a strip that dominates a short card's height.
It does not dynamically measure a 50% content-height ratio.
