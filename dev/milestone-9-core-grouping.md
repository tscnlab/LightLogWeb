# Milestone 9, Slice 2: core grouping contract

Status: implemented. On 2026-11-24 the owner approved closure after two final
corrections: space below Prepare's Apply header and simpler plot preferences.
The owner then clarified that plotting must retain one Apply button, with no
Restore or Undo. This supersedes R4's immediate-setting interpretation.
The exact final build and independent closure
review are recorded in `grouping-core/handoff.json`. The R3 review and its
three closed findings remain in `grouping-core/review/r3-report.md`.
The owner authorized Slice 3 after this correction on 2026-11-24.
Slice 1 owner acceptance remains closed at `m9-s1-r6-c3e0bf0086c4`.
Its frozen source and owner session on port 7491 remain unchanged.

## Scope

This slice replaces finite recorded lookups with reusable R definitions and
computed grouping of prepared observations. The retained `grouping_app()` runs
the module in a Prepare / Group / Visualize / Metrics shell. The final-group
editor is an isolated adapter with Save, preview, Apply, discard and recipe Undo;
it reuses the actual Milestone 8 sortable and editor controls. Attaching group
operations to the ordered Prepare executor is Slice 3, not a claim of this build.
Visualize and Metrics show their applied grouping context, not analysis engines.

Implemented keys are Participant, Local date, Weekday/weekend, Day of week and
ISO calendar week. Initial main keys are Participant + Local date; the plot
default is Participant. Every key is optional. Zero selected keys pools retained
rows into one group; zero rows always means zero observed groups.

## Data and definition contract

- Definitions have version 1, ordered unique semantic keys and a timezone.
  `prepared` resolves to the POSIXct timestamp column's explicit Olson timezone.
  An explicit Olson override is supported by the R contract. The showcase uses
  prepared timezones and does not yet expose timezone policy controls.
- Weekday labels are stable English Monday through Sunday. Weekends are Saturday
  and Sunday. ISO weeks include the ISO week year, including December/January
  boundaries. DST changes are interpreted as local dates of absolute instants.
- Missing or blank participant IDs are retained as missing keys, distinct from
  any actual character ID. Missing timestamps produce missing calendar keys.
  Missing-key groups include all matching rows. Unknown identities can represent
  different people; the interface explicitly warns about pooling those rows.
  Known-value counts exclude missing keys; group counts include observed missing
  combinations. Participant-day counts require a known participant and date.
- No unobserved factor levels or Cartesian combinations are invented. Original
  values, row order and raw/prepared payloads are unchanged. A downstream grouped
  view uses collision-safe generated columns and an explicit key-to-column map.
- Grouping performs no filtering, averaging or measurement imputation. It reports
  row counts, distinct values, cumulative observed groups, participant-days,
  date range and missing numeric values.
- Coverage and observed duration are not inferred from a group's first and last
  timestamps or row count. The interface says: “Coverage requires an intended
  recording window. Grouping alone does not define one.” Intended-window and
  epoch ownership belong to the ordered filtering contract in Slice 3.

## Ownership and references

The main form, saved preview and applied main definition are separate. Save
updates the preview; Apply publishes only a matching saved preview. Undo restores
a prior saved grouping and requires Apply before changing metric groups.
Plot choices update a clearly labelled preview. A single Apply plot default
button publishes them to Visualize and serialized settings; until then those
surfaces retain the applied preference. There is no plot Restore or Undo.
Plot edits and Apply never modify the main form, saved preview,
applied main, recipe history or preparation notice.
Entering custom display mode seeds from applied main, including its nesting
order. Tab and dataset returns retain both draft and applied preferences; deliberately leaving and
re-entering custom mode seeds again from applied main.

Per-dataset state is session-local. Dataset changes replace dynamic input
generations so delayed actions from another dataset cannot modify the current
one. Changed prepared content preserves main edits and plot preferences but invalidates
the saved preview until it is refreshed. Downstream applied definitions resolve
against current prepared content, producing new content-bound references.

Calculation references bind dataset identity, raw checksum, prepared payload
checksum, recipe fingerprint, definition version, canonical key set and the
effective calendar timezone. Key-order-only edits change the presentation
reference, not the calculation reference. Plot edits do not change the metric
reference. Changes to prepared values do change both applicable references,
even when the resulting group counts happen to match. Display-name-only changes
do not change these references. Participant-only and pooled definitions do not
depend numerically on a calendar timezone.

Applied main and plot settings round trip through validated, bounded JSON without
executable code or serialized R payloads. The Development panel exposes the JSON,
round-trip result and content references. There is no transfer UI in this slice.
Editor state is serializable within R; it is not part of the public JSON format.

## Fixtures and review

The main fixtures retain complete recordings for IZTECH S001–S003 and S001 alone
from `dev/fixtures/melidos-iztech-light-glasses-1minute.rds`. Source SHA256:
`939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`.
Source provenance is in `dev/fixtures/README.md`. No data are fetched or installed.
An empty prepared subset and a clearly labelled eight-row synthetic boundary
fixture cover empty data, missing keys, missing measurements and DST/year edges.
They do not stand in for real recording evidence.

Run the showcase from the repository root with the existing renv library:

```sh
RENV_CONFIG_SANDBOX_ENABLED=FALSE Rscript dev/milestone-9-core-grouping-app.R 7492 m9-s2-working
```

The independent review used a frozen copy with a distinct build ID and port.
It covered real computed counts, optional Participant, empty grouping,
inline Add and per-key trash, drag reordering, Save/Apply/Undo, plot custom seeding,
dataset switching, missing/empty states, and narrow layouts. Main key reordering
remains grip-only as directed in Slice 1; native delete controls support keyboard
activation. This limitation is not a claim of full keyboard conformance.
