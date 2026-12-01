# Milestone 9 · Slice 5: other grouping keys

Authorized by the owner on 2026-11-26. Build a runnable Prepare/Group showcase;
independent review precedes owner handover. Closed on 2026-11-30 after the owner accepted R6 and requested removal of the separate Recording option. Frozen R7 implements that cleanup; its independent review accepted closure.

## Contract

- Source dataset uses row provenance when present. A single-source record may
  supply its source identity only when row provenance is absent. Combined or
  incomplete provenance stays Unknown.
- New steps use Categories to select recording identifier columns. The separate Recording option is removed. Legacy saved Recording uses source, participant and file_group_id, or file.name only when
  the file_group_id column is absent. Missing components stay explicit; unknown
  buckets may pool distinct recordings. No participant-only recording inference.
- Numeric bins use one selected numeric variable at the recipe position and one
  or more strictly increasing finite cut points. Intervals include their lower
  bound and exclude their upper bound. Outer intervals retain values below and
  above the cuts. NA/NaN, negative infinity and positive infinity remain separate
  from finite bins. Settings JSON stores cut points as decimal strings with 17 significant digits to preserve double precision. Effective units
  are shown; conflicting/incomplete known units block binning without conversion.
- Owner revision, 2026-11-30: one Categories key accepts multiple character,
  factor, logical or numeric 0/1 columns. Each selected combination is a group.
  Actual labels, blanks, FALSE/0 and missing values remain distinct. Selecting
  a flag does not filter observations. Separate Attached states controls are
  removed; existing state columns use this same selector.
- Observed combinations are the default. Optional Keep unused factor levels
  expands stored factor levels within observed joint combinations of all other
  keys and selected nonfactor columns. Multiple factors create a full product,
  including unobserved combinations even if each individual level was observed.
  Character/logical/0-1 domains stay observed-only. Ordinary NA remains where
  observed; an explicitly stored NA factor level expands like other levels.
  Zero remaining rows means zero groups. A conservative preallocation bound
  rejects more than 50,000 possible groups with a named error; no truncation.
- Empty groups have zero row indices and are reported separately from observed
  groups. Row-count range/median summaries include their zero sizes. They create
  no observations, participants, dates, missing measurements or metric zeros.
  Preparation operations act on observed groups; empty group metadata is
  refreshed afterward. Full metric calculation remains outside this slice.
- Each definition supports one Numeric bins and one Categories key. Arbitrary
  category recoding, interval attachment and
  metadata enrichment are outside this slice.

Version 4 stores categorical columns and the empty-factor policy. Legacy v3
definitions remain readable. Their category/state columns consolidate at the
earliest original key position, deduplicate and default to observed-only in
the editor, grouping display and JSON output. Labels/nesting can change, row
membership is preserved. Plot copies migrate their own definition. Old relative
recipe operations retain their original backend scope; an unchanged editor
Save preserves that operation, including Remove Category after Add Attached
states. This avoids silently rewriting old recipes or Undo history.

Selectors and evaluation use the recipe prefix. Missing or incompatible columns
produce named errors, never a replacement selection. Time and value changes
refresh active grouping from the current values; filters do not restore rows.
Plot custom mode copies complete applied settings, retains the copy across
deselection and dataset returns, and requires one Apply.

Shared key descriptors carry label, option scope, help and parameter summary.
Slice 5 settings use clearly named key sections. The key-local gear, info with
pictograms and automatic Show groups preview remain required Slice 6 work in
`dev/milestone-9-integration-ux.md`.

## Verification

Pure R checks cover exact cut boundaries, precision round trips, identity
collisions, missing/nonfinite values, state overlaps, empty sources, dependency
changes, group refresh, and unchanged original rows. Reactive/browser checks
cover Save/preview/Apply, invalid recovery, plot copies and dataset returns.
Use full offline IZTECH recordings plus declared synthetic edge fixtures.
Preserve the accepted Slice 4 server and frozen sources on port 7507.
