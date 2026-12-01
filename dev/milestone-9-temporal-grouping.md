# Milestone 9 Slice 4: temporal grouping

Authorized by the owner on 2026-11-25 after approval of Slice 3 R4. This slice
extends Group observations in the existing Prepare lifecycle. Production-shell
integration remains Slice 6. Measurement-value add_photoperiod/add_metadata and
variable selection remain queued after Milestone 9 formal completion.

## Temporal contract

- Existing calendar keys and date/offset-qualified Local hour stay compatible.
  New versioned settings add Time interval, Recording day, Clock window,
  Day/night (solar), and Consecutive solar period. Every explicit key is optional.
- The calendar timezone is Prepared timezone by default, or one explicit IANA
  timezone selected for the grouping. This is a common analysis calendar for
  all rows, including combined sources. It changes labels, not stored instants.
  Source-zone annotations never silently select different calendars per row.
- Time interval uses an integer length of 1–1440 elapsed minutes, anchored at
  each local midnight. Start is included and end excluded. The final interval
  is clipped at the next local midnight. Labels include date and UTC offsets,
  so repeated hours remain distinct on 25-hour days; fractional DST changes are
  handled by elapsed time, not an assumed 24-hour day. Ambiguous or nonexistent
  midnight boundaries (including next midnight) are rejected with guidance to
  choose another calendar timezone. Existing Local hour remains unchanged.
- Recording day uses an explicit local start clock, initially 06:00. The label
  is the date on which that day starts, independent of the first retained row.
  Ambiguous or nonexistent boundaries on dates being assessed are rejected
  with a request to choose an unambiguous clock. No implicit DST roll is used.
- Clock window is one recurring interval, initially 22:00–06:00. Each occurrence
  is anchored to its start date. Both inside and outside rows remain explicit
  groups; no rows are dropped or duplicated. Start is included, end excluded;
  outside rows use the preceding window-start date until the next start;
  equal endpoints are invalid. Boundary clocks follow the same DST validation.
- Solar labels use LightLogR's dawn/dusk calculation and half-open Day interval
  [dawn, dusk). Positive solar depression is degrees below the horizon, default
  6. The user supplies one explicit coordinate pair for all rows. An unambiguous
  dataset-level pair may prefill the form, but is saved as explicit recipe values.
  Missing coordinates require correction before evaluation. Polar/no-transition
  dates remain Unknown solar period, with a visible count; no Day/Night guess.
  Membership uses the actual chronological dawn/dusk intervals, including events
  on adjacent calendar dates when the chosen calendar is far from the location.
- Consecutive solar periods derive physical dated day/night periods, with night
  joined across midnight. They are ordered by actual solar boundary and counted
  separately per participant/recording identity. The key explicitly includes that
  identity, even when the separate Participant key is absent. The identity is Id
  plus llw_source_dataset_id when present, plus file_group_id when present,
  otherwise file.name when present. Missing identities
  cannot define a consecutive recording and produce an actionable error. Duplicate
  timestamps share a period. Missing whole periods leave gaps in numbering rather
  than merging adjacent nights. Unknown dates have identity-qualified dated keys
  and no ordinal. Numbering restarts after an unknown/no-transition span.
  Calendar days across the span, including adjacent dates, are assessed; spans
  over ten years require a preceding date filter. Numbering starts at the first period reaching
  evaluation and can change after preceding filtering; membership uses the dated
  physical period and recording identity, never an observed state-change run.
- Temporal keys derive from timestamps reaching their recipe position, and are
  refreshed after timezone, DST, gaps or aggregation steps. Raw values are
  unchanged. Put grouping after aggregation when labels should describe the
  aggregated timestamps. No grouping key supplies a Coverage denominator.
- Saved temporal parameters travel with main grouping and plot rules. Custom
  plot keys inherit applied main settings; advanced temporal keys become display
  choices when configured in main grouping. Custom settings copy applied main
  settings when entering Custom mode; they retain those values when main changes.
  Temporarily deselecting keys retains the copied template until Custom is
  deliberately left and entered again.
  Follow main grouping tracks later settings. Plot choices retain a single Apply.

## Acceptance

Pure R checks cover legacy definitions, JSON, exact boundaries, 23/25-hour and
fractional-DST dates, clock-boundary errors, explicit shared-zone interpretation,
solar public-call parity, unknown solar results, duplicates, recording resets,
empty and singleton data, immutable rows, and grouping order around aggregation.
Reactive and visible checks cover Save/Apply isolation, form round trips, invalid
input recovery, dataset returns, plot inheritance and narrow keyboard access.
The independent reviewer reviews the frozen candidate before owner handover.

Primary solar API reference:
https://tscnlab.github.io/LightLogR/reference/photoperiod.html
