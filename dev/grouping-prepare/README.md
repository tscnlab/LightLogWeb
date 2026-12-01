# Grouping in Prepare showcase

Milestone 9 Slice 3 uses the existing Prepare recipe editor and executor.
The implementation contract is in ../milestone-9-prepare-grouping.md.

Run from the project root with the existing renv R library:

```sh
Rscript --vanilla dev/milestone-9-prepare-grouping-app.R 7501 m9-s3-working
Rscript --vanilla dev/grouping-prepare/verify.R
```

The starting synthetic recipe is saved but unapplied:

1. Add Local hour to Participant + Local date.
2. Coverage: 50%, Whole observed group, Automatic sampling interval.
3. Remove Local hour, returning to Participant + Local date.

The preview retains 1,380 of 1,440 rows. The 10:00 hour has 25% availability and
fails; 11:00 has exactly 50% and passes. Apply publishes the final daily grouping
to Group and Metrics. Visualize uses its own plot default and single Apply button.

Edit Coverage and open Advanced: sampling interval. Automatic is the default.
Choose Set manually and enter 60 seconds, then Save changes and preview: the
result remains 1,380 rows. Invalid intervals cannot be saved. Duration thresholds
use the entered interval; percentage on observed rows stays the same because
both numerator and denominator use that interval. Both modes remove singleton
groups. Including-gaps bases use a temporary full-day grid; observed bases use
only rows reaching the step. No separate Group coverage operation remains.

To inspect order, move the final regrouping above Coverage: it now tests the
whole day and retains 1,440 rows. Restore the original order. For a subsequent
daily 94% check against a complete day, first add Gaps after regrouping using
60 seconds and complete-day bounds, then Coverage. Availability is then
1,350 / 1,440 minutes, or 93.75%, so the day fails. Gaps preserves missing time
while its inserted NA rows remain. It does not restore removed measurements.

An empty preview cannot be applied; use the existing recipe Undo, edit, disable
or remove controls to recover. The banner explicitly describes the starting
recipe; current preview and step reports show results after edits.

The real fixture retains three complete IZTECH participant recordings.
Participant + Local date produces 19 groups across 3 participants and 13 dates.
Removing Participant combines those into 13 date groups without filtering or
averaging. Empty Set pools all rows.

Production integration and other advanced temporal keys remain later slices.
The three measurement extensions requested on 2026-11-25 are deferred until
Milestone 9 formal completion, as recorded in project-plan.md.

Review identity, checks and acceptance status are in handoff.json and review/.
Earlier frozen candidates and historical reports are preserved.
