# Milestone 9 Slice 4 showcase

This retained showcase composes the existing Prepare and Group modules with
live temporal grouping. The owner approved Slice 3 and authorized this slice
on 2026-11-25. The detailed contract is in
[../milestone-9-temporal-grouping.md](../milestone-9-temporal-grouping.md).

Run from the project root with its R library:

```sh
Rscript --vanilla dev/milestone-9-temporal-grouping-app.R 7503 m9-s4-working
```

The development composition uses complete offline IZTECH recordings and
explicitly labelled synthetic DST/window/solar fixtures. All synthetic values
are created in R. It makes no network request. Main grouping uses Prepare's
Save, preview and Apply; plotting retains its own single Apply. The initial
recipe on each fixture is saved but unapplied.

Useful review routes:

1. IZTECH: edit Recording day, change 06:00 to another unambiguous clock, Save,
   compare the preview, then Apply and inspect Group/Metrics.
2. 25-hour day: inspect 25 distinct 60-minute groups, including both 02:00 UTC
   offsets. Change to 30 minutes, Save, then verify 50 preview groups while
   Group still shows the last applied result. Zero minutes must fail safely.
3. Across midnight: the 22:00–06:00 Inside group crosses midnight. Outside rows
   remain. Equal endpoints must fail without replacing the saved recipe.
4. Consecutive solar periods: inspect dated day/night periods, remove the
   Participant key and check that the period's recording identity remains
   explicit. Change the depression angle or coordinates and re-preview.
5. Unavailable solar boundaries: Unknown groups retain all rows and make the
   unavailable result visible. Empty input has zero observed groups.
6. Custom display grouping copies the applied temporal settings. Follow main
   grouping tracks later main changes. Plot changes require their single Apply.

The main-group chain retains Milestone 8's sortable grips and per-key deletion.
No bespoke browser JavaScript or new dependency is introduced. Production-shell
integration remains Slice 6; subsequent measurement-value extensions remain
queued until Milestone 9 formal completion.

Current candidate identity and independent review will be recorded in handoff.json
before owner handover. Historical Slice 3's frozen build and draft stay untouched.
