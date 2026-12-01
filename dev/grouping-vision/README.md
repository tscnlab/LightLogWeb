# Grouping vision development shell

Milestone 9, Slice 1, accepted by the owner and closed on 2026-11-23.
The [vision and six-slice plan](../milestone-9-vision.md) describe the current
accepted workflow and future implementation. The visual implementation is
provisional; the owner asked to resolve it in the implementation slices.
Slice 2, the core grouping contract, is next in the plan.

Group is an overview, with a link to the grouping step in Prepare and a plot
default selector. Main grouping initially uses Participant + local date;
plots initially use Participant. All keys are optional, including Participant.
The editor retains its current grouping. No hierarchy preset is required.

The step uses Prepare's shared lifecycle: edit keys, **Save changes and preview**,
then **Apply** the matching recipe preview. **Discard changes** restores the saved
step. **Undo recipe edit**, under Recipe actions, changes the saved recipe and
refreshes its preview without immediately changing applied groups. Plot settings
remain separate. There is no second set of grouping-specific lifecycle controls.

The editor reuses Milestone 8's actual `preparation_recipe_choices_ui()` helper,
its existing grip styling, and the already installed `sortable` 0.6.0 package.
Drag a grip to reorder keys. Each key has a named trash button; the Add key
button sits beside its selector. The selected-key action row is removed.
Participant can move, be removed and be added again. An empty list pools all
observations. No bespoke JavaScript, package installation or production edit
is involved. Main-key reordering now requires a pointer; deletion remains
keyboard-operable. The isolated synthetic recipe retains Earlier/Later.
Choosing custom display keys starts from the applied main grouping. Subsequent
checkbox edits survive tab returns and dataset switches. Deliberately leaving
and re-entering custom mode seeds it from the applied main grouping again.

## Run

From the repository root, using the existing project R library:

```sh
RENV_CONFIG_SANDBOX_ENABLED=FALSE Rscript dev/milestone-9-grouping-app.R 7491 m9-s1-r6-c3e0bf0086c4
```

The per-process renv option avoids its library sandbox lock; it does not change
Codex permissions or install packages. The app uses existing local assets and
a temporary Sass cache. See `handoff.json` for the latest accepted frozen build;
the accepted candidate is `m9-s1-r6-c3e0bf0086c4` at
[the reviewed showcase](http://127.0.0.1:7491/?session=owner-reviewed-r6).
The [independent final report](review/r6-report.md) accepts this exact build for
owner direction using the disclosed reviewer-directed, operator-assisted method.
The owner subsequently accepted the slice, with final visual implementation
explicitly deferred to implementation.
The old move-button focus finding is superseded by removing that row; main
reordering now uses grips only. Keyboard deletion recovers locally on the next
Tab. Narrow Apply-label wrapping remains a nonblocking improvement. Previous
review reports apply only to their named sources.

## Review route

1. On **Group**, inspect 19 main groups and 3 plot groups. The main groups contain
   3 participants and 13 distinct dates, with 7 + 6 + 6 participant-days.
2. Open **Edit grouping step in Prepare**. Remove Participant. The form is dirty;
   the recipe preview stays at 19 groups until **Save changes and preview**.
   Save shows 13 date groups. **Apply** makes those the groups used by metrics.
   The plot default remains 3 participant groups.
3. Add Participant again using the inline Add row. Drag its grip to change
   position, then remove a key by its own trash button. Save, Apply, and recipe
   Undo retain their ordinary Prepare roles.
4. Add Weekday/weekend and retain local date to keep daily units for later
   daily-result averaging. An empty key list intentionally pools all rows.
5. On Group, choose Follow main grouping or Choose display keys. Custom display
   keys preselect the applied main grouping and are all optional. Applying a plot rule cannot save or apply an
   unfinished Prepare form. Switch datasets and back to check retained state.
6. Expand **Explore grouping between preparation steps**. This synthetic example
   is separate from the real dataset. At 50%, hour → filter → day retains 2,820
   rows. Move coverage after day regrouping: 2,880 survive. Exactly 50% passes.
   At 100% in that order no rows survive. Reordering uses the M8 sortable list.

Key order changes nesting, whereas recipe order can change filtering. Regrouping
never restores removed rows or changes the intended coverage denominator.
This is a finite Slice 1 shell using accepted Prepare UI helpers. The production
recipe executor, actual charts, metric values and daily-result averages remain
outside this accepted vision slice. Later implementation remains subject to its
own checks, independent review and owner acceptance.

## Reproduce recorded previews and focused checks

```sh
Rscript --vanilla dev/grouping-vision/build-previews.R
RENV_CONFIG_SANDBOX_ENABLED=FALSE Rscript dev/grouping-vision/check-prototype.R
```

All analytical derivation and verification use R. The real preview covers the
complete selected recordings; the synthetic illustration is explicitly named
and never substituted for real-data results. The source has no missing MEDI or
absent timestamp minutes, so no production gap-handling claim follows from it.

The complete r4/r4b browser evidence is retained in
`review/r4-r4b-review-evidence.tar.gz` so the reports remain auditable if the
temporary review directories are cleared.

The r5/r5b review evidence is retained in
`review/r5-r5b-review-evidence.tar.gz`. Both frozen candidates passed 395 focused
assertions and constructor smoke checks. No runtime file changed after r5b
acceptance; only handoff documentation was finalized.

The r6 focused evidence is retained in `review/r6-review-evidence.tar.gz`.
The exact frozen candidate passed 403 assertions and constructor smoke. The
independent review accepted the four requested changes using ordinary UI
journeys at 1366×768 and 320×800. Broader production verification remains
deferred. The old r5b owner session and its draft were preserved.
