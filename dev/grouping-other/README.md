# Slice 5 development showcase

Run `Rscript --vanilla dev/milestone-9-other-grouping-app.R 7508` from the package
root using its existing renv library. Fixtures are local; none require network.
The accepted Slice 4 build on port 7507 remains separate.

The staged recipes open in Prepare. Preview and Apply use the existing recipe
lifecycle. Group shows applied metric grouping and a separately applied plot
default. Custom plot keys copy complete settings from the applied recipe.

See `../milestone-9-other-grouping.md` for scope and exact semantics. The
key-local gear/help and Show groups preview are required Slice 6 changes.

For the reviewed frozen build, exact launch command, source index and owner URL,
use `handoff.json`. Launch from its `launch.working_directory`, not the mutable
workspace. Review evidence and verification logs are in `review/`.

Owner checks:

1. Start with IZTECH. The staged Participant + MEDI bins recipe previews 12
   groups and retains all 27,360 rows. Edit the grouping step's cut points, Save
   to update the preview, then Apply to update Group and Metrics.
2. Try “Synthetic · numeric boundaries”. Its 13 rows form eight groups with
   the initial cuts. Missing values and each infinity have distinct groups.
   Descending or duplicate cuts give a named error and preserve applied data.
3. Try “Synthetic · categories and overlapping states”. The single Categories
   selector accepts activity and multiple state columns. Check literal labels,
   missing values and TRUE/FALSE combinations. No Attached states key is needed.
4. Try “Synthetic · factor combinations”. The default is two observed groups
   from four rows. Enable Keep unused factor levels and Save: six groups appear,
   four empty, with the same four rows. Apply publishes that choice to Group.
5. In “Synthetic · filter to one source unit”, disable the source filter. The mixed
   units block binning; recipe Undo restores the valid two-row preview.
6. In Group, “Choose display keys” copies complete applied main settings. Plot
   edits require their single Apply and do not change the metric grouping.
