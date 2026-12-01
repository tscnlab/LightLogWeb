# Slice 4 owner checks

Open the temporal showcase at the owner URL recorded in `handoff.json`.
Its initial recipes are saved previews; Apply publishes them to Group and
Metrics. Plot defaults retain a separate Apply button.

1. **Recording days on IZTECH.** Select the saved Group observations step and
   choose Edit. Change the start from 06:00 to 12:00, save, and inspect the
   preview. All 27,360 rows remain. Apply, then compare Group and Metrics.
2. **Clock changes.** Select Synthetic · 25-hour day. The starting hourly recipe
   has 25 groups. Change its interval to 30 minutes and save: 50 groups, with
   both repeated 02:00 hours distinct. Zero minutes should show an error.
   The 23-hour and half-hour examples exercise the other clock-change cases.
3. **Windows across midnight.** The starting 22:00–06:00 recipe has four groups
   over two days. Inside spans midnight; Outside observations remain. Try an
   equal start/end to see validation, then restore a valid end.
4. **Solar periods.** Use Synthetic · consecutive solar periods. Review the
   location and depression fields, then try a different calendar timezone.
   Removing Participant still leaves periods qualified by recording identity.
   The polar example displays Unknown periods while retaining all observations.
5. **Plot defaults.** After applying a main grouping, Choose display keys starts
   from that grouping. Deselecting and reselecting a key keeps its copied settings.
   Follow main grouping tracks later main edits. Use Apply plot default to publish.

The historical midnight example starts with valid Local hour grouping. Time
interval in its prepared calendar rejects the nonexistent midnight; choosing
UTC provides a valid alternative. The comparison chart remains available.

This is a development composition. Visualize and Metrics show applied grouping
context. Other grouping keys and production integration remain later slices.
