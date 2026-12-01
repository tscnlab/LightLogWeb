# Historical Slice 6 owner checks

Accepted on 2026-12-01. The owner authorized milestone closeout, shutdown,
commit and push. No new owner review is pending. All milestone servers have
been stopped; final production verification is in `review/final-integration/`.
The checklist below records the accepted review journey.

1. The preloaded **IZTECH · stored participant metadata** example has matched
   participant age/sex, device details and coordinates. Add a step under **Work
   on measurement values → Add metadata**. Search `participant_sex` or
   `participant_age`; the output name follows that field. Try a custom name,
   Save and Apply. After saving `country`, select `participant_sex` for the next
   step: the name must become `participant_sex`. A custom name stays when reopening
   its saved step but changes when you deliberately select a different field.
   This is the short stored public excerpt, not a full recording.
2. In **IZTECH · 3 participants**, open **Comparison and day**. Change the
   participant and date, including two quick changes. The controls and totals
   remain visible while the plot updates. The group strip now precedes the
   Source/After summary cards, and the preview pills have no divider beneath them.
3. In **Synthetic · variables and metadata**, add Choose variables with
   **Drop everything unnecessary**, then Add photoperiod using metadata, then
   Add metadata with `cohort`. The recipe retains 96 rows while variables change
   7→4→8→9. The summary lists five added and three removed variables.
4. At the stacked layout (around 885px viewport width), select a recipe step.
   Its action strip has two columns: category/gear, arrows, then trash/enabled.
   Narrow recipe rails keep one column. The category icon remains the drag handle.
5. Save refreshes the preview; Apply publishes it. Variable totals explicitly
   describe the whole recipe even when the plot shows only one step. The prepared
   count in the dataset header changes on Apply, while the source count stays fixed.

This is the reviewed Slice 6 prototype revision. Production integration and
final Slice 6 closure follow owner acceptance. Only-step color wording remains
an integration follow-up.
