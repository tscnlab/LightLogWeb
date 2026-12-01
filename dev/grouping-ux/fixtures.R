m9_editor_fixtures <- function() {
  source("dev/grouping-temporal/fixtures.R", local = TRUE)
  source("dev/grouping-other/fixtures.R", local = TRUE)
  temporal <- m9_temporal_fixtures()
  other <- m9_other_fixtures()
  real <- temporal[[1L]]
  if ("MEDI" %in% names(dataset_prepared_data(real))) real$analysis_settings$primary_variable <- "MEDI"
  real$source_manifest$details$showcase_note <- "Recording days start at 06:00. Show groups colors the preview and compares membership before and after the recipe. Try the gear, Save, then inspect the change. Remove / Set / Add changes how this step uses the entering keys."
  combined <- m9_other_stage(other[[3L]], new_grouping_spec(c("participant", "interval", "category"),
    temporal = list(interval = list(minutes = 60)),
    other = list(category = list(columns = c("asleep", "indoors"), include_unused = FALSE))),
    "Each key owns its settings. Try Time interval and Categories, then add Clock window. Settings stay with their key; Save updates the preview and Apply publishes the recipe.")
  combined$display_name <- "Synthetic · several keys together"
  solar <- m9_temporal_stage(temporal[[7L]], c("participant", "photoperiod", "photoperiod_counter"),
    temporal = list(solar = list(latitude = 48.1, longitude = 11.5, depression = 6)),
    note = "Both solar gears open the same shared location and depression settings. Change one value and both row summaries update. The settings dialog lists the affected keys.")
  solar$display_name <- "Synthetic · shared solar settings"
  repeated <- data.frame(Id = "A", Datetime = rep(as.POSIXct("2026-01-05 00:00:00", tz = "Europe/Berlin") +
    seq(0, 7) * 600, 2), MEDI = c(10, 20, 50, 20, 10, 100, 40, 20, 30, 50, 20, 30, 10, 20, 70, 50),
    file_group_id = rep(c("one", "two"), each = 8),
    activity = c("asleep", "awake", "asleep", "awake", "asleep", NA, "awake", "asleep",
      "awake", "asleep", "awake", "asleep", NA, "awake", "asleep", "awake"))
  repeating <- new_dataset_record(repeated, "Synthetic · repeated and overlapping groups",
    new_source_manifest("synthetic", source_timezone = "Europe/Berlin"),
    analysis_settings = list(primary_variable = "MEDI"), id = "dataset_m9repeat")
  repeating <- m9_other_stage(repeating, new_grouping_spec(c("participant", "category"),
    other = list(category = list(columns = "activity", include_unused = FALSE))),
    "Two recordings share timestamps and alternate asleep/awake, including unknown values. Compare Only step 2 to see Local hour split the existing categories. Select a group to highlight its repeated occurrences.")
  ctx <- preparation_context(repeating, repeated)
  add_hour <- new_preparation_step("grouping", list(action = "add", keys = "local_hour"), ctx)
  repeating <- preparation_stage_recipe(repeating, new_recipe(c(preparation_saved_recipe(repeating)$steps,
    list(add_hour))), preparation_binding(repeating, repeating$recipe))
  many <- data.frame(Id = "A", Datetime = as.POSIXct("2026-01-05", tz = "Europe/Berlin") + seq(0, 4319) * 10,
    MEDI = 100 + sin(seq(0, 4319) / 100) * 90, file_group_id = "one")
  dense <- new_dataset_record(many, "Synthetic · many short groups",
    new_source_manifest("synthetic", source_timezone = "Europe/Berlin"),
    analysis_settings = list(primary_variable = "MEDI"), id = "dataset_m9many")
  dense <- m9_temporal_stage(dense, c("participant", "interval"), list(interval = list(minutes = 1)),
    note = "4,320 observations and 720 minute groups. The measurement line is sampled; group density uses every timestamp. Search a group number to highlight its full membership without a long legend.")
  source("dev/grouping-ux/column-fixtures.R", local = TRUE)
  metadata <- metadata_explorer_fixture_records("tests/testthat/fixtures/milestone-7", include_absent = FALSE)[[2L]]
  metadata$display_name <- "IZTECH · stored participant metadata"
  metadata <- m9_other_stage(metadata, new_grouping_spec(),
    "Stored Milestone 7 IZTECH example: 192 observations with participant age/sex, device details and location coordinates. This is a short excerpt of the public dataset, using its original values and coding. Add metadata under Work on measurement values; search participant_sex or participant_age. The original source and attribution are retained in Development.")
  list(metadata, real, m9_column_fixture(), combined, repeating, dense, temporal[[2L]], solar, other[[2L]], other[[4L]], other[[8L]], other[[9L]])
}
