# Synthetic scientific fixtures are created only in R. Complete real recordings
# reuse the Slice 2 fixture; no external data access occurs.
m9_hour_record <- function() {
  raw <- data.frame(Id = "A", Datetime = as.POSIXct("2026-01-05", tz = "UTC") + 0:1439 * 60,
    MEDI = 100, file_group_id = "synthetic:A")
  raw$MEDI[10 * 60 + 16:60] <- NA_real_
  raw$MEDI[11 * 60 + 31:60] <- NA_real_
  record <- new_dataset_record(raw, "Synthetic · hourly coverage recipe",
    new_source_manifest("synthetic", source_timezone = "UTC"),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()), id = "dataset_m9hours")
  context <- preparation_context(record, raw)
  recipe <- new_recipe(list(
    new_preparation_step("grouping", list(action = "add", keys = "local_hour"), context),
    new_preparation_step("coverage", list(variable = "MEDI", minimum = 50,
      basis = "observed_group"), context),
    new_preparation_step("grouping", list(action = "remove", keys = "local_hour"), context)))
  record <- preparation_stage_recipe(record, recipe, preparation_binding(record, record$recipe))
  record$source_manifest$details$showcase_note <- paste(
    "Synthetic one-day example: 10:00 has 25% coverage; 11:00 has exactly 50%.",
    "The starting recipe groups by hour, requires 50% of the observed rows, then regroups by day.",
    "Its initial preview retains 1,380 rows. Edited recipes are assessed in the preview below.")
  record
}

m9_prepare_fixtures <- function() {
  source("dev/grouping-core/fixtures.R", local = TRUE)
  core <- m9_core_fixtures()
  core <- lapply(core, function(record) {
    record$analysis_settings$initial_grouping <- new_grouping_spec()
    record
  })
  # The missing-key boundary fixture is for the grouping core. Prepare's
  # canonical timestamp contract excludes missing timestamps.
  list(m9_hour_record(), core[[1L]], core[[2L]], core[[3L]])
}
