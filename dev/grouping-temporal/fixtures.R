# All boundary fixtures are declared synthetic. The complete IZTECH recordings
# reuse the authorized offline snapshot without new network or data access.
m9_temporal_stage <- function(record, keys, temporal = list(), timezone = "prepared", note = NULL) {
  record$analysis_settings$initial_grouping <- new_grouping_spec()
  ctx <- preparation_context(record, unserialize(record$raw_payload))
  step <- new_preparation_step("grouping", list(action = "set", keys = keys,
    timezone = timezone, temporal = temporal), ctx)
  record <- preparation_stage_recipe(record, new_recipe(list(step)), preparation_binding(record, record$recipe))
  record$source_manifest$details$showcase_note <- note
  record
}

m9_temporal_record <- function(start, end, zone, id, label, coordinates = NULL) {
  data <- data.frame(Id = "A", Datetime = seq(as.POSIXct(start, tz = zone),
    as.POSIXct(end, tz = zone) - 60, by = 60), MEDI = 100, file_group_id = "synthetic-recording")
  new_dataset_record(data, label, new_source_manifest("synthetic", source_timezone = zone),
    factual_metadata = coordinates %||% list(), analysis_settings = list(primary_variable = "MEDI"), id = id)
}

m9_temporal_fixtures <- function() {
  source("dev/grouping-core/fixtures.R", local = TRUE)
  core <- m9_core_fixtures()
  real <- m9_temporal_stage(core[[1L]], c("participant", "recording_day"),
    list(recording_day = list(start = "06:00:00")), note =
      "Full offline IZTECH recordings. The starting recipe uses recording days beginning at 06:00. Only grouping changes; all original rows remain.")
  fall <- m9_temporal_stage(m9_temporal_record("2026-10-25", "2026-10-26", "Europe/Berlin",
    "dataset_m9fall", "Synthetic · 25-hour day"), c("participant", "interval"),
    list(interval = list(minutes = 60)), note = "Synthetic clock change: this date has 25 elapsed hours. The starting 60-minute recipe produces 25 groups, including two distinct 02:00 hours with different UTC offsets.")
  spring <- m9_temporal_stage(m9_temporal_record("2026-03-29", "2026-03-30", "Europe/Berlin",
    "dataset_m9spring", "Synthetic · 23-hour day"), c("participant", "interval"), list(interval = list(minutes = 60)),
    note = "Synthetic clock change: this date has 23 elapsed hours. No nonexistent 02:00 group is created.")
  half <- m9_temporal_stage(m9_temporal_record("2026-04-05", "2026-04-06", "Australia/Lord_Howe",
    "dataset_m9half", "Synthetic · half-hour clock change"), c("participant", "interval"), list(interval = list(minutes = 30)),
    note = "Synthetic half-hour clock change: the starting 30-minute recipe produces 49 groups across 24.5 elapsed hours.")
  midnight <- m9_temporal_stage(m9_temporal_record("2018-11-03 12:00:00", "2018-11-04 12:00:00", "America/Sao_Paulo",
    "dataset_m9midnight", "Synthetic · midnight clock change"), c("participant", "local_hour"),
    note = "Synthetic historical midnight change. Local hour remains valid. Replacing it with Time interval in the prepared timezone rejects the nonexistent next midnight on 2018-11-04; choosing UTC recovers without changing observation instants.")
  window <- m9_temporal_stage(m9_temporal_record("2026-01-05 22:00:00", "2026-01-07 22:00:00", "Europe/Berlin",
    "dataset_m9window", "Synthetic · across midnight"), c("participant", "clock_window"),
    list(clock_window = list(start = "22:00:00", end = "06:00:00")),
    note = "Synthetic two-day window example. Each 22:00–06:00 window is one Inside group across midnight; Outside observations are retained separately.")
  loc <- list(latitude = 48.1, longitude = 11.5)
  solar <- m9_temporal_stage(m9_temporal_record("2026-01-05", "2026-01-08", "Europe/Berlin",
    "dataset_m9solar", "Synthetic · consecutive solar periods", loc), c("participant", "photoperiod_counter"),
    list(solar = c(loc, list(depression = 6))), note = "Synthetic Munich-area coordinates (48.1, 11.5), civil dawn/dusk. Each physical day/night period stays separate; nights span midnight. Solar grouping uses prepared timestamps.")
  polar_loc <- list(latitude = 69.65, longitude = 18.96)
  polar <- m9_temporal_stage(m9_temporal_record("2026-06-20", "2026-06-22", "Europe/Oslo",
    "dataset_m9polar", "Synthetic · unavailable solar boundaries", polar_loc), c("participant", "photoperiod_counter"),
    list(solar = c(polar_loc, list(depression = 6))), note = "Synthetic polar-summer example. Unavailable dawn/dusk boundaries produce dated Unknown solar period groups; all rows remain.")
  list(real, fall, spring, half, midnight, window, solar, polar,
    m9_temporal_stage(core[[3L]], "interval", list(interval = list(minutes = 60)), note = "Empty source. There are no observed temporal groups."))
}
