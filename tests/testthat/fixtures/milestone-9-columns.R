m9_column_fixture <- function() {
  raw <- data.frame(Id = rep(c("P1", "P2"), each = 48),
    Datetime = rep(as.POSIXct("2026-03-20", tz = "Europe/Berlin") + seq(0, 47) * 1800, 2),
    MEDI = rep(c(0, 5, 50, 250, 100, 10), 16), temperature = rep(c(20, 21), 48),
    file_group_id = rep(c("F1", "F2"), each = 48),
    state = rep(c("indoors", "outdoors"), each = 24, length.out = 96),
    date.for.photoperiod = "user column")
  source <- new_metadata_source_namespace("study", "Example study", "synthetic", records = list(
    core_metadata = list(participants = data.frame(participant_internal_id = c("P1", "P2"),
      participant_sex = c("female", "male"), cohort = c("Morning", "Evening")),
      devices = data.frame(device_internal_id = c("L1", "L2"), device_model = "Example logger")),
    dataset_inventory = data.frame(dataset_id = c("D1", "D2"),
      latitude = c(48.14, 60.17), longitude = c(11.58, 24.94), timezone = "Europe/Berlin"),
    relationship_context = new_metadata_relationship_context(
      file_groups = data.frame(file_group_id = c("F1", "F2"), Id = c("P1", "P2"),
        participant_internal_id = c("P1", "P2"), dataset_internal_id = c("D1", "D2"), device_internal_id = c("L1", "L2")),
      datasets = data.frame(Id = c("P1", "P2"), participant_internal_id = c("P1", "P2"), dataset_internal_id = c("D1", "D2")))))
  new_dataset_record(raw, "Synthetic · variables and metadata",
    new_source_manifest("synthetic", source_timezone = "Europe/Berlin",
      details = list(showcase_note = "Work on measurement values: choose variables, add photoperiod from two recording locations, or search for cohort in metadata. Save to preview, then Apply. The original date.for.photoperiod column is intentionally present.")),
    metadata_bundle = new_metadata_bundle(list(study = source)),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()), id = "dataset_m9columns")
}
