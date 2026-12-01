m9_core_fixtures <- function() {
  fixture <- "dev/fixtures/melidos-iztech-light-glasses-1minute.rds"
  all_data <- dplyr::ungroup(readRDS(fixture))
  ids <- sort(unique(as.character(all_data$Id)))
  three <- all_data[all_data$Id %in% head(ids, 3L), , drop = FALSE]
  single <- three[as.character(three$Id) == ids[[1L]], , drop = FALSE]
  record <- function(data, label, id, synthetic = FALSE) new_dataset_record(
    data, label, new_source_manifest(if (synthetic) "synthetic" else "offline-fixture",
      original_filenames = if (synthetic) character() else basename(fixture),
      hashes = if (synthetic) character() else sha256_file(fixture),
      source_timezone = attr(data$Datetime, "tzone")), id = id)
  boundary <- data.frame(Id = c("A", "A", "B", "B", NA, " ", "A", "A"),
    Datetime = as.POSIXct(c("2024-12-31 23:30:00", "2025-01-01 00:30:00",
      "2025-03-30 00:30:00", "2025-03-30 01:30:00", "2025-01-01 12:00:00",
      "2025-01-01 12:01:00", NA, "2025-10-26 01:30:00"), tz = "UTC"),
    MEDI = c(1, 2, NA, 4, 5, 6, NA, 8))
  attr(boundary$Datetime, "tzone") <- "Europe/Berlin"
  list(record(three, "IZTECH · 3 participants", "dataset_m9three"),
    record(single, "IZTECH · 1 participant", "dataset_m9single"),
    record(three[FALSE, ], "Empty prepared dataset", "dataset_m9empty"),
    record(boundary, "Synthetic · missing keys and calendar boundaries", "dataset_m9boundary", TRUE))
}
