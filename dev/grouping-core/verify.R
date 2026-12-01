# All data checks and timings are performed in R using the project library.
pkgload::load_all(".", quiet = TRUE)
source("dev/grouping-core/fixtures.R")
records <- m9_core_fixtures()
cat(R.version.string, "\n")
for (package in c("dplyr", "shiny", "bslib", "sortable", "jsonlite", "testthat", "LightLogR"))
  cat(package, as.character(utils::packageVersion(package)), "\n")
cat("Input:", sha256_file("dev/fixtures/melidos-iztech-light-glasses-1minute.rds"), "\n")
for (record in records) {
  before <- serialize(record, NULL)
  source <- grouping_source(record)
  result <- grouping_evaluate(source)
  data <- dataset_prepared_data(record)
  # Independent base-R expectation for this default, retaining missing keys.
  ids <- as.character(data$Id)
  ids[!is.na(ids) & !nzchar(trimws(ids))] <- NA_character_
  dates <- as.Date(data$Datetime, tz = attr(data$Datetime, "tzone"))
  pairs <- unique(data.frame(id = ids, date = dates))
  stopifnot(result$groups == nrow(pairs), sum(result$sizes) == nrow(data),
    identical(serialize(record, NULL), before))
  cat(record$display_name, "rows", result$rows, "groups", result$groups,
    "participants", result$participants, "dates", result$dates,
    "participant-days", result$n_participant_days,
    "missing ID", result$missing_participant_rows, "missing time", result$missing_timestamp_rows, "\n")
  print(result$participant_days)
  print(grouping_evaluate(source, new_grouping_spec(c("day_type", "local_date")))$hierarchy)
}
real <- grouping_evaluate(grouping_source(records[[1L]]))
stopifnot(real$rows == 27360L, real$groups == 19L, real$dates == 13L,
  identical(real$participant_days$days, c(7L, 6L, 6L)))
boundary <- grouping_evaluate(grouping_source(records[[4L]]))
stopifnot(boundary$groups == 5L, boundary$missing_participant_rows == 2L,
  boundary$missing_timestamp_rows == 1L, boundary$n_participant_days == 3L)
full <- dplyr::ungroup(readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds"))
full_record <- new_dataset_record(full, "Full local source snapshot", new_source_manifest("offline-fixture"))
for (record in list(records[[1L]], full_record)) {
  source_times <- replicate(5L, system.time(source <- grouping_source(record))[["elapsed"]])
  source <- grouping_source(record)
  group_times <- replicate(5L, system.time(grouping_evaluate(source, new_grouping_spec(names(grouping_keys()))))[["elapsed"]])
  cat("Performance", nrow(source$data), "rows; source median/max seconds",
    stats::median(source_times), max(source_times), "; all-five-key grouping median/max seconds",
    stats::median(group_times), max(group_times), "\n")
}
invisible(lapply(list.files("tests/testthat", pattern = "^helper.*[.]R$", full.names = TRUE), source))
tests <- c("grouping", "session-model", "preparation-integration", "design-system")
for (test in tests) {
  result <- testthat::test_file(paste0("tests/testthat/test-", test, ".R"), reporter = "summary")
  summary <- as.data.frame(result)
  stopifnot(!any(summary$failed > 0L), !any(summary$error))
  cat("Assertions", test, sum(summary$nb), "\n")
}
cat("PASS: fixture counts, payload immutability, timing observations, focused tests and constructor.\n")
