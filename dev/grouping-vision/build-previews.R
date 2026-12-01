# Run from the repository root: Rscript --vanilla dev/grouping-vision/build-previews.R
# Offline, finite recorded examples for the vision, not a general grouping engine.
library(dplyr)
source("dev/grouping-vision/vision-model.R")
source("dev/grouping-vision/recipe-sketch.R")

source_file <- "dev/fixtures/melidos-iztech-light-glasses-1minute.rds"
out_dir <- "dev/grouping-vision"
source_hash <- digest::digest(file = source_file, algo = "sha256")
stopifnot(identical(source_hash,
  "939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8"))
raw <- readRDS(source_file)
zone <- lubridate::tz(raw$Datetime)
selected_ids <- head(sort(unique(as.character(raw$Id))), 3L)
prepared <- ungroup(raw) |> filter(Id %in% selected_ids)
# All original columns, values, timestamps and row order survive the subset.
stopifnot(identical(prepared, ungroup(raw)[raw$Id %in% selected_ids, ]))

record_preview <- function(data, key, label) {
  labelled <- data |>
    mutate(day = as.Date(Datetime, tz = zone),
      day_type = if_else(lubridate::wday(day) %in% c(1L, 7L),
        "Weekend", "Weekday"))
  daily <- labelled |> group_by(Id, day, day_type)
  duration <- LightLogR::durations(daily, Variable.colname = MEDI,
    show.missing = TRUE, show.interval = TRUE) |> ungroup()
  day_summary <- daily |>
    summarise(rows = n(), recorded = sum(!is.na(MEDI)),
      implicit = sum(is.implicit, na.rm = TRUE),
      nonminute_steps = sum(diff(as.numeric(Datetime)) != 60),
      duplicates = sum(duplicated(Datetime)), .groups = "drop") |>
    left_join(duration, by = c("Id", "day", "day_type")) |>
    mutate(observed_h = as.numeric(duration) / 3600,
      missing_h = as.numeric(missing) / 3600,
      expected_h = as.numeric(difftime(
        as.POSIXct(paste(day + 1L, "00:00:00"), tz = zone),
        as.POSIXct(paste(day, "00:00:00"), tz = zone), units = "hours")))
  stopifnot(all(as.numeric(day_summary$interval) == 60),
    all(day_summary$duplicates == 0), all(day_summary$nonminute_steps == 0))
  day_summary <- day_summary |>
    mutate(weekday = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday",
      "Saturday", "Sunday")[lubridate::wday(day, week_start = 1)],
      week = format(day, "%G-W%V"))
  # Every key is optional, including Participant. Record all 32 subsets.
  optional <- names(gv_keys)
  keys <- lapply(0:31, function(mask)
    optional[as.logical(intToBits(mask)[seq_along(optional)])])
  views <- lapply(keys, function(by) {
    groups <- day_summary |> group_by(across(all_of(by))) |>
      summarise(rows = sum(rows), observed_h = sum(observed_h),
        expected_h = sum(expected_h), missing_h = sum(missing_h),
        .groups = "drop") |>
      mutate(coverage = observed_h / expected_h)
    stopifnot(sum(groups$rows) == nrow(data),
      isTRUE(all.equal(sum(groups$observed_h), sum(day_summary$observed_h))))
    list(keys = by, groups = groups,
      summary = list(n = nrow(groups), rows = sum(groups$rows),
        observed_h = sum(groups$observed_h),
        size_min = min(groups$rows), size_max = max(groups$rows),
        size_median = median(groups$rows),
        duration_min = min(groups$observed_h), duration_max = max(groups$observed_h),
        coverage = sum(groups$observed_h) / sum(groups$expected_h),
        below_six = sum(groups$observed_h < 6)))
  })
  names(views) <- vapply(keys, gv_key_id, "")
  list(key = key, label = label, prepared_ref = paste0(key, "/prepared-0"),
    ids = sort(unique(data$Id)), rows = nrow(data), columns = ncol(data),
    start = format(min(data$Datetime), "%Y-%m-%d", tz = zone),
    end = format(max(data$Datetime), "%Y-%m-%d", tz = zone),
    zone = zone, missing = sum(is.na(data$MEDI)),
    implicit = sum(data$is.implicit, na.rm = TRUE),
    source_files = unique(data$file.name),
    observed_h = sum(day_summary$observed_h),
    key_counts = vapply(day_summary[names(gv_keys)], n_distinct, 1L),
    participant_days = day_summary |> count(Id, name = "days"),
    daily = day_summary, views = views)
}
datasets <- list(
  iztech3 = record_preview(prepared, "iztech3", "IZTECH · 3 participants"),
  iztech1 = record_preview(filter(prepared, Id == selected_ids[1]),
    "iztech1", "IZTECH · S001 only"))

# Synthetic boundary sketch only. No claims about the IZTECH recordings.
edge_time <- as.POSIXct(c("2026-01-02 21:59:00", "2026-01-02 22:00:00",
  "2026-01-02 23:00:00", "2026-01-03 05:00:00",
  "2026-01-03 06:00:00", "2026-01-03 12:00:00"), tz = "UTC")
hour <- lubridate::hour(edge_time)
in_window <- hour >= 22 | hour < 6
anchor <- as.Date(edge_time, tz = "UTC") - as.integer(hour < 6)
window_example <- data.frame(`Local timestamp (UTC)` = format(edge_time),
  Assignment = ifelse(in_window, paste("Night starting", anchor),
    "Outside window (retained)"), check.names = FALSE)
dst_dates <- as.Date(c("2026-03-29", "2026-10-25"))
dst_hours <- as.numeric(difftime(
  as.POSIXct(paste(dst_dates + 1L, "00:00:00"), tz = "Europe/Berlin"),
  as.POSIXct(paste(dst_dates, "00:00:00"), tz = "Europe/Berlin"), units = "hours"))
stopifnot(identical(dst_hours, c(23, 25)))
versions <- vapply(c("dplyr", "LightLogR", "lubridate", "shiny", "bslib",
  "sass", "htmltools", "testthat"), function(p) as.character(packageVersion(p)), "")
recipes <- unlist(lapply(gv_recipe_orders, function(order) {
  values <- lapply(c(50, 80, 100), function(threshold) gv_recipe_record(order, threshold))
  names(values) <- vapply(c(50, 80, 100), function(threshold) gv_recipe_id(order, threshold), "")
  values
}), recursive = FALSE)
bundle <- list(datasets = datasets, source = source_file, sha256 = source_hash,
  R = R.version.string, packages = versions, zone = zone,
  recipes = recipes,
  window_example = window_example,
  dst_example = data.frame(Date = dst_dates, `Local day hours` = dst_hours,
    check.names = FALSE))
saveRDS(bundle, file.path(out_dir, "recorded-previews.rds"), version = 3)
writeLines(c("# Recorded preview provenance", "",
  paste("Input:", source_file), paste("SHA-256:", source_hash),
  "Source: Didikoglu et al. (2025), IZTECH light_glasses_1minute v1.0.1.",
  "DOI: https://doi.org/10.5281/zenodo.16568109. License: CC BY 4.0.",
  "Retained local snapshot retrieved 2026-07-20; no live transfer here.",
  "See dev/fixtures/README.md for source commit, loader and provenance.", "",
  paste("Selection:", paste(selected_ids, collapse = ", ")),
  paste("Rows:", nrow(prepared), "Original columns:", ncol(prepared)),
  "All rows across each selected participant's entire recording; no date restriction.",
  "All columns and values retained during derivation; no cleaning or interpolation.",
  "Prepared-0 is an identity recipe on this already one-minute source snapshot.",
  "The app displays only recorded summaries and example assignments, not a row sample labelled as a full dataset.",
  "The S001-only dataset is a second explicit full-recording subset.", "",
  "Observed duration: LightLogR::durations(MEDI), count.NA = FALSE, per participant/local date.",
  "A recorded zero counts as present. This does not establish wear or measurement validity.",
  "Coverage denominator: elapsed duration of represented complete local days, per participant.",
  "Pooling days sums their durations; it does not count intervening non-selected days as gaps.",
  "Duration summed across participants is participant-time, not the union of calendar time.",
  "Rows include all input rows. Missing values and implicit flags are preserved.",
  "Regularity: all within-participant timestamps are 60 seconds apart, verified in R.",
  "No absent minutes, missing MEDI values or implicit rows occur in this source snapshot.",
  "The source's absence of gaps cannot validate behavior on missing or irregular input.",
  "Weekday/weekend: Monday-Friday and Saturday-Sunday, in Europe/Istanbul.",
  "Daily-key views: all combinations of participant, local date, weekday/weekend, day of week and ISO calendar week.",
  "Distinct dates count calendar labels once across participants; participant-days count actual observed pairs.",
  "Adding date to day type preserves daily units. Reordering keys changes hierarchy, not membership.",
  "Participant is an optional key. Removing it pools participant-time within the remaining keys; no rows are removed.",
  "No solar context is inferred; location is intentionally unspecified.", "",
  "Synthetic examples: UTC cross-midnight boundaries, Berlin DST day lengths, and an isolated coverage recipe.",
  "Coverage recipe: one participant, two complete intended UTC days, one-minute epochs, 2880 input rows.",
  "Jan 5 has 29 present minutes at 02:00 and complete observations in every other hour.",
  "Jan 6 has 30 present minutes per hour. All other epochs are explicitly missing; zeros are not used as missingness.",
  "The filter is inclusive (coverage >= threshold), removes entire failing groups, and retains one-minute rows.",
  "Denominators are intended full hours (60 minutes) or days (1440 minutes), never surviving-row spans.",
  "Grouping does not aggregate; removing the hour key cannot restore filtered rows or improve coverage.",
  "All six step orders at 50, 80 and 100 percent are recorded in R. These never modify the real-data previews.",
  "These are proposed policy illustrations, not evidence of a production implementation.", "",
  paste("R:", R.version.string), paste(names(versions), versions, sep = ": "), "",
  "Reproduce from repository root:",
  "`Rscript --vanilla dev/grouping-vision/build-previews.R`", "",
  "The installed packages above are used because project renv activation waits on a sandbox lock.",
  "No dependencies were installed or updated. No change to renv.lock."),
  file.path(out_dir, "data-provenance.md"))
capture.output(sessionInfo(), file = file.path(out_dir, "session-info.txt"))
print(lapply(datasets, function(x) list(key_counts = x$key_counts,
  participant_days = x$participant_days)))
print(bundle$recipes[[gv_recipe_id(gv_recipe_orders[[1]], 50)]]$stages)
