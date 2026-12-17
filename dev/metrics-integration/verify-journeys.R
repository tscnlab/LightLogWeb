# R reference values for the reviewer's J08-J11 and J14, independent of
# the browser. Run from the project root using Rscript --vanilla.
source("dev/metrics-integration/app.R")
cat(metrics_integration_id(), R.version.string, "· dev/metrics-integration/intervals.R\n")
for (pkg in c("LightLogR", "lubridate", "dplyr", "shiny"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")
card <- function(index, channel, threshold = 1, mode = "above", upper = NA_real_, type = "minutes")
  card_spec(paste0("M", index), type, "", threshold, "shared", "shared", channel, "default",
    comparison = mode, upper = upper)

# J08: Friday and Saturday have the same schedules. A single observed
# positive reading changes to missing. No interval should disappear.
for (step in metric_intervals) {
  r <- metrics_interval_record(step)
  b <- metrics_basis(r)
  request <- name_cards(metric_spec_units(b, rbind(card(1, "PROBE"), card(2, "PROBE", type = "first"),
    card(3, "PROBE", type = "recorded"))))
  run <- calculate_cards(b, request)
  x <- run$results
  first <- as.numeric(as.POSIXct("2025-01-03 06:00:00", tz = "UTC")) + step
  stopifnot(all(x$epoch == step), all(x$input_unit == "unit not specified"),
    all(x$recorded * 60 == rep(c(86400, 86400 - step), 3L)),
    all(x$value[1:2] * 60 == c(step, 0)), x$value[3] == first, x$status[4] == "No match",
    all(x$value[5:6] * 60 == c(86400, 86400 - step)),
    !grepl("lx", as.character(card_results(run, "all")), fixed = TRUE))
  stopifnot(nrow(chart_model(run, "all", "M1", "M3")$points) == 2,
    nrow(chart_model(run, "all", "M1", "M3", TRUE)$points) == 1)
  cat("J08", step, "s ·", result_label(x[1, ]), "·", result_label(x[3, ]),
    "·", coverage_label(x[2, ]), "\n")
}

# J09 and J10: undo is possible because filtering leaves the prepared record intact.
r <- metrics_interval_record(300, TRUE)
b <- metrics_basis(r)
eligible <- metrics_exclude_irregular(b)
stopifnot(identical(eligible$excluded_files, "B"), identical(b, metrics_basis(r)))
bad <- metrics_basis(metrics_spacing_record())
stopifnot(setequal(bad$issues$file, c("Duplicate", "Changed interval", "Off-grid")),
  length(bad$intervals) == 1L, identical(unique(metrics_exclude_irregular(bad)$file), "A"))
print(bad$issues[c("file", "issue")])

# J11: compare to the unmodified raw columns. Coverage is per measurement.
prepared <- dataset_raw_data(r)
raw <- subset(prepared, Id == "C" & as.Date(Datetime, tz = "UTC") == as.Date("2025-01-03"))
expected <- c(sum(raw$TEMP >= -1.5, na.rm = TRUE),
  sum(raw$TEMP >= -1.5 & raw$TEMP < 0, na.rm = TRUE),
  sum(raw$ACTIVITY >= 50, na.rm = TRUE), sum(raw$ACTIVITY <= 0, na.rm = TRUE)) * 5
specs <- name_cards(metric_spec_units(eligible, rbind(
  card(1, "TEMP", -1.5), card(2, "TEMP", -1.5, "between", 0), card(3, "ACTIVITY", 50),
  card(4, "ACTIVITY", 0, "below"), card(5, "TEMP", type = "dose"))))
run <- calculate_cards(eligible, specs)
observed <- subset(run$results, person == "C" & date == as.Date("2025-01-03"))
stopifnot(all(observed$recorded[1:4] == 1435), all(observed$value[1:4] == expected),
  observed$status[5] == "Unavailable", grepl("consecutive", observed$reason[5]),
  observed$unit[5] == "°C·h")
cat("J11 C · Jan 3 · temperature ≥−1.5, [−1.5, 0), activity ≥50, ≤0 in minutes ·", expected, "\n")
specs$setting[2] <- 0
stopifnot(grepl("upper level", card_problem(eligible, specs)))
specs$setting[2] <- -1
stopifnot(identical(cards_to_run(eligible, specs, run), "M2"))
updated <- combine_cards(specs, run, calculate_cards(eligible, specs[2, ]))
stopifnot(length(updated$reused) == 4L, !length(cards_to_run(eligible, specs, updated)))

# J14: keep injected faults out of the showcase. Exercise the cell's actual
# error boundary with a controlled warning and a deliberate failure.
rows <- metric_coverage(eligible, "TEMP")
one_date <- rows[rows$Id == "C" & rows$date == min(rows$date), ]
s <- run$results[1, c(names(specs), "grouping", "group_ref", "zone", "by_person",
  "daily", "continuous", "timeline_ref", "stratum", "scope_id", "within_day")]
warned <- card_cell(one_date, s, eligible$minimum, NULL, function(x, spec) {
  warning("test warning")
  scalar_value(x, spec)
})
failed <- card_cell(one_date, s, eligible$minimum, NULL, function(x, spec) stop("test failure"))
stopifnot(grepl("test warning", warned$diagnostic), warned$value == expected[1],
  failed$status == "Failed", grepl("test failure", failed$reason), is.na(failed$value))
updated$results$status[1] <- failed$status
stopifnot(identical(cards_to_run(eligible, specs, updated), "M1"))
cat("PASS · signed and unknown units, gaps, cached edits, failure isolation and retry\n")

# J16–19. Different grids in one calculation, including a pool in which
# one row cannot stand for a fixed number of seconds.
mixed <- metrics_mixed_record()
prepared <- dataset_raw_data(mixed)
b <- metrics_basis(mixed)
specs <- name_cards(metric_spec_units(b, rbind(
  card(1, "TEMP", 10), card(2, "TEMP", 13, type = "level"),
  card(3, "TEMP", type = "recorded"))))
stopifnot(identical(b$intervals, c(A = 45, B = 90, C = 1800)))
by_person <- calculate_cards(b, specs)
daily <- subset(by_person$results, instance == "M1")
stopifnot(all(daily$expected == rep(c(1920, 960, 48), each = 2L)),
  all(daily$value == rep(c(360, 300), 3L)), !any(daily$partial_input))
reproduce <- function(run, data, prepared) {
  example <- card_example(run, data)
  code <- example$children[[2]]$children[[1]]$children[[1]]
  actual <- eval(parse(text = code))
  stopifnot(isTRUE(all.equal(unname(unlist(actual)), data$value)))
}
for (key in unique(daily$group_key))
  reproduce(by_person, subset(by_person$results, group_key == key), prepared)
specs$group_mode <- "pool"
specs$pooled <- TRUE
pooled <- calculate_cards(b, specs)
seconds <- c(A = 45, B = 90, C = 1800)[prepared$Id]
ranked <- sort(unique(prepared$TEMP), decreasing = TRUE)
cutoff <- ranked[which(vapply(ranked, function(x) sum(seconds[prepared$TEMP >= x]), 0) >= 13 * 3600)[1]]
stopifnot(all(pooled$results$value == c(sum(seconds[prepared$TEMP >= 10]) / 60,
  cutoff, sum(seconds) / 60)))
reproduce(pooled, pooled$results, prepared)
single <- calculate_cards(b, name_cards(card(1, "PROBE", 1)))$results
stopifnot(all(single$value == c(.75, 0, 1.5, 0, 30, 0)))
cat("PASS · mixed sampling, pooled durations, level and all generated examples\n")

# A seven-minute grid continues through midnight. The 00:02 sample
# belongs to the new date without an invented 00:00 row.
b <- metrics_basis(metrics_interval_record(420))
coverage <- metric_coverage(b, "MEDI")
next_day <- which(diff(as.numeric(coverage$date)) != 0L)
stopifnot(all(coverage$pass), all(coverage$expected == coverage$measured),
  identical(format(coverage$Datetime[next_day + 0:1], "%H:%M"), c("23:55", "00:02")))
temperature <- metrics_basis(metrics_interval_record(10))
pulse <- card_spec("M1", "pulse", "", 10, "TEMP", "shared", "MEDI", "default",
  field = "mean_duration", across_days = TRUE)
run <- calculate_cards(temperature, name_cards(pulse))
stopifnot(run$results$value == 330, run$results$unit == "min",
  run$results$input_unit == "°C", run$results$continuous)
cat("PASS · seven-minute midnight and temperature pulse across days\n")

# Reproduce a five-minute aggregation of the spacing fixture exactly as
# in Prepare. Occupied bins and a complete timestamp grid are distinct.
record <- metrics_spacing_record()
context <- preparation_context(record, dataset_raw_data(record))
aggregate <- new_preparation_step("aggregate",
  list(length = 5, unit = "minutes", numeric = "mean", missing = "available"), context)
gaps <- new_preparation_step("gaps", list(epoch = "custom", seconds = 300, bounds = "recording"), context)
apply_steps <- function(steps) {
  draft <- stage_dataset_draft(record, list(recipe = new_recipe(steps)))
  apply_dataset_draft(preview_dataset_draft(draft, function(raw_data, recipe, ...)
    evaluate_preparation(raw_data, recipe, context)))
}
occupied <- metrics_basis(apply_steps(list(aggregate)))
filled <- metrics_basis(apply_steps(list(aggregate, gaps)))
changed <- occupied$source$data$Datetime[occupied$file == "Changed interval"]
day2 <- changed[as.Date(changed, tz = "UTC") == as.Date("2025-01-04")]
schedule <- unique(metric_coverage(filled, "MEDI")[c("file", "date", "measured", "expected", "pass")])
short <- subset(schedule, file == "Changed interval" & date == as.Date("2025-01-04"))
stopifnot(nrow(dataset_raw_data(record)) == 2112L,
  sum(as.Date(changed, tz = "UTC") == as.Date("2025-01-03")) == 288L,
  length(day2) == 96L, all(diff(as.numeric(day2)) == 900),
  identical(unname(format(day2[1:2], "%H:%M", tz = "UTC")), c("00:00", "00:15")),
  nrow(short) == 1L, short$measured == 96L, short$expected == 288L, !short$pass)
stopifnot(nrow(occupied$frame) == 2111L, nrow(occupied$issues) == 2L,
  any(grepl("04 Jan 2025 00:00:00 UTC and 15 min apart", occupied$issues$issue)),
  nrow(filled$issues) == 0L, all(filled$intervals == 300),
  sum(filled$source$data$is.implicit[filled$file == "Changed interval"]) == 190L,
  sum(filled$source$data$is.implicit[filled$file == "Duplicate"]) == 1L)
coarse <- new_preparation_step("aggregate",
  list(length = 15, unit = "minutes", numeric = "mean", missing = "available"), context)
quarter_hours <- metrics_basis(apply_steps(list(coarse)))
stopifnot(nrow(quarter_hours$issues) == 0L, all(quarter_hours$intervals == 900))
cat("PASS · aggregation and explicit gaps in prepared data\n")
