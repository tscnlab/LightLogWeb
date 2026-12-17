# Rscript --vanilla dev/metrics-cards/verify-episodes.R from the checkout root.
# All edge cases use in-memory copies of the pinned, local recordings.
source("dev/metrics-cards/app.R")
cat(metric_build(), R.version.string, iztech_file, iztech_hash, "PID", Sys.getpid(), "\n")
for (pkg in c("LightLogR", "shiny", "bslib", "dplyr", "lubridate", "ggplot2", "circular", "hms"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")
stopifnot(as.character(packageVersion("LightLogR")) == "0.10.3",
          renv::lockfile_read("renv.lock")$Packages$LightLogR$Version == "0.10.3")
zone <- "Europe/Istanbul"
record <- metric_record(six_days = TRUE)
record$analysis_settings$daily_coverage_percent <- summary_validate_coverage(80)
basis <- metric_basis(record)
short <- metric_basis(metric_record(six_days = TRUE, partial = TRUE))
person <- apply_metric_example(record, "IZTECH_S002", "daily")
one <- metric_basis(person)
raw <- readRDS(iztech_file) |>
  dplyr::ungroup() |>
  dplyr::filter(Id %in% sprintf("IZTECH_S%03d", c(2:3, 5:8, 10:13)))
days <- split(raw, paste(raw$Id, as.Date(raw$Datetime, tz = zone), sep = "/"))
stopifnot(nrow(raw) == 86400L, length(days) == 60L, all(basis$valid_lux), !any(raw$is.implicit),
          identical(raw$Datetime, basis$source$data$Datetime), identical(raw$MEDI, basis$source$data$MEDI))
inputs <- list(variable = "MEDI", shared_group = "default", M1_field = "n", M1_value = 250,
  M2_value = 250, M1_minimum = 2, M2_minimum = 2, M1_interrupt = 8, M2_interrupt = 0,
  M1_percent = 25, M1_comparison = "above", M2_comparison = "above", M3_value = 90)
for (id in c("M1", "M2", "M3"))
  inputs[paste0(id, c("_label","_variable","_group"))] <- list("", "shared", "shared")
specify <- function(controls) name_cards(dplyr::bind_rows(
  lapply(starter_cards("episodes"), card_spec_from_input, input = controls)))
specs <- specify(inputs)
stopifnot(identical(specs$metric, c("pulse", "episode", "ema")),
          identical(specs$shape, c("pulse summary", "intervals", "series")))
print(system.time(run <- calculate_cards(basis, specs)))
r <- run$results
stopifnot(nrow(r) == 180L, all(r$status == "Complete"), all(is.na(r$value[r$metric == "ema"])))
on_date <- function(rows, date) rows[rows$group_key == date, ]
key <- "IZTECH_S002/2025-01-08"
today <- on_date(r, key)
view <- timeline_model(today)
view$hour <- "2025-01-08 11"
stopifnot(identical(today$value[1:2], c(5, 6)), sum(view$spans$M1$minutes) == 47L,
  sum(view$spans$M2$minutes) == 42L, nrow(view$samples) == 1440L,
  identical(format(view$spans$M2$start[1:2], "%H:%M:%S"), c("11:12:30","11:25:30")),
  format(view$spans$M2$end[1], "%H:%M:%S") == "11:20:30",
  all(view$samples$measured[682:686] < 250), all(682:686 %in% today$related[[1]]$indices))
cat("PASS · real five-minute interruption, counts and endpoints.\n")

# Independent public calls on raw dates in the RDS. Compare all fields,
# indices, exact interval boundaries and every time-aligned EMA value.
check_intervals <- function(actual, expected) {
  stopifnot(nrow(actual) == nrow(expected))
  for (field in c("start", "end", "duration", "epoch"))
    stopifnot(identical(as.numeric(actual[[field]]), as.numeric(expected[[field]])))
}
for (k in names(days)) {
  x <- days[[k]]
  z <- on_date(r, k)
  stopifnot(nrow(x) == 1440L, all(diff(as.numeric(x$Datetime)) == 60),
            all(is.finite(x$MEDI)), all(x$MEDI >= 0))
  p <- LightLogR::pulses_above_threshold(x$MEDI, x$Datetime, "above", 250, min.length = "2 min",
    max.interrupt = "8 min", prop.interrupt = .25, epoch = "1 min", return.indices = TRUE)
  e <- capture_metric(x |> dplyr::group_by(Id) |> LightLogR::extract_clusters(MEDI >= 250,
    cluster.duration = "2 min", interruption.duration = 0, drop.empty.groups = FALSE))
  y <- LightLogR::exponential_moving_average(x$MEDI, x$Datetime, decay = "90 min", epoch = "1 min")
  stopifnot(identical(p, z$related[[1]]$pulse), p$n == z$value[1],
    nrow(e$value) == z$value[2], nzchar(e$notes) == nzchar(z$diagnostic[2]),
    identical(z$related[[3]]$series, y), identical(z$related[[3]]$time, x$Datetime))
  check_intervals(z$related[[2]]$intervals, e$value)
  model <- timeline_model(z)
  stopifnot(identical(model$samples$measured, x$MEDI), identical(model$samples$M3, y))
}
cat("PASS · 60 public pulse summaries, raw indices, 60 episode lists and 86,400 EMA samples.\n")
print(colSums(do.call(rbind, lapply(split(r, r$metric), function(z)
  c(messages = sum(nzchar(z$diagnostic)), zeros = sum(z$value == 0, na.rm = TRUE))))))
test_code <- function(row) {
  ref <- capture_metric(eval(parse(text = trace_code(row)), envir = new.env()))
  stopifnot(!inherits(ref$value, "error"))
  trace <- row$related[[1]]
  if (row$metric == "ema") stopifnot(identical(ref$value$EMA, trace$series))
  if (row$metric == "episode") check_intervals(trace$intervals, ref$value)
  if (row$metric == "pulse") stopifnot(identical(trace$pulse, ref$value))
  if (row$metric == "cross") stopifnot(ref$value$count == row$value,
    identical(ref$value$readings, trace$crossings))
}
for (i in seq_len(nrow(today))) test_code(today[i, ])
changed <- specify(utils::modifyList(inputs, list(M3_value = 15)))
stopifnot(identical(cards_to_run(basis, changed, run), "M3"), !length(cards_to_run(basis, specs, run)))
print(system.time(updated <- combine_cards(changed, run, calculate_cards(basis, changed[3, ]))))
stopifnot(identical(updated$reused, c("M1","M2")), identical(updated$calculated, "M3"),
  identical(updated$results$related[1:120], r$related[1:120]))
test_code(on_date(updated$results, key)[3, ])
cat("PASS · saved R for the selected date and changed half-life.\n")
# Check every selectable field and all comparison modes. Keep minutes and
# seconds distinct, particularly where LightLogR rounds before multiplying.
day <- metric_coverage(one, "MEDI")[1441:2880, ]
cross_spec <- name_cards(card_spec("M5", "cross", "", 250, "MEDI", "default", "MEDI", "default"))
cross_run <- calculate_cards(basis, cross_spec)
for (k in names(days)) {
  x <- days[[k]]
  item <- on_date(cross_run$results, k)
  events <- item$related[[1]]$crossings
  # Independent paired test, including equality on either side.
  before <- head(x$MEDI, -1L)
  after <- tail(x$MEDI, -1L)
  up <- before < 250 & after >= 250
  down <- before >= 250 & after < 250
  i <- which(up | down)
  stopifnot(item$value == LightLogR::frequency_crossing_threshold(x$MEDI, 250),
    item$value == nrow(events), identical(events$after, x$Datetime[i + 1L]),
    identical(events$before, x$Datetime[i]), identical(events$from, before[i]),
    identical(events$to, after[i]), identical(events$direction, ifelse(up[i], "Up", "Down")))
}
cross_today <- on_date(cross_run$results, key)
test_code(cross_today)
with_cross <- combine_cards(rbind(specs, cross_spec), run, cross_run)
stopifnot(identical(keep_focus(with_cross, c("M3","M5","M2","M1")), c("M3","M5","M2")),
  identical(timeline_sets(with_cross$results, character()), list(M1 = specs$instance, M5 = "M5")))
marked <- timeline_model(dplyr::bind_rows(today[3, ], cross_today, today[2, ]))
marked$hour <- view$hour
stopifnot(cross_today$value == 16L, identical(format(marked$spans$M5$start[1:3], "%H:%M"),
  c("11:13", "11:21", "11:26")), grepl("Down", as.character(trace_minute_table(marked))),
  grepl("M5 Down", trace_readout(marked$samples, as.numeric(marked$spans$M5$start[2]), marked$spans)),
  grepl("M5", as.character(trace_legend(marked, TRUE))),
  grepl("mt-observation", as.character(interval_detail(marked)[[2]])),
  grepl("08 Jan 11:13", as.character(interval_detail(marked)[[2]])))
for (threshold in c(0, 1e6)) {
  z <- card_cell(day, transform(cross_spec, setting = threshold), 80, NULL)
  stopifnot(z$value == 0L, !nrow(timeline_model(z)$spans$M5),
    grepl("No crossings", as.character(interval_detail(timeline_model(z))[[1]])))
}
edge <- day
edge$reading <- rep(250, nrow(day))
edge$reading[c(1,4)] <- 249
edge$reading[6] <- 251
z <- card_cell(edge, cross_spec, 80, NULL)
stopifnot(z$value == 3L, identical(z$related[[1]]$crossings$after, day$Datetime[c(2,4,5)]))
cat("PASS · crossing parity on 60 days, zero, equality, directions, disclosure and minute values.\n")
for (field in unname(pulse_fields)) {
  s <- specify(utils::modifyList(inputs, list(M1_field = field)))[1, ]
  row <- card_cell(day, s, 80, NULL)
  target <- today$related[[1]]$pulse[[field]]
  if (s$unit == "min") target <- as.numeric(target) / 60
  stopifnot(isTRUE(all.equal(row$value, as.numeric(target))), nzchar(result_label(row)))
}
for (mode in c("above","below","between")) for (k in 1:2) {
  s <- specs[k, ]
  s$comparison <- mode
  if (mode == "between") s$upper <- 1000
  s$max_break <- if (k == 1) 0 else 5
  z <- card_cell(day, s, 80, NULL)
  stopifnot(z$status == "Complete")
  test_code(z)
  if (mode == "above" && k == 1) stopifnot(z$value == 6L)
  if (mode == "above" && k == 2) stopifnot(z$value == 5L)
}
duration <- specify(utils::modifyList(inputs, list(M1_field = "total_duration",
  M1_interrupt = 0, M1_comparison = "below")))[1, ]
rounded <- card_cell(day, duration, 80, NULL)
stopifnot(rounded$value == as.numeric(rounded$related[[1]]$pulse$total_duration) / 60,
          grepl("rounded mean", rounded$reason))
# No pulses is a real zero. A mean time for zero pulses is undefined.
none <- specs[1:2, ]
none$setting <- 1e6
zero <- dplyr::bind_rows(lapply(1:2, function(i) card_cell(day, none[i, ], 80, NULL)))
stopifnot(all(zero$value == 0L), all(zero$status == "Complete"),
  grepl("No clusters", zero$diagnostic[2]), !length(zero$related[[1]]$indices),
  all(vapply(timeline_model(zero)$spans, NROW, integer(1)) == 0L))
for (i in 1:2) test_code(zero[i, ])
mean_time <- specify(utils::modifyList(inputs, list(M1_field = "mean_midpoint", M1_value = 1e6)))
absent <- card_cell(day, mean_time[1, ], 80, NULL)
stopifnot(absent$status == "No match", is.na(absent$value), !length(absent$related[[1]]$indices))
cat("PASS · seven pulse fields, comparisons, interruptions, zero counts and no match.\n")

# Thresholds include equality on the two one-sided comparisons.
boundary <- day
boundary$reading <- rep(c(0, 250, 1000), each = 480)
for (mode in c("above","below","between")) {
  s <- specify(utils::modifyList(inputs, list(M1_comparison = mode, M2_comparison = mode,
    M1_upper = 1000, M2_upper = 1000, M1_interrupt = 0)))
  p <- card_cell(boundary, s[1, ], 80, NULL)
  e <- card_cell(boundary, s[2, ], 80, NULL)
  expected <- switch(mode, above = 481:1440, below = 1:960, between = 481:960)
  stopifnot(identical(as.integer(p$related[[1]]$indices), expected),
    as.numeric(e$related[[1]]$intervals$duration) / 60 == length(expected))
}
for (bad in list(list(M1_percent = -1), list(M1_minimum = NA_real_), list(M1_percent = 101),
  list(M2_minimum = 0), list(M2_interrupt = -1), list(M2_interrupt = 1.1),
  list(M3_value = 0), list(M3_value = 1441), list(M3_value = .5),
  list(M2_comparison = "between", M2_upper = 250)))
  stopifnot(!is.null(card_problem(one, specify(utils::modifyList(inputs, bad)))))
empty <- metric_basis(apply_metric_example(record, "empty", "person"))
stopifnot(grepl("No rows", card_problem(empty, specs)))
for (variant in c("mask","missing","shift","duplicate","gap","negative")) {
  test <- one
  x <- test$source$data
  if (variant == "mask") x$is.implicit[1500] <- TRUE
  if (variant == "missing") x$MEDI[1500] <- NA_real_
  if (variant == "negative") x$MEDI[1500] <- -1
  if (variant == "shift") x$Datetime[1500] <- x$Datetime[1500] + 30
  if (variant == "duplicate") x$Datetime[1500] <- x$Datetime[1499]
  if (variant == "gap") x$MEDI[1500:1510] <- NA_real_
  test$source$data <- x
  z <- calculate_cards(test, rbind(specs, cross_spec))$results
  stopifnot(all(z$status[z$group_key != key] == "Complete"))
  affected <- on_date(z, key)
  stopifnot(all(affected$status %in% c("Insufficient","Unavailable")),
    all(is.na(affected$value)), !any(lengths(affected$related)), all(nzchar(affected$reason)))
}
gap <- day[-800, ]
gap$measured <- 1439L
stopifnot(grepl("consecutive", card_cell(gap, specs[1, ], 80, NULL)$reason),
  grepl("consecutive", card_cell(gap, specs[2, ], 80, NULL)$reason))
warning <- capture_metric(LightLogR::exponential_moving_average(replace(day$reading, 100, NA_real_),
  day$Datetime, decay = "90 min", epoch = "1 min"))
stopifnot(grepl("replaced by 0", warning$notes))
failed <- card_cell(day, specs[3, ], 80, NULL, function(data, spec) stop("fixture error"))
stopifnot(failed$status == "Failed", grepl("fixture error", failed$reason))
retry <- run
retry$results$status[121] <- "Failed"
stopifnot(identical(cards_to_run(basis, specs, retry), "M3"))
cat("PASS · inclusive and half-open bounds, invalid settings, masks, absent minutes, failed calculation and retry.\n")
print(system.time(limited <- calculate_cards(short, specs)))
jan7 <- on_date(limited$results, "IZTECH_S002/2025-01-07")
jan12 <- on_date(limited$results, "IZTECH_S002/2025-01-12")
stopifnot(all(jan7$status == "Excluded"), all(jan7$recorded == 1080), is.null(timeline_model(jan7)$samples),
  all(jan12$recorded == 1200), identical(jan12$status, c("Observed only","Observed only","Insufficient")),
  nrow(timeline_model(jan12)$samples) == 1200, !length(jan12$related[[3]]),
  nrow(chart_model(limited, "all", "M1", "M2")$points) == 57L,
  nrow(chart_model(limited, "all", "M1", "M2", full = TRUE)$points) == 54L,
  sum(limited$results$metric == "ema" & limited$results$status == "Complete") == 54L)
for (i in 1:2) test_code(jan12[i, ])
# The caller may choose a single continuous recording instead of
# independent days. In that case history carries over at midnight.
strict <- specify(utils::modifyList(inputs, list(shared_group = "main")))
person_record <- apply_metric_example(record, "IZTECH_S002", "person")
person_basis <- metric_basis(person_record)
continuous <- calculate_cards(person_basis, strict)
stopifnot(nrow(continuous$results) == 3L, all(continuous$results$status == "Complete"),
  length(continuous$results$related[[3]]$series) == 8640L)
for (i in 1:3) test_code(continuous$results[i, ])
combined <- timeline_model(continuous$results)
stopifnot(!identical(combined$samples$M3[1441:2880], view$samples$M3))
# A card may skip the implicit date, but never a date applied in Prepare.
carry <- specify(utils::modifyList(inputs, list(M3_across = TRUE)))
traces <- rbind(specs, cross_spec)
all_continuous <- name_cards(transform(traces, across_days = TRUE))
custom <- specify(utils::modifyList(inputs, list(M3_across = TRUE, M3_label = "Night light")))
stopifnot(identical(all_continuous$label, paste(traces$label, "⇥")),
          identical(strict$label, paste(specs$label, "⇥")),
          identical(name_cards(strict, has_date = TRUE)$label, specs$label),
          identical(carry$label, c("Pulses ≥250", "Episodes ≥250", "EMA 90 min ⇥")),
          custom$label[3] == "Night light")
daily <- calculate_cards(person_basis, specs)
stopifnot(identical(carry$across_days, c(FALSE, FALSE, TRUE)),
          identical(cards_to_run(person_basis, carry, daily), "M3"),
          !day_grouped(person_basis$main), day_grouped(one$main),
          !any(specify(utils::modifyList(inputs, list(M3_across = TRUE, shared_group = "main")))$across_days))
split_run <- combine_cards(carry, daily, calculate_cards(person_basis, carry[3, ]))
stopifnot(!length(cards_to_run(person_basis, custom, split_run)),
          !grepl("⇥", metric_setting(split_run$results[13, ])),
          grepl("⇥ Across days", metric_setting(combine_cards(custom, split_run)$results[13, ])))
# Shiny sends integral controls as integers. The dose card's fixed
# numeric epoch and a decimal threshold must leave unchanged cards alone.
integer_controls <- utils::modifyList(inputs, list(M1_value = 250L, M2_value = 250L,
  M3_value = 90L, M3_across = TRUE, M1_minimum = 2L, M2_minimum = 2L, M1_percent = 25L,
  M1_interrupt = 8L, M2_interrupt = 0L))
first_three <- specify(integer_controls)
five <- name_cards(dplyr::bind_rows(first_three,
  card_spec("M4", "dose", "", 1, "shared", "shared", "MEDI", "default"), cross_spec))
stopifnot(identical(first_three, split_run$specs),
  identical(cards_to_run(person_basis, five, split_run), c("M4", "M5")))
added <- combine_cards(five, split_run, calculate_cards(person_basis, five[4:5, ]))
altered <- five
altered$setting[5] <- 249.75
stopifnot(identical(added$reused, c("M1","M2","M3")),
  identical(cards_to_run(person_basis, altered, added), "M5"),
  identical(cards_to_run(person_basis, first_three, added), character()),
  identical(keep_focus(added, c("M3","M5","M2")), c("M3","M5","M2")),
  identical(keep_focus(added, c("M2","M1","M3")), c("M2","M1","M3")))
cat("PASS · adding dose and crossings reuses the first three cards. A decimal edit changes M5 alone.\n")
stopifnot(identical(split_run$reused, c("M1","M2")), nrow(split_run$results) == 13L,
          identical(timeline_sets(split_run$results, character()), list(M1 = c("M1","M2","M3"))),
          identical(keep_focus(split_run, c("M2","M1","M3")), c("M2","M1","M3")),
          identical(keep_focus(split_run, c("M3","M1","M2")), c("M3","M1","M2")),
          identical(split_run$results$related[[13]]$series, combined$samples$M3),
          view$samples$measured[1] == 0, view$samples$M3[1] == 0,
          round(combined$samples$M3[1441], 2) == 24.46)
projected <- timeline_days(split_run$results, split_run$coverage, split_run$minimum)
per_day <- on_date(projected, key)
joined <- timeline_model(per_day)
stopifnot(nrow(projected) == 18L, nrow(joined$samples) == 1440L,
          identical(joined$samples$M3, combined$samples$M3[1441:2880]),
          identical(joined$spans, view$spans), identical(trace_code(per_day[3, ]), trace_code(continuous$results[3, ])),
          !identical(per_day$group_ref[1], per_day$group_ref[3]),
          length(unique(per_day$timeline_ref)) == 1L, nrow(split_run$results) == 13L)
stopifnot(identical(trace_colour(per_day), c("#7e508b", "#157576", "#986042")))
for (dark in c(TRUE,FALSE)) {
  stopifnot(identical(trace_colour(per_day[c(3,1,2), ], dark), trace_colour(per_day, dark)[c(3,1,2)]),
            trace_lines(joined, dark)$colour == trace_colour(per_day, dark)[3],
            trace_colour(transform(per_day[1, ], field = "mean_duration"), dark) == trace_colour(per_day, dark)[2])
}
cut_basis <- metric_basis(apply_metric_example(metric_record(six_days = TRUE, partial = TRUE),
  "IZTECH_S002", "person"))
cut_run <- calculate_cards(cut_basis, carry)
cut_days <- timeline_days(cut_run$results, cut_run$coverage, cut_run$minimum)
stopifnot(all(on_date(cut_days, "IZTECH_S002/2025-01-07")$status == "Excluded"),
  !any(lengths(cut_days$related[cut_days$instance == "M3"])),
  nrow(timeline_model(on_date(cut_days, key))$samples) == 1440L)
cat("PASS · daily comparison retains continuous smoothing, captured calculation scope, category colours and coverage.\n")
forced <- calculate_cards(one, carry[3, ])$results
stopifnot(nrow(forced) == 6L, !any(forced$continuous), forced$related[[2]]$series[1] == 0)
cross <- specify(utils::modifyList(inputs, list(M1_across = TRUE, M2_across = TRUE,
  M2_comparison = "below", M2_value = 10)))
overnight <- calculate_cards(person_basis, cross[1:2, ])$results
for (i in 1:2) test_code(overnight[i, ])
segments <- overnight$related[[2]]$intervals
stopifnot(all(overnight$continuous), identical(overnight$related[[1]], continuous$results$related[[1]]),
          any(format(segments$start, "%Y-%m-%d %H:%M:%S") == "2025-01-07 23:56:30" &
              format(segments$end, "%Y-%m-%d %H:%M:%S") == "2025-01-08 00:08:30"))
cat("PASS · daily reset, continuous 24.46 lx at midnight, applied date and an overnight episode.\n")
overnight_days <- timeline_days(overnight, continuous$coverage, continuous$minimum)
overnight_view <- timeline_model(on_date(overnight_days, key))
stopifnot(sum(vapply(overnight_days$related[1:6], function(x) length(x$indices), 0L)) ==
            length(overnight$related[[1]]$indices),
          overnight_view$spans$M2$minutes[1] == 12,
          grepl("07 Jan 23:56:30", as.character(interval_detail(overnight_view)[[2]])),
          grepl("min on this day", as.character(trace_head(overnight_view, c("M1","M2")))))
edge_run <- person_basis
edge_run$source$data$MEDI[1440:1441] <- c(249,250)
transitions <- calculate_cards(edge_run, transform(cross_spec, across_days = TRUE))
transition_days <- timeline_days(transitions$results, transitions$coverage, transitions$minimum)
first_change <- on_date(transition_days, key)$related[[1]]$crossings[1, ]
stopifnot(first_change$direction == "Up", format(first_change$before, "%d %H:%M") == "07 23:59",
          format(first_change$after, "%d %H:%M") == "08 00:00",
          sum(transition_days$value) == transitions$results$value,
          sum(vapply(transition_days$related, function(x) nrow(x$crossings), 0L)) == transitions$results$value)
split_episode <- calculate_cards(one, cross[2, ])$results
detail <- timeline_model(on_date(split_episode, key))
boundary <- as.character(interval_detail(detail)[[1]])
stopifnot(grepl("07 Jan 23:59:30", boundary), grepl("08 Jan 00:08:30", boundary),
          detail$spans$M2$minutes[1] == 9, !grepl("08 Jan 11:20:30", as.character(interval_detail(view)[[2]])))
cat("PASS · both dates on a daily midnight boundary, compact same-day intervals.\n")

# A date change is allowed only across consecutive minutes of the same
# recording and grouping. Never skip an excluded or missing period.
hours <- timeline_hours(r)
midnight <- which(hours$period == key & hours$label == "00:00")
stopifnot(nrow(hours) == 1440L, length(midnight) == 1L,
  hours$stamp[adjacent_hour(hours, midnight, -1L)] == "2025-01-07 23",
  adjacent_hour(hours, midnight - 1L, 1L) == midnight,
  is.na(adjacent_hour(hours, 1L, -1L)), is.na(adjacent_hour(hours, 144L, 1L)),
  is.na(adjacent_hour(hours, 145L, -1L)), is.na(adjacent_hour(hours, nrow(hours), 1L)))
for (field in c("person", "recording", "group", "daily", "first")) {
  broken <- hours
  broken[[field]][midnight] <- switch(field, daily = FALSE, first = hours$first[midnight] + 60, "other")
  stopifnot(is.na(adjacent_hour(broken, midnight, -1L)), is.na(adjacent_hour(broken, midnight - 1L, 1L)))
}
with_gap <- timeline_hours(r[r$group_key != key, ])
stopifnot(is.na(adjacent_hour(with_gap, 24L, 1L)), is.na(adjacent_hour(with_gap, 25L, -1L)),
          is.na(adjacent_hour(timeline_hours(limited$results), 1L, -1L)),
          !nrow(timeline_hours(jan7)), nrow(timeline_hours(continuous$results)) == 144L)
cat("PASS · hour edges, both directions, missing dates, recording, person and group boundaries.\n")
pooled <- calculate_cards(basis, specify(utils::modifyList(inputs, list(shared_group = "pool"))))
stopifnot(nrow(pooled$results) == 3L, all(pooled$results$status == "Unavailable"),
  is.null(timeline_model(pooled$results)$samples))
mixed <- calculate_cards(one, specify(utils::modifyList(inputs, list(M2_variable = "LIGHT"))))
stopifnot(identical(timeline_sets(mixed$results, character()), list(M1 = c("M1","M3"), M2 = "M2")),
  identical(keep_focus(mixed, c("M1","M2","M3")), c("M1","M3")))
test_code(on_date(mixed$results, key)[2, ])
missing_input <- calculate_cards(one, specify(utils::modifyList(inputs, list(M3_variable = "AMB.LIGHT"))))
stopifnot(all(missing_input$results$status[13:18] == "Unavailable"),
          all(missing_input$results$status[1:12] == "Complete"))
only_series <- run
only_series$specs <- specs[3, ]
only_series$results <- r[r$metric == "ema", ]
series_table <- as.character(card_results(only_series, "all"))
stopifnot(grepl("60 of 60 groups have a series", series_table), !grepl("Daily mean", series_table),
  grepl("Open timeline for M3", series_table), grepl("to_timeline_M3", series_table),
  grepl("54 of 60 groups have a series", as.character(card_results(limited, "all"))))
cat("PASS · exclusions, partial recordings, grouped pairs, continuous history, different channels and series only.\n")

# The 04:00 hour is partly recorded. A click in the gap must replace
# any preceding measured zero. The same applies after the recording.
early <- timeline_model(on_date(limited$results, "IZTECH_S005/2025-01-21"))
early$hour <- "2025-01-21 04"
at <- function(clock) as.numeric(as.POSIXct(paste("2025-01-21", clock), tz = zone))
stopifnot(grepl("First reading 04:48", trace_range_label(early, "hour")),
          grepl("Whole period", as.character(interval_detail(early)[[1]])))
for (i in 1:2) {
  stopifnot(grepl("04:30 · No reading. Recording starts at 04:48", trace_readout(early$samples, at("04:30"))),
            grepl("04:53 · measured 0 lx", trace_readout(early$samples, at("04:53"))))
}
end <- timeline_model(on_date(limited$results, "IZTECH_S005/2025-01-26"))
stopifnot(is.null(end$samples))
end <- early$samples[1:5, ]
stopifnot(grepl("04:56 · No reading. Last reading at 04:52", trace_readout(end, at("04:56"))))
both <- dplyr::bind_rows(today, transform(on_date(updated$results, key)[3, ], instance = "M4"))
for (order in list(c(3,4), c(4,3), c(2,4,3))) {
  pair <- timeline_model(both[order, ])
  pair$hour <- view$hour
  for (dark in c(TRUE,FALSE)) {
    key_lines <- trace_lines(pair, dark)
    stopifnot(identical(key_lines$id, intersect(both$instance[order], c("M3","M4"))),
      identical(key_lines$stroke, ifelse(key_lines$id == "M3", "solid", "dashed")),
      length(unique(key_lines$colour)) == 1L, grepl("--stroke:dashed", as.character(trace_legend(pair, dark))))
  }
}
cat("PASS · missing minute versus measured zero, scope and line labels in both orders.\n")

grDevices::pdf(NULL)
for (zoom in c("full","hour","events")) for (log in c(TRUE,FALSE)) {
  timeline_plot(view, zoom, log, TRUE, 280)
  timeline_plot(view, zoom, log, FALSE, 650)
  timeline_plot(early, zoom, log, TRUE, 280)
  timeline_plot(pair, zoom, log, FALSE, 650)
  timeline_plot(marked, zoom, log, TRUE, 280)
  timeline_plot(marked, zoom, log, FALSE, 650)
}
grDevices::dev.off()
stopifnot(diff(trace_period(view, "hour")) == 3600, diff(trace_period(view, "full")) == 86400,
  diff(trace_period(view, "events")) < 86400, grepl("11:21", as.character(trace_minute_table(view))),
  grepl("11:20:30", paste(as.character(interval_detail(view)), collapse = "")))

shiny::testServer(metrics_cards_server(person, workers = 0L, set = "episodes"), {
  finish <- function() {
    for (i in seq_len(100)) {
      later::run_now(.02)
      session$flushReact()
      if (!task$busy()) break
    }
    if (!is.null(error())) stop(error())
  }
  do.call(session$setInputs, inputs)
  session$setInputs(view = "IZTECH_S002", minimum = 80, selection = "IZTECH_S002", grouping = "daily",
                    calculate = 1L)
  finish()
  current <- last()
  session$setInputs(`explore-mode` = "timeline", `timeline-range` = "hour")
  stopifnot(is.null(problem()), current$number == 1, nrow(current$results) == 18,
    identical(timeline$model()$samples, view$samples), timeline$hour() == view$hour)
  session$setInputs(M3_value = 0, calculate = 2L)
  stopifnot(!is.null(problem()), identical(last(), current))
  session$setInputs(M3_value = 15)
  stopifnot(is.null(problem()), settings_changed(), identical(last(), current))
  session$setInputs(calculate = 3L)
  finish()
  stopifnot(last()$number == 2, identical(last()$calculated, "M3"),
    identical(last()$reused, c("M1","M2")), identical(timeline$model()$spans, view$spans))
  session$setInputs(calculate = 4L)
  finish()
  stopifnot(last()$number == 2)
  session$setInputs(`timeline-hour` = "05:00")
  session$setInputs(`timeline-period` = "IZTECH_S002/2025-01-07", `timeline-range` = "events")
  stopifnot(all(timeline$model()$rows$period == "07 Jan 2025"), last()$number == 2,
            timeline$hour() == "2025-01-07 05")
  session$setInputs(M1_focus = 1L)
  stopifnot(identical(timeline$model()$rows$instance, "M1"))
  session$setInputs(M2_focus = 1L)
  stopifnot(identical(timeline$model()$rows$instance, c("M1","M2")))
  session$setInputs(overview = 1L)
  stopifnot(nrow(timeline$model()$rows) == 3L)
  session$setInputs(`timeline-range` = "hour", `timeline-hour` = "23:00")
  session$setInputs(`timeline-next_hour` = 1L)
  stopifnot(timeline$hour() == "2025-01-08 00", all(timeline$model()$rows$group_key == key))
  session$setInputs(`timeline-previous_hour` = 1L)
  stopifnot(timeline$hour() == "2025-01-07 23")
  session$setInputs(M3_across = TRUE)
  stopifnot(!draft()$across_days[3], output$day_grouped == "yes", draft()$label[3] == "EMA 15 min")
  session$setInputs(grouping = "person", apply = 1L)
  session$setInputs(M3_value = 90, calculate = 5L)
  finish()
  stopifnot(output$day_grouped == "no", draft()$across_days[3], nrow(last()$results) == 13L,
            last()$specs$label[3] == "EMA 90 min ⇥")
  session$setInputs(M3_label = "My series")
  stopifnot(draft()$label[3] == "My series", last()$specs$label[3] == "EMA 90 min ⇥")
  session$setInputs(M3_label = "")
  stopifnot(identical(draft(), last()$specs))
  session$setInputs(`timeline-set` = "M1", `explore-mode` = "table")
  session$setInputs(to_timeline_M3 = 1L)
  session$setInputs(`explore-mode` = "timeline")
  stopifnot(identical(timeline$model()$rows$instance, specs$instance), timeline$hour() == "2025-01-07 23")
  session$setInputs(`timeline-next_hour` = 2L)
  stopifnot(timeline$hour() == "2025-01-08 00", identical(timeline$model()$samples$M3, combined$samples$M3[1441:2880]))
  session$setInputs(M3_focus = 1L)
  session$setInputs(`timeline-range` = "recording")
  stopifnot(identical(timeline$model()$samples$M3, combined$samples$M3), timeline$hour() == "2025-01-08 00")
  session$setInputs(`timeline-range` = "hour")
  session$setInputs(M1_focus = 2L)
  session$setInputs(M2_focus = 2L)
  stopifnot(identical(focus(), c("M3","M1","M2")), timeline$hour() == "2025-01-08 00",
            nrow(timeline$model()$samples) == 1440L)
  session$setInputs(`timeline-previous_hour` = 2L)
  stopifnot(timeline$hour() == "2025-01-07 23")
  session$setInputs(`timeline-hour` = "00:00")
  session$setInputs(`timeline-previous_hour` = 3L)
  stopifnot(timeline$hour() == "2025-01-07 00")
})
cat("PASS · full, zoom and hourly plots, minute membership, testServer edits, reuse, period and focus.\n")

shiny::testServer(timeline_server, args = list(run = shiny::reactive(limited),
  filter = shiny::reactive("IZTECH_S002"), focus = shiny::reactive(character()),
  linked = shiny::reactive(specs$instance), dark = shiny::reactive(FALSE),
  mode = shiny::reactive("timeline")), {
  session$setInputs(range = "hour", period = "IZTECH_S002/2025-01-08", hour = "00:00")
  stopifnot(hour() == "2025-01-08 00", is.na(adjacent_hour(index(), position(), -1L)))
  session$setInputs(period = "IZTECH_S002/2025-01-07")
  stopifnot(is.null(hour()), is.null(model()$samples), all(model()$rows$status == "Excluded"))
  session$setInputs(period = "IZTECH_S002/2025-01-08")
  stopifnot(hour() == "2025-01-08 00", is.na(adjacent_hour(index(), position(), -1L)))
  session$setInputs(hour = "18:00")
  session$setInputs(period = "IZTECH_S002/2025-01-07")
  session$setInputs(period = "IZTECH_S002/2025-01-08")
  stopifnot(hour() == "2025-01-08 18")
})
cat("PASS · returned to the last usable hour after inspecting an excluded date.\n")
