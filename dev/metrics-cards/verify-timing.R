# Rscript --vanilla dev/metrics-cards/verify-timing.R from the checkout root.
# All altered days and boundary cases exist only in this test process.
source("dev/metrics-cards/app.R")
cat(metric_build(), R.version.string, iztech_file, iztech_hash, "\n")
for (pkg in c("LightLogR", "shiny", "bslib", "dplyr", "lubridate", "ggplot2", "circular", "hms"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")
stopifnot(as.character(packageVersion("LightLogR")) == "0.10.3",
          renv::lockfile_read("renv.lock")$Packages$LightLogR$Version == "0.10.3")
zone <- "Europe/Istanbul"
record <- metric_record(six_days = TRUE)
record$analysis_settings$daily_coverage_percent <- summary_validate_coverage(80)
basis <- metric_basis(record)
cut <- metric_basis(metric_record(six_days = TRUE, partial = TRUE))
sample <- readRDS(iztech_file) |>
  dplyr::ungroup() |>
  dplyr::filter(Id %in% sprintf("IZTECH_S%03d", c(2:3, 5:8, 10:13))) |>
  dplyr::mutate(day = as.Date(Datetime, tz = zone))
stopifnot(nrow(sample) == 86400L, all(basis$valid_lux), !any(sample$is.implicit),
  all(is.finite(sample$MEDI)), all(sample$MEDI >= 0), identical(sample$MEDI, basis$source$data$MEDI),
  identical(sample$Datetime, basis$source$data$Datetime), nrow(cut$frame) == 84623L)
days <- split(sample, paste(sample$Id, sample$day, sep = "/"))
people_data <- split(sample, sample$Id)
stopifnot(length(days) == 60L, length(people_data) == 10L,
  all(vapply(days, function(d) nrow(d) == 1440L && all(diff(as.numeric(d$Datetime)) == 60), logical(1))))

# Recreate actual card inputs including defaults, as seen by the Shiny server.
controls <- function(cards) {
  input <- list(variable = "MEDI", shared_group = "default")
  for (a in cards) {
    fields <- list(label = "", group = "shared", variable = "shared", value = a$setting,
      comparison = a$comparison %||% "above", upper = a$upper %||% 1000, when = a$when %||% "first",
      bin = "1", field = a$field %||% "mean", scale = a$scale %||% "raw",
      period = a$period %||% "brightest", wrap = isTRUE(a$wrap))
    input[paste0(a$id, "_", names(fields))] <- fields
  }
  input
}
as_specs <- function(cards) {
  input <- controls(cards)
  name_cards(dplyr::bind_rows(lapply(cards, card_spec_from_input, input = input)))
}
specs <- as_specs(starter_cards("timing"))
usual <- as_specs(starter_cards("typical"))

# Both entry points use the same routes. The entry chooses the initial
# field only. Card and result badges follow the independently selected field.
entries <- unlist(card_shelves, use.names = FALSE)
stopifnot(length(card_shelves) == 6L, !anyDuplicated(entries),
  setequal(vapply(entries, function(x) library_card(x)$type, ""), names(card_types)),
  identical(library_card("window")$field, "mean"),
  identical(library_card("window_time")$field, "midpoint"))
for (shelf in c(TRUE, FALSE)) {
  html <- as.character(shiny::tagList(picker_options(4L, shelf)))
  for (entry in entries)
    stopifnot(grepl(paste0('id="', if (shelf) "add_" else "append_", entry, '"'), html, fixed = TRUE))
}
for (tab in names(card_shelves)) for (entry in card_shelves[[tab]]) {
  option <- library_card(entry)
  d <- card_identity(option$type, option$field)
  stopifnot(d$category == tab)
  if (length(d$outputs)) {
    html <- as.character(card_controls(c(option, list(id = "M90", setting = d$setting))))
    stopifnot(grepl(paste0('value="', option$field, '" selected'), html, fixed = TRUE))
  }
}
categories <- function(key) unname(vapply(card_type(key)$outputs, function(x) card_identity(key, x)$category, ""))
stopifnot(identical(categories("window"), c("Level", rep("Timing", 3))),
          identical(categories("barroso"), c(rep("Level", 4), "Duration", "Duration", "Dynamics")))
# Keep the full category and result in the accessible name. The tile
# itself only needs the result because its tab already gives the category.
tiles <- as.character(shiny::tagList(picker_options(6L, shelf = TRUE)))
card_html <- as.character(shiny::tagList(lapply(starter_cards("timing"), card_controls)))
stopifnot(grepl('class="mc-category">Circadian variation</span>', tiles, fixed = TRUE),
          grepl('aria-label="Add Barroso metrics · Dynamics · Circadian variation"', tiles, fixed = TRUE),
          grepl('id="M1_focus"', card_html, fixed = TRUE),
          !grepl('href="#answers"', card_html, fixed = TRUE))
cat("PASS · six categories, both add routes, every window and Barroso field.\n")
timed <- function(x, cards) {
  time <- system.time(res <- calculate_cards(x, cards))
  cat(nrow(x$frame), "minutes", nrow(cards), "cards", time["elapsed"], "s\n")
  res
}
first <- timed(basis, specs)
again <- timed(basis, specs)
stopifnot(identical(again, first), nrow(first$results) == 200L)
preset <- timed(basis, usual)
stopifnot(nrow(preset$results) == 800L, length(comparison_pages(preset$results)) == 6L,
  !any(nzchar(preset$results$diagnostic)), !any(nzchar(first$results$diagnostic)))
same <- function(x, y) isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-10, scale = 1))
show_one <- function(result, id = "IZTECH_S002") {
  data <- subset(result$results, person == id)
  data$display <- vapply(seq_len(nrow(data)), function(i) result_label(data[i, ]), character(1))
  print(data[, c("instance","period","display","reason")], row.names = FALSE)
}
show_one(first)
# All 13 daily results and all 2 per-participant results from the package.
# Explicit thresholds and defaults are independent of our card catalogue.
direct_daily <- function(d) {
  x <- d$MEDI
  t <- d$Datetime
  times <- LightLogR::timing_above_threshold(x, t, "above", 250, na.rm = TRUE)
  m <- LightLogR::bright_dark_period(LightLogR::log_zero_inflated(x), t,
    "brightest", "10 hours", na.rm = TRUE)
  l <- LightLogR::bright_dark_period(LightLogR::log_zero_inflated(x), t,
    "darkest", "5 hours", loop = TRUE, na.rm = TRUE)
  mins <- function(x) as.numeric(x, units = "minutes")
  c(mins(LightLogR::duration_above_threshold(x, t, "above", 250, na.rm = TRUE)),
    mins(LightLogR::duration_above_threshold(x, t, "above", 1000, na.rm = TRUE)),
    mins(LightLogR::period_above_threshold(x, t, "above", 250, na.rm = TRUE)),
    as.numeric(times$first), as.numeric(times$mean), as.numeric(times$last),
    LightLogR::dose(x, t, na.rm = TRUE),
    mins(LightLogR::duration_above_threshold(x, t, "below", 1, na.rm = TRUE)),
    mins(LightLogR::duration_above_threshold(x, t, threshold = c(1,10), na.rm = TRUE)),
    LightLogR::exp_zero_inflated(m$mean), LightLogR::exp_zero_inflated(l$mean),
    as.numeric(m$midpoint), as.numeric(l$midpoint))
}
direct_person <- function(d) with(d, c(LightLogR::interdaily_stability(MEDI, Datetime, na.rm = TRUE),
                                       LightLogR::intradaily_variability(MEDI, Datetime, na.rm = TRUE)))
compare <- function(run, dates, persons) {
  for (id in names(dates)) {
    rows <- subset(run$results, group_key == id)
    if (!same(rows$value, dates[[id]])) stop(paste("Daily difference", id))
  }
  for (id in names(persons)) {
    rows <- subset(run$results, person == id & grouping == "Participant")
    stopifnot(same(rows$value, persons[[id]]))
  }
}
direct <- lapply(people_data, direct_person)
compare(preset, lapply(days, direct_daily), direct)
compare(first, lapply(days, function(d) with(d,
  c(as.numeric(LightLogR::midpointCE(MEDI, Datetime)), as.numeric(LightLogR::centroidLE(MEDI, Datetime)),
    LightLogR::bright_dark_period(MEDI, Datetime, "brightest", "10 hours")$mean))), direct)

# Independently check the table's one-person means against the raw dates.
# Use unit vectors for the reference, separate from the LightLogR conversion.
reference_clock <- function(x) {
  t <- as.POSIXlt(x, tz = zone)
  angle <- 2 * pi * (t$hour * 3600 + t$min * 60 + t$sec) / 86400
  (atan2(mean(sin(angle)), mean(cos(angle))) %% (2 * pi)) * 86400 / (2 * pi)
}
reference_day <- people_data[["IZTECH_S002"]] |>
  dplyr::summarise(half = LightLogR::midpointCE(MEDI, Datetime),
    centroid = LightLogR::centroidLE(MEDI, Datetime),
    brightest = LightLogR::bright_dark_period(MEDI, Datetime, "brightest", "10 hours")$mean,
    darkest = LightLogR::bright_dark_period(MEDI, Datetime, "darkest", "10 hours")$mean,
    threshold = LightLogR::barroso_lighting_metrics(MEDI, Datetime)$bright_threshold, .by = day)
check_person <- function(run, dates) {
  data <- subset(run$results, person == "IZTECH_S002" & grouping == "Participant + Local date")
  means <- person_means(data)
  print(means)
  expected <- with(dates, c(reference_clock(half), reference_clock(centroid), mean(brightest)))
  stopifnot(same(means$value, expected), all(means$available == nrow(dates)), all(means$days == 6L),
    mean_controls(run$results, "IZTECH_S002") == "none")
  page <- as.character(card_results(run, "IZTECH_S002"))
  stopifnot(length(gregexpr('class="mc-overall"', page, fixed = TRUE)[[1]]) == 2L,
    grepl("S002 · Daily mean", page), grepl(paste0(nrow(dates), "/6 days"), page),
    grepl("circular mean", page), !grepl("input.mean_weight", page, fixed = TRUE))
  page
}
page <- check_person(first, reference_day)
stopifnot(grepl("12:24", page), grepl("13:15:05", page), grepl("290 lx", page))
clock_pair <- function(hours) as.numeric(as.POSIXct(paste(c("2025-01-07","2025-01-09"), hours), tz = zone))
stopifnot(round(mean_clock_seconds(clock_pair(c("23:55:00","00:05:00")))) %% 86400 == 0,
          is.na(mean_clock_seconds(clock_pair(c("07:00:00","19:00:00")))),
          is.na(mean_clock_seconds(c(NA_real_, NA_real_))))
cat("PASS · one-person clock means across midnight, cancellation and unavailable values.\n")

# Every clock column in the timing starter and typical set, including
# windows that wrap and days when the threshold was never reached.
for (run in list(first, preset)) {
  for (id in run$ids) {
    clocks <- subset(run$results, person == id & unit == "local time")
    summary <- person_means(clocks)
    for (i in seq_len(nrow(summary))) {
      stamps <- clocks$value[clocks$instance == summary$instance[i] & is.finite(clocks$value)]
      stopifnot(length(stamps) == summary$available[i])
      if (length(stamps))
        stopifnot(same(summary$value[i], reference_clock(as.POSIXct(stamps, origin = "1970-01-01", tz = zone))))
    }
  }
}
cat("PASS · all participant clock summaries for the two presets.\n")

# The two weighting choices differ for clocks even on a balanced panel.
# Compare each one independently with a direct trigonometric calculation.
direction <- function(seconds) {
  a <- 2 * pi * seconds[is.finite(seconds)] / 86400
  if (!length(a) || Mod(mean(exp(1i * a))) < 1e-8) return(NA_real_)
  Arg(mean(exp(1i * a))) %% (2 * pi) * 86400 / (2 * pi)
}
for (run in list(first, preset)) {
  clock_data <- subset(run$results, unit == "local time")
  for (part in split(clock_data, clock_data$instance)) {
    seconds <- as.numeric(hms::as_hms(as.POSIXct(part$value, origin = "1970-01-01", tz = zone)))
    per_person <- vapply(split(seconds, part$person), direction, numeric(1))
    overall <- daily_means(part)$overall
    stopifnot(same(overall$value, direction(per_person)), same(overall$by_day, direction(seconds)))
  }
}
same_clock <- subset(first$results, instance == "M1")[1:4, ]
same_clock$person <- rep(c("A", "B"), each = 2L)
same_clock$value <- c(clock_pair(c("07:00:00","19:00:00")), clock_pair(c("23:55:00","00:05:00")))
cancel <- daily_means(same_clock)
stopifnot(cancel$overall$contributors == 1, cancel$overall$cancelled == 1,
  round(cancel$overall$value) %% 86400 == 0, round(cancel$overall$by_day) %% 86400 == 0)
cat("PASS · equal person and equal date circular means, including a cancelled person.\n")

# summary_metrics uses seconds for durations and local seconds from
# midnight for times. Test those summaries independently of the visible
# table, which uses circular means for clock times.
public <- capture_metric(LightLogR::summary_metrics(sample, Variable.colname = MEDI,
  Datetime.colname = Datetime, Id.colname = Id, programmatic.use = TRUE))
stopifnot(!nzchar(public$notes), nrow(public$value) == 15L)
names_in_order <- c("duration_above_250", "duration_above_1000", "period_above_250",
  "first_timing_above_250", "mean_timing_above_250", "last_timing_above_250",
  "dose", "duration_below_1", "duration_within_1-10", "brightest_10h_mean", "darkest_5h_mean",
  "brightest_10h_midpoint", "darkest_5h_midpoint", "interdaily_stability", "intradaily_variability")
for (i in seq_along(names_in_order)) {
  rows <- preset$results[preset$results$instance == paste0("M", i), ]
  values <- chart_number(rows, zone)
  if (rows$unit[1] == "min") values <- values * 60
  expected <- public$value[public$value$name == names_in_order[i], c("mean","SD","min","max")]
  stats <- c(mean(values, na.rm = TRUE), sd(values, na.rm = TRUE), range(values, na.rm = TRUE))
  stopifnot(same(stats, unlist(expected)))
}
cat("PASS · 800 individual typical results and 15 × 4 summary_metrics statistics.\n")
# Evaluate the literal examples shown to the user on the original RDS.
check_example <- function(run, data) {
  code <- card_example(run, data)$children[[2]]$children[[1]]$children[[1]]
  result <- eval(parse(text = code), new.env())
  ok <- data[is.finite(data$value), ]
  id <- if (people[2] %in% ok$person) people[2] else ok$person[1]
  ok <- ok[ok$person == id, ]
  ok <- ok[ok$period == ok$period[which.max(ok$recorded)], ]
  stopifnot(identical(names(result), ok$instance), same(vapply(result, as.numeric, numeric(1)), ok$value))
}
for (run in list(first, preset))
  for (section in split(run$results, run$results$grouping)) check_example(run, section)
cat("PASS · generated R for timing cards and the full typical set.\n")
# A second scale, other directions, every selectable field and bin size.
one <- metric_basis(apply_metric_example(record, "IZTECH_S002", "daily"))
make <- function(key, x = 0, ...) card_spec("M1", key, "", x, "shared", "shared", "MEDI", "default", ...)
solo <- timed(one, specs)
solo_page <- as.character(card_results(solo, "all"))
# The prepared revision and grouping references should differ. Compare
# the visible result sections, including the Overall row and each date.
tables <- function(html) {
  sections <- regmatches(html, gregexpr("(?s)<section class=\"mv-section\">.*?</section>", html, perl = TRUE))[[1]]
  stopifnot(length(sections) == 2L)
  sections
}
stopifnot(solo$revision != first$revision, identical(tables(solo_page), tables(page)))
six <- dplyr::bind_rows(specs, make("barroso", field = "bright_threshold") |> dplyr::mutate(instance = "M6"))
six$period_type[3] <- "darkest"
six_run <- timed(one, name_cards(six))
six_summary <- person_means(subset(six_run$results, grouping == "Participant + Local date"))
print(six_summary)
stopifnot(same(six_summary$value[3:4], c(mean(reference_day$darkest), mean(reference_day$threshold))),
  length(gregexpr('class="mc-overall"', as.character(card_results(six_run, "all")), fixed = TRUE)[[1]]) == 3L)
cat("PASS · same Overall when prepared alone or filtered, separate daily sections and rhythm results.\n")

# Reproduce the six cards from owner review. Reuse four unchanged cards.
six$wrap[3] <- TRUE
six <- name_cards(six)
changed <- cards_to_run(basis, six, first)
stopifnot(identical(changed, c("M3", "M6")))
delta <- timed(basis, six[six$instance %in% changed, ])
combined <- combine_cards(six, first, delta)
fresh <- timed(basis, six)
stopifnot(identical(combined$results, fresh$results), identical(combined$coverage, fresh$coverage),
  identical(combined$reused, c("M1", "M2", "M4", "M5")))
rhythms <- record_means(subset(combined$results, grouping == "Participant"))
daily <- daily_means(subset(combined$results, grouping == "Participant + Local date"))$overall
print(daily)
print(rhythms)
stopifnot(same(rhythms$value, rowMeans(do.call(cbind, direct))),
  same(daily$value[3], mean(vapply(days, function(d) with(d,
    LightLogR::bright_dark_period(MEDI, Datetime, "darkest", "10 hours", loop = TRUE)$mean), numeric(1)))),
  same(daily$value[4], mean(vapply(days, function(d) with(d,
    LightLogR::barroso_lighting_metrics(MEDI, Datetime)$bright_threshold), numeric(1)))))
print(hms::as_hms(daily$value[1:2]))
flags <- function(ids) focus_options(combined, ids)$enabled
stopifnot(identical(flags("M1"), c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE)),
  identical(flags("M5"), c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)),
  identical(flags(c("M6", "M2", "M1")), c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE)))
page6 <- as.character(card_results(combined, "all"))
stopifnot(!grepl('class="collapse show"', page6), grepl('href="#card_M6"', page6),
  length(gregexpr('class="mc-overall"', page6, fixed = TRUE)[[1]]) == 3L)
cat("PASS · matching results for all six cards, circular means, rhythm means and focus constraints.\n")

# Reproduce the owner's wrapped L8 comparison. Use the raw IZTECH days
# and a separate vector reference for clock summaries. The shortened
# example removes the two edge dates for three people for these metrics.
eight <- six
eight$setting[3] <- 8
eight <- name_cards(eight)
stopifnot(identical(cards_to_run(basis, eight, combined), "M3"))
full8 <- combine_cards(eight, combined, timed(basis, eight[3, ]))
cut8 <- timed(cut, eight)
reference8 <- sample |>
  dplyr::summarise(
    M1 = as.numeric(hms::as_hms(LightLogR::midpointCE(MEDI, Datetime))),
    M2 = as.numeric(hms::as_hms(LightLogR::centroidLE(MEDI, Datetime))),
    M3 = LightLogR::bright_dark_period(MEDI, Datetime, "darkest", "8 hours", loop = TRUE)$mean,
    M6 = LightLogR::barroso_lighting_metrics(MEDI, Datetime)$bright_threshold, .by = c(Id, day)) |>
  dplyr::mutate(edge = day == min(day) | day == max(day), .by = Id)
for (shortened in c(FALSE, TRUE)) {
  run8 <- if (shortened) cut8 else full8
  ref <- reference8
  if (shortened) ref <- subset(ref, !(edge & Id %in% c("IZTECH_S002", "IZTECH_S003", "IZTECH_S005")))
  answers <- daily_means(subset(run8$results, grouping == "Participant + Local date"))$overall
  for (id in c("M1", "M2", "M3", "M6")) {
    avg <- if (id %in% c("M1", "M2")) direction else mean
    expected <- vapply(split(ref[[id]], ref$Id), avg, numeric(1))
    result <- answers[answers$instance == id, ]
    stopifnot(same(result$value, avg(expected)), same(result$by_day, avg(ref[[id]])),
              result$available == nrow(ref))
  }
  print(answers[, c("instance","available","value","by_day")], digits = 12)
  print(lapply(answers[c("value","by_day")], function(x) hms::as_hms(x[1:2])))
  page <- as.character(card_results(run8, "all"))
  if (shortened) stopifnot(grepl("Usable days vary", page), grepl("3.87 lx", page), grepl("4.18 lx", page))
  else stopifnot(grepl("Only clock averages", page), grepl("3.79 lx", page),
    all(vapply(c("13:35", "13:50:21", "13:50:24"), grepl, logical(1), x = page)),
    !grepl("13:34:31|13:34:44", page))
}
cat("PASS · L8 with wrap, ten people, equal and unequal day counts, both clock precisions.\n")

# Check aggregation separately from metric definitions. Every daily type,
# including each selectable result of a multi-output card, on the same
# unequal panel. Use saved values directly and no workbench mean helpers
# for the reference. Include non-matches, zeros and an empty column.
daily_types <- names(Filter(function(x) x$daily && x$shape == "scalar", card_types))
all_daily <- dplyr::bind_rows(
  lapply(setdiff(daily_types, c("barroso", "window", "mder")),
    function(key) make(key, card_type(key)$setting)),
  make("mean", 250), make("last", 250),
  make("mder", numerator = "MEDI", denominator = "LIGHT"),
  lapply(unname(window_fields), function(field) make("window", 10, field = field)),
  lapply(unname(barroso_fields), function(field) make("barroso", field = field)),
  make("first", 1e6))
all_daily$instance <- paste0("M", seq_len(nrow(all_daily)))
mixed_panel <- timed(cut, name_cards(all_daily))$results
stopifnot(!any(mixed_panel$status == "Failed"), mean_controls(mixed_panel) == "both")
for (complete_only in c(FALSE, TRUE)) {
  answer <- daily_means(mixed_panel, complete_only)$overall
  for (id in all_daily$instance) {
    raw <- subset(mixed_panel, instance == id & is.finite(value) & (!complete_only | recorded == 1440))
    overall <- answer[answer$instance == id, ]
    stopifnot(nrow(raw) == overall$available)
    if (!nrow(raw)) {
      stopifnot(id == tail(all_daily$instance, 1), is.na(overall$value), is.na(overall$by_day))
      next
    }
    values <- raw$value
    avg <- mean
    if (raw$unit[1] == "local time") {
      values <- as.numeric(hms::as_hms(as.POSIXct(values, origin = "1970-01-01", tz = zone)))
      avg <- direction
    }
    people_ref <- vapply(split(values, raw$person), avg, numeric(1))
    stopifnot(same(avg(people_ref), overall$value), same(avg(values), overall$by_day))
  }
}
cat("PASS · both weights with and without partial days for", nrow(all_daily),
    "columns covering all", length(daily_types), "daily card types.\n")

# A one-card edit in the 15-card preset, plus stale or unsafe cache entries.
edit <- usual
edit$setting[1] <- 300
edit <- name_cards(edit)
print(system.time(stopifnot(length(cards_to_run(basis, usual, preset)) == 0L)))
updated <- cards_to_run(basis, edit, preset)
stopifnot(identical(updated, "M1"))
partial <- combine_cards(edit, preset, timed(basis, edit[1, ]))
stopifnot(identical(partial$results, timed(basis, edit)$results), length(partial$reused) == 14L)
for (key in c("binding", "revision", "main", "minimum", "valid_lux", "registry", "version", "zone")) {
  stale <- preset
  stale[[key]] <- NULL
  stopifnot(identical(cards_to_run(basis, usual, stale), usual$instance))
}
failed <- preset
failed$results$status[1] <- "Failed"
stopifnot(identical(cards_to_run(basis, usual, failed), "M1"),
  identical(cards_to_run(cut, usual, preset), usual$instance))
cat("PASS · 14 of 15 reused, exact rerun equality, stale inputs, failures.\n")
more <- dplyr::bind_rows(
  make("spell", 1, comparison = "below"), make("spell", 1, comparison = "between", upper = 10),
  lapply(c(15, 30, 60), function(bin) make("centroid", bin)),
  lapply(unname(window_fields), function(key) make("window", 5, period_type = "darkest", field = key, wrap = TRUE)),
  lapply(unname(barroso_fields), function(key) make("barroso", field = key)))
more$instance <- paste0("M", seq_len(nrow(more)))
more <- name_cards(more)
extra <- timed(one, more)
direct_extra <- function(d) {
  x <- d$MEDI
  t <- d$Datetime
  mins <- function(x) as.numeric(x, units = "minutes")
  b <- LightLogR::barroso_lighting_metrics(x, t)
  w <- LightLogR::bright_dark_period(x, t, "darkest", "5 hours", loop = TRUE)
  c(mins(LightLogR::period_above_threshold(x, t, "below", 1)),
    mins(LightLogR::period_above_threshold(x, t, threshold = c(1,10))),
    as.numeric(LightLogR::centroidLE(x, t, bin.size = "15 minutes")),
    as.numeric(LightLogR::centroidLE(x, t, bin.size = "30 minutes")),
    as.numeric(LightLogR::centroidLE(x, t, bin.size = "1 hour")),
    w$mean, as.numeric(w$midpoint), as.numeric(w$onset), as.numeric(w$offset),
    b$bright_threshold, b$dark_threshold, b$bright_mean_level, b$dark_mean_level,
    mins(b$bright_cluster), mins(b$dark_cluster), b$circadian_variation)
}
compare(extra, lapply(days[startsWith(names(days), "IZTECH_S002/")], direct_extra), list())
check_example(extra, extra$results)
stopifnot(grepl("All seven", as.character(card_results(extra, "all"))),
          grepl("1 to 23", card_problem(one, name_cards(make("window", 24)))),
          grepl("15, 30", card_problem(one, name_cards(make("centroid", 17)))))
# Real partial days at 80% versus 100%. Rhythm warnings must exactly
# match public functions, down to the affected local date and metric.
partial <- timed(cut, specs)
partial_page <- check_person(partial, reference_day[2:5, ])
stopifnot(grepl("Insufficient", partial_page), grepl("Excluded", partial_page))
show_one(partial)
r <- partial$results
stopifnot(sum(r$status == "Excluded") == 9L, sum(r$status == "Insufficient") == 15L,
          sum(is.finite(r$value)) == 176L, sum(nzchar(r$diagnostic)) == 6L)
for (person in c("IZTECH_S002", "IZTECH_S003", "IZTECH_S005")) {
  group <- r[r$person == person & r$grouping == "Participant", ]
  d <- cut$source$data[cut$source$data$Id == person, ]
  dates <- as.Date(d$Datetime, tz = zone)
  d <- d[as.numeric(table(dates)[as.character(dates)]) >= 1152, ]
  notes <- c(capture_metric(LightLogR::interdaily_stability(d$MEDI, d$Datetime))$notes,
             capture_metric(LightLogR::intradaily_variability(d$MEDI, d$Datetime))$notes)
  stopifnot(identical(group$diagnostic, trimws(notes)), all(is.na(group$value)),
            all(grepl("100%", group$reason)))
}
renamed <- specs
renamed$label[4] <- "Regularity"
renamed$automatic[4] <- FALSE
kept <- combine_cards(renamed, partial)
stopifnot(!length(cards_to_run(cut, renamed, partial)), !length(kept$calculated),
  identical(kept$results$diagnostic, partial$results$diagnostic),
  all(kept$results$label[kept$results$instance == "M4"] == "Regularity"),
  identical(partial$specs, specs))
at100 <- cut
at100$minimum <- 100
recovered <- timed(at100, specs)
rec <- subset(recovered$results, grouping == "Participant")
stopifnot(all(is.finite(rec$value)), all(!nzchar(rec$diagnostic)), sum(rec$included == 4L) == 6L)
for (id in names(people_data)) {
  d <- people_data[[id]]
  if (id %in% partial_windows$Id) d <- d[d$day > min(d$day) & d$day < max(d$day), ]
  stopifnot(same(rec$value[rec$person == id], direct_person(d)))
}
print(rec[rec$person == "IZTECH_S002", c("label", "value", "reason")])
check_example(recovered, rec)
for (other in list(NULL, "M5")) {
  v <- chart_model(recovered, "all", "M4", other)
  stopifnot(sum(v$points$window == "Fewer full days") == 3L,
    sum(v$points$window == "Complete") == 7L, !any(v$points$partial),
    grepl("3 with fewer complete days", chart_caption(v)))
  single <- chart_model(recovered, "IZTECH_S002", "M4", other)
  stopifnot(single$points$reason == "4 complete days used (08 Jan 2025 to 11 Jan 2025).",
    single$points$window == "Fewer full days", !grepl("partial", chart_caption(single)),
    grepl("Fewer full days", as.character(chart_table(single))))
  for (style in if (is.null(other)) c("dots","histogram") else "scatter") {
    marks <- ggplot2::ggplot_build(metric_chart(v, style))$data[[1]]
    if (style == "histogram") stopifnot(sum(marks$count) == 10L) else stopifnot(sum(marks$shape == 0) == 3L)
  }
}
stopifnot(all(rec$status[rec$included == 4L] == "Fewer complete days"),
  all(rec$status[rec$included == 6L] == "Complete"))
stopifnot(nrow(chart_model(partial, "all", "M4","M5")$points) == 7,
  nrow(chart_model(partial, "all", "M1","M2")$points) == 54,
  is.null(scatter_fit(chart_model(first, "all", "M1","M2"))$line),
  grepl("different groups", chart_model(first, "all", "M1","M5")$problem))
cat("PASS · complete days, differing coverage decisions, warnings and chart pairings.\n")

# Public summary_metrics retains some warned estimates on the cut days.
# Keep the nine unaffected daily fields comparable. Explicitly account
# for each stricter omission among the other six fields.
cut_preset <- timed(cut, usual)$results
public_cut <- capture_metric(LightLogR::summary_metrics(cut$source$data, Variable.colname = MEDI,
  Datetime.colname = Datetime, Id.colname = Id, programmatic.use = TRUE))
stopifnot(grepl("6 warnings", public_cut$notes), nrow(public_cut$value) == 15L,
          sum(nzchar(cut_preset$diagnostic)) == 6L)
for (i in seq_along(names_in_order)) {
  rows <- cut_preset[cut_preset$instance == paste0("M", i), ]
  if (i <= 9L) {
    values <- chart_number(rows, zone)
    if (rows$unit[1] == "min") values <- values * 60
    expected <- public_cut$value[public_cut$value$name == names_in_order[i], c("mean","SD","min","max")]
    stopifnot(sum(rows$status == "Excluded") == 3L,
      same(c(mean(values, na.rm = TRUE), sd(values, na.rm = TRUE), range(values, na.rm = TRUE)),
           unlist(expected)))
  } else if (i <= 13L) {
    stopifnot(sum(rows$status == "Excluded") == 3L, sum(rows$status == "Insufficient") == 3L,
      sum(is.finite(rows$value)) == 54L)
  } else {
    stopifnot(sum(rows$status == "Insufficient") == 3L, sum(is.finite(rows$value)) == 7L,
      identical(rows$diagnostic, r$diagnostic[r$metric == rows$metric[1]]))
  }
}
cat("PASS · cut-day preset, nine matching fields, six protected fields and six warning texts.\n")

# The Dashboard denominator can be high while the ordered sequence is broken.
risk <- name_cards(dplyr::bind_rows(specs, make("spell", 250) |> dplyr::mutate(instance = "M6"),
  make("minutes", 250) |> dplyr::mutate(instance = "M7")))
for (variant in c("mask","missing_hour","interior_day","negative","zero","flat","duplicate","shifted")) {
  altered <- one
  d <- altered$source$data
  if (variant == "mask") d$is.implicit[3000] <- TRUE
  if (variant == "missing_hour") d$MEDI[3001:3060] <- NA
  if (variant == "interior_day") d$MEDI[2881:4320] <- NA
  if (variant == "negative") d$MEDI[3000] <- -1
  if (variant == "zero") d$MEDI[] <- 0
  if (variant == "flat") d$MEDI[] <- 12
  if (variant == "duplicate") d$Datetime[3000] <- d$Datetime[2999]
  if (variant == "shifted") d$Datetime[3000] <- d$Datetime[3000] + 30
  altered$source$data <- d
  values <- calculate_cards(altered, risk)$results
  rhythm <- subset(values, grouping == "Participant")
  third <- subset(values, period == "09 Jan 2025")
  stopifnot(all(is.na(rhythm$value)))
  if (variant %in% c("mask","negative","missing_hour"))
    stopifnot(is.finite(third$value[5]), all(is.na(third$value[1:4])), third$included[1] == 1L)
  if (variant == "missing_hour") stopifnot(all(grepl("24 h", rhythm$diagnostic)))
  if (variant == "interior_day") stopifnot(all(grepl("interrupts", rhythm$reason)), all(third$status == "Unavailable"), all(grepl("No usable readings", third$reason)))
  if (variant %in% c("duplicate","shifted")) stopifnot(all(third$status == "Unavailable"))
  if (variant %in% c("flat","zero")) stopifnot(all(grepl("variation", rhythm$reason)),
    all(third$value[4:5] == 0), grepl("ties", third$reason[3]))
  if (variant == "zero") {
    stopifnot(all(is.na(third$value[1:2])), third$value[3] == 0)
    z <- calculate_cards(altered, more[10:16, ])$results
    stopifnot(all(is.na(z$value[z$field == "circadian_variation"])),
      all(is.finite(z$value[z$field != "circadian_variation"])))
  }
}
strict <- specs
strict$group_mode[4] <- "main"
strict$group_mode[5] <- "pool"
strict$pooled[5] <- TRUE
mixed <- calculate_cards(basis, strict)$results
stopifnot(sum(mixed$metric == "stability") == 60L,
  all(mixed$status[mixed$metric == "stability"] == "Insufficient"),
  all(mixed$status[mixed$metric == "variability"] == "Unavailable"),
  all(is.finite(mixed$value[mixed$metric == "half"])))
empty <- metric_basis(apply_metric_example(record, "empty", "person"))
stopifnot(grepl("No rows", card_problem(empty, specs)))
# Local clock changes and a wrapped night on a fixed-offset day.
for (date in c("2025-03-30","2025-10-26")) {
  time <- seq(as.POSIXct(paste(date, "00:00:00"), tz = "Europe/Berlin"), by = "min", length.out = 1440)
  stopifnot(grepl("clock changes", cycle_problem(data.frame(Datetime = time), diff(as.numeric(time)), "whole_day")))
}
day <- metric_coverage(one, "MEDI")[1:1440, ]
day$reading <- rep(c(0,20,0), c(120,1140,180))
night <- card_cell(day, more[6,], 80, NULL)
stopifnot(night$value == 0, grepl("21:00–01:59 · wraps", as.character(clock_strip(night)), fixed = TRUE))
day$reading[] <- 1
at <- card_cell(day, more[1, ], 80, NULL)
band <- card_cell(day, more[2, ], 80, NULL)
stopifnot(at$value == 1440, band$value == 1440)
day$reading[] <- 10
stopifnot(card_cell(day, more[2, ], 80, NULL)$value == 0)
cat("PASS · missing times, masks, midnight, clock changes, thresholds, zero, constant, invalid cadence and grouping.\n")
# Replace the current set, change the display, edit and go back without
# silently changing a completed run. The browser test uses a real worker.
shiny::testServer(metrics_cards_server(apply_metric_example(record, "IZTECH_S002", "daily"),
                                      workers = 0L, set = "timing"), {
  finish <- function() {
    for (i in seq_len(100)) {
      later::run_now(.02)
      session$flushReact()
      if (!task$busy()) break
    }
    if (!is.null(error())) stop(error())
  }
  do.call(session$setInputs, controls(starter_cards("timing")))
  session$setInputs(view = "all", minimum = 80, selection = "IZTECH_S002", grouping = "daily",
                    calculate = 1L)
  finish()
  initial_run <- last()
  stopifnot(is.null(problem()), initial_run$number == 1, nrow(initial_run$results) == 20,
    grepl("13:21:27", output$comparison$html), grepl("S002 · Daily mean", output$comparison$html),
    grepl("13:15:05", output$comparison$html), output$mean_controls == "none")
  session$setInputs(M3_value = 24, calculate = 2L)
  stopifnot(!is.null(problem()), identical(last(), initial_run))
  session$setInputs(M3_value = 5, M3_scale = "log", M3_period = "darkest", M3_wrap = TRUE, M3_field = "midpoint")
  stopifnot(identical(last(), initial_run), settings_changed(), draft()$label[3] == "L5 log midpoint ↻")
  session$setInputs(preset = "typical", use_preset = 1)
  do.call(session$setInputs, controls(starter_cards("typical", 6L)))
  stopifnot(identical(last(), initial_run), nrow(draft()) == 15L, identical(draft()$label, usual$label))
  session$setInputs(calculate = 3L)
  finish()
  saved <- last()
  stopifnot(saved$number == 2, nrow(saved$results) == 80, length(pages()) == 6L)
  for (key in names(pages())) {
    session$setInputs(columns = key)
    stopifnot(identical(saved, last()), identical(unique(shown()$results$instance), pages()[[key]]),
              nzchar(output$comparison$html),
              grepl("S002 · Daily mean", output$comparison$html) ==
                any(shown()$results$grouping == "Participant + Local date"))
  }
  session$setInputs(preset = "timing", use_preset = 2)
  do.call(session$setInputs, controls(starter_cards("timing", 21L)))
  session$setInputs(calculate = 4L)
  finish()
  stopifnot(output$many_cards == "no", last()$number == 3, identical(last()$specs$label, specs$label),
    same(last()$results$value, initial_run$results$value))
})
cat("PASS · testServer, changing a window, invalid edits, saved runs, preset changes and six sets of columns.\n")
# R14. Column changes retain open participants in the same saved result.
# Retain both levels across recalculation, with separate overview and focus folds.
shiny::testServer(metrics_cards_server(record, workers = 0L, set = "typical"), {
  do.call(session$setInputs, controls(starter_cards("typical")))
  session$setInputs(view = "all", columns = "M10", minimum = 80)
  saved <- preset
  saved$number <- 1L
  saved$elapsed <- 4
  last(saved)
  session$flushReact()
  session$setInputs(fold_columns_IZTECH_S006 = 1L, fold_columns = 1L)
  session$setInputs(columns = "M12")
  stopifnot(grepl('class="collapse show"', output$comparison$html),
    grepl('class="collapse show"', output$detail_columns$html))
  session$setInputs(columns = "M14")
  stopifnot(!grepl("fold_columns_IZTECH", output$comparison$html), grepl("10 people · Mean", output$comparison$html))
  session$setInputs(columns = "M4")
  stopifnot(grepl('class="collapse show"', output$detail_columns$html),
    grepl("The dot marks the time.", output$detail_columns$html, fixed = TRUE))
  session$setInputs(fold_columns_IZTECH_S006 = 2L)
  session$setInputs(columns = "M10")
  stopifnot(!grepl('class="collapse show"', output$detail_columns$html))
  session$setInputs(fold_columns_IZTECH_S006 = 3L)
  session$setInputs(view = "IZTECH_S002")
  stopifnot(grepl("S002 · Daily mean", output$comparison$html))
  session$setInputs(view = "all")
  saved$number <- 2L
  last(saved)
  session$flushReact()
  stopifnot(grepl('class="collapse show"', output$comparison$html),
    grepl('class="collapse show"', output$detail_columns$html))
  session$setInputs(columns = "overview")
  stopifnot(!grepl('class="collapse show"', output$comparison$html))
  session$setInputs(M4_focus = 1L, M1_focus = 1L, M12_focus = 1L, M3_focus = 1L, M14_focus = 1L)
  stopifnot(length(focus()) == 3L, !"M14" %in% focus(), identical(unique(shown()$results$instance), focus()))
  session$setInputs(overview = 1L)
  stopifnot(!length(focus()), identical(shown(), saved))
})
cat("PASS · overview, persistent folds, clock caption and three-card focus.\n")
