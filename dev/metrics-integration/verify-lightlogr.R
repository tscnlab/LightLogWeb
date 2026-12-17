# Mixed-interval reference check using the same sample and initialization
# as the sidebar's LightLogR example. Run from the project root.
source("dev/summary-vision/runtime.R")
cat(R.version.string, "· LightLogR::sample.data.environment\n")
for (pkg in c("LightLogR", "lubridate", "dplyr", "shiny"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")

r <- grouping_initialize_record(load_dataset_example("sample"))
b <- metrics_basis(r)
prepared <- dataset_raw_data(r)
raw <- dplyr::ungroup(LightLogR::sample.data.environment)
step <- vapply(split(raw$Datetime, raw$Id), function(time) unique(diff(as.numeric(time))), 0)
stopifnot(identical(step, c(Environment = 30, Participant = 10)),
  identical(b$intervals, step), !nrow(b$issues), b$zone == "Europe/Berlin",
  identical(dplyr::ungroup(prepared), raw))
print(lapply(split(raw$Datetime, raw$Id), range))
card <- function(index, metric, value)
  card_spec(paste0("M", index), metric, "", value, "shared", "shared", "MEDI", "default")
specs <- name_cards(metric_spec_units(b, rbind(card(1, "minutes", 250), card(2, "minutes", 1000),
  card(3, "level", 13), card(4, "recorded", NA_real_), card(5, "dose", NA_real_), card(6, "cross", 250))))
run <- calculate_cards(b, specs)
rows <- run$results
print(run$coverage$MEDI)
stopifnot(nrow(rows) == 72L, all(rows$status == "Complete"), all(rows$recorded == 1440),
  all(rows$epoch == step[rows$person]), all(rows$used == rows$expected),
  all(rows$expected == 86400 / step[rows$person]), !any(rows$partial_input))
# Independently integrate durations over the original elapsed times, even
# for a pool containing both recordings. Determine the level from the top
# down, stopping when 13 hours of exposure have accumulated.
reference <- function(data, intervals = step) {
  seconds <- intervals[as.character(data$Id)]
  value <- data$MEDI
  rank <- order(value, decreasing = TRUE)
  c(sum(seconds[value >= 250]) / 60, sum(seconds[value >= 1000]) / 60,
    value[rank[which(cumsum(seconds[rank]) >= 13 * 3600)[1L]]], sum(seconds) / 60)
}
check_example <- function(saved, results, expected, source_rows = prepared) {
  example <- card_example(saved, results)
  code <- example$children[[2]]$children[[1]]$children[[1]]
  values <- eval(parse(text = code), envir = list(prepared = source_rows))
  stopifnot(identical(names(values), results$instance),
    isTRUE(all.equal(results$value, expected, tolerance = 1e-10)),
    isTRUE(all.equal(unname(unlist(values)), expected, tolerance = 1e-10)))
}
dates <- as.Date(raw$Datetime, tz = "Europe/Berlin")
for (key in unique(rows$group_key)) {
  group <- rows[rows$group_key == key, ]
  data <- raw[raw$Id == group$person[1] & dates == group$date[1], ]
  light <- data$MEDI
  crossing <- which(diff(light >= 250) != 0L) + 1L
  trace <- group$related[[6L]]
  stopifnot(identical(as.numeric(trace$crossings$after), as.numeric(data$Datetime[crossing])))
  check_example(run, group, c(reference(data), sum(light) * step[[as.character(data$Id[1])]] / 3600, length(crossing)))
}
print(rows[rows$instance == "M1", c("person", "date", "epoch", "value")])
pool <- specs[1:4, ]
pool$group_mode <- "pool"
pool$pooled <- TRUE
combined <- calculate_cards(b, pool)
check_example(combined, combined$results, reference(raw))
print(combined$results[c("label", "value", "unit")])
stopifnot(nrow(chart_model(run, "all", "M1", "M2")$points) == 12L)
cat("PASS · 72 daily values, crossing timestamps, four pooled values and generated R for all groups\n")

# Exercise the other single-input cards. The sample has no companion
# photopic channel for melanopic DER.
keys <- c("first", "mean", "last", "spell", "half", "centroid", "window", "barroso",
  "disparity", "stability", "variability", "pulse", "episode", "ema")
more <- name_cards(dplyr::bind_rows(lapply(seq_along(keys), function(i)
  card(i + 6L, keys[i], card_type(keys[i])$setting))))
other <- calculate_cards(b, more)
results <- other$results
print(table(results$metric, results$status))
stopifnot(all(results$status == "Complete"), all(results$epoch == step[results$person]),
  all(results$used == results$days * 86400 / results$epoch),
  setequal(c(rows$metric, results$metric), c(setdiff(names(card_types), "mder"), "mean", "last")))

# Test the original times, including the 4 and 8 second offsets. Neither
# rounding a timestamp nor treating the two series as one grid is valid.
for (key in unique(results$group_key[results$daily])) {
  group <- results[results$group_key == key, ]
  data <- raw[raw$Id == group$person[1] & dates == group$date[1], ]
  seconds <- step[[as.character(data$Id[1])]]
  y <- data$MEDI
  time <- as.numeric(data$Datetime)
  hit <- y >= 250
  runs <- rle(hit)
  total <- cumsum(y)
  size <- 10 * 3600 / seconds
  means <- diff(c(0, total), lag = size) / size
  expected <- c(first = min(time[hit]), mean = round(mean(time[hit])), last = max(time[hit]),
    spell = max(runs$lengths[runs$values]) * seconds / 60,
    half = time[which.min(abs(total - sum(y) / 2))], centroid = round(weighted.mean(time, y)),
    window = max(means), barroso = sort(y, decreasing = TRUE)[6 * 3600 / seconds],
    disparity = mean(abs(diff(log1p(y)))))
  matched <- group[match(names(expected), group$metric), ]
  stopifnot(all(abs(matched$value - expected) < 1e-7))
  check_example(other, matched, unname(expected))
  slot <- which.max(means)
  interval <- group$related[[which(group$metric == "window")]]
  stopifnot(as.numeric(interval$onset) == time[slot], as.numeric(interval$offset) == time[slot + size - 1])
  for (i in which(group$metric %in% c("pulse", "episode", "ema"))) {
    trace <- group$related[[i]]
    output <- withCallingHandlers(eval(parse(text = trace_code(group[i, ])), envir = new.env()),
      warning = function(w) stop(conditionMessage(w)))
    stopifnot(identical(as.numeric(trace$time), time), trace$epoch == seconds)
    switch(group$metric[i],
      pulse = stopifnot(isTRUE(all.equal(output, trace$pulse)), output$n == group$value[i]),
      episode = stopifnot(isTRUE(all.equal(dplyr::ungroup(output), trace$intervals)),
        nrow(output) == group$value[i], nrow(output) == sum(runs$values & runs$lengths * seconds >= 120)),
      ema = {
        alpha <- log(2) * seconds / (90 * 60)
        series <- as.numeric(stats::filter(y * alpha, 1 - alpha, method = "recursive"))
        stopifnot(identical(output$EMA, trace$series), max(abs(series - trace$series)) < 1e-7)
      })
  }
}
for (person in names(step)) {
  group <- results[results$person == person & !results$daily, ]
  y <- raw$MEDI[raw$Id == person]
  hourly <- colMeans(matrix(y, nrow = 3600 / step[[person]]))
  typical <- rowMeans(matrix(hourly, nrow = 24))
  variance <- mean((hourly - mean(hourly))^2)
  expected <- c(stability = mean((typical - mean(hourly))^2) / variance,
    variability = mean(diff(hourly)^2) / variance)
  check_example(other, group[match(names(expected), group$metric), ], unname(expected))
}
cat("PASS · all single-channel card types, including offset windows, daily series and rhythm indices\n")

# Regression cases for the future R export. Exercise the current engine
# and regenerate each single-group example from the edited preparation.
# Matching by ID, local date and card also catches stale row selections.
check_variant <- function(data, intervals) {
  record <- new_dataset_record(data, "Sample variation",
    new_source_manifest("test", source_timezone = b$zone),
    factual_metadata = list(variables = list(MEDI = list(unit = "lx"))),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = b$main))
  basis <- metrics_basis(record)
  stopifnot(identical(basis$intervals[names(intervals)], intervals), !nrow(basis$issues))
  saved <- calculate_cards(basis, specs[1:4, ])
  settings <- metrics_settings(saved)
  stopifnot(identical(settings$intervals_seconds, basis$intervals),
    all(vapply(settings$cards, function(s) identical(s$resolved_groups$keys, b$main$keys), logical(1))))
  local_date <- as.Date(data$Datetime, tz = b$zone)
  keys <- unique(data.frame(id = as.character(data$Id), day = local_date))
  out <- saved$results
  stopifnot(nrow(out) == 4L * nrow(keys), all(out$status == "Complete"))
  for (i in seq_len(nrow(keys))) {
    id <- keys$id[i]
    day <- keys$day[i]
    group <- out[out$person == id & out$date == day, ]
    samples <- data[data$Id == id & local_date == day, ]
    stopifnot(identical(group$instance, specs$instance[1:4]), all(group$epoch == intervals[[id]]))
    check_example(saved, group, reference(samples, intervals), data)
  }
  combined <- calculate_cards(basis, pool)
  check_example(combined, combined$results, reference(data, intervals), data)
}
environment_rows <- raw[raw$Id == "Environment", ]
participant_rows <- raw[raw$Id == "Participant", ]
check_variant(rbind(environment_rows, participant_rows), step)
every_other <- function(x) x[seq.int(1L, nrow(x), 2L), ]
extra <- every_other(environment_rows)
extra$Id <- "Extra"
check_variant(dplyr::bind_rows(extra, environment_rows, every_other(participant_rows)),
  c(Extra = 60, Environment = 30, Participant = 20))
cat("PASS · reordered recordings, added group and changed interval, including mixed pools\n")
