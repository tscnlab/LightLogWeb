# From the project root, Rscript --vanilla dev/metrics-integration/verify-scalars.R
source("dev/summary-vision/runtime.R")
source("dev/metrics-integration/intervals.R")
cat(R.version.string, "· simulated data from dev/metrics-integration/intervals.R\n")
for (pkg in c("LightLogR", "lubridate", "dplyr"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")

scalar_cards <- function(keys, variable = "MEDI", threshold = 250) {
  name_cards(dplyr::bind_rows(lapply(seq_along(keys), function(i) {
    key <- keys[i]
    entry <- card_type(key)
    setting <- if (entry$parameter == "threshold") threshold else entry$setting
    card_spec(paste0("M", i), key, "", setting, "shared", "shared", variable, "default",
      if (key == "mder") "MEDI" else "", if (key == "mder") "LIGHT" else "")
  })))
}

# Verify the actual code shown to the user on the original prepared readings.
check_examples <- function(run, prepared) {
  for (id in unique(run$results$instance)) {
    rows <- run$results[run$results$instance == id & is.finite(run$results$value), ]
    stopifnot(nrow(rows) > 0L)
    block <- card_example(run, rows)
    script <- block$children[[2]]$children[[1]]$children[[1]]
    answer <- eval(parse(text = script), envir = new.env())
    stopifnot(abs(as.numeric(answer[[id]]) - rows$value[1]) < 1e-8)
  }
}

# A second check works directly from the readings, independent of the
# LightLogR calls in the application and generated examples.
check_day <- function(x, rows, seconds) {
  light <- x$MEDI
  above <- light >= 250
  times <- as.numeric(x$Datetime)
  runs <- rle(above)
  cumulative <- cumsum(light)
  decreasing <- sort(light, decreasing = TRUE)
  width <- 10 * 3600 / seconds
  windows <- diff(c(0, cumulative), lag = width) / width
  expected <- c(minutes = sum(above) * seconds / 60,
    level = decreasing[13 * 3600 / seconds],
    first = min(times[above]), mean = round(mean(times[above])), last = max(times[above]),
    spell = max(runs$lengths[runs$values]) * seconds / 60,
    half = times[which.min(abs(cumulative - tail(cumulative, 1) / 2))],
    centroid = round(weighted.mean(times, light)), window = max(windows),
    barroso = decreasing[6 * 3600 / seconds], disparity = mean(abs(diff(log1p(light)))),
    dose = sum(light) * seconds / 3600, recorded = 1440,
    mder = median(light / x$LIGHT))
  actual <- rows$value[match(names(expected), rows$metric)]
  stopifnot(all(abs(actual - expected) < 1e-8))
}

check_rhythm <- function(signal, rows, seconds) {
  hourly <- colMeans(matrix(signal, nrow = 3600 / seconds))
  daily <- rowMeans(matrix(hourly, nrow = 24))
  variance <- mean((hourly - mean(hourly))^2)
  expected <- c(stability = mean((daily - mean(hourly))^2) / variance,
    variability = mean(diff(hourly)^2) / variance)
  stopifnot(all(abs(rows$value[match(names(expected), rows$metric)] - expected) < 1e-8))
}

for (seconds in c(3600, 900, 300, 60, 10, 1)) {
  record <- metrics_interval_record(seconds)
  prepared <- dplyr::ungroup(grouping_source(record)$data)
  basis <- metrics_basis(record)
  keys <- c("minutes", "level", "first", "mean", "last", "spell", "half", "centroid",
    "window", "barroso", "stability", "variability", "dose", "disparity", "recorded", "mder")
  run <- calculate_cards(basis, scalar_cards(keys))
  rows <- run$results
  if (any(rows$status != "Complete"))
    print(rows[rows$status != "Complete", c("metric", "status", "reason", "diagnostic")])
  stopifnot(nrow(rows) == 30L, all(rows$status == "Complete"), all(is.finite(rows$value)),
    length(run$pairs) == 1L, all(run$pairs[[1]]$epoch == seconds),
    all(rows$epoch == seconds), all(rows$recorded == 1440 * rows$days),
    all(rows$used == 86400 / seconds * rows$days))
  check_examples(run, prepared)
  check_rhythm(prepared$MEDI, rows, seconds)
  for (day in unique(as.character(rows$date[rows$daily]))) {
    x <- prepared[as.Date(prepared$Datetime, tz = "UTC") == day, ]
    check_day(x, rows[rows$daily & rows$date == day, ], seconds)
  }

  # Changing the channel also changes the unit, including for negative
  # readings and thresholds. Duration always reports elapsed minutes.
  settings <- scalar_cards(c("minutes", "level", "spell", "stability", "variability"), "TEMP", -1)
  settings$setting[settings$metric == "level"] <- 21
  signed <- calculate_cards(basis, name_cards(settings))
  check_examples(signed, prepared)
  s <- signed$results
  check_rhythm(prepared$TEMP, s, seconds)
  stopifnot(all(s$input_unit == "°C"), all(s$unit[s$metric == "level"] == "°C"),
    all(s$status == "Complete"), all(s$value[s$metric == "level"] < 0),
    abs(sum(s$value[s$metric == "minutes"]) - sum(prepared$TEMP >= -1) * seconds / 60) < 1e-8)
  irradiance <- calculate_cards(basis, scalar_cards(c("minutes", "level", "dose"), "IRRAD", 0.1))
  check_examples(irradiance, prepared)
  ir <- irradiance$results
  stopifnot(all(ir$input_unit == "W/m²"), all(ir$status == "Complete"),
    all(ir$unit[ir$metric == "dose"] == "W·h/m²"),
    abs(sum(ir$value[ir$metric == "dose"]) - sum(prepared$IRRAD) * seconds / 3600) < 1e-8)

  if (seconds == 3600) {
    odd <- scalar_cards(c("window", "centroid"))
    odd$setting <- c(5, 15)
    invalid <- calculate_cards(basis, odd)$results
    stopifnot(all(invalid$status == "Unavailable"), all(is.na(invalid$value)),
      all(grepl("even number|whole sampling", invalid$reason)))
  }
  if (seconds < 60) {
    # One isolated sample qualifies. The result is a fraction of a minute.
    peak <- calculate_cards(basis, scalar_cards(c("minutes", "spell"), threshold = 1502))
    check_examples(peak, prepared)
    values <- peak$results$value[peak$results$date == min(peak$results$date)]
    stopifnot(all(abs(values * 60 - seconds) < 1e-8))
  }
  cat("PASS ·", seconds, "s · scalar metrics, signed values, irradiance and R examples\n")
}

# Keep C's explicit gap. B has an implicit gap that blocks calculation until
# the user elects to exclude it. Generated examples must still reproduce C.
record <- metrics_interval_record(300, gaps = TRUE)
basis <- metrics_basis(record)
cards <- scalar_cards(c("recorded", "spell", "half"))
stopifnot(inherits(try(calculate_cards(basis, cards), silent = TRUE), "try-error"))
run <- calculate_cards(metrics_exclude_irregular(basis), cards)
rows <- run$results
stopifnot(setequal(rows$person, c("A", "C")))
run$results <- rows[rows$person == "C", ]
gap <- run$results[run$results$date == min(run$results$date), ]
stopifnot(all(gap$recorded == 1435), gap$value[gap$metric == "recorded"] == 1435,
  all(is.na(gap$value[gap$metric != "recorded"])))
check_examples(run, dplyr::ungroup(grouping_source(record)$data))
cat("PASS · irregular recording excluded, explicit gap retained and examples reproducible\n")
