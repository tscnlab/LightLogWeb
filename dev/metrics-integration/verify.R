# From the project root, Rscript --vanilla dev/metrics-integration/verify.R
source("dev/metrics-integration/app.R")
cat(metrics_integration_id(), R.version.string, iztech_file, iztech_hash, "PID", Sys.getpid(), "\n")
for (pkg in c("LightLogR", "shiny", "bslib", "dplyr", "lubridate", "ggplot2", "mirai"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")

# Load the original independent workbench in a separate environment.
previous <- new.env(parent = asNamespace("LightLogWeb"))
for (f in c("metrics-vision/fixture", "metrics-vision/calculation", "metrics-cards/registry",
            "metrics-cards/events", "metrics-cards/calculation", "metrics-cards/results"))
  sys.source(paste0("dev/", f, ".R"), envir = previous)
inputs <- metrics_integration_records()
base <- metrics_basis(inputs[[1]])
keys <- c(names(card_types), "mean", "last", "window", "minutes")
specs <- name_cards(dplyr::bind_rows(lapply(seq_along(keys), function(i) {
  key <- keys[i]
  card_spec(paste0("M", i), key, "", if (i == length(keys)) 1000 else card_type(key)$setting,
    "shared", "shared", "MEDI", "default", if (key == "mder") "MEDI" else "",
    if (key == "mder") "LIGHT" else "", wrap = i == length(keys)-1L,
    period_type = if (i == length(keys)-1L) "darkest" else "brightest")
})))
old <- previous$calculate_cards(previous$metric_basis(inputs[[1]]), specs)
current <- metrics_worker(metrics_payload(base, specs, specs$instance), NULL)
a <- old$results
b <- current$results
stopifnot(nrow(a) == nrow(b), length(unique(b$metric)) == length(card_types)+2L,
  identical(a$instance,b$instance), identical(a$person,b$person), identical(a$period,b$period),
  identical(a$status,b$status), identical(a$unit,b$unit), identical(a$value,b$value),
  identical(a$recorded,b$recorded), identical(a$used,b$used), identical(a$diagnostic,b$diagnostic),
  !any(b$status == "Failed"))
for (i in which(b$metric == "ema")) stopifnot(identical(a$related[[i]]$series, b$related[[i]]$series))
clocks <- b[b$unit == "local time", ]
for (part in split(clocks, clocks$instance)) {
  actual <- daily_means(part)$overall
  expected <- previous$daily_means(part)$overall
  stopifnot(isTRUE(all.equal(actual$value, expected$value, tolerance=1e-7)),
            isTRUE(all.equal(actual$by_day, expected$by_day, tolerance=1e-7)))
}
cat("PASS ·", length(card_types), "card types,", nrow(b), "rows and all daily smoothed series match Slice 4.\n")
prepared <- dplyr::ungroup(grouping_source(inputs[[1]])$data)
for (id in unique(b$instance[!b$metric %in% trace_metrics])) {
  examples <- b[b$instance == id & is.finite(b$value), ]
  stopifnot(nrow(examples) > 0L)
  block <- card_example(current, examples)
  script <- block$children[[2]]$children[[1]]$children[[1]]
  answer <- eval(parse(text = script), envir = new.env())
  stopifnot(isTRUE(all.equal(as.numeric(answer[[id]]), examples$value[1])))
}
cat("PASS · R examples for each scalar card reproduce its first eligible group.\n")

# The darkest mean and midpoint in Typical metrics share an editable 10 h
# default. Check each local date against an explicit LightLogR window.
dark <- Filter(function(x) identical(x$period, "darkest"), starter_cards("typical", 4L))
windows <- name_cards(dplyr::bind_rows(lapply(dark, function(x) {
  card_spec(x$id, x$type, "", x$setting, "shared", "shared", "MEDI", "default",
            field = x$field, period_type = x$period, light_scale = x$scale, wrap = x$wrap)
})))
values <- calculate_cards(base, windows)$results
dates <- as.Date(prepared$Datetime, tz = "Europe/Istanbul")
days <- split(prepared, list(prepared$Id, dates), drop = TRUE)
stopifnot(length(days) == 60L, nrow(values) == 2L * length(days), all(values$status == "Complete"))
for (day in days) {
  result <- values[values$person == day$Id[1] & values$date == as.Date(day$Datetime[1], tz = "Europe/Istanbul"), ]
  ref <- LightLogR::bright_dark_period(LightLogR::log_zero_inflated(day$MEDI), day$Datetime,
    "darkest", "10 hours", epoch = "60 sec", loop = TRUE)
  stopifnot(isTRUE(all.equal(result$value[result$field == "mean"], LightLogR::exp_zero_inflated(ref$mean))),
            isTRUE(all.equal(result$value[result$field == "midpoint"], as.numeric(ref$midpoint))))
}
cat("PASS · L10 mean and midpoint match LightLogR on all", length(days), "participant-days.\n")

for (key in trace_metrics) {
  row <- b[which(b$metric == key)[1], ]
  value <- eval(parse(text = trace_code(row)), envir = new.env())
  if (key == "ema") stopifnot(identical(value$EMA, row$related[[1]]$series))
}
# The examples use original prepared row indices, including for a filter
# that selects two disjoint runs of a single participant's readings.
for (r in inputs) {
  basis <- metrics_basis(r)
  request <- specs[specs$metric == "minutes", ]
  run <- metrics_worker(metrics_payload(basis, request, request$instance), NULL)
  grouped <- run$results
  prepared <- dplyr::ungroup(grouping_source(r)$data)
  for (i in which(is.finite(grouped$value))) {
    row <- grouped[i, ]
    sample <- new.env()
    eval(parse(text = metric_sample_code(row)), envir = sample)
    x <- sample$x
    stopifnot(all(x$Id == row$person), all(as.Date(x$Datetime, tz = basis$zone) == row$date),
      sum(x$reading >= row$setting) == row$value)
  }
  stopifnot(identical(metrics_settings(run), unserialize(serialize(metrics_settings(run), NULL))))
  if (length(unique(grouped$stratum)) == 2L) {
    stopifnot(sum(grouped$status == "Excluded") == 6L, sum(grouped$status == "Observed only") == 6L)
    for (part in split(grouped, grouped$stratum)) for (complete in c(TRUE,FALSE)) {
      means <- daily_means(part, complete)$overall
      for (id in means$instance) {
        data <- part[part$instance == id & is.finite(part$value) & (!complete | !part$partial_input), ]
        point <- means[means$instance == id, ]
        stopifnot(isTRUE(all.equal(point$value,mean(tapply(data$value,data$person,mean)))),
                  isTRUE(all.equal(point$by_day,mean(data$value))))
      }
    }
  }
  cat("PASS ·", basis$name, basis$zone, nrow(grouped), "rows.\n")
}
continues <- specs[specs$metric %in% trace_metrics, ]
continues$across_days <- continues$metric == "ema"
cts <- calculate_cards(base, name_cards(continues))
selected <- timeline_days(cts$results, cts$coverage, cts$minimum)
stopifnot(length(unique(selected$group_key)) == 60L)
for (part in split(selected, selected$group_key)) {
  view <- timeline_model(part)
  stopifnot(nrow(view$rows) == 4L, nrow(view$samples) == 1440L)
}
idx <- timeline_hours(selected)
stopifnot(nrow(idx) == 1440L, adjacent_hour(idx, 24L, 1L) == 25L, is.na(adjacent_hour(idx, 144L, 1L)))
cat("PASS · shared day and hour selection across continuous and daily calculations.\n")
