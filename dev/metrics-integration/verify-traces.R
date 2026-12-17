# From the project root, Rscript --vanilla dev/metrics-integration/verify-traces.R
source("dev/summary-vision/runtime.R")
source("dev/metrics-integration/intervals.R")
cat(R.version.string, "· simulated data from dev/metrics-integration/intervals.R\n")
for (pkg in c("LightLogR", "lubridate", "dplyr", "shiny"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")

# Reproduce each displayed example on the original prepared measurements.
check_trace_examples <- function(rows, prepared) {
  for (i in seq_len(nrow(rows))) {
    row <- rows[i, ]
    trace <- row$related[[1]]
    answer <- eval(parse(text = trace_code(row)), envir = new.env())
    switch(row$metric,
      pulse = stopifnot(isTRUE(all.equal(answer, trace$pulse))),
      episode = stopifnot(isTRUE(all.equal(dplyr::ungroup(answer), trace$intervals))),
      cross = stopifnot(answer$count == row$value, identical(answer$readings, trace$crossings)),
      ema = stopifnot(identical(answer$EMA, trace$series), identical(answer$Datetime, trace$time)))
  }
}

check_timeline <- function(seconds) {
  record <- metrics_interval_record(seconds)
  basis <- metrics_basis(record)
  prepared <- dplyr::ungroup(grouping_source(record)$data)
  card <- function(id, key, value, across = FALSE, variable = "IRRAD") {
    card_spec(id, key, "", value, "shared", "shared", variable, "default",
      min_length = max(2, seconds / 60), max_break = 0, across_days = across)
  }
  specs <- name_cards(rbind(
    card("M1", "pulse", .5), card("M2", "episode", .5),
    card("M3", "ema", 90, TRUE), card("M4", "cross", .5)))
  run <- calculate_cards(basis, specs)
  rows <- run$results
  stopifnot(nrow(rows) == 7L, all(rows$status == "Complete"), all(rows$input_unit == "W/m²"),
    all(rows$epoch == seconds), all(rows$recorded == 1440 * rows$days),
    all(rows$used == 86400 / seconds * rows$days))
  check_trace_examples(rows, prepared)

  # Compare an across-day EMA to daily pulse, episode and crossing cards.
  dates <- timeline_days(rows, run$coverage, run$minimum)
  hours <- timeline_hours(dates)
  stopifnot(nrow(hours) == 48L, all(dates$recorded == 1440),
    adjacent_hour(hours, 24L, 1L) == 25L, adjacent_hour(hours, 25L, -1L) == 24L,
    is.na(adjacent_hour(hours, 1L, -1L)), is.na(adjacent_hour(hours, 48L, 1L)))
  day <- dates[dates$date == as.Date("2025-01-04"), ]
  view <- timeline_model(day[day$metric != "cross", ])
  view$hour <- hours$stamp[26]
  n <- 86400 / seconds
  series <- rows$related[[which(rows$metric == "ema")]]$series
  stopifnot(nrow(view$samples) == n, identical(view$samples$M3, tail(series, n)),
    view$epoch == seconds, length(trace_hour_indices(view)) == 3600 / seconds,
    diff(trace_period(view, "hour")) == 3600, diff(trace_period(view, "full")) == 86400,
    grepl("W/m²", as.character(trace_minute_table(view)), fixed = TRUE),
    grepl("W/m²", as.character(trace_legend(view, FALSE)), fixed = TRUE))

  # With zero breaks, the source readings give an independent duration
  # check. Both daytime blocks in this fixture exceed the minimum length.
  hit <- tail(prepared$IRRAD, n) >= .5
  runs <- rle(hit)
  stopifnot(sum(runs$values) == day$value[day$metric == "episode"],
    sum(runs$values) == day$value[day$metric == "pulse"],
    identical(which(hit), day$related[[which(day$metric == "pulse")]]$indices),
    abs(sum(view$spans$M1$minutes) * 60 - sum(hit) * seconds) < 1e-8,
    abs(sum(view$spans$M2$minutes) * 60 - sum(hit) * seconds) < 1e-8)
  if (seconds == 1) stopifnot(grepl("\\.5<", as.character(trace_event_table(view, 2))))
  full <- as.character(trace_head(view, view$rows$instance, identity))
  stopifnot(grepl(trace_duration(sum(hit) * seconds), full, fixed = TRUE))
  if (seconds < 60) {
    stopifnot(length(trace_page_rows(n, 1L)) == trace_page_size,
      grepl(if (seconds == 1) "01:02:00" else "01:20:00",
        as.character(trace_minute_table(view, "121")), fixed = TRUE))
  }
  # Rendering includes a single point for an hourly sample. Escalate
  # plotting warnings so a malformed axis or domain cannot be missed.
  old <- options(warn = 2)
  on.exit(options(old), add = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (mode in c("full", "events", "hour")) timeline_plot(view, mode, TRUE, FALSE, 600)

  # A signed channel can cross a negative threshold. The timeline must
  # render negative values even if the previous measurement used a log axis.
  signed <- name_cards(card("M5", "cross", -1, variable = "TEMP"))
  temp <- calculate_cards(basis, signed)$results
  stopifnot(all(temp$status == "Complete"), all(temp$value == 1), all(temp$input_unit == "°C"))
  check_trace_examples(temp, prepared)
  view <- timeline_model(temp[1, ])
  view$hour <- hours$stamp[1]
  after <- as.numeric(view$spans$M5$start)
  stopifnot(!trace_can_log(view), after == as.numeric(prepared$Datetime[1]) + 7 * 3600,
    grepl("M5 Up", trace_readout(view$samples, after, view$spans, seconds, "°C"), fixed = TRUE),
    grepl("°C", as.character(trace_event_table(view, 1)), fixed = TRUE))
  timeline_plot(view, "full", TRUE, TRUE, 500)
  timeline_plot(view, "hour", TRUE, FALSE, 500)

  if (seconds > 60) {
    # Editing one length, one break and the half-life to values that the
    # recording cannot resolve must produce a specific, visible reason.
    specs$min_length[1] <- 2
    specs$max_break[2] <- 1
    specs$setting[3] <- 1
    unavailable <- calculate_cards(basis, name_cards(specs[1:3, ]))$results
    stopifnot(all(unavailable$status == "Insufficient"),
      all(grepl("multiples|half-life", unavailable$reason)), all(!lengths(unavailable$related)))
  }
  cat(metric_interval_label(seconds), "· timeline and examples verified\n")
}

for (seconds in c(3600, 900, 300, 60, 10, 1)) check_timeline(seconds)

# Stress the real Shiny module with a signed, rapidly alternating channel.
# Pick different pages for the event list and the hourly readings, then
# step across midnight in both directions without changing the participant.
basis <- metrics_basis(metrics_interval_record(10))
basis$source$data$TEMP <- rep(c(-3, 2), length.out = nrow(basis$source$data))
request <- name_cards(card_spec("M1", "cross", "", -1, "shared", "shared", "TEMP", "default"))
saved_run <- calculate_cards(basis, request)
shiny::testServer(timeline_server, args = list(run = shiny::reactive(saved_run),
    filter = shiny::reactive("A"), focus = shiny::reactive("M1"), linked = shiny::reactive("M1"),
    dark = shiny::reactive(FALSE), mode = shiny::reactive("timeline"),
    card_ns = identity, can_visit = shiny::reactive(FALSE)), {
  session$setInputs(range = "hour", hour = "23:00", log = TRUE)
  stopifnot(output$can_log == "no", hour() == "2025-01-03 23",
    grepl("event_page_1", output$intervals$html), grepl("sample_page", output$sample_pages$html))
  session$setInputs(event_page_1 = "121", sample_page = "241")
  stopifnot(grepl("2025-01-03T00:20:10", output$event_table_1$html),
    grepl("23:40:00", output$minutes$html), !grepl("23:39:50", output$minutes$html))
  session$setInputs(next_hour = 1L)
  stopifnot(hour() == "2025-01-04 00", grepl("2025-01-04", output$minutes$html))
  session$setInputs(previous_hour = 1L)
  stopifnot(hour() == "2025-01-03 23")
})
cat("Dense event pages, signed data and midnight navigation verified\n")
