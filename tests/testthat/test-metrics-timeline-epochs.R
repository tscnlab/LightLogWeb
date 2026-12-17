test_that("a midnight event retains its real sampling interval on each day", {
  midnight <- as.POSIXct("2025-01-04", tz = "UTC")
  for (seconds in c(1, 10, 60, 300, 900, 3600)) {
    # One uninterrupted episode from 23:00 through the last reading before
    # 01:00. A short test record is enough to check cluster boundaries.
    h <- 3600 / seconds
    index <- seq.int(-h - 1L, h)
    measurements <- data.frame(Id = "A", file = "one", epoch = seconds,
      Datetime = midnight + seconds * index, reading = as.numeric(index >= -h & index < h))
    spec <- card_spec("M1", "episode", "", 1, "shared", "shared", "MEDI", "default",
      min_length = 60, across_days = TRUE)
    episode <- trace_value(measurements, spec)$related
    expect_equal(nrow(episode$intervals), 1L)
    expect_equal(episode$intervals$start, midnight - 3600 - seconds / 2)
    expect_equal(episode$intervals$end, midnight + 3600 - seconds / 2)
    for (where in list(which(index < 0), which(index >= 0))) {
      day <- trace_day(episode, where)
      expect_equal(day$intervals, episode$intervals)
      expect_equal(trace_spans(day)$minutes, 120)
    }

    # A crossing at midnight uses the last observation on the earlier day.
    measurements$reading <- as.numeric(index >= 0)
    spec$metric <- "cross"
    crossings <- trace_value(measurements, spec)$related
    morning <- trace_day(crossings, which(index >= 0))
    expect_equal(morning$crossings$before, midnight - seconds)
    expect_equal(morning$crossings$after, midnight)
    expect_equal(nrow(trace_day(crossings, which(index < 0))$crossings), 0L)
  }
})

test_that("dense tables keep all readings and exact click times on offset grids", {
  origin <- as.POSIXct("2025-01-04 06:00:03", tz = "UTC")
  time <- origin + 10 * 0:359
  samples <- data.frame(time = time, measured = rep(c(-1, 1), 180))
  view <- list(samples = samples, hour = "2025-01-04 06", epoch = 10,
    rows = data.frame(zone = "UTC"))
  expect_equal(length(trace_hour_indices(view)), 360)
  expect_equal(trace_period(view, "hour"), as.numeric(origin) + c(-5, 3595))
  expect_match(trace_readout(samples, as.numeric(time[2]) - 4, epoch = 10,
    input_unit = "°C"), "06:00:13 · measured 1 °C", fixed = TRUE)
  expect_false(trace_can_log(view))
  pages <- seq.int(1L, nrow(samples), by = trace_page_size)
  expect_equal(unlist(lapply(pages, function(i) trace_page_rows(nrow(samples), i))), seq_len(nrow(samples)))
  expect_equal(trace_page_rows(5L, pages[2]), 1:5)
  expect_true(is.null(trace_page_picker(time[1:5], "samples", "Readings")))
  expect_match(as.character(trace_page_picker(time, "samples", "Readings")), "06:40:03")
})

test_that("the readings table follows the plotted range and uses current card numbers", {
  time <- as.POSIXct("2025-01-03", tz = "UTC") + 60 * 0:1439
  rows <- data.frame(instance = "M20", display_id = "M1", metric = "pulse", zone = "UTC", days = 1L)
  rows$related <- list(list(time = time, indices = 661:666))
  view <- list(samples = data.frame(time = time, measured = 42), epoch = 60,
    hour = "2025-01-03 12", rows = rows, input_unit = "lx",
    spans = list(M20 = data.frame(start = time[661], end = time[666])))
  expect_identical(trace_reading_indices(view, "full"), 1:1440)
  expect_identical(trace_reading_indices(view, "hour"), 721:780)
  expect_identical(trace_reading_indices(view, "events"), 651:676)
  tab <- as.character(trace_minute_table(view, zoom = "events"))
  expect_match(tab, "10:50")
  expect_match(tab, "11:15")
  expect_false(grepl("11:16", tab))
  expect_match(tab, ">M1<")
  expect_equal(lengths(regmatches(tab, gregexpr(">Yes<", tab))), 6L)
  view$spans <- list()
  expect_identical(trace_reading_indices(view, "events"), 1:1440)
  view$rows$days <- 2L
  view$samples <- rbind(view$samples, transform(view$samples, time = time + 86400))
  expect_identical(trace_reading_indices(view, "recording"), 1:2880)
  expect_match(as.character(trace_minute_table(view, 1441, "recording")), "04 Jan 00:00")
})

test_that("a missing observation is never accepted as a measured interruption", {
  rows <- data.frame(pass = TRUE, reading = c(42, NA_real_, 42), epoch = 300)
  days <- data.frame(pass = TRUE, measured = 2L)
  for (key in c("pulse", "episode", "ema")) {
    spec <- card_spec("M1", key, "", 10, "shared", "shared", "MEDI", "default",
      min_length = 5, max_break = 5)
    expect_match(trace_problem(rows, days, spec, 2), "missing or masked reading")
  }
})
