# Small constructed clocks exercise exact boundaries separately from real trials.
coverage_fixture <- function(offsets, values = rep(1, length(offsets)), files = rep("a", length(offsets)),
                             start = "2026-01-01", zone = "UTC", implicit = FALSE, mapped = NULL) {
  d <- data.frame(Id = "A", Datetime = as.POSIXct(paste(start, "00:00:00"), tz = zone) + offsets,
    MEDI = values, file.name = files, is.implicit = implicit)
  quality <- summarize_raw_import_quality(d, zone)
  list(snapshot = list(display_timezone = zone), data = d, focus_variable = "MEDI",
    coverage = dashboard_daily_coverage(d, quality, zone, "MEDI", mapped = mapped))
}

test_that("a gap as short as a single epoch retains its position and identity", {
  x <- coverage_fixture(c(0, 10, 30, 40, 50, 60), c(5, 0, 0, 4, NA, 3))
  t <- coverage_track(x, "A")
  e <- t$events
  expect_equal(e$from[e$kind == "gap"] - t$start, 20)
  expect_equal(e$to[e$kind == "gap"] - t$start, 30)
  expect_equal(e$count[e$kind == "gap"], 1)
  expect_equal(e$count[e$kind == "missing"], 1)
  expect_true(all(t$readings$observed[2:3]))
  expect_match(as.character(coverage_day_strip(t, 1L)), "cov-gap")
  expect_equal(sum(e$count[e$kind %in% c("gap", "after")]), x$coverage[["Implicit gap epochs"]])
})

test_that("tied rows, implicit rows and jitter have separate evidence", {
  x <- coverage_fixture(c(40, 10, 10, 20, 22, 30, 50, 60, 70, 80),
    c(1, NA, 0, 10, 1, 0, 1, 2, 1, 3), implicit = seq_len(10) == 4L)
  t <- coverage_track(x, "A")
  e <- t$events
  expect_equal(sum(e$kind == "duplicate"), 1)
  expect_equal(sum(e$kind == "generated"), 1)
  expect_equal(sum(e$kind == "jitter"), 2)
  expect_equal(sum(e$kind == "gap"), 0)
  expect_equal(x$coverage[["Explicit missing focus epochs"]], 1)
  expect_equal(x$coverage[["Observed focus epochs"]], 8)
  expect_identical(t$readings$row[1:2], 2:3)
  expect_equal(t$readings$value[2], 0)
})

test_that("clock changes, complete days and a whole empty date keep their own boundaries", {
  for (n in c(23, 24, 25)) {
    day <- switch(as.character(n), "23" = "2026-03-29", "24" = "2026-03-28", "25" = "2026-10-25")
    t <- coverage_track(coverage_fixture(seq(0, 3600*n - 60, 60), start = day, zone = "Europe/Berlin"), "A")
    expect_equal(t$end - t$start, 3600*n)
    expect_equal(nrow(t$events), 0)
    expect_equal(coverage_event(t, 1L, 0L)$count, n*60)
    expect_equal(coverage_day_status(t$days, 100), "Meets")
  }
  x <- coverage_fixture(c(0:4, 2880:2884) * 60, files = rep(c("one", "two"), each = 5))
  t <- coverage_track(x, "A")
  expect_equal(coverage_day_events(t, 2), 1)
  expect_equal(t$events$kind[1], "between")
  expect_equal(coverage_event(t, 2, 0)$count, 0)
  expect_equal(t$days[["Implicit gap epochs"]][2], 1440)
  expect_equal(coverage_event(t, 2, 0)$left, 5)
  expect_equal(coverage_event(t, 2, 0)$right, 6)
})

test_that("unmapped rows cannot turn into a plot of false missingness", {
  unmapped <- coverage_fixture(0:9 * 10, mapped = rep(FALSE, 10))
  mixed <- coverage_fixture(0:9 * 10, mapped = rep(c(TRUE, FALSE), each = 5))
  expect_match(coverage_track(unmapped, "A")$problem, channel_absence, fixed = TRUE)
  expect_identical(coverage_track(mixed, "A")$problem, channel_mixed)
  expect_false(coverage_people(mixed$coverage)$mapped)
})

test_that("the rule shortcut cannot hide a change to data, revision or other settings", {
  r <- m8_record()
  next_rule <- r
  next_rule$analysis_settings$daily_coverage_percent <- 91
  expect_true(coverage_only_change(r, next_rule))
  for (field in c("prepared_payload", "revision", "id")) {
    changed <- next_rule
    changed[[field]] <- NULL
    expect_false(coverage_only_change(r, changed))
  }
  next_rule$analysis_settings$plot_grouping <- new_plot_grouping("pooled")
  expect_false(coverage_only_change(r, next_rule))
})

test_that("the interval axis follows local midnight and round clock boundaries", {
  span <- as.numeric(as.POSIXct(c("2023-08-01 17:54:00", "2023-08-02 17:15:00"), tz = "UTC"))
  p <- coverage_time_axis(span, "UTC", 935)
  expect_equal(p$step, 10800)
  expect_identical(p$labels, c("18:00", "21:00", "00:00", "03:00", "06:00", "09:00", "12:00", "15:00"))
  expect_equal(p$midnight, p$at[3])
  expect_identical(p$below[c(1,3)], c("01 Aug", "02 Aug"))
  expect_false(any(grepl("[+]0000", coverage_stamps(span, "UTC"))))
  expect_gt(coverage_time_axis(span, "UTC", 640)$step, p$step)
  for (zone in c("Asia/Kathmandu", "America/St_Johns", "Australia/Adelaide")) {
    q <- coverage_time_axis(span, zone, 935)
    expect_identical(coverage_clock(q$midnight, zone, "%T"), "00:00:00")
    expect_true(all(coverage_clock(q$at, zone, "%M:%S") == "00:00"))
  }
  long <- coverage_time_axis(span + c(0, 10 * 86400), "UTC", 540)
  expect_length(long$midnight, 11)
  expect_true(all(long$at %in% long$midnight))
  expect_lt(length(long$at), length(long$midnight))
  seconds <- coverage_time_axis(span[1] + c(1, 47), "UTC", 970)
  expect_equal(seconds$step, 5)
  expect_true(all(seconds$at %% 5 == 0))
})

test_that("tick marks follow actual elapsed time at both Berlin clock changes", {
  zone <- "Europe/Berlin"
  local <- function(from, to) as.numeric(as.POSIXct(c(from, to), tz = "UTC"))
  autumn <- local("2023-10-28 23:52:28", "2023-10-29 01:07:38")
  p <- coverage_time_axis(autumn, zone, 935)
  repeated <- p$labels == "02:00"
  expect_equal(diff(p$at[repeated]), 3600)
  expect_identical(p$below[repeated], c("UTC+02:00", "UTC+01:00"))
  expect_length(p$midnight, 0)
  expect_match(coverage_stamps(p$at[1], zone), "UTC[+]02:00")
  expect_false(grepl("UTC", coverage_stamps(autumn[1], zone)))
  spring <- local("2023-03-26 00:30:00", "2023-03-26 01:30:00")
  q <- coverage_time_axis(spring, zone, 870)
  expect_false(any(startsWith(q$labels, "02:")))
  expect_true("03:00" %in% q$labels)
  for (date in c("2023-03-26","2023-10-29")) {
    midnight <- dashboard_day_boundaries(as.Date(date), zone)
    limits <- as.numeric(c(midnight$start, midnight$end))
    expect_equal(coverage_time_axis(limits, zone, 840)$midnight, limits)
  }
})

test_that("a long recording has reversible weeks and a complete last strip", {
  for (n in 1:8) {
    page <- coverage_calendar(n, n)
    expect_identical(page$shown, seq_len(n))
    expect_null(page$earlier)
    expect_null(page$later)
  }
  for (n in c(9L, 10L, 14L, 15L, 30L, 31L, 365L)) {
    first <- unique(c(seq(1L, n - 6L, by = 7L), n - 6L))
    pages <- lapply(first, function(start) coverage_calendar(n, start, start))
    expect_identical(unique(unlist(lapply(pages, `[[`, "shown"))), seq_len(n))
    expect_identical(unlist(lapply(pages, `[[`, "earlier")), utils::head(first, -1))
    expect_identical(unlist(lapply(pages, `[[`, "later")), utils::tail(first, -1))
    expect_true(all(vapply(pages, function(p) length(p$shown) == 7L, logical(1))))
    expect_true(all(vapply(seq_len(n), function(i) i %in% coverage_calendar(n, i)$shown, logical(1))))
    for (i in seq.int(n - 6L, n)) {
      expect_identical(coverage_calendar(n, i, n - 6L)$shown, seq.int(n - 6L, n))
    }
  }
})

test_that("a long calendar cannot relabel a gap or a second issue as an unrelated date", {
  # Two files, ten dates, one long gap with an extra four seconds of jitter.
  x <- coverage_fixture(c(0:4 * 60, 9 * 86400 + 4 + 0:4 * 60),
    files = rep(c("one", "two"), each = 5))
  t <- coverage_track(x, "A")
  x$variable_inventory <- data.frame(Variable = "MEDI", Missing = 0)
  x$snapshot$focus_variables <- "MEDI"
  html <- as.character(coverage_finder_ui(shiny::NS("d"), x,
    list(index = 10L, event = 1L, sort = "risk"), t, 80, "test"))
  menu <- strsplit(strsplit(html, '<select id="d-interval"', fixed = TRUE)[[1]][2],
    "</select>", fixed = TRUE)[[1]][1]
  expect_match(menu, "Whole local day .* 10 Jan 2026")
  expect_match(menu, "Gap between recordings .* 12,955 slots .* 01 Jan 00:05:00 .* 10 Jan 00:00:04")
  expect_match(menu, "Irregular interval .* 01 Jan 00:04:00 .* 10 Jan 00:00:04")
  expect_false(grepl("missing slots", menu, fixed = TRUE))
})
