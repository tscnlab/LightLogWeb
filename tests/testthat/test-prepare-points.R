test_that("instant joins respect both keys, zones, arbitrary order and explicit gaps", {
  # Edge case. Padded and plain IDs, simultaneous points in separate rooms,
  # a zero, an unknown source value and an empty timestamp slot.
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeLines(
    c(
      "subject;place;at;lux",
      "001;West;2026-03-15 10:00:00;30",
      "001;East;2026-03-15 10:00:10;0",
      "1;East;2026-03-15 10:00:00;2,25",
      "001;East;2026-03-15 10:00:00;1,5",
      "1;East;2026-03-15 10:00:10;"
    ),
    file
  )
  zone <- "Europe/Berlin"
  timestamps <- as.POSIXct("2026-03-15 11:00:00", tz = zone) +
    c(0, 0, 0, 10, 10, 10, 0)
  raw <- data.frame(
    Id = c("001", "001", "1", "001", "001", "1", "2"),
    Datetime = timestamps,
    site = c("West", "East", "East", "East", "East", "East", "East"),
    is.implicit = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
  spec <- new_grouping_spec(
    c("category", "participant"),
    zone,
    other = list(category = list(columns = "site", include_unused = FALSE))
  )
  a <- list(
    source = match_read(file, "sample.csv", delimiter = ";", decimal = ","),
    spec = spec,
    zone = zone,
    mapping = c("place", "subject", ""),
    fields = "lux",
    targets = "extra",
    types = "number",
    point = list(
      time = "at",
      zone = "UTC",
      record_zone = zone,
      direction = "exact",
      seconds = 0,
      ties = "block",
      reuse = FALSE,
      device = "clock test",
      units = "lx"
    )
  )
  run <- function()
    match_join(raw, match_arguments(a), spec, c(participant = "Id"))
  first <- run()
  expect_identical(first$data$extra, c(30, 1.5, 2.25, NA, 0, NA, NA))
  expect_identical(first$data[names(raw)], raw)
  expect_equal(first$match$blank, 1)
  expect_equal(first$match$gaps, 1)
  expect_equal(first$match$exact, 5)
  expect_identical(first$match$people$Before, first$match$people$After)
  for (rule in c("previous", "next", "nearest")) {
    a$point$direction <- rule
    expect_identical(run()$data$extra, first$data$extra)
  }
  # Two recording rows share one exact source instant. No lower threshold
  # distinguishes them, including when both are equally far from one point.
  saved <- raw
  raw <- raw[c(1L, 1L), ]
  a$point$direction <- "exact"
  same <- tryCatch(run(), llw_match_empty_error = identity)
  expect_identical(same$diagnostics$point$field, "point_reuse")
  expect_match(same$diagnostics$point$action, "cannot keep a match")
  a$point$direction <- "nearest"
  raw$Datetime <- raw$Datetime + c(-1, 1)
  a$point$seconds <- 1
  equal <- tryCatch(run(), llw_match_empty_error = identity)
  expect_identical(equal$diagnostics$point$field, "point_reuse")
  expect_false(grepl("Maximum difference to", equal$diagnostics$point$action))
  raw$Datetime <- timestamps[1] + c(-0.25, 1)
  unequal <- tryCatch(run(), llw_match_empty_error = identity)
  expect_match(unequal$diagnostics$point$action, "0.25 s for 1 match without reuse", fixed = TRUE)
  a$point$seconds <- 0.25
  expect_identical(run()$data$extra, c(30, NA_real_))
  raw <- saved
  a$point$seconds <- 0
  a$mapping[1] <- ""
  expect_error(run(), "duplicate timestamps")
  a$mapping[2] <- ""
  expect_error(run(), "at least one active")
  a$mapping <- c("place", "subject", "")
  a$point$record_zone <- "UTC"
  expect_error(run(), "local time changed")
  a$point$record_zone <- zone
  a$point$zone <- ""
  expect_error(run(), "time zone")
  a$point$zone <- zone
  a$source$data$at[1] <- "2026-10-25 02:30:00"
  expect_error(run(), "ambiguous")
  a$source$data$at[1] <- "2026-03-29 02:30:00"
  expect_error(run(), "skipped")
  a$source$data$at[1] <- "2026-03-15 10:00:00.5"
  expect_error(run(), "complete date")
  a$source$data$subject[1] <- NA_character_
  expect_error(run(), "Missing source key")
})

test_that("nearest stops on a tie, directional bounds include equality and exclude the other side", {
  # Edge case. Unsorted points and a second key with the same time.
  main <- data.frame(key1 = c("1", "1", "1", "01", "other"))
  keys <- data.frame(key1 = c("1", "01", "1"))
  p <- list(direction = "nearest", seconds = 1, ties = "block")
  get <- function()
    point_candidates(main, keys, c(1, 2, 3, 4, 0), c(4, 4, 0), rep(FALSE, 5), p)
  expect_identical(get()$position, c(3L, NA_integer_, 1L, 2L, NA_integer_))
  expect_false(any(get()$tied))
  p$seconds <- 2
  expect_identical(which(get()$tied), 2L)
  p$ties <- "later"
  expect_identical(get()$position[2], 1L)
  p$ties <- "earlier"
  expect_identical(get()$position[2], 3L)
  p$direction <- "next"
  expect_identical(get()$position, c(NA_integer_, 1L, 1L, 2L, NA_integer_))
  p$direction <- "previous"
  expect_identical(get()$position, c(3L, 3L, NA_integer_, 2L, NA_integer_))
})

test_that("a proven second clock only skips slots outside the matching window", {
  # Six minute ticks on a ten-second recording, with a missing reading,
  # one explicit recording gap and one absent recording timestamp.
  stamp <- as.POSIXct("2025-01-02", tz = "UTC") + seq(6, 356, 10)
  tick <- which(as.numeric(stamp) %% 60 == 56)
  d <- data.frame(Datetime = stamp, paired = NA_real_, is.implicit = FALSE)
  d$paired[tick] <- c(0, 5, NA, 2, 4, 1)
  b <- list(data = d, zone = "UTC", variables = "paired",
    match_clocks = list(paired = list(step=60, phase=0, limit=4, direction="nearest")))
  slots <- data.frame(file = 1L, group = 1L, row = seq_along(stamp), instant = stamp,
    second = as.numeric(stamp) %% 86400, date = as.Date(stamp), epoch = 10, regular = TRUE)
  obs <- function() visualization_observations(b, slots, "paired")
  runs <- function() visualization_profile_runs(obs())
  same <- function(x) diff(x$run) == 0
  expect_identical(same(runs()), c(TRUE, FALSE, TRUE, TRUE))
  expect_equal(sum(obs()$between), 30L)
  expect_identical(runs()$value, c(0, 5, 2, 4, 1))
  expect_equal(visualization_stats(obs())$expected, 36)
  cells <- visualization_bins(obs(), 60)
  expect_equal(cells$eligible, rep(1, 6))
  expect_equal(cells$observed, c(1,1,0,1,1,1))
  expect_equal(cells$expected, rep(6,6))
  expect_true(is.na(cells$level[3]))
  b$data$is.implicit[tick[4] + 1L] <- TRUE
  expect_identical(same(runs()), c(TRUE, FALSE, FALSE, TRUE))
  slots$row[tick[5] + 1L] <- NA_integer_
  expect_identical(same(runs()), c(TRUE, FALSE, FALSE, FALSE))
  series <- visualization_pattern_panels(obs(), FALSE, "test")
  expect_identical(same(visualization_pattern_runs(series)), same(runs()))
  series$comparison_known <- TRUE
  expect_equal(visualization_reference(series,60)$bin, c(0,60,180))
  b$match_clocks$paired$step <- 0
  expect_false(any(obs()$between))
  expect_false(any(runs()$linked))
  b$match_clocks$paired$step <- 60
  slots$regular <- FALSE
  expect_false(any(obs()$between))
  expect_false(any(runs()$linked))
})

test_that("direction and the inclusive tolerance define opportunities on the verified clock", {
  seconds <- c(0, 4, 6, 54, 56, 59)
  d <- data.frame(instant = as.POSIXct("2025-01-01", tz = "UTC") + seconds,
    epoch = 1, regular = TRUE, value = NA_real_, row = seq_along(seconds))
  eligible <- function(direction, limit) {
    clock <- list(step=60, phase=0, limit=limit, direction=direction)
    seconds[!visualization_between(d,clock,rep(FALSE,nrow(d)))]
  }
  expect_equal(eligible("previous",6), c(0,4,6))
  expect_equal(eligible("next",4), c(0,56,59))
  expect_equal(eligible("nearest",4), c(0,4,56,59))
  expect_equal(eligible("exact",0), 0)
  d$epoch <- 7
  expect_equal(eligible("exact",0), seconds)
})

test_that("timing examples separate source ties from repeated use", {
  guide <- function(seconds, ties = "block", reuse = FALSE)
    as.character(match_clock_guide(list(
      direction = "nearest", seconds = seconds, ties = ties, reuse = reuse
    )))
  expect_null(match_clock_guide(NULL))
  expect_null(match_clock_guide(list(direction = "next")))
  expect_match(guide(NA_real_), "Set the maximum difference")
  expect_match(guide(.5), "Both readings are outside")
  expect_match(guide(1), "stops for you")
  expect_match(guide(1, "later"), "Later selects 10:00:07")
  expect_match(guide(1, "earlier"), "Earlier selects 10:00:05")
  expect_match(guide(3.9), "Neither recording row")
  expect_match(guide(4), "Only the row 4 s before")
  expect_match(guide(5.99), "Only the row 4 s before")
  expect_match(guide(6, "earlier"), "Reuse is off")
  expect_match(guide(6, "later", TRUE), "Both rows can use")
})

test_that("live mapping reflects the selected keys and outputs without interpreting markup", {
  a <- list(
    spec = new_grouping_spec("participant", "Europe/Istanbul"),
    mapping = c("subject", ""),
    fields = c("lux", "comment"),
    targets = c("glasses_lx", "<draft>"),
    types = c("number", "text"),
    point = list(
      time = "at", direction = "nearest", seconds = 4,
      ties = "earlier", reuse = FALSE, units = c("lx", "")
    )
  )
  view <- function() as.character(match_plan_ui(a))
  expect_match(view(), "subject")
  expect_false(grepl("Local date", view()))
  expect_match(view(), "glasses_lx")
  expect_match(view(), "&lt;draft&gt;")
  expect_match(view(), "Earlier on ties")
  expect_match(view(), "No reuse")
  a$mapping[2] <- "source_day"
  a$point <- NULL
  a$fields <- a$targets <- character()
  expect_match(view(), "source_day")
  expect_match(view(), "Choose at least one column")
  a$state <- list(kind = "interval", start = "onset", end = "wake", fixed = "sleep")
  a$targets <- "diary_window"
  expect_match(view(), "up to but excluding wake")
  expect_match(view(), "sleep")
  expect_match(view(), "diary_window")
  a$state <- list(kind = "changes", start = "logged_at", end = "", fixed = "")
  a$fields <- "state"
  expect_match(view(), "logged_at to the next change")
  expect_false(grepl("sleep", view()))
})
