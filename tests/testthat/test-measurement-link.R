test_that("a Dashboard preference only updates eligible, unpinned views", {
  units <- c(MEDI = "lx", LIGHT = "lux", temperature = "K", other = "unit not specified")
  choice <- function(key, old = NULL, view = "Metrics", share = TRUE, conflict = FALSE) {
    measurement_resolve(view, units, "MEDI", list(key = key, share = share, conflict = conflict), old)
  }
  expect_identical(choice("LIGHT", share = FALSE)$key, "MEDI")
  expect_identical(choice("LIGHT")$key, "LIGHT")
  pinned <- list(key = "LIGHT", pinned = TRUE, unit = "lx")
  expect_identical(choice("MEDI", pinned)$key, "LIGHT")
  expect_identical(choice("temperature", view = "Visualize")$key, "temperature")
  expect_match(choice("temperature")$note, "switch units")
  expect_match(choice("other")$note, "recorded unit")
  expect_match(choice("LIGHT", conflict = TRUE)$note, "recorded unit")
  expect_match(measurement_resolve("Summary", units[1:2], "MEDI",
    list(key = "temperature", share = TRUE))$note, "confirmed lux")
})

test_that("a revision must retain the exact key and compatible units", {
  resolve <- function(units, old) measurement_resolve("Metrics", units, "MEDI",
    list(key = "MEDI", share = TRUE), old)
  pinned <- list(key = "LIGHT", pinned = TRUE, unit = "lx")
  removed <- resolve(c(MEDI = "lx"), pinned)
  expect_true(removed$confirm)
  expect_match(removed$note, "LIGHT is unavailable")
  expect_true(resolve(c(MEDI = "lx"), removed)$confirm)
  restored <- resolve(c(MEDI = "lx", LIGHT = "lux"), removed)
  expect_identical(restored$key, "LIGHT")
  expect_false(restored$confirm)
  expect_true(restored$pinned)
  expect_true(resolve(c(MEDI = "lx", LIGHT = "K"), restored)$confirm)
})

test_that("the result screen counts each card once, including retries and incomplete ratios", {
  ids <- paste0("M", 1:5)
  run <- list(number = 2L, elapsed = 2, reused = ids[c(2, 4, 5)], variables = c(MEDI = "lux"),
    specs = data.frame(instance = ids, metric = c(rep("minutes", 4), "mder"),
      variable = "MEDI", numerator = "MEDI", denominator = ""),
    results = data.frame(instance = ids[c(1:3, 3:5)],
      status = c("No match", "OK", "OK", "Failed", "Unavailable", "Unavailable"),
      value = c(NA_real_, 1, 1, NA_real_, NA_real_, NA_real_),
      reason = c("", "", "", "Calculation failed", "Missing day", "Missing input")))
  run$outcomes <- metric_outcomes(run)
  expect_identical(run$outcomes$outcome, c("calculated", "reused", "failed", "omitted", "incomplete"))
  expect_equal(run$outcomes$available, c(1, 1, 1, 0, 0))
  expect_match(run$outcomes$reason[5], "denominator")
  expect_match(calculation_status(run), "1 calculated .*1 reused .*1 failed .*1 omitted .*1 incomplete")
})

test_that("a date link requires the saved inputs and a ratio chart opens its numerator", {
  rows <- data.frame(instance = paste0("M", 1:6), group_key = "a", file = "one",
    date = as.Date("2024-01-03"), person = "A", period = "03 Jan", n_people = 1L,
    daily = TRUE, by_person = TRUE, metric = c(rep("mder", 4), "minutes", "minutes"),
    variable = c(rep("MDER", 4), "removed", "LIGHT"),
    numerator = c("", "MEDI", "unknown", "MEDI", "", ""),
    denominator = c("LIGHT", "", "LIGHT", "LIGHT", "", ""))
  vars <- c(MEDI = "Melanopic EDI", LIGHT = "Illuminance")
  expect_identical(metric_day_ok(rows, vars), c(FALSE, FALSE, FALSE, TRUE, FALSE, TRUE))
  run <- list(results = rows, variables = vars)
  hit <- data.frame(group_key = "a")
  view <- list(daily = TRUE, a = list(instance = "M1"), points = hit)
  expect_null(chart_day_links(run, view, hit))
  view$a$instance <- "M4"
  links <- chart_day_links(run, view, hit)
  expect_identical(links$variable, "MEDI")
  expect_identical(links$measurement, "Melanopic EDI")
})
