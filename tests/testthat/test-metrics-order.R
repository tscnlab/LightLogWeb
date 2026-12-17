test_that("each header orders its own values without reordering ties or exclusions", {
  results <- data.frame(
    person = rep(c("C", "A", "B", "F", "E", "D"), 2),
    instance = rep(c("M3", "M1"), each = 6),
    value = c(NA, 2, 1, 2, Inf, 2.001, 3, 0, 0, 1, 2, 3))
  orders <- jsonlite::fromJSON(metric_orders(results, "person"))$groups
  expect_equal(orders$M3$high, c(6, 2, 4, 3, 1, 5))
  expect_equal(orders$M3$low, c(3, 2, 4, 6, 1, 5))
  expect_equal(orders$M1$high, c(1, 6, 5, 4, 2, 3))
  expect_equal(orders$M1$low, c(2, 3, 4, 5, 1, 6))
  expect_null(metric_orders(results[results$person == "A", ], "person"))
})

test_that("sorting follows the displayed means under both weightings and coverage settings", {
  days <- data.frame(person = c("A", "A", "A", "B"), instance = "M1",
    value = c(0, 0, 90, 100), daily = TRUE, by_person = TRUE,
    partial_input = c(FALSE, FALSE, TRUE, FALSE), recorded = c(1440, 1440, 1200, 1440),
    unit = "min", status = "Complete", diagnostic = "", reason = "", zone = "UTC")
  first <- metric_summary(days)
  fixed <- function(x) metric_summary(transform(days[1, ], value = x))
  orders <- jsonlite::fromJSON(metric_group_orders(list(first, fixed(55), fixed(40))))
  # First group scores 65 per person, 47.5 per day. With complete days
  # those means become 50 per person and 100 / 3 per day.
  expect_equal(orders$groups$M1$high, c(1, 2, 3))
  expect_equal(orders$days$M1$high, c(2, 1, 3))
  expect_equal(orders$complete$M1$low, c(3, 1, 2))
  expect_equal(orders$completeDays$M1$high, c(2, 3, 1))

  days$value[4] <- 20
  s <- metric_summary(days)
  people <- jsonlite::fromJSON(metric_orders(s$people, "person", s$kept))
  expect_equal(people$groups$M1$high, c(1, 2))
  expect_equal(people$complete$M1$high, c(2, 1))
  expect_null(people$days)
})

test_that("clock rows sort by wall time and clock summaries by circular mean", {
  tz <- "Europe/Berlin"
  x <- data.frame(group_key = 1:3, instance = "M1", person = "A", unit = "local time",
    daily = TRUE, by_person = TRUE, partial_input = FALSE, recorded = 1440,
    status = "Complete", diagnostic = "", reason = "", zone = tz,
    value = as.numeric(as.POSIXct(c("2025-03-29 23:50", "2025-03-31 00:20", "2025-04-01 09:00"), tz = tz)))
  raw <- jsonlite::fromJSON(metric_orders(x, "group_key", raw = TRUE))
  expect_equal(raw$groups$M1$low, c(2, 3, 1))
  means <- lapply(list(x[1:2, ], x[3, ]), metric_summary)
  expect_equal(jsonlite::fromJSON(metric_group_orders(means))$groups$M1$low, c(1, 2))
  x$daily <- FALSE
  single <- lapply(1:3, function(i) metric_summary(x[i, ]))
  expect_equal(jsonlite::fromJSON(metric_group_orders(single))$groups$M1$low, c(2, 3, 1))
})
