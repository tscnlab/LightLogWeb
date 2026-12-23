test_that("the session indicator follows the applied daily minimum", {
  r <- m8_record()
  r$analysis_settings$daily_coverage_percent <- 80
  d <- data.frame(
    "Focus variable" = "MEDI",
    "Focus coverage (%)" = c(100, 80),
    "Implicit gap epochs" = c(0L, 1L),
    "Explicit missing focus epochs" = c(0L, 23L),
    "Irregular timestamps" = c(0L, 1L),
    check.names = FALSE
  )
  read_status <- function() session_coverage(r, "MEDI", d)
  expect_false(read_status()$review)
  expect_match(read_status()$label, "2/2 days")
  expect_match(read_status()$detail, "Missing values .*23")
  expect_match(read_status()$detail, "Irregular intervals .*1")
  r$analysis_settings$daily_coverage_percent <- 81
  expect_true(read_status()$review)
  expect_match(read_status()$label, "1/2 days")
  d[["Focus coverage (%)"]] <- c(100, NA)
  expect_true(read_status()$review)
  d[["Focus coverage (%)"]] <- 100
  expect_false(read_status()$review)
  r$analysis_settings$daily_coverage_percent <- 0
  d[["Focus coverage (%)"]] <- c(0, 100)
  expect_true(read_status()$review)
  expect_true(session_coverage(r, "MEDI", d[0, ])$review)
  expect_true(session_coverage(r, "LIGHT", d)$review)
})
