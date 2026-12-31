# Named edge cases use small artificial clocks. The real-recording checks
# and complete export round trip live in the private verification scripts.
overview_fixture <- function() {
  time <- as.POSIXct("2023-10-29 00:00:00", tz = "UTC")
  data <- data.frame(
    Datetime = time + c(0, 60, 180, 240, 300, 360, 420, 10, 70, 130, 190),
    MEDI = c(0, NA, 99, 2, 3, 5, NA, NA, 5, 6, 8),
    is.implicit = c(
      FALSE,
      FALSE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE
    )
  )
  b <- list(
    data = data,
    groups = c(1L, rep(2L, 6), rep(3L, 4)),
    rows = list(1:7, 8:11),
    files = c("A", "B"),
    zone = "Europe/Berlin",
    variables = "MEDI",
    constant = FALSE
  )
  list(
    basis = b,
    obs = visualization_observations(b, visualization_slots(b), "MEDI")
  )
}

test_that("a display group selects full recordings and gap runs stay within files", {
  a <- overview_fixture()
  z <- overview_data(a$obs, a$basis, 1, 1)
  expect_identical(z$rows$label, "A")
  expect_equal(z$rows$slots, 8)
  expect_equal(z$rows$missing, 1)
  expect_equal(z$rows$explicit, 2)
  expect_equal(z$rows$absent, 1)
  expect_equal(z$rows$filled, 4)
  expect_equal(z$gaps$slots, c(2L, 1L))
  expect_equal(z$gaps$end[2], z$rows$end)
  expect_equal(
    as.numeric(difftime(z$gaps$end[1], z$gaps$start[1], units = "secs")),
    120
  )
  both <- overview_data(a$obs, a$basis, 1:3, 2)
  expect_equal(both$gaps$file, c(1L, 1L, 2L))
  expect_equal(both$gaps$slots, c(2, 1, 1))
  expect_equal(overview_readout(both, a$basis$zone)$Missing, c(1, 0))
  expect_identical(overview_page(1:30, 15L), 1:15)
  expect_identical(overview_page(1:30, 16L), 16:30)
  expect_identical(overview_page(1:31, 31L), 31L)
  expect_equal(overview_page_label(z), "1 recording")
  expect_equal(overview_page_label(both), "2 recordings")
  expect_equal(
    overview_page_label(list(page = 16:30, total = 31)),
    "16\u201330 of 31"
  )
  expect_match(
    visual_caption(list(
      view = "overview",
      timezone = "UTC",
      overview_axis = "elapsed"
    ))$note,
    "Orange = gap"
  )
})

test_that("irregular records show known gaps without inventing timestamps", {
  a <- overview_fixture()
  a$basis$data$Datetime[2] <- a$basis$data$Datetime[2] + 1
  o <- visualization_observations(a$basis, visualization_slots(a$basis), "MEDI")
  z <- overview_data(o, a$basis, 1, 1)
  expect_false(z$rows$regular)
  expect_equal(z$rows$slots, 7L)
  expect_equal(z$rows$absent, 0)
  expect_equal(z$gaps$end, z$gaps$start)
  expect_equal(z$rows$missing, 1L)
})

test_that("calendar and elapsed clicks select the original local clock through repeated hours", {
  a <- overview_fixture()
  z <- overview_data(a$obs, a$basis, 1:3, 2)
  day <- as.Date("2023-10-29")
  for (axis in c("calendar", "elapsed")) {
    at <- if (axis == "elapsed") 70 else as.numeric(z$rows$start[2]) + 70
    target <- overview_target(z$rows, at, 1, axis, a$basis$zone)
    expect_equal(target$key, visualization_day_key(2L, day))
    expect_equal(target$second, 2 * 3600 + 80)
    expect_null(overview_target(z$rows, at, 3, axis, a$basis$zone))
    p <- overview_plot(z, 2, day, axis, a$basis$zone, "visit", FALSE, 760)
    built <- ggplot2::ggplot_build(p)
    expect_equal(built$layout$layout$panel, "visit")
    expect_true(length(built$data) >= 6L)
  }
  z$rows$end[2] <- z$rows$end[2] + 3600
  later <- overview_target(z$rows, 3670, 1, "elapsed", a$basis$zone)
  expect_equal(later$second, 2 * 3600 + 80)
  expect_equal(later$key, visualization_day_key(2L, day))
  expect_equal(
    overview_target(z$rows, -3, 2, "elapsed", a$basis$zone)$second,
    7200
  )
})

test_that("a single timestamp with no valid measurement still has a visible span", {
  a <- overview_fixture()
  withr::local_pdf(NULL)
  z <- overview_data(a$obs[2, ], a$basis, 2, 1)
  expect_equal(z$rows$missing, 1L)
  expect_equal(z$rows$gaps, 0L)
  expect_equal(z$rows$start, z$rows$end)
  for (axis in c("calendar", "elapsed")) {
    p <- overview_plot(
      z,
      1,
      as.Date("2023-10-29"),
      axis,
      a$basis$zone,
      "one",
      TRUE,
      216
    )
    expect_silent(ggplot2::ggplotGrob(p))
  }
})
