test_that("dense coverage preserves all slot classes across widths, partial days and DST", {
  # Named edge case. Alternating classes, including negative values, through
  # both clock changes. The first and last day have only partial coverage.
  zone <- "Europe/Berlin"
  for (date in c("2026-03-29", "2026-10-25")) {
    day <- as.Date(date)
    start <- as.POSIXct(paste(day - 1, "23:55:06"), tz = zone)
    end <- as.POSIXct(paste(day + 1, "00:04:56"), tz = zone)
    at <- seq(start, end, by = 10)
    x <- data.frame(
      file = 1L,
      instant = at,
      date = as.Date(at, tz = zone),
      regular = TRUE,
      epoch = 10,
      value = rep_len(c(NA_real_, 0, -1, 1, NA, NA), length(at))
    )
    cov <- visualization_coverage(x, 1L, zone)
    bars <- cov$strips
    expect_equal(sum(bars$slots), nrow(x))
    expect_equal(unique(bars$total[bars$date == day]), 90)
    expect_equal(
      sum(bars$date == day),
      if (date == "2026-03-29") 23 * 4 * 4 else 25 * 4 * 4
    )
    expect_equal(
      unique(bars$slots[bars$date == day & bars$state == "Measured zero"]),
      15
    )
    expect_equal(min(bars$left[bars$day == 1]), cov$days$inside_start[1])
    expect_equal(max(bars$right[bars$day == 3]), cov$days$inside_end[3])
    expect_equal(bars$high - bars$low, bars$slots / bars$total)
    geometry <- function(size) {
      layers <- ggplot2::ggplot_build(visualization_coverage_plot(
        cov,
        day,
        "strip",
        size
      ))$data
      layers[[2]][c("xmin", "xmax", "ymin", "ymax", "fill")]
    }
    expect_identical(geometry(214), geometry(1440))
    x$regular <- FALSE
    expect_null(visualization_coverage(x, 1L, zone)$strips)
    slow <- x[seq(1, nrow(x), 90), ]
    slow$regular <- TRUE
    slow$epoch <- 900
    expect_null(visualization_coverage(slow, 1L, zone)$strips)
  }
})
