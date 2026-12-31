pattern_test_basis <- function(time, values, zone = "UTC", people = "P") {
  raw <- data.frame(Id = people, Datetime = lubridate::with_tz(time, zone), MEDI = values)
  visualization_basis(grouping_initialize_record(new_dataset_record(raw, "Pattern test",
    new_source_manifest("test", source_timezone = zone), analysis_settings = list(primary_variable = "MEDI"))))
}

test_that("short flat pairs stay visible and no trace crosses an empty slot", {
  # Named edge case. A zero pair, an isolated peak and a long flat run.
  at <- as.POSIXct("2025-01-07 10:00", tz = "UTC") + 0:80 * 10
  values <- c(0, 0, NA, 12000, NA, rep(5, 76))
  b <- pattern_test_basis(at, values)
  x <- visualization_observations(b, visualization_slots(b), "MEDI")
  x <- x[x$instant %in% at, ]
  expect_equal(sum(is.finite(x$value)), 79L)
  day <- visualization_profile_runs(x)
  expect_equal(day$value[!day$linked], c(0, 0, 12000))
  expect_equal(day$value[day$linked], rep(5, 76))
  timeline <- visualization_pattern_runs(visualization_pattern_panels(x, FALSE, "key"), 86400)
  expect_identical(day$linked, timeline$linked)
  expect_identical(day$instant, timeline$instant)
  expect_equal(length(unique(day$run)), 3L)
})

test_that("a double plot maps both appearances of a minute to its actual date", {
  time <- as.POSIXct("2025-01-07 23:40", tz = "UTC") + 0:302 * 300
  # Row 5 is midnight. The later missing value must break the line.
  values <- rep(3, length(time)); values[8] <- NA
  b <- pattern_test_basis(time, values)
  x <- visualization_observations(b, visualization_slots(b), "MEDI")
  paired <- visualization_pattern_panels(x, TRUE, "id")
  midnight <- paired[paired$instant == time[5],]
  expect_equal(sort(midnight$x), c(0,86400))
  runs <- visualization_pattern_runs(paired)
  first <- runs[runs$panel == "id|2025-01-07",]
  expect_equal(first$run[first$instant == time[4]], first$run[first$instant == time[5]])
  expect_false(first$run[first$instant == time[7]] == first$run[first$instant == time[9]])
  expect_false(any(first$instant == time[8]))
  expect_equal(visualization_pattern_y("Reading", "symlog", TRUE)$breaks(c(0,100000)), c(0,10,1000,100000))
  expect_equal(range(visualization_pattern_window(x, 1, as.Date("2025-01-07"), 2)$date), as.Date(c("2025-01-07","2025-01-08")))
  expect_equal(visualization_pair_labels("id|2025-01-25", TRUE), "Sat 25 + Sun 26 Jan")
  expect_equal(visualization_pair_labels("id|2025-01-31", TRUE), "Fri 31 Jan\n+ Sat 01 Feb")
})

test_that("elapsed timelines and wall clock double plots handle both clock changes", {
  for (start in c("2025-03-29 22:00", "2025-10-25 21:00")) {
    time <- as.POSIXct(start, tz = "UTC") + 0:14 * 1800
    b <- pattern_test_basis(time, seq_along(time), "Europe/Berlin")
    x <- visualization_observations(b, visualization_slots(b), "MEDI")
    elapsed <- visualization_pattern_runs(visualization_pattern_panels(x, FALSE, "key"))
    wall <- visualization_pattern_runs(visualization_pattern_panels(x, TRUE, "key"))
    expect_equal(length(unique(elapsed$run)), 1L)
    expect_gt(length(unique(wall$run)), 1L)
    expect_equal(diff(range(elapsed$x)), 14 * 1800)
    expect_equal(nrow(wall), length(time))
  }
})

test_that("distributions weight observed readings and keep empty selected groups", {
  time <- as.POSIXct("2025-01-07 12:00", tz = "UTC") + c(0,60,120,86400,86460,0,60)
  b <- pattern_test_basis(time,c(0,-2,8,2,NA,NA,NA),people=c(rep("A",5),rep("B",2)))
  x <- visualization_observations(b, visualization_slots(b), "MEDI")
  cells <- visualization_bins(x,300)
  groups <- visualization_distributions(x,cells,43200,300)
  expect_equal(groups$n, c(4,0)); expect_equal(groups$dates[1], 2L)
  expect_equal(unlist(groups[1,c("low","q1","midpoint","q3","high")], use.names=FALSE),
    unname(quantile(c(0,-2,8,2),c(0,.25,.5,.75,1))))
  expect_equal(groups$date[1], as.Date("2025-01-07"))
  expect_true(is.na(groups$file[2]))
  expect_equal(visualization_distributions(x,cells[cells$date == as.Date("2025-01-08"),],43200,300)$n, 1L)
})

test_that("gap diagnostics use the physical timestamps and overlays stop at unknown rows", {
  time <- as.POSIXct("2025-01-07 23:50",tz="UTC") + c(0,300,900,1200,1500)
  b <- pattern_test_basis(time,c(4,0,NA,3,7))
  b$data$STATE <- c("a","a","b",NA,"b")
  x <- visualization_observations(b,visualization_slots(b),"MEDI")
  gap <- visualization_gaps(x,b$data)
  expect_true(gap$regular); expect_equal(max(gap$timing$spacing,na.rm=TRUE),600)
  expect_equal(gap$runs$n,2L); expect_equal(gap$runs$second,0)
  panels <- visualization_pattern_panels(x,FALSE,"stamp")
  layers <- visualization_pattern_overlay(panels,b$data,"STATE")
  expect_equal(layers$right - layers$left,c(600,300,300))
  expect_length(visualization_overlay_choices(b$data)$solar, 0)
  expect_equal(visualization_overlay_choices(b$data)$state, c("STATE", "Id"))
  b$data$Datetime[2] <- b$data$Datetime[2] + 30
  irregular <- visualization_observations(b,visualization_slots(b),"MEDI")
  expect_false(visualization_gaps(irregular,b$data)$regular)
  expect_equal(nrow(visualization_gaps(irregular,b$data)$missing),1L)
  dots <- visualization_pattern_overlay(visualization_pattern_panels(irregular,FALSE,"irregular"),b$data,"STATE")
  expect_equal(dots$right,dots$left)
})

test_that("distribution windows use local clock boundaries and open a contributing cell", {
  time <- as.POSIXct("2025-01-07", tz = "UTC") + c(0, 3600, 6*3600, 6*3600+300, 10*3600, 23*3600)
  b <- pattern_test_basis(time, c(0,1,NA,3,4,5))
  x <- visualization_observations(b, visualization_slots(b), "MEDI")
  cells <- visualization_bins(x, 300)
  expect_equal(visualization_clock_window("day", 43200, 300), c(start = 0, end = 86400))
  expect_equal(visualization_clock_window("custom", 0, 3600, 6*3600+300, 9*3600+300), c(start = 21600, end = 36000))
  expect_equal(visualization_clock_window("custom", 0, 3600, 6*3600+3300, 6*3600+300), c(start = 0, end = 86400))
  expect_equal(visualization_clock_window("cell", 43500, 300), c(start = 43500, end = 43800))
  expect_equal(visualization_distributions(x, cells, 0, 86400)$n, 5)
  morning <- visualization_distributions(x, cells, 21600, 4*3600)
  expect_equal(morning$n, 1)
  expect_equal(morning$second, 21600+300)
  overnight <- visualization_distributions(x, cells, 23*3600, 2*3600)
  expect_equal(overnight$n, 2)
  expect_equal(overnight$second, 23*3600)
  expect_equal(visualization_distributions(x, cells, 0, 0)$n, 0)
})

test_that("night and recorded states have independent bounds in both coordinate systems", {
  time <- as.POSIXct("2025-01-07", tz = "UTC") + 0:287 * 300
  b <- pattern_test_basis(time, rep(5, length(time)))
  b$data$photoperiod.state <- ifelse(time >= time[1]+21630 & time < time[1]+64830, "day", "night")
  b$data$dawn <- time[1]+21630; b$data$dusk <- time[1]+64830
  b$data$STATE <- "A"; b$data$STATE[12] <- NA
  x <- visualization_observations(b, visualization_slots(b), "MEDI")
  panel <- visualization_pattern_panels(x, FALSE, "stamp")
  sets <- visualization_plot_overlays(panel, b, "photoperiod.state", "STATE", FALSE)
  expect_equal(sets$night$right[1] - as.numeric(time[1]), 21630)
  expect_equal(sets$night$left[2] - as.numeric(time[1]), 64830)
  expect_equal(nrow(sets$states), 2)
  p <- visualization_temporal_plot(panel, b, sets, x$date[1], 0, 3600, "linear", "lx", FALSE, FALSE, 800)
  built <- ggplot2::ggplot_build(p)@data
  expect_equal(unique(built[[1]]$ymin), -Inf)
  expect_equal(unique(built[[1]]$ymax), Inf)
  expect_equal(unique(built[[1]]$alpha), .2)
  expect_equal(unique(built[[2]]$ymin), -Inf)
  expect_equal(unique(built[[2]]$ymax), -.1)
  expect_match(visualization_pattern_axis(panel,FALSE,"UTC",800)$name, "Tue")
  panel$x <- panel$second
  clock <- visualization_plot_overlays(panel, b, "photoperiod.state", "STATE", TRUE)
  expect_equal(clock$night$left, c(0,64830))
  expect_equal(clock$night$right, c(21630,86400))
  day <- visualization_profile_plot(x, data.frame(), 0, 300, "tile", "symlog", "lx", "stamp", overlays = clock)
  expect_silent(ggplot2::ggplot_build(day))
  expect_null(visualization_plot_overlays(panel, b, NULL, NULL, TRUE)$night)
  b$data$dawn <- b$data$dusk <- NULL
  fallback <- visualization_plot_overlays(panel, b, "photoperiod.state", NULL, TRUE)
  expect_true(all(fallback$night$level == "Night"))
})
