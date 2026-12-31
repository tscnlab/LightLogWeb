# Small constructed cases cover the boundaries that the trial data cannot.
typical_example <- function(by = "group", weight = "person") {
  list(by = by, person = "A", group = "G", weight = weight,
    half = TRUE, wide = TRUE, coverage = "full")
}

test_that("a local missing hour stays empty and two occurrences count as one date", {
  zone <- "Europe/Berlin"
  start <- as.Date(c("2025-03-30", "2025-10-26"))
  for (i in seq_along(start)) {
    edge <- as.POSIXct(paste(start[i] + 0:1, "00:00:00"), tz = zone)
    at <- seq(edge[1] + 6, edge[2] - 1, by = "hour")
    local <- visualization_local_clock(at, zone)
    obs <- data.frame(instant = at, file = 1L, date = local$date, group = 1L,
      second = local$second, regular = TRUE, epoch = 3600, value = seq_along(at))
    dates <- typical_dates(obs, zone)
    expect_equal(dates$expected, c(23, 25)[i])
    expect_equal(dates$observed, dates$expected)
    ints <- typical_intervals(obs, dates, list(files = "F", people = "A", group_names = "G"),
      data.frame(group = 1L, date = start[i]), 3600, "G")
    z <- typical_profile(typical_daily(ints, "full"), typical_example(), 3600)$curve
    expect_equal(z$days[3], i - 1L)
    expect_equal(z$median[3], c(NA_real_, 3.5)[i])
    expect_equal(z$n[-3], rep(1L, 23))
  }
})

test_that("per-recording eligibility includes exactly 80% and never borrows a cadence", {
  day <- as.Date("2025-04-04")
  z <- list(
    dates = data.frame(file = 1:4, person = c("A", "A", "B", "C"), date = day,
      observed = c(1152, 6912, 1151, 4), expected = c(1440, 8640, 1440, NA_real_)),
    medians = data.frame(file = 1:4, date = day, bin = 0, value = c(0, 6, 9, 15))
  )
  strict <- typical_daily(z, "full")
  expect_equal(strict$dates$used, c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(strict$values$value, 3)
  expect_equal(typical_profile(strict, typical_example(), 3600)$curve$n[1], 1)
  all <- typical_daily(z, "available")
  expect_equal(all$values$value, c(3, 9, 15))
  expect_equal(typical_profile(all, typical_example(), 3600)$curve$days[1], 3)
})

test_that("duplicating one person's dates changes only the participant-day weighting", {
  x <- data.frame(person = c("A", "A", "B"), date = as.Date("2025-04-04") + c(0, 1, 0),
    bin = 0, value = c(0, 20, 100))
  result <- function(val, w) typical_profile(list(values = val), typical_example(weight = w), 3600)$curve[1, ]
  expect_equal(result(x, "person")$median, 55)
  expect_equal(result(x, "days")$median, 20)
  twice <- rbind(x, transform(x[1:2, ], date = date + 2))
  for (v in list(x, twice)) {
    days <- result(v, "days")
    people <- result(v, "person")
    cols <- c("outer_low", "inner_low", "median", "inner_high", "outer_high")
    probs <- c(.025, .25, .5, .75, .975)
    expect_equal(as.numeric(people[cols]), c(NA_real_, NA, 55, NA, NA))
    expect_equal(as.numeric(days[cols]), unname(quantile(v$value, probs)))
    expect_equal(people$n, 2)
    expect_equal(people$days, nrow(v))
    expect_equal(days$n, nrow(v))
  }
  expect_false(identical(result(x, "days")$inner_high, result(twice, "days")$inner_high))
})

test_that("zero, an isolated point and two disjoint runs survive independent band choices", {
  x <- data.frame(person = rep(c("A", "B", "C"), each = 5), date = as.Date("2025-04-04"),
    bin = 3600 * c(0, 2, 3, 5, 6), value = c(0, 1, 1, 3, 4))
  s <- typical_example()
  v <- typical_profile(list(values = x), s, 3600)
  expect_equal(v$curve$median[1:4], c(0, NA, 1, 1))
  for (a in c(TRUE, FALSE)) for (b in c(TRUE, FALSE)) {
    s$half <- a
    s$wide <- b
    p <- typical_plot(v, s, 3600, 0, "Light", "linear", FALSE, 650)
    layers <- function(geom) which(vapply(p$layers, function(x) inherits(x$geom, geom), logical(1)))
    expect_length(layers("GeomRibbon"), a + b)
    expect_length(layers("GeomLinerange"), a + b)
    d <- ggplot2::ggplot_build(p)$data
    expect_equal(length(unique(d[[layers("GeomLine")]]$group)), 2)
    expect_equal(d[[layers("GeomPoint")[1]]]$y, x$value[1:5])
  }
})

test_that("the strip matches contributing days under both weights and light scales", {
  # Two people, three participant-days, one measured zero and a gap.
  values <- data.frame(person = c("A", "A", "B", "B"),
    date = as.Date("2025-03-01") + c(0, 1, 0, 0),
    bin = c(0, 0, 0, 7200), value = c(0, 10, 200, 0))
  for (by in c("group", "participant")) for (weight in c("days", "person")) {
    s <- typical_example(by = by, weight = weight)
    s$person <- "B"
    x <- typical_profile(list(values = values), s, 3600)
    expected <- c(if (by == "group") 3L else 1L, 0L, 1L, rep(0L, 21))
    for (scale in c("linear", "symlog")) {
      plot <- typical_plot(x, s, 3600, 0, "Light", scale, FALSE, 650, c(0, 1000))
      b <- ggplot2::ggplot_build(plot)
      layer <- function(name) b$data[[which(vapply(plot$layers,
        function(x) inherits(x$geom, name), logical(1)))[1]]]
      strip <- b$data[[which(vapply(b$data, function(d) "fill" %in% names(d) &&
        "xmin" %in% names(d) && all(as.integer(d$PANEL) == 2L), logical(1)))]]
      expect_equal(strip$xmin, c(0, 3600, 7200, 10800))
      expect_equal(strip$xmax, c(3600, 7200, 10800, 86400))
      key <- b$plot$scales$get_scales("fill")
      expect_equal(rep(strip$fill, (strip$xmax - strip$xmin) / 3600), key$map(expected))
      expect_equal(tolower(key$map(0)), "#e1e6e9")
      expect_false(identical(key$map(1), key$map(0)))
      expect_equal(key$get_breaks(), c(0, max(expected)), ignore_attr = TRUE)
      expect_equal(layer("GeomLabel")$label, expected[1])
      expect_equal(b$layout$panel_params[[1]]$x.range, b$layout$panel_params[[2]]$x.range)
      expect_equal(b$layout$panel_params[[2]]$y.range, c(0, 1))
      expect_equal(visualization_transform(scale)$inverse(layer("GeomPoint")$y),
        x$curve$median[c(1, 3)])
      expect_equal(x$curve$days, expected)
    }
  }
})

test_that("two contributors between supported points split both bands but not the line", {
  # Three people except at 02:00, when two contribute.
  days <- data.frame(person = rep(c("A", "B", "C"), c(5, 5, 4)), date = as.Date("2025-01-01"),
    bin = c(0:4, 0:4, 0, 1, 3, 4) * 3600, value = c(1:5, 3, 4, 3, 5, 6, 5:8))
  s <- c(typical_example(), list(line = "max", bands = "sd", inner = .5, outer = 1.5))
  p <- typical_profile(list(values = days), s, 3600)
  expect_equal(p$curve$estimate[1:5], c(5, 6, 3, 7, 8))
  expect_equal(p$curve$inner_low[1], 2)
  expect_true(is.na(p$curve$outer_high[3]))
  expect_true(is.na(p$curve$estimate[6]))
  check_gap <- function(p, s) {
    expect_equal(p$curve$n[1:5], c(3, 3, 2, 3, 3))
    expect_true(all(is.na(p$curve[3, c("inner_low", "inner_high", "outer_low", "outer_high")])))
    expect_true(all(is.na(typical_readout(p, 7200, 3600, s)[5:8])))
    plot <- typical_plot(p, s, 3600, 7200, "Level", "symlog", FALSE, 650)
    b <- ggplot2::ggplot_build(plot)
    layers <- function(geom) which(vapply(plot$layers, function(x) inherits(x$geom, geom), logical(1)))
    expect_length(layers("GeomRibbon"), 2)
    for (i in layers("GeomRibbon")) {
      expect_length(unique(b$data[[i]]$group), 2)
      expect_false(9000 %in% b$data[[i]]$x)
    }
    expect_length(unique(b$data[[layers("GeomLine")]]$group), 1)
    expect_true(9000 %in% b$data[[layers("GeomLine")]]$x)
    expect_equal(b$data[[layers("GeomLabel")]]$label, 2)
  }
  check_gap(p, s)
  expect_equal(typical_readout(p, 0, 3600, s)$Max, 5)
  s$bands <- "percent"
  s$inner <- 80
  s$outer <- 100
  p <- typical_profile(list(values = days), s, 3600)
  check_gap(p, s)
  expect_equal(p$curve$outer_low[1], 1)
  expect_equal(p$curve$outer_high[1], 5)
  expect_equal(p$curve$inner_high[1], 4.6)
  expect_equal(typical_readout(p, 0, 3600, s)$P10, 1.4)
  for (size in c(-1, NA_real_, Inf, 0, 101))
    expect_type(typical_band_issue(list(inner = size, outer = 95)), "character")
})

test_that("different date windows are intersected per display group without duplication", {
  a <- as.Date("2025-06-11") + 0:1
  obs <- expand.grid(group = 1:2, date = a, file = 1:2)
  cells <- data.frame(group = c(1, 2, 1), date = a[c(1, 2, 1)])
  window <- typical_window(obs, cells)
  expect_equal(nrow(window), 4L)
  expect_true(all(window$date == a[window$group]))
})

test_that("a wider first band keeps its values and changes its shade", {
  d <- data.frame(person=rep(c("A","B","C"), 2), date=as.Date("2025-01-08"),
    bin=rep(c(0,3600),each=3), value=c(10,20,30,20,40,60))
  for (style in c("percent","sd")) {
    w <- if (style=="sd") c(2,1) else c(60,30)
    s <- c(typical_example(), list(bands=style, inner=w[1], outer=w[2]))
    values <- typical_profile(list(values=d),s,3600)
    expect_equal(typical_inks(s),c("outer","inner"))
    for (i in 1:2) {
      s$half <- i==1
      s$wide <- i==2
      plot <- typical_plot(values,s,3600,0,"Light","linear",FALSE,800)
      ribbons <- Filter(function(layer) inherits(layer$geom,"GeomRibbon"), plot$layers)
      expect_length(ribbons,1)
      expect_equal(ribbons[[1]]$aes_params$alpha, c(.16,.44)[i])
      expected <- 20 + c(-1,1)*if (style=="sd") w[i]*10 else w[i]/10
      row <- typical_readout(values,0,3600,s)
      expect_equal(unname(unlist(row[5:6])),expected)
      data <- ggplot2::ggplot_build(plot)$data
      shown <- Filter(function(layer) "alpha" %in% names(layer) && all(layer$alpha %in% c(.16,.44)), data)
      expect_equal(unname(unlist(shown[[1]][1,c("ymin","ymax")])),expected)
    }
    s$half <- TRUE
    s$inner <- s$outer
    p <- typical_plot(typical_profile(list(values=d),s,3600),s,3600,0,"Light","linear",FALSE,800)
    expect_equal(sum(vapply(p$layers,function(layer) inherits(layer$geom,"GeomRibbon"),logical(1))),1)
  }
})

test_that("the three-value threshold follows weighting, including zero and all-day selection", {
  d <- data.frame(person = c("A", "A", "A", "B"), date = as.Date("2025-03-01") + c(0:2, 0),
    bin = 0, value = c(0, 0, 3, 9))
  for (style in c("sd", "percent")) {
    for (by in c("participant", "group", "everyone")) for (weight in c("person", "days")) {
      s <- c(typical_example(by, weight), list(bands = style))
      whole <- typical_profile(list(values = d), s, 86400)
      x <- typical_profile(list(values = d), s, 3600)
      x$whole <- whole
      expected <- if (by == "participant") 3L else if (weight == "days") 4L else 2L
      row <- typical_row(x, NULL)
      expect_equal(row$n, expected)
      expect_equal(is.finite(row$inner_low), expected >= 3)
      expect_equal(row$days, if (by == "participant") 3L else 4L)
      out <- typical_readout(x, NULL, 3600, s)
      expect_identical(out$Interval, "Whole day")
      expect_equal(out$Median, if (by == "participant") 0 else if (weight == "days") 1.5 else 4.5)
      plot <- typical_plot(x, s, 3600, NULL, "Light", "linear", FALSE, 650)
      layers <- function(name) sum(vapply(plot$layers, function(x) inherits(x$geom, name), logical(1)))
      expect_equal(layers("GeomLinerange"), if (expected >= 3) 2L else 0L)
      expect_equal(layers("GeomLabel") + layers("GeomVline"), 0L)
      expect_equal(layers("GeomPoint"), 1L)
    }
    for (n in 0:2) {
      s <- c(typical_example("participant"), list(bands = style))
      x <- typical_profile(list(values = d[seq_len(n), ]), s, 3600)
      expect_true(all(is.na(x$curve$inner_high)))
      expect_equal(is.finite(x$curve$estimate[1]), n > 0)
    }
  }
})
