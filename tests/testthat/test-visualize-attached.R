test_that("a category is recognised by type, independently of its name", {
  d <- data.frame(
    Id = rep("A", 10),
    week = ordered(letters[1:10]),
    diary_window = rep("sleep", 10),
    flag = rep(c(TRUE, FALSE), 5),
    binary = rep(0:1, 5),
    when = as.Date("2025-01-01") + 0:9,
    count = 11:20,
    .llw_internal = rep("private", 10)
  )
  expect_equal(
    visualization_overlay_choices(d, c("dropped", "diary_window"))$state,
    c("diary_window", "week", "flag", "binary", "Id")
  )
  step <- function(name, enabled = TRUE, rule = list(kind = "changes")) {
    list(
      type = "match_table",
      enabled = enabled,
      parameters = list(arguments = list(state = rule, targets = name))
    )
  }
  recipe <- list(
    steps = list(
      step("disabled", FALSE),
      step("unrelated", rule = NULL),
      step("night_log"),
      step("diary_window", rule = list(kind = "intervals"))
    )
  )
  expect_identical(
    visualization_attached_states(recipe),
    c("night_log", "diary_window")
  )
})

test_that("explicit gap labels survive, absent timestamps and unknown labels break the band", {
  d <- data.frame(
    is.implicit = c(FALSE, TRUE, TRUE, FALSE, FALSE),
    diary_window = c("sleep", "sleep", "sleep", NA, "sleep")
  )
  x <- data.frame(
    x = 0:5,
    instant = 0:5,
    regular = TRUE,
    epoch = 1,
    panel = "day",
    row = c(1L, 2L, NA_integer_, 3L, 4L, 5L)
  )
  spans <- visualization_plot_overlays(
    x,
    list(data = d),
    NULL,
    "diary_window",
    TRUE
  )$states
  expect_equal(spans$left, c(0, 3, 5))
  expect_equal(spans$right, c(2, 4, 6))
  expect_true(all(spans$level == "sleep"))
  d$photoperiod.state <- "night"
  solar <- visualization_night_spans(
    x,
    list(data = d),
    "photoperiod.state",
    TRUE
  )
  expect_equal(solar$left, c(0, 4))
  expect_equal(solar$right, c(1, 6))
})

test_that("a wide factor can show every value individually, including literal blank text", {
  values <- c("", "north", "south", "all", "Any known value", letters[1:5], NA)
  b <- list(data = data.frame(region = factor(values)))
  x <- data.frame(
    x = 0:10,
    instant = 0:10,
    regular = TRUE,
    epoch = 1,
    panel = "day",
    row = 1:11
  )
  view <- function(d, value = NULL)
    visualization_plot_overlays(d, b, NULL, "region", TRUE, value)
  expect_true(view(x)$combined)
  expect_equal(view(x)$states$right, 10)
  expect_false(view(x[1:3, ])$combined)
  expect_identical(view(x[1:3, ], "south")$palette, view(x[1:3, ])$palette)
  expect_setequal(names(view(x[1:3, ])$palette), values[1:3])
  for (i in seq_len(10)) {
    a <- view(x, values[i])
    expect_equal(a$states$left, i - 1)
    expect_equal(a$states$right, i)
    expect_identical(a$states$level, values[i])
    expect_length(visualization_overlay_layers(a, FALSE), 1)
  }
  expect_null(view(x[2:3, ], values[1])$states)
})

test_that("a final sampling slot across midnight leaves a visible band and fixed axes", {
  # Deliberately offset the grid by 6 s, as in IZTECH S011.
  date <- as.Date("2025-04-15")
  b <- list(data = data.frame(site = "A"), zone = "UTC")
  for (pair in c(FALSE, TRUE)) {
    limit <- if (pair) 172800 else 86400
    at <- seq(6, limit - 4, by = 10)
    x <- data.frame(
      x = at,
      second = at %% 86400,
      instant = as.POSIXct(date) + at,
      date = date + floor(at / 86400),
      epoch = 10,
      regular = TRUE,
      value = 5,
      panel = if (pair) "example|2025-04-15" else "example",
      row = 1L
    )
    layers <- visualization_plot_overlays(x, b, NULL, "site", TRUE)
    expect_equal(layers$states$right, limit + 6)
    p <- if (pair)
      visualization_temporal_plot(
        x,
        b,
        layers,
        date,
        0,
        3600,
        "symlog",
        "lx",
        TRUE,
        FALSE,
        800
      ) else
      visualization_profile_plot(
        x,
        data.frame(),
        0,
        3600,
        "area",
        "symlog",
        "lx",
        "example",
        overlays = layers
      )
    plot <- ggplot2::ggplot_build(p)
    rect <- plot@data[[if (pair) 1L else 2L]]
    expect_equal(rect$xmin, 6)
    expect_true(is.finite(rect$xmax) && rect$xmax >= limit)
    expect_equal(plot@layout$panel_params[[1]]$x.range, c(0, limit))
    expect_equal(plot@layout$coord$clip, "on")
  }
})
