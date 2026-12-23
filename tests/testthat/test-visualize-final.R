test_that("recording navigation follows local dates and stops at both ends", {
  dates <- as.Date(c("2025-01-30", "2025-01-31", "2025-02-01", "2025-01-31", "2025-02-01"))
  files <- c(rep("A", 3), rep("B", 2))
  data <- data.frame(Id = rep(files, each = 3),
    Datetime = as.POSIXct(rep(dates, each = 3), tz = "UTC") + rep(0:2 * 60, length(dates)),
    MEDI = seq_len(15))
  record <- grouping_initialize_record(new_dataset_record(data, "Calendar fixture", new_source_manifest("test", source_timezone = "UTC"),
    analysis_settings = list(primary_variable = "MEDI")))
  record <- grouping_store_plot(record, new_plot_grouping("pooled"), grouping_source(record)$binding)
  shiny::testServer(visualize_server, args = list(dataset = shiny::reactive(record), active = shiny::reactive(TRUE),
    on_prepare = function() NULL, on_group = function() NULL), {
    session$setInputs(view = "day", width = "300", clock = 3600, previous_record = 1, previous_date = 1)
    expect_equal(focus()$key, "1/2025-01-30")
    session$setInputs(next_record = 1)
    expect_equal(focus()$key, "2/2025-01-31")
    session$setInputs(next_date = 1)
    expect_equal(focus()$key, "2/2025-02-01")
    # Late reports of the prior selection must not undo arrow navigation.
    session$setInputs(day = "2/2025-01-31", recording = basis()$files[1])
    expect_equal(focus()$key, "2/2025-02-01")
    session$setInputs(day_pick = "2/2025-01-31")
    expect_equal(focus()$key, "2/2025-01-31")
    session$setInputs(day = "2/2025-02-01")
    expect_equal(focus()$key, "2/2025-01-31")
    session$setInputs(day_pick = "2/2025-02-01")
    session$setInputs(next_date = 2, next_record = 2)
    expect_equal(focus()$key, "2/2025-02-01")
    session$setInputs(previous_record = 2)
    expect_equal(focus()$key, "1/2025-02-01")
    expect_equal(start(), 3600)
    expect_equal(length(groups()), 1)
    session$setInputs(scale = "linear", palette = "E", layout = "one", extent = "dataset", raw_labels = TRUE, size = "tall", save = 1)
    spec <- saved()
    expect_equal(spec[c("scale", "palette", "layout", "size")], list(scale = "linear", palette = "E", layout = "one", size = "tall"))
    expect_true(spec$raw_labels)
    expect_true("MEDI" == spec$rendered_label)
    expect_equal(spec$reading_limits[2], 15)
    session$setInputs(next_date = 3, previous_record = 3, replay = 1)
    expect_equal(focus()$key, "1/2025-02-01")
    session$setInputs(scale = "pseudo")
    expect_equal(settings()$scale_choice, "auto")
    expect_equal(settings()$scale, "linear") # This test source has no unit metadata.
    expect_equal(visualization_scale_choice("pseudo-log"), "auto")
  })
})

test_that("dense displays preserve observations and can narrow around the selected date", {
  day <- data.frame(second = c(0, 60, 120, 600, 660), value = c(0, NA, 6, 9, NA))
  expect_equal(visualization_profile_means(day, 300),
    data.frame(bin = c(0, 2), second = c(60, 600), value = c(3, 9)))
  dates <- as.Date("2026-01-01") + 0:6
  x <- data.frame(date = rep(dates, each = 10), file = 1L)
  trimmed <- visualization_temporal_window(x, 1L, dates[6], 7L, 1L, budget = 30)
  expect_true(trimmed$shortened)
  expect_equal(nrow(trimmed$data), 30)
  expect_true(dates[6] %in% trimmed$data$date)
  double <- visualization_temporal_window(x, 1L, dates[1], 4L, 2L, budget = 5)
  expect_equal(unique(double$data$date), dates[1:2])
  expect_equal(visualization_map_columns(800, "one"), 1L)
  expect_equal(visualization_map_columns(500, "two"), 2L)
  expect_equal(visualization_map_columns(300, "two"), 1L)
  trans <- visualization_transform("symlog")
  expect_equal(trans$inverse(trans$transform(c(-15, 0, 20))), c(-15, 0, 20))
})

test_that("a manually chosen recording restores an empty selection and its date", {
  data <- data.frame(Id = rep(c("S001", "S017"), each = 3),
    Datetime = as.POSIXct("2025-01-03", tz = "UTC") + c(0:2 * 60, 86400 + 0:2 * 60), MEDI = 1:6)
  record <- grouping_initialize_record(new_dataset_record(data, "Selection recovery", new_source_manifest("test", source_timezone = "UTC"),
    analysis_settings = list(primary_variable = "MEDI")))
  shiny::testServer(visualize_server, args = list(dataset = shiny::reactive(record), active = shiny::reactive(TRUE),
    on_prepare = function() NULL, on_group = function() NULL), {
    session$setInputs(view = "day", width = "300")
    set_groups <- function(values) do.call(session$setInputs, stats::setNames(list(values), group_id()))
    set_groups(group_values())
    set_groups(character())
    expect_null(scope_issue())
    expect_identical(groups(), available_groups())
    set_groups(group_values()[2L])
    expect_null(scope_issue())
    expect_equal(focus()$label, "S017 · 04 Jan 2025")
    expect_equal(settings()$file, "S017")
    expect_equal(nrow(day()), 3)
  })
})

test_that("a dense day uses observed cell means while the interval keeps its native denominator", {
  # Synthetic cadence stress case, independent of the public measurement fixtures.
  elapsed <- seq_len(67000L) - 1L
  samples <- data.frame(Id = "dense", Datetime = as.POSIXct("2025-01-03", tz = "UTC") + elapsed,
    MEDI = rep(c(0, 1, 5), length.out = length(elapsed)))
  samples$MEDI[1:300] <- NA_real_
  record <- grouping_initialize_record(new_dataset_record(samples, "Dense test", new_source_manifest("test", source_timezone = "UTC"),
    analysis_settings = list(primary_variable = "MEDI")))
  shiny::testServer(visualize_server, args = list(dataset = shiny::reactive(record), active = shiny::reactive(TRUE),
    on_prepare = function() NULL, on_group = function() NULL), {
    session$setInputs(view = "day", width = "300", compare = "none", clock = 300)
    expect_true(compact_day())
    expect_equal(settings()$day_resolution, "observed cell means")
    values <- visualization_profile_means(day(), width())
    expect_false(0 %in% values$bin)
    expect_equal(values$value[values$bin == 1], 2)
    expect_equal(visualization_stats(day()[day()$second >= 300 & day()$second < 600, ])$n, 300L)
    plot <- visualization_profile_plot(day(), ref(), start(), width(), "area", scale(), "MEDI", "test", compact = compact_day())
    built <- ggplot2::ggplot_build(plot)$data
    expect_equal(nrow(built[[length(built)]]), nrow(values))
    session$setInputs(view = "patterns", family = "timeline")
    expect_match(pattern_issue(), "Open Day profile")
  })
})
