metrics_test_record <- function(keys = "participant", minimum = 80, zone = "Europe/Berlin",
                                length_b = 1440L, unit = "lx") {
  # Friday and Saturday. Only A has a second day.
  origin <- as.POSIXct("2025-01-03", tz = zone)
  d <- data.frame(Id = rep(c("A", "B"), c(2880, length_b)),
    Datetime = origin + 60 * c(0:2879, seq_len(length_b) - 1L),
    MEDI = c(rep(500, 1440), rep(0, 1440 + length_b)), LIGHT = 1000)
  new_dataset_record(d, paste("Offline metrics",zone), new_source_manifest("test", source_timezone = zone),
    factual_metadata = list(variables = list(MEDI = list(label = "Melanopic EDI", unit = unit),
      LIGHT = list(label = "Photopic illuminance", unit = unit))),
    analysis_settings = list(primary_variable = "MEDI", daily_coverage_percent = minimum,
      initial_grouping = new_grouping_spec(keys)))
}

metrics_test_spec <- function(key = "minutes", value = 250, id = "M1", across = FALSE, label = "",
                              mode = "default", has_date = FALSE) {
  name_cards(card_spec(id, key, label, value, "shared", "shared", "MEDI", mode,
    across_days = across), has_date)
}

test_that("Typical metrics uses 10 h for both the darkest mean and midpoint", {
  # A long spell of constant darkness straddles midnight.
  minute <- 0:1439
  day <- data.frame(Datetime = as.POSIXct("2025-01-03", tz = "UTC") + 60 * minute,
    reading = ifelse(minute < 360 | minute >= 1320, 0, 100 + minute), epoch = 60)
  expect_equal(card_types$window$setting, 10)
  dark <- Filter(function(x) identical(x$period, "darkest"), starter_cards("typical"))
  expect_length(dark, 2L)
  reference <- LightLogR::bright_dark_period(LightLogR::log_zero_inflated(day$reading),
    day$Datetime, "darkest", "10 hours", epoch = "60 sec", loop = TRUE)
  expected <- c(mean = LightLogR::exp_zero_inflated(reference$mean), midpoint = as.numeric(reference$midpoint))
  for (i in seq_along(dark)) {
    item <- dark[[i]]
    spec <- card_spec(item$id, item$type, "", item$setting, "shared", "shared", "MEDI", "default",
      field = item$field, period_type = item$period, light_scale = item$scale, wrap = item$wrap)
    expect_equal(spec$setting, 10)
    expect_identical(spec$field, names(expected)[i])
    expect_true(spec$wrap)
    expect_equal(automatic_name(spec), paste("L10 log", spec$field, "↻"))
    expect_equal(scalar_value(day, spec)$value, expected[[i]])
  }
})

test_that("across-day names, observed times and daily displays preserve their separate meanings", {
  for (key in trace_metrics) {
    expect_match(metrics_test_spec(key, across = TRUE)$label, "⇥$")
    expect_match(metrics_test_spec(key, mode = "main")$label, "⇥$")
    expect_false(grepl("⇥", metrics_test_spec(key, mode = "main", has_date = TRUE)$label))
    expect_false(grepl("⇥", metrics_test_spec(key)$label))
    expect_identical(metrics_test_spec(key, across = TRUE, label = "Custom")$label, "Custom")
  }
  b <- metrics_basis(metrics_test_record())
  cards <- rbind(metrics_test_spec("ema", 90, across = TRUE), metrics_test_spec("cross", 250, "M2"))
  run <- calculate_cards(b, cards)
  expect_equal(nrow(run$results), 5L)
  dates <- timeline_days(run$results, run$coverage, run$minimum)
  expect_equal(length(unique(dates$group_key)), 3L)
  day <- dates[dates$date == as.Date("2025-01-04"), ]
  samples <- timeline_model(day)$samples
  expect_equal(nrow(samples), 1440L)
  expect_gt(samples$M1[1], 0)
  expect_equal(samples$measured[1], 0)
  expect_equal(adjacent_hour(timeline_hours(dates), 24L, 1L), 25L)
  expect_true(is.na(adjacent_hour(timeline_hours(dates), 48L, 1L)))
  expect_equal(round(mean_clock_seconds(c(86100,300), seconds = TRUE)) %% 86400, 0)
  expect_true(is.na(mean_clock_seconds(c(0,43200), seconds = TRUE)))
})

test_that("coverage is applied before grouping and means use eligible results", {
  r <- metrics_test_record(c("day_type","participant"), length_b = 1152L)
  b <- metrics_basis(r)
  m <- metrics_test_spec()
  cards <- rbind(m, metrics_test_spec("minutes", 400, "M2"))
  run <- calculate_cards(b, cards)
  rows <- run$results[run$results$instance == "M1", ]
  expect_setequal(rows$stratum, c("Weekday/weekend · Weekday", "Weekday/weekend · Weekend"))
  # A has Friday and Saturday. Give B Thursday and Friday.
  friday <- rows[rows$person == "B", ]
  balanced <- rbind(rows, transform(friday, date = date - 1L))
  expect_match(as.character(weight_note(balanced)), "within each group")
  expect_false(grepl("Both weightings give the same", as.character(weight_note(balanced))))
  expect_equal(daily_means(rows)$overall$value, 360)
  expect_equal(daily_means(rows)$overall$by_day, 480)
  expect_equal(daily_means(rows, TRUE)$overall$value, 720)
  expect_equal(nrow(chart_model(run,"all","M1","M2")$points), 3L)
  expect_equal(nrow(chart_model(run,"all","M1","M2",TRUE)$points), 2L)
  expect_equal(lengths(regmatches(as.character(card_results(run, "all")),
    gregexpr('class="mc-overall"', as.character(card_results(run, "all")), fixed = TRUE))), 3L)
  expect_equal(nrow(calculate_cards(b, metrics_test_spec(mode = "pool"))$results), 1L)
  expect_identical(cards_to_run(b, cards, run), character())
  cards$setting[2] <- 550
  expect_identical(cards_to_run(b, cards, run), "M2")
  b$minimum <- 81
  expect_identical(cards_to_run(b, cards, run), cards$instance)
  expect_equal(sum(calculate_cards(b, m)$results$status == "Excluded"), 1L)
  volts <- metrics_basis(metrics_test_record(unit = "V"))
  expect_equal(calculate_cards(volts, m)$results$setting_unit, rep("V", 3L))
  expect_null(input_problem(volts, metrics_test_spec("dose")))
  expect_equal(unserialize(serialize(metrics_settings(run), NULL)), metrics_settings(run))
})

test_that("chart colours use saved groups and keep the same keys after filters and edits", {
  basis <- metrics_basis(metrics_test_record(c("day_type", "participant"), length_b = 1152L))
  cards <- rbind(metrics_test_spec(), metrics_test_spec("minutes", 400, "M2"))
  saved <- calculate_cards(basis, cards)
  view <- chart_model(saved, "all", "M1", "M2")
  expect_identical(unname(chart_colour_choices(view)),
    c("window", "participant", "local_date", "day_type", "weekday"))
  expect_null(chart_colour(view, "window"))
  expect_null(chart_colour(view, "unavailable"))
  expect_equal(sum(view$points$partial), 1)
  fit <- scatter_fit(view)
  for (dark in c(TRUE, FALSE)) {
    day <- chart_colour(view, "day_type", dark)
    expect_identical(day$colours, summary_group_colours(c("Weekday", "Weekend"), dark))
    expect_identical(day$points, c("Weekday", "Weekday", "Weekend"))
    people <- chart_colour(view, "participant", dark)
    single <- chart_colour(chart_model(saved, "B", "M1", "M2"), "participant", dark)
    expect_identical(single$colours, people$colours["B"])
    full <- chart_colour(chart_model(saved, "all", "M1", "M2", TRUE), "participant", dark)
    expect_identical(full$colours, people$colours["A"])
    expect_identical(people$points, view$points$person)
    plot <- metric_chart(view, "scatter", dark, line = fit$line, colour = day)
    points <- ggplot2::ggplot_build(plot)$data[[2L]]
    expect_setequal(points$colour, unname(day$colours))
    expect_setequal(points$shape, c(16, 2))
    expect_equal(scatter_fit(view), fit)
  }
  dots <- chart_model(saved, "all", "M1")
  day <- chart_colour(dots, "weekday")
  expect_true(day$extra)
  expect_setequal(day$points, c("Friday", "Saturday"))
  histogram <- metric_chart(dots, "histogram", colour = day)
  expect_equal(sum(ggplot2::ggplot_build(histogram)$data[[1]]$count), nrow(dots$points))
  expect_match(as.character(chart_table(dots, day)), "Saturday")
  cards$setting[2] <- 550
  updated <- combine_cards(cards, saved, calculate_cards(basis, cards[2, ]))
  expect_identical(chart_model(updated, "all", "M2", "M1")$groups, view$groups)
  pool <- calculate_cards(basis, metrics_test_spec(mode = "pool"))
  expect_identical(chart_colour_choices(chart_model(pool, "all", "M1")), c("Coverage" = "window"))
  expect_identical(chart_colour_choices(chart_model(saved, "all", "M1", "M1")), c("Coverage" = "window"))
})

test_that("renumbering keeps calculated cards, links and settings distinct from replacements", {
  basis <- metrics_basis(metrics_test_record())
  specs <- rbind(metrics_test_spec(id = "M19"), metrics_test_spec(id = "M20", value = 600),
    metrics_test_spec(id = "M21", key = "level", value = 13))
  saved <- calculate_cards(basis, specs)
  kept <- specs[c(2L, 3L), ]
  draft <- rbind(kept, metrics_test_spec(id = "M22", value = 600))
  numbers <- card_numbers(draft$instance)
  expect_identical(unname(numbers), c("M1", "M2", "M3"))
  expect_length(card_numbers(character()), 0L)
  draft <- name_cards(draft, numbers = numbers)
  expect_identical(draft$label[3], "TAT600 (M3)")
  expect_identical(cards_to_run(basis, draft, saved), "M22")
  previous <- numbered_results(saved, kept$instance)
  expect_identical(metric_number(previous$specs), c("P1", "M1", "M2"))
  expect_identical(unique(metric_number(previous$results)), c("P1", "M1", "M2"))
  header <- as.character(result_heading(previous$results[previous$results$instance == "M20", ][1, ],
    ns = identity))
  expect_match(header, "#card_M20", fixed = TRUE)
  expect_match(gsub("[[:space:]]+", " ", header), "M1 · Duration", fixed = TRUE)
  expect_null(saved$specs$display_id)
  updated <- combine_cards(kept, saved)
  expect_identical(updated$reused, c("M20", "M21"))
  snapshot <- metrics_settings(updated)$cards
  expect_identical(vapply(snapshot, function(s) s$instance, ""), c("M20", "M21"))
  expect_identical(vapply(snapshot, function(s) s$display_id, ""), c("M1", "M2"))
  repeated <- calculate_cards(basis, draft)
  renamed <- numbered_results(repeated, c("M20", "M22"))
  expect_identical(renamed$specs$label[3], "TAT600 (M2)")
  expect_identical(repeated$specs$label[3], "TAT600 (M3)")
  expect_identical(updated$results$value, saved$results$value[saved$results$instance != "M19"])
  bad <- draft
  bad$setting[2] <- 25
  expect_match(card_problem(basis, bad, numbers), "^M2 ")
})

test_that("chart links identify each visible day and each distinct measurement", {
  b <- metrics_basis(metrics_test_record(c("day_type", "participant"), length_b = 1152L))
  light <- name_cards(card_spec("M3", "minutes", "", 500, "LIGHT", "shared", "MEDI", "default"), FALSE)
  cards <- rbind(metrics_test_spec(), metrics_test_spec("minutes", 400, "M2"), light)
  run <- calculate_cards(b, cards)

  # A on Saturday and B on Friday share the same scatterplot coordinates.
  scatter <- chart_model(run, "all", "M1", "M2")
  hit <- subset(scatter$points, x == 0 & y == 0)
  # Distinct coverage shapes still identify separate markers. If the
  # coverage also matches, the single marker must honour both people.
  expect_false(anyNA(chart_colour(scatter, "participant")$markers$ink))
  both <- calculate_cards(metrics_basis(metrics_test_record()), cards[1:2, ])
  same <- chart_model(both, "all", "M1", "M2")
  colours <- chart_colour(same, "participant")
  expect_equal(colours$markers$copies[is.na(colours$markers$ink)], 2L)
  expect_match(as.character(scatter_legend(same, NULL, FALSE, colours)), "Multiple groups")
  drawn <- ggplot2::ggplot_build(metric_chart(same, "scatter", colour = colours))
  expect_true(colours$mixed %in% drawn$data[[1]]$colour)
  keys <- same$points$group_key[same$points$x == 0 & same$points$y == 0]
  expect_length(keys, 2L)
  marked <- ggplot2::ggplot_build(metric_chart(same, "scatter", colour = colours, selected_keys = keys))
  expect_identical(marked$data[[1]]$colour, drawn$data[[1]]$colour)
  ring <- marked$data[[3]]
  expect_equal(nrow(ring), 1L)
  expect_equal(c(ring$x, ring$y), c(0, 0))
  expect_equal(ring$shape, 1)
  expect_identical(ring$colour, "black")
  expect_gt(ring$size, marked$data[[1]]$size[1])
  links <- chart_day_links(run, scatter, hit)
  expect_equal(nrow(links), 2L)
  expect_setequal(links$person, c("A", "B"))
  expect_equal(anyDuplicated(links$id), 0L)
  expect_identical(run$results$group_key[links$index], links$group_key)
  expect_equal(as.character(run$results$date[links$index[links$person == "A"]]), "2025-01-04")
  expect_equal(as.character(run$results$date[links$index[links$person == "B"]]), "2025-01-03")
  expect_null(chart_day_links(run, scatter, NULL))

  dots <- chart_model(run, "all", "M1", full = TRUE)
  expect_identical(chart_day_links(run, dots, hit)$person, "A")
  dark <- ggplot2::ggplot_build(metric_chart(dots, "dots", TRUE, selected_keys = dots$points$group_key[1]))
  expect_equal(dark$data[[3]]$x, dots$points$x[1])
  expect_equal(dark$data[[3]]$y, dots$points$y[1])
  expect_identical(dark$data[[3]]$colour, "black")
  expect_length(metric_chart(dots, "histogram", selected_keys = keys)$layers, 1L)
  mixed <- chart_model(run, "B", "M1", "M3")
  links <- chart_day_links(run, mixed, mixed$points)
  expect_setequal(links$variable, c("MEDI", "LIGHT"))
  expect_equal(length(unique(links$id)), 2L)
  expect_identical(run$results$variable[links$index], links$variable)

  pooled <- calculate_cards(b, metrics_test_spec(mode = "pool"))
  whole <- chart_model(pooled, "all", "M1")
  expect_null(chart_day_links(pooled, whole, whole$points))
})

test_that("shared dots have room for counts above the top row and between people", {
  # Four dates at the same value for the first person, as in IZTECH S002.
  y <- c(rep(10, 4), 9:1)
  pts <- data.frame(person = paste0("P", y), x = c(rep(4, 4), 1:9),
    y = y, window = "Complete", group_key = seq_along(y))
  view <- list(points = pts, rows = pts, a = list(label = "Pulses", unit = "pulses"))
  panel <- function(plot) ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$y.range
  for (width in c(256, 703)) {
    plot <- metric_chart(view, "dots", pixels = width, selected_keys = 1:4)
    expect_equal(ggplot2::ggplot_build(plot)$data[[4]]$label, "×4")
    ylim <- panel(plot)
    # Allow for axes and the legend at the app's 96 dpi.
    row_px <- (metric_chart_height(view, "dots") - 110) / diff(ylim)
    expect_gt(row_px, 30)
    expect_gt((ylim[2] - max(y)) * row_px, 25)
  }
  expect_equal(metric_chart_height(view, "histogram"), 285)
  view$b <- view$a
  for (unit in c("pulses", "local time")) {
    view$b$unit <- unit
    if (unit == "local time") view$points$y <- y * 8640 - 1
    ylim <- panel(metric_chart(view, "scatter"))
    expect_gt((ylim[2] - max(view$points$y)) / diff(ylim), .13)
  }
  view$points <- pts[4:13, ]
  view$b <- NULL
  expect_equal(metric_chart_height(view, "dots"), 285)
})

test_that("the real app isolates datasets and invalidates stale preparation and coverage links", {
  a <- metrics_test_record()
  b <- metrics_test_record("local_date", zone = "UTC")
  app <- lightlogweb_app(profile = "local", workers = 0L, initial_records = list(a,b),
    initial_panel = "metrics", registry_loader = function(...) stop("Offline"))
  shiny::testServer(app, {
    session$setInputs(main_nav = "metrics")
    flush_m1_promises(session)
    expect_null(metrics$settings())
    session$setInputs(`metrics-w1-variable` = "MEDI", `metrics-w1-shared_group` = "default",
      `metrics-w1-M1_label` = "", `metrics-w1-M1_group` = "shared", `metrics-w1-M1_variable` = "shared",
      `metrics-w1-M1_value` = 250, `metrics-w1-M1_comparison` = "above",
      `metrics-w1-M2_label` = "", `metrics-w1-M2_group` = "shared", `metrics-w1-M2_variable` = "shared",
      `metrics-w1-M2_value` = 1000, `metrics-w1-M2_comparison` = "above",
      `metrics-w1-M3_label` = "", `metrics-w1-M3_group` = "shared", `metrics-w1-M3_variable` = "shared",
      `metrics-w1-M3_value` = 10, `metrics-w1-M3_field` = "mean",
      `metrics-w1-M3_period` = "brightest", `metrics-w1-M3_scale` = "raw",
      `metrics-w1-M3_wrap` = FALSE)
    button <- metrics$current()$task$button_state
    expect_identical(button(), "ready")
    # The correction belongs with Calculate even before any saved run.
    feedback <- function() output[["metrics-w1-quick_results"]]$html
    session$setInputs(`metrics-w1-M3_value` = 0)
    expect_match(feedback(), "M3.*1 to 23")
    expect_false(grepl("View previous results", feedback(), fixed = TRUE))
    session$setInputs(`metrics-w1-M3_value` = 10)
    expect_null(feedback())
    session$setInputs(`metrics-w1-calculate` = 1L)
    flush_m1_promises(session)
    panel <- metrics$current()
    expect_identical(button(), "current")
    # A late duplicate click must leave the saved calculation intact.
    session$setInputs(`metrics-w1-calculate` = 2L)
    expect_identical(panel$last()$number, 1L)
    session$setInputs(`metrics-w1-M3_value` = 24)
    expect_identical(button(), "invalid")
    expect_match(feedback(), "M3.*1 to 23")
    expect_match(feedback(), "View previous results")
    session$setInputs(`metrics-w1-M3_value` = 14)
    expect_identical(button(), "ready")
    expect_false(grepl("mc-correction", feedback(), fixed = TRUE))
    session$setInputs(`metrics-w1-M3_value` = 10)
    expect_identical(button(), "current")
    session$setInputs(`metrics-w1-M1_label` = "New name")
    expect_identical(button(), "ready")
    session$setInputs(`metrics-w1-M1_label` = "")
    expect_identical(button(), "current")
    original <- metrics$settings()
    expect_identical(original$dataset, a$id)
    expect_length(original$cards, 3)
    expect_equal(panel$last()$results$value[1], 1440)
    visit <- function(n) do.call(session$setInputs,
      stats::setNames(list(n), paste0("metrics-w1-",names(panel$routes())[1])))
    visit(1L)
    expect_identical(summary_day()$origin, "metrics")
    expect_identical(summary_day()$date, "2025-01-03")
    session$setInputs(main_nav = "visualize")
    session$setInputs(main_nav = "metrics")
    store$select_dataset(b$id)
    flush_m1_promises(session)
    expect_null(metrics$settings())
    expect_identical(metrics$current()$basis()$zone, "UTC")
    store$select_dataset(a$id)
    flush_m1_promises(session)
    expect_identical(metrics$settings(), original)
    expect_identical(button(), "current")
    session$setInputs(`metrics-w1-M2_value` = 600, `metrics-w1-calculate` = 3L)
    flush_m1_promises(session)
    expect_identical(button(), "current")
    expect_identical(panel$last()$calculated, "M2")
    expect_identical(panel$last()$reused, c("M1", "M3"))
    # Grouping changes remove some day links. Another calculation must
    # neither destroy those observers twice nor block returning links.
    links <- names(panel$routes())
    session$setInputs(`metrics-w1-shared_group` = "main", `metrics-w1-calculate` = 4L)
    flush_m1_promises(session)
    expect_lt(length(panel$routes()), length(links))
    session$setInputs(`metrics-w1-M2_value` = 500, `metrics-w1-calculate` = 5L)
    flush_m1_promises(session)
    expect_identical(panel$last()$number, 4L)
    session$setInputs(`metrics-w1-shared_group` = "default", `metrics-w1-calculate` = 6L)
    flush_m1_promises(session)
    expect_identical(names(panel$routes()), links)
    visit(2L)
    expect_identical(summary_day()$date, "2025-01-03")
    session$setInputs(main_nav = "visualize")
    session$setInputs(main_nav = "metrics")
    store$set_daily_coverage(100, a$id, a$revision)
    flush_m1_promises(session)
    expect_true(panel$settings_changed())
    expect_identical(button(), "ready")
    visit(3L)
    expect_null(summary_day())
    session$setInputs(`metrics-w1-calculate` = 7L)
    flush_m1_promises(session)
    expect_identical(button(), "current")
    expect_length(panel$last()$calculated, 3)
    saved <- panel$last()
    failed <- saved
    failed$results$status[1] <- "Failed"
    panel$last(failed)
    expect_identical(button(), "ready")
    session$setInputs(`metrics-w1-calculate` = 8L)
    flush_m1_promises(session)
    expect_identical(panel$last()$calculated, "M1")
    expect_identical(button(), "current")
    expect_equal(metrics$settings()$minimum_coverage_percent, 100)
    expect_equal(panel$last()$results$value, saved$results$value)
    session$setInputs(main_nav = "prepare")
    record <- store$selected_dataset()
    step <- new_preparation_step("grouping", list(action = "set", keys = "participant", timezone = "UTC", temporal = list()),
      preparation_context(record, dataset_raw_data(record)))
    recipe <- new_recipe(list(step))
    store$stage_preparation(recipe, preparation_binding(record))
    preview <- preparation_task_worker(list(action = "preview", record = store$selected_dataset(),
      recipe = recipe, budget = 1024^3))
    session$setInputs(main_nav = "metrics")
    expect_false(panel$settings_changed())
    expect_identical(button(), "current")
    session$setInputs(main_nav = "prepare")
    store$commit_preparation(preview$candidate, preview$binding)
    session$setInputs(main_nav = "metrics")
    flush_m1_promises(session)
    expect_true(panel$settings_changed())
    expect_identical(button(), "ready")
    expect_identical(metrics$current()$basis()$zone, "UTC")
    expect_identical(metrics$settings()$timezone, "Europe/Berlin")
    visit(4L)
    expect_null(summary_day())
    store$dispatch(new_session_event("remove", b$id))
    flush_m1_promises(session)
    expect_identical(metrics$current()$id, "w1")
  })
})
