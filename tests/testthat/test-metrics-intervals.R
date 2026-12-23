# Small, clock-aligned fixtures for the package checks. The integration
# scripts additionally exercise two full days at every sampling rate.
grid_record <- function(step = 300, count = 86400 / step, omit = NULL, duplicate = FALSE) {
  d <- data.frame(Id = "A", Datetime = as.POSIXct("2025-01-03", tz = "UTC") + step * (seq_len(count) - 1L),
    TEMP = rep_len(c(-2, -1.5, 0, NA_real_), count), MOVE = rep_len(c(1, 0, 0, NA_real_), count),
    LUMINANCE = 10, MEDI = 100, LIGHT = 100, OTHER = "x")
  b <- transform(d, Id = "B")
  if (length(omit)) b <- b[-omit, ]
  if (duplicate) b$Datetime[2] <- b$Datetime[1]
  input <- rbind(d, b)
  new_dataset_record(input, "Checking intervals", new_source_manifest("test", source_timezone = "UTC"),
    factual_metadata = list(variables = list(
      TEMP = list(unit = "°C"), MEDI = list(unit = "lx"), LIGHT = list(unit = "V"),
      LUMINANCE = list(unit = "cd/m²"))),
    analysis_settings = list(primary_variable = "TEMP", daily_coverage_percent = 50,
      initial_grouping = new_grouping_spec("participant")))
}

grid_card <- function(key, channel, value = 0, comparison = "above", upper = NA_real_, id = "M1") {
  name_cards(card_spec(id, key, "", value, "shared", "shared", channel, "default",
    comparison = comparison, upper = upper, numerator = "MEDI", denominator = "LIGHT"))
}

test_that("a complete day starts at its first scheduled reading, even after midnight", {
  # Distinct start offsets and steps, with no midnight sample in either file.
  record <- grouping_initialize_record(sample_dataset_record())
  basis <- metrics_basis(record)
  expect_identical(basis$intervals, c(Environment = 30, Participant = 10))
  cards <- rbind(grid_card("half", "MEDI"), grid_card("stability", "MEDI", id = "M2"),
    grid_card("minutes", "MEDI", 250, id = "M3"))
  rows <- calculate_cards(basis, cards)$results
  expect_true(all(rows$status == "Complete"))
  expect_equal(sum(rows$metric == "half"), 12L)
  expect_equal(sum(rows$metric == "stability"), 2L)
  expect_equal(rows$epoch, unname(basis$intervals[rows$person]))
  for (person in names(basis$intervals)) {
    one <- rows[rows$person == person & rows$date %in% as.Date("2023-08-29"), ]
    samples <- basis$source$data[basis$file == person & basis$frame$local_date == as.Date("2023-08-29"), ]
    target <- which.min(abs(cumsum(samples$MEDI) - sum(samples$MEDI) / 2))
    expect_identical(one$value[one$metric == "half"], as.numeric(samples$Datetime[target]))
    expect_equal(one$value[one$metric == "minutes"], sum(samples$MEDI >= 250) * basis$intervals[[person]] / 60)
  }
  # A genuinely absent first reading is different from an offset.
  basis$source$data$MEDI[1L] <- NA_real_
  missing <- calculate_cards(basis, cards)$results
  expect_equal(sum(missing$status == "Insufficient"), 2L)
  expect_true(all(missing$status[missing$person == "Participant"] == "Complete"))
})

test_that("a numeric pair keeps the requested roles, zeros, units and its own cache", {
  raw <- data.frame(Id = "A", Datetime = as.POSIXct("2025-01-03", tz = "UTC") + 0:5 * 14400,
    ACTIVITY = c(2, 12, 30, 8, NA, 6), TEMP = c(2, 3, 5, 0, 4, NA), FLAG = letters[1:6])
  b <- metrics_basis(new_dataset_record(raw, "Numeric pairs", new_source_manifest("test", source_timezone = "UTC"),
    factual_metadata = list(variables = list(ACTIVITY = list(unit = "counts"), TEMP = list(unit = "°C"))),
    analysis_settings = list(primary_variable = "TEMP", daily_coverage_percent = 50,
      initial_grouping = new_grouping_spec("participant"))))
  pair <- function(id, top, bottom) card_spec(id, "mder", "", 0, "pair", "shared", "TEMP",
    "default", numerator = top, denominator = bottom)
  specs <- name_cards(metric_spec_units(b,
    rbind(pair("M1", "ACTIVITY", "TEMP"), pair("M2", "TEMP", "ACTIVITY"))))
  expect_false("FLAG" %in% names(b$variables))
  expect_true(all(grepl("Median ratio", specs$label)))
  run <- calculate_cards(b, specs)
  expect_equal(run$results$value, c(4, (1/6 + 1/4) / 2))
  expect_equal(run$results$used, c(3, 4))
  expect_equal(run$results$recorded, c(960, 960))
  expect_match(run$results$measurement[1], "counts.*°C")
  expect_match(run$results$measurement[2], "°C.*counts")
  expect_equal(run$pairs$M2$ratio[4], 0)
  expect_true(is.na(run$pairs$M1$ratio[4]))
  expect_identical(metric_day_variable(run$results), c("ACTIVITY", "TEMP"))
  specs$denominator[1] <- "ACTIVITY"
  expect_identical(cards_to_run(b, specs, run), "M1")
  updated <- combine_cards(specs, run, calculate_cards(b, specs[1, ]))
  expect_identical(run$pairs$M2, updated$pairs$M2)
  expect_equal(updated$results$value[1], 1)
  expect_match(input_problem(b, pair("M1", "TEMP", "FLAG")), "numeric inputs")
})

test_that("a recording must be regular before selecting groups or counting measured values", {
  for (seconds in c(.1, .5, 1, 7, 10, 30, 60, 90, 300, 900, 1800, 3600)) {
    b <- metrics_basis(grid_record(seconds, count = 24))
    b$minimum <- 0
    run <- calculate_cards(b, grid_card("minutes", "TEMP", -1.5))
    expect_equal(run$results$value * 60, rep(12 * seconds, 2))
    expect_equal(run$results$recorded * 60, rep(18 * seconds, 2))
    expect_true(all(run$results$partial_input))
    expect_equal(run$results$epoch, rep(seconds, 2))
    expect_equal(run$results$input_unit, rep("°C", 2))
    expect_false("OTHER" %in% names(b$variables))
  }
  check <- function(t) metric_grid(data.frame(Id = "A", Datetime = as.POSIXct(t, origin = "1970-01-01", tz = "UTC")), rep("a", length(t)))$issue
  expect_match(check(c(0, 1, 2, 4)), "Missing timestamp")
  expect_match(check(c(0, 60, 121, 180)), "Uneven spacing")
  expect_match(check(c(0, 10, 10)), "Duplicate")
  expect_match(check(c(0, 10, 5)), "out of order")
  expect_equal(check(c(0, 1800, 3600)), "")
  expect_match(check(c(0, NA, 10)), "Missing timestamp")
  expect_match(check(0), "Only one")
  expect_error(calculate_cards(metrics_exclude_irregular(metrics_basis(grid_record(30, 1))),
    grid_card("minutes", "TEMP")), "No eligible time series")
})

test_that("implicit gaps block analysis until the user excludes a recording or applies Prepare", {
  record <- grid_record(omit = 10)
  b <- metrics_basis(record)
  expect_equal(b$issues$file, "B")
  expect_match(b$issues$issue, "00:45:00")
  cards <- grid_card("minutes", "MEDI", 0)
  expect_error(calculate_cards(b, cards), "Prepare")
  clean <- metrics_exclude_irregular(b)
  run <- calculate_cards(clean, cards)
  expect_identical(run$ids, "A")
  expect_identical(metrics_settings(run)$excluded_recordings, "B")
  expect_false(metrics_current(run, b))
  expect_identical(metrics_exclude_irregular(clean), clean)
  duplicate <- metrics_basis(grid_record(duplicate = TRUE))
  expect_match(duplicate$issues$issue, "Duplicate")
  expect_identical(unique(metrics_exclude_irregular(duplicate)$file), "A")

  context <- preparation_context(record, dataset_raw_data(record))
  step <- new_preparation_step("gaps", list(epoch = "custom", seconds = 300, bounds = "recording"), context)
  draft <- stage_dataset_draft(record, list(recipe = new_recipe(list(step))))
  preview <- preview_dataset_draft(draft, function(raw_data, recipe, ...)
    evaluate_preparation(raw_data, recipe, context))
  expect_error(calculate_cards(metrics_basis(record), cards), "Prepare")
  repaired <- metrics_basis(apply_dataset_draft(preview))
  expect_equal(sum(repaired$source$data$is.implicit), 1)
  expect_false(metrics_current(run, repaired))
  expect_length(repaired$excluded_files, 0L)
  expect_equal(calculate_cards(repaired, cards)$results$value, c(1440, 1435))
  for (key in c("cross", "spell", "dose", "half"))
    expect_true(is.na(calculate_cards(repaired, grid_card(key, "MEDI", 1))$results$value[2]))
})

test_that("signed values, exact cutoffs, missing units and per-card eligibility survive edits", {
  b <- metrics_basis(grid_record())
  cards <- rbind(grid_card("minutes", "TEMP", -1.5),
    grid_card("minutes", "TEMP", -1.5, "between", 0, "M2"),
    grid_card("minutes", "MOVE", 0, "below", id = "M3"),
    grid_card("dose", "TEMP", id = "M4"), grid_card("mder", "MEDI", id = "M5"),
    grid_card("dose", "LUMINANCE", id = "M6"))
  run <- calculate_cards(b, name_cards(metric_spec_units(b, cards)))
  r <- subset(run$results, person == "A")
  expect_equal(r$value[1:3], c(720, 360, 720))
  expect_equal(r$recorded[1:3], rep(1080, 3))
  expect_equal(r$setting_unit[3], "unit not specified")
  expect_match(r$reason[4], "consecutive")
  expect_equal(r$value[5], 1)
  expect_equal(r$unit[4], "°C·h")
  expect_equal(r$unit[6], "cd·h/m²")
  expect_equal(r$value[6], 240)
  expect_equal(nrow(chart_model(run, "all", "M1", "M2")$points), 2)
  cards <- run$specs
  cards$setting[2] <- -1
  expect_identical(cards_to_run(b, cards, run), "M2")
  changed <- combine_cards(cards, run, calculate_cards(b, cards[2, ]))
  expect_equal(changed$results$value[changed$results$instance == "M2"], c(0, 0))
  expect_identical(cards_to_run(b, cards, changed), character())
  b$minimum <- 76
  expect_true(all(calculate_cards(b, cards[1, ])$results$status == "Excluded"))
})
