# Small edge cases for validation. Compare the models on local recordings separately.
response_fixture <- function() {
  raw <- data.frame(Id = rep(c("first", "second"), each = 48),
    Datetime = as.POSIXct("2025-01-03", tz = "UTC") + rep(0:47 * 3600, 2),
    MEDI = 0, LIGHT = 0, TEMP = 20)
  new_dataset_record(raw, "Response input checks", new_source_manifest("test", source_timezone = "UTC"),
    factual_metadata = list(variables = list(
      MEDI = list(unit = "lx"), LIGHT = list(unit = "lux"), TEMP = list(unit = "°C"))),
    analysis_settings = list(primary_variable = "MEDI", daily_coverage_percent = 50,
      initial_grouping = new_grouping_spec("participant")))
}
response_test_card <- function(first = "MEDI", second = "LIGHT", time = "23:00", date = "2025-01-03") {
  card_spec("M1", "nvrc", "", 0, "pair", "default", "MEDI", "default",
    first, second, field = "bias", sleep_onset = time, reference_day = date)
}

test_that("a missing or incompatible input is local to the response card", {
  b <- metrics_basis(response_fixture())
  check <- function(...) response_inputs(b, response_test_card(...))
  expect_null(check())
  expect_match(check(""), "melanopic EDI")
  expect_match(check(second = "absent"), "photopic illuminance")
  expect_match(check("LIGHT", "MEDI"), "Check LIGHT")
  expect_match(check("MEDI", "MEDI"), "different")
  expect_match(check(second = "TEMP"), "needs lx")
  expect_match(check(time = ""), "HH:MM")
  expect_match(check(time = "24:00"), "HH:MM")
  expect_match(check(time = "22:74"), "HH:MM")
  expect_match(check(date = ""), "reference date")
  single <- card_spec("M2", "recorded", "", 0, "shared", "shared", "MEDI", "default")
  cc <- name_cards(metric_spec_units(b, rbind(response_test_card(second = ""), single)))
  run <- combine_cards(cc, NULL, calculate_cards(b, cc))
  expect_true(all(is.na(run$results$value[run$results$instance == "M1"])))
  expect_true(all(is.finite(run$results$value[run$results$instance == "M2"])))
  expect_length(cards_to_run(b, cc, run), 0)
  cc$sleep_onset[1] <- "19:35"
  expect_identical(cards_to_run(b, cc, run), "M1")
  cc$sleep_onset[1] <- "23:00"
  cc$reference_day[1] <- "2025-01-04"
  expect_identical(cards_to_run(b, cc, run), "M1")
})

test_that("reference uses the same series at each time and never borrows another participant", {
  b <- metrics_basis(response_fixture())
  s <- response_test_card()
  s$daily <- TRUE
  rows <- response_rows(b, s)
  expect_null(response_day_issue(rows[25:48, ], s))
  expect_match(response_day_issue(rows[1:24, ], s), "Reference date")
  expect_identical(rows$ref_index[25:48], 1:24)
  expect_identical(rows$ref_index[73:96], 49:72)
  # A measured zero is usable, a missing or negative input is not.
  b$source$data$LIGHT[1] <- NA_real_
  b$source$data$MEDI[2] <- -1
  missing <- response_rows(b, s)
  expect_match(response_day_issue(missing[1:24, ], s), "MEDI 1, LIGHT 1")
  expect_match(response_day_issue(missing[25:48, ], s), "Reference 2025")
  expect_null(response_day_issue(missing[73:96, ], s))
  b$source$data$is.implicit[74] <- TRUE
  gap <- response_rows(b, s)
  expect_match(response_day_issue(gap[73:96, ], s), "full day")
  b$source$data$Datetime[26] <- b$source$data$Datetime[25]
  expect_match(response_day_issue(response_rows(b, s)[25:48, ], s), "sampling interval")
  rows$epoch <- 7
  expect_match(response_day_issue(rows[25:48, ], s), "divide")
})

test_that("older projects migrate ordinary cards and keep the original grouping", {
  rec <- response_fixture()
  b <- metrics_basis(rec)
  specs <- name_cards(metric_spec_units(b, card_spec("M1", "recorded", "", 0,
    "shared", "shared", "MEDI", "default")))
  cfg <- project_cards(combine_cards(specs, NULL, calculate_cards(b, specs)))
  old <- cfg
  old$cards$registry <- "m12.5.3"
  old$cards$sleep_onset <- old$cards$reference_day <- NULL
  expect_identical(validate_project_analysis(rec, project_analysis(metrics = old))$metrics, cfg)
  cfg$cards$reference_day <- "bad-date"
  expect_error(check_project_cards(rec, cfg))
})

test_that("the coverage note distinguishes response and other cards", {
  expect_match(coverage_rule(80, "nvrd"), "complete 24-hour days")
  expect_false(grepl("80%", coverage_rule(80, c("nvrd", "nvrc"))))
  mixed <- coverage_rule(80, c("recorded", "nvrc"))
  expect_match(mixed, "paired readings")
  expect_match(mixed, "80% Dashboard minimum")
  expect_identical(coverage_rule(80, "recorded"), "Minimum daily coverage 80%")
  note <- data.frame(reason = c("Missing or negative values", "Reference 2025-01-03 needs a full day"),
    status = "Insufficient")
  expect_match(response_unavailable(note), "Choose another complete reference date")
})

test_that("history follows consecutive pairs within the same recording and applied group", {
  b <- metrics_basis(response_fixture())
  s <- response_test_card()
  s$field <- "peak"
  s$daily <- TRUE
  s$reference_day <- ""
  groups <- metric_groups(b$main, s)
  expect_true(s$across_days)
  expect_true("local_date" %in% groups$keys)
  p <- metric_partition(b, groups)
  rows <- response_rows(b, s)
  series <- function(x = rows, spec = s, part = p)
    response_series(x, spec, part, response_curve)
  expect_equal(series()$history_index[c(1, 25, 49, 73)], c(1L, 1L, 49L, 49L))
  reset <- s
  reset$across_days <- FALSE
  expect_equal(series(spec = reset)$history_index[c(1, 25, 49, 73)], c(1L, 25L, 49L, 73L))
  other <- p
  other$scope <- as.character(seq_along(other$rows))
  expect_equal(series(part = other)$history_index[25], 25L)
  file <- rows
  file$file[25:48] <- "other"
  expect_equal(series(file)$history_index[25], 25L)
  # A masked sample and a removed timestamp both end a run. A partial
  # evening can still condition the next full day, even at 100% minimum.
  b$minimum <- 100
  b$source$data$is.implicit[18] <- TRUE
  b$source$data$LIGHT[67] <- NA_real_
  gaps <- series(response_rows(b, s))
  expect_true(all(!gaps$pass[1:24]))
  expect_true(all(is.na(gaps$response[c(18, 67)])))
  expect_equal(gaps$history_index[c(25, 73)], c(19L, 68L))
  expect_null(response_day_issue(gaps[25:48, ], s))
  cut <- rows
  cut$Datetime[1:18] <- cut$Datetime[1:18] - 3600
  expect_equal(series(cut)$history_index[25], 19L)
  b$main <- new_grouping_spec(c("participant", "local_date"))
  expect_false(metric_spec_units(b, s)$across_days)
})

test_that("the midnight rule is a calculation input and replays from a saved project", {
  rec <- response_fixture()
  b <- metrics_basis(rec)
  specs <- name_cards(metric_spec_units(b, response_test_card()))
  run <- combine_cards(specs, NULL, calculate_cards(b, specs))
  expect_true(project_cards(run)$cards$across_days)
  expect_length(cards_to_run(b, specs, run), 0)
  specs$across_days <- FALSE
  expect_identical(cards_to_run(b, specs, run), "M1")
  split <- combine_cards(specs, NULL, calculate_cards(b, specs))
  saved <- project_cards(split)
  expect_false(saved$cards$across_days)
  expect_invisible(check_project_cards(rec, saved))
  expect_equal(run$results$related[[2]]$first_index, 1L)
  expect_equal(split$results$related[[2]]$first_index, 25L)
})
