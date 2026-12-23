temporal_record <- function(datetime) {
  data <- m1_fixture_data()
  data$Datetime <- datetime
  new_dataset_record(
    data, "Temporal fixture", new_source_manifest("fixture"),
    analysis_settings = list(primary_variable = "MEDI")
  )
}

test_that("a column called Datetime alone cannot enable time-series analysis", {
  cases <- list(
    as.Date("2026-01-01") + 0:2,
    structure(c(60, 120, 180), units = "secs", class = c("hms", "difftime")),
    rep("08:00:00+02:00", 3L),
    structure(m1_fixture_data()$Datetime, tzone = "")
  )
  for (value in cases) {
    record <- temporal_record(value)
    raw <- dataset_raw_data(record)
    inventory <- dataset_record_inventory(record)
    expect_identical(raw$Datetime, value)
    expect_equal(inventory$rows, 3L)
    expect_true(is.na(inventory$datetime_timezone))
    expect_true(is.na(inventory$span_start_utc))
    expect_true(is.na(inventory$span_end_utc))
    expect_true(is.na(inventory$sampling_seconds))
    expect_error(dashboard_dataset_snapshot(record), class = "llw_validation_error")
    expect_error(preparation_context(record, raw), class = "llw_validation_error")
    expect_error(visualization_basis(record), class = "llw_grouping_error")
    expect_error(summary_basis(record), class = "llw_grouping_error")
  }
})

test_that("date-only data stay inspectable and daily coverage requires a timeline", {
  record <- temporal_record(as.Date("2026-01-01") + 0:2)
  records <- stats::setNames(list(record), record$id)
  shiny::testServer(
    datasetManagerServer,
    args = list(
      datasets = shiny::reactiveVal(records),
      selected_dataset_id = shiny::reactiveVal(record$id)
    ),
    {
      session$setInputs(explore_metadata = 0)
      expect_match(output$selected_summary$html, dataset_timestamp_requirement(), fixed = TRUE)
      session$setInputs(explore_metadata = 1)
      expect_identical(session$getReturned()$event()$type, "open_metadata")
    }
  )
  selected <- shiny::reactiveVal(record)
  shiny::testServer(
    datasetDashboardServer,
    args = list(
      dataset = selected, active_panel = shiny::reactiveVal("dashboard"),
      on_daily_coverage = function(...) fail("Coverage applied to date-only data")
    ),
    {
      session$flushReact()
      expect_null(session$getReturned()$ready()$dataset_id)
      expect_match(output$dashboard_error$html, dataset_timestamp_requirement(), fixed = TRUE)
      expect_null(output$daily_policy)
      instants <- m4_record("Timed", timezone = "Europe/Berlin")
      selected(instants)
      session$flushReact()
      expect_identical(session$getReturned()$ready()$dataset_id, instants$id)
      expect_match(output$daily_policy$html, "Apply coverage rule")
    }
  )
})

test_that("time-series views use the primary timeline and retain other timestamp zones", {
  record <- m4_record("Timed", timezone = "Europe/Berlin")
  snapshot <- dashboard_dataset_snapshot(record)
  data <- snapshot$raw_data
  expect_identical(dataset_record_inventory(record)$datetime_timezone, "Europe/Berlin")
  expect_identical(snapshot$display_timezone, "Europe/Berlin")
  expect_identical(preparation_context(record, data)$timezone, "Europe/Berlin")
  expect_identical(visualization_basis(record)$zone, "Europe/Berlin")
  expect_identical(summary_basis(record)$zone, "Europe/Berlin")

  data$Diary <- lubridate::with_tz(data$Datetime, "Asia/Tokyo")
  table <- dashboard_datatable(data, "Mixed times", display_timezone = "Europe/Berlin")
  expect_identical(table$x$data$Diary, data$Diary)
  renderers <- vapply(table$x$options$columnDefs, function(def) {
    as.character(def$render %||% "")
  }, character(1))
  expect_true(any(grepl("Asia/Tokyo", renderers, fixed = TRUE)))
  expect_true(any(grepl("Europe/Berlin", renderers, fixed = TRUE)))
})
