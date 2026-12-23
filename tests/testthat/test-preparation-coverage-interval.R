coverage_interval_data <- function() {
  data.frame(Id = rep(c("A", "B"), each = 4),
    Datetime = as.POSIXct("2026-01-05", tz = "UTC") + rep(c(0, 60, 120, 180), 2),
    MEDI = rep(c(1, NA, 3, 4), 2), original = seq_len(8))
}

coverage_interval_record <- function() {
  raw <- coverage_interval_data()
  raw$MEDI <- 1
  new_dataset_record(raw, "Interval fixture", new_source_manifest("synthetic"),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
}

test_that("manual interval settings are explicit, versioned and serializable", {
  record <- coverage_interval_record(); context <- m8_context(record)
  args <- list(variable = "MEDI", minimum = 50, basis = "observed_group")
  expect_identical(new_preparation_step("coverage", args, context)$parameters$mapping_version, 2L)
  for (bad in list(NULL, NA_real_, Inf, 0, -1, "60", c(1, 2))) {
    invalid <- args; invalid["epoch_seconds"] <- list(bad)
    expect_error(new_preparation_step("coverage", invalid, context), "sampling interval")
  }
  args$epoch_seconds <- 30
  step <- new_preparation_step("coverage", args, context)
  expect_identical(step$parameters$mapping_version, 4L)
  expect_identical(unserialize(serialize(step, NULL)), step)
  step$parameters$mapping_version <- 2L
  expect_error(validate_preparation_recipe(new_recipe(list(step)), context), "version 4")
  step$parameters$mapping_version <- 4L
  step$parameters$arguments$epoch_seconds <- NULL
  expect_error(validate_preparation_recipe(new_recipe(list(step)), context), "version 4")
})

test_that("manual row durations preserve threshold equality and original rows", {
  raw <- coverage_interval_data(); grouped <- dplyr::group_by(raw, Id)
  context <- list(rows = nrow(raw), identity_columns = "Id")
  base <- list(variable = "MEDI", basis = "observed_group", epoch_seconds = 60)
  cases <- list(
    c(base, list(minimum = 75)),
    c(base, list(threshold = 3, mode = "available_duration", unit = "minutes")),
    c(base, list(threshold = 1, mode = "missing_duration", unit = "minutes")))
  for (args in cases) {
    value <- preparation_filter_coverage(grouped, args, context, 4L, details = TRUE)
    expect_identical(value$data, grouped)
    expect_equal(value$note$coverage$`Coverage (%)`, c(75, 75))
    expect_equal(value$note$passed, 2)
    if (is.null(args$mode)) args$minimum <- 75.01 else if (args$mode == "available_duration")
      args$threshold <- 3.01 else args$threshold <- .99
    expect_equal(nrow(preparation_filter_coverage(grouped, args, context, 4L)), 0L)
  }
  args <- cases[[2L]]; args$epoch_seconds <- 30
  expect_equal(nrow(preparation_filter_coverage(grouped, args, context, 4L)), 0L)
  # Inference remains 60 seconds; the manual override never changes timestamps.
  args$epoch_seconds <- NULL
  expect_identical(preparation_filter_coverage(grouped, args, context, 3L), grouped)
})

test_that("manual gap filling and daily subdivision agree with automatic at the same interval", {
  raw <- coverage_interval_data()
  raw$Datetime[5:8] <- raw$Datetime[5:8] + 86400
  raw$Id <- "A"
  raw <- dplyr::group_by(raw, Id)
  context <- list(rows = nrow(raw), identity_columns = "Id")
  for (basis in c("full_day", "observed_span", "full_group", "observed_group")) {
    for (mode in c("percentage", "available_duration", "missing_duration")) {
      args <- if (mode == "percentage") list(variable="MEDI", minimum=50, basis=basis) else
        list(variable="MEDI", threshold=2, basis=basis, mode=mode, unit="minutes")
      automatic <- suppressMessages(preparation_filter_coverage(raw, args, context,
        if (mode == "percentage") 2L else 3L, details=TRUE))
      args$epoch_seconds <- 60
      manual <- suppressMessages(preparation_filter_coverage(raw, args, context, 4L, details=TRUE))
      expect_identical(manual$data, automatic$data)
      expect_equal(manual$note$coverage$`Coverage (%)`, automatic$note$coverage$`Coverage (%)`)
      expect_equal(manual$note$coverage$`Available hours`, automatic$note$coverage$`Available hours`)
      expect_equal(manual$note$coverage$`Missing hours`, automatic$note$coverage$`Missing hours`)
    }
  }
})

test_that("manual singletons are unevaluable in every basis and tiny grids are bounded", {
  raw <- coverage_interval_data()[1, ]; context <- list(rows = 1L, identity_columns = "Id")
  args <- list(variable="MEDI", minimum=1, basis="full_day", epoch_seconds=60)
  for (basis in c("full_day", "full_group", "observed_span", "observed_group")) {
    args$basis <- basis
    result <- preparation_filter_coverage(raw, args, context, 4L, details=TRUE)
    expect_equal(nrow(result$data), 0L)
    expect_true(is.na(result$note$coverage$`Coverage (%)`))
    expect_identical(result$note$coverage$Result, "Remove (unevaluable)")
  }
  raw <- coverage_interval_data()[1:4, ]
  args$basis <- "full_day"; args$epoch_seconds <- .001
  expect_error(preparation_filter_coverage(raw, args, context, 4L), "too many temporary rows")
  args$basis <- "observed_group"; args$epoch_seconds <- .Machine$double.xmax
  expect_error(preparation_filter_coverage(raw, args, context, 4L), "too large")
})

test_that("manual coverage keeps LightLogR NA and duplicate row semantics", {
  raw <- coverage_interval_data()[1:4, ]; raw$MEDI <- c(Inf, NA, -Inf, 1)
  raw <- rbind(raw, raw[1, ])
  args <- list(variable="MEDI", minimum=80, basis="observed_group", epoch_seconds=60)
  result <- preparation_filter_coverage(raw, args, list(rows=nrow(raw)), 4L, details=TRUE)
  expect_identical(result$data, raw)
  expect_equal(result$note$coverage$`Available hours`, 4/60)
  expect_equal(result$note$coverage$`Coverage (%)`, 80)
})

test_that("Coverage form round-trips automatic and manual settings through Save and Apply", {
  record <- shiny::reactiveVal(coverage_interval_record())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers=0), start_workers=FALSE)
  on.exit(runtime$cleanup(), add=TRUE)
  shiny::testServer(prepare_server, args=list(dataset=shiny::reactive(record()), runtime=runtime,
    on_commit=m8_commit(record), flow=TRUE), {
    result <- session$getReturned()
    m8_wait(session, function() !is.null(result$context()))
    m8_set_form(session, result$context(), "coverage", coverage_basis="observed_group",
      coverage_interval="manual", coverage_epoch=30)
    session$setInputs(save_step=1L)
    m8_wait(session, function() !is.null(result$preview()))
    expect_identical(recipe()$steps[[1L]]$parameters$arguments$epoch_seconds, 30)
    session$setInputs(displayed_preview = preview()$display_id, apply_preview = preview()$display_id, apply = 1L)
    m8_wait(session, function() record()$revision == 1L && !is.null(result$context()))
    expect_equal(record()$recipe$steps[[1L]]$parameters$arguments$epoch_seconds, 30)
    session$setInputs(selected_step=recipe()$steps[[1L]]$id, edit=1L)
    session$flushReact()
    expect_identical(form_base()$coverage_interval, "manual")
    expect_equal(form_base()$coverage_epoch, 30)
  })
})
