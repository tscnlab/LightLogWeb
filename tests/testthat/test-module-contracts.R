test_that("dataset manager returns explicit stable-ID events", {
  first <- m1_record("First")
  second <- m1_record("Second")
  records <- stats::setNames(list(first, second), c(first$id, second$id))
  datasets <- shiny::reactiveVal(records)
  selected <- shiny::reactiveVal(first$id)

  shiny::testServer(
    datasetManagerServer,
    args = list(datasets = datasets, selected_dataset_id = selected),
    {
      returned <- session$getReturned()
      session$setInputs(
        import_newdata = 0,
        example_key = "sample",
        load_example = 0,
        append_datasets = 0,
        explore_metadata = 0,
        duplicate_dataset = 0,
        duplicate_dataset_real = 0,
        reset_dataset_real = 0,
        dataset_select = first$id,
        rename_dataset_real = 0,
        delete_dataset_real = 0
      )
      session$flushReact()
      summary_html <- paste(
        as.character(output$selected_summary),
        collapse = ""
      )
      expect_match(summary_html, "Primary: MEDI", fixed = TRUE)
      expect_match(summary_html, "unit not specified", fixed = TRUE)
      expect_match(summary_html, "participant IDs linked", fixed = TRUE)
      expect_match(summary_html, "Primary label and unit", fixed = TRUE)
      session$setInputs(import_newdata = 1)
      expect_identical(returned$event()$type, "open_import")

      session$setInputs(load_example = 1)
      expect_identical(returned$event()$type, "load_example")
      expect_identical(returned$event()$value, "sample")

      session$setInputs(append_datasets = 1)
      expect_identical(returned$event()$type, "open_append")

      session$setInputs(explore_metadata = 1)
      expect_identical(returned$event()$type, "open_metadata")
      expect_identical(returned$event()$dataset_id, first$id)

      session$setInputs(dataset_select = second$id)
      expect_identical(returned$event()$type, "select")
      expect_identical(returned$event()$dataset_id, second$id)

      session$setInputs(rename_name = " second ", rename_dataset_real = 1)
      expect_false(identical(returned$event()$type, "rename"))

      session$setInputs(rename_name = "Renamed", rename_dataset_real = 2)
      expect_identical(returned$event()$type, "rename")
      expect_identical(returned$event()$dataset_id, first$id)
      expect_identical(returned$event()$value, "Renamed")

      session$setInputs(duplicate_dataset = 1)
      expect_identical(returned$event()$type, "rename")

      session$setInputs(
        duplicate_name = " FIRST ",
        duplicate_dataset_real = 1
      )
      expect_identical(returned$event()$type, "rename")

      session$setInputs(
        duplicate_name = "First independent copy",
        duplicate_dataset_real = 2
      )
      expect_identical(returned$event()$type, "duplicate")
      expect_identical(returned$event()$dataset_id, first$id)
      expect_identical(returned$event()$value, "First independent copy")

      # An unprompted or stale confirmation cannot act on a different record.
      session$setInputs(reset_dataset_real = 1)
      expect_identical(returned$event()$type, "duplicate")
      session$setInputs(reset_dataset = 1)
      selected(second$id)
      session$setInputs(reset_dataset_real = 2)
      expect_identical(returned$event()$type, "duplicate")
      selected(first$id)
      session$setInputs(reset_dataset = 2)
      session$setInputs(reset_dataset_real = 3)
      expect_identical(returned$event()$type, "reset")
      expect_identical(returned$event()$dataset_id, first$id)

      session$setInputs(delete_dataset_real = 1)
      expect_identical(returned$event()$type, "reset")
      session$setInputs(delete_dataset = 1)
      session$setInputs(delete_dataset_real = 2)
      expect_identical(returned$event()$type, "remove")
      expect_identical(returned$event()$dataset_id, first$id)
    }
  )
})

test_that("dataset manager keeps one stable selector across record updates", {
  first <- m1_record("First")
  second <- m1_record("Second")
  appended <- m1_record("Appended")
  records <- shiny::reactiveVal(list())
  selected <- shiny::reactiveVal(NULL)

  shiny::testServer(
    datasetManagerServer,
    args = list(datasets = records, selected_dataset_id = selected),
    {
      returned <- session$getReturned()
      session$flushReact()
      expect_null(returned$event())
      expect_length(returned$resync_selection(), 0L)
      session$flushReact()

      current <- stats::setNames(list(first), first$id)
      records(current)
      selected(first$id)
      session$flushReact()
      expect_identical(returned$resync_selection(), first$id)
      session$flushReact()
      expect_null(returned$event())

      current[[second$id]] <- second
      records(current)
      session$flushReact()
      expect_identical(returned$resync_selection(), first$id)
      session$flushReact()
      expect_null(returned$event())

      current[[appended$id]] <- appended
      records(current)
      selected(appended$id)
      session$flushReact()
      expect_identical(returned$resync_selection(), appended$id)
      session$flushReact()
      expect_null(returned$event())

      session$setInputs(dataset_select = first$id)
      first_choice <- returned$event()
      expect_identical(first_choice$type, "select")
      expect_identical(first_choice$dataset_id, first$id)

      session$flushReact()
      returned$resync_selection()
      session$flushReact()
      expect_identical(returned$event()$id, first_choice$id)
      expect_identical(returned$resync_selection(), appended$id)
      session$flushReact()

      selected(first$id)
      session$flushReact()
      session$setInputs(dataset_select = first$id)
      session$flushReact()
      expect_identical(returned$event()$id, first_choice$id)
      expect_identical(returned$resync_selection(), first$id)
      session$flushReact()

      session$setInputs(dataset_select = second$id)
      failed_choice <- returned$event()
      expect_identical(failed_choice$dataset_id, second$id)
      expect_false(identical(failed_choice$id, first_choice$id))

      returned$resync_selection()
      session$flushReact()
      session$setInputs(dataset_select = first$id)
      session$flushReact()
      expect_identical(returned$event()$id, failed_choice$id)
      expect_identical(returned$resync_selection(), first$id)
      session$flushReact()

      session$setInputs(dataset_select = appended$id)
      stale_choice <- returned$event()
      expect_identical(stale_choice$dataset_id, appended$id)
      current[[appended$id]] <- NULL
      records(current)
      selected(first$id)
      session$flushReact()
      session$setInputs(dataset_select = appended$id)
      session$flushReact()
      expect_identical(returned$event()$id, stale_choice$id)
      expect_identical(returned$resync_selection(), first$id)
      session$flushReact()

      current[[first$id]]$display_name <- "First renamed"
      records(current)
      session$flushReact()
      expect_identical(returned$event()$id, stale_choice$id)
      expect_identical(returned$resync_selection(), first$id)
    }
  )
})

test_that("append module returns a new record only after a current safe preview", {
  records <- m4_records()
  ids <- names(records)
  datasets <- shiny::reactiveVal(records)
  selected <- shiny::reactiveVal(ids[[1L]])
  original_checksums <- vapply(records, `[[`, character(1), "raw_checksum")
  scheduled <- list()
  scheduler <- function(callback) {
    scheduled[[length(scheduled) + 1L]] <<- callback
    invisible(NULL)
  }
  run_next <- function() {
    stopifnot(length(scheduled) > 0L)
    callback <- scheduled[[1L]]
    scheduled <<- scheduled[-1L]
    callback()
    invisible(NULL)
  }

  shiny::testServer(
    append_merge_server,
    args = list(
      datasets = datasets,
      selected_dataset_id = selected,
      action_scheduler = scheduler
    ),
    {
      returned <- session$getReturned()
      values <- list(
        source_ids = ids,
        participant_policy = "prefix_source",
        measurement_strategy = "separate",
        display_name = "Module append",
        preview = 0,
        apply = 0
      )
      values[[append_mapping_input_id(ids[[1L]], "participant")]] <- "Id"
      values[[append_mapping_input_id(ids[[1L]], "datetime")]] <- "Datetime"
      values[[append_mapping_input_id(ids[[1L]], "measurement")]] <- "MEDI"
      values[[append_mapping_input_id(ids[[1L]], "measurement_target")]] <-
        "first_MEDI"
      values[[append_mapping_input_id(ids[[1L]], "prefix")]] <- "A"
      values[[append_mapping_input_id(ids[[1L]], "optional")]] <- character()
      values[[append_mapping_input_id(ids[[2L]], "participant")]] <-
        "Participant"
      values[[append_mapping_input_id(ids[[2L]], "datetime")]] <- "LocalTime"
      values[[append_mapping_input_id(ids[[2L]], "measurement")]] <-
        "LightValue"
      values[[append_mapping_input_id(ids[[2L]], "measurement_target")]] <-
        "second_light"
      values[[append_mapping_input_id(ids[[2L]], "prefix")]] <- "B"
      values[[append_mapping_input_id(ids[[2L]], "optional")]] <- character()
      do.call(session$setInputs, values)
      session$flushReact()

      expect_null(returned$add_dataset())
      session$setInputs(preview = 1)
      session$flushReact()
      expect_identical(returned$action_state(), "preview")
      expect_identical(length(scheduled), 1L)
      expect_match(
        paste(as.character(output$preview_status), collapse = ""),
        "Building append preview",
        fixed = TRUE
      )
      session$setInputs(preview = 2)
      session$flushReact()
      expect_identical(length(scheduled), 1L)
      run_next()
      session$flushReact()
      expect_null(returned$action_state())
      expect_s3_class(returned$preview(), "llw_append_preview")
      expect_true(returned$preview()$can_apply)
      expect_true(returned$is_current())
      expect_null(returned$add_dataset())

      updated <- records
      updated[[1L]] <- m7_overlay_edit(records[[1L]], "unit", "klx")
      controls <- lapply(
        c("source_selector", "identity_controls", "mapping_controls"),
        function(name) output[[name]]
      )
      cached <- returned$cache_stats()
      testthat::with_mocked_bindings(
        {
          datasets(updated)
          session$flushReact()
          expect_identical(
            lapply(
              c("source_selector", "identity_controls", "mapping_controls"),
              function(name) output[[name]]
            ),
            controls
          )
          expect_identical(
            returned$cache_stats()$contracts$builds,
            cached$contracts$builds
          )
          expect_identical(
            returned$cache_stats()$profiles$builds,
            cached$profiles$builds
          )
          expect_identical(input$source_ids, ids)
          expect_identical(
            input[[append_mapping_input_id(ids[[1L]], "measurement_target")]],
            "first_MEDI"
          )
          expect_false(returned$is_current())
        },
        unserialize = function(...) stop("warm append decoded measurements"),
        .package = "base"
      )

      session$setInputs(display_name = "Changed after preview")
      session$flushReact()
      expect_false(returned$is_current())

      session$setInputs(apply = 1)
      session$flushReact()
      # Reject stale clicks before even scheduling a create operation.
      expect_length(scheduled, 0L)
      expect_null(returned$action_state())
      expect_null(returned$add_dataset())

      session$setInputs(display_name = "Module append", preview = 3)
      session$flushReact()
      expect_identical(returned$action_state(), "preview")
      run_next()
      session$flushReact()
      expect_true(returned$is_current())

      session$setInputs(apply = 2)
      session$flushReact()
      expect_identical(returned$action_state(), "create")
      expect_identical(length(scheduled), 1L)
      session$setInputs(apply = 3)
      session$flushReact()
      expect_identical(length(scheduled), 1L)
      run_next()
      session$flushReact()
      expect_null(returned$action_state())
      result <- returned$add_dataset()
      expect_s3_class(result, "llw_dataset_record")
      expect_identical(result$source_manifest$source_type, "append_merge")
      expect_identical(
        metadata_resolve_variable(result, "first_MEDI")$unit,
        "klx"
      )
      expect_equal(nrow(dataset_raw_data(result)), 6L)
      expect_null(returned$preview())
      expect_identical(
        vapply(datasets(), `[[`, character(1), "raw_checksum"),
        original_checksums
      )

      session$setInputs(apply = 4)
      session$flushReact()
      # The consumed preview cannot schedule a second create.
      expect_null(returned$action_state())
      expect_length(scheduled, 0L)
      expect_identical(returned$add_dataset()$id, result$id)
    }
  )
})

test_that("dataset and append UIs expose ready examples and a guided append", {
  sidebar_html <- htmltools::renderTags(
    datasetSidebarUI("datasets", c("Small example" = "sample"))
  )$html
  append_html <- htmltools::renderTags(append_merge_ui("append"))$html

  expect_match(sidebar_html, "Ready-to-use example", fixed = TRUE)
  expect_match(sidebar_html, "Start new import", fixed = TRUE)
  expect_match(sidebar_html, "Append datasets", fixed = TRUE)
  expect_identical(
    stringr::str_count(sidebar_html, 'id="datasets-dataset_select"'),
    1L
  )
  expect_match(sidebar_html, "datasets-dataset_empty", fixed = TRUE)
  expect_false(grepl("datasets-dataset_list", sidebar_html, fixed = TRUE))
  expect_match(append_html, "llw-append-wizard", fixed = TRUE)
  expect_false(grepl(
    "Within-source duplicate policy",
    append_html,
    fixed = TRUE
  ))
  expect_match(append_html, "measurement_strategy_control", fixed = TRUE)
  expect_match(append_html, "leaves every source unchanged", fixed = TRUE)

  stepper_html <- htmltools::renderTags(
    append_wizard_stepper(NS("append"), "sources")
  )$html
  expect_match(stepper_html, "Sources &amp; IDs", fixed = TRUE)
  expect_match(stepper_html, "Time &amp; measurements", fixed = TRUE)
  expect_match(stepper_html, "Output time", fixed = TRUE)
  expect_match(stepper_html, "Review &amp; create", fixed = TRUE)

  preserve_html <- htmltools::renderTags(
    append_id_policy_detail_ui(NS("append"), "preserve")
  )$html
  expect_match(preserve_html, "IDs and timestamps overlap", fixed = TRUE)
  expect_match(preserve_html, "regular `Source`", fixed = TRUE)

  prefixed_html <- htmltools::renderTags(
    append_id_policy_detail_ui(NS("append"), "prefix_source")
  )$html
  expect_false(grepl("overlap_policy", prefixed_html, fixed = TRUE))
})

test_that("dataset-name conflicts have a reusable non-destructive dialog", {
  condition <- tryCatch(
    assert_dataset_display_name_available(
      " exposure STUDY ",
      "Exposure study"
    ),
    error = identity
  )

  expect_s3_class(condition, "llw_dataset_name_conflict_error")
  dialog_html <- htmltools::renderTags(
    dataset_name_conflict_dialog(condition)
  )$html
  expect_match(dialog_html, "Dataset name already in use", fixed = TRUE)
  expect_match(dialog_html, "No dataset was added or replaced", fixed = TRUE)
  expect_match(dialog_html, "New dataset name", fixed = TRUE)
  expect_match(dialog_html, "Use different name", fixed = TRUE)
})

test_that("dashboard communicates its empty-state action through an event", {
  dataset <- shiny::reactiveVal(NULL)
  panel <- shiny::reactiveVal("dashboard")

  shiny::testServer(
    datasetDashboardServer,
    args = list(dataset = dataset, active_panel = panel),
    {
      returned <- session$getReturned()
      session$setInputs(to_import = 0)
      session$setInputs(to_import = 1)
      expect_identical(returned$event()$type, "open_import")

      dataset(m1_record())
      session$flushReact()
      expect_identical(output$raw_rows, "3")
      expect_identical(output$prepared_rows, "3")
    }
  )
})

test_that("import validation failures are returned as recoverable task state", {
  runtime <- new_session_runtime(
    resolve_runtime_profile("hosted", workers = 0),
    session = NULL
  )
  on.exit(runtime$cleanup(), add = TRUE)

  shiny::testServer(
    importServer,
    args = list(runtime = runtime, color_mode = shiny::reactive("light")),
    {
      returned <- session$getReturned()
      expect_type(returned$open_import, "closure")
      session$setInputs(
        device = "",
        tz = "UTC",
        dataset_name = "",
        id = "automated",
        not_before = as.Date("2001-01-01"),
        options = character(),
        version = "",
        import = 0
      )
      session$setInputs(import = 1)
      session$flushReact()

      expect_identical(returned$status()$state, "error")
      expect_s3_class(returned$error(), "llw_validation_error")
      expect_match(
        llw_public_message(returned$error()),
        "Choose files"
      )

      session$setInputs(import = 2)
      session$flushReact()
      expect_identical(returned$status()$state, "error")
    }
  )
})

test_that("import UI explains participant-ID mapping choices", {
  html <- htmltools::renderTags(
    importUI("import")
  )$html

  expect_match(
    html,
    "Use the complete filename stem (1 ID per file)",
    fixed = TRUE
  )
  expect_match(html, "An AI assistant (LLM)", fixed = TRUE)
  expect_match(html, "^([^_]+)", fixed = TRUE)
  expect_match(html, "([^_]+)$", fixed = TRUE)
  expect_match(html, "llw-tooltip-code", fixed = TRUE)
  expect_match(html, 'placement="top"', fixed = TRUE)
  expect_match(html, "fallbackPlacements&quot;:[]", fixed = TRUE)
  expect_match(html, "Numeric variables", fixed = TRUE)
  expect_false(grepl("Detailed data review", html, fixed = TRUE))
  expect_match(html, 'data-value="quality_checks"', fixed = TRUE)
  expect_match(html, 'data-value="numeric_variables"', fixed = TRUE)
  expect_match(html, 'data-value="participant_quality"', fixed = TRUE)
  expect_match(html, 'data-value="row_preview"', fixed = TRUE)
  expect_match(html, "Numeric variables and analysis focus", fixed = TRUE)
  expect_match(html, "Time points (rows)", fixed = TRUE)
  expect_match(html, "Missing time points (missing rows)", fixed = TRUE)
  expect_match(html, "llw-variable-review-table", fixed = TRUE)
  expect_match(html, "llw-participant-quality-table", fixed = TRUE)
  expect_match(html, "mx-auto mt-3", fixed = TRUE)
  expect_match(
    html,
    'data-bs-parent="#import-quality_details_accordion"',
    fixed = TRUE
  )
  expect_false(grepl(
    'data-bs-parent="#import-import_accordion"',
    html,
    fixed = TRUE
  ))
  expect_false(grepl("Analysis focus variable", html, fixed = TRUE))
})

test_that("raw import diagnostics pair color with an icon and text", {
  diagnostics <- data.frame(
    check = c("Identity", "Gaps", "Date range"),
    status = c("pass", "warning", "information"),
    value = c("Ready", "2", "2026-01-01"),
    detail = c("Complete", "Review", "Context"),
    stringsAsFactors = FALSE
  )
  html <- htmltools::renderTags(
    raw_import_diagnostics_table_ui(diagnostics)
  )$html

  expect_match(html, "llw-diagnostic-status--success", fixed = TRUE)
  expect_match(html, "llw-diagnostic-status--warning", fixed = TRUE)
  expect_match(html, "llw-diagnostic-status--information", fixed = TRUE)
  expect_match(html, "Pass", fixed = TRUE)
  expect_match(html, "Warning", fixed = TRUE)
  expect_match(html, "Info", fixed = TRUE)
  expect_match(html, "What this checks", fixed = TRUE)
  expect_match(html, "Before or during import", fixed = TRUE)
  expect_match(html, "After import", fixed = TRUE)
  expect_match(html, "Explain Gaps", fixed = TRUE)
  expect_match(html, "visually-hidden\">Explanation", fixed = TRUE)
  expect_equal(
    stringr::str_count(html, "llw-diagnostic-help"),
    nrow(diagnostics) + 1L
  )
})

test_that("variable review pairs eligibility color with an icon and text", {
  data <- m1_fixture_data()
  eligibility <- primary_variable_eligibility(data)
  profile <- raw_import_signal_profile(data, eligibility)
  review <- raw_import_variable_review(eligibility, profile)
  html <- htmltools::renderTags(
    raw_import_variable_review_table_ui(review)
  )$html

  expect_match(html, "Analysis focus", fixed = TRUE)
  expect_match(html, "llw-diagnostic-status--success", fixed = TRUE)
  expect_match(html, "llw-diagnostic-status--danger", fixed = TRUE)
  expect_match(html, "Eligible", fixed = TRUE)
  expect_match(html, "Not eligible", fixed = TRUE)
  expect_match(html, "Why unavailable", fixed = TRUE)
  expect_match(html, "Structural import column", fixed = TRUE)
})

test_that("eligible variables can be preselected from the review table", {
  data <- m1_fixture_data()
  data$Photopic <- c(1, 2, 3)
  eligibility <- primary_variable_eligibility(data)
  profile <- raw_import_signal_profile(data, eligibility)
  review <- raw_import_variable_review(eligibility, profile)
  eligible <- review$variable[review$eligible]
  expect_gte(length(eligible), 2L)

  html <- htmltools::renderTags(raw_import_variable_review_table_ui(
    review,
    selected_variable = eligible[[1L]],
    ns = identity
  ))$html

  expect_match(html, "Preselected", fixed = TRUE)
  expect_match(html, ">Select</span>", fixed = TRUE)
  expect_match(html, "llw-focus-select", fixed = TRUE)
  expect_match(html, "focus_variable_", fixed = TRUE)
  expect_match(html, "disabled=\"disabled\"", fixed = TRUE)
  expect_match(html, "Not eligible", fixed = TRUE)
})

test_that("raw import warning bullets explain meaning and later action", {
  html <- htmltools::renderTags(
    raw_import_warning_item_ui(
      "Implicit gaps are present; no timestamps or exposure values were imputed."
    )
  )$html

  expect_match(html, "What this means", fixed = TRUE)
  expect_match(html, "unobserved intervals", fixed = TRUE)
  expect_match(html, "What you can do later", fixed = TRUE)
  expect_match(html, "scientific method", fixed = TRUE)
  expect_match(html, "Explain this import warning", fixed = TRUE)
})

test_that("a valid raw import returns an explicit reviewed dataset event", {
  fixture <- m3_stage_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE, force = TRUE), add = TRUE)
  on.exit(unlink(fixture$source, force = TRUE), add = TRUE)
  runtime <- new_session_runtime(
    resolve_runtime_profile("hosted", workers = 0),
    session = NULL
  )
  on.exit(runtime$cleanup(), add = TRUE)
  upload <- data.frame(
    name = "P01_actlumus.txt",
    size = file.info(fixture$source)$size,
    type = "text/plain",
    datapath = fixture$source,
    stringsAsFactors = FALSE
  )

  shiny::testServer(
    importServer,
    args = list(runtime = runtime, color_mode = shiny::reactive("light")),
    {
      returned <- session$getReturned()
      session$setInputs(
        file = upload,
        device = "ActLumus",
        tz = "UTC",
        dataset_name = "Valid fixture",
        id = "automated",
        not_before = as.Date("2001-01-01"),
        options = character(),
        version = "default",
        import = 0,
        add_dataset = 0,
        add_variable = 0
      )
      session$setInputs(import = 1)
      flush_m1_promises(session, times = 40L)

      expect_true(returned$status()$state %in% c("complete", "warning"))
      expect_s3_class(returned$result(), "llw_raw_import_result")
      expect_identical(
        unique(as.character(returned$result()$data$Id)),
        "P01_actlumus"
      )
      expect_identical(returned$focus_variable(), "MEDI")
      eligibility <- returned$result()$eligibility
      alternative <- eligibility$variable[
        eligibility$eligible & eligibility$variable != "MEDI"
      ][[1L]]
      alternative_index <- match(alternative, eligibility$variable)
      focus_input <- stats::setNames(
        list(1L),
        raw_import_focus_input_id(alternative_index)
      )
      do.call(session$setInputs, focus_input)
      session$flushReact()
      expect_identical(returned$focus_variable(), alternative)
      expect_error(
        returned$add_dataset(),
        class = "shiny.silent.error"
      )

      session$setInputs(add_dataset = 1)
      session$flushReact()
      session$setInputs(variable = alternative, add_variable = 1)
      session$flushReact()
      value <- returned$add_dataset()
      expect_identical(value$name, "Valid fixture")
      expect_identical(value$variable, alternative)
      expect_s3_class(value$quality, "llw_raw_import_quality")
    }
  )
})

test_that("a malformed import can be corrected and retried in one module session", {
  malformed <- tempfile(fileext = ".txt")
  writeLines("not an ActLumus export", malformed, useBytes = TRUE)
  on.exit(unlink(malformed, force = TRUE), add = TRUE)
  valid <- m3_stage_fixture()
  on.exit(unlink(valid$root, recursive = TRUE, force = TRUE), add = TRUE)
  on.exit(unlink(valid$source, force = TRUE), add = TRUE)
  runtime <- new_session_runtime(
    resolve_runtime_profile("hosted", workers = 0),
    session = NULL
  )
  on.exit(runtime$cleanup(), add = TRUE)
  upload <- function(name, path) {
    data.frame(
      name = name,
      size = file.info(path)$size,
      type = "text/plain",
      datapath = path,
      stringsAsFactors = FALSE
    )
  }

  shiny::testServer(
    importServer,
    args = list(runtime = runtime, color_mode = shiny::reactive("light")),
    {
      returned <- session$getReturned()
      session$setInputs(
        file = upload("P01_bad.txt", malformed),
        device = "ActLumus",
        tz = "UTC",
        dataset_name = "Retry fixture",
        id = "automated",
        not_before = as.Date("2001-01-01"),
        options = character(),
        version = "default",
        import = 0,
        add_dataset = 0,
        add_variable = 0
      )
      session$setInputs(import = 1)
      flush_m1_promises(session, times = 40L)

      expect_identical(returned$status()$state, "error")
      expect_s3_class(returned$error(), "llw_import_error")
      expect_match(llw_public_message(returned$error()), "could not parse")

      session$setInputs(file = upload("P01_actlumus.txt", valid$source))
      session$setInputs(import = 2)
      flush_m1_promises(session, times = 40L)

      expect_true(returned$status()$state %in% c("complete", "warning"))
      expect_s3_class(returned$result(), "llw_raw_import_result")
      expect_error(
        returned$add_dataset(),
        class = "shiny.silent.error"
      )
      session$setInputs(add_dataset = 1)
      session$flushReact()
      session$setInputs(variable = "MEDI", add_variable = 1)
      session$flushReact()
      expect_identical(returned$add_dataset()$name, "Retry fixture")
      expect_identical(returned$add_dataset()$variable, "MEDI")
    }
  )
})
