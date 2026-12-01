test_that("variable impact counts real columns at every step and for the whole recipe", {
  source(testthat::test_path("fixtures", "milestone-9-columns.R"), local = TRUE)
  r <- m9_column_fixture(); raw <- unserialize(r$raw_payload); ctx <- m8_context(r)
  field <- Filter(function(x) x$field == "cohort", ctx$metadata_columns$fields)[[1L]]
  steps <- list(
    new_preparation_step("select_variables", list(mode = "necessary", columns = character()), ctx),
    new_preparation_step("add_photoperiod", list(method = "metadata", latitude = NA_real_, longitude = NA_real_, solar_depression = 6, prefix = ""), ctx),
    new_preparation_step("add_metadata", list(field = field$id, layer = "effective", output = "cohort"), ctx))
  p <- m8_preview(r, new_recipe(steps)); c <- p$comparison
  expect_equal(c$before$rows, c$after$rows)
  expect_equal(c$steps$variables_before, c(ncol(raw), 4, 8))
  expect_equal(c$steps$variables_after, c(4, 8, 9))
  expect_equal(c$steps$variables_added, c(0, 4, 1))
  expect_equal(c$steps$variables_removed, c(ncol(raw) - 4, 0, 0))
  expect_setequal(c$column_changes$retained, c("Id", "Datetime", "MEDI", "file_group_id"))
  expect_setequal(c$column_changes$added, c("dawn", "dusk", "photoperiod", "photoperiod.state", "cohort"))
  expect_false(any(startsWith(names(c$after_sample), ".llw_group_")))
  expect_match(as.character(preparation_column_summary_ui(c$column_changes)), "Whole recipe")
})

test_that("stored TUM metadata maps exact participant fields to all recordings", {
  r <- metadata_explorer_fixture_records(testthat::test_path("fixtures", "milestone-7"), FALSE)[[1L]]
  raw <- unserialize(r$raw_payload); ctx <- m8_context(r)
  field <- Filter(function(x) x$field == "participant_sex", ctx$metadata_columns$fields)[[1L]]
  expect_equal(nrow(raw), 160L)
  expect_equal(length(field$value), 5L)
  expect_false(anyNA(field$value))
  step <- new_preparation_step("add_metadata", list(field = field$id, layer = "effective", output = field$field), ctx)
  out <- evaluate_preparation(raw, new_recipe(list(step)), ctx)
  expect_equal(nrow(out), nrow(raw))
  expect_equal(out$participant_sex, field$value[match(raw$Id, ctx$metadata_columns$identities$Id)])
  expect_identical(out$Datetime, raw$Datetime)
})

test_that("changing metadata fields names the new variable while form restoration keeps saved names", {
  source(testthat::test_path("fixtures", "milestone-9-columns.R"), local = TRUE)
  record <- shiny::reactiveVal(m9_column_fixture())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  mock <- shiny::MockShinySession$new()
  mock$userData$name_updates <- character()
  mock$sendInputMessage <- function(inputId, message) {
    if (endsWith(inputId, "metadata_output") && !is.null(message$value))
      mock$userData$name_updates <- c(mock$userData$name_updates, message$value)
  }
  shiny::testServer(prepare_server,
    args = list(dataset = shiny::reactive(record()), runtime = runtime, on_commit = m8_commit(record)),
    session = mock, {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      fields <- result$context()$metadata_columns$fields
      a <- Filter(function(x) x$field == "participant_sex", fields)[[1L]]
      b <- Filter(function(x) x$field == "cohort", fields)[[1L]]
      session$setInputs(preparation_category = "values", value_type = "add_metadata", metadata_field = a$id)
      expect_identical(tail(mock$userData$name_updates, 1L), a$field)
      session$setInputs(metadata_output = a$field, metadata_field = b$id)
      expect_identical(tail(mock$userData$name_updates, 1L), b$field)
      session$setInputs(metadata_output = "my_cohort")
      count <- length(mock$userData$name_updates)
      session$setInputs(metadata_field = "")
      expect_length(mock$userData$name_updates, count)
      session$setInputs(metadata_field = a$id, metadata_layer = "source")
      expect_identical(tail(mock$userData$name_updates, 1L), a$field)
      session$setInputs(metadata_output = b$field, metadata_field = b$id)
      expect_identical(tail(mock$userData$name_updates, 1L), b$field)
      session$setInputs(metadata_field = a$id)
      expect_identical(tail(mock$userData$name_updates, 1L), a$field)
      values <- form(); values$metadata_field <- b$id; values$metadata_output <- "saved_name"
      set_form(values)
      do.call(session$setInputs, values)
      expect_identical(form()$metadata_output, "saved_name")
      expect_identical(tail(mock$userData$name_updates, 1L), "saved_name")
      count <- length(mock$userData$name_updates)
      session$setInputs(metadata_layer = "effective")
      expect_length(mock$userData$name_updates, count)
      session$setInputs(metadata_field = "")
      session$setInputs(metadata_field = b$id)
      expect_length(mock$userData$name_updates, count)
      values$metadata_output <- b$field
      set_form(values)
      do.call(session$setInputs, values)
      expect_identical(tail(mock$userData$name_updates, 1L), b$field)
      session$setInputs(metadata_field = a$id)
      expect_identical(tail(mock$userData$name_updates, 1L), a$field)
    })
})

test_that("prepared variable counts change on Apply and recover on Undo", {
  source(testthat::test_path("fixtures", "milestone-9-columns.R"), local = TRUE)
  record <- shiny::reactiveVal(m9_column_fixture())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server,
    args = list(dataset = shiny::reactive(record()), runtime = runtime, on_commit = m8_commit(record)), {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      original <- ncol(unserialize(record()$raw_payload))
      field <- Filter(function(x) x$field == "cohort", result$context()$metadata_columns$fields)[[1L]]
      session$setInputs(preparation_category = "values", value_type = "add_metadata",
        metadata_field = field$id, metadata_output = field$field)
      session$setInputs(save_step = 1L)
      session$setInputs(preview = 1L)
      m8_wait(session, function() !is.null(result$preview()) && !result$active())
      expect_identical(result$context()$prepared_columns, original)
      session$setInputs(apply = 1L)
      expect_equal(record()$revision, 1L)
      expect_equal(result$context()$prepared_columns, original + 1L)
      expect_match(gsub("[[:space:]]+", " ", output$heading$html),
        paste("prepared rows ·", original + 1L, "variables"), fixed = TRUE)
      session$setInputs(undo = 1L)
      m8_wait(session, function() record()$revision == 2L && !result$active())
      expect_identical(result$context()$prepared_columns, original)
    })
})

test_that("view-only work preserves the shell and summary but cannot enable Apply", {
  record <- shiny::reactiveVal(m8_record())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server,
    args = list(dataset = shiny::reactive(record()), runtime = runtime, on_commit = m8_commit(record)), {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      session$setInputs(preview = 1L)
      m8_wait(session, function() !is.null(result$preview()) && !result$active())
      summary <- impact_snapshot()
      pending(list(action = "view", defer = TRUE, generation = -1L))
      session$flushReact()
      expect_identical(output$preview_visible, "yes")
      expect_identical(output$preview_ready, "no")
      expect_identical(output$work_active, "no")
      expect_identical(impact_snapshot(), summary)
      pending(NULL); session$flushReact()
      expect_identical(output$preview_ready, "yes")
      pending(list(action = "preview", defer = TRUE, generation = -1L))
      session$flushReact()
      expect_identical(output$preview_visible, "no")
      pending(NULL)
    })
})

test_that("a new participant is not discarded while a normalized day awaits acknowledgement", {
  record <- shiny::reactiveVal(m8_record())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server,
    args = list(dataset = shiny::reactive(record()), runtime = runtime, on_commit = m8_commit(record)), {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      session$setInputs(preview = 1L)
      m8_wait(session, function() !is.null(result$preview()) && !result$active())
      initial <- result$preview()$comparison$view
      session$setInputs(plot_id = initial$id, plot_day = as.character(initial$day), plot_step = "all")
      normalized <- initial
      normalized$day <- setdiff(initial$days$Day[initial$days$Id == initial$id], as.character(initial$day))[[1L]]
      publish_view(normalized)
      expect_false(is.null(view_loading()))
      target <- setdiff(unique(initial$days$Id), initial$id)[[1L]]
      session$setInputs(plot_id = target)
      m8_wait(session, function() identical(result$preview()$comparison$view$id, target) && !result$active())
      expect_identical(result$preview()$comparison$view$id, target)
    })
})
