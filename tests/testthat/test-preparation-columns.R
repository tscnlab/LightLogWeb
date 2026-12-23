source(testthat::test_path("fixtures", "milestone-9-columns.R"), local = TRUE)
column_step <- function(type, args, record) new_preparation_step(type, args, m8_context(record))
photo_args <- function(method = "metadata") list(method = method, latitude = NA_real_, longitude = NA_real_, solar_depression = 6, prefix = "")

test_that("variable selection retains required columns at its position and validates later consumers", {
  r <- m9_column_fixture(); raw <- unserialize(r$raw_payload); ctx <- m8_context(r)
  select <- column_step("select_variables", list(mode = "necessary", columns = character()), r)
  out <- evaluate_preparation(raw, new_recipe(list(select)), ctx)
  expect_equal(setdiff(names(out), dplyr::group_vars(out)), c("Id", "Datetime", "MEDI", "file_group_id"))
  expect_equal(nrow(out), nrow(raw)); expect_identical(out$Datetime, raw$Datetime)
  group <- column_step("grouping", list(action = "set", keys = "category", timezone = "prepared", temporal = list(), other = list(category = list(columns = "state", include_unused = FALSE))), r)
  grouped <- evaluate_preparation(raw, new_recipe(list(group, select)), ctx)
  expect_true("state" %in% names(grouped))
  expect_error(validate_preparation_recipe(new_recipe(list(select, group)), ctx), "Grouping variables are unavailable")
  keep <- column_step("select_variables", list(mode = "keep", columns = "temperature"), r)
  expect_true(all(c("Datetime", "MEDI", "temperature") %in% names(evaluate_preparation(raw, new_recipe(list(keep)), ctx))))
  expect_identical(unserialize(r$raw_payload), raw)
})

test_that("photoperiod uses each matched location and preserves user columns, groups and rows", {
  r <- m9_column_fixture(); raw <- unserialize(r$raw_payload); ctx <- m8_context(r)
  step <- column_step("add_photoperiod", photo_args(), r)
  result <- evaluate_preparation(raw, new_recipe(list(step)), ctx)
  expect_equal(nrow(result), nrow(raw)); expect_identical(result$Datetime, raw$Datetime)
  expect_identical(result$date.for.photoperiod, raw$date.for.photoperiod)
  for (id in c("P1", "P2")) {
    rows <- which(raw$Id == id); coordinate <- if (id == "P1") c(48.14, 11.58) else c(60.17, 24.94)
    expected <- LightLogR::add_photoperiod(raw[rows, "Datetime", drop = FALSE], coordinate, solarDep = 6)
    expect_equal(result$dawn[rows], expected$dawn); expect_equal(result$photoperiod[rows], expected$photoperiod)
  }
  expect_error(evaluate_preparation(result, new_recipe(list(step)), preparation_context(r, result)), "already exists")
  ctx$metadata_columns$fields <- list()
  expect_error(evaluate_preparation(raw, new_recipe(list(step)), ctx), "no unambiguous")
  fallback <- photo_args("fallback"); fallback$latitude <- 48; fallback$longitude <- 11
  step <- column_step("add_photoperiod", fallback, r)
  expect_equal(nrow(evaluate_preparation(raw, new_recipe(list(step)), ctx)), nrow(raw))
})

test_that("metadata joins preserve row order and unmatched values, and reject output collisions", {
  r <- m9_column_fixture(); raw <- unserialize(r$raw_payload); ctx <- m8_context(r)
  fields <- ctx$metadata_columns$fields
  field <- names(Filter(function(x) x$field == "cohort", fields))[[1L]]
  step <- column_step("add_metadata", list(field = field, layer = "effective", output = "cohort"), r)
  result <- evaluate_preparation(raw, new_recipe(list(step)), ctx)
  expect_equal(result$cohort, rep(c("Morning", "Evening"), each = 48))
  expect_identical(as.data.frame(result)[names(raw)], raw)
  expect_identical(result$Datetime, raw$Datetime); expect_equal(nrow(result), nrow(raw))
  ctx$metadata_columns$fields[[field]]$value[2] <- NA_character_
  expect_true(all(is.na(evaluate_preparation(raw, new_recipe(list(step)), ctx)$cohort[49:96])))
  ctx$metadata_columns$fields[[field]]$ambiguous[1] <- TRUE
  expect_error(evaluate_preparation(raw, new_recipe(list(step)), ctx), "duplicate identity")
  collision <- step; collision$parameters$arguments$output <- "MEDI"
  expect_error(validate_preparation_recipe(new_recipe(list(collision)), ctx), "already exists")
})

test_that("preview caching matches fresh results and rejects a different comparison or metadata", {
  r <- m9_column_fixture(); recipe <- new_recipe(list(column_step("add_photoperiod", photo_args(), r)))
  payload <- list(action = "view", record = r, recipe = recipe, view = list(step = "all", id = "P1"), budget = 1024^3)
  first <- preparation_task_worker(payload)
  payload$view_cache <- first$view_cache; payload$view$id <- "P2"
  cached <- preparation_task_worker(payload)
  expect_true(cached$reused_cache)
  expect_null(cached$view_cache)
  payload$view_cache <- NULL; fresh <- preparation_task_worker(payload)
  expect_identical(cached$view, fresh$view)
  expect_false(identical(preparation_view_cache_key(r, recipe, NULL, "only:1"), first$view_cache$key))
  changed <- r; changed$factual_metadata$site <- "changed"
  expect_false(identical(preparation_view_cache_key(changed, recipe, NULL, "all"), first$view_cache$key))
})

test_that("empty and unmatched metadata inputs retain their schema, including an internal-looking name", {
  r <- m9_column_fixture(); raw <- unserialize(r$raw_payload); ctx <- m8_context(r)
  field <- names(Filter(function(x) x$field == "cohort", ctx$metadata_columns$fields))[[1L]]
  args <- list(field = field, layer = "effective", output = ".identity")
  expect_equal(preparation_add_metadata(raw, args, ctx)$data$.identity, rep(c("Morning", "Evening"), each = 48))
  out <- preparation_add_metadata(raw[FALSE, ], args, ctx)$data
  expect_type(out$.identity, "character"); expect_equal(nrow(out), 0L)
  raw$Id <- "unknown"; raw$file_group_id <- "unknown"
  out <- preparation_add_metadata(raw, args, ctx)$data
  expect_true(all(is.na(out$.identity))); expect_equal(nrow(out), nrow(raw))
})

test_that("replacing raw groups releases their old variable protection", {
  r <- m9_column_fixture(); raw <- dplyr::group_by(unserialize(r$raw_payload), state)
  r <- new_dataset_record(raw, "Legacy groups", new_source_manifest("synthetic"), analysis_settings = list(primary_variable = "MEDI"))
  ctx <- m8_context(r)
  group <- column_step("grouping", list(action = "set", keys = "participant"), r)
  choose <- column_step("select_variables", list(mode = "drop", columns = "state"), r)
  out <- evaluate_preparation(raw, new_recipe(list(group, choose)), ctx)
  expect_false("state" %in% names(out))
})

test_that("the active derived focus survives a minimal-column step", {
  r <- m9_column_fixture(); ctx <- m8_context(r)
  create <- column_step("calibrate", list(variable = "MEDI", multiplier = 2, offset = 0, reference = "", output = "adjusted"), r)
  choose <- column_step("select_variables", list(mode = "necessary", columns = character()), r)
  recipe <- new_recipe(list(create, choose))
  out <- evaluate_preparation(unserialize(r$raw_payload), recipe, ctx)
  expect_true("adjusted" %in% names(out))
  expect_true("adjusted" %in% preparation_recipe_context(ctx, recipe)$measurements)
  expect_equal(out$adjusted, unserialize(r$raw_payload)$MEDI * 2)
})

test_that("retained metadata creators use the committed schema without decoding measurements", {
  r <- m9_column_fixture()
  ctx <- m8_context(r)
  field <- names(Filter(function(x) x$field == "cohort", ctx$metadata_columns$fields))[[1L]]
  add <- column_step("add_metadata", list(field = field, layer = "effective", output = "cohort"), r)
  keep <- column_step("select_variables", list(mode = "keep", columns = "cohort"), r)
  retained <- m8_preview(r, new_recipe(list(add, keep)))$candidate
  drop <- column_step("select_variables", list(mode = "drop", columns = "cohort"), r)
  removed <- m8_preview(r, new_recipe(list(add, drop)))$candidate
  decode <- base::unserialize
  payloads <- list(retained$prepared_payload, removed$prepared_payload, r$raw_payload)
  testthat::local_mocked_bindings(unserialize = function(connection, ...) {
    if (is.raw(connection) && any(vapply(payloads, identical, logical(1), connection)))
      stop("Decoded measurements")
    decode(connection, ...)
  }, .package = "base")
  expect_true("cohort" %in% names(preparation_metadata_identities(retained)))
  expect_false("cohort" %in% names(preparation_metadata_identities(removed)))
  expect_silent(metadata_overlay_context(retained))
})

test_that("nested unresolved sources never reuse an inner source's fields", {
  r <- m9_column_fixture(); raw <- unserialize(r$raw_payload)
  records <- r$metadata_bundle$sources$study$records
  one <- new_metadata_source_namespace("inner1", "Inner one", "synthetic", records = records)
  records$core_metadata$participants$cohort <- c("Different", "Other")
  two <- new_metadata_source_namespace("inner2", "Inner two", "synthetic", records = records)
  outer <- new_metadata_source_namespace("outer", "Outer", "synthetic", records = list(metadata_bundle = new_metadata_bundle(list(inner1 = one, inner2 = two))))
  raw$llw_source_dataset_id <- "outer"
  r <- new_dataset_record(raw, "Nested", new_source_manifest("synthetic"), metadata_bundle = new_metadata_bundle(list(outer = outer)), analysis_settings = list(primary_variable = "MEDI"))
  ctx <- m8_context(r)
  fields <- Filter(function(x) x$field == "cohort", ctx$metadata_columns$fields)
  expect_true(all(vapply(fields, function(x) all(x$ambiguous), logical(1))))
  step <- column_step("add_metadata", list(field = names(fields)[[1L]], layer = "effective", output = "cohort"), r)
  expect_error(evaluate_preparation(raw, new_recipe(list(step)), ctx), "duplicate identity")
})

test_that("metadata search indexes every source value without expanding visible labels", {
  r <- m9_column_fixture(); ctx <- m8_context(r)
  field <- ctx$metadata_columns$fields[[1L]]
  field$search <- metadata_search_text(field$label, "first second third_unique_value")
  field$value <- c("first", "second", "third_unique_value")
  choices <- preparation_metadata_choices(list(fields = list(example = field)))
  expect_match(choices$search, "third_unique_value")
  expect_false(grepl("third_unique_value", choices$label))
})

test_that("effective metadata adds factor levels while retaining original and unused levels", {
  r <- m9_column_fixture(); raw <- unserialize(r$raw_payload)
  records <- r$metadata_bundle$sources$study$records
  original_levels <- c("female", "male", "undisclosed")
  records$core_metadata$participants$participant_sex <- factor(c("female", "male"), levels = original_levels)
  source <- new_metadata_source_namespace("study", "Example study", "synthetic", records = records)
  r <- new_dataset_record(raw, "Factor metadata", new_source_manifest("synthetic", source_timezone = "Europe/Berlin"),
    metadata_bundle = new_metadata_bundle(list(study = source)), analysis_settings = list(primary_variable = "MEDI"))
  metadata <- metadata_overlay_context(r)
  target <- which(metadata$catalog$field == "sex" & grepl("participants\\[1\\]", metadata$catalog$source_path))
  changed <- apply_metadata_overlay(r, metadata,
    metadata_overlay_preview(r, metadata, metadata$catalog$target_id[[target]], "intersex", scope = "single"))
  ctx <- m8_context(changed)
  field <- Filter(function(x) x$field == "participant_sex", ctx$metadata_columns$fields)[[1L]]
  expect_identical(levels(field$source_value), original_levels)
  expect_identical(as.character(field$source_value), c("female", "male"))
  expect_identical(levels(field$value), c(original_levels, "intersex"))
  for (layer in c("source", "effective")) {
    step <- new_preparation_step("add_metadata", list(field = field$id, layer = layer, output = "sex"), ctx)
    out <- evaluate_preparation(raw, new_recipe(list(step)), ctx)
    expect_true(is.factor(out$sex))
    expect_true(all(as.character(out$sex[out$Id == "P1"]) == if (layer == "source") "female" else "intersex"))
    expect_true("undisclosed" %in% levels(out$sex))
  }
})

test_that("the three new forms save preview and apply as one recipe", {
  record <- shiny::reactiveVal(m9_column_fixture())
  original <- shiny::isolate(record())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server,
    args = list(dataset = shiny::reactive(record()), runtime = runtime, on_commit = m8_commit(record)), {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      session$setInputs(preparation_category = "values", value_type = "select_variables", columns_mode = "necessary")
      session$setInputs(save_step = 1L, preview = 1L)
      m8_wait(session, function() !is.null(result$preview()))
      expect_length(result$recipe()$steps, 1L)
      session$setInputs(new_step = 1L)
      m8_set_form(session, preparation_new_step_context(result$context(), result$recipe()))
      session$setInputs(preparation_category = "values", value_type = "add_photoperiod")
      session$setInputs(save_step = 2L, preview = 2L)
      m8_wait(session, function() !is.null(result$preview()))
      expect_length(result$recipe()$steps, 2L)
      session$setInputs(new_step = 2L)
      m8_set_form(session, preparation_new_step_context(result$context(), result$recipe()))
      field <- names(Filter(function(x) x$field == "cohort", result$context()$metadata_columns$fields))[[1L]]
      session$setInputs(preparation_category = "values", value_type = "add_metadata", metadata_field = field, metadata_output = "cohort")
      session$setInputs(save_step = 3L, preview = 3L)
      m8_wait(session, function() !is.null(result$preview()))
      expect_length(result$recipe()$steps, 3L)
      expect_true(all(c("dawn", "dusk", "photoperiod", "photoperiod.state", "cohort") %in%
        names(result$preview()$comparison$after_sample)))
      session$setInputs(apply = 1L)
      expect_equal(record()$revision, 1L)
      expect_identical(record()$raw_payload, original$raw_payload)
      expect_identical(record()$metadata_bundle$sources, original$metadata_bundle$sources)
      expect_equal(metadata_resolve_variable(record(), "photoperiod")$unit, "hours")
      expect_true(all(c("cohort", "photoperiod") %in% names(preparation_metadata_identities(record()))))
    })
})

test_that("generated names retain their exact spelling and numeric type", {
  r <- m9_column_fixture(); ctx <- m8_context(r)
  field <- names(Filter(function(x) x$field == "latitude", ctx$metadata_columns$fields))[[1L]]
  step <- column_step("add_metadata", list(field = field, layer = "effective", output = "latitude value"), r)
  catalog <- preparation_recipe_context(ctx, new_recipe(list(step)))
  expect_true(catalog$variables[["latitude value"]]$numeric)
  expect_true("latitude value" %in% catalog$measurements)
  expect_equal(evaluate_preparation(unserialize(r$raw_payload), new_recipe(list(step)), ctx)[["latitude value"]], rep(c(48.14, 60.17), each = 48))
})
