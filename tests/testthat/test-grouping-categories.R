category_record <- function(data) {
  n <- nrow(data)
  if (!"Id" %in% names(data)) data$Id <- rep("A", n)
  data$Datetime <- as.POSIXct("2026-01-05", tz = "UTC") + seq_len(n) * 60
  data$MEDI <- seq_len(n)
  new_dataset_record(data, "Synthetic categories", new_source_manifest("synthetic"),
    analysis_settings = list(initial_grouping = new_grouping_spec(), primary_variable = "MEDI"))
}
category_spec <- function(columns, unused = FALSE, keys = "category")
  new_grouping_spec(keys, other = list(category = list(columns = columns, include_unused = unused)))
category_same_membership <- function(x, y)
  identical(outer(x$group_index, x$group_index, `==`), outer(y$group_index, y$group_index, `==`))

test_that("categorical columns form combinations and replace state flags without filtering", {
  record <- category_record(data.frame(asleep = c(TRUE, TRUE, FALSE, FALSE, NA, NA),
    indoors = c(TRUE, FALSE, TRUE, FALSE, TRUE, NA), binary = c(1, 0, 1, 0, NA, NA)))
  src <- grouping_source(record)
  expect_equal(grouping_evaluate(src, category_spec("asleep"))$groups, 3L)
  result <- grouping_evaluate(src, category_spec(c("asleep", "indoors")))
  expect_equal(result$groups, 6L)
  expect_equal(sum(result$sizes), 6L)
  expect_identical(result$rows, 6L)
  expect_true(category_same_membership(result,
    grouping_evaluate(src, category_spec(c("indoors", "asleep")))))
  expect_equal(grouping_evaluate(src, category_spec("binary"))$groups, 3L)
  expect_error(category_spec(character()), "at least one")
  expect_error(category_spec(c("asleep", "asleep")), "distinct")
  src$data$binary[[1L]] <- .5
  expect_error(grouping_evaluate(src, category_spec("binary")), "binary.*0/1")
  expect_error(grouping_evaluate(src, category_spec(c("asleep", "absent"))), "absent.*unavailable")
  expect_false("attached_state" %in% names(grouping_keys()))
  ui <- as.character(preparation_grouping_other_ui(identity))
  expect_match(ui, "Categorical columns")
  expect_match(ui, "Keep unused factor levels")
  expect_false(grepl("Attached state", ui, fixed = TRUE))
})

test_that("unused factors expand only within observed joint nonfactor strata", {
  record <- category_record(data.frame(Id = c("A", "A", "B"), context = c("home", "home", "work"),
    asleep = c(TRUE, FALSE, TRUE), a = factor(c("x", "y", "x"), levels = c("x", "y", "z")),
    b = factor(c("u", "v", "u"), levels = c("u", "v"))))
  src <- grouping_source(record)
  spec <- category_spec(c("context", "asleep", "a", "b"), TRUE, c("participant", "category"))
  result <- grouping_evaluate(src, spec)
  expect_equal(c(result$groups, result$observed_groups, result$empty_groups), c(18, 3, 15))
  expect_equal(sum(result$sizes), 3L)
  expect_true(all(lengths(result$group_rows[result$sizes == 0L]) == 0L))
  expect_false(any(grepl('(missing)', result$group_keys$category, fixed = TRUE)))
  expect_false(any(grepl('"context"="work"', result$group_keys$category[result$group_keys$participant == "A"], fixed = TRUE)))
  expect_false(any(grepl('"context"="home"', result$group_keys$category[result$group_keys$participant == "B"], fixed = TRUE)))
  grouped <- grouping_materialize(src, spec)
  expect_equal(dplyr::n_groups(grouped$data), 18L)
  expect_identical(as.data.frame(dplyr::ungroup(grouped$data)[names(src$data)]), src$data)
  expect_equal(dplyr::group_size(grouped$data), result$sizes)
  expect_equal(grouping_evaluate(src, category_spec(c("a", "b")))$groups, 2L)
  expect_equal(grouping_evaluate(src, category_spec(c("a", "b"), TRUE))$groups, 6L)
  expect_equal(grouping_evaluate(src, category_spec(c("context", "asleep"), TRUE))$groups, 3L)
  summary <- as.character(grouping_summary_ui(result, "Preview"))
  expect_match(summary, "3 observed groups")
  expect_match(summary, "15 empty groups")
  expect_match(summary, "include empty groups with zero rows")
})

test_that("missing factor values and literal labels stay distinct without invented missing observations", {
  record <- category_record(data.frame(a = factor(c("(missing)", NA), levels = c("(missing)", "unused")),
    b = c("", "Unknown")))
  src <- grouping_source(record)
  result <- grouping_evaluate(src, category_spec(c("a", "b"), TRUE))
  # Ordinary NA is retained where observed, not added to other strata as a level.
  expect_equal(result$groups, 5L)
  expect_equal(result$rows, 2L)
  expect_equal(result$missing_timestamp_rows, 0L)
  expect_true(any(grepl('"a"="(missing)"', result$group_keys$category, fixed = TRUE)))
  expect_true(any(grepl('"a"=(missing)', result$group_keys$category, fixed = TRUE)))
  # A stored NA factor level is included even when no missing row was observed.
  src$data$a <- factor(c("x", "x"), levels = c("x", "unused", NA), exclude = NULL)
  result <- grouping_evaluate(src, category_spec("a", TRUE))
  expect_equal(c(result$groups, result$empty_groups), c(3L, 2L))
  expect_equal(sum(is.na(result$group_keys$category)), 1L)
  expect_equal(sum(result$sizes), 2L)
  src$data <- src$data[FALSE, ]
  result <- grouping_evaluate(src, category_spec("a", TRUE))
  expect_equal(c(result$groups, result$rows, result$empty_groups), c(0L, 0L, 0L))
  expect_equal(dplyr::n_groups(grouping_materialize(src, category_spec("a", TRUE))$data), 0L)
})

test_that("ordinary missing factor codes never create empty cross-factor combinations", {
  for (reverse in c(FALSE, TRUE)) {
    data <- data.frame(a = factor(c("x", NA), levels = c("x", "y")),
      b = factor(c("u", "u"), levels = c("u", "v")))
    if (reverse) names(data) <- rev(names(data))
    src <- grouping_source(category_record(data))
    spec <- category_spec(c("a", "b"), TRUE)
    result <- grouping_evaluate(src, spec)
    expect_equal(c(result$groups, result$observed_groups, result$empty_groups), c(5, 2, 3))
    expect_false(any(result$sizes == 0L & grepl("=(missing)", result$group_keys$category, fixed = TRUE)))
    grouped <- grouping_materialize(src, spec)$data
    expect_equal(dplyr::group_size(grouped), result$sizes)
    expect_equal(dplyr::group_indices(grouped), result$group_index)
    expect_identical(as.data.frame(dplyr::ungroup(grouped)[names(src$data)]), src$data)
  }
  src <- grouping_source(category_record(data.frame(
    a = factor(c("x", "x"), levels = c("x", "y", NA), exclude = NULL),
    b = factor(c("u", "u"), levels = c("u", "v")))))
  result <- grouping_evaluate(src, category_spec(c("a", "b"), TRUE))
  expect_equal(c(result$groups, result$empty_groups), c(6, 5))
  expect_equal(sum(result$sizes == 0L & grepl("=(missing)", result$group_keys$category, fixed = TRUE)), 2L)
  expect_equal(sum(result$sizes), 2L)
})

test_that("expansion is bounded before group allocation and never silently truncated", {
  src <- grouping_source(category_record(data.frame(a = factor("1", levels = as.character(1:250)),
    b = factor("1", levels = as.character(1:200)))))
  input <- grouping_partition_input(grouping_key_frame(src, spec = category_spec(c("a", "b"), TRUE)), "category")
  expect_true(input$expand)
  src$data$b <- factor("1", levels = as.character(1:201))
  expect_error(grouping_evaluate(src, category_spec(c("a", "b"), TRUE)), "50,000")
  expect_equal(grouping_evaluate(src, category_spec(c("a", "b")))$groups, 1L)
  expect_error(grouping_materialize(src, category_spec(c("a", "b"), TRUE)), "50,000")
})

test_that("version 4 and complete legacy definitions preserve plot copies and JSON", {
  src <- grouping_source(category_record(data.frame(asleep = c(TRUE, FALSE, NA), indoors = c(TRUE, FALSE, TRUE))))
  old <- new_grouping_spec(c("attached_state", "participant", "category"), other = list(
    category = list(variable = "asleep"), attached_state = list(columns = c("indoors", "asleep"))))
  migrated <- grouping_migrate_spec(old)
  expect_identical(migrated$keys, c("category", "participant"))
  expect_identical(migrated$other$category, list(columns = c("asleep", "indoors"), include_unused = FALSE))
  expect_identical(migrated$version, 4L)
  plot <- new_plot_grouping("custom", old$keys, other = old$other)
  state <- new_grouping_state(src, new_grouping_spec(), plot)
  expect_identical(state$plot_applied$spec, migrated)
  expect_identical(state$main_applied, new_grouping_spec())
  spec <- category_spec(c("asleep", "indoors"), TRUE)
  decoded <- grouping_settings_from_json(grouping_settings_json(spec, plot))
  expect_identical(decoded$main, spec)
  expect_identical(decoded$plot$spec, migrated)
  expect_true(category_same_membership(grouping_evaluate(src, old), grouping_evaluate(src, migrated)))
  # A historical JSON document uses the old fields and still loads as one key.
  plain <- unclass(old); plain$keys <- I(plain$keys); plain$other$attached_state$columns <- I(plain$other$attached_state$columns)
  json <- jsonlite::toJSON(list(version = 1L, main = plain, plot = list(mode = "custom", spec = plain)), auto_unbox = TRUE)
  expect_identical(grouping_settings_from_json(json)$main, migrated)
})

test_that("empty groups stay metadata through filtering coverage and value changes", {
  record <- category_record(data.frame(a = factor(c("x", "x", "y", "y"), levels = c("x", "y", "z"))))
  ctx <- m8_context(record); raw <- dataset_prepared_data(record)
  spec <- category_spec("a", TRUE)
  group <- new_preparation_step("grouping", list(action = "set", keys = spec$keys,
    timezone = spec$timezone, temporal = spec$temporal, other = spec$other), ctx)
  calibrate <- new_preparation_step("calibrate", list(variable = "MEDI", multiplier = 2, offset = 0, reference = ""), ctx)
  coverage <- new_preparation_step("coverage", list(variable = "MEDI", minimum = 50, basis = "observed_group"), ctx)
  value <- m8_preview(record, new_recipe(list(group, calibrate, coverage)))
  data <- dataset_prepared_data(value$candidate)
  expect_equal(nrow(data), 4L)
  expect_equal(data$MEDI, raw$MEDI * 2)
  expect_identical(value$candidate$raw_payload, record$raw_payload)
  result <- grouping_evaluate(grouping_source(value$candidate), value$comparison$grouping)
  expect_equal(c(result$groups, result$empty_groups), c(3L, 1L))
  expect_equal(value$comparison$coverage_notes[[1L]]$groups, 2L)
  expect_equal(sum(value$comparison$removed_at), 0L)
})

test_that("legacy relative recipes retain their original category and state scopes", {
  record <- category_record(data.frame(a = c("x", "y"), b = c(TRUE, FALSE), c = c("u", "v")))
  ctx <- m8_context(record)
  step <- function(action, keys, other = NULL) new_preparation_step("grouping",
    if (is.null(other)) list(action = action, keys = keys) else
      list(action = action, keys = keys, timezone = "prepared", temporal = list(), other = other), ctx)
  first <- step("set", "category", list(category = list(variable = "a")))
  second <- step("add", "attached_state", list(attached_state = list(columns = "b")))
  last <- step("remove", "category")
  recipe <- new_recipe(list(first, second, last))
  final <- preparation_recipe_grouping(recipe)
  expect_identical(grouping_migrate_spec(final)$other$category$columns, "b")
  # A v4 Add extends categorical columns while preserving the old state role.
  next_step <- step("add", "category", list(category = list(columns = "c", include_unused = FALSE)))
  mixed <- preparation_recipe_grouping(new_recipe(list(first, second, next_step, last)))
  expect_identical(grouping_migrate_spec(mixed)$other$category$columns, "b")
  expect_equal(nrow(dataset_prepared_data(m8_preview(record, recipe)$candidate)), 2L)
  baseline <- preparation_form_defaults(ctx)
  baseline$step_type <- "grouping"; baseline$grouping_action <- "remove"; baseline$grouping_keys <- "category"
  expect_true(preparation_keep_legacy_group_step(last, baseline, baseline))
  changed <- baseline; changed$grouping_keys <- "participant"
  expect_false(preparation_keep_legacy_group_step(last, changed, baseline))
})

test_that("Prepare preserves an unchanged legacy relative edit and saves multi-column options", {
  initial <- category_record(data.frame(a = factor(c("x", "y"), levels = c("x", "y", "z")), b = c(TRUE, FALSE)))
  ctx <- m8_context(initial)
  first <- new_preparation_step("grouping", list(action = "set", keys = "category", timezone = "prepared",
    temporal = list(), other = list(category = list(variable = "a"))), ctx)
  second <- new_preparation_step("grouping", list(action = "add", keys = "attached_state", timezone = "prepared",
    temporal = list(), other = list(attached_state = list(columns = "b"))), ctx)
  last <- new_preparation_step("grouping", list(action = "remove", keys = "category"), ctx)
  old_recipe <- new_recipe(list(first, second, last))
  initial <- preparation_stage_recipe(initial, old_recipe, preparation_binding(initial, initial$recipe))
  record <- shiny::reactiveVal(initial)
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(record()), runtime = runtime,
    on_commit = m8_commit(record), flow = TRUE), {
    result <- session$getReturned()
    m8_wait(session, function() !is.null(result$context()))
    m8_set_form(session, result$context())
    for (i in 2:3) {
      edit_step(old_recipe$steps[[i]]$id)
      values <- loading_form() %||% form_base()
      do.call(session$setInputs, c(values, list(preparation_category = "grouping")))
      m8_wait(session, function() is.null(loading_form()))
      session$setInputs(save_step = i)
      m8_wait(session, function() !is.null(result$preview()))
      expect_identical(result$recipe()$steps[[i]]$parameters, old_recipe$steps[[i]]$parameters)
      expect_identical(grouping_migrate_spec(result$preview()$comparison$grouping)$other$category$columns, "b")
    }
    # A changed Set uses the unified v4 form and its empty-factor policy.
    edit_step(first$id)
    values <- loading_form() %||% form_base()
    do.call(session$setInputs, c(values, list(preparation_category = "grouping")))
    m8_wait(session, function() is.null(loading_form()))
    session$setInputs(grouping_category_columns = c("a", "b"), grouping_category_unused = TRUE)
    session$setInputs(save_step = 4L)
    m8_wait(session, function() !is.null(result$preview()))
    expect_identical(result$recipe()$steps[[1L]]$parameters$mapping_version, 4L)
    expect_identical(result$recipe()$steps[[1L]]$parameters$arguments$other$category,
      list(columns = c("a", "b"), include_unused = TRUE))
    expect_length(record()$recipe$steps, 0L)
    session$setInputs(displayed_preview = preview()$display_id, apply_preview = preview()$display_id, apply = 1L)
    m8_wait(session, function() record()$revision == 1L)
    expect_identical(record()$raw_payload, initial$raw_payload)
    # The last old Remove Category still leaves the original b state scope.
    expect_identical(grouping_migrate_spec(preparation_recipe_grouping(record()$recipe))$other$category$columns, "b")
  })
})
