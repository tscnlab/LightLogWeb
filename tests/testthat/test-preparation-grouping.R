s3_record <- function() {
  raw <- data.frame(Id = "A", Datetime = as.POSIXct("2026-01-05", tz = "UTC") + 0:1439 * 60,
    MEDI = 100, file_group_id = "A")
  raw$MEDI[10 * 60 + 16:60] <- NA_real_
  raw$MEDI[11 * 60 + 31:60] <- NA_real_
  new_dataset_record(raw, "Synthetic hours", new_source_manifest("synthetic"),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
}
s3_steps <- function(record = s3_record()) {
  ctx <- m8_context(record)
  list(
    new_preparation_step("grouping", list(action = "add", keys = "local_hour"), ctx),
    new_preparation_step("coverage", list(variable = "MEDI", minimum = 50,
      basis = "observed_group"), ctx),
    new_preparation_step("grouping", list(action = "remove", keys = "local_hour"), ctx))
}

test_that("hour coverage then day regrouping preserves exact surviving rows and respects explicit gap filling", {
  record <- s3_record(); raw <- unserialize(record$raw_payload)
  steps <- s3_steps(record); recipe <- new_recipe(steps)
  result <- m8_preview(record, recipe)
  after <- dplyr::ungroup(dataset_prepared_data(result$candidate))
  # Independent literal row mask in R.
  keep <- format(raw$Datetime, "%H", tz = "UTC") != "10"
  expect_equal(as.data.frame(after[names(raw)]), raw[keep, ], ignore_attr = TRUE)
  expect_equal(nrow(after), 1380L)
  expect_equal(sum(is.finite(after$MEDI)), 1350L)
  expect_identical(result$candidate$raw_payload, record$raw_payload)
  expect_identical(result$comparison$grouping, new_grouping_spec())
  expect_identical(unserialize(serialize(recipe, NULL)), recipe)
  report <- result$comparison$coverage_notes[[1L]]
  expect_equal(report$groups, 24L); expect_equal(report$passed, 23L)
  expect_equal(report$coverage$`Coverage (%)`[11:12], c(25, 50))
  expect_equal(report$coverage$Result[11:12], c("Remove", "Keep"))
  expect_equal(result$comparison$removed_at, ifelse(keep, 0L, 2L))
  daily <- steps[[2L]]; daily$id <- new_stable_id("step")
  daily$parameters$arguments$minimum <- 94
  gap <- new_preparation_step("gaps", list(epoch = "custom", seconds = 60, bounds = "days"), m8_context(record))
  repeated <- m8_preview(record, new_recipe(c(steps, list(gap, daily))))
  expect_equal(repeated$comparison$coverage_notes[[2L]]$coverage$`Missing hours`, 1.5)
  expect_equal(repeated$comparison$coverage_notes[[2L]]$coverage$`Coverage (%)`, 93.75)
  expect_equal(repeated$comparison$after$rows, 0L)
  # Moving coverage after regrouping evaluates the day, and keeps the weak hour.
  reordered <- m8_preview(record, new_recipe(steps[c(1, 3, 2)]))
  expect_equal(reordered$comparison$after$rows, 1440L)
  expect_equal(reordered$comparison$coverage_notes[[1L]]$groups, 1L)
})

test_that("set add remove are optional ordered operations and preserve original columns", {
  record <- s3_record(); raw <- unserialize(record$raw_payload); ctx <- m8_context(record)
  raw$.llw_group_participant <- "original"
  spec <- new_grouping_spec()
  spec <- preparation_change_grouping(spec, list(action = "remove", keys = "participant"))
  expect_identical(spec$keys, "local_date")
  spec <- preparation_change_grouping(spec, list(action = "add", keys = c("day_type", "local_date")))
  expect_identical(spec$keys, c("local_date", "day_type"))
  spec <- preparation_change_grouping(spec, list(action = "set", keys = character()))
  expect_length(spec$keys, 0L)
  for (keys in list(character(), c("local_date", "participant"), "participant")) {
    step <- new_preparation_step("grouping", list(action = "set", keys = keys), ctx)
    value <- evaluate_preparation(raw, new_recipe(list(step)), ctx, details = TRUE)
    expect_identical(as.data.frame(dplyr::ungroup(value$data)[names(raw)]), raw)
    expect_identical(value$grouping$keys, keys)
    expect_equal(length(dplyr::group_vars(value$data)), length(keys))
    expect_false(any(value$removed_at > 0L))
  }
  steps <- s3_steps(record); steps[[1L]]$enabled <- FALSE
  expect_equal(m8_preview(record, new_recipe(steps))$comparison$after$rows, 1440L)
  expect_error(preparation_grouping_arguments("grouping", list(action = "execute", keys = "participant")), "Choose")
})

test_that("calendar hours keep the two repeated clocks separate", {
  for (case in list(c("2026-03-29", 23), c("2026-10-25", 25))) {
    day <- case[[1L]]; hours <- as.numeric(case[[2L]])
    raw <- data.frame(Id = "A", Datetime = as.POSIXct(day, tz = "Europe/Berlin") +
      seq(0, hours * 3600 - 60, 60), MEDI = 1)
    grouped <- preparation_group_data(raw, new_grouping_spec(c("participant", "local_hour")))
    expect_equal(dplyr::n_groups(grouped$data), hours)
    expect_equal(length(unique(grouped$data[[grouped$columns[["local_hour"]]]])), hours)
  }
})

test_that("Prepare previews grouped recipes and commits through its existing Apply and Undo", {
  record <- shiny::reactiveVal(s3_record()); original <- shiny::isolate(record())
  staged <- preparation_stage_recipe(original, new_recipe(s3_steps(original)), preparation_binding(original, original$recipe))
  record(staged)
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(record()), runtime = runtime,
    on_commit = m8_commit(record), flow = TRUE), {
    result <- session$getReturned()
    m8_wait(session, function() !is.null(result$context()))
    m8_set_form(session, result$context())
    session$setInputs(preview = 1L)
    m8_wait(session, function() !is.null(result$preview()))
    expect_equal(result$preview()$comparison$after$rows, 1380L)
    expect_equal(nrow(dataset_prepared_data(record())), 1440L)
    expect_match(output$grouping_preview$html, "23 of 24 groups pass")
    session$setInputs(displayed_preview = preview()$display_id, apply_preview = preview()$display_id, apply = 1L)
    m8_wait(session, function() record()$revision == 1L && !is.null(result$context()))
    expect_equal(nrow(dataset_prepared_data(record())), 1380L)
    expect_identical(preparation_recipe_grouping(record()$recipe), new_grouping_spec())
    expect_identical(record()$raw_payload, original$raw_payload)
    session$setInputs(undo = 1L)
    m8_wait(session, function() record()$revision == 2L && !is.null(result$context()))
    expect_identical(record()$prepared_payload, original$prepared_payload)
  })
})

test_that("Group follows only the applied recipe and preserves pending plot choices", {
  record <- shiny::reactiveVal(s3_record())
  shiny::testServer(grouping_server, args = list(dataset = shiny::reactive(record()),
    main_grouping = shiny::reactive(preparation_recipe_grouping(record()$recipe))), {
    result <- session$getReturned(); session$flushReact()
    first <- prefix(); do.call(session$setInputs, stats::setNames(list("custom"), paste0(first, "-plot_mode")))
    session$flushReact()
    initial <- state()
    expect_identical(initial$plot_draft$spec$keys, c("participant", "local_date"))
    expect_identical(initial$plot_applied$mode, "participant")
    ctx <- m8_context(record())
    step <- new_preparation_step("grouping", list(action = "set", keys = "local_date"), ctx)
    record(m8_preview(record(), new_recipe(list(step)))$candidate)
    session$flushReact()
    expect_identical(result$main()$keys, "local_date")
    expect_identical(state()$plot_draft, initial$plot_draft)
    expect_identical(state()$plot_applied, initial$plot_applied)
  })
})

test_that("a later grouping step never changes execution of an earlier prefix", {
  raw <- data.frame(Id = "A", Datetime = as.POSIXct("2026-01-01", tz="UTC") + c(0, 7200, 86400, 93600), MEDI=1)
  for (initial in list(NULL, new_grouping_spec())) {
    record <- new_dataset_record(raw, "Order check", new_source_manifest("synthetic"),
      analysis_settings = list(initial_grouping = initial))
    ctx <- m8_context(record)
    earlier <- new_preparation_step("duration", list(length=1,unit="hours",from="start",scope="group"),ctx)
    later <- new_preparation_step("grouping",list(action="set",keys="participant"),ctx)
    prefix <- evaluate_preparation(raw,new_recipe(list(earlier)),ctx,details=TRUE)
    whole <- evaluate_preparation(raw,new_recipe(list(earlier,later)),ctx,details=TRUE)
    later$enabled <- FALSE
    disabled <- evaluate_preparation(raw,new_recipe(list(earlier,later)),ctx,details=TRUE)
    expect_identical(whole$source_rows,prefix$source_rows)
    expect_identical(disabled$source_rows,prefix$source_rows)
  }
})

test_that("retired group coverage recipes require an explicit replacement", {
  expect_false("group_coverage" %in% preparation_call_map()$type)
  expect_false("group_coverage" %in% names(preparation_flow_catalog()$grouping$operations))
  expect_error(preparation_arguments("group_coverage", list()), "retired.*not converted automatically")
})
