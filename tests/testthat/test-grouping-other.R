s5_record <- function(values = c(-1, 0, 9, 10, 99, 100, 250, NA, NaN, -Inf, Inf)) {
  n <- length(values)
  data <- data.frame(Id = rep("A", n), Datetime = as.POSIXct("2026-01-05", tz = "UTC") + seq_len(n) * 60,
    MEDI = values, file_group_id = rep("one", n),
    category = rep(c("awake", "", "Missing", NA), length.out = n),
    indoors = rep(c(TRUE, TRUE, FALSE, NA), length.out = n),
    asleep = rep(c(TRUE, FALSE, FALSE, FALSE), length.out = n))
  new_dataset_record(data, "Other key tests", new_source_manifest("synthetic"),
    factual_metadata = list(variables = list(MEDI = list(unit = "lx"))),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
}
s5_spec <- function(keys = "numeric_bin", cuts = c(0, 10, 100, 250), variable = "MEDI")
  new_grouping_spec(keys, other = list(numeric_bin = list(variable = variable, cuts = cuts),
    category = list(variable = "category"), attached_state = list(columns = c("indoors", "asleep"))))
s5_step <- function(record, spec = s5_spec()) new_preparation_step("grouping",
  list(action = "set", keys = spec$keys, timezone = spec$timezone, temporal = spec$temporal,
    other = spec$other), m8_context(record))

test_that("numeric cuts have exact half-open boundaries and retain missing/nonfinite values", {
  src <- grouping_source(s5_record())
  spec <- s5_spec()
  frame <- grouping_key_frame(src, spec = spec)
  expect_identical(as.character(frame$numeric_bin), c("(-Inf, 0)", "[0, 10)", "[0, 10)",
    "[10, 100)", "[10, 100)", "[100, 250)", "[250, Inf)", NA, NA, "Negative infinity", "Positive infinity"))
  result <- grouping_evaluate(src, spec)
  expect_equal(result$groups, 8L)
  expect_equal(result$marginal$missing_rows, 2L)
  expect_equal(sum(result$sizes), nrow(src$data))
  expect_match(result$other_notes, "MEDI \\(lx\\)")
  materialized <- grouping_materialize(src, spec)
  expect_identical(as.data.frame(dplyr::ungroup(materialized$data)[names(src$data)]), src$data)
  expect_equal(grouping_evaluate(grouping_source(s5_record(numeric())), spec)$groups, 0L)
  for (cuts in list(numeric(), c(1, 1), c(10, 0), c(0, NA), c(-Inf, 1), 1:101))
    expect_error(s5_spec(cuts = cuts), "strictly increasing")
  expect_error(grouping_evaluate(src, s5_spec(variable = "category")), "must be numeric")
})

test_that("version 3 round trips and canonical references preserve fine cut precision", {
  cuts <- c(-1e-200, 0, 0.12345678901234566, 0.12345678901234569, 1e200)
  spec <- s5_spec(c("category", "numeric_bin", "attached_state", "interval"), cuts)
  plot <- new_plot_grouping("custom", spec$keys, spec$timezone, spec$temporal, spec$other)
  decoded <- grouping_settings_from_json(grouping_settings_json(spec, plot))
  expect_identical(decoded, list(main = grouping_migrate_spec(spec), plot = validate_plot_grouping(plot)))
  form <- c(list(grouping_keys = grouping_migrate_spec(spec)$keys), preparation_grouping_form_defaults(spec))
  expect_identical(grouping_other_form_settings(form), grouping_migrate_spec(spec)$other)
  src <- grouping_source(s5_record(cuts))
  expect_identical(grouping_evaluate(src, decoded$main)$group_index, grouping_evaluate(src, spec)$group_index)
  reordered <- new_grouping_spec(rev(spec$keys), temporal = spec$temporal, other = spec$other)
  expect_identical(grouping_reference(src, spec), grouping_reference(src, reordered))
  expect_false(identical(grouping_reference(src, spec, TRUE), grouping_reference(src, reordered, TRUE)))
  changed <- src; changed$data$MEDI[[1]] <- 0
  expect_false(identical(preparation_grouping_source(src$data)$reference, preparation_grouping_source(changed$data)$reference))
  expect_error(new_grouping_spec("numeric_bin"), "choose one numeric")
  expect_equal(new_grouping_spec("source")$version, 3L)
  expect_identical(preparation_change_grouping(spec, list(action = "remove", keys = "numeric_bin"))$keys,
    setdiff(spec$keys, "numeric_bin"))
})

test_that("Recording is retired from new choices but saved semantics remain available", {
  expect_false("recording" %in% names(grouping_key_choices()))
  expect_true("recording" %in% names(grouping_keys()))
  expect_false(grepl('value="recording"', as.character(preparation_grouping_ui(identity)), fixed = TRUE))
  src <- grouping_source(s5_record(1:8))
  spec <- new_grouping_spec(c("source", "recording"))
  result <- grouping_evaluate(src, spec)
  expect_equal(result$rows, 8L)
  expect_equal(sum(result$sizes), 8L)
  expect_identical(grouping_settings_from_json(grouping_settings_json(spec,
    new_plot_grouping("custom", spec$keys)))$main, spec)
  expect_identical(preparation_change_grouping(spec, list(action = "remove", keys = "recording"))$keys, "source")
})

test_that("identities retain missing provenance and never infer recordings from participants", {
  record <- s5_record(1:8); raw <- dataset_prepared_data(record)
  src <- grouping_source(record)
  expect_equal(length(unique(grouping_key_frame(src, spec = new_grouping_spec("source"))$source)), 1L)
  raw$llw_source_dataset_id <- c("S1", "S2", "S1", "S1", NA, " ", "a / b", "a")
  raw$Id <- c(rep("A", 6), "c", "b / c")
  raw$file_group_id <- c("one", "one", "two", NA, "one", "one", "d", "d")
  raw$file.name <- "fallback.csv"
  src <- preparation_grouping_source(raw)
  frame <- grouping_key_frame(src, spec = new_grouping_spec(c("source", "recording")))
  expect_true(all(is.na(frame$source[5:6])))
  expect_equal(length(unique(frame$recording[1:3])), 3L)
  expect_match(frame$recording[[4]], "unknown")
  expect_false(frame$recording[[7]] == frame$recording[[8]])
  raw$file_group_id <- NULL
  frame <- grouping_key_frame(preparation_grouping_source(raw), spec = new_grouping_spec("recording"))
  expect_true(all(grepl("fallback.csv", frame$recording)))
  raw$file.name <- NULL
  expect_true(all(grepl("unknown", grouping_key_frame(preparation_grouping_source(raw), spec = new_grouping_spec("recording"))$recording)))
  # A record with multiple retained metadata sources cannot provide a fallback.
  record$metadata_bundle$sources <- rep(record$metadata_bundle$sources, 2L)
  expect_null(grouping_record_context(record, raw)$grouping_source_id)
  namespace <- new_metadata_source_namespace("combined", "Combined namespace", source_type = "synthetic",
    records = list(dataset_inventory = data.frame(dataset_id = c("D1", "D2"))))
  record$metadata_bundle <- new_metadata_bundle(list(combined = namespace))
  expect_null(grouping_record_context(record, raw)$grouping_source_id)
})

test_that("categories and state tuples distinguish literal missing labels and overlaps", {
  record <- s5_record(1:8); src <- grouping_source(record)
  src$data$category <- factor(c("", " ", "Unknown", "(missing)", NA, "Missing", "FALSE", "awake"),
    levels = c("", " ", "Unknown", "(missing)", "Missing", "FALSE", "awake", "unobserved"))
  result <- grouping_evaluate(src, s5_spec("category"))
  expect_equal(result$groups, 8L)
  expect_equal(result$marginal$distinct, 7L)
  expect_true('"(missing)"' %in% result$group_keys$category)
  expect_true('""' %in% result$group_keys$category)
  src$data$indoors <- c(TRUE, TRUE, TRUE, FALSE, FALSE, NA, NA, FALSE)
  src$data$asleep <- c(TRUE, FALSE, NA, FALSE, NA, TRUE, NA, TRUE)
  spec <- s5_spec("attached_state")
  result <- grouping_evaluate(src, spec)
  expect_equal(result$groups, 8L)
  expect_true('"asleep"="FALSE"; "indoors"="FALSE"' %in% result$group_keys$category)
  expect_equal(sum(result$sizes), 8L)
  src$data$asleep <- as.numeric(src$data$asleep)
  expect_equal(grouping_evaluate(src, spec)$groups, 8L)
  src$data$asleep[[1]] <- 0.5
  expect_error(grouping_evaluate(src, spec), "asleep.*0/1")
  expect_error(new_grouping_spec("attached_state", other = list(attached_state = list(columns = character()))), "at least one")
  other <- spec$other; other$attached_state$columns <- rev(other$attached_state$columns)
  expect_identical(new_grouping_spec("attached_state", other = other), spec)
  expect_equal(grouping_evaluate(grouping_source(s5_record(numeric())), spec)$groups, 0L)
})

test_that("bins use prefix values, dependencies and units and refresh after value operations", {
  record <- s5_record(c(2, 8, 12, 18)); ctx <- m8_context(record); raw <- dataset_prepared_data(record)
  creator <- new_preparation_step("calibrate", list(variable = "MEDI", multiplier = 2,
    offset = 0, reference = "", output = "MEDI_twice"), ctx)
  bin <- s5_step(record, s5_spec(cuts = 10, variable = "MEDI_twice"))
  result <- m8_preview(record, new_recipe(list(creator, bin)))
  expect_equal(grouping_evaluate(grouping_source(result$candidate), result$comparison$grouping)$sizes, c(1L, 3L))
  for (recipe in list(new_recipe(list(bin, creator)), new_recipe(list(bin))))
    expect_error(m8_preview(record, recipe), "Grouping variables are unavailable at this step: MEDI_twice")
  disabled <- creator; disabled$enabled <- FALSE
  expect_error(m8_preview(record, new_recipe(list(disabled, bin))), "Grouping variables are unavailable at this step: MEDI_twice")
  # Editing in place changes active memberships before the next group-aware step.
  edit <- new_preparation_step("calibrate", list(variable = "MEDI", multiplier = 2, offset = 0, reference = ""), ctx)
  bin <- s5_step(record, s5_spec(cuts = 10))
  evaluated <- evaluate_preparation(raw, new_recipe(list(bin, edit)), ctx, details = TRUE)
  expect_equal(as.integer(dplyr::group_size(evaluated$data)), c(1L, 3L))
  expect_identical(record$raw_payload, s5_record(c(2, 8, 12, 18))$raw_payload)
  ctx$grouping_units$MEDI$conflict <- TRUE
  expect_error(evaluate_preparation(raw, new_recipe(list(bin)), ctx), "conflicting or incomplete units")
  prefix <- preparation_recipe_context(m8_context(record), new_recipe(list(creator)))
  expect_true("MEDI_twice" %in% names(prefix$variables))
  expect_identical(prefix$grouping_units$MEDI_twice$unit, "lx")
  expect_false("MEDI_twice" %in% names(m8_context(record)$variables))
  conflict <- new_dataset_record(raw, "Conflicting unit metadata", new_source_manifest("synthetic"),
    factual_metadata = list(variables = list(MEDI = list(unit = c("lx", "W/m2")))))
  expect_error(grouping_evaluate(grouping_source(conflict), s5_spec()), "conflicting or incomplete units")
})

test_that("plot copies keep complete settings through deselection and changes of main", {
  src <- grouping_source(s5_record()); spec <- s5_spec(c("participant", "numeric_bin", "category", "attached_state"))
  state <- new_grouping_state(src, spec)
  state <- grouping_edit_plot(state, src, "custom")
  original <- state$plot_draft
  state <- grouping_edit_plot(state, src, "custom", character())
  state$main_applied <- new_grouping_spec()
  state <- grouping_edit_plot(state, src, "custom", grouping_migrate_spec(spec)$keys)
  expect_identical(state$plot_draft, original)
  expect_identical(state$plot_applied$mode, "participant")
  state <- grouping_apply_plot(state, src)
  expect_identical(state$plot_applied, original)
  expect_identical(grouping_edit_plot(state, src, "participant")$plot_draft$mode, "participant")
  src$data$MEDI <- NULL
  expect_error(grouping_apply_plot(state, src), "MEDI.*unavailable")
})

test_that("unit checks use retained source identities at the recipe position", {
  data <- dataset_prepared_data(s5_record(c(2, 4, 8, 16)))
  data$llw_source_dataset_id <- c("a", "a", "b", "b")
  data$file_group_id <- c("D1:1", "D1:1", "D2:1", "D2:1")
  source <- function(ns, id, unit) new_metadata_source_namespace(ns, ns, "synthetic",
    records = list(dataset_inventory = data.frame(dataset_id = id),
      variable_inventory = data.frame(dataset_id = id, file_group_id = paste0(id, ":1"), name = "MEDI", unit = unit)))
  record <- new_dataset_record(data, "Mixed units", new_source_manifest("synthetic"),
    metadata_bundle = new_metadata_bundle(list(a = source("a", "D1", "lx"), b = source("b", "D2", "W/m2"))))
  ctx <- m8_context(record)
  keep <- new_preparation_step("participants", list(identity_columns = ctx$identity_columns,
    identities = ctx$identities[ctx$identities$llw_source_dataset_id == "a", , drop = FALSE]), ctx)
  bins <- s5_step(record, s5_spec(cuts = 3))
  result <- m8_preview(record, new_recipe(list(keep, bins)))
  expect_equal(nrow(dataset_prepared_data(result$candidate)), 2L)
  expect_identical(grouping_source(result$candidate)$grouping_units$MEDI$unit, "lx")
  evaluated <- evaluate_preparation(data, new_recipe(list(keep, bins)), ctx, details = TRUE)
  expect_identical(evaluated$variables_after[[1L]]$MEDI$grouping_unit, list(unit = "lx", conflict = FALSE))
  expect_error(m8_preview(record, new_recipe(list(bins, keep))), "conflicting or incomplete units")
  unmatched <- data[1L, ]; unmatched$llw_source_dataset_id <- "unknown source"
  expect_error(grouping_evaluate(preparation_grouping_source(unmatched, ctx), s5_spec()), "conflicting or incomplete units")
  unmatched$llw_source_dataset_id <- NA_character_
  expect_error(grouping_evaluate(preparation_grouping_source(unmatched, ctx), s5_spec()), "conflicting or incomplete units")

  # A single namespace is not a proven source when its typed dataset ID is absent.
  unqualified <- data[1:2, ]; unqualified$llw_source_dataset_id <- NULL
  unqualified$file_group_id <- c("f1", "f2")
  for (id in c(NA_character_, " ", "known_dataset")) {
    ns <- new_metadata_source_namespace("a", "a", "synthetic", records = list(
      dataset_inventory = data.frame(dataset_id = id),
      variable_inventory = data.frame(dataset_id = id, file_group_id = c("f1", "f2"),
        name = "MEDI", unit = c("lx", "W/m2"))))
    rec <- new_dataset_record(unqualified, "Source identity", new_source_manifest("synthetic"),
      metadata_bundle = new_metadata_bundle(list(a = ns)))
    src <- preparation_grouping_source(unqualified[1L, , drop = FALSE], m8_context(rec))
    if (is.na(id) || !nzchar(trimws(id)))
      expect_error(grouping_evaluate(src, s5_spec()), "conflicting or incomplete units")
    else expect_equal(grouping_evaluate(src, s5_spec())$rows, 1L)
  }
})

test_that("custom configured keys survive dataset returns and fail visibly after a lost producer", {
  first <- s5_record(1:10); first$analysis_settings$initial_grouping <- s5_spec()
  second <- s5_record(1:5)
  record <- shiny::reactiveVal(first)
  shiny::testServer(grouping_server, args = list(dataset = shiny::reactive(record()),
    main_grouping = shiny::reactive(record()$analysis_settings$initial_grouping)), {
    result <- session$getReturned(); session$flushReact()
    do.call(session$setInputs, stats::setNames(list("custom"), paste0(prefix(), "-plot_mode")))
    session$flushReact()
    original <- state()$plot_draft
    record(second); session$flushReact()
    record(first); session$flushReact()
    expect_identical(state()$plot_draft, original)
    # The applied main definition can change while the explicit plot copy stays.
    changed <- first
    changed$analysis_settings$initial_grouping <- new_grouping_spec()
    data <- dataset_prepared_data(changed); data$MEDI <- NULL
    changed$prepared_payload <- serialize(data, NULL)
    record(changed); session$flushReact()
    expect_match(output$overview$html, "MEDI.*unavailable")
    expect_match(output$plot_actions$html, "disabled")
    expect_identical(state()$plot_draft, original)
    do.call(session$setInputs, stats::setNames(list("participant"), paste0(prefix(), "-plot_mode")))
    session$flushReact()
    expect_false(inherits(plot_preview(), "error"))
  })
})

test_that("Prepare saves configured keys, rejects invalid edits, and retains the applied definition", {
  record <- shiny::reactiveVal(s5_record(1:10)); original <- shiny::isolate(record())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(record()), runtime = runtime,
    on_commit = m8_commit(record), flow = TRUE), {
    returned <- session$getReturned()
    m8_wait(session, function() !is.null(returned$context()))
    m8_set_form(session, returned$context())
    session$setInputs(preparation_category = "grouping", grouping_new_key = "numeric_bin", grouping_add = 1L,
      grouping_bin_variable = "MEDI", grouping_bin_cuts = "5, 10")
    session$setInputs(save_step = 1L)
    m8_wait(session, function() !is.null(returned$preview()))
    expect_equal(returned$preview()$comparison$grouping$other$numeric_bin$cuts, c(5, 10))
    expect_length(record()$recipe$steps, 0L)
    session$setInputs(displayed_preview = preview()$display_id, apply_preview = preview()$display_id, apply = 1L)
    m8_wait(session, function() record()$revision == 1L && !is.null(returned$context()))
    expect_equal(preparation_recipe_grouping(record()$recipe)$other$numeric_bin$cuts, c(5, 10))
    edit_step(record()$recipe$steps[[1L]]$id)
    loaded <- loading_form() %||% form_base()
    expect_equal(loaded$grouping_bin_variable, "MEDI")
    values <- loaded; values$grouping_bin_cuts <- "10, 5"
    do.call(session$setInputs, c(values, list(preparation_category = "grouping")))
    session$setInputs(save_step = 2L)
    expect_equal(returned$recipe()$steps[[1L]]$parameters$arguments$other$numeric_bin$cuts, c(5, 10))
    expect_identical(record()$raw_payload, original$raw_payload)
  })
})
