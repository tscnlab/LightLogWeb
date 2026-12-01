test_that("production defaults apply only to fresh records", {
  record <- grouping_example_record()
  fresh <- grouping_initialize_record(record)
  expect_identical(fresh$analysis_settings$initial_grouping, new_grouping_spec())
  expect_identical(fresh$raw_payload, record$raw_payload)
  expect_identical(fresh$prepared_payload, record$prepared_payload)
  expect_identical(fresh$recipe, record$recipe)
  explicit <- record
  explicit$analysis_settings$initial_grouping <- new_grouping_spec(character())
  expect_identical(grouping_initialize_record(explicit), explicit)
  legacy <- record
  legacy$recipe <- new_recipe(list(new_preparation_step("grouping",
    list(action = "set", keys = "participant"), m8_context(record))))
  expect_identical(grouping_initialize_record(legacy), legacy)
  draft <- preparation_stage_recipe(record, legacy$recipe, preparation_binding(record))
  expect_identical(grouping_initialize_record(draft), draft)
  expect_identical(dashboard_grouping_summary(draft)$state, "legacy")
  for (key in c("active_grouping", "grouping")) {
    legacy <- record
    legacy$analysis_settings[[key]] <- character()
    expect_identical(grouping_initialize_record(legacy), legacy)
  }
  expect_identical(preparation_recipe_context(m8_context(fresh), new_recipe())[["grouping"]], new_grouping_spec())
  expect_null(preparation_recipe_context(m8_context(record), new_recipe())[["grouping"]])
})

test_that("plot Apply rejects stale effective metadata context", {
  base <- grouping_example_record()
  with_unit <- function(unit) new_dataset_record(dataset_raw_data(base), "Units", base$source_manifest,
    factual_metadata = list(variables = list(MEDI = list(unit = unit))),
    analysis_settings = list(primary_variable = "MEDI"), id = base$id)
  first <- with_unit("lx")
  changed <- with_unit("W/m2")
  expect_identical(first$prepared_payload, changed$prepared_payload)
  expect_error(grouping_store_plot(changed, new_plot_grouping("pooled"), grouping_source(first)$binding), "Prepared data changed")
})

test_that("plot Apply survives preparation publication without changing metric groups", {
  shiny::testServer(function(input, output, session) {
    store <- new_session_store("local", grouping_initialize_record)
    store$dispatch(new_session_event("add", value = grouping_example_record()))
    session$userData$store <- store
  }, {
    store <- session$userData$store
    original <- store$selected_dataset()
    ctx <- m8_context(original)
    recipe <- new_recipe(list(new_preparation_step("grouping",
      list(action = "set", keys = "local_date"), ctx)))
    preview <- m8_preview(original, recipe)
    store$stage_preparation(recipe, preparation_binding(original))
    reference <- grouping_evaluate(grouping_source(original), grouping_applied_spec(original))$calculation_ref
    store$commit_plot_grouping(new_plot_grouping("pooled"), grouping_source(original)$binding)
    changed <- store$selected_dataset()
    expect_identical(changed$analysis_settings$plot_grouping$mode, "pooled")
    expect_identical(changed$revision, original$revision)
    expect_identical(changed$recipe, original$recipe)
    expect_identical(changed$history, original$history)
    expect_identical(changed$prepared_payload, original$prepared_payload)
    expect_identical(preparation_saved_recipe(changed), recipe)
    expect_identical(grouping_evaluate(grouping_source(changed), grouping_applied_spec(changed))$calculation_ref, reference)
    applied <- store$commit_preparation(preview$candidate, preview$binding)
    expect_identical(applied$analysis_settings$plot_grouping$mode, "pooled")
    expect_identical(grouping_applied_spec(applied)$keys, "local_date")
    expect_identical(dashboard_grouping_summary(applied)$detail, "Local date")
    restored <- validate_dataset_record(unserialize(serialize(applied, NULL)))
    expect_identical(restored$analysis_settings$plot_grouping, new_plot_grouping("pooled"))
    undo <- undo_dataset_record(applied)
    undo <- preparation_commit_record(applied, undo, preparation_binding(applied))
    expect_identical(undo$analysis_settings$plot_grouping$mode, "pooled")
    expect_identical(undo$raw_payload, original$raw_payload)
    expect_error(store$commit_plot_grouping(new_plot_grouping(), grouping_source(original)$binding), "Prepared data changed")
  })
})

test_that("the production Group uses only committed state and its own Apply", {
  record <- grouping_example_record()
  app <- lightlogweb_app(profile = "local", workers = 0L,
    initial_records = list(record), initial_panel = "group",
    registry_loader = function(...) stop("Offline"))
  html <- htmltools::renderTags(environment(app$serverFuncSource())$ui)$html
  expect_match(html, 'data-value="group"', fixed = TRUE)
  expect_match(html, 'id="grouping-go_prepare"', fixed = TRUE)
  shiny::testServer(app, {
    session$setInputs(main_nav = "group")
    session$flushReact()
    expect_identical(grouping$main()$keys, c("participant", "local_date"))
    expect_identical(grouping$plot()$mode, "participant")
    session$setInputs(`grouping-g1_-plot_mode` = "inherit")
    expect_identical(grouping$state()$plot_draft$mode, "inherit")
    expect_null(store$selected_dataset()$analysis_settings$plot_grouping)
    session$setInputs(`grouping-g1_-apply_plot` = 1L)
    expect_identical(store$selected_dataset()$analysis_settings$plot_grouping$mode, "inherit")
    before <- store$selected_dataset()
    step <- new_preparation_step("grouping", list(action = "set", keys = "participant"), m8_context(before))
    recipe <- new_recipe(list(step))
    store$stage_preparation(recipe, preparation_binding(before))
    session$flushReact()
    expect_identical(grouping$main()$keys, c("participant", "local_date"))
    preview <- m8_preview(store$selected_dataset(), recipe)
    store$commit_preparation(preview$candidate, preview$binding)
    session$flushReact()
    expect_identical(grouping$main()$keys, "participant")
    expect_identical(grouping$plot_result()$spec$keys, "participant")
    expect_identical(dashboard_grouping_summary(store$selected_dataset())$detail, "Participant")
    messages <- list()
    session$sendInputMessage <- function(inputId, message)
      messages[[length(messages) + 1L]] <<- list(id = inputId, message = message)
    session$setInputs(`grouping-go_prepare` = 1L)
    expect_true(any(vapply(messages, function(x) identical(x$id, "main_nav") &&
      identical(x$message$value, "prepare"), logical(1))))
    session$setInputs(main_nav = "prepare")
    m8_wait(session, function() !is.null(prepared$context()))
    values <- preparation_form_defaults(prepared$context())
    names(values) <- paste0("prepare-", names(values))
    do.call(session$setInputs, values)
    prepared$open_grouping()
    session$flushReact()
    expect_identical(output[["prepare-flow_editing"]], "yes")
    expect_identical(store$selected_dataset()$raw_payload, record$raw_payload)
  })
})

test_that("legacy recipe groups stay explicit until a semantic grouping is applied", {
  record <- grouping_example_record()
  record$revision <- 1L
  expect_null(grouping_applied_spec(record))
  expect_identical(dashboard_grouping_summary(record)$state, "legacy")
  expect_identical(grouping_initialize_record(record), record)
  shiny::testServer(grouping_server, args = list(dataset = shiny::reactive(record),
    main_grouping = shiny::reactive(grouping_applied_spec(record))), {
    expect_identical(output$available, "legacy")
    expect_null(session$getReturned()$state())
  })
  step <- new_preparation_step("grouping", list(action = "set", keys = character()), m8_context(record))
  record$recipe <- new_recipe(list(step))
  expect_length(grouping_applied_spec(record)$keys, 0L)
  expect_identical(dashboard_grouping_summary(record)$label, "One pooled group")
})

test_that("individual metrics explicitly resolve inherited or pooled groups", {
  source <- grouping_source(grouping_example_record())
  main <- new_grouping_spec()
  expect_identical(resolve_metric_grouping(main), main)
  pooled <- resolve_metric_grouping(main, ungrouped = TRUE)
  expect_length(pooled$keys, 0L)
  expect_equal(grouping_evaluate(source, pooled)$groups, 1L)
  expect_false(identical(grouping_reference(source, pooled), grouping_reference(source, main)))
  expect_identical(main, new_grouping_spec())
  expect_error(resolve_metric_grouping(main, NA), "Choose")
})

test_that("Only-step preview wording follows group colours", {
  record <- grouping_initialize_record(grouping_example_record())
  ctx <- m8_context(record)
  step <- new_preparation_step("grouping", list(action = "set", keys = "local_date"), ctx)
  view <- preparation_recipe_view(dataset_prepared_data(record), new_recipe(list(step)), ctx,
    list(step = "only:1"))
  expect_match(view$transformation_note, "Teal: after this step", fixed = TRUE)
  coloured <- preparation_group_plot_view(view, TRUE)
  expect_match(coloured$transformation_note, "Colors: groups after this step", fixed = TRUE)
  expect_false(grepl("Teal: after this step", coloured$transformation_note, fixed = TRUE))
  expect_false(grepl("Teal:", coloured$caption, fixed = TRUE))
  expect_match(coloured$caption, "Colors: groups after this step", fixed = TRUE)
  creator <- new_preparation_step("calibrate", list(variable = "MEDI", multiplier = 2,
    offset = 0, reference = "", output = "double"), ctx)
  derived <- preparation_recipe_view(dataset_prepared_data(record), new_recipe(list(creator)), ctx, list(step = "all"))
  expect_match(derived$caption, "Teal:", fixed = TRUE)
  expect_false(grepl("Teal:", preparation_group_plot_view(derived, TRUE)$caption, fixed = TRUE))
})
