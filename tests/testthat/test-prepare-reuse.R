test_that("a transported preview keeps full history, precise day selections and stale guards", {
  x <- m8_record(edges = TRUE)
  x <- rename_dataset_record(x, "Prior name change")
  recipe <- new_recipe(list(m8_clock(m8_context(x))))
  req <- list(action = "preview", record = x, recipe = recipe, budget = 1024^3)
  full <- preparation_task_worker(req)
  wire <- preparation_pack(full, req)
  expect_true(wire$packed)
  expect_null(wire$candidate$raw_payload)
  expect_null(wire$candidate$history)
  kept <- preparation_unpack(unserialize(serialize(wire, NULL)), req)
  expect_identical(kept$candidate, full$candidate)
  expect_identical(kept$comparison, full$comparison)
  expect_identical(undo_dataset_record(kept$candidate)$prepared_payload, x$prepared_payload)
  stale <- req
  stale$record$revision <- stale$record$revision + 1L
  expect_error(preparation_unpack(wire, stale), "comparison changed")
  stale <- req
  stale$recipe <- new_recipe()
  expect_error(preparation_unpack(wire, stale), "comparison changed")
  req$action <- "view"
  req$view <- list(step = "all", id = "P02", day = "2026-03-29")
  fresh <- preparation_task_worker(req)
  req$view_cache <- kept$view_cache
  again <- preparation_task_worker(req)
  expect_true(again$reused_cache)
  expect_identical(again$view, fresh$view)
  req$view$step <- "only:1"
  expect_false(isTRUE(preparation_task_worker(req)$reused_cache))
})

test_that("inspection reuse tracks source, measurement, revision and metadata changes", {
  x <- m8_record()
  req <- list(record = x, recipe = new_recipe(), budget = 1024^3, action = "inspect",
    keep_inspection = TRUE, focus_variable = "MEDI")
  inspected <- preparation_task_worker(req)
  expect_identical(inspected$inspection$key, preparation_inspection_key(x))
  req$inspection <- inspected$inspection
  req$record$factual_metadata$site <- "New field"
  req$inspection$context$rows <- 1L
  expect_identical(preparation_task_worker(req)$context, inspected$context)
  req$record <- rename_dataset_record(x, "New name")
  expect_equal(preparation_task_worker(req)$context$rows, inspected$context$rows)
  req$record <- x
  req$record$raw_payload[1] <- as.raw(0)
  expect_error(preparation_task_worker(req), "checksum")
})

test_that("a focus handover after Apply retains only the actual committed whole-day result", {
  x <- m8_record()
  step <- new_preparation_step("calibrate",
    list(variable = "MEDI", multiplier = 0.8, offset = 0, reference = "", output = "adj"), m8_context(x))
  recipe <- new_recipe(list(step))
  req <- list(action = "preview", record = x, recipe = recipe, budget = 1024^3, focus_variable = "MEDI")
  p <- preparation_task_worker(req)
  committed <- preparation_commit_record(x, p$candidate, p$binding)
  p$binding <- preparation_binding(committed)
  moved <- preparation_applied_focus(p, p$context, committed, "adj")
  expect_identical(moved$context$requested_variable, "adj")
  req$record <- committed
  req$focus_variable <- "adj"
  expect_identical(moved$comparison$view, preparation_task_worker(req)$comparison$view)
  expect_null(preparation_applied_focus(p, p$context, committed, "MEDI"))
  expect_null(preparation_applied_focus(p, p$context, x, "adj"))
  p$comparison$view$selection_step <- "only:1"
  expect_null(preparation_applied_focus(p, p$context, committed, "adj"))
})

test_that("day and clock keys match original calendar definitions around clock changes", {
  for (zone in c("Europe/Berlin", "Australia/Lord_Howe", "UTC")) {
    for (date in c("2023-10-29","2024-04-07","2024-03-31")) {
      time <- seq(as.POSIXct(date, tz = zone), by = "10 min", length.out = 159)
      for (t in list(c(time, time[2]), c(time, time[2]+0.0000002))) {
        expect_identical(preparation_day_labels(t, zone), format(t, "%Y-%m-%d", tz = zone))
        diag <- preparation_time_diagnostics(data.frame(Id = "test", Datetime = t))
        expect_equal(diag$Repeated_clocks, sum(duplicated(format(t, "%Y-%m-%d %H:%M:%OS6"))))
      }
    }
  }
  expect_length(preparation_day_labels(as.POSIXct(character(), tz = "UTC"), "UTC"), 0)
})

test_that("a choice during inspection belongs to just the source where it was made", {
  server <- function(input, output, session) {
    source_key <- shiny::reactiveVal("A")
    ctx <- shiny::reactiveVal(NULL)
    checking <- shiny::reactiveVal(TRUE)
    form_loading <- shiny::reactiveVal(NULL)
    flow <- preparation_flow_navigation(input, output, session, ctx,
      function() "calibrate", function() NULL, form_loading, function() FALSE,
      function() list(), function(x) NULL, checking, source_key)
  }
  shiny::testServer(server, {
    session$flushReact()
    session$setInputs(flow_add = 1L, flow_pick_calibrate = 1L)
    expect_identical(flow$view(), "choose")
    expect_match(output$pending_operation$html, "Transform")
    source_key("B")
    session$flushReact()
    expect_identical(flow$view(), "result")
    expect_null(output$pending_operation)
    session$setInputs(flow_add = 2L)
    checking(FALSE)
    session$flushReact()
    expect_identical(flow$view(), "result")
    checking(TRUE)
    session$setInputs(flow_add = 3L, flow_pick_calibrate = 2L)
    session$setInputs(flow_pick_duration = 1L)
    expect_match(output$pending_operation$html, "Duration")
    ctx(list(rows = 42L))
    checking(FALSE)
    form_loading(list())
    session$flushReact()
    expect_identical(flow$view(), "choose")
    form_loading(NULL)
    session$flushReact()
    expect_identical(flow$view(), "edit")
    expect_null(output$pending_operation)
  })
})

test_that("a hidden comparison is ready without a save or a plot receipt", {
  record <- shiny::reactiveVal(m8_record())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0L),
                                 start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(record()),
    runtime = runtime, on_commit = m8_commit(record), active = shiny::reactive(TRUE),
    flow = TRUE), {
    m8_wait(session, function() !is.null(context()))
    m8_set_form(session, context())
    session$setInputs(flow_add = 1L, flow_view = "choose")
    m8_wait(session, function() !is.null(preview()) && !busy() && is.null(pending()))
    expect_false(displayed())
    expect_match(as.character(status_message()), "Comparison ready")
    expect_false(grepl("Updating", as.character(status_message())))
    session$setInputs(flow_result = 1L, flow_view = "result")
    expect_false(displayed())
    expect_match(as.character(status_message()), "Updating the displayed result")
    session$setInputs(displayed_preview = preview()$display_id)
    expect_true(displayed())
    expect_match(as.character(status_message()), "Showing the original observations")
    enqueue("preview")
    expect_identical(notice(), "Original day view queued.")
    expect_false(displayed())
    m8_wait(session, function() !is.null(preview()) && !busy() && is.null(pending()))
    expect_identical(record()$revision, 0L)
  })
})
