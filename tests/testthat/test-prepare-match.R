test_that("a lookup accepts one or several grouping levels and keeps NA keys separate", {
  # Named edge case. Distinct padded and unpadded IDs, missing lookup ID, a partial site
  # mapping and a numeric field with a decimal comma.
  raw <- data.frame(
    Id = c("001", "1", "002", "003"),
    Datetime = as.POSIXct("2026-03-15", tz = "Europe/Berlin") + 0:3 * 10,
    site = c("East", "East", "West", "West"),
    room = c("A", "B", "A", "B"),
    MEDI = c(0, 1, NA, 2)
  )
  groups <- new_grouping_spec(
    c("category", "participant"),
    "Europe/Berlin",
    other = list(
      category = list(columns = c("site", "room"), include_unused = FALSE)
    )
  )
  rec <- new_dataset_record(
    raw,
    "Synthetic · padded identifiers",
    new_source_manifest("synthetic", source_timezone = "Europe/Berlin"),
    analysis_settings = list(
      primary_variable = "MEDI",
      initial_grouping = groups,
      timeline = "participant"
    )
  )
  ctx <- m8_context(rec)
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeLines(
    c(
      "Preamble",
      "subject;place;group;extra",
      "001;East;A;1,25",
      "1;East;B;2,5",
      ";West;B;3,75"
    ),
    file
  )
  a <- list(
    source = match_read(
      file,
      "lookup.csv",
      header = 2L,
      delimiter = ";",
      decimal = ","
    ),
    spec = groups,
    zone = ctx$timezone,
    mapping = c("group", "place", "subject", ""),
    fields = "extra",
    targets = "joined",
    types = "number"
  )
  steps <- function()
    new_recipe(list(new_preparation_step("match_table", a, ctx)))
  run <- function() evaluate_preparation(raw, steps(), ctx, details = TRUE)
  expect_identical(match_levels(groups)$column[1:2], c("room", "site"))
  z <- run()
  expect_identical(z$data$joined, c(1.25, 2.5, NA_real_, NA_real_))
  expect_identical(z$data$MEDI, raw$MEDI)
  expect_identical(z$data$Id, raw$Id)
  expect_identical(z$data$Datetime, raw$Datetime)
  expect_identical(z$grouping, groups)
  expect_identical(z$column_notes[[1]]$match$missing, 1L)
  p <- z$column_notes[[1]]$match$people
  expect_identical(p$Before, p$After)
  expect_identical(p$Before, p$Matched + p$Unmatched)
  a$mapping[3] <- ""
  expect_identical(run()$data$joined, c(1.25, 2.5, NA_real_, 3.75))
  a$mapping[2] <- ""
  expect_error(run(), "duplicate keys")
  a$mapping[] <- ""
  expect_error(run(), "at least one active")
  a$mapping[3] <- "subject"
  expect_identical(run()$data$joined, z$data$joined)
  a$targets <- "MEDI"
  expect_error(run(), "already exists")
  a$targets <- "joined"
  a$source$decimal <- "."
  expect_error(run(), "decimal mark")
  expect_identical(dataset_raw_data(rec), raw)
})

test_that("a renamed lookup identifies its dependent step before saving", {
  original <- list(targets = "room", types = "number")
  changed <- list(targets = "zone", types = "number")
  filter <- new_recipe_step(
    "variable",
    list(arguments = list(variable = "room", mode = "range"))
  )
  steps <- list(
    new_recipe_step("match_table", list(arguments = original)),
    filter
  )
  recipe <- new_recipe(steps)
  steps[[1]]$parameters$arguments <- changed
  expect_error(
    preparation_retarget_following(recipe, new_recipe(steps), steps[[1]]$id),
    "Step 2 .*Variable condition.*room"
  )
  steps[[1]]$parameters$arguments <- list(targets = "room", types = "text")
  expect_error(
    preparation_retarget_following(recipe, new_recipe(steps), steps[[1]]$id),
    "as a number"
  )
  steps[[2]]$enabled <- FALSE
  expect_identical(
    preparation_retarget_following(recipe, new_recipe(steps), steps[[1]]$id),
    new_recipe(steps)
  )
})

test_that("a grouping edit keeps the table and requires confirmation of the new key layout", {
  original <- grouping_initialize_record(m8_record())
  ctx <- m8_context(original)
  group <- new_preparation_step(
    "grouping",
    list(action = "set", keys = c("participant", "local_date", "weekday")),
    ctx
  )
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeLines(c("subject,site", "P01,East", "P02,West"), file)
  a <- list(
    source = match_read(file, "lookup.csv"),
    spec = ctx$initial_grouping,
    zone = ctx$timezone,
    mapping = c("subject", ""),
    fields = "site",
    targets = "site",
    types = "text"
  )
  old <- new_preparation_step("match_table", a, ctx)
  stale <- new_recipe(list(group, old))
  expect_identical(match_pending_step(ctx, stale)$index, 2L)
  expect_error(m8_preview(original, stale), "Grouping or local time changed")
  entered <- preparation_recipe_context(ctx, new_recipe(list(group)))
  revised <- match_edit_for_groups(a, entered)
  expect_identical(revised$mapping, c("subject", "", ""))
  expect_identical(revised$source, a$source)
  entered$grouping <- new_grouping_spec("weekday")
  expect_identical(match_edit_for_groups(a, entered)$mapping, c("", ""))
  expect_error(
    match_arguments(match_edit_for_groups(a, entered)),
    "at least one active"
  )
  original <- preparation_stage_recipe(
    original,
    stale,
    preparation_binding(original)
  )
  r <- shiny::reactiveVal(original)
  runtime <- new_session_runtime(
    resolve_runtime_profile("local", workers = 0),
    start_workers = FALSE
  )
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(
    prepare_server,
    args = list(
      dataset = shiny::reactive(r()),
      runtime = runtime,
      on_commit = m8_commit(r),
      flow = TRUE
    ),
    {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      expect_identical(pending_match()$index, 2L)
      expect_null(preview())
      expect_match(output$join_check_at_save$html, "Review keys in step 2")
      expect_match(output$join_recheck$html, "Review keys in step 2")
      session$setInputs(join_review_near_save = 1)
      expect_identical(editing_id(), old$id)
      values <- loading_form()
      values$preparation_category <- "values"
      values$step_type <- "participants"
      values$value_type <- "match_table"
      do.call(session$setInputs, values)
      expect_true(checking_match())
      expect_identical(form()$join, revised)
      session$setInputs(save_step = 1)
      expect_null(pending_match())
      expect_identical(recipe()$steps[[2]]$parameters$arguments, revised)
      m8_wait(session, function() !is.null(preview()))
      expect_identical(
        preview()$comparison$after$rows,
        nrow(dataset_raw_data(original))
      )
      expect_identical(r()$prepared_payload, original$prepared_payload)

      # Change source and Back must distinguish a saved match from a draft.
      session$setInputs(join_change = 1)
      expect_true(dirty())
      expect_match(result$notice(), "edits are not saved")
      session$setInputs(join_back = 1)
      expect_false(dirty())
      expect_identical(form()$join, revised)
      expect_false(grepl("edits are not saved", result$notice()))
      m8_wait(session, function() !is.null(preview()))
      expect_identical(
        preview()$comparison$after$rows,
        nrow(dataset_raw_data(original))
      )

      id <- environment(join_editor$restore)$id("as2")
      do.call(session$setInputs, stats::setNames(list("other_site"), id))
      expect_true(dirty())
      session$setInputs(join_change = 2)
      session$setInputs(join_back = 2)
      expect_true(dirty())
      expect_identical(form()$join$targets, "other_site")
      expect_match(result$notice(), "edits are not saved")
      expect_identical(recipe()$steps[[2]]$parameters$arguments, revised)
    }
  )
})

test_that("an unread source cannot apply an earlier saved comparison from its editor", {
  original <- grouping_initialize_record(m8_record())
  saved <- new_recipe(list(m8_clock(m8_context(original))))
  staged <- preparation_stage_recipe(
    original,
    saved,
    preparation_binding(original)
  )
  r <- shiny::reactiveVal(staged)
  runtime <- new_session_runtime(
    resolve_runtime_profile("local", workers = 0),
    start_workers = FALSE
  )
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(
    prepare_server,
    args = list(
      dataset = shiny::reactive(r()),
      runtime = runtime,
      on_commit = m8_commit(r),
      flow = TRUE
    ),
    {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      session$setInputs(preview = 1L)
      m8_wait(session, function() !is.null(result$preview()))
      session$setInputs(
        preparation_category = "values",
        value_type = "match_table",
        flow_view = "edit"
      )
      m8_wait(session, function() !is.null(result$preview()))
      receipt <- result$preview()$display_id
      session$setInputs(displayed_preview = receipt, apply_preview = receipt)
      expect_false(dirty())
      expect_true(environment(update_button)$button_states$apply$disabled)
      expect_match(output$join_scope$html, "This source has not been read")
      session$setInputs(apply = 1L)
      expect_identical(r()$revision, original$revision)
      expect_match(result$notice(), "Review result")
      session$setInputs(flow_view = "result")
      expect_match(output$join_scope$html, "Apply uses the saved recipe only")
      expect_false(environment(update_button)$button_states$apply$disabled)
      session$setInputs(apply = 2L)
      expect_identical(r()$recipe, saved)
      expect_equal(r()$revision, original$revision + 1L)
    }
  )
})
