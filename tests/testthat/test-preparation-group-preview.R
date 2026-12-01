group_preview_record <- function(n = 12L) {
  raw <- data.frame(Id = "A", Datetime = as.POSIXct("2026-01-05", tz = "UTC") + seq(0, n - 1) * 10,
    MEDI = seq_len(n), file_group_id = "one", State = rep(c("A", "B", "A"), length.out = n))
  new_dataset_record(raw, "Group preview", new_source_manifest("synthetic", source_timezone = "UTC"),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
}

group_preview_step <- function(record, keys, action = "set", ...) new_preparation_step("grouping",
  utils::modifyList(list(action = action, keys = keys, timezone = "prepared", temporal = list()), list(...)), m8_context(record))

test_that("before and after membership follow Whole Through and Only step comparisons", {
  r <- group_preview_record()
  ctx <- m8_context(r)
  raw <- dataset_prepared_data(r)
  category <- group_preview_step(r, "category", other = list(category = list(columns = "State", include_unused = FALSE)))
  pool <- group_preview_step(r, character())
  recipe <- new_recipe(list(category, pool))
  whole <- preparation_recipe_view(raw, recipe, ctx)
  through <- preparation_recipe_view(raw, recipe, ctx, list(step = "1"))
  only <- preparation_recipe_view(raw, recipe, ctx, list(step = "only:2"))
  expect_equal(whole$groups$after$total, 1L)
  expect_equal(through$groups$after$total, 2L)
  expect_equal(only$groups$before$total, 2L)
  expect_equal(only$groups$after$total, 1L)
  expect_identical(only$before_label, "Before step 2")
  expect_identical(through$after_label, "Through step 1")
  expect_equal(only$groups$before$details$All_rows, c(8L, 4L))
  expect_equal(whole$plot$Value, whole$plot$Preview_value)
  add <- group_preview_step(r, "participant", "add")
  after_add <- preparation_recipe_view(raw, new_recipe(list(category, add)), ctx, list(step = "only:2"))
  expect_setequal(after_add$groups$after$spec$keys, c("participant", "category"))
  expect_equal(after_add$groups$before$total, after_add$groups$after$total)
})

test_that("membership and runs survive line sampling, duplicates and key reordering", {
  r <- group_preview_record(6000L)
  raw <- dataset_prepared_data(r)
  raw$State <- "A"; raw$State[3001] <- "B"
  r <- new_dataset_record(raw, "Sparse short group", new_source_manifest("synthetic"),
    analysis_settings = r$analysis_settings)
  keys <- c("participant", "category")
  step <- group_preview_step(r, keys, other = list(category = list(columns = "State", include_unused = FALSE)))
  view <- preparation_recipe_view(raw, new_recipe(list(step)), m8_context(r))
  expect_equal(nrow(view$plot), 2000L)
  expect_equal(nrow(view$groups$after$points), 6000L)
  expect_equal(sort(view$groups$after$details$All_rows), c(1L, 5999L))
  expect_equal(length(unique(view$plot$After_run)), 2L) # brief B omitted, but A runs remain separate
  expect_equal(length(unique(view$groups$after$points$Run)), 3L)
  reordered <- step; reordered$parameters$arguments$keys <- rev(keys)
  other <- preparation_recipe_view(raw, new_recipe(list(reordered)), m8_context(r))
  expect_identical(view$groups$after$points$Group, other$groups$after$points$Group)
  expect_identical(view$plot$After_run, other$plot$After_run)
  doubled <- rbind(raw[1:12, ], raw[1:12, ])
  doubled$file_group_id <- rep(c("one", "two"), each = 12)
  stages <- preparation_group_stage(doubled, new_grouping_spec(c("participant", "category"),
    other = list(category = list(columns = "file_group_id", include_unused = FALSE))), m8_context(r))
  expect_equal(length(unique(stages$points$Recording)), 2L)
  expect_equal(length(unique(stages$points$Group)), 2L)
  expect_equal(nrow(stages$points), 24L)
})

test_that("repeated categories highlight all occurrences and empty levels add no marks", {
  r <- group_preview_record()
  raw <- dataset_prepared_data(r)
  raw$State <- factor(raw$State, levels = c("A", "B", "C"))
  spec <- new_grouping_spec("category", other = list(category = list(columns = "State", include_unused = TRUE)))
  stage <- preparation_group_stage(raw, spec, m8_context(r))
  expect_equal(stage$total, 3L)
  expect_equal(stage$empty, 1L)
  day <- preparation_group_day(stage, "A", "2026-01-05", "UTC")
  expect_equal(nrow(day$details), 2L)
  expect_equal(nrow(day$points), nrow(raw))
  cols <- preparation_group_colours(day$points$Group, day$points$Run, day$details$Group, "1")
  expect_equal(sum(cols == "#087D99"), 8L)
  empty <- preparation_group_stage(raw[FALSE, ], spec, m8_context(r))
  expect_equal(empty$total, 0L)
  expect_equal(nrow(empty$points), 0L)
})

test_that("line colours stay attached to group identity when ggplot orders separate recordings", {
  r <- group_preview_record()
  raw <- dataset_prepared_data(r)
  other <- raw; other$file_group_id <- "two"; other$MEDI <- other$MEDI + 20
  other$State <- rev(other$State)
  raw <- rbind(raw, other)
  r <- new_dataset_record(raw, "Overlapping recordings", new_source_manifest("synthetic"),
    analysis_settings = r$analysis_settings)
  step <- group_preview_step(r, "category", other = list(category = list(columns = "State", include_unused = FALSE)))
  view <- preparation_group_plot_view(preparation_recipe_view(raw, new_recipe(list(step)), m8_context(r)), TRUE)
  built <- ggplot2::ggplot_build(preparation_preview_plot(view, m8_context(r),
    preparation_axis_settings(r, list(scale = "linear"))))$data[[3L]]
  expect_equal(as.character(built$colour), view$plot$Group_colour[match(built$y, view$plot$Preview_value)])
})

test_that("dense group display uses exact timestamps and respects repeated DST hours", {
  r <- group_preview_record(4320L)
  step <- group_preview_step(r, "interval", temporal = list(interval = list(minutes = 1)))
  v <- preparation_recipe_view(dataset_prepared_data(r), new_recipe(list(step)), m8_context(r))
  expect_equal(v$groups$after$total, 720L)
  expect_equal(sum(v$groups$after$details$Day_rows), 4320L)
  strip <- preparation_group_strip(v)
  expect_true(strip$dense)
  expect_match(strip$note, "maximum 5")
  expect_no_error(ggplot2::ggplot_build(strip$plot))
  expect_no_error(ggplot2::ggplot_build(preparation_group_strip(v, "10")$plot))
  raw <- data.frame(Id = "A", Datetime = seq(as.POSIXct("2026-10-25", tz = "Europe/Berlin"),
    as.POSIXct("2026-10-26", tz = "Europe/Berlin") - 60, by = 60), MEDI = 100)
  stage <- preparation_group_stage(raw, new_grouping_spec("interval", temporal = list(interval = list(minutes = 60))), list())
  expect_equal(stage$total, 25L)
  expect_equal(sum(grepl("02:00:00", stage$labels)), 3L) # two starts, plus the preceding end
  expect_equal(length(unique(stage$points$Run)), 25L)
})

test_that("two strip rows retain coincident groups for the selected comparison", {
  r <- group_preview_record()
  raw <- dataset_prepared_data(r)
  other <- raw
  other$file_group_id <- "two"
  other$State <- ifelse(raw$State == "A", "B", "A")
  raw <- rbind(raw, other)
  r <- new_dataset_record(raw, "Coincident categories", new_source_manifest("synthetic"),
    analysis_settings = r$analysis_settings)
  step <- group_preview_step(r, "category", other = list(category = list(columns = "State", include_unused = FALSE)))
  recipe <- new_recipe(list(step, group_preview_step(r, character())))
  view <- preparation_recipe_view(raw, recipe, m8_context(r), list(step = "1"))
  strip <- preparation_group_strip(view)
  marks <- strip$plot$data
  expect_false(strip$dense)
  expect_equal(strip$plot$scales$get_scales("y")$labels, c("After", "Before"))
  expect_equal(sum(marks$Stage == "before"), 12L)
  expect_equal(sum(marks$Stage == "after"), 24L)
  expect_equal(unique(marks$Overlap[marks$Stage == "after"]), 2L)
  expect_equal(view$groups$after$details$Day_rows, c(12L, 12L))
  expect_match(strip$note, "Stacked colors")
  expect_no_error(ggplot2::ggplot_build(strip$plot))
  only <- preparation_recipe_view(raw, recipe, m8_context(r), list(step = "only:2"))
  changed <- preparation_group_strip(only)$plot$data
  expect_equal(sum(changed$Stage == "before"), 24L)
  expect_equal(sum(changed$Stage == "after"), 12L)
  expect_equal(unique(changed$Lane), c(1, 2))
})

test_that("gap-expanded and aggregate rows carry stage membership without source-row guesses", {
  r <- group_preview_record()
  ctx <- m8_context(r)
  filter <- new_preparation_step("variable", list(variable = "MEDI", mode = "range", lower = 3,
    upper = 4, outside = TRUE, missing = "keep", values = character()), ctx)
  gaps <- new_preparation_step("gaps", list(epoch = "dominant", seconds = 10, bounds = "recording"), ctx)
  v <- m8_preview(r, new_recipe(list(filter, gaps)))$comparison$view
  expect_equal(nrow(v$groups$after$points), 12L)
  expect_false(anyNA(v$plot$After_group[v$plot$Kept]))
  expect_true(anyNA(v$plot$Source_row[v$plot$Kept]))
  coloured <- preparation_group_plot_view(v, TRUE)
  expect_no_error(ggplot2::ggplot_build(preparation_preview_plot(coloured, ctx)))
})

test_that("group controls enable on grouping edits and preserve an explicit Off choice", {
  r <- shiny::reactiveVal(group_preview_record())
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(r()), runtime = runtime,
    on_commit = m8_commit(r)), {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      session$setInputs(show_groups = FALSE, preparation_category = "grouping")
      session$setInputs(grouping_action = "remove")
      expect_true(group_display())
      expect_true(grouping_work())
      session$setInputs(show_groups = FALSE)
      expect_false(group_display())
      session$setInputs(plot_layout = "split")
      expect_false(group_display())
      session$setInputs(grouping_action = "add")
      expect_true(group_display())
      session$setInputs(preparation_category = "values")
      expect_false(grouping_work())
    })
})

test_that("group highlights belong to their dataset and membership definition", {
  original <- group_preview_record()
  r <- shiny::reactiveVal(original)
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(r()), runtime = runtime,
    on_commit = m8_commit(r)), {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      preview(m8_preview(original, new_recipe()))
      session$flushReact()
      session$setInputs(group_focus = "1", group_before_focus = "1")
      expect_identical(after_group_focus(), "1")
      expect_identical(before_group_focus(), "1")
      category <- group_preview_step(original, "category",
        other = list(category = list(columns = "State", include_unused = FALSE)))
      preview(m8_preview(original, new_recipe(list(category))))
      session$flushReact()
      # The old browser input is still 1; the effective selection must already
      # be empty before a client acknowledges the refreshed choice list.
      expect_identical(input$group_focus, "1")
      expect_identical(after_group_focus(), "")
      expect_identical(before_group_focus(), "")
      session$setInputs(group_focus = "2", group_before_focus = "1")
      expect_identical(after_group_focus(), "2")
      other <- group_preview_record()
      r(other)
      m8_wait(session, function() identical(result$context()$dataset_id, other$id))
      preview(m8_preview(other, new_recipe(list(group_preview_step(other, "category",
        other = list(category = list(columns = "State", include_unused = FALSE)))))))
      session$flushReact()
      expect_identical(after_group_focus(), "")
      expect_identical(before_group_focus(), "")
    })
})

test_that("step-owned actions target their own stable step and reuse recipe validation", {
  original <- group_preview_record()
  one <- group_preview_step(original, "participant")
  two <- group_preview_step(original, c("participant", "local_date"))
  original <- preparation_stage_recipe(original, new_recipe(list(one, two)), preparation_binding(original))
  r <- shiny::reactiveVal(original)
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(r()), runtime = runtime,
    on_commit = m8_commit(r), flow = TRUE), {
      result <- session$getReturned()
      m8_wait(session, function() !is.null(result$context()))
      m8_set_form(session, result$context())
      click <- function(id, action, n = 1L)
        do.call(session$setInputs, stats::setNames(list(n), preparation_step_action_id(id, action)))
      click(two$id, "up")
      expect_identical(recipe()$steps[[1L]]$id, two$id)
      # A server form transaction is acknowledged explicitly in testServer.
      m8_set_form(session, result$context())
      click(one$id, "toggle")
      expect_false(recipe()$steps[[2L]]$enabled)
      click(two$id, "edit")
      expect_identical(editing_id(), two$id)
      expected <- loading_form()
      expected$preparation_category <- "grouping"
      expected$step_type <- "participants"
      do.call(session$setInputs, expected)
      expect_false(dirty())
      click(one$id, "remove")
      expect_length(recipe()$steps, 1L)
      expect_identical(recipe()$steps[[1L]]$id, two$id)
      session$setInputs(grouping_action = "remove")
      click(two$id, "remove")
      expect_length(recipe()$steps, 1L)
      expect_match(notice(), "Save the form")
    })
})

test_that("group split plots and strips use the same observation window across timezones", {
  r <- group_preview_record(12L)
  raw <- dataset_prepared_data(r)
  raw$Datetime <- as.POSIXct("2026-01-05", tz = "UTC") + seq(0, 11) * 3600
  raw$MEDI[c(2, 8)] <- NA_real_
  r <- new_dataset_record(raw, "Timezone boundary", new_source_manifest("synthetic"),
    analysis_settings = r$analysis_settings)
  ctx <- m8_context(r)
  step <- new_preparation_step("timezone", list(timezone = "America/New_York", method = "with", ambiguous = "error"), ctx)
  view <- preparation_recipe_view(raw, new_recipe(list(step)), ctx, list(id = "A", day = "2026-01-05"))
  expect_equal(nrow(preparation_split_view(view, "source")$plot), 12L)
  grouped <- preparation_group_plot_view(view, TRUE)
  split <- preparation_split_view(grouped, "source")
  expect_equal(split$plot$Source_row, grouped$groups$before$points$Row)
  expect_equal(split$timezone, "America/New_York")
  expect_equal(nrow(split$plot), 7L)
  expect_equal(as.numeric(split$gaps$Datetime), as.numeric(raw$Datetime[8]))
  expect_match(grouped$transformation_note, "both split panels and membership strips")
})

test_that("empty grouping and enabled controls describe their actual state", {
  r <- group_preview_record()
  raw <- dataset_prepared_data(r)
  empty <- grouping_evaluate(preparation_grouping_source(raw[FALSE, ], m8_context(r)), new_grouping_spec(character()))
  expect_match(as.character(preparation_group_hierarchy_ui(empty)), "There are no groups")
  step <- group_preview_step(r, "participant")
  toolbar <- as.character(preparation_step_tools_ui(identity, step, 1L, 1L))
  expect_match(toolbar, 'aria-label="Step 1 enabled"')
  expect_match(toolbar, 'aria-checked="true"')
})

test_that("categorical grouping can preview without a numeric measurement", {
  raw <- dataset_prepared_data(group_preview_record())
  raw$MEDI <- NULL
  r <- new_dataset_record(raw, "Categories only", new_source_manifest("synthetic"),
    analysis_settings = list(initial_grouping = new_grouping_spec()))
  ctx <- m8_context(r)
  step <- group_preview_step(r, "category", other = list(category = list(columns = "State", include_unused = FALSE)))
  view <- preparation_recipe_view(raw, new_recipe(list(step)), ctx)
  expect_null(ctx$variable)
  expect_equal(view$groups$after$total, 2L)
  expect_equal(nrow(view$groups$after$points), nrow(raw))
  expect_no_error(ggplot2::ggplot_build(preparation_group_strip(view)$plot))
})
