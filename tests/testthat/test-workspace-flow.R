test_that("the Import entry reaches the library and retains guided help", {
  entry <- htmltools::tagQuery(importWizardUI("import", entry = TRUE))
  expect_length(entry$find("h1#import-wizard_title")$selectedTags(), 1L)
  expect_length(entry$find("details.llw-import-guide")$selectedTags(), 1L)
  examples <- entry$find("#llw-examples")$selectedTags()
  expect_length(examples, 1L)
  expect_identical(examples[[1]]$attribs[["aria-controls"]], "datasets-library")
  expect_length(htmltools::tagQuery(importWizardUI("other"))$find("#llw-examples")$selectedTags(), 0L)
})

test_that("adjacent tie labels prioritize the largest count without altering points", {
  # An intentionally crowded display fixture. The three ties occupy distinct
  # positions even when a small plot has room for only one repeat count.
  n <- c(2L, 4L, 3L, 1L)
  x <- rep(c(10, 10.001, 10.002, 40), times = n)
  points <- data.frame(person = "A", x = x, y = 1, window = "Complete", group_key = seq_along(x))
  view <- list(points = points, rows = points, a = list(label = "Pulses", unit = "pulses"))
  for (mode in c("dots", "scatter")) {
    if (mode == "scatter") view$b <- view$a
    for (width in c(256, 703)) {
      chart <- metric_chart(view, mode, pixels = width)
      rendered <- ggplot2::ggplot_build(chart)$data
      expect_equal(sort(rendered[[1]]$x), sort(unique(x)))
      expect_equal(rendered[[2]]$label, paste0("\u00d7", c(4, 3, 2)))
      expect_true(chart$layers[[2]]$geom_params$check_overlap)
      expect_identical(view$points$group_key, seq_along(x))
    }
  }
})

test_that("Append updates time decisions without replacing the focused controls", {
  a <- m4_record("First")
  b <- m4_record("Second")
  records <- stats::setNames(list(a, b), c(a$id, b$id))
  input <- shiny::reactiveValues(time_alignment = "preserve_clock", output_timezone = "Europe/Berlin")
  redraws <- 0L
  controls <- shiny::reactive({
    redraws <<- redraws + 1L
    append_time_controls_ui(NS("append"), input, records, names(records))
  })
  explanation <- shiny::reactive({
    selection <- tryCatch(append_time_selection(input, records, names(records)), error = identity)
    htmltools::renderTags(append_time_explanation(selection))$html
  })
  for (policy in c("preserve_clock", "preserve_instant", "keep_source", "preserve_instant")) {
    input$time_alignment <- policy
    shiny::isolate(controls())
    expect_match(shiny::isolate(explanation()), switch(policy,
      preserve_clock = "Clock time will be preserved",
      preserve_instant = "Absolute instants will be preserved",
      keep_source = "Shared source time zone retained"
    ), fixed = TRUE)
    selection <- shiny::isolate(append_time_selection(input, records, names(records)))
    expect_identical(selection$output_timezone, if (policy == "keep_source") "UTC" else "Europe/Berlin")
  }
  input$output_timezone <- ""
  shiny::isolate(controls())
  expect_match(shiny::isolate(explanation()), "Resolve time zones", fixed = TRUE)
  expect_identical(redraws, 1L)
  mixed <- m4_records()
  input$time_alignment <- "keep_source"
  expect_error(shiny::isolate(append_time_selection(input, mixed, names(mixed))), "one shared time zone")
  html <- shiny::isolate(htmltools::renderTags(append_time_controls_ui(NS("append"), input, mixed, names(mixed)))$html)
  expect_match(html, 'value="keep_source" disabled="disabled"', fixed = TRUE)
  expect_match(html, 'value="preserve_clock" checked="checked"', fixed = TRUE)
})

test_that("new Append prefixes avoid earlier suggestions and preserve explicit edits", {
  ids <- c("left", "right")
  expect_identical(append_source_prefixes(list(), ids), c("S1", "S2"))
  input <- list()
  input[[append_mapping_input_id("left", "prefix")]] <- "S2"
  expect_identical(append_source_prefixes(input, ids), c("S2", "S1"))
  expect_identical(append_source_prefixes(input, c("next", ids)), c("S1", "S2", "S3"))
  input[[append_mapping_input_id("right", "prefix")]] <- "S2"
  expect_identical(append_source_prefixes(input, ids), c("S2", "S2"))
  expect_length(invalid_append_prefixes(append_source_prefixes(input, ids)), 1L)
  input[[append_mapping_input_id("right", "prefix")]] <- ""
  expect_identical(append_source_prefixes(input, ids), c("S2", ""))
})

test_that("annotation rows follow destination columns and retain separate labelled intervals", {
  run <- function(column, label, colour, start, end) list(
    column = column, label = label, number = colour, draft = column == "wear_status",
    count = length(start), start = start, end = end
  )
  tracks <- list(
    run("wear_status", "off", 1L, c(0, 40), c(5, 40)),
    run("test", "on", 3L, 10, 25),
    run("wear_status", "on", 2L, 10, 25)
  )
  attr(tracks, "limits") <- c(0, 100)
  ui <- htmltools::tagQuery(annotation_tracks_ui(tracks, c(.1, .9)))
  expect_length(ui$find(".ann-track")$selectedTags(), 2L)
  expect_length(ui$find(".ann-track-bar")$selectedTags(), 2L)
  expect_length(ui$find(".ann-track-key")$selectedTags(), 3L)
  paths <- ui$find("path")$selectedTags()
  expect_length(paths, 3L)
  expect_identical(paths[[1]]$attribs$d, "M0 1H5000V7H0ZM40000 1H40000V7H40000Z")
  expect_identical(paths[[2]]$attribs$d, paths[[3]]$attribs$d)
  expect_false(identical(paths[[1]]$attribs$class, paths[[2]]$attribs$class))
  expect_null(annotation_tracks_ui(list(), c(.1, .9)))
  expect_length(annotation_track_columns(list()), 0L)
})

test_that("one column never recycles a colour already in use for another visible label", {
  parts <- lapply(letters[1:9], function(label) list(column = "wear_status", label = label))
  parts <- append(parts, list(list(column = "test", label = "a")), after = 1L)
  fixed <- annotation_colours(parts[1:2])
  colours <- annotation_colours(parts, fixed)
  expect_identical(fixed, colours[names(fixed)])
  expect_length(unique(colours[startsWith(names(colours), "wear_status\r")]), 9L)
  expect_identical(annotation_colours(rev(parts), colours), colours)
})

test_that("the third starting card is M10 and keeps its card identifier", {
  cards <- starter_cards("starter")
  expect_identical(vapply(cards, function(card) card$id, ""), c("M1", "M2", "M3"))
  expect_equal(vapply(cards, function(card) card$setting, 0), c(250, 1000, 10))
  expect_identical(cards[[3]], list(id = "M3", type = "window", setting = 10,
    period = "brightest", field = "mean", scale = "raw", wrap = FALSE))
  expect_identical(starter_cards("starter", 5L)[[3]]$id, "M7")
  expect_equal(card_types$level$setting, 13)
})
