s4_source <- function(times, zone = "Europe/Berlin", ids = "A", file = "recording1") {
  data <- data.frame(Id = rep(ids, length.out = length(times)),
    Datetime = lubridate::with_tz(as.POSIXct(times, tz = "UTC"), zone),
    MEDI = rep(100, length(times)), file_group_id = rep(file, length.out = length(times)))
  grouping_source(new_dataset_record(data, "Temporal test", new_source_manifest("synthetic")))
}
s4_spec <- function(keys, ...) new_grouping_spec(keys, temporal = list(...))

test_that("temporal definitions are typed, serializable and parameter-sensitive", {
  spec <- s4_spec(c("participant", "interval", "recording_day", "clock_window", "photoperiod_counter"),
    interval = list(minutes = 30), solar = list(latitude = 48.1, longitude = 11.5, depression = 6))
  plot <- new_plot_grouping("custom", spec$keys, spec$timezone, spec$temporal)
  expect_identical(grouping_settings_from_json(grouping_settings_json(spec, plot)), list(main = spec, plot = plot))
  expect_identical(validate_grouping_spec(spec), spec)
  expect_equal(spec$version, 2L)
  expect_error(s4_spec("interval", interval = list(minutes = 0)), "Interval minutes")
  expect_error(s4_spec("interval", interval = list(minutes = 1.5)), "whole number")
  expect_error(s4_spec("recording_day", recording_day = list(start = "25:00")), "clock times")
  expect_error(s4_spec("clock_window", clock_window = list(start = "06:00", end = "06:00")), "must differ")
  expect_error(s4_spec("photoperiod", solar = list(latitude = 91, longitude = 0, depression = 6)), "Latitude")
  src <- s4_source(c("2026-01-05 12:00:00", "2026-01-05 12:30:00"))
  expect_false(identical(grouping_reference(src, s4_spec("interval", interval = list(minutes = 30))),
    grouping_reference(src, s4_spec("interval", interval = list(minutes = 60)))))
  reversed <- new_grouping_spec(rev(spec$keys), spec$timezone, temporal = spec$temporal)
  expect_identical(grouping_reference(src, spec), grouping_reference(src, reversed))
  expect_false(identical(grouping_reference(src, spec, TRUE), grouping_reference(src, reversed, TRUE)))
})

test_that("elapsed intervals retain repeated clocks and fractional DST durations", {
  cases <- list(c("Europe/Berlin", "2026-03-29", 23), c("Europe/Berlin", "2026-10-25", 25),
    c("Australia/Lord_Howe", "2026-04-05", 24.5), c("Australia/Lord_Howe", "2026-10-04", 23.5))
  for (case in cases) {
    start <- as.POSIXct(case[[2L]], tz = case[[1L]])
    times <- start + seq(0, as.numeric(case[[3L]]) * 3600 - 60, 60)
    src <- s4_source(times, case[[1L]])
    result <- grouping_evaluate(src, s4_spec("interval", interval = list(minutes = 30)))
    expect_equal(result$groups, as.numeric(case[[3L]]) * 2)
    expect_true(all(result$sizes == 30L))
    expect_equal(sum(result$sizes), length(times))
    expect_identical(as.numeric(src$data$Datetime), as.numeric(times))
  }
  src <- s4_source(c("2026-10-25 00:30:00", "2026-10-25 01:30:00"))
  frame <- grouping_key_frame(src, spec = s4_spec("interval"))
  expect_match(frame$interval[[1L]], "02:00:00 \\+0200")
  expect_match(frame$interval[[2L]], "02:00:00 \\+0100")
  expect_equal(length(unique(frame$interval)), 2L)
  # Date and offset survive a short final interval on a 23-hour day.
  start <- as.POSIXct("2026-03-29", tz = "Europe/Berlin")
  src <- s4_source(start + seq(0, 23 * 3600 - 60, 60))
  result <- grouping_evaluate(src, s4_spec("interval", interval = list(minutes = 120)))
  expect_equal(result$groups, 12L); expect_equal(tail(result$sizes, 1), 60L)
})

test_that("recording days and crossing windows use start-date half-open boundaries", {
  src <- s4_source(c("2026-01-05 20:59:59", "2026-01-05 21:00:00", "2026-01-05 23:00:00",
    "2026-01-06 04:59:59", "2026-01-06 05:00:00", "2026-01-06 21:00:00"))
  frame <- grouping_key_frame(src, spec = s4_spec(c("recording_day", "clock_window")))
  expect_equal(as.character(frame$recording_day), c(rep("2026-01-05", 4), rep("2026-01-06", 2)))
  expect_match(frame$clock_window[[1L]], "2026-01-04.*Outside")
  expect_true(all(grepl("2026-01-05.*Inside", frame$clock_window[2:4])))
  expect_match(frame$clock_window[[5L]], "2026-01-05.*Outside")
  expect_match(frame$clock_window[[6L]], "2026-01-06.*Inside")
  expect_equal(sum(grouping_evaluate(src, s4_spec("clock_window"))$sizes), 6L)
  single <- s4_source(src$data$Datetime[[3L]])
  expect_equal(as.character(grouping_key_frame(single, spec = s4_spec("recording_day"))$recording_day), "2026-01-05")
  for (time in c("2026-03-29 12:00:00", "2026-10-25 12:00:00")) {
    expect_error(grouping_evaluate(s4_source(time), s4_spec("recording_day", recording_day = list(start = "02:30"))), "ambiguous or does not exist")
  }
  expect_error(grouping_local_boundary(as.Date("2018-11-04"), "00:00:00", "America/Sao_Paulo"), "ambiguous or does not exist")
})

test_that("Outside windows validate their next start across clock changes", {
  window <- s4_spec("clock_window", clock_window = list(start = "02:30", end = "03:30"))
  for (date in c("2026-03-28", "2026-10-24")) {
    outside <- s4_source(as.POSIXct(paste(date, "23:00:00"), tz = "Europe/Berlin"))
    expect_error(grouping_evaluate(outside, window), "ambiguous or does not exist")
    # A fully resolved Inside segment on the previous day is still usable.
    inside <- s4_source(as.POSIXct(paste(date, "03:00:00"), tz = "Europe/Berlin"))
    expect_match(grouping_key_frame(inside, spec = window)$clock_window, "Inside")
  }
})

test_that("comparison plots remain usable when a civil midnight is unavailable", {
  zone <- "America/Sao_Paulo"
  for (day in c("2018-11-03", "2018-11-04")) {
    src <- s4_source(as.POSIXct(paste(day, "12:00:00"), tz = zone) + 0:5 * 3600, zone)
    record <- new_dataset_record(src$data, "Midnight plot", new_source_manifest("synthetic"),
      analysis_settings = list(primary_variable = "MEDI"))
    context <- preparation_context(record, src$data)
    view <- preparation_day_view(src$data, integer(nrow(src$data)), context,
      prepared = src$data, source_rows = seq_len(nrow(src$data)))
    plot <- preparation_preview_plot(view, context)
    expect_null(plot$scales$get_scales("x")$limits)
    expect_no_error(built <- ggplot2::ggplot_build(plot))
    expect_true(all(is.finite(built$data[[1L]]$x)))
    expect_equal(range(built$data[[1L]]$x), range(as.numeric(src$data$Datetime)))
  }
})

test_that("one explicit calendar handles combined sources without changing instants", {
  src <- s4_source(c("2026-01-05 23:30:00", "2026-01-05 23:30:00"), "UTC", c("Berlin", "New York"))
  src$data$llw_source_dataset_id <- c("source_berlin", "source_new_york")
  before <- serialize(src$data, NULL)
  utc <- grouping_key_frame(src, spec = new_grouping_spec("local_date"))
  berlin <- grouping_key_frame(src, spec = new_grouping_spec("local_date", "Europe/Berlin"))
  expect_equal(as.character(utc$local_date), rep("2026-01-05", 2))
  expect_equal(as.character(berlin$local_date), rep("2026-01-06", 2))
  expect_identical(serialize(src$data, NULL), before)
})

test_that("solar states follow public dawn and dusk while nights span midnight", {
  loc <- list(latitude = 48.1, longitude = 11.5, depression = 6)
  solar <- LightLogR::photoperiod(c(48.1, 11.5), as.Date("2026-01-05"), "Europe/Berlin", 6)
  times <- c(solar$dawn - 1, solar$dawn, solar$dusk - 1, solar$dusk,
    as.POSIXct("2026-01-06 00:00:00", tz = "Europe/Berlin"))
  src <- s4_source(times)
  spec <- s4_spec(c("photoperiod", "photoperiod_counter"), solar = loc)
  frame <- grouping_key_frame(src, spec = spec)
  expect_equal(frame$photoperiod, c("Night", "Day", "Day", "Night", "Night"))
  public <- LightLogR::add_photoperiod(data.frame(Datetime = src$data$Datetime), c(48.1, 11.5), solarDep = 6)
  expect_equal(tolower(frame$photoperiod), as.character(public$photoperiod.state))
  expect_equal(frame$photoperiod_counter[[4L]], frame$photoperiod_counter[[5L]])
  expect_match(frame$photoperiod_counter[[4L]], "period 3.*Night")
  src2 <- src; src2$data <- rbind(src$data, src$data)
  src2$data$file_group_id[6:10] <- "recording2"
  frame2 <- grouping_key_frame(src2, spec = spec)
  expect_equal(length(unique(frame2$photoperiod_counter)), 6L)
  expect_equal(frame2$photoperiod_counter[[2L]], frame2$photoperiod_counter[[3L]])
  # A wholly unobserved day must not merge the two nights or conceal skipped periods.
  gap <- s4_source(c("2026-01-05 23:00:00", "2026-01-07 23:00:00"))
  counted <- grouping_key_frame(gap, spec = spec)$photoperiod_counter
  expect_match(counted[[1L]], "period 1.*Night")
  expect_match(counted[[2L]], "period 5.*Night")
  bad <- src; bad$data$Id[[1L]] <- NA_character_
  expect_error(grouping_evaluate(bad, spec), "known participant and recording")
  expect_error(grouping_evaluate(src, s4_spec("photoperiod")), "Set both latitude")
})

test_that("polar unknowns remain dated per recording and empty inputs stay empty", {
  src <- s4_source(c("2026-06-20 12:00:00", "2026-06-21 12:00:00", "2026-06-20 12:00:00"),
    "Europe/Oslo", file = c("one", "one", "two"))
  spec <- s4_spec(c("photoperiod", "photoperiod_counter"), solar = list(latitude = 69.65, longitude = 18.96, depression = 6))
  result <- grouping_evaluate(src, spec)
  expect_equal(result$unknown_solar_rows, 3L)
  expect_equal(result$groups, 3L)
  expect_true(all(grepl("Unknown solar period", result$group_keys$photoperiod_counter)))
  expect_false(any(grepl("period [0-9]", result$group_keys$photoperiod_counter)))
  empty <- src; empty$data <- src$data[FALSE, ]
  for (keys in as.list(names(grouping_temporal_keys()))) {
    result <- grouping_evaluate(empty, new_grouping_spec(keys, temporal = spec$temporal))
    expect_equal(result$groups, 0L); expect_equal(result$rows, 0L)
  }
})

test_that("solar membership follows physical boundaries in distant shared calendars", {
  location <- list(latitude = 48.1, longitude = 11.5, depression = 6)
  for (zone in c("Europe/Berlin", "Pacific/Honolulu", "Pacific/Kiritimati", "America/New_York")) {
    calendar <- seq(as.Date("2026-01-02"), as.Date("2026-01-10"), by = "day")
    public <- LightLogR::photoperiod(c(48.1, 11.5), calendar, zone, 6)
    times <- seq(as.POSIXct("2026-01-05", tz = zone),
      as.POSIXct("2026-01-07", tz = zone) - 1800, by = 1800)
    expected <- vapply(times, function(t) any(t >= public$dawn & t < public$dusk), logical(1))
    src <- s4_source(times, zone)
    frame <- grouping_key_frame(src, spec = s4_spec(c("photoperiod", "photoperiod_counter"), solar = location))
    expect_identical(frame$photoperiod, ifelse(expected, "Day", "Night"))
    expect_identical(grepl("Day$", frame$photoperiod_counter), expected)
    # The exact physical transition stays half-open even on another civil date.
    i <- 5L
    boundary <- s4_source(c(public$dawn[i] - 1, public$dawn[i], public$dusk[i] - 1,
      public$dusk[i], public$dawn[i + 1L] - 1, public$dawn[i + 1L]), zone)
    got <- grouping_key_frame(boundary, spec = s4_spec(c("photoperiod", "photoperiod_counter"), solar = location))
    expect_identical(got$photoperiod, c("Night", "Day", "Day", "Night", "Night", "Day"))
    expect_identical(got$photoperiod_counter[4L], got$photoperiod_counter[5L])
  }
})

test_that("unobserved unknown solar spans restart the period sequence", {
  calendar <- seq(as.Date("2026-01-01"), as.Date("2026-12-31"), by = "day")
  public <- suppressWarnings(LightLogR::photoperiod(c(69.65, 18.96), calendar, "Europe/Oslo", 6))
  unknown <- !is.finite(as.numeric(public$dawn)) | !is.finite(as.numeric(public$dusk))
  run <- rle(unknown); end <- cumsum(run$lengths); start <- end - run$lengths + 1L
  i <- which(run$values & start > 1 & end < length(calendar))[[1L]]
  src <- s4_source(public$dawn[c(start[i] - 1, end[i] + 1)] + 1, "Europe/Oslo")
  result <- grouping_key_frame(src, spec = s4_spec("photoperiod_counter",
    solar = list(latitude = 69.65, longitude = 18.96, depression = 6)))
  expect_true(all(grepl("period 1.*Day", result$photoperiod_counter)))
  expect_equal(length(unique(result$photoperiod_counter)), 2L)
})

test_that("temporal settings survive ordered grouping, aggregation and plot copies", {
  src <- s4_source(as.POSIXct("2026-01-05 20:00:00", tz = "UTC") + 0:11 * 900)
  record <- new_dataset_record(src$data, "Temporal recipe", new_source_manifest("synthetic"),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
  ctx <- preparation_context(record, src$data)
  args <- list(action = "set", keys = c("participant", "interval"), timezone = "Europe/Berlin", temporal = list(interval = list(minutes = 30)))
  step <- new_preparation_step("grouping", args, ctx)
  expect_equal(step$parameters$mapping_version, 2L)
  result <- evaluate_preparation(src$data, new_recipe(list(step)), ctx, details = TRUE)
  expect_equal(dplyr::n_groups(result$data), 6L)
  expect_identical(as.data.frame(dplyr::ungroup(result$data))[names(src$data)], src$data)
  form <- preparation_form_defaults(ctx)
  form$step_type <- "grouping"; form$grouping_keys <- args$keys
  form$grouping_timezone <- args$timezone; form$grouping_interval <- 30
  expect_identical(preparation_form_arguments(form, ctx), step$parameters$arguments)
  state <- new_grouping_state(src, main = result$grouping)
  state <- grouping_edit_plot(state, src, "custom")
  expect_identical(state$plot_draft$spec, result$grouping)
  state$main_applied <- s4_spec(c("participant", "interval"), interval = list(minutes = 120))
  state <- grouping_edit_plot(state, src, "custom", "interval")
  expect_equal(state$plot_draft$spec$temporal$interval$minutes, 30)
  expect_equal(resolve_plot_grouping(new_plot_grouping("inherit"), state$main_applied)$temporal$interval$minutes, 120)
  state <- grouping_apply_plot(state, src)
  state <- grouping_edit_plot(state, src, "custom", character())
  state <- grouping_edit_plot(state, src, "custom", "interval")
  expect_equal(state$plot_draft$spec$temporal$interval$minutes, 30)
  expect_identical(state$plot_draft, state$plot_applied)
  state <- grouping_edit_plot(state, src, "inherit")
  state <- grouping_edit_plot(state, src, "custom")
  expect_equal(state$plot_draft$spec$temporal$interval$minutes, 120)
  # Solar grouping derives from aggregate timestamps, without adding solar columns to raw.
  aggregate <- new_preparation_step("aggregate", list(length = 1, unit = "hours", numeric = "mean", missing = "available"), ctx)
  photo <- new_preparation_step("grouping", list(action = "set", keys = "photoperiod",
    timezone = "prepared", temporal = list(solar = list(latitude = 48.1, longitude = 11.5, depression = 6))), ctx)
  result <- evaluate_preparation(src$data, new_recipe(list(aggregate, photo)), ctx, details = TRUE)
  expect_equal(nrow(result$data), 3L)
  plain <- dplyr::ungroup(result$data)
  public <- LightLogR::add_photoperiod(data.frame(Datetime = plain$Datetime), c(48.1, 11.5), solarDep = 6)
  expect_equal(tolower(plain$.llw_group_photoperiod), as.character(public$photoperiod.state))
  expect_false(any(c("dawn", "dusk", "photoperiod.state") %in% names(src$data)))
})

test_that("Prepare temporal edits remain drafts until Apply and round-trip through Edit", {
  src <- s4_source(as.POSIXct("2026-01-05 12:00:00", tz = "UTC") + 0:7 * 900)
  original <- new_dataset_record(src$data, "Temporal module", new_source_manifest("synthetic"),
    analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
  record <- shiny::reactiveVal(original)
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(record()), runtime = runtime,
    on_commit = m8_commit(record), flow = TRUE), {
    returned <- session$getReturned()
    m8_wait(session, function() !is.null(returned$context()))
    m8_set_form(session, returned$context())
    session$setInputs(preparation_category = "grouping", grouping_interval = 30)
    group_keys(c("participant", "interval"))
    session$setInputs(save_step = 1L)
    m8_wait(session, function() !is.null(returned$preview()))
    expect_equal(returned$recipe()$steps[[1L]]$parameters$arguments$temporal$interval$minutes, 30)
    expect_equal(grouping_evaluate(grouping_source(returned$preview()$candidate), returned$preview()$comparison$grouping)$groups, 4L)
    expect_length(record()$recipe$steps, 0L)
    session$setInputs(displayed_preview = preview()$display_id, apply_preview = preview()$display_id, apply = 1L)
    m8_wait(session, function() record()$revision == 1L && !is.null(returned$context()))
    expect_equal(preparation_recipe_grouping(record()$recipe)$temporal$interval$minutes, 30)
    id <- record()$recipe$steps[[1L]]$id
    edit_step(id)
    loaded <- loading_form() %||% form_base()
    expect_equal(loaded$grouping_interval, 30)
    expect_equal(loaded$grouping_timezone, "prepared")
    values <- loaded; values$grouping_interval <- 0
    do.call(session$setInputs, c(values, list(preparation_category = "grouping")))
    session$setInputs(save_step = 2L)
    expect_equal(returned$recipe()$steps[[1L]]$parameters$arguments$temporal$interval$minutes, 30)
    session$setInputs(grouping_interval = 60, save_step = 3L)
    m8_wait(session, function() !is.null(returned$preview()) && !is.null(returned$recipe()$steps[[1L]]$parameters$arguments$temporal) &&
      returned$recipe()$steps[[1L]]$parameters$arguments$temporal$interval$minutes == 60)
    expect_equal(preparation_recipe_grouping(record()$recipe)$temporal$interval$minutes, 30)
    expect_identical(record()$raw_payload, original$raw_payload)
  })
})

test_that("solar prefills reuse effective metadata and respect coordinate overrides", {
  src <- s4_source('2026-01-05 12:00:00')
  record <- new_dataset_record(src$data, 'Metadata coordinates', new_source_manifest('synthetic'),
    factual_metadata = list(latitude = 48.1, longitude = 11.5))
  expect_equal(grouping_metadata_coordinates(record), list(latitude = 48.1, longitude = 11.5))
  ctx <- metadata_overlay_context(record)
  target <- ctx$catalog[ctx$catalog$field == 'latitude', ]
  row <- target[1L, c('source_scope', 'dataset_id')]
  # M7 overlay pairs are applied by the same effective-value resolver as its UI.
  row$site <- NA_character_; row$country <- NA_character_; row$source_timezone <- NA_character_
  row$latitude <- 50; row$longitude <- 8
  row <- row[names(record$metadata_bundle$overlay$tables$sites)]
  record$metadata_bundle$overlay$tables$sites <- as.data.frame(row)
  expect_equal(grouping_metadata_coordinates(record), list(latitude = 50, longitude = 8))
  defaults <- preparation_form_defaults(preparation_context(record, src$data))
  expect_equal(defaults$grouping_latitude, 50)
  expect_equal(defaults$grouping_longitude, 8)
  expect_identical(defaults$grouping_keys, c("participant", "local_date"))
  expect_identical(defaults$grouping_timezone, "prepared")
  # Existing saved values remain explicit, independent of later metadata edits.
  spec <- s4_spec('photoperiod', solar = list(latitude = 48.1, longitude = 11.5, depression = 6))
  expect_equal(preparation_grouping_form_defaults(spec, grouping_metadata_coordinates(record))$grouping_latitude, 48.1)
})
