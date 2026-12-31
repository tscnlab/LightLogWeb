write_replay <- function(
  x,
  folder,
  formats,
  inputs = FALSE,
  progress = function(...) NULL,
  ancestors = list(),
  views = list()
) {
  stopifnot(
    length(formats) > 0L,
    all(formats %in% c("analysis.R", "analysis.qmd")),
    !anyDuplicated(formats),
    dir.create(folder, mode = "0700", recursive = TRUE)
  )
  progress("Checking the original inputs")
  book <- new_book(folder, inputs)
  book$formats <- formats
  origin <- input_plan(x, ancestors)
  add_source_files(book, origin, x, progress)
  progress("Reading applied steps and groups")
  raw <- dataset_raw_data(x)
  data <- if (identical(x$prepared_payload, x$raw_payload)) raw else
    dataset_prepared_data(x)
  focus <- x$analysis_settings$primary_variable
  book$group_rule <- add_preparation(book, x, raw, data)
  progress("Resolving labels and units")
  {
    metadata <- export_metadata(x, data, folder)
    glc_variable_recipe(book, x)
  }
  stopifnot(focus %in% metadata$variable)
  add_summary(book, focus, book$series, data)
  if (length(views)) {
    progress("Writing the selected calculations and figures")
    add_results(book, x, views)
  }
  progress("Writing the selected sources")
  format_replay(
    book,
    formats,
    replay_title(origin, raw, x$revision),
    replay_names(x$display_name)
  )
  invisible(book)
}

pack_replay <- function(folder, out) {
  files <- list.files(folder, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  stopifnot(all(file.size(file.path(folder, files)) > 0L), !file.exists(out))
  zip::zipr(
    out,
    files,
    root = folder,
    mode = "mirror",
    include_directories = FALSE,
    compression_level = 1
  )
  info <- zip::zip_list(out)
  stopifnot(
    setequal(info$filename, files),
    all(info$uncompressed_size == file.size(file.path(folder, info$filename)))
  )
}

input_plan <- function(x, ancestors = list(), depth = 1L) {
  if (depth > 10L)
    reject_export(
      "This source has too many nested appends. Export each input separately."
    )
  m <- x$source_manifest
  a <- m$import_arguments
  raw <- x$raw_checksum
  splits <- list()
  s <- x$provenance$split
  while (!is.null(s)) {
    splits <- c(list(s), splits)
    raw <- s$source$raw_checksum
    if (length(splits) > 32L)
      reject_export("Review the original split branches before exporting.")
    parents <- Filter(function(z) identical(z$key, raw), ancestors)
    s <- if (length(parents)) parents[[1]]$split
  }
  append <- x$provenance$append_merge
  result <- function(kind, title, includes = FALSE, bytes = 0, ...)
    list(
      kind = kind,
      title = title,
      includes = includes,
      has_matches = any(vapply(x$recipe$steps, function(s) s$enabled && s$type == "match_table", logical(1))),
      bytes = bytes,
      splits = splits,
      manifest = m,
      raw = raw,
      ...
    )
  if (length(append$source_records)) {
    children <- lapply(
      append$source_records,
      input_plan,
      ancestors = ancestors,
      depth = depth + 1L
    )
    return(result(
      "append",
      paste(length(children), "inputs in Append & Merge"),
      any(vapply(children, `[[`, TRUE, "includes")),
      sum(vapply(children, `[[`, 0, "bytes")),
      children = children,
      append = append
    ))
  }
  if (
    identical(m$source_type, "package_sample") &&
      identical(m$details$object, "sample.data.environment")
  )
    return(result(
      "sample",
      "LightLogR sample \u00b7 data included with LightLogR"
    ))
  if (identical(m$source_type, "Local MeLiDos exports")) {
    {
      tables <- example_inputs()
      i <- match(raw, tables$raw)
    }
    if (is.na(i))
      reject_export(
        "An earlier split is missing. Reopen its parent in this session or export from the original supplied example."
      )
    return(result(
      "table",
      "MeLiDos \u00b7 supplied example table",
      TRUE,
      tables$size[i],
      table = tables[i, ]
    ))
  }
  if (identical(m$source_type, "raw_upload")) {
    files <- m$original_filenames
    if (
      !length(files) ||
        !identical(unname(a$filename), unname(files)) ||
        anyNA(files) ||
        any(grepl("[/\\\\:[:cntrl:]]|^[.=+@-]", files)) ||
        anyDuplicated(tolower(files)) ||
        !identical(length(m$hashes), length(files)) ||
        !all(grepl("^sha256:[0-9a-f]{64}$", m$hashes)) ||
        !isTRUE(a$device %in% names(LightLogR::import))
    )
      reject_export(
        "The original logger file list or reader is incomplete. Import the original files together again."
      )
    {
      logger_dir <- example_loggers(files, m$hashes)
      match_local <- !is.null(logger_dir)
    }
    return(result(
      "logger",
      paste(
        a$device,
        "\u00b7",
        length(files),
        if (length(files) == 1L) "logger file" else "logger files"
      ),
      match_local,
      if (match_local) sum(file.size(file.path(logger_dir, files))) else 0
    ))
  }
  if (
    m$source_type %in% c("glc_registry_full_import", "glc_fixture_full_import")
  ) {
    origin <- x
    origin$raw_checksum <- raw
    local <- match_glc_local(origin)
    if (!is.null(local)) return(result("glc_local",paste("Local GLC \u00b7",local$repo),depth==1L,m$details$size_bytes))
    if (!glc_eligible(origin)) reject_export(selection_issue)
    h <- m$details
    return(result(
      "glc",
      paste("GLC", h$schema_version, "\u00b7", h$repository),
      depth == 1L,
      0,
      live = registry_source(origin)
    ))
  }
  reject_export(
    "This source has no supported import description yet. Save a project to keep the applied dataset."
  )
}

previous_branches <- function(records) {
  lapply(
    Filter(function(x) !is.null(x$provenance$split), records),
    function(x) list(key = x$raw_checksum, split = x$provenance$split)
  )
}

add_preparation <- function(b, x, raw, data) {
  b$series <- analysis_keys(x, data)
  b$by_participant <- identical(x$analysis_settings$timeline, "participant")
  if (b$by_participant) {
    register <- b$helper
    b$helper <- function(name, f) {
      if (name == "recordings_for") f <- series_for
      if (name == "recording_key") f <- participant_identity(f)
      if (name == "aggregate_readings") {
        register("bin_origin", bin_origin)
        f <- shared_bins(f)
      }
      register(name, f)
    }
  }
  prepare_book(b, x, raw, data)
}

add_results <- function(b, x, views) {
  usable <- Filter(function(item) !is.null(item$settings), views)
  omitted <- setdiff(names(views), names(usable))
  if (length(omitted)) {
    line <- paste(
      "Omitted views",
      paste(omitted, collapse = ", "),
      sep = " \u00b7 "
    )
    b$notes <- c(b$notes, line)
    b$omitted <- line
  }
  if (!length(usable)) return()
  b$needs <- character()
  b$views <- names(usable)
  b$extra <- character()
  b$setup <- "source(\"support.R\", local = TRUE)"
  if (length(usable$summary)) add_daily_summary(b, x, usable$summary)
  {
    if (length(usable$metrics)) add_cards(b, x, usable$metrics$settings)
    if (length(usable$visualize)) add_visual(b, x, usable$visualize)
  }
  write_support(b)
}

add_source_files <- function(book, origin, x, progress) {
  if (identical(origin$kind, "glc")) {
    x$raw_checksum <- origin$raw
    parts <- tryCatch(
      source_members(x, isTRUE(book$include), progress),
      selection_error = function(e) reject_export(conditionMessage(e))
    )
    write_members(parts, book$folder)
  }
  add_origin(book, origin)
}

add_summary <- function(b, focus, keys, data) {
  b$add(
    "Metadata \u00b7 Focus variable",
    c(
      variable_code(b),
      paste0("focus <- ", literal(focus)),
      "measurement <- metadata$applied |>",
      "  filter(variable == .env$focus) |> select(variable, label, unit, unit_source)"
    ),
    if (isTRUE(b$glc)) {
      if (isTRUE(b$variable_edits))
        "Apply saved labels and units to their dataset, file group and variable. The package stays unchanged." else
        "Labels and units start with the selected GLC file groups. No variable edits were applied."
    } else
      "Applied labels and units describe the readings. Declaring a unit leaves the values unchanged.",
    show = "measurement"
  )
  cleanup <- needs_time_cleanup(data, keys)
  if (cleanup) b$helper("epoch_seconds", epoch_seconds)
  b$add(
    if (identical(keys, "Id")) "Sampling by participant" else
      "Sampling by time series",
    c(
      paste0("series_keys <- ", literal(keys)),
      "sampling <- prepared |>",
      c(
        "  group_by(across(all_of(series_keys)), .drop = TRUE) |>",
        if (cleanup && isTRUE(b$by_participant))
          "  arrange(Datetime, .by_group = TRUE) |>"
      ),
      "  summarise(rows = n(), missing = sum(is.na(.data[[focus]])),",
      if (cleanup) "            seconds = epoch_seconds(Datetime)," else
        "            seconds = as.numeric(LightLogR::dominant_epoch(pick(Datetime))$dominant.epoch[1]),",
      "            regular = is.finite(seconds) && seconds > 0 &&",
      "              all(diff(as.numeric(Datetime)) == seconds), .groups = \"drop\")",
      "spacing <- sampling |> count(seconds, regular, name = \"recordings\")"
    ),
    trimws(paste(
      if (identical(keys, "Id"))
        "Estimate the interval across all files of each participant." else
        paste(
          "Estimate the interval separately by",
          paste(keys, collapse = " + "),
          "."
        ),
      if (cleanup)
        "Only the interval estimate uses sorted, distinct timestamps with missing times removed." else
        ""
    )),
    show = "spacing",
    check = lines_of(
      "The prepared table has **`r format(nrow(prepared), big.mark = \",\")` rows**.",
      "**`r format(sum(sampling$missing), big.mark = \",\")`** rows lack the focus measurement.",
      "`r if (\"is.implicit\" %in% names(prepared)) paste(format(sum(prepared$is.implicit %in% TRUE), big.mark = \",\"), \"rows are marked implicit and may also lack a measurement.\")`"
    )
  )
  b$add(
    "Rows through preparation",
    c(
      "flow <- add_row(flow, Stage = \"Prepared\", Rows = nrow(prepared))",
      "flow$Change <- c(NA_real_, diff(flow$Rows))"
    ),
    "Counts start with the rows entering Prepare.",
    show = "flow"
  )
}

export_metadata <- function(x, d, folder) {
  variables <- setdiff(
    names(d),
    c(
      dplyr::group_vars(d),
      preparation_identity_columns(d),
      append_provenance_columns(),
      "Datetime"
    )
  )
  get_rows <- function(record) {
    dplyr::bind_rows(lapply(variables, function(n) {
      m <- dashboard_variable_metadata(record, n)
      data.frame(
        variable = n,
        label = m$label,
        unit = metadata_display_unit(m$unit),
        label_source = m$label_provenance,
        unit_source = m$unit_provenance,
        calibration = m$calibration,
        conflict = isTRUE(m$conflict)
      )
    }))
  }
  active <- get_rows(x)
  original <- x
  original$metadata_bundle <- new_metadata_bundle(x$metadata_bundle$sources)
  source <- get_rows(original)
  jsonlite::write_json(
    list(source = source, applied = active),
    file.path(folder, "variables.json"),
    pretty = TRUE,
    na = "null",
    auto_unbox = TRUE,
    digits = NA
  )
  active
}

new_book <- function(folder, inputs) {
  b <- new.env(parent = emptyenv())
  b$folder <- folder
  b$include <- inputs
  b$parts <- list()
  b$files <- list()
  b$methods <- list()
  b$notes <- character()
  b$pkgs <- c("LightLogR", "dplyr", "lubridate", "jsonlite")
  b$add <- function(...) b$parts[[length(b$parts) + 1L]] <- piece(...)
  b$where <- list()
  b$helper <- function(name, f) {
    if (is.null(b$methods[[name]])) {
      b$methods[[name]] <- method_text(name, f)
      b$where[[name]] <- length(b$parts) + 1L
    }
  }
  b$require <- function(
    path,
    hash,
    from = NULL,
    optional = TRUE,
    download = FALSE
  ) {
    stopifnot(
      length(path) == 1L,
      !grepl("[[:cntrl:]\\\\]", path),
      !startsWith(path, "/"),
      !any(strsplit(path, "/", fixed = TRUE)[[1]] %in% c(".", "..", "")),
      grepl("^[0-9a-f]{64}$", hash)
    )
    if (path %in% names(b$files)) {
      stopifnot(identical(b$files[[path]]$sha256, unname(hash)))
      return(invisible(NULL))
    }
    if (tolower(path) %in% tolower(names(b$files)))
      reject_export(
        "Two input names differ only by case. Rename and reimport the files."
      )
    has <- !is.null(from) && (inputs || !optional)
    b$files[[path]] <- list(
      path = path,
      sha256 = unname(hash),
      included = has,
      download = download
    )
    if (has) {
      dest <- file.path(folder, path)
      dir.create(
        dirname(dest),
        showWarnings = FALSE,
        recursive = TRUE,
        mode = "0700"
      )
      stopifnot(
        file.copy(from, dest),
        identical(digest::digest(file = dest, algo = "sha256"), unname(hash))
      )
    }
  }
  b
}

add_cards <- function(b, x, s) {
  is_environment <- identical(
    x$source_manifest$source_type,
    "package_sample"
  ) &&
    identical(x$source_manifest$details$object, "sample.data.environment")
  b$card_constants <- metric_constants(x, s)
  b$extra <- c(b$extra, "metric_intervals = recordings$grid")
  b$needs <- c(
    b$needs,
    if (any(s$cards$automatic)) "name_results",
    "recording_intervals",
    "metric_readings",
    "card_result",
    "metric_frame",
    "card_table",
    "card_examples",
    "card_details"
  )
  b$pkgs <- union(b$pkgs, "lubridate")
  mixed <- length(unique(s$intervals)) > 1
  b$add(
    "Metrics \u00b7 Eligible time series",
    c(
      b$setup,
      paste0("metric_zone <- ", literal(s$timezone)),
      paste0("minimum_percent <- ", literal(s$minimum)),
      "recordings <- recording_intervals(prepared)",
      "readings <- metric_readings(prepared, recordings, metric_zone, minimum_percent,",
      paste0("  exclude_irregular = ", literal(length(s$excluded) > 0L), ")"),
      "intervals_used <- recordings$grid |>",
      "  mutate(Sampling = if_else(is.na(epoch), \"Excluded\", paste(epoch, \"s\"))) |>",
      "  count(Sampling, name = \"Time series\")"
    ),
    paste(
      "Sampling is measured across each time series before splitting by date.",
      "Daily coverage uses finite readings for each participant and measurement in local time.",
      if (length(s$excluded))
        "Unevenly spaced series stay in the prepared data and are excluded here." else if (
        is_environment
      )
        "Environment is a monitor. Its readings count as a separate recording." else
        ""
    ),
    show = "intervals_used",
    check = lines_of(
      "",
      if (any(s$cards$metric %in% response_metrics))
        paste0(coverage_rule(s$minimum, s$cards$metric), " in `r metric_zone`.") else
        "The daily minimum is **`r minimum_percent`%** in `r metric_zone`.",
      if (length(s$excluded))
        c(
          "",
          "<details>",
          "<summary>Excluded time series and sampling issues</summary>",
          "",
          "```{r}",
          "#| code-fold: true",
          "#| code-summary: \"Table formatting\"",
          "report_table(filter(recordings$grid, is.na(epoch)) |> select(Series = file, Reason = issue), \"omissions\")",
          "```",
          "",
          "</details>"
        )
    )
  )
  b$setup <- NULL
  b$add(
    "Metrics \u00b7 Calculate cards",
    c(
      card_lines(s$cards, s$grouping),
      "metrics <- metric_frame(card_rows, prepared, readings)",
      "card_index <- card_table(card_rows)"
    ),
    paste(
      "Each card uses its own settings. The last column shows how many groups returned a result.",
      if (any(s$cards$metric %in% response_metrics))
        "Response cards report complete days of paired light. With across_days enabled, uninterrupted earlier readings contribute to the model. Otherwise it starts each day at midnight. The related column includes the history start, daily curve and any reference curve." else "",
      if (mixed && any(s$cards$metric %in% c("minutes", "recorded", "level")))
        "When sampling intervals differ, each reading contributes its own elapsed time." else
        ""
    ),
    show = "card_index"
  )
  b$add(
    "Metrics \u00b7 Results by group",
    c(
      "all_results <- card_details(card_rows, metrics)",
      "card_preview <- card_examples(card_rows, all_results)"
    ),
    paste(
      if (length(s$focus)) "Focused cards appear first." else "",
      "Each row shows the first available result or the first reason it is unavailable.",
      if (is_environment)
        "The Days column counts eligible recording-days out of those assessed." else
        "The Days column counts eligible participant-days out of those assessed."
    ),
    show = "card_preview",
    check = lines_of(
      "<details>",
      "<summary>All results, exclusions and calculation messages</summary>",
      "",
      table_chunk("all_results"),
      "",
      "</details>"
    )
  )
}

add_daily_summary <- function(b, x, item) {
  {
    s <- item$settings
    report_settings <- settings_for_book(b)
  }
  b$hierarchy <- s$hierarchy
  ids <- unlist(s$participant_ids, use.names = FALSE)
  s$source_id <- if (s$hierarchy) grouping_single_source_id(x)
  if (length(x$provenance$append_merge$source_records)) {
    s$origin <- preparation_variable_lineage(x$recipe)[[
      s$measurement
    ]]$source %||%
      s$measurement
    s$sources <- lapply(
      x$provenance$append_merge$source_records,
      function(f)
        list(
          dataset_id = f$dataset_id,
          mapping = f$mapping[c("measurement_target", "optional_targets")],
          unmapped_rows = f$unmapped_rows[intersect(
            s$origin,
            names(f$unmapped_rows)
          )]
        )
    )
  }
  b$needs <- c(
    b$needs,
    "daily_rows",
    "summary_one_day",
    "summary_display",
    "summary_trace",
    "summary_plot_view",
    "draw_summary",
    "summary_marks",
    if (s$hierarchy)
      c(
        "summary_day_parts",
        "summary_hierarchy_data",
        "summary_browse_view"
      ) else "summary_view"
  )
  b$extra <- c(b$extra, "summary = exposure_summary")
  b$add(
    "Summary \u00b7 Daily coverage",
    c(
      b$setup,
      report_settings(
        s,
        c(
          "measurement",
          "label",
          "timezone",
          "minimum_coverage_percent",
          "category",
          "hierarchy",
          if (s$hierarchy) c("grouping", "source_id", "node", "table_page"),
          if (length(s$sources)) c("origin", "sources")
        ),
        "daily"
      ),
      "basis <- daily_rows(prepared, daily)",
      "day_coverage <- function(dates, missing) {",
      "  LightLogR::remove_partial_data(dates, !!rlang::sym(\"reading\"),",
      "    threshold.missing = missing, handle.gaps = TRUE, show.result = TRUE)",
      "}",
      "regular_day <- function(x, time) {",
      "  duration <- function(level, direction = \"above\")",
      "    as.numeric(LightLogR::duration_above_threshold(x, time, direction, level, na.rm = TRUE))",
      "  first <- LightLogR::timing_above_threshold(x, time, \"above\", 250, na.rm = TRUE)$first",
      "  values <- c(duration_above_250 = duration(250), duration_above_1000 = duration(1000),",
      "    duration_below_1 = duration(1, \"below\"), dose = LightLogR::dose(x, time, na.rm = TRUE),",
      "    first_timing_above_250 = as.numeric(LightLogR::Datetime2Time(data.frame(first))$first))",
      "  stats::setNames(as.numeric(as.character(values)), names(values))",
      "}",
      "days <- basis$rows |> group_split(Id, date) |> lapply(function(d) {",
      "  result <- summary_one_day(d, daily$minimum_coverage_percent, daily$label)",
      if (s$hierarchy)
        c(
          "  if (\"mapped\" %in% names(d)) d$reading[!d$mapped] <- NA_real_",
          "  result$parts <- list(summary_day_parts(d, result))"
        ),
      "  result",
      "}) |> bind_rows()",
      "daily_rule <- tibble(Measurement = daily$label, Unit = 'lx', Zone = daily$timezone,",
      "  Minimum = paste0(daily$minimum_coverage_percent, '%'),",
      "  Rows_without_ID_or_time = basis$excluded_rows)"
    ),
    "Coverage is checked for each participant and local date before grouping. Implicit slots count as missing. LightLogR\u2019s summary table handles irregular or incomplete days. Durations are converted from seconds to minutes.",
    show = "daily_rule"
  )
  b$setup <- NULL
  weight <- if (s$weighting == "days")
    "Each included participant-day has equal weight." else if (s$hierarchy)
    "Child groups have equal weight. Where dates span groups, count each day once and average participants equally." else if (
    length(s$category)
  )
    "Average included days per participant, then participants per group. Each contributing group has equal weight." else
    "Average included days per participant. Each contributing participant has equal weight."
  b$add(
    "Summary \u00b7 Means and coverage",
    c(
      paste0("participants <- ", literal(ids)),
      sprintf("daily$focus <- %s", literal(s$focus)),
      sprintf("daily$weighting <- %s", literal(s$weighting)),
      if (s$hierarchy)
        c(
          "tree <- summary_hierarchy_data(days, basis, daily$focus, participants, daily$weighting)",
          "result <- summary_browse_view(tree, basis, daily$measurement, daily$focus, daily$weighting, daily$node)"
        ) else
        c(
          "result <- summary_view(days, basis, daily$measurement, daily$focus,",
          "                       participants, daily$weighting)"
        ),
      "daily$participants <- participants",
      "means <- summary_display(result)",
      "measure <- tibble(Measure = result$metric, Unit = result$unit,",
      "  Participants = nrow(result$people), Available = result$dataset_count,",
      "  Included = result$overall$included, Days = result$overall$days)"
    ),
    paste(
      weight,
      "The denominator excludes days without this channel. Hours show recorded time over expected time."
    ),
    show = "measure",
    report_tail = "dates <- summary_display(result, dates = TRUE)",
    check = table_chunk("means")
  )
  b$add(
    "Summary \u00b7 Distribution",
    c(
      report_settings(
        s,
        c(
          "plot",
          "pixels",
          "dark",
          "page",
          "plot_scope",
          "histogram_layout",
          "histogram_stack_bottom_to_top"
        ),
        "chart"
      ),
      "plotted <- summary_plot_view(result, chart$page)",
      "marks <- summary_marks(plotted, chart)",
      "distribution <- draw_summary(plotted, chart)"
    ),
    paste(
      switch(
        s$plot,
        dots = "Each point represents one included participant-day.",
        hist = "Bars count included participant-days. Bin edges use all eligible dates in the prepared dataset.",
        hist_groups = if (s$histogram_layout == "stacked")
          "Coloured segments count contributions in each group. The chosen group stays at the bottom." else
          "Bars count contributions side by side. Groups keep the same positions across bins."
      ),
      if (length(s$page))
        paste(
          "Only the groups in table rows",
          paste(unlist(s$plot_range), collapse = " to "),
          "are plotted."
        ) else "The plot uses the current selection."
    ),
    show = "@distribution",
    report_tail = c(
      "exposure_summary <- c(result, list(settings = daily, files = basis$files,",
      "  chart = chart, marks = marks))"
    )
  )
  b$heights[["distribution"]] <- if (s$plot == "dots")
    min(22, max(3.2, 1.3 + 0.29 * length(ids))) else
    4 +
      if (s$plot == "hist_groups")
        0.24 * ceiling(length(s$histogram_groups) / 3) else 0
  b$add(
    "Summary \u00b7 Trace a day",
    "trace_day <- summary_trace(result, basis)",
    paste(
      "The table follows the first included day, or the first date if no day qualifies.",
      if (s$hierarchy)
        "The reading count follows the selected group. Coverage uses the whole day." else
        "The arithmetic appears only where regular spacing reproduces the daily value."
    ),
    show = "trace_day",
    report_tail = "exposure_summary$trace <- trace_day",
    check = lines_of(
      "<details>",
      "<summary>All dates, coverage and exclusions</summary>",
      "",
      table_chunk("dates"),
      "",
      "</details>"
    )
  )
}

add_visual <- function(b, x, item) {
  {
    s <- item$settings
    report_settings <- settings_for_book(b)
  }
  rule <- if (s$linked)
    new_plot_grouping("custom", "participant", s$timezone) else
    x$analysis_settings$plot_grouping %||% new_plot_grouping()
  s$spec <- resolve_plot_grouping(
    rule,
    grouping_applied_spec(x) %||% new_grouping_spec(character())
  )
  s$source_id <- if (any(s$spec$keys %in% c("source", "recording")))
    grouping_single_source_id(x)
  clock <- point_clock_note(x$recipe, preparation_variable_lineage(x$recipe)[[s$variable]])
  s$aligned_slots <- !is.null(clock)
  s$match_clock <- point_plot_clocks(x$recipe, s$variable)[[s$variable]]
  interval <- identical(s$view, "day")
  draw <- !interval || "analysis.qmd" %in% b$formats
  if (interval && "analysis.R" %in% b$formats)
    b$needs <- c(b$needs, "interval_readout")
  if (interval) b$script_needs <- b$needs
  if (draw)
    b$needs <- c(
      b$needs,
      "plot_basis",
      "visualization_slots",
      "visualization_observations",
      "view_cells",
      "render_view",
      "visualization_clock",
      "visualization_limits",
      "view_table",
      switch(
        s$view,
        map = "map_details",
        typical = c("typical_dates", "typical_intervals", "typical_daily", "typical_profile",
          "typical_label", "typical_text"),
        day = "profile_data",
        overview = "overview_data",
        coverage = "visualization_coverage",
        patterns = "pattern_data"
      )
    )
  b$extra <- c(b$extra, "visualize = exposure_view")
  b$visual <- s
  title <- switch(
    s$view,
    map = "Exposure map",
    typical = "Typical day",
    day = "Day profile",
    overview = "Recording overview",
    coverage = "Recording coverage",
    patterns = switch(
      s$pattern,
      timeline = "Timeline",
      double = "Consecutive days",
      gaps = "Gaps",
      distribution = "Distributions"
    )
  )
  description <- switch(
    s$view,
    typical = paste(
      "Align dates by local clock time. Each person contributes one median per date and interval.",
      "For equal weight per person, first take each person\u2019s median across dates. For equal weight per participant-day, keep every daily value.",
      typical_spread(s$typical),
      if (isTRUE(s$whole_day)) "Whole day uses one median per recording and date from available readings in the selection, independent of the chart intervals.",
      if (identical(s$typical$bands, "sd")) "SD bands use the mean and sample standard deviation." else
        "Central ranges use equal tails and type 7 quantiles. The line and ranges use the same contributions.",
      "Grey marks intervals without contributions. Coverage uses the recording interval and the full local day before display grouping."
    ),
    map = if (s$aligned_slots)
      "Cells average the available series means from filled recording slots. Grey means no value. White dots mark partial cells. A plus marks uncertain timing."
      else "Each cell averages the available series means. A plus marks uncertain timing. Grey marks missing data.",
    day = paste(
      if (s$aligned_slots) "The table summarizes aligned values on the recording clock."
      else if (isTRUE(s$whole_day)) "The table summarizes all observed readings for the day." else
        "Interval statistics use original readings.",
      switch(
        s$comparison,
        recording = "The comparison pools other dates for the selected participant series.",
        calendar = "The comparison pools the other selected participants on this date.",
        date = "The comparison uses the selected participant series and date.",
        all = "The comparison pools the other selected participant dates.",
        none = "No comparison was selected."
      ),
      if (s$comparison != "none")
        "A dashed aggregate uses complete intervals only." else ""
    ),
    overview = paste(
      "Use the prepared timestamps of each recording in the selected groups.",
      "The page follows the selected recording. Orange marks show explicit gaps and absent timestamps on regular clocks.",
      "Only the counts depend on the selected measurement. Short gaps appear as ticks."
    ),
    coverage = "The strip follows elapsed hours between local midnights. For regular sampling faster than 15 minutes, colour height shows each status share within 15-minute blocks. Irregular timing leaves the expected count unknown.",
    patterns = s$pattern
  )
  if (s$view == "patterns")
    description <- switch(
      s$pattern,
      timeline = "The timeline uses elapsed time with labels in the displayed time zone.",
      double = "Adjacent rows repeat one date. Lines break at gaps and changes of local clock offset.",
      gaps = "Spacing measures seconds between retained recording timestamps. For aligned columns, empty recording slots include unmatched times, even when the source has no gaps.",
      distribution = if (s$aligned_slots)
        "Each filled recording slot in the selected clock interval counts once. Boxes show quartiles and the median. Whiskers reach the minimum and maximum."
        else "Each finite reading in the selected clock interval counts once. Boxes show quartiles and the median. Whiskers reach the minimum and maximum."
    )
  if (s$aligned_slots) {
    description <- paste(description, clock, "Empty recording slots include unmatched timestamps.")
    if (s$match_clock$step > 0 && !s$view %in% c("coverage", "typical", "overview"))
      description <- paste(description,
        "Times between source readings outside the match window are skipped when drawing traces and checking intervals. Missing eligible readings and recording gaps still break lines.")
  }
  fields <- c(
    if (s$aligned_slots) c("aligned_slots", "match_clock"),
    "view",
    "variable",
    "rendered_label",
    "unit",
    "timezone",
    "display_groups",
    "date_window",
    "file",
    "date",
    if (isTRUE(s$whole_day)) "whole_day" else "start_seconds",
    "bin_seconds",
    "raw_labels",
    "scale_choice",
    "scale",
    "extent",
    "pixels",
    "dark",
    "day_only",
    "constant",
    "grouping_mode",
    "spec",
    "source_id",
    if (s$view == "overview") c("overview_axis", "size"),
    if (s$view == "typical") c("typical", "size"),
    if (s$view == "map")
      c("palette", "bands", "layout", "size", "mark", "question"),
    if (s$view == "day")
      c(
        "geometry",
        "resolution_choice",
        "day_resolution",
        "comparison",
        "peers",
        "peer"
      ),
    if (s$view %in% c("day", "patterns")) "overlays",
    if (length(s$state_value) && s$view %in% c("day", "patterns")) "state_value",
    if (s$view == "patterns")
      c(
        "pattern",
        "distribution_window",
        "distribution_clock",
        "temporal_style_choice",
        "temporal_geometry"
      )
  )
  if (interval) {
    selected <- c(
      "variable",
      "timezone",
      "file",
      "date",
      if (isTRUE(s$whole_day)) "whole_day" else "start_seconds",
      "bin_seconds",
      "comparison"
    )
    b$interval_context <- s[setdiff(fields, selected)]
  }
  b$add(
    paste("Visualize \u00b7", title),
    c(
      b$setup,
      report_settings(s, fields, "view"),
      "plot_data <- plot_basis(prepared, view)",
      "slots <- visualization_slots(plot_data)",
      "observations <- visualization_observations(plot_data, slots, view$variable)",
      "groups <- match(unlist(view$display_groups), plot_data$group_names)",
      "file <- match(view$file, plot_data$files)",
      "date <- as.Date(view$date)",
      "lux <- tolower(trimws(view$unit)) %in% c(\"lx\", \"lux\")",
      "if (view$extent == \"dataset\") view$reading_limits <- visualization_limits(observations$value, lux)",
      if (!s$view %in% c("coverage", "overview"))
        "window <- view_cells(observations, view, groups)",
      switch(
        s$view,
        map = "values <- map_details(observations, window, view, lux)",
        typical = c(
          "choice <- view$typical",
          "# Check full recording days before splitting them into display groups.",
          "dates <- typical_dates(observations, view$timezone)",
          "intervals <- typical_intervals(observations, dates, plot_data, window$cells,",
          "                              view$bin_seconds, choice$group, choice$level)",
          "# Collapse parallel recordings to one median per person, date and clock interval.",
          "daily <- typical_daily(intervals, choice$coverage)",
          "# Equal per person uses a median across dates first. The other group option counts every participant-day.",
          "values <- typical_profile(daily, choice, view$bin_seconds)",
          if (isTRUE(s$whole_day)) c(
            "# Recalculate the summary from the selected readings over each full local date.",
            "whole <- typical_intervals(observations, dates, plot_data, window$cells,",
            "                           86400, choice$group, choice$level)",
            "values$whole <- typical_profile(typical_daily(whole, choice$coverage), choice, 86400)"
          ),
          "profile <- values$curve  # estimate is the chosen line. Counts and band limits share its contributions."
        ),
        day = "values <- profile_data(observations, plot_data, view, file, date, window$cells, groups)",
        overview = "values <- overview_data(observations, plot_data, groups, file)",
        coverage = "values <- visualization_coverage(observations, file, view$timezone)",
        patterns = "values <- pattern_data(observations, plot_data, view, file, date, window$cells)"
      ),
      "figure <- render_view(values, plot_data, view)",
      "readout <- view_table(values, plot_data, view)",
      "exposure_view <- list(settings = view, groups = plot_data$group_names,",
      "                      data = values, readout = readout)",
      "caption <- tibble(Measurement = paste0(view$rendered_label, \" (\", view$unit, \")\"), Zone = view$timezone,",
      if (
        s$view == "map" || s$view == "patterns" && s$pattern == "distribution"
      )
        "  Groups = paste(unlist(view$display_groups), collapse = \", \")," else if (s$view == "typical")
        c("  Profile = typical_label(choice), Resolution = paste(view$bin_seconds / 60, 'min'),",
          "  Method = typical_text(choice), Dates = view$date_window,") else
        "  Series = paste(view$file, view$date, sep = \" \u00b7 \"),",
      if (s$view %in% c("day", "typical"))
        c(
          "  Interval = if (isTRUE(view$whole_day)) \"Whole day\" else paste(visualization_clock(view$start_seconds),",
          "    visualization_clock(view$start_seconds + view$bin_seconds), sep = \" to \"),"
        ),
      if (s$view == "patterns" && s$pattern == "distribution")
        "  Interval = paste(visualization_clock(unlist(view$distribution_clock)), collapse = \" to \"),",
      if (s$view == "overview")
        "  Axis = view$overview_axis)" else if (s$view == "coverage" || s$view == "patterns" && s$pattern == "gaps")
        "  Scale = \"Elapsed time\")" else if (s$view == "map" && s$bands)
        "  Scale = \"Bands\")" else "  Scale = view$scale)"
    ),
    paste(
      c(
        if (s$day_only) "This view contains only the requested date.",
        description
      ),
      collapse = " "
    ),
    show = "@figure",
    check = table_chunk("readout"),
    script = if (interval)
      piece(
        if (isTRUE(s$whole_day)) "Visualize \u00b7 Whole day" else "Visualize \u00b7 Inspected interval",
        c(
          b$setup,
          report_settings(s, selected, "interval"),
          "exposure_view <- interval_readout(prepared, c(interval, interval_context))"
        ),
        if (s$aligned_slots)
          paste("Count filled recording slots for the selection and its comparison.", clock)
        else if (isTRUE(s$whole_day)) "Use all observed readings for the selected day and its comparison." else
          "Use the original readings for the selected interval and its comparison.",
        show = "exposure_view$readout"
      )
  )
  b$heights[["figure"]] <- if (s$view == "map")
    max(
      3,
      2.4 *
        ceiling(
          length(s$display_groups) /
            visualization_map_columns(s$pixels, s$layout)
        ) +
        1
    ) else 4.3
}

add_origin <- function(book, plan, prefix = "") {
  switch(
    plan$kind,
    sample = book$add(
      "Import \u00b7 LightLogR sample",
      c("imported <- LightLogR::sample.data.environment"),
      "The two recordings use different sampling intervals."
    ),
    table = add_table(book, plan, prefix),
    logger = add_logger(book, plan, prefix),
    glc = add_glc(book, plan, prefix),
    glc_local = match_glc_origin(book, plan, prefix),
    append = add_append(book, plan, prefix)
  )
  for (s in plan$splits) {
    key <- if (s$field == "Participant ID")
      "as.character(imported$Id)" else if (startsWith(s$field, "Local date"))
      sprintf(
        "as.Date(imported$Datetime, tz = %s)",
        literal(s$timezone)
      ) else if (startsWith(s$field, "Group by "))
      paste0("imported[[", literal(sub("^Group by ", "", s$field)), "]]") else
      reject_export(
        "This split field is unavailable. Reopen the parent dataset."
      )
    book$add(
      "Split",
      c(
        paste0("retain <- ", literal(s$values)),
        paste0("selected <- ", key, " %in% retain"),
        "imported <- imported[selected, , drop = FALSE]",
        "split_counts <- data.frame(Kept = sum(selected), Omitted = sum(!selected))"
      ),
      "Continue with the retained branch of the original input.",
      show = "split_counts"
    )
  }
}

variable_code <- function(b) {
  if (!isTRUE(b$glc))
    return("metadata <- jsonlite::fromJSON(\"variables.json\")")
  b$helper("describe_variables", describe_variables)
  c(
    paste0("fields <- ", literal(b$glc_fields)),
    "original <- describe_variables(source_variables, fields)",
    if (isTRUE(b$variable_edits))
      c(
        "edits <- glc$overlay$tables$variables |>",
        if (length(b$glc_scope))
          sprintf("  filter(source_scope == %s) |>", literal(b$glc_scope)),
        "  select(dataset_id, file_group_id, name, new_label = label, new_unit = unit)",
        "applied <- source_variables |>",
        "  left_join(edits, by = c(\"dataset_id\", \"file_group_id\", \"name\"), relationship = \"many-to-one\") |>",
        "  mutate(label_edit = !is.na(new_label) & nzchar(new_label),",
        "         unit_edit = !is.na(new_unit) & nzchar(new_unit),",
        "         label = if_else(label_edit, as.character(new_label), label),",
        "         unit = if_else(unit_edit, as.character(new_unit), unit)) |>",
        "  describe_variables(fields)"
      ) else "applied <- original",
    if (length(b$definitions))
      c(
        "# Fields defined by LightLogWeb or changed in Prepare",
        paste0("defined <- ", literal(b$definitions)),
        "definitions <- jsonlite::fromJSON(\"variables.json\")",
        "original <- rows_update(original, filter(definitions$source, variable %in% defined), by = \"variable\")",
        "applied <- rows_update(applied, filter(definitions$applied, variable %in% defined), by = \"variable\")"
      ),
    "metadata <- list(source = original, applied = applied)"
  )
}

package_lines <- function(packages) {
  c(
    paste0("packages <- ", literal(packages)),
    "missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]",
    "if (length(missing_packages)) stop(\"Install these R packages first: \", paste(missing_packages, collapse = \", \"), call. = FALSE)",
    sprintf(
      "if (packageVersion(\"LightLogR\") != \"%s\") stop(\"This analysis requires LightLogR %s.\", call. = FALSE)",
      as.character(packageVersion("LightLogR")),
      as.character(packageVersion("LightLogR"))
    ),
    if (
      "glcdp" %in%
        packages
    )
      "if (packageVersion(\"glcdp\") != \"1.3.0\") stop(\"This download requires glcdp 1.3.0.\", call. = FALSE)",
    "suppressPackageStartupMessages(library(dplyr))"
  )
}

group_lines <- function(
  b,
  spec,
  ctx,
  reset = FALSE,
  input = "prepared",
  native = FALSE,
  existing = character()
) {
  s <- grouping_migrate_spec(spec)
  t <- s$temporal
  other <- s$other
  keys <- s$keys
  more <- NULL
  expand <- isTRUE(other$category$include_unused)
  expressions <- fields <- character()
  add <- function(key, code) {
    column <- tail(make.unique(c(fields, paste0(".llw_group_", key))), 1L)
    fields <<- c(fields, column)
    expressions <<- c(expressions, setNames(code, column))
  }
  zone <- if (s$timezone == "prepared")
    paste0("lubridate::tz(", input, "$Datetime)") else literal(s$timezone)
  if (any(startsWith(ctx$columns, ".llw_group_")))
    reject_export(
      "A source column has a reserved grouping name. Rename it and apply the groups again."
    )
  if (reset) {
    more <- "prepared <- prepared |> ungroup() |> select(-starts_with('.llw_group_', ignore.case = FALSE))"
    existing <- character()
  }
  if (length(intersect(keys, c("interval", "recording_day", "clock_window")))) {
    b$helper("local_boundary", local_boundary)
    b$helper("clock_group", clock_group)
  }
  if (length(intersect(keys, c("photoperiod", "photoperiod_counter")))) {
    b$helper("recording_key", recording_key)
    b$helper(
      "solar_periods",
      plain_method(
        grouping_solar_frame,
        c(grouping_recording_identity = "recording_key")
      )
    )
    more <- c(
      more,
      paste0("solar <- solar_periods(list(data = ", input, "), ", zone, ","),
      sprintf(
        "  list(latitude = %s, longitude = %s, depression = %s), counter = %s)",
        literal(t$solar$latitude),
        literal(t$solar$longitude),
        literal(t$solar$depression),
        literal(
          "photoperiod_counter" %in%
            keys
        )
      )
    )
  }
  local <- sprintf(
    "as.Date(Datetime, tz = %s)",
    if (s$timezone == "prepared") "lubridate::tz(Datetime)" else
      literal(s$timezone)
  )
  weekday <- paste0("lubridate::wday(", local, ", week_start = 1)")
  for (key in keys) {
    if (native && key == "participant" && !expand) {
      fields <- c(fields, "Id")
      next
    }
    if (key == "category") {
      columns <- other$category$columns %||% other$category$variable
      if (native && !expand) {
        fields <- c(fields, columns)
        next
      }
      b$helper("category_key", category_key)
      for (n in columns)
        add(
          key,
          paste0(
            "category_key(.data[[",
            literal(n),
            "]]",
            if (expand) ", keep_levels = TRUE",
            ")"
          )
        )
      next
    }
    if (key == "numeric_bin") b$helper("bin_key", bin_key)
    if (key %in% c("source", "recording")) {
      b$helper("category_key", category_key)
      source_expr <- if ("llw_source_dataset_id" %in% ctx$columns)
        "llw_source_dataset_id" else
        paste0(
          "rep(",
          literal(ctx$grouping_source_id %||% NA_character_),
          ", n())"
        )
    }
    if (key == "recording") b$helper("recording_label", recording_label)
    e <- switch(
      key,
      participant = "na_if(as.character(Id), \"\")",
      local_date = local,
      day_type = paste0(
        "if_else(",
        weekday,
        " >= 6, \"Weekend\", \"Weekday\")"
      ),
      weekday = paste0(
        "factor(",
        weekday,
        ", 1:7,\n    labels = c('Monday','Tuesday','Wednesday','Thursday','Friday','Saturday','Sunday'))"
      ),
      iso_week = sprintf("format(%s, \"%%G-W%%V\")", local),
      local_hour = paste0(
        "format(as.POSIXlt(Datetime, tz = ",
        zone,
        "), \"%Y-%m-%d %H:00 %z\", tz = ",
        zone,
        ")"
      ),
      numeric_bin = sprintf(
        "bin_key(.data[[%s]], %s)",
        literal(other$numeric_bin$variable),
        literal(other$numeric_bin$cuts)
      ),
      source = paste0("category_key(", source_expr, ")"),
      recording = sprintf(
        "recording_label(%s, Id, %s)",
        source_expr,
        if (
          "file_group_id" %in%
            ctx$columns
        )
          "file_group_id" else if ("file.name" %in% ctx$columns)
          "file.name" else "NA_character_"
      ),
      interval = sprintf(
        "clock_group(Datetime, %s, minutes = %s)",
        zone,
        literal(t$interval$minutes)
      ),
      recording_day = sprintf(
        "clock_group(Datetime, %s, start = %s)",
        zone,
        literal(t$recording_day$start)
      ),
      clock_window = sprintf(
        "clock_group(Datetime, %s, start = %s, end = %s)",
        zone,
        literal(t$clock_window$start),
        literal(t$clock_window$end)
      ),
      photoperiod = ".env$solar$photoperiod",
      photoperiod_counter = ".env$solar$photoperiod_counter",
      reject_export(
        "An older grouping rule needs review. Apply the groups again in Prepare."
      )
    )
    if (expand && key %in% c("numeric_bin", "weekday"))
      e <- paste0("as.character(", e, ")")
    add(key, e)
  }
  fields <- unique(fields)
  if (!length(expressions) && identical(fields, existing))
    return(c(more, if (input != "prepared") paste0("prepared <- ", input)))
  if (!length(fields))
    return(c(more, paste0("prepared <- ungroup(", input, ")")))
  if (expand) b$helper("include_empty", include_empty)
  op <- if (expand) sprintf("include_empty(%s)", literal(fields)) else if (
    all(fields %in% c("Id", "study_site", "event"))
  )
    paste0("group_by(", paste(fields, collapse = ", "), ")") else
    paste0("group_by(across(all_of(", literal(fields), ")), .drop = TRUE)")
  if (!length(expressions))
    return(c(more, paste0("prepared <- ", input, " |> ", op)))
  clauses <- paste0("    ", names(expressions), " = ", expressions)
  c(
    more,
    paste0(
      "prepared <- ",
      input,
      " |> ",
      if (!identical(existing, character())) "ungroup() |>"
    ),
    "  mutate(",
    paste0(paste(clauses, collapse = ",\n"), ") |>"),
    paste0("  ", op)
  )
}

step_code <- function(b, type, a, ctx, version, epoch) {
  if (type == "match_table") return(match_replay(b, a))
  if (isTRUE(b$by_participant)) {
    if (type == "gaps" && isTRUE(ctx$direct_gap))
      return("prepared <- prepared |> LightLogR::gap_handler()")
    if (type == "aggregate" && !identical(ctx$identity_columns, "Id"))
      ctx$numeric_only <- FALSE
  }
  out <- step_with_sources(b, type, a, ctx, version, epoch)
  if (isTRUE(b$by_participant) && type == "variability") {
    keys <- series_keys(
      stats::setNames(vector("list", length(ctx$columns)), ctx$columns),
      ctx$grouping,
      "participant"
    )
    out[out == "by_file <- recordings_for(imported)"] <- sprintf(
      "by_file <- group_by(%s, across(all_of(%s)), .drop = TRUE)",
      if (is.null(epoch)) "imported" else "prepared",
      literal(keys)
    )
  }
  out
}

card_lines <- function(cards, groups) {
  code <- character()
  done <- character()
  if (any(cards$metric %in% response_metrics)) {
    code <- c("# Model each uninterrupted series first. Summarize the resulting curves by date.",
      "response_curve <- function(data, card) {",
      deparse(body(response_curve), width.cutoff = 86L)[-1L], "")
  }
  for (i in seq_len(nrow(cards))) {
    s <- cards[i, , drop = FALSE]
    key <- s$metric
    calc <- paste0("calculate_", key)
    if (!key %in% done) {
      choices <- cards[cards$metric == key, , drop = FALSE]
      mixed_pool <- any(vapply(
        seq_len(nrow(choices)),
        function(j)
          !"participant" %in% metric_groups(groups, choices[j, ])$keys,
        TRUE
      ))
      code <- c(
        code,
        paste0(calc, " <- function(data, card) {"),
        paste0("  ", formula_lines(key, choices, mixed_pool)),
        "}",
        ""
      )
      done <- c(done, key)
    }
    set <- c(
      "instance",
      "label",
      "variable",
      if (s$parameter != "none") "setting",
      if (s$comparison != "none") "comparison",
      if (s$comparison == "between") "upper",
      if (nzchar(s$field)) "field",
      if (key == "window") c("period_type", "light_scale", "wrap"),
      if (key %in% c("pulse", "episode")) c("min_length", "max_break"),
      if (key == "pulse") "break_percent",
      if (key %in% c("mder", response_metrics)) c("numerator", "denominator"),
      if (key %in% response_metrics) "across_days",
      if (key == "nvrc") c("sleep_onset", "reference_day")
    )
    values <- vapply(
      set,
      function(name) paste0(name, " = ", literal(s[[name]])),
      ""
    )
    line <- c(
      paste(values[1:2], collapse = ", "),
      paste(values[-(1:2)], collapse = ", "),
      paste0("by = ", literal(metric_groups(groups, s)$keys)),
      if (key %in% response_metrics) "curve = response_curve",
      paste0("calculate = ", calc)
    )
    code <- c(
      code,
      paste0("card_", i, " <- card_result(readings,"),
      paste0("  ", paste(line, collapse = ",\n  "), ")"),
      ""
    )
  }
  c(
    code,
    paste0(
      "card_rows <- bind_rows(",
      paste0("card_", seq_len(nrow(cards)), collapse = ", "),
      ")",
      if (any(cards$automatic)) " |> name_results()" else ""
    )
  )
}

add_append <- function(book, plan, prefix) {
  spec <- plan$append$spec
  converted <- character()
  book$helper("map_input", map_input)
  book$helper("combine_inputs", combine_inputs)
  for (i in seq_along(plan$children)) {
    child <- plan$children[[i]]
    tag <- paste0(prefix, "input", i, "/")
    add_origin(book, child, tag)
    ref <- plan$append$source_records[[i]]
    m <- ref$mapping
    name <- paste0(gsub("/", "_", prefix), "input", i)
    converted <- c(converted, name)
    if (!identical(m$datetime_column, "Datetime"))
      reject_export(
        "Append uses a different timestamp field. Choose Datetime before appending."
      )
    device <- ref$factual_metadata$device %||%
      ref$source_manifest$details$device %||%
      NA_character_
    book$add(
      paste("Append \u00b7 Input", i),
      c(
        sprintf("%s <- map_input(imported,", name),
        sprintf(
          "  source_id = %s, source_name = %s,",
          literal(ref$dataset_id),
          literal(ref$display_name)
        ),
        sprintf(
          "  participant = %s, prefix = %s,",
          literal(m$participant_column),
          literal(
            if (spec$participant_policy == "prefix_source") m$participant_prefix
          )
        ),
        sprintf(
          "  input = %s,",
          literal(c(m$measurement_column, m$optional_columns))
        ),
        sprintf(
          "  output = %s,",
          literal(c(m$measurement_target, m$optional_targets))
        ),
        sprintf(
          "  as_text = %s,",
          literal(m$optional_targets[m$optional_coercions == "character"])
        ),
        sprintf(
          "  device = %s, source_zone = %s,",
          literal(device),
          literal(
            ref$source_manifest$source_timezone %||%
              NA_character_
          )
        ),
        sprintf(
          "  alignment = %s, zone = %s)",
          literal(spec$time_alignment),
          literal(spec$output_timezone)
        )
      ),
      "Map the source columns and retain the original local clock and row identities."
    )
  }
  book$add(
    "Append & Merge",
    c(
      paste0("zone <- ", literal(spec$output_timezone)),
      paste0("output_unit <- ", literal(spec$output_unit)),
      sprintf(
        "imported <- combine_inputs(%s)",
        paste(converted, collapse = ", ")
      )
    ),
    "Keep every source row. Mark duplicate and overlapping participant times separately."
  )
}

add_glc <- function(book, plan, prefix) {
  import_package(book, plan, prefix)
  if (isTRUE(book$glc)) {
    lines <- c(
      "glc_metadata <- glcdp::glc_metadata(package)",
      "source_variables <- glcdp::glc_variables(package, dataset_id = dataset_id, file_group = file_group)"
    )
  } else {
    lines <- c(
      if (!isTRUE(book$package_metadata)) "glc_metadata <- list()",
      sprintf(
        "glc_metadata[[%s]] <- glcdp::glc_metadata(package)",
        literal(sub("/$", "", prefix))
      )
    )
  }
  book$package_metadata <- TRUE
  book$add(
    "Import \u00b7 Package metadata",
    lines,
    "The package metadata can include people outside this selection. The readings use only the selected files."
  )
}

add_logger <- function(book, plan, prefix) {
  m <- plan$manifest
  a <- m$import_arguments
  files <- m$original_filenames
  path <- paste0(prefix, "raw")
  for (i in seq_along(files))
    book$require(
      file.path(path, files[i]),
      sub("^sha256:", "", m$hashes[i]),
      if (plan$includes)
        file.path(example_directory(), "examples", "pair", "raw", files[i])
    )
  if (!(plan$includes && book$include)) {
    dest <- file.path(book$folder, path)
    dir.create(dest, recursive = TRUE, showWarnings = FALSE, mode = "0700")
    marker <- "Store raw files here.txt"
    if (tolower(marker) %in% tolower(files)) {
      candidates <- sprintf(
        "Store raw files here (%d).txt",
        seq_len(length(files) + 1L)
      )
      marker <- candidates[which(!tolower(candidates) %in% tolower(files))[1L]]
    }
    writeLines(
      c(
        "Store the original logger files in this folder.",
        "Keep the exact filenames below. Leave this note in place or remove it.",
        "",
        files,
        "",
        "Return to the folder containing analysis.R or analysis.qmd to run the analysis.",
        "The import checks each file against the original recorded by LightLogWeb."
      ),
      file.path(dest, marker),
      useBytes = TRUE
    )
  }
  if (
    !is.null(m$details$preflight$LightLogR_version) &&
      !identical(
        m$details$preflight$LightLogR_version,
        as.character(packageVersion("LightLogR"))
      )
  )
    reject_export(
      "The logger was imported with another LightLogR version. Reimport the originals before exporting."
    )
  mode <- a$id_mode
  ids <- a$filename_to_id$proposed_id
  rule <- a$filename_pattern
  if (
    is.null(rule) &&
      plan$includes &&
      identical(mode, "extract") &&
      identical(unname(ids), sub("_h.txt$", "", files))
  )
    rule <- "^([^_]+_S[0-9]+)"
  old <- identical(mode, "extract") && is.null(rule)
  map <- data.frame(filename = files, proposed_id = ids, mode = mode)
  if (length(a$id_origin) == length(files)) map$id_origin <- a$id_origin
  jsonlite::write_json(
    map,
    file.path(book$folder, paste0(gsub("/", "-", prefix), "filename-ids.json")),
    pretty = TRUE,
    na = "null",
    auto_unbox = TRUE
  )
  if (
    !mode %in% c("manual", "automated", "extract") ||
      length(ids) != length(files)
  )
    reject_export(
      "The filename mapping is incomplete. Reimport the logger files."
    )
  id_arg <- if (mode == "manual")
    paste0("manual.id = ", literal(unique(ids))) else
    paste0("auto.id = ", literal(rule %||% ".*"))
  reader <- names(LightLogR::import)[match(a$device, names(LightLogR::import))]
  book$add(
    "Import \u00b7 Logger files",
    c(
      paste0("zone <- ", literal(m$source_timezone)),
      sprintf("files <- file.path(%s, %s)", literal(path), literal(files)),
      sprintf("imported <- LightLogR::import$%s(", reader),
      sprintf("  files, version = %s, tz = zone,", literal(a$version)),
      paste0("  ", id_arg, ","),
      if (!is.null(a$modality))
        paste0("  modality = ", literal(a$modality), ","),
      sprintf(
        "  not.before = as.Date(%s), dst_adjustment = %s,",
        literal(as.character(a$not.before)),
        literal(a$dst_adjustment)
      ),
      sprintf(
        "  remove_duplicates = %s, auto.plot = FALSE, silent = TRUE",
        literal(a$remove_duplicates)
      ),
      ")",
      if (old)
        c(
          "imported <- ungroup(imported)",
          paste0("mapped_ids <- ", literal(ids)),
          paste0(
            "from_file <- match(imported$file.name, ",
            literal(raw_filename_stem(files)),
            ")"
          ),
          "stopifnot(!anyNA(from_file))",
          "fallback <- as.character(imported$Id) == imported$file.name",
          "imported$Id <- factor(ifelse(fallback, mapped_ids[from_file], as.character(imported$Id)))",
          "imported <- imported |> group_by(Id) |> arrange(Datetime, .by_group = TRUE)"
        )
    ),
    switch(
      mode,
      manual = "Use the participant ID entered at import.",
      automated = "Use the device reader\u2019s IDs and its filename fallback.",
      extract = if (old)
        "This earlier import recorded the filename mapping only. Apply it where the reader used a filename." else
        "Extract the participant ID from each filename when the device supplies none."
    )
  )
  book$notes <- c(
    book$notes,
    paste(
      "Logger files belong in",
      paste0(path, "/."),
      "Keep their original names."
    ),
    "filename-ids.json gives the wizard mapping. Embedded participant IDs take precedence.",
    if (plan$includes)
      "ActLumus example from Broszio, Zauner and Spitschan (2026), DOI 10.5281/zenodo.18111232, CC BY 4.0."
  )
}

add_table <- function(book, plan, prefix) {
  k <- plan$table$key
  file <- file.path(example_directory(), "inputs", paste0(k, ".csv.gz"))
  lev <- file.path(example_directory(), "inputs", paste0(k, "-levels.csv"))
  dest <- paste0(prefix, "melidos.csv.gz")
  coding <- paste0(prefix, "categories.csv")
  book$require(dest, plan$table$digest, file)
  book$require(
    coding,
    digest::digest(file = lev, algo = "sha256"),
    lev,
    optional = FALSE
  )
  book$pkgs <- c(book$pkgs, "readr")
  book$notes <- c(
    book$notes,
    "The supplied MeLiDos example table is the starting input. Keep its file and categories together.",
    "Source tables, CC BY 4.0. The supplied extract preserves gaps.",
    if (k == "iz") c(
      "Didikoglu et al. (2025). Personal light exposure dataset for Izmir, T\u00fcrkiye. DOI 10.5281/zenodo.16568109.",
      paste(plan$manifest$details$repository, plan$manifest$details$revision, plan$manifest$details$file_group)
    ) else c(
      "Guidolin, Zauner and Spitschan (2026), DOI 10.5281/zenodo.16895188.",
      "Broszio, Zauner and Spitschan (2026), DOI 10.5281/zenodo.18111232."
    )
  )
  book$add(
    "Import \u00b7 Supplied example",
    c(
      paste0("zone <- ", literal(plan$manifest$source_timezone)),
      sprintf(
        "categories <- read.csv(%s, colClasses = 'character')",
        literal(coding)
      ),
      sprintf(
        "imported <- readr::read_csv(%s, show_col_types = FALSE) |>",
        literal(dest)
      ),
      "  mutate(Datetime = lubridate::with_tz(Datetime, zone),",
      "         across(c(Id, file.name, study_site),",
      "                ~ factor(.x, levels = categories$level[categories$variable == cur_column()]))) |>",
      "  as.data.frame()"
    ),
    "The supplied table includes study site. Restore local time and the original category levels before grouping."
  )
}

step_with_sources <- function(b, type, a, ctx, version, epoch) {
  if (type == "gaps" && isTRUE(ctx$direct_gap)) {
    identity <- setdiff(
      ctx$identity_columns,
      c("Id", ctx$grouping$other$category$columns)
    )
    return(c(
      "prepared <- prepared |>",
      if (identical(identity, "file.name"))
        "  group_by(file.name, .add = TRUE) |>" else if (length(identity))
        sprintf(
          "  group_by(across(all_of(%s)), .add = TRUE) |>",
          literal(identity)
        ),
      "  LightLogR::gap_handler()"
    ))
  }
  code <- earlier_step_code(b, type, a, ctx, version, epoch)
  if (type != "gaps") return(code)
  fields <- gap_categories(ctx$grouping, version)
  if (!length(fields)) return(code)
  c(
    sprintf(
      "prepared <- prepared |> group_by(across(all_of(%s)), .add = TRUE, .drop = TRUE)",
      literal(fields)
    ),
    code
  )
}

formula_lines <- function(metric, choices, mixed_pool) {
  if (metric %in% response_metrics) {
    calculation <- if (metric == "nvrd") direct_response else circadian_response
    lines <- deparse(body(calculation), width.cutoff = 86L)
    return(sub("^    ", "", lines[-c(1L, length(lines))]))
  }
  timed <- c(
    "minutes",
    "spell",
    "first",
    "mean",
    "last",
    "window",
    "barroso",
    "dose",
    "half",
    "centroid",
    "stability",
    "variability"
  )
  common <- c(
    if (metric != "recorded" && metric != "mder") "light <- data$reading",
    if (metric %in% timed) "time <- data$Datetime",
    if (
      metric %in%
        c(
          "minutes",
          "spell",
          "first",
          "mean",
          "last",
          "level",
          "episode",
          "pulse"
        )
    )
      c(
        "direction <- if (card$comparison == \"below\") \"below\" else \"above\"",
        if (metric != "level")
          "threshold <- if (card$comparison == \"between\") c(card$setting, card$upper) else card$setting"
      ),
    if (
      metric %in%
        c(
          "minutes",
          "spell",
          "window",
          "barroso",
          "dose",
          "level",
          "ema",
          "pulse"
        )
    )
      c(
        "seconds <- metric_epoch(data)",
        "epoch <- lubridate::dseconds(seconds)"
      )
  )
  answer <- switch(
    metric,
    minutes = c(
      "if (!is.finite(seconds)) {",
      "  hit <- switch(card$comparison, above = light >= card$setting,",
      "    below = light <= card$setting, between = light >= card$setting & light < card$upper)",
      "  return(sum(data$epoch[hit]) / 60)",
      "}",
      "as.numeric(LightLogR::duration_above_threshold(",
      "  light, time, direction, threshold, epoch = epoch), units = \"minutes\")"
    ),
    level = c(
      "target <- card$setting * 3600",
      "if (!is.finite(seconds) || !whole_intervals(target, seconds)) {",
      "  ranked <- order(light, decreasing = direction == \"above\")",
      "  return(light[ranked][which(cumsum(data$epoch[ranked]) >= target)[1L]])",
      "}",
      "LightLogR::threshold_for_duration(light, data$Datetime, paste(card$setting, \"hours\"),",
      "  direction, epoch = epoch)"
    ),
    first = ,
    mean = ,
    last = sprintf(
      "as.numeric(LightLogR::timing_above_threshold(light, time, direction, threshold)$%s)",
      metric
    ),
    spell = "as.numeric(LightLogR::period_above_threshold(light, time, direction, threshold, epoch = epoch), units = \"minutes\")",
    half = "as.numeric(LightLogR::midpointCE(light, time))",
    centroid = c(
      "bin <- if (card$setting > 1) paste(card$setting, \"minutes\")",
      "as.numeric(LightLogR::centroidLE(light, time, bin.size = bin))"
    ),
    window = c(
      "on_log_scale <- card$light_scale == \"log\"",
      "levels <- if (on_log_scale) LightLogR::log_zero_inflated(light) else light",
      "period <- LightLogR::bright_dark_period(levels, time, card$period_type,",
      "  paste(card$setting, \"hours\"), epoch = epoch, loop = card$wrap)",
      "if (on_log_scale) period$mean <- LightLogR::exp_zero_inflated(period$mean)",
      "list(value = as.numeric(period[[card$field]]), related = period)"
    ),
    barroso = c(
      "fields <- LightLogR::barroso_lighting_metrics(light, time, epoch = epoch)",
      "fields$bright_cluster <- as.numeric(fields$bright_cluster, units = \"minutes\")",
      "fields$dark_cluster <- as.numeric(fields$dark_cluster, units = \"minutes\")",
      "list(value = fields[[card$field]], related = fields)"
    ),
    stability = "LightLogR::interdaily_stability(light, time)",
    variability = "LightLogR::intradaily_variability(light, time)",
    dose = "LightLogR::dose(light, time, epoch = epoch)",
    disparity = "LightLogR::disparity_index(light)",
    recorded = "sum(data$epoch) / 60",
    mder = "stats::median(data$ratio, na.rm = TRUE)",
    cross = ,
    pulse = ,
    episode = ,
    ema = NULL,
    stop("Unknown card calculation")
  )
  if (metric %in% trace_metrics) {
    return(c(
      "light <- data$reading",
      "time <- data$Datetime",
      "seconds <- metric_epoch(data)",
      "trace <- list(recording = data$file[1], epoch = seconds)",
      switch(
        metric,
        cross = c(
          "n <- LightLogR::frequency_crossing_threshold(light, card$setting)",
          "i <- which(diff(light >= card$setting) != 0L) + 1L",
          "trace$crossings <- data.frame(before = time[i - 1L], after = time[i],",
          "  from = light[i - 1L], to = light[i],",
          "  direction = ifelse(light[i] >= card$setting, \"Up\", \"Down\"))",
          "list(value = n, related = trace)"
        ),
        ema = c(
          "trace$time <- time",
          "trace$series <- LightLogR::exponential_moving_average(light, time,",
          "  decay = paste(card$setting, \"min\"), epoch = paste(seconds, \"sec\"))",
          "list(value = NA_real_, related = trace)"
        ),
        episode = c(
          "data$matches <- switch(card$comparison, above = light >= card$setting,",
          "  below = light <= card$setting, between = light >= card$setting & light < card$upper)",
          "trace$intervals <- data |> group_by(Id) |>",
          "  LightLogR::extract_clusters(.data$matches,",
          "    cluster.duration = paste(card$min_length, \"min\"),",
          "    interruption.duration = card$max_break * 60, drop.empty.groups = FALSE) |>",
          "  ungroup()",
          "list(value = nrow(trace$intervals), related = trace)"
        ),
        pulse = c(
          "threshold <- if (card$comparison == \"between\") c(card$setting, card$upper) else card$setting",
          "old <- options(\"dplyr.summarise.inform\")",
          "on.exit(options(old), add = TRUE)",
          "pulse <- LightLogR::pulses_above_threshold(light, time,",
          "  comparison = if (card$comparison == \"below\") \"below\" else \"above\",",
          "  threshold = threshold, min.length = paste(card$min_length, \"min\"),",
          "  max.interrupt = paste(card$max_break, \"min\"), prop.interrupt = card$break_percent / 100,",
          "  epoch = paste(seconds, \"sec\"), return.indices = TRUE)",
          "trace$indices <- if (pulse$n > 0) pulse$pulse_indices else integer()",
          "trace$pulse_times <- time[trace$indices]",
          "pulse$pulse_indices <- NULL",
          "trace$pulse <- pulse",
          "value <- pulse[[card$field]]",
          "if (card$unit == \"min\") value <- as.numeric(value, units = \"minutes\")",
          "list(value = as.numeric(value), related = trace)"
        )
      )
    ))
  }
  if (
    metric %in%
      c("minutes", "spell", "first", "mean", "last") &&
      !any(choices$comparison == "between")
  ) {
    common <- common[!grepl("^direction <-|^threshold <-", common)]
    answer <- sub(
      "direction, threshold",
      "card$comparison, card$setting",
      answer,
      fixed = TRUE
    )
  }
  if (metric == "minutes" && !mixed_pool) {
    answer <- tail(answer, 2L)
    common <- c(
      common[!grepl("^epoch <-|^seconds <-", common)],
      "epoch <- lubridate::dseconds(metric_epoch(data))"
    )
  }
  c(common, answer)
}

combine_inputs <- function(...) {
  d <- bind_rows(...)
  key <- paste(d$Id, sprintf("%.9f", as.numeric(d$Datetime)), sep = "\r")
  sources <- tapply(d$llw_source_dataset_id, key, function(x) length(unique(x)))
  d$llw_overlap_key <- key %in% names(sources)[sources > 1]
  d <- d[
    order(
      d$Id,
      as.numeric(d$Datetime),
      d$llw_source_dataset_id,
      d$llw_source_row
    ),
    ,
    drop = FALSE
  ]
  rownames(d) <- NULL
  d
}

add_slots <- function(d, seconds = NULL, full_days = FALSE) {
  by_file <- recordings_for(d)
  d$.input_position <- seq_len(nrow(d))
  pieces <- lapply(group_rows(by_file), function(rows) {
    part <- recordings_for(d[rows, , drop = FALSE])
    if (length(rows) < 2) return(part)
    time <- part$Datetime
    step <- if (is.null(seconds)) epoch_seconds(time) else seconds
    stopifnot(is.finite(step), step > 0)
    if (!full_days)
      return(LightLogR::gap_handler(
        part,
        epoch = lubridate::dseconds(step),
        behavior = "full_sequence",
        full.days = FALSE
      ))
    first <- min(time)
    zone <- lubridate::tz(time)
    last <- as.POSIXct(
      paste(as.Date(max(time), tz = zone) + 1, "00:00:00"),
      tz = zone
    )
    before <- floor(
      as.numeric(difftime(
        first,
        lubridate::floor_date(first, "day"),
        units = "secs"
      )) /
        step
    )
    size <- before +
      ceiling(as.numeric(difftime(last, first, units = "secs")) / step)
    grid <- group_keys(part)[rep(1L, size), , drop = FALSE]
    grid$Datetime <- first + (seq_len(size) - 1 - before) * step
    arrange(
      full_join(part, grid, by = c(group_vars(part), "Datetime")),
      Datetime
    )
  })
  result <- if (length(pieces)) ungroup(bind_rows(pieces)) else ungroup(d)
  position <- result$.input_position
  result$.input_position <- NULL
  result$is.implicit <- is.na(position)
  if ("is.implicit" %in% names(d))
    result$is.implicit[!is.na(position)] <- d$is.implicit[position[
      !is.na(position)
    ]] else result <- relocate(result, is.implicit, .after = Datetime)
  result
}

annotation_lines <- function(b, a) {
  b$helper("matching_readings", matching_readings)
  pieces <- lapply(annotation_sections(a), function(s) {
    fixed <- !is.null(s$targets)
    operator <- switch(
      s$operator,
      `=` = "==",
      `>` = ">",
      `<` = "<",
      `>=` = ">=",
      `<=` = "<=",
      all = NULL
    )
    c(
      paste0("recordings <- ", plain_frame(s$files)),
      paste0(
        "bounds <- ",
        literal(s$bounds),
        "  # seconds since 1970-01-01 UTC"
      ),
      paste0("label_zone <- ", literal(s$zone)),
      if (fixed) {
        if (sum(lengths(s$targets)) > 24L) {
          n <- length(b$targets) + 1L
          file <- paste0("instants-", n, ".txt")
          writeLines(
            unlist(lapply(
              s$targets,
              function(v) paste(sprintf("%.17g", v), collapse = " ")
            )),
            file.path(b$folder, file)
          )
          b$targets <- c(b$targets, file)
          sprintf(
            "targets <- lapply(readLines(%s), function(line) scan(text = line, quiet = TRUE))",
            literal(file)
          )
        } else
          paste0(
            "targets <- list(",
            paste(vapply(s$targets, literal, ""), collapse = ", "),
            ")"
          )
      } else "targets <- NULL",
      if (fixed)
        "invisible(matching_readings(imported, recordings, bounds, targets))",
      "selected <- matching_readings(prepared, recordings, bounds, targets)",
      if (!is.null(operator))
        c(
          paste0("threshold <- ", literal(s$threshold)),
          paste0("threshold_unit <- ", literal(s$unit)),
          paste0("reading <- prepared[[", literal(s$channel), "]][selected]"),
          paste0(
            "selected <- selected[is.finite(reading) & reading ",
            operator,
            " threshold]"
          )
        ),
      if (s$policy == "fill") "selected <- selected[is.na(labels[selected])]",
      paste0("labels[selected] <- ", literal(s$label))
    )
  })
  c(
    if (a$create) "labels <- rep(NA_character_, nrow(prepared))" else
      paste0("labels <- prepared[[", literal(a$column), "]]"),
    unlist(pieces, use.names = FALSE),
    paste0("prepared[[", literal(a$column), "]] <- labels")
  )
}

coverage_lines <- function(b, a, version, ctx) {
  by_day <- literal(a$basis %in% c("full_day", "observed_span"))
  gaps <- literal(a$basis %in% c("full_day", "full_group"))
  available <- is.null(a$mode)
  threshold <- if (available) literal(a$minimum) else
    literal(a$threshold * preparation_coverage_seconds(a$unit))
  if (!is.null(a$epoch_seconds)) b$helper("manual_coverage", manual_coverage)
  c(
    paste0(
      "keys <- ",
      if (version == 1L) literal(ctx$identity_columns) else
        "group_vars(prepared)"
    ),
    sprintf(
      "work <- ungroup(prepared) |> select(all_of(keys), Datetime, all_of(%s))",
      literal(a$variable)
    ),
    "work$.position <- seq_len(nrow(work))",
    "work <- group_by(work, across(all_of(keys)), .drop = TRUE)",
    if (is.null(a$epoch_seconds))
      c(
        sprintf(
          "kept <- LightLogR::remove_partial_data(work, Variable.colname = !!rlang::sym(%s),",
          literal(a$variable)
        ),
        paste0(
          "  threshold.missing = ",
          if (available) paste0("1 - ", threshold, " / 100") else
            paste0(
              if (a$mode == "available_duration") "-" else "",
              "lubridate::dseconds(",
              threshold,
              ")"
            ),
          ","
        ),
        sprintf(
          "  by.date = %s, handle.gaps = %s, show.result = FALSE)",
          by_day,
          gaps
        )
      ) else
      c(
        sprintf(
          "kept <- manual_coverage(work, %s, by_date = %s, gaps = %s,",
          literal(a$variable),
          by_day,
          gaps
        ),
        sprintf(
          "  seconds = %s, rule = %s, threshold = %s)",
          literal(a$epoch_seconds),
          literal(a$mode %||% "percent"),
          threshold
        )
      ),
    "prepared <- prepared[sort(unique(kept$.position)), , drop = FALSE]"
  )
}

metadata_lines <- function(b, type, a, ctx) {
  m <- ctx$metadata_columns
  if (
    !isTRUE(b$glc) ||
      !"file_group_id" %in% names(m$identities) ||
      (type == "add_photoperiod" && a$method == "manual")
  )
    return(legacy_metadata_lines(b, type, a, ctx))
  if (type == "add_metadata") {
    field <- m$fields[[a$field]]
    recipe <- glc_field(field, a$layer)
    if (!length(recipe)) return(legacy_metadata_lines(b, type, a, ctx))
    return(c(
      glc_identity(b, m$identities),
      recipe,
      sprintf("prepared[[%s]] <- metadata_values[position]", literal(a$output))
    ))
  }
  fields <- Filter(
    function(f)
      f$resource == "dataset_inventory" &&
        f$field %in% c("latitude", "longitude"),
    m$fields
  )
  names(fields) <- vapply(fields, function(f) f$field, "")
  if (
    length(fields) != 2L || !setequal(names(fields), c("latitude", "longitude"))
  )
    return(legacy_metadata_lines(b, type, a, ctx))
  site <- preparation_coordinate_values(m$identities, m, a)
  code <- c(
    glc_identity(b, m$identities),
    "datasets <- glcdp::glc_datasets(package, dataset_id = dataset_id)",
    "site <- match(source_keys$Id, datasets$dataset_id)"
  )
  for (key in c("latitude", "longitude")) {
    src <- as.numeric(fields[[key]]$source_value)
    applied <- site[[key]]
    changes <- which(is.na(src) != is.na(applied) | src != applied)
    code <- c(code, sprintf("%s <- as.numeric(datasets$%s[site])", key, key))
    if (length(changes))
      code <- c(
        code,
        "# Use the applied coordinates for these identities.",
        sprintf(
          "%s[%s] <- %s",
          key,
          literal(changes),
          literal(applied[changes])
        )
      )
  }
  b$helper("photoperiod_by_location", photoperiod_by_location)
  c(
    code,
    "prepared <- photoperiod_by_location(prepared, latitude[position], longitude[position],",
    sprintf(
      "  depression = %s, columns = %s)",
      literal(a$solar_depression),
      literal(preparation_photoperiod_names(a))
    )
  )
}

variation_lines <- function(b, a, epoch) {
  b$helper("window_coverage", preparation_window_coverage)
  b$helper(
    "rolling_variation",
    plain_method(
      preparation_rolling_variability,
      c(preparation_window_coverage = "window_coverage")
    )
  )
  numeric_fields <- function(data)
    names(data)[vapply(data, is.numeric, logical(1))]
  b$helper("numeric_fields", numeric_fields)
  b$helper(
    "mask_variation",
    plain_method(
      preparation_mask_variability,
      c(
        preparation_rolling_variability = "rolling_variation",
        preparation_measurement_columns = "numeric_fields"
      )
    )
  )
  args <- vapply(
    names(a),
    function(k) sprintf("  %s = %s", k, literal(a[[k]])),
    ""
  )
  c(
    "by_file <- recordings_for(imported)",
    "reference <- list(columns = group_vars(by_file), keys = group_keys(by_file))",
    if (is.null(epoch))
      c(
        "reference$keys$.llw_variability_epoch <- vapply(group_rows(by_file),",
        "  function(rows) epoch_seconds(imported$Datetime[rows]), numeric(1))"
      ) else
      paste0("reference$keys$.llw_variability_epoch <- ", literal(epoch)),
    paste0("rule <- list(\n", paste(args, collapse = ",\n"), ")"),
    "variation <- mask_variation(prepared, rule, reference)",
    "prepared <- variation$data"
  )
}
