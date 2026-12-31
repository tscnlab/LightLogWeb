project_read <- function(file, progress = function(...) NULL) {
  z <- project_unpack(file, progress)
  result <- project_record(z$raw, z$state, progress)
  result$subset <- z$subset
  result$schema <- z$schema
  result
}

# A match can store more fields than appear in the prepared recording.
# Keep the fields a user is about to share visible before saving or opening.
project_matches <- function(record, saving = FALSE) {
  steps <- Filter(function(step) identical(step$type, "match_table"), record$recipe$steps)
  if (!length(steps)) return(NULL)
  tags$details(
    class = "my-2 text-break",
    tags$summary(
      paste(length(steps), if (length(steps) == 1L) "matching step" else "matching steps",
            "\u00b7 stored fields and rules")
    ),
    if (saving)
      tags$p("The project keeps the source fields below, including unused fields and disabled matches. Share it only with people allowed to see them."),
    tags$ol(lapply(steps, function(step) {
      a <- step$parameters$arguments
      s <- a$source
      tags$li(
        tags$strong(if (!isTRUE(step$enabled)) "Disabled \u00b7 ", s$name,
                    " \u2192 ", paste(a$targets, collapse = ", ")),
        tags$div("Fields kept in the project include ", paste(names(s$data), collapse = ", ")),
        tags$details(tags$summary("Source and matching rules"), tags$div(match_description(a)))
      )
    }))
  )
}

project_result <- function(ns, result, stamp, proposed) {
  if (is.null(result)) return(NULL)
  if (result$type == "problem")
    return(tags$p(
      class = "m13-warn",
      role = "alert",
      result$text,
      " Your session is unchanged."
    ))
  if (result$type == "cancel")
    return(tags$p(class = "m13-muted", "Cancelled. Your session is unchanged."))
  if (result$type == "save") {
    if (!identical(result$key, stamp()))
      return(tags$p(
        class = "m13-warn",
        "Settings or file choices changed. Prepare the project again to download the current version."
      ))
    return(tags$div(
      class = "m13-box m13-line",
      tags$strong(
        "Checked \u00b7 ",
        if (isTRUE(result$key[[4L]])) "GLC subset included \u00b7 ",
        result$size,
        " \u00b7 ",
        result$time
      ),
      downloadButton(ns("download"), "Download .llwproj", class = "btn-primary")
    ))
  }
  z <- result$checked
  tags$div(
    class = "m13-box",
    tags$strong(
      "Ready to open \u00b7 ",
      z$record$display_name,
      " \u00b7 ",
      session_number(z$rows),
      " prepared rows"
    ),
    tagList(
      tags$div(vision_scope(z$record, z$zone)),
      if (isTRUE(z$subset))
        tags$div(
          "Original GLC subset checked. Opening a copy uses the saved readings."
        ) else if (isFALSE(z$subset))
        tags$div(
          "GLC source reference and metadata only. Opening a copy uses the saved readings."
        )
    ),
    project_matches(z$record),
    tags$div(project_description(z$analysis)),
    project_resume(z$analysis),
    tags$div(
      class = "m13-line m13-confirm",
      bslib::input_task_button(
        ns("accept"),
        "Open as copy",
        icon = icon("folder-open"),
        label_busy = "Opening copy\u2026",
        auto_reset = FALSE
      ),
      actionButton(ns("dismiss"), "Discard preview"),
      tags$span("Dashboard \u00b7 ", proposed())
    )
  )
}

project_analysis <- function(
  metrics = NULL,
  view = NULL,
  board = NULL,
  pins = list()
) {
  list(metrics = metrics, view = view, board = board, pins = pins)
}

project_view_key <- function(x) {
  key <- vision_key(x)
  key$minimum <- NULL
  key$plot <- x$analysis_settings$plot_grouping
  key
}

project_record <- function(raw, state, progress = function(...) NULL) {
  expected <- c(
    "id",
    "name",
    "revision",
    "raw_checksum",
    "source",
    "metadata",
    "sources",
    "overlay",
    "settings",
    "recipe",
    "provenance",
    "materialized",
    "prepared_hash",
    "analysis"
  )
  project_require(
    is.list(state) &&
      identical(names(state), expected) &&
      is.data.frame(raw) &&
      nrow(raw) > 0L &&
      nrow(raw) <= 4000000L &&
      ncol(raw) <= 512L &&
      all(c("Id", "Datetime") %in% names(raw)) &&
      inherits(raw$Datetime, "POSIXct") &&
      all(vapply(raw, is.atomic, logical(1))) &&
      all(nzchar(names(raw))) &&
      is.integer(state$revision) &&
      length(state$revision) == 1L &&
      state$revision >= 0L &&
      state$revision < .Machine$integer.max &&
      (isTRUE(state$materialized) ||
        isFALSE(state$materialized)),
    bad_data
  )
  check_portable(state)
  dashboard_assert_canonical_data(raw, "raw")
  if (inherits(raw, "grouped_df")) {
    keys <- dplyr::group_vars(raw)
    regrouped <- dplyr::group_by(
      dplyr::ungroup(raw),
      dplyr::across(dplyr::all_of(keys)),
      .drop = TRUE
    )
    project_require(
      identical(dplyr::group_data(raw), dplyr::group_data(regrouped)),
      bad_data
    )
  }
  progress("Validating sources and settings")
  bundle <- new_metadata_bundle(state$sources, state$overlay)
  recipe <- validate_recipe(state$recipe)
  project_require(
    identical(recipe$version, 1L) && length(recipe$steps) <= 30L,
    "Unsupported preparation recipe or too many steps."
  )
  settings <- state$settings
  project_require(
    is.list(settings) &&
      !anyDuplicated(names(settings)) &&
      (is.null(settings$analysis_timezone) ||
        dashboard_valid_timezone(settings$analysis_timezone)) &&
      identical(names(recipe), names(state$recipe)) &&
      identical(recipe, state$recipe),
    bad_data
  )
  if (!is.null(settings$initial_grouping))
    validate_grouping_spec(settings$initial_grouping)
  if (!is.null(settings$plot_grouping))
    validate_plot_grouping(settings$plot_grouping)
  x <- new_dataset_record(
    raw,
    state$name,
    validate_source_manifest(state$source),
    state$metadata,
    settings,
    recipe,
    state$provenance,
    id = state$id,
    metadata_bundle = bundle
  )
  x$revision <- state$revision
  project_require(
    identical(x$raw_checksum, state$raw_checksum),
    "The original readings have changed. Choose an intact project."
  )
  summary_coverage_minimum(x)
  progress("Rebuilding applied preparation")
  if (length(recipe$steps) || state$materialized) {
    budget <- resolve_runtime_profile("local")$cache_max_bytes
    preparation_check_budget(x, budget, raw)
    evaluated <- evaluate_preparation(
      raw,
      recipe,
      preparation_context(x, raw),
      details = TRUE,
      budget = budget
    )
    prepared <- evaluated$data
    x$prepared_payload <- serialize_dataset_data(prepared)
    if (!is.null(settings$preparation_schema))
      project_require(
        identical(
          settings$preparation_schema$recipe,
          recipe_fingerprint(recipe)
        ) &&
          identical(settings$preparation_schema$columns, evaluated$columns),
        bad_data
      )
  } else prepared <- raw
  project_require(
    identical(
      state$prepared_hash,
      project_hash(serialize(prepared, NULL, version = 2))
    ),
    "The applied steps did not reproduce the saved data. Check the preparation and software versions."
  )
  dashboard_assert_canonical_data(prepared, "prepared")
  x <- validate_dataset_record(x)
  project_require(
    is.character(settings$primary_variable) &&
      length(settings$primary_variable) == 1L &&
      settings$primary_variable %in% names(raw),
    "The primary measurement is missing from this project."
  )
  progress("Checking the restored analysis")
  analysis <- validate_project_analysis(x, state$analysis)
  list(record = x, analysis = analysis, rows = nrow(prepared),
       zone = lubridate::tz(prepared$Datetime))
}

project_candidate <- function(z) {
  x <- duplicate_dataset_record(z$record, z$record$display_name)
  x$revision <- z$record$revision
  x$provenance$project <- list(
    source_id = z$record$id,
    revision = z$record$revision,
    format = z$schema
  )
  x <- validate_dataset_record(x)
  a <- z$analysis
  if (!is.null(a$view)) {
    b <- visualization_basis(x)
    a$view$dataset <- x$id
    a$view$display_reference <- b$display_reference
    a$view$recipe <- b$binding$recipe
  }
  list(
    record = x,
    analysis = a,
    rows = z$rows,
    zone = z$zone,
    subset = z$subset,
    exclusion_binding = if (length(a$metrics$excluded))
      grouping_source(x)$binding
  )
}

project_cards <- function(run, focus = character(), shared = NULL) {
  cards <- run$specs
  list(
    cards = cards,
    focus = intersect(focus, cards$instance),
    shared = shared,
    excluded = run$excluded_files,
    intervals = run$intervals,
    timezone = run$zone,
    minimum = run$minimum,
    grouping = run$main
  )
}

project_state <- function(x, analysis) {
  x <- validate_dataset_record(x)
  sources <- x$metadata_bundle$sources
  overlay <- x$metadata_bundle$overlay
  provenance <- x$provenance
  origin <- x$source_manifest
  provenance$glc_full_import <- NULL
  local_registry <- function(s)
    is.character(s) && length(s) == 1L && startsWith(s, "/")
  if (local_registry(origin$details$registry_url))
    origin$details$registry_url <- "offline-registry"
  for (i in seq_along(sources)) {
    s <- sources[[i]]
    if (local_registry(s$provenance$registry_url)) {
      s$provenance$registry_url <- "offline-registry"
      s$fingerprint <- NULL
      s$fingerprint <- metadata_fingerprint(s)
      sources[[i]] <- s
    }
  }
  overlay$source_fingerprint <- metadata_fingerprint(lapply(
    sources,
    "[[",
    "fingerprint"
  ))
  same <- identical(x$raw_payload, x$prepared_payload)
  list(
    id = x$id,
    name = x$display_name,
    revision = x$revision,
    raw_checksum = x$raw_checksum,
    source = origin,
    metadata = x$factual_metadata,
    sources = sources,
    overlay = overlay,
    settings = x$analysis_settings,
    recipe = x$recipe,
    provenance = provenance,
    materialized = !same,
    prepared_hash = project_hash(serialize(
      unserialize(x$prepared_payload),
      NULL,
      version = 2
    )),
    analysis = analysis
  )
}

validate_project_analysis <- function(record, a) {
  project_require(identical(names(a), names(project_analysis())), bad_data)
  if (!is.null(a$metrics)) {
    old <- a$metrics$cards
    if (is.data.frame(old) && nrow(old) && !any(c("sleep_onset","reference_day") %in% names(old)) &&
        identical(unique(old$registry), "m12.5.3") && !any(old$metric %in% response_metrics)) {
      old$registry <- card_registry_version
      a$metrics$cards <- dplyr::mutate(old, sleep_onset = "", reference_day = "", .before = "input_unit")
    }
    check_project_cards(record, a$metrics)
  }
  if (!is.null(a$view)) check_project_view(record, a$view)
  if (length(a$board) || length(a$pins)) {
    vars <- dashboard_numeric_focus_variables(dataset_prepared_data(record))
    project_require(
      is.list(a$pins) &&
        all(names(a$pins) %in% c("Metrics", "Visualize", "Summary")),
      bad_data
    )
    if (!is.null(a$board))
      project_require(
        length(a$board$key) == 1L &&
          a$board$key %in% vars &&
          (isTRUE(a$board$share) ||
            isFALSE(a$board$share)),
        bad_data
      )
    for (p in a$pins)
      if (!is.null(p)) {
        project_require(
          length(p$key) == 1L &&
            p$key %in% vars &&
            (isTRUE(p$pinned) || isFALSE(p$pinned)),
          bad_data
        )
      }
  }
  a
}

check_project_cards <- function(x, saved) {
  problem <- "The saved metric settings do not match these readings. Choose a compatible project."
  check <- function(ok) project_require(ok, problem)
  check(identical(
    names(saved),
    c(
      "cards",
      "focus",
      "shared",
      "excluded",
      "intervals",
      "timezone",
      "minimum",
      "grouping"
    )
  ))
  b <- metrics_basis(x)
  if (length(saved$excluded)) b <- metrics_exclude_irregular(b)
  check(
    identical(saved$excluded, b$excluded_files) &&
      identical(saved$intervals, b$intervals) &&
      identical(saved$timezone, b$zone) &&
      identical(saved$minimum, b$minimum) &&
      identical(saved$grouping, b$main)
  )
  cards <- saved$cards
  if (is.null(cards)) {
    check(!length(saved$focus) && length(b$excluded_files) > 0L)
    return(invisible(NULL))
  }
  check(
    is.data.frame(cards) &&
      nrow(cards) > 0 &&
      nrow(cards) <= 100L &&
      all(vapply(cards, is.atomic, logical(1))) &&
      is.character(cards$instance) &&
      !anyDuplicated(cards$instance) &&
      all(grepl("^M[1-9][0-9]{0,5}$", cards$instance)) &&
      is.character(saved$focus) &&
      !anyDuplicated(saved$focus) &&
      length(saved$focus) <= 3 &&
      all(saved$focus %in% cards$instance) &&
      all(cards$metric %in% c(names(card_types), "mean", "last")) &&
      all(cards$group_source %in% c("shared", group_options)) &&
      all(cards$source %in% c("shared", "pair", names(b$variables)))
  )
  check(is.character(cards$sleep_onset) && is.character(cards$reference_day) &&
    !anyNA(cards$sleep_onset) && !anyNA(cards$reference_day) &&
    all(nchar(cards$sleep_onset) <= 32L) &&
    all(grepl("^$|^[0-9]{4}-[0-9]{2}-[0-9]{2}$", cards$reference_day)) &&
    all(cards$group_source[cards$metric %in% response_metrics] == "default"))
  shared <- project_shared(saved, b$primary)
  check(
    length(shared$variable) == 1L &&
      shared$variable %in% names(b$variables) &&
      length(shared$group) == 1L &&
      shared$group %in% group_options
  )
  rebuilt <- lapply(seq_len(nrow(cards)), function(i) {
    s <- cards[i, , drop = FALSE]
    v <- project_control_values(s)
    card_spec(
      s$instance,
      s$metric,
      v$label,
      s$setting,
      s$source,
      s$group_source,
      shared$variable,
      shared$group,
      s$numerator,
      s$denominator,
      s$comparison,
      s$upper,
      s$field,
      s$period_type,
      s$light_scale,
      s$wrap,
      s$min_length,
      s$max_break,
      s$break_percent,
      s$across_days,
      s$sleep_onset,
      s$reference_day
    )
  })
  canonical <- name_cards(
    metric_spec_units(b, dplyr::bind_rows(rebuilt)),
    has_date = day_grouped(b$main),
    numbers = unname(card_numbers(cards$instance))
  )
  check(identical(cards, canonical) && is.null(card_problem(b, canonical)))
  invisible(NULL)
}

check_project_view <- function(x, v) {
  check <- function(ok)
    project_require(
      ok,
      "This saved chart cannot be replayed on the project data."
    )
  check(
    is.list(v) &&
      !anyDuplicated(names(v)) &&
      length(v) <= 60 &&
      identical(v$version, 2L) &&
      identical(v$dataset, x$id) &&
      identical(v$revision, x$revision) &&
      identical(v$prepared, sha256_raw(x$prepared_payload)) &&
      identical(v$recipe, recipe_fingerprint(x$recipe))
  )
  b <- visualization_basis(x)
  check(
    identical(v$timezone, b$zone) &&
      identical(v$grouping_mode, b$rule) &&
      identical(v$display_reference, b$display_reference) &&
      all(unlist(v$display_groups) %in% b$group_names) &&
      v$file %in% b$files &&
      v$variable %in% names(b$data) &&
      v$view %in% c("day", "map", "typical", "overview", "coverage", "patterns") &&
      (is.null(v$whole_day) || isFALSE(v$whole_day) ||
        (v$view %in% c("day", "typical") && isTRUE(v$whole_day))) &&
      !is.na(as.Date(v$date, format = "%Y-%m-%d")) &&
      is.numeric(v$bin_seconds) &&
      v$bin_seconds > 0 &&
      v$bin_seconds <= 86400 &&
      is.numeric(v$start_seconds) &&
      v$start_seconds >= 0 &&
      v$start_seconds < 86400
  )
  allowed <- list(
    scale_choice = c("auto", "linear", "symlog"),
    scale = c("linear", "symlog"),
    extent = c("auto", "dataset"),
    palette = c("D", "E", "A"),
    layout = c("auto", "one", "two"),
    size = c("standard", "tall"),
    resolution_choice = c("auto", "full", "means"),
    date_window = c("first", "last", "all"),
    question = c("peak", "spread"),
    geometry = visualization_styles,
    comparison = visualization_comparisons,
    pattern = visualization_families,
    distribution_window = c("cell", "day", "custom"),
    temporal_style_choice = c("auto", "area", "line", "points")
  )
  for (field in names(allowed))
    check(
      is.character(v[[field]]) &&
        length(v[[field]]) == 1L &&
        v[[field]] %in%
          allowed[[field]]
    )
  check(
    length(v$bin_seconds) == 1L &&
      v$bin_seconds %in% visualization_widths &&
      length(v$start_seconds) == 1L &&
      v$start_seconds %% v$bin_seconds == 0 &&
      length(v$custom_from) == 1L &&
      is.numeric(v$custom_from) &&
      v$custom_from >= 0 &&
      length(v$custom_until) == 1L &&
      is.numeric(v$custom_until) &&
      v$custom_until <= 86400 &&
      v$custom_from < v$custom_until &&
      is.logical(v$bands) &&
      length(v$bands) == 1L &&
      !is.na(v$bands) &&
      is.logical(v$raw_labels) &&
      length(v$raw_labels) == 1L &&
      !is.na(v$raw_labels) &&
      length(v$variable) == 1L &&
      v$variable %in% b$variables &&
      length(v$file) == 1L &&
      is.character(v$date) &&
      length(v$date) == 1L &&
      identical(as.character(as.Date(v$date)), v$date) &&
      length(v$display_groups) > 0L &&
      identical(v$keys, as.list(b$keys)) &&
      is.list(v$overlays) &&
      !anyDuplicated(names(v$overlays)) &&
      all(
        names(v$overlays) %in%
          c("solar", "state")
      )
  )
  days <- as.Date(
    b$data$Datetime[b$rows[[match(v$file, b$files)]]],
    tz = b$zone
  )
  check(
    length(days) > 0L &&
      as.Date(v$date) >= min(days) &&
      as.Date(v$date) <= max(days)
  )
  check(identical(
    v$unit,
    metadata_display_unit(dashboard_variable_metadata(x, v$variable)$unit)
  ))
  if (identical(v$view, "overview")) {
    member <- b$rows[[match(v$file, b$files)]]
    check(
      (identical(v$overview_axis, "calendar") || identical(v$overview_axis, "elapsed")) &&
        any(b$groups[member] %in% match(unlist(v$display_groups), b$group_names))
    )
  }
  if (identical(v$view, "typical")) {
    opt <- v$typical
    fields <- c("by", "person", "group", "weight", "coverage", "half", "wide", "inspect")
    legacy <- is.null(opt$level)
    if (!legacy) fields <- c(fields, "level", "line", "bands", "inner", "outer")
    check(is.list(opt) && identical(sort(names(opt)), sort(fields)))
    for (key in c("half", "wide")) check(isTRUE(opt[[key]]) || isFALSE(opt[[key]]))
    for (key in setdiff(fields, c("half", "wide", "inner", "outer")))
      check(is.character(opt[[key]]) && length(opt[[key]]) == 1L && !is.na(opt[[key]]))
    check(opt$by %in% c("participant", "group", "everyone") &&
      opt$weight %in% c("person", "days") && opt$coverage %in% c("full", "available") &&
      opt$person %in% b$people)
    if (!legacy) {
      check(opt$line %in% c("min", "mean", "median", "max") && opt$bands %in% c("percent", "sd"))
      for (key in c("inner", "outer")) check(is.numeric(opt[[key]]) && length(opt[[key]]) == 1L)
      check(is.null(typical_band_issue(opt)))
      if (opt$by == "group") check(opt$level %in% typical_levels(b) && nzchar(opt$group))
      else check(!nzchar(opt$level) && !nzchar(opt$group))
    } else {
      check(opt$by != "everyone" && opt$group %in% unlist(v$display_groups))
      opt$level <- "display"
    }
    selected <- b$groups %in% match(unlist(v$display_groups), b$group_names)
    if (nzchar(opt$level)) selected <- selected & typical_values(b, opt$level) %in% opt$group
    files <- which(b$people == opt$person)
    check(any(selected[unlist(b$rows[files])]))
    if (nzchar(opt$inspect)) {
      check(grepl("^[0-9]+/[0-9]{4}-[0-9]{2}-[0-9]{2}$", opt$inspect))
      parts <- strsplit(opt$inspect, "/", fixed = TRUE)[[1]]
      file <- match(parts[1], as.character(seq_along(b$files)))
      check(!is.na(file) && (opt$by != "participant" || file %in% files))
      rows <- b$rows[[file]]
      rows <- rows[selected[rows]]
      check(parts[2] %in% as.character(as.Date(b$data$Datetime[rows], tz = b$zone)))
    }
  }
  if (!is.null(v$state_value)) {
    key <- v$overlays$state
    check(is.character(key) && length(key) == 1L &&
      key %in% visualization_overlay_choices(b$data, b$attached_states)$state &&
      is.character(v$state_value) && length(v$state_value) == 1L && !is.na(v$state_value) &&
      v$state_value %in% as.character(b$data[[key]]))
  }
  check(
    all(grepl("^[A-Za-z][A-Za-z0-9_]*$", names(v$overlays))) &&
      all(unlist(v$overlays) %in% names(b$data))
  )
  invisible(NULL)
}

project_attributes <- function(x, a) {
  k <- a[["class"]]
  ok <- function(test) project_require(test, bad_data)
  ok(
    is.null(k) ||
      (is.character(k) && !is.object(k) && length(k) <= 5 && !anyNA(k))
  )
  key <- paste(k, collapse = "/")
  ok(!any(grepl("/", k, fixed = TRUE)))
  allowed <- c("names", "class")
  nm <- a[["names"]]
  if (!is.null(nm))
    ok(is.character(nm) && length(nm) == length(x) && !is.object(nm))
  if (
    (is.null(k) && !is.null(a[["row.names"]])) ||
      key %in%
        c(
          "data.frame",
          "tbl_df/tbl/data.frame",
          "grouped_df/tbl_df/tbl/data.frame",
          "llw_variable_eligibility/data.frame"
        )
  ) {
    rn <- a[["row.names"]]
    ok(
      is.list(x) &&
        !is.null(nm) &&
        !anyNA(nm) &&
        !anyDuplicated(nm) &&
        (is.integer(rn) || is.character(rn)) &&
        !is.object(rn) &&
        length(x) <= 1024
    )
    compact <- is.integer(rn) && length(rn) == 2L && is.na(rn[1L])
    rows <- if (compact) abs(as.double(rn[2L])) else length(rn)
    ok(
      is.finite(rows) &&
        rows <= 4e+06 &&
        (compact || (!anyNA(rn) && !anyDuplicated(rn)))
    )
    ok(all(vapply(x, NROW, 1L) == rows))
    allowed <- c(allowed, "row.names", ".drop", "groups")
    if (!is.null(a[[".drop"]]))
      ok(isTRUE(a[[".drop"]]) || isFALSE(a[[".drop"]]))
    g <- a[["groups"]]
    if (key == "grouped_df/tbl_df/tbl/data.frame") {
      ok(
        is.data.frame(g) &&
          !inherits(g, "grouped_df") &&
          identical(tail(names(g), 1L), ".rows") &&
          all(head(names(g), -1L) %in% nm) &&
          is.list(g$.rows) &&
          all(vapply(g$.rows, is.integer, logical(1)))
      )
      ids <- unlist(g$.rows, use.names = FALSE)
      ok(
        length(ids) == rows &&
          !anyNA(ids) &&
          all(ids >= 1L & ids <= rows) &&
          !anyDuplicated(ids)
      )
    } else ok(is.null(g))
  } else if (key %in% c("factor", "ordered/factor")) {
    levels <- a[["levels"]]
    ok(
      is.integer(x) &&
        is.character(levels) &&
        !is.object(levels) &&
        !anyDuplicated(levels) &&
        all(
          is.na(x) |
            (x > 0L & x <= length(levels))
        )
    )
    allowed <- c(allowed, "levels")
  } else if (key == "POSIXct/POSIXt") {
    zone <- a[["tzone"]]
    ok(
      is.numeric(x) &&
        (is.null(zone) ||
          (is.character(zone) &&
            length(zone) == 1L &&
            zone %in% c("", "UTC", "GMT", OlsonNames())))
    )
    allowed <- c(allowed, "tzone")
  } else if (key == "Date") {
    ok(is.numeric(x))
  } else if (key == "difftime") {
    ok(
      is.numeric(x) &&
        length(a[["units"]]) == 1L &&
        a[["units"]] %in% c("secs", "mins", "hours", "days", "weeks")
    )
    allowed <- c(allowed, "units")
  } else if (key == "vctrs_list_of/vctrs_vctr/list") {
    ok(
      is.list(x) &&
        identical(a[["ptype"]], integer()) &&
        all(vapply(x, is.integer, logical(1)))
    )
    allowed <- c(allowed, "ptype")
  } else if (!is.null(k)) {
    ok(
      is.list(x) &&
        length(k) == 2L &&
        k[2L] == "list" &&
        k[1L] %in% project_list_classes
    )
  }
  ok(all(names(a) %in% allowed))
  for (field in names(a)) attr(x, field) <- a[[field]]
  x
}
