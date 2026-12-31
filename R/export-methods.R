# Emit standalone R helpers for only the calculations in the requested analysis.
project_replace <- function(f, from, to) {
  change <- function(x) {
    if (identical(x, from)) return(to)
    if (!is.call(x)) return(x)
    as.call(lapply(as.list(x), change))
  }
  revised <- change(body(f))
  stopifnot(!identical(revised, body(f)))
  body(f) <- revised
  f
}

support_methods <- function() {
  methods <- parent_support_methods()
  names <- c(
    "metric_interval_label",
    "metric_time_tolerance",
    "metric_regular",
    "whole_intervals",
    "metric_epoch",
    "metric_clock_format",
    "metric_grid",
    "metric_spec_units",
    "metric_partition",
    "metric_period_key",
    "metric_coverage",
    "name_cards",
    "automatic_name",
    "day_grouped",
    "continues_across_days",
    "paired_minutes",
    "response_measurement", "response_inputs", "response_setting",
    "response_rows", "response_day_issue", "response_series",
    "minute_mder",
    "format_minutes",
    "input_problem",
    "trace_problem",
    "cycle_problem",
    "card_type",
    "card_cell",
    "capture_metric",
    "grouping_hash",
    "field_name",
    "number_label",
    "result_label",
    "metric_setting"
  )
  more <- mget(names, envir = environment(metric_coverage), inherits = FALSE)
  more$card_cell <- substitute_body(
    more$card_cell,
    quote(scalar_value(valid, spec)),
    quote(calculate(valid, spec))
  )
  formals(more$card_cell)$calculate <- quote(expr = )
  local <- c(
    "recording_intervals",
    "metric_readings",
    "card_result",
    "name_results",
    "metric_frame",
    "metric_group_label",
    "card_table",
    "card_details",
    "card_examples"
  )
  c(
    methods,
    more,
    mget(local, envir = environment(support_methods), inherits = FALSE)
  )
}

parent_support_methods <- function() {
  approved <- c(
    "local_calendar_dates",
    "preparation_identity_columns",
    "preparation_group_palette",
    paste0(
      "grouping_",
      c(
        "attach_other",
        "participant",
        "temporal_frame",
        "other_frame",
        "category_components",
        "category_labels",
        "identity_text",
        "numeric_text",
        "other_variable",
        "quoted",
        "source_identity",
        "local_boundary",
        "solar_frame",
        "recording_identity",
        "partition",
        "group_by",
        "partition_input",
        "keys",
        "other_keys",
        "temporal_keys"
      )
    ),
    paste0(
      "summary_",
      c(
        "plot",
        "bins",
        "histogram_days",
        "category_label",
        "scope_label",
        "edge_labels",
        "group_colours",
        "points",
        "stack_bins",
        "view",
        "bin_edges",
        "mean",
        "rollup",
        "public_values",
        "hierarchy",
        "hierarchy_data",
        "observed_sum",
        "node_stats",
        "browse_view",
        "day_parts",
        "plot_view",
        "page_rows",
        "number"
      )
    ),
    "dashboard_day_boundaries",
    paste0(
      "visualization_",
      c(
        "clock",
        "day_key",
        "colour",
        "theme",
        "limits",
        "light_breaks",
        "transform",
        "map_columns",
        "bands",
        "map_plot",
        "key_ticks",
        "profile_means",
        "trace_line",
        "coverage_plot",
        "files",
        "slot_limit",
        "slots",
        "local_clock",
        "observations",
        "between",
        "reference",
        "bins",
        "status",
        "coverage",
        "stats",
        "group_window",
        "pattern_window",
        "temporal_window",
        "pattern_panels",
        "pattern_runs",
        "pattern_overlay",
        "night_spans",
        "plot_overlays",
        "overlay_layers",
        "distributions",
        "gaps",
        "pattern_axis",
        "pattern_y",
        "pair_labels",
        "temporal_plot",
        "distribution_plot",
        "gap_plot"
      )
    )
  )
  pkg <- environment(summary_view)
  methods <- mget(approved, envir = pkg, inherits = FALSE)
  methods$abort_llw <- function(message, ...) stop(message, call. = FALSE)
  methods$session_number <- function(n) format(n, big.mark = ",")
  methods$grouping_key_frame <- substitute_body(
    grouping_key_frame,
    quote(timezone <- new_grouping_spec(character(), timezone)$timezone),
    quote(stopifnot(timezone == "prepared" || timezone %in% OlsonNames()))
  )
  methods$visualization_profile_runs <- visualization_profile_runs
  methods$visualization_profile_plot <- visualization_profile_plot
  methods$summary_one_day <- substitute_body(
    summary_one_day,
    quote(LightLogR::remove_partial_data(
      dates,
      !!rlang::sym("reading"),
      threshold.missing = missing,
      handle.gaps = TRUE,
      show.result = TRUE
    )),
    quote(day_coverage(dates, missing))
  )
  public <- methods$summary_public_values
  body(public) <- as.call(list(quote(withr::with_preserve_seed), body(public)))
  methods$summary_public_values <- public
  methods$summary_regular_values <- regular_method()
  methods$channel_mask <- substitute_body(
    channel_mask,
    quote(
      preparation_variable_lineage(record$recipe)[[variable]]$source %||%
        variable
    ),
    quote(variable)
  )
  methods$lightlogweb_tokens <- function(mode)
    if (mode == "dark") ink_dark else ink_light
  methods$visualization_slots <- substitute_body(
    methods$visualization_slots,
    quote(lightlogr_dominant_epoch_seconds(data$Datetime[rows])),
    quote(as.numeric(LightLogR::dominant_epoch(data.frame(
      Datetime = unique(data$Datetime[rows])
    ))$dominant.epoch[1]))
  )
  methods$summary_day_parts <- substitute_body(
    methods$summary_day_parts,
    quote(lightlogr_dominant_epoch_seconds(d$Datetime)),
    quote(as.numeric(LightLogR::dominant_epoch(data.frame(
      Datetime = unique(d$Datetime)
    ))$dominant.epoch[1]))
  )
  local_methods <- c(
    "summary_marks",
    "daily_rows",
    "summary_display",
    "result_labels",
    "summary_trace",
    "plot_basis",
    "view_cells",
    "map_details",
    "profile_readings",
    "interval_readout",
    "profile_data",
    "pattern_data",
    "inspect_interval",
    "render_view",
    "draw_summary",
    "view_table",
    "overview_page",
    "overview_page_label",
    "overview_legend_text",
    "overview_data",
    "overview_readout",
    "overview_ticks",
    "overview_inks",
    "overview_plot",
    "typical_dates",
    "typical_values",
    "typical_window",
    "typical_level_name",
    "typical_intervals",
    "typical_widths",
    "typical_inks",
    "typical_line",
    "typical_band_labels",
    "typical_daily",
    "typical_profile",
    "typical_unit",
    "typical_weight",
    "typical_label",
    "typical_rule",
    "typical_spread",
    "typical_text",
    "typical_row",
    "typical_readout",
    "typical_plot",
    "display_groups",
    "readings_scope"
  )
  c(
    methods,
    mget(local_methods, envir = environment(support_methods), inherits = FALSE)
  )
}

substitute_body <- function(f, from, to) {
  change <- function(x) {
    if (identical(x, from)) return(to)
    if (!is.call(x)) return(x)
    as.call(lapply(as.list(x), change))
  }
  revised <- change(body(f))
  stopifnot(!identical(revised, body(f)))
  body(f) <- revised
  f
}

participant_identity <- function(f) {
  stopifnot(identical(body(f)[[2]][[2]], quote(columns)))
  body(f)[[2]] <- quote(columns <- "Id")
  f
}

shared_bins <- function(f) {
  body_parts <- as.list(body(f))
  pos <- length(body_parts) - 1L
  stopifnot(identical(
    body_parts[[pos]][[2]],
    quote("is.implicit" %in% names(d))
  ))
  body_parts[[pos]] <- quote({
    bins <- LightLogR::cut_Datetime(
      grouped,
      unit = unit,
      type = align,
      group_by = TRUE
    )
    rows <- group_rows(bins)
    result <- bin_origin(result, d, rows)
    if ("is.implicit" %in% names(d))
      result$is.implicit <- vapply(
        rows,
        function(i)
          all(
            d$is.implicit[i] %in%
              TRUE
          ),
        TRUE
      )
  })
  body(f) <- as.call(body_parts)
  f
}

write_support <- function(b) {
  methods <- series_methods(b)
  if (!isTRUE(b$hierarchy)) {
    body(methods$daily_rows) <- body(substitute_body(
      methods$daily_rows,
      body(methods$daily_rows)[[4L]],
      quote(tree <- NULL)
    ))
  }
  if (length(b$visual)) {
    methods$render_view <- choose_plot(methods$render_view, b$visual)
  }
  dependencies <- function(used) {
    repeat {
      globals <- unique(unlist(lapply(
        methods[used],
        function(f)
          c(
            all.names(body(f)),
            all.names(as.call(c(list(quote(list)), as.list(formals(f)))))
          )
      )))
      more <- setdiff(intersect(globals, names(methods)), used)
      if (!length(more)) break
      used <- c(used, more)
    }
    used
  }
  used <- dependencies(b$needs)
  code <- vapply(used, function(k) method_text(k, methods[[k]]), "")
  extra <- b$card_constants %||% list()
  if ("summary_view" %in% used || "summary_one_day" %in% used) {
    extra$summary_focus_labels <- summary_focus_labels
    extra$channel_absence <- channel_absence
    extra$ink_dark <- lightlogweb_tokens("dark")[c("grid", "text_muted")]
    extra$ink_light <- lightlogweb_tokens("light")[c("grid", "text_muted")]
  }
  if ("interval_readout" %in% used) extra$interval_context <- b$interval_context
  definitions <- vapply(
    names(extra),
    function(k) paste(k, "<-", setting_text(extra[[k]])),
    ""
  )
  writeLines(
    c(
      "# Supporting calculations and drawing functions for this analysis.",
      "# Source from analysis.R or analysis.qmd after loading dplyr.",
      definitions,
      "",
      paste(code, collapse = "\n\n")
    ),
    file.path(b$folder, "support.R"),
    useBytes = TRUE
  )
  packages <- function(keys) {
    src <- code[keys]
    matches <- regmatches(src, gregexpr("[a-zA-Z0-9.]+::", src))
    unique(c(
      if (any(c("draw_summary", "render_view") %in% keys)) "ggplot2",
      sub("::$", "", unlist(matches))
    ))
  }
  script_keys <- if (length(b$script_needs)) dependencies(b$script_needs) else
    used
  b$pkgs <- unique(c(b$pkgs, packages(script_keys)))
  b$report_pkgs <- packages(used)
}

method_text <- function(k, f) {
  text <- fourth_method_text(k, f)
  if (k %in% c("grouping_solar_frame", "grouping_temporal_frame")) {
    text <- gsub("\u00b7", "\\u00b7", text, fixed = TRUE)
    text <- gsub("\u2013", "\\u2013", text, fixed = TRUE)
  }
  text
}

regular_method <- function() {
  f <- summary_regular_values
  steps <- as.list(body(f))
  k <- which(vapply(
    steps,
    function(x) is.call(x) && identical(x[[2]], quote(duration)),
    TRUE
  ))
  stopifnot(length(k) == 1)
  body(f) <- as.call(c(
    steps[seq_len(k - 1L)],
    list(quote(regular_day(x, time)))
  ))
  f
}

choose_plot <- function(f, s) {
  choose <- function(call) {
    if (!is.call(call)) return(call)
    if (identical(call[[1]], quote(switch))) {
      which <- if (identical(call[[2]], quote(s$view))) s$view else s$pattern
      args <- as.list(call)
      return(choose(
        if (which %in% names(args)) args[[which]] else args[[length(args)]]
      ))
    }
    as.call(lapply(as.list(call), choose))
  }
  body(f) <- choose(body(f))
  f
}

series_methods <- function(b) {
  methods <- support_methods()
  if (isTRUE(b$by_participant) && !is.null(methods$grouping_recording_identity))
    methods$grouping_recording_identity <- participant_identity(
      methods$grouping_recording_identity
    )
  if (isTRUE(b$by_participant) && !is.null(methods$metric_grid)) {
    stopifnot("chronological" %in% names(formals(methods$metric_grid)))
    formals(methods$metric_grid)$chronological <- TRUE
  }
  if (!is.null(b$series)) {
    keys <- as.call(c(list(quote(c)), as.list(b$series)))
    methods$summary_trace <- project_replace(
      methods$summary_trace,
      quote(tibble(
        Date = as.character(r$date),
        Recordings = paste(b$files[unique(d$file)], collapse = ", "),
        Observed = sum(observed)
      )),
      quote(tibble(
        Date = as.character(r$date),
        Series = paste(b$files[unique(d$file)], collapse = ", "),
        Observed = sum(observed)
      ))
    )
    methods$daily_rows <- project_replace(
      methods$daily_rows,
      quote(preparation_identity_columns(d)),
      keys
    )
    formals(methods$visualization_files)$keys <- keys
  }
  methods
}

fourth_method_text <- function(name, fun) {
  omit <- function(e) {
    if (!is.call(e)) return(e)
    if (identical(e, quote(stopifnot(is.finite(step), step > 0)))) {
      return(quote(
        if (!is.finite(step) || step <= 0)
          stop(
            "Filling gaps requires a positive interval. Specify the number of seconds."
          )
      ))
    }
    items <- as.list(e)
    if (identical(e[[1]], quote(`{`))) {
      redundant <- vapply(
        items,
        function(x) {
          is.call(x) &&
            identical(x[[1]], quote(stopifnot)) &&
            !identical(x, quote(stopifnot(is.finite(step), step > 0)))
        },
        TRUE
      )
      items <- items[!redundant]
    }
    as.call(lapply(items, omit))
  }
  body(fun) <- omit(body(fun))
  parent_method_text(name, fun)
}

plain_method <- function(f, aliases = character()) {
  rewrite <- function(expr) {
    if (is.name(expr) && as.character(expr) %in% names(aliases))
      return(as.name(aliases[[as.character(expr)]]))
    if (!is.call(expr)) return(expr)
    if (identical(expr[[1]], quote(abort_llw))) return(call("stop", expr[[2]]))
    if (identical(expr[[1]], quote(`%||%`)))
      return(substitute(
        if (is.null(A)) B else A,
        list(A = expr[[2]], B = expr[[3]])
      ))
    as.call(lapply(as.list(expr), rewrite))
  }
  body(f) <- rewrite(body(f))
  f
}

parent_method_text <- function(name, fun) {
  paste0(
    name,
    " <- ",
    paste(
      deparse(
        fun,
        width.cutoff = 84L,
        control = c("keepInteger", "keepNA", "showAttributes")
      ),
      collapse = "\n"
    )
  )
}

earlier_step_code <- function(b, type, a, ctx, version, epoch) {
  column <- function(n) paste0("prepared[[", literal(n), "]]")
  field <- column(a$variable)
  out <- column(a$output %||% a$variable)
  zone <- if (identical(a$timezone, "native"))
    "lubridate::tz(prepared$Datetime)" else literal(a$timezone)
  if (
    type %in%
      c("gaps", "dst", "variability") ||
      (type == "aggregate" && !ctx$numeric_only)
  )
    b$helper("recordings_for", recordings_for)
  if (type %in% c("gaps", "variability"))
    b$helper("epoch_seconds", epoch_seconds)
  switch(
    type,
    select_variables = {
      keep <- preparation_selected_columns(ctx, a)
      c(
        sprintf("keep <- %s", literal(keep)),
        "prepared <- prepared |> select(all_of(keep), group_cols())"
      )
    },
    dates = sprintf(
      "prepared <- LightLogR::filter_Date(prepared, start = %s, end = %s, tz = %s)",
      literal(a$start),
      literal(a$end),
      zone
    ),
    datetimes = c(
      sprintf(
        "start <- as.POSIXct(%s, format = \"%%Y-%%m-%%d %%H:%%M:%%S %%z\", tz = \"UTC\")",
        literal(a$start)
      ),
      sprintf(
        "end <- as.POSIXct(%s, format = \"%%Y-%%m-%%d %%H:%%M:%%S %%z\", tz = \"UTC\")",
        literal(a$end)
      ),
      "prepared <- LightLogR::filter_Datetime(prepared, start = start, end = end, tz = \"UTC\")"
    ),
    clock = c(
      paste0("local_time <- lubridate::with_tz(prepared$Datetime, ", zone, ")"),
      "seconds <- lubridate::hour(local_time) * 3600 + lubridate::minute(local_time) * 60 + lubridate::second(local_time)",
      sprintf(
        "hours <- as.difftime(%s, format = \"%%H:%%M:%%S\", units = \"secs\") |> as.numeric()",
        literal(c(a$start, a$end))
      ),
      "inside <- if (hours[1] < hours[2]) seconds >= hours[1] & seconds < hours[2] else",
      "  seconds >= hours[1] | seconds < hours[2]",
      "prepared <- prepared[which(inside), , drop = FALSE]"
    ),
    duration = {
      cols <- switch(
        a$scope,
        overall = character(),
        source = "llw_source_dataset_id",
        participant = "Id",
        identity = ctx$identity_columns,
        group = NULL
      )
      unit <- switch(
        a$unit,
        calendar_days = "days",
        elapsed_days = "ddays",
        hours = "dhours",
        minutes = "dminutes",
        seconds = "dseconds"
      )
      span <- sprintf("lubridate::%s(%s)", unit, literal(a$length))
      filter <- paste0(
        "LightLogR::filter_Datetime(length = ",
        span,
        if (a$from != "start") ", length_from_start = FALSE",
        ")"
      )
      if (a$scope == "group" || (!length(cols) && !length(ctx$partitions)))
        return(paste0("prepared <- prepared |> ", filter))
      c(
        if (length(ctx$partitions)) "active_groups <- group_vars(prepared)",
        "prepared <- prepared |>",
        if (identical(cols, "Id")) "  group_by(Id) |>" else if (length(cols))
          sprintf(
            "  group_by(across(all_of(%s)), .drop = TRUE) |>",
            literal(cols)
          ) else "  ungroup() |>",
        paste0("  ", filter, " |>"),
        if (length(ctx$partitions))
          "  group_by(across(all_of(active_groups)), .drop = TRUE)" else
          "  ungroup()"
      )
    },
    participants = c(
      paste0("included <- ", plain_frame(a$identities)),
      "keys <- ungroup(prepared) |> select(all_of(names(included))) |> mutate(across(everything(), as.character))",
      "keys$.position <- seq_len(nrow(keys))",
      "chosen <- semi_join(keys, included, by = names(included), na_matches = \"na\")",
      "prepared <- prepared[chosen$.position, , drop = FALSE]"
    ),
    timezone = if (a$method == "with")
      sprintf(
        "prepared$Datetime <- lubridate::with_tz(prepared$Datetime, %s)",
        zone
      ) else
      c(
        sprintf(
          "prepared$Datetime <- lubridate::force_tz(prepared$Datetime, %s, roll_dst = c(\"NA\", %s))",
          zone,
          literal(switch(
            a$ambiguous,
            error = "NA",
            earlier = "pre",
            later = "post"
          ))
        ),
        "stopifnot(!anyNA(prepared$Datetime))"
      ),
    dst = {
      b$helper("utc_offset", preparation_utc_offset)
      c(
        "for (rows in group_rows(recordings_for(prepared))) {",
        "  time <- prepared$Datetime[rows]",
        "  offset <- utc_offset(time)",
        "  prepared$Datetime[rows] <- time + offset - offset[which.min(time)]",
        "}"
      )
    },
    gaps = {
      b$helper("add_slots", add_slots)
      sprintf(
        "prepared <- add_slots(prepared, seconds = %s, full_days = %s)",
        literal(if (a$epoch == "custom") a$seconds),
        literal(a$bounds == "days")
      )
    },
    aggregate = {
      numeric_rule <- switch(
        a$numeric,
        mean = "mean",
        median = "stats::median",
        min = "min",
        max = "max",
        sum = "sum"
      )
      if (ctx$numeric_only) {
        limit <- if (a$missing == "threshold")
          sprintf(
            " || 100 * sum(is.na(x)) > %s * length(x)",
            literal(a$max_missing)
          ) else ""
        handler <- if (a$missing == "propagate" && a$numeric != "sum")
          numeric_rule else
          sprintf(
            "function(x) if (all(is.na(x))%s) NA_real_ else %s(x%s)",
            limit,
            numeric_rule,
            if (a$missing == "propagate") "" else ", na.rm = TRUE"
          )
        return(c(
          "prepared <- prepared |>",
          if (identical(ctx$identity_columns, "Id")) "  group_by(Id) |>" else
            sprintf(
              "  group_by(across(all_of(%s))) |>",
              literal(ctx$identity_columns)
            ),
          sprintf(
            "  LightLogR::aggregate_Datetime(unit = %s, type = %s%s",
            literal(preparation_aggregation_unit(a)),
            literal(a$alignment),
            if (handler == "mean") ") |>" else ","
          ),
          if (handler != "mean")
            paste0("    numeric.handler = ", handler, ") |>"),
          "  ungroup()",
          if (
            !identical(
              c(
                ctx$identity_columns,
                "Datetime",
                setdiff(ctx$columns, c(ctx$identity_columns, "Datetime"))
              ),
              ctx$columns
            )
          )
            sprintf(
              "prepared <- select(prepared, all_of(%s))",
              literal(ctx$columns)
            )
        ))
      }
      b$helper("aggregate_readings", aggregate_readings)
      c(
        sprintf(
          "prepared <- aggregate_readings(prepared, unit = %s, align = %s,",
          literal(preparation_aggregation_unit(a)),
          literal(a$alignment)
        ),
        sprintf(
          "  numeric_rule = %s, categorical = %s, logical_rule = %s,",
          numeric_rule,
          literal(a$categorical),
          literal(a$logical)
        ),
        sprintf(
          "  missing = %s, limit = %s)",
          literal(a$missing),
          literal(a$max_missing)
        )
      )
    },
    calibrate = c(
      if (nzchar(a$reference))
        paste0("calibration_reference <- ", literal(a$reference)),
      sprintf(
        "calibrated <- %s * %s + (%s)",
        field,
        literal(a$multiplier),
        literal(a$offset)
      ),
      sprintf("stopifnot(all(is.na(%s) | is.finite(calibrated)))", field),
      paste0(out, " <- calibrated")
    ),
    transform = {
      p <- literal(a$parameter)
      operation <- switch(
        a$operation,
        log = paste0("log(value, base = ", p, ")"),
        root = if (a$parameter %% 2 == 1)
          paste0("sign(value) * abs(value)^(1 / ", p, ")") else
          paste0("value^(1 / ", p, ")"),
        power = paste0("value^(", p, ")"),
        exp = paste0("(", p, ")^value"),
        abs = "abs(value)",
        log_zero_inflated = sprintf(
          "LightLogR::log_zero_inflated(value, offset = %s, base = %s)",
          literal(a$offset),
          p
        ),
        exp_zero_inflated = sprintf(
          "LightLogR::exp_zero_inflated(value, offset = %s, base = %s)",
          literal(a$offset),
          p
        )
      )
      c(
        if (nzchar(a$reference))
          paste0("transformation_reference <- ", literal(a$reference)),
        paste0("value <- ", field),
        paste0("changed <- ", operation),
        if (a$invalid == "error")
          "stopifnot(all(is.na(value) | (is.finite(value) & is.finite(changed))))",
        "changed[!is.finite(value) | !is.finite(changed)] <- NA_real_",
        paste0(out, " <- changed")
      )
    },
    invalidate = ,
    variable = ,
    photoperiod = {
      condition <- if (type == "photoperiod") {
        c(
          if (a$method == "existing")
            "value <- as.character(prepared$photoperiod.state)" else
            c(
              sprintf(
                "sun <- LightLogR::add_photoperiod(data.frame(Datetime = prepared$Datetime), c(%s, %s), solarDep = %s)",
                literal(a$latitude),
                literal(a$longitude),
                literal(a$solar_depression)
              ),
              "value <- as.character(sun$photoperiod.state)"
            ),
          "value[!value %in% c(\"day\", \"night\")] <- NA_character_",
          paste0("hit <- value == ", literal(a$state))
        )
      } else
        c(
          paste0("value <- ", column(a$source %||% a$variable)),
          if (identical(a$mode, "categories"))
            paste0("hit <- as.character(value) %in% ", literal(a$values)) else
            sprintf(
              "hit <- value >= %s & value <= %s",
              literal(a$lower),
              literal(a$upper)
            ),
          if (isTRUE(a$outside) || (type == "invalidate" && is.null(a$source)))
            "hit <- !hit"
        )
      c(
        condition,
        if (identical(a$missing, "only")) "hit <- is.na(value)" else
          paste0(
            "hit[is.na(value)] <- ",
            literal(identical(
              a$missing,
              if (type == "invalidate") "missing" else "keep"
            ))
          ),
        if (type == "invalidate")
          c(
            paste0("masked <- ", field),
            "masked[which(hit)] <- NA",
            paste0(out, " <- masked")
          ) else "prepared <- prepared[which(hit), , drop = FALSE]"
      )
    },
    annotate = annotation_lines(b, a),
    coverage = coverage_lines(b, a, version, ctx),
    variability = variation_lines(b, a, epoch),
    add_metadata = ,
    add_photoperiod = metadata_lines(b, type, a, ctx),
    reject_export(
      "This preparation step cannot be replayed. Keep the project for this analysis."
    )
  )
}
