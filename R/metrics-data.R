# Metrics reads only committed prepared rows. Keep original row positions
# for reproducible examples and use the same file identities as Visualize.
metrics_basis <- function(record) {
  if (is.null(record)) abort_llw("Select or import a dataset to calculate exposure metrics.", "validation")
  source <- grouping_source(record)
  main <- grouping_applied_spec(record)
  if (is.null(main))
    abort_llw("Open Prepare and apply your analysis groups before calculating metrics.", "validation")
  zone <- if (main$timezone == "prepared") source$timezone else main$timezone
  data <- dplyr::ungroup(source$data)
  valid <- !is.na(data$Id) & nzchar(trimws(as.character(data$Id))) & is.finite(as.numeric(data$Datetime))
  if (!any(valid)) abort_llw("No prepared rows have both a participant and a timestamp. Check Prepare.", "validation")
  vars <- setdiff(dashboard_numeric_focus_variables(data), grep("^\\.llw_", names(data), value = TRUE))
  meta <- lapply(vars, function(v) dashboard_variable_metadata(record, v))
  units <- vapply(meta, function(m) trimws(metadata_display_unit(m$unit)), character(1))
  units[tolower(units) %in% c("lx", "lux")] <- "lx"
  if (!length(vars)) abort_llw("No numeric measurements. Select another dataset.", "validation")
  units[vapply(meta, function(m) isTRUE(m$conflict), logical(1))] <- "unit not specified"
  units <- stats::setNames(units, vars)
  labels <- measurement_labels(record, vars, meta)
  variables <- stats::setNames(paste0(labels, " (", units, ")"), vars)
  recordings <- visualization_files(data, analysis_keys(record, data))
  file <- character(nrow(data))
  for (i in seq_along(recordings$rows)) file[recordings$rows[[i]]] <- recordings$files[i]
  grid <- metric_grid(data, file, chronological = identical(record$analysis_settings$timeline, "participant"))
  good <- !nzchar(grid$issue)
  frame <- grouping_key_frame(source, spec = main)
  index <- which(valid)
  index <- index[order(frame$participant[index], data$Datetime[index])]
  data <- data[index, , drop = FALSE]
  file <- file[index]
  components <- attr(frame, "category_components")
  frame <- frame[index, , drop = FALSE]
  if (length(components)) attr(frame, "category_components") <- components[index, , drop = FALSE]
  source <- source[c("binding", "reference", "label", "timezone")]
  source$data <- data[vars]
  source$data$Datetime <- lubridate::with_tz(data$Datetime, zone)
  source$data$is.implicit <- data[["is.implicit"]] %||% FALSE
  masks <- lapply(stats::setNames(vars, vars), function(v) channel_mask(record, data, v))
  list(id = record$id, name = record$display_name, source = source, main = main,
       response_channels = response_channels(record, vars, meta),
       appended = length(record$provenance$append_merge$source_records) > 0L,
       masks = masks[lengths(masks) > 0L],
       # This package example also contains an environmental monitor.
       # A user-supplied ID or a display name cannot establish that fact.
       environment_sample = identical(record$source_manifest$source_type, "package_sample") &&
         identical(record$source_manifest$details$object, "sample.data.environment"),
       zone = zone, revision = record$revision, variables = variables,
       primary = intersect(c(record$analysis_settings$primary_variable, "MEDI", vars), vars)[1],
       units = units, issues = grid[!good, , drop = FALSE],
       intervals = stats::setNames(grid$epoch[good], grid$file[good]), excluded_files = character(),
       minimum = summary_coverage_minimum(record), frame = frame, file = file, index = index,
       excluded = sum(!valid))
}

# The selected recipe always defines the group keys. A default card adds
# participant and, for daily questions, a local date. Strict keeps the recipe.
metric_groups <- function(main, s) {
  groups <- resolve_metric_grouping(main, ungrouped = s$pooled)
  if (s$group_mode != "default") return(groups)
  keys <- union(groups$keys, "participant")
  if (!card_type(s$metric)$daily) keys <- setdiff(keys, "local_date")
  else if (s$metric %in% response_metrics) keys <- union(keys, "local_date")
  else if (!s$across_days && !day_grouped(groups)) keys <- union(keys, "local_date")
  new_grouping_spec(keys, groups$timezone, temporal = groups$temporal, other = groups$other)
}

metric_input_columns <- function(specs) {
  pair <- specs$metric %in% c("mder", response_metrics)
  unique(c(specs$variable[!pair], specs$numerator[pair], specs$denominator[pair]))
}

metrics_payload <- function(basis, specs, changed) {
  selected <- specs[specs$instance %in% changed, , drop = FALSE]
  columns <- c("Datetime", "is.implicit", metric_input_columns(selected))
  basis$source$data <- basis$source$data[intersect(columns, names(basis$source$data))]
  basis$masks <- basis$masks[intersect(columns, names(basis$masks))]
  list(basis = basis, cards = specs, calculate = changed)
}

metrics_settings <- function(run) {
  if (is.null(run)) return(NULL)
  # Save the number at Calculate alongside the stable identity for project links.
  run$specs$display_id <- unname(card_numbers(run$specs$instance))
  list(version = 2L, intervals_seconds = run$intervals, excluded_recordings = run$excluded_files,
    registry = run$registry, LightLogR = run$version, dataset = run$binding$dataset_id,
    prepared_revision = run$revision, binding = run$binding, timezone = run$zone, minimum_coverage_percent = run$minimum,
    grouping = unclass(run$main), cards = lapply(seq_len(nrow(run$specs)), function(i) {
      s <- run$specs[i, , drop = FALSE]
      c(as.list(s), list(resolved_groups = unclass(metric_groups(run$main, s))))
    }))
}

# Preserve original condition text, including messages, on the calculation
# that raised it. A failed cell must not discard any of its neighbours.
capture_metric <- function(expr) {
  notes <- character()
  value <- tryCatch(withCallingHandlers(expr,
    warning = function(w) {
      notes <<- c(notes, paste("Warning", conditionMessage(w)))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      notes <<- c(notes, paste("Message", conditionMessage(m)))
      invokeRestart("muffleMessage")
    }), error = identity)
  list(value = value, notes = paste(unique(trimws(notes)), collapse = "\n"))
}

metric_coverage <- function(basis, variable, value = NULL, partner = NULL) {
  data <- basis$source$data
  value <- value %||% data[[variable]] %||% rep(NA_real_, nrow(data))
  value[is.na(data$is.implicit) | data$is.implicit | !is.finite(value)] <- NA_real_
  observations <- data.frame(Id = basis$frame$participant, date = basis$frame$local_date,
                             Datetime = data$Datetime, epoch = unname(basis$intervals[basis$file]),
                             reading = value, file = basis$file, index = basis$index)
  mapped <- rep(TRUE, nrow(observations))
  for (v in c(variable, partner)) {
    if (!is.null(basis$masks[[v]])) mapped <- mapped & basis$masks[[v]]
  }
  if (isTRUE(basis$appended)) observations$mapped <- mapped
  observations$reading[!mapped] <- NA_real_
  if (!any(mapped)) {
    # No calendar to assess, e.g. two inputs mapped to disjoint sources.
    observations$measured <- observations$expected <- rep(0, nrow(observations))
    observations$invalid <- observations$pass <- observations$coverage_failed <- rep(FALSE, nrow(observations))
    observations$diagnostic <- rep("", nrow(observations))
    return(observations)
  }
  # Coverage is always checked on the local participant-day, before splitting into subgroups.
  days <- (if (all(mapped)) observations else observations[mapped, , drop = FALSE]) |>
    dplyr::summarise(
      invalid = anyNA(.data$Id) || anyNA(.data$Datetime) || anyDuplicated(.data$Datetime) > 0 ||
        anyNA(.data$epoch) || length(unique(.data$epoch)) != 1L || length(unique(.data$file)) != 1L,
      measured = sum(is.finite(.data$reading)), first = as.numeric(.data$Datetime[1]),
      interval = .data$epoch[1], .by = c("Id", "date"))
  # Count scheduled starts on the date, including unobserved slots at the
  # edges. An interval such as 7 s need not divide a day evenly.
  midnight <- function(date) as.numeric(as.POSIXct(paste(date, "00:00:00"), tz = basis$zone))
  from <- midnight(days$date)
  length_day <- midnight(days$date + 1L) - from
  days$invalid <- days$invalid | !is.finite(length_day) | length_day != 86400
  tolerance <- metric_time_tolerance(days$first)
  phase <- (days$first - from + tolerance) %% days$interval
  days$expected <- ceiling((86400 - phase) / days$interval)
  days$pass <- !days$invalid & days$measured > 0 & days$measured * 100 >= days$expected * basis$minimum
  days$diagnostic <- ""
  days$coverage_failed <- FALSE
  days$first <- NULL
  days$interval <- NULL
  result <- dplyr::left_join(observations, days, by = c("Id", "date"), relationship = "many-to-one")
  if (any(!mapped)) {
    result$pass[!mapped] <- FALSE
    result$measured[!mapped] <- result$expected[!mapped] <- 0
    result$invalid[!mapped] <- result$coverage_failed[!mapped] <- FALSE
    result$diagnostic[!mapped] <- ""
  }
  result
}

format_minutes <- function(minutes) {
  seconds <- round(minutes * 60, 6)
  ifelse(seconds %% 3600 == 0, paste(seconds / 3600, "h"),
    ifelse(seconds %% 60 == 0, paste(seconds / 60, "min"),
      paste0(ifelse(seconds >= 60, paste0(seconds %/% 60, " min "), ""), seconds %% 60, " s")))
}
