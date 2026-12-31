# Use the same physical file identity before and after a limited day visit.
visualization_files <- function(data, keys = preparation_identity_columns(data)) {
  grouped <- dplyr::group_by(data, dplyr::across(dplyr::all_of(keys)))
  files <- dplyr::group_keys(grouped)
  labels <- do.call(paste, c(lapply(files, as.character), sep = " \u00b7 "))
  list(files = make.unique(labels), people = as.character(files$Id), rows = dplyr::group_rows(grouped))
}

visualization_row_limit <- function() 1000000L
visualization_slot_limit <- function() 1000000L

# State matches can have any user-chosen column name. Only applied steps count.
visualization_attached_states <- function(recipe) {
  columns <- character()
  for (step in recipe$steps) {
    args <- step$parameters$arguments
    if (step$enabled && step$type == "match_table" && !is.null(args$state))
      columns <- union(columns, args$targets)
  }
  columns
}

# Frozen plot settings refer to committed prepared content and an applied display rule.
visualization_basis <- function(record, day_timezone = NULL, day_request = NULL, narrow = FALSE) {
  if (is.null(record)) abort_llw("Select a dataset in the session library to explore its recordings.", "validation")
  source <- grouping_source(record)
  data <- dplyr::ungroup(source$data)
  if (!nrow(data)) abort_llw("The applied preparation contains no observations. Review the filters in Prepare.", "validation")
  # For a validated Summary or Metrics visit a day can fit when the complete
  # recording would exceed the plotting budget. Preserve original file labels
  # and bind saved views to this exact subset of the committed data.
  day_only <- !is.null(day_request) && (narrow || nrow(data) > visualization_row_limit())
  if (day_only) {
    all_files <- visualization_files(data, analysis_keys(record, data))
    file <- match(day_request$file, all_files$files)
    if (length(file) != 1L || is.na(file) || !identical(all_files$people[file], day_request$participant))
      abort_llw("This recording is unavailable. Return to the results and recalculate.", "validation")
    rows <- all_files$rows[[file]]
    dates <- as.Date(data$Datetime[rows], tz = day_timezone)
    rows <- rows[which(dates == as.Date(day_request$date))]
    if (!length(rows)) abort_llw("This date is unavailable. Return to the results and recalculate.", "validation")
    source$data <- data <- data[rows, , drop = FALSE]
  }
  if (nrow(data) > visualization_row_limit())
    abort_llw(paste("This view supports", session_number(visualization_row_limit()),
      "prepared rows. Open an interval from Dashboard > Quality & coverage,",
      "open a day from Summary or Metrics, or split the dataset."),
      "validation", subclass = "llw_visualization_row_limit")
  main <- grouping_applied_spec(record)
  rule <- if (is.null(day_timezone)) validate_plot_grouping(record$analysis_settings$plot_grouping %||% new_plot_grouping())
    else new_plot_grouping("custom", "participant", day_timezone)
  legacy <- dplyr::group_vars(source$data)
  if (is.null(main) && rule$mode == "inherit") {
    keys <- legacy
    grouped <- dplyr::group_data(source$data)
    membership <- dplyr::group_indices(source$data)
    labels <- grouped[keys]
    zone <- source$timezone
    reference <- grouping_hash(list(source$reference, legacy))
    constant <- all(keys %in% preparation_identity_columns(data))
  } else {
    spec <- resolve_plot_grouping(rule, main %||% new_grouping_spec(character()))
    keys <- spec$keys
    partitions <- grouping_partition(grouping_key_frame(source, spec = spec), keys)
    membership <- partitions$index
    labels <- partitions$keys
    zone <- if (spec$timezone == "prepared") source$timezone else spec$timezone
    reference <- grouping_reference(source, spec, presentation = TRUE)
    constant <- all(keys %in% c("participant", "recording", "source"))
  }
  group_names <- if (!length(keys)) "All observations" else do.call(paste, c(lapply(labels[keys], function(x) {
    x <- as.character(x)
    x[is.na(x)] <- "(unknown)"
    x
  }), sep = " \u00b7 "))
  vars <- dashboard_numeric_focus_variables(data)
  vars <- vars[!startsWith(vars, ".llw_")]
  if (!length(vars)) abort_llw("The prepared data have no numeric measurement. Choose another dataset or review Prepare.", "validation")
  valid <- is.finite(as.numeric(data$Datetime)) & !is.na(data$Id) & nzchar(trimws(as.character(data$Id)))
  if (!any(valid)) abort_llw("A recording needs a participant and a timestamp. Check these columns in Prepare.", "validation")
  excluded <- sum(!valid)
  data <- data[valid, , drop = FALSE]
  membership <- membership[valid]
  if (length(unique(membership)) > 2000L)
    abort_llw("The applied grouping has more than 2,000 display groups. Choose a coarser plot rule in Group.", "validation")
  recordings <- visualization_files(data, analysis_keys(record, data))
  if (day_only) {
    recordings$files <- day_request$file
    reference <- grouping_hash(list(reference, day_request$file, day_request$date, day_timezone))
  }
  list(data = data, id = record$id, name = record$display_name, revision = record$revision,
    attached_states = intersect(visualization_attached_states(record$recipe), names(data)),
    match_clocks = point_plot_clocks(record$recipe, vars),
    reference = source$reference, display_reference = reference, rule = rule$mode, keys = keys,
    group_keys = labels[keys], group_names = make.unique(group_names), groups = membership, constant = constant, zone = zone, prepared_zone = source$timezone,
    files = recordings$files, people = recordings$people, rows = recordings$rows, day_only = day_only,
    variables = vars, primary = intersect(c(record$analysis_settings$primary_variable, "MEDI", vars), vars)[1L],
    excluded = excluded, binding = source$binding)
}

visualization_local_clock <- function(time, zone) {
  local <- as.POSIXlt(time, tz = zone)
  list(date = local_calendar_dates(local), second = local$hour * 3600 + local$min * 60 + local$sec)
}

visualization_workspace <- function(record, request = NULL) {
  basis <- visualization_basis(record, request$zone, request)
  tryCatch(list(basis = basis, slots = visualization_slots(basis)),
    llw_visualization_span_limit = function(e) {
      if (is.null(request) || basis$day_only) stop(e)
      day <- visualization_basis(record, request$zone, request, narrow = TRUE)
      list(basis = day, slots = visualization_slots(day))
    })
}

# Estimate timing per physical recording before applying any display group.
# Only a unique phase-aligned cadence supports an expected-observation count.
visualization_slots <- function(basis, max_slots = visualization_slot_limit()) {
  data <- basis$data
  clocks <- lapply(basis$rows, function(rows) {
    rows <- rows[order(data$Datetime[rows])]
    time <- as.numeric(data$Datetime[rows])
    endpoints <- as.Date(data$Datetime[rows[c(1L,length(rows))]], tz = basis$zone)
    if (diff(as.numeric(endpoints)) >= 366L)
      abort_llw("A recording spans more than 366 local dates. Narrow the date range in Prepare.",
        "validation", subclass = "llw_visualization_span_limit")
    epoch <- lightlogr_dominant_epoch_seconds(data$Datetime[rows])
    regular <- is.finite(epoch) && epoch > 0 && !anyDuplicated(time)
    if (regular) {
      offsets <- time - time[1L]
      regular <- all(abs(offsets - round(offsets / epoch) * epoch) <= max(1e-6, epoch * 1e-7))
      # A sustained second sampling rate can look like repeated gaps on the faster grid.
      # Retain those timestamps without inferring which opportunities were missed.
      if (regular) {
        runs <- rle(round(diff(time) / epoch))
        regular <- !any(runs$values != 1 & runs$lengths >= 3L)
      }
    }
    n <- if (regular) round((max(time) - min(time)) / epoch) + 1 else length(time)
    list(rows = rows, time = time, epoch = epoch, regular = regular, n = n)
  })
  if (sum(vapply(clocks, function(x) x$n, 0.0)) > max_slots)
    abort_llw(paste("The recording span exceeds the native timestamp budget of", session_number(max_slots),
      "positions including gaps. Open an interval in Dashboard coverage, open a day from Summary or Metrics,",
      "or split the dataset."), "validation", subclass = "llw_visualization_span_limit")
  chunks <- lapply(seq_along(clocks), function(i) {
    clock <- clocks[[i]]
    row <- clock$rows
    time <- clock$time
    if (clock$regular) {
      index <- round((time - time[1L]) / clock$epoch) + 1
      retained <- rep(NA_integer_, clock$n)
      retained[index] <- row
      row <- retained
      time <- time[1L] + (seq_along(row) - 1) * clock$epoch
    }
    group <- basis$groups[row]
    if (basis$constant) group[is.na(row)] <- basis$groups[clock$rows[1L]]
    instant <- as.POSIXct(time, origin = "1970-01-01", tz = basis$zone)
    local <- visualization_local_clock(instant, basis$zone)
    data.frame(file = i, group = group, row = row, instant = instant, date = local$date,
      second = local$second, epoch = clock$epoch, regular = clock$regular)
  })
  dplyr::bind_rows(chunks)
}

# Only an intact recording slot that cannot match any tick of the source
# clock can be crossed by a trace. Keep missing or masked readings, skipped
# cycles, absent recording rows and explicit gaps as breaks.
visualization_between <- function(slots, clock, implicit) {
  if (clock$step <= 0) return(rep(FALSE, nrow(slots)))
  earlier <- (as.numeric(slots$instant) - clock$phase) %% clock$step
  later <- (-earlier) %% clock$step
  distance <- switch(clock$direction, previous = earlier, "next" = later,
    pmin(earlier, later))
  multiple <- clock$step / slots$epoch
  slots$regular & is.finite(multiple) & multiple > 1 &
    abs(multiple - round(multiple)) < 1e-8 &
    !is.na(slots$row) & !is.na(implicit) & !implicit &
    !is.finite(slots$value) & distance > clock$limit
}

visualization_observations <- function(basis, slots, variable) {
  if (length(variable) != 1L || !variable %in% basis$variables) abort_llw("Choose an available prepared measurement.", "validation")
  values <- basis$data[[variable]][slots$row]
  implicit <- if ("is.implicit" %in% names(basis$data)) basis$data$is.implicit[slots$row] else rep(FALSE, length(values))
  values[!is.finite(values) | is.na(implicit) | implicit] <- NA_real_
  slots$value <- as.numeric(values)
  clock <- basis$match_clocks[[variable]]
  if (!is.null(clock)) slots$between <- visualization_between(slots, clock, implicit)
  slots
}

visualization_bins <- function(observations, width) {
  x <- observations
  aligned <- "between" %in% names(x)
  if (!aligned) x$between <- rep(FALSE, nrow(x))
  x$bin <- floor(x$second / width) * width
  # A clock cell can contain unassigned missing slots when the display rule
  # depends on a value the logger never recorded. Its group denominator is unknown.
  x <- dplyr::mutate(x, known = all(.data$regular) && !anyNA(.data$group), .by = c("file", "date", "bin"))
  per_file <- dplyr::summarise(dplyr::filter(x, !is.na(.data$group)),
    observed = sum(!is.na(.data$value)), expected = if (all(.data$known)) dplyr::n() else NA_integer_,
    eligible = sum(!.data$between),
    mean = if (any(is.finite(.data$value))) mean(.data$value, na.rm = TRUE) else NA_real_,
    .by = c("file", "group", "date", "bin"))
  cells <- dplyr::summarise(per_file, observed = sum(.data$observed), expected = sum(.data$expected),
    eligible = sum(.data$eligible),
    level = if (any(is.finite(.data$mean))) mean(.data$mean, na.rm = TRUE) else NA_real_,
    .by = c("group", "date", "bin"))
  if (!aligned) cells$eligible <- NULL
  cells
}

# A reference needs a value for every eligible slot. An intervening time
# outside the match window contributes neither a reading nor a zero.
visualization_reference <- function(x, width) {
  x$bin <- floor(x$second / width) * width
  if (!"between" %in% names(x)) x$between <- rep(FALSE, nrow(x))
  file_means <- dplyr::summarise(x,
    level = if (all(.data$comparison_known) && any(is.finite(.data$value)) &&
      all(is.finite(.data$value) | .data$between))
        mean(.data$value, na.rm = TRUE) else NA_real_,
    .by = c("file","date","bin"))
  per_file <- dplyr::summarise(dplyr::filter(file_means, is.finite(.data$level)),
    level = stats::median(.data$level), dates = dplyr::n(), .by = c("file","bin"))
  dplyr::summarise(per_file, level = stats::median(.data$level), recordings = dplyr::n(),
    dates = sum(.data$dates), .by = "bin")
}

visualization_status <- function(value) {
  dplyr::case_when(!is.finite(value) ~ "Missing", value == 0 ~ "Measured zero",
    value < 0 ~ "Below zero", .default = "Above zero")
}

visualization_coverage <- function(observations, file, zone) {
  x <- observations[observations$file == file, , drop = FALSE]
  dates <- seq(min(x$date), max(x$date), by = "day")
  if (length(dates) > 366L) abort_llw("Coverage can show 366 local dates. Narrow the date range in Prepare.", "validation")
  bounds <- dashboard_day_boundaries(dates, zone)
  start <- as.numeric(bounds$start)
  end <- as.numeric(bounds$end)
  time <- as.numeric(x$instant)
  regular <- x$regular[1L]
  last <- max(time) + if (regular) x$epoch[1L] else 0
  days <- data.frame(date = dates, hours = (end - start) / 3600,
    inside_start = pmin(end - start, pmax(0, min(time) - start)) / 3600,
    inside_end = pmax(0, pmin(end, last) - start) / 3600)
  # Split a native slot if it straddles local midnight. Counts belong to the
  # timestamp's date, even though its graphical footprint can reach the next day.
  idx <- match(x$date, dates)
  state <- visualization_status(x$value)
  until <- if (regular) time + x$epoch[1L] else time
  spans <- data.frame(date = x$date, state = state, left = (time - start[idx]) / 3600,
    right = (pmin(until, end[idx]) - start[idx]) / 3600)
  cross <- until > end[idx] & idx < length(dates)
  if (any(cross)) spans <- rbind(spans, data.frame(date = dates[idx[cross] + 1L], state = state[cross],
    left = 0, right = (pmin(until[cross], end[idx[cross] + 1L]) - end[idx[cross]]) / 3600))
  if (regular) {
    spans <- dplyr::arrange(spans, .data$date, .data$left)
    spans$run <- dplyr::consecutive_id(spans$date, spans$state)
    spans <- dplyr::summarise(spans, left = min(.data$left), right = max(.data$right), .by = c("date", "state", "run"))
  }
  # A day of ten-second slots is far denser than the available pixels.
  # Stack counts in fixed elapsed quarters of an hour. Each slot belongs
  # to the local date of its timestamp, even across a midnight or DST change.
  strips <- NULL
  if (regular && x$epoch[1L] < 900) {
    buckets <- data.frame(day = idx, quarter = floor((time - start[idx]) / 900),
      state = factor(state, levels = c("Above zero", "Measured zero", "Below zero", "Missing")))
    strips <- dplyr::count(buckets, .data$day, .data$quarter, .data$state, name = "slots")
    strips <- dplyr::arrange(strips, .data$day, .data$quarter, .data$state)
    strips <- dplyr::mutate(strips,
      total = sum(.data$slots),
      high = cumsum(.data$slots) / .data$total,
      low = (cumsum(.data$slots) - .data$slots) / .data$total,
      .by = c("day", "quarter"))
    strips$date <- dates[strips$day]
    strips$left <- pmax(strips$quarter / 4, days$inside_start[strips$day])
    strips$right <- pmin((strips$quarter + 1) / 4, days$inside_end[strips$day])
  }
  list(days = days, spans = spans, states = data.frame(date = x$date, state = state),
       strips = strips, regular = regular, epoch = x$epoch[1L])
}

visualization_stats <- function(x) {
  v <- x$value[is.finite(x$value)]
  stats <- if (length(v)) c(min(v), stats::median(v), max(v), mean(v)) else rep(NA_real_, 4L)
  list(n = length(v), expected = if (nrow(x) && all(x$regular)) nrow(x) else NA_integer_,
       min = stats[1], median = stats[2], max = stats[3], mean = stats[4])
}
