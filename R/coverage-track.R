# Use the same exclusion of explicitly generated rows as Summary and Visualize.
# A real zero is observed. At tied instants one usable row is sufficient.
coverage_generated <- function(data, rows) {
  flag <- data[["is.implicit"]]
  if (is.null(flag)) return(rep(FALSE, length(rows)))
  flag <- flag[rows]
  is.na(flag) | flag
}

coverage_observed <- function(data, variable, rows) {
  is.finite(data[[variable]][rows]) & !coverage_generated(data, rows)
}

coverage_clock <- function(x, zone, pattern = "%d %b %Y %H:%M:%S %z") {
  if (any(abs(x - round(x)) > 1e-6)) pattern <- sub("%S", "%OS6", pattern, fixed = TRUE)
  format(as.POSIXct(x, origin = "1970-01-01", tz = zone), pattern, tz = zone)
}

coverage_offset_text <- function(offset) {
  ifelse(offset == "+0000", "UTC", paste0("UTC", substr(offset, 1, 3), ":", substr(offset, 4, 5)))
}

# Keep exact times. The zone is already shown above the interval. Disambiguate
# a repeated local time even when both endpoints fall in the same occurrence.
coverage_stamps <- function(x, zone, pattern = "%d %b %Y %H:%M:%S") {
  labels <- coverage_clock(x, zone, pattern)
  if (!length(x) || zone == "UTC") return(labels)
  offset <- coverage_clock(x, zone, "%z")
  local <- lubridate::force_tz(as.POSIXct(x, origin = "1970-01-01", tz = zone), "UTC")
  ambiguous <- is.na(lubridate::force_tz(local, zone, roll_dst = "NA"))
  if (length(unique(offset)) > 1L || any(ambiguous)) paste(labels, coverage_offset_text(offset)) else labels
}

coverage_people <- function(table, by_name = FALSE) {
  ids <- unique(table$Id)
  inside <- attr(table, "inside")
  result <- lapply(seq_along(ids), function(i) {
    part <- table[table$Id == ids[i], , drop = FALSE]
    n <- function(column) sum(part[[column]], na.rm = TRUE)
    issues <- c(gaps = inside[i], missing = n("Explicit missing focus epochs"),
      irregular = n("Irregular timestamps"), duplicates = n("Duplicate rows"))
    edge <- n("Implicit gap epochs") - issues[1]
    description <- if (all(part$Status == channel_absence)) "no channel" else
      if (any(part$Status == channel_mixed)) "mixed sources" else
      if (all(!is.finite(part[["Epoch (s)"]]))) "unknown interval" else {
        labels <- c("without timestamps inside span", "without values", "irregular", "duplicates", "at edges")
        counts <- c(issues, edge)
        if (!any(counts > 0)) "complete" else
          paste(paste(session_number(counts), labels)[counts > 0], collapse = ", ")
      }
    data.frame(id = ids[i], priority = sum(issues), edges = unname(edge),
      mapped = any(is.finite(part[["Focus coverage (%)"]])),
      label = paste(ids[i], "\u00b7", description))
  })
  people <- do.call(rbind, result)
  if (by_name) return(people[order(people$id), ])
  people[order(!people$mapped, -people$priority, -people$edges, people$id), ]
}

# Select one participant before constructing the clock. Row numbers refer to
# the unmodified prepared table of this revision, even after sorting by time.
# Never expand a long gap into placeholder observations.
coverage_track <- function(view, id) {
  days <- view$coverage[view$coverage$Id == id, , drop = FALSE]
  stopifnot(nrow(days) > 0L)
  zone <- view$snapshot$display_timezone
  bounds <- dashboard_day_boundaries(days$Date, zone)
  track <- list(id = id, variable = view$focus_variable, zone = zone,
    days = days, start = as.numeric(bounds$start), end = as.numeric(bounds$end),
    epoch = days[["Epoch (s)"]][1], problem = NULL)
  if (any(days$Status %in% c(channel_absence, channel_mixed))) {
    track$problem <- if (any(days$Status == channel_mixed)) channel_mixed else
      paste0(channel_absence, ". Choose another participant or measurement.")
    return(track)
  }
  data <- view$data
  rows <- which(data$Id == id)
  rows <- rows[order(as.numeric(data$Datetime[rows]), rows)]
  time <- as.numeric(data$Datetime[rows])
  identity <- preparation_identity_columns(data)
  files <- visualization_files(dplyr::ungroup(data)[rows, identity, drop = FALSE])
  file <- integer(length(rows))
  file[unlist(files$rows, use.names = FALSE)] <- rep(seq_along(files$rows), lengths(files$rows))
  generated <- coverage_generated(data, rows)
  value <- data[[track$variable]][rows]
  observed <- is.finite(value) & !generated
  track$readings <- data.frame(time = time, row = rows, file = file,
    value = value, generated = generated, observed = observed)
  track$files <- files$files
  for (j in unique(file[generated])) {
    if (all(generated[file == j])) track$files[j] <- paste(id, "\u00b7 added timestamp")
  }
  track$has_files <- length(identity) > 1L
  track$identity <- identity
  runs <- rle(time)
  t <- runs$values
  last <- cumsum(runs$lengths)
  first <- last - runs$lengths + 1L
  n <- length(t)
  total <- function(flag) diff(c(0, cumsum(flag)[last]))
  good <- total(observed) > 0
  masked <- total((data[["is.implicit"]] %||% rep(FALSE, nrow(data)))[rows] %in% TRUE) > 0
  epoch <- track$epoch
  known <- is.finite(epoch) && epoch > 0
  tolerance <- if (known) max(1e-6, epoch * 1e-7) else 0
  step <- if (known) epoch else 0
  lag <- diff(t)
  absent <- if (known) dashboard_inferred_gap_epochs(lag, epoch, tolerance) else rep(0, length(lag))
  jitter <- if (known) abs(lag - round(lag / epoch) * epoch) > tolerance else rep(FALSE, length(lag))
  different <- file[last[-n]] != file[first[-1L]]
  track$known <- known

  # Consecutive missing readings form a run until a gap, a file change,
  # a change of state or a change of cadence. Preserve exact endpoints.
  type <- ifelse(good, "observed", ifelse(masked, "generated", "missing"))
  starts <- which(c(TRUE, absent > 0 | jitter | different | type[-1L] != type[-n]))
  ends <- c(starts[-1L] - 1L, n)
  right <- pmin(t[ends] + step, c(t, Inf)[ends + 1L])
  series <- data.frame(kind = type[starts], from = t[starts], to = right,
    count = ends - starts + 1L, left = first[starts], right = last[ends])
  track$series <- series
  event <- function(kind, from, to, count, left, right) {
    if (!length(from)) return(NULL)
    data.frame(kind = kind, from = from, to = to, count = count,
      left = left, right = right)
  }
  gap <- which(absent > 0)
  gap_kind <- ifelse(different[gap], "between", "gap")
  off <- which(jitter)
  dup <- which(runs$lengths > 1L)
  events <- rbind(
    event(gap_kind, t[gap] + step, t[gap + 1L], absent[gap], last[gap], first[gap + 1L]),
    series[series$kind != "observed", , drop = FALSE],
    event("jitter", t[off], t[off + 1L], 1L, last[off], first[off + 1L]),
    event("duplicate", t[dup], t[dup], runs$lengths[dup] - 1L, first[dup], last[dup]))
  if (known) {
    lo <- track$start[1]
    hi <- utils::tail(track$end, 1)
    before <- floor((t[1] - lo + tolerance) / epoch)
    after <- ceiling((hi - t[n] - tolerance) / epoch) - 1L
    if (before > 0) events <- rbind(events, event("before", lo, t[1], before, NA_integer_, 1L))
    if (after > 0) events <- rbind(events, event("after", t[n] + epoch, hi, after, length(rows), NA_integer_))
  }
  # Prioritize problems inside the recording, then boundary padding.
  group <- match(events$kind, c("gap", "between", "missing", "generated", "jitter", "duplicate", "before", "after"))
  tier <- c(1, 1, 1, 1, 2, 2, 3, 3)[group]
  events <- events[order(tier, -events$count, events$from), , drop = FALSE]
  # Timing jitter is credited to the later reading. Other spans are half open.
  events$first <- findInterval(ifelse(events$kind == "jitter", events$to, events$from), track$start)
  events$last <- pmax(events$first, findInterval(events$to, track$start, left.open = TRUE))
  track$events <- events
  track
}

coverage_day_events <- function(track, index) {
  e <- track$events
  which(e$first <= index & e$last >= index)
}

coverage_event_title <- function(kind) {
  unname(c(gap = "Implicit gap", between = "Gap between recordings",
    missing = "Missing values", generated = "Explicit gap \u00b7 added timestamps",
    jitter = "Irregular interval", duplicate = "Duplicate timestamp",
    before = "Before recording starts", after = "After recording ends",
    day = "Whole local day")[kind])
}

coverage_day_status <- function(days, minimum) {
  percent <- days[["Focus coverage (%)"]]
  ifelse(!is.finite(percent), "Unchecked", ifelse(percent <= 0, "Empty",
    ifelse(percent >= minimum, "Meets", "Below")))
}

coverage_event <- function(track, index, event) {
  if (event > 0L) {
    stopifnot(event %in% coverage_day_events(track, index))
    return(track$events[event, , drop = FALSE])
  }
  from <- track$start[index]
  to <- track$end[index]
  time <- track$readings$time
  selected <- which(time >= from & time < to)
  left <- if (length(selected)) selected[1] else utils::tail(which(time < from), 1)
  right <- if (length(selected)) utils::tail(selected, 1) else which(time >= to)[1]
  data.frame(kind = "day", from = from, to = to, count = length(selected),
    left = left[1], right = right[1])
}

coverage_event_note <- function(event) {
  number <- session_number(event$count)
  switch(event$kind,
    gap = paste(number, "expected slots without timestamps inside this recording."),
    between = paste(number, "slots without timestamps between source files for this participant."),
    missing = paste(number, "timestamps without a usable value. The measurement may have been masked in Prepare."),
    generated = paste(number, "added timestamps without measured values. The is.implicit flag identifies their origin."),
    jitter = paste0("Readings are ", format(event$to - event$from, digits = 8), " s apart. Timing alone does not remove a reading."),
    duplicate = paste(number, "extra rows. A timestamp counts once if any row has a usable value."),
    before = paste(number, "slots before the first timestamp. This is outside the recording."),
    after = paste(number, "slots after the final sample interval. This is outside the recording."),
    day = if (event$count) paste(number, "prepared rows in this local day.") else "No timestamps on this date.")
}

coverage_interval_text <- function(event, zone) {
  x <- coverage_stamps(c(event$from, event$to), zone)
  if (event$to == event$from) return(x[1])
  if (substr(x[1], 1, 11) == substr(x[2], 1, 11))
    x[2] <- substring(x[2], 13)
  paste(x, collapse = " \u2192 ")
}
