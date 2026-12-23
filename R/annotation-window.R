# Anchor sub-day windows to the actual local midnight. The repeated hour
# has two positions and the last window ends at the next local midnight.
annotation_window <- function(day, span, anchor = NULL, bounds = NULL) {
  if (!span %in% c(0, 900, 3600, 21600)) annotation_abort("Choose a time span.")
  if (span == 0) return(day)
  anchor <- anchor %||% mean(day)
  start <- day[1] + floor((anchor - day[1]) / span) * span
  start <- min(max(start, day[1]), day[2] - 1)
  if (length(bounds) && (bounds[1] < start || bounds[2] >= start + span)) {
    if (diff(bounds) >= span) annotation_abort("This selection is wider than that window. Keep it or clear it before zooming in.")
    start <- max(day[1], min(mean(bounds) - span / 2, day[2] - span))
  }
  c(start, min(day[2], start + span))
}

annotation_position <- function(v, dates, key, value, bounds = NULL) {
  i <- match(v$date, dates)
  span <- v$span %||% 0
  anchor <- NULL
  if (key == "span") {
    span <- suppressWarnings(as.numeric(value))
    if (length(span) != 1L || !span %in% c(0,900,3600,21600)) annotation_abort("Choose a time span.")
    anchor <- if (length(bounds)) mean(bounds) else mean(v$xlim)
  } else if (key == "date") {
    i <- match(value, as.character(dates))
  } else if (span == 0) {
    i <- i + if (key == "earlier") -1L else 1L
  } else if (key == "earlier") {
    if (v$xlim[1] <= v$day[1]) {
      i <- i - 1L
      anchor <- "last"
    } else anchor <- v$xlim[1] - .001
  } else if (v$xlim[2] >= v$day[2]) {
    i <- i + 1L
    anchor <- "first"
  } else anchor <- v$xlim[2]
  if (!i %in% seq_along(dates)) annotation_abort("Choose a date in the recording.")
  list(date = dates[i], span = span, anchor = anchor, bounds = if (key == "span") bounds)
}

# Restore one kept section in its original recording scope. A live threshold
# remains a live window, even though its endpoints are shown in the card.
annotation_restore <- function(v, p, copy = FALSE) {
  hits <- unlist(annotation_scope(v$annotation$data, p$files, p$bounds), use.names = FALSE)
  files <- unique(v$shown$file[hits])
  if (!length(hits)) annotation_abort("The recording is unavailable for this section.")
  stamps <- annotation_stamp(v, p$bounds)
  list(start = stamps[1], end = stamps[2], operator = p$operator,
    threshold = if (is.null(p$threshold)) "" else as.character(p$threshold),
    file = if (length(files) == 1L && length(unique(v$shown$file)) > 1L) as.character(files) else "",
    use = if (copy || p$create) "" else p$column, column = if (copy) "" else p$column,
    label = p$label, policy = if (copy || p$create) "" else p$policy)
}
