# Parameters are validated data, never expressions. Only active keys retain
# settings, so irrelevant controls do not change calculation references.
grouping_temporal_keys <- function() c(
  interval = "Time interval", recording_day = "Recording day",
  clock_window = "Clock window", photoperiod = "Day/night (solar)",
  photoperiod_counter = "Consecutive solar period")

grouping_temporal_defaults <- function() list(
  interval = list(minutes = 60),
  recording_day = list(start = "06:00:00"),
  clock_window = list(start = "22:00:00", end = "06:00:00"),
  solar = list(latitude = NULL, longitude = NULL, depression = 6))

grouping_temporal_settings <- function(keys, settings = NULL) {
  defaults <- grouping_temporal_defaults()
  wanted <- intersect(names(defaults), c(keys,
    if (any(c("photoperiod", "photoperiod_counter") %in% keys)) "solar"))
  if (is.null(settings)) settings <- defaults[wanted]
  if (!is.list(settings) || anyDuplicated(names(settings)) ||
      (length(settings) && (is.null(names(settings)) || !all(names(settings) %in% names(defaults)))))
    abort_llw("Unknown temporal grouping settings.", "grouping")
  settings <- utils::modifyList(defaults[wanted], settings[intersect(names(settings), wanted)], keep.null = TRUE)
  number <- function(x, low, high, label) {
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < low || x > high)
      abort_llw(paste(label, "must be a finite number from", low, "to", high, "."), "grouping")
    as.numeric(x)
  }
  clock <- function(x) {
    if (is.character(x) && length(x) == 1L && !is.na(x) && grepl("^[0-9]{2}:[0-9]{2}$", x)) x <- paste0(x, ":00")
    preparation_clock_seconds(x)
    x
  }
  for (key in wanted) {
    x <- settings[[key]]
    if (!is.list(x) || !identical(sort(names(x)), sort(names(defaults[[key]]))))
      abort_llw(paste("Incomplete or unknown settings for", key, "."), "grouping")
    settings[[key]] <- switch(key,
      interval = {
        minutes <- number(x$minutes, 1, 1440, "Interval minutes")
        if (minutes != floor(minutes)) abort_llw("Interval minutes must be a whole number.", "grouping")
        list(minutes = minutes)
      },
      recording_day = list(start = clock(x$start)),
      clock_window = {
        start <- clock(x$start); end <- clock(x$end)
        if (start == end) abort_llw("Clock window start and end must differ.", "grouping")
        list(start = start, end = end)
      },
      solar = {
        optional <- function(value, limit, label)
          if (is.null(value) || (is.numeric(value) && length(value) == 1L && is.na(value))) NULL else number(value, -limit, limit, label)
        list(latitude = optional(x$latitude, 90, "Latitude"),
          longitude = optional(x$longitude, 180, "Longitude"),
          depression = number(x$depression, -90, 90, "Solar depression"))
      })
  }
  settings[wanted]
}

grouping_local_boundary <- function(dates, clock, zone) {
  wall <- as.POSIXct(paste(dates, clock), format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  boundary <- lubridate::force_tz(wall, tzone = zone, roll_dst = "NA")
  bad <- !is.na(dates) & is.na(boundary)
  if (any(bad)) abort_llw(paste0("The grouping boundary ", clock, " is ambiguous or does not exist on ",
    dates[which(bad)[[1L]]], " in ", zone, ". Choose an unambiguous clock or another calendar timezone."), "grouping")
  boundary
}

grouping_recording_identity <- function(data) {
  columns <- c("Id", intersect("llw_source_dataset_id", names(data)),
    if ("file_group_id" %in% names(data)) "file_group_id" else intersect("file.name", names(data)))
  values <- lapply(data[columns], as.character)
  if (any(vapply(values, function(x) any(is.na(x) | !nzchar(trimws(x))), logical(1))))
    abort_llw("Consecutive solar periods require known participant and recording identities. Use Day/night (solar) or resolve the missing identities first.", "grouping")
  # JSON tuple encoding avoids collisions when source labels contain separators.
  partition <- grouping_partition(as.data.frame(values, stringsAsFactors = FALSE), names(values))
  labels <- vapply(seq_len(nrow(partition$keys)), function(i)
    as.character(jsonlite::toJSON(unname(lapply(partition$keys, `[`, i)), auto_unbox = TRUE)), character(1))
  labels[partition$index]
}

grouping_solar_frame <- function(source, zone, settings, counter = FALSE) {
  n <- nrow(source$data)
  result <- data.frame(photoperiod = rep(NA_character_, n),
    photoperiod_counter = rep(NA_character_, n), stringsAsFactors = FALSE)
  if (!n) return(result)
  if (is.null(settings$latitude) || is.null(settings$longitude))
    abort_llw("Set both latitude and longitude for solar grouping. One coordinate pair applies to all observations.", "grouping")
  times <- source$data$Datetime
  dates <- as.Date(format(times, "%Y-%m-%d", tz = zone))
  known <- !is.na(dates)
  if (!any(known)) return(result)
  # A shared calendar can be far from the location's solar date. Include both
  # neighbouring dates on either side and assign by actual event instants.
  bounds <- range(dates[known]) + c(-2, 2)
  if (as.numeric(diff(bounds)) > 3660)
    abort_llw("Solar grouping spans more than ten years. Select a shorter date range before this grouping step.", "resource")
  calendar <- seq(bounds[[1L]], bounds[[2L]], by = "day")
  solar <- suppressWarnings(LightLogR::photoperiod(
    c(settings$latitude, settings$longitude), calendar, zone, settings$depression))
  valid <- is.finite(as.numeric(solar$dawn)) & is.finite(as.numeric(solar$dusk)) & solar$dawn < solar$dusk
  section <- cumsum(!valid)
  days <- which(valid)
  nights <- which(utils::head(valid, -1L) & utils::tail(valid, -1L) &
    utils::head(solar$dusk, -1L) < utils::tail(solar$dawn, -1L))
  periods <- data.frame(
    start = c(as.numeric(solar$dawn[days]), as.numeric(solar$dusk[nights])),
    end = c(as.numeric(solar$dusk[days]), as.numeric(solar$dawn[nights + 1L])),
    state = c(rep("Day", length(days)), rep("Night", length(nights))),
    physical = c(days * 2L, nights * 2L + 1L),
    section = c(section[days], section[nights]))
  periods <- periods[order(periods$start), , drop = FALSE]
  if (nrow(periods) > 1L && any(utils::head(periods$end, -1L) > utils::tail(periods$start, -1L)))
    abort_llw("The solar calculation returned overlapping periods. Choose another location or solar depression.", "grouping")
  at <- findInterval(as.numeric(times), periods$start)
  evaluable <- known & at > 0L
  rows <- which(evaluable)
  evaluable[rows] <- as.numeric(times[rows]) < periods$end[at[rows]]
  state <- rep("Unknown solar period", n)
  state[!known] <- NA_character_
  state[evaluable] <- periods$state[at[evaluable]]
  result$photoperiod <- state
  if (!counter) return(result)
  identity <- grouping_recording_identity(if (identical(source$timeline, "participant")) data.frame(Id = source$data$Id) else source$data)
  # Only adjacent valid solar dates define a night. Unknown spans split
  # numbering, including wholly unobserved spans between retained observations.
  rows <- which(evaluable)
  section_key <- paste(identity[rows], periods$section[at[rows]], sep = "\r")
  for (rows in split(rows, section_key)) {
    physical <- periods$physical[at[rows]]
    ordinal <- physical - min(physical) + 1
    start <- as.POSIXct(periods$start[at[rows]], origin = "1970-01-01", tz = zone)
    result$photoperiod_counter[rows] <- paste(identity[rows], format(start, "%Y-%m-%d %H:%M:%S %z", tz = zone),
      paste0("period ", ordinal), state[rows], sep = " \u00b7 ")
  }
  unknown <- which(known & !evaluable)
  result$photoperiod_counter[unknown] <- paste(identity[unknown], dates[unknown], "Unknown solar period", sep = " \u00b7 ")
  result
}

grouping_temporal_frame <- function(source, spec, date = NULL) {
  zone <- if (spec$timezone == "prepared") source$timezone else spec$timezone
  times <- source$data$Datetime
  if (is.null(date)) date <- as.Date(as.POSIXlt(times, tz = zone))
  n <- length(times)
  out <- data.frame(.row = seq_len(n))
  settings <- spec$temporal
  if ("interval" %in% spec$keys) {
    start <- grouping_local_boundary(date, "00:00:00", zone)
    end <- grouping_local_boundary(date + 1, "00:00:00", zone)
    seconds <- settings$interval$minutes * 60
    bin <- start + floor(as.numeric(difftime(times, start, units = "secs")) / seconds) * seconds
    stop <- pmin(bin + seconds, end)
    out$interval <- ifelse(is.na(times), NA_character_, paste(
      format(bin, "%Y-%m-%d %H:%M:%S %z", tz = zone),
      format(stop, "%H:%M:%S %z", tz = zone), sep = " / "))
  }
  if ("recording_day" %in% spec$keys) {
    clock <- settings$recording_day$start
    boundary <- grouping_local_boundary(date, clock, zone)
    anchored <- date - as.integer(times < boundary)
    grouping_local_boundary(anchored, clock, zone)
    grouping_local_boundary(anchored + 1, clock, zone)
    out$recording_day <- anchored
  }
  if ("clock_window" %in% spec$keys) {
    x <- settings$clock_window
    start <- grouping_local_boundary(date, x$start, zone)
    anchored <- date - as.integer(times < start)
    start <- grouping_local_boundary(anchored, x$start, zone)
    end_date <- anchored + as.integer(x$end < x$start)
    end <- grouping_local_boundary(end_date, x$end, zone)
    # Outside runs from this occurrence's end until the next start. Therefore
    # outside rows carry the same start-date anchor as the preceding inside run.
    inside <- times >= start & times < end
    outside <- which(!is.na(times) & !inside)
    grouping_local_boundary(anchored[outside] + 1, x$start, zone)
    out$clock_window <- ifelse(is.na(times), NA_character_, paste(anchored,
      paste(substr(x$start, 1, 5), substr(x$end, 1, 5), sep = "\u2013"),
      ifelse(inside, "Inside", "Outside"), sep = " \u00b7 "))
  }
  if (any(c("photoperiod", "photoperiod_counter") %in% spec$keys)) {
    solar <- grouping_solar_frame(source, zone, settings$solar, "photoperiod_counter" %in% spec$keys)
    out <- cbind(out, solar)
  }
  out[setdiff(names(out), ".row")]
}

grouping_temporal_description <- function(spec) {
  x <- spec$temporal
  c(if ("interval" %in% spec$keys) paste(x$interval$minutes, "elapsed-minute intervals from local midnight; last interval may be shorter."),
    if ("recording_day" %in% spec$keys) paste("Recording days start at", x$recording_day$start, "local time and use the start date."),
    if ("clock_window" %in% spec$keys) paste("Clock window", x$clock_window$start, "to", x$clock_window$end, "; both Inside and Outside are retained and use the preceding start date."),
    if (any(c("photoperiod", "photoperiod_counter") %in% spec$keys)) paste("Solar coordinates:", x$solar$latitude, ",", x$solar$longitude,
      "\u00b7 depression", x$solar$depression, "degrees below the horizon. One location applies to all rows."),
    if ("photoperiod_counter" %in% spec$keys) "Consecutive solar periods are numbered by participant in new analyses. Unknown dates have no ordinal and split numbering sections.")
}

# Reuse M7's source-qualified effective values. Only a complete, uniform pair
# may prefill a one-location grouping; mixed or missing sites require entry.
grouping_metadata_coordinates <- function(record) {
  context <- metadata_overlay_context(record)
  catalog <- context$catalog
  at <- which(catalog$table == "sites" & catalog$field %in% c("latitude", "longitude"))
  if (!length(at)) return(NULL)
  overlay <- metadata_overlay_upgrade(record$metadata_bundle$overlay, catalog)
  effective <- metadata_overlay_values(overlay, catalog, context)
  current <- effective$values
  # Legacy factual-only records have no indexed site values. Retain their
  # single source's coordinate pair only when no effective override exists.
  legacy <- record$factual_metadata[c("latitude", "longitude")]
  if (length(record$metadata_bundle$sources) == 1L && length(at) == 2L &&
      !any(effective$overridden[at]) && all(vapply(current[at], function(x) length(x) == 1L && is.na(x), logical(1))) &&
      length(legacy) == 2L && all(vapply(legacy, function(x) is.numeric(x) && length(x) == 1L && is.finite(x), logical(1))))
    return(legacy)
  sites <- split(at, metadata_overlay_row_key(catalog[at, ], c("source_scope", "dataset_id")))
  pairs <- lapply(sites, function(rows) {
    x <- current[rows]; names(x) <- catalog$field[rows]
    if (!setequal(names(x), c("latitude", "longitude")) || anyDuplicated(names(x)) ||
        !all(vapply(x, function(v) is.numeric(v) && length(v) == 1L && is.finite(v), logical(1)))) return(NULL)
    c(latitude = x$latitude, longitude = x$longitude)
  })
  if (any(vapply(pairs, is.null, logical(1)))) return(NULL)
  unique <- unique(do.call(rbind, pairs))
  if (nrow(unique) != 1L) return(NULL)
  as.list(stats::setNames(as.numeric(unique[1L, ]), c("latitude", "longitude")))
}
