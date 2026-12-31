# Response cards always work on the two prepared channels at their recorded
# times. A lookup joined by keys can repeat a daily value at every timestamp.
response_channels <- function(record, variables, metadata = NULL) {
  lineage <- preparation_variable_lineage(record$recipe)
  if (is.null(metadata)) metadata <- lapply(variables, function(v) dashboard_variable_metadata(record, v))
  stats::setNames(lapply(seq_along(variables), function(i) {
    key <- variables[i]
    origin <- lineage[[key]]
    first <- origin$history[[1L]]
    flags <- first$arguments
    source <- origin$source %||% key
    text <- tolower(gsub("_", " ", paste(source, key, metadata[[i]]$label), fixed = TRUE))
    role <- if (grepl("\\bmedi\\b|melanopic (equivalent daylight illuminance|edi)", text)) "medi" else
      if (source == "LIGHT" || grepl("photopic illuminance", text)) "lux" else
      if (grepl("(rhodopic|cyanopic|chloropic|erythropic|[sml]-cone)", text)) "other" else ""
    issue <- if (identical(first$type, "add_metadata") || identical(first$type, "add_photoperiod") ||
        (identical(first$type, "match_table") && is.null(flags$point)))
      "needs a timestamped measurement. Use Align measurements in Prepare." else
      if (isTRUE(flags$point$reuse))
        "allows source reuse. Align without reuse at the common sampling interval." else ""
    list(role = role, issue = issue, clock = point_clock_note(record$recipe, origin))
  }), variables)
}

response_inputs <- function(basis, s) {
  columns <- c(s$numerator, s$denominator)
  roles <- c("melanopic EDI", "photopic illuminance")
  if (length(columns) != 2L || anyNA(columns))
    return("Choose melanopic EDI and photopic illuminance in lux.")
  if (nzchar(columns[1L]) && columns[1L] == columns[2L])
    return("Choose two different measurements for melanopic EDI and photopic illuminance.")
  for (j in 1:2) {
    key <- columns[j]
    if (!nzchar(key) || !key %in% names(basis$variables))
      return(paste0("Choose ", roles[j], " in lx", if (nzchar(key)) paste0(" (", key, " is unavailable)"),
        ". If missing, align a timestamped source in Prepare."))
    unit <- basis$units[[key]]
    if (!identical(unit, "lx")) return(paste0(key, " has ", unit,
      ". ", roles[j], " needs lx. Check the unit in Metadata."))
    origin <- basis$response_channels[[key]]
    if (isTRUE(nzchar(origin$issue))) return(paste(key, origin$issue))
    if (isTRUE(nzchar(origin$role)) && origin$role != c("medi", "lux")[j])
      return(paste0("Check ", key, ". Choose ", roles[j], " for this input."))
  }
  if (s$metric == "nvrc") {
    if (!grepl("^([01][0-9]|2[0-3]):[0-5][0-9]$", s$sleep_onset))
      return("Enter habitual sleep onset in local time (HH:MM). The recording start does not set it.")
    if (s$field != "peak" && !nzchar(s$reference_day))
      return("Choose a reference date for this comparison. Both dates need complete paired readings.")
  }
  NULL
}

response_setting <- function(s) {
  history <- if (s$across_days) "Continue across days" else "Restart at midnight"
  if (s$metric == "nvrd") return(paste("Cumulative nvRD", history, sep = " \u00b7 "))
  paste0(history, " \u00b7 ", field_name(response_fields, s$field), " \u00b7 sleep onset ",
    if (nzchar(s$sleep_onset)) s$sleep_onset else "needed",
    if (s$field != "peak") paste0(" \u00b7 reference ",
      if (nzchar(s$reference_day)) s$reference_day else "needed"))
}

response_measurement <- function(s) {
  paste(if (nzchar(s$numerator)) s$numerator else "Melanopic EDI needed",
        if (nzchar(s$denominator)) s$denominator else "Illuminance needed", sep = " + ")
}

# Join a reference only within the same recording and clock phase. A
# missing match stays missing, including after a filter or a device change.
response_rows <- function(basis, s) {
  data <- basis$source$data
  empty <- rep(NA_real_, nrow(data))
  medi <- data[[s$numerator]] %||% empty
  lux <- data[[s$denominator]] %||% empty
  bad <- !is.finite(medi) | !is.finite(lux) | medi < 0 | lux < 0
  paired <- medi
  paired[bad] <- NA_real_
  rows <- metric_coverage(basis, s$numerator, paired, s$denominator)
  rows$photopic <- lux
  rows$bad_medi <- !is.finite(medi) | medi < 0
  rows$bad_lux <- !is.finite(lux) | lux < 0
  if (s$metric == "nvrc" && s$field != "peak" && nzchar(s$reference_day)) {
    dates <- unique(rows$date)
    midnight <- as.POSIXct(paste(dates, "00:00:00"), tz = basis$zone)
    day <- match(rows$date, dates)
    ref <- which(day == match(s$reference_day, as.character(dates)) & rows$pass &
        !rows$invalid & is.finite(rows$reading))
    clock <- as.numeric(rows$Datetime) - as.numeric(midnight)[day]
    key <- data.frame(id = rows$Id, recording = rows$file, clock = clock, epoch = rows$epoch)
    at <- dplyr::left_join(key, cbind(key[ref, , drop = FALSE], ref = ref),
      by = c("id","recording","clock","epoch"), relationship = "many-to-one")$ref
    rows$ref_at <- at
    rows$ref_index <- rows$index[at]
    rows$ref_medi <- rows$reading[at]
    rows$ref_lux <- rows$photopic[at]
  }
  rows
}

response_day_issue <- function(rows, s) {
  if (length(unique(rows$date)) != 1L || !s$daily)
    return("Use daily grouping. Each response starts on a single local date.")
  if (any(rows$invalid)) return("Check the sampling interval and local date length in Prepare.")
  if (length(unique(rows$file)) != 1L || length(unique(rows$Id)) != 1L)
    return("Use one recording per participant and date.")
  if (!whole_intervals(86400, rows$epoch[1L]))
    return("The sampling interval must divide the 24-hour day evenly.")
  if (any(rows$bad_medi | rows$bad_lux)) {
    note <- c(if (any(rows$bad_medi)) paste(s$numerator, sum(rows$bad_medi)),
              if (any(rows$bad_lux)) paste(s$denominator, sum(rows$bad_lux)))
    return(paste0("Missing or negative values (", paste(note, collapse = ", "),
      "). Both channels need every scheduled reading."))
  }
  if (!all(rows$pass) || any(!is.finite(rows$reading)) || nrow(rows) != rows$expected[1L])
    return("Needs a full day of paired readings. Check gaps, filters and grouping in Prepare.")
  if (!is.null(rows$response) && any(!is.finite(rows$response)))
    return("The model needs one uninterrupted run for this day. Check the recording and sampling interval.")
  if (s$metric == "nvrc" && s$field != "peak") {
    if (as.character(rows$date[1L]) == s$reference_day)
      return("Reference date. Other complete days are compared with this one.")
    if (is.null(rows$ref_medi) || any(!is.finite(rows$ref_medi) | !is.finite(rows$ref_lux)) ||
        any(!is.finite(rows$ref_response)))
      return(paste("Reference", s$reference_day, "needs a full day from this recording on the same clock."))
  }
  NULL
}

# Calculate once on each uninterrupted run. A partial day can supply real
# history even when it cannot supply a daily result. Do not feed a missing
# value to LightLogR, which would turn it into zero.
response_curve <- function(data, card) {
  epoch <- lubridate::dseconds(data$epoch[1])
  if (card$metric == "nvrd")
    return(LightLogR::nvRD(data$reading, data$photopic, data$Datetime, epoch = epoch))
  midnight <- as.POSIXct(paste(data$date[1], "00:00:00"), tz = lubridate::tz(data$Datetime))
  clock <- lubridate::dseconds(as.numeric(data$Datetime) - as.numeric(midnight))
  hhmm <- as.numeric(strsplit(card$sleep_onset, ":", fixed = TRUE)[[1]])
  onset <- lubridate::dhours(hhmm[1]) + lubridate::dminutes(hhmm[2])
  LightLogR::nvRC(data$reading, data$photopic, clock, epoch = epoch, sleep.onset = onset)
}

response_series <- function(rows, card, partition, curve) {
  # The scope key distinguishes applied groups without the reporting date.
  scope <- rep(NA_character_, nrow(rows))
  scope[unlist(partition$rows, use.names = FALSE)] <- rep(partition$scope, lengths(partition$rows))
  ok <- is.finite(rows$reading) & !rows$invalid & !rows$coverage_failed & !is.na(scope)
  same <- function(x) x == dplyr::lag(x)
  dt <- as.numeric(rows$Datetime)
  linked <- ok & dplyr::lag(ok, default = FALSE) & same(rows$Id) & same(rows$file) &
    same(scope) & same(rows$epoch) & same(format(rows$Datetime, "%z")) &
    abs(dt - dplyr::lag(dt) - rows$epoch) <= metric_time_tolerance(dt)
  if (!card$across_days) linked <- linked & same(rows$date)
  segment <- cumsum(!linked | is.na(linked))
  response <- rep(NA_real_, nrow(rows))
  first <- rep(NA_integer_, nrow(rows))
  notes <- rows$diagnostic
  for (i in split(which(ok), segment[ok])) {
    if (length(i) * rows$epoch[i[1]] < 86400 - 1e-7 || !any(rows$pass[i])) next
    run <- capture_metric(curve(rows[i, , drop = FALSE], card))
    failed <- inherits(run$value, "error")
    if (failed || nzchar(run$notes))
      notes[i] <- trimws(paste(notes[i], run$notes, if (failed) conditionMessage(run$value) else ""))
    if (failed || length(run$value) != length(i) || any(!is.finite(run$value))) next
    response[i] <- run$value
    first[i] <- i[1]
  }
  rows$diagnostic <- notes
  rows$response <- response
  rows$history_start <- rows$Datetime[first]
  rows$history_index <- rows$index[first]
  if (!is.null(rows$ref_at)) {
    rows$ref_response <- response[rows$ref_at]
    rows$ref_start <- rows$history_start[rows$ref_at]
    rows$ref_first <- rows$history_index[rows$ref_at]
  }
  rows
}

# These summaries also supply the visible calculation in R and Quarto.
direct_response <- function(data, card) {
  epoch <- lubridate::dseconds(data$epoch[1])
  total <- LightLogR::nvRD_cumulative_response(data$response, data$Datetime, epoch = epoch)
  list(value = total, related = list(time = data$Datetime, response = data$response,
    start = data$history_start[1], first_index = data$history_index[1]))
}

circadian_response <- function(data, card) {
  observed <- data$response
  detail <- list(time = data$Datetime, response = observed,
    start = data$history_start[1], first_index = data$history_index[1])
  if (card$field == "peak") return(list(value = max(observed), related = detail))
  reference <- data$ref_response
  detail$reference <- reference
  detail$reference_index <- data$ref_index
  detail$reference_start <- data$ref_start[1]
  detail$reference_first <- data$ref_first[1]
  detail$comparison <- c(
    disturbance = LightLogR::nvRC_circadianDisturbance(observed, reference),
    bias = LightLogR::nvRC_circadianBias(observed, reference),
    amplitude = LightLogR::nvRC_relativeAmplitudeError(observed, reference)
  )
  list(value = unname(detail$comparison[[card$field]]), related = detail)
}
