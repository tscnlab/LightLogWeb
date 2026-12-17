# Both calculations take one eligible group of observed, one-minute readings.
# LightLogR's "above" includes equality. A duration need not be consecutive.
minutes_at_level <- function(data, lux) {
  elapsed <- LightLogR::duration_above_threshold(
    data$reading, data$Datetime, comparison = "above", threshold = lux, epoch = "1 min"
  )
  as.numeric(elapsed, units = "minutes")
}

level_for_hours <- function(data, hours) {
  LightLogR::threshold_for_duration(
    data$reading, data$Datetime, duration = paste(hours, "hours"),
    comparison = "above", epoch = "1 min"
  )
}

metric_catalogue <- list(
  minutes = list(public = "duration_above_threshold", parameter = "threshold",
                 setting_unit = "lx", unit = "min", calculate = minutes_at_level),
  level = list(public = "threshold_for_duration", parameter = "duration",
               setting_unit = "h", unit = "lx", calculate = level_for_hours)
)

metric_instance <- function(id, label, setting, pooled = FALSE) {
  if (is.null(setting)) setting <- NA_real_
  key <- if (id == "C") "level" else "minutes"
  entry <- metric_catalogue[[key]]
  data.frame(instance = id, label = trimws(label), metric = key, function_name = entry$public,
             parameter = entry$parameter, setting = setting, setting_unit = entry$setting_unit,
             unit = entry$unit, pooled = pooled)
}

metric_validation <- function(basis, variable, specs) {
  if (!nrow(basis$frame)) return("No rows remain. In Prepare, choose a recording and apply it.")
  if (length(variable) != 1L || !variable %in% names(measurements) || !isTRUE(basis$valid_lux[[variable]]))
    return("Choose a measurement with a confirmed lux unit.")
  if (!nrow(specs)) return("Select at least one question to calculate.")
  if (anyNA(specs$label) || any(!nzchar(specs$label) | nchar(specs$label) > 32) ||
      anyDuplicated(tolower(specs$label)))
    return("Give each selected result a different name of 1 to 32 characters under Labels and grouping.")
  for (i in seq_len(nrow(specs))) {
    x <- specs$setting[i]
    if (specs$metric[i] == "minutes") {
      if (!is.finite(x) || x < 0 || x > 1000000 || x != round(x, 2))
        return(paste("Enter 0 to 1,000,000 lx with up to two decimals for level", specs$instance[i]))
    } else if (!is.finite(x) || x < 1 || x > 24 || x != floor(x)) {
      return("Enter a whole number of hours from 1 to 24.")
    }
  }
  NULL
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

check_dates <- function(data, minimum) {
  checked <- capture_metric(
    data |>
      dplyr::arrange(Id, Datetime) |>
      dplyr::group_by(Id, date) |>
      LightLogR::remove_partial_data(reading, threshold.missing = (100 - minimum) / 100,
                                    handle.gaps = TRUE, show.result = TRUE) |>
      dplyr::ungroup()
  )
  failed <- inherits(checked$value, "error")
  # Repeat a noisy batch one day at a time so only the affected groups
  # inherit a package condition. The ordinary path makes one public call.
  if (failed || nzchar(checked$notes)) {
    parts <- dplyr::group_split(data, Id, date)
    if (length(parts) > 1L)
      return(dplyr::bind_rows(lapply(parts, check_dates, minimum = minimum)))
  }
  if (failed) {
    return(data.frame(Id = data$Id[1], date = data$date[1], interval_sec = NA_real_,
      total_sec = NA_real_, recorded_sec = NA_real_, excluded = TRUE,
      coverage_failed = TRUE, diagnostic = conditionMessage(checked$value)))
  }
  checked$value |>
    dplyr::transmute(Id, date, interval_sec = as.numeric(interval), total_sec = as.numeric(total),
                     recorded_sec = as.numeric(duration), excluded = marked.for.removal,
                     coverage_failed = FALSE, diagnostic = checked$notes)
}

metric_coverage <- function(basis, variable) {
  data <- basis$source$data
  value <- data[[variable]]
  value[is.na(data$is.implicit) | data$is.implicit | !is.finite(value)] <- NA_real_
  observations <- data.frame(Id = basis$frame$participant, date = basis$frame$local_date,
                             Datetime = data$Datetime, reading = value, file = data$file.name)
  # These specific calendar dates have 24 hours. The public coverage call
  # checks the complete day, including time outside the supplied excerpt.
  days <- observations |>
    dplyr::summarise(
      invalid = anyNA(Id) || anyNA(Datetime) || anyDuplicated(Datetime) > 0 ||
        any(as.numeric(Datetime) %% 60 != 0) || !any(diff(sort(as.numeric(Datetime))) == 60),
      measured = sum(is.finite(reading)), .by = c(Id, date))
  days$pass <- FALSE
  days$diagnostic <- ""
  days$coverage_failed <- FALSE
  good <- days[!days$invalid, c("Id", "date"), drop = FALSE]
  valid <- dplyr::semi_join(observations, good, by = c("Id", "date"))
  if (nrow(valid)) {
    checked <- check_dates(valid, basis$minimum)
    matched <- dplyr::left_join(days[c("Id", "date")], checked, by = c("Id", "date"), relationship = "one-to-one")
    days$invalid <- days$invalid | is.na(matched$interval_sec) |
      matched$interval_sec != 60 | matched$total_sec != 86400 | matched$recorded_sec != days$measured * 60
    days$pass <- !days$invalid & !matched$excluded & days$measured > 0
    days$diagnostic <- dplyr::coalesce(matched$diagnostic, "")
    days$coverage_failed <- dplyr::coalesce(matched$coverage_failed, FALSE)
  }
  dplyr::left_join(observations, days, by = c("Id", "date"), relationship = "many-to-one")
}

metric_cell <- function(rows, spec, minimum) {
  days <- dplyr::distinct(rows, Id, date, measured, invalid, pass)
  usable <- rows[rows$pass & is.finite(rows$reading), , drop = FALSE]
  observed <- nrow(usable)
  count <- sum(days$pass)
  person <- unique(rows$Id)
  where <- if (length(person) == 1L) person else "Multiple people"
  period <- paste(format(range(rows$date), "%d %b %Y") |> unique(), collapse = " to ")
  window <- if (nrow(days) == 1L && nrow(rows) < 1440 && !days$invalid)
    paste(format(min(rows$Datetime), "%H:%M"), "to",
      if (format(max(rows$Datetime), "%H:%M") == "23:59") "midnight" else format(max(rows$Datetime) + 60, "%H:%M")) else ""
  result <- data.frame(person = where, period = period, window = window, days = nrow(days), included = count,
    recorded = sum(days$measured), used = observed, value = NA_real_,
    status = "Unavailable", reason = "", diagnostic = paste(unique(rows$diagnostic), collapse = "\n"))
  if (length(person) != 1L || length(unique(rows$file)) != 1L) {
    result$reason <- "Needs one recording. Use applied groups or select one person in Prepare."
  } else if (any(rows$coverage_failed)) {
    result$status <- "Failed"
    result$reason <- "LightLogR could not check daily coverage. Inspect the recording in Prepare."
  } else if (any(days$invalid)) {
    result$reason <- "Check for missing, duplicate or off-minute timestamps and confirm the one-minute cadence."
  } else if (!sum(days$measured)) {
    result$reason <- "No usable readings for this measurement."
  } else if (!count) {
    result$status <- "Excluded"
    result$reason <- paste0("Below the ", minimum, "% daily minimum.")
  } else if (spec$metric == "level" && observed < spec$setting * 60) {
    result$status <- "Insufficient"
    result$reason <- paste0(spec$setting, " h needed, ", format_minutes(observed), " usable.")
  } else {
    entry <- metric_catalogue[[spec$metric]]
    call <- capture_metric(entry$calculate(usable, spec$setting))
    notes <- c(result$diagnostic, call$notes)
    result$diagnostic <- paste(notes[nzchar(notes)], collapse = "\n")
    if (inherits(call$value, "error")) {
      result$status <- "Failed"
      result$reason <- paste("LightLogR could not calculate this result.", conditionMessage(call$value))
    } else if (length(call$value) != 1L || !is.finite(call$value)) {
      result$reason <- "LightLogR returned no finite value for this group."
    } else {
      result$value <- call$value
      result$status <- if (observed == 1440 * nrow(days)) "Complete" else "Observed only"
      if (count < nrow(days)) result$reason <- paste0(format_minutes(observed), " used after coverage exclusions.")
      if (spec$metric == "level" && call$value == 0)
        result$reason <- trimws(paste(result$reason, "No positive level was reached for", spec$setting, "h in total."))
    }
  }
  cbind(spec, result)
}

format_minutes <- function(minutes) {
  ifelse(minutes %% 60 == 0, paste(minutes / 60, "h"), paste(minutes, "min"))
}

run_metrics <- function(basis, variable, specs) {
  problem <- metric_validation(basis, variable, specs)
  if (!is.null(problem)) stop(problem)
  readings <- metric_coverage(basis, variable)
  parts <- lapply(seq_len(nrow(specs)), function(i) {
    spec <- specs[i, , drop = FALSE]
    definition <- resolve_metric_grouping(basis$main, ungrouped = spec$pooled)
    spec$grouping <- if (length(definition$keys)) paste(grouping_keys()[definition$keys],
      collapse = " + ") else "Pooled"
    spec$group_ref <- grouping_reference(basis$source, definition)
    groups <- grouping_partition(basis$frame, definition$keys)
    dplyr::bind_rows(lapply(groups$rows, function(index) {
      metric_cell(readings[index, ], spec, basis$minimum)
    }))
  })
  list(variable = variable, specs = specs, revision = basis$revision, main = basis$main,
       binding = basis$source$binding, zone = basis$source$timezone, minimum = basis$minimum,
       version = as.character(utils::packageVersion("LightLogR")),
       coverage = dplyr::distinct(readings, Id, date, measured, pass, invalid),
       results = dplyr::bind_rows(parts))
}
