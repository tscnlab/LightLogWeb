# Science for a single eligible group. All decisions about the rows and
# eligibility are made before calling these public functions.
scalar_value <- function(data, s) {
  level <- s$setting
  threshold <- if (s$comparison == "between") c(level, s$upper) else level
  direction <- if (s$comparison == "below") "below" else "above"
  light <- data$reading
  time <- data$Datetime
  switch(s$metric,
    pulse = , episode = , ema = , cross = trace_value(data, s),
    minutes = as.numeric(LightLogR::duration_above_threshold(
      light, time, direction, threshold, epoch = "1 min"), units = "minutes"),
    level = LightLogR::threshold_for_duration(
      light, time, paste(level, "hours"), direction, epoch = "1 min"),
    first = , mean = , last = as.numeric(LightLogR::timing_above_threshold(
      light, time, direction, threshold)[[s$metric]]),
    spell = as.numeric(LightLogR::period_above_threshold(
      light, time, direction, threshold, epoch = "1 min"), units = "minutes"),
    half = as.numeric(LightLogR::midpointCE(light, time)),
    centroid = as.numeric(LightLogR::centroidLE(light, time,
      bin.size = if (level > 1) paste(level, "minutes") else NULL)),
    window = {
      levels <- if (s$light_scale == "log") LightLogR::log_zero_inflated(light) else light
      interval <- LightLogR::bright_dark_period(levels, time, s$period_type,
        paste(level, "hours"), epoch = "1 min", loop = s$wrap)
      if (s$light_scale == "log") interval$mean <- LightLogR::exp_zero_inflated(interval$mean)
      list(value = as.numeric(interval[[s$field]]), related = interval)
    },
    barroso = {
      fields <- LightLogR::barroso_lighting_metrics(light, time, epoch = "1 min")
      fields$bright_cluster <- as.numeric(fields$bright_cluster, units = "minutes")
      fields$dark_cluster <- as.numeric(fields$dark_cluster, units = "minutes")
      list(value = fields[[s$field]], related = fields)
    },
    stability = LightLogR::interdaily_stability(light, time),
    variability = LightLogR::intradaily_variability(light, time),
    dose = LightLogR::dose(light, time, epoch = "1 min"),
    disparity = LightLogR::disparity_index(light),
    recorded = {
      times <- LightLogR::durations(dplyr::group_by(data, Id), reading, Datetime)
      sum(as.numeric(times$duration, units = "minutes"))
    },
    mder = stats::median(data$ratio, na.rm = TRUE))
}

# CIE TN 015:2023, Table 2. The two quantities are already aligned on
# each original row. Only the card's explicitly named summary is a median.
minute_mder <- function(medi, photopic) {
  ratio <- rep(NA_real_, length(medi))
  defined <- is.finite(medi) & medi >= 0 & is.finite(photopic) & photopic > 0
  ratio[defined] <- medi[defined] / photopic[defined]
  ratio
}

card_spec <- function(id, key, label, setting, variable, group, shared_variable, shared_group,
                      numerator = "", denominator = "", comparison = "above", upper = NA_real_,
                      field = NULL, period_type = "brightest", light_scale = "raw", wrap = FALSE,
                      min_length = 2, max_break = if (key == "pulse") 8 else 0, break_percent = 25,
                      across_days = FALSE) {
  paired <- key == "mder"
  entry <- card_type(key)
  inherited <- group == "shared"
  resolved <- if (inherited) shared_group else group
  if (!length(entry$modes)) comparison <- "none"
  field <- field %||% if (length(entry$outputs)) unname(entry$outputs[1]) else ""
  unit <- switch(key, window = if (field == "mean") "lx" else "local time",
                 pulse = unname(pulse_units[field]), barroso = unname(barroso_units[field]), entry$unit)
  event <- key %in% c("pulse", "episode")
  # Shiny can send whole numbers as integers. Keep the saved input types
  # stable when a decimal setting or a fixed numeric default joins the set.
  data.frame(instance = id, label = trimws(label), automatic = !nzchar(trimws(label)),
    metric = key, function_name = entry$public, registry = card_registry_version,
    parameter = entry$parameter, setting = as.double(setting), setting_unit = entry$setting_unit, shape = entry$shape,
    min_length = if (event) as.double(min_length) else NA_real_, max_break = if (event) as.double(max_break) else NA_real_,
    break_percent = if (key == "pulse") as.double(break_percent) else NA_real_,
    comparison = comparison, upper = if (comparison == "between") as.double(upper) else NA_real_,
    field = field, period_type = if (key == "window") period_type else "",
    light_scale = if (key == "window") light_scale else "", wrap = key == "window" && wrap,
    unit = unit, pooled = resolved == "pool", group_mode = resolved, group_source = group,
    across_days = key %in% trace_metrics && resolved == "default" && isTRUE(across_days),
    source = if (paired) "pair" else variable,
    variable = if (paired) "MDER" else if (variable == "shared") shared_variable else variable,
    numerator = numerator, denominator = denominator)
}

card_problem <- function(basis, specs) {
  if (!nrow(basis$frame)) return("No rows remain. In Prepare, choose a recording and apply it.")
  if (!nrow(specs)) return("Add a metric to start a calculation.")
  if (anyNA(specs$label) || any(!nzchar(specs$label)) ||
      any(!specs$automatic & nchar(specs$label) > 32) || anyDuplicated(tolower(specs$label))) {
    return("Use a different name of up to 32 characters for each card. Clear a name to use its automatic label.")
  }
  valid_lux <- function(x) is.finite(x) && x >= 0 && x <= 1e6 && x == round(x, 2)
  for (i in seq_len(nrow(specs))) {
    s <- specs[i, ]
    x <- s$setting
    at <- paste(s$instance, s$label)
    entry <- card_type(s$metric)
    if (length(entry$modes) && !s$comparison %in% entry$modes)
      return(paste(at, "needs a valid comparison."))
    if (s$metric == "ema" && !x %in% 1:1440)
      return(paste(at, "needs a half-life of 1 to 1,440 whole minutes."))
    if (s$metric %in% c("pulse", "episode") && !s$min_length %in% 1:1440)
      return(paste(at, "needs a minimum length of 1 to 1,440 whole minutes."))
    if (s$metric %in% c("pulse", "episode") && !s$max_break %in% 0:1440)
      return(paste(at, "needs a maximum break of 0 to 1,440 whole minutes."))
    if (s$metric == "pulse" && !s$break_percent %in% 0:100)
      return(paste(at, "needs a whole interruption percentage from 0 to 100."))
    if (length(entry$outputs) && !s$field %in% entry$outputs)
      return(paste(at, "needs a valid result field."))
    if (s$metric == "window" && (!is.finite(x) || x < 1 || x > 23 || x != floor(x)))
      return(paste(at, "needs a whole number of hours from 1 to 23."))
    if (s$metric == "window" && (!s$period_type %in% c("brightest", "darkest") ||
        !s$light_scale %in% c("raw", "log") || is.na(s$wrap)))
      return(paste(at, "needs a window type, a scale and a midnight rule."))
    if (s$metric == "centroid" && !x %in% c(1, 15, 30, 60))
      return(paste(at, "needs the original minutes or a 15, 30 or 60 minute bin."))
    if (s$metric == "level" && (!is.finite(x) || x < 1 || x > 24 || x != floor(x)))
      return(paste(at, "needs a whole number of hours from 1 to 24."))
    if (s$parameter == "threshold" && !valid_lux(x))
      return(paste(at, "needs a threshold from 0 to 1,000,000 lx with up to two decimals."))
    if (s$comparison == "between" && (!valid_lux(s$upper) || s$upper <= x))
      return(paste(at, "needs an upper level greater than the lower level, up to 1,000,000 lx with two decimals at most."))
  }
  NULL
}

input_problem <- function(basis, spec) {
  if (spec$metric == "mder") {
    if (spec$numerator != "MEDI" || spec$denominator != "LIGHT")
      return("Choose melanopic EDI and photopic illuminance on the MDER card.")
    if (!isTRUE(all(basis$valid_lux[c("MEDI", "LIGHT")])))
      return("Both MDER inputs need verified roles and lux units.")
  } else if (!isTRUE(basis$valid_lux[[spec$variable]])) {
    return("Choose a prepared measurement in lux.")
  }
  NULL
}

paired_minutes <- function(basis, assigned) {
  data <- basis$source$data
  # Coverage concerns recorded pairs, including valid zeros. The definition
  # of a ratio is a separate test and does not change Dashboard coverage.
  bad <- !is.finite(data$LIGHT) | data$LIGHT < 0 | !is.finite(data$MEDI) | data$MEDI < 0
  basis$source$data$MEDI[bad] <- NA_real_
  rows <- metric_coverage(basis, "MEDI")
  rows$photopic <- data$LIGHT
  rows$ratio <- if (assigned) minute_mder(rows$reading, rows$photopic) else NA_real_
  rows
}

# These recordings use complete 24-hour days without a clock change.
# Keep that restriction explicit until the full app supplies a day calendar.
cycle_problem <- function(data, steps, scope) {
  time <- data$Datetime
  if (length(unique(format(time, "%z"))) != 1L)
    return("The local clock changes in this period. Choose days with one UTC offset.")
  if (any(steps != 60))
    return("Needs consecutive complete days. A gap or an excluded day interrupts the recording.")
  starts <- seq.int(1L, nrow(data), by = 1440L)
  if (any(format(time[starts], "%H:%M:%S") != "00:00:00") ||
      any(format(time[starts], "%Y-%m-%d") != as.character(data$date[starts])))
    return("Needs complete local days from midnight, with one reading every minute.")
  if (scope == "rhythm") {
    hourly <- colMeans(matrix(data$reading, nrow = 60L))
    if (diff(range(hourly)) == 0) return("All hourly means are equal. The index needs variation.")
  }
  NULL
}

card_cell <- function(rows, spec, minimum, input_error, calculate = scalar_value) {
  days <- dplyr::distinct(rows, Id, date, measured, invalid, pass)
  valid <- rows[rows$pass & is.finite(rows$reading), , drop = FALSE]
  n <- nrow(valid)
  entry <- card_type(spec$metric)
  person <- unique(rows$Id)
  period <- paste(unique(format(range(rows$date), "%d %b %Y")), collapse = " to ")
  window <- if (nrow(days) == 1L && nrow(rows) < 1440 && !days$invalid)
    paste(format(min(rows$Datetime), "%H:%M"), "to",
      if (format(max(rows$Datetime), "%H:%M") == "23:59") "midnight" else format(max(rows$Datetime) + 60, "%H:%M")) else ""
  multi <- length(person) > 1L
  if (multi && spec$unit == "min") spec$unit <- "person-min"
  cell <- cbind(spec, data.frame(
    person = if (multi) paste(length(person), "people") else person, n_people = length(person), period = period, window = window,
    group_key = paste(sort(unique(paste(days$Id, days$date, sep = "/"))), collapse = "|"),
    eligible_dates = paste(sort(paste(days$Id[days$pass], days$date[days$pass], sep = "/")), collapse = "|"),
    days = nrow(days), included = sum(days$pass), recorded = sum(days$measured),
    # A single date keeps its coverage flag even when excluded. For a
    # multi-date result distinguish shortened input from omitted dates.
    partial_input = if (nrow(days) == 1L) days$measured < 1440 else any(days$pass & days$measured < 1440),
    used = n, value = NA_real_, status = "Unavailable", reason = "",
    diagnostic = paste(unique(rows$diagnostic), collapse = "\n")))
  cell$related <- list(NULL)
  unavailable <- function(reason, status = "Unavailable") {
    cell$status <- status
    cell$reason <- reason
    cell
  }
  if (!is.null(input_error)) {
    cell$recorded <- NA_real_
    cell$included <- cell$used <- 0L
    return(unavailable(input_error))
  }
  if (multi && !entry$pool_people)
    return(unavailable("Needs a single recording. Choose daily or strict groups, or prepare one person."))
  if (any(vapply(split(rows$file, rows$Id), function(x) length(unique(x)) != 1L, logical(1))))
    return(unavailable("Choose one recording per person."))
  if (any(rows$coverage_failed))
    return(unavailable("LightLogR could not check daily coverage. Inspect the recording in Prepare.", "Failed"))
  if (any(days$invalid))
    return(unavailable("Check for duplicate or off-minute timestamps and confirm the one-minute cadence."))
  if (!cell$recorded) return(unavailable("No usable readings for this measurement."))
  if (!cell$included) return(unavailable(paste0("Below the ", minimum, "% daily minimum."), "Excluded"))
  if (spec$metric %in% trace_metrics) {
    problem <- trace_problem(rows, days, spec, n)
    if (!is.null(problem)) return(unavailable(problem, "Insufficient"))
  }
  if (entry$scope == "whole_day") {
    if (nrow(days) != 1L) return(unavailable("Needs one local day per group. Choose default grouping."))
    if (n != 1440L)
      return(unavailable(paste0("Needs a complete day. ", format_minutes(n), " recorded."), "Insufficient"))
  }
  if (entry$scope == "rhythm") {
    if (cell$included < 2L)
      return(unavailable("Needs at least two consecutive complete days per person. Use default grouping.", "Insufficient"))
    if (any(days$measured[days$pass] != 1440L)) {
      # Preserve the package's own missing-hour warning for diagnosis.
      # Its numerical estimate on an incomplete cycle is never reported.
      diagnostic <- capture_metric(scalar_value(valid, spec))$notes
      cell$diagnostic <- trimws(paste(cell$diagnostic, diagnostic))
      return(unavailable(paste("A day passed coverage with missing minutes.",
        "Try 100% in Dashboard to keep only complete days."), "Insufficient"))
    }
  }
  if (spec$metric == "level" && n < spec$setting * 60)
    return(unavailable(paste0(spec$setting, if (multi) " person-hours needed, " else " h needed, ", format_minutes(n), " usable."), "Insufficient"))
  if (n < entry$minimum)
    return(unavailable(paste("Needs at least", entry$minimum, "usable minutes."), "Insufficient"))
  intervals <- lapply(split(as.numeric(valid$Datetime), valid$Id), diff)
  steps <- unlist(intervals, use.names = FALSE)
  if (any(steps <= 0)) return(unavailable("The readings must be in chronological order."))
  if (entry$scope != "daily") {
    problem <- cycle_problem(valid, steps, entry$scope)
    if (!is.null(problem)) return(unavailable(problem))
    if (spec$metric %in% c("half", "centroid") && !any(valid$reading > 0))
      return(unavailable("All readings were zero. There is no exposure to locate in time."))
  }
  if (entry$consecutive && any(steps != 60))
    return(unavailable("Needs consecutive one-minute readings. Check for gaps or use daily groups."))
  if (spec$metric == "recorded" && any(vapply(intervals, function(gaps) sum(gaps == 60) <= sum(gaps != 60), logical(1))))
    return(unavailable("Cannot confirm a dominant one-minute interval among the usable readings."))
  if (spec$metric == "mder") {
    cell$used <- sum(is.finite(valid$ratio))
    if (!cell$used) return(unavailable("Photopic illuminance was zero for every eligible minute. MDER is undefined."))
  }

  result <- capture_metric(calculate(valid, spec))
  notes <- c(cell$diagnostic, result$notes)
  cell$diagnostic <- paste(notes[nzchar(notes)], collapse = "\n")
  if (inherits(result$value, "error"))
    return(unavailable(paste("Calculation failed.", conditionMessage(result$value)), "Failed"))
  if (is.list(result$value) && (length(entry$outputs) || spec$metric %in% trace_metrics)) {
    cell$related <- list(result$value$related)
    result$value <- result$value$value
  }
  if (spec$metric == "pulse" && cell$related[[1]]$pulse$n == 0L && spec$field != "n")
    return(unavailable("No pulses in the observed minutes. Only the count is defined.", "No match"))
  if (spec$metric != "ema" && (length(result$value) != 1L || !is.finite(result$value))) {
    if (spec$field == "circadian_variation" && !any(valid$reading > 0))
      return(unavailable("Circadian variation is undefined when the mean is zero."))
    if (spec$metric %in% c("first", "mean", "last")) return(unavailable("No observed minute met this condition.", "No match"))
    return(unavailable("No finite result for this group."))
  }
  cell$value <- result$value
  if (spec$metric == "pulse" && spec$field == "total_duration" &&
      abs(cell$value - length(cell$related[[1]]$indices)) > 1e-8)
    cell$reason <- "LightLogR multiplies the rounded mean duration by the pulse count."
  cell$status <- if (cell$partial_input) "Observed only" else
    if (cell$included < cell$days) "Fewer complete days" else "Complete"
  if (cell$included < nrow(days)) cell$reason <- if (entry$scope == "rhythm")
    paste0(cell$included, " complete days used (",
      paste(format(range(valid$date), "%d %b %Y"), collapse = " to "), ").") else
    paste0(format_minutes(n), " used after coverage exclusions.")
  if (spec$metric == "window" && diff(range(valid$reading)) == 0)
    cell$reason <- "Every window ties. The first is shown."
  if (spec$metric == "level" && cell$value == 0) {
    cell$reason <- trimws(paste(cell$reason, if (spec$comparison == "below")
      paste("At least", spec$setting, "h were measured at zero lux.") else
      paste("No positive level was reached for", spec$setting, "h in total.")))
  }
  if (spec$metric == "mder") {
    zeros <- sum(valid$photopic == 0)
    if (zeros) cell$status <- "Defined pairs"
    cell$reason <- trimws(paste(cell$reason, paste0(cell$used, " ratios."),
                              if (zeros) paste(zeros, "min at 0 photopic lx omitted.") else ""))
  }
  cell
}

calculate_cards <- function(basis, specs) {
  problem <- card_problem(basis, specs)
  if (!is.null(problem)) stop(problem)
  # Check each distinct measurement once per click, not once per card.
  keys <- unique(specs$variable)
  issues <- lapply(seq_len(nrow(specs)), function(i) input_problem(basis, specs[i, ]))
  assigned <- any(specs$metric == "mder" & vapply(issues, is.null, logical(1)))
  readings <- lapply(stats::setNames(keys, keys), function(key) {
    if (key == "MDER") return(paired_minutes(basis, assigned))
    light <- basis$source$data[[key]]
    basis$source$data[[key]][is.finite(light) & light < 0] <- NA_real_
    metric_coverage(basis, key)
  })
  results <- lapply(seq_len(nrow(specs)), function(i) {
    spec <- specs[i, , drop = FALSE]
    groups <- resolve_metric_grouping(basis$main, ungrouped = spec$pooled)
    # Across days skips the extra date added by the metric default.
    # A date explicitly applied in Prepare is still a group boundary.
    if (spec$group_mode == "default" && !spec$across_days) {
      keys <- if (card_type(spec$metric)$daily) union(groups$keys, "local_date") else
        setdiff(groups$keys, "local_date")
      groups <- new_grouping_spec(keys, groups$timezone,
                                  temporal = groups$temporal, other = groups$other)
    }
    spec$grouping <- if (length(groups$keys))
      paste(grouping_keys()[groups$keys], collapse = " + ") else "Pool everything"
    spec$group_ref <- grouping_reference(basis$source, groups)
    spec$continuous <- spec$metric %in% trace_metrics && !day_grouped(groups)
    # A clock view can select a local date inside a participant result.
    # Keep the actual group reference for tables, plots of pairs and reuse.
    spec$timeline_ref <- if (spec$continuous && identical(groups$keys, "participant"))
      grouping_reference(basis$source, new_grouping_spec(c("participant", "local_date"), groups$timezone))
    else spec$group_ref
    partition <- grouping_partition(basis$frame, groups$keys)
    rows <- readings[[spec$variable]]
    issue <- issues[[i]]
    dplyr::bind_rows(lapply(partition$rows, function(index) {
      card_cell(rows[index, ], spec, basis$minimum, issue)
    }))
  })
  list(registry = card_registry_version, specs = specs, revision = basis$revision, minimum = basis$minimum, main = basis$main,
    six_days = isTRUE(basis$six_days), cuts = basis$cuts,
    zone = basis$source$timezone, binding = basis$source$binding, valid_lux = basis$valid_lux,
    version = as.character(utils::packageVersion("LightLogR")),
    coverage = lapply(readings, function(x) dplyr::distinct(x, Id, date, measured, pass, invalid)),
    ids = sort(unique(basis$frame$participant)), results = dplyr::bind_rows(results),
    pairs = if (assigned) readings$MDER else NULL)
}
