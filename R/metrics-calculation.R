# Science for a single eligible group. All decisions about the rows and
# eligibility are made before calling these public functions.
scalar_value <- function(data, s) {
  level <- s$setting
  threshold <- if (s$comparison == "between") c(level, s$upper) else level
  direction <- if (s$comparison == "below") "below" else "above"
  light <- data$reading
  time <- data$Datetime
  seconds <- metric_epoch(data)
  # A pooled duration counts the elapsed time contributed by each
  # eligible reading. A single LightLogR epoch cannot describe this pool.
  if (!is.finite(seconds) && s$metric == "minutes") {
    hit <- switch(s$comparison, above = light >= level, below = light <= level,
                  between = light >= level & light < s$upper)
    return(sum(data$epoch[hit]) / 60)
  }
  # threshold_for_duration floors a fractional sample count. Select the
  # level where the accumulated time actually reaches the requested total.
  if (s$metric == "level" && (!is.finite(seconds) || !whole_intervals(level * 3600, seconds))) {
    ranked <- order(light, decreasing = direction == "above")
    return(light[ranked][which(cumsum(data$epoch[ranked]) >= level * 3600)[1L]])
  }
  epoch <- lubridate::dseconds(seconds)
  switch(s$metric,
    pulse = , episode = , ema = , cross = trace_value(data, s),
    minutes = as.numeric(LightLogR::duration_above_threshold(
      light, time, direction, threshold, epoch = epoch), units = "minutes"),
    level = LightLogR::threshold_for_duration(
      light, time, paste(level, "hours"), direction, epoch = epoch),
    first = , mean = , last = as.numeric(LightLogR::timing_above_threshold(
      light, time, direction, threshold)[[s$metric]]),
    spell = as.numeric(LightLogR::period_above_threshold(
      light, time, direction, threshold, epoch = epoch), units = "minutes"),
    half = as.numeric(LightLogR::midpointCE(light, time)),
    centroid = as.numeric(LightLogR::centroidLE(light, time,
      bin.size = if (level > 1) paste(level, "minutes") else NULL)),
    window = {
      levels <- if (s$light_scale == "log") LightLogR::log_zero_inflated(light) else light
      interval <- LightLogR::bright_dark_period(levels, time, s$period_type,
        paste(level, "hours"), epoch = epoch, loop = s$wrap)
      if (s$light_scale == "log") interval$mean <- LightLogR::exp_zero_inflated(interval$mean)
      list(value = as.numeric(interval[[s$field]]), related = interval)
    },
    barroso = {
      fields <- LightLogR::barroso_lighting_metrics(light, time, epoch = epoch)
      fields$bright_cluster <- as.numeric(fields$bright_cluster, units = "minutes")
      fields$dark_cluster <- as.numeric(fields$dark_cluster, units = "minutes")
      list(value = fields[[s$field]], related = fields)
    },
    stability = LightLogR::interdaily_stability(light, time),
    variability = LightLogR::intradaily_variability(light, time),
    dose = LightLogR::dose(light, time, epoch = epoch),
    disparity = LightLogR::disparity_index(light),
    # Do not infer the grid again after dropping missing readings.
    recorded = sum(data$epoch) / 60,
    nvrd = direct_response(data, s), nvrc = circadian_response(data, s),
    mder = stats::median(data$ratio, na.rm = TRUE))
}

# CIE TN 015:2023, Table 2. The two quantities are already aligned on
# each original row. Only the card's explicitly named summary is a median.
minute_mder <- function(medi, photopic) {
  ratio <- rep(NA_real_, length(medi))
  defined <- is.finite(medi) & is.finite(photopic) & photopic != 0
  ratio[defined] <- medi[defined] / photopic[defined]
  ratio
}

card_spec <- function(id, key, label, setting, variable, group, shared_variable, shared_group,
                      numerator = "", denominator = "", comparison = "above", upper = NA_real_,
                      field = NULL, period_type = "brightest", light_scale = "raw", wrap = FALSE,
                      min_length = 2, max_break = if (key == "pulse") 8 else 0, break_percent = 25,
                      across_days = key %in% response_metrics, sleep_onset = "", reference_day = "") {
  paired <- key %in% c("mder", response_metrics)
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
    across_days = key %in% c(trace_metrics, response_metrics) && resolved == "default" && isTRUE(across_days),
    source = if (paired) "pair" else variable,
    variable = if (key %in% response_metrics) numerator else if (paired) "MDER" else if (variable == "shared") shared_variable else variable,
    numerator = numerator, denominator = denominator,
    sleep_onset = if (key == "nvrc") sleep_onset else "",
    reference_day = if (key == "nvrc" && field != "peak") reference_day else "")
}

card_problem <- function(basis, specs, numbers = specs$instance) {
  if (!nrow(basis$frame)) return("No rows remain. In Prepare, choose a recording and apply it.")
  if (!nrow(specs)) return("Add a metric to start a calculation.")
  if (anyNA(specs$label) || any(!nzchar(specs$label)) ||
      any(!specs$automatic & nchar(specs$label) > 32) || anyDuplicated(tolower(specs$label))) {
    return("Use a different name of up to 32 characters for each card. Clear a name to use its automatic label.")
  }
  specs <- metric_spec_units(basis, specs)
  for (i in seq_len(nrow(specs))) {
    s <- specs[i, ]
    x <- s$setting
    at <- paste(numbers[i], s$label)
    entry <- card_type(s$metric)
    if (length(entry$modes) && !s$comparison %in% entry$modes)
      return(paste(at, "needs a valid comparison."))
    if (s$metric == "ema" && !x %in% 1:1440)
      return(paste(at, "needs a half-life of 1 to 1,440 whole minutes."))
    if (s$metric %in% c("pulse", "episode") &&
        (!is.finite(s$min_length) || s$min_length <= 0 || s$min_length > 1440))
      return(paste(at, "needs a positive minimum length up to 1,440 minutes."))
    if (s$metric %in% c("pulse", "episode") &&
        (!is.finite(s$max_break) || s$max_break < 0 || s$max_break > 1440))
      return(paste(at, "needs a maximum break of 0 to 1,440 minutes."))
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
      return(paste(at, "needs the original readings or a 15, 30 or 60 minute bin."))
    if (s$metric == "level" && (!is.finite(x) || x < 1 || x > 24 || x != floor(x)))
      return(paste(at, "needs a whole number of hours from 1 to 24."))
    if (s$parameter == "threshold") {
      levels <- if (s$comparison == "between") c(x, s$upper) else x
      if (any(!is.finite(levels))) return(paste(at, "needs a numeric threshold."))
      if (s$comparison == "between" && s$upper <= x)
        return(paste(at, "needs an upper level greater than the lower level."))
    }
  }
  NULL
}

input_problem <- function(basis, spec) {
  if (spec$metric %in% response_metrics) return(response_inputs(basis, spec))
  if (spec$metric == "mder") {
    if (!all(c(spec$numerator, spec$denominator) %in% names(basis$variables))) {
      role <- c("numerator", "denominator")[!c(spec$numerator, spec$denominator) %in% names(basis$variables)]
      return(paste0("Choose two numeric inputs on the MDER card. Missing ", paste(role, collapse = " and "), "."))
    }
  } else if (!spec$variable %in% names(basis$variables)) {
    return("Choose a prepared numeric measurement.")
  }
  NULL
}

paired_minutes <- function(basis, spec) {
  data <- basis$source$data
  # Coverage concerns recorded pairs, including valid zeros. The definition
  # of a ratio is a separate test and does not change Dashboard coverage.
  empty <- rep(NA_real_, nrow(data))
  numerator <- data[[spec$numerator]] %||% empty
  denominator <- data[[spec$denominator]] %||% empty
  numerator[!is.finite(denominator)] <- NA_real_
  rows <- metric_coverage(basis, spec$numerator, numerator, spec$denominator)
  rows$photopic <- denominator
  rows$ratio <- minute_mder(rows$reading, rows$photopic)
  rows
}

# Whole-day and rhythm questions require consecutive 24-hour cycles.
cycle_problem <- function(data, steps, scope) {
  time <- data$Datetime
  epoch <- metric_epoch(data)
  if (length(unique(format(time, "%z"))) != 1L)
    return("The local clock changes in this period. Choose days with one UTC offset.")
  if (!metric_regular(steps, epoch, time))
    return("Needs consecutive complete days. A gap or an excluded day interrupts the recording.")
  if (scope == "continuous") return(NULL)
  if (!whole_intervals(86400, epoch)) return("This calculation needs a whole number of readings per day.")
  # A regular clock can be offset from midnight. Keep its actual timestamps
  # and require every scheduled reading, including the first slot of each day.
  per_day <- round(86400 / epoch)
  starts <- seq.int(1L, nrow(data), by = per_day)
  midnight <- as.POSIXct(paste(data$date[starts], "00:00:00"), tz = lubridate::tz(time))
  offset <- as.numeric(time[starts]) - as.numeric(midnight)
  if (nrow(data) %% per_day != 0 || any(!is.finite(offset) | offset < 0 | offset >= epoch))
    return("Needs complete local days, including the first scheduled reading of each day.")
  if (scope == "rhythm") {
    if (!whole_intervals(3600, epoch)) return("Rhythm indices need a whole number of readings per hour.")
    hourly <- colMeans(matrix(data$reading, nrow = round(3600 / epoch)))
    if (diff(range(hourly)) == 0) return("All hourly means are equal. The index needs variation.")
  }
  NULL
}

card_cell <- function(rows, spec, minimum, input_error, calculate = scalar_value) {
  days <- dplyr::distinct(rows, .data$Id, .data$date, .data$epoch, .data$measured,
                          .data$expected, .data$invalid, .data$pass)
  epochs <- unique(days$epoch)
  epoch <- if (length(epochs) == 1L) epochs else NA_real_
  # Daily eligibility is fixed before a grouping (e.g. morning) selects
  # only some of that day's observations. Keep both denominators.
  calendar <- days
  if (spec$within_day) {
    counts <- dplyr::summarise(rows, measured = sum(is.finite(.data$reading)), .by = c("Id", "date", "epoch"))
    days$measured <- counts$measured
  }
  valid <- rows[rows$pass & is.finite(rows$reading), , drop = FALSE]
  n <- nrow(valid)
  entry <- card_type(spec$metric)
  person <- unique(rows$Id)
  period <- paste(unique(format(range(rows$date), "%d %b %Y")), collapse = " to ")
  window <- ""
  if (nrow(days) == 1L && !days$invalid && nrow(rows) * epoch < 86400) {
    clock <- metric_clock_format(epoch)
    end <- max(rows$Datetime) + epoch
    window <- paste(format(min(rows$Datetime), clock), "to",
      if (format(end, "%H:%M:%S") == "00:00:00") "midnight" else format(end, clock))
  }
  multi <- length(person) > 1L
  if (multi && spec$unit == "min") spec$unit <- "person-min"
  cell <- cbind(spec, data.frame(
    person = if (multi) paste(length(person), "people") else person, n_people = length(person), period = period, window = window,
    group_key = metric_period_key(spec$scope_id, if (spec$daily) days$date[1]),
    eligible_dates = grouping_hash(days[days$pass, c("Id", "date")] |> as.list()),
    date = if (nrow(days) == 1L) days$date[1] else as.Date(NA),
    file = if (!multi && length(unique(rows$file)) == 1L) rows$file[1L] else NA_character_,
    # Keep elapsed minutes in the public duration fields. Coverage and
    # availability use counts of actual readings at the recorded interval.
    epoch = epoch, days = nrow(days), included = sum(days$pass),
    recorded = if (isTRUE(epoch == 60)) sum(days$measured) else sum(days$measured * days$epoch) / 60,
    # A single date keeps its coverage flag even when excluded. For a
    # multi-date result distinguish shortened input from omitted dates.
    expected = sum(calendar$expected),
    partial_input = any((nrow(calendar) == 1L | calendar$pass) & calendar$measured < calendar$expected),
    used = n, value = NA_real_, status = "Unavailable", reason = "",
    diagnostic = paste(unique(rows$diagnostic), collapse = "\n")))
  cell$related <- list(NULL)
  cell$input_index <- list(valid$index)
  cell$epoch_by_person <- list(if (!is.finite(epoch))
    stats::setNames(days$epoch, as.character(days$Id))[!duplicated(days$Id)])
  if (spec$metric == "recorded") cell$function_name <- "sum(interval seconds) / 60"
  if (spec$metric == "minutes" && !is.finite(epoch)) cell$function_name <- "sum(matching interval seconds) / 60"
  if (spec$metric == "level" && (!is.finite(epoch) || !whole_intervals(spec$setting * 3600, epoch)))
    cell$function_name <- "level at cumulative duration"
  if (spec$metric == "mder") cell$function_name <- "median(numerator / denominator)"
  cell$dates <- list(days$date)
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
    return(unavailable("Check timestamps and the sampling interval in Prepare. Each local date must span 24 hours."))
  if (!is.finite(epoch) && !entry$pool_people)
    return(unavailable("Different sampling intervals in one group. Group by participant or choose one interval in Prepare."))
  if (spec$metric %in% response_metrics) {
    issue <- response_day_issue(rows, spec)
    if (!is.null(issue)) {
      cell$included <- cell$used <- 0L
      cell$input_index <- list(integer())
      return(unavailable(issue, if (startsWith(issue, "Reference date.")) "Reference" else "Insufficient"))
    }
  }
  if (!cell$recorded) return(unavailable("No usable readings for this measurement."))
  if (!cell$included) return(unavailable(paste0("Below the ", minimum, "% daily minimum."), "Excluded"))
  if (spec$metric %in% trace_metrics) {
    problem <- trace_problem(rows, days, spec, n)
    if (!is.null(problem)) return(unavailable(problem, "Insufficient"))
  }
  if (entry$scope == "whole_day") {
    if (nrow(days) != 1L) return(unavailable("Needs one local day per group. Choose default grouping."))
    if (abs(n * epoch - 86400) > 1e-7)
      return(unavailable(paste0("Needs a complete day. ", format_minutes(n * epoch / 60), " recorded."), "Insufficient"))
    # bright_dark_period() rounds an odd number of observations up to the
    # next even number. Never display a longer window under the requested name.
    if (spec$metric == "window" && !whole_intervals(spec$setting * 3600, 2 * epoch))
      return(unavailable("The window needs an even number of readings. With hourly data, choose an even number of hours."))
    if (spec$metric == "centroid" && spec$setting > 1 && !whole_intervals(spec$setting * 60, epoch))
      return(unavailable("The bin must contain whole sampling intervals. Choose the original readings or a larger bin."))
  }
  if (entry$scope == "rhythm") {
    if (cell$included < 2L)
      return(unavailable("Needs at least two consecutive complete days per person. Use default grouping.", "Insufficient"))
    if (any(abs(days$measured[days$pass] * epoch - 86400) > 1e-7)) {
      # Preserve the package's own missing-hour warning for diagnosis.
      # Its numerical estimate on an incomplete cycle is never reported.
      diagnostic <- capture_metric(scalar_value(valid, spec))$notes
      cell$diagnostic <- trimws(paste(cell$diagnostic, diagnostic))
      return(unavailable(paste("A day passed coverage with missing readings.",
        "Try 100% in Dashboard to keep only complete days."), "Insufficient"))
    }
  }
  if (spec$metric == "level" && sum(valid$epoch) < spec$setting * 3600)
    return(unavailable(paste0(spec$setting, if (multi) " person-hours needed, " else " h needed, ", format_minutes(sum(valid$epoch) / 60), " usable."), "Insufficient"))
  if (entry$scope == "daily" && n < entry$minimum)
    return(unavailable(paste("Needs at least", entry$minimum, "usable readings."), "Insufficient"))
  intervals <- lapply(split(as.numeric(valid$Datetime), valid$Id), diff)
  steps <- unlist(intervals, use.names = FALSE)
  if (any(steps <= 0)) return(unavailable("The readings must be in chronological order."))
  if (entry$scope != "daily") {
    problem <- cycle_problem(valid, steps, entry$scope)
    if (!is.null(problem)) return(unavailable(problem))
    if (spec$metric %in% c("half", "centroid") && all(valid$reading == 0))
      return(unavailable("All readings were zero. There is no exposure to locate in time."))
  }
  if (entry$consecutive && !metric_regular(steps, epoch, valid$Datetime))
    return(unavailable("Needs consecutive readings. Check for gaps or use daily groups."))
  if (spec$metric == "mder") {
    cell$used <- sum(is.finite(valid$ratio))
    if (!cell$used) return(unavailable("No eligible pair has a defined ratio."))
  }

  result <- capture_metric(calculate(valid, spec))
  notes <- c(cell$diagnostic, result$notes)
  cell$diagnostic <- paste(notes[nzchar(notes)], collapse = "\n")
  if (inherits(result$value, "error"))
    return(unavailable(paste("Calculation failed.", conditionMessage(result$value)), "Failed"))
  if (is.list(result$value) && (length(entry$outputs) || spec$metric %in% c(response_metrics, trace_metrics))) {
    cell$related <- list(result$value$related)
    result$value <- result$value$value
  }
  if (spec$metric == "pulse" && cell$related[[1]]$pulse$n == 0L && spec$field != "n")
    return(unavailable("No pulses in the observed readings. Only the count is defined.", "No match"))
  if (spec$metric != "ema" && (length(result$value) != 1L || !is.finite(result$value))) {
    if (spec$field == "circadian_variation" && !any(valid$reading > 0))
      return(unavailable("Circadian variation is undefined when the mean is zero."))
    if (spec$metric %in% c("first", "mean", "last")) return(unavailable("No reading met this condition.", "No match"))
    return(unavailable("No finite result for this group."))
  }
  cell$value <- result$value
  if (spec$metric == "pulse" && spec$field == "total_duration" &&
      abs(cell$value - length(cell$related[[1]]$indices) * epoch / 60) > 1e-8)
    cell$reason <- "LightLogR multiplies the rounded mean duration by the pulse count."
  cell$status <- if (cell$partial_input) "Observed only" else
    if (cell$included < cell$days) "Fewer complete days" else "Complete"
  if (cell$included < nrow(days)) cell$reason <- if (entry$scope == "rhythm")
    paste0(cell$included, " complete days used (",
      paste(format(range(valid$date), "%d %b %Y"), collapse = " to "), ").") else
    paste0(format_minutes(sum(valid$epoch) / 60), " used after coverage exclusions.")
  if (spec$metric == "window" && diff(range(valid$reading)) == 0)
    cell$reason <- "Every window ties. The first is shown."
  if (spec$metric == "level" && all(valid$reading >= 0) && cell$value == 0) {
    cell$reason <- trimws(paste(cell$reason, if (spec$comparison == "below")
      paste("At least", spec$setting, "h were measured at zero", paste0(spec$input_unit, ".")) else
      paste("No positive level was reached for", spec$setting, "h in total.")))
  }
  if (spec$metric == "mder") {
    zeros <- sum(valid$photopic == 0)
    if (zeros) cell$status <- "Defined pairs"
    cell$reason <- trimws(paste(cell$reason, paste0(cell$used, " ratios."),
                              if (zeros) paste(zeros, "zero denominators omitted.") else ""))
  }
  cell
}

metric_period_key <- function(scope, date) {
  if (length(date)) paste(scope, date, sep = "/") else scope
}

metric_partition <- function(basis, groups) {
  p <- grouping_partition(basis$frame, groups$keys)
  # Explicit empty levels are shown separately. No call is run on zero rows.
  labels <- p$keys
  extra <- setdiff(groups$keys, c("participant", "local_date"))
  group <- if (!length(extra)) rep("", nrow(labels)) else {
    components <- lapply(extra, function(k) {
      value <- as.character(labels[[k]])
      value[is.na(value) | !nzchar(value)] <- "Missing"
      paste(unname(grouping_keys(legacy = TRUE)[k]), value, sep = " \u00b7 ")
    })
    do.call(paste, c(components, sep = " / "))
  }
  scope <- labels[sort(setdiff(groups$keys, "local_date"))]
  scopes <- if (!ncol(scope)) rep("all", nrow(labels)) else vapply(seq_len(nrow(scope)), function(i)
    grouping_hash(lapply(scope, function(x) as.character(x[i]))), "")
  used <- which(lengths(p$rows) > 0L)
  # Keep the actual grouping fields for charts. Combined display labels can
  # themselves contain separators. A local date also identifies its weekday.
  fields <- labels[used, groups$keys, drop = FALSE]
  if ("local_date" %in% groups$keys) {
    first <- vapply(p$rows[used], function(i) i[1L], integer(1))
    fields$day_type <- basis$frame$day_type[first]
    fields$weekday <- basis$frame$weekday[first]
  }
  if (ncol(fields)) names(fields) <- paste0("group.", names(fields))
  list(rows = p$rows[used], label = group[used], scope = scopes[used],
       fields = fields, empty = unique(group[!lengths(p$rows)]))
}

calculate_cards <- function(basis, specs) {
  metric_require_regular(basis)
  specs <- metric_spec_units(basis, specs)
  problem <- card_problem(basis, specs)
  if (!is.null(problem)) stop(problem)
  paired <- specs$metric %in% c("mder", response_metrics)
  keys <- unique(specs$variable[!paired])
  issues <- lapply(seq_len(nrow(specs)), function(i) input_problem(basis, specs[i, ]))
  readings <- lapply(stats::setNames(keys, keys), function(key) metric_coverage(basis, key))
  pairs <- stats::setNames(lapply(which(paired), function(i) {
    if (specs$metric[i] %in% response_metrics) response_rows(basis, specs[i, ]) else paired_minutes(basis, specs[i, ])
  }),
    specs$instance[paired])
  partitions <- list()
  empty <- character()
  results <- lapply(seq_len(nrow(specs)), function(i) {
    spec <- specs[i, , drop = FALSE]
    groups <- metric_groups(basis$main, spec)
    spec$grouping <- if (length(groups$keys))
      paste(grouping_keys(legacy = TRUE)[groups$keys], collapse = " + ") else "Pool everything"
    spec$group_ref <- grouping_reference(basis$source, groups)
    spec$zone <- basis$zone
    spec$measurement <- if (spec$metric %in% response_metrics) response_measurement(spec) else if (paired[i]) {
      pair <- basis$variables[c(spec$numerator, spec$denominator)]
      if (anyNA(pair)) "Ratio \u00b7 inputs needed" else paste(pair, collapse = " / ")
    } else
      if (spec$variable %in% names(basis$variables)) unname(basis$variables[spec$variable]) else
        paste(spec$variable, "\u00b7 input unavailable")
    spec$by_person <- "participant" %in% groups$keys
    spec$daily <- "local_date" %in% groups$keys
    spec$continuous <- spec$metric %in% trace_metrics && !day_grouped(groups)
    timeline_groups <- if (spec$continuous && spec$by_person)
      new_grouping_spec(union(groups$keys, "local_date"), groups$timezone,
                        temporal = groups$temporal, other = groups$other) else groups
    spec$timeline_ref <- grouping_reference(basis$source, timeline_groups)
    ref <- spec$group_ref
    if (is.null(partitions[[ref]])) partitions[[ref]] <<- metric_partition(basis, groups)
    p <- partitions[[ref]]
    empty <<- union(empty, p$empty)
    spec$within_day <- any(!groups$keys %in% c("participant","local_date","weekday","day_type","iso_week"))
    rows <- if (paired[i]) pairs[[spec$instance]] else readings[[spec$variable]]
    if (spec$metric %in% response_metrics && is.null(issues[[i]]))
      rows <- response_series(rows, spec, p, response_curve)
    cells <- dplyr::bind_rows(lapply(seq_along(p$rows), function(j) {
      spec$stratum <- p$label[j]
      spec$scope_id <- p$scope[j]
      group <- rows[p$rows[[j]], , drop = FALSE]
      if (is.null(group$mapped)) return(card_cell(group, spec, basis$minimum, issues[[i]]))
      # Preserve a labelled row when the group has no channel. Pooled
      # cells receive only applicable rows, with original trace indices.
      absent <- !any(group$mapped)
      selected <- if (absent || all(group$mapped)) group else group[group$mapped, , drop = FALSE]
      cell <- card_cell(selected, spec, basis$minimum, if (absent) channel_absence else issues[[i]])
      if (absent) cell$partial_input <- FALSE
      cell$channel_days <- list(dplyr::summarise(group,
        applies = any(.data$mapped),
        contributes = is.finite(cell$value) && any(.data$pass & is.finite(.data$reading)),
        .by = c("Id", "date")))
      cell
    }))
    cells[names(p$fields)] <- p$fields
    cells
  })
  list(registry = card_registry_version, specs = specs, revision = basis$revision, minimum = basis$minimum,
    environment_sample = isTRUE(basis$environment_sample),
    main = basis$main, zone = basis$zone, binding = basis$source$binding,
    variables = basis$variables, empty = empty, version = as.character(utils::packageVersion("LightLogR")),
    intervals = basis$intervals, excluded_files = basis$excluded_files,
    coverage = lapply(readings, function(x) dplyr::distinct(x, .data$Id, .data$date, .data$epoch,
      .data$measured, .data$expected, .data$pass, .data$invalid)),
    ids = sort(unique(basis$frame$participant)), results = dplyr::bind_rows(results),
    units = basis$units, response_channels = basis$response_channels,
    pairs = pairs[intersect(names(pairs), specs$instance[specs$metric == "mder"])])
}
