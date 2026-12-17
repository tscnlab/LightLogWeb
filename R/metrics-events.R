# Public LightLogR calls on one eligible recording or local day. Keep
# the returned objects, including timestamps and the original pulse indices.
trace_value <- function(data, s) {
  level <- data$reading
  time <- data$Datetime
  epoch <- metric_epoch(data)
  trace <- list(time = time, measured = level, recording = data$file[1], epoch = epoch)

  if (s$metric == "cross") {
    # LightLogR 0.10.3 returns only a count. Mark the later reading of
    # each adjacent pair that changes sides, without interpolating.
    count <- LightLogR::frequency_crossing_threshold(level, s$setting)
    above <- level >= s$setting
    i <- which(diff(above) != 0L) + 1L
    stopifnot(length(i) == count)
    trace$crossings <- data.frame(before = time[i - 1L], after = time[i],
      from = level[i - 1L], to = level[i], direction = ifelse(above[i], "Up", "Down"))
    return(list(value = count, related = trace))
  }

  if (s$metric == "ema") {
    trace$series <- LightLogR::exponential_moving_average(
      level, time, decay = paste(s$setting, "min"), epoch = paste(epoch, "sec"))
    stopifnot(length(trace$series) == length(time), all(is.finite(trace$series)))
    return(list(value = NA_real_, related = trace))
  }

  if (s$metric == "episode") {
    data$matches <- switch(s$comparison,
      above = level >= s$setting, below = level <= s$setting,
      between = level >= s$setting & level < s$upper)
    trace$intervals <- data |>
      dplyr::group_by(.data$Id) |>
      LightLogR::extract_clusters(.data$matches,
        cluster.duration = paste(s$min_length, "min"),
        interruption.duration = s$max_break * 60, drop.empty.groups = FALSE) |>
      dplyr::ungroup()
    return(list(value = nrow(trace$intervals), related = trace))
  }

  threshold <- if (s$comparison == "between") c(s$setting, s$upper) else s$setting
  # Version 0.10.3 changes this option internally. Keep other calculations isolated.
  old <- options("dplyr.summarise.inform")
  on.exit(options(old), add = TRUE)
  pulse <- LightLogR::pulses_above_threshold(
    level, time, comparison = if (s$comparison == "below") "below" else "above",
    threshold = threshold, min.length = paste(s$min_length, "min"),
    max.interrupt = paste(s$max_break, "min"), prop.interrupt = s$break_percent / 100,
    epoch = paste(epoch, "sec"), return.indices = TRUE)
  trace$pulse <- pulse
  # When n = 0 the public result can still contain index 1. Keep the
  # raw value for reproducibility but never mark that reading as a pulse.
  trace$indices <- if (pulse$n > 0) pulse$pulse_indices else integer()
  value <- pulse[[s$field]]
  if (s$unit == "min") value <- as.numeric(value, units = "minutes")
  list(value = as.numeric(value), related = trace)
}

trace_problem <- function(rows, days, spec, n) {
  # The existing crossing metric checks the usable sequence below in
  # card_cell. Missing edge readings do not interrupt that sequence.
  if (spec$metric == "cross") return(NULL)
  eligible <- rows[rows$pass, ]
  if (any(!is.finite(eligible$reading)))
    return("A missing or masked reading interrupts this group. Missing light cannot be treated as a measured break or zero.")
  epoch <- metric_epoch(rows)
  if (spec$metric == "ema") {
    if (any(days$measured[days$pass] != days$expected[days$pass]))
      return("Smoothing needs complete days. Earlier or later light is missing from this recording.")
    if (spec$setting * 60 < epoch)
      return(paste0("Choose a half-life of at least one recording interval (", epoch / 60, " min)."))
    return(NULL)
  }
  # pulses_above_threshold() rounds the requested durations to a whole
  # number of readings. Keep the saved settings exact for both event types.
  if (!all(whole_intervals(c(spec$min_length, spec$max_break) * 60, epoch)))
    return(paste0("Set the minimum length and allowed break in multiples of ", epoch / 60,
      " min for this recording. A zero break is allowed."))
  if (n * epoch < spec$min_length * 60)
    return(paste("The requested minimum is", spec$min_length, "min. Only", n, "readings were observed."))
  NULL
}
