# Check the prepared recording before splitting by date, weekday or time
# window. A retained timestamp with an NA reading is an explicit gap.
metric_interval_label <- function(seconds) {
  ifelse(seconds %% 3600 == 0, paste(seconds / 3600, "h"),
    ifelse(seconds %% 60 == 0, paste(seconds / 60, "min"), paste(seconds, "s")))
}

# POSIXct stores seconds as doubles. A subsecond cadence may differ by a
# few units in the last place between adjacent timestamps. Test the entire
# grid against the elapsed span as well, so tolerances cannot accumulate.
metric_time_tolerance <- function(time) {
  2 * .Machine$double.eps * max(1, abs(as.numeric(time)), na.rm = TRUE)
}

metric_regular <- function(steps, epoch, time) {
  all(abs(steps - epoch) <= metric_time_tolerance(time))
}

whole_intervals <- function(seconds, epoch) {
  abs(seconds - round(seconds / epoch) * epoch) <= 1e-7
}

metric_epoch <- function(x) {
  epoch <- unique(x$epoch %||% 60)
  if (length(epoch) == 1L) epoch else NA_real_
}

metric_clock_format <- function(epoch) {
  if (!is.finite(epoch) || epoch %% 60 == 0) "%H:%M" else
    if (epoch %% 1 == 0) "%H:%M:%S" else "%H:%M:%OS6"
}

metric_grid <- function(data, files, chronological = FALSE) {
  time <- as.numeric(data$Datetime)
  by_file <- split(seq_along(files), files)
  dplyr::bind_rows(lapply(by_file, function(i) {
    if (chronological) i <- i[order(time[i], na.last = TRUE)]
    t <- time[i]
    step <- diff(t)
    span <- t[length(t)] - t[1]
    epoch <- span / length(step)
    tolerance <- metric_time_tolerance(t)
    if (is.finite(epoch) && epoch > 0) {
      # Use the shortest decimal step consistent with the end timestamps.
      digits <- max(0, floor(log10(length(step) / tolerance)))
      candidate <- round(epoch, digits)
      if (candidate > 0 && abs(candidate * length(step) - span) <= tolerance) epoch <- candidate
    }
    issue <- if (anyNA(time[i]) || any(!is.finite(time[i]))) "Missing timestamp" else
      if (anyNA(data$Id[i]) || any(!nzchar(trimws(data$Id[i])))) "Missing participant" else
      if (!length(step)) "Only one timestamp" else
      if (any(step == 0)) "Duplicate timestamp" else
      if (any(step < 0)) "Timestamps out of order" else
      if (!metric_regular(step, epoch, t) ||
          any(abs(t - t[1] - (seq_along(t) - 1) * epoch) > 2 * tolerance)) {
        typical <- as.numeric(names(which.max(table(step))))
        at <- which(step != typical)[1L]
        after <- data$Datetime[i[at]]
        runs <- rle(step)
        if (length(runs$lengths) == 2L && all(runs$lengths >= 2L)) {
          from <- data$Datetime[i[runs$lengths[1] + 1L]]
          paste("Timestamps are", metric_interval_label(runs$values[1]), "apart until",
            format(from, "%d %b %Y %H:%M:%S %Z"), "and",
            metric_interval_label(runs$values[2]), "apart after that.")
        } else if (all(step %% typical == 0))
          paste("Missing timestamp at", format(after + typical, "%d %b %Y %H:%M:%S %Z"))
        else paste("Uneven spacing after", format(after, "%d %b %Y %H:%M:%S %Z"))
      } else ""
    data.frame(file = files[i[1]], person = as.character(data$Id[i[1]]),
      epoch = if (nzchar(issue)) NA_real_ else epoch, issue = issue)
  }))
}

metric_grid_problem <- function(basis) {
  if (nrow(basis$issues) > 0L && !length(basis$excluded_files))
    return("Check sampling in Prepare or exclude the affected time series before calculating.")
  if (!nrow(basis$frame)) return("No eligible time series remains. Check sampling in Prepare.")
  NULL
}

metric_require_regular <- function(basis) {
  message <- metric_grid_problem(basis)
  if (!is.null(message)) abort_llw(message, "validation")
}

# Exclusions apply only to this Metrics workspace. Retain the indices
# into the committed preparation for generated code and day navigation.
metrics_exclude_irregular <- function(basis) {
  if (!nrow(basis$issues) || length(basis$excluded_files)) return(basis)
  basis$excluded_files <- basis$issues$file
  keep <- !basis$file %in% basis$excluded_files
  basis$source$data <- basis$source$data[keep, , drop = FALSE]
  basis$masks <- lapply(basis$masks, function(mask) mask[keep])
  components <- attr(basis$frame, "category_components")
  basis$frame <- basis$frame[keep, , drop = FALSE]
  if (length(components)) attr(basis$frame, "category_components") <- components[keep, , drop = FALSE]
  basis$file <- basis$file[keep]
  basis$index <- basis$index[keep]
  basis
}

# Units describe the selected channels. They never decide eligibility.
metric_spec_units <- function(basis, specs) {
  if (!nrow(specs)) return(specs)
  if (day_grouped(basis$main)) specs$across_days[specs$metric %in% response_metrics] <- FALSE
  u <- unname(basis$units[specs$variable])
  u[is.na(u)] <- "unit not specified"
  u[specs$metric == "mder"] <- "ratio"
  u[specs$metric %in% response_metrics] <- "lx"
  specs$input_unit <- u
  specs$setting_unit[specs$parameter == "threshold"] <- u[specs$parameter == "threshold"]
  level <- specs$metric %in% c("level", "ema") |
    (specs$metric == "barroso" & specs$field %in% names(barroso_units)[barroso_units == "lx"]) |
    (specs$metric == "window" & specs$field == "mean") |
    (specs$metric == "pulse" & specs$field == "mean_level")
  specs$unit[level] <- u[level]
  dose <- specs$metric == "dose"
  specs$unit[dose] <- ifelse(u[dose] == "unit not specified", "input units\u00b7h",
    sub("(/.*)?$", "\u00b7h\\1", u[dose]))
  specs
}
