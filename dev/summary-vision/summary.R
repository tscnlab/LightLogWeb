# Fixed rows of the public summary table. LightLogR reports durations in seconds.
focus_labels <- c(duration_above_250 = "Time at or above 250 lx",
  duration_above_1000 = "Time at or above 1,000 lx", duration_below_1 = "Time at or below 1 lx",
  dose = "Daily light dose")
focus_unit <- function(focus) if (focus == "dose") "lx·h" else "min"

lightlogr_values <- function(data, threshold_missing, label, unit) {
  result <- LightLogR::summary_table(data, Variable.colname = reading,
    Variable.label = paste0(label, " (", unit, ")"),
    threshold.missing = threshold_missing, histograms = FALSE)
  # The visible gt cell combines the mean, SD and range. Copy the unrounded
  # numeric mean into a plain column before asking gt for the table body.
  cells <- result |>
    gt::cols_add(result_key = name, result_value = as.character(mean)) |>
    gt::extract_body(build_stage = "unfmt_included")
  stats::setNames(as.numeric(cells$result_value), cells$result_key)
}

summarize_day <- function(data, threshold_missing, label, unit) {
  out <- dplyr::tibble(Id = data$Id[[1]], date = data$date[[1]],
    sex = if ("sex" %in% names(data)) as.character(data$sex[[1]]) else NA_character_,
    recorded_h = NA_real_, expected_h = NA_real_, status = "Unavailable", note = "",
    duration_above_250 = NA_real_, duration_above_1000 = NA_real_,
    duration_below_1 = NA_real_, dose = NA_real_, first_s = NA_real_, diagnostic = "")
  warnings <- character()
  tryCatch(withCallingHandlers({
    dates <- LightLogR::add_Date_col(dplyr::group_by(data, Id), .Date, group.by = TRUE)
    coverage <- LightLogR::remove_partial_data(dates, reading, threshold.missing = threshold_missing,
      handle.gaps = TRUE, show.result = TRUE)
    stopifnot(nrow(coverage) == 1L)
    out$recorded_h <- as.numeric(coverage$duration) / 3600
    out$expected_h <- as.numeric(coverage$total) / 3600
    if (coverage$marked.for.removal) {
      out$status <- "Excluded"
      out$note <- if (out$recorded_h == 0) "No recorded values" else "Below daily coverage rule"
    } else {
      values <- lightlogr_values(data, threshold_missing, label, unit)
      stopifnot(all(c(names(focus_labels), "first_timing_above_250") %in% names(values)))
      for (key in names(focus_labels)) {
        value <- values[[key]]
        if (is.finite(value)) out[[key]] <- if (key == "dose") value else value / 60
      }
      first <- values[["first_timing_above_250"]]
      if (is.finite(first)) out$first_s <- first
      out$status <- "Included"
      if (out$recorded_h < out$expected_h) out$note <- "Partial day included"
    }
    out$diagnostic <- paste(unique(warnings), collapse = "\n")
    out
  }, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }, message = function(m) invokeRestart("muffleMessage")), error = function(e) {
    out$status <- "Unavailable"
    out$note <- "LightLogR could not calculate this day"
    out$diagnostic <- conditionMessage(e)
    out
  })
}

# Participant-day is the leaf of either supported applied hierarchy. The
# package regroups internally by Id and date. Isolate each leaf before the call
# so a failed period cannot erase its neighbours.
summary_adapter <- function(prepared, variable, grouping, threshold_missing, label, unit) {
  stopifnot(variable %in% names(prepared), is.numeric(prepared[[variable]]),
    identical(unit, "lx"), length(threshold_missing) == 1L, is.finite(threshold_missing),
    threshold_missing >= 0, threshold_missing < 1, "participant" %in% grouping$keys,
    all(grouping$keys %in% c("category", "participant", "local_date")))
  if ("category" %in% grouping$keys) stopifnot(identical(grouping$other$category$columns, "sex"))
  zone <- if (grouping$timezone == "prepared") lubridate::tz(prepared$Datetime) else grouping$timezone
  scoped <- dplyr::ungroup(prepared) |>
    dplyr::mutate(Datetime = lubridate::with_tz(Datetime, zone),
      date = as.Date(Datetime, tz = zone), reading = .data[[variable]])
  leaf_spec <- new_grouping_spec(unique(c(grouping$keys, "local_date")), zone, other = grouping$other)
  groups <- grouping_materialize(preparation_grouping_source(scoped), leaf_spec)
  dplyr::group_split(groups$data, .keep = FALSE) |>
    lapply(summarize_day, threshold_missing = threshold_missing, label = label, unit = unit) |>
    dplyr::bind_rows() |>
    dplyr::arrange(Id, date)
}
