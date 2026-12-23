# These four rows belong to the public LightLogR summary table.
summary_focus_labels <- c(duration_above_250 = "Time at or above 250 lx",
  duration_above_1000 = "Time at or above 1,000 lx", duration_below_1 = "Time at or below 1 lx",
  dose = "Daily light dose")

summary_validate_coverage <- function(value) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value < 0 || value > 100)
    abort_llw("Choose a daily coverage percentage between 0 and 100.", "validation")
  as.numeric(value)
}

summary_coverage_minimum <- function(record) {
  summary_validate_coverage(record$analysis_settings$daily_coverage_percent %||% 80)
}
summary_basis <- function(record) {
  if (is.null(record)) abort_llw("Select a dataset in the session library to summarize its prepared readings.", "validation")
  source <- grouping_source(record)
  prepared <- source$data
  spec <- grouping_applied_spec(record)
  if (is.null(spec)) {
    legacy <- record$analysis_settings$active_grouping %||% record$analysis_settings$grouping %||% dplyr::group_vars(prepared)
    mapping <- c(Id = "participant", participant = "participant", Date = "local_date", .Date = "local_date", local_date = "local_date")
    if (length(legacy) && (!is.character(legacy) || !all(legacy %in% names(mapping))))
      abort_llw("Open Prepare and apply the saved grouping to identify the participant hierarchy for Summary.", "validation")
    spec <- new_grouping_spec(unname(mapping[legacy]))
  }
  keys <- spec$keys
  category <- spec$other$category$columns %||% spec$other$category$variable
  d <- dplyr::ungroup(prepared)
  valid <- !is.na(d$Id) & nzchar(trimws(as.character(d$Id))) & is.finite(as.numeric(d$Datetime))
  if (!any(valid)) abort_llw("No prepared rows have both a participant and a timestamp. Review the applied preparation.", "validation")
  d <- d[valid, , drop = FALSE]
  id <- as.character(d$Id)
  category_name <- if ("category" %in% keys) category else NULL
  group <- if (length(category_name) == 1L && category_name %in% names(d)) as.character(d[[category_name]]) else rep(NA_character_, nrow(d))
  members <- unique(data.frame(Id = id, category = group))
  simple <- length(keys) < 3L && identical(keys, intersect(c("category","participant","local_date"), keys)) &&
    (!"local_date" %in% keys || "participant" %in% keys) &&
    (!"category" %in% keys || (length(category_name) == 1L && category_name %in% names(d) && !anyNA(group) && all(nzchar(group)))) &&
    !isTRUE(spec$other$category$include_unused) && !anyDuplicated(members$Id)
  hierarchy <- NULL
  if (!simple) {
    hierarchy <- summary_hierarchy(source, spec, valid)
    members <- data.frame(Id = unique(id), category = NA_character_)
    category_name <- NULL
  }
  vars <- setdiff(dashboard_numeric_focus_variables(d), grep("^\\.llw_", names(d), value = TRUE))
  infos <- lapply(vars, function(v) dashboard_variable_metadata(record, v))
  lux <- vapply(infos, function(m) !isTRUE(m$conflict) && tolower(trimws(metadata_display_unit(m$unit))) %in% c("lx","lux"), logical(1))
  vars <- vars[lux]
  if (!length(vars)) abort_llw("No prepared measurement has a confirmed lux unit. Check the source before adding a unit.", "validation", subclass = "llw_summary_unit")
  labels <- measurement_labels(record, vars, infos[lux])
  by_file <- dplyr::group_by(d, dplyr::across(dplyr::all_of(analysis_keys(record, d))))
  files <- dplyr::group_keys(by_file)
  file_names <- make.unique(do.call(paste, c(lapply(files, as.character), sep = " \u00b7 ")))
  zone <- if (spec$timezone == "prepared") source$timezone else spec$timezone
  list(id = record$id, name = record$display_name, revision = record$revision, binding = source$binding,
    spec = spec, zone = zone, category = category_name, hierarchy = hierarchy, members = members[order(members$Id), , drop = FALSE],
    minimum = summary_coverage_minimum(record), variables = labels,
    primary = intersect(c(record$analysis_settings$primary_variable, "MEDI", vars), vars)[1],
    data = d, ids = id, file = dplyr::group_indices(by_file), file_names = file_names,
    mapping = list(provenance = list(append_merge = record$provenance$append_merge),
                   recipe = record$recipe),
    excluded_rows = sum(!valid))
}

summary_payload <- function(b, variable) {
  if (length(variable) != 1L || !variable %in% names(b$variables))
    abort_llw("Choose a prepared measurement in lux.", "validation")
  value <- as.numeric(b$data[[variable]])
  implicit <- b$data[["is.implicit"]]
  if (!is.null(implicit)) value[is.na(implicit) | implicit] <- NA_real_
  value[!is.finite(value)] <- NA_real_
  times <- lubridate::with_tz(b$data$Datetime, b$zone)
  rows <- data.frame(Id = b$ids, Datetime = times, date = local_calendar_dates(as.POSIXlt(times, tz = b$zone)),
    reading = value, file = b$file)
  rows$mapped <- channel_mask(b$mapping, b$data, variable)
  if (!is.null(b$hierarchy)) rows$leaf <- b$hierarchy$row_leaf
  list(rows = rows, minimum = b$minimum, label = unname(b$variables[variable]))
}

summary_public_values <- function(d, missing, label) {
  table <- LightLogR::summary_table(d, Variable.colname = !!rlang::sym("reading"), Variable.label = paste0(label, " (lx)"),
    threshold.missing = missing, histograms = FALSE)
  # The formatted cell combines mean, SD and range. Copy the underlying numeric
  # column before rendering so hierarchical means use full precision.
  cells <- table |> gt::cols_add(result_key = .data$name, result_value = as.character(.data$mean)) |>
    gt::extract_body(build_stage = "unfmt_included")
  numbers <- stats::setNames(as.numeric(cells$result_value), cells$result_key)
  stopifnot(all(c(names(summary_focus_labels), "first_timing_above_250") %in% names(numbers)))
  numbers
}

# A complete, regular day without missing values needs only the five
# LightLogR outputs shown here. Keep the table path for edge cases and
# diagnostics, including a day without any reading reaching 250 lx.
summary_regular_values <- function(d, recorded, expected) {
  x <- d$reading
  time <- d$Datetime
  if (!isTRUE(recorded == 24 && expected == 24) || !all(is.finite(x)) ||
      min(x) < 0 || min(x) == max(x) || !any(x >= 250)) return(NULL)
  epoch <- 86400 / length(x)
  if (!epoch %in% c(1, 10, 30, 60) || any(diff(as.numeric(time)) != epoch)) return(NULL)
  # A constant hourly average can make LightLogR's stability measures
  # undefined even when readings vary. Retain the table's diagnostics.
  endpoints <- time[c(1L, length(time))]
  if (length(unique(format(endpoints, "%z"))) != 1L) return(NULL)
  hourly <- colMeans(matrix(x, ncol = 24L))
  if (isTRUE(all.equal(min(hourly), max(hourly)))) return(NULL)
  duration <- function(level, comparison = "above") {
    as.numeric(LightLogR::duration_above_threshold(x, time, comparison, level, na.rm = TRUE))
  }
  first <- LightLogR::timing_above_threshold(x, time, "above", 250, na.rm = TRUE)$first
  values <- c(duration_above_250 = duration(250), duration_above_1000 = duration(1000),
    duration_below_1 = duration(1, "below"), dose = LightLogR::dose(x, time, na.rm = TRUE),
    first_timing_above_250 = as.numeric(LightLogR::Datetime2Time(data.frame(first))$first))
  # Match the existing gt character round trip, including the dose precision.
  stats::setNames(as.numeric(as.character(values)), names(values))
}

summary_one_day <- function(d, minimum, label) {
  result <- dplyr::tibble(Id = d$Id[1], date = d$date[1], files = list(sort(unique(d$file))),
    recorded_h = NA_real_, expected_h = NA_real_, status = "Unavailable", note = "", diagnostic = "",
    duration_above_250 = NA_real_, duration_above_1000 = NA_real_, duration_below_1 = NA_real_,
    dose = NA_real_, first_s = NA_real_)
  if ("mapped" %in% names(d) && !all(d$mapped)) {
    if (!any(d$mapped)) {
      result$note <- channel_absence
      return(result)
    }
    d <- d[d$mapped, , drop = FALSE]
    result$files <- list(sort(unique(d$file)))
  }
  if (anyDuplicated(d$Datetime)) {
    result$note <- "Overlapping timestamps. Check this participant\u2019s files in Prepare. Group by file identifier to separate devices."
    return(result)
  }
  missing <- (100 - minimum) / 100
  warnings <- character()
  tryCatch(withCallingHandlers({
    d <- d[order(d$Datetime), ]
    dates <- LightLogR::add_Date_col(dplyr::group_by(d, Id), .Date, group.by = TRUE)
    coverage <- LightLogR::remove_partial_data(dates, !!rlang::sym("reading"), threshold.missing = missing,
      handle.gaps = TRUE, show.result = TRUE)
    stopifnot(nrow(coverage) == 1L)
    result$recorded_h <- as.numeric(coverage$duration) / 3600
    result$expected_h <- as.numeric(coverage$total) / 3600
    if (coverage$marked.for.removal || !any(is.finite(d$reading))) {
      result$status <- if (coverage$marked.for.removal) "Excluded" else "Unavailable"
      result$note <- if (!any(is.finite(d$reading))) "No recorded values" else "Below daily coverage rule"
    } else {
      values <- tryCatch(summary_regular_values(d, result$recorded_h, result$expected_h),
        warning = function(w) NULL, error = function(e) NULL)
      if (is.null(values)) values <- summary_public_values(d, missing, label)
      for (key in names(summary_focus_labels)) {
        if (is.finite(values[[key]])) result[[key]] <- if (key == "dose") values[[key]] else values[[key]] / 60
      }
      if (is.finite(values[["first_timing_above_250"]])) result$first_s <- values[["first_timing_above_250"]]
      result$status <- "Included"
      if (result$recorded_h < result$expected_h) result$note <- "Partial day included"
    }
    result$diagnostic <- paste(unique(warnings), collapse = "\n")
    result
  }, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }, message = function(m) invokeRestart("muffleMessage")), error = function(e) {
    result$note <- "LightLogR could not summarize this day"
    result$diagnostic <- conditionMessage(e)
    result
  })
}

summary_worker <- function(payload, spec = NULL) {
  groups <- dplyr::group_by(payload$rows, Id, date)
  rows <- dplyr::group_split(groups)
  dplyr::bind_rows(lapply(rows, function(d) {
    day <- summary_one_day(d, payload$minimum, payload$label)
    if ("mapped" %in% names(d)) d$reading[!d$mapped] <- NA_real_
    if ("leaf" %in% names(d)) day$parts <- list(summary_day_parts(d, day))
    day
  }))
}

summary_mean <- function(values, weights = rep(1, length(values))) {
  use <- is.finite(values) & is.finite(weights) & weights > 0
  if (any(use)) stats::weighted.mean(values[use], weights[use]) else NA_real_
}

summary_rollup <- function(children, weighting, keys = character()) {
  counts <- c("included", "excluded", "unavailable", "unmapped", "partial", "days", "people", "contributing_people",
    "recorded_h", "expected_h", "used_h")
  children |> dplyr::summarise(value = if (weighting == "days") summary_mean(.data$value, .data$included) else summary_mean(.data$value),
    dplyr::across(dplyr::all_of(counts), function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)),
    .by = dplyr::all_of(keys))
}

summary_view <- function(calculated, basis, variable, focus, ids, weighting = "groups") {
  stopifnot(focus %in% names(summary_focus_labels), weighting %in% c("groups", "days"))
  d <- calculated |> dplyr::filter(Id %in% ids) |>
    dplyr::left_join(basis$members, by = "Id", relationship = "many-to-one") |>
    dplyr::arrange(Id, date) |>
    dplyr::mutate(value = .data[[focus]], missing_metric = .data$status == "Included" & !is.finite(.data$value),
      note = dplyr::if_else(.data$missing_metric, "No metric value for this day", .data$note),
      status = dplyr::if_else(.data$missing_metric, "Unavailable", .data$status))
  people <- d |> dplyr::summarise(value = summary_mean(.data$value[.data$status == "Included"]),
    days = dplyr::n(), included = sum(.data$status == "Included"), excluded = sum(.data$status == "Excluded"),
    unmapped = sum(.data$note == channel_absence),
    unavailable = sum(.data$status == "Unavailable" & .data$note != channel_absence), partial = sum(.data$note == "Partial day included"),
    used_h = sum(.data$recorded_h[.data$status == "Included"], na.rm = TRUE),
    recorded_h = if (all(is.na(.data$recorded_h))) NA_real_ else sum(.data$recorded_h, na.rm = TRUE),
    expected_h = if (all(is.na(.data$expected_h))) NA_real_ else sum(.data$expected_h, na.rm = TRUE),
    first = min(.data$date), last = max(.data$date), people = 1L, contributing_people = as.integer(.data$included > 0L),
    .by = c("Id", "category"))
  groups <- if (is.null(basis$category)) people else summary_rollup(people, weighting, "category")
  list(days = d, people = people, groups = groups, overall = summary_rollup(groups, weighting),
    selected_count = length(ids), dataset_count = nrow(basis$members), bin_edges = summary_bin_edges(calculated, focus),
    variable = variable, label = unname(basis$variables[variable]), focus = focus,
    metric = unname(summary_focus_labels[focus]), unit = if (focus == "dose") "lx\u00b7h" else "min",
    zone = basis$zone, category = basis$category, weighting = weighting,
    group_levels = unique(if (is.null(basis$category)) basis$members$Id else summary_category_label(basis$members$category)))
}
