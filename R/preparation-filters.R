# Typed selection arguments only. No user-supplied expressions are evaluated.
preparation_filter_arguments <- function(type, args) {
  expected <- switch(
    type,
    variable = c(
      "variable",
      "mode",
      "values",
      "lower",
      "upper",
      "outside",
      "missing"
    ),
    photoperiod = c(
      "method",
      "state",
      "latitude",
      "longitude",
      "solar_depression",
      "missing"
    ),
    coverage = if (is.list(args) && "mode" %in% names(args))
      c("variable", "threshold", "basis", "mode", "unit") else
      c("variable", "minimum", "basis")
  )
  if (type == "coverage" && is.list(args) && "epoch_seconds" %in% names(args))
    expected <- c(expected, "epoch_seconds")
  if (
    !is.list(args) ||
      !setequal(names(args), expected) ||
      anyDuplicated(names(args))
  )
    abort_llw(
      "The filter arguments are incomplete or unsupported.",
      "preparation"
    )
  args <- args[expected]
  assert_serializable_value(args, "filter arguments")
  for (field in intersect(
    c("mode", "method", "state", "basis", "missing", "unit"),
    names(args)
  ))
    assert_scalar_string(args[[field]], field)
  if (
    type %in%
      c("variable", "photoperiod") &&
      !identical(length(args$missing), 1L)
  )
    abort_llw("Choose how to handle missing values.", "preparation")
  if (
    type %in%
      c("variable", "photoperiod") &&
      !args$missing %in% c("keep", "drop", "only")
  )
    abort_llw("Choose how to handle missing values.", "preparation")
  finite_scalar <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
  if (type == "variable") {
    assert_scalar_string(args$variable, "variable")
    if (!args$mode %in% c("categories", "range"))
      abort_llw("Choose categories or a numeric interval.", "preparation")
    if (
      !is.logical(args$outside) ||
        length(args$outside) != 1L ||
        is.na(args$outside)
    )
      abort_llw(
        "Choose whether to keep matching or other values.",
        "preparation"
      )
    if (!is.character(args$values))
      abort_llw("Choose categorical values from the source.", "preparation")
    if (
      args$missing != "only" &&
        args$mode == "categories" &&
        !length(args$values)
    )
      abort_llw("Choose at least one category.", "preparation")
    if (
      args$missing != "only" &&
        args$mode == "range" &&
        (!finite_scalar(args$lower) ||
          !finite_scalar(args$upper) ||
          args$lower > args$upper)
    )
      abort_llw(
        "Enter a finite lower and upper bound, with lower no greater than upper.",
        "preparation"
      )
  } else if (type == "photoperiod") {
    if (
      !args$method %in% c("existing", "coordinates") ||
        !args$state %in% c("day", "night")
    )
      abort_llw(
        "Choose a day/night source and the period to keep.",
        "preparation"
      )
    if (
      args$method == "coordinates" &&
        (!finite_scalar(args$latitude) ||
          abs(args$latitude) > 90 ||
          !finite_scalar(args$longitude) ||
          abs(args$longitude) > 180 ||
          !finite_scalar(args$solar_depression) ||
          !args$solar_depression %in% c(0, 6, 12, 18))
    )
      abort_llw(
        "Enter valid latitude and longitude and choose a solar-depression definition.",
        "preparation"
      )
  } else {
    assert_scalar_string(args$variable, "coverage variable")
    if ("epoch_seconds" %in% names(args) &&
        (!finite_scalar(args$epoch_seconds) || args$epoch_seconds <= 0))
      abort_llw("Enter a finite sampling interval greater than zero, in seconds.", "preparation")
    if (
      !args$basis %in%
        c("full_day", "observed_span", "full_group", "observed_group")
    )
      abort_llw("Choose a supported coverage basis.", "preparation")
    if ("mode" %in% names(args)) {
      if (
        !args$mode %in% c("available_duration", "missing_duration") ||
          !args$unit %in% c("seconds", "minutes", "hours", "days")
      )
        abort_llw(
          "Choose an available or missing duration and a supported unit.",
          "preparation"
        )
      if (
        !finite_scalar(args$threshold) ||
          args$threshold < 0 ||
          (args$mode == "available_duration" && args$threshold == 0) ||
          !is.finite(args$threshold * preparation_coverage_seconds(args$unit))
      )
        abort_llw(
          "Enter a finite duration. Minimum available duration must be greater than zero; maximum missing duration may be zero.",
          "preparation"
        )
    } else if (
      !finite_scalar(args$minimum) || args$minimum < 0 || args$minimum > 100
    )
      abort_llw(
        "Choose a minimum from 0 to 100%.",
        "preparation"
      )
  }
  args
}

preparation_coverage_seconds <- function(unit)
  switch(unit, seconds = 1, minutes = 60, hours = 3600, days = 86400)

preparation_coverage_threshold <- function(args) {
  if (is.null(args$mode)) return(1 - args$minimum / 100)
  duration <- lubridate::dseconds(
    args$threshold * preparation_coverage_seconds(args$unit)
  )
  if (args$mode == "available_duration") -duration else duration
}

preparation_keep_missing <- function(keep, missing, policy) {
  if (policy == "only") return(missing)
  keep[missing] <- identical(policy, "keep")
  keep[is.na(keep)] <- FALSE
  keep
}

preparation_filter_variable <- function(data, args) {
  value <- data[[args$variable]]
  keep <- if (args$mode == "range")
    value >= args$lower & value <= args$upper else
    as.character(value) %in% args$values
  if (args$outside) keep <- !keep
  data[
    preparation_keep_missing(keep, is.na(value), args$missing),
    ,
    drop = FALSE
  ]
}

preparation_filter_photoperiod <- function(data, args) {
  state <- if (args$method == "existing")
    as.character(data$photoperiod.state) else {
    periods <- LightLogR::add_photoperiod(
      data.frame(Datetime = data$Datetime),
      coordinates = c(args$latitude, args$longitude),
      Datetime.colname = Datetime,
      solarDep = args$solar_depression
    )
    as.character(periods$photoperiod.state)
  }
  state[!state %in% c("day", "night")] <- NA_character_
  data[
    preparation_keep_missing(state == args$state, is.na(state), args$missing),
    ,
    drop = FALSE
  ]
}

preparation_filter_coverage <- function(data, args, context, version = 2L,
                                      details = FALSE) {
  # Use the public LightLogR definition on a temporary analysis view. Return
  # only exact original rows, never the gap-expanded working table.
  keys <- if (identical(version, 1L)) context$identity_columns else
    dplyr::group_vars(data)
  by_date <- args$basis %in% c("full_day", "observed_span")
  handle_gaps <- args$basis %in% c("full_day", "full_group")
  work <- as.data.frame(data[unique(c(keys, "Datetime", args$variable))])
  marker <- utils::tail(make.unique(c(names(work), ".llw_coverage_row")), 1L)
  work[[marker]] <- seq_len(nrow(data))
  if (length(keys))
    work <- dplyr::group_by(work, dplyr::across(dplyr::all_of(keys)))
  # Conservative expansion bound uses the shortest positive source interval.
  # This is a memory preflight, not an alternate coverage calculation.
  if (handle_gaps) {
    projected <- sum(vapply(
      dplyr::group_rows(work),
      function(index) {
        times <- sort(unique(as.numeric(work$Datetime[index])))
        gaps <- diff(times)
        if (!length(gaps)) return(1)
        epoch <- args$epoch_seconds %||% min(gaps[gaps > 0])
        (diff(range(times)) + 2 * 90000) / epoch + 1
      },
      numeric(1)
    ))
    if (!is.finite(projected) || projected > max(100000, 4 * context$rows))
      abort_llw(
        "Coverage including gaps would create too many temporary rows. Use observed coverage or a shorter input recording.",
        "resource"
      )
  }
  variable <- rlang::sym(args$variable)
  if (is.null(args$epoch_seconds)) {
    # Existing recipes continue to use the public function without changing
    # its interval inference, grouping, missingness or threshold definitions.
    automatic <- function(report) LightLogR::remove_partial_data(
      work, Variable.colname = !!variable,
      threshold.missing = preparation_coverage_threshold(args),
      by.date = by_date, Datetime.colname = Datetime,
      show.result = report, handle.gaps = handle_gaps)
    kept <- automatic(FALSE)
    report <- if (details) automatic(TRUE) else NULL
  } else {
    # Mirror durations(): each non-NA / NA row contributes one sampling
    # interval. Duplicate and off-grid rows retain the public row-count policy.
    assessment <- work
    if (by_date) {
      day <- utils::tail(make.unique(c(names(assessment), ".date")), 1L)
      assessment[[day]] <- lubridate::date(assessment$Datetime)
      assessment <- dplyr::group_by(assessment,
        dplyr::across(dplyr::all_of(c(keys, day))))
    }
    report_keys <- dplyr::group_keys(assessment)
    rows <- dplyr::group_rows(assessment)
    records <- lapply(rows, function(index) {
      part <- dplyr::ungroup(assessment[index, , drop = FALSE])
      # Preserve Automatic's singleton policy. Supplying an interval does not
      # make a one-timestamp group evaluable or give it full-day support.
      evaluable <- length(unique(part$Datetime)) > 1L
      if (handle_gaps && evaluable)
        part <- LightLogR::gap_handler(part, Datetime.colname = Datetime,
          epoch = lubridate::dseconds(args$epoch_seconds), full.days = TRUE)
      available <- sum(!is.na(part[[args$variable]])) * args$epoch_seconds
      missing <- sum(is.na(part[[args$variable]])) * args$epoch_seconds
      total <- available + missing
      if (!is.finite(total))
        abort_llw("The sampling interval produces a duration that is too large. Choose a smaller interval.", "preparation")
      missing_pct <- missing / total
      pass <- evaluable && total > 0 && if (is.null(args$mode))
        100 * available / total >= args$minimum else if (args$mode == "available_duration")
        available >= args$threshold * preparation_coverage_seconds(args$unit) else
        missing <= args$threshold * preparation_coverage_seconds(args$unit)
      data.frame(duration = available, missing = missing, total = total,
        interval = args$epoch_seconds, missing_pct = if (evaluable) missing_pct else NA_real_,
        marked.for.removal = !pass, evaluable = evaluable)
    })
    report <- cbind(report_keys, dplyr::bind_rows(records))
    passed <- which(!report$marked.for.removal)
    kept <- assessment[unlist(rows[passed], use.names = FALSE), , drop = FALSE]
  }
  output <- data[sort(unique(kept[[marker]])), , drop = FALSE]
  if (!details) return(output)
  list(data = output, note = preparation_coverage_note(report, args))
}

preparation_coverage_note <- function(report, args) {
  # Reports describe the actual assessment before the group filter, including
  # failed groups. LightLogR durations and manual numeric seconds share this view.
  report <- as.data.frame(report)
  measures <- c("duration", "missing", "total", "interval", "missing_pct",
    "threshold", "marked.for.removal", "evaluable")
  table <- as.data.frame(report[setdiff(names(report), measures)])
  table$`Available hours` <- as.numeric(report$duration) / 3600
  table$`Missing hours` <- as.numeric(report$missing) / 3600
  table$`Interval (s)` <- as.numeric(report$interval)
  table$`Coverage (%)` <- round(100 * (1 - report$missing_pct), 3)
  evaluable <- report$evaluable %||% is.finite(report$missing_pct)
  table$Result <- ifelse(!evaluable, "Remove (unevaluable)",
    ifelse(report$marked.for.removal, "Remove", "Keep"))
  list(type = "coverage", variable = args$variable,
    groups = nrow(report), passed = sum(!report$marked.for.removal),
    coverage = table, basis = switch(args$basis,
      full_day = "Each local day within the current groups, including gaps and full-day boundaries.",
      observed_span = "Observed rows within each local day and current group.",
      full_group = "Each whole current group, including gaps and full-day boundaries.",
      observed_group = "Observed rows within each whole current group."),
    interval = if (is.null(args$epoch_seconds)) "Automatic, inferred for each assessment group." else
      paste("Manual:", args$epoch_seconds, "seconds per row."))
}

preparation_variable_context <- function(raw) {
  eligible <- vapply(
    raw,
    function(x) is.atomic(x) && !inherits(x, c("POSIXt", "Date")),
    logical(1)
  )
  lapply(raw[eligible], function(x) {
    is_numeric <- is.numeric(x) && !is.factor(x)
    values <- unique(x[!is.na(x)])
    levels <- sort(as.character(utils::head(values, 500L)))
    finite <- if (is_numeric) x[is.finite(x)] else numeric()
    list(
      numeric = is_numeric,
      categorical = is.character(x) || is.factor(x) || is.logical(x),
      binary = (is.logical(x) || is_numeric) && all(is.na(x) | x %in% c(0, 1)),
      categories = utils::head(levels, 500L),
      categories_complete = length(values) <= 500L,
      lower = if (length(finite)) min(finite) else 0,
      upper = if (length(finite)) max(finite) else 1,
      missing = sum(is.na(x))
    )
  })
}
