# Ordered grouping is a recipe operation. Definitions are separate from the
# disposable dplyr columns, so regrouping never recovers previously removed rows.
preparation_grouping_arguments <- function(type, args) {
  if (!identical(type, "grouping") || !is.list(args) ||
      !(identical(sort(names(args)), sort(c("action", "keys"))) ||
        identical(sort(names(args)), sort(c("action", "keys", "timezone", "temporal"))) ||
        identical(sort(names(args)), sort(c("action", "keys", "timezone", "temporal", "other")))))
    abort_llw("Grouping step settings are incomplete or unknown.", "preparation")
  if (!is.character(args$action) || length(args$action) != 1L ||
      is.na(args$action) || !args$action %in% c("set", "add", "remove"))
    abort_llw("Choose Set, Add or Remove grouping keys.", "preparation")
  if (args$action == "remove") {
    if (!is.character(args$keys) || anyNA(args$keys) || anyDuplicated(args$keys) ||
        !all(args$keys %in% names(grouping_keys(legacy = TRUE))))
      abort_llw("Choose supported grouping keys to remove.", "grouping")
    return(list(action = "remove", keys = unname(args$keys)))
  }
  spec <- new_grouping_spec(args$keys, args$timezone %||% "prepared", temporal = args$temporal, other = args$other)
  args$keys <- spec$keys
  if ("timezone" %in% names(args)) {
    args$timezone <- spec$timezone
    args$temporal <- spec$temporal %||% list()
  }
  if (spec$version >= 3L) {
    args$timezone <- spec$timezone
    args$temporal <- spec$temporal
    args$other <- spec$other
  }
  args
}

preparation_change_grouping <- function(spec, args) {
  args <- preparation_grouping_arguments("grouping", args)
  keys <- switch(args$action, set = args$keys,
    add = union(spec$keys, args$keys), remove = setdiff(spec$keys, args$keys))
  zone <- if (args$action == "remove") spec$timezone else args$timezone %||% spec$timezone
  temporal <- utils::modifyList(spec$temporal %||% list(), args$temporal %||% list(), keep.null = TRUE)
  other <- spec$other %||% list()
  for (name in names(args$other)) other[[name]] <- args$other[[name]]
  if (args$action == "add" && !is.null(args$other$category$columns))
    other$category$columns <- unique(c(spec$other$category$columns, spec$other$category$variable,
      args$other$category$columns))
  new_grouping_spec(keys, zone, temporal = temporal, other = other)
}

# An unchanged edit of an old relative operation must retain its old scope.
# For example Remove Category(A) must not also remove old Attached states(B).
preparation_keep_legacy_group_step <- function(step, form, baseline) {
  fields <- names(form)[startsWith(names(form), "grouping_")]
  !is.null(step) && step$type == "grouping" && form$step_type == "grouping" &&
    step$parameters$mapping_version <= 3L &&
    !is.null(baseline) && preparation_same_form(form[fields], baseline[fields])
}

preparation_recipe_grouping <- function(recipe, initial = new_grouping_spec()) {
  spec <- initial
  for (step in recipe$steps)
    if (step$enabled && step$type == "grouping")
      spec <- preparation_change_grouping(spec, step$parameters$arguments)
  spec
}

# Only persistent references need a fingerprint of all the measurements.
preparation_group_input <- function(data, context) {
  list(data = data, timezone = lubridate::tz(data$Datetime), binding = list(), timeline = context$timeline,
    grouping_units = grouping_stage_units(data, context$grouping_units),
    grouping_source_id = context$grouping_source_id)
}

preparation_grouping_source <- function(data, context = list()) {
  source <- preparation_group_input(data, context)
  source$reference <- grouping_hash(list(data, source$grouping_units, source$grouping_source_id))
  source
}

preparation_group_data <- function(data, spec, generated = character(), context = list()) {
  clean <- dplyr::ungroup(data)[setdiff(names(data), unname(generated))]
  grouping_materialize(preparation_group_input(clean, context), spec)
}


preparation_grouping_form_defaults <- function(spec = new_grouping_spec(), coordinates = NULL) {
  settings <- utils::modifyList(grouping_temporal_defaults(), spec$temporal %||% list(), keep.null = TRUE)
  c(list(grouping_timezone = spec$timezone,
    grouping_interval = settings$interval$minutes,
    grouping_day_start = settings$recording_day$start,
    grouping_window_start = settings$clock_window$start,
    grouping_window_end = settings$clock_window$end,
    grouping_latitude = settings$solar$latitude %||% coordinates$latitude %||% NA_real_,
    grouping_longitude = settings$solar$longitude %||% coordinates$longitude %||% NA_real_,
    grouping_depression = settings$solar$depression), grouping_other_form_defaults(spec))
}

preparation_grouping_form_arguments <- function(form) {
  args <- list(action = form$grouping_action, keys = form$grouping_keys)
  if (args$action == "remove") return(args)
  temporal <- grouping_temporal_settings(args$keys, list(
    interval = list(minutes = form$grouping_interval),
    recording_day = list(start = form$grouping_day_start),
    clock_window = list(start = form$grouping_window_start, end = form$grouping_window_end),
    solar = list(latitude = form$grouping_latitude, longitude = form$grouping_longitude,
      depression = form$grouping_depression)))
  if (length(temporal) || form$grouping_timezone != "prepared") {
    args$timezone <- form$grouping_timezone
    args$temporal <- temporal
  }
  if ("solar" %in% names(temporal) &&
      (is.null(temporal$solar$latitude) || is.null(temporal$solar$longitude)))
    abort_llw("Set both latitude and longitude for solar grouping. One coordinate pair applies to all observations.", "grouping")
  if (any(args$keys %in% names(grouping_other_keys()))) {
    args$timezone <- form$grouping_timezone
    args$temporal <- temporal
    args$other <- grouping_other_form_settings(form)
  }
  args
}
