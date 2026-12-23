# Versioned, data-independent definitions. Key order is presentation order;
# membership and downstream calculation references use the canonical key set.
grouping_keys <- function(legacy = FALSE) c(
  participant = "Participant", local_date = "Local date",
  day_type = "Weekday/weekend", weekday = "Day of week", iso_week = "Calendar week",
  local_hour = "Local hour", grouping_temporal_keys(), grouping_other_keys(legacy)
)

new_grouping_spec <- function(keys = c("participant", "local_date"),
                              timezone = "prepared", version = NULL, temporal = NULL, other = NULL) {
  if (!is.character(keys) || anyNA(keys) || anyDuplicated(keys) ||
      !all(keys %in% names(grouping_keys(legacy = TRUE)))) {
    abort_llw("Grouping keys must be unique supported key names.", "grouping")
  }
  advanced <- any(keys %in% names(grouping_temporal_keys()))
  prepared_values <- any(keys %in% names(grouping_other_keys(legacy = TRUE)))
  expected <- if ("category" %in% keys && !is.null(other$category$columns)) 4L else
    if (prepared_values) 3L else if (advanced) 2L else 1L
  if (!is.null(version) && (!is.numeric(version) || length(version) != 1L || is.na(version) || version != expected))
    abort_llw("Unsupported grouping definition version for these keys.", "grouping")
  if (!is.character(timezone) || length(timezone) != 1L || is.na(timezone) ||
      !timezone %in% c("prepared", OlsonNames()))
    abort_llw("Grouping needs a valid timezone or 'prepared'.", "grouping")
  value <- list(version = expected, keys = unname(keys), timezone = timezone)
  if (advanced || prepared_values) value$temporal <- grouping_temporal_settings(keys, temporal)
  if (prepared_values) value$other <- grouping_other_settings(keys, other)
  structure(value, class = c("llw_grouping_spec", "list"))
}

validate_grouping_spec <- function(spec) {
  fields <- c("keys", "timezone", "version", if (is.list(spec) && isTRUE(spec$version %in% 2:4)) "temporal",
    if (is.list(spec) && isTRUE(spec$version %in% 3:4)) "other")
  if (!is.list(spec) || !identical(sort(names(spec)), sort(fields)))
    abort_llw("Grouping definition fields are incomplete or unknown.", "grouping")
  new_grouping_spec(spec$keys, spec$timezone, spec$version, spec$temporal, spec$other)
}

new_plot_grouping <- function(mode = "participant", keys = character(),
                              timezone = "prepared", temporal = NULL, other = NULL) {
  if (!is.character(mode) || length(mode) != 1L || is.na(mode) ||
      !mode %in% c("participant", "inherit", "custom", "pooled"))
    abort_llw("Unknown plot grouping rule.", "grouping")
  spec <- if (mode == "custom") new_grouping_spec(keys, timezone, temporal = temporal, other = other) else
    new_grouping_spec(character())
  # Irrelevant custom values do not make two non-custom rules different.
  list(mode = mode, spec = if (mode == "custom") spec else new_grouping_spec(character()))
}

validate_plot_grouping <- function(rule) {
  if (!is.list(rule) || !identical(sort(names(rule)), c("mode", "spec")))
    abort_llw("Plot grouping fields are incomplete or unknown.", "grouping")
  spec <- grouping_migrate_spec(rule$spec)
  new_plot_grouping(rule$mode, spec$keys, spec$timezone, spec$temporal, spec$other)
}

resolve_plot_grouping <- function(rule, main) {
  rule <- validate_plot_grouping(rule)
  main <- grouping_migrate_spec(main)
  switch(rule$mode, participant = new_grouping_spec("participant"),
         inherit = main, custom = rule$spec, pooled = new_grouping_spec(character()))
}

# Metrics can inherit the applied recipe or explicitly pool its retained rows.
# Each metric instance owns this choice; it never edits the main definition.
resolve_metric_grouping <- function(main, ungrouped = FALSE) {
  if (!is.logical(ungrouped) || length(ungrouped) != 1L || is.na(ungrouped))
    abort_llw("Choose whether this metric uses the main grouping or one pooled group.", "grouping")
  main <- grouping_migrate_spec(main)
  if (ungrouped) new_grouping_spec(character(), main$timezone) else main
}

# JSON is a settings contract, not an R-object deserializer. No data, previews,
# expressions, or opaque serialized R objects are accepted here.
grouping_settings_json <- function(main, plot) {
  main <- grouping_migrate_spec(main)
  plot <- validate_plot_grouping(plot)
  encode_spec <- function(x) {
    value <- unclass(x); value$keys <- I(value$keys)
    if (!is.null(value$other$numeric_bin)) value$other$numeric_bin$cuts <- I(grouping_numeric_text(value$other$numeric_bin$cuts))
    if (!is.null(value$other$attached_state)) value$other$attached_state$columns <- I(value$other$attached_state$columns)
    if (!is.null(value$other$category$columns)) value$other$category$columns <- I(value$other$category$columns)
    value
  }
  jsonlite::toJSON(list(version = 1L, main = encode_spec(main),
    plot = list(mode = plot$mode, spec = encode_spec(plot$spec))),
    auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)
}

grouping_settings_from_json <- function(json) {
  if (!is.character(json) || length(json) != 1L || is.na(json) || nchar(json) > 10000L)
    abort_llw("Grouping settings must be a small JSON document.", "grouping")
  x <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function(e) NULL)
  fields <- function(x, wanted) is.list(x) && identical(sort(names(x)), sort(wanted))
  decode_spec <- function(x) {
    if (!fields(x, c("version", "keys", "timezone", if (isTRUE(x$version %in% 2:4)) "temporal", if (isTRUE(x$version %in% 3:4)) "other")) || !is.list(x$keys) ||
        !is.null(names(x$keys)) || !all(vapply(x$keys, function(k)
          is.character(k) && length(k) == 1L && !is.na(k), logical(1))))
      abort_llw("Invalid grouping definition in JSON settings.", "grouping")
    # Decimal strings preserve all significant digits, including adjacent cuts.
    if (!is.null(x$other$numeric_bin)) {
      cuts <- x$other$numeric_bin$cuts
      if (!is.list(cuts) || !is.null(names(cuts)) || !all(vapply(cuts, function(v)
          is.character(v) && length(v) == 1L && !is.na(v), logical(1))))
        abort_llw("Numeric cut points in settings must be decimal strings.", "grouping")
      x$other$numeric_bin$cuts <- grouping_parse_cuts(paste(unlist(cuts), collapse = ","))
    }
    new_grouping_spec(as.character(unlist(x$keys)), x$timezone, x$version, x$temporal, x$other)
  }
  if (!fields(x, c("version", "main", "plot")) || !identical(x$version, 1L) ||
      !fields(x$plot, c("mode", "spec")))
    abort_llw("Unsupported grouping settings document.", "grouping")
  main <- grouping_migrate_spec(decode_spec(x$main))
  plot <- grouping_migrate_spec(decode_spec(x$plot$spec))
  list(main = main, plot = new_plot_grouping(x$plot$mode, plot$keys, plot$timezone, plot$temporal, plot$other))
}

grouping_hash <- function(x) digest::digest(x, algo = "sha256")

grouping_source <- function(record) {
  record <- validate_dataset_record(record)
  grouping_source_data(record, unserialize(record$prepared_payload))
}

# The caller has validated the record and holds its full prepared table.
grouping_source_data <- function(record, data) {
  if (!inherits(data[["Datetime"]], "POSIXct"))
    abort_llw(dataset_timestamp_requirement(), "grouping")
  if (!"Id" %in% names(data) || !(is.character(data$Id) || is.factor(data$Id)))
    abort_llw("Grouping requires a participant Id column.", "grouping")
  zone <- attr(data$Datetime, "tzone")
  if (length(zone) != 1L || is.na(zone) || !zone %in% OlsonNames())
    abort_llw("Prepared timestamps need one explicit valid timezone.", "grouping")
  if (any(!is.finite(as.numeric(data$Datetime)) & !is.na(data$Datetime)))
    abort_llw("Prepared timestamps contain non-finite instants.", "grouping")
  binding <- list(dataset_id = record$id, raw_checksum = record$raw_checksum,
    prepared_checksum = sha256_raw(record$prepared_payload),
    recipe = recipe_fingerprint(record$recipe))
  context <- grouping_record_context(record, data)
  binding$grouping_context <- grouping_hash(context)
  c(list(data = data, timezone = zone, binding = binding, timeline = record$analysis_settings$timeline,
       reference = grouping_hash(binding), label = record$display_name), context)
}

grouping_participant <- function(x) {
  id <- as.character(x)
  ids <- unique(id)
  position <- match(id, ids)
  ids[!is.na(ids) & !nzchar(trimws(ids))] <- NA_character_
  ids[position]
}

# Non-temporal partitions need no calendar. Summaries still
# use grouping_key_frame() because they report participant-days and dates.
grouping_partition_frame <- function(source, spec) {
  if (all(spec$keys %in% c("participant", names(grouping_other_keys())))) {
    frame <- data.frame(participant = grouping_participant(source$data$Id))
    return(grouping_attach_other(frame, source, spec))
  }
  grouping_key_frame(source, spec = spec, selected_only = TRUE)
}

grouping_key_frame <- function(source, timezone = "prepared", spec = NULL, selected_only = FALSE) {
  if (!is.null(spec)) timezone <- spec$timezone
  timezone <- new_grouping_spec(character(), timezone)$timezone
  zone <- if (timezone == "prepared") source$timezone else timezone
  id <- grouping_participant(source$data$Id)
  # Resolve each instant once in the requested zone. Dates and participants
  # are also needed for the summary, even for an ungrouped calculation.
  local <- as.POSIXlt(source$data$Datetime, tz = zone)
  date <- local_calendar_dates(local)
  frame <- data.frame(participant = id, local_date = date, stringsAsFactors = FALSE)
  if (!selected_only || any(spec$keys %in% c("day_type", "weekday"))) {
    weekday <- local$wday
    weekday[weekday == 0L] <- 7L
    frame$day_type <- ifelse(is.na(weekday), NA_character_, ifelse(weekday >= 6L, "Weekend", "Weekday"))
    frame$weekday <- factor(weekday, levels = 1:7,
      labels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"))
  }
  if (!selected_only || "iso_week" %in% spec$keys) {
    days <- unique(date)
    frame$iso_week <- format(days, "%G-W%V")[match(date, days)]
  }
  if (!selected_only || "local_hour" %in% spec$keys)
    frame$local_hour <- format(local, "%Y-%m-%d %H:00 %z", tz = zone)
  if (!is.null(spec) && spec$version >= 2L)
    frame <- cbind(frame, grouping_temporal_frame(source, spec, date))
  grouping_attach_other(frame, source, spec)
}

grouping_attach_other <- function(frame, source, spec) {
  if (!is.null(spec) && spec$version >= 3L) {
    other <- grouping_other_frame(source, spec)
    frame <- cbind(frame, other)
    attr(frame, "category_components") <- attr(other, "category_components")
    attr(frame, "include_unused") <- attr(other, "include_unused")
  }
  frame
}

grouping_partition_input <- function(frame, keys) {
  components <- attr(frame, "category_components")
  expand <- "category" %in% keys && isTRUE(attr(frame, "include_unused")) && nrow(frame) > 0L
  values <- list(); owners <- character()
  for (key in keys) {
    if (key == "category" && !is.null(components)) {
      added <- as.list(components)
      names(added) <- paste0(".category", seq_along(added))
    } else {
      added <- stats::setNames(list(frame[[key]]), key)
      # Only explicitly selected categorical factors expand their levels.
      if (expand && is.factor(added[[1L]])) added[[1L]] <- as.character(added[[1L]])
    }
    values <- c(values, added); owners <- c(owners, rep(key, length(added)))
  }
  data <- as.data.frame(values, stringsAsFactors = FALSE)
  if (expand) {
    factors <- vapply(data, is.factor, logical(1))
    levels <- vapply(data[factors], function(x) length(levels(x)) + as.integer(anyNA(x) && !anyNA(levels(x))), integer(1))
    strata <- if (all(factors)) 1L else nrow(unique(data[!factors]))
    projected <- prod(as.double(levels)) * strata
    if (!is.finite(projected) || projected > 50000)
      abort_llw("Possible factor combinations exceed the 50,000-group expansion limit. Reduce the selected columns or levels, filter the data, or turn this option off.", "resource")
    # dplyr expands recursively in key order. Put observed strata first so
    # empty factor combinations retain their real nonfactor values, not NA.
    order <- c(which(!factors), which(factors))
    data <- data[order]; owners <- owners[order]
  }
  list(data = data, owners = owners, expand = expand,
    category_names = if (length(components)) stats::setNames(names(components), paste0(".category", seq_along(components))) else character())
}

# dplyr's factor expansion also crosses ordinary missing codes with other
# factors. Keep those combinations only when observed. An explicit NA level
# has a nonmissing factor code and remains part of the declared level product.
grouping_group_by <- function(data, columns, expand = FALSE) {
  grouped <- dplyr::group_by(data, dplyr::across(dplyr::all_of(columns)), .drop = !expand)
  if (expand) {
    groups <- dplyr::group_data(grouped)
    factors <- groups[columns[vapply(groups[columns], is.factor, logical(1))]]
    missing <- Reduce(`|`, lapply(factors, is.na), init = rep(FALSE, nrow(groups)))
    discard <- missing & lengths(groups$.rows) == 0L
    if (any(discard)) {
      groups <- groups[!discard, , drop = FALSE]
      attr(groups, ".drop") <- FALSE
      grouped <- dplyr::new_grouped_df(dplyr::ungroup(grouped), groups)
    }
  }
  grouped
}

grouping_partition <- function(frame, keys) {
  if (!length(keys)) return(list(keys = data.frame(.pooled = if (nrow(frame)) "All observations" else character()),
    rows = if (nrow(frame)) list(seq_len(nrow(frame))) else list(),
    index = rep.int(1L, nrow(frame))))
  input <- grouping_partition_input(frame, keys)
  grouped <- grouping_group_by(input$data, names(input$data), input$expand)
  groups <- dplyr::group_data(grouped)
  labels <- stats::setNames(lapply(keys, function(key) {
    columns <- which(input$owners == key)
    if (key == "category" && length(input$category_names)) {
      parts <- as.data.frame(groups[columns]); names(parts) <- unname(input$category_names[names(parts)])
      parts <- parts[sort(names(parts))]
      grouping_category_labels(parts)
    } else groups[[columns]]
  }), keys)
  list(keys = as.data.frame(labels, check.names = FALSE), rows = groups$.rows,
       index = dplyr::group_indices(grouped))
}

grouping_reference <- function(source, spec, presentation = FALSE) {
  spec <- validate_grouping_spec(spec)
  keys <- if (presentation) spec$keys else names(grouping_keys(legacy = TRUE))[names(grouping_keys(legacy = TRUE)) %in% spec$keys]
  zone <- if (any(keys != "participant")) {
    if (spec$timezone == "prepared") source$timezone else spec$timezone
  } else NULL
  grouping_hash(list(version = spec$version, source = source$reference, keys = keys, timezone = zone, temporal = spec$temporal, other = spec$other))
}

grouping_evaluate <- function(source, spec = new_grouping_spec()) {
  spec <- grouping_migrate_spec(spec)
  frame <- grouping_key_frame(source, spec = spec, selected_only = TRUE)
  canonical <- names(grouping_keys())[names(grouping_keys()) %in% spec$keys]
  partition <- grouping_partition(frame, canonical)
  sizes <- lengths(partition$rows)
  known <- function(x) {
    if (!inherits(x, "Date")) x <- as.character(x)
    length(unique(x[!is.na(x)]))
  }
  marginal <- data.frame(key = spec$keys,
    distinct = vapply(frame[spec$keys], known, integer(1)),
    missing_rows = vapply(frame[spec$keys], function(x) sum(is.na(x)), integer(1)),
    row.names = NULL)
  counts <- vapply(seq_along(spec$keys), function(i) {
    prefix <- spec$keys[seq_len(i)]
    n <- if (identical(prefix, canonical)) sizes else lengths(grouping_partition(frame, prefix)$rows)
    c(length(n), sum(n > 0L))
  }, integer(2))
  hierarchy <- data.frame(key = spec$keys, groups = counts[1L, ], observed = counts[2L, ])
  components <- attr(frame, "category_components")
  category_counts <- if (!is.null(components)) data.frame(column = names(components),
    observed = vapply(components, known, integer(1)), missing = vapply(components, function(x) sum(is.na(as.character(x))), integer(1))) else NULL
  valid_days <- frame[!is.na(frame$participant) & !is.na(frame$local_date),
                      c("participant", "local_date"), drop = FALSE]
  days <- dplyr::distinct(valid_days)
  participant_days <- dplyr::count(days, .data$participant, name = "days")
  dates <- frame$local_date[!is.na(frame$local_date)]
  missing_values <- vapply(source$data[vapply(source$data, is.numeric, logical(1))],
                           function(x) sum(is.na(x)), integer(1))
  list(spec = spec, binding = source$binding,
    calculation_ref = grouping_reference(source, spec),
    presentation_ref = grouping_reference(source, spec, TRUE),
    timezone = if (spec$timezone == "prepared") source$timezone else spec$timezone,
    group_keys = if (length(spec$keys)) partition$keys[spec$keys] else partition$keys,
    group_rows = partition$rows, group_index = partition$index,
    groups = length(partition$rows), observed_groups = sum(sizes > 0L), empty_groups = sum(sizes == 0L),
    rows = nrow(frame), sizes = sizes, category_counts = category_counts,
    marginal = marginal, hierarchy = hierarchy,
    participants = known(frame$participant), dates = known(frame$local_date),
    participant_days = participant_days, n_participant_days = nrow(days),
    date_range = if (length(dates)) range(dates) else as.Date(c(NA_character_, NA_character_)),
    missing_participant_rows = sum(is.na(frame$participant)),
    missing_timestamp_rows = sum(is.na(source$data$Datetime)),
    missing_values = missing_values,
    temporal_notes = grouping_temporal_description(spec),
    other_notes = grouping_other_notes(source, spec),
    unknown_solar_rows = if ("photoperiod" %in% names(frame)) sum(frame$photoperiod == "Unknown solar period" |
      if ("photoperiod_counter" %in% spec$keys) grepl("Unknown solar period", frame$photoperiod_counter, fixed = TRUE) else FALSE, na.rm = TRUE) else 0L,
    coverage = NULL,
    coverage_note = "Coverage requires an intended recording window. Grouping alone does not define one.")
}

# Downstream consumers get a disposable grouped view and an explicit column map.
# Original columns, row order, and the dataset record remain unchanged.
grouping_materialize <- function(source, spec) {
  spec <- grouping_migrate_spec(spec)
  data <- dplyr::ungroup(source$data)
  keys <- grouping_partition_frame(source, spec)
  if (!length(spec$keys)) return(list(data = data, columns = stats::setNames(character(), character())))
  input <- grouping_partition_input(keys, spec$keys)
  generated <- utils::tail(make.unique(c(names(data), paste0(".llw_group_", input$owners))), ncol(input$data))
  for (i in seq_along(generated)) data[[generated[[i]]]] <- input$data[[i]]
  list(data = grouping_group_by(data, generated, input$expand),
       columns = stats::setNames(generated, input$owners))
}
