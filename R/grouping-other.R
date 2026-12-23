# Definitions and evaluation for prepared-value keys. These helpers never
# attach states, convert measurements or expand the observation table.
grouping_other_keys <- function(legacy = FALSE) c(source = "Source dataset", recording = "Recording (saved)",
  numeric_bin = "Numeric bins", category = "Categories", if (legacy) c(attached_state = "Attached states"))

# Saved Recording definitions still use their qualified identities. New recipes
# use Categories with the identifier columns the user wants to keep separate.
grouping_key_choices <- function() grouping_keys()[setdiff(names(grouping_keys()), "recording")]

grouping_configured_keys <- function() c(names(grouping_temporal_keys()),
  "numeric_bin", "category")

grouping_other_settings <- function(keys, settings = NULL) {
  settings <- settings %||% list()
  if (!is.list(settings) || anyDuplicated(names(settings)) ||
      !all(names(settings) %in% c("numeric_bin", "category", "attached_state")))
    abort_llw("Unknown prepared-value grouping settings.", "grouping")
  result <- list()
  fields <- function(value, expected) is.list(value) && identical(sort(names(value)), sort(expected))
  column <- function(value) is.character(value) && length(value) == 1L && !is.na(value) && nzchar(value)
  if ("numeric_bin" %in% keys) {
    x <- settings$numeric_bin
    if (!fields(x, c("variable", "cuts")) || !column(x$variable))
      abort_llw("Numeric bins: choose one numeric variable and enter cut points.", "grouping")
    cuts <- x$cuts
    if (is.list(cuts) && is.null(names(cuts)) && all(vapply(cuts, function(v)
        is.numeric(v) && length(v) == 1L, logical(1)))) cuts <- unlist(cuts)
    if (!is.numeric(cuts) || !length(cuts) || length(cuts) > 100L ||
        any(!is.finite(cuts)) || any(diff(cuts) <= 0))
      abort_llw("Numeric bins: enter 1 to 100 finite cut points in strictly increasing order.", "grouping")
    result$numeric_bin <- list(variable = x$variable, cuts = as.numeric(cuts))
  }
  if ("category" %in% keys) {
    x <- settings$category
    if (fields(x, "variable") && column(x$variable)) {
      result$category <- list(variable = x$variable) # Version 3 reader.
    } else {
      columns <- x$columns
      if (is.list(columns) && is.null(names(columns)) && all(vapply(columns, column, logical(1))))
        columns <- as.character(unlist(columns))
      if (!fields(x, c("columns", "include_unused")) || !is.character(columns) || !length(columns) ||
          anyNA(columns) || any(!nzchar(columns)) || anyDuplicated(columns))
        abort_llw("Categories: select at least one distinct categorical column.", "grouping")
      if (!is.logical(x$include_unused) || length(x$include_unused) != 1L || is.na(x$include_unused))
        abort_llw("Categories: choose whether to keep unused factor levels.", "grouping")
      result$category <- list(columns = sort(unname(columns)), include_unused = x$include_unused)
    }
  }
  if ("attached_state" %in% keys) {
    x <- settings$attached_state
    columns <- x$columns
    if (is.list(columns) && is.null(names(columns)) && all(vapply(columns, column, logical(1))))
      columns <- as.character(unlist(columns))
    if (!fields(x, "columns") || !is.character(columns) || !length(columns) ||
        anyNA(columns) || any(!nzchar(columns)) || anyDuplicated(columns))
      abort_llw("Attached states: select at least one distinct logical or 0/1 state column.", "grouping")
    result$attached_state <- list(columns = sort(unname(columns)))
  }
  result
}

grouping_numeric_text <- function(x) vapply(x, function(value)
  sprintf("%.17g", value), character(1))

grouping_parse_cuts <- function(text) {
  tokens <- trimws(strsplit(text, ",", fixed = TRUE)[[1L]])
  if (!length(tokens) || any(!grepl("^[+-]?(0|[1-9][0-9]*)([.][0-9]+)?([eE][+-]?[0-9]+)?$", tokens)))
    return(NA_real_)
  # jsonlite's decimal reader preserves the round trip for extreme finite
  # doubles too. Base as.numeric(text) on supported R platforms can shift them.
  tokens <- sub("^\\+", "", tokens)
  tryCatch(as.numeric(jsonlite::fromJSON(paste0("[", paste(tokens, collapse = ","), "]"))),
    error = function(e) NA_real_)
}

grouping_single_source_id <- function(record) {
  if (length(record$provenance$append_merge$source_records) ||
      length(record$source_manifest$details$source_records)) return(NULL)
  sources <- record$metadata_bundle$sources
  if (length(sources) != 1L) return(NULL)
  source <- sources[[1L]]
  # One namespace can wrap several datasets. Follow nested bundles and inspect
  # retained typed identities before allowing a single-source fallback.
  while (inherits(source$records$metadata_bundle, "llw_metadata_bundle")) {
    sources <- source$records$metadata_bundle$sources
    if (length(sources) != 1L) return(NULL)
    source <- sources[[1L]]
  }
  tables <- Filter(function(x) is.data.frame(x) && "dataset_id" %in% names(x), source$records)
  ids <- unique(unlist(lapply(tables, function(x) grouping_identity_text(x$dataset_id)), use.names = FALSE))
  if (length(ids)) return(if (length(ids) == 1L && !is.na(ids)) ids[[1L]] else NULL)
  if (isTRUE(source$provenance$legacy_record)) record$id else NULL
}

grouping_other_form_defaults <- function(spec) {
  spec <- grouping_migrate_spec(spec)
  x <- spec$other
  list(grouping_bin_variable = x$numeric_bin$variable %||% "",
    grouping_bin_cuts = paste(grouping_numeric_text(x$numeric_bin$cuts %||% c(10, 100, 250)), collapse = ", "),
    grouping_category_columns = x$category$columns %||% character(),
    grouping_category_unused = isTRUE(x$category$include_unused))
}

grouping_other_form_settings <- function(form) grouping_other_settings(form$grouping_keys, list(
  numeric_bin = list(variable = form$grouping_bin_variable, cuts = grouping_parse_cuts(form$grouping_bin_cuts)),
  category = list(columns = form$grouping_category_columns, include_unused = isTRUE(form$grouping_category_unused))))

# Preserve legacy recipe execution, but consolidate complete definitions at UI
# and display boundaries. An explicit plot copy upgrades its own contents.
grouping_migrate_spec <- function(spec) {
  spec <- validate_grouping_spec(spec)
  if (!any(c("category", "attached_state") %in% spec$keys)) return(spec)
  columns <- unique(c(spec$other$category$columns, spec$other$category$variable,
    spec$other$attached_state$columns))
  other <- spec$other
  other$category <- list(columns = columns, include_unused = isTRUE(other$category$include_unused))
  other$attached_state <- NULL
  keys <- unique(ifelse(spec$keys == "attached_state", "category", spec$keys))
  new_grouping_spec(keys, spec$timezone, temporal = spec$temporal, other = other)
}

grouping_category_components <- function(source, settings) {
  columns <- settings$columns %||% settings$variable
  values <- stats::setNames(lapply(columns, function(name) {
    x <- grouping_other_variable(source, name, "Categories")
    if (!(is.character(x) || is.factor(x) || is.logical(x) ||
        (is.numeric(x) && !inherits(x, c("POSIXt", "Date")) && all(is.na(x) | x %in% c(0, 1)))))
      abort_llw(paste0("Categories: '", name, "' must be character, factor, logical or numeric 0/1 at this step."), "grouping")
    out <- grouping_quoted(x)
    if (is.factor(x) && isTRUE(settings$include_unused))
      out <- factor(out, levels = grouping_quoted(levels(x)), exclude = NULL)
    out
  }), columns)
  as.data.frame(values, check.names = FALSE, stringsAsFactors = FALSE)
}

grouping_category_labels <- function(components) {
  if (ncol(components) == 1L) return(as.character(components[[1L]]))
  parts <- Map(function(x, name) {
    x <- as.character(x)
    paste0(grouping_quoted(name), "=", ifelse(is.na(x), "(missing)", x))
  }, components, names(components))
  if (!nrow(components)) character() else do.call(paste, c(parts, list(sep = "; ")))
}

grouping_record_context <- function(record, data, raw = FALSE) {
  # At the beginning of a recipe no later transformation may supply metadata.
  if (raw) record$recipe <- new_recipe()
  columns <- names(data)[vapply(data, function(x) is.numeric(x) &&
    !inherits(x, c("POSIXt", "Date")), logical(1))]
  units <- stats::setNames(lapply(columns, function(name) {
    info <- dashboard_variable_metadata(record, name)
    candidates <- info$candidates
    mappings <- metadata_variable_source_mappings(record, info$source_variable %||% name)
    if (nrow(candidates)) {
      bindings <- stats::setNames(vapply(mappings, `[[`, "", "session_source_dataset_id"),
        vapply(mappings, `[[`, "", "namespace_id"))
      candidates$session_source_id <- unname(bindings[candidates$namespace_id])
    }
    # A derived-variable override describes that whole prepared variable.
    if (!is.null(info$source_variable) && identical(info$unit_provenance, "LightLogWeb overlay"))
      candidates <- NULL
    list(unit = info$unit, conflict = grepl("varies by retained source", info$unit, fixed = TRUE),
      candidates = candidates, transformed = startsWith(info$unit, "transformed values; source:"))
  }), columns)
  list(grouping_source_id = grouping_single_source_id(record), grouping_units = grouping_stage_units(data, units))
}

# Reuse M7's effective, qualified inventory. A filter can remove a conflicting
# source; an unknown row identity cannot be used to discard candidate units.
grouping_stage_units <- function(data, units) {
  lapply(units, function(info) {
    candidates <- info$candidates
    if (is.null(candidates) || !nrow(candidates) || !nrow(data)) return(info)
    identity <- unique(data[intersect(c("llw_source_dataset_id", "file_group_id"), names(data))])
    if (!ncol(identity)) return(info)
    namespaces <- unique(grouping_identity_text(candidates$namespace_id))
    datasets <- unique(grouping_identity_text(candidates$source_dataset_id))
    known_single_source <- length(namespaces) == 1L && !anyNA(namespaces) &&
      length(datasets) == 1L && !anyNA(datasets)
    selected <- integer(); unmatched <- FALSE
    for (i in seq_len(nrow(identity))) {
      rows <- seq_len(nrow(candidates))
      source <- if ("llw_source_dataset_id" %in% names(identity)) grouping_identity_text(identity$llw_source_dataset_id[[i]]) else NA_character_
      if (!is.na(source)) rows <- rows[source == candidates$namespace_id[rows] |
        (!is.na(candidates$session_source_id[rows]) & source == candidates$session_source_id[rows]) |
        (!is.na(candidates$source_dataset_id[rows]) & source == candidates$source_dataset_id[rows])]
      file <- if ("file_group_id" %in% names(identity)) grouping_identity_text(identity$file_group_id[[i]]) else NA_character_
      qualified_file <- !is.na(source) || (!"llw_source_dataset_id" %in% names(identity) &&
        known_single_source)
      if (!is.na(file) && qualified_file) {
        candidate_file <- grouping_identity_text(candidates$file_group_id[rows])
        rows <- rows[is.na(candidate_file) | file == candidate_file]
      }
      if (!length(rows)) unmatched <- TRUE
      selected <- union(selected, rows)
    }
    values <- grouping_identity_text(candidates$unit[selected])
    if (unmatched) values <- c(values, grouping_identity_text(candidates$unit), NA_character_)
    known <- unique(values[!is.na(values)])
    # Completely unspecified inventory units keep the existing factual fallback.
    if (!length(known) && !unmatched) return(info)
    conflict <- length(known) > 1L || ((anyNA(values) || unmatched) && length(known) > 0L)
    unit <- if (conflict) "varies by retained source" else if (length(known) == 1L) known[[1L]] else "unit not specified"
    if (isTRUE(info$transformed)) unit <- paste0("transformed values; source: ", unit)
    info$unit <- unit; info$conflict <- conflict
    info
  })
}

grouping_other_variable <- function(source, name, kind) {
  if (!name %in% names(source$data))
    abort_llw(paste0(kind, ": variable '", name,
      "' is unavailable at this recipe step. Keep its creating step enabled and earlier in the recipe."), "grouping")
  source$data[[name]]
}

grouping_identity_text <- function(x) {
  x <- as.character(x)
  x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
  x
}

# Quoting all actual strings keeps blank and literal '(missing)' values distinct
# from missing labels, including delimiters embedded in identity components.
grouping_quoted <- function(x) {
  # A site or device is often repeated for every reading in a recording.
  text <- as.character(x)
  values <- unique(text)
  out <- encodeString(values, quote = '"', na.encode = FALSE)[match(text, values)]
  out[is.na(x)] <- NA_character_
  out
}

grouping_source_identity <- function(source) {
  if ("llw_source_dataset_id" %in% names(source$data))
    grouping_identity_text(source$data$llw_source_dataset_id) else
      rep(source$grouping_source_id %||% NA_character_, nrow(source$data))
}

grouping_other_frame <- function(source, spec) {
  result <- data.frame(row.names = seq_len(nrow(source$data)))
  settings <- spec$other
  if ("source" %in% spec$keys) result$source <- grouping_quoted(grouping_source_identity(source))
  if ("recording" %in% spec$keys) {
    file_column <- if ("file_group_id" %in% names(source$data)) "file_group_id" else "file.name"
    file <- if (file_column %in% names(source$data)) grouping_identity_text(source$data[[file_column]]) else
      rep(NA_character_, nrow(source$data))
    parts <- lapply(list(grouping_source_identity(source), grouping_identity_text(source$data$Id), file), function(x) {
      x <- grouping_quoted(x); x[is.na(x)] <- "(unknown)"; x
    })
    result$recording <- do.call(paste, c(parts, list(sep = " / ")))
  }
  if ("numeric_bin" %in% spec$keys) {
    x <- settings$numeric_bin
    values <- grouping_other_variable(source, x$variable, "Numeric bins")
    if (!is.numeric(values) || inherits(values, c("POSIXt", "Date")))
      abort_llw(paste0("Numeric bins: '", x$variable, "' must be numeric at this step."), "grouping")
    if (isTRUE(source$grouping_units[[x$variable]]$conflict))
      abort_llw(paste0("Numeric bins: '", x$variable,
        "' has conflicting or incomplete units across retained sources. Resolve its units before using common cut points."), "grouping")
    cuts <- c(-Inf, x$cuts, Inf)
    labels <- paste0("[", grouping_numeric_text(utils::head(cuts, -1L)), ", ", grouping_numeric_text(utils::tail(cuts, -1L)), ")")
    labels[[1L]] <- sub("[", "(", labels[[1L]], fixed = TRUE)
    index <- findInterval(values, cuts)
    out <- rep(NA_character_, length(values))
    finite <- is.finite(values)
    out[finite] <- labels[index[finite]]
    out[is.infinite(values) & values < 0] <- "Negative infinity"
    out[is.infinite(values) & values > 0] <- "Positive infinity"
    result$numeric_bin <- factor(out, levels = c(labels, "Negative infinity", "Positive infinity"))
  }
  if ("category" %in% spec$keys) {
    components <- grouping_category_components(source, settings$category)
    result$category <- grouping_category_labels(components)
    attr(result, "category_components") <- components
    attr(result, "include_unused") <- isTRUE(settings$category$include_unused)
  }
  if ("attached_state" %in% spec$keys) {
    columns <- settings$attached_state$columns
    flags <- lapply(columns, function(name) {
      x <- grouping_other_variable(source, name, "Attached states")
      if (!(is.logical(x) || (is.numeric(x) && !inherits(x, c("POSIXt", "Date")))) ||
          any(!is.na(x) & !x %in% c(0, 1)))
        abort_llw(paste0("Attached states: '", name, "' must contain only TRUE/FALSE, 0/1 or missing values at this step."), "grouping")
      x
    })
    text <- Map(function(x, name) if (!length(x)) character() else paste0(grouping_quoted(name), "=",
      ifelse(is.na(x), "Unknown", ifelse(x == 1, "TRUE", "FALSE"))), flags, columns)
    result$attached_state <- do.call(paste, c(text, list(sep = "; ")))
    none <- Reduce(`&`, lapply(flags, function(x) !is.na(x) & x == 0))
    result$attached_state[none] <- "No active selected state"
  }
  result
}

grouping_key_descriptor <- function(key, spec = NULL, source = NULL) {
  help <- switch(key,
    source = "Uses row source identity. Missing provenance stays unknown; only a single-source record can supply an absent source column.",
    recording = "This saved definition keeps source, participant and file group separate. For new steps, use Categories with the identifier columns you need. Existing definitions retain their original identity rules; unknown components may pool recordings.",
    numeric_bin = "Cut points are in the selected variable's prepared units. Lower bounds are included; upper bounds are excluded. Both outer bins, missing values and positive/negative infinity are retained separately.",
    category = "Each combination of selected columns is a group. TRUE, FALSE, numeric 0/1 and missing values are retained. Keep unused factor levels adds zero-row factor combinations within observed values of other columns and keys. It creates no observations; with no rows, there are no groups. Character and logical values stay observed-only.",
    attached_state = "Each observed combination of selected flags is a group. Overlapping states, no active state and unknown flags stay distinct. No observations are duplicated.",
    interval = "Elapsed minutes from local midnight; the lower bound is included and the upper bound excluded.",
    recording_day = "Labels each recording day by the local date of its chosen start clock.",
    clock_window = "Keeps Inside and Outside observations in separate dated groups, including windows across midnight.",
    photoperiod = "Groups observations by solar Day or Night. Unavailable boundaries remain Unknown solar period.",
    photoperiod_counter = "Separates consecutive physical solar periods for each participant. Add a file identifier under Categories to keep files separate.",
    "Keeps observations with the same key together. Every key is optional.")
  x <- spec$other[[key]]
  summary <- switch(key,
    numeric_bin = if (!is.null(x)) paste0(x$variable, " (", source$grouping_units[[x$variable]]$unit %||% "unit not specified",
      "); cuts: ", paste(grouping_numeric_text(x$cuts), collapse = ", ")),
    category = if (!is.null(x)) paste0(paste(x$columns %||% x$variable, collapse = ", "),
      if (isTRUE(x$include_unused)) "; include empty factor combinations" else "; observed combinations only"),
    attached_state = if (!is.null(x)) paste(x$columns, collapse = ", "), NULL)
  list(key = key, label = unname(grouping_keys(legacy = TRUE)[key]),
    options = if (key == "numeric_bin") c("variable", "cuts") else if (key == "category") c("columns", "include_unused") else
      if (key == "attached_state") "columns" else character(),
    scope = if (key %in% c("photoperiod", "photoperiod_counter")) "shared solar location and calendar" else
      if (key %in% names(grouping_temporal_keys())) "key settings and shared calendar" else "key",
    help = help, summary = summary)
}

grouping_other_notes <- function(source, spec) {
  keys <- intersect(spec$keys, names(grouping_other_keys(legacy = TRUE)))
  unname(vapply(keys, function(key) {
    info <- grouping_key_descriptor(key, spec, source)
    paste0(info$label, if (!is.null(info$summary)) paste0(": ", info$summary) else "", ". ", info$help)
  }, character(1)))
}
