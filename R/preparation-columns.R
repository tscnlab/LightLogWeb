# Column operations retain observation identity and use the existing metadata
# overlay resolution and source-qualified relationships. No source is modified.
preparation_column_types <- function() c("select_variables", "add_photoperiod", "add_metadata", "match_table")

preparation_column_arguments <- function(type, args) {
  if (type == "match_table") return(match_arguments(args))
  expected <- switch(type,
    select_variables = c("mode", "columns"),
    add_photoperiod = c("method", "latitude", "longitude", "solar_depression", "prefix"),
    add_metadata = c("field", "layer", "output"))
  if (!is.list(args) || !setequal(names(args), expected) || anyDuplicated(names(args)))
    abort_llw("The variable step settings are incomplete.", "preparation")
  args <- args[expected]
  choice <- function(value, choices, label) {
    if (!is.character(value) || length(value) != 1L || is.na(value) || !value %in% choices)
      abort_llw(paste("Choose", label, "from the available options."), "preparation")
  }
  if (type == "select_variables") {
    choice(args$mode, c("keep", "drop", "necessary"), "how to select variables")
    assert_character_vector(args$columns, "selected variables")
    args$columns <- unique(args$columns)
  } else if (type == "add_metadata") {
    assert_scalar_string(args$field, "metadata field")
    choice(args$layer, c("effective", "source"), "the metadata layer")
    args$output <- preparation_output_name(args$output)
  } else {
    choice(args$method, c("metadata", "fallback", "manual"), "the coordinate source")
    for (name in c("latitude", "longitude", "solar_depression")) {
      x <- args[[name]]
      optional <- name != "solar_depression" && args$method == "metadata"
      if (!is.numeric(x) || length(x) != 1L || (!optional && !is.finite(x)) || is.infinite(x))
        abort_llw(paste("Enter a valid", name, "for photoperiod."), "preparation")
    }
    if ((!is.na(args$latitude) && abs(args$latitude) > 90) ||
        (!is.na(args$longitude) && abs(args$longitude) > 180) ||
        args$solar_depression < 0 || args$solar_depression > 18)
      abort_llw("Latitude must be within \u00b190\u00b0, longitude within \u00b1180\u00b0, and solar depression from 0 to 18\u00b0.", "preparation")
    if (!is.character(args$prefix) || length(args$prefix) != 1L || is.na(args$prefix))
      abort_llw("Enter an optional column prefix.", "preparation")
    args$prefix <- trimws(args$prefix)
    invisible(lapply(preparation_photoperiod_names(args), preparation_output_name))
  }
  args
}

preparation_photoperiod_names <- function(args) paste0(args$prefix, c("dawn", "dusk", "photoperiod", "photoperiod.state"))

preparation_required_variables <- function(context) {
  columns <- context$columns %||% names(context$variables)
  reasons <- stats::setNames(rep("", length(columns)), columns)
  protect <- function(names, reason) {
    names <- intersect(names, columns)
    reasons[names] <<- ifelse(nzchar(reasons[names]), paste(reasons[names], reason, sep = "; "), reason)
  }
  protect("Datetime", "Datetime")
  protect(context$variable, "Focus variable")
  protect(context$requested_variable, "Focus variable")
  protect(union(context$identity_columns, append_provenance_columns()), "Observation identity / provenance")
  spec <- context[["grouping"]] %||% context$initial_grouping
  if (is.null(spec)) protect(context$group_columns, "Current grouping")
  if (!is.null(spec)) {
    protect(c(spec$other$category$columns, spec$other$category$variable,
      spec$other$numeric_bin$variable, spec$other$attached_state$columns), "Current grouping")
  }
  reasons[nzchar(reasons)]
}

preparation_selected_columns <- function(context, args) {
  columns <- context$columns %||% names(context$variables)
  missing <- setdiff(args$columns, columns)
  if (length(missing) && args$mode != "necessary")
    abort_llw(paste("Selected variables are unavailable at this step:", paste(missing, collapse = ", ")), "preparation")
  chosen <- switch(args$mode, keep = args$columns, drop = setdiff(columns, args$columns), necessary = character())
  columns[columns %in% union(chosen, names(preparation_required_variables(context)))]
}

# A metadata field is resolved onto exact observed identity tuples once, not
# joined anew through guessed IDs for each reading. Unknown namespaces stay NA.
preparation_metadata_context <- function(record, raw, identities = NULL) {
  keys <- preparation_identity_columns(raw)
  if (is.null(identities)) {
    identities <- dplyr::distinct(as.data.frame(lapply(raw[keys], as.character), stringsAsFactors = FALSE))
    rownames(identities) <- NULL
  }
  catalog_context <- metadata_overlay_context(record)
  catalog <- catalog_context$catalog
  overlay <- metadata_overlay_upgrade(record$metadata_bundle$overlay, catalog)
  effective <- metadata_overlay_values(overlay, catalog, catalog_context)
  fields <- list()
  leaves <- list()
  visit <- function(source, namespaces, path) {
    nested <- source$records$metadata_bundle
    if (inherits(nested, "llw_metadata_bundle")) {
      for (id in names(nested$sources))
        visit(nested$sources[[id]], c(namespaces, id), paste0(path, "/metadata_bundle/sources/", id, "/records"))
    } else leaves[[length(leaves) + 1L]] <<- list(source = source, namespaces = namespaces, path = path)
  }
  for (id in names(record$metadata_bundle$sources)) visit(record$metadata_bundle$sources[[id]], id, id)
  for (leaf in leaves) {
    source <- leaf$source
    scope <- metadata_overlay_scope(leaf$namespaces)
    eligible <- if ("llw_source_dataset_id" %in% keys)
      !is.na(identities$llw_source_dataset_id) & identities$llw_source_dataset_id == leaf$namespaces[[1L]] else
      rep(length(leaves) == 1L, nrow(identities))
    # Nested bundles can share participant/file IDs. The outer source column
    # alone cannot identify a retained inner leaf; do not guess a leaf.
    siblings <- sum(vapply(leaves, function(x) identical(x$namespaces[[1L]], leaf$namespaces[[1L]]), logical(1)))
    unresolved_scope <- eligible & siblings > 1L
    eligible[unresolved_scope] <- FALSE
    links <- identities
    relationships <- source$records$relationship_context
    if (!is.null(relationships)) {
      relationships <- validate_metadata_relationship_context(relationships)
      if ("file_group_id" %in% keys) {
        pos <- match(links$file_group_id, relationships$file_groups$file_group_id)
        for (name in setdiff(names(relationships$file_groups), names(links)))
          links[[name]] <- relationships$file_groups[[name]][pos]
      }
      pos <- match(links$Id, relationships$datasets$Id)
      for (name in setdiff(names(relationships$datasets), names(links)))
        links[[name]] <- relationships$datasets[[name]][pos]
    }
    # Appended participant prefixes are an explicit recorded mapping.
    original_id <- links$Id
    for (item in record$provenance$append_merge$source_records %||% list()) {
      if (identical(item$dataset_id %||% item$id, leaf$namespaces[[1L]])) {
        prefix <- item$mapping$participant_prefix %||% ""
        if (nzchar(prefix)) {
          start <- paste0(prefix, "_")
          matched <- !is.na(original_id) & startsWith(original_id, start)
          original_id[matched] <- substring(original_id[matched], nchar(start) + 1L)
        }
      }
    }
    if (!"participant_internal_id" %in% names(links)) links$participant_internal_id <- original_id
    if (!"dataset_internal_id" %in% names(links)) links$dataset_internal_id <- original_id
    add_table <- function(table, resource, key, link, table_label, shared = FALSE) {
      if (!is.data.frame(table) || !nrow(table) || !key %in% names(table)) return(invisible(NULL))
      match_value <- links[[link]]
      if (is.null(match_value)) match_value <- rep(NA_character_, nrow(links))
      if (shared && nrow(table) == 1L) match_value <- rep(as.character(table[[key]][[1L]]), nrow(links))
      pos <- match(as.character(match_value), as.character(table[[key]]))
      pos[!eligible | is.na(match_value) | !nzchar(as.character(match_value))] <- NA_integer_
      prefix <- paste0(leaf$path, "/", resource, "[")
      cat_rows <- which(catalog$source_scope == scope & startsWith(catalog$source_path, prefix))
      field_names <- union(names(table), sub("^.*\\]/", "", catalog$source_path[cat_rows]))
      for (field in setdiff(field_names, key)) {
        value <- table[[field]]
        if (is.null(value)) value <- rep(NA_character_, nrow(table))
        if (is.list(value) || !is.atomic(value)) next
        current <- value
        overridden <- rep(FALSE, length(value))
        paths <- paste0(prefix, seq_len(nrow(table)), "]/", field)
        mapped <- match(paths, catalog$source_path)
        valid <- which(!is.na(mapped))
        for (j in valid) {
          replacement <- effective$values[[mapped[[j]]]]
          if (is.factor(current)) {
            replacement <- as.character(replacement)
            levels(current) <- union(levels(current), replacement[!is.na(replacement)])
          }
          current[j] <- replacement
          overridden[j] <- effective$overridden[[mapped[[j]]]]
        }
        duplicate <- duplicated(as.character(table[[key]])) | duplicated(as.character(table[[key]]), fromLast = TRUE)
        ambiguous <- unresolved_scope | (!is.na(pos) & duplicate[pos])
        # A repeated key is deliberately not resolved by first-row wins.
        source_value <- value[pos]; current_value <- current[pos]
        source_value[ambiguous] <- NA; current_value[ambiguous] <- NA
        id <- paste0("metadata_", digest::digest(list(scope, resource, field), algo = "sha256"))
        label <- metadata_friendly_name(field)
        fields[[id]] <<- list(id = id, field = field, label = label,
          source = source$label, scope = scope, resource = resource, table = table_label,
          join = paste(keys, collapse = " + "), source_value = source_value,
          value = current_value, overridden = overridden[pos] %in% TRUE,
          ambiguous = ambiguous, unit = NULL,
          search = metadata_search_text(paste(source$label, resource, field, label),
            paste(unique(vapply(as.list(c(current, value)), metadata_scalar_text, "")), collapse = " ")))
      }
    }
    core <- source$records$core_metadata %||% source$records
    core_prefix <- if ("core_metadata" %in% names(source$records)) "core_metadata/" else ""
    add_table(core$participants, paste0(core_prefix, "participants"), "participant_internal_id", "participant_internal_id", "Participants")
    add_table(core$devices, paste0(core_prefix, "devices"), "device_internal_id", "device_internal_id", "Devices")
    add_table(source$records$dataset_inventory, "dataset_inventory", "dataset_id", "dataset_internal_id", "Dataset / site", shared = TRUE)
    if (!is.null(relationships)) {
      add_table(relationships$file_groups, "relationship_context/file_groups", "file_group_id", "file_group_id", "Recordings")
      add_table(relationships$datasets, "relationship_context/datasets", "Id", "Id", "Datasets")
    }
    # Legacy imports still expose editable participant/site facts through M7.
    if (is.null(source$records$dataset_inventory)) {
      selected <- catalog[catalog$source_scope == scope & catalog$table %in% c("participants", "sites"), ]
      for (table in unique(selected$table)) {
        rows <- selected[selected$table == table, ]
        key <- if (table == "participants") "participant_id" else "dataset_id"
        entries <- unique(rows[[key]])
        for (field in unique(rows$field)) {
          at <- which(catalog$source_scope == scope & catalog$table == table & catalog$field == field)
          pos <- if (table == "sites" && length(entries) == 1L) rep(1L, nrow(links)) else
            match(original_id, catalog[[key]][at])
          pos[!eligible] <- NA_integer_
          values <- vapply(catalog$source_value[at], metadata_scalar_text, "")
          current <- vapply(effective$values[at], metadata_scalar_text, "")
          if (field %in% c("latitude", "longitude")) {
            values <- as.numeric(values); current <- as.numeric(current)
            legacy <- record$factual_metadata[[field]]
            if (length(leaves) == 1L && length(at) == 1L && is.numeric(legacy) && length(legacy) == 1L) {
              if (is.na(values)) values <- legacy
              if (!effective$overridden[at]) current <- legacy
            }
          }
          id <- paste0("metadata_", digest::digest(list(scope, table, field), algo = "sha256"))
          fields[[id]] <- list(id = id, field = field, label = metadata_friendly_name(field),
            source = source$label, scope = scope, resource = table, table = metadata_friendly_name(table),
            join = paste(keys, collapse = " + "), source_value = values[pos], value = current[pos],
            overridden = effective$overridden[at][pos] %in% TRUE,
            ambiguous = unresolved_scope, unit = NULL,
            search = metadata_search_text(paste(source$label, table, field), paste(current, collapse = " ")))
        }
      }
    }
  }
  list(keys = keys, identities = identities, fields = fields,
    fingerprint = metadata_fingerprint(list(record$metadata_bundle$source_fingerprint, record$metadata_bundle$overlay)))
}

preparation_metadata_positions <- function(data, metadata) {
  if (!all(metadata$keys %in% names(data))) abort_llw("Required metadata identity columns are missing.", "preparation")
  keys <- as.data.frame(lapply(data[metadata$keys], as.character), stringsAsFactors = FALSE)
  match(metadata_overlay_row_key(keys, metadata$keys), metadata_overlay_row_key(metadata$identities, metadata$keys))
}

preparation_coordinate_values <- function(data, metadata, args) {
  pos <- preparation_metadata_positions(data, metadata)
  identity_count <- nrow(metadata$identities)
  pairs <- list()
  fields <- metadata$fields
  for (scope in unique(vapply(fields, function(x) paste(x$scope, x$resource), ""))) {
    latitude <- Filter(function(x) paste(x$scope, x$resource) == scope && x$field == "latitude", fields)
    longitude <- Filter(function(x) paste(x$scope, x$resource) == scope && x$field == "longitude", fields)
    if (length(latitude) != 1L || length(longitude) != 1L) next
    lat <- suppressWarnings(as.numeric(latitude[[1L]]$value))
    lon <- suppressWarnings(as.numeric(longitude[[1L]]$value))
    good <- is.finite(lat) & abs(lat) <= 90 & is.finite(lon) & abs(lon) <= 180
    pairs[[length(pairs) + 1L]] <- data.frame(latitude = ifelse(good, lat, NA_real_),
      longitude = ifelse(good, lon, NA_real_), source = latitude[[1L]]$source,
      layer = ifelse(latitude[[1L]]$overridden %in% TRUE | longitude[[1L]]$overridden %in% TRUE,
        "Effective overlay", "Source metadata"))
  }
  out <- data.frame(latitude = rep(NA_real_, identity_count), longitude = rep(NA_real_, identity_count),
    source = rep("Unavailable or ambiguous", identity_count), stringsAsFactors = FALSE)
  for (i in seq_len(identity_count)) {
    choices <- lapply(pairs, function(x) x[i, , drop = FALSE])
    choices <- dplyr::bind_rows(choices)
    if (!nrow(choices)) next
    choices <- choices[is.finite(choices$latitude) & is.finite(choices$longitude), ]
    if (nrow(unique(choices[c("latitude", "longitude")])) == 1L) {
      out$latitude[i] <- choices$latitude[[1L]]; out$longitude[i] <- choices$longitude[[1L]]
      out$source[i] <- paste(unique(paste(choices$source, choices$layer, sep = " \u00b7 ")), collapse = "; ")
    }
  }
  out <- out[pos, , drop = FALSE]
  fallback <- if (args$method == "manual") rep(TRUE, nrow(data)) else !is.finite(out$latitude)
  if (args$method %in% c("manual", "fallback")) {
    out$latitude[fallback] <- args$latitude; out$longitude[fallback] <- args$longitude
    out$source[fallback] <- if (args$method == "manual") "Entered location" else "Entered fallback"
  }
  out
}

preparation_add_photoperiod <- function(data, args, context) {
  names <- preparation_photoperiod_names(args)
  if (any(names %in% names(data))) abort_llw("Photoperiod columns already exist. Choose a different prefix.", "preparation")
  locations <- preparation_coordinate_values(data, context$metadata_columns, args)
  if (any(!is.finite(locations$latitude)))
    abort_llw(paste(sum(!is.finite(locations$latitude)), "observations have no unambiguous metadata coordinates. Enter a fallback or one location."), "preparation")
  zone <- lubridate::tz(data$Datetime)
  output <- data.frame(dawn = as.POSIXct(rep(NA_real_, nrow(data)), origin = "1970-01-01", tz = zone),
    dusk = as.POSIXct(rep(NA_real_, nrow(data)), origin = "1970-01-01", tz = zone),
    photoperiod = as.difftime(rep(NA_real_, nrow(data)), units = "hours"),
    photoperiod.state = rep(NA_character_, nrow(data)))
  groups <- split(seq_len(nrow(data)), interaction(locations$latitude, locations$longitude, drop = TRUE))
  for (rows in groups) {
    timed <- rows[!is.na(data$Datetime[rows])]
    if (!length(timed)) next
    # A disposable timestamp-only table protects all user columns from the
    # public helper's temporary date column and join implementation.
    result <- LightLogR::add_photoperiod(data.frame(Datetime = data$Datetime[timed]),
      c(locations$latitude[rows[[1L]]], locations$longitude[rows[[1L]]]), solarDep = args$solar_depression)
    if (nrow(result) != length(timed) || !identical(result$Datetime, data$Datetime[timed]))
      abort_llw("Photoperiod calculation changed observation order or count.", "preparation")
    output[timed, ] <- result[names(output)]
  }
  for (i in seq_along(names)) data[[names[[i]]]] <- output[[i]]
  list(data = data, note = paste("Added", paste(names, collapse = ", "), "using", paste(unique(locations$source), collapse = "; ")))
}

preparation_add_metadata <- function(data, args, context) {
  metadata <- context$metadata_columns
  field <- metadata$fields[[args$field]]
  if (is.null(field)) abort_llw("This metadata field is no longer available. Select a current field.", "preparation")
  if (args$output %in% names(data)) abort_llw("The output variable already exists. Choose a new name.", "preparation")
  pos <- preparation_metadata_positions(data, metadata)
  if (any(field$ambiguous[pos] %in% TRUE)) abort_llw("This metadata field has ambiguous or duplicate identity matches. Resolve the metadata before adding it.", "preparation")
  value <- if (args$layer == "source") field$source_value else field$value
  # Only match identities that exist in the source-qualified lookup. The
  # public join rejects wholly unmatched and empty input, so retain typed NA
  # directly for those cases. A collision-proof temporary key stays internal.
  output <- value[pos]
  matched <- which(!is.na(pos))
  if (length(matched)) {
    key <- utils::tail(make.unique(c(args$output, ".llw_metadata_identity")), 1L)
    lookup <- stats::setNames(data.frame(seq_len(nrow(metadata$identities))), key)
    lookup[[args$output]] <- value
    input <- stats::setNames(data.frame(pos[matched]), key)
    joined <- glcdp_api()$add_metadata(input, lookup,
      fields = args$output, by = key, overwrite = FALSE)
    if (nrow(joined) != length(matched) || !identical(joined[[key]], pos[matched]))
      abort_llw("The metadata join changed observation order or count.", "preparation")
    output[matched] <- joined[[args$output]]
  }
  data[[args$output]] <- output
  list(data = data, note = paste("Added", args$output, "from", field$source, "/", field$table, "/", field$label,
    paste0("(", args$layer, ")."), sum(!is.na(data[[args$output]])), "of", nrow(data), "observations matched; missing matches remain NA."))
}

preparation_column_context <- function(context, step) {
  args <- step$parameters$arguments
  if (step$type == "select_variables") {
    keep <- preparation_selected_columns(context, args)
    for (name in c("variables", "variable_labels", "measurement_labels", "grouping_units"))
      context[[name]] <- context[[name]][intersect(names(context[[name]]), keep)]
    context$measurements <- intersect(context$measurements, keep)
    context$columns <- keep
  } else {
    field <- if (step$type == "add_metadata") context$metadata_columns$fields[[args$field]] else NULL
    if (step$type == "add_metadata" && is.null(field)) abort_llw("Select an available metadata field.", "preparation")
    if (step$type == "match_table") match_glc_bind(args, context)
    if (step$type == "match_table" && !length((context[["grouping"]] %||% context$initial_grouping)$keys))
      abort_llw(paste("Keep at least one grouping level for", args$source$name,
        "or discard the change and disable the match first."), "preparation")
    outputs <- if (step$type == "match_table") args$targets else if (step$type == "add_metadata") args$output else preparation_photoperiod_names(args)
    if (any(outputs %in% names(context$variables))) abort_llw("A generated variable already exists at this step. Choose a new name or prefix.", "preparation")
    samples <- if (step$type == "match_table") match_values(args) else if (step$type == "add_metadata") stats::setNames(list(if (args$layer == "source") field$source_value else field$value), outputs) else
      stats::setNames(list(as.POSIXct(NA), as.POSIXct(NA), as.difftime(NA_real_, units = "hours"), c("day", "night")), outputs)
    for (name in outputs) {
      item <- preparation_variable_context(as.data.frame(samples[name], check.names = FALSE))[[name]]
      # Closing markers belong to the change log. Only the worker can count
      # unknown states among the recording rows entering the next step.
      if (step$type == "match_table" && (!is.null(args$state) || !is.null(args$point))) item$missing <- NA_integer_
      item$derived <- TRUE
      context$variables[[name]] <- item
      context$variable_labels[[name]] <- name
      if (isTRUE(item$numeric) && !is.object(samples[[name]])) {
        context$measurements <- union(context$measurements, name)
        context$measurement_labels[[name]] <- name
      }
    }
    context$columns <- union(context$columns, outputs)
  }
  context$has_photoperiod <- "photoperiod.state" %in% names(context$variables)
  context
}


match_glc_number_unit <- function(args, variable) {
  g <- args$source$glc
  if (!is.null(args$state)) return(NULL)
  i <- match(variable, args$targets)
  if (is.na(i) || args$types[i] != "number") return(NULL)
  unit <- if (is.null(g)) args$point$units[i] else g$units[match(args$fields[i], g$fields)]
  if (length(unit) && !is.na(unit) && nzchar(unit)) unit else NULL
}

preparation_added_metadata <- function(record, variable, include_overlay = TRUE) {
  creators <- Filter(function(step) step$enabled &&
    ((step$type == "match_table" && variable %in% step$parameters$arguments$targets) ||
      (step$type == "add_metadata" && identical(step$parameters$arguments$output, variable)) ||
      (step$type == "add_photoperiod" && variable %in% preparation_photoperiod_names(step$parameters$arguments))),
    record$recipe$steps)
  if (!length(creators)) return(NULL)
  step <- creators[[1L]]; args <- step$parameters$arguments
  resolved <- metadata_resolve_variable(record, variable, include_preparation = FALSE)
  resolved$display_label <- resolved$label <- variable
  resolved$provenance <- if (step$type == "match_table")
    paste(match_description(args), "\u00b7 SHA-256", args$source$sha) else if (step$type == "add_metadata")
    paste("Preparation metadata field", args$field, "from", args$layer, "layer") else
    paste("LightLogR::add_photoperiod;", args$method, "coordinates; solar depression", args$solar_depression)
  resolved$unit <- if (step$type == "add_photoperiod" && identical(variable, paste0(args$prefix, "photoperiod")))
    "hours" else "unit not specified"
  resolved$unit_provenance <- resolved$label_provenance <- "Preparation recipe"
  unit <- if (step$type == "match_table") match_glc_number_unit(args, variable)
  if (!is.null(unit)) {
    resolved$unit <- unit
    resolved$unit_provenance <- if (is.null(args$source$glc)) paste("Prepare", args$source$name) else
      paste("GLC", args$source$glc$group, args$fields[match(variable, args$targets)])
  }
  resolved$transformation_history <- preparation_variable_lineage(record$recipe)[[variable]]$history
  if (any(vapply(resolved$transformation_history, function(x) x$type == "transform", logical(1))))
    resolved$unit <- paste0("transformed values; source: ", resolved$unit)
  resolved$source_variable <- NULL
  if (include_overlay) {
    override <- preparation_metadata_override(record, variable)
    for (field in c("label", "unit")) {
      value <- override[[field]]
      if (length(value) == 1L && !is.na(value) && nzchar(value)) {
        resolved[[field]] <- value
        resolved[[paste0(field, "_provenance")]] <- "LightLogWeb overlay"
        if (field == "label") resolved$display_label <- value
      }
    }
  }
  resolved
}
