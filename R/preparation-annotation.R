# A manual selection records exact times within each structured recording key.
# A threshold is re-evaluated in the same scope on each recipe replay.
annotation_abort <- function(message) abort_llw(message, "preparation")

annotation_columns <- function(recipe) {
  out <- character()
  for (s in recipe$steps) if (s$enabled && s$type == "annotate")
    out <- union(out, s$parameters$arguments$column)
  out
}

# Existing calibration steps need no new focus handoff when the only change
# is a label or a categorical filter that consumes that label.
annotation_only_change <- function(previous, current) {
  cols <- union(annotation_columns(previous), annotation_columns(current))
  if (!length(cols)) return(FALSE)
  remaining <- function(recipe) Filter(function(step) {
    step$type != "annotate" && !(step$type == "variable" &&
      step$parameters$arguments$variable %in% cols)
  }, recipe$steps)
  identical(remaining(previous), remaining(current))
}

annotation_section <- function(a) {
  fields <- c("column", "create", "label", "policy", "channel", "unit", "operator",
    "threshold", "zone", "bounds", "files", "targets")
  if (!is.list(a) || !identical(sort(names(a)), sort(fields)))
    annotation_abort("The annotation settings are incomplete.")
  assert_serializable_value(a)
  assert_flag(a$create, "new annotation")
  for (key in c("column", "label", "channel", "unit", "policy", "operator"))
    assert_scalar_string(a[[key]], key, allow_empty = key == "policy")
  if (!identical(a$column, preparation_output_name(a$column)) ||
      a$column %in% c("is.implicit", "photoperiod.state", "file.name", "file_group_id",
        "Id", "Datetime", append_provenance_columns()))
    annotation_abort("Choose a new column name outside the reserved recording fields.")
  if (nchar(a$label) > 100L || grepl("[[:cntrl:]]", a$label) || !nzchar(trimws(a$label)))
    annotation_abort("Enter a label of 1 to 100 characters.")
  if (!a$policy %in% c("fill", "replace") || (a$create && a$policy != "fill"))
    annotation_abort("Choose how to handle existing labels.")
  if (!a$operator %in% c("all", "<", "<=", "=", ">=", ">") ||
      (a$operator != "all" && (!is.numeric(a$threshold) ||
        length(a$threshold) != 1L || !is.finite(a$threshold))) ||
      (a$operator == "all" && (!is.null(a$threshold) || is.null(a$targets))))
    annotation_abort("Choose an operator and a finite threshold or select exact readings.")
  if (!preparation_valid_timezone(a$zone) || !is.numeric(a$bounds) ||
      length(a$bounds) != 2L || !all(is.finite(a$bounds)) || diff(a$bounds) < 0)
    annotation_abort("Check the two local times and their order.")
  if (!is.data.frame(a$files) || !nrow(a$files) || !identical(names(a$files), preparation_identity_columns(a$files)) ||
      !all(vapply(a$files, is.character, logical(1))) || length(unique(a$files$Id)) != 1L ||
      anyNA(a$files$Id) || anyDuplicated(a$files))
    annotation_abort("Select one participant and identifiable recordings.")
  if (!is.null(a$targets) && (!is.list(a$targets) || is.data.frame(a$targets) ||
      length(a$targets) != nrow(a$files) || !all(vapply(a$targets, function(x)
        is.numeric(x) && length(x) > 0L && all(is.finite(x)) && !anyDuplicated(x) &&
          min(x) >= a$bounds[1] && max(x) <= a$bounds[2], logical(1)))))
    annotation_abort("The saved readings are ambiguous. Select the interval again.")
  a[fields]
}

annotation_context <- function(ctx, a) {
  if (!is.null(a$sections)) {
    for (part in a$sections) ctx <- annotation_context(ctx, part)
    return(ctx)
  }
  if (isTRUE(ctx$annotation_time_changed))
    annotation_abort("Select readings before aggregation or a clock correction that changes instants.")
  if (!identical(names(a$files), ctx$identity_columns) ||
      nrow(dplyr::anti_join(a$files, ctx$identities, by = ctx$identity_columns)))
    annotation_abort("A recording used by Annotate is missing. Check its source and file.")
  if (a$create && a$column %in% ctx$columns)
    annotation_abort("That column already exists. Reuse an annotation or choose another name.")
  if (!a$create && (!a$column %in% ctx$columns || !a$column %in% ctx$annotations))
    annotation_abort("Keep the step that creates this annotation column enabled and before this label.")
  if (a$operator != "all") {
    info <- ctx$grouping_units[[a$channel]]
    if (!a$channel %in% ctx$measurements || isTRUE(info$conflict) ||
        !identical(metadata_display_unit(info$unit), a$unit))
      annotation_abort("The threshold measurement or unit changed. Check the original rule before replay.")
  }
  ctx$columns <- union(ctx$columns, a$column)
  ctx$annotations <- union(ctx$annotations, a$column)
  previous <- ctx$variables[[a$column]]$categories
  ctx$variables[[a$column]] <- list(numeric = FALSE, categorical = TRUE,
    binary = FALSE, categories = union(previous, a$label), categories_complete = TRUE,
    lower = 0, upper = 0, missing = NA_integer_, derived = TRUE)
  ctx$variable_labels[[a$column]] <- paste(a$column, "(annotation)")
  ctx
}

annotation_time_change <- function(step) {
  step$enabled && (step$type %in% c("aggregate", "dst") ||
    (step$type == "timezone" && !identical(step$parameters$arguments$method, "with")))
}

# Narrow by instant before comparing the source/file columns. Never identify
# an observation by the position it occupies in a filtered or sorted table.
annotation_scope <- function(data, files, bounds, index = NULL) {
  if (is.null(index)) {
    times <- as.numeric(data$Datetime)
    rows <- which(times >= bounds[1] & times <= bounds[2])
  } else {
    rows <- index
  }
  rows <- rows[!coverage_generated(data, rows)]
  if (!identical(names(files), preparation_identity_columns(data)))
    annotation_abort("Recording identity changed. Check the steps before Annotate.")
  keys <- lapply(names(files), function(key) as.character(data[[key]][rows]))
  lapply(seq_len(nrow(files)), function(i) {
    keep <- rep(TRUE, length(rows))
    for (j in seq_along(keys)) {
      value <- files[[j]][i]
      keep <- keep & if (is.na(value)) is.na(keys[[j]]) else keys[[j]] %in% value
    }
    rows[keep]
  })
}

annotation_matches <- function(data, a, raw = NULL, index = NULL, original = NULL) {
  groups <- annotation_scope(data, a$files, a$bounds, index)
  if (!is.null(a$targets)) {
    check <- function(d, groups) {
      unlist(Map(function(rows, target) {
        times <- as.numeric(d$Datetime[rows])
        key <- match(target, times)
        if (anyNA(key) || anyDuplicated(times[times %in% target]))
          annotation_abort("A hand-selected reading is missing or ambiguous. Review the earlier steps or select it again.")
        rows[key]
      }, groups, a$targets), use.names = FALSE)
    }
    if (!is.null(raw)) check(raw, annotation_scope(raw, a$files, a$bounds, original))
    scope <- check(data, groups)
  } else scope <- unlist(groups, use.names = FALSE)
  chosen <- sort(scope)
  if (a$operator != "all") {
    x <- data[[a$channel]][chosen]
    if (!is.numeric(x)) annotation_abort("The threshold measurement is unavailable.")
    ok <- switch(a$operator, "<" = x < a$threshold, "<=" = x <= a$threshold,
      "=" = x == a$threshold, ">=" = x >= a$threshold, ">" = x > a$threshold)
    chosen <- chosen[is.finite(x) & ok]
  }
  list(scope = scope, rows = chosen)
}

annotation_resolve <- function(data, a, raw = NULL) {
  match <- annotation_matches(data, a, raw)
  chosen <- match$rows
  if (a$create) {
    if (a$column %in% names(data)) annotation_abort("Choose a new name. That column already exists.")
    old <- rep(NA_character_, length(chosen))
  } else {
    if (!is.character(data[[a$column]])) annotation_abort("The annotation column is unavailable.")
    old <- data[[a$column]][chosen]
  }
  conflict <- !is.na(old) & old != a$label
  write <- is.na(old) | (a$policy == "replace" & conflict)
  list(scope = match$scope, rows = chosen, old = old, conflict = conflict, write = write,
    counts = c(selected = length(chosen), existing = sum(!is.na(old)),
      conflicts = sum(conflict), written = sum(write)))
}

annotation_apply <- function(data, a, raw) {
  parts <- annotation_sections(a)
  rows <- annotation_rows(data, parts, raw)
  hit <- annotation_effect(data, parts, rows)
  labels <- if (a$create) rep(NA_character_, nrow(data)) else data[[a$column]]
  labels[hit$rows] <- hit$values
  data[[a$column]] <- labels
  list(data = data, counts = hit$counts)
}

annotation_description <- function(a) {
  if (!is.null(a$sections)) {
    ids <- unique(vapply(a$sections, function(x) x$files$Id[1], ""))
    labels <- annotation_labels(a)
    return(paste0(a$column, " \u00b7 ", length(a$sections), " sections \u00b7 ",
      if (length(ids) == 1L) ids else paste(length(ids), "participants"), " \u00b7 ",
      paste(utils::head(labels, 3), collapse = ", "), if (length(labels) > 3L) " \u2026"))
  }
  rule <- if (a$operator != "all") paste(a$channel, a$operator, a$threshold, a$unit,
    "(re-evaluated)") else "hand selection"
  paste(a$column, "=", a$label, "\u00b7", a$files$Id[1], "\u00b7", rule,
    "\u00b7", if (a$create) "new column" else if (a$policy == "fill") "fill unlabelled" else "replace")
}

annotation_filter <- function(column, label, ctx) {
  new_preparation_step("variable", list(variable = column, mode = "categories",
    values = label, lower = 0, upper = 0, outside = TRUE, missing = "keep"), ctx)
}
