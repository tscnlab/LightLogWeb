gap_scope_text <- function(spec, timeline) {
  date <- "local_date" %in% spec$keys
  files <- intersect(
    c("file.name", "file_group_id", "llw_source_dataset_id"),
    if ("category" %in% spec$keys) spec$other$category$columns
  )
  paste(
    c(
      if (!is.null(spec)) paste0("Current groups \u00b7 ", grouping_path(spec), "."),
      if (!identical(timeline, "participant") || "recording" %in% spec$keys)
        "This saved recipe keeps source files separate." else if (length(files))
        paste0("Separate series by ", paste(files, collapse = " + "), ".") else
        "Each participant\u2019s files share a timeline. To separate files, add their identifier under Categories before Gaps.",
      if (date)
        "Local date splits the timeline at midnight. To span midnight, add Local date after Gaps.",
      if (any(c("category", "attached_state") %in% spec$keys))
        "Added rows keep active categories.",
      "New timestamps make gaps explicit. Measurements stay missing."
    ),
    collapse = " "
  )
}

sampling_help <- function(record, issues) {
  steps <- Filter(function(s) isTRUE(s$enabled), record$recipe$steps)
  last <- utils::tail(
    which(vapply(steps, function(s) s$type == "gaps", logical(1))),
    1L
  )
  if (length(last) && any(startsWith(issues$issue, "Missing timestamp at"))) {
    before <- new_recipe(steps[seq_len(last - 1L)])
    spec <- preparation_recipe_grouping(
      before,
      record$analysis_settings$initial_grouping %||% new_grouping_spec()
    )
    if ("local_date" %in% spec$keys)
      return(paste(
        "Gaps ran separately for each local date.",
        "For gaps across midnight, set Group observations to Participant before Gaps.",
        "Add Local date afterwards if needed."
      ))
  }
  paste(
    "Each participant needs evenly spaced timestamps within a series. For separate devices or overlapping files, group by file.name or file_group_id in Prepare.",
    "Aggregation skips empty bins. In Prepare, use Time & sampling \u2192 Gaps to add missing timestamps with empty readings."
  )
}

# The prepared shortcuts ship with a historical default. Recreate just
# those two examples from their own raw readings and visible recipes.
# The duplication and project-loading paths for user data are unchanged.
prepared_import_example <- function(x) {
  stopifnot(
    length(x$recipe$steps) == 1L,
    x$recipe$steps[[1]]$type %in% c("select_variables", "grouping")
  )
  x$analysis_settings$initial_grouping <- new_grouping_spec("participant")
  x$analysis_settings$timeline <- "participant"
  raw <- dataset_raw_data(x)
  result <- evaluate_preparation(
    raw,
    x$recipe,
    preparation_context(x, raw),
    details = TRUE
  )
  x$prepared_payload <- serialize_dataset_data(result$data, "prepared example")
  x$analysis_settings$preparation_schema$columns <- result$columns
  duplicate_dataset_record(x, x$display_name)
}

# Keep earlier project recipes reproducible. The current convention belongs
# to the dataset, so that a worker, a duplicate and a reopened project agree.
series_keys <- function(data, spec, mode) {
  if (!identical(mode, "participant") || "recording" %in% spec$keys)
    return(preparation_identity_columns(data))
  chosen <- if ("category" %in% spec$keys)
    c(spec$other$category$columns, spec$other$category$variable)
  if ("source" %in% spec$keys) chosen <- c(chosen, "llw_source_dataset_id")
  c(
    "Id",
    intersect(
      c("llw_source_dataset_id", "file_group_id", "file.name"),
      intersect(chosen, names(data))
    )
  )
}

analysis_keys <- function(record, data, spec = grouping_applied_spec(record)) {
  series_keys(data, spec, record$analysis_settings$timeline)
}
