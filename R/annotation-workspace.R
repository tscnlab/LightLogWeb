# A shared view of the chosen channel. Keep the date inventory and only the
# columns that can enter an annotation. No measurement table goes to Chrome.
annotation_source <- function(view, record) {
  d <- dplyr::ungroup(view$data)
  labels <- intersect(annotation_columns(record$recipe), names(d))
  cols <- unique(c(preparation_identity_columns(d), "Datetime", view$focus_variable,
    labels, intersect("is.implicit", names(d))))
  values <- d[[view$focus_variable]]
  list(data = d[cols], coverage = view$coverage, focus_variable = view$focus_variable,
    domain = preparation_plot_domain(values), positive = preparation_plot_domain(values, positive = TRUE),
    snapshot = list(display_timezone = view$snapshot$display_timezone),
    protected = unique(c(names(d), names(view$snapshot$raw_data), preparation_output_names(record$recipe))),
    labels = labels, recipe = record$recipe)
}

# Rebuild the readings immediately BEFORE a saved step in the Prepare worker.
# This includes readings that a later filter has removed from the Dashboard.
annotation_reopen <- function(record, recipe, id, raw, context, budget) {
  at <- match(id, vapply(recipe$steps, function(s) s$id, ""))
  if (is.na(at) || recipe$steps[[at]]$type != "annotate")
    annotation_abort("Select an existing annotation step.")
  a <- recipe$steps[[at]]$parameters$arguments
  parts <- annotation_sections(a)
  channel <- parts[[1]]$channel
  prefix <- new_recipe(recipe$steps[seq_len(at - 1L)])
  d <- evaluate_preparation(raw, prefix, context, budget = budget)
  if (!nrow(d) || !channel %in% names(d) || !is.numeric(d[[channel]]))
    annotation_abort("Restore the measurement and readings before editing these sections.")
  record$recipe <- prefix
  zone <- parts[[1]]$zone
  quality <- summarize_raw_import_quality(d, lubridate::tz(d$Datetime), record)
  coverage <- dashboard_daily_coverage(d, quality, zone, channel, mapped = channel_mask(record, d, channel))
  source <- annotation_source(list(data = d, focus_variable = channel, coverage = coverage,
    snapshot = list(display_timezone = zone, raw_data = raw)), record)
  source$protected <- union(source$protected, setdiff(preparation_output_names(recipe), a$column))
  later <- recipe$steps[seq_along(recipe$steps) > at]
  source$later_annotations <- preparation_output_names(list(steps =
    Filter(function(s) s$type == "annotate", later)))
  if (as.numeric(utils::object.size(source)) > budget / 2)
    annotation_abort("These sections exceed the editing budget. Reduce the dataset first.")
  list(action = "sections", source = source, parts = parts, step = id,
    rows = annotation_rows(source$data, parts, raw), binding = preparation_binding(record, recipe))
}

annotation_day <- function(source, record, id, date = NULL, step = NULL, track = NULL,
                           span = 0, anchor = NULL, bounds = NULL) {
  if (is.null(track) || !identical(track$id, id)) track <- coverage_track(source, id)
  if (!is.null(track$problem)) annotation_abort(track$problem)
  index <- if (is.null(date)) 1L else match(as.character(date), as.character(track$days$Date))
  if (is.na(index)) annotation_abort("Choose a date in this participant's recording.")
  record$recipe <- source$recipe
  day <- c(track$start[index], track$end[index])
  if (identical(anchor, "first")) anchor <- day[1]
  if (identical(anchor, "last")) anchor <- day[2] - .001
  limits <- annotation_window(day, span, anchor, bounds)
  if (length(bounds) && (bounds[1] < day[1] || bounds[2] >= day[2])) {
    if (span != 0) annotation_abort("This selection crosses midnight. Keep the full time range while editing it.")
    limits <- range(day, bounds[1], bounds[2] + .001)
  }
  v <- coverage_visit(track, list(index = index, event = 0L, window = limits), record)
  if (span || !identical(limits, day)) v$span <- span
  if (v$limited) annotation_abort("This date exceeds the plot limit. Choose a smaller interval.")
  v <- annotation_visit(v, source, record)
  v$annotation$protected <- source$protected
  v$source <- source
  v$step <- step
  v$return_id <- "dashboard-open"
  v
}

# These row numbers are a temporary display cache scoped to one immutable
# revision. Only recording identities, instants and conditions reach Prepare.
annotation_book <- function(source, binding, parts = list(), rows = list(), step = NULL) {
  groups <- annotation_pack(parts, source$labels)
  columns <- annotation_columns_of(parts)
  effects <- lapply(groups, function(g) {
    annotation_effect(source$data, annotation_sections(g), rows[columns == g$column])
  })
  names(effects) <- unique(columns)
  conflicts <- integer(length(parts))
  for (i in seq_along(groups)) {
    at <- columns == groups[[i]]$column
    parts[at] <- annotation_sections(groups[[i]])
    conflicts[at] <- effects[[i]]$conflicts
  }
  list(source = source, binding = binding, parts = parts, rows = rows, step = step,
    groups = groups, effects = effects, conflicts = conflicts, token = new_stable_id("sections"),
    column = if (!is.null(step) && length(parts)) parts[[1]]$column)
}

annotation_change <- function(b, index, section = NULL, rows = NULL) {
  parts <- b$parts
  hits <- b$rows
  if (index < 1L || index > length(parts) + as.integer(!is.null(section)))
    annotation_abort("The list changed. Review the current sections.")
  parts[[index]] <- section
  hits[[index]] <- rows
  result <- annotation_book(b$source, b$binding, parts, hits, b$step)
  result$column <- b$column
  result
}

# Resolve new selections against the labels already kept in this draft.
annotation_overlay <- function(v, book) {
  if (is.null(book)) return(v)
  v$annotation$draft <- setdiff(names(book$effects), v$annotation$labels)
  v$annotation$protected <- union(v$annotation$protected, v$annotation$draft)
  for (col in names(book$effects)) {
    e <- book$effects[[col]]
    at <- match(v$shown$row, e$rows)
    ok <- !is.na(at)
    x <- v$annotation$data[[col]] %||% rep(NA_character_, length(at))
    x[ok] <- e$values[at[ok]]
    v$annotation$data[[col]] <- x
  }
  v$annotation$labels <- union(v$annotation$labels, names(book$effects))
  v
}

annotation_edit_recipe <- function(recipe, groups, context, step = NULL) {
  if (!length(groups)) annotation_abort("Keep a section before sending the annotations.")
  if (is.null(step)) {
    for (args in groups)
      recipe <- edit_preparation_recipe(recipe, "save", new_preparation_step("annotate", args, context))
  } else {
    at <- match(step, vapply(recipe$steps, function(s) s$id, ""))
    if (is.na(at) || recipe$steps[[at]]$type != "annotate")
      annotation_abort("The saved step changed. Reopen its sections.")
    current <- recipe$steps[[at]]
    col <- current$parameters$arguments$column
    original <- match(col, annotation_columns_of(groups))
    if (is.na(original)) annotation_abort(paste("Keep at least one section for", col, "or remove the step in Prepare."))
    recipe$steps[[at]] <- new_preparation_step("annotate", groups[[original]], context, current$enabled, step)
    extra <- lapply(groups[-original], function(args) new_preparation_step("annotate", args, context))
    if (length(extra)) {
      if (!current$enabled) annotation_abort("Enable the original step before adding other columns.")
      recipe$steps <- append(recipe$steps, extra, after = at)
    }
    recipe <- new_recipe(recipe$steps, recipe$version)
  }
  validate_preparation_recipe(recipe, context)
}
