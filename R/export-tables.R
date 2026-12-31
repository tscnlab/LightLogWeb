settings_for_book <- function(b) {
  if (!isTRUE(b$glc)) return(report_settings)
  function(s, fields, name) {
    if (!name %in% c("view", "daily")) return(report_settings(s, fields, name))
    field <- if (name == "daily") s$measurement else s$variable
    row <- match(field, b$applied$variable)
    if (is.na(row)) return(report_settings(s, fields, name))
    expressions <- vapply(
      fields,
      function(key) {
        column <- switch(key, label = , rendered_label = "label", unit = "unit")
        linked <- length(column) &&
          identical(s[[key]], b$applied[[column]][row]) &&
          !(column == "label" &&
            isTRUE(s$raw_labels))
        value <- if (linked)
          sprintf(
            "metadata$applied$%s[match(%s, metadata$applied$variable)]",
            column,
            literal(field)
          ) else setting_text(s[[key]])
        paste0("  ", key, " = ", value)
      },
      ""
    )
    c(paste0(name, " <- list("), paste(expressions, collapse = ",\n"), ")")
  }
}

setting_text <- function(x) {
  if (is.list(x)) {
    stopifnot(!is.object(x) || inherits(x, "llw_grouping_spec"))
    v <- vapply(x, setting_text, "", USE.NAMES = FALSE)
    if (
      length(names(x)) &&
        all(grepl("^[a-zA-Z][a-zA-Z0-9_]*$", names(x))) &&
        all(make.names(names(x)) == names(x))
    ) {
      v <- paste(names(x), v, sep = " = ")
      return(paste0("list(", paste(v, collapse = ", "), ")"))
    }
    out <- paste0("list(", paste(v, collapse = ", "), ")")
  } else out <- literal(x)
  if (length(names(x)))
    sprintf("stats::setNames(%s, %s)", out, literal(names(x))) else out
}

plain_frame <- function(df) {
  stopifnot(is.data.frame(df), ncol(df) > 0L)
  fields <- vapply(
    seq_along(df),
    function(i) paste0(literal(names(df)[i]), " = ", literal(df[[i]])),
    ""
  )
  paste0(
    "data.frame(\n  ",
    paste(fields, collapse = ",\n  "),
    ",\n  check.names = FALSE\n)"
  )
}

prepared_file <- function(x, format, path) {
  d <- handoff_reference(x, dataset_prepared_data(x), file_grouping(x))
  info <- file_context(x, d)
  if (format == "rds") {
    attr(d, "llw") <- info
    saveRDS(d, path, compress = "gzip")
  } else {
    d <- dplyr::ungroup(d)
    units <- info$variables$unit
    labelled <- !is.na(units)
    nm <- names(d)
    labels <- info$variables$label
    use <- !is.na(labels) & nzchar(labels) & nm != labels
    nm[use] <- paste(nm[use], labels[use], sep = " \u00b7 ")
    nm[labelled] <- paste0(nm[labelled], " [", units[labelled], "]")
    time <- d$Datetime
    nm[nm == "Datetime"] <- paste0("Datetime [", info$timezone, "]")
    names(d) <- make.unique(nm)
    d[[tail(make.unique(c(names(d), "unix_seconds")), 1)]] <- as.numeric(time)
    file_csv(d, path)
  }
  list(rows = nrow(d), columns = ncol(d), zone = info$timezone)
}

metadata_file <- function(x, format, path) {
  b <- x$metadata_bundle
  idx <- b$index
  d <- handoff_reference(x, dataset_prepared_data(x), file_grouping(x))
  info <- file_context(x, d)
  if (format == "json") {
    content <- list(
      format = "LightLogWeb metadata",
      version = "1.0",
      context = info,
      source_metadata = portable_sources(x),
      overlay = b$overlay
    )
    plain <- function(v) {
      if (is.data.frame(v)) {
        v[] <- lapply(v, plain)
        return(as.data.frame(v))
      }
      if (is.list(v)) return(lapply(unclass(v), plain))
      v
    }
    jsonlite::write_json(
      plain(content),
      path,
      auto_unbox = TRUE,
      pretty = TRUE,
      na = "null",
      null = "null",
      digits = NA,
      POSIXt = "ISO8601",
      dataframe = "rows"
    )
    n <- nrow(idx$entries)
  } else {
    nodes <- idx$nodes
    entries <- idx$entries
    nodes <- nodes[setdiff(
      names(nodes),
      c("parent_row", "child_node_count", "direct_value_count")
    )]
    entries <- entries[setdiff(
      names(entries),
      grep("^sort_rank|^search_text", names(entries), value = TRUE)
    )]
    out <- dplyr::bind_rows(
      list(
        node = nodes,
        value = entries,
        variable = transform(info$variables, layer = "Applied variables")
      ),
      .id = "row_type"
    )
    out$dataset_revision <- x$revision
    out$timezone <- info$timezone
    out$overlay_revision <- b$overlay$revision
    file_csv(out, path)
    n <- nrow(out)
  }
  list(rows = n, entries = nrow(idx$entries), zone = info$timezone)
}

metrics_file <- function(x, rows, s, opt, path) {
  tabs <- metric_tables(x, rows, s, opt$scope)
  if (opt$format == "xlsx") file_book(tabs, path) else {
    out <- tabs$Results
    key <- match(out$card, tabs$Cards$card)
    fields <- tabs$Cards[
      key,
      c("variable", "measurement", "rule", "by", "focus_order"),
      drop = FALSE
    ]
    fields$timezone <- s$timezone
    fields$minimum_percent <- tabs$Cards$minimum_percent[key] %||% s$minimum
    if (!is.null(tabs$Cards$complete_pairs_required))
      fields$complete_pairs_required <- tabs$Cards$complete_pairs_required[key]
    fields$excluded_recordings <- as.character(jsonlite::toJSON(
      as.character(s$excluded),
      auto_unbox = FALSE
    ))
    fields$revision <- x$revision
    file_csv(cbind(out, fields), path)
  }
  list(rows = nrow(tabs$Results), zone = s$timezone)
}

summary_file <- function(v, s, opt, path) {
  tabs <- summary_tables(v, s)
  if (opt$format == "xlsx") {
    file_book(tabs, path)
    n <- nrow(tabs$Means) + nrow(tabs$Days)
  } else {
    out <- tabs[[opt$scope]]
    n <- nrow(out)
    if (!n) file_problem("Choose a Summary selection with results.")
    file_csv(cbind(out, tabs$Context[rep(1L, n), , drop = FALSE]), path)
  }
  list(rows = n, zone = v$zone)
}

file_problem <- function(message)
  stop(structure(
    list(message = message, call = NULL),
    class = c("file_problem", "error", "condition")
  ))

file_context <- function(x, d)
  list(
    dataset = x$display_name,
    revision = x$revision,
    timezone = lubridate::tz(d$Datetime),
    groups = dplyr::group_vars(d),
    variables = file_dictionary(x, d),
    source_fingerprint = x$metadata_bundle$source_fingerprint,
    overlay_revision = x$metadata_bundle$overlay$revision,
    versions = project_versions()
  )

file_csv <- function(d, path) {
  d <- flat_table(d, TRUE)
  readr::write_csv(d, path, na = "\\N", quote = "needed", num_threads = 1)
}

file_grouping <- function(x) {
  spec <- new_grouping_spec(
    "participant",
    x$analysis_settings$initial_grouping$timezone %||% "prepared"
  )
  for (step in x$recipe$steps)
    if (isTRUE(step$enabled) && step$type == "grouping")
      spec <- preparation_change_grouping(spec, step$parameters$arguments)
  spec
}

file_book <- function(sheets, path) {
  if (!requireNamespace("writexl", quietly = TRUE))
    file_problem("This server cannot write Excel workbooks. Choose CSV.")
  sheets <- lapply(sheets, flat_table)
  for (tab in sheets) {
    if (nrow(tab) > 1048575L || ncol(tab) > 16384L)
      file_problem("This table exceeds the Excel sheet limit. Choose CSV.")
    for (y in c(list(names(tab)), unname(as.list(tab))))
      if (is.character(y)) {
        if (
          any(nchar(y) > 32767L, na.rm = TRUE) ||
            any(grepl("[\\x01-\\x08\\x0B\\x0C\\x0E-\\x1F]", y, perl = TRUE))
        )
          file_problem("A text field exceeds Excel\u2019s limits. Choose CSV.")
      }
  }
  writexl::write_xlsx(sheets, path)
}

metric_tables <- function(x, rows, s, scope) {
  cards <- s$cards
  rows$card <- unname(card_numbers(cards$instance)[rows$instance])
  rows$focus_order <- match(rows$instance, s$focus)
  if (scope == "focus") {
    if (!length(s$focus))
      file_problem("Choose Focus in Metrics or export all cards.")
    rows <- rows[
      order(match(rows$instance, s$focus), na.last = NA),
      ,
      drop = FALSE
    ]
  }
  by <- lapply(
    seq_len(nrow(cards)),
    function(i) metric_groups(s$grouping, cards[i, , drop = FALSE])$keys
  )
  rows$.by <- by[match(rows$instance, cards$instance)]
  keys <- metric_members(dataset_prepared_data(x), rows, rows$.by, s$grouping)
  rows$.first <- keys$index
  rows$related <- NULL
  build <- project_replace(
    metric_frame,
    quote(
      aliases <- ifelse(
        columns %in% reserved,
        paste0("category.", columns),
        columns
      )
    ),
    quote({
      reserved <- c(
        reserved,
        "instance",
        "group_key",
        "period",
        "recorded_min",
        "expected_daily_readings",
        "variable",
        "measurement",
        "rule",
        "by",
        "focus_order",
        "timezone",
        "minimum_percent",
        "complete_pairs_required",
        "excluded_recordings",
        "revision"
      )
      aliases <- ifelse(
        columns %in% reserved,
        paste0("category.", columns),
        columns
      )
    })
  )
  environment(build) <- list2env(
    list(metric_context = list(groups = s$grouping)),
    parent = environment(build)
  )
  results <- build(
    rows,
    keys$data,
    list(zone = s$timezone, minimum = s$minimum, excluded_files = s$excluded)
  )
  settings <- attr(results, "settings")
  attr(results, "settings") <- NULL
  fields <- settings$cards
  fields$by <- vapply(
    fields$by,
    function(v) if (length(v)) paste(v, collapse = " + ") else "Pooled",
    ""
  )
  fields$rule <- vapply(
    match(fields$instance, rows$instance),
    function(i) metric_setting(rows[i, , drop = FALSE]),
    ""
  )
  extras <- data.frame(
    instance = rows$instance,
    group_key = rows$group_key,
    period = rows$period,
    recorded_min = rows$recorded,
    expected_daily_readings = rows$expected
  )
  stopifnot(!length(intersect(names(results), names(extras))))
  results <- cbind(results, extras)
  recordings <- data.frame(
    recording = c(names(s$intervals), s$excluded),
    seconds = c(unname(s$intervals), rep(NA_real_, length(s$excluded))),
    status = c(
      rep("Used", length(s$intervals)),
      rep("Excluded from Metrics", length(s$excluded))
    )
  )
  info <- data.frame(
    dataset = x$display_name,
    revision = x$revision,
    timezone = s$timezone,
    minimum_percent = settings$minimum_percent,
    scope = if (scope == "focus") "Focused cards, all groups" else
      "All cards and groups",
    excluded_recordings = length(s$excluded),
    registry = paste(settings$registry, collapse = ", "),
    clock_values = "Unix seconds for clock metrics",
    additional_outputs = "Use R & Quarto for event details and time series."
  )
  if (!is.null(fields$complete_pairs_required)) {
    info$dashboard_minimum_percent <- s$minimum
    info$coverage <- coverage_rule(s$minimum, fields$metric)
  }
  list(
    Results = results,
    Cards = fields,
    Recordings = recordings,
    Context = info
  )
}

summary_tables <- function(v, s) {
  means <- result_labels(v)
  keep <- intersect(
    c(
      "label",
      "Id",
      "category",
      "value",
      "included",
      "excluded",
      "unavailable",
      "unmapped",
      "partial",
      "days",
      "contributing_people",
      "people",
      "recorded_h",
      "expected_h",
      "used_h"
    ),
    names(means)
  )
  means <- means[keep]
  dates <- v$days[intersect(
    c(
      "Id",
      "category",
      "date",
      "value",
      "status",
      "note",
      "recorded_h",
      "expected_h",
      "group_h",
      if (v$focus == "duration_above_250") "first_s",
      "diagnostic"
    ),
    names(v$days)
  )]
  names(dates)[names(dates) == "first_s"] <- "first_local_seconds"
  info <- data.frame(
    measurement = v$variable,
    label_applied = v$label,
    metric = unname(summary_focus_labels[[v$focus]]),
    unit = v$unit,
    timezone = v$zone,
    minimum_percent = s$minimum_coverage_percent,
    weighting = summary_weight(v),
    selection = status_text(
      paste(v$selected_count, "of", v$dataset_count, "participants"),
      file_person_label(file_people(v, s)),
      if (length(s$group_path)) paste(unlist(s$group_path), collapse = " / ")
    ),
    revision = s$prepared_revision
  )
  list(Means = means, Days = dates, Context = info)
}

file_dictionary <- function(x, d) {
  raw <- names(d)
  keys <- c(
    "Datetime",
    preparation_identity_columns(d),
    append_provenance_columns(),
    "is.implicit"
  )
  dplyr::bind_rows(lapply(raw, function(key) {
    id <- key %in% keys || startsWith(key, ".llw_group_")
    m <- if (!id) dashboard_variable_metadata(x, key)
    unit <- if (
      id ||
        (!is.numeric(d[[key]]) &&
          identical(metadata_display_unit(m$unit), "unit not specified"))
    )
      NA_character_ else if (isTRUE(m$conflict)) "unit conflict" else
      metadata_display_unit(m$unit)
    data.frame(
      variable = key,
      label = if (id) key else m$label,
      unit = unit,
      type = paste(class(d[[key]]), collapse = " / "),
      label_source = m$label_provenance %||%
        NA_character_,
      unit_source = m$unit_provenance %||% NA_character_,
      conflict = isTRUE(m$conflict)
    )
  }))
}

flat_table <- function(d, csv = FALSE) {
  d <- as.data.frame(d, check.names = FALSE)
  d[] <- lapply(d, flat_field)
  if (csv) {
    names(d) <- csv_text(names(d))
    for (i in seq_along(d)) if (is.character(d[[i]])) d[[i]] <- csv_text(d[[i]])
  }
  d
}

metric_members <- function(d, rows, keys, main) {
  use_category <- vapply(keys, function(k) "category" %in% k, TRUE)
  use_id <- vapply(keys, function(k) "participant" %in% k, TRUE)
  columns <- if (any(use_category))
    main$other$category$columns %||% main$other$category$variable
  members <- unique(as.data.frame(dplyr::ungroup(d)[unique(c("Id", columns))]))
  look <- data.frame(
    person = grouping_participant(members$Id),
    .first = seq_len(nrow(members))
  )
  wanted <- data.frame(position = seq_len(nrow(rows)))
  if (any(use_id)) wanted$person <- as.character(rows$group.participant)
  if (any(use_category)) {
    components <- as.data.frame(
      lapply(members[columns], grouping_quoted),
      check.names = FALSE
    )
    look$category <- grouping_category_labels(components)
    wanted$category <- as.character(rows$group.category)
  }
  idx <- rep(NA_integer_, nrow(rows))
  for (pair in unique(2L * use_id + use_category)) {
    if (pair == 0L) next
    by <- c(if (pair >= 2L) "person", if (pair %% 2L) "category")
    select <- 2L * use_id + use_category == pair
    first <- look[!duplicated(look[by]), c(by, ".first"), drop = FALSE]
    idx[select] <- dplyr::left_join(
      wanted[select, , drop = FALSE],
      first,
      by = by
    )$.first
  }
  if (anyNA(idx[use_id | use_category]))
    file_problem(
      "Grouping changed. Calculate the cards again before exporting."
    )
  list(index = idx, data = members)
}

file_rows <- function(n) paste(count_text(n), if (n == 1L) "row" else "rows")

csv_text <- function(x) {
  x <- enc2utf8(as.character(x))
  u <- unique(x)
  escape <- !is.na(u) &
    (u == "\\N" |
      grepl(
        "^(?:['\\t\\r\\n]|[\\p{Z}\\p{C}\\s]*[=+@\\x{2D}\uff1d\uff0b\uff0d\uff20])",
        u,
        perl = TRUE
      ))
  if (!any(escape)) return(x)
  index <- match(x, u)
  u[escape] <- paste0("'", u[escape])
  u[index]
}

flat_field <- function(y) {
  if (inherits(y, "POSIXt"))
    return(format(y, "%Y-%m-%dT%H:%M:%OS6%z", tz = lubridate::tz(y)))
  if (inherits(y, "Date") || is.factor(y)) return(as.character(y))
  if (is.list(y))
    return(vapply(
      y,
      function(item)
        as.character(jsonlite::toJSON(
          item,
          auto_unbox = FALSE,
          na = "null",
          digits = NA
        )),
      ""
    ))
  if (inherits(y, "difftime")) return(as.numeric(y))
  if (!is.atomic(y) || length(dim(y)))
    file_problem("Use RDS to keep the structured columns in this dataset.")
  y
}
