# Join by the active grouping at this point in the recipe. Resolve the visible
# labels from the same materialized partitions as the other Prepare steps.
match_levels <- function(spec) {
  match_check(
    length(spec$keys) > 0L,
    "Add Group observations before this step. Choose at least one grouping level to match."
  )
  spec <- grouping_migrate_spec(spec)
  keys <- unlist(
    lapply(spec$keys, function(k) {
      if (k == "category") rep(k, length(spec$other$category$columns)) else k
    }),
    use.names = FALSE
  )
  columns <- make.unique(paste0(".llw_group_", keys))
  labels <- unname(grouping_keys()[keys])
  labels[keys == "participant"] <- "Participant ID"
  if ("category" %in% keys) {
    # Category partitions quote labels internally. Match their original values.
    columns[keys == "category"] <- spec$other$category$columns
    labels[keys == "category"] <- paste(
      "Category",
      spec$other$category$columns,
      sep = " \u00b7 "
    )
  }
  extra <- !"local_date" %in% keys
  data.frame(
    key = c(keys, if (extra) "local_date"),
    column = c(columns, if (extra) "Datetime"),
    label = c(labels, if (extra) "Local date (optional)"),
    active = c(rep(TRUE, length(keys)), if (extra) FALSE)
  )
}

match_zone <- function(spec, timezone) {
  if (spec$timezone == "prepared") timezone else spec$timezone
}

match_is_current <- function(a, spec, timezone) {
  !is.null(spec) &&
    identical(grouping_migrate_spec(spec), a$spec) &&
    identical(match_zone(spec, timezone), a$zone) &&
    (is.null(a$state) || identical(a$state$record_zone, timezone)) &&
    (is.null(a$point) || identical(a$point$record_zone, timezone))
}

match_bind <- function(a, spec, timezone) {
  match_check(
    match_is_current(a, spec, timezone),
    "Grouping or local time changed before the match. Edit the match and confirm the levels again."
  )
}

# Changes to earlier steps may be saved as drafts, but they must never
# reinterpret keys by position or apply an unreviewed match.
match_pending_step <- function(context, recipe) {
  if (
    is.null(context) ||
      !any(vapply(
        recipe$steps,
        function(s) s$enabled && s$type == "match_table",
        logical(1)
      ))
  )
    return(NULL)
  spec <- context$initial_grouping
  timezone <- context$timezone
  for (i in seq_along(recipe$steps)) {
    step <- recipe$steps[[i]]
    if (!step$enabled) next
    a <- step$parameters$arguments
    if (step$type == "grouping")
      spec <- preparation_change_grouping(spec %||% new_grouping_spec(), a)
    if (step$type == "timezone") timezone <- a$timezone
    if (step$type == "match_table" && !match_is_current(a, spec, timezone))
      return(list(id = step$id, index = i, source = a$source$name))
  }
  NULL
}

match_edit_for_groups <- function(a, context) {
  spec <- context[["grouping"]] %||% context$initial_grouping
  if (match_is_current(a, spec, context$timezone)) return(a)
  identity <- function(layout) {
    ifelse(
      layout$key == "category",
      paste0("category:", layout$column),
      layout$key
    )
  }
  old <- identity(match_levels(a$spec))
  now <- identity(match_levels(spec))
  a$mapping <- a$mapping[match(now, old)]
  a$mapping[is.na(a$mapping)] <- ""
  a$spec <- grouping_migrate_spec(spec)
  a$zone <- match_zone(spec, context$timezone)
  if (!is.null(a$state)) a$state$record_zone <- context$timezone
  if (!is.null(a$point)) a$point$record_zone <- context$timezone
  a
}

match_source_keys <- function(a) {
  keys <- a$mapping[nzchar(a$mapping)]
  frame <- a$source$data[keys]
  match_check(
    all(vapply(frame, is.character, logical(1))),
    "Choose text keys to preserve leading zeros. Calendar dates may also be Excel date cells."
  )
  date <- match_levels(a$spec)$key[nzchar(a$mapping)] == "local_date"
  if (any(date)) {
    day <- frame[[which(date)]]
    parsed <- as.Date(day, format = "%Y-%m-%d")
    match_check(
      all(is.na(day) | (!is.na(parsed) & format(parsed, "%Y-%m-%d") == day)),
      "Use real calendar dates in YYYY-MM-DD format for Local date."
    )
  }
  frame
}

match_arguments <- function(a) {
  match_check(
    is.list(a) && (is.null(a$state) || is.null(a$point)) &&
      identical(
        names(a),
        c(
          "source",
          "spec",
          "zone",
          "mapping",
          "fields",
          "targets",
          "types",
          if (!is.null(a$state)) "state",
          if (!is.null(a$point)) "point"
        )
      ),
    "Read a table and choose your matching columns first."
  )
  s <- a$source
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  match_check(
    is.list(s) &&
      identical(
        names(s),
        c(
          "name",
          "sheet",
          "header",
          "delimiter",
          "decimal",
          "sha",
          "data",
          if (!is.null(s$glc)) "glc"
        )
      ) &&
      scalar(s$name) &&
      nchar(s$name) <= 180 &&
      !grepl("[/\\\\[:cntrl:]]", s$name) &&
      (!is.null(s$glc) ||
        tolower(tools::file_ext(s$name)) %in% c("csv", "xls", "xlsx")) &&
      scalar(s$sheet) &&
      nchar(s$sheet) <= 60 &&
      !grepl("[[:cntrl:]]", s$sheet) &&
      length(s$header) == 1 &&
      s$header %in% 1:50 &&
      scalar(s$delimiter) &&
      s$delimiter %in% c(",", ";", "\t", "|") &&
      scalar(s$decimal) &&
      s$decimal %in% c(".", ",") &&
      scalar(s$sha) &&
      grepl("^[0-9a-f]{64}$", s$sha) &&
      scalar(a$zone) &&
      preparation_valid_timezone(a$zone),
    "This table's saved settings are incomplete. Read the file again."
  )
  match_data_check(s$data)
  if (!is.null(s$glc)) match_glc_validate(s, a$state)
  levels <- match_levels(a$spec)
  map <- a$mapping
  match_check(
    is.character(map) &&
      length(map) == nrow(levels) &&
      !anyNA(map) &&
      all(map %in% c("", names(s$data))) &&
      any(nzchar(map[levels$active])),
    "Map at least one active grouping level. An extra date alone cannot replace a group."
  )
  keys <- map[nzchar(map)]
  match_check(
    !anyDuplicated(keys),
    "Choose a different source column for each mapped level."
  )
  lookup <- match_source_keys(a)
  if (!is.null(a$state)) {
    state_windows(a, lookup)
    a$targets <- preparation_output_name(a$targets)
    match_check(
      !a$targets %in% c("Id", "Datetime", "file.name", "is.implicit") &&
        !startsWith(a$targets, "llw_"),
      "Use a new name outside the reserved recording fields."
    )
    return(a)
  }
  usable <- stats::complete.cases(lookup)
  match_check(
    any(usable),
    "No complete keys in this table. Empty keys never match."
  )
  ok <- lookup[usable, , drop = FALSE]
  repeated <- duplicated(ok) | duplicated(ok, fromLast = TRUE)
  if (is.null(a$point) && any(repeated)) {
    example <- paste(
      unlist(ok[which(repeated)[1L], , drop = FALSE], use.names = FALSE),
      collapse = " / "
    )
    abort_llw(
      paste(
        sum(duplicated(ok)),
        "extra rows across",
        sum(repeated),
        "source rows with duplicate keys, including",
        paste0(shQuote(example), "."),
        "Map another level or date, or make each source key unique. For intervals, choose Attach states. For individual timestamps, choose Align measurements."
      ),
      "preparation"
    )
  }
  n <- length(a$fields)
  match_check(
    n > 0 &&
      n <= 40 &&
      all(vapply(
        a[c("fields", "targets", "types")],
        function(x) is.character(x) && length(x) == n && !anyNA(x),
        logical(1)
      )) &&
      all(a$fields %in% names(s$data)) &&
      !anyDuplicated(a$fields) &&
      all(a$types %in% c("text", "number")),
    "Choose at least one column to add and its type."
  )
  match_check(
    !any(a$fields %in% keys),
    "Choose values to add from outside the matched key columns."
  )
  a$targets <- unname(vapply(a$targets, preparation_output_name, ""))
  match_check(
    !anyDuplicated(a$targets) &&
      !any(a$targets %in% c("Id", "Datetime", "file.name", "is.implicit")) &&
      !any(startsWith(a$targets, "llw_")),
    "Use unique new names outside the reserved recording fields."
  )
  if (!is.null(a$point)) point_validate(a, lookup)
  match_values(a)
  a
}

match_description <- function(a) {
  levels <- match_levels(a$spec)
  used <- nzchar(a$mapping)
  skipped <- levels$label[!used & levels$active]
  paste(
    c(
      match_source_label(a$source),
      paste(levels$label[used], a$mapping[used], sep = " \u2192 ", collapse = ", "),
      if (length(skipped)) paste("Ignore", paste(skipped, collapse = ", ")),
      if (any(levels$key[used] == "local_date")) a$zone,
      if (!is.null(a$state)) state_description(a) else if (!is.null(a$point)) point_description(a) else
        paste0(a$fields, " \u2192 ", a$targets, " (", a$types, ")", collapse = ", ")
    ),
    collapse = " \u00b7 "
  )
}

match_join <- function(data, a, spec, group_columns) {
  match_bind(a, spec, lubridate::tz(data$Datetime))
  layout <- match_levels(spec)
  use <- layout[nzchar(a$mapping), , drop = FALSE]
  keys <- a$mapping[nzchar(a$mapping)]
  lookup <- match_source_keys(a)
  values <- match_values(a)
  # Only the small key frame participates in the join. Keep the primary rows,
  # attributes, group membership and ordering intact, including explicit gaps.
  main <- lapply(seq_len(nrow(use)), function(i) {
    k <- use$key[i]
    if (!use$active[i]) return(format(data$Datetime, "%Y-%m-%d", tz = a$zone))
    col <- if (k == "category") use$column[i] else unname(group_columns[k])
    match_check(
      length(col) == 1L && col %in% names(data),
      "A selected grouping column is no longer available."
    )
    x <- data[[col]]
    if (inherits(x, "POSIXct"))
      return(format(x, "%Y-%m-%d %H:%M:%S %z", tz = a$zone))
    as.character(x)
  })
  names(main) <- names(lookup) <- paste0("key", seq_along(keys))
  main <- as.data.frame(main, stringsAsFactors = FALSE)
  if (!is.null(a$state)) return(state_join(data, a, main, lookup))
  if (!is.null(a$point)) return(point_join(data, a, main, lookup, values))
  lookup$.position <- seq_len(nrow(lookup))
  pos <- dplyr::left_join(
    main,
    lookup,
    by = names(main),
    na_matches = "never",
    relationship = "many-to-one"
  )$.position
  stopifnot(length(pos) == nrow(data))
  hit <- !is.na(pos)
  if (nrow(data) && !any(hit))
    abort_llw(
      paste(
        "0 of",
        nrow(data),
        "rows match. Check the mapped levels, spaces and leading zeros.",
        "For example, the recording has",
        shQuote(paste(unlist(main[1, , drop = FALSE]), collapse = " / ")),
        "and the table has",
        shQuote(paste(
          unlist(lookup[1, names(main), drop = FALSE]),
          collapse = " / "
        ))
      ),
      "preparation",
      subclass = "llw_match_empty_error"
    )
  match_check(
    !any(a$targets %in% names(data)),
    "Choose new column names. A variable already exists."
  )
  for (name in names(values)) data[[name]] <- values[[name]][pos]
  count <- function(n) format(n, big.mark = ",", scientific = FALSE)
  note <- paste(
    count(sum(hit)),
    "matched \u00b7",
    count(sum(!hit)),
    "unmatched \u00b7",
    count(length(hit)),
    "rows kept \u00b7 0 duplicate keys \u00b7",
    {
      unused <- nrow(lookup) - length(unique(pos[hit]))
      paste(
        unused,
        if (unused == 1L) "unused source row" else "unused source rows"
      )
    }
  )
  people <- dplyr::summarise(
    data.frame(Participant = as.character(data$Id), hit = hit),
    Before = dplyr::n(),
    Matched = sum(.data$hit),
    Unmatched = sum(!.data$hit),
    After = dplyr::n(),
    .by = "Participant"
  )
  stopifnot(sum(people$Before) == nrow(main), sum(people$After) == nrow(data))
  rows <- unique(c(
    utils::head(which(hit & !duplicated(pos)), 3L),
    if (any(!hit))
      utils::head(which(!hit)[!duplicated(main[!hit, , drop = FALSE])], 2L)
  ))
  sample <- data.frame(
    Result = ifelse(hit[rows], "Match", "No match"),
    main[rows, , drop = FALSE],
    values[pos[rows], , drop = FALSE],
    check.names = FALSE
  )
  names(sample) <- c("Result", keys, a$targets)
  unused <- setdiff(seq_len(nrow(lookup)), pos[hit])
  list(
    data = data,
    note = note,
    match = list(
      settings = match_description(a),
      unused = a$source$data[utils::head(unused, 3L), keys, drop = FALSE],
      examples = sample,
      people = people,
      missing = sum(!stats::complete.cases(lookup)),
      source = a$source$name,
      blank = sum(hit & !stats::complete.cases(values)[pos])
    )
  )
}

# Keep downstream steps tied to their explicit fields. Editing a lookup can
# replace its source as well as rename columns, so avoid guessing a substitute.
match_check_following <- function(recipe, position, before, after) {
  removed <- setdiff(before$targets, after$targets)
  numeric_to_text <- intersect(
    before$targets[before$types == "number"],
    after$targets[after$types == "text"]
  )
  if (!length(c(removed, numeric_to_text))) return(invisible(NULL))
  for (i in seq_along(recipe$steps)) {
    step <- recipe$steps[[i]]
    if (i <= position || !step$enabled) next
    a <- step$parameters$arguments
    uses <- preparation_step_inputs(step)
    missing <- intersect(uses, removed)
    numbers <- if (
      preparation_value_step(step) ||
        (step$type == "variable" && a$mode == "range")
    )
      intersect(uses, numeric_to_text)
    if (!length(missing) && !length(numbers)) next
    map <- preparation_call_map()
    abort_llw(
      paste0(
        "Step ",
        i,
        " (",
        map$label[match(step$type, map$type)],
        ") needs ",
        paste(shQuote(c(missing, numbers)), collapse = ", "),
        if (length(numbers)) " as a number",
        ". Keep the original column here or discard this edit and adjust or disable step ",
        i,
        " first."
      ),
      "preparation"
    )
  }
}
