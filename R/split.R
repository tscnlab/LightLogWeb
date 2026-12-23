# Split works on source rows before a full recipe can fit in Prepare.
# The separate bound covers one raw scan, indices and up to two output copies.
split_budget <- function(record, budget, data = NULL) {
  input <- max(length(record$raw_payload), as.numeric(utils::object.size(data)))
  required <- 64 * 1024^2 + as.numeric(utils::object.size(record)) + 10 * input
  if (length(budget) != 1L || !is.finite(budget) || required > budget)
    abort_llw("Even the smaller split operation exceeds this session's budget. Split the sources before appending or import fewer rows.", "resource")
  invisible(required)
}

split_values <- function(data, field) {
  if (identical(field, "date"))
    return(as.Date(as.POSIXlt(data$Datetime, tz = lubridate::tz(data$Datetime))))
  if (identical(field, "id")) return(as.character(data$Id))
  column <- match(field, paste0("column", seq_along(data)))
  if (is.na(column)) abort_llw("Choose an available field again.", "validation")
  data[[column]]
}

split_index <- function(data) {
  dashboard_assert_canonical_data(data, "source data")
  id <- as.character(data$Id)
  people <- match(id, unique(id))
  zone <- lubridate::tz(data$Datetime)
  fields <- list()
  add <- function(key, label, limit) {
    values <- split_values(data, key)
    levels <- sort(unique(values), na.last = TRUE)
    if (length(levels) < 2L || length(levels) > limit) return()
    index <- match(values, levels)
    # A compact cross-tabulation is sufficient to show overlapping IDs.
    pairs <- dplyr::distinct(data.frame(person = people, choice = index))
    if (nrow(pairs) > 100000L) return()
    text <- as.character(levels)
    text[is.na(levels)] <- "(missing)"
    text[!nzchar(trimws(text))] <- "(blank)"
    fields[[key]] <<- list(label = label, levels = levels, text = make.unique(text),
      rows = tabulate(index, length(levels)), pairs = pairs)
  }
  add("id", "Participant ID", 10000L)
  add("date", paste("Local date", zone, sep = " \u00b7 "), 10000L)
  for (i in seq_along(data)) {
    x <- data[[i]]
    if (names(data)[i] %in% c("Id", "Datetime") || !is.null(dim(x))) next
    if (is.factor(x) || is.character(x) || is.logical(x) ||
        (is.numeric(x) && !is.object(x) && all(is.na(x) | x %in% c(0, 1))))
      add(paste0("column", i), paste("Group by", names(data)[i]), 512L)
  }
  if (!length(fields)) abort_llw(
    "No source field can separate these rows. Choose a dataset with multiple IDs, dates or categories.", "validation")
  list(fields = fields, rows = nrow(data), zone = zone, missing_id = anyNA(id) || any(!nzchar(trimws(id))))
}

split_plan <- function(index, field, selected, mode, first, second) {
  part <- index$fields[[field]]
  if (is.null(part) || !mode %in% c("both", "keep", "remove"))
    abort_llw("Choose how to divide the source rows.", "validation")
  keys <- paste0(field, "_", seq_along(part$levels))
  chosen <- match(selected, keys)
  if (anyNA(chosen)) abort_llw("Choose values from the current field.", "validation")
  take <- seq_along(keys) %in% chosen
  if (mode == "remove") take <- !take
  if (!any(take) || all(take))
    abort_llw("Select at least one value and leave at least one out.", "validation")
  names <- clean_dataset_display_name(first)
  if (mode == "both") {
    assert_dataset_display_name_available(second, names)
    names <- c(names, clean_dataset_display_name(second))
  }
  side <- take[part$pairs$choice]
  a <- unique(part$pairs$person[side])
  b <- unique(part$pairs$person[!side])
  list(field = field, label = part$label, mode = mode, names = names,
    levels = part$levels, take = take, people = c(length(a), length(b)),
    rows = c(sum(part$rows[take]), sum(part$rows[!take])), overlap = length(intersect(a, b)))
}

split_worker <- function(payload, spec = NULL) {
  record <- payload$record
  split_budget(record, payload$budget)
  record <- validate_dataset_record(record)
  raw <- dataset_raw_data(record)
  split_budget(record, payload$budget, raw)
  if (is.null(payload$plan)) return(list(index = split_index(raw)))
  plan <- payload$plan
  value <- split_values(raw, plan$field)
  take <- plan$take[match(value, plan$levels)]
  if (anyNA(take) || !identical(c(sum(take), sum(!take)), plan$rows) || !all(plan$rows > 0L))
    abort_llw("The source changed. Review the split again.", "validation")
  # Source metadata and its namespace stay intact, as for Duplicate. A new
  # source has no applied steps, cached output schema or inherited undo stack.
  record$recipe <- new_recipe()
  record$analysis_settings$preparation_schema <- NULL
  record$analysis_settings$plot_grouping <- NULL
  records <- lapply(seq_along(plan$names), function(i) {
    keep <- if (i == 1L) take else !take
    rows <- raw[keep, , drop = FALSE]
    copy <- duplicate_dataset_record(record, plan$names[i])
    copy$raw_payload <- serialize_dataset_data(rows, "raw_data")
    copy$prepared_payload <- copy$raw_payload
    copy$raw_checksum <- sha256_raw(copy$raw_payload)
    copy$provenance$split <- list(field = plan$label, timezone = lubridate::tz(raw$Datetime),
      values = plan$levels[if (i == 1L) plan$take else !plan$take],
      input_rows = nrow(raw), retained_rows = nrow(rows), source = copy$provenance$duplicated_from)
    preparation_check_budget(copy, payload$budget, rows)
    validate_dataset_record(copy)
  })
  list(records = records)
}
