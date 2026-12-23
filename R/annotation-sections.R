# One editable step per destination, even when hundreds of intervals are marked.
# Keep the original one-section representation readable for earlier recipes.
annotation_sections <- function(a) a$sections %||% list(a)
annotation_labels <- function(a) unique(vapply(annotation_sections(a), function(p) p$label, ""))
annotation_columns_of <- function(parts) vapply(parts, function(p) p$column, "")

annotation_arguments <- function(a) {
  if (is.null(a$sections)) return(annotation_section(a))
  if (!identical(names(a), c("column", "create", "sections")) ||
      !is.list(a$sections) || length(a$sections) < 2L)
    annotation_abort("Choose at least one section for this annotation.")
  parts <- lapply(a$sections, annotation_section)
  if (!identical(a$column, parts[[1]]$column) || !identical(a$create, parts[[1]]$create) ||
      !all(annotation_columns_of(parts) == a$column) ||
      any(vapply(parts[-1], function(x) x$create, FALSE)) ||
      !all(vapply(parts, function(x) identical(x$channel, parts[[1]]$channel) &&
        identical(x$zone, parts[[1]]$zone), FALSE)))
    annotation_abort("Check the annotation column, measurement and time zone of the sections.")
  a$sections <- parts
  a
}

# Recompute the creator after a removal. A column already present in the
# entering recipe always keeps its earlier creator and explicit policies.
annotation_pack <- function(parts, existing) {
  cols <- annotation_columns_of(parts)
  lapply(unique(cols), function(column) {
    group <- parts[cols == column]
    for (i in seq_along(group)) {
      group[[i]]$create <- i == 1L && !column %in% existing
      if (group[[i]]$create) group[[i]]$policy <- "fill"
    }
    if (length(group) == 1L) return(group[[1L]])
    list(column = column, create = group[[1L]]$create, sections = group)
  })
}

# The index lives only during replay. Stable identities are always checked
# inside the time window, including repeated times in different recordings.
annotation_index <- function(data, parts) {
  if (length(parts) <= 3L || is.null(data)) return(function(i) NULL)
  t <- as.numeric(data$Datetime)
  ids <- order(t, na.last = NA, method = "radix")
  times <- t[ids]
  left <- findInterval(vapply(parts, function(p) p$bounds[1], 0), times, left.open = TRUE)
  right <- findInterval(vapply(parts, function(p) p$bounds[2], 0), times)
  function(i) if (right[i] > left[i]) ids[seq.int(left[i] + 1L, right[i])] else integer()
}

annotation_rows <- function(data, parts, raw = NULL) {
  index <- annotation_index(data, parts)
  original <- annotation_index(raw, parts)
  lapply(seq_along(parts), function(i)
    annotation_matches(data, parts[[i]], raw, index(i), original(i))$rows)
}

# Fold policies in section order on the affected rows only. Count distinct
# readings per column, including when a later replacement restores a label.
annotation_effect <- function(data, parts, matches) {
  first <- parts[[1L]]
  column <- first$column
  if (first$create && column %in% names(data)) annotation_abort("Choose a new column name.")
  if (!first$create && !is.character(data[[column]])) annotation_abort("The annotation column is unavailable.")
  all_rows <- unlist(matches, use.names = FALSE)
  rows <- unique(all_rows)
  before <- if (first$create) rep(NA_character_, length(rows)) else data[[column]][rows]
  values <- before
  conflicts <- logical(length(rows))
  positions <- match(all_rows, rows)
  counts <- integer(length(parts))
  offset <- 0L
  for (i in seq_along(parts)) {
    a <- parts[[i]]
    n <- length(matches[[i]])
    j <- positions[offset + seq_len(n)]
    offset <- offset + n
    old <- values[j]
    different <- !is.na(old) & old != a$label
    conflicts[j[different]] <- TRUE
    counts[i] <- sum(different)
    write <- is.na(old) | (a$policy == "replace" & different)
    if (any(write)) values[j[write]] <- a$label
  }
  list(rows = rows, values = values, conflicts = counts, counts = c(selected = length(rows),
    existing = sum(!is.na(before)), conflicts = sum(conflicts),
    written = sum(is.na(before) | before != values)))
}
