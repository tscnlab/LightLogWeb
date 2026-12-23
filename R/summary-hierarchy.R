# Keep the applied order and declared factor levels from Prepare. Node numbers
# identify paths, so the same label can occur safely under different parents.
summary_hierarchy <- function(source, spec, valid) {
  frame <- grouping_key_frame(source, spec = spec)
  partition <- grouping_partition(frame, spec$keys)
  paths <- partition$keys[spec$keys]
  leaf <- partition$index[valid]
  keys <- spec$keys
  if (!"participant" %in% keys) {
    pairs <- unique(data.frame(path = leaf, participant = frame$participant[valid]))
    paths$path <- seq_len(nrow(paths))
    paths <- dplyr::left_join(paths, pairs, by = "path")
    lookup <- dplyr::mutate(paths[c("path","participant")], leaf = dplyr::row_number())
    leaf <- dplyr::left_join(data.frame(path = leaf, participant = frame$participant[valid]),
      lookup, by = c("path","participant"), relationship = "many-to-one")$leaf
    paths$path <- NULL
    keys <- c(keys, "participant")
  }
  titles <- unname(grouping_keys(legacy = TRUE)[keys])
  columns <- spec$other$category$columns %||% spec$other$category$variable
  if ("category" %in% keys) titles[keys == "category"] <- tools::toTitleCase(paste(gsub("_", " ", columns, fixed = TRUE), collapse = " + "))
  if ("category" %in% keys && length(columns) == 1L && is.factor(source$data[[columns]]))
    paths$category <- factor(paths$category, levels = grouping_quoted(levels(source$data[[columns]])))
  ancestors <- matrix(0L, nrow(paths), length(keys))
  parent <- rep(0L, nrow(paths))
  next_id <- 0L
  nodes <- vector("list", length(keys))
  for (i in seq_along(keys)) {
    key <- keys[i]
    grouped <- dplyr::group_by(data.frame(parent = parent, value = paths[[key]]), .data$parent, .data$value)
    entries <- dplyr::group_keys(grouped)
    label <- as.character(entries$value)
    if (key == "local_date") label <- format(entries$value, "%d %b %Y")
    if (key == "category" && length(columns) == 1L) {
      raw <- source$data[[columns]]
      levels <- unique(c(as.character(raw), levels(raw)))
      label <- levels[match(label, grouping_quoted(levels))]
    }
    missing_label <- paste("Missing", tolower(titles[i]))
    reserved <- !is.na(label) & label %in% c(missing_label, "Blank value")
    label[reserved] <- paste(label[reserved], "(recorded value)")
    label[is.na(label)] <- missing_label
    label[label == ""] <- "Blank value"
    ids <- next_id + seq_len(nrow(entries))
    nodes[[i]] <- data.frame(node = ids, parent = entries$parent, depth = i,
      key = key, label = label, stringsAsFactors = FALSE)
    parent <- ids[dplyr::group_indices(grouped)]
    ancestors[,i] <- parent
    next_id <- max(ids)
  }
  list(nodes = dplyr::bind_rows(nodes), ancestors = ancestors, row_leaf = leaf,
    keys = keys, titles = titles, leaf_people = as.character(paths$participant))
}

# Apply the daily admission rule before partitioning. Threshold durations use
# the cadence of the whole day, even for disjoint observations in one group.
summary_day_parts <- function(d, day) {
  metrics <- names(summary_focus_labels)
  if (length(unique(d$leaf)) == 1L) return(dplyr::bind_cols(
    data.frame(leaf = d$leaf[1], group_h = day$recorded_h), day[c(metrics, "first_s", "files")]))
  d <- d[order(d$Datetime), ]
  epoch <- lightlogr_dominant_epoch_seconds(d$Datetime)
  d$clock <- lubridate::hour(d$Datetime) * 3600 + lubridate::minute(d$Datetime) * 60 + lubridate::second(d$Datetime)
  parts <- dplyr::summarise(d, samples = sum(is.finite(.data$reading)),
    group_h = .data$samples * epoch / 3600,
    duration_above_250 = sum(.data$reading >= 250, na.rm = TRUE) * epoch / 60,
    duration_above_1000 = sum(.data$reading >= 1000, na.rm = TRUE) * epoch / 60,
    duration_below_1 = sum(.data$reading <= 1, na.rm = TRUE) * epoch / 60,
    dose = sum(.data$reading, na.rm = TRUE) * epoch / 3600,
    first_s = if (any(.data$reading >= 250, na.rm = TRUE)) min(.data$clock[.data$reading >= 250], na.rm = TRUE) else NA_real_,
    files = list(sort(unique(.data$file))), .by = "leaf")
  if (day$status == "Included" && is.finite(epoch) && epoch > 0) {
    # On irregular grids LightLogR can average observations before calculating
    # dose. Zero other groups' observed values while retaining every timestamp
    # and every original missing value, so each group keeps its share.
    if (!isTRUE(all.equal(sum(parts$dose), day$dose, tolerance = 1e-8))) {
      parts$dose <- vapply(parts$leaf, function(leaf) {
        reading <- d$reading
        reading[d$leaf != leaf & is.finite(reading)] <- 0
        tryCatch(suppressWarnings(as.numeric(LightLogR::dose(reading, d$Datetime, na.rm = TRUE))), error = function(e) NA_real_)
      }, numeric(1))
    }
    for (metric in metrics) {
      if (!isTRUE(all.equal(sum(parts[[metric]]), day[[metric]], tolerance = 1e-8))) parts[[metric]] <- NA_real_
    }
  }
  parts[parts$samples == 0L | day$status != "Included", c(metrics,"first_s")] <- NA_real_
  parts
}

summary_observed_sum <- function(x) if (length(x) && all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

summary_node_stats <- function(days) {
  dplyr::summarise(days, days = dplyr::n(), people = dplyr::n_distinct(.data$Id),
    included = sum(.data$status == "Included"), excluded = sum(.data$status == "Excluded"),
    unmapped = sum(.data$note == channel_absence),
    unavailable = sum(.data$status == "Unavailable" & .data$note != channel_absence), partial = sum(.data$note == "Partial day included"),
    recorded_h = summary_observed_sum(.data$recorded_h), expected_h = summary_observed_sum(.data$expected_h),
    used_h = summary_observed_sum(.data$group_h[.data$status == "Included"]),
    value = summary_mean(.data$value[.data$status == "Included"]), .by = "node")
}

summary_hierarchy_data <- function(calculated, basis, focus, ids, weighting) {
  hierarchy <- basis$hierarchy
  whole <- calculated[calculated$Id %in% ids, , drop = FALSE]
  whole$day_index <- seq_len(nrow(whole))
  parts <- dplyr::bind_rows(lapply(seq_len(nrow(whole)), function(i) {
    part <- whole$parts[[i]]
    part$day_index <- i
    part
  }))
  whole$parts <- NULL
  whole$value <- whole[[focus]]
  whole$status[whole$status == "Included" & !is.finite(whole$value)] <- "Unavailable"
  whole$group_h <- whole$recorded_h
  whole$node <- 0L
  parts <- dplyr::mutate(parts, piece = .data[[focus]], nleaf = dplyr::n(), .by = "day_index")
  levels <- vector("list", length(hierarchy$keys) + 1L)
  levels[[1]] <- whole
  for (depth in seq_along(hierarchy$keys)) {
    parts$node <- hierarchy$ancestors[parts$leaf, depth]
    rows <- dplyr::summarise(parts, complete = dplyr::n() == .data$nleaf[1],
      amount = if (any(is.finite(.data$piece)) && !any(is.na(.data$piece) & .data$group_h > 0, na.rm = TRUE))
        sum(.data$piece, na.rm = TRUE) else NA_real_,
      hours = summary_observed_sum(.data$group_h),
      first = if (any(is.finite(.data$first_s))) min(.data$first_s, na.rm = TRUE) else NA_real_,
      group_files = list(sort(unique(unlist(.data$files)))), .by = c("day_index","node"))
    d <- whole[rows$day_index, , drop = FALSE]
    partial <- !rows$complete
    d$node <- rows$node
    d$value[partial] <- rows$amount[partial]
    d$group_h[partial] <- rows$hours[partial]
    d$first_s[partial] <- rows$first[partial]
    d$files <- rows$group_files
    absent <- d$status == "Included" & !is.finite(d$value)
    d$status[absent] <- "Unavailable"
    d$note[absent] <- ifelse(d$group_h[absent] == 0, "No measured readings in this group", "Group contribution unavailable")
    levels[[depth + 1L]] <- d
  }
  stats <- dplyr::bind_rows(lapply(levels, summary_node_stats))
  nodes <- hierarchy$nodes
  # With disjoint child days, give each eligible child one vote. Where a day
  # spans children, compute its enclosing value once, then weight people equally.
  if (weighting == "groups") for (depth in rev(seq_along(hierarchy$keys))) {
    children <- nodes[nodes$depth == depth, c("node","parent")]
    means <- dplyr::inner_join(children, stats[c("node","value")], by = "node") |>
      dplyr::summarise(mean = summary_mean(.data$value), .by = "parent")
    child_days <- dplyr::left_join(levels[[depth+1L]][c("node","day_index","status")], children, by = "node")
    eligible <- child_days[whole$status[child_days$day_index] == "Included", c("parent","day_index")]
    overlap <- unique(eligible$parent[duplicated(eligible)])
    if (length(overlap)) {
      people <- levels[[depth]] |>
        dplyr::filter(.data$node %in% overlap, .data$status == "Included") |>
        dplyr::summarise(value = summary_mean(.data$value), .by = c("node","Id")) |>
        dplyr::summarise(mean = summary_mean(.data$value), .by = "node")
      replace <- match(people$node, means$parent)
      means$mean[replace] <- people$mean
    }
    stats$value[match(means$parent,stats$node)] <- means$mean
  }
  list(levels = levels, stats = stats, hierarchy = hierarchy, ids = ids, bin_edges = summary_bin_edges(calculated, focus))
}

summary_browse_view <- function(tree, basis, variable, focus, weighting, node = 0L) {
  h <- tree$hierarchy
  nodes <- h$nodes
  active <- nodes[nodes$node == node, ]
  depth <- if (nrow(active)) active$depth else 0L
  children <- nodes[nodes$parent == node, , drop = FALSE]
  if (length(tree$ids) < nrow(basis$members)) {
    allowed <- h$ancestors[h$leaf_people %in% tree$ids, , drop = FALSE]
    children <- children[children$node %in% allowed, , drop = FALSE]
  }
  stats <- function(ids) {
    x <- tree$stats[match(ids, tree$stats$node), , drop = FALSE]
    empty <- is.na(x$node)
    if (any(empty)) {
      x[empty, setdiff(names(x), c("value","node"))] <- 0
      x$node[empty] <- ids[empty]
    }
    x
  }
  d <- tree$levels[[depth + 1L]]
  d <- d[d$node == node, , drop = FALSE]
  if (!nrow(d)) children <- children[FALSE,,drop=FALSE]
  children <- dplyr::bind_cols(children, stats(children$node)[setdiff(names(tree$stats), "node")])
  title <- if (depth < length(h$keys)) h$titles[depth + 1L] else "Participant"
  child_days <- if (nrow(children)) {
    x <- tree$levels[[depth + 2L]]
    x <- x[x$node %in% children$node, , drop = FALSE]
    x$category <- children$label[match(x$node, children$node)]
    x
  } else dplyr::mutate(d, category = .data$Id)
  included <- child_days$status == "Included"
  groups <- if (nrow(children)) children$label else unique(d$Id)
  path <- integer()
  while (node != 0L) {
    path <- c(node, path)
    node <- nodes$parent[match(node, nodes$node)]
  }
  list(days = d, people = data.frame(Id = sort(unique(d$Id))), overall = stats(if (length(path)) utils::tail(path,1L) else 0L),
    selected_count = length(tree$ids), dataset_count = nrow(basis$members), bin_edges = tree$bin_edges,
    groups = data.frame(category = groups), group_levels = unique(if (nrow(children)) nodes$label[nodes$depth == depth+1L] else basis$members$Id),
    variable = variable, label = unname(basis$variables[variable]), focus = focus, metric = unname(summary_focus_labels[focus]),
    unit = if (focus == "dose") "lx\u00b7h" else "min", zone = basis$zone, weighting = weighting, category = title,
    children = children, path = nodes[match(path, nodes$node),,drop=FALSE],
    hist_days = child_days,
    overlapping = anyDuplicated(child_days$day_index[included]) > 0L,
    within_day = any(d$group_h < d$recorded_h, na.rm = TRUE))
}

# Paging is a table choice. Only the optional chart filter uses those rows.
summary_page_rows <- function(n, page, per_page = 12L) {
  first <- (page - 1L) * per_page + 1L
  last <- min(n, page * per_page)
  if (first <= last) seq.int(first, last) else integer()
}

summary_plot_view <- function(view, page = NULL, per_page = 12L) {
  n <- NROW(view$children)
  if (n <= per_page) return(view)
  view$plot_scope <- paste("All", n, "groups")
  if (is.null(page)) return(view)

  rows <- summary_page_rows(n, page, per_page)
  stopifnot(length(rows) > 0L)
  view$plot_scope <- sprintf("Table groups %d to %d of %d", min(rows), max(rows), n)
  view$plot_rows <- rows
  selected <- view$children$node[rows]
  parts <- view$hist_days[view$hist_days$node %in% selected, , drop = FALSE]
  view$hist_days <- parts
  view$people <- data.frame(Id = sort(unique(parts$Id)))

  # A clock period can share its day with other rows. The grouped histogram
  # shows each contribution, while dots and pooled bars count each day once.
  # Keep only recordings represented by the chosen groups for dot navigation.
  eligible <- parts[parts$status == "Included", , drop = FALSE]
  view$days <- dplyr::summarise(eligible,
    value = sum(.data$value), files = list(sort(unique(unlist(.data$files)))),
    .by = c("Id", "date", "status", "day_index"))
  view
}
