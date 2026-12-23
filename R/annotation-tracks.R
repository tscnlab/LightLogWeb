# Allocate by pair, independently of display order. Reserve the colour even
# when its sections fall outside the visible day. The delimiter cannot be
# entered in a validated column or label.
annotation_colours <- function(parts, previous = integer()) {
  if (!length(parts)) return(integer())
  keys <- unique(paste(annotation_columns_of(parts), vapply(parts, function(p) p$label, ""), sep = "\r"))
  colours <- previous[intersect(names(previous), keys)]
  counts <- tabulate(colours, nbins = 6L)
  for (key in setdiff(keys, names(colours))) {
    # Each destination shares one bar. Avoid a repeated colour within it
    # even when another column has consumed the rest of the palette.
    prefix <- sub("\r.*", "\r", key)
    used <- if (length(colours)) colours[startsWith(names(colours), prefix)] else integer()
    available <- setdiff(seq_along(counts), used)
    if (length(available)) {
      i <- available[which.min(counts[available])]
      counts[i] <- counts[i] + 1L
    } else {
      i <- min(setdiff(seq_len(length(used) + 1L), used))
    }
    colours[key] <- i
  }
  colours
}

# Keep separate runs for each label. Resolve the saved sections first,
# so Fill and Replace have the same meaning as in Prepare.
annotation_tracks <- function(v, book = NULL, colours = NULL) {
  parts <- c(v$annotation$applied, book$parts)
  if (!length(parts) || !nrow(v$shown)) return(list())
  a <- annotation_overlay(v, book)$annotation
  columns <- annotation_columns_of(parts)
  labels <- vapply(parts, function(p) p$label, "")
  result <- list()
  if (is.null(colours)) colours <- annotation_colours(parts)
  for (column in unique(columns)) {
    values <- a$data[[column]]
    keys <- unique(labels[columns == column])
    groups <- split(seq_along(values), factor(values, levels = keys))
    for (i in seq_along(keys)) {
      rows <- groups[[i]]
      if (!length(rows)) next
      times <- v$shown$time[rows]
      files <- v$shown$file[rows]
      # A gap, a file change or a reading with a different label breaks a bar.
      link <- diff(rows) == 1L & files[-1L] == files[-length(files)] &
        is.finite(v$epoch) & abs(diff(times) - v$epoch) <= max(1e-6, v$epoch * 1e-7)
      link[is.na(link)] <- FALSE
      result[[length(result) + 1L]] <- list(column = column, label = keys[i],
        number = colours[[paste(column, keys[i], sep = "\r")]],
        count = length(rows), draft = column %in% names(book$effects),
        start = times[c(TRUE, !link)], end = times[c(!link, TRUE)])
    }
  }
  attr(result, "limits") <- v$xlim
  result
}

annotation_track_columns <- function(tracks) {
  columns <- vapply(tracks, function(track) track$column, "")
  unname(split(tracks, factor(columns, levels = unique(columns))))
}

annotation_tracks_ui <- function(tracks, panel) {
  if (!length(tracks)) return(NULL)
  limits <- attr(tracks, "limits")
  # Only run boundaries are drawn. A non-scaling outline keeps even a single
  # reading visible without assigning it a duration or joining distant points.
  x <- function(t) round(100000 * (t - limits[1]) / diff(limits))
  margin <- sprintf("margin-left:%.5f%%;margin-right:%.5f%%", 100 * panel[1], 100 * (1 - panel[2]))
  # Use one aligned bar per destination. Every colour key and its matching
  # path use the same assignment, including after a day or zoom change.
  colour <- function(track) paste0("ann-colour-", min(track$number, 7L))
  extra <- function(track) {
    if (track$number > 6L) sprintf("--ann-hue:%d", (278 + 137 * (track$number - 7L)) %% 360L)
  }
  count <- function(track) {
    paste(format(track$count, big.mark = ","), if (track$count == 1L) "reading" else "readings")
  }
  key <- function(track) {
    tags$span(class = paste("ann-track-key", colour(track)), style = extra(track),
      tags$span(track$label), tags$span(class = "ann-track-count", count(track)))
  }
  runs <- function(track) {
    path <- paste0("M", x(track$start), " 1H", x(track$end), "V7H", x(track$start), "Z", collapse = "")
    tags$path(class = colour(track), style = extra(track), d = path,
      fill = "currentColor", stroke = "currentColor",
      `stroke-width` = "1.5", `vector-effect` = "non-scaling-stroke",
      tags$title(paste(track$column, "=", track$label, "\u00b7", count(track))))
  }
  tags$div(class = "ann-tracks", role = "region",
    `aria-label` = "Annotation labels in the displayed time window",
    lapply(annotation_track_columns(tracks), function(group) {
      first <- group[[1L]]
      tags$div(class = "ann-track", role = "group", `aria-label` = first$column,
        tags$div(class = "ann-track-title",
          tags$span(class = "ann-track-name", tags$strong(first$column),
            tags$span(class = "ann-track-count", if (first$draft) "Draft" else "Saved")),
          lapply(group, key)),
        tags$div(style = margin, class = "ann-track-bar",
          tags$svg(viewBox = "0 0 100000 8", preserveAspectRatio = "none", `aria-hidden` = "true",
            lapply(group, runs))))
    }))
}
