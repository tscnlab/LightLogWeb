# Overview follows Coverage. A display group selects recordings. Once a
# recording qualifies, show its entire prepared span, including filtered gaps.
overview_page <- function(files, selected) {
  index <- match(selected, files)
  stopifnot(!is.na(index))
  first <- ((index - 1L) %/% 15L) * 15L + 1L
  seq.int(first, min(first + 14L, length(files)))
}

overview_page_label <- function(x) {
  if (x$total == 1L) return("1 recording")
  if (x$total == length(x$page)) return(paste(x$total, "recordings"))
  paste0(min(x$page), "\u2013", max(x$page), " of ", x$total)
}

overview_legend_text <- function() {
  "Circle = start   Square = end   Orange = gap   Purple = selected date"
}

overview_data <- function(obs, basis, groups, selected) {
  files <- sort(unique(obs$file[obs$group %in% groups]))
  page <- overview_page(files, selected)
  x <- obs[obs$file %in% files[page], , drop = FALSE]
  # The slot builder inserts only phase-aligned missing timestamps. Explicit
  # gap rows can carry metadata but never supply observations.
  absent <- is.na(x$row)
  explicit <- rep(FALSE, nrow(x))
  if ("is.implicit" %in% names(basis$data))
    explicit <- basis$data$is.implicit[x$row] %in% TRUE
  gap <- absent | explicit
  # A break between files always ends a run, even across adjacent gaps.
  x$first <- gap &
    !(dplyr::lag(gap, default = FALSE) &
      dplyr::lag(x$file) == x$file &
      x$regular)
  x$absent <- absent
  x$explicit <- explicit
  rows <- dplyr::summarise(
    x,
    start = min(.data$instant),
    end = max(.data$instant),
    regular = all(.data$regular),
    epoch = dplyr::first(.data$epoch),
    slots = dplyr::n(),
    filled = sum(is.finite(.data$value)),
    absent = sum(.data$absent),
    explicit = sum(.data$explicit),
    gaps = sum(.data$first),
    .by = "file"
  )
  rows$label <- basis$files[rows$file]
  rows$missing <- rows$slots - rows$filled - rows$absent - rows$explicit
  # Width represents missing slots up to the following scheduled instant.
  # Never extend a bar beyond the last timestamp. On an uncertain clock
  # mark only known gap timestamps, without drawing an inferred interval.
  first <- which(x$first)
  last <- which(
    gap &
      !(dplyr::lead(gap, default = FALSE) &
        dplyr::lead(x$file) == x$file &
        x$regular)
  )
  ix <- match(x$file[first], rows$file)
  until <- x$instant[last] + ifelse(x$regular[last], x$epoch[last], 0)
  gaps <- data.frame(
    file = x$file[first],
    start = x$instant[first],
    end = pmin(until, rows$end[ix]),
    slots = last - first + 1L
  )
  list(rows = rows, gaps = gaps, page = page, total = length(files))
}

overview_readout <- function(x, zone) {
  z <- x$rows
  stamp <- function(t) format(t, "%Y-%m-%d %H:%M:%S %z", tz = zone)
  data.frame(
    Recording = z$label,
    Start = stamp(z$start),
    End = stamp(z$end),
    Filled = z$filled,
    Absent = z$absent,
    Explicit = z$explicit,
    Missing = z$missing,
    Regular = z$regular
  )
}

overview_inks <- function(dark) {
  if (dark)
    c(
      line = "#64c7c5",
      start = "#86e1d5",
      end = "#c1ccff",
      gap = "#ffb06d",
      selected = "#cbabff",
      highlight = "#253e4a"
    ) else
    c(
      line = "#21858a",
      start = "#006c68",
      end = "#263f69",
      gap = "#c4540b",
      selected = "#6941a5",
      highlight = "#edf2fa"
    )
}

overview_ticks <- function(from, to, elapsed, zone, pixels) {
  n <- max(2L, min(8L, floor((pixels - 85) / 88)))
  span <- as.numeric(to) - as.numeric(from)
  if (elapsed) {
    unit <- if (span >= 2 * 86400) 86400 else if (span >= 7200) 3600 else if (
      span >= 120
    )
      60 else 1
    at <- pretty(c(0, span / unit), n = n)
    at <- at[at >= 0 & at * unit <= span]
    if (length(at) > n + 1L) at <- at[seq(1, length(at), 2)]
    return(list(
      at = from + at * unit,
      labels = as.character(at),
      title = paste(
        switch(
          as.character(unit),
          "86400" = "Days",
          "3600" = "Hours",
          "60" = "Minutes",
          "Seconds"
        ),
        "from recording start"
      )
    ))
  }
  at <- if (span > 0) pretty(c(from, to), n = n) else from
  at <- at[at >= from & at <= to]
  if (!length(at)) at <- from
  if (length(at) > n + 1L) at <- at[seq(1, length(at), 2)]
  fmt <- if (span < 120) "%H:%M:%S" else if (span < 4 * 86400)
    "%d %b\n%H:%M" else if (span > 180 * 86400) "%b\n%Y" else "%d %b"
  labels <- format(at, fmt, tz = zone)
  if (anyDuplicated(labels)) labels <- format(at, "%H:%M\n%z", tz = zone)
  years <- unique(format(c(from, to), "%Y", tz = zone))
  list(
    at = at,
    labels = labels,
    title = paste(paste(years, collapse = " \u2013 "), zone, sep = " \u00b7 ")
  )
}

overview_plot <- function(
  x,
  selected,
  date,
  axis,
  zone,
  signature,
  dark,
  pixels
) {
  z <- x$rows
  n <- nrow(z)
  ink <- overview_inks(dark)
  elapsed <- identical(axis, "elapsed")
  offset <- if (elapsed) as.numeric(z$start) else rep(0, n)
  # Shift elapsed spans to a common origin only for plotting. The source
  # timestamps, gap bounds and inspection always stay on the original clock.
  z$Id <- rev(seq_len(n))
  start <- z$start - offset
  end <- z$end - offset
  ends <- data.frame(Id = rep(z$Id, 2), Datetime = c(start, end))
  g <- x$gaps
  ix <- match(g$file, z$file)
  g$Id <- z$Id[ix]
  g$start <- g$start - offset[ix]
  g$end <- g$end - offset[ix]
  lo <- min(start)
  hi <- max(end)
  ticks <- overview_ticks(lo, hi, elapsed, zone, pixels)
  # Preserve exact runs in the data. When thousands of short gaps land in
  # the same pixel, draw one tick per occupied column to bound plot size.
  span <- max(1, as.numeric(hi) - as.numeric(lo))
  short <- (as.numeric(g$end) - as.numeric(g$start)) * pixels < 2 * span
  marks <- g[short, , drop = FALSE]
  bin <- floor((as.numeric(marks$start) - as.numeric(lo)) * pixels / span)
  marks <- marks[!duplicated(data.frame(marks$Id, bin)), , drop = FALSE]
  p <- suppressMessages(LightLogR::gg_overview(
    ends,
    gap.data = g[!short, , drop = FALSE]
  ))
  # Keep the public overview geometry and use the same colours as its key.
  p$layers[[1]]$aes_params <- list(colour = ink[["line"]], linewidth = 2.2)
  if (any(!short))
    p$layers[[2]]$aes_params <- list(colour = ink[["gap"]], linewidth = 2.8)
  k <- length(p$layers)
  p$layers[[k - 1L]]$aes_params <- list(
    shape = 16,
    colour = ink[["start"]],
    size = 3
  )
  p$layers[[k]]$aes_params <- list(
    shape = 15,
    colour = ink[["end"]],
    size = 2.6
  )
  pick <- match(selected, z$file)
  bounds <- dashboard_day_boundaries(as.Date(date), zone)
  left <- max(z$start[pick], bounds$start) - offset[pick]
  right <- min(z$end[pick], bounds$end) - offset[pick]
  y <- z$Id[pick]
  p$data$panel <- signature
  highlight <- ggplot2::annotate(
    "rect",
    xmin = lo,
    xmax = hi,
    ymin = y - .46,
    ymax = y + .46,
    fill = ink[["highlight"]]
  )
  p$layers <- c(list(highlight), p$layers)
  label <- z$label
  maxchars <- if (pixels < 380) 11L else if (pixels < 650) 19L else 27L
  long <- nchar(label) > maxchars
  if (any(long))
    label[long] <- paste0(
      x$page[long],
      " \u00b7 \u2026",
      substring(label[long], nchar(label[long]) - maxchars + 6L)
    )
  p <- p +
    ggplot2::geom_segment(
      data = marks,
      inherit.aes = FALSE,
      ggplot2::aes(
        x = .data$start,
        xend = .data$start,
        y = .data$Id - .16,
        yend = .data$Id + .16
      ),
      colour = ink[["gap"]],
      linewidth = 1.1
    ) +
    ggplot2::annotate(
      "segment",
      x = left,
      xend = right,
      y = y - .25,
      yend = y - .25,
      colour = ink[["selected"]],
      linewidth = 1.25,
      lineend = "round"
    ) +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel)) +
    ggplot2::scale_y_continuous(
      NULL,
      breaks = z$Id,
      labels = label,
      limits = c(.5, n + .5),
      expand = c(0, 0)
    ) +
    ggplot2::labs(caption = NULL) +
    visualization_theme(dark) +
    ggplot2::theme(
      strip.text = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(
        linewidth = .35,
        linetype = "dotted"
      ),
      axis.text.y = ggplot2::element_text(size = if (pixels < 380) 8.5 else 10),
      axis.text.x = ggplot2::element_text(size = if (pixels < 380) 8.5 else 10),
      plot.margin = ggplot2::margin(4, 12, 4, 2)
    )
  suppressMessages(
    p +
      ggplot2::scale_x_datetime(
        ticks$title,
        breaks = ticks$at,
        labels = ticks$labels,
        timezone = zone,
        expand = ggplot2::expansion(mult = .045, add = if (hi == lo) 1 else 0)
      )
  )
}
