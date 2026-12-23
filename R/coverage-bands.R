# The clock and classifications come from the very same participant track
# as the Dashboard. Clip at local midnight, including short and long days.
coverage_bands <- function(track, event) {
  if (event$kind != "day" || !track$known) return(NULL)
  labels <- c(
    before = "Outside span",
    after = "Outside span",
    gap = "Implicit gap",
    between = "Implicit gap between files",
    missing = "Missing value",
    generated = "Explicit gap"
  )
  style <- c(
    before = "edge",
    after = "edge",
    gap = "gap",
    between = "gap",
    missing = "missing",
    generated = "masked"
  )
  source <- track$events
  keep <- source$kind %in%
    names(labels) &
    source$from < event$to &
    source$to > event$from
  bands <- source[keep, c("kind", "from", "to")]
  bands <- bands[order(bands$from), ]
  bands$from <- pmax(bands$from, event$from)
  bands$to <- pmin(bands$to, event$to)
  bands$style <- unname(style[bands$kind])
  bands$label <- unname(labels[bands$kind])
  exact <- which(event$from == track$start & event$to == track$end)
  day <- if (length(exact) == 1L) track$days[exact, , drop = FALSE]
  title <- if (!is.null(day) && is.finite(day[["Expected epochs"]])) {
    paste(
      session_number(day[["Observed focus epochs"]]),
      "of",
      session_number(day[["Expected epochs"]]),
      "slots observed"
    )
  }
  # A single printed time range is useful for a simple break. A dense day
  # gets a count per kind. Do not copy all the individual spans to the UI.
  kinds <- unique(bands$kind)
  summary <- vapply(
    kinds,
    function(k) {
      part <- bands[bands$kind == k, ]
      if (nrow(part) > 1L) return(paste0(labels[[k]], " (", nrow(part), ")"))
      times <- coverage_clock(
        c(part$from, part$to),
        track$zone,
        if (any(c(part$from, part$to) %% 60 != 0)) "%H:%M:%S" else "%H:%M"
      )
      if (length(exact) && part$to == event$to) times[2] <- "24:00"
      if (
        length(unique(coverage_clock(
          c(part$from, part$to),
          track$zone,
          "%z"
        ))) >
          1L
      )
        times <- coverage_clock(c(part$from, part$to), track$zone, "%H:%M %Z")
      paste(labels[[k]], paste(times, collapse = "\u2013"))
    },
    character(1)
  )
  list(
    data = bands,
    title = title,
    labels = summary,
    style = unname(style[kinds])
  )
}

coverage_band_key <- function(bands) {
  shiny::tags$div(
    class = "cov-key",
    if (length(bands$title)) shiny::tags$strong(bands$title),
    lapply(seq_along(bands$labels), function(i) {
      shiny::tags$span(
        shiny::tags$i(class = paste0("cov-", bands$style[i])),
        bands$labels[i]
      )
    })
  )
}

coverage_band_alt <- function(bands) {
  paste(c(bands$title, bands$labels), collapse = ". ")
}

draw_coverage_bands <- function(bands, limits, width, dark) {
  colours <- if (dark) {
    c(
      edge = "#415457",
      gap = "#FFAB65",
      missing = "#C0A3EF",
      masked = "#ECD285"
    )
  } else {
    c(
      edge = "#AAC3C4",
      gap = "#B85314",
      missing = "#7752A3",
      masked = "#8D6A11"
    )
  }
  for (style in names(colours)) {
    d <- bands$data[bands$data$style == style, ]
    if (!nrow(d)) next
    ink <- colours[[style]]
    left <- d$from
    right <- d$to
    # Bound drawing work for rapidly alternating values. Only the image
    # is reduced to pixels. The selected rows and clock remain exact.
    pixels <- max(1L, as.integer(width))
    if (length(left) > pixels) {
      step <- diff(limits[1:2]) / pixels
      a <- pmax(1, floor((left - limits[1]) / step) + 1)
      b <- pmin(pixels, ceiling((right - limits[1]) / step))
      hit <- cumsum(tabulate(a, pixels) - tabulate(b + 1L, pixels)) > 0L
      run <- rle(hit)
      end <- cumsum(run$lengths)
      left <- limits[1] + (end - run$lengths)[run$values] * step
      right <- limits[1] + end[run$values] * step
    }
    graphics::rect(
      left,
      limits[3],
      right,
      limits[4],
      col = grDevices::adjustcolor(
        ink,
        alpha.f = if (style == "edge") .32 else .18
      ),
      border = NA
    )
    if (style == "gap")
      graphics::rect(
        left,
        limits[3],
        right,
        limits[4],
        density = 10,
        angle = 60,
        col = grDevices::adjustcolor(ink, alpha.f = .45),
        border = NA
      )
    graphics::rect(
      left,
      limits[4] - diff(limits[3:4]) * .026,
      right,
      limits[4],
      col = ink,
      border = NA
    )
  }
}
