visualization_clock <- function(seconds) {
  sprintf("%02d:%02d", as.integer(seconds %/% 3600), as.integer(seconds %% 3600 %/% 60))
}

visualization_day_key <- function(file, date) paste(file, date, sep = "/", recycle0 = TRUE)

visualization_colour <- function() c("Above zero" = "#07747b", "Measured zero" = "#283951",
  "Below zero" = "#a64f83", "Missing" = "#ad5319", "Timing uncertain" = "#d5c6e4", "Outside file" = "#dce1e0")

visualization_theme <- function(dark = FALSE) {
  ink <- if (dark) "#eef7f5" else "#173638"
  ggplot2::theme_minimal(base_size = 11, base_family = "sans") + ggplot2::theme(
    text = ggplot2::element_text(colour = ink),
    axis.text = ggplot2::element_text(colour = ink, size = 10.5),
    axis.title = ggplot2::element_text(colour = ink, size = 11),
    panel.grid.major = ggplot2::element_line(colour = if (dark) "#36545a" else "#e2e8e5", linewidth = .4),
    panel.grid.minor = ggplot2::element_blank(),
    plot.background = ggplot2::element_rect(fill = if (dark) "#10282f" else "white", colour = NA),
    plot.margin = ggplot2::margin(6,15,4,3), legend.position = "bottom")
}

visualization_limits <- function(values, include_zero = TRUE) {
  values <- values[is.finite(values)]
  if (!length(values)) return(c(0, 1))
  limits <- range(c(if (include_zero) 0, values))
  if (limits[1] < limits[2]) return(limits)
  if (include_zero) c(0, 1) else limits + c(-1, 1) * max(.5, abs(limits[1]) * .01)
}

visualization_light_breaks <- function(limits) {
  largest <- max(abs(limits), na.rm = TRUE)
  if (!is.finite(largest) || largest < 1) return(pretty(limits, 4))
  powers <- 10^seq(0, floor(log10(largest)))
  ticks <- sort(c(-powers, 0, powers))
  ticks[ticks >= limits[1] & ticks <= limits[2]]
}

visualization_scale_choice <- function(choice) {
  if (length(choice) == 1L && choice %in% c("symlog", "linear")) choice else "auto"
}

visualization_transform <- function(scale) {
  if (scale == "symlog") LightLogR::symlog_trans() else scales::transform_identity()
}

visualization_map_columns <- function(pixels, layout) {
  if (layout == "one" || pixels < 420 || (layout == "auto" && pixels < 540)) 1L else 2L
}

visualization_bands <- function(lux, observed, palette = "D") {
  cuts <- if (lux) c(1,10,100,1000,10000) else {
    ticks <- pretty(observed, n = 5)
    ticks[ticks > observed[1] & ticks < observed[2]]
  }
  if (length(cuts)) {
    labels <- format(cuts, trim = TRUE, big.mark = ",", scientific = FALSE, drop0trailing = TRUE, digits = 12)
    bands <- c(paste0("<", labels[1]), if (length(cuts) > 1L) paste(utils::head(labels,-1), "to", paste0("<",utils::tail(labels,-1))),
      paste0("\u2265", utils::tail(labels,1)))
  } else {
    bands <- if (observed[1] == observed[2]) format(observed[1], trim = TRUE) else "Observed range"
  }
  list(breaks = c(-Inf, cuts, Inf), colours = stats::setNames(ggplot2::scale_fill_viridis_d(option = palette)$palette(length(bands)), bands))
}

# Equal tenths inside the linear part, then multiples 2 through 9 of each power of ten.
visualization_symlog_marks <- function(domain) {
  largest <- max(abs(domain))
  decades <- if (largest >= 1) 10^seq(0, floor(log10(largest))) else numeric()
  grid <- c(seq_len(9)/10, as.vector(outer(1:9, decades)))
  values <- sort(unique(c(-grid, 0, grid)))
  values <- values[is.finite(values) & values >= domain[1] & values <= domain[2]]
  transform <- LightLogR::symlog_trans()$transform
  edges <- transform(domain)
  data.frame(value = values, position = (transform(values) - edges[1])/diff(edges), major = abs(values) %in% c(0, decades))
}

# Prioritise landmarks on the same transform as the tiles. Reserve space for each printed label.
visualization_key_ticks <- function(domain, scale, pixels) {
  transform <- visualization_transform(scale)$transform
  edges <- transform(domain)
  landmarks <- if (scale == "linear") c(0, pretty(domain, 3)) else c(0, 1, 10, 100, 1000, -1, -10, -100, -1000)
  values <- unique(c(landmarks, domain))
  values <- values[values >= domain[1] & values <= domain[2]]
  labels <- vapply(values, function(x) format(signif(x, 4), trim = TRUE, big.mark = ",", scientific = FALSE), character(1))
  pos <- (transform(values) - edges[1]) / diff(edges)
  # Match the label boxes in the HTML key: one tabular Source Sans digit (1ch at .77rem) per character.
  widths <- nchar(labels) * 6.125
  left <- pmax(0, pmin(pixels - widths, pos * pixels - widths / 2))
  lane <- integer(length(values))
  for (i in seq_along(values)) {
    clashes <- left[i] < left + widths + 8 & left[i] + widths[i] + 8 > left
    occupied <- lane[clashes & lane > 0L]
    if (values[i] %in% landmarks) {
      free <- setdiff(1:2, occupied)
      if (length(free)) lane[i] <- free[1L]
    } else if (!length(occupied)) lane[i] <- 1L
  }
  keep <- which(lane > 0L)
  keep <- keep[order(pos[keep])]
  data.frame(value = values[keep], label = labels[keep], position = pos[keep], lane = lane[keep])
}

visualization_map_plot <- function(cells, basis, width, scale, bands, signature, unit, domain, plot_width = 800,
                                   mark = NULL, dark = FALSE, palette = "D", layout = "auto") {
  ids <- sort(unique(cells$group))
  keys <- paste0(signature, "/", ids)
  cells$panel <- factor(paste0(signature, "/", cells$group), levels = keys)
  info <- dplyr::summarise(cells, dates = dplyr::n_distinct(.data$date),
    years = paste(unique(format(range(.data$date), "%Y")), collapse = "\u2013"), .by = "group")
  info <- info[match(ids,info$group), ]
  muted <- if (dark) "#b7c7c5" else "#496164"
  panels <- stats::setNames(sprintf("<b>%s</b> <span style='font-size:8.5pt; color:%s'>%d %s \u00b7 %s</span>",
    htmltools::htmlEscape(basis$group_names[ids]), muted, info$dates, ifelse(info$dates == 1, "date", "dates"), info$years), keys)
  columns <- min(length(ids), visualization_map_columns(plot_width, layout))
  panel_width <- plot_width / columns
  clock_ticks <- if (panel_width < 310) c(0,43200,86400) else c(0,21600,43200,64800)
  # Aligned columns retain the recording grid. Colour observed means,
  # including partial cells, and distinguish them from empty cells.
  aligned <- "eligible" %in% names(cells)
  cells$shown <- if (aligned) cells$level else
    ifelse(is.na(cells$expected) | cells$observed == cells$expected, cells$level, NA_real_)
  date_ticks <- dplyr::distinct(cells, .data$panel, .data$date, .data$day_row)
  date_ticks <- dplyr::filter(date_ticks, (-.data$day_row - 1L) %% max(1L, ceiling(dplyr::n()/7L)) == 0L, .by = "panel")
  date_ticks$label <- format(date_ticks$date, if (any(grepl("\u2013",info$years))) "%d %b %y" else "%d %b")
  label_width <- if (any(grepl("\u2013",info$years))) 61 else 43
  gutter <- 86400 * label_width / max(80, panel_width - label_width - 20)
  p <- ggplot2::ggplot(cells, ggplot2::aes(x = .data$bin + width / 2, y = .data$day_row)) +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel), scales = "free_y", ncol = columns,
      axes = "all_x", labeller = ggplot2::as_labeller(panels)) +
    ggplot2::scale_x_continuous(NULL, breaks = clock_ticks, labels = visualization_clock, expand = c(0, 0)) +
    ggplot2::scale_y_continuous(NULL, breaks = NULL, expand = ggplot2::expansion(add = .02)) +
    ggplot2::labs(fill = paste0("Mean (",unit,")")) + visualization_theme(dark) + ggplot2::theme(panel.grid.major = ggplot2::element_blank(),
      strip.text = ggtext::element_markdown(hjust = 0, size = 11, colour = if (dark) "#eef7f5" else "#102a33",
        margin = ggplot2::margin(1,0,3,0)), axis.text.x = ggplot2::element_text(size = 8.5),
      panel.spacing = ggplot2::unit(8, "pt"), plot.margin = ggplot2::margin(1, if (panel_width < 310) 19 else 8, 2, 0), legend.position = "none")
  if (!is.null(bands)) {
    cells$band <- cut(cells$shown, bands$breaks, labels = names(bands$colours), right = FALSE)
    p <- p + ggplot2::geom_tile(data = cells, ggplot2::aes(fill = .data$band), width = width, height = 1) +
      ggplot2::scale_fill_manual(values = bands$colours, na.value = "#dddfe0")
  } else {
    p <- p + ggplot2::geom_tile(ggplot2::aes(fill = .data$shown), width = width, height = 1) +
      ggplot2::scale_fill_viridis_c(option = palette, transform = visualization_transform(scale),
        limits = domain, na.value = "#dddfe0")
  }
  if (aligned) {
    partial <- cells[!is.na(cells$expected) & cells$observed > 0L &
      cells$observed < cells$eligible, , drop = FALSE]
    if (nrow(partial)) p <- p + ggplot2::geom_point(data = partial,
      shape = 21, size = 1.65, stroke = .45, fill = "white", colour = "#193b43")
  }
  uncertain <- cells[is.na(cells$expected) & cells$observed > 0L, , drop = FALSE]
  if (nrow(uncertain)) p <- p + ggplot2::geom_point(data = uncertain, shape = 3, size = 1, colour = "#483156")
  if (!is.null(mark) && nrow(mark)) {
    mark$panel <- factor(paste0(signature,"/",mark$group), levels = keys)
    outline <- ggplot2::aes(xmin = .data$bin, xmax = .data$bin + width, ymin = .data$day_row - .47, ymax = .data$day_row + .47)
    p <- p + ggplot2::geom_rect(data = mark, mapping = outline, inherit.aes = FALSE, fill = NA, colour = "white", linewidth = 1.15) +
      ggplot2::geom_rect(data = mark, mapping = outline, inherit.aes = FALSE, fill = NA, colour = "#193b43", linewidth = .45)
  }
  p + ggplot2::geom_text(data = date_ticks, ggplot2::aes(x = -.06*gutter, y = .data$day_row, label = .data$label),
    inherit.aes = FALSE, hjust = 1, size = 2.85, colour = if (dark) "#eef7f5" else "#173638") +
    ggplot2::coord_cartesian(xlim = c(-gutter,86400))
}

# A short flat segment can disappear between pixels, especially when the same
# source reading matches two slots. Draw the actual observations as points
# below two pixels on a 1024-pixel panel. Keep that choice stable on resize.
visualization_trace_line <- function(time, value, span) {
  length(time) > 1L &&
    (min(value) != max(value) || max(time) - min(time) >= span / 512)
}

visualization_profile_runs <- function(day) {
  day <- day[order(day$instant), , drop = FALSE]
  n <- nrow(day)
  day$run <- seq_len(n)
  day$linked <- rep(FALSE, n)
  if (n < 2L) return(day[is.finite(day$value), , drop = FALSE])
  time <- as.numeric(day$instant)
  duplicate <- duplicated(time) | duplicated(time, fromLast = TRUE)
  usable <- is.finite(day$value)
  if ("between" %in% names(day)) usable <- usable | day$between
  valid <- is.finite(time) & usable & !duplicate
  step <- day$epoch[-1L]
  tolerance <- pmax(1e-06, step * 1e-07)
  linked <- valid[-1L] &
    valid[-n] &
    is.finite(step) &
    step > 0 &
    day$epoch[-n] == step &
    abs(
      diff(time) -
        step
    ) <=
      tolerance &
    abs(diff(day$second) - step) <= tolerance
  for (key in intersect(c("file", "date"), names(day)))
    linked <- linked & day[[key]][-n] == day[[key]][-1L]
  day$run <- cumsum(c(TRUE, !(linked %in% TRUE)))
  dplyr::mutate(day[is.finite(day$value), , drop = FALSE],
    linked = visualization_trace_line(.data$second, .data$value, 86400), .by = "run")
}

visualization_profile_means <- function(x, width) {
  good <- x[is.finite(x$value), , drop = FALSE]
  good$bin <- floor(good$second / width)
  dplyr::summarise(good, second = mean(.data$second), value = mean(.data$value), .by = "bin")
}

visualization_profile_plot <- function(day, ref, start, width, style, scale, label, signature, direct = NULL, dark = FALSE, overlays = NULL,
                                       compact = FALSE, aligned = FALSE) {
  base <- data.frame(panel = signature, second = c(0,86400), value = 0)
  p <- ggplot2::ggplot(base, ggplot2::aes(.data$second, .data$value)) + ggplot2::geom_blank() +
    visualization_overlay_layers(overlays, dark) +
    (if (!is.null(start))
      ggplot2::annotate("rect", xmin = start, xmax = start + width, ymin = -Inf, ymax = Inf, fill = "#ecd7ab", alpha = .5)) +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel)) + visualization_theme(dark) +
    ggplot2::theme(strip.text = ggplot2::element_blank()) +
    ggplot2::scale_x_continuous("Local clock time", breaks = c(0,21600,43200,64800,86400),
      # Clip at the panel edge. A last sampling slot can end after midnight.
      labels = visualization_clock, limits = c(0,86400), expand = c(0,0),
      oob = function(x, range) x) +
    ggplot2::scale_y_continuous(label, transform = visualization_transform(scale),
      breaks = if (scale == "linear") ggplot2::waiver() else visualization_light_breaks,
      labels = function(v) format(v, trim = TRUE, big.mark = ",", scientific = FALSE))
  teal <- if (dark) "#68c5c6" else "#096d72"
  accent <- if (dark) "#f3ac68" else "#8d4611"
  if (compact) {
    p <- p + ggplot2::geom_point(data = visualization_profile_means(day, width), colour = teal, size = 2)
    if (!is.null(direct)) p <- p + ggplot2::geom_point(data = visualization_profile_means(direct, width), colour = accent, shape = 4, size = 2)
  } else {
    good <- visualization_profile_runs(day)
    if (nrow(good)) {
    if (style %in% c("area", "line")) {
      linked <- good[good$linked, , drop = FALSE]
      points <- good[!good$linked, , drop = FALSE]
      if (nrow(linked) && style == "area")
        p <- p +
          ggplot2::geom_ribbon(
            data = linked,
            ggplot2::aes(
              ymin = pmin(.data$value, 0),
              ymax = pmax(.data$value, 0),
              group = .data$run
            ),
            fill = teal,
            alpha = 0.35
          )
      if (nrow(linked))
        p <- p +
          ggplot2::geom_line(
            data = linked,
            ggplot2::aes(group = .data$run),
            colour = teal,
            lineend = "round",
            linewidth = 0.45
          )
      if (nrow(points))
        p <- p + ggplot2::geom_point(data = points, colour = teal, size = 0.85)
    } else if (style == "box") {
      good$bin <- floor(good$second / width) * width
      boxes <- dplyr::summarise(
        good,
        s = list(grDevices::boxplot.stats(.data$value)),
        .by = "bin"
      )
      stats <- t(vapply(boxes$s, function(s) as.numeric(s$stats), numeric(5)))
      boxes$second <- boxes$bin + width / 2
      boxes[c("ymin", "lower", "middle", "upper", "ymax")] <- as.data.frame(stats)
      p <- p +
        ggplot2::geom_boxplot(
          data = boxes,
          inherit.aes = FALSE,
          stat = "identity",
          ggplot2::aes(
            x = .data$second,
            ymin = .data$ymin,
            lower = .data$lower,
            middle = .data$middle,
            upper = .data$upper,
            ymax = .data$ymax,
            group = .data$bin
          ),
          width = width * 0.7,
          colour = teal,
          fill = if (dark) "#234147" else "#e2efea"
        )
      out <- dplyr::bind_rows(lapply(seq_len(nrow(boxes)), function(i) {
        v <- boxes$s[[i]]$out
        data.frame(second = rep(boxes$second[i], length(v)), value = v)
      }))
      if (nrow(out))
        p <- p + ggplot2::geom_point(data = out, colour = teal, size = 0.65)
    } else if (
      style == "tile" &&
        length(unique(good$value)) > 1L &&
        length(unique(good$second)) > 1L
    ) {
      p <- p +
        ggplot2::geom_bin_2d(data = good, bins = c(86400 / width, 24)) +
        ggplot2::scale_fill_gradient(
          if (aligned) "Filled slots per tile" else "Readings per tile",
          low = "#a4dbcf",
          high = "#00565e"
        )
    } else
      p <- p +
        ggplot2::geom_point(data = good, size = 0.75, alpha = 0.75, colour = teal)
    }
  }
  if (!compact && !is.null(direct)) {
    peer <- visualization_profile_runs(direct)
    linked <- peer$linked
    if (any(linked)) p <- p + ggplot2::geom_line(data = peer[linked, , drop = FALSE],
      ggplot2::aes(group = .data$run), colour = accent, linetype = "dashed", linewidth = .55)
    if (any(!linked)) p <- p + ggplot2::geom_point(data = peer[!linked, , drop = FALSE], colour = accent, size = 1)
  } else if (is.null(direct) && nrow(ref)) p <- p + ggplot2::geom_segment(data = ref, inherit.aes = FALSE,
    ggplot2::aes(x = .data$bin, xend = .data$bin + width, y = .data$level, yend = .data$level),
    colour = accent, linetype = "dashed", linewidth = .7)
  p
}

visualization_coverage_plot <- function(coverage, marked, signature, plot_width = 800, dark = FALSE) {
  days <- coverage$days
  days$panel <- signature
  days$y <- seq(nrow(days), 1)
  spans <- coverage$spans
  spans$y <- days$y[match(spans$date, days$date)]
  labelled <- seq_len(nrow(days)) %% max(1L, ceiling(nrow(days)/24)) == 0L | days$date %in% c(marked,range(days$date))
  labels <- days[labelled, , drop = FALSE]
  labels$selected <- labels$date == marked
  selected_colour <- if (dark) "#c6a9f3" else "#6941a5"
  extent <- max(days$hours)
  gutter <- max(2.8, extent * 68 / max(80,plot_width - 92))
  p <- ggplot2::ggplot(days) + ggplot2::facet_wrap(ggplot2::vars(.data$panel)) +
    ggplot2::geom_rect(ggplot2::aes(xmin = 0, xmax = .data$hours, ymin = .data$y - .36, ymax = .data$y + .36),
      fill = visualization_colour()[["Outside file"]])
  if (!coverage$regular) p <- p + ggplot2::geom_rect(ggplot2::aes(xmin = .data$inside_start,
    xmax = .data$inside_end, ymin = .data$y - .36, ymax = .data$y + .36), fill = visualization_colour()[["Timing uncertain"]])
  if (!is.null(coverage$strips)) {
    bars <- coverage$strips
    bars$y <- days$y[bars$day]
    p <- p + ggplot2::geom_rect(data = bars, ggplot2::aes(
      xmin = .data$left, xmax = .data$right, fill = .data$state,
      ymin = .data$y - .36 + .72 * .data$low, ymax = .data$y - .36 + .72 * .data$high))
  } else if (coverage$regular) p <- p + ggplot2::geom_rect(data = spans, ggplot2::aes(xmin = .data$left, xmax = .data$right,
    ymin = .data$y - .36, ymax = .data$y + .36, fill = .data$state))
  else p <- p + ggplot2::geom_point(data = spans, ggplot2::aes(.data$left, .data$y, colour = .data$state), size = 1)
  p + ggplot2::geom_text(data = labels, ggplot2::aes(x = -.04 * gutter, y = .data$y,
      label = format(.data$date,"%d %b %y"), fontface = ifelse(.data$selected,"bold","plain")),
      colour = ifelse(labels$selected,selected_colour,if (dark) "#eef7f5" else "#173638"), hjust = 1, size = 3.2) +
    ggplot2::geom_point(data = days[days$date == marked, , drop = FALSE],
      ggplot2::aes(x = -.91*gutter, y = .data$y), shape = 18, colour = selected_colour, size = 2.8) +
    ggplot2::scale_fill_manual(values = visualization_colour(), guide = "none") +
    ggplot2::scale_colour_manual(values = visualization_colour(), guide = "none") +
    ggplot2::scale_y_continuous(NULL, breaks = NULL) +
    ggplot2::scale_x_continuous("Hours since local midnight",
      breaks = if (plot_width < 350) unique(c(0,12,extent)) else unique(c(0,6,12,18,extent)), expand = c(0,0)) +
    ggplot2::coord_cartesian(xlim = c(-gutter,extent)) + visualization_theme(dark) +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank(), strip.text = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(5,14,5,5))
}
