# Only adjacent intervals form a line or ribbon. An isolated interval
# retains its point and ranges, including when its value is zero.
typical_plot <- function(x, choice, width, start, label, scale, dark, pixels,
                         limits = NULL) {
  z <- x$curve
  z$centre <- z$bin + width / 2
  z$panel <- "light"
  # Always show the full range of included dates or participant-days.
  # Emphasise the high end so losing a day stays visible near full coverage.
  total <- nrow(unique(x$daily[c("person", "date")]))
  missing <- if (dark) "#39494e" else "#e1e6e9"
  blues <- if (dark) c("#c3e6ff", "#95c8f2", "#759ede", "#4166ad") else
    c("#c6e7ff", "#8ccaf3", "#5a9bd7", "#17386e")
  # Merge adjacent equal cells to avoid seams at high temporal resolution.
  runs <- rle(z$days)
  ends <- cumsum(runs$lengths) * width
  counts <- data.frame(panel = "support", days = runs$values,
    from = ends - runs$lengths * width, to = ends)
  title <- if (choice$by != "participant") "Participant-days" else "Days"
  key <- if (total) ggplot2::guide_colourbar(direction = "horizontal",
    theme = ggplot2::theme(
      legend.title.position = if (pixels < 360) "top" else "left",
      legend.key.width = grid::unit(if (pixels < 360) 100 else 135, "pt"),
      legend.key.height = grid::unit(7, "pt"),
      legend.ticks = ggplot2::element_blank())) else "none"

  # Share the clock and the Shiny selection. The strip has no measurement
  # scale. A finite, tick-free panel keeps its click coordinates valid.
  label <- paste(strwrap(label, width = 24), collapse = "\n")
  panels <- ggplot2::facet_grid(panel ~ ., scales = "free_y", switch = "y",
    labeller = ggplot2::as_labeller(c(light = label, support = "")))
  axes <- ggplot2::ggproto(NULL, panels,
    init_scales = function(layout, x_scale = NULL, y_scale = NULL, params) {
      scales <- ggplot2::FacetGrid$init_scales(layout, x_scale, y_scale, params)
      if (!is.null(y_scale)) scales$y[[2]] <- ggplot2::scale_y_continuous(
        limits = c(0, 1), breaks = NULL, expand = c(0, 0))
      scales
    })
  gap <- !is.finite(z$estimate)
  z$run <- cumsum(gap)
  shown <- z[!gap, , drop = FALSE]
  joined <- duplicated(shown$run) | duplicated(shown$run, fromLast = TRUE)
  line <- shown[joined, , drop = FALSE]
  single <- shown[!joined, , drop = FALSE]
  ink <- if (dark) "#89e3df" else "#005867"
  shade <- if (dark) "#60c9c8" else "#138a92"
  accent <- if (dark) "#ffc98f" else "#aa4c13"
  empty <- z[gap, c("panel", "bin"), drop = FALSE]
  p <- ggplot2::ggplot() + visualization_theme(dark) +
    ggplot2::scale_x_continuous(NULL, limits = c(0, 86400),
      breaks = seq(0, 86400, by = if (pixels < 320) 43200 else if (pixels < 500) 21600 else 10800),
      labels = visualization_clock, expand = c(0, 0)) +
    ggplot2::scale_y_continuous(NULL, transform = visualization_transform(scale),
      breaks = if (scale == "linear") ggplot2::waiver() else visualization_light_breaks,
      labels = function(v) format(v, trim = TRUE, big.mark = ",", scientific = FALSE),
      expand = ggplot2::expansion(mult = c(.055, .07))) +
    ggplot2::scale_fill_gradientn(title, colours = c(missing, blues),
      values = c(0, .002, .6, .92, 1), limits = c(0, max(1, total)),
      breaks = unique(c(0, total)), guide = key) +
    axes + ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_line(linewidth = .24),
      panel.heights = grid::unit(c(1, 8), c("null", "pt")),
      panel.spacing.y = grid::unit(9, "pt"),
      legend.box.spacing = grid::unit(4, "pt"),
      legend.title = ggplot2::element_text(size = 10.5),
      legend.text = ggplot2::element_text(size = 10),
      legend.margin = ggplot2::margin(2, 0, 0, 0),
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 90, size = 10.5,
        colour = if (dark) "#eef7f5" else "#173638", margin = ggplot2::margin(r = 5)),
      plot.margin = ggplot2::margin(7, 18, 3, 3))
  if (nrow(empty)) p <- p + ggplot2::geom_rect(data = empty,
    ggplot2::aes(xmin = .data$bin, xmax = .data$bin + width),
    ymin = -Inf, ymax = Inf, fill = missing, alpha = .78)
  if (!nrow(shown) && !length(limits)) limits <- c(0, 1)
  if (length(limits)) p <- p + ggplot2::geom_blank(
    data = data.frame(panel = "light", bound = limits),
    ggplot2::aes(y = .data$bound))
  p <- p +
    ggplot2::geom_rect(data = counts, ggplot2::aes(xmin = .data$from,
      xmax = .data$to, fill = .data$days), ymin = -Inf, ymax = Inf)
  if (!is.null(start)) {
    active <- data.frame(panel = "support", centre = start + width / 2,
      value = z$days[z$bin == start], height = .5)
    align <- if (active$centre < 10800) 0 else if (active$centre > 75600) 1 else .5
    p <- p +
      ggplot2::geom_vline(xintercept = start + width / 2, linetype = "dashed",
        colour = accent, linewidth = .6) +
      ggplot2::geom_label(data = active, ggplot2::aes(.data$centre, .data$height, label = .data$value),
        hjust = align, fill = accent, colour = if (dark) "#10282f" else "white",
        label.padding = grid::unit(.12, "lines"), linewidth = 0, size = 3.2, fontface = "bold")
  }
  if (!nrow(shown)) return(p)
  band <- function(p, low, high, opacity, thickness) {
    # Break each ribbon wherever the point has fewer than three contributions.
    absent <- !is.finite(z[[low]]) | !is.finite(z[[high]])
    ribbon <- z[!absent, , drop = FALSE]
    ribbon$run <- cumsum(absent)[!absent]
    continuous <- duplicated(ribbon$run) | duplicated(ribbon$run, fromLast = TRUE)
    line <- ribbon[continuous, , drop = FALSE]
    single <- ribbon[!continuous, , drop = FALSE]
    if (nrow(line)) p <- p + ggplot2::geom_ribbon(data = line,
      ggplot2::aes(x = .data$centre, group = .data$run, ymin = .data[[low]], ymax = .data[[high]]),
      fill = shade, alpha = opacity, stat = "identity")
    if (nrow(single)) p <- p + ggplot2::geom_linerange(data = single,
      ggplot2::aes(x = .data$centre, ymin = .data[[low]], ymax = .data[[high]]),
      linewidth = thickness, colour = shade, alpha = min(1, opacity + .25))
    p
  }
  inks <- typical_inks(choice)[c(choice$half, choice$wide)]
  if ("outer" %in% inks) p <- band(p, "outer_low", "outer_high", .16, 2.4)
  if ("inner" %in% inks) p <- band(p, "inner_low", "inner_high", .44, 1.5)
  if (nrow(line)) p <- p + ggplot2::geom_line(data = line,
    ggplot2::aes(.data$centre, .data$estimate, group = .data$run),
    colour = ink, linewidth = .85, lineend = "round")
  p <- p + ggplot2::geom_point(data = shown, ggplot2::aes(.data$centre, .data$estimate),
    colour = ink, size = if (width < 900) .55 else 1.15)
  if (is.null(start)) return(p)
  p + ggplot2::geom_point(data = shown[shown$bin == start, , drop = FALSE],
      ggplot2::aes(.data$centre, .data$estimate), shape = 21, size = 3.2,
      stroke = 1.25, colour = accent, fill = if (dark) "#10282f" else "white")
}
