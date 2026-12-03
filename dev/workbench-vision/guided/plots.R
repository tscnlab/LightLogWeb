plot_ink <- "#173638"
teal <- "#096d72"
accent <- "#8d4611"
plot_font <- "sans"

plot_theme <- function() {
  theme_minimal(base_size = 11, base_family = plot_font) +
    theme(text = element_text(colour = plot_ink),
          axis.text = element_text(size = 11, colour = plot_ink),
          axis.title = element_text(size = 12, colour = plot_ink),
          plot.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(), plot.margin = margin(7, 21, 6, 4))
}

# Fix the domain across participants and displayed dates for each measure/bin size.
map_domain <- function(bins) {
  top <- max(bins$level, na.rm = TRUE)
  max(1, max(pretty(c(0, top), n = 5)))
}

map_scale <- function(scale) {
  if (scale == "linear") scales::transform_identity() else LightLogR::symlog_trans()
}

map_colours <- viridisLite::viridis(256)
band_edges <- c(-Inf, 1, 10, 100, 1000, 10000, Inf)
band_colours <- setNames(viridisLite::viridis(6),
  c("<1", "1 to <10", "10 to <100", "100 to <1,000", "1,000 to <10,000", "≥10,000"))

make_map <- function(bins, width, scale, upper, signature, mark = NULL, banded = FALSE) {
  tiles <- bins |>
    transmute(Datetime, panel = signature,
              value = if_else(observed == width, level, NA_real_)) |>
    group_by(panel)
  dates <- sort(unique(bins$date))
  # The single hidden facet gives a click its source settings. Ignore a click
  # from a previous map while a measure, interval or participant change settles.
  p <- LightLogR::gg_heatmap(tiles, value, unit = paste(width, "mins"), fill.remove = TRUE,
    date.title = "", date.labels = "%d %b", time.title = "",
    time.breaks = hms::hms(hours = c(0, 6, 12, 18)), time.labels = "%H:%M")
  # Supply exact date centres explicitly. Some LightLogR/ggplot2 combinations
  # calculate automatic labels on row boundaries.
  date_axis <- p$scales$get_scales("y")
  date_axis$breaks <- dates
  if (!is.null(mark) && mark$date %in% dates && mark$Id == bins$Id[1]) {
    p <- p + annotate("rect", xmin = mark$start * 60, xmax = (mark$start + width) * 60,
      ymin = mark$date - .47, ymax = mark$date + .47, fill = NA, colour = "white", linewidth = 1.15) +
      annotate("rect", xmin = mark$start * 60, xmax = (mark$start + width) * 60,
        ymin = mark$date - .47, ymax = mark$date + .47, fill = NA, colour = "#193b43", linewidth = .45)
  }
  if (banded) {
    p$data$value <- cut(p$data$value, band_edges, labels = names(band_colours), right = FALSE)
    fill <- scale_fill_manual(values = band_colours, na.value = "#dddfe0", guide = "none")
  } else {
    fill <- scale_fill_gradientn(colours = map_colours, transform = map_scale(scale),
                                 limits = c(0, upper), na.value = "#dddfe0", guide = "none")
  }
  p + fill +
    plot_theme() + theme(panel.grid = element_blank(), strip.text = element_blank(), legend.position = "none",
                         axis.title = element_blank(), axis.text = element_text(size = 10.5),
                         plot.margin = margin(0, 5, 0, 0))
}

profile_styles <- c("Area to zero" = "ribbon", "Points" = "point", "Line" = "line",
                    "Boxplots" = "box", "Count tiles" = "tile")
profile_description <- c(
  point = "Each dot is one recorded minute.",
  line = "The line joins consecutive measured minutes. Gaps break the line.",
  ribbon = "The filled area follows the selected day’s measured minutes and breaks at gaps. A dashed line shows the comparison.",
  box = "Each box spans the middle 50% of readings in one clock interval. The line inside is the median.",
  tile = "Colour counts measured minutes in each tile of clock time and light level.")

make_profile <- function(raw, focus, variable, width, scale, style, reference, other = NULL, narrow = FALSE) {
  minutes <- profile_minutes(raw, focus, variable)
  clock_hours <- if (narrow) c(0, 12, 24) else c(0, 6, 12, 18, 24)
  trace <- LightLogR::gg_day(minutes, y.axis = reading, geom = "blank",
    facetting = FALSE, jco_color = FALSE, x.axis.breaks = hms::hms(hours = clock_hours),
    x.axis.label = "Local clock time", y.axis.label = paste0(measure_names[[variable]], " (lx)"),
    y.axis.breaks = if (scale == "linear") waiver() else c(-10^(5:0), 0, 10^(0:5)),
    y.scale = map_scale(scale))
  time_axis <- trace$scales$get_scales("x")
  time_axis$labels <- function(seconds) clock_label(as.numeric(seconds) / 60)
  light_axis <- trace$scales$get_scales("y")
  light_axis$labels <- scales::label_number(big.mark = ",")
  trace <- trace + annotate("rect", xmin = focus$start * 60, xmax = (focus$start + width) * 60,
                            ymin = -Inf, ymax = Inf, fill = "#ecd7ab", alpha = .58)
  if (style == "box") {
    # Compute hinges, whiskers and outliers in measured lx before transforming the display.
    boxes <- minutes |>
      mutate(start = minute %/% width * width) |>
      summarise(quartiles = list(unname(quantile(reading, c(.25, .5, .75)))),
                values = list(reading), .by = start) |>
      tidyr::unnest_wider(quartiles, names_sep = "_") |>
      rename(lower = quartiles_1, middle = quartiles_2, upper = quartiles_3) |>
      mutate(iqr = upper - lower, centre = (start + width / 2) * 60) |>
      rowwise() |>
      mutate(ymin = min(values[values >= lower - 1.5 * iqr]),
             ymax = max(values[values <= upper + 1.5 * iqr])) |>
      ungroup()
    outliers <- boxes |> select(centre, values, ymin, ymax) |> tidyr::unnest_longer(values) |>
      filter(values < ymin | values > ymax)
    trace <- trace +
      geom_boxplot(data = boxes, inherit.aes = FALSE, stat = "identity", orientation = "x",
        aes(x = centre, group = centre, ymin = ymin, lower = lower, middle = middle, upper = upper, ymax = ymax),
        width = width * 60 * .72, fill = "#b8dcd7", colour = teal, linewidth = .45) +
      geom_point(data = outliers, aes(x = centre, y = values), inherit.aes = FALSE,
                 colour = teal, size = .65, alpha = .7)
  } else if (style == "tile") {
    # Clock resolution follows Time per cell. The vertical bins follow the displayed light scale.
    levels <- c(0, minutes$reading, reference$typical, other$reading)
    light_span <- diff(range(map_scale(scale)$transform(levels), finite = TRUE))
    cell_size <- c(width * 60, max(light_span, .Machine$double.eps^.25) / 24)
    trace <- trace + geom_bin_2d(binwidth = cell_size, boundary = c(0, 0), closed = "left") +
      scale_fill_gradient(name = "Minutes per cell", low = "#a9d8d0", high = "#004b54",
      guide = guide_colourbar(position = "bottom", theme = theme(legend.key.height = grid::unit(2.5, "mm"))))
  } else if (style %in% c("line", "ribbon")) {
    if (style == "ribbon") {
      trace <- trace + geom_ribbon(aes(ymin = pmin(0, reading), ymax = pmax(0, reading), group = run),
                                  fill = "#68aba4", alpha = .55)
    }
    trace <- trace + geom_line(aes(group = run), colour = teal, linewidth = .40) +
      geom_point(data = filter(minutes, n() == 1L, .by = run) |> mutate(Time = minute * 60),
                 colour = teal, size = .9)
  } else {
    trace <- trace + geom_point(colour = teal, size = .7, alpha = .67)
  }
  if (!is.null(other)) {
    trace <- trace + geom_line(data = other, aes(x = Time, y = reading, group = run), inherit.aes = FALSE,
      colour = accent, linewidth = .5, linetype = "dashed") +
      geom_point(data = filter(other, n() == 1L, .by = run), aes(x = Time, y = reading),
                 inherit.aes = FALSE, colour = accent, size = .9)
  } else if (nrow(reference)) {
    trace <- trace + geom_segment(data = reference, inherit.aes = FALSE,
      aes(x = start * 60, xend = (start + width) * 60, y = typical, yend = typical),
      colour = accent, linewidth = 1.05, linetype = "dashed")
  }
  trace + plot_theme()
}

clickable_plot <- function(plot, key) {
  # Shiny returns the hidden facet with a click, even if a newer plot is rendering.
  plot + facet_wrap(vars(source = !!key)) + theme(strip.text = element_blank())
}

make_coverage <- function(grid, focus, plot_width = 650) {
  dates <- sort(unique(grid$date))
  # Compress consecutive equal minute states within each actual date.
  runs <- grid |>
    mutate(row = match(date, rev(dates)), run = consecutive_id(date, state)) |>
    summarise(left = min(minute) / 60, right = (max(minute) + 1) / 60,
              .by = c(row, run, state))
  selected <- match(focus$date, rev(dates))
  labels <- tibble(row = seq_along(dates), label = format(rev(dates), "%d %b"),
    face = if_else(row == selected, "bold", "plain"),
    ink = if_else(row == selected, "#7041a0", plot_ink))
  # Include labels in the clickable panel. Reserve about the same physical width at every viewport.
  label_space <- 24 * 70 / max(100, plot_width - 100)
  clock_hours <- if (plot_width < 310) c(0, 12, 24) else c(0, 6, 12, 18, 24)
  ggplot(runs) +
    geom_rect(aes(xmin = left, xmax = right, ymin = row - .38, ymax = row + .38,
                  fill = state), colour = NA) +
    geom_text(data = labels, aes(y = row, label = label, fontface = face, colour = ink),
              x = -.25 * label_space, hjust = 1, size = 3.8) +
    annotate("point", x = -.105 * label_space, y = selected, shape = 18, size = 2.8, colour = "#7041a0") +
    scale_colour_identity() +
    scale_fill_manual(values = coverage_colours, guide = "none") +
    scale_y_continuous(NULL, breaks = NULL, expand = expansion(add = .5)) +
    scale_x_continuous("Local clock time", limits = c(-label_space, 24), breaks = clock_hours,
                       labels = clock_label(clock_hours * 60),
                       expand = c(0, 0)) +
    plot_theme() + theme(panel.grid = element_blank())
}
