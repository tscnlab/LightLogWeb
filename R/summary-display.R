summary_number <- function(value) {
  format(round(value, if (abs(value) >= 1000) 0 else 1), trim = TRUE, big.mark = ",", scientific = FALSE)
}

summary_scope_label <- function(view) {
  ids <- view$people$Id
  n <- length(ids)
  total <- view$dataset_count %||% n
  selected <- view$selected_count %||% total
  scope <- if (n == total) paste("All", n, if (n == 1L) "participant" else "participants")
    else if (n < selected && selected < total) paste(n, "of", selected, "selected participants")
    else paste(n, "of", total, "participants")
  path <- view$path$label
  who <- if (n > 0L && n <= 3L && n < total && !all(ids %in% path))
    paste(ids, collapse = ", ")
  paste(c(if (length(path)) paste(path, collapse = " / "), scope, who), collapse = " \u00b7 ")
}

summary_count_label <- function(x) {
  paste0(x$included, " of ", x$days, " participant-days included",
    if (x$excluded) paste0(" \u00b7 ", x$excluded, " excluded"),
    if (x$unavailable) paste0(" \u00b7 ", x$unavailable, " unavailable"))
}

summary_category_label <- function(value) {
  label <- as.character(value)
  label[is.na(label)] <- "Missing category"
  label
}

summary_metric_cell <- function(x, view) {
  if (x$days == 0L) return(shiny::span(class = "text-body-secondary", "No observations"))
  if (isTRUE(x[["unmapped"]] == x$days)) return(shiny::span("No channel in source"))
  if (!is.finite(x$value)) return(shiny::span(class = "text-body-secondary",
    if (x$unavailable > 0) "Unavailable" else "Excluded"))
  shiny::tags$strong(class = "sum-value", paste(summary_number(x$value), view$unit))
}

summary_coverage_cell <- function(x, grouped = FALSE) {
  if (!x$days) return(shiny::span("No recordings"))
  absent <- x[["unmapped"]] %||% 0L
  if (absent == x$days) return(shiny::span(paste(absent, "days without channel")))
  shiny::tagList(shiny::span(paste0(x$included, "/", x$days - absent, " days")),
    if (absent) shiny::tags$small(paste(absent, "without channel")),
    if (is.finite(x$recorded_h) && is.finite(x$expected_h)) shiny::tags$small(
      paste0(summary_number(x$recorded_h), "/", summary_number(x$expected_h), " h recorded")) else shiny::tags$small("Recorded hours unknown"),
    if (x$excluded) shiny::tags$small(class = "sum-warning", paste(x$excluded, "excluded")),
    if (x$unavailable) shiny::tags$small(class = "sum-warning", paste(x$unavailable, "unavailable")),
    if (x$partial) shiny::tags$small(class = "sum-warning", paste(x$partial, "partial included")),
    if (isTRUE(x$recorded_h != x$used_h)) shiny::tags$small(paste(summary_number(x$used_h),
      if (grouped) "h used in this group" else "h used")))
}

summary_table_tag <- function(headings, rows, caption, hierarchy = FALSE) {
  shiny::tags$table(class = if (hierarchy) "sum-table sum-hierarchy" else "sum-table sum-days",
    shiny::tags$caption(class = "visually-hidden", caption),
    if (hierarchy) shiny::tags$colgroup(shiny::tags$col(class = "sum-who"),
      shiny::tags$col(class = "sum-mean"), shiny::tags$col(class = "sum-coverage")),
    shiny::tags$thead(shiny::tags$tr(lapply(headings, function(h) shiny::tags$th(scope = "col", h)))),
    shiny::tags$tbody(rows))
}

summary_tree_ui <- function(ns, members, grouped) {
  row <- function(key, label, subtitle = NULL, nested = NULL, participant = NULL) {
    toggle <- if (is.null(nested)) label else shiny::tags$button(type = "button", class = "sum-fold",
      `data-bs-toggle` = "collapse", `data-bs-target` = paste0("#", ns(paste0("branch_", key))),
      `aria-controls` = ns(paste0("branch_", key)), `aria-expanded` = "false",
      `data-participant` = participant,
      shiny::span(class = "sum-chevron", `aria-hidden` = "true"), label)
    shiny::tagList(shiny::tags$tr(class = if (key == "overall") "sum-overall",
      shiny::tags$th(scope = "row", toggle, if (length(subtitle)) shiny::tags$small(subtitle)),
      shiny::tags$td(shiny::uiOutput(ns(paste0("value_", key)), inline = TRUE)),
      shiny::tags$td(shiny::uiOutput(ns(paste0("coverage_", key)), inline = TRUE))),
      if (!is.null(nested)) shiny::tags$tr(class = "sum-nested",
        shiny::tags$td(colspan = 3, shiny::div(id = ns(paste0("branch_", key)),
          class = "collapse", nested))))
  }
  person_rows <- function(data) lapply(seq_len(nrow(data)), function(i) {
    key <- data$person_key[i]
    row(key, data$Id[i], participant = data$Id[i],
      nested = shiny::div(`data-dates-for` = data$Id[i], shiny::uiOutput(ns(paste0("dates_", key)))))
  })
  participant_table <- function(data) {
    if (nrow(data) <= 12L)
      return(summary_table_tag(c("Participant", "Mean per day", "Coverage"), person_rows(data), "Participant means", TRUE))
    shiny::tagList(lapply(split(data, ceiling(seq_len(nrow(data)) / 10)), function(batch)
      shiny::tags$details(shiny::tags$summary(paste(batch$Id[1], "to", utils::tail(batch$Id, 1))),
        summary_table_tag(c("Participant", "Mean per day", "Coverage"), person_rows(batch), "Participant means", TRUE))))
  }
  branches <- if (grouped) lapply(unique(members$group_key), function(key) {
    data <- members[members$group_key == key, , drop = FALSE]
    row(key, summary_category_label(data$category[1]), sprintf("%d participant%s", nrow(data), if (nrow(data) == 1L) "" else "s"),
      participant_table(data))
  }) else if (nrow(members) > 12L) shiny::tags$tr(shiny::tags$td(colspan = 3, participant_table(members))) else person_rows(members)
  summary_table_tag(c(if (grouped) "Group or participant" else "Participant", "Mean per day", "Coverage"),
    shiny::tagList(row("overall", "Overall"), branches), "Means and recording coverage", TRUE)
}

summary_days_ui <- function(ns, days, view, action_ids) {
  crossing <- view$focus == "duration_above_250"
  headings <- c("Date", "Daily value", if (crossing) "First reached", "Recorded")
  field <- function(name, ...) shiny::tags$td(`data-label` = name, ...)
  rows <- lapply(seq_len(nrow(days)), function(i) {
    x <- days[i, ]
    date <- format(x$date, "%d %b %Y")
    value <- if (x$status == "Included") paste(summary_number(x$value), view$unit) else x$status
    time <- if (is.finite(x$first_s)) visualization_clock(x$first_s) else if (x$status == "Included" && isTRUE(x$value == 0)) "Not reached" else "Unavailable"
    recorded <- if (is.finite(x$recorded_h)) paste0(summary_number(x$recorded_h), " of ", summary_number(x$expected_h), " h") else "Unknown"
    if (identical(x$note, channel_absence)) return(shiny::tags$tr(
      shiny::tags$th(scope = "row", date), field("Daily value", "No channel"),
      if (crossing) field("First reached", "N/A"), field("Recorded", "Outside source mapping")))
    shiny::tags$tr(shiny::tags$th(scope = "row", shiny::actionLink(ns(action_ids[i]),
      shiny::span(`data-selected-group` = x$Id, date),
      title = paste("Open day profile for", x$Id, "on", date), `aria-label` = paste("Open", x$Id, date, "in Visualize for", view$label, "(lx)"))),
      field("Daily value", value), if (crossing) field("First reached", time),
      field("Recorded", recorded, shiny::tags$small(if (nzchar(x$note)) x$note else x$status),
        if ("group_h" %in% names(x) && isTRUE(x$group_h < x$recorded_h))
          shiny::tags$small(paste(summary_number(x$group_h), "h in this group"))))
  })
  diagnostics <- unique(days$diagnostic[nzchar(days$diagnostic)])
  shiny::tagList(shiny::p(class = "sum-day-caption", shiny::strong(days$Id[1]),
    paste("\u00b7", view$label, "(lx)", "\u00b7", view$metric, "\u00b7", view$zone)),
    summary_table_tag(headings, rows, paste("Daily values and recording coverage for", days$Id[1])),
    if (length(diagnostics)) shiny::tags$details(class = "sum-notes", shiny::tags$summary("LightLogR calculation notes"),
      lapply(diagnostics, function(note) shiny::tags$p(if (grepl("first_timing_above_250", note, fixed = TRUE))
        "The 250 lx threshold was not reached on at least one included day." else note))))
}

summary_page_picker <- function(ns, n, page, per_page = 12L) {
  if (n <= per_page) return(NULL)
  start <- seq.int(1L, n, by = per_page)
  end <- pmin(start + per_page - 1L, n)
  ranges <- stats::setNames(as.character(seq_along(start)),
    ifelse(start == end, as.character(start), paste0(start, "\u2013", end)))
  label <- paste("Groups", paste0("(", n, " total)"))
  shiny::div(class = "sum-pages",
    if (length(ranges) <= 4L)
      shiny::radioButtons(ns("page"), label, ranges, selected = as.character(page), inline = TRUE)
    else shiny::selectInput(ns("page"), label, ranges, selected = as.character(page), selectize = FALSE))
}

# The link focuses the persistent region immediately. The enclosing Shiny
# binding changes the rows without a delayed focus request after the next Tab.
summary_branch_link <- function(ns, id, label, class = NULL) {
  shiny::span(id = ns(id), class = "action-button",
    shiny::tags$a(class = class, href = paste0("#", ns("table_start")), label))
}

summary_browse_table <- function(ns, v, action, page = 1L, per_page = 12L) {
  navigate <- function(node, label) summary_branch_link(ns, action(node), label, "sum-fold")
  path <- v$path
  current <- if (nrow(path)) utils::tail(path$label, 1L) else "Overall"
  row <- function(x, label, subtitle = NULL, overall = FALSE) shiny::tags$tr(class = if (overall) "sum-overall",
    shiny::tags$th(scope = "row", label, if (!is.null(subtitle)) shiny::tags$small(subtitle)),
    shiny::tags$td(summary_metric_cell(x, v)), shiny::tags$td(summary_coverage_cell(x, grouped = TRUE)))
  children <- v$children
  visible <- summary_page_rows(nrow(children), page, per_page)
  shiny::tagList(
    if (nrow(path)) shiny::tags$nav(class = "sum-path", `aria-label` = "Summary group path",
      summary_branch_link(ns, action(0L), "All groups"),
      lapply(seq_len(nrow(path)), function(i) shiny::tagList(shiny::span(`aria-hidden` = "true", "/"),
        if (i == nrow(path)) shiny::strong(`aria-current` = "location", path$label[i]) else navigate(path$node[i],path$label[i])))),
    shiny::div(class = if (nrow(children) > per_page) "sum-rows",
      summary_table_tag(c(if (nrow(children)) v$category else "Group", "Mean per day", "Recording coverage"),
      shiny::tagList(row(v$overall, shiny::span(id = ns("browse_location"), current), overall = TRUE),
        lapply(visible, function(i) {
          x <- children[i,]
          row(x, navigate(x$node, shiny::tagList(shiny::span(class="sum-chevron", `aria-hidden`="true"), x$label)),
            if (v$category != "Participant") paste(x$people, if (x$people == 1) "participant" else "participants"))
        })), "Group means and recording coverage", TRUE)),
    if (!nrow(children) && nrow(v$days)) summary_days_ui(ns, v$days, v, v$days$action),
    if (!v$overall$days) shiny::p(class = "sum-notes", "This declared group contains no participant-days for this selection."))
}

summary_points <- function(view, key) {
  ids <- rev(view$people$Id)
  view$days |> dplyr::filter(.data$status == "Included") |>
    dplyr::mutate(y = match(Id, ids) + if (dplyr::n() == 1L) 0 else seq(-.26, .26, length.out = dplyr::n()),
      panel = key, .by = Id)
}

summary_bin_edges <- function(calculated, focus) {
  eligible <- calculated$status == "Included"
  values <- calculated[[focus]][eligible]
  # A signed dose can cancel across parts of one day. Include the extremes a
  # branch could contain, so selecting people or groups never drops a value.
  if (focus == "dose" && "parts" %in% names(calculated)) {
    bounds <- vapply(calculated$parts[eligible], function(part) {
      dose <- part$dose[is.finite(part$dose)]
      c(sum(pmin(dose, 0)), sum(pmax(dose, 0)))
    }, numeric(2))
    values <- c(values, bounds)
  }
  pretty(range(c(0, 4, values[is.finite(values)])), n = 7L)
}

summary_histogram_days <- function(view, mode) {
  grouped <- mode == "hist_groups"
  days <- if (grouped) view$hist_days %||% view$days else view$days
  days <- days[days$status == "Included" & is.finite(days$value), , drop = FALSE]
  if (grouped) {
    labels <- if (is.null(view$category)) days$Id else summary_category_label(days$category)
    panel <- droplevels(factor(labels, levels = view$group_levels %||% unique(labels)))
  } else {
    panel <- factor(rep(summary_scope_label(view), nrow(days)))
  }
  data.frame(panel = panel, value = days$value)
}

summary_bins <- function(view, mode) {
  days <- summary_histogram_days(view, mode)
  edges <- view$bin_edges %||% pretty(range(c(0, 4, days$value)), n = 7L)
  counted <- dplyr::count(data.frame(panel = as.character(days$panel), bin = as.integer(cut(days$value,
    edges, right = FALSE, include.lowest = TRUE))), .data$panel, .data$bin, name = "days")
  fields <- expand.grid(panel = levels(days$panel), bin = seq_len(length(edges) - 1L), stringsAsFactors = FALSE)
  dplyr::left_join(fields, counted, by = c("panel", "bin")) |>
    dplyr::mutate(days = dplyr::coalesce(.data$days, 0L), left = edges[.data$bin], right = edges[.data$bin + 1L])
}

# The first group in the order sits on the baseline wherever it has days.
summary_stack_order <- function(labels, bottom = NULL) {
  if (!isTRUE(bottom %in% labels)) return(labels)
  c(bottom, labels[labels != bottom])
}

# Drawing and hit testing share the same rectangles, including the bin gaps.
summary_stack_bins <- function(bins, stack_order) {
  bins |>
    dplyr::filter(.data$days > 0L) |>
    dplyr::arrange(.data$bin, match(.data$panel, stack_order)) |>
    dplyr::mutate(ymax = cumsum(.data$days), ymin = .data$ymax - .data$days,
      xmin = .data$left + .03 * (.data$right - .data$left),
      xmax = .data$right - .03 * (.data$right - .data$left), .by = "bin")
}

summary_stack_hit <- function(bars, x, y) {
  inside <- x >= bars$xmin & x < bars$xmax & y >= bars$ymin & y < bars$ymax
  bars$panel[which(inside)]
}

summary_chart_caption <- function(view, mode, stacked = FALSE) {
  n <- sum(view$days$status == "Included")
  width <- if (length(view$bin_edges) > 1L) paste(summary_number(diff(view$bin_edges[1:2])), view$unit)
  scope <- summary_scope_label(view)
  if (length(view$plot_scope)) scope <- paste(scope, view$plot_scope, sep = " \u00b7 ")
  paste0(scope, " \u00b7 ", n, if (n == 1L) " included participant-day. " else " included participant-days. ",
    if (length(view$plot_rows) && isTRUE(view$overlapping) && mode != "hist_groups")
      "Each day sums the contributions in this range. ",
    switch(mode, dots = "Each dot opens its day profile in Visualize.",
      hist = "Bar height counts days in each interval.",
      hist_groups = paste0(if (isTRUE(view$overlapping))
        paste0(sum(view$hist_days$status == "Included"), " contributions in the groups shown. "),
        if (stacked) "Each coloured segment counts days for one group." else "Coloured bars count days for each group.")),
    if (mode != "dots" && length(width)) {
      if (length(view$plot_scope)) paste0(" Fixed ", width, " intervals.")
      else paste0(" Intervals stay ", width, " wide across this dataset.")
    })
}

summary_group_colours <- function(labels, dark = FALSE) {
  palette <- preparation_group_palette()
  colours <- if (length(labels) <= length(palette)) utils::head(palette, length(labels)) else
    # Distribute adjacent participant IDs around the hue circle.
    grDevices::hcl(h = (195 + (seq_along(labels) - 1) * 137.508) %% 360, c = 55, l = 50)
  if (dark) colours <- grDevices::adjustcolor(colours, red.f = .65, green.f = .65, blue.f = .65,
    offset = c(.35, .35, .35, 0))
  stats::setNames(colours, labels)
}

summary_interval_counts <- function(view) {
  bins <- summary_bins(view, "hist_groups")
  occupied <- bins[bins$days > 0L, , drop = FALSE]
  shiny::tags$section(class = "sum-bin-counts", `aria-label` = "Group counts by interval",
    shiny::tags$h3("Group counts by interval"),
    shiny::p("Open an interval to see which groups contributed days."),
    lapply(sort(unique(occupied$bin)), function(i) {
      rows <- occupied[occupied$bin == i, , drop = FALSE]
      total <- sum(rows$days)
      interval <- paste(summary_number(rows$left[1L]), if (i == max(bins$bin)) "to" else "to under",
                        summary_number(rows$right[1L]), view$unit)
      shiny::tags$details(shiny::tags$summary(paste(interval, "\u00b7", total, if (total == 1L) "day" else "days")),
        shiny::tags$ul(lapply(seq_len(nrow(rows)), function(j)
          shiny::tags$li(paste(rows$panel[j], "\u00b7", rows$days[j], if (rows$days[j] == 1L) "day" else "days")))))
    }))
}

summary_chart_alt <- function(view, mode, stack_order = NULL) {
  result <- if (mode == "dots") {
    d <- view$days[view$days$status == "Included", , drop = FALSE]
    ranges <- vapply(split(d$value, d$Id), function(x)
      paste(summary_number(min(x)), "to", summary_number(max(x)), view$unit), character(1))
    paste(names(ranges), ranges, collapse = ". ")
  } else {
    bins <- summary_bins(view, mode)
    if (length(stack_order)) bins$panel <- factor(bins$panel, levels = stack_order)
    paste(vapply(split(bins, bins$panel), function(x) {
      y <- x[x$days > 0, ]
      paste0(as.character(x$panel[1]), ": ", if (nrow(y)) paste0(y$left, " to ", y$right, " ", view$unit,
        " (", y$days, ")", collapse = ", ") else "no eligible days")
    }, character(1)), collapse = ". ")
  }
  if (length(stack_order)) result <- paste("Stacked bars with", stack_order[1L], "at the bottom.", result)
  paste(summary_chart_caption(view, mode, !is.null(stack_order)), view$label, view$metric, view$zone, result, sep = " \u00b7 ")
}

# Keep the ticks and grid at every bin edge, even on a phone. Space out
# only the printed numbers, keeping both ends of the shared scale labelled.
summary_edge_labels <- function(edges, pixels) {
  labels <- format(edges, trim = TRUE, scientific = FALSE)
  room <- max(2L, floor((pixels - 65) / (12 + 8 * max(nchar(labels)))))
  if (length(edges) > room + 1L) {
    step <- ceiling((length(edges) - 1L) / room)
    keep <- c(seq(1L, length(edges) - step, by = step), length(edges))
    labels[-keep] <- ""
  }
  labels
}

summary_plot <- function(view, mode, key, dark = FALSE, stack_order = NULL, pixels = NULL) {
  if (!length(pixels) || !is.finite(pixels) || pixels <= 0) pixels <- 800
  colour <- if (dark) "#68c5c6" else "#096d72"
  if (mode == "dots") {
    pts <- summary_points(view, key)
    ids <- rev(view$people$Id)
    limits <- range(c(0, 4, pts$value))
    ticks <- pretty(limits, n = 4)
    plot <- ggplot2::ggplot(pts, ggplot2::aes(x = .data$value, y = .data$y)) +
      ggplot2::geom_hline(yintercept = seq_along(ids), colour = if (dark) "#445656" else "#d5e0dc") +
      ggplot2::geom_point(size = 3, colour = colour) + ggplot2::facet_wrap(~panel) +
      ggplot2::scale_x_continuous(limits = limits, breaks = ticks[ticks >= limits[1] & ticks <= limits[2]],
        guide = ggplot2::guide_axis(check.overlap = TRUE)) +
      ggplot2::scale_y_continuous(limits = c(.48, length(ids) + .52), breaks = seq_along(ids), labels = ids) +
      ggplot2::labs(y = NULL)
  } else {
    bins <- summary_bins(view, mode)
    top <- max(c(1,bins$days))
    border <- if (dark) "#10282f" else "white"
    edges <- view$bin_edges %||% sort(unique(c(bins$left, bins$right)))
    if (mode == "hist_groups") {
      palette_groups <- view$group_levels %||% unique(bins$panel)
      if (length(stack_order)) {
        bars <- summary_stack_bins(bins, stack_order)
        bars$chart_key <- key
        top <- max(bars$ymax)
        plot <- ggplot2::ggplot(bars, ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
          ymin = .data$ymin, ymax = .data$ymax, fill = .data$panel)) +
          ggplot2::geom_rect(colour = border, linewidth = .25) +
          ggplot2::facet_wrap(~chart_key)
      } else {
        # Keep each legend group's slot in every bin. An empty slot has no mark.
        bins$panel <- factor(bins$panel, levels = palette_groups)
        bins$height <- dplyr::na_if(bins$days, 0L)
        bin_width <- edges[2L] - edges[1L]
        plot <- ggplot2::ggplot(bins, ggplot2::aes(x = (.data$left + .data$right) / 2, y = .data$height, fill = .data$panel)) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = bin_width, preserve = "single"),
            width = .94 * bin_width, na.rm = TRUE)
      }
      plot <- plot +
        ggplot2::scale_fill_manual(name = tools::toTitleCase(view$category %||% "Participant"),
          values = summary_group_colours(palette_groups, dark))
    } else {
      plot <- ggplot2::ggplot(bins, ggplot2::aes(xmin = .data$left, xmax = .data$right, ymin = 0, ymax = .data$days)) +
        ggplot2::geom_rect(fill = colour, colour = border, linewidth = .45)
    }
    ticks <- unique(round(pretty(c(0, top), n = 3)))
    plot <- plot +
      ggplot2::scale_x_continuous(limits = range(edges), breaks = edges, minor_breaks = NULL,
        labels = summary_edge_labels(edges, pixels),
        guide = ggplot2::guide_axis(check.overlap = TRUE)) +
      ggplot2::scale_y_continuous(breaks = ticks[ticks >= 0 & ticks <= top], limits = c(0,top)) +
      ggplot2::labs(y = if (mode == "hist_groups" && isTRUE(view$overlapping)) "Contributions" else "Participant-days")
  }
  axis <- paste0(view$metric, " (", view$unit, ")")
  if (pixels < 350) axis <- sub(" (above|below|dose) ", " \\1\n", axis)
  plot <- plot + ggplot2::labs(x = axis) + visualization_theme(dark) +
    ggplot2::theme(strip.text = ggplot2::element_blank(), strip.background = ggplot2::element_blank())
  if (mode == "dots") return(plot)
  tokens <- lightlogweb_tokens(if (dark) "dark" else "light")
  plot + ggplot2::theme(panel.grid.major.x = ggplot2::element_line(colour = tokens[["grid"]], linewidth = .4),
    axis.ticks.x = ggplot2::element_line(colour = tokens[["text_muted"]], linewidth = .4),
    axis.ticks.length.x = ggplot2::unit(3, "pt"))
}
