# A chart is a view of one completed request. Use stable card IDs, the
# applied group definition and its member dates, never row order or labels.
metric_chart_ui <- function(id, table_control = NULL) {
  ns <- shiny::NS(id)
  tags$div(class = "mc-charts",
    tags$div(class = "mc-view-row",
      tags$div(class = "mc-switch",
        shiny::radioButtons(ns("mode"), tags$span(class = "visually-hidden", "Results view"),
          c("Table" = "table", "Distribution" = "distribution", "Scatterplot" = "scatter"),
          inline = TRUE, width = "100%")),
      metric_panel("input.mode === 'table'", ns = ns, table_control)),
    metric_panel("input.mode === 'distribution' || input.mode === 'scatter'", ns = ns,
      tags$div(class = "mc-axes",
        card_select(ns("x"), "Metric", character()),
        metric_panel("input.mode === 'scatter'", ns = ns,
          card_select(ns("y"), "Vertical axis (Y)", character())),
        metric_panel("input.mode === 'distribution'", ns = ns,
          card_select(ns("style"), "Display", c("Dots by person" = "dots", "Histogram" = "histogram"))),
        metric_panel("output.has_groups === 'yes'", ns = ns,
          card_select(ns("colour"), "Colour by", c("Coverage" = "window")))),
      shiny::uiOutput(ns("heading")),
      tags$div(class = "mc-chart-options",
        metric_panel("output.show_partial === 'yes'", ns = ns,
          shiny::checkboxInput(ns("full"), "Show complete days only", FALSE)),
        metric_panel("input.mode === 'scatter' && output.can_fit === 'yes'", ns = ns,
          shiny::checkboxInput(ns("regression"), "Show regression line", FALSE))),
      tags$div(role = "status", shiny::uiOutput(ns("counts"))),
      metric_panel("output.draw === 'yes'", ns = ns,
        shiny::plotOutput(ns("plot"), height = "auto", click = ns("point")),
        shiny::uiOutput(ns("legend"), role = "status"),
        metric_panel("input.mode === 'scatter' || input.style !== 'histogram'", ns = ns,
          tags$div(class = "mc-inspect", card_select(ns("inspect"), "Inspect point", character()))),
        tags$div(role = "status", shiny::uiOutput(ns("picked")))),
      shiny::uiOutput(ns("values"))))
}

chart_number <- function(row, zone) {
  if (row$unit[1] != "local time") return(row$value)
  t <- as.POSIXlt(as.POSIXct(row$value, origin = "1970-01-01", tz = zone), tz = zone)
  t$hour * 3600 + t$min * 60 + t$sec
}

# Fix the palette on the whole saved result before filtering people or
# partial days. Use only fields that describe each result unambiguously.
chart_groups <- function(data, shown) {
  fields <- grouping_keys(legacy = TRUE)
  fields <- fields[paste0("group.", names(fields)) %in% names(data)]
  choices <- lapply(names(fields), function(key) {
    value <- data[[paste0("group.", key)]]
    if (all(is.na(value))) return(NULL)
    if (is.factor(value)) value <- droplevels(value)
    else value <- factor(value)
    if (anyNA(value)) {
      levels(value) <- c(levels(value), "Missing")
      value[is.na(value)] <- "Missing"
    }
    if (nlevels(value) < 2L) return(NULL)
    value[match(shown$group_key, data$group_key)]
  })
  Filter(Negate(is.null), stats::setNames(choices, names(fields)))
}

chart_colour_choices <- function(view) {
  keys <- names(view$groups) %||% character()
  c("Coverage" = "window", stats::setNames(keys, grouping_keys(legacy = TRUE)[keys]))
}

chart_colour <- function(view, key, dark = FALSE) {
  values <- view$groups[[key]]
  if (is.null(values)) return(NULL)
  shown <- values[view$rows$shown]
  palette <- summary_group_colours(levels(values), dark)
  # A single marker may cover several groups. Avoid assigning the whole
  # count to whichever colour happened to be drawn on top.
  points <- view$points
  points$ink <- as.character(shown)
  markers <- dplyr::summarise(points, copies = dplyr::n(),
    ink = if (length(unique(.data$ink)) == 1L) .data$ink[1L] else NA_character_, .by = c("x", "y", "window"))
  list(title = unname(grouping_keys(legacy = TRUE)[key]), values = as.character(values),
       extra = key %in% c("day_type", "weekday") && !key %in% view$applied,
       points = points$ink, markers = markers, mixed = if (dark) "#DAE3E4" else "#38494F",
       colours = palette[levels(droplevels(shown))])
}

chart_model <- function(run, filter, x, y = NULL, full = FALSE) {
  data <- run$results
  if (filter != "all") data <- data[data$person == filter | !data$by_person, ]
  a <- data[data$instance == x, ]
  b <- if (length(y)) data[data$instance == y, ] else NULL
  fail <- function(message) list(problem = message, rows = data.frame(), points = data.frame())
  if (!nrow(a)) return(fail("Choose a calculated metric."))
  if (!is.null(b)) {
    if (!nrow(b)) return(fail("Choose a calculated metric for the vertical axis."))
    if (x == y) return(fail("Both axes use the same card. Choose a different card on one axis."))
    if (!identical(a$group_ref[1], b$group_ref[1])) return(fail(
      "These cards use different groups. Choose two with the same grouping, or change one card and calculate again."))
    stopifnot(!anyDuplicated(a$group_key), !anyDuplicated(b$group_key))
    matched <- match(a$group_key, b$group_key)
    if (anyNA(matched) || nrow(a) != nrow(b)) return(fail("These groups do not cover the same people and dates."))
    b <- b[matched, ]
  }
  show <- function(x) vapply(seq_len(nrow(x)), function(i) result_label(x[i, ]), character(1))
  rows <- data.frame(group_key = a$group_key, person = short_person(a$person), period = metric_period_label(a),
    x = chart_number(a, run$zone), x_label = show(a), used = a$used,
    partial = a$partial_input, reason = a$reason, diagnostic = a$diagnostic)
  rows$y <- match(rows$person, rev(unique(rows$person)))
  ok <- is.finite(rows$x)
  if (!is.null(b)) {
    rows$y <- chart_number(b, run$zone)
    rows$y_label <- show(b)
    rows$partial <- rows$partial | b$partial_input
    merge_note <- function(x, y) ifelse(x == y, x, trimws(paste(x, y)))
    rows$reason <- merge_note(rows$reason, b$reason)
    rows$diagnostic <- merge_note(rows$diagnostic, b$diagnostic)
    ok <- ok & is.finite(rows$y)
    mismatch <- ok & a$eligible_dates != b$eligible_dates
    rows$reason[mismatch] <- "Different dates passed coverage for the two inputs."
    ok <- ok & !mismatch
  }
  daily <- a$daily[1] && a$by_person[1]
  rows$partial[is.na(rows$partial)] <- FALSE
  fewer <- !rows$partial & a$included < a$days & ok
  rows$window <- ifelse(rows$partial, "Partial", ifelse(fewer, "Fewer full days", "Complete"))
  rows$period[fewer] <- paste("Prepared", rows$period[fewer])
  rows$summary <- rows$reason
  rows$reason <- trimws(paste(rows$reason, rows$diagnostic))
  rows$shown <- ok & !(daily & full & rows$partial)
  rows$why <- ifelse(rows$shown, rows$window, ifelse(ok, "Partial day hidden", "No value"))
  list(problem = NULL, rows = rows, points = rows[rows$shown, , drop = FALSE],
       groups = chart_groups(run$results[run$results$instance == x, ], a),
       applied = run$main$keys,
       a = a[1, ], b = if (!is.null(b)) b[1, ], daily = daily, eligible = sum(ok),
       scope = if (a$pooled[1]) "All prepared participants \u00b7 pooled" else a$grouping[1],
       clock = any(c(a$unit, b$unit) == "local time"))
}

# A dot can represent several dates. Match the saved rows behind each hit,
# and offer each distinct measurement once when the axes share a day.
chart_day_links <- function(run, view, hit) {
  if (!NROW(hit) || !isTRUE(view$daily)) return(NULL)
  data <- run$results
  at <- which(data$instance %in% c(view$a$instance, view$b$instance) &
    data$group_key %in% intersect(hit$group_key, view$points$group_key) &
    data$daily & metric_day_ok(data, run$variables))
  if (!length(at)) return(NULL)
  days <- data[at, c("instance", "group_key", "person", "period", "metric", "variable")]
  days$index <- at
  days$variable <- metric_day_variable(data[at, , drop = FALSE])
  days <- days[!duplicated(days[c("group_key", "variable")]), ]
  days$id <- vapply(seq_len(nrow(days)), function(i) paste0("chart_", metric_day_id(days[i, ])), "")
  days$measurement <- unname(run$variables[days$variable])
  days
}

chart_day_link <- function(day, ns, show_measurement) {
  label <- if (show_measurement) paste("Open", day$measurement, "in Visualize") else "Open day in Visualize"
  shiny::actionLink(ns(day$id), tags$span(`data-selected-group` = day$period, label,
    tags$span(class = "visually-hidden", paste(day$person, day$period))),
    icon = visualization_icon("graph-up"), class = "mc-chart-day")
}

axis_title <- function(s) {
  unit <- switch(s$unit, "local time" = "local time", "ratio" = "ratio", "index" = "unitless", s$unit)
  paste0(s$label, " (", unit, ")")
}

chart_caption <- function(view) {
  if (!is.null(view$problem)) return(view$problem)
  pts <- view$points
  n <- nrow(pts)
  hidden <- view$eligible - n
  unavailable <- nrow(view$rows) - view$eligible
  hidden_label <- paste(hidden, if (hidden == 1L) "partial day hidden" else "partial days hidden")
  if (!n) {
    if (hidden) return(paste0(hidden_label, if (unavailable) paste0(" \u00b7 ", unavailable, " unavailable"),
      ". Turn off complete days only to see partial dates."))
    reason <- unique(trimws(view$rows$summary[nzchar(view$rows$summary)]))[1]
    return(paste("No eligible values to plot.", if (is.na(reason)) "See values and omissions." else reason))
  }
  mix <- if (hidden) hidden_label else paste(sum(pts$partial), "partial")
  msg <- sprintf("%d of %d %s shown \u00b7 %d complete \u00b7 %s", n, nrow(view$rows),
    if (is.null(view$b)) "results" else "pairs", sum(!pts$partial), mix)
  if (!view$daily) {
    counts <- c(if (any(pts$window == "Complete")) paste(sum(pts$window == "Complete"), "with all days complete"),
      if (any(pts$window == "Fewer full days")) paste(sum(pts$window == "Fewer full days"), "with fewer complete days"),
      if (any(pts$partial)) paste(sum(pts$partial), "including partial days"))
    msg <- paste(c(paste(n, "of", nrow(view$rows),
      if (is.null(view$b)) "results shown" else "pairs shown"), counts), collapse = " \u00b7 ")
  }
  if (n == 1L) msg <- paste0(msg, ". Only one observation is available")
  if (unavailable)
    msg <- paste0(msg, ". ", unavailable, " unavailable.", if (!hidden) " See values and omissions.")
  if (n == 1L && !unavailable) msg <- paste0(msg, ".")
  msg
}

# Use the visible pairs before the drawing step counts overlapping symbols.
# Each pair has equal weight. No estimates of precision for repeated days.
scatter_fit <- function(view) {
  pts <- view$points
  if (is.null(view$b) || !nrow(pts)) return(NULL)
  if (view$clock)
    return(list(reason = "Clock time wraps at midnight. Linear statistics are unavailable."))
  if (nrow(pts) < 3L)
    return(list(reason = "Show at least three pairs for r, R\u00b2 and a regression line."))
  if (length(unique(pts$x)) < 2L || length(unique(pts$y)) < 2L)
    return(list(reason = "Both axes need variation for r, R\u00b2 and a regression line."))

  model <- stats::lm(y ~ x, data = pts)
  r <- stats::cor(pts$x, pts$y, method = "pearson")
  if (model$rank < 2L || !is.finite(r))
    return(list(reason = "The values are too close together for a reliable linear fit."))
  line <- data.frame(x = range(pts$x))
  line$y <- stats::predict(model, newdata = line)
  # For one predictor with an intercept, R squared equals Pearson's r squared.
  list(r = r, r_squared = r^2, line = line)
}

fit_label <- function(fit) {
  if (is.null(fit)) return(NULL)
  if (!is.null(fit$reason)) return(fit$reason)
  sprintf("Pearson r = %.3f \u00b7 R\u00b2 = %.3f", fit$r, fit$r_squared)
}

chart_palette <- function(dark) {
  if (dark) c(Complete = "#69d4c9", "Fewer full days" = "#b3c6ff", Partial = "#ffc074") else
    c(Complete = "#13676e", "Fewer full days" = "#395b9c", Partial = "#a95111")
}

# Keep the statistics with the symbols, independent of the length of the
# count and omissions text. The labels remain selectable and accessible.
scatter_legend <- function(view, fit, dark, colour = NULL, histogram = FALSE) {
  if ((is.null(view$b) && is.null(colour)) || !nrow(view$points)) return(NULL)
  colours <- chart_palette(dark)
  keys <- intersect(names(colours), view$points$window)
  shiny::tagList(
    if (!histogram) tags$div(class = if (is.null(view$b)) "mc-dot-legend" else "mc-scatter-legend",
      tags$div(class = "mc-keys", lapply(keys, function(key) {
        icon <- switch(key, Complete = "circle-fill", "Fewer full days" = "square", "triangle")
        tags$span(tags$span(style = if (is.null(colour)) paste0("color:", colours[[key]]),
          `aria-hidden` = "true", visualization_icon(icon)), key)
      })),
      if (!is.null(fit$line)) tags$strong(if (!is.null(colour)) "All pairs \u00b7 ", fit_label(fit))),
    if (!is.null(colour)) tags$div(class = "sum-legend mc-group-legend", role = "group",
      `aria-label` = colour$title, tabindex = if (length(colour$colours) > 10L) "0",
      tags$strong(colour$title),
      lapply(names(colour$colours), function(label) visualization_swatch(label, colour$colours[[label]])),
      if (!histogram && anyNA(colour$markers$ink)) visualization_swatch("Multiple groups", colour$mixed)))
}

# Counts sit above their markers in physical units. Give each person room
# for the label and the selection ring without resizing on selection.
metric_chart_height <- function(view, style, colour = NULL) {
  if (style == "dots" && nrow(view$points) &&
      anyDuplicated(view$points[c("x", "y", "window")])) {
    return(min(900, max(285, 110 + 35 * length(unique(view$rows$person)))))
  }
  if (is.null(colour)) 285 else 250
}

# Show true coordinates. Coincident observations are counted and remain
# individually readable in the detail table. Clock axes show local time of day.
metric_chart <- function(view, style, dark = FALSE, pixels = 680, line = NULL, colour = NULL,
                         selected_keys = NULL) {
  pts <- view$points
  stopifnot(nrow(pts) > 0L)
  histogram <- style == "histogram" && is.null(view$b)
  palette <- colour$colours %||% chart_palette(dark)
  size <- if (pixels < 390) 9 else 10.5
  axis_scale <- function(s, axis, counts = FALSE) {
    fn <- if (axis == "x") ggplot2::scale_x_continuous else ggplot2::scale_y_continuous
    # Text doesn't train the scale. Leave room above the highest pair,
    # including clock values close to midnight.
    padding <- if (s$unit == "local time") .05 else .11
    expand <- ggplot2::expansion(mult = c(padding, if (counts) .18 else padding))
    if (s$unit == "local time") return(fn(breaks = seq(0, 86400, 21600), limits = c(0, 86400),
      expand = expand, labels = visualization_clock, guide = ggplot2::guide_axis(check.overlap = TRUE)))
    fn(n.breaks = if (pixels < 390) 4 else 6, expand = expand,
       guide = ggplot2::guide_axis(check.overlap = TRUE))
  }
  axis_name <- function(s) if (nchar(s$label) > 17 && pixels < 460) paste(metric_number(s), s$unit) else axis_title(s)
  if (histogram) {
    lower <- min(pts$x)
    upper <- max(pts$x)
    edges <- if (view$a$unit == "local time") seq(0, 86400, by = 3 * 3600) else
      if (lower == upper) lower + c(-.5, .5) else pretty(c(lower, upper), n = 7)
    pts$ink <- colour$points %||% pts$window
    plot <- ggplot2::ggplot(pts, ggplot2::aes(x = .data$x, fill = .data$ink)) +
      ggplot2::geom_histogram(breaks = edges, closed = "left", colour = if (dark) "#10282f" else "white") +
      ggplot2::scale_fill_manual(values = palette) +
      ggplot2::scale_y_continuous(breaks = function(lim) {
        # Fixed headroom keeps the last tick at the largest stacked count.
        top <- max(1L, floor(lim[2]))
        unique(c(seq.int(0, top, by = ceiling(top / 5)), top))
      }, expand = ggplot2::expansion(add = c(0, .25))) +
      ggplot2::labs(y = if (view$daily) "Participant-days" else "Groups")
  } else {
    points <- colour$markers %||% dplyr::count(pts, .data$x, .data$y, .data$window, name = "copies")
    if (is.null(colour)) points$ink <- points$window
    plot <- ggplot2::ggplot(points, ggplot2::aes(x = .data$x, y = .data$y))
    if (!is.null(line)) plot <- plot +
      ggplot2::geom_line(data = line, linewidth = .85, colour = if (dark) "#C3B5FF" else "#574790")
    plot <- plot +
      ggplot2::geom_point(ggplot2::aes(colour = .data$ink, shape = .data$window), size = 3.6, stroke = 1.25) +
      ggplot2::scale_colour_manual(name = "window", values = palette, na.value = colour$mixed %||% "grey50") +
      ggplot2::scale_shape_manual(values = c(Complete = 16, "Fewer full days" = 0, Partial = 2))
    # Match the inspected days before grouping overlapping markers. One
    # outline per location keeps shared points and their coverage shapes intact.
    if (length(selected_keys)) {
      rings <- unique(pts[pts$group_key %in% selected_keys, c("x", "y"), drop = FALSE])
      plot <- plot +
        ggplot2::geom_point(data = rings, shape = 1, size = 5.2, stroke = 2,
          colour = "white", show.legend = FALSE) +
        ggplot2::geom_point(data = rings, shape = 1, size = 5.9, stroke = 1,
          colour = "black", show.legend = FALSE)
    }
    counts <- any(points$copies > 1L)
    if (counts) {
      # Give larger ties first use of the space at the actual device width.
      # Only the text layer is thinned. Every result stays selectable.
      ties <- points[points$copies > 1L, , drop = FALSE]
      ties <- ties[order(ties$copies, decreasing = TRUE), , drop = FALSE]
      plot <- plot + ggplot2::geom_text(data = ties, check_overlap = TRUE,
        ggplot2::aes(label = paste0("\u00d7", .data$copies)), vjust = -1.4, size = 3.3,
        colour = if (dark) "white" else "#173638")
    }
    if (is.null(view$b)) {
      ids <- unique(view$rows[c("person", "y")])
      # The extra fraction of a row protects the first label. Proportional
      # space keeps it visible when a long list reaches the height cap.
      expand <- if (counts) ggplot2::expansion(mult = c(0, .04), add = c(0, .25)) else ggplot2::waiver()
      plot <- plot + ggplot2::scale_y_continuous(breaks = ids$y, labels = ids$person,
        limits = c(.5, nrow(ids) + .5), expand = expand) + ggplot2::labs(y = NULL)
    } else plot <- plot + axis_scale(view$b, "y", counts) + ggplot2::labs(y = axis_name(view$b))
  }
  plot + axis_scale(view$a, "x") + ggplot2::labs(x = axis_name(view$a)) +
    visualization_theme(dark) + ggplot2::theme(legend.title = ggplot2::element_blank(),
      legend.position = if (is.null(view$b) && is.null(colour)) "bottom" else "none",
      axis.text = ggplot2::element_text(size = size), legend.text = ggplot2::element_text(size = size),
      legend.margin = ggplot2::margin(1, 0, 0, 0))
}

chart_table <- function(view, colour = NULL) {
  rows <- view$rows
  if (!nrow(rows)) return(NULL)
  tags$details(tags$summary("Values and omissions"),
    tags$div(class = "mv-detail-scroll", role = "region", tabindex = "0",
      `aria-label` = "Chart values, periods and reasons",
      tags$table(class = "mv-detail",
        tags$thead(tags$tr(lapply(c("Person", "Period", colour$title, view$a$label, view$b$label, "Chart", "Notes"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
          r <- rows[i, ]
          tags$tr(lapply(c(r$person, r$period, colour$values[i], r$x_label, r$y_label, r$why, r$reason), tags$td))
        })))))
}

metric_chart_server <- function(id, run, filter, dark, card_ns, can_visit) {
  shiny::moduleServer(id, function(input, output, session) {
    mode <- shiny::reactive(input$mode %||% "table")
    initialized <- FALSE
    shiny::observeEvent(run(), {
      saved <- run()$specs
      timeline <- any(saved$metric %in% trace_metrics)
      specs <- saved[saved$metric != "ema", ]
      modes <- c("Table" = "table", if (timeline) c("Timeline" = "timeline"),
                 if (nrow(specs)) c("Distribution" = "distribution", "Scatterplot" = "scatter"))
      preferred <- if (timeline && all(saved$metric %in% trace_metrics)) "timeline" else "table"
      active <- if (!initialized || !mode() %in% modes) preferred else mode()
      initialized <<- TRUE
      shiny::updateRadioButtons(session, "mode", choices = modes, selected = active, inline = TRUE)
      if (!nrow(specs)) return()
      choices <- stats::setNames(specs$instance, paste(specs$label, metric_number(specs), sep = " \u00b7 "))
      # Refresh both lists together on calculation or renumbering. Replacing Y
      # after a change to X could overwrite a newer choice in the browser.
      keep <- function(id) length(id) == 1L && id %in% choices
      x <- if (keep(input$x)) input$x else choices[[1]]
      ids <- run()$results
      ref <- ids$group_ref[match(x, ids$instance)]
      compatible <- unique(ids$instance[ids$group_ref == ref & ids$instance != x & ids$metric != "ema"])
      other <- setdiff(specs$instance, x)
      y <- if (keep(input$y) && input$y != x) input$y else utils::head(c(compatible, other), 1)
      shiny::updateSelectInput(session, "x", choices = choices, selected = x)
      shiny::updateSelectInput(session, "y",
        choices = if (length(other)) choices else character(), selected = y)
    })
    shiny::observeEvent(mode(), {
      shiny::updateSelectInput(session, "x", label = if (mode() == "scatter") "Horizontal axis (X)" else "Metric")
    })
    model <- shiny::reactive({
      shiny::req(run(), input$x, mode() %in% c("distribution", "scatter"))
      if (mode() == "scatter" && (sum(run()$specs$metric != "ema") < 2L || !length(input$y)))
        return(list(problem = "Add a second metric card and calculate to compare two results.",
                    rows = data.frame(), points = data.frame()))
      chart_model(run(), filter(), input$x, if (mode() == "scatter") input$y, isTRUE(input$full))
    })
    style <- shiny::reactive(if (mode() == "scatter") "scatter" else input$style %||% "dots")
    # Colour is a display choice. It must not reset a selected point, change
    # the pairs in the fit, or trigger another calculation.
    choices <- shiny::reactive(chart_colour_choices(model()))
    shiny::observeEvent(choices(), {
      key <- input$colour %||% "window"
      shiny::updateSelectInput(session, "colour", choices = choices(),
        selected = if (key %in% choices()) key else "window")
    })
    colour <- shiny::reactive(chart_colour(model(), input$colour %||% "window", dark()))
    output$has_groups <- shiny::renderText(if (length(choices()) > 1L) "yes" else "no")
    fit <- shiny::reactive(if (mode() == "scatter") scatter_fit(model()))
    line <- shiny::reactive(if (isTRUE(input$regression)) fit()$line)
    output$can_fit <- shiny::renderText(if (is.null(fit()$line)) "no" else "yes")
    output$show_partial <- shiny::renderText(if (isTRUE(model()$daily) && any(model()$rows$partial)) "yes" else "no")
    output$draw <- shiny::renderText(if (nrow(model()$points)) "yes" else "no")
    for (id in c("show_partial", "draw", "can_fit", "has_groups"))
      shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
    output$heading <- shiny::renderUI({
      v <- model()
      if (!is.null(v$problem)) return(NULL)
      title <- function(row) paste(metric_number(row), row$label, "\u00b7", metric_setting(row), "\u00b7", row$measurement)
      tags$div(class = "mc-chart-heading", tags$strong(title(v$a)),
        if (!is.null(v$b)) tags$strong(title(v$b)),
        tags$span(paste(v$scope, run()$zone, coverage_rule(run()$minimum, c(v$a$metric, v$b$metric)), sep = " \u00b7 ")),
        if (any(c(v$a$metric, v$b$metric) %in% c("stability", "variability")))
          tags$span("Rhythm indices use complete days only. A shorter period excludes one or more dates."),
        if (v$daily && any(v$rows$partial)) tags$span("Partial days have less than 24 h recorded."),
        if (!v$a$by_person && filter() != "all") tags$span("Groups without a participant key keep all their participants."),
        if (v$clock) tags$span("Clock axes use local time of day. See the table for dates."),
        if ("mean" %in% c(v$a$metric, v$b$metric)) tags$span(mean_time_note),
        if (any(c(v$a$metric, v$b$metric) == "mder"))
          tags$span("Ratios use paired readings with a nonzero denominator."))
    })
    output$counts <- shiny::renderUI({
      v <- model()
      if (!nrow(v$points)) return(tags$p(class = "mv-warning", chart_caption(v)))
      stats <- fit()
      tags$div(class = "mc-counts",
        tags$div(chart_caption(v)),
        if (style() != "histogram" && anyDuplicated(v$points[c("x", "y", "window")]))
          tags$div(class = "mv-sub",
            "Repeat counts appear where they fit. Use Inspect point to find each result."),
        if (!is.null(stats$reason)) tags$div(class = "mv-sub", stats$reason),
        if (!is.null(stats$line)) tags$div(class = "mv-sub", if (anyDuplicated(v$points$person))
          "Each pair counts equally. A person can contribute several days." else
          "Each person contributes one pair."))
    })
    output$legend <- shiny::renderUI(scatter_legend(model(), fit(), dark(), colour(), style() == "histogram"))
    selected <- shiny::reactiveVal(NULL)
    output$plot <- shiny::renderPlot({
      v <- model()
      shiny::req(nrow(v$points) > 0)
      pixels <- session$clientData[[paste0("output_", session$ns("plot"), "_width")]] %||% 680
      metric_chart(v, style(), dark(), pixels, line = line(), colour = colour(),
        selected_keys = selected()$group_key)
    }, height = function() metric_chart_height(model(), style(), colour()),
    res = 96, alt = shiny::reactive({
      v <- model()
      paste(if (mode() == "scatter") "Scatterplot" else "Distribution", v$a$label, v$b$label,
            if (!is.null(colour())) paste0("Coloured by ", colour()$title, "."),
            chart_caption(v), fit_label(fit()), if (!is.null(line())) "Linear regression line shown.",
            "Individual values follow in Values and omissions.")
    }))
    # Keep one keyboard stop for the plotted values, including coincidences.
    # Use the same group key, eligibility and return links as a pointer hit.
    shiny::observeEvent(list(model(), style()), {
      selected(NULL)
      pts <- model()$points
      if (!nrow(pts) || style() == "histogram") return()
      options <- paste(pts$person, pts$period, pts$x_label, sep = " \u00b7 ")
      if (!is.null(pts$y_label)) options <- paste(options, pts$y_label, sep = " \u00b7 ")
      shiny::updateSelectInput(session, "inspect", selected = "",
        choices = c("Select on the plot or choose a result" = "", stats::setNames(pts$group_key, options)))
    })
    shiny::observeEvent(input$inspect, {
      pts <- model()$points
      if (!nrow(pts) || style() == "histogram") return()
      if (!nzchar(input$inspect)) {
        if (NROW(selected()) == 1L) selected(NULL)
        return()
      }
      hit <- pts[pts$group_key == input$inspect, , drop = FALSE]
      if (nrow(hit)) selected(hit)
    })
    shiny::observeEvent(input$point, {
      v <- model()
      if (!nrow(v$points) || style() == "histogram") return()
      hit <- shiny::nearPoints(v$points, input$point, xvar = "x", yvar = "y", threshold = 9)
      selected(hit)
      shiny::updateSelectInput(session, "inspect", selected = if (nrow(hit) == 1L) hit$group_key else "")
    })
    days <- shiny::reactive({
      if (!NROW(selected()) || !mode() %in% c("distribution", "scatter") ||
          style() == "histogram" || !can_visit()) return(NULL)
      chart_day_links(run(), model(), selected())
    })
    output$picked <- shiny::renderUI({
      if (style() == "histogram") return(NULL)
      hit <- selected()
      if (!NROW(hit)) return(NULL)
      links <- days()
      lapply(seq_len(nrow(hit)), function(i) {
        pt <- hit[i, ]
        at <- which(links$group_key == pt$group_key)
        tags$p(class = "mc-picked",
          tags$span(paste(c(pt$person, pt$period,
            if (isTRUE(colour()$extra))
              colour()$points[match(pt$group_key, model()$points$group_key)],
            pt$x_label, pt$y_label,
            pt$window, if (nzchar(pt$reason)) pt$reason), collapse = " \u00b7 ")),
          lapply(at, function(j) chart_day_link(links[j, ], card_ns, length(at) > 1L || links$metric[j] == "mder")))
      })
    })
    output$values <- shiny::renderUI(chart_table(model(), if (isTRUE(colour()$extra)) colour()))
    list(
      mode = mode,
      model = model,
      fit = fit,
      line = line,
      days = days,
      show_timeline = function()
        shiny::updateRadioButtons(session, "mode", selected = "timeline"),
      show_table = function()
        shiny::updateRadioButtons(session, "mode", selected = "table"),
      file_layers = shiny::reactive({
        view <- model()
        if (!NROW(view$points)) return(NULL)
        list(
          kind = "chart",
          model = view,
          style = style(),
          dark = isTRUE(dark()),
          line = line(),
          colour = colour(),
          filter = filter(),
          keys = selected()$group_key,
          pixels = session$clientData[[paste0(
            "output_",
            session$ns("plot"),
            "_width"
          )]] %||%
            680
        )
      })
    )
  })
}
