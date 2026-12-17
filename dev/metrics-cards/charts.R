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
      shiny::conditionalPanel("input.mode === 'table'", ns = ns, table_control)),
    shiny::conditionalPanel("input.mode === 'distribution' || input.mode === 'scatter'", ns = ns,
      tags$div(class = "mc-axes",
        card_select(ns("x"), "Metric", character()),
        shiny::conditionalPanel("input.mode === 'scatter'", ns = ns,
          card_select(ns("y"), "Vertical axis (Y)", character())),
        shiny::conditionalPanel("input.mode === 'distribution'", ns = ns,
          card_select(ns("style"), "Display", c("Dots by person" = "dots", "Histogram" = "histogram")))),
      shiny::uiOutput(ns("heading")),
      tags$div(class = "mc-chart-options",
        shiny::conditionalPanel("output.show_partial === 'yes'", ns = ns,
          shiny::checkboxInput(ns("full"), "Show complete days only", FALSE)),
        shiny::conditionalPanel("input.mode === 'scatter' && output.can_fit === 'yes'", ns = ns,
          shiny::checkboxInput(ns("regression"), "Show regression line", FALSE))),
      tags$div(role = "status", shiny::uiOutput(ns("counts"))),
      shiny::conditionalPanel("output.draw === 'yes'", ns = ns,
        shiny::plotOutput(ns("plot"), height = NULL, click = ns("point")),
        shiny::uiOutput(ns("legend"), role = "status"),
        tags$div(role = "status", shiny::uiOutput(ns("picked")))),
      shiny::uiOutput(ns("values"))))
}

chart_number <- function(row, zone) {
  if (row$unit[1] != "local time") return(row$value)
  t <- as.POSIXlt(as.POSIXct(row$value, origin = "1970-01-01", tz = zone), tz = zone)
  t$hour * 3600 + t$min * 60 + t$sec
}

chart_model <- function(run, filter, x, y = NULL, full = FALSE) {
  data <- run$results
  if (filter != "all") data <- data[data$person == filter | data$pooled, ]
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
  rows <- data.frame(person = short_person(a$person), period = a$period,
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
  daily <- identical(a$grouping[1], "Participant + Local date")
  rows$partial[is.na(rows$partial)] <- FALSE
  fewer <- !rows$partial & a$included < a$days & ok
  rows$window <- ifelse(rows$partial, "Partial", ifelse(fewer, "Fewer full days", "Complete"))
  rows$period[fewer] <- paste("Prepared", rows$period[fewer])
  rows$summary <- rows$reason
  rows$reason <- trimws(paste(rows$reason, rows$diagnostic))
  rows$shown <- ok & !(daily & full & rows$partial)
  rows$why <- ifelse(rows$shown, rows$window, ifelse(ok, "Partial day hidden", "No value"))
  list(problem = NULL, rows = rows, points = rows[rows$shown, , drop = FALSE],
       a = a[1, ], b = if (!is.null(b)) b[1, ], daily = daily, eligible = sum(ok),
       scope = if (a$pooled[1]) "All prepared participants · pooled" else a$grouping[1],
       clock = any(c(a$unit, b$unit) == "local time"))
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
    if (hidden) return(paste0(hidden_label, if (unavailable) paste0(" · ", unavailable, " unavailable"),
      ". Turn off complete days only to see partial dates."))
    reason <- unique(trimws(view$rows$summary[nzchar(view$rows$summary)]))[1]
    return(paste("No eligible values to plot.", if (is.na(reason)) "See values and omissions." else reason))
  }
  mix <- if (hidden) hidden_label else paste(sum(pts$partial), "partial")
  msg <- sprintf("%d of %d %s shown · %d complete · %s", n, nrow(view$rows),
    if (is.null(view$b)) "results" else "pairs", sum(!pts$partial), mix)
  if (!view$daily) {
    counts <- c(if (any(pts$window == "Complete")) paste(sum(pts$window == "Complete"), "with all days complete"),
      if (any(pts$window == "Fewer full days")) paste(sum(pts$window == "Fewer full days"), "with fewer complete days"),
      if (any(pts$partial)) paste(sum(pts$partial), "including partial days"))
    msg <- paste(c(paste(n, "of", nrow(view$rows),
      if (is.null(view$b)) "results shown" else "pairs shown"), counts), collapse = " · ")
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
    return(list(reason = "Show at least three pairs for r, R² and a regression line."))
  if (length(unique(pts$x)) < 2L || length(unique(pts$y)) < 2L)
    return(list(reason = "Both axes need variation for r, R² and a regression line."))

  model <- stats::lm(y ~ x, data = pts)
  r <- stats::cor(pts$x, pts$y, method = "pearson")
  if (model$rank < 2L || !is.finite(r))
    return(list(reason = "The values are too close together for a reliable linear fit."))
  line <- data.frame(x = range(pts$x))
  line$y <- stats::predict(model, newdata = line)
  # For one predictor with an intercept, R² equals Pearson's r squared.
  list(r = r, r_squared = r^2, line = line)
}

fit_label <- function(fit) {
  if (is.null(fit)) return(NULL)
  if (!is.null(fit$reason)) return(fit$reason)
  sprintf("Pearson r = %.3f · R² = %.3f", fit$r, fit$r_squared)
}

chart_palette <- function(dark) {
  if (dark) c(Complete = "#69d4c9", "Fewer full days" = "#b3c6ff", Partial = "#ffc074") else
    c(Complete = "#13676e", "Fewer full days" = "#395b9c", Partial = "#a95111")
}

# Keep the statistics with the symbols, independent of the length of the
# count and omissions text. The labels remain selectable and accessible.
scatter_legend <- function(view, fit, dark) {
  if (is.null(view$b) || !nrow(view$points)) return(NULL)
  colours <- chart_palette(dark)
  keys <- intersect(names(colours), view$points$window)
  tags$div(class = "mc-scatter-legend",
    tags$div(class = "mc-keys", lapply(keys, function(key) {
      icon <- switch(key, Complete = "circle-fill", "Fewer full days" = "square", "triangle")
      tags$span(tags$span(style = paste0("color:", colours[[key]]), `aria-hidden` = "true",
        visualization_icon(icon)), key)
    })),
    if (!is.null(fit$line)) tags$strong(fit_label(fit)))
}

# Show true coordinates. Coincident observations are counted and remain
# individually readable in the detail table. Clock axes show local time of day.
metric_chart <- function(view, style, dark = FALSE, pixels = 680, line = NULL) {
  pts <- view$points
  stopifnot(nrow(pts) > 0L)
  histogram <- style == "histogram" && is.null(view$b)
  palette <- chart_palette(dark)
  size <- if (pixels < 390) 9 else 10.5
  axis_scale <- function(s, axis) {
    fn <- if (axis == "x") ggplot2::scale_x_continuous else ggplot2::scale_y_continuous
    if (s$unit == "local time") return(fn(breaks = seq(0, 86400, 21600), limits = c(0, 86400),
      labels = visualization_clock, guide = ggplot2::guide_axis(check.overlap = TRUE)))
    fn(n.breaks = if (pixels < 390) 4 else 6, expand = ggplot2::expansion(mult = .11),
       guide = ggplot2::guide_axis(check.overlap = TRUE))
  }
  axis_name <- function(s) if (nchar(s$label) > 17 && pixels < 460) paste(s$instance, s$unit) else axis_title(s)
  if (histogram) {
    lower <- min(pts$x)
    upper <- max(pts$x)
    edges <- if (view$a$unit == "local time") seq(0, 86400, by = 3 * 3600) else
      if (lower == upper) lower + c(-.5, .5) else pretty(c(lower, upper), n = 7)
    plot <- ggplot2::ggplot(pts, ggplot2::aes(x = x, fill = window)) +
      ggplot2::geom_histogram(breaks = edges, closed = "left", colour = if (dark) "#10282f" else "white") +
      ggplot2::scale_fill_manual(values = palette) +
      ggplot2::scale_y_continuous(breaks = function(lim) {
        # Fixed headroom keeps the last tick at the largest stacked count.
        top <- max(1L, floor(lim[2]))
        unique(c(seq.int(0, top, by = ceiling(top / 5)), top))
      }, expand = ggplot2::expansion(add = c(0, .25))) +
      ggplot2::labs(y = if (view$daily) "Participant-days" else "Groups")
  } else {
    points <- dplyr::count(pts, x, y, window, name = "copies")
    plot <- ggplot2::ggplot(points, ggplot2::aes(x = x, y = y))
    if (!is.null(line)) plot <- plot +
      ggplot2::geom_line(data = line, linewidth = .85, colour = if (dark) "#C3B5FF" else "#574790")
    plot <- plot +
      ggplot2::geom_point(ggplot2::aes(colour = window, shape = window), size = 3.6, stroke = 1.25) +
      ggplot2::scale_colour_manual(values = palette) +
      ggplot2::scale_shape_manual(values = c(Complete = 16, "Fewer full days" = 0, Partial = 2))
    if (any(points$copies > 1L)) plot <- plot +
      ggplot2::geom_text(data = points[points$copies > 1L, ],
        ggplot2::aes(label = paste0("×", copies)), vjust = -1, size = 3.3,
        colour = if (dark) "white" else "#173638")
    if (is.null(view$b)) {
      ids <- unique(view$rows[c("person", "y")])
      plot <- plot + ggplot2::scale_y_continuous(breaks = ids$y, labels = ids$person,
        limits = c(.5, nrow(ids) + .5)) + ggplot2::labs(y = NULL)
    } else plot <- plot + axis_scale(view$b, "y") + ggplot2::labs(y = axis_name(view$b))
  }
  plot + axis_scale(view$a, "x") + ggplot2::labs(x = axis_name(view$a)) +
    visualization_theme(dark) + ggplot2::theme(legend.title = ggplot2::element_blank(),
      legend.position = if (is.null(view$b)) "bottom" else "none",
      axis.text = ggplot2::element_text(size = size), legend.text = ggplot2::element_text(size = size),
      legend.margin = ggplot2::margin(1, 0, 0, 0))
}

chart_table <- function(view) {
  rows <- view$rows
  if (!nrow(rows)) return(NULL)
  tags$details(tags$summary("Values and omissions"),
    tags$div(class = "mv-detail-scroll", role = "region", tabindex = "0",
      `aria-label` = "Chart values, periods and reasons",
      tags$table(class = "mv-detail",
        tags$thead(tags$tr(lapply(c("Person", "Period", view$a$label, view$b$label, "Chart", "Notes"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
          r <- rows[i, ]
          tags$tr(lapply(c(r$person, r$period, r$x_label, r$y_label, r$why, r$reason), tags$td))
        })))))
}

metric_chart_server <- function(id, run, filter, dark) {
  shiny::moduleServer(id, function(input, output, session) {
    mode <- shiny::reactive(input$mode %||% "table")
    shiny::observeEvent(run(), {
      saved <- run()$specs
      timeline <- any(saved$metric %in% trace_metrics)
      specs <- saved[saved$metric != "ema", ]
      modes <- c("Table" = "table", if (timeline) c("Timeline" = "timeline"),
                 if (nrow(specs)) c("Distribution" = "distribution", "Scatterplot" = "scatter"))
      preferred <- if (timeline && all(saved$metric %in% trace_metrics)) "timeline" else "table"
      active <- if (is.null(input$mode) || !mode() %in% modes || isTRUE(run()$number == 1L)) preferred else mode()
      shiny::updateRadioButtons(session, "mode", choices = modes, selected = active, inline = TRUE)
      if (!nrow(specs)) return()
      choices <- stats::setNames(specs$instance, paste(specs$label, specs$instance, sep = " · "))
      # Refresh both lists only when a calculation finishes. Replacing Y
      # after a change to X could overwrite a newer choice in the browser.
      keep <- function(id) length(id) == 1L && id %in% choices
      x <- if (keep(input$x)) input$x else choices[[1]]
      ids <- run()$results
      ref <- ids$group_ref[match(x, ids$instance)]
      compatible <- unique(ids$instance[ids$group_ref == ref & ids$instance != x & ids$metric != "ema"])
      other <- setdiff(specs$instance, x)
      y <- if (keep(input$y) && input$y != x) input$y else head(c(compatible, other), 1)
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
    fit <- shiny::reactive(if (mode() == "scatter") scatter_fit(model()))
    line <- shiny::reactive(if (isTRUE(input$regression)) fit()$line)
    output$can_fit <- shiny::renderText(if (is.null(fit()$line)) "no" else "yes")
    output$show_partial <- shiny::renderText(if (isTRUE(model()$daily) && any(model()$rows$partial)) "yes" else "no")
    output$draw <- shiny::renderText(if (nrow(model()$points)) "yes" else "no")
    for (id in c("show_partial", "draw", "can_fit")) shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
    output$heading <- shiny::renderUI({
      v <- model()
      if (!is.null(v$problem)) return(NULL)
      title <- function(row) paste(row$instance, row$label, "·", metric_setting(row), "·", measurement_name(row$variable))
      tags$div(class = "mc-chart-heading", tags$strong(title(v$a)),
        if (!is.null(v$b)) tags$strong(title(v$b)),
        tags$span(paste(v$scope, run()$zone, coverage_rule(run()$minimum), sep = " · ")),
        if (any(c(v$a$metric, v$b$metric) %in% c("stability", "variability")))
          tags$span("Rhythm indices use complete days only. A shorter period excludes one or more dates."),
        if (v$daily && any(v$rows$partial)) tags$span("Partial days have less than 24 h recorded."),
        if (v$a$pooled && filter() != "all") tags$span("Pooled values always include all prepared participants."),
        if (v$clock) tags$span("Clock axes use local time of day. See the table for dates."),
        if ("mean" %in% c(v$a$metric, v$b$metric)) tags$span(mean_time_note),
        if (any(c(v$a$metric, v$b$metric) == "mder"))
          tags$span("MDER uses defined pairs only. The notes give each denominator."))
    })
    output$counts <- shiny::renderUI({
      v <- model()
      if (!nrow(v$points)) return(tags$p(class = "mv-warning", chart_caption(v)))
      stats <- fit()
      tags$div(class = "mc-counts",
        tags$div(chart_caption(v)),
        if (!is.null(stats$reason)) tags$div(class = "mv-sub", stats$reason),
        if (!is.null(stats$line)) tags$div(class = "mv-sub", if (anyDuplicated(v$points$person))
          "Each pair counts equally. A person can contribute several days." else
          "Each person contributes one pair."))
    })
    output$legend <- shiny::renderUI(scatter_legend(model(), fit(), dark()))
    output$plot <- shiny::renderPlot({
      v <- model()
      shiny::req(nrow(v$points) > 0)
      pixels <- session$clientData[[paste0("output_", session$ns("plot"), "_width")]] %||% 680
      metric_chart(v, style(), dark(), pixels, line = line())
    }, res = 96, alt = shiny::reactive({
      v <- model()
      paste(if (mode() == "scatter") "Scatterplot" else "Distribution", v$a$label, v$b$label,
            chart_caption(v), fit_label(fit()), if (!is.null(line())) "Linear regression line shown.",
            "Individual values follow in Values and omissions.")
    }))
    selected <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(model(), style()), selected(NULL))
    shiny::observeEvent(input$point, {
      v <- model()
      if (!nrow(v$points) || style() == "histogram") return()
      selected(shiny::nearPoints(v$points, input$point, xvar = "x", yvar = "y", threshold = 9))
    })
    output$picked <- shiny::renderUI({
      if (style() == "histogram") return(NULL)
      hit <- selected()
      if (!NROW(hit)) return(tags$p(class = "mc-hint", "Select a point to see its person, date and values."))
      lapply(seq_len(nrow(hit)), function(i) {
        pt <- hit[i, ]
        tags$p(class = "mc-picked", paste(c(pt$person, pt$period, pt$x_label, pt$y_label,
          pt$window, if (nzchar(pt$reason)) pt$reason), collapse = " · "))
      })
    })
    output$values <- shiny::renderUI(chart_table(model()))
    list(mode = mode, model = model, fit = fit, line = line,
      show_timeline = function() shiny::updateRadioButtons(session, "mode", selected = "timeline"),
      show_table = function() shiny::updateRadioButtons(session, "mode", selected = "table"))
  })
}
