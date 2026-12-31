plot_resolution <- c(96L, 150L, 300L)

plot_basis <- function(prepared, s) {
  data <- ungroup(prepared)
  if (s$day_only) {
    all_files <- visualization_files(data)
    rows <- all_files$rows[[match(s$file, all_files$files)]]
    data <- data[
      rows[which(
        as.Date(data$Datetime[rows], tz = s$timezone) == as.Date(s$date)
      )],
      ,
      drop = FALSE
    ]
  }
  g <- display_groups(data, s)
  valid <- readings_scope(data)
  data <- data[valid, , drop = FALSE]
  files <- visualization_files(data)
  if (s$day_only) files$files <- s$file
  c(
    files,
    list(
      data = data,
      zone = s$timezone,
      variables = names(data),
      match_clocks = if (isTRUE(s$aligned_slots))
        stats::setNames(list(s$match_clock), s$variable),
      constant = s$constant,
      group_names = g$names, group_keys = g$keys,
      groups = g$index[valid],
      day_only = s$day_only
    )
  )
}

day_figure <- function(x, d) {
  d$zone <- d$timezone
  w <- visualization_workspace(x, d)
  b <- w$basis
  file <- match(d$file, b$files)
  if (is.na(file) || !identical(b$people[file], d$participant))
    file_problem("Reopen the recording and choose a date again.")
  if (d$view == "coverage") {
    if (b$day_only)
      file_problem("Only one day fits in this view. Choose Day profile.")
    obs <- visualization_observations(
      b,
      w$slots[w$slots$file == file, , drop = FALSE],
      d$variable
    )
    if (as.numeric(diff(range(obs$date))) >= 366)
      file_problem(
        "Recording coverage supports 366 local dates. Choose a day or reduce the range in Prepare."
      )
    coverage <- visualization_coverage(obs, file, d$timezone)
    d$extent <- "auto"
    d$pixels <- 800
    caption <- visual_caption(d)
    caption$title <- status_text(
      caption$title,
      paste0(d$rendered_label, " (", d$unit, ")")
    )
    return(list(
      kind = "visualize",
      settings = d,
      caption = caption,
      basis = b[c("group_names", "zone")],
      data = coverage
    ))
  }
  rows <- w$slots$file == file & w$slots$date == as.Date(d$date)
  day <- visualization_observations(
    b,
    w$slots[rows, , drop = FALSE],
    d$variable
  )
  if (!any(is.finite(day$value)))
    file_problem("No observed readings for this date. Choose another day.")
  d$view <- "day"
  d$day_only <- TRUE
  d$extent <- "auto"
  d$comparison <- "none"
  d$bin_seconds <- 3600L
  d$day_resolution <- if (nrow(day) > 65000L) "observed cell means" else
    "native"
  d$pixels <- 800
  caption <- visual_caption(d)
  if (nzchar(d$status))
    caption$note <- status_text(caption$note, paste(d$status, "in Summary"))
  if (nrow(day) > 65000L)
    caption$note <- status_text(caption$note, "Observed hourly means")
  list(
    kind = "visualize",
    settings = d,
    caption = caption,
    basis = b[c("group_names", "zone")],
    data = list(
      day = day,
      reference = data.frame(
        bin = numeric(),
        level = numeric(),
        recordings = integer(),
        dates = integer()
      )
    )
  )
}

plot_file <- function(p, opt, path, revision) {
  if (opt$format %in% c("pdf", "svg") && plot_limit(p) > 1e+05)
    file_problem(
      "This view is too dense for a vector file. Choose PNG or JPEG, or show fewer dates."
    )
  dark <- isTRUE(p$settings$dark) || isTRUE(p$dark)
  bg <- if (dark) "#10282f" else "#ffffff"
  ink <- if (dark) "#eef7f5" else "#173638"
  accent <- if (dark) "#91d8d6" else "#086775"
  size <- plot_sizes[[opt$size]]
  cap <- p$caption
  if (identical(p$kind, "visualize") && identical(p$settings$view, "overview"))
    cap$scope <- status_text(cap$scope, overview_page_label(p$data))
  open_graphics(path, opt, bg)
  on.exit(grDevices::dev.off())
  wrap <- function(text, points) {
    lines <- strwrap(text, width = floor(size[1] * 119 / points))
    width <- function(x)
      graphics::strwidth(
        x,
        units = "inches",
        cex = points / graphics::par("ps"),
        font = 2
      )
    result <- character()
    for (s in lines) {
      while (width(s) > size[1] - 0.65) {
        split <- max(1L, floor(nchar(s) * (size[1] - 0.8) / width(s)))
        result <- c(result, substr(s, 1L, split))
        s <- substring(s, split + 1L)
      }
      result <- c(result, s)
    }
    paste(result, collapse = "\n")
  }
  title <- wrap(cap$title, 15)
  scope <- wrap(cap$scope, 10)
  note <- wrap(
    status_text(cap$note, paste("LightLogWeb \u00b7 r", revision, sep = "")),
    9
  )
  if (length(strsplit(paste(title, scope, note, sep = "\n"), "\n")[[1]]) > 7L)
    file_problem(
      "The plot labels need more room. Shorten labels or choose a smaller selection."
    )
  if (p$kind == "timeline") {
    graphics::par(oma = c(2, 0, 4, 0), fg = ink, col.axis = ink, col.lab = ink)
    timeline_plot(p$view, p$zoom, p$log, p$dark, p$pixels)
    graphics::mtext(
      title,
      side = 3,
      outer = TRUE,
      line = 2,
      font = 2,
      cex = 1.1,
      col = ink
    )
    graphics::mtext(
      scope,
      side = 3,
      outer = TRUE,
      line = 0.45,
      cex = 0.85,
      col = ink
    )
    graphics::mtext(
      note,
      side = 1,
      outer = TRUE,
      line = 0.2,
      cex = 0.75,
      col = accent
    )
  } else {
    graph <- file_graph(p)
    if (is.null(graph))
      file_problem("This chart has no eligible values. Choose another view.")
    chart <- graph +
      ggplot2::labs(title = title, subtitle = scope, caption = note) +
      ggplot2::theme(
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.title = ggplot2::element_text(
          size = 15,
          face = "bold",
          colour = ink,
          margin = ggplot2::margin(b = 5)
        ),
        plot.subtitle = ggplot2::element_text(
          size = 10,
          colour = ink,
          margin = ggplot2::margin(b = 10)
        ),
        plot.caption = ggplot2::element_text(
          size = 9,
          hjust = 0,
          colour = accent,
          margin = ggplot2::margin(t = 9)
        ),
        plot.background = ggplot2::element_rect(fill = bg, colour = NA),
        plot.margin = ggplot2::margin(15, 21, 14, 17)
      )
    print(chart)
  }
  list(size = size, caption = cap)
}

plot_catalog <- function(
  x,
  tab,
  views,
  summarized,
  visualized,
  metrics,
  dashboard,
  session_record = x
) {
  if (is.null(x)) return(list())
  v <- views()
  align <- function(saved, controller) {
    if (is.null(saved$settings)) return(saved)
    live <- tryCatch(controller$snapshot(), error = function(e) NULL)
    if (is.null(live$settings)) return(NULL)
    saved$settings$pixels <- live$settings$pixels
    if (identical(saved, live)) live
  }
  v$summary <- align(v$summary, summarized)
  v$visualize <- align(v$visualize, visualized)
  capture <- function(origin)
    tryCatch(
      file_capture(
        x,
        "plot",
        origin,
        function() v,
        metrics,
        summarized,
        visualized,
        NULL
      ),
      error = function(e)
        list(issue = "Reopen the chart to refresh it.", destination = origin)
    )
  labels <- source <- character()
  s <- v$summary$settings
  a <- v$visualize$settings
  sm <- vis <- mc <- days <- run <- cards <- NULL
  if (length(s)) {
    sm <- capture("summary")
    if (is.null(sm$issue)) {
      labels <- summary_figures
      source[names(labels)] <- "Summary"
    }
  }
  if (length(a)) {
    vis <- capture("visualize")
    if (is.null(vis$issue)) {
      labels["visualize"] <- sub(" \u00b7 .*", "", visual_caption(a)$title)
      source["visualize"] <- "Visualize"
    }
  }
  if (tab == "dashboard" || (!length(a) && !length(s))) {
    days <- tryCatch(
      dashboard_dates(session_record, dashboard),
      error = function(e) NULL
    )
  } else if (length(s) && (tab != "visualize" || !length(a))) {
    rows <- summary_dates(summarized$shown()$days, summarized$file_names())
    unit <- metadata_display_unit(
      dashboard_variable_metadata(x, s$measurement)$unit
    )
    days <- list(
      rows = rows,
      variable = s$measurement,
      rendered_label = s$label,
      unit = unit,
      timezone = s$timezone,
      dark = s$dark,
      geometry = "area",
      scale = if (tolower(trimws(unit)) %in% c("lx", "lux")) "symlog" else
        "linear"
    )
  } else if (length(a)) {
    days <- a[c(
      "file",
      "date",
      "variable",
      "rendered_label",
      "unit",
      "timezone",
      "dark",
      "geometry",
      "scale"
    )]
    days$rows <- visualized$file_dates()
  }
  if (NROW(days$rows)) {
    labels["day"] <- "Day profile"
    source["day"] <- "Choose a date"
    info <- dashboard$session_info()
    if (
      identical(info$id, x$id) &&
        identical(info$revision, x$revision) &&
        isFALSE(info$over) &&
        !isTRUE(a$day_only)
    ) {
      labels["coverage"] <- "Participant coverage"
      source["coverage"] <- "Choose a participant"
    }
  }
  active <- v$metrics
  if (
    length(active$settings) && !isTRUE(active$restored) && !isTRUE(active$draft)
  ) {
    panel <- metrics$panels()[[x$id]]
    current <- vision_metrics(x, panel)
    if (isTRUE(current$ready)) {
      saved <- panel$last()
      run <- numbered_results(
        saved,
        intersect(active$settings$cards$instance, saved$specs$instance)
      )
      cards <- plot_cards(run)
      mc <- capture("metrics")
      if (is.null(mc$issue)) {
        labels["metrics"] <- switch(
          panel$charts$mode(),
          timeline = "Timeline",
          scatter = "Scatterplot",
          "Distribution"
        )
        source["metrics"] <- "Metrics"
      }
      if (nrow(cards)) {
        labels["distribution"] <- "Distribution"
        source["distribution"] <- "Choose a metric"
        if (any(cards$pair)) {
          labels["scatter"] <- "Scatterplot"
          source["scatter"] <- "Choose two metrics"
        }
      }
    }
  }
  current <- intersect(c(s$plot, "visualize", "metrics"), names(labels))
  source[current] <- paste(source[current], "\u00b7 as shown")
  preferred <- switch(
    tab,
    summary = s$plot,
    visualize = c("visualize", "day"),
    metrics = c("metrics", "distribution")
  )
  default <- intersect(c(preferred, current, names(labels)), names(labels))[1]
  list(
    labels = labels,
    source = source,
    selected = default,
    stamp = file_stamp(x),
    summary = sm,
    visualize = vis,
    metrics = mc,
    days = days,
    cards = cards,
    settings = active$settings,
    run = run,
    issue = if (!length(labels)) capture(tab)
  )
}

plot_dates <- function(ns, cat, recording) {
  r <- recording_days(cat$days, recording)
  if (!NROW(r)) return(NULL)
  selected <- match(cat$days$date, r$date)
  index <- c(selected[!is.na(selected)], which(r$status == "Included"), 1L)[1]
  labels <- ifelse(
    nzchar(r$status),
    paste(r$date, r$status, sep = " \u00b7 "),
    r$date
  )
  plot_select(
    ns("date"),
    "Local date",
    stats::setNames(r$key, labels),
    r$key[index]
  )
}

plot_menu <- function(ns, cat) {
  if (!length(cat$labels)) return(NULL)
  ids <- names(cat$labels)
  tagList(
    radioButtons(
      ns("figure"),
      "Plot to export",
      choiceValues = ids,
      choiceNames = lapply(
        ids,
        function(id)
          tagList(tags$small(cat$source[[id]]), tags$span(cat$labels[[id]]))
      ),
      selected = cat$selected,
      inline = TRUE,
      width = "100%"
    ),
    if (
      all(
        ids %in%
          c("day", "coverage")
      )
    )
      tags$small(
        class = "m13-muted",
        "For more plots, open Summary or Visualize, or calculate a metric."
      )
  )
}

plot_options <- function(ns, cat, id) {
  if (!length(id) || !id %in% names(cat$labels)) return(NULL)
  if (id == "day") {
    d <- cat$days
    files <- recordings(d)
    return(tags$div(
      class = "s6-fields s6-daily",
      plot_select(
        ns("recording"),
        "Participant",
        stats::setNames(as.character(seq_along(files)), files),
        as.character(match(d$file, files))
      ),
      uiOutput(ns("dates")),
      tags$div(
        class = "s6-hour",
        plot_select(ns("hour"), "Highlight", day_hours, "12")
      )
    ))
  }
  if (id %in% c("distribution", "scatter")) {
    r <- cat$cards
    pair <- id == "scatter"
    if (pair) r <- r[r$pair, , drop = FALSE]
    return(tags$div(
      class = "s6-fields",
      plot_select(
        ns("horizontal"),
        if (pair) "Horizontal axis" else "Metric",
        axis_choices(r),
        utils::head(intersect(cat$settings$focus, r$instance), 1)
      ),
      if (pair) uiOutput(ns("vertical"))
    ))
  }
}

plot_selection <- function(cat, input) {
  id <- input$figure
  wait <- list(issue = "Choose a plot and review its selection.")
  if (!length(cat$labels)) return(cat$issue %||% wait)
  if (length(id) != 1L || !id %in% names(cat$labels)) return(wait)
  if (id %in% c("visualize", "metrics")) return(cat[[id]])
  if (id %in% names(summary_figures)) {
    cap <- cat$summary
    p <- cap$make()$plot
    if (identical(id, p$settings$plot)) return(cap)
    p$settings$plot <- id
    p$settings$histogram_stack_bottom_to_top <- NULL
    if (id == "hist_groups")
      p$caption$note <- status_text(p$caption$note, "Side-by-side bars")
    cap$description <- status_text(summary_figures[[id]], cap$description)
    cap$token <- list(cap$token, id)
    cap$make <- function() list(plot = p)
    return(cap)
  }
  if (id %in% c("day", "coverage")) {
    d <- cat$days
    r <- recording_days(d, input$recording)
    i <- match(input$date, r$key)
    if (
      !NROW(r) ||
        length(i) != 1L ||
        is.na(i) ||
        (id == "day" &&
          (length(input$hour) != 1L ||
            !input$hour %in%
              day_hours))
    )
      return(wait)
    d$rows <- NULL
    d$participant <- r$Id[i]
    d$file <- r$file[i]
    d$date <- r$date[i]
    d$status <- r$status[i]
    d$view <- id
    if (id == "day") d$start_seconds <- as.integer(input$hour) * 3600L
    return(list(
      description = status_text(
        paste0(d$rendered_label, " (", d$unit, ")"),
        d$file,
        d$date,
        d$timezone,
        if (id == "day") "Full day without comparison" else
          "Full recording with the selected date marked",
        if (nzchar(d$status)) paste(d$status, "in Summary")
      ),
      token = list(cat$stamp, id, d),
      make = function() list(day = d)
    ))
  }
  x <- input$horizontal
  y <- if (id == "scatter") input$vertical_metric
  if (
    length(x) != 1L ||
      !x %in% cat$cards$instance ||
      (id == "scatter" && (length(y) != 1L || !y %in% cat$cards$instance))
  )
    return(wait)
  model <- chart_model(cat$run, "all", x, y)
  if (!NROW(model$points))
    return(list(
      issue = model$problem %||%
        "No matching values. Choose another card or pair.",
      destination = "metrics"
    ))
  p <- list(
    kind = "chart",
    model = model,
    style = if (length(y)) "scatter" else "dots",
    filter = "all",
    dark = FALSE,
    pixels = 680
  )
  p$caption <- chart_caption_file(p, cat$settings)
  p$caption$scope <- status_text("All calculated groups", p$caption$scope)
  list(
    description = status_text(p$caption$title, p$caption$scope),
    token = list(
      cat$stamp,
      id,
      cat$run$number,
      cat$settings,
      digest::digest(p, algo = "xxhash64")
    ),
    make = function() list(plot = p)
  )
}

plot_vertical <- function(ns, cat, horizontal) {
  r <- cat$cards
  i <- match(horizontal, r$instance)
  if (length(i) != 1L || is.na(i) || !r$pair[i]) return(NULL)
  keep <- r$group_ref == r$group_ref[i] & r$instance != horizontal
  plot_select(
    ns("vertical_metric"),
    "Vertical axis",
    axis_choices(r[keep, , drop = FALSE])
  )
}

visual_caption <- function(s, overlays = NULL) {
  if (identical(s$view, "overview")) {
    return(list(
      title = "Recording overview",
      scope = status_text(s$file, s$date, if (s$overview_axis == "elapsed") "From start" else "Calendar dates"),
      note = status_text(s$timezone, if (isTRUE(s$day_only)) "Selected date only" else "Prepared timestamps",
        overview_legend_text())
    ))
  }
  kind <- s$view
  title <- switch(
    kind,
    map = "Exposure map",
    typical = "Typical day",
    day = "Day profile",
    coverage = "Recording coverage",
    patterns = switch(
      s$pattern,
      gaps = "Gaps",
      distribution = "Distributions",
      double = "Double plot",
      "Multi-day timeline"
    )
  )
  exposure <- kind != "coverage" && !(kind == "patterns" && s$pattern == "gaps")
  label <- if (exposure) paste0(s$rendered_label, " (", s$unit, ")")
  scope <- if (
    kind == "map" || (kind == "patterns" && s$pattern == "distribution")
  ) {
    groups <- unlist(s$display_groups)
    if (length(groups) > 3) paste(length(groups), "display groups") else
      paste(groups, collapse = ", ")
  } else if (kind == "typical") typical_label(s$typical) else s$file
  times <- function(a, b)
    paste0(visualization_clock(a), "\u2013", visualization_clock(b))
  details <- switch(
    kind,
    day = status_text(
      s$date,
      if (isTRUE(s$whole_day)) "Whole day" else paste(
        "Highlighted",
        times(
          s$start_seconds,
          s$start_seconds +
            s$bin_seconds
        )
      )
    ),
    coverage = paste("Selected date", s$date),
    map = paste(s$bin_seconds / 60, "min per cell"),
    typical = status_text(typical_weight(s$typical),
      paste(s$bin_seconds / 60, "min"),
      if (isTRUE(s$whole_day)) "Whole day" else times(s$start_seconds, s$start_seconds + s$bin_seconds),
      s$contributors),
    patterns = if (s$pattern == "distribution")
      do.call(times, unname(as.list(s$distribution_clock))) else
      status_text(
        paste(s$pattern_scope, collapse = " to "),
        s$temporal_geometry
      )
  )
  list(
    title = status_text(title, label),
    scope = status_text(scope, details),
    note = status_text(
      s$timezone,
      if (exposure)
        if (isTRUE(s$bands) && kind == "map") "Exposure bands" else
          paste(s$scale, "scale"),
      if (isTRUE(s$day_only)) "Selected date only",
      if (kind == "day")
        if (s$comparison == "none") "No comparison" else if (
          s$comparison == "date"
        )
          paste("Compare with", s$peer) else
          paste(
            "Compare with",
            names(visualization_comparisons)[match(
              s$comparison,
              visualization_comparisons
            )],
            "\u00b7 Complete intervals only"
          ),
      if (kind == "typical")
        status_text(typical_spread(s$typical), typical_rule(s$typical),
          switch(s$date_window, first = "First three dates", last = "Last three dates", "All dates"),
          "Grey marks intervals without contributions"),
      if (kind == "map")
        if (isTRUE(s$aligned_slots)) "Mean of filled slots. Grey shows no value. White dots mark partial cells. + marks uncertain timing."
        else "Grey shows incomplete cells. + marks uncertain timing.",
      overlays
    )
  )
}

file_graph <- function(p) {
  switch(
    p$kind,
    summary = draw_summary(p$data, p$settings),
    visualize = render_view(p$data, p$basis, p$settings),
    chart = metric_chart(
      p$model,
      p$style,
      p$dark,
      p$pixels,
      line = p$line,
      colour = p$colour,
      selected_keys = p$keys
    ) +
      ggplot2::theme(legend.position = "bottom") +
      ggplot2::guides(colour = ggplot2::guide_legend(ncol = 3, byrow = TRUE)),
    file_problem("Reopen the chart and try again.")
  )
}

open_graphics <- function(path, opt, background) {
  size <- plot_sizes[[opt$size]]
  width <- size[1]
  height <- size[2]
  switch(
    opt$format,
    png = ragg::agg_png(
      path,
      width = width,
      height = height,
      units = "in",
      res = opt$dpi,
      background = background
    ),
    jpeg = ragg::agg_jpeg(
      path,
      width = width,
      height = height,
      units = "in",
      res = opt$dpi,
      quality = 95,
      background = background
    ),
    pdf = grDevices::cairo_pdf(
      path,
      width = width,
      height = height,
      bg = background,
      onefile = TRUE
    ),
    svg = svglite::svglite(
      path,
      width = width,
      height = height,
      bg = background,
      standalone = TRUE
    ),
    file_problem("Select a supported plot format.")
  )
}

plot_limit <- function(p) {
  if (p$kind == "chart") return(nrow(p$model$points))
  if (p$kind == "timeline") return(nrow(p$view$samples))
  if (p$kind == "summary") return(nrow(p$data$days))
  if (identical(p$settings$view, "coverage"))
    return(nrow(p$data$days) + nrow(p$data$spans))
  count <- function(q)
    if (is.data.frame(q)) nrow(q) else if (is.list(q))
      sum(vapply(q, count, 0)) else 0
  count(p$data)
}

plot_sizes <- list(standard = c(10, 6), wide = c(12, 7), tall = c(10, 10))

chart_caption_file <- function(chart, s) {
  if (chart$kind == "timeline") {
    r <- chart$view$rows
    return(list(
      title = status_text("Timeline", r$measurement[1]),
      scope = status_text(
        r$person[1],
        r$period[1],
        trace_range_label(chart$view, chart$zoom)
      ),
      note = status_text(
        s$timezone,
        paste(metric_number(r), r$label, collapse = ", "),
        if (chart$log && trace_can_log(chart$view)) "log1p scale"
      )
    ))
  }
  m <- chart$model
  heading <- function(r) if (!is.null(r)) paste(metric_number(r), r$label)
  rule <- function(r)
    if (!is.null(r)) paste(metric_number(r), metric_setting(r))
  list(
    title = status_text(
      if (!is.null(m$b)) "Scatterplot" else "Distribution",
      heading(m$a),
      heading(m$b)
    ),
    scope = status_text(
      m$scope,
      if (chart$filter != "all" && isTRUE(m$a$by_person)) chart$filter,
      paste(nrow(m$points), "of", nrow(m$rows), "plotted"),
      if (length(chart$line)) "Fitted line"
    ),
    note = status_text(
      s$timezone,
      m$a$measurement,
      rule(m$a),
      if (!identical(m$a$measurement, m$b$measurement)) m$b$measurement,
      rule(m$b),
      paste0(s$minimum, "% daily minimum"),
      if (isTRUE(chart$colour$extra)) chart$colour$title
    )
  )
}

summary_caption <- function(v, s) {
  list(
    title = status_text(v$label, unname(summary_focus_labels[[v$focus]])),
    scope = status_text(
      paste(v$selected_count, "of", v$dataset_count, "participants"),
      file_person_label(file_people(v, s)),
      paste(unlist(s$group_path), collapse = " / "),
      paste(
        v$overall$included,
        "of",
        v$overall$days,
        "participant-days included"
      )
    ),
    note = status_text(
      v$zone,
      paste0(s$minimum_coverage_percent, "% daily minimum"),
      summary_weight(v),
      if (length(s$plot_range))
        paste("Groups", paste(unlist(s$plot_range), collapse = " to "))
    )
  )
}

plot_cards <- function(run) {
  r <- run$results
  r <- r[is.finite(r$value) & r$metric != "ema", , drop = FALSE]
  r <- r[!duplicated(r$instance), , drop = FALSE]
  r$pair <- duplicated(r$group_ref) | duplicated(r$group_ref, fromLast = TRUE)
  r
}

plot_select <- function(id, label, options, selected = NULL) {
  if (length(selected) != 1L || !selected %in% options) selected <- options[[1]]
  selectInput(id, label, options, selected, selectize = FALSE, width = "100%")
}

day_hours <- c(
  "00:00\u201301:00" = "0",
  "01:00\u201302:00" = "1",
  "02:00\u201303:00" = "2",
  "03:00\u201304:00" = "3",
  "04:00\u201305:00" = "4",
  "05:00\u201306:00" = "5",
  "06:00\u201307:00" = "6",
  "07:00\u201308:00" = "7",
  "08:00\u201309:00" = "8",
  "09:00\u201310:00" = "9",
  "10:00\u201311:00" = "10",
  "11:00\u201312:00" = "11",
  "12:00\u201313:00" = "12",
  "13:00\u201314:00" = "13",
  "14:00\u201315:00" = "14",
  "15:00\u201316:00" = "15",
  "16:00\u201317:00" = "16",
  "17:00\u201318:00" = "17",
  "18:00\u201319:00" = "18",
  "19:00\u201320:00" = "19",
  "20:00\u201321:00" = "20",
  "21:00\u201322:00" = "21",
  "22:00\u201323:00" = "22",
  "23:00\u201324:00" = "23"
)
