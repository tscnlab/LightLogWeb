response_dates <- function(dates, selected = "") {
  choices <- c("Choose a date" = "", stats::setNames(as.character(dates), format(dates, "%d %b %Y")))
  if (length(selected) && !selected %in% choices)
    choices <- c(choices, stats::setNames(selected, paste("Unavailable", selected)))
  choices
}

response_controls <- function(card, variables, dates, field, label, ns) {
  input <- function(role, fallback, title) {
    value <- card$values[[role]] %||% if (fallback %in% variables) fallback else ""
    choices <- c("Choose input" = "", stats::setNames(unname(variables), unname(variables)))
    if (!value %in% choices)
      choices <- c(choices, stats::setNames(value, paste("Unavailable", value)))
    card_select(field(role), label(title), choices, value)
  }
  tags$div(class = "mc-roles rc-inputs",
    input("numerator", "MEDI", "Melanopic EDI (lx)"),
    input("denominator", "LIGHT", "Photopic illuminance (lx)"),
    if (card$type == "nvrc") shiny::tagList(
      shiny::textInput(field("sleep_onset"), label("Habitual sleep onset"),
        value = card$values$sleep_onset %||% "", placeholder = "HH:MM \u00b7 local time"),
      card_select(field("field"), label("Result"), response_fields, card$field),
      metric_panel(ns = ns, sprintf("input.%s_field !== 'peak'", card$id),
        card_select(field("reference_day"), label("Reference date"),
          response_dates(dates, card$values$reference_day), card$values$reference_day),
        tags$p("Use another full day from this recording at the same clock times.")))
    else tags$p("Daily curve and cumulative response in nvRD\u00b7h."))
}

response_preview <- function(b, specs) {
  pick <- which(specs$metric %in% response_metrics)
  tags$section(class = "rc-preview",
    tags$h3("Which days can be modelled?"),
    tags$p("Pair melanopic EDI with photopic illuminance at each timestamp. Daily summaries use complete days. Earlier light can contribute across midnight."),
    lapply(pick, function(i) {
      s <- specs[i, ]
      issue <- response_inputs(b, s)
      title <- tags$strong(paste0("M", i, " \u00b7 ", card_type(s$metric)$name))
      if (length(issue))
        return(tags$div(class = "rc-ready rc-check", title, tags$p(issue)))
      groups <- metric_groups(b$main, s)
      partition <- metric_partition(b, groups)
      rows <- response_rows(b, s)
      s$daily <- "local_date" %in% groups$keys
      why <- vapply(partition$rows, function(ix) {
        part <- rows[ix, ]
        if (!is.null(part$mapped)) part <- part[part$mapped, ]
        if (!nrow(part)) return("No paired channels for this recording.")
        response_day_issue(part, s) %||% ""
      }, character(1))
      eligible <- !nzchar(why)
      ref <- startsWith(why, "Reference date.")
      n <- length(why)
      daily <- identical(sort(groups$keys), c("local_date", "participant"))
      calendar <- daily && n > 0L && n <= 14L && length(unique(rows$Id)) == 1L
      tags$div(class = if (any(eligible)) "rc-ready" else "rc-ready rc-check", title,
        tags$p(response_measurement(s), " \u00b7 ", response_setting(s)),
        tags$p(tags$strong(paste(sum(eligible), "of", n,
          if (daily) "days ready" else "groups ready")),
          if (any(ref)) " \u00b7 The reference day supplies the comparison curve only."),
        if (calendar)
          tags$div(class = "rc-dates", lapply(seq_len(n), function(j) {
            day <- rows$date[partition$rows[[j]][1]]
            state <- if (eligible[j]) "Ready" else if (ref[j]) "Reference" else "Skip"
            tags$span(class = if (ref[j]) "rc-ref" else if (!eligible[j]) "rc-skip",
              title = paste(as.character(day), if (eligible[j]) state else why[j]),
              format(day, "%d %b"), tags$small(state))
          })),
        if (any(!eligible & !ref))
          tags$details(class = "rc-why", open = if (!any(eligible)) NA,
            tags$summary("Why are days skipped?"),
            tags$ul(lapply(which(!eligible & !ref), function(j)
              tags$li(tags$strong(if (calendar) format(rows$date[partition$rows[[j]][1]], "%d %b") else partition$label[j]),
                " \u00b7 ", why[j])))),
        lapply(c(s$numerator, s$denominator), function(v) {
          note <- b$response_channels[[v]]$clock
          if (length(note)) tags$p(v, " \u00b7 ", note)
        }))
    }),
    tags$p(class = "rc-note", paste(b$zone, paste(metric_interval_label(unique(b$intervals)), collapse = ", "), sep = " \u00b7 "),
      " \u00b7 Full, regular 24-hour days only. A gap skips the day and breaks the history. A measured zero counts."),
    tags$p("Calculate runs every ready card. Missing inputs on one card leave the others available."))
}

response_plot <- function(row, dark = FALSE) {
  trace <- row$related[[1L]]
  clock <- (as.numeric(trace$time) - as.numeric(as.POSIXct(paste(row$date, "00:00:00"), tz = row$zone))) / 3600
  values <- data.frame(clock = clock, measured = trace$response)
  ink <- if (dark) "#eff8f6" else "#102a33"
  accent <- if (dark) "#6edbd3" else "#006977"
  comparison <- if (dark) "#ffba75" else "#a14804"
  y <- if (row$metric == "nvrd") "nvRD" else "nvRC"
  p <- ggplot2::ggplot(values, ggplot2::aes(x = .data$clock, y = .data$measured)) +
    ggplot2::geom_area(fill = accent, alpha = .12, stat = "identity") +
    ggplot2::geom_line(colour = accent, linewidth = .75) +
    ggplot2::scale_x_continuous("Local time", limits = c(0,24), expand = c(0,0),
      breaks = seq(0,24,6), labels = sprintf("%02d:00", seq(0,24,6))) +
    ggplot2::scale_y_continuous(y, expand = ggplot2::expansion(mult = c(.02,.05))) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(text = ggplot2::element_text(colour = ink),
      axis.text = ggplot2::element_text(colour = ink), panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = if (dark) "#445468" else "#d7e2e4"),
      plot.margin = ggplot2::margin(6,22,4,0))
  if (length(trace$reference)) {
    values$reference <- trace$reference
    p <- p + ggplot2::geom_line(data = values, ggplot2::aes(y = .data$reference),
      colour = comparison, linetype = "dashed", linewidth = .75)
  }
  p
}

# A bad reference can leave several target days without a curve. Explain
# that common cause before the local gap on the first date in the table.
response_unavailable <- function(x) {
  reasons <- unique(x$reason[nzchar(x$reason) & x$status != "Reference"])
  ref <- grep("^Reference [0-9]", reasons, value = TRUE)
  if (length(ref)) return(paste(ref[1], "Choose another complete reference date."))
  if (!length(reasons)) return("Choose a different full day to compare with the reference date.")
  reasons[1]
}

response_panel_server <- function(input, output, session, shown, filter, dark, changed,
                                  open_day = NULL, can_visit = function() FALSE) {
  ns <- session$ns
  rows <- shiny::reactive({
    x <- shiny::req(shown())$results
    x <- x[x$metric %in% response_metrics, , drop = FALSE]
    if (filter() != "all") x <- x[x$person == filter(), , drop = FALSE]
    x
  })
  keys <- shiny::reactive({
    x <- rows()
    paste(x$instance, x$group_key, sep = "-")
  })
  output$response_warning <- shiny::renderUI({
    x <- rows()
    omitted <- setdiff(unique(x$instance), x$instance[is.finite(x$value)])
    if (!length(omitted)) return(NULL)
    old <- changed()
    tags$div(class = "rc-ready rc-check", role = "status",
      tags$strong(if (old) "Previous calculation " else "Calculation ", shown()$number,
        if (!any(is.finite(x$value))) " \u00b7 No response curve available"),
      lapply(omitted, function(id) {
        part <- x[x$instance == id, ]
        tags$p(tags$strong(paste(metric_number(part)[1], part$label[1], "\u00b7 No curve. ")),
          response_unavailable(part))
      }),
      if (old) tags$p(tags$strong("Choose Calculate to check the edited settings.")))
  })
  output$response_panel <- shiny::renderUI({
    x <- rows()
    if (!nrow(x)) return(NULL)
    available <- is.finite(x$value)
    notice <- shiny::uiOutput(ns("response_warning"))
    if (!any(available)) return(notice)
    labels <- paste(metric_number(x), format(x$date, "%d %b %Y"), x$person, x$label, sep = " \u00b7 ")
    ids <- keys()[available]
    old <- shiny::isolate(input$response_day)
    selected <- if (isTRUE(old %in% ids)) old else ids[1L]
    tags$section(class = "rc-panel",
      notice,
      card_select(ns("response_day"), "Daily response", stats::setNames(ids, labels[available]), selected),
      shiny::uiOutput(ns("response_info")),
      shiny::plotOutput(ns("response_plot"), height = "238px"),
      shiny::uiOutput(ns("response_note")))
  })
  row <- shiny::reactive({
    at <- match(shiny::req(input$response_day), keys())
    shiny::req(!is.na(at), is.finite(rows()$value[at]))
    rows()[at, , drop = FALSE]
  })
  visit <- function(role, origin) {
    r <- row()
    shiny::req(can_visit(), metric_day_ok(r, shown()$variables))
    r$variable <- r[[role]]
    open_day(r, origin)
  }
  shiny::observeEvent(input$response_medi, visit("numerator", "response_medi"))
  shiny::observeEvent(input$response_lux, visit("denominator", "response_lux"))
  output$response_info <- shiny::renderUI({
    r <- row()
    total <- sum(rows()$instance == r$instance)
    used <- sum(rows()$instance == r$instance & is.finite(rows()$value))
    tags$div(class = "rc-result",
      tags$div(tags$strong(result_label(r)), " \u00b7 ", r$person, tags$p(r$label)),
      tags$div(tags$p(used, " of ", total, if (!r$within_day) " days \u00b7 " else " groups \u00b7 ", metric_interval_label(r$epoch), " \u00b7 ", r$zone),
        tags$p(if (changed()) "Previous calculation \u00b7 ", if (r$metric == "nvrc") paste("Sleep onset", r$sleep_onset)
          else "Cumulative response over this date")),
      if (can_visit() && metric_day_ok(r, shown()$variables))
        tags$div(class = "rc-open", tags$span("View this day in Visualize"),
          shiny::actionLink(ns("response_medi"), tags$span(`data-selected-group` = r$period, r$numerator),
            title = "Show melanopic EDI"),
          shiny::actionLink(ns("response_lux"), tags$span(`data-selected-group` = r$period, r$denominator),
            title = "Show photopic illuminance"))
      else tags$p(response_measurement(r)))
  })
  output$response_plot <- shiny::renderPlot(response_plot(row(), isTRUE(dark())), res = 96, bg = "transparent",
    alt = shiny::reactive(paste(row()$person, row()$period, row()$label, result_label(row()), row()$unit)))
  output$response_note <- shiny::renderUI({
    r <- row()
    ref <- r$related[[1]]$comparison
    tags$div(class = "rc-note",
      if (length(ref)) shiny::tagList(
        tags$div(class = "rc-key",
          tags$span("Solid \u00b7 ", as.character(r$date)),
          tags$span("Dashed \u00b7 ", r$reference_day, " (reference)")),
        tags$div(class = "rc-stats", lapply(names(ref), function(key)
          tags$span(field_name(response_fields, key), tags$strong(signif(ref[[key]], 4))))),
        tags$p("Disturbance is the mean absolute difference. Bias is the mean signed difference. Relative amplitude error is the difference in peaks. Each uses the selected day minus the reference."))
      else if (r$metric == "nvrd") "The table gives the integral of each daily curve in response hours."
      else "The table gives each daily peak. Choose a comparison on the card to overlay a reference day.",
      tags$p(format(r$used, big.mark = ","), " pairs \u00b7 complete 24-hour days only \u00b7 ",
        if (r$across_days) {
          trace <- r$related[[1L]]
          stamp <- function(x) format(x, "%d %b %Y %H:%M:%S", tz = r$zone)
          paste0("History from ", stamp(trace$start),
            if (length(ref) && trace$reference_start != trace$start)
              paste0(" \u00b7 Reference history from ", stamp(trace$reference_start)))
        } else "Restart at midnight"))
  })
}

# Show the same uninterrupted history as the app and then take only the
# reporting date. Row numbers identify the bounds in the prepared table.
response_example <- function(rows) {
  rows <- rows[rows$metric %in% response_metrics & is.finite(rows$value), , drop = FALSE]
  lapply(unique(rows$instance), function(id) {
    s <- rows[match(id, rows$instance), ]
    trace <- s$related[[1]]
    quote_r <- function(x) encodeString(x, quote = '"')
    series <- function(first, index, name) {
      c(sprintf("# Paired history for %s", name),
        sprintf("first <- %dL", first),
        sprintf("last <- %dL", utils::tail(index, 1)),
        "x <- series_data |> filter(Id == series_data$Id[.env$first],",
        "    Datetime >= series_data$Datetime[.env$first], Datetime <= series_data$Datetime[.env$last]) |>",
        "  arrange(Datetime)",
        "time <- x$Datetime",
        sprintf("today <- time >= series_data$Datetime[%dL]", index[1]),
        sprintf("medi <- x[[%s]]", quote_r(s$numerator)),
        sprintf("lux <- x[[%s]]", quote_r(s$denominator)),
        "stopifnot(all(is.finite(medi)), all(is.finite(lux)))",
        if (s$metric == "nvrd")
          "direct <- LightLogR::nvRD(medi, lux, time, epoch = epoch)[today]"
        else c('midnight <- lubridate::floor_date(time[1], "day")',
          "clock <- lubridate::dseconds(as.numeric(time) - as.numeric(midnight))",
          paste0(name, " <- LightLogR::nvRC(medi, lux, clock, epoch = epoch, sleep.onset = onset)[today]")))
    }
    code <- c("library(dplyr)", "series_data <- ungroup(prepared)",
      sprintf("series_data$Datetime <- lubridate::with_tz(series_data$Datetime, %s)", quote_r(s$zone)),
      sprintf("epoch <- lubridate::dseconds(%s)", s$epoch),
      if (s$metric == "nvrc")
        sprintf("onset <- lubridate::dhours(%d) + lubridate::dminutes(%d)",
          as.integer(substr(s$sleep_onset, 1, 2)), as.integer(substr(s$sleep_onset, 4, 5))),
      series(trace$first_index, s$input_index[[1]], "response"),
      if (s$metric == "nvrd") "LightLogR::nvRD_cumulative_response(direct, time[today], epoch = epoch)"
      else if (length(trace$reference)) c(
          series(trace$reference_first, trace$reference_index, "ref"),
          "LightLogR::nvRC_circadianDisturbance(response, ref)",
          "LightLogR::nvRC_circadianBias(response, ref)",
          "LightLogR::nvRC_relativeAmplitudeError(response, ref)") else "max(response)")
    tags$div(tags$p(s$label, " \u00b7 ", s$person, " \u00b7 ", s$period),
      tags$pre(tabindex = "0", tags$code(paste(code, collapse = "\n"))))
  })
}
