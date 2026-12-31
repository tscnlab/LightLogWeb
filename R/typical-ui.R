typical_controls <- function(ns) {
  when <- function(test, ...) shiny::conditionalPanel(test, ns = ns, ...)
  select <- function(id, label, options = character()) {
    shiny::selectInput(ns(id), label, options, selectize = FALSE, width = "100%")
  }
  shiny::div(class = "td-controls",
    shiny::div(class = "td-switch",
      shiny::radioButtons(ns("typical_by"), "Typical day",
        c("By participant" = "participant", "By group" = "group", "Everyone" = "everyone"), inline = TRUE)),
    when("input.typical_by === 'group'", select("typical_level", "Grouping level")),
    when("input.typical_by === 'group' && output.typical_level_set === 'yes'",
      select("typical_group", "Group member")),
    when("input.typical_by === 'participant'", select("typical_person", "Participant")),
    when("input.typical_by !== 'participant'",
      select("typical_weight", "Weighting",
        c("Equal per participant-day" = "days", "Equal per person" = "person"))),
    select("typical_coverage", "Day coverage",
      c("At least 80%" = "full", "Include partial days" = "available"))
  )
}

typical_band_controls <- function(ns) {
  t <- shiny::tags
  sizes <- function(unit, first, second, step, maximum = NA) {
    label <- if (unit == "percent") "(%)" else "(SD)"
    t$div(class = "td-sizes",
      shiny::numericInput(ns(paste0("typical_inner_", unit)), paste("Band 1", label),
        first, min = 0, max = maximum, step = step, width = "100%"),
      shiny::numericInput(ns(paste0("typical_outer_", unit)), paste("Band 2", label),
        second, min = 0, max = maximum, step = step, width = "100%"))
  }
  t$details(class = "td-settings", t$summary("Adjust bands"),
    t$div(class = "td-edit",
      shiny::selectInput(ns("typical_bands"), "Show variation as",
        c("Central percentages" = "percent", "Standard deviations" = "sd"), selectize = FALSE),
      shiny::conditionalPanel("input.typical_bands === 'percent'", ns = ns, sizes("percent", 50, 95, 1, 100)),
      shiny::conditionalPanel("input.typical_bands === 'sd'", ns = ns, sizes("SD", 1, 2, .1))),
    t$p("Bands need at least 3 contributions at each time. The narrower band is darker. Equal widths give one band."),
    shiny::conditionalPanel("input.typical_bands === 'percent'", ns = ns,
      t$p("Central 50% spans the 25th to 75th percentiles. Use 100% for the full range.")),
    shiny::conditionalPanel("input.typical_bands === 'sd'", ns = ns,
      t$p("Bands use the mean \u00b1 the selected multiple of the sample SD, even when the line shows another statistic.")))
}

typical_panel <- function(ns) {
  t <- shiny::tags
  shiny::tagList(shiny::uiOutput(ns("typical_prompt")),
  shiny::conditionalPanel("output.typical_ready === 'yes'", ns = ns,
  shiny::div(class = "vis-grid td-grid",
    t$section(class = "vis-surface",
      shiny::div(class = "td-chart-head", shiny::uiOutput(ns("typical_title")),
      shiny::div(class = "td-tools",
      shiny::div(class = "td-legend",
        shiny::div(class = "td-line",
          shiny::selectInput(ns("typical_line"), "Line",
            c("Min" = "min", "Mean" = "mean", "Median" = "median", "Max" = "max"),
            selected = "median", selectize = FALSE, width = "auto")),
        shiny::checkboxInput(ns("typical_half"), "Central 50%", TRUE, width = "auto"),
        shiny::checkboxInput(ns("typical_wide"), "Central 95%", TRUE, width = "auto"),
        shiny::uiOutput(ns("typical_gap"), inline = TRUE)),
      typical_band_controls(ns))),
      shiny::uiOutput(ns("typical_band_warning")),
      shiny::div(class = "vis-plot-frame",
        shiny::plotOutput(ns("typical_plot"), click = ns("typical_hit"), height = "100%")),
      shiny::uiOutput(ns("typical_note")),
      t$details(class = "vis-explain td-details", t$summary("Which dates count?"),
        shiny::uiOutput(ns("typical_dates")))),
    t$aside(class = "vis-surface vis-guide",
      shiny::uiOutput(ns("typical_readout")),
      shiny::conditionalPanel("output.typical_has_dates === 'yes'", ns = ns,
        shiny::selectInput(ns("typical_date"), "Inspect a contributing date", character(),
          selectize = FALSE, width = "100%"),
        shiny::actionButton(ns("typical_open"), "Open day profile",
          icon = visualization_icon("activity"), class = "btn-primary vis-next")),
      shiny::conditionalPanel("output.typical_offer === 'yes'", ns = ns,
        shiny::actionButton(ns("typical_partial"), "Include partial days", class = "btn-primary vis-next")),
      shiny::actionLink(ns("typical_timeline"), "View timeline", icon = visualization_icon("calendar3")))
  )))
}

typical_description <- function(choice) {
  if (choice$by == "participant")
    return("Darker blue means more days contributed at that time. Each day contributes one median.")
  if (choice$weight == "person")
    return("Darker blue means more participant-days. At each time, each person contributes one median across their dates, however many dates they have.")
  "Darker blue means more participant-days. Each contributes one median, so people with more days carry more weight."
}

typical_date_totals <- function(days) {
  units <- unique(days[c("person", "date")])
  valid <- unique(days[days$used, c("person", "date")])
  c(people = length(unique(valid$person)), days = nrow(valid), total = nrow(units))
}

typical_text <- function(choice) {
  paste(typical_weight(choice), typical_rule(choice), typical_spread(choice), sep = " \u00b7 ")
}

typical_table <- function(data, caption) {
  t <- shiny::tags
  scroll <- nrow(data) > 8L
  shiny::div(class = if (scroll) "vis-table-wrap td-table td-scroll" else "vis-table-wrap td-table",
    tabindex = if (scroll) "0",
    role = if (scroll) "region",
    `aria-label` = if (scroll) caption,
    t$table(class = "vis-stat-table",
      t$caption(caption, if (scroll) paste("\u00b7", nrow(data), "rows \u00b7 Scroll for more")),
      t$thead(t$tr(lapply(names(data), function(x) t$th(scope = "col", x)))),
      t$tbody(lapply(seq_len(nrow(data)), function(i) {
        t$tr(t$th(scope = "row", data[[1]][i]), lapply(data[-1], function(x) t$td(x[i])))
      }))))
}

typical_number <- function(value) {
  vapply(value, function(x) {
    if (is.finite(x)) format(signif(x, 4), trim = TRUE, big.mark = ",", scientific = FALSE)
    else "Gap"
  }, character(1), USE.NAMES = FALSE)
}

typical_counts <- function(row, by) {
  if (by == "participant") return(paste(row$days, ngettext(row$days, "date", "dates")))
  paste(row$people, ngettext(row$people, "person", "people"), "\u00b7", row$days,
    ngettext(row$days, "participant-day", "participant-days"))
}

typical_card <- function(x, choice, start, width, unit, zone) {
  whole <- is.null(start)
  row <- typical_row(x, start)
  values <- if (whole) x$whole$daily else x$daily[x$daily$bin == start, ]
  t <- shiny::tags
  title <- if (whole) t$h2("Whole day") else t$h2(paste0(visualization_clock(start), "\u2013", visualization_clock(start + width)))
  if (!row$n) return(shiny::tagList(title, t$p(class = "vis-intro", zone),
    t$h3("No contributions"),
    t$p(if (!nrow(x$daily)) "No dates qualify for this profile. Check the date window and day coverage."
      else "No eligible date has a value in this interval. Select a different time on the plot."),
    t$p(class = "vis-detail", "Grey intervals are gaps. Measured zero stays on the line.")))
  if (choice$by != "participant") {
    members <- dplyr::summarise(values, Dates = dplyr::n(), Median = typical_number(stats::median(.data$value)),
      .by = "person")
    names(members)[1] <- "Participant"
    members <- members[order(members$Participant), ]
    if (choice$weight == "days") members$Median <- NULL
    caption <- if (choice$weight == "days") "Dates per participant" else paste0("Person medians (", unit, ")")
  } else {
    values <- values[order(values$date), ]
    members <- data.frame(Date = format(values$date, "%d %b %Y"), Median = typical_number(values$value))
    caption <- paste0("Daily medians (", unit, ")")
  }
  absent <- typical_date_totals(x$days)[["days"]] - row$days
  labels <- typical_band_labels(choice)
  spread <- function(i) {
    which_band <- typical_inks(choice)[i]
    a <- row[[paste0(which_band, "_low")]]
    b <- row[[paste0(which_band, "_high")]]
    what <- labels[i]
    if (is.finite(a) && is.finite(b))
      t$div(class = "td-range", t$span(what), t$strong(paste(typical_number(a), "to", typical_number(b))))
  }
  shiny::tagList(title,
    shiny::div(role = "status", class = "vis-reading",
      t$small(paste(typical_line(choice), "\u00b7", zone)),
      t$div(class = "vis-value", typical_number(row$estimate), t$small(unit)),
      t$p(typical_counts(row, choice$by))),
    if (whole) t$p(class = "vis-detail",
      "This summary uses daily medians from the selected readings. The chart shows each interval."),
    if (absent > 0) t$p(class = "vis-detail", paste(absent, "included",
      if (choice$by != "participant") ngettext(absent, "participant-day", "participant-days") else
        ngettext(absent, "date", "dates"),
      ngettext(absent, "has", "have"), "no value in this interval.")),
    if (choice$half) spread(1),
    if (choice$wide && (!choice$half || labels[1] != labels[2])) spread(2),
    if (row$n < 3L && (choice$half || choice$wide))
      t$p(class = "vis-detail", paste0("Bands need at least 3 ", typical_unit(choice), "."),
        if (typical_unit(choice) == "people") "Each person counts once, regardless of how many dates they contribute."),
    typical_table(utils::head(members, 100), caption),
    if (nrow(members) > 100) t$p(class = "vis-detail", paste("Showing the first 100 of", nrow(members))))
}

typical_account <- function(days, choice, aligned) {
  days <- days[order(days$recording, days$date), ]
  rule <- if (choice$coverage == "full")
    "Each recording needs values in at least 80% of a full local day. Unknown sampling intervals cannot pass this check."
  else "A date needs at least one value. No minimum coverage is required."
  data <- data.frame(Recording = days$recording, Date = format(days$date, "%d %b %Y"),
    Coverage = ifelse(is.na(days$expected), "Unknown",
      paste0(format(round(days$observed / days$expected * 100, 2), trim = TRUE), "%")),
    Status = ifelse(days$used, "Included", ifelse(days$include, "No group values",
      ifelse(!days$observed, "No values", ifelse(is.na(days$expected), "Unknown timing", "Under 80%")))))
  shiny::tagList(shiny::p(rule, "Coverage uses the selected measurement before splitting into groups.",
    "It uses each recording\u2019s spacing and the local day length, including clock changes."),
    if (aligned) shiny::p("Coverage counts filled recording slots. A slower source can leave many slots empty. Choose Include partial days to see available values."),
    shiny::p("The selected line summarizes the contributions at each time. Each recording supplies its median for that interval.",
      "With equal weight per person, each person contributes their median across dates."),
    shiny::p("Whole day uses one median per recording and local date before combining recordings and applying the selected weighting.",
      "Changing the interval length only changes the chart in this view."),
    shiny::p("Each interval starts at the time shown and excludes its end. A repeated hour counts within one date.",
      "When a person has multiple recordings, their interval medians count equally within that date."),
    typical_table(utils::head(data, 100), "Recording dates in this selection"),
    if (nrow(data) > 100) shiny::p(paste("First 100 of", nrow(data), "recording dates.")))
}
