source("dev/summary-vision/runtime.R", local = TRUE)
source("dev/summary-vision/fixture.R", local = TRUE)
source("dev/summary-vision/summary.R", local = TRUE)
source("dev/summary-vision/views.R", local = TRUE)
source("dev/summary-vision/display.R", local = TRUE)
source("dev/summary-vision/build-id.R", local = TRUE)

summary_panel <- function() {
  tags$section(class = "sv-main", `aria-labelledby` = "summary-title",
    tags$div(class = "sv-kicker", "MeLiDos IZTECH · light glasses"),
    tags$h1(id = "summary-title", "Exposure summary"),
    tags$p(shiny::textOutput("question", inline = TRUE)),
    tags$div(class = "sv-controls",
      shiny::selectInput("measure", "Measurement",
        stats::setNames(names(measure_labels), paste0(measure_labels, " (lx)")), selectize = FALSE),
      shiny::selectInput("person", "Participants",
        c("All six participants" = "all", stats::setNames(vision_ids, short_id(vision_ids))), selectize = FALSE),
      shiny::selectInput("focus", "Focus metric",
        stats::setNames(names(focus_labels), focus_labels), selectize = FALSE)),
    tags$div(class = "sv-context", shiny::textOutput("basis_text", inline = TRUE),
      shiny::actionLink("review_prepare", "Review preparation")),
    tags$div(class = "sv-results",
      tags$section(class = "sv-card", `aria-labelledby` = "result-title",
        tags$h2(id = "result-title", "Mean daily exposure"),
        tags$p(class = "sv-sub", role = "status", shiny::textOutput("counts", inline = TRUE)),
        shiny::selectInput("weight", "Average weighting",
          c("Equal group weight" = "groups", "Equal participant-day weight" = "days"), selectize = FALSE),
        tags$p(class = "sv-explainer", shiny::textOutput("weight_explanation", inline = TRUE)),
        shiny::uiOutput("group_table"),
        tags$div(class = "sv-rule", shiny::textOutput("coverage_rule", inline = TRUE))),
      tags$section(class = "sv-card", `aria-labelledby` = "chart-title",
        tags$h2(id = "chart-title", "Distribution of daily values"),
        tags$p(class = "sv-sub", shiny::textOutput("chart_caption", inline = TRUE)),
        shiny::selectInput("chart", "Plot type",
          c("Dots by participant" = "dots", "Histogram, all days" = "hist",
            "Histogram by group" = "hist_groups"), selectize = FALSE),
        shiny::uiOutput("chart_area"),
        tags$div(class = "sv-rule", shiny::textOutput("metric_caption", inline = TRUE)))),
    tags$details(class = "sv-details", id = "methods",
      tags$summary("How the summary is calculated"),
      tags$p(shiny::textOutput("metric_method", inline = TRUE)),
      tags$p("Coverage uses the selected measurement and the full calendar day in the applied time zone. Recorded zeros count. Missing readings and time outside the recording count toward the missing allowance. Eligible partial days contribute their recorded exposure."),
      tags$p("Zero is a measured result. Excluded means the day missed the coverage rule. Unavailable means a value could not be calculated. Only available values on included days enter the averages and plot."),
      tags$p("Melanopic equivalent daylight illuminance (EDI) and photopic illuminance are both expressed in lux (lx). They weight the spectrum differently.")))
}

prepare_panel <- function() {
  tags$section(class = "sv-main sv-prep", `aria-labelledby` = "prepare-title",
    tags$div(class = "sv-kicker", "MeLiDos IZTECH · light glasses"),
    tags$h1(id = "prepare-title", "Prepare and group"),
    tags$p("Choose the groups and calendar-day boundaries for the summary."),
    tags$div(class = "sv-card",
      tags$h2("Analysis grouping"), tags$p(class = "sv-sub", shiny::textOutput("applied_text", inline = TRUE)),
      tags$div(class = "sv-prepare-grid",
        shiny::selectInput("group", "Group results by",
          stats::setNames(names(group_labels), group_labels), selectize = FALSE),
        shiny::selectInput("zone", "Calendar day boundaries",
          c("Europe/Istanbul · recording time" = source_zone, "UTC" = "UTC"), selectize = FALSE)),
      tags$p(class = "sv-sub", "UTC moves the first three recorded hours to the previous calendar date. Each reading keeps its original instant."),
      tags$p(role = "status", shiny::textOutput("draft_text", inline = TRUE)),
      shiny::actionButton("apply", "Apply and open Summary", class = "btn-primary")),
    tags$div(class = "sv-card",
      tags$h2("Prepared recordings"),
      tags$p("Six participants and all their one-minute light-glasses recordings. Sex comes from the same study’s participant metadata."),
      shiny::uiOutput("files"),
      tags$p(class = "sv-rule", "Didikoglu, Akgun, Aydin, Kayar, Zauner and Spitschan (2025). Personal light exposure dataset for Izmir, Türkiye, v1.0.1. ",
        tags$a(href = "https://doi.org/10.5281/zenodo.16568109", "Dataset record"), " · ",
        tags$a(href = "https://creativecommons.org/licenses/by/4.0/", "CC BY 4.0"))))
}

summary_vision_app <- function(record = vision_record(), book = read_vision_previews(record)) {
  build <- vision_build()
  initial_basis <- vision_basis(record)
  source_files <- dataset_raw_data(record) |>
    dplyr::summarise(first = min(lubridate::as_date(Datetime)), last = max(lubridate::as_date(Datetime)),
      rows = dplyr::n(), .by = c(Id, sex))
  ui <- shiny::fluidPage(title = "Summary · LightLogWeb", theme = lightlogweb_theme(),
    lightlogweb_head(), shiny::includeCSS(file.path(vision_dir, "summary.css")),
    tags$div(class = "sv-shell",
      tags$header(class = "sv-mast", lightlogweb_wordmark(), tags$small("Local development · Summary vision")),
      bslib::navset_underline(id = "workspace", selected = "summary",
        bslib::nav_panel("Prepare and group", value = "prepare", prepare_panel()),
        bslib::nav_panel("Summary", value = "summary", summary_panel())),
      tags$footer(class = "sv-footer", paste("Local fixture preview · LightLogR 0.10.3 ·", build))))

  server <- function(input, output, session) {
    applied <- shiny::reactiveVal(record)
    basis <- shiny::reactiveVal(initial_basis)
    members <- shiny::reactive({
      shiny::req(input$person)
      if (input$person == "all") source_files else dplyr::filter(source_files, Id == input$person)
    })
    by_sex <- shiny::reactive("category" %in% basis()$grouping$keys)
    applied_group <- shiny::reactive(if (by_sex()) "sex" else "person")
    view <- shiny::reactive({
      shiny::req(input$measure, input$focus, input$weight)
      vision_view(book, basis(), input$measure, input$focus, members()$Id, input$weight)
    })
    context <- shiny::reactive(paste0("Prepared revision ", basis()$revision,
      " · Grouped by ", tolower(group_labels[[applied_group()]]), " · ", basis()$grouping$timezone))
    output$basis_text <- shiny::renderText(paste(context(), "All recorded dates", sep = " · "))
    output$applied_text <- shiny::renderText(context())
    output$draft_text <- shiny::renderText({
      if (identical(input$group, applied_group()) && identical(input$zone, basis()$grouping$timezone))
        "These settings are applied." else "Draft changes. Summary still uses the applied settings."
    })
    shiny::observeEvent(input$review_prepare, bslib::nav_select("workspace", "prepare"))
    shiny::observeEvent(input$apply, {
      shiny::req(input$group, input$zone)
      if (!identical(input$group, applied_group()) || !identical(input$zone, basis()$grouping$timezone)) {
        candidate <- apply_vision_group(applied(), input$group, input$zone)
        next_basis <- vision_basis(candidate)
        stopifnot(identical(next_basis$input_key, book$input_key))
        applied(candidate)
        basis(next_basis)
      }
      bslib::nav_select("workspace", "summary")
    })
    output$files <- shiny::renderUI({
      rows <- lapply(seq_len(nrow(source_files)), function(i) {
        f <- source_files[i, ]
        tags$tr(tags$th(scope = "row", f$Id), tags$td(f$sex),
          tags$td(date_range_label(f$first, f$last)), tags$td(format(f$rows, big.mark = ",")))
      })
      table_tag(c("Participant", "Study sex", "Local recording dates", "Readings"), rows, "Prepared source recordings")
    })

    output$question <- shiny::renderText(paste0(view()$metric, " · ", view()$label, " across all recorded dates"))
    output$counts <- shiny::renderText(coverage_caption(view()))
    output$coverage_rule <- shiny::renderText(paste0("A day contributes when at least ",
      round(100 * (1 - view()$threshold_missing)), "% of its calendar hours have a reading."))
    output$weight_explanation <- shiny::renderText({
      if (view()$weighting == "days") "Every included participant-day counts once in each average."
      else if (by_sex()) "Each sex group counts equally overall. Within a group, each participant counts equally."
      else "Each participant counts equally overall. Within a participant, each included day counts equally."
    })
    output$metric_method <- shiny::renderText(if (view()$focus == "dose")
      "Daily light dose adds each recorded illuminance multiplied by the time it represents, in lux-hours (lx·h)." else
      paste0("LightLogR counts recorded minutes for the selected threshold. ", view()$metric, " includes readings exactly at the threshold."))
    # Keep disclosure elements mounted when a metric, weighting or plot changes.
    output$group_table <- shiny::renderUI(hierarchy_table(members(), by_sex()))
    register_row <- function(key, kind, label = key) {
      force(key)
      force(kind)
      force(label)
      row <- shiny::reactive({
        v <- view()
        x <- switch(kind, overall = v$overall, sex = dplyr::filter(v$groups, sex == label),
                    person = dplyr::filter(v$persons, Id == label))
        shiny::req(nrow(x) == 1L)
        x
      })
      output[[paste0("value_", key)]] <- shiny::renderUI(metric_cell(row(), view()))
      output[[paste0("cover_", key)]] <- shiny::renderUI(coverage_cell(row()))
      output[[paste0("label_", key)]] <- shiny::renderUI({
        x <- row()
        desc <- switch(kind, overall = if (by_sex()) paste(count_label(x$used_groups, "sex group"),
          count_label(x$used_people, "participant"), sep = " · ") else count_label(x$used_people, "participant"),
          sex = count_label(x$used_people, "participant"), person = date_range_label(x$first, x$last))
        tags$small(desc)
      })
      if (kind == "person") output[[paste0("daily_", key)]] <- shiny::renderUI(daily_table(view(), label))
    }
    register_row("overall", "overall")
    for (sex in unique(source_files$sex)) register_row(paste0("sex_", tolower(sex)), "sex", sex)
    for (id in source_files$Id) register_row(short_id(id), "person", id)

    output$chart_caption <- shiny::renderText(plot_caption(view(), shiny::req(input$chart)))
    output$metric_caption <- shiny::renderText(paste(view()$label, view()$metric, view()$zone, sep = " · "))
    plot_layout <- shiny::reactive({
      has_days <- any(view()$days$status == "Included")
      panels <- if (identical(input$chart, "hist_groups")) nrow(view()$groups) else 1L
      list(has_days = has_days, height = max(255L, panels * 83L + 65L))
    })
    output$chart_area <- shiny::renderUI({
      layout <- plot_layout()
      if (layout$has_days) shiny::plotOutput("distribution", height = paste0(layout$height, "px"))
      else tags$p(class = "sv-banner", "No eligible days to plot. Select all participants or review the applied time zone.")
    })
    output$distribution <- shiny::renderPlot({
      shiny::req(plot_layout()$has_days)
      daily_plot(view(), shiny::req(input$chart))
    }, alt = shiny::reactive(plot_description(view(), shiny::req(input$chart))), res = 96)
  }
  shiny::shinyApp(ui, server)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  port <- if (length(args)) as.integer(args[[1]]) else 7594L
  shiny::runApp(summary_vision_app(), host = "127.0.0.1", port = port, launch.browser = FALSE)
}
