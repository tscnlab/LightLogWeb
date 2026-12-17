source("dev/summary-vision/runtime.R", local = TRUE)
source("dev/metrics-vision/fixture.R", local = TRUE)
source("dev/metrics-vision/calculation.R", local = TRUE)
source("dev/metrics-vision/results.R", local = TRUE)

metric_files <- function() {
  sort(c(list.files("R", pattern = "[.]R$", full.names = TRUE),
    list.files("inst/app", recursive = TRUE, full.names = TRUE),
    "DESCRIPTION", "NAMESPACE", "LICENSE", "_brand.yml", "renv.lock",
    "dev/summary-vision/runtime.R", iztech_file,
    file.path("dev/metrics-vision", c("app.R", "fixture.R", "calculation.R", "results.R", "workbench.css"))))
}

metric_build <- function() {
  files <- metric_files()
  hashes <- vapply(files, function(path) digest::digest(file = path, algo = "sha256"), character(1))
  hash <- digest::digest(paste(files, hashes, collapse = "\n"), algo = "sha256", serialize = FALSE)
  paste0("m12-vision-", substr(hash, 1, 12))
}

metric_select <- function(id, label, choices) {
  shiny::selectInput(id, label, choices, selectize = FALSE, width = "100%")
}

metric_help <- function() {
  # Use the same Bootstrap focus handling as Group's settings dialog.
  body <- tags$div(class = "modal-body", tabindex = "0", role = "region",
      `aria-label` = "How to read exposure metrics",
      tags$h3("What is measured?"),
      tags$p("Melanopic equivalent daylight illuminance (EDI) and photopic illuminance weight light differently. Both use lux (lx). The auxiliary channel is missing throughout this sample."),
      tags$h3("Time at or above a level"),
      tags$p("Each usable minute at or above the threshold counts once. A result of 0 min means no observed minute reached that level."),
      tags$code("duration_above_threshold()"),
      tags$h3("Light level for a duration"),
      tags$p("The highest level reached for at least the requested total time. The minutes can be spread across the period. A result of 0 lx means no positive level was reached for that much time. Too few usable minutes gives an insufficient result instead."),
      tags$code("threshold_for_duration()"),
      tags$h3("Which days count?"),
      tags$p("The Dashboard minimum applies to each person's local calendar day. The excerpt runs from noon to noon over 48 hours. The example starts at 50% so half-days qualify. The usual 80% excludes them."),
      tags$p("Measured zeros count toward coverage. Missing and masked minutes are omitted. A partial day describes observed time only. Each result is calculated on one recording. Participant totals combine all included dates without averaging."))
  tags$div(id = "methods", class = "modal mv-methods", tabindex = "-1",
    `aria-labelledby` = "help-title", `aria-hidden` = "true",
    tags$div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      tags$div(class = "modal-content",
        tags$div(class = "modal-header",
          tags$h2(id = "help-title", class = "modal-title", "How the metrics work"),
          tags$button(type = "button", class = "btn-close",
                      `data-bs-dismiss` = "modal", `aria-label` = "Close help")),
        body,
        tags$div(class = "modal-footer", tags$button(type = "button", class = "btn btn-primary",
          `data-bs-dismiss` = "modal", "Back to Metrics")))))
}

metric_controls <- function() {
  edit <- function(id, label) {
    tags$div(class = "mv-edit",
      shiny::textInput(paste0("name_", id), paste("Label", id), label, width = "100%", updateOn = "blur"),
      metric_select(paste0("group_", id), paste("Grouping", id),
        c("Applied groups" = "main", "Pool readings" = "pool")))
  }
  bslib::card(fill = FALSE, class = "mv-controls",
    bslib::card_header(tags$h2(id = "questions", tabindex = "-1", "Choose questions")),
    bslib::card_body(
      metric_select("variable", "Measurement", stats::setNames(names(measurements), paste0(measurements, " (lx)"))),
      tags$div(class = "mv-question",
        shiny::checkboxInput("times", "How long at or above each level?", TRUE),
        shiny::conditionalPanel("input.times",
          tags$div(class = "mv-pair",
            shiny::numericInput("a", "Level A (lx)", 250, min = 0, max = 1000000, step = 0.01, updateOn = "blur"),
            shiny::numericInput("b", "Level B (lx)", 1000, min = 0, max = 1000000, step = 0.01, updateOn = "blur")))),
      tags$div(class = "mv-question",
        shiny::checkboxInput("level", "What level was reached for a set time?", TRUE),
        shiny::conditionalPanel("input.level",
          tags$div(class = "mv-hours", shiny::numericInput("hours", "Target (h)", 13, min = 1, max = 24, step = 1, updateOn = "blur"),
            tags$span("Minutes can be spread across the period.")))),
      shiny::conditionalPanel("input.times || input.level",
        tags$details(tags$summary("Labels and grouping"),
          tags$p("Each result follows the applied groups unless you pool one recording across its included dates."),
          shiny::conditionalPanel("input.times", edit("A", "Level A"), edit("B", "Level B")),
          shiny::conditionalPanel("input.level", edit("C", "Target")))),
      tags$div(role = "status", shiny::uiOutput("problem")),
      tags$div(class = "mv-actions",
        bslib::input_task_button("calculate", "Calculate", label_busy = "Calculating…",
                                 icon = visualization_icon("calculator")),
        tags$a(class = "mv-jump", href = "#answers", "Jump to results"))))
}

metrics_ui <- function() {
  tags$main(class = "llw-main-shell llw-summary mv-main", id = "metrics-panel",
    tags$div(class = "sum-page-head", tags$h1("Exposure metrics"),
      tags$button(type = "button", class = "btn btn-outline-secondary sum-help-trigger",
        `data-bs-toggle` = "modal", `data-bs-target` = "#methods", `aria-haspopup` = "dialog",
        visualization_icon("info-circle"), "How it works")),
    tags$div(class = "sum-context",
      tags$strong("IZTECH · local vision"), shiny::uiOutput("context")),
    tags$div(class = "mv-layout",
      metric_controls(),
      bslib::card(class = "mv-answers", fill = FALSE,
        bslib::card_header(
          tags$div(class = "mv-result-head", tags$h2(id = "answers", tabindex = "-1", "Results"),
            shiny::conditionalPanel("output.has_run === 'yes'",
              metric_select("view", "Show results for", c("All participants" = "all")))),
          tags$div(role = "status", `aria-live` = "polite", shiny::uiOutput("status"))),
        bslib::card_body(shiny::uiOutput("comparison"),
          tags$a(class = "mv-jump", href = "#questions", "Back to questions")))),
    tags$details(class = "mv-future", tags$summary("More questions · planned"),
      tags$p("Future choices will use the same measurement, labels and grouping."),
      tags$ul(
        tags$li(tags$strong("How much light? "), "Compare dose and threshold crossings in the table or start from LightLogR’s typical metrics."),
        tags$li(tags$strong("When was light brightest? "), "See the exact clock window and check which dates support timing and stability measures."),
        tags$li(tags$strong("Which episodes occurred? "), "Inspect a list of intervals or follow a smoothed series along the recording."))))
}

metric_neighbour <- function(name, ...) {
  bslib::nav_panel(name, value = tolower(name),
    tags$main(class = "llw-main-shell llw-summary mv-main mv-neighbour",
      tags$h1(name), tags$p("Metrics vision · local example"),
      ..., shiny::actionLink(paste0("back_", tolower(name)), "Back to Metrics")))
}

metric_shell <- function(build) {
  lightlogweb_page(bslib::page_navbar(
    title = lightlogweb_wordmark(), window_title = "Exposure metrics | LightLogWeb vision",
    theme = lightlogweb_theme(), id = "workspace", selected = "metrics", fillable = FALSE,
    navbar_options = bslib::navbar_options(theme = "auto", underline = TRUE),
    header = shiny::tagList(lightlogweb_head(), lightlogweb_skip_link(),
      tags$span(id = "llw-main-content", class = "visually-hidden", tabindex = "-1", "Main content"),
      tags$link(rel = "stylesheet", href = lightlogweb_asset_url("css/summary.css")),
      shiny::includeCSS("dev/metrics-vision/workbench.css"), metric_help()),
    metric_neighbour("Dashboard",
      tags$h2("Daily coverage"), shiny::textOutput("coverage"),
      tags$p("The 48-hour excerpt includes two half-days per person. Use 50% to keep them or 80% for the usual Dashboard minimum."),
      shiny::numericInput("minimum", "Minimum recorded time per calendar day (%)", 50, 0, 100, step = 1, updateOn = "blur"),
      tags$div(role = "status", shiny::textOutput("coverage_feedback")),
      shiny::actionButton("apply_minimum", "Apply coverage rule", class = "btn-primary")),
    metric_neighbour("Prepare",
      tags$h2("Prepared recordings"), shiny::textOutput("applied"),
      tags$p("Each recording starts at its first local noon and ends 48 hours later. The empty example keeps only melanopic EDI from 100,000 to 200,000 lx."),
      metric_select("selection", "Recordings", c("All four people" = "all",
        stats::setNames(people, people), "Empty example" = "empty")),
      metric_select("grouping", "Group results by", group_choices),
      shiny::actionButton("apply", "Apply preparation", class = "btn-primary"),
      tags$div(role = "status", shiny::textOutput("prepare_feedback"))),
    metric_neighbour("Group",
      tags$h2("Applied analysis groups"), shiny::textOutput("groups"),
      tags$p("Each metric inherits this grouping. Labels and grouping in Metrics lets one calculation pool one person's recording. Plot groups are separate."),
      shiny::actionLink("edit_group", "Edit grouping in Prepare")),
    metric_neighbour("Visualize", tags$h2("Day profiles · context preview"),
      tags$p("In the full app, a result will open the person's recording on that date. The profile link is planned for integration.")),
    metric_neighbour("Summary", tags$h2("Weighted comparisons · context preview"),
      tags$p("The main app’s Summary compares group means and distributions. Use Metrics here to compare individual settings and check the observations behind each answer.")),
    bslib::nav_panel("Metrics", value = "metrics", metrics_ui()),
    bslib::nav_spacer(), bslib::nav_item(tags$div(class = "llw-mode-control",
      bslib::input_dark_mode(id = "color_mode"))),
    footer = tags$footer(class = "mv-footer",
      tags$strong("Local Metrics vision"), " · ", build, " · LightLogR 0.10.3",
      tags$br(), "48 h per person from ", tags$a(href = "https://doi.org/10.5281/zenodo.16568109",
        "Didikoglu et al. (2025), IZTECH v1.0.1"), " · CC BY 4.0")))
}

metric_draft <- function(input) {
  config <- function(id, x) metric_instance(id, input[[paste0("name_", id)]], x,
    pooled = identical(input[[paste0("group_", id)]], "pool"))
  specs <- dplyr::bind_rows(
    if (isTRUE(input$times)) config("A", input$a),
    if (isTRUE(input$times)) config("B", input$b),
    if (isTRUE(input$level)) config("C", input$hours))
  list(variable = input$variable, specs = specs)
}

metrics_vision_server <- function(initial) {
  function(input, output, session) {
    record <- shiny::reactiveVal(initial)
    basis <- shiny::reactive(metric_basis(record()))
    last <- shiny::reactiveVal(NULL)
    error <- shiny::reactiveVal(NULL)
    navigate <- function(tab) bslib::nav_select("workspace", tab)
    for (tab in c("dashboard", "prepare", "group", "visualize", "summary")) {
      local({
        key <- paste0("back_", tab)
        shiny::observeEvent(input[[key]], navigate("metrics"))
      })
    }
    shiny::observeEvent(input$to_prepare, navigate("prepare"))
    shiny::observeEvent(input$edit_group, navigate("prepare"))
    shiny::observeEvent(input$to_group, navigate("group"))
    shiny::observeEvent(input$to_coverage, navigate("dashboard"))
    shiny::observeEvent(input$apply, {
      record(apply_metric_example(record(), input$selection, input$grouping))
      navigate("metrics")
    })
    valid_minimum <- shiny::reactive({
      x <- input$minimum
      length(x) == 1 && is.finite(x) && x >= 0 && x <= 100 && x == floor(x)
    })
    shiny::observeEvent(input$apply_minimum, {
      shiny::req(valid_minimum())
      next_record <- record()
      next_record$analysis_settings$daily_coverage_percent <- summary_validate_coverage(input$minimum)
      record(next_record)
      navigate("metrics")
    })
    output$coverage <- shiny::renderText(paste0("Applied minimum for each local day: ", basis()$minimum, "%."))
    output$coverage_feedback <- shiny::renderText({
      if (!valid_minimum()) "Enter a whole percentage from 0 to 100."
      else if (input$minimum != basis()$minimum) "Apply to change the minimum used for the next calculation."
    })
    group_label <- shiny::reactive(paste(grouping_keys()[basis()$main$keys], collapse = " + "))
    record_label <- shiny::reactive({
      ids <- unique(basis()$frame$participant)
      switch(as.character(length(ids)), "0" = "No rows", "1" = ids, "4 people")
    })
    output$groups <- shiny::renderText(paste(record_label(), group_label(), basis()$source$timezone, sep = " · "))
    output$applied <- shiny::renderText(paste("Applied revision", record()$revision, "·", record_label(), "·", group_label()))
    output$prepare_feedback <- shiny::renderText({
      if (!nrow(basis()$frame)) "The current preparation has no rows. Choose a recording to return to measured data."
    })
    output$context <- shiny::renderUI({
      sep <- tags$span(`aria-hidden` = "true", "/")
      shiny::tagList(sep, tags$span(record_label(), if (nrow(basis()$frame)) " · 48 h per person"), sep,
        shiny::actionLink("to_prepare", paste("Prepared revision", basis()$revision)), sep,
        shiny::actionLink("to_group", group_label()), sep, tags$span(basis()$source$timezone), sep,
        shiny::actionLink("to_coverage", paste0("Dashboard minimum ", basis()$minimum, "%")))
    })

    draft <- shiny::reactive({
      shiny::req(input$variable, !is.null(input$name_A), !is.null(input$name_B), !is.null(input$name_C))
      metric_draft(input)
    })
    problem <- shiny::reactive(metric_validation(basis(), draft()$variable, draft()$specs))
    output$problem <- shiny::renderUI({
      if (!is.null(problem())) return(tags$p(class = "mv-warning", problem()))
      if (draft()$variable == "AMB.LIGHT") return(tags$p(class = "mv-warning",
        "This channel has no readings. Choose another measurement or calculate to see the affected dates."))
      if (any(draft()$specs$pooled) && length(unique(basis()$frame$participant)) > 1)
        tags$p(class = "mv-warning", "Pooled results need one recording. Choose one person in Prepare or use applied groups.")
    })
    shiny::observeEvent(input$calculate, {
      shiny::req(is.null(problem()))
      start <- proc.time()[["elapsed"]]
      request <- draft()
      result <- tryCatch(run_metrics(basis(), request$variable, request$specs), error = identity)
      if (inherits(result, "error")) {
        error(paste("Calculation failed.", conditionMessage(result), "Check preparation and try again."))
        return()
      }
      error(NULL)
      result$elapsed <- proc.time()[["elapsed"]] - start
      result$number <- if (is.null(last())) 1L else last()$number + 1L
      ids <- sort(unique(basis()$frame$participant))
      choices <- c("All participants" = "all", stats::setNames(ids, ids))
      chosen <- if (length(input$view) && input$view %in% choices) input$view else "all"
      shiny::updateSelectInput(session, "view", choices = choices, selected = chosen)
      last(result)
    })
    output$has_run <- shiny::renderText({
      if (!is.null(last()) && any(!last()$specs$pooled) && length(unique(last()$coverage$Id)) > 1L) "yes" else "no"
    })
    shiny::outputOptions(output, "has_run", suspendWhenHidden = FALSE)
    output$status <- shiny::renderUI({
      run <- last()
      if (!is.null(problem())) return(tags$p(class = "mv-warning",
        if (is.null(run)) "No calculation yet. " else
          paste0("Showing calculation ", run$number, " with its original settings. "),
        problem()))
      if (!is.null(error())) return(tags$p(class = "mv-warning", error(),
        if (!is.null(run)) " The table still shows the previous calculation."))
      if (is.null(run)) return(tags$span("Choose your settings, then calculate."))
      changed <- run$revision != basis()$revision || run$minimum != basis()$minimum ||
        !identical(run$specs, draft()$specs) || run$variable != draft()$variable
      if (changed) return(tags$p(class = "mv-warning",
        "Settings changed. These are the last calculated results. Calculate again to update them."))
      tags$span(sprintf("Calculation %d · %.2f s", run$number, run$elapsed))
    })
    output$comparison <- shiny::renderUI({
      if (is.null(last())) return(tags$div(class = "mv-ready",
        tags$h3("Compare light exposure"),
        tags$p("See the same period at two thresholds, then check the light level reached for a chosen number of hours."),
        tags$p("The 48-hour excerpt gives each person one complete day and two half-days. The Dashboard rule determines which dates count. Each question also needs enough usable minutes.")))
      run <- last()
      filter <- if (length(input$view) && input$view %in% run$coverage$Id) input$view else "all"
      metric_results(run, filter)
    })
  }
}

metrics_vision_app <- function() {
  initial <- metric_record()
  shiny::shinyApp(metric_shell(metric_build()), metrics_vision_server(initial))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  port <- if (length(args)) as.integer(args[1]) else 7630L
  cat("Metrics vision", metric_build(), "PID", Sys.getpid(), "port", port, "root", getwd(), "\n")
  shiny::runApp(metrics_vision_app(), host = "127.0.0.1", port = port, launch.browser = FALSE)
}
