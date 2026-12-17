source("dev/summary-vision/runtime.R", local = TRUE)
source("dev/metrics-vision/fixture.R", local = TRUE)
source("dev/metrics-vision/calculation.R", local = TRUE)
source("dev/metrics-cards/registry.R", local = TRUE)
source("dev/metrics-cards/events.R", local = TRUE)
source("dev/metrics-cards/calculation.R", local = TRUE)
source("dev/metrics-cards/cards.R", local = TRUE)
source("dev/metrics-cards/results.R", local = TRUE)

source("dev/metrics-cards/tasks.R", local = TRUE)
source("dev/metrics-cards/charts.R", local = TRUE)
source("dev/metrics-cards/timeline.R", local = TRUE)

metric_files <- function() {
  sort(c(list.files("R", pattern = "[.]R$", full.names = TRUE),
    list.files("inst/app", recursive = TRUE, full.names = TRUE),
    "DESCRIPTION", "NAMESPACE", "LICENSE", "_brand.yml", "renv.lock",
    "dev/summary-vision/runtime.R", iztech_file,
    file.path("dev/metrics-vision", c("fixture.R", "calculation.R", "workbench.css")),
    file.path("dev/metrics-cards", c("app.R", "cards.R", "calculation.R", "results.R", "registry.R",
      "tasks.R", "charts.R", "cards.css", "events.R", "timeline.R", "timeline.css"))))
}

metric_build <- function() {
  files <- metric_files()
  hashes <- vapply(files, function(path) digest::digest(file = path, algo = "sha256"), character(1))
  hash <- digest::digest(paste(files, hashes, collapse = "\n"), algo = "sha256", serialize = FALSE)
  paste0("m12-episodes-", substr(hash, 1, 12))
}

metric_help <- function() {
  # Use the same Bootstrap focus handling as Group's settings dialog.
  body <- tags$div(class = "modal-body", tabindex = "0", role = "region",
      `aria-label` = "How to read exposure metrics",
      tags$h3("Shared settings and individual cards"),
      tags$p("Each card makes a result column or a time series. Add a type again to compare settings. Open Settings to change the comparison, name, measurement or grouping for one card."),
      tags$h3("Episodes, pulses, crossings and smoothed light"),
      tags$p("Timeline compares up to three saved cards on the same clock. A light episode starts half a minute before its first qualifying reading and ends half a minute after its last. The table counts the intervals, including groups with none."),
      tags$p("Pulse minutes come from LightLogR’s sample indices. Its interruption rules can join short breaks. Start and end are the first and last included timestamps. Pulse means weight pulses equally. Total duration uses the rounded mean in seconds multiplied by the count."),
      tags$p("Smoothed light uses an exponential moving average (EMA) at every minute. It starts from zero at the beginning of each group. Only complete consecutive days qualify."),
      tags$p("LightLogR counts threshold crossings. Timeline marks the first reading on the new side of the threshold. Up means the reading reached or exceeded the threshold. Down means the reading fell below it."),
      tags$p("With Participant in Prepare, choose ⇥ Continue across days in a timeline card’s Settings to carry its calculation through midnight. An applied local date keeps calculations separate. You can compare either calculation day by day. Focus a continuous card to see the whole recording."),
      tags$p("Choose Bright or dark window under Timing to start with the midpoint, or under Level to start with the mean. You can also choose the first or last minute in Settings. Barroso metrics offer a level, a duration or a measure of variation."),
      tags$p("Calculate works on all prepared participants. It reuses unchanged results from your last calculation, even if you rename a card. Changes to the prepared data, applied groups or coverage rule require fresh results. Changing the view uses the saved results."),
      tags$h3("What is measured?"),
      tags$p("Melanopic equivalent daylight illuminance (EDI) and photopic illuminance weight light differently. Both use lux (lx). The auxiliary channel is missing throughout this sample."),
      tags$h3("Grouping and result names"),
      tags$p("Metric-specific default adds a local date for daily metrics and removes the date for multi-day rhythms. Strict uses the applied groups exactly. Pool everything combines eligible observations. Pooled minutes are person-minutes. A metric that needs a single timeline cannot mix people."),
      tags$p("Names follow the settings until you type your own in Settings. Clear the name to restore automatic naming. TAT means time at or above a threshold, TBT time at or below. FLiT, MLiT and LLiT give the first, mean and last qualifying times."),
      tags$h3("Time by light level"),
      tags$p("Count minutes at or above, at or below, or between two levels. Between includes the lower level and excludes the upper. A result of 0 min means no observed minute met the condition."),
      tags$code("duration_above_threshold()"),
      tags$h3("Light level for a duration"),
      tags$p("At or above gives the highest level reached for the requested total time. At or below gives the lowest threshold that covers that much time. Qualifying minutes can be spread across the period. The target is in person-hours when combining people."),
      tags$code("threshold_for_duration()"),
      tags$h3("Timing, crossings and dose"),
      tags$p("Half-dose time is the minute closest to half the day’s cumulative exposure. Light-weighted time is the average timestamp weighted by light level. Both need positive exposure. The longest spell counts consecutive qualifying minutes and cannot cross a gap."),
      tags$h3("Bright and dark windows"),
      tags$p("M10 finds the brightest 10 hours. L5 finds the darkest 5 hours. Change the length on the card. Settings choose which field to compare. The times shown are the first and last included minutes. LightLogR chooses the first window in a tie and uses the earlier central minute."),
      tags$p("On the log scale, LightLogR averages log10(lux + 0.1) and the displayed mean is converted back to lux. Wrap (↻) lets a window run from the end of one date back to the start of that same date."),
      tags$h3("Rhythms and coverage"),
      tags$p("Stability compares the daily pattern with the whole recording. Variability compares changes between adjacent hours with variation across all hours. The workbench requires varying hourly means and at least two consecutive complete days per person. It never joins across excluded days."),
      tags$p("Half-dose time, light-weighted time, windows and Barroso metrics use one complete local day. For rhythms, an included partial day blocks the index. Try a 100% Dashboard minimum to exclude incomplete dates, then calculate again. A package warning remains with its affected result."),
      tags$h3("Typical metrics"),
      tags$p("The 15 editable results match the settings in LightLogR 0.10.3 summary_metrics(). The table keeps individual values. Daily means give equal weight to people by default. Choose Equal per daily result for the package’s daily weighting."),
      tags$p("The preset keeps Dashboard coverage. The package default is 80%. These cards also check for complete windows and gaps, so some results may be unavailable even when the package returns an estimate."),
      tags$h3("Threshold times and changes"),
      tags$p("Choose First, Mean or Last in the timing card’s Settings. Mean uses every qualifying timestamp, rounded to the nearest second. Across dates it averages positions along the recording timeline."),
      tags$p("A crossing is a change from below a threshold to at or above it, or the reverse. Dose adds up exposure in lux-hours. This example checks for consecutive minutes before counting crossings or adding dose."),
      tags$h3("Disparity and recorded time"),
      tags$p("Disparity compares adjacent log levels with a one-lux offset. Recorded time counts eligible readings at their dominant one-minute interval. Coverage is still checked against the whole calendar day."),
      tags$h3("Exploring saved results"),
      tags$p("Select a calculated card to focus its column. Select up to three with the same measurement and groups, in the order you want. Follow a coloured column heading back to its card. Select a card again to remove its column or choose Overview to see all results."),
      tags$p("Open Overall to see people or dates. Open a person to see their dates and any omissions. For a recording metric such as stability, Overall averages the individual results. The charts always use the original results."),
      tags$p("Daily results count once within a person. All summary rows use a circular mean for local times so times close to midnight stay close together. Opposite times can cancel out. A mean window level averages the daily levels. The bands show the actual windows on each date."),
      tags$p("Overall uses equal weight per person by default. Choose Equal per daily result to count every available daily value once. A person with six values then contributes twice as much as someone with three. Each metric uses its own available days."),
      tags$p("For clock times, Equal per person first finds each person’s circular mean and then averages those directions. Equal per daily result uses all daily times directly. Even with equal numbers of days the spread of times can differ between people. Small differences can round to the same minute."),
      tags$p("A duration bar shows the value beside it. Bars in the same unit share a scale based on the largest duration in the saved calculation. The scale stays fixed when you filter or change the means."),
      tags$p("Distribution shows the values from one card. Scatterplot pairs different cards only when the groups and included dates agree. Repeated dates for one person are separate observations. Partial windows stay marked. The participant filter never recalculates a pooled result."),
      tags$p("Pearson’s r describes the direction and strength of the linear relationship. R² gives the share of variation in Y explained by a straight line fitted to X. The optional line uses least squares with an intercept. Each displayed pair counts once, even when points overlap. These are descriptive results and can reflect differences in recorded time."),
      tags$p("The scatterplot needs at least three pairs with variation on both axes to show these statistics. Clock times wrap at midnight, so they are shown without a linear fit."),
      tags$h3("Melanopic daylight efficacy ratio (MDER)"),
      tags$p("Divide melanopic EDI by photopic illuminance for the same minute. Both must be in lux. Photopic zero counts toward recording coverage but has no ratio. The card shows the median of the defined ratios, with one-minute values available below."),
      tags$p("The ratio uses R arithmetic following ",
        tags$a(href = "https://files.cie.co.at/CIE_TN_015_2023.pdf#page=13", target = "_blank",
          rel = "noopener noreferrer", "CIE TN 015:2023, Table 2"), ". LightLogR 0.10.3 supplies the other calculations."),
      tags$h3("Which days count?"),
      tags$p("For the partial-day example only, we shortened the first and last days of S002, S003 and S005 to illustrate the coverage rule. The original recordings are unchanged. At 80%, 19 h 12 min qualifies on these 24-hour dates. Eligible partial days count once by default, using only the observed minutes."),
      tags$p("Use complete days only for means excludes partial days from daily averages for people and groups. You can still inspect every date. Recording metrics and chart filters stay separate."),
      tags$p("A partial date has less than a full local day of recorded data. In the 48-hour example the first and last dates each have 12 of 24 hours. They meet the 50% Dashboard minimum for inclusion. The usual 80% excludes them. A metric that needs 13 hours still cannot use a 12-hour date."),
      tags$p("Measured zeros count toward coverage. Missing and masked minutes are omitted. A partial day describes observed time only. Participant totals combine all included dates. Pooled ratios give each defined minute one contribution."))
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


metrics_ui <- function(set = "starter") {
  starting <- starter_cards(set)
  tags$main(class = "llw-main-shell llw-summary mv-main mc-main", id = "metrics-panel",
    tags$div(class = "sum-page-head", tags$h1("Exposure metrics"),
      tags$button(type = "button", class = "btn btn-outline-secondary sum-help-trigger",
        `data-bs-toggle` = "modal", `data-bs-target` = "#methods", `aria-haspopup` = "dialog",
        visualization_icon("info-circle"), "How it works")),
    tags$div(class = "sum-context",
      tags$strong("IZTECH · Episodes & series"), shiny::uiOutput("context")),
    card_library(set),
    tags$div(class = "mv-layout",
      tags$section(class = "mc-left", `aria-labelledby` = "selected",
        tags$div(class = "mc-bar",
          tags$h2(id = "selected", tabindex = "-1", "Selected metrics", shiny::textOutput("count", inline = TRUE)),
          bslib::input_task_button("calculate", "Calculate", label_busy = "Calculating…",
            icon = visualization_icon("calculator"))),
        shiny::uiOutput("quick_results", class = "mc-quick"),
        tags$div(class = "mc-shared",
          card_select("variable", "Shared measurement", variable_choices),
          card_select("shared_group", "Shared grouping", group_options)),
        tags$div(class = "mc-feedback", role = "status",
          shiny::textOutput("notice", inline = TRUE), shiny::uiOutput("problem")),
        shiny::conditionalPanel("output.completed === 'yes'",
          tags$div(class = "mc-focus-help", shiny::textOutput("focus_help", inline = TRUE),
            shiny::conditionalPanel("output.focused === 'yes'", shiny::actionLink("clear_focus", "Overview")))),
        tags$div(id = "card-list", lapply(starting, card_controls), card_slot(length(starting) + 1L)),
        tags$div(class = "mc-links",
          tags$button(type = "button", class = "btn btn-outline-secondary mc-add",
            `data-bs-toggle` = "modal", `data-bs-target` = "#metric-picker", `aria-haspopup` = "dialog",
            visualization_icon("plus-lg"), "Add a metric"),
          tags$a(class = "mv-jump", href = "#answers", "Jump to results"))),
      bslib::card(class = "mv-answers", fill = FALSE,
        bslib::card_header(
          tags$div(class = "mv-result-head", tags$h2(id = "answers", tabindex = "-1", "Results"),
            tags$a(class = "mv-jump", href = "#selected", "Back to cards"),
            shiny::conditionalPanel("output.has_run === 'yes'",
              card_select("view", "Show results for", c("All participants" = "all")))),
          tags$div(role = "status", `aria-live` = "polite", shiny::uiOutput("status"))),
        bslib::card_body(
          shiny::conditionalPanel("output.completed === 'yes'",
            metric_chart_ui("explore", table_control = shiny::conditionalPanel(
              "output.mean_controls === 'both' || output.mean_controls === 'complete'",
              shiny::checkboxInput("complete_means", "Use complete days only for means", FALSE, width = "auto")))),
          shiny::conditionalPanel("input['explore-mode'] === 'table' || input['explore-mode'] === 'timeline'",
            shiny::conditionalPanel("output.focused === 'yes'",
              tags$div(class = "mc-focus-help", role = "status", shiny::textOutput("focus_names", inline = TRUE),
                shiny::actionLink("overview", "Show overview")))),
          shiny::conditionalPanel("input['explore-mode'] === 'timeline'", timeline_ui("timeline")),
          shiny::conditionalPanel("!input['explore-mode'] || input['explore-mode'] === 'table'",
            shiny::conditionalPanel("output.many_cards === 'yes' && output.focused !== 'yes'",
              tags$div(class = "mc-columns", card_select("columns", "Table columns", character()),
                shiny::textOutput("column_names"))),
            shiny::conditionalPanel("output.mean_controls === 'both' || output.mean_controls === 'weight'",
              tags$div(class = "mc-weight",
                shiny::radioButtons("mean_weight", "Overall mean",
                  c("Equal per person" = "groups", "Equal per daily result" = "days"),
                  selected = "groups", inline = TRUE))),
            shiny::uiOutput("comparison")),
          tags$a(class = "mv-jump", href = "#selected", "Back to selected metrics")))),
    tags$details(class = "mv-future", tags$summary("About these categories"),
      tags$p("The six light characteristics follow ", tags$a(href = "https://doi.org/10.1177/14771535231170500",
        target = "_blank", rel = "noopener noreferrer", "Hartmeyer and Andersen (2024)"),
        ". Dynamics describes how light changes over time, History covers cumulative exposure and Spectrum describes spectral composition. A metric can appear under several tabs. The starting result follows the tab you choose."),
      tags$p("This local example uses one recording per person. It does not align separate devices.")))
}

metric_neighbour <- function(name, ...) {
  bslib::nav_panel(name, value = tolower(name),
    tags$main(class = "llw-main-shell llw-summary mv-main mv-neighbour",
      tags$h1(name), tags$p("Metrics · local example"),
      ..., shiny::actionLink(paste0("back_", tolower(name)), "Back to Metrics")))
}

metric_shell <- function(build, set = "starter") {
  lightlogweb_page(bslib::page_navbar(
    title = lightlogweb_wordmark(), window_title = "Metric cards | LightLogWeb · Slice 4",
    theme = lightlogweb_theme(), id = "workspace", selected = "metrics", fillable = FALSE,
    navbar_options = bslib::navbar_options(theme = "auto", underline = TRUE),
    header = shiny::tagList(lightlogweb_head(), lightlogweb_skip_link(),
      tags$span(id = "llw-main-content", class = "visually-hidden", tabindex = "-1", "Main content"),
      tags$link(rel = "stylesheet", href = lightlogweb_asset_url("css/summary.css")),
      shiny::includeCSS("dev/metrics-vision/workbench.css"),
      card_palette_css(), shiny::includeCSS("dev/metrics-cards/cards.css"), shiny::includeCSS("dev/metrics-cards/timeline.css"),
      metric_help(), card_picker(), preset_picker()),
    metric_neighbour("Dashboard",
      tags$h2("Daily coverage"), shiny::textOutput("coverage"),
      shiny::textOutput("sample_coverage"),
      shiny::numericInput("minimum", "Minimum recorded time per calendar day (%)", 50, 0, 100, step = 1, updateOn = "blur"),
      tags$div(role = "status", shiny::textOutput("coverage_feedback")),
      shiny::actionButton("apply_minimum", "Apply coverage rule", class = "btn-primary")),
    metric_neighbour("Prepare",
      tags$h2("Prepared recordings"), shiny::textOutput("applied"),
      shiny::textOutput("sample_window"),
      tags$p("The empty example keeps only melanopic EDI from 100,000 to 200,000 lx."),
      card_select("selection", "Recordings", c("All participants" = "all")),
      card_select("grouping", "Group results by", group_choices),
      shiny::actionButton("apply", "Apply preparation", class = "btn-primary"),
      tags$div(role = "status", shiny::textOutput("prepare_feedback"))),
    metric_neighbour("Group",
      tags$h2("Applied analysis groups"), shiny::textOutput("groups"),
      tags$p("Metric-specific default adds local date for daily metrics and removes it for multi-day rhythms. Applied groups (strict) keeps this grouping. Pool everything combines eligible observations. Individual cards can override the shared setting. Plot groups are separate."),
      shiny::actionLink("edit_group", "Edit grouping in Prepare")),
    metric_neighbour("Visualize", tags$h2("Day profiles · context preview"),
      tags$p("In the full app, a result will open the person's recording on that date. The profile link is planned for integration.")),
    metric_neighbour("Summary", tags$h2("Weighted comparisons · context preview"),
      tags$p("The main app’s Summary compares group means and distributions. Use Metrics here to compare individual settings and check the observations behind each answer.")),
    bslib::nav_panel("Metrics", value = "metrics", metrics_ui(set)),
    bslib::nav_spacer(), bslib::nav_item(tags$div(class = "llw-mode-control",
      bslib::input_dark_mode(id = "color_mode"))),
    footer = tags$footer(class = "mv-footer",
      tags$strong("Metrics · Slice 4 showcase"), " · ", build, " · LightLogR 0.10.3",
      tags$br(), "One-minute recordings from ", tags$a(href = "https://doi.org/10.5281/zenodo.16568109",
        "Didikoglu et al. (2025), IZTECH v1.0.1"), " · CC BY 4.0")))
}

metrics_cards_server <- function(initial, workers = 1L, set = "starter") {
  starting <- starter_cards(set)
  function(input, output, session) {
    sample <- initial$source_manifest$details
    ids <- sample$participants
    six_days <- isTRUE(sample$six_days)
    partial <- !is.null(sample$cuts)
    if (set %in% c("timing", "episodes")) shiny::updateSelectInput(session, "view",
      choices = c("All participants" = "all", stats::setNames(ids, ids)), selected = ids[1])
    shiny::updateNumericInput(session, "minimum", value = summary_coverage_minimum(initial))
    if (!day_grouped(grouping_applied_spec(initial)))
      shiny::updateSelectInput(session, "grouping", selected = "person")
    shiny::updateSelectInput(session, "selection", choices = c("All participants" = "all",
      stats::setNames(ids, ids), "Empty example" = "empty"))
    output$sample_window <- shiny::renderText(sample$selection)
    output$sample_coverage <- shiny::renderText(if (partial)
      paste(sample$selection, "At 80%, at least 19 h 12 min of a 24-hour date must be recorded.") else if (six_days)
      "All six days per person have complete melanopic EDI and photopic illuminance recordings." else
      "The 48-hour excerpt includes two half-days per person. Use 50% to keep them or 80% for the usual Dashboard minimum.")
    record <- shiny::reactiveVal(initial)
    basis <- shiny::reactive(metric_basis(record()))
    output$preset_coverage <- shiny::renderText(paste0("Dashboard minimum ", basis()$minimum,
      "%. LightLogR defaults to 80%. The workbench also checks for continuous recordings and complete windows."))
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
      switch(as.character(length(ids)), "0" = "No rows", "1" = ids, paste(length(ids), "people"))
    })
    output$groups <- shiny::renderText(paste(record_label(), group_label(), basis()$source$timezone, sep = " · "))
    output$applied <- shiny::renderText(paste("Applied revision", record()$revision, "·", record_label(), "·", group_label()))
    output$prepare_feedback <- shiny::renderText({
      if (!nrow(basis()$frame)) "The current preparation has no rows. Choose a recording to return to measured data."
    })
    output$context <- shiny::renderUI({
      sep <- tags$span(`aria-hidden` = "true", "/")
      window <- if (partial) " · 6 dates each · deliberately shortened recordings" else
        if (six_days) " · 6 days per person" else " · 48 h per person"
      example <- function(url, label) tags$a(href = url, target = "_blank", rel = "noopener",
        label, tags$span(class = "visually-hidden", " (opens in a new tab)"))
      shiny::tagList(sep, tags$span(record_label(), if (nrow(basis()$frame)) window), sep,
        shiny::actionLink("to_prepare", paste("Prepared revision", basis()$revision)), sep,
        shiny::actionLink("to_group", group_label()), sep, tags$span(basis()$source$timezone), sep,
        shiny::actionLink("to_coverage", paste0("Dashboard minimum ", basis()$minimum, "%")), sep,
        if (partial) example(paste0("?sample=six-days&set=", set), "Compare full days") else if (six_days)
          shiny::tagList(example(paste0("?sample=partial-days&set=", set), "Try partial days at 80%"), sep,
            example("./", "Try 4 people × 48 h")) else
          example("?sample=six-days", "Try 10 people × 6 days"))
    })

    focus <- shiny::reactiveVal(character())
    choose_card <- function(id) {
      choices <- focus_options(last(), focus())
      if (!id %in% choices$instance[choices$enabled]) return()
      if (id %in% focus()) focus(setdiff(focus(), id)) else focus(c(focus(), id))
      if (!length(focus())) shiny::updateSelectInput(session, "columns", selected = "overview")
      selected <- last()$specs$metric[match(focus(), last()$specs$instance)]
      if ("ema" %in% selected || (charts$mode() == "timeline" && all(selected %in% trace_metrics)))
        charts$show_timeline() else charts$show_table()
    }
    selected_cards <- card_inputs_server(input, output, session, starting, choose_card,
      has_date = shiny::reactive(day_grouped(basis()$main)))
    draft <- selected_cards$specs
    problem <- shiny::reactive(card_problem(basis(), draft()))
    output$problem <- shiny::renderUI({
      if (!is.null(problem())) return(tags$p(class = "mv-warning", problem()))
      specs <- draft()
      hints <- character()
      if (any(specs$variable == "AMB.LIGHT"))
        hints <- c(hints, "The auxiliary channel has no readings. Other cards can still calculate.")
      if (!task$background && workers > 0L)
        hints <- c(hints, "Background processing is unavailable. This session will calculate synchronously.")
      if (any(specs$pooled) && length(unique(basis()$frame$participant)) > 1) {
        single <- !vapply(specs$metric, function(x) card_type(x)$pool_people, logical(1))
        if (any(specs$pooled & single)) hints <- c(hints,
          paste(paste(specs$instance[specs$pooled & single], collapse = ", "),
            "requires a single recording. Use default grouping or choose one person."))
      }
      for (i in seq_len(nrow(specs))) {
        issue <- input_problem(basis(), specs[i, ])
        if (!is.null(issue)) hints <- c(hints, paste(specs$instance[i], issue))
      }
      if (length(hints)) tags$p(class = "mv-warning", paste(unique(hints), collapse = " "))
    })
    task <- card_task(input, session, basis, record, draft, problem, last, error, workers)
    output$completed <- shiny::renderText(if (is.null(last())) "no" else "yes")
    shiny::outputOptions(output, "completed", suspendWhenHidden = FALSE)
    filter <- shiny::reactive({
      if (length(input$view) && input$view %in% last()$ids) input$view else "all"
    })
    pages <- shiny::reactive({
      run <- last()
      if (!is.null(run)) comparison_pages(run$results)
    })
    output$many_cards <- shiny::renderText(if (length(pages()) > 1L) "yes" else "no")
    shiny::outputOptions(output, "many_cards", suspendWhenHidden = FALSE)
    clear_focus <- function() {
      focus(character())
      shiny::updateSelectInput(session, "columns", selected = "overview")
      if (charts$mode() != "timeline") charts$show_table()
    }
    shiny::observeEvent(input$clear_focus, clear_focus())
    shiny::observeEvent(input$overview, clear_focus())
    shiny::observeEvent(list(last(), selected_cards$ids()), {
      focus(keep_focus(last(), intersect(focus(), selected_cards$ids())))
    }, priority = 10)
    output$focused <- shiny::renderText(if (length(focus())) "yes" else "no")
    shiny::outputOptions(output, "focused", suspendWhenHidden = FALSE)
    output$focus_help <- shiny::renderText({
      if (length(focus())) "Select again to remove from focus."
      else "Select a card to compare up to three saved results."
    })
    output$focus_names <- shiny::renderText(paste("Focused ·", paste(focus(), collapse = ", ")))
    shiny::observe({
      shiny::req(last())
      choices <- focus_options(last(), focus())
      for (id in selected_cards$ids()) {
        row <- match(id, choices$instance)
        enabled <- !is.na(row) && choices$enabled[row]
        selected <- id %in% focus()
        text <- if (is.na(row)) "Calculate first" else if (!enabled) choices$reason[row] else
          if (selected) paste("✓", match(id, focus())) else "Focus"
        label <- tags$span(class = if (selected) "mc-chosen", text,
          tags$span(class = "visually-hidden", if (selected) "of 3. Remove from focus", id))
        shiny::updateActionButton(session, paste0(id, "_focus"), label = label, disabled = !enabled)
      }
    })
    shiny::observeEvent(pages(), {
      choices <- pages()
      if (length(choices) < 2L) return()
      selected <- if (isTRUE(input$columns %in% names(choices))) input$columns else "overview"
      labels <- vapply(choices, function(ids) {
        s <- last()$specs
        paste(s$label[match(ids, s$instance)], collapse = " · ")
      }, character(1))
      shiny::updateSelectInput(session, "columns", choices = c("Overview · all metrics" = "overview",
        stats::setNames(names(choices), labels)), selected = selected)
    })
    shown <- shiny::reactive({
      groups <- pages()
      run <- last()
      if (length(focus())) {
        ids <- focus()
        run$table_mode <- "focus"
      } else if (length(groups) > 1L && isTRUE(input$columns %in% names(groups))) {
        ids <- groups[[input$columns]]
        run$table_mode <- "columns"
      } else return(run)
      index <- match(run$results$instance, ids)
      run$results <- run$results[order(index, na.last = NA), ]
      run
    })
    output$column_names <- shiny::renderText({
      shiny::req(length(pages()) > 1L)
      selected <- unique(shown()$results$instance)
      if (length(selected) > 3L) paste(length(selected), "cards · Open Overall for details or focus cards to compare.")
      else paste(paste(selected, collapse = ", "), "·", nrow(last()$specs), "cards in total · Details follow the selection.")
    })
    # Read the Bootstrap fold state only when replacing a table. Buttons
    # retain focus when toggled. No table redraw is needed for a fold.
    fold <- function(key, initial) {
      count <- shiny::isolate(input[[paste0("fold_", key)]])
      if (is.null(count)) initial else count %% 2L == 1L
    }

    # The overview only needs the header and Overall for each table.
    # Let Shiny suspend expensive detail outputs while they are hidden.
    display <- shiny::reactive({
      shiny::req(last())
      run <- shown()
      details <- list()
      mount <- function(key, draw) {
        details[[key]] <<- draw
        shiny::uiOutput(paste0("detail_", key))
      }
      visible <- run$results
      if (filter() != "all") visible <- visible[visible$person == filter() | visible$pooled, ]
      main <- card_results(run, filter(), all_values = last()$results, fold = fold,
        linked = selected_cards$ids(), mount = if (nrow(visible) > 40L) mount)
      list(main = main, details = details)
    })
    bound <- character()
    shiny::observe({
      shiny::req(last())
      current <- names(display()$details)
      for (key in setdiff(bound, current)) output[[paste0("detail_", key)]] <- NULL
      for (key in setdiff(current, bound)) local({
        id <- key
        output[[paste0("detail_", id)]] <- shiny::renderUI({
          draw <- display()$details[[id]]
          if (!is.null(draw)) draw()
        })
      })
      bound <<- current
    }, priority = 1)
    output$mean_controls <- shiny::renderText({
      rows <- shown()$results
      if (NROW(rows) && any(rows$metric != "ema")) mean_controls(rows[rows$metric != "ema", ], filter()) else "none"
    })
    shiny::outputOptions(output, "mean_controls", suspendWhenHidden = FALSE)
    charts <- metric_chart_server("explore", last, filter, shiny::reactive(identical(input$color_mode, "dark")))
    timeline <- timeline_server("timeline", last, filter, focus, selected_cards$ids,
      shiny::reactive(identical(input$color_mode, "dark")), charts$mode)
    bind_timeline_buttons(input, last, function(id) {
      timeline$open_card(id)
      charts$show_timeline()
    })
    output$has_run <- shiny::renderText({
      if (!is.null(last()) && any(!last()$specs$pooled) && length(last()$ids) > 1L) "yes" else "no"
    })
    shiny::outputOptions(output, "has_run", suspendWhenHidden = FALSE)
    settings_changed <- shiny::reactive({
      run <- last()
      !is.null(run) && (run$revision != basis()$revision || run$minimum != basis()$minimum ||
        !identical(run$specs, draft()))
    })
    # In the stacked layout, offer a keyboard path that skips every card.
    # The full status in Results already announces updates to screen readers.
    output$quick_results <- shiny::renderUI({
      run <- last()
      if (is.null(run)) return(NULL)
      old <- !is.null(problem()) || !is.null(error()) || settings_changed()
      tags$div(class = "mc-quick-row",
        if (old) tags$span(class = "mv-warning", paste("Last calculation", run$number)) else
          tags$span(calculation_status(run, task$repeated())),
        tags$a(href = "#answers", if (old) "View previous results" else "View results",
          visualization_icon("arrow-down")))
    })
    output$status <- shiny::renderUI({
      run <- last()
      if (task$busy()) return(tags$span(if (is.null(run)) "Calculating the selected cards…" else
        "Calculating… Previous results are still available."))
      if (!is.null(problem())) return(tags$p(class = "mv-warning",
        if (is.null(run)) "No calculation yet. " else
          paste0("Showing calculation ", run$number, " with its original settings. "),
        problem()))
      if (!is.null(error())) return(tags$p(class = "mv-warning", error(),
        if (!is.null(run)) " The previous results are still visible."))
      if (is.null(run)) return(NULL)
      if (settings_changed()) return(tags$p(class = "mv-warning",
        "Settings changed. These are the last calculated results. Calculate again to update them."))
      tags$span(calculation_status(run, task$repeated()))
    })
    output$comparison <- shiny::renderUI({
      if (is.null(last())) {
        s <- draft()
        if (nrow(s) && all(s$metric %in% trace_metrics))
          return(tags$div(class = "mv-ready mc-ready", visualization_icon("activity"),
            tags$h3("When did light exposure change?"),
            tags$p("Calculate to see the measured light and your selected metrics on one timeline."),
            if (all(c("pulse", "episode") %in% s$metric))
              tags$p("Compare separate episodes with pulses that can include short breaks. Open the intervals to see exactly which minutes count."),
            if ("ema" %in% s$metric) tags$p("Smoothed light needs complete days. Each group starts with no prior exposure.")))
        timing <- all(c("half", "centroid", "window") %in% s$metric)
        return(tags$div(class = "mv-ready mc-ready",
        visualization_icon("bar-chart-line"),
        tags$h3(if (timing) "When was light exposure concentrated?" else "Compare your metrics"),
        tags$p(if (!nrow(s)) "Add a metric above or choose a preset." else
          if (timing) "Calculate to compare half-dose time, light-weighted time and the selected window across dates. Use Show results for to compare people."
          else if (nrow(s) > 6L) "Calculate for an overview. Focus up to three cards to compare their results."
          else "Start with the selected cards or add another metric above."),
        tags$p(if (any(s$metric %in% c("stability", "variability"))) "Stability and variability use consecutive complete days for each person. A missing hour can affect a rhythm even when the day passes coverage."
          else if (partial) paste(sample$selection,
          "Calculate and open S002 to compare 18 and 20 hours of recording. S005 shows the one-minute difference at 80%.") else
          if (six_days && length(unique(basis()$frame$participant)) > 1L)
          "Calculate to compare daily means across ten people. Open a person to see all six days or plot the daily values." else
          if (six_days) "Calculate to compare the daily results for the selected recording." else
          "Calculate to compare dates side by side. Each recording includes a full day and two half-days.")))
      }
      display()$main
    })
    output$minute_values <- shiny::renderUI({
      shiny::req(last()$pairs, input$pair_hour)
      day <- if (six_days) shiny::req(input$pair_day)
      minute_table(last()$pairs, input$pair_hour, day)
    })
  }
}

metrics_cards_app <- function(default_sample = "") {
  short <- metric_record()
  long <- metric_record(six_days = TRUE)
  partial <- metric_record(six_days = TRUE, partial = TRUE)
  build <- metric_build()
  route <- function(search) {
    query <- shiny::parseQueryString(search %||% "")
    sample <- query$sample %||% default_sample
    set <- if (sample %in% c("timing", "episodes")) sample else query$set %||% "starter"
    if (!set %in% c("timing", "episodes", "typical")) set <- "starter"
    list(sample = sample, set = set)
  }
  shiny::shinyApp(function(request) metric_shell(build, route(request$QUERY_STRING)$set),
    function(input, output, session) {
    query <- route(shiny::isolate(session$clientData$url_search))
    initial <- switch(query$sample, "partial-days" = partial, "timing" = , "episodes" = , "six-days" = long, short)
    if (query$set == "episodes") initial <- apply_metric_example(initial, "all", "person")
    if (query$set != "starter") initial$analysis_settings$daily_coverage_percent <- summary_validate_coverage(80)
    metrics_cards_server(initial, set = query$set)(input, output, session)
  })
}

# Standalone module entry point with the same cards, state and recording
# choices as the ?sample=episodes route in the full showcase.
timeline_app <- function() metrics_cards_app(default_sample = "episodes")

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  port <- if (length(args)) as.integer(args[1]) else 7671L
  cat("Metric cards", metric_build(), "PID", Sys.getpid(), "port", port, "root", getwd(), "\n")
  shiny::runApp(metrics_cards_app(), host = "127.0.0.1", port = port, launch.browser = FALSE)
}
