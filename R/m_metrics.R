metric_help <- function(ns) {
  # Use the same Bootstrap focus handling as Group's settings dialog.
  body <- tags$div(class = "modal-body", tabindex = "0", role = "region",
      `aria-label` = "How to read exposure metrics",
      tags$h3("Shared settings and individual cards"),
      tags$p("Choose Add a metric to browse the full list, or open a category for quick access. Add a metric again to compare settings. Open Settings to change the comparison, name, measurement or grouping for one card."),
      tags$h3("Episodes, pulses, crossings and smoothed light"),
      tags$p("Timeline compares up to three saved cards on the same clock. A light episode starts half a sampling interval before its first qualifying reading and ends half an interval after its last. The table counts the intervals, including groups with none."),
      tags$p("Pulse readings come from LightLogR\u2019s sample indices. Its interruption rules can join short breaks. Start and end are the first and last included timestamps. Pulse means weight pulses equally. Total duration uses the rounded mean in seconds multiplied by the count."),
      tags$p("Smoothed light uses an exponential moving average (EMA) at each timestamp. It starts from zero at the beginning of each group. Only complete consecutive days qualify."),
      tags$p("LightLogR counts threshold crossings. Timeline marks the first reading on the new side of the threshold. Up means the reading reached or exceeded the threshold. Down means the reading fell below it."),
      tags$p("With Participant in Prepare, choose \u21e5 Continue across days in a timeline card\u2019s Settings to carry its calculation through midnight. An applied local date keeps calculations separate. You can compare either calculation day by day. Focus a continuous card to see the whole recording."),
      tags$p("Choose Bright or dark window under Timing to start with the midpoint, or under Level to start with the mean. You can also choose the first or last reading in Settings. Barroso metrics offer a level, a duration or a measure of variation."),
      tags$p("Calculate works on all prepared participants. When the results match your settings, the button reads Up to date. Changing a card, the prepared data, applied groups or coverage rule enables Calculate again. Unchanged cards can reuse their results, even after a rename. Changing the view uses the saved results."),
      tags$h3("What is measured?"),
      tags$p("Melanopic equivalent daylight illuminance (EDI) and photopic illuminance weight light differently. Both use lux (lx). Any numeric channel can be selected. Choose the inputs appropriate for the metric, including both channels for a ratio. A measurement change keeps your numeric settings. Check the unit before calculating."),
      tags$h3("Grouping and result names"),
      tags$p("Metric-specific default keeps each participant separate, adds a local date for daily metrics and removes the date for multi-day rhythms. Strict uses the applied groups exactly. Pool everything combines eligible observations. Pooled minutes are person-minutes. A metric that needs a single timeline cannot mix people."),
      tags$p("Names follow the settings until you type your own in Settings. Clear the name to restore automatic naming. TAT means time at or above a threshold, TBT time at or below. FLiT, MLiT and LLiT give the first, mean and last qualifying times."),
      tags$h3("Time by light level"),
      tags$p("Measure time at or above, at or below, or between two levels. Between includes the lower level and excludes the upper. A result of 0 min means no observed reading met the condition."),
      tags$code("duration_above_threshold()"),
      tags$h3("Light level for a duration"),
      tags$p("At or above gives the highest level reached for the requested total time. At or below gives the lowest threshold that covers that much time. Qualifying minutes can be spread across the period. The target is in person-hours when combining people."),
      tags$code("threshold_for_duration()"),
      tags$h3("Timing, crossings and dose"),
      tags$p("Half-dose time is the reading closest to half the day\u2019s cumulative exposure. Light-weighted time is the average timestamp weighted by light level. Both need positive exposure. The longest spell counts consecutive qualifying readings and cannot cross a gap."),
      tags$h3("Bright and dark windows"),
      tags$p("M10 finds the brightest 10 hours and L10 the darkest 10 hours. During long dark spells, several shorter windows can tie. LightLogR picks the first tied window, which can pull midpoints earlier. A longer window can reduce these ties."),
      tags$p("Change the length on the card and choose the result in Settings. Start and end times refer to the first and last included readings. The midpoint is the earlier of the two central readings."),
      tags$p("On the log scale, LightLogR averages log10(value + 0.1) and the displayed mean is converted back to the input unit. Wrap (\u21bb) lets a window run from the end of one date back to the start of that same date."),
      tags$h3("Rhythms and coverage"),
      tags$p("Stability compares the daily pattern with the whole recording. Variability compares changes between adjacent hours with variation across all hours. The workbench requires varying hourly means and at least two consecutive complete days per person. It never joins across excluded days."),
      tags$p("Half-dose time, light-weighted time, windows and Barroso metrics use one complete local day. For rhythms, an included partial day blocks the index. Try a 100% Dashboard minimum to exclude incomplete dates, then calculate again. A package warning remains with its affected result."),
      tags$h3("Typical metrics"),
      tags$p("The 15 editable results are based on LightLogR\u2019s summary_metrics(). The darkest mean and midpoint both start at 10 hours. Daily means give equal weight to people by default. Choose Equal per daily result for the package\u2019s daily weighting."),
      tags$p("The preset keeps Dashboard coverage. The package default is 80%. These cards also check for complete windows and gaps, so some results may be unavailable even when the package returns an estimate."),
      tags$h3("Threshold times and changes"),
      tags$p("Choose First, Mean or Last in the timing card\u2019s Settings. Mean uses every qualifying timestamp, rounded to the nearest second. Across dates it averages positions along the recording timeline."),
      tags$p("A crossing is a change from below a threshold to at or above it, or the reverse. Dose sums the observed levels multiplied by the sampling interval in hours. Metrics checks for consecutive readings before counting crossings or adding dose."),
      tags$h3("Disparity and recorded time"),
      tags$p("Disparity compares adjacent log levels with an offset of one input unit. Recorded time counts eligible readings at the recording\u2019s sampling interval. Coverage is still checked against the whole calendar day."),
      tags$h3("Exploring saved results"),
      tags$p("Select a calculated card to focus its column. Select up to three with the same measurement and groups, in the order you want. Follow a coloured column heading back to its card. Select a card again to remove its column or choose Overview to see all results."),
      tags$p("Select a result name to sort groups, people and dates by that result. Choose One table without summaries to sort individual results across groups. Select again for the reverse order, then once more to restore the original order. Open Overall to see people or dates. Open a person to see their dates and any omissions. For a recording metric such as stability, Overall averages the individual results. The charts always use the original results."),
      tags$p("Daily results count once within a person. All summary rows use a circular mean for local times so times close to midnight stay close together. Opposite times can cancel out. A mean window level averages the daily levels. The bands show the actual windows on each date."),
      tags$p("Overall uses equal weight per person by default. Choose Equal per daily result to count every available daily value once. A person with six values then contributes twice as much as someone with three. Each metric uses its own available days."),
      tags$p("For clock times, Equal per person first finds each person\u2019s circular mean and then averages those directions. Equal per daily result uses all daily times directly. Even with equal numbers of days the spread of times can differ between people. Small differences can round to the same minute."),
      tags$p("Each duration column has its own scale. The longest duration among the selected participants fills the bar. Compare the numbers when comparing different metrics."),
      tags$p("Distribution shows the values from one card. Scatterplot pairs different cards only when the groups and included dates agree. Repeated dates for one person are separate observations. The participant filter never recalculates a pooled result."),
      tags$p("Choose Colour by to compare groups without changing the calculation or the overall fit. Point shapes show coverage. A black ring marks the point you select on the plot or in Inspect point. Select an overlapping point to see all its results. Histograms stack counts by the selected colour. Values and omissions lists the individual results."),
      tags$p("Pearson\u2019s r describes the direction and strength of the linear relationship. R\u00b2 gives the share of variation in Y explained by a straight line fitted to X. The optional line uses least squares with an intercept. Each displayed pair counts once, even when points overlap. These are descriptive results and can reflect differences in recorded time."),
      tags$p("The scatterplot needs at least three pairs with variation on both axes to show these statistics. Clock times wrap at midnight, so they are shown without a linear fit."),
      tags$h3("Melanopic daylight efficacy ratio (MDER)"),
      tags$p("For melanopic DER, divide melanopic EDI by photopic illuminance in lux at the same timestamp. You can also choose any two numeric inputs to calculate their ratio. A zero denominator counts toward recording coverage but has no ratio. The card shows the median of the defined ratios, with individual readings available below."),
      tags$p("The ratio uses R arithmetic following ",
        tags$a(href = "https://files.cie.co.at/CIE_TN_015_2023.pdf#page=13", target = "_blank",
          rel = "noopener noreferrer", "CIE TN 015:2023, Table 2"), ". See the R examples below the table for each calculation."),
      tags$h3("Direct and circadian responses"),
      tags$p("Both response models need paired melanopic EDI and photopic illuminance in lux for a complete 24-hour day. A measured zero counts. Missing readings leave that day out, even when it meets the Dashboard minimum."),
      tags$p("With Continue across days, each model uses earlier paired readings from the same uninterrupted recording and group. Even a partial day can supply history. A gap restarts the model at the next pair. To model each date separately, clear this option in Settings. For nvRC, enter a habitual sleep onset for the people and dates on this card. Comparisons use another full day from the same recording and exclude the reference from the results."),
      tags$h3("Which days count for other metrics?"),
      tags$p("At 80%, 19 h 12 min qualifies on a 24-hour date. Eligible partial days count once by default, using only the observed readings."),
      tags$p("Use complete days only for means excludes partial days from daily averages for people and groups. You can still inspect every date. Recording metrics and chart filters stay separate."),
      tags$p("A partial date has less than a full local day of recorded data. A 12-hour recording on a 24-hour date meets a 50% minimum but falls below 80%. A metric that needs 13 hours still cannot use a 12-hour date."),
      tags$p("Measured zeros count toward coverage. Missing and masked readings are omitted. A partial day describes observed time only. Participant totals combine all included dates. Pooled ratios give each defined ratio one contribution."))
  tags$div(id = ns("methods"), class = "modal mv-methods", tabindex = "-1",
    `aria-labelledby` = ns("help-title"), `aria-hidden` = "true",
    tags$div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      tags$div(class = "modal-content",
        tags$div(class = "modal-header",
          tags$h2(id = ns("help-title"), class = "modal-title", "How the metrics work"),
          tags$button(type = "button", class = "btn-close",
                      `data-bs-dismiss` = "modal", `aria-label` = "Close help")),
        body,
        tags$div(class = "modal-footer", tags$button(type = "button", class = "btn btn-primary",
          `data-bs-dismiss` = "modal", "Back to Metrics")))))
}


metrics_ui <- function(id) {
  ns <- shiny::NS(id)
  tags$main(class = "llw-main-shell llw-summary mv-main mc-main", id = ns("metrics-panel"),
    if (isTRUE(getOption("llw.response_trial"))) tags$small(class = "response-build", paste("Local trial \u00b7", Sys.getenv("LLW_TRIAL_ID"))),
    shiny::uiOutput("m13_metrics_pending"),
    tags$link(rel = "stylesheet", href = lightlogweb_asset_url("css/metrics.css")),
    tags$script(src = lightlogweb_asset_url("js/metrics-order.js")),
    tags$script(src = lightlogweb_asset_url("js/metrics-workflow.js")),
    card_palette_css(),
    metric_help(ns),
    tags$div(class = "sum-page-head", tags$h1("Exposure metrics"),
      tags$button(type = "button", class = "btn btn-outline-secondary sum-help-trigger",
        `data-bs-toggle` = "modal", `data-bs-target` = paste0("#", ns("methods")), `aria-haspopup` = "dialog",
        visualization_icon("info-circle"), "How it works")),
    shiny::div(class = "sum-context", shiny::uiOutput(ns("source_control")), shiny::uiOutput(ns("context")),
      tags$span(id = ns("opening"), role = "status", hidden = NA, "Opening dataset\u2026")),
    shiny::uiOutput(ns("sampling")),
    tags$div(id = ns("workspaces")))
}

metric_workspace_ui <- function(id, b, primary, resume = NULL) {
  ns <- shiny::NS(id)
  {
    starting <- project_starting(resume)
    choices <- project_shared(resume, primary)
    primary <- choices$variable
  }
  variable_choices <- metric_variables(b$variables)
  shiny::tagList(
    card_picker(ns),
    preset_picker(ns),
    card_library(ns),
    tags$div(
      class = "mv-layout",
      tags$section(
        class = "mc-left",
        id = ns("selected"),
        tabindex = "-1",
        `aria-labelledby` = ns("selected_title"),
        tags$div(
          class = "mc-command",
          tags$div(
            class = "mc-bar",
            tags$h2(
              id = ns("selected_title"),
              "Selected metrics",
              shiny::textOutput(ns("count"), inline = TRUE)
            ),
            shiny::actionButton(
              ns("calculate"),
              "Calculate",
              class = "btn-primary",
              icon = visualization_icon("calculator")
            )
          ),
          shiny::uiOutput(ns("quick_results"), class = "mc-quick")
        ),
        tags$div(
          class = "mc-shared",
          measurement_field(
            ns,
            card_select(
              ns("variable"),
              "Shared measurement",
              variable_choices,
              primary
            )
          ),
          card_select(
            ns("shared_group"),
            "Shared grouping",
            group_options,
            choices$group
          )
        ),
        shiny::tags$p(
          class = "small llw-secondary mb-2",
          shiny::textOutput(ns("shared_scope"), inline = TRUE)
        ),
        shiny::uiOutput(ns("measurement_notice")),
        tags$div(
          class = "mc-feedback",
          role = "status",
          shiny::textOutput(ns("notice"), inline = TRUE),
          shiny::uiOutput(ns("problem"))
        ),
        metric_panel(
          ns = ns,
          "output.completed === 'yes'",
          tags$div(
            class = "mc-focus-help",
            shiny::textOutput(ns("focus_help"), inline = TRUE),
            metric_panel(
              ns = ns,
              "output.focused === 'yes'",
              shiny::actionLink(ns("clear_focus"), "Overview")
            )
          )
        ),
        tags$div(
          id = ns("card-list"),
          lapply(
            starting,
            card_controls,
            ns = ns,
            variable_choices = variable_choices,
            dates = sort(unique(b$frame$local_date))
          ),
          card_slot(project_next(starting), ns)
        ),
        tags$div(
          class = "mc-links",
          add_metric_button(ns),
          tags$a(
            class = "mv-jump",
            href = paste0("#", ns("answers")),
            "Jump to results"
          )
        )
      ),
      bslib::card(
        class = "mv-answers",
        fill = FALSE,
        bslib::card_header(tags$div(
          class = "mv-result-head",
          tags$h2(id = ns("answers"), tabindex = "-1", "Results"),
          tags$a(
            class = "mv-jump",
            href = paste0("#", ns("selected")),
            "Back to cards"
          ),
          tags$div(
            role = "status",
            class = "mc-status",
            `aria-live` = "polite",
            shiny::uiOutput(ns("status"))
          ),
          metric_panel(
            ns = ns,
            "output.has_run === 'yes'",
            card_select(
              ns("view"),
              "Show results for",
              c(`All participants` = "all")
            )
          )
        )),
        bslib::card_body(
          shiny::uiOutput(ns("outcomes")),
          metric_panel(
            ns = ns,
            "output.completed === 'yes'",
            metric_chart_ui(
              ns("explore"),
              table_control = tags$div(
                class = "mc-chart-options",
                shiny::checkboxInput(
                  ns("flat"),
                  "One table without summaries",
                  FALSE,
                  width = "auto"
                ),
                metric_panel(
                  ns = ns,
                  "!input.flat && (output.mean_controls === 'both' || output.mean_controls === 'complete')",
                  shiny::checkboxInput(
                    ns("complete_means"),
                    "Use complete days only for means",
                    FALSE,
                    width = "auto"
                  )
                )
              )
            )
          ),
          metric_panel(
            ns = ns,
            "input['explore-mode'] === 'table' || input['explore-mode'] === 'timeline'",
            metric_panel(
              ns = ns,
              "output.focused === 'yes'",
              tags$div(
                class = "mc-focus-help",
                role = "status",
                shiny::textOutput(ns("focus_names"), inline = TRUE),
                shiny::actionLink(ns("overview"), "Show overview")
              )
            )
          ),
          metric_panel(
            ns = ns,
            "input['explore-mode'] === 'timeline'",
            timeline_ui(ns("timeline"))
          ),
          metric_panel(
            ns = ns,
            "!input['explore-mode'] || input['explore-mode'] === 'table'",
            metric_panel(
              ns = ns,
              "output.many_cards === 'yes' && output.focused !== 'yes'",
              tags$div(
                class = "mc-columns",
                card_select(ns("columns"), "Table columns", character()),
                shiny::textOutput(ns("column_names"))
              )
            ),
            metric_panel(
              ns = ns,
              "!input.flat && (output.mean_controls === 'both' || output.mean_controls === 'weight')",
              tags$div(
                class = "mc-weight",
                shiny::radioButtons(
                  ns("mean_weight"),
                  "Overall mean",
                  c(
                    if (isTRUE(b$environment_sample))
                      c(`Equal per recording` = "groups") else
                      c(`Equal per person` = "groups"),
                    `Equal per daily result` = "days"
                  ),
                  selected = "groups",
                  inline = TRUE
                )
              )
            ),
            shiny::uiOutput(ns("response_panel")),
            shiny::uiOutput(ns("comparison"))
          ),
          tags$a(
            class = "mv-jump",
            href = paste0("#", ns("selected")),
            "Back to selected metrics"
          )
        )
      )
    ),
    tags$details(
      class = "mv-future",
      tags$summary("About these categories"),
      tags$p(
        "The six light characteristics follow ",
        tags$a(
          href = "https://doi.org/10.1177/14771535231170500",
          target = "_blank",
          rel = "noopener noreferrer",
          "Hartmeyer and Andersen (2024)"
        ),
        ". Dynamics describes changes over time, History covers cumulative exposure and Spectrum describes spectral composition. The additional Response category models the effects of paired melanopic EDI and photopic illuminance. A metric can appear under several tabs. The initial result follows the tab you choose."
      ),
      tags$p(
        "Use regularly spaced readings. Each recording can have its own sampling interval. Keep a timestamp for each missing reading. Dates with a clock change are flagged."
      )
    )
  )
}

metrics_server <- function(id, dataset, active, runtime, revision_lookup, on_day, on_prepare, on_group,
                           on_policy, sources = NULL, on_source = NULL, dashboard_focus = shiny::reactive(NULL),
                           dark = shiny::reactive(FALSE), on_unit = NULL, measurements_hub = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    restored <- new.env(parent = emptyenv())
    committed <- shiny::reactiveVal(NULL)
    shiny::observe({ shiny::req(active()); committed(dataset()) }, priority = 200)
    raw_context <- shiny::reactive(tryCatch(metrics_basis(committed()), error = identity))
    exclusions <- shiny::reactiveVal(list())
    context <- shiny::reactive({
      b <- raw_context()
      if (inherits(b, "error")) return(b)
      choice <- exclusions()[[b$id]]
      if (!is.null(choice) && identical(choice, b$source$binding)) metrics_exclude_irregular(b) else b
    })
    shiny::observeEvent(input$fix_grid, on_prepare())
    shiny::observeEvent(input$exclude_irregular, {
      b <- raw_context()
      shiny::req(active(), !inherits(b, "error"), nrow(b$issues) > 0L, length(b$intervals) > 0L)
      choices <- exclusions()
      choices[[b$id]] <- b$source$binding
      exclusions(choices)
    })
    shiny::observeEvent(input$restore_recordings, {
      b <- raw_context()
      shiny::req(active(), !inherits(b, "error"))
      choices <- exclusions()
      choices[[b$id]] <- NULL
      exclusions(choices)
    })
    output$shared_scope <- shiny::renderText({
      switch(shiny::req(input$shared_group),
        default = "Daily metrics use one local day per participant. Multi-day metrics span dates. Card settings can override this.",
        main = "Use the groups from Prepare exactly. Add Local date there to split days.",
        pool = "Combine eligible readings across participants and dates.")
    })
    output$sampling <- shiny::renderUI({
      tag <- tags$span(hidden = NA, `data-m13-record` = vision_stamp(committed()))
      shiny::tagList(
        tag,
        (function() {
          b <- context()
          if (inherits(b, "error") || !nrow(b$issues)) return(NULL)
          n <- nrow(b$issues)
          kept <- length(b$intervals)
          excluded <- length(b$excluded_files) > 0L
          tags$section(
            class = "mv-warning mb-3",
            role = "status",
            tags$strong(
              if (excluded)
                paste(n, "excluded from Metrics \u00b7", kept, "remaining") else
                paste("Check sampling in", n, "time series")
            ),
            tags$ul(lapply(
              seq_len(n),
              function(i) tags$li(b$issues$file[i], " \u00b7 ", b$issues$issue[i])
            )),
            if (excluded)
              tags$p(
                "This choice applies only to Metrics for this prepared dataset."
              ) else tags$p(sampling_help(committed(), b$issues)),
            tags$div(
              class = "mc-sampling-actions",
              shiny::actionLink(ns("fix_grid"), "Open Prepare"),
              if (excluded)
                shiny::actionButton(
                  ns("restore_recordings"),
                  "Undo exclusion"
                ) else if (kept)
                shiny::actionButton(
                  ns("exclude_irregular"),
                  paste("Exclude", n, "time series from Metrics")
                ) else tags$span("No evenly spaced time series is available yet.")
            )
          )
        })()
      )
    })
    source_options <- shiny::reactiveVal(character())
    if (!is.null(sources)) shiny::observe(source_options(sources()), priority = 100)
    output$source_control <- shiny::renderUI({
      choices <- source_options()
      if (!length(choices)) return(NULL)
      shiny::div(class = "sum-source", visualization_icon("database"),
        shiny::selectInput(ns("source"), "Session dataset", choices,
          selected = shiny::isolate(dataset()$id), selectize = FALSE))
    })
    # Keep the native picker mounted during keyboard selection. The matching
    # server update signals that the chosen dataset has become current.
    sync_source <- function() shiny::updateSelectInput(session, "source", selected = dataset()$id)
    if (!is.null(sources)) shiny::observeEvent(dataset()$id, sync_source())
    shiny::observeEvent(input$source, {
      if (!is.null(on_source) && input$source %in% source_options() && !identical(input$source, dataset()$id))
        on_source(input$source)
      else sync_source()
    })
    shiny::observeEvent(input$prepare, on_prepare())
    shiny::observeEvent(input$group, on_group())
    shiny::observeEvent(input$policy, on_policy())
    output$context <- shiny::renderUI({
      tag <- tags$span(hidden = NA, `data-m13-record` = vision_stamp(committed()))
      shiny::tagList(
        tag,
        (function() {
          b <- context()
          if (inherits(b, "error"))
            return(tags$div(
              role = "status",
              llw_public_message(b),
              if (!is.null(committed()))
                shiny::actionLink(ns("prepare"), "Open Prepare")
            ))
          labels <- grouping_keys(legacy = TRUE)[b$main$keys]
          grouping <- if (length(labels)) paste(labels, collapse = " + ") else
            "All observations"
          sep <- shiny::span(`aria-hidden` = "true", "/")
          shiny::tagList(
            sep,
            shiny::actionLink(
              ns("prepare"),
              paste("Prepared revision", b$revision)
            ),
            sep,
            shiny::actionLink(
              ns("group"),
              grouping,
              title = "Review the applied grouping"
            ),
            sep,
            shiny::span(b$zone),
            if (length(b$intervals))
              shiny::tagList(
                sep,
                shiny::span(
                  "Sampling",
                  paste(
                    metric_interval_label(sort(unique(b$intervals))),
                    collapse = ", "
                  )
                )
              ),
            sep,
            shiny::actionLink(
              ns("policy"),
              paste0("Dashboard minimum ", b$minimum, "%")
            )
          )
        })()
      )
    })

    # Each session dataset owns its draft, calculation, folds and plot cursor.
    # Keep inactive panels mounted until their dataset leaves the library.
    panels <- shiny::reactiveVal(list())
    next_id <- 0L
    current <- shiny::reactive({
      b <- context()
      if (!inherits(b, "error") && is.null(metric_grid_problem(b))) panels()[[b$id]]
    })
    output$workspace <- shiny::renderText(current()$id %||% "")
    shiny::outputOptions(output, "workspace", suspendWhenHidden = FALSE)
    shiny::observeEvent(context(), {
      b <- context()
      if (inherits(b, "error")) return()
      all <- panels()
      if (!is.null(all[[b$id]])) {
        all[[b$id]]$basis(b)
        return()
      }
      if (!is.null(metric_grid_problem(b))) return()
      next_id <<- next_id + 1L
      key <- paste0("w", next_id)
      basis <- shiny::reactiveVal(b)
      # Starting an action requires a visible workspace. A pending worker
      # may finish on another tab if the same source and rule still apply.
      selected <- function(visible = TRUE) {
        latest <- context()
        record <- dataset()
        (!visible || active()) && !inherits(latest, "error") && is.null(metric_grid_problem(latest)) && identical(latest$id, b$id) &&
          identical(record$id, b$id) && identical(record$revision, latest$revision) &&
          identical(basis()$source$binding, latest$source$binding) &&
          identical(summary_coverage_minimum(record), latest$minimum)
      }
      primary <- dashboard_focus()
      if (!isTRUE(primary %in% names(b$variables))) primary <- b$primary
      if (!is.null(measurements_hub))
        primary <- measurement_resolve("Metrics", b$units, primary, measurements_hub$dashboard[[b$id]])$key
      panel <- metric_panel(
        sprintf("output.workspace === '%s'", key),
        ns = ns,
        metric_workspace_ui(ns(key), b, primary, restored[[b$id]]$analysis$metrics)
      )
      shiny::insertUI(paste0("#", ns("workspaces")), where = "beforeEnd", session = session,
        ui = tags$div(id = ns(paste0("panel_", key)), panel))
      child <- metrics_workspace_server(
        key,
        basis,
        selected,
        runtime,
        revision_lookup,
        on_day,
        dark,
        on_unit,
        measurements_hub,
        primary,
        restored[[b$id]]$analysis$metrics
      )
      all[[b$id]] <- c(list(id = key, basis = basis), child)
      panels(all)
    }, priority = 175)
    if (!is.null(sources)) shiny::observeEvent(source_options(), {
      all <- panels()
      for (id in setdiff(names(all), source_options())) {
        key <- all[[id]]$id
        shiny::removeUI(paste0("#", ns(paste0("panel_", key))), session = session)
        session$destroy(key)
        all[[id]] <- NULL
      }
      panels(all)
    })
    settings <- shiny::reactive({
      panel <- current()
      if (!is.null(panel)) metrics_settings(panel$last())
    })
    {
      shiny::outputOptions(output, "context", suspendWhenHidden = FALSE)
      shiny::outputOptions(output, "sampling", suspendWhenHidden = FALSE)
      list(
        current = current,
        settings = settings,
        resync_source = sync_source,
        panels = panels,
        exclusions = exclusions,
        restored = restored,
        measurements = measurements_hub
      )
    }
  })
}

metrics_workspace_server <- function(id, basis, active, runtime, revision_lookup, on_day, dark, on_unit = NULL,
                                     measurements_hub = NULL, initial = NULL, resume = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    {
      starting <- project_starting(resume)
      if (!is.null(resume$cards))
        initial <- project_shared(resume, initial)$variable
      committed_shared <- shiny::reactiveVal(resume$shared)
    }
    output$preset_coverage <- shiny::renderText(paste0(
      "Dashboard minimum ",
      basis()$minimum,
      "%. LightLogR defaults to 80%. The workbench also checks for continuous recordings and complete windows."
    ))
    last <- shiny::reactiveVal(NULL)
    error <- shiny::reactiveVal(NULL)
    {
      focus <- shiny::reactiveVal(character())
      shiny::observeEvent(last(), {
        committed_shared(list(
          variable = link_measure$key(),
          group = input$shared_group
        ))
      })
      if (length(resume$focus))
        shiny::observeEvent(
          last(),
          {
            focus(keep_focus(last(), intersect(resume$focus, linked())))
          },
          once = TRUE,
          priority = -1
        )
    }
    choose_card <- function(id) {
      choices <- focus_options(last(), focus())
      if (!id %in% choices$instance[choices$enabled]) return()
      if (id %in% focus()) focus(setdiff(focus(), id)) else focus(c(focus(), id))
      if (!length(focus()))
        shiny::updateSelectInput(session, "columns", selected = "overview")
      selected <- last()$specs$metric[match(focus(), last()$specs$instance)]
      if (
        "ema" %in%
          selected ||
          (charts$mode() == "timeline" && all(selected %in% trace_metrics))
      )
        charts$show_timeline() else charts$show_table()
    }
    link_measure <- measurement_link(
      input,
      output,
      session,
      measurements_hub,
      "Metrics",
      shiny::reactive({
        b <- basis()
        list(
          id = b$id,
          primary = if (isTRUE(initial %in% names(b$units))) initial else
            b$primary,
          units = b$units
        )
      }),
      active
    )
    selected_cards <- card_inputs_server(
      input,
      output,
      session,
      starting,
      choose_card,
      shared = link_measure$key,
      has_date = shiny::reactive(day_grouped(basis()$main)),
      variables = shiny::reactive(basis()$variables),
      basis = basis
    )
    draft <- selected_cards$specs
    numbers <- selected_cards$numbers
    problem <- shiny::reactive({
      if (link_measure$confirm() && any(draft()$source == "shared"))
        return("Confirm the shared measurement before calculating.")
      card_problem(basis(), draft(), unname(numbers()))
    })
    threshold_inputs <- shiny::reactive({
      s <- draft()
      if (!nrow(s)) return(data.frame())
      s[
        s$parameter == "threshold" & s$input_unit != "lx",
        c("instance", "variable", "input_unit"),
        drop = FALSE
      ]
    })
    checked_units <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$calculate, checked_units(threshold_inputs()))
    output$problem <- shiny::renderUI({
      if (!is.null(problem())) return(NULL)
      specs <- draft()
      hints <- character()
      if (
        nrow(threshold_inputs()) &&
          !identical(threshold_inputs(), checked_units())
      )
        hints <- c(
          hints,
          "Check the thresholds in the displayed units. Changing measurement keeps the numbers without converting them."
        )
      if (any(specs$metric == "window") && 1 %in% basis()$intervals)
        hints <- c(
          hints,
          "Window searches at one-second intervals can take several seconds per date."
        )
      if (!task$background && !is.null(task$startup))
        hints <- c(
          hints,
          "Background processing is unavailable. This session will calculate synchronously."
        )
      if (any(specs$pooled) && length(unique(basis()$frame$participant)) > 1) {
        single <- !vapply(
          specs$metric,
          function(x) card_type(x)$pool_people,
          logical(1)
        )
        if (any(specs$pooled & single))
          hints <- c(
            hints,
            paste(
              paste(numbers()[specs$pooled & single], collapse = ", "),
              "requires one continuous series. Use default grouping or choose one person."
            )
          )
      }
      for (i in seq_len(nrow(specs))) {
        issue <- input_problem(basis(), specs[i, ])
        if (!is.null(issue)) hints <- c(hints, paste(numbers()[i], issue))
      }
      unknown <- intersect(
        metric_input_columns(specs),
        names(basis()$units)[basis()$units == "unit not specified"]
      )
      if (length(unknown))
        hints <- c(
          hints,
          paste("Unit not specified for", paste(unknown, collapse = ", "))
        )
      if (length(hints))
        tags$p(
          class = "mv-warning",
          paste(unique(hints), collapse = " "),
          if (length(unknown) && is.function(on_unit))
            shiny::actionLink(
              ns("check_unit"),
              paste("Review", unknown[1], "unit")
            )
        )
    })
    shiny::observeEvent(input$check_unit, {
      shiny::req(active(), is.function(on_unit))
      unknown <- intersect(
        metric_input_columns(draft()),
        names(basis()$units)[basis()$units == "unit not specified"]
      )
      if (length(unknown)) on_unit(basis()$id, unknown[1])
    })
    task <- card_task(
      input,
      session,
      basis,
      draft,
      problem,
      last,
      error,
      runtime,
      revision_lookup,
      active
    )
    output$completed <- shiny::renderText(if (is.null(last())) "no" else "yes")
    shiny::outputOptions(output, "completed", suspendWhenHidden = FALSE)
    filter <- shiny::reactive({
      if (length(input$view) && input$view %in% last()$ids) input$view else "all"
    })
    pages <- shiny::reactive({
      run <- last()
      if (!is.null(run)) comparison_pages(run$results)
    })
    output$many_cards <- shiny::renderText(
      if (length(pages()) > 1L) "yes" else "no"
    )
    shiny::outputOptions(output, "many_cards", suspendWhenHidden = FALSE)
    clear_focus <- function() {
      focus(character())
      shiny::updateSelectInput(session, "columns", selected = "overview")
      if (charts$mode() != "timeline") charts$show_table()
    }
    shiny::observeEvent(input$clear_focus, clear_focus())
    shiny::observeEvent(input$overview, clear_focus())
    linked <- shiny::reactiveVal(character())
    shiny::observeEvent(
      list(last(), selected_cards$ids()),
      {
        linked(intersect(selected_cards$ids(), last()$specs$instance))
        focus(keep_focus(last(), intersect(focus(), linked())))
      },
      priority = 10
    )
    shown_run <- shiny::reactive(numbered_results(last(), linked()))
    output$focused <- shiny::renderText(if (length(focus())) "yes" else "no")
    shiny::outputOptions(output, "focused", suspendWhenHidden = FALSE)
    output$focus_help <- shiny::renderText({
      if (length(focus())) "Select again to remove from focus." else
        "Select a card to compare up to three saved results."
    })
    output$focus_names <- shiny::renderText(paste(
      "Focused \u00b7",
      paste(numbers()[focus()], collapse = ", ")
    ))
    shiny::observe({
      shiny::req(last())
      choices <- focus_options(last(), focus())
      for (id in linked()) {
        row <- match(id, choices$instance)
        enabled <- !is.na(row) && choices$enabled[row]
        selected <- id %in% focus()
        text <- if (is.na(row)) "Calculate first" else if (!enabled)
          choices$reason[row] else if (selected)
          paste("\u2713", match(id, focus())) else "Focus"
        label <- tags$span(
          class = if (selected) "mc-chosen",
          text,
          tags$span(
            class = "visually-hidden",
            if (selected) "of 3. Remove from focus",
            numbers()[[id]]
          )
        )
        shiny::updateActionButton(
          session,
          paste0(id, "_focus"),
          label = label,
          disabled = !enabled
        )
      }
    })
    shiny::observeEvent(pages(), {
      choices <- pages()
      if (length(choices) < 2L) return()
      selected <- if (isTRUE(input$columns %in% names(choices)))
        input$columns else "overview"
      labels <- vapply(
        choices,
        function(ids) {
          s <- last()$specs
          paste(s$label[match(ids, s$instance)], collapse = " \u00b7 ")
        },
        character(1)
      )
      shiny::updateSelectInput(
        session,
        "columns",
        choices = c(
          "Overview \u00b7 all metrics" = "overview",
          stats::setNames(names(choices), labels)
        ),
        selected = selected
      )
    })
    shown <- shiny::reactive({
      groups <- pages()
      run <- shown_run()
      if (length(focus())) {
        ids <- focus()
        run$table_mode <- "focus"
      } else if (
        length(groups) > 1L && isTRUE(input$columns %in% names(groups))
      ) {
        ids <- groups[[input$columns]]
        run$table_mode <- "columns"
      } else return(run)
      index <- match(run$results$instance, ids)
      run$results <- run$results[order(index, na.last = NA), ]
      run
    })
    output$column_names <- shiny::renderText({
      shiny::req(length(pages()) > 1L)
      selected <- unique(metric_number(shown()$results))
      if (length(selected) > 3L)
        paste(
          length(selected),
          "cards \u00b7 Open Overall for details or focus cards to compare."
        ) else
        paste(
          paste(selected, collapse = ", "),
          "\u00b7",
          nrow(last()$specs),
          "cards in total \u00b7 Details follow the selection."
        )
    })
    fold <- function(key, initial) {
      count <- shiny::isolate(input[[paste0("fold_", key)]])
      if (is.null(count)) initial else count %% 2L == 1L
    }
    can_visit <- shiny::reactive(
      !is.null(last()) && metrics_current(last(), basis())
    )
    display <- shiny::reactive({
      shiny::req(last())
      run <- shown()
      details <- list()
      mount <- function(key, draw) {
        details[[key]] <<- draw
        shiny::uiOutput(ns(paste0("detail_", key)))
      }
      visible <- run$results
      if (filter() != "all")
        visible <- visible[visible$person == filter() | !visible$by_person, ]
      main <- card_results(
        run,
        filter(),
        flat = isTRUE(input$flat),
        fold = fold,
        linked = linked(),
        can_visit = can_visit(),
        mount = if (nrow(visible) > 40L) mount
      )
      list(main = main, details = details)
    })
    bound <- character()
    shiny::observe(
      {
        shiny::req(last())
        current <- names(display()$details)
        for (key in setdiff(bound, current))
          output[[paste0("detail_", key)]] <- NULL
        for (key in setdiff(current, bound))
          local({
            id <- key
            output[[paste0("detail_", id)]] <- shiny::renderUI({
              draw <- display()$details[[id]]
              if (!is.null(draw)) draw()
            })
          })
        bound <<- current
      },
      priority = 1
    )
    output$mean_controls <- shiny::renderText({
      rows <- shown()$results
      if (NROW(rows) && any(rows$metric != "ema"))
        mean_controls(rows[rows$metric != "ema", ], filter()) else "none"
    })
    shiny::outputOptions(output, "mean_controls", suspendWhenHidden = FALSE)
    charts <- metric_chart_server(
      "explore",
      shown_run,
      filter,
      dark,
      ns,
      can_visit
    )
    timeline <- timeline_server(
      "timeline",
      shown_run,
      filter,
      focus,
      linked,
      dark,
      charts$mode,
      ns,
      can_visit
    )
    bind_timeline_buttons(input, last, function(id) {
      timeline$open_card(id)
      charts$show_timeline()
    })
    output$has_run <- shiny::renderText({
      if (
        !is.null(last()) &&
          any(last()$results$by_person) &&
          length(last()$ids) > 1L
      )
        "yes" else "no"
    })
    shiny::outputOptions(output, "has_run", suspendWhenHidden = FALSE)
    settings_changed <- task$settings_changed
    output$outcomes <- shiny::renderUI({
      metric_outcomes_ui(shiny::req(shown_run()))
    })
    output$quick_results <- shiny::renderUI({
      run <- last()
      issue <- problem()
      if (is.null(run) && is.null(issue)) return(NULL)
      old <- !is.null(issue) || !is.null(error()) || settings_changed()
      tags$div(
        class = "mc-quick-row",
        if (!is.null(issue))
          tags$strong(class = "mc-correction mv-warning", issue) else if (old)
          tags$span(
            class = "mv-warning",
            paste("Last calculation", run$number)
          ) else tags$span(calculation_status(run)),
        if (!is.null(run))
          tags$a(
            href = paste0("#", ns("answers")),
            if (old) "View previous results" else "View results",
            visualization_icon("arrow-right")
          )
      )
    })
    shiny::outputOptions(output, "quick_results", suspendWhenHidden = FALSE)
    output$status <- shiny::renderUI({
      run <- last()
      if (task$busy())
        return(tags$span(
          if (is.null(run)) "Calculating the selected cards\u2026" else
            "Calculating\u2026 Previous results are still available."
        ))
      if (!is.null(problem()))
        return(tags$p(
          class = "mv-warning",
          if (is.null(run)) "No calculation yet. " else
            paste0(
              "Showing calculation ",
              run$number,
              " with its original settings. "
            ),
          problem()
        ))
      if (!is.null(error()))
        return(tags$p(
          class = "mv-warning",
          error(),
          if (!is.null(run)) " The previous results are still visible."
        ))
      if (is.null(run)) return(NULL)
      if (settings_changed())
        return(tags$p(
          class = "mv-warning",
          paste0(
            "Settings changed. Showing calculation ",
            run$number,
            " at revision ",
            run$revision,
            " with its original measurements. ",
            coverage_rule(run$minimum, run$specs$metric), "."
          ),
          if (length(linked()) < nrow(run$specs)) "P numbers mark removed cards.",
          "Calculate again to update them."
        ))
      tags$span(calculation_status(run))
    })
    response_panel_server(input, output, session, shown, filter, dark, settings_changed, open_day, can_visit)
    output$comparison <- shiny::renderUI({
      if (is.null(last())) {
        s <- draft()
        if (nrow(s) && any(s$metric %in% response_metrics)) return(response_preview(basis(), s))
        if (nrow(s) && all(s$metric %in% trace_metrics))
          return(tags$div(
            class = "mv-ready mc-ready",
            visualization_icon("activity"),
            tags$h3("When did light exposure change?"),
            tags$p(
              "Calculate to see the measured light and your selected metrics on one timeline."
            ),
            if (all(c("pulse", "episode") %in% s$metric))
              tags$p(
                "Compare separate episodes with pulses that can include short breaks. Open the intervals to see exactly which readings count."
              ),
            if ("ema" %in% s$metric)
              tags$p(
                "Smoothed light needs complete days. Each group starts with no prior exposure."
              )
          ))
        timing <- all(c("half", "centroid", "window") %in% s$metric)
        return(tags$div(
          class = "mv-ready mc-ready",
          visualization_icon("bar-chart-line"),
          tags$h3(
            if (timing) "When was light exposure concentrated?" else
              "Compare your metrics"
          ),
          tags$p(
            if (!nrow(s)) "Add a metric above or choose a preset." else if (
              timing
            )
              "Calculate to compare half-dose time, light-weighted time and the selected window across dates. Use Show results for to compare people." else if (
              nrow(s) > 6L
            )
              "Calculate for an overview. Focus up to three cards to compare their results." else
              "Start with the selected cards or add another metric above."
          ),
          tags$p(
            if (any(s$metric %in% c("stability", "variability")))
              "Stability and variability use consecutive complete days for each person. A missing hour can affect a rhythm even when the day passes coverage." else
              "Calculate to compare dates. Open a date to inspect the prepared profile in Visualize."
          )
        ))
      }
      display()$main
    })
    output$minute_values <- shiny::renderUI({
      shiny::req(last()$pairs, input$pair_hour)
      day <- shiny::req(input$pair_day)
      id <- sub(" \u00b7 .*", "", day)
      pair <- shiny::req(last()$pairs[[id]])
      card <- last()$specs[last()$specs$instance == id, ]
      labels <- unname(last()$variables[c(card$numerator, card$denominator)])
      minute_table(
        pair,
        input$pair_hour,
        sub("^[^ ]+ \u00b7 ", "", day),
        input$pair_minute %||% "00",
        labels
      )
    })
    open_day <- function(row, origin) {
      shiny::req(
        active(),
        can_visit(),
        nrow(row) == 1L,
        metric_day_ok(row, last()$variables)
      )
      b <- basis()
      on_day(list(
        origin = "metrics",
        dataset_id = b$id,
        revision = b$revision,
        prepared = b$source$binding$prepared_checksum,
        participant = row$person,
        file = row$file,
        date = as.character(row$date),
        zone = b$zone,
        variable = metric_day_variable(row),
        return_id = ns(origin),
        return_group = row$period
      ))
    }
    shiny::observeEvent(
      input$timeline_day,
      open_day(timeline$model()$rows[1, ], "timeline_day")
    )
    table_routes <- shiny::reactive({
      rows <- last()$results
      if (is.null(rows)) return(character())
      at <- which(metric_day_ok(rows, last()$variables))
      stats::setNames(at, vapply(at, function(i) metric_day_id(rows[i, ]), ""))
    })
    routes <- shiny::reactive({
      days <- charts$days()
      if (is.null(days)) return(table_routes())
      c(table_routes(), stats::setNames(days$index, days$id))
    })
    handlers <- new.env(parent = emptyenv())
    shiny::observeEvent(routes(), {
      ids <- names(routes())
      for (key in setdiff(ls(handlers), ids)) {
        handlers[[key]]$destroy()
        base::remove(list = key, envir = handlers)
      }
      for (key in setdiff(ids, ls(handlers)))
        local({
          name <- key
          handlers[[name]] <- shiny::observeEvent(
            input[[name]],
            {
              open_day(last()$results[routes()[[name]], ], name)
            },
            ignoreInit = TRUE
          )
        })
    })
    list(
      last = last,
      draft = draft,
      task = task,
      focus = focus,
      settings_changed = settings_changed,
      charts = charts,
      timeline = timeline,
      routes = routes,
      project_shared = committed_shared
    )
  })
}
