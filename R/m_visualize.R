visualization_widths <- c("5 minutes" = 300, "15 minutes" = 900, "30 minutes" = 1800, "1 hour" = 3600)
visualization_styles <- c("Area to zero" = "area", "Points" = "points", "Line" = "line", "Boxplots" = "box", "Count tiles" = "tile")
visualization_comparisons <- c("Other dates for this participant" = "recording", "All selected participants" = "all",
  "Same calendar date" = "calendar", "A specific date" = "date", "No comparison" = "none")

visualization_icon <- function(name) bsicons::bs_icon(name, size = "1em", decorative = TRUE)

visualization_plot_symbol <- function(name) {
  path <- switch(name,
    area = "M2 16V13L6 10L9 12L13 4L17 8V16Z",
    points = "M3 13h.1 M7 9h.1 M10 12h.1 M13 4h.1 M17 8h.1",
    line = "M2 14L6 10L9 12L13 4L17 8",
    boxplot = "M7 2h6 M10 2v3 M5 5h10v9H5Z M5 9h10 M10 14v4 M7 18h6",
    distribution = "M3 3h4 M5 3v3 M2 6h6v6H2Z M2 9h6 M5 12v4 M3 16h4 M13 5h4 M15 5v4 M12 9h6v6h-6Z M12 12h6 M15 15v3 M13 18h4")
  if (is.null(path)) return(visualization_icon(name))
  htmltools::tag("svg", list(viewBox = "0 0 20 20", `aria-hidden` = "true", focusable = "false",
    fill = if (name == "area") "currentColor" else "none", stroke = "currentColor",
    `stroke-width` = if (name == "points") 2.8 else 1.4, `stroke-linecap` = "round", `stroke-linejoin` = "round",
    htmltools::tag("path", list(d = path))))
}

visualization_symbol_input <- function(id, label, choices, icons, descriptions, selected = NULL, multiple = FALSE,
                                       captions = NULL) {
  labels <- lapply(seq_along(choices), function(i) {
    name <- names(choices)[i]
    shiny::span(class = if (is.null(captions)) "vis-symbol" else "vis-symbol vis-captioned", visualization_plot_symbol(icons[i]),
      if (!is.null(captions)) shiny::span(`aria-hidden` = "true", captions[i]),
      shiny::span(class = "visually-hidden", paste0(name, ". ", descriptions[i])),
      shiny::span(class = "vis-symbol-tip", role = "tooltip", `aria-hidden` = "true",
        shiny::strong(name), descriptions[i]))
  })
  input <- if (multiple) shiny::checkboxGroupInput else shiny::radioButtons
  shiny::div(class = "vis-symbol-group", input(id, label, choiceNames = labels,
    choiceValues = unname(choices), selected = selected, inline = TRUE))
}

visualization_group_label <- function(name) {
  parts <- strsplit(name, "(?<=[_./-])", perl = TRUE)[[1L]]
  lapply(seq_along(parts), function(i) shiny::tagList(if (i > 1L) shiny::tags$wbr(), parts[i]))
}

visualization_swatch <- function(label, colour = NULL, kind = NULL) {
  shiny::span(class = "vis-swatch-label", shiny::tags$i(
    class = paste("vis-swatch", kind), `aria-hidden` = "true",
    style = if (!is.null(colour)) paste0("background-color:", colour)), label)
}

visualize_ui <- function(id, dataset_picker = FALSE) {
  ns <- shiny::NS(id)
  trial <- isTRUE(getOption("llw.typical_trial"))
  select <- function(key, label, choices = character(), selected = NULL)
    shiny::selectInput(ns(key), label, choices, selected = selected, selectize = FALSE, width = "100%")
  field <- function(...) shiny::div(class = "vis-field", ...)
  symbols <- function(key, ...) visualization_symbol_input(ns(key), ...)
  when <- function(condition, ...) shiny::conditionalPanel(condition, ns = ns, ...)
  temporal <- "input.view === 'patterns' && (input.family === 'timeline' || input.family === 'double')"
  distribution_view <- "input.view === 'patterns' && input.family === 'distribution'"
  measurement_plot <- "input.view !== 'coverage' && input.view !== 'overview' && !(input.view === 'patterns' && input.family === 'gaps')"
  physical <- "input.view === 'overview' || input.view === 'day' || input.view === 'coverage' || (input.view === 'patterns' && input.family !== 'distribution')"
  with_layers <- paste0("(input.view === 'day' || (", temporal, "))")
  back <- function(id) shiny::actionLink(ns(id), "Back to exposure map", icon = visualization_icon("arrow-left"))
  appearance <- shiny::div(class = "vis-appearance",
    shiny::tags$button(type = "button", class = "btn btn-outline-secondary vis-appearance-button",
      popovertarget = ns("appearance"), visualization_icon("sliders"), "Appearance"),
    shiny::div(id = ns("appearance"), class = "vis-appearance-panel", popover = "auto",
      role = "group", `aria-labelledby` = ns("appearance_title"),
      shiny::div(class = "vis-appearance-head", shiny::tags$h2(id = ns("appearance_title"), "Appearance"),
        shiny::tags$button(type = "button", class = "btn-close", popovertarget = ns("appearance"),
          popovertargetaction = "hide", `aria-label` = "Close appearance")),
      when(paste0("(", measurement_plot, ") && (input.view !== 'map' || !input.banded || output.has_levels !== 'yes')"),
        select("scale", "Measurement scale", c("Measurement default" = "auto", "Symlog" = "symlog", "Linear" = "linear"))),
      when(paste0("output.day_only !== 'yes' && (", measurement_plot, ") && (input.view !== 'map' || !input.banded)"),
        select("extent", "Measurement range", c("Plot default" = "auto", "Full dataset readings" = "dataset"))),
      when("input.view === 'map'", shiny::tagList(
        select("palette", "Map colours", c("Viridis" = "D", "Cividis" = "E", "Magma" = "A")),
        select("layout", "Map panels", c("Fit to width" = "auto", "One column" = "one", "Two columns" = "two")))),
      select("size", "Chart height", c("Standard" = "standard", "Tall" = "tall")),
      shiny::checkboxInput(ns("raw_labels"), "Use source column names", FALSE)))
  toolbar <- shiny::div(class = "vis-controls",
    shiny::div(class = "vis-toolbar", role = "group", `aria-label` = "Data selection",
      field(measurement_field(ns, select("variable", "Measurement"))),
      shiny::div(class = "vis-cell-field",
        when("input.view === 'overview'",
          field(select("overview_axis", "Time axis", c("Calendar dates" = "calendar", "From start" = "elapsed")))),
        when(paste0("input.view !== 'coverage' && input.view !== 'overview' && !((", distribution_view, ") && input.range_mode === 'day')"),
          field(select("width", "Time per cell", visualization_widths, if (trial) "900" else "3600")))),
      shiny::div(class = "vis-group-field", shiny::uiOutput(ns("group_control"))),
      shiny::div(class = "vis-dates-field",
        when(paste0("input.view === 'map' || input.view === 'typical' || input.view === 'day' || (", distribution_view, ") || output.scope_ok !== 'yes'"),
          field(select("window", "Dates per group", c("All dates" = "all", "First three dates" = "first", "Last three dates" = "last"))))),
      shiny::div(class = "vis-clock-field",
        when(paste0("output.scope_ok === 'yes' && (input.view === 'day' || input.view === 'typical' || input.view === 'patterns') && (!(",
          distribution_view, ") || input.range_mode === 'cell')"),
          when("input.view !== 'typical' || input.width === output.clock_step",
            field(select("clock", "Inspect interval"))),
          when("input.view === 'typical' && input.width !== output.clock_step",
            shiny::div(class = "vis-clock-pending", role = "status", "Updating intervals\u2026"))))),
    shiny::uiOutput(ns("measurement_notice")),
    when("output.scope_ok === 'yes' && input.view !== 'map'",
      shiny::div(class = "vis-profile-controls", role = "group", `aria-label` = "Navigation and plot controls",
        when(physical, visualization_navigation_ui(ns)),
        when("input.view === 'typical'", typical_controls(ns)),
        when("input.view === 'patterns'", symbols("family", "Plot", visualization_families,
          c("activity","layout-split","distribution","clock-history"),
          c("Follow one participant across local dates.", "Compare consecutive dates across midnight.",
            "Compare the spread of readings across groups.", "Inspect missing readings and timestamp spacing."), "timeline",
          captions = c("Timeline", "Double plot", "Distributions", "Gaps"))),
        when(distribution_view, symbols("range_mode", "Clock window",
          c("Selected cell" = "cell", "Whole day" = "day", "Custom range" = "custom"),
          c("bounding-box","clock","sliders"), c("Use the inspected time cell.", "Include all local clock times.",
            "Choose start and end times on the cell grid."), "cell", captions = c("Selected cell", "Whole day", "Custom range"))),
        when(paste(distribution_view, "&& input.range_mode === 'custom'"), shiny::div(class = "vis-clock-range",
          field(select("range_from", "From")), field(select("range_until", "Until")))),
        when("input.view === 'day'", field(select("resolution", "Day profile detail",
          c("Automatic" = "auto", "All readings" = "full", "Cell means" = "means"), "auto"))),
        when("input.view === 'day' && output.cell_means !== 'yes'", symbols("style", "Show as", visualization_styles,
          c("area","points","line","boxplot","grid-3x3"),
          c("Fill the selected profile to zero.", "Show each value at its recording time.", "Join consecutive readings.",
            "Show the spread within each time cell.", "Count values by clock time and level. Each filled slot counts once."), "area")),
        when("input.view === 'day' && output.day_only !== 'yes'", symbols("compare", "Compare with", visualization_comparisons,
          c("calendar3","people","calendar-event","calendar2-check","slash-circle"),
          c("Use other selected dates for this participant.", "Weight the selected series equally.",
            "Find other participants on this calendar date.", "Choose a participant and date.",
            "Show this participant alone."), "recording")),
        when(temporal, symbols("temporal_style", "Show as",
          c("Measurement default" = "auto", "Area to zero" = "area", "Line" = "line", "Points" = "points"),
          c("magic","area","line","points"),
          c("Use area for light and line for other measurements.", "Fill readings to zero.", "Join consecutive readings.",
            "Show individual readings."), "auto")),
        when(with_layers, shiny::div(class = "vis-layer-tools",
          symbols("layers", "Overlays", c("Photoperiod" = "solar", "States and categories" = "state"), c("moon-stars","layers"),
            c("Shade night using prepared solar information.", "Show a state, factor, text column or flag below the trace."), multiple = TRUE),
          when("input.view === 'day'", shiny::uiOutput(ns("plot_help"))))),
        when("input.view === 'day' && output.day_only !== 'yes' && input.compare === 'date'", field(select("peer", "Comparison participant and date"))),
        when(paste0(with_layers, " && input.layers && input.layers.includes('solar') && output.many_solar === 'yes'"),
          field(select("solar_column", "Photoperiod source"))),
        when(paste0(with_layers, " && input.layers && input.layers.includes('state')"),
          shiny::div(class = "vis-category-controls",
            when("output.many_state === 'yes'", field(select("state_column", "State or category"))),
            when("output.many_values === 'yes'", shiny::div(class = "vis-value-picker",
              shiny::selectizeInput(ns("state_value"), "Show value", choices = character(), width = "100%"))))))),
    shiny::div(class = "vis-scope-row",
      shiny::uiOutput(ns("metrics_return"), inline = TRUE, class = "vis-metrics-return"),
      shiny::div(class = "vis-reading-context",
        shiny::textOutput(ns("measurement_identity"), inline = TRUE),
        shiny::uiOutput(ns("scope"))),
      shiny::actionLink(ns("restore"), "Restore view defaults", icon = visualization_icon("arrow-counterclockwise"))))
  show_view <- function(...) shiny::conditionalPanel("output.scope_ok === 'yes'", ns = ns, ...)
  shiny::tags$main(class = "llw-main-shell llw-visualize",
    shiny::tags$link(rel = "stylesheet", href = lightlogweb_asset_url("css/visualize.css")),
    shiny::tags$script(src = lightlogweb_asset_url("js/visualize-hints.js")),
    shiny::tags$script(src = lightlogweb_asset_url("js/visualize-navigation.js")),
    shiny::div(class = "vis-page-head", shiny::tags$h1(shiny::textOutput(ns("title"), inline = TRUE)),
      shiny::div(class = "vis-actions", role = "group", `aria-label` = "Workspace actions",
        if (dataset_picker) shiny::uiOutput("ann_workspace", inline = TRUE),
        when("output.ready === 'yes'", appearance))),
    shiny::div(class = "vis-basis",
      if (dataset_picker) shiny::div(class = "vis-source-picker", visualization_icon("database"),
        shiny::selectInput(ns("source"), shiny::span(class = "visually-hidden", "Session dataset"),
          choices = character(), selectize = FALSE)),
      shiny::uiOutput(ns("context")),
      if (trial) shiny::tags$small(class = "td-build", paste("Local trial \u00b7", Sys.getenv("LLW_TRIAL_ID")))),
    shiny::conditionalPanel("output.ready === 'yes'", ns = ns,
      bslib::navset_tab(id = ns("view"), selected = if (trial) "typical" else "map", header = toolbar,
        bslib::nav_panel("Exposure map", value = "map", icon = visualization_icon("grid-3x3"),
          show_view(shiny::div(class = "vis-grid",
            shiny::tags$section(class = "vis-surface", shiny::tags$h2(shiny::textOutput(ns("map_title"), inline = TRUE)),
              shiny::p(class = "vis-intro", "Read each date from left to right. Select a cell to inspect a participant."),
              shiny::tags$a(class = "vis-jump", href = paste0("#", ns("guide_title")), "Jump to the guided comparison \u2193"),
              shiny::uiOutput(ns("map_page_control")),
              shiny::div(class = "vis-plot-frame", tabindex = "0", role = "region", `aria-label` = "Dated heatmaps",
                shiny::plotOutput(ns("map"), click = ns("map_click"), height = "auto")),
              when("output.has_levels === 'yes'", shiny::checkboxInput(ns("banded"), "Use light-level bands", FALSE)),
              shiny::uiOutput(ns("map_key"))),
            shiny::tags$aside(class = "vis-surface vis-guide", shiny::tags$h2("Compare patterns", id = ns("guide_title"), tabindex = "-1"),
              select("question", "Find an interval", c("When is light brightest?" = "peak", "When do days differ most?" = "spread")),
              shiny::uiOutput(ns("guide")))))),
        bslib::nav_panel("Day profile", value = "day", icon = visualization_icon("activity"),
          show_view(shiny::div(class = "vis-grid",
            shiny::tags$section(class = "vis-surface", shiny::uiOutput(ns("day_title")),
              shiny::div(class = "vis-axis-range",
                shiny::span(role = "status", shiny::textOutput(ns("day_range"), inline = TRUE)),
                when("output.day_only !== 'yes'",
                  shiny::actionButton(ns("switch_day_range"), shiny::textOutput(ns("range_action"), inline = TRUE),
                    class = "btn btn-link btn-sm"))),
              shiny::div(class = "vis-plot-frame", shiny::plotOutput(ns("trace"), click = ns("trace_click"), height = "100%")),
              shiny::uiOutput(ns("trace_note"))),
            shiny::tags$aside(class = "vis-surface vis-guide", shiny::tags$h2(shiny::textOutput(ns("readout_title"), inline = TRUE)),
              shiny::uiOutput(ns("readout")), shiny::actionButton(ns("coverage_link"), "Check coverage",
                icon = visualization_icon("calendar3"), class = "btn-primary vis-next"), back("map_link"))))),
        bslib::nav_panel("Typical day", value = "typical", icon = visualization_icon("graph-up"),
          show_view(typical_panel(ns))),
        bslib::nav_panel("Overview", value = "overview", icon = visualization_icon("distribute-vertical"),
          show_view(overview_panel(ns))),
        bslib::nav_panel("Coverage", value = "coverage", icon = visualization_icon("calendar3"),
          show_view(shiny::div(class = "vis-grid",
            shiny::tags$section(class = "vis-surface", shiny::uiOutput(ns("coverage_title")),
              shiny::p(class = "vis-intro", "Select a date or strip for exact counts, including values too rare to see. The violet diamond marks the selected day."),
              shiny::div(class = "vis-plot-frame", tabindex = "0", role = "region", `aria-label` = "Participant coverage strips",
                shiny::plotOutput(ns("coverage"), click = ns("coverage_click"), height = "auto"))),
            shiny::tags$aside(class = "vis-surface vis-guide", shiny::tags$h2("Coverage status"),
              shiny::uiOutput(ns("counts")), shiny::actionButton(ns("day_link"), "Open day profile",
                icon = visualization_icon("activity"), class = "btn-primary vis-next"), back("coverage_to_map"))))),
        bslib::nav_panel("Explore patterns", value = "patterns", icon = visualization_icon("bar-chart-line"),
          show_view(shiny::div(class = "vis-grid",
            shiny::tags$section(class = "vis-surface", shiny::uiOutput(ns("pattern_title")),
              shiny::uiOutput(ns("pattern_intro")),
              shiny::tags$a(class = "vis-jump", href = paste0("#", ns("pattern_guide_title")), "Jump to the plot summary \u2193"),
              shiny::div(class = "vis-plot-frame vis-pattern-frame", tabindex = "0", role = "region", `aria-label` = "Pattern plot",
                shiny::plotOutput(ns("pattern_plot"), click = ns("pattern_click"), height = "100%")),
              shiny::uiOutput(ns("pattern_key"))),
            shiny::tags$aside(class = "vis-surface vis-guide",
              shiny::tags$h2(id = ns("pattern_guide_title"), tabindex = "-1", shiny::textOutput(ns("pattern_heading"), inline = TRUE)),
              shiny::uiOutput(ns("pattern_readout")),
              shiny::actionButton(ns("pattern_day"), "Open day profile", icon = visualization_icon("activity"), class = "btn-primary vis-next"),
              shiny::actionLink(ns("pattern_coverage"), "Check coverage", icon = visualization_icon("calendar3")),
              back("pattern_map")))))),
      show_view(shiny::tags$details(class = "vis-settings", shiny::tags$summary("Plot settings and source"),
        shiny::uiOutput(ns("settings_note")),
        shiny::div(class = "vis-save-controls", shiny::actionButton(ns("save"), "Save this view", icon = visualization_icon("bookmark")),
          shiny::actionButton(ns("replay"), "Replay saved view", icon = visualization_icon("arrow-counterclockwise"))),
        shiny::div(role = "status", shiny::textOutput(ns("save_note"))),
        shiny::verbatimTextOutput(ns("spec"))))))
}

visualization_group_window <- function(bins, groups, window) {
  cells <- bins[bins$group %in% groups, , drop = FALSE]
  dates <- dplyr::arrange(dplyr::distinct(cells, .data$group, .data$date), .data$date)
  dates <- switch(window, first = dplyr::slice_head(dates, n = 3, by = "group"),
    last = dplyr::slice_tail(dates, n = 3, by = "group"), dates)
  dplyr::semi_join(cells, dates, by = c("group", "date"))
}

visualization_guides <- function(cells, question) {
  if (!"eligible" %in% names(cells)) cells$eligible <- cells$expected
  good <- dplyr::filter(cells, !is.na(.data$expected), .data$observed == .data$eligible, is.finite(.data$level))
  ranked <- dplyr::summarise(good, typical = stats::median(.data$level), spread = if (dplyr::n() > 1L) diff(range(.data$level)) else 0,
    days = dplyr::n(), .by = c("group", "bin"))
  if (question == "spread") ranked <- ranked[ranked$days >= 2L, , drop = FALSE]
  ranked$score <- if (question == "spread") ranked$spread else ranked$typical
  best <- ranked |> dplyr::arrange(.data$group, dplyr::desc(.data$score), .data$bin) |>
    dplyr::slice_head(n = 1, by = "group")
  examples <- dplyr::inner_join(good, best, by = c("group","bin"))
  examples$distance <- if (question == "spread") -examples$level else abs(examples$level - examples$typical)
  examples |> dplyr::arrange(.data$distance, .data$date) |> dplyr::slice_head(n = 1, by = "group") |>
    dplyr::arrange(.data$group)
}

# Read-only consumer of a committed session record. Each module instance owns its view and saved specification.
visualize_server <- function(id, dataset, active, on_prepare, on_group, sources = NULL, on_source = NULL,
                             dark = shiny::reactive(FALSE), day_request = shiny::reactive(NULL), on_summary = NULL,
                             on_metrics = NULL, measurements_hub = NULL) {
  stopifnot(shiny::is.reactive(dataset), shiny::is.reactive(active), is.function(on_prepare), is.function(on_group))
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    sync_source <- function() {
      if (is.null(sources)) return(invisible(NULL))
      shiny::freezeReactiveValue(input, "source")
      shiny::updateSelectInput(session, "source", choices = sources(), selected = dataset()$id %||% character())
    }
    if (!is.null(sources)) {
      shiny::observeEvent(list(sources(), dataset()$id), sync_source(), ignoreNULL = FALSE)
      shiny::observeEvent(input$source, {
        id <- input$source
        if (length(id) != 1L || !id %in% sources()) { sync_source(); return() }
        if (!identical(id, dataset()$id)) on_source(id)
      })
    }
    committed <- shiny::reactiveVal(NULL)
    # A results link arrives before the browser activates Visualize. Commit
    # both together so the measurement and the day tab initialize in order,
    # including the first day opened after the full plot was declined.
    active_request <- shiny::reactiveVal(NULL)
    shiny::observe({
      shiny::req(active())
      committed(dataset())
      active_request(day_request())
    }, priority = 200)
    linked_day <- shiny::reactive({
      request <- active_request()
      if (is.null(request)) return(NULL)
      record <- committed()
      if (is.null(record) || !identical(record$id, request$dataset_id) || !identical(record$revision, request$revision) ||
          !identical(sha256_raw(record$prepared_payload), request$prepared)) return(NULL)
      request
    })
    shiny::observeEvent(input$back_summary, if (!is.null(on_summary)) on_summary())
    output$metrics_return <- shiny::renderUI({
      request <- linked_day()
      if (!identical(request$origin, "metrics")) return(NULL)
      shiny::actionLink(ns("back_metrics"),
        shiny::tags$span(`data-selected-group` = request$visit, "Back to Metrics"),
        icon = visualization_icon("arrow-left"), class = "btn btn-outline-secondary btn-sm")
    })
    shiny::outputOptions(output, "metrics_return", suspendWhenHidden = FALSE)
    shiny::observeEvent(input$back_metrics, {
      shiny::req(identical(linked_day()$origin, "metrics"))
      if (!is.null(on_summary)) on_summary()
    })
    result <- shiny::reactive({
      tryCatch({
        visualization_workspace(committed(), linked_day())
      }, error = function(e) list(
        row_limit = inherits(e, c("llw_visualization_row_limit", "llw_visualization_span_limit")),
        error = if (inherits(e, "llw_error")) llw_public_message(e) else conditionMessage(e)))
    })
    basis <- shiny::reactive({ r <- result(); shiny::req(!is.null(r$basis)); r$basis })
    output$ready <- shiny::renderText(if (is.null(result()$basis)) "no" else "yes")
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)
    output$day_only <- shiny::renderText(if (isTRUE(result()$basis$day_only)) "yes" else "no")
    shiny::outputOptions(output, "day_only", suspendWhenHidden = FALSE)
    output$context <- shiny::renderUI({
      r <- result()
      if (isTRUE(r$row_limit)) return(shiny::div(class = "vis-empty", role = "status", shiny::p(r$error),
        if (is.function(on_metrics)) shiny::actionLink(ns("open_metrics"), "Open Metrics")))
      if (is.null(r$basis)) return(shiny::div(class = "vis-empty", role = "status", shiny::p(r$error),
        if (!is.null(dataset())) shiny::tagList(shiny::actionLink(ns("open_prepare"), "Open Prepare"), " \u00b7 ",
          shiny::actionLink(ns("open_group"), "Open Group"))))
      b <- r$basis
      keys <- unname(grouping_keys(legacy = TRUE)[b$keys])
      keys[is.na(keys)] <- b$keys[is.na(keys)]
      lens <- if (length(keys)) paste(keys, collapse = " + ") else "All observations"
      rule_label <- switch(b$rule, inherit = paste("Follow Prepare",lens,sep=" \u00b7 "),
        custom = paste("Display keys",lens,sep=" \u00b7 "), pooled = "One pooled group", participant = "Group by participant")
      divider <- function() shiny::span(class = "vis-divider", `aria-hidden` = "true", "/")
      shiny::tagList(shiny::span(class = "vis-source-context",
        if (is.null(sources)) shiny::span(visualization_icon("database"), b$name)
        else shiny::span(class = "visually-hidden", b$name),
        divider(), shiny::span(b$zone), divider(),
        shiny::actionLink(ns("open_prepare"), paste("Prepared revision", b$revision), title = "Open Prepare"),
        divider(), if (is.null(linked_day())) shiny::actionLink(ns("open_group"), rule_label, title = "Open Group")
          else if (identical(linked_day()$origin, "metrics")) shiny::span("Metrics day profile")
          else shiny::tagList(shiny::span("Summary day profile"), divider(),
            shiny::actionLink(ns("back_summary"), "Back to Summary", icon = visualization_icon("arrow-left")))),
        if (b$day_only) shiny::p(paste("The full dataset exceeds a plotting limit. All views here show only",
          linked_day()$file, "on", linked_day()$date, "during this visit.")),
        if (!identical(unname(b$zone), unname(b$prepared_zone))) shiny::p(paste("The applied grouping uses",b$zone,"for the clock. Prepared timestamps use",b$prepared_zone)),
        if (b$excluded) shiny::p(sprintf("%d rows lack a usable participant or timestamp.", b$excluded)))
    })
    shiny::observeEvent(input$open_prepare, on_prepare())
    shiny::observeEvent(input$open_metrics, {
      if (is.function(on_metrics) && isTRUE(result()$row_limit)) on_metrics()
    })
    shiny::observeEvent(input$open_group, on_group())
    state <- shiny::reactiveValues(groups = NULL, day = NULL, peer = NULL, clock = if (isTRUE(getOption("llw.typical_trial"))) 43200L else 0L, whole_day = FALSE,
      range_from = 21600, range_until = 36000)
    saved <- shiny::reactiveVal(NULL)
    notice <- shiny::reactiveVal("")
    mode <- shiny::reactive(input$view %||% "map")
    width <- shiny::reactive({
      w <- suppressWarnings(as.numeric(input$width %||% 3600L))
      if (w %in% visualization_widths) w else 3600L
    })
    available_groups <- shiny::reactive(sort(unique(basis()$groups)))
    group_values <- shiny::reactive(paste0(basis()$display_reference, "/", available_groups()))
    route_visit <- shiny::reactive(linked_day()$visit)
    group_id <- shiny::reactive(paste0("groups_", substr(grouping_hash(list(basis()$id, basis()$display_reference,
      basis()$rule, route_visit())),1,16)))
    group_widget_ready <- shiny::reactiveVal(NULL)
    initial_groups <- function(b) {
      request <- linked_day()
      file <- match(request$file, b$files)
      if (length(file) == 1L && !is.na(file)) return(unique(b$groups[b$rows[[file]]]))
      sort(unique(b$groups))
    }
    output$group_control <- shiny::renderUI({
      choices <- stats::setNames(group_values(), basis()$group_names[available_groups()])
      shiny::selectizeInput(ns(group_id()), "Display groups", choices = choices,
        selected = if (!is.null(linked_day())) paste0(basis()$display_reference, "/", initial_groups(basis())) else character(),
        multiple = TRUE, options = list(
          placeholder = sprintf("All groups (%d)", length(choices)),
          plugins = list("remove_button"), maxOptions = length(choices)))
    })
    shiny::outputOptions(output,"group_control",suspendWhenHidden = FALSE)
    groups <- shiny::reactive(intersect(state$groups, available_groups()))
    measurements <- shiny::reactive({
      keys <- basis()$variables
      details <- lapply(keys, function(key) dashboard_variable_metadata(committed(), key))
      labels <- if (isTRUE(input$raw_labels)) stats::setNames(keys, keys) else
        measurement_labels(committed(), keys, details)
      units <- stats::setNames(vapply(details, function(m) metadata_display_unit(m$unit), character(1)), keys)
      list(labels = labels, units = units)
    })
    link_measure <- measurement_link(input, output, session, measurements_hub, "Visualize",
      shiny::reactive({
        b <- basis()
        list(id = b$id, primary = b$primary, units = measurements()$units)
      }), active, temporary = linked_day)
    variable <- link_measure$key
    variable_choices <- function(b, selected) {
      labels <- paste0(measurements()$labels, " (", measurements()$units, ")")
      shiny::updateSelectInput(session, "variable", choices = stats::setNames(b$variables, labels), selected = selected)
    }
    shiny::observeEvent(basis(), {
      b <- basis()
      state$groups <- initial_groups(b)
      state$day <- state$peer <- NULL
      group_widget_ready(NULL)
      request <- linked_day()
      variable_choices(b, variable())
      if (!is.null(request)) {
        file <- match(request$file, b$files)
        if (!is.na(file) && identical(b$people[file], request$participant)) {
          state$day <- visualization_day_key(file, as.Date(request$date))
          shiny::updateSelectizeInput(session, group_id(), selected = paste0(b$display_reference, "/", state$groups))
          bslib::nav_select("view", "day", session = session)
          # Bring the profile into view even after scrolling a long table.
          # The visit ID prevents a delayed message targeting a previous day.
          if (identical(request$origin, "metrics"))
            session$onFlushed(function() session$sendCustomMessage("llw-metadata-focus",
              list(target = ns("back_metrics"), group_id = request$visit, preserved = TRUE)), once = TRUE)
        }
      }
      notice(if (!is.null(saved())) "A saved view is available for replay." else "")
    }, priority = 100)
    shiny::observeEvent(input[[group_id()]], {
      value <- input[[group_id()]]
      if (length(value) && all(value %in% group_values())) {
        group_widget_ready(group_id())
        state$groups <- available_groups()[match(value, group_values())]
      } else if (!length(value) && identical(group_widget_ready(),group_id())) {
        state$groups <- available_groups()
      }
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    shiny::observeEvent(input$raw_labels, variable_choices(basis(), variable()), ignoreInit = TRUE)
    measure <- shiny::reactive({
      list(label = measurements()$labels[[variable()]], unit = measurements()$units[[variable()]])
    })
    aligned_clock <- shiny::reactive({
      recipe <- committed()$recipe
      point_clock_note(recipe, preparation_variable_lineage(recipe)[[variable()]])
    })
    aligned_measure <- shiny::reactive(!is.null(aligned_clock()))
    source_grid <- shiny::reactive({
      clock <- basis()$match_clocks[[variable()]]
      !is.null(clock) && clock$step > 0 && any(obs()$between)
    })
    trace_timing <- shiny::reactive(if (source_grid())
      "Lines connect consecutive matches at their recording times. Missing values and recording gaps break the trace."
      else "Points mark isolated readings and short flat segments. Gaps stay open.")
    slot_count <- function(stat) {
      count <- session_number(stat$n)
      if (is.finite(stat$expected))
        return(paste(count, "of", session_number(stat$expected), "recording slots"))
      paste(count, ngettext(stat$n, "recording slot", "recording slots"))
    }
    slot_summary <- function(stat) {
      text <- paste(slot_count(stat), ngettext(stat$n, "has a value.", "have a value."))
      if (is.finite(stat$expected)) text else paste(text, "The expected number of slots is unknown.")
    }
    is_lux <- shiny::reactive(tolower(trimws(measure()$unit)) %in% c("lx", "lux"))
    output$measurement_identity <- shiny::renderText({
      key <- variable()
      branch <- preparation_variable_lineage(committed()$recipe)[[key]]
      if (is.null(branch) && !grepl("\u00b7", measure()$label, fixed = TRUE)) return("")
      full <- measurement_labels(committed(), key, list(dashboard_variable_metadata(committed(), key)))
      label <- if (is.null(branch)) measure()$label else full[[1L]]
      paste0(label, " (", measure()$unit, ")",
        if (length(branch$source) && !identical(key, branch$source)) paste0(" from ", branch$source))
    })
    output$title <- shiny::renderText(if (!is.null(result()$basis) && is_lux()) "Explore light exposure" else "Explore readings")
    # These can start with zero dimensions when Visualize opens first.
    for (key in c("context", "title"))
      shiny::outputOptions(output, key, suspendWhenHidden = FALSE)
    output$map_title <- shiny::renderText(paste(if (is_lux()) "Exposure" else measure()$label, "by date and clock time"))
    shiny::observeEvent(is_lux(), {
      light <- is_lux()
      peak <- if (light) "When is light brightest?" else "When are values highest?"
      shiny::updateSelectInput(session, "question", choices = stats::setNames(c("peak","spread"), c(peak,"When do days differ most?")),
        selected = input$question %||% "peak")
      shiny::updateCheckboxInput(session, "banded", label = if (light) "Use light-level bands" else "Use value bands")
    })
    obs <- shiny::reactive(visualization_observations(basis(), result()$slots, variable()))
    bins <- shiny::reactive(visualization_bins(obs(), width()))
    window <- shiny::reactive(if (mode() == "overview") "all" else input$window %||% "all")
    overview_axis <- shiny::reactive(if (identical(input$overview_axis, "elapsed")) "elapsed" else "calendar")
    window_cells <- shiny::reactive(visualization_group_window(bins(), groups(), window()))
    scope_issue <- shiny::reactive({
      if (!length(groups())) return("Choose a display group or restore the view defaults.")

      if (mode() == "overview") return(NULL)
      x <- window_cells()
      if (!nrow(x)) return("This selection contains no dates. Choose another display group or date window.")

      NULL
    })
    output$scope_ok <- shiny::renderText(if (is.null(scope_issue())) "yes" else "no")
    shiny::outputOptions(output,"scope_ok",suspendWhenHidden = FALSE)
    cells <- shiny::reactive({
      shiny::validate(shiny::need(is.null(scope_issue()), scope_issue() %||% "Choose a display group."))
      dplyr::mutate(window_cells(), day_row = -dplyr::dense_rank(.data$date), .by = "group")
    })
    output$scope <- shiny::renderUI({
      if (!is.null(scope_issue())) return(shiny::p(class = "vis-empty", role = "status", scope_issue()))
      if (mode() == "overview") return(shiny::p(class = "vis-scope", id = ns("map_scope"),
        if (basis()$day_only) "Showing the linked day only." else
          "Each line shows a full recording from the selected groups.",
        "The selected measurement affects only the counts.", basis()$zone))
      x <- cells()
      n <- length(unique(x$group))
      summary <- switch(mode(),
        typical = paste(width() / 60, "min intervals \u00b7", basis()$zone, "\u00b7", scale(), "scale \u00b7 Select a time on the plot or strip to see who contributes."),
        day = paste(focus()$label, comparison_label(), paste(scale(), "scale"), sep = " \u00b7 "),
        coverage = if (basis()$day_only) focus()$label else paste("Full span for", basis()$files[focus()$file]),
        patterns = if (family() == "distribution") paste(n, "display groups \u00b7", range_label(), "on the selected dates") else
          paste(focus()$label, if (family() != "gaps") paste(scale(), "scale") else
            if (aligned_measure()) "recording intervals and empty slots" else "timestamp spacing and missing readings", sep = " \u00b7 "),
        sprintf("%d display %s \u00b7 %d dated rows \u00b7 %s", n, if (n == 1L) "group" else "groups",
          nrow(unique(x[c("group","date")])), if (is_banded()) band_label() else paste(scale(), "scale")))
      physical <- mode() %in% c("day", "coverage") || (mode() == "patterns" && family() != "distribution")
      if (aligned_measure()) summary <- paste(summary, aligned_clock(), sep = " \u00b7 ")
      shiny::p(class = "vis-scope", id = ns("map_scope"), summary,
        if (physical && !basis()$constant && length(groups()) < length(available_groups()))
          "The navigator includes every local date for participants that contribute to your selected groups.")
    })
    day_choices <- shiny::reactive({
      slots <- shiny::req(result()$slots)
      members <- sort(unique(slots$file[slots$group %in% groups()]))
      x <- dplyr::distinct(slots[slots$file %in% members, , drop = FALSE], .data$file, .data$date)
      if (!nrow(x)) return(data.frame(file = integer(), date = as.Date(character()), key = character(), label = character()))
      x <- dplyr::reframe(x, date = seq(min(.data$date), max(.data$date), by = "day"), .by = "file")
      x$key <- visualization_day_key(x$file, x$date)
      x$label <- paste(basis()$files[x$file], format(x$date, "%d %b %Y"), sep = " \u00b7 ")
      x
    })
    focus <- shiny::reactive({
      days <- day_choices()
      shiny::validate(shiny::need(nrow(days) > 0L, "Choose a display group with data."))
      i <- match(state$day, days$key)[1L]
      days[if (is.na(i)) 1L else i, , drop = FALSE]
    })
    shiny::observeEvent(day_choices(), {
      d <- day_choices()
      key <- if (length(state$day) && state$day %in% d$key) state$day else if (nrow(d)) d$key[1] else NULL
      state$day <- key
    })
    peer_choices <- shiny::reactive({
      d <- day_choices()
      x <- d[d$key != focus()$key, , drop = FALSE]
      x[order(x$file != focus()$file, abs(as.numeric(x$date - focus()$date)), x$date), , drop = FALSE]
    })
    shiny::observeEvent(peer_choices(), {
      d <- peer_choices()
      key <- if (length(state$peer) && state$peer %in% d$key) state$peer else utils::head(d$key,1)
      state$peer <- key
      shiny::updateSelectInput(session, "peer", choices = stats::setNames(d$key, d$label), selected = key)
    })
    shiny::observeEvent(input$peer, { if (input$peer %in% peer_choices()$key) state$peer <- input$peer })
    start <- shiny::reactive(floor(state$clock / width()) * width())
    # The profiles share an optional inspection. Keep the last individual
    # cell available to Patterns even when no interval is highlighted.
    profile_mode <- shiny::reactive(mode() %in% c("day", "typical"))
    whole_day <- shiny::reactive(profile_mode() && isTRUE(state$whole_day))
    profile_start <- shiny::reactive(if (!whole_day()) start())
    range_mode <- shiny::reactive(input$range_mode %||% "cell")
    clock_range <- shiny::reactive(visualization_clock_window(range_mode(), start(), width(), state$range_from, state$range_until))
    range_label <- shiny::reactive(visualization_window_text(clock_range()))
    sync_range <- function(w) {
      bounds <- visualization_clock_window("custom", 0, w, state$range_from, state$range_until)
      times <- seq(0, 86400, by = w)
      choices <- stats::setNames(times, visualization_clock(times))
      shiny::updateSelectInput(session, "range_from", choices = utils::head(choices, -1), selected = bounds[["start"]])
      shiny::updateSelectInput(session, "range_until", choices = utils::tail(choices, -1), selected = bounds[["end"]])
    }
    # The old menu contains some of the new times. While a width change is
    # pending, do not accept a selection that its replacement would overwrite.
    output$clock_step <- shiny::renderText(as.character(width()))
    shiny::outputOptions(output, "clock_step", suspendWhenHidden = FALSE)
    shiny::observeEvent(list(width(), profile_mode()), {
      times <- seq(0, 86400 - width(), by = width())
      label <- paste(visualization_clock(times), visualization_clock(times + width()), sep = "\u2013")
      choices <- stats::setNames(as.character(times), label)
      if (profile_mode()) choices <- c("Whole day" = "day", choices)
      shiny::updateSelectInput(session, "clock", choices = choices,
        selected = if (whole_day()) "day" else as.character(start()))
      sync_range(width())
    })
    shiny::observeEvent(input$range_from, {
      s <- suppressWarnings(as.numeric(input$range_from))
      if (is.finite(s) && s >= 0 && s < 86400 && s %% width() == 0) state$range_from <- s
    })
    shiny::observeEvent(input$range_until, {
      s <- suppressWarnings(as.numeric(input$range_until))
      if (is.finite(s) && s > 0 && s <= 86400 && s %% width() == 0) state$range_until <- s
    })
    # A clock edit already selected its value in the browser. Echoing each
    # intermediate keystroke here can replace a newer selection while the
    # plot renders. Only update the widget for programmatic changes.
    shiny::observeEvent(input$clock, {
      if (identical(input$clock, "day")) {
        if (profile_mode()) state$whole_day <- TRUE
        return()
      }
      s <- suppressWarnings(as.numeric(input$clock))
      if (is.finite(s) && s >= 0 && s < 86400 && s %% width() == 0) {
        if (profile_mode()) state$whole_day <- FALSE
        state$clock <- s
      }
    }, priority = 10)
    scale_choice <- shiny::reactive(visualization_scale_choice(input$scale))
    scale <- shiny::reactive(switch(scale_choice(), auto = if (is_lux()) "symlog" else "linear", scale_choice()))
    observed_range <- shiny::reactive({
      values <- bins()$level
      values <- values[is.finite(values)]
      if (length(values)) range(values) else numeric()
    })
    output$has_levels <- shiny::renderText(if (length(observed_range())) "yes" else "no")
    shiny::outputOptions(output, "has_levels", suspendWhenHidden = FALSE)
    is_banded <- shiny::reactive(isTRUE(input$banded) && length(observed_range()) > 0L)
    palette <- shiny::reactive(if (length(input$palette) && input$palette %in% c("D", "E", "A")) input$palette else "D")
    layout <- shiny::reactive(if (length(input$layout) && input$layout %in% c("one","two")) input$layout else "auto")
    full_extent <- shiny::reactive(identical(input$extent, "dataset") && !basis()$day_only)
    reading_limits <- shiny::reactive(visualization_limits(obs()$value, include_zero = is_lux()))
    day_range <- shiny::reactive(if (full_extent()) "Y-axis uses the full dataset" else "Y-axis fits this profile")
    output$day_range <- shiny::renderText(day_range())
    output$range_action <- shiny::renderText(if (full_extent()) "Fit to this profile" else "Use full dataset range")
    shiny::observeEvent(input$switch_day_range, {
      shiny::updateSelectInput(session, "extent", selected = if (full_extent()) "auto" else "dataset")
    })
    bands <- shiny::reactive(if (is_banded()) visualization_bands(is_lux(), observed_range(), palette()))
    band_label <- shiny::reactive(if (is_lux()) "light-level bands" else "value bands")
    signature <- shiny::reactive(substr(grouping_hash(list(basis()$display_reference, basis()$rule, basis()$zone, groups(), variable(), width(),
      window(), scale(), is_banded(), palette(), layout(), full_extent())), 1, 16))
    plot_width <- function(id) {
      w <- session$clientData[[paste0("output_",ns(id),"_width")]]
      if (length(w) && is.finite(w) && w > 0) w else 800
    }
    map_width <- shiny::reactive(plot_width("map"))
    marked <- shiny::reactiveVal(NULL)
    shiny::observe({
      shiny::req(active(), mode() %in% c("day","coverage","patterns"), is.null(scope_issue()))
      f <- focus()
      if (whole_day()) marked(NULL) else
        marked(list(basis = basis()$display_reference, file = f$file, date = f$date, second = start()))
    })
    map_pages <- shiny::reactive({
      ids <- groups()
      split(ids, ceiling(seq_along(ids) / 12L))
    })
    output$map_page_control <- shiny::renderUI({
      pages <- map_pages()
      if (length(pages) <= 1L) return(NULL)
      last <- cumsum(lengths(pages))
      labels <- paste0("Groups ", last - lengths(pages) + 1, "\u2013", last, " of ", length(groups()))
      shiny::selectInput(ns("map_page"), "Map page", stats::setNames(seq_along(pages), labels),
                         width = "15rem", selectize = FALSE)
    })
    page_groups <- shiny::reactive({
      pages <- map_pages()
      page <- match(input$map_page %||% "1", names(pages), nomatch = 1L)
      shiny::req(length(pages))
      pages[[page]]
    })
    map_cells <- shiny::reactive({
      x <- cells()
      x[x$group %in% page_groups(), , drop = FALSE]
    })
    map_mark <- shiny::reactive({
      m <- marked()
      if (is.null(m) || !identical(m$basis,basis()$display_reference)) return(NULL)
      bin <- floor(m$second / width()) * width()
      x <- obs()
      members <- unique(x$group[x$file == m$file & x$date == m$date & x$second >= bin & x$second < bin + width()])
      selected <- map_cells()
      selected[selected$group %in% members & selected$date == m$date & selected$bin == bin, , drop = FALSE]
    })
    map_height <- function() {
      columns <- visualization_map_columns(map_width(), layout())
      rows <- ceiling(max(1, length(page_groups())) / columns)
      if (identical(input$size, "tall")) 228 * rows else 176 * rows
    }
    limits <- shiny::reactive(if (full_extent()) reading_limits() else visualization_limits(observed_range(), include_zero = is_lux()))
    output$map <- shiny::renderPlot(visualization_map_plot(map_cells(), basis(), width(), scale(), bands(), signature(), measure()$unit,
      limits(), map_width(), map_mark(), dark(), palette(), layout()),
      height = map_height, res = 96, alt = shiny::reactive(paste(basis()$name, "dated heatmaps for", measure()$label,
        "in", measure()$unit, "using", width()/60, "minute cells in", basis()$zone, "for", paste(basis()$group_names[page_groups()], collapse = ", "),
        ". Use the guided interval buttons as a keyboard alternative.")))
    output$map_key <- shiny::renderUI({
      if (!length(observed_range())) return(shiny::p(class = "vis-colour-key vis-key-note",
        if (aligned_measure()) "No matched values to show. Check the time rule and source column in Prepare."
        else "No observed values for this measurement. Grey marks incomplete intervals."))
      key <- if (is_banded()) {
        colours <- bands()$colours
        shiny::div(class = "vis-bands", lapply(names(colours), function(b) visualization_swatch(b, colours[[b]])))
      } else {
        colours <- ggplot2::scale_fill_viridis_c(option = palette())$palette(seq(0, 1, length.out = 32))
        ticks <- visualization_key_ticks(limits(), scale(), max(60, min(270, map_width())))
        if (scale() == "symlog") {
          marks <- visualization_symlog_marks(limits())
          marks <- marks[!marks$value %in% ticks$value, , drop = FALSE]
        }
        shiny::div(class = if (any(ticks$lane == 2L)) "vis-gradient-wrap vis-two-lanes" else "vis-gradient-wrap",
          shiny::div(class = "vis-gradient", style = paste0("background:linear-gradient(to right,", paste(colours, collapse = ","), ")")),
          if (scale() == "symlog") lapply(seq_len(nrow(marks)), function(i) shiny::span(
            class = if (marks$major[i]) "vis-tick-mark" else "vis-tick-mark vis-minor-mark", `aria-hidden` = "true",
            style = sprintf("left:%.4f%%", 100*marks$position[i]),
            title = paste(format(marks$value[i], trim = TRUE, big.mark = ",", scientific = FALSE), measure()$unit))),
          lapply(seq_len(nrow(ticks)), function(i) {
            n <- nchar(ticks$label[i])
            css <- sprintf("width:%dch;left:clamp(0px,calc(%.4f%% - %gch),calc(100%% - %dch))", n, ticks$position[i]*100, n/2, n)
            shiny::tagList(shiny::span(class = "vis-tick-mark", `aria-hidden` = "true", style = sprintf("left:%.4f%%", 100*ticks$position[i])),
              shiny::span(class = if (ticks$lane[i] == 2L) "vis-tick vis-tick-lower" else "vis-tick", style = css, ticks$label[i]))
          }))
      }
      shiny::div(class = "vis-colour-key",
        shiny::tags$strong(paste0("Mean ", measure()$label, " (", measure()$unit, ")")), key,
        shiny::span(class = "vis-key-note",
          if (is_banded() && !is_lux()) "Bands use the range of interval means across this dataset.",
          if (!is_banded() && scale() == "symlog") paste0(if (limits()[1] < 0) "Linear between \u22121 and 1 " else "Linear to 1 ", measure()$unit, ", then logarithmic."),
          if (aligned_measure()) "Grey = no value. White dot = partial. Blank = outside the group."
          else "Grey = incomplete. Blank = outside the group.",
          if (any(is.na(cells()$expected))) "A plus marks uncertain timing.",
          if (NROW(map_mark())) "Outline = inspected interval."))
    })
    go <- function(view) bslib::nav_select("view", selected = view, session = session)
    set_day <- function(key, follow = TRUE) {
      if (length(key) != 1L || !key %in% day_choices()$key) return(FALSE)
      if (follow && mode() != "typical" && !identical(key, state$day))
        typical$follow(day_choices()$file[match(key, day_choices()$key)], key)
      state$day <- key
      TRUE
    }
    visualization_navigation_server(input, session, day_choices, focus, shiny::reactive(basis()$files), set_day, route_visit)
    set_clock <- function(value) {
      s <- min(86400 - width(), max(0, floor(value / width()) * width()))
      state$clock <- s
      state$whole_day <- FALSE
      shiny::updateSelectInput(session, "clock", selected = s)
    }
    typical <- typical_server(input, output, session, mode, basis, obs, cells, groups,
      width, profile_start, set_clock, focus, set_day, go, measure, aligned_measure,
      scale, dark, plot_width, full_extent, reading_limits)
    overview <- overview_server(input, output, session, mode, basis, obs, groups, focus,
      day_choices, set_day, set_clock, go, overview_axis, dark, plot_width, measure)
    inspect <- function(group, date, bin) {
      x <- obs()
      use <- x$group %in% group & x$date == date & floor(x$second / width()) * width() == bin
      if (aligned_measure() && any(use & is.finite(x$value))) use <- use & is.finite(x$value)
      eligible <- x$file[use]
      if (!length(eligible)) return()
      file <- as.integer(names(sort(table(eligible), decreasing = TRUE))[1L])
      if (set_day(visualization_day_key(file, date))) { set_clock(bin); go("day") }
    }
    shiny::observeEvent(input$map_click, {
      hit <- input$map_click
      key <- strsplit(as.character(hit$panelvar1 %||% ""), "/", fixed = TRUE)[[1]]
      shiny::req(mode() == "map", length(key) == 2L, identical(key[1], signature()), is.finite(hit$x), is.finite(hit$y))
      group <- as.integer(key[2])
      dates <- map_cells()
      date <- unique(dates$date[dates$group == group & dates$day_row == round(hit$y)])
      if (length(date) == 1L) inspect(group, date, floor(hit$x / width()) * width())
    })
    guide <- shiny::reactive(visualization_guides(cells(), input$question %||% "peak"))
    output$guide <- shiny::renderUI({
      g <- guide()
      spread <- identical(input$question, "spread")
      if (!nrow(g)) return(shiny::p(
        if (!aligned_measure()) "No complete intervals are available for this comparison. Select a dated cell or open Day profile."
        else if (!any(is.finite(cells()$level))) "No matched values for these dates. Try another date range or measurement."
        else if (spread) "Comparing dates needs the same complete interval on at least two dates. Select a coloured cell to inspect its values."
        else "No complete intervals for this comparison. Select a coloured cell to inspect the available values."
      ))
      shiny::tagList(shiny::p(class = "vis-prompt",
        if (spread) "Find the clock interval with the largest difference between dates." else if (is_lux())
          "Compare the brightest interval on a typical day." else "Find the highest readings on a typical day.",
        "Select a row to see one contributing date."),
        if (aligned_measure()) shiny::p(class = "vis-detail",
          if (source_grid())
            "Colour shows the mean of matched values. Rankings require a value at every eligible time with no recording gaps."
          else "Colour shows the mean of matched values. Only complete intervals enter the ranking."),
        shiny::div(class = "vis-rank-head", shiny::span("Group"), shiny::span("Starts at"),
          shiny::span(paste0(if (spread) "Range" else "Median", " (", measure()$unit, ")"))),
        lapply(seq_len(nrow(g)), function(i) {
          name <- basis()$group_names[g$group[i]]
          time <- visualization_clock(g$bin[i])
          value <- format_value(g$score[i])
          shiny::actionButton(ns(paste0("pick", i)), class = "vis-rank-row",
            label = shiny::tagList(shiny::tags$strong(visualization_group_label(name)), shiny::span(time),
              shiny::span(value, visualization_icon("chevron-right"))),
            `aria-label` = paste("Inspect", measure()$label, name, "at", time, "with", if (spread) "range" else "median", value, measure()$unit))
        }),
        shiny::tags$details(class = "vis-explain", shiny::tags$summary("How intervals are chosen"),
          shiny::p(if (spread) "Each row uses the largest difference between complete date means at the same clock time. The link opens the higher date."
            else "Each row uses the highest median of complete date means at the same clock time. The link opens a date closest to that median.")))
    })
    lapply(seq_len(8), function(i) shiny::observeEvent(input[[paste0("pick",i)]], {
      g <- guide()
      if (i <= nrow(g)) inspect(g$group[i], g$date[i], g$bin[i])
    }, ignoreInit = TRUE))
    shiny::observeEvent(input$coverage_link, go("coverage"))
    shiny::observeEvent(input$day_link, go("day"))
    shiny::observeEvent(input$map_link, go("map"))
    shiny::observeEvent(input$coverage_to_map, go("map"))
    shiny::observeEvent(input$restore, {
      typical$restore()
      shiny::updateSelectInput(session, "overview_axis", selected = "calendar")
      link_measure$select(basis()$primary)
      state$groups <- available_groups()
      shiny::updateSelectizeInput(session, group_id(), selected = character())
      values <- c(variable = basis()$primary, width = "3600", scale = "auto", window = "all", question = "peak",
        extent = "auto", palette = "D", layout = "auto", size = "standard", resolution = "auto")
      for (id in names(values)) shiny::updateSelectInput(session, id, selected = values[[id]])
      shiny::updateCheckboxInput(session, "raw_labels", value = FALSE)
      radios <- c(style = "area", compare = "recording", family = "timeline", temporal_style = "auto", range_mode = "cell")
      for (id in names(radios)) shiny::updateRadioButtons(session, id, selected = radios[[id]])
      state$restore_category <- NULL
      shiny::updateCheckboxGroupInput(session, "layers", selected = character())
      state$range_from <- 21600; state$range_until <- 36000
      sync_range(3600)
      for (kind in names(overlay_choices())) {
        shiny::updateSelectInput(session, paste0(kind, "_column"), selected = utils::head(overlay_choices()[[kind]], 1))
      }
      shiny::updateCheckboxInput(session, "banded", value = FALSE)
      state$clock <- 0L
      state$whole_day <- FALSE
      shiny::updateSelectInput(session, "clock", selected = 0)
      state$day <- state$peer <- NULL
      days <- day_choices()
      if (nrow(days)) set_day(days$key[1])
      marked(NULL)
      go("map")
    })
    day <- shiny::reactive({
      f <- focus()
      x <- obs()
      x[x$file == f$file & x$date == f$date, , drop = FALSE]
    })
    compare <- shiny::reactive(if (basis()$day_only) "none" else input$compare %||% "recording")
    others <- shiny::reactive({
      x <- obs()
      f <- focus()
      x$comparison_known <- x$regular
      if (compare() == "recording") {
        scope <- dplyr::semi_join(x[x$file == f$file,], dplyr::distinct(cells(), .data$group, .data$date), by = c("group","date"))
        x <- x[x$date %in% scope$date, , drop = FALSE]
      } else if (compare() == "all") {
        x$bin <- floor(x$second / width()) * width()
        x <- dplyr::mutate(x, comparison_known = all(.data$regular) && !anyNA(.data$group), .by = c("file","date","bin"))
        dates <- dplyr::distinct(cells(), .data$group, .data$date)
        x <- dplyr::semi_join(x, dates, by = c("group","date"))
      }
      use <- switch(compare(), recording = x$file == f$file & x$date != f$date,
        all = x$group %in% groups() & !(x$file == f$file & x$date == f$date),
        calendar = x$group %in% groups() & basis()$people[x$file] != basis()$people[f$file] & x$date == f$date,
        date = visualization_day_key(x$file, x$date) %in% state$peer, none = rep(FALSE, nrow(x)))
      x[use, , drop = FALSE]
    })
    ref <- shiny::reactive(visualization_reference(others(), width()))
    direct <- shiny::reactive({
      x <- others()
      if (compare() %in% c("calendar","date") && nrow(unique(x[c("file","date")])) == 1L) x
    })
    trace_key <- shiny::reactive(paste(signature(), focus()$key, compare(), paste(state$peer, collapse = ""), paste(overlay(), collapse = ","),
      if (length(state_value())) grouping_hash(state_value()) else "",
      input$style %||% "area", compact_day(), whole_day(), sep = "/"))
    output$day_title <- shiny::renderUI(shiny::tags$h2(paste(basis()$files[focus()$file], format(focus()$date, "%A, %d %B %Y"), sep = " \u00b7 ")))
    output$plot_help <- shiny::renderUI({
      style <- input$style %||% "area"
      description <- if (compact_day()) compact_note() else if (
        nrow(day()) &&
          !all(day()$regular) &&
          style %in%
            c("area", "line")
      )
        profile_note(day()) else
        switch(
          style,
          area = "The filled area follows the profile down to zero and breaks at gaps. Points mark isolated readings and short flat segments.",
          line = "The line joins consecutive observations and breaks at gaps. Points mark isolated readings and short flat segments.",
          box = if (aligned_measure()) "Each box spans the middle 50% of aligned values in a clock interval. Its centre line is the median."
            else "Each box spans the middle 50% of readings in a clock interval. Its centre line is the median.",
          tile = if (aligned_measure()) "Darker tiles contain more filled recording slots at that clock time and level."
            else "Darker tiles contain more readings at that clock time and level.",
          if (aligned_measure()) "Each point marks a recording slot with a value."
          else "Each point is one recorded observation."
        )
      bslib::popover(shiny::tags$button(type = "button", class = "vis-help", `aria-label` = "About this plot",
        visualization_icon("info-circle")), shiny::p(description,
          if (compact_day() && !is.null(direct())) "Crosses mark the observed cell means for the comparison date."
          else if (aligned_measure() && !is.null(direct())) "Orange marks show aligned values on the comparison date."
          else if (compare() != "none") "The dashed marks show the comparison wherever it has a reference value.",
          "Click a time to inspect an interval. Choose Whole day to clear the highlight and summarize the full date."),
        title = "About this plot", placement = "bottom")
    })
    resolution <- shiny::reactive(input$resolution %||% "auto")
    compact_day <- shiny::reactive(switch(resolution(), full = FALSE, means = TRUE,
      nrow(day()) + NROW(direct()) > 65000L))
    output$cell_means <- shiny::renderText(if (mode() == "day" && compact_day()) "yes" else "no")
    shiny::outputOptions(output, "cell_means", suspendWhenHidden = FALSE)
    compact_note <- shiny::reactive(paste(
      if (resolution() == "auto") "Automatic uses cell means above 65,000 sampling slots across the displayed days. Choose All readings to see the full profile.",
      if (aligned_measure()) "Each point averages the filled recording slots in one time cell. The summary uses the individual slots."
      else "Each point averages the observed readings in one time cell. The summary uses the original readings."))
    output$trace <- shiny::renderPlot({
      plot <- visualization_profile_plot(day(), ref(), profile_start(), width(), input$style %||% "area",
        scale(), paste0(measure()$label, " (", measure()$unit, ")"), trace_key(), direct(), dark(), day_layers(), compact_day(), aligned_measure())
      if (full_extent()) plot <- plot + ggplot2::expand_limits(y = reading_limits())
      plot
    }, res = 96, alt = shiny::reactive(paste(focus()$label, measure()$label, "in", measure()$unit, "by local time in", basis()$zone,
      "with", comparison_label(), if (whole_day()) "for the whole day." else
        paste("and the interval starting at", visualization_clock(start()), "highlighted."),
      day_range(), if (compact_day()) compact_note(), overlay_description(day_layers()))))
    shiny::observeEvent(input$trace_click, {
      hit <- input$trace_click
      shiny::req(mode() == "day", identical(hit$panelvar1, trace_key()), is.finite(hit$x))
      set_clock(hit$x)
    })
    comparison_label <- shiny::reactive({
      x <- direct()
      if (!is.null(x)) return(paste(basis()$files[x$file[1L]], format(x$date[1L], "%d %b %Y"), sep = " \u00b7 "))
      names(visualization_comparisons)[match(compare(), visualization_comparisons)]
    })
    output$trace_note <- shiny::renderUI(shiny::div(
      class = "vis-key",
      visualization_swatch(focus()$label, kind = "vis-focus-mark"),
      if (nrow(ref()) || !is.null(direct()))
        visualization_swatch(
          comparison_label(),
          kind = if (
            compact_day() &&
              !is.null(direct())
          )
            "vis-peer-point" else "vis-peer-mark"
        ),
      if (!whole_day()) visualization_swatch("Inspected interval", kind = "vis-interval-mark"),
      overlay_key(day_layers()),
      if (compact_day()) shiny::p(class = "vis-detail", compact_note()) else if (
        nrow(day()) &&
          !all(day()$regular) &&
          (input$style %||% "area") %in% c("area", "line")
      )
        shiny::p(class = "vis-detail", profile_note(day()))
      else if (aligned_measure() && (input$style %||% "area") %in% c("area", "line"))
        shiny::p(class = "vis-detail", trace_timing()),
      if (!any(is.finite(day()$value)))
        shiny::p(if (aligned_measure()) "No recording slots have a value for this date."
          else "This date has no observed readings for the selected measurement.")
    ))
    format_value <- function(x) if (length(x) && is.finite(x)) format(signif(x,4), trim = TRUE, big.mark = ",") else "Unavailable"
    output$readout_title <- shiny::renderText(if (whole_day()) "Whole day" else "Inside this interval")
    profile_stats <- shiny::reactive(inspect_interval(day(), profile_start(), width()))
    comparison_stats <- shiny::reactive(inspect_interval(others(), profile_start(), width()))
    output$readout <- shiny::renderUI({
      own <- profile_stats()
      peer <- comparison_stats()
      aligned <- aligned_measure()
      period <- if (whole_day()) format(focus()$date, "%d %b %Y") else
        paste0(visualization_clock(start()), "\u2013", visualization_clock(start() + width()))
      outside <- FALSE
      if (!whole_day() && !own$n && !is.finite(own$expected)) {
        span <- coverage()
        source <- obs()
        source <- source[source$file == focus()$file, , drop = FALSE]
        edge <- range(source$instant)
        local <- visualization_local_clock(edge, basis()$zone)
        outside <- (focus()$date == local$date[1] && start() + width() <= local$second[1]) ||
          (focus()$date == local$date[2] && start() >= local$second[2] + if (span$regular) span$epoch else 0)
        if (span$regular) own$expected <- 0L
      }
      row <- function(name, s) shiny::tags$tr(shiny::tags$th(scope = "row", name),
        lapply(s[c("min","median","max")], function(v) shiny::tags$td(if (is.finite(v)) format_value(v) else
          shiny::tags$abbr(title = if (aligned) "No filled recording slots for this selection"
            else "No observed readings for this selection", "N/A"))))
      reference_note <- if (compare() != "none") {
        if (!is.null(direct())) {
          if (aligned) {
            if (peer$n) sprintf("%s averaged %s %s across %s.",
              comparison_label(), format_value(peer$mean), measure()$unit, slot_count(peer))
            else paste(comparison_label(), "has no filled recording slots for this selection.")
          } else {
            count <- if (is.finite(peer$expected)) sprintf("%d of %d expected readings",peer$n,peer$expected) else
              sprintf("%d observed readings",peer$n)
            if (peer$n) sprintf("%s averaged %s %s from %s.",comparison_label(),format_value(peer$mean),measure()$unit,count) else
              paste(comparison_label(),"has no observed readings for this selection.")
          }
        } else if (whole_day()) {
          if (nrow(ref()) && aligned) "The table pools filled comparison slots for the whole day. The dashed marks use complete intervals only."
          else if (nrow(ref())) "The table pools comparison readings for the whole day. The dashed marks use complete intervals only." else
            "No complete intervals contributed to the dashed reference."
        } else {
          summary <- ref()
          value <- summary[summary$bin == start(), , drop = FALSE]
          if (nrow(value)) sprintf("Dashed reference: %s %s from %d %s and %d complete %s.",
            format_value(value$level),measure()$unit,value$recordings,"series",
            value$dates,if(value$dates == 1) "day interval" else "day intervals") else
            "No complete interval contributed to the dashed reference at this time."
        }
      }
      shiny::tagList(shiny::p(class = "vis-intro", paste(period, "\u00b7", basis()$zone)),
        shiny::div(class = "vis-reading", shiny::tags$small(paste("Mean", measure()$label)),
          shiny::div(class = "vis-value", format_value(own$mean), if (is.finite(own$mean)) shiny::tags$small(measure()$unit))),
        shiny::p(if (outside) "Outside the selected time span." else if (aligned)
          paste(slot_summary(own), if (source_grid())
            "Slots between source readings stay empty." else "Unmatched times count as missing.") else
          if (is.finite(own$expected)) sprintf("%d of %d expected readings observed.",own$n,own$expected) else
          sprintf("%d readings observed. The expected count is unavailable.",own$n)),
        shiny::div(class = "vis-table-wrap", shiny::tags$table(class = "vis-stat-table vis-interval-stats",
          shiny::tags$caption(paste0(if (aligned) "Values in recording slots for " else "Observed readings for ",
            measure()$label, " (", measure()$unit, ")")),
          shiny::tags$thead(shiny::tags$tr(lapply(c("Selection","Min","Median","Max"), shiny::tags$th))),
          shiny::tags$tbody(row(shiny::tagList(basis()$files[focus()$file], shiny::tags$small(format(focus()$date,"%d %b"))), own),
            if (compare() != "none") row(if (!is.null(direct())) shiny::tagList(basis()$files[direct()$file[1L]],
              shiny::tags$small(format(direct()$date[1L], "%d %b"))) else comparison_label(), peer)))),
        if (!is.null(reference_note)) shiny::p(class = "vis-reference", reference_note),
        if (compare() != "none" && is.null(direct())) shiny::p(class = "vis-detail",
          if (aligned) paste("Across the comparison,", slot_summary(peer))
          else sprintf("The table includes %d observed comparison readings.", peer$n)))
    })
    coverage <- shiny::reactive(visualization_coverage(obs(), focus()$file, basis()$zone))
    coverage_key <- shiny::reactive(paste(signature(), focus()$file, sep = "/"))
    output$coverage_title <- shiny::renderUI(shiny::tagList(
      shiny::tags$h2(paste(basis()$files[focus()$file], measure()$label, sep = " \u00b7 ")),
      if (!is.null(coverage()$strips)) shiny::p(class = "vis-intro",
        "In each 15-minute block, colour height shows the share of recording slots in each category.")))
    output$coverage <- shiny::renderPlot(visualization_coverage_plot(coverage(), focus()$date, coverage_key(), plot_width("coverage"), dark()),
      height = function() max(250, min(900, 80 + 27 * nrow(coverage()$days))), res = 96,
      alt = shiny::reactive(paste("Coverage for", focus()$label, ". Use the date selector to inspect a strip.")))
    shiny::observeEvent(input$coverage_click, {
      hit <- input$coverage_click
      shiny::req(mode() == "coverage", identical(hit$panelvar1, coverage_key()), is.finite(hit$y))
      dates <- rev(coverage()$days$date)
      row <- round(hit$y)
      if (row >= 1L && row <= length(dates)) set_day(visualization_day_key(focus()$file, dates[row]))
    })
    output$counts <- shiny::renderUI({
      cov <- coverage()
      whole <- !basis()$day_only
      d <- focus()$date
      status <- c("Above zero","Measured zero","Below zero","Missing")
      counts <- function(x) tabulate(match(x, status), length(status))
      today <- counts(cov$states$state[cov$states$date == d]); total <- counts(cov$states$state)
      outside <- (cov$days$hours - (cov$days$inside_end - cov$days$inside_start)) * 60
      shiny::tagList(shiny::p(class = "vis-intro", if (cov$regular) paste("Estimated recording interval", cov$epoch, "seconds.") else
          "Irregular or unknown sampling. In-file gaps have no reliable expected count."),
        if (aligned_measure()) shiny::p(class = "vis-detail",
          "Coverage uses the prepared recording clock. Missing includes unmatched times, even when the source recorded regularly."),
        shiny::div(class = "vis-table-wrap", shiny::tags$table(class = "vis-stat-table vis-status",
          shiny::tags$caption(paste("Selected day", focus()$label, sep = " \u00b7 ")),
          shiny::tags$thead(shiny::tags$tr(lapply(c(if (aligned_measure()) "Slots" else "Readings","Selected day", if (whole) "Full span"), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_along(status), function(i) shiny::tags$tr(
            shiny::tags$th(scope = "row", visualization_swatch(status[i],visualization_colour()[[status[i]]])),
            shiny::tags$td(format(today[i], big.mark = ",")), if (whole) shiny::tags$td(format(total[i], big.mark = ","))))),
          shiny::tags$tfoot(shiny::tags$tr(
            shiny::tags$th(scope = "row", visualization_swatch("Outside file",visualization_colour()[["Outside file"]])),
            shiny::tags$td(paste(format_value(outside[cov$days$date == d]), "min")),
            if (whole) shiny::tags$td(paste(format_value(sum(outside)), "min")))))),
        shiny::p(class = "vis-detail", if (whole) "Counts cover the selected date and the full span. ",
          "Outside-file time is shown in minutes."))
    })
    family <- shiny::reactive({
      key <- input$family %||% "timeline"
      if (key %in% visualization_families) key else "timeline"
    })
    overlay_choices <- shiny::reactive(visualization_overlay_choices(basis()$data, basis()$attached_states))
    overlay <- shiny::reactive({
      active <- intersect(c("solar","state"), input$layers)
      vapply(stats::setNames(active, active), function(kind) {
        choices <- overlay_choices()[[kind]]
        chosen <- input[[paste0(kind, "_column")]]
        if (length(chosen) && chosen %in% choices) chosen else if (length(choices)) choices[[1L]] else paste0("missing_", kind)
      }, character(1))
    })
    lapply(c("solar","state"), function(kind) {
      id <- paste0(kind, "_column")
      flag <- paste0("many_", kind)
      output[[flag]] <- shiny::renderText(if (length(overlay_choices()[[kind]]) > 1L) "yes" else "no")
      shiny::outputOptions(output, flag, suspendWhenHidden = FALSE)
      shiny::observeEvent(overlay_choices(), {
        choices <- overlay_choices()[[kind]]
        selected <- input[[id]]
        if (kind == "state") {
          added <- setdiff(basis()$attached_states, state$previous_attached)
          if (length(added)) selected <- utils::tail(added, 1)
          state$previous_attached <- basis()$attached_states
        }
        if (!length(selected) || !selected %in% choices) selected <- utils::head(choices, 1)
        shiny::updateSelectInput(session, id, choices = choices, selected = selected)
      })
    })
    # A long list of categories stays on the server. Keep exact values,
    # including blank text, separate from the "all values" option.
    category_values <- shiny::reactive({
      key <- as.list(overlay())$state
      if (!length(key) || !key %in% overlay_choices()$state) return(NULL)
      values <- unique(as.character(basis()$data[[key]]))
      values <- values[!is.na(values)]
      if (length(values) > 8L) sort(values)
    })
    output$many_values <- shiny::renderText(if (length(category_values())) "yes" else "no")
    shiny::outputOptions(output, "many_values", suspendWhenHidden = FALSE)
    show_category <- function(value) if (nzchar(trimws(value))) value else "(blank)"
    state_value <- shiny::reactive({
      token <- input$state_value
      if (!length(token) || !startsWith(token, "v")) return(NULL)
      value <- substring(token, 2L)
      if (value %in% category_values()) value
    })
    set_categories <- function(selected = NULL) {
      values <- category_values()
      if (!length(values)) return()
      choices <- c("All values" = "all", stats::setNames(paste0("v", values),
        ifelse(nzchar(trimws(values)), values, "(blank)")))
      token <- if (length(selected) && selected %in% values) paste0("v", selected) else "all"
      shiny::updateSelectizeInput(session, "state_value", choices = choices, selected = token, server = TRUE)
    }
    shiny::observeEvent(category_values(), {
      key <- as.list(overlay())$state
      restore <- state$restore_category
      set_categories(if (identical(key, restore$key)) restore$value)
      state$restore_category <- NULL
    })
    layers_for <- function(x, clock_axis) {
      keys <- as.list(overlay())
      visualization_plot_overlays(x, basis(), keys$solar, keys$state, clock_axis, state_value())
    }
    day_layers <- shiny::reactive({
      x <- day()
      x$panel <- rep(trace_key(), nrow(x))
      x$x <- x$second
      layers_for(x, TRUE)
    })
    temporal_layers <- shiny::reactive(layers_for(pattern_panels(), family() == "double"))
    overlay_description <- function(layers) {
      keys <- as.list(overlay())
      paste(c(if (!is.null(keys$solar)) {
        if (keys$solar == "missing_solar") "To show night, add a photoperiod in Prepare with a documented location."
        else paste(if (NROW(layers$night)) "Night uses prepared solar times." else "No night shading for these dates.",
          visualization_overlay_source(committed(), keys$solar) %||% "")
      }, if (!is.null(keys$state)) {
        if (!keys$state %in% overlay_choices()$state) "Choose a prepared category column to show its values below the trace."
        else if (!NROW(layers$states) && length(state_value()))
          paste("No rows match", keys$state, "=", show_category(state_value()), "in this window.")
        else if (!NROW(layers$states)) paste("No known values for", keys$state, "in this window.")
        else if (isTRUE(layers$combined)) "More than eight categories share this band. Choose a value above to see when it occurs."
        else if (length(state_value())) "Only the selected category is marked. All light readings are retained."
        else if (keys$state %in% basis()$attached_states)
          "States can label explicit gaps. Missing light readings stay missing."
        else "The band shows values on existing rows. Blank stretches have no recorded category."
      }), collapse = " ")
    }
    overlay_key <- function(layers) {
      keys <- as.list(overlay())
      shiny::tagList(if (NROW(layers$night)) visualization_swatch("Night", if (dark()) "#39494e" else "#dedede"),
        lapply(sort(unique(layers$states$level)), function(level)
          visualization_swatch(paste(keys$state, show_category(level), sep = " \u00b7 "),
            layers$palette[[match(level, names(layers$palette))]])),
        if (length(keys)) shiny::p(class = "vis-detail", overlay_description(layers)))
    }
    temporal_window <- shiny::reactive(visualization_temporal_window(obs(), focus()$file, focus()$date,
      if (family() == "double") 4L else 7L, if (family() == "double") 2L else 1L))
    pattern_rows <- shiny::reactive(temporal_window()$data)
    temporal_style <- shiny::reactive(switch(input$temporal_style %||% "auto", area = "area", line = "line",
      points = "points", if (is_lux()) "area" else "line"))
    pattern_signature <- shiny::reactive(substr(grouping_hash(list(signature(), family(), focus()$key, start(),
      if (family() == "distribution") clock_range(), overlay(), state_value(), temporal_style())), 1, 16))
    pattern_panels <- shiny::reactive(visualization_pattern_panels(pattern_rows(), family() == "double", pattern_signature()))
    distribution <- shiny::reactive({
      bounds <- clock_range()
      duration <- bounds[["end"]] - bounds[["start"]]
      if (duration < 0) duration <- duration + 86400
      visualization_distributions(obs(), cells(), bounds[["start"]], duration)
    })
    distribution_dates <- shiny::reactive({
      dates <- unique(cells()[c("group","date")])
      span <- paste(format(range(dates$date), "%d %b %Y"), collapse = " to ")
      window_label <- switch(window(), first = "first three dates per group", last = "last three dates per group", "all dates per group")
      sprintf("%d group-date combinations from %s (%s)", nrow(dates), span, window_label)
    })
    gaps <- shiny::reactive(visualization_gaps(pattern_rows(), basis()$data))
    pattern_issue <- shiny::reactive({
      if (family() == "distribution") {
        if (diff(clock_range()) == 0) return("Choose different start and end times, or select Whole day to include all times.")
        if (!sum(distribution()$n)) return("No readings in this clock interval for the selected groups and dates. Choose another interval or measurement.")
        return(NULL)
      }
      x <- pattern_rows()
      if (!nrow(x)) return("This date window has no retained timestamps. Choose another date.")
      if (nrow(x) > 65000L) return("This window exceeds 65,000 sampling slots. Open Day profile for the selected date, or choose Distributions to compare groups.")
      if (family() == "double" && min(x$date) == max(x$date)) return("A double plot needs two consecutive local dates. Choose Multi-day timeline to see this date.")
      if (family() != "gaps" && !any(is.finite(x$value))) return("This measurement has no observed readings in this time window. Gaps and timing shows the retained timestamps.")
      NULL
    })
    pattern_label <- shiny::reactive(names(visualization_families)[match(family(), visualization_families)])
    output$pattern_title <- shiny::renderUI(shiny::tags$h2(if (family() == "distribution")
      paste(measure()$label, "by display group") else paste(basis()$files[focus()$file], pattern_label(), sep = " \u00b7 ")))
    output$pattern_heading <- shiny::renderText(switch(family(), timeline = "Across these dates", double = "Across midnight",
      distribution = "Compare distributions", gaps = "Inspect gaps"))
    output$pattern_intro <- shiny::renderUI({
      explanation <- switch(family(), timeline = "Follow the participant across local dates. Select a time to inspect its interval.",
        double = "Each row pairs consecutive dates. Follow the trace through the violet midnight line. Select either half to inspect its date.",
        distribution = if (clock_range()[["end"]] < clock_range()[["start"]])
          "Each displayed date contributes its late and early clock hours. Select a box to inspect a contributing participant."
          else if (aligned_measure()) "Compare aligned values within the chosen clock window on each displayed date. Select a box to inspect a contributing participant."
          else "Compare observed readings within the chosen clock window on each displayed date. Select a box to inspect a contributing participant.",
        gaps = if (aligned_measure()) "Points show the seconds between recording timestamps. Crosses mark slots without a value, including unmatched times."
          else "Each point shows the seconds since the previous retained timestamp. Select a time to inspect it.")
      shiny::p(class = "vis-intro", explanation,
        if (family() != "distribution" && temporal_window()$shortened && nrow(pattern_rows()) <= 65000L)
          "The plot uses a shorter window around the selected date to keep individual readings visible.")
    })
    output$pattern_plot <- shiny::renderPlot({
      shiny::req(mode() == "patterns")
      issue <- pattern_issue()
      shiny::validate(shiny::need(is.null(issue), issue %||% ""))
      key <- pattern_signature(); pixels <- plot_width("pattern_plot")
      label <- paste0(measure()$label, " (", measure()$unit, ")")
      plot <- switch(family(),
        distribution = visualization_distribution_plot(distribution(), basis()$group_names, scale(), label, key, dark(), pixels),
        gaps = visualization_gap_plot(gaps(), pattern_rows(), key, basis()$zone, dark(), pixels, focus()$date, start(), width()),
        visualization_temporal_plot(pattern_panels(), basis(), temporal_layers(), focus()$date, start(), width(), scale(), label,
          family() == "double", dark(), pixels, temporal_style()))
      if (full_extent() && family() != "gaps") plot <- plot + ggplot2::expand_limits(y = reading_limits())
      plot
    }, res = 96, alt = shiny::reactive({
      if (!is.null(pattern_issue())) return(pattern_issue())
      clock <- paste(visualization_clock(start()), visualization_clock(start() + width()), sep = "\u2013")
      if (family() == "distribution") return(paste0("Distributions of ", measure()$label, " (", measure()$unit,
        ") for ", length(groups()), " display groups (", paste(basis()$group_names[groups()], collapse = ", "),
        "). Clock interval ", range_label(), " in ", basis()$zone, ", across ", distribution_dates(), "."))
      x <- pattern_rows()
      dates <- if (nrow(x)) paste(format(range(x$date), "%d %b %Y"), collapse = " to ") else "no retained dates"
      paste(pattern_label(), "for", basis()$files[focus()$file], "from", dates, "in", basis()$zone,
        if (family() == "gaps" && aligned_measure()) "showing recording intervals in seconds and slots without a value."
        else if (family() == "gaps") "showing timestamp spacing in seconds and missing readings."
        else paste("showing", measure()$label, "in", measure()$unit, overlay_description(temporal_layers())),
        "Selected", format(focus()$date, "%A"), focus()$label, clock)
    }))
    output$pattern_key <- shiny::renderUI({
      if (!is.null(pattern_issue())) return(NULL)
      if (family() == "distribution") return(shiny::p(class = "vis-detail", "Box = middle 50% \u00b7 Centre line = median \u00b7 Whiskers = minimum and maximum."))
      if (family() == "gaps") return(shiny::div(class = "vis-key", visualization_swatch("Timestamp spacing", kind = "vis-focus-mark"),
        if (gaps()$regular) visualization_swatch(if (aligned_measure()) "Recording interval" else "Expected spacing", kind = "vis-midnight-mark"),
        if (nrow(gaps()$missing)) visualization_swatch(if (aligned_measure()) "\u00d7 Empty slot at baseline" else "\u00d7 Missing reading at baseline", "#ad5319"),
        visualization_swatch("Inspected interval", kind = "vis-interval-mark")))
      shiny::div(class = "vis-key", visualization_swatch(basis()$files[focus()$file], kind = "vis-focus-mark"),
        visualization_swatch("Inspected interval", kind = "vis-interval-mark"),
        if (family() == "double") visualization_swatch("Midnight", kind = "vis-midnight-mark"),
        overlay_key(temporal_layers()))
    })
    inspect_pattern_day <- function(file, date, second) {
      if (set_day(visualization_day_key(file, date))) { set_clock(second); go("day") }
    }
    open_distribution <- function(i) {
      d <- distribution()
      if (i >= 1L && i <= nrow(d) && d$n[i] > 0) inspect_pattern_day(d$file[i], d$date[i], d$second[i])
    }
    shiny::observeEvent(input$pattern_click, {
      h <- input$pattern_click
      shiny::req(mode() == "patterns", is.null(pattern_issue()), is.finite(h$x))
      parts <- strsplit(h$panelvar1 %||% "", "|", fixed = TRUE)[[1]]
      shiny::req(length(parts) >= 1L, identical(parts[1], pattern_signature()))
      if (family() == "distribution") { open_distribution(round(h$x)); return() }
      if (family() == "double") {
        shiny::req(length(parts) == 2L, h$panelvar1 %in% unique(pattern_panels()$panel), h$x >= 0, h$x < 172800)
        date <- as.Date(parts[2]) + floor(h$x / 86400); second <- h$x %% 86400
      } else {
        clock <- visualization_local_clock(as.POSIXct(h$x, origin = "1970-01-01", tz = basis()$zone), basis()$zone)
        date <- clock$date; second <- clock$second
      }
      shiny::req(date >= min(pattern_rows()$date), date <= max(pattern_rows()$date))
      if (set_day(visualization_day_key(focus()$file, date))) set_clock(second)
    })
    lapply(seq_len(8), function(i) shiny::observeEvent(input[[paste0("pattern_pick", i)]], {
      shiny::req(mode() == "patterns", is.null(pattern_issue()))
      if (family() == "distribution") open_distribution(i)
      if (family() == "gaps" && i <= nrow(gaps()$runs)) {
        r <- gaps()$runs[i,]
        inspect_pattern_day(focus()$file, r$date, r$second)
      }
    }, ignoreInit = TRUE))
    output$pattern_readout <- shiny::renderUI({
      issue <- pattern_issue()
      if (!is.null(issue)) return(shiny::p(class = "vis-intro", issue))
      time <- paste(visualization_clock(start()), visualization_clock(start() + width()), sep = "\u2013")
      if (family() == "distribution") {
        d <- distribution()
        return(shiny::tagList(shiny::p(class = "vis-intro", paste(range_label(), "local time \u00b7", measure()$unit)),
          shiny::p(if (aligned_measure()) "Each recording slot with a value counts once." else "Each observed reading counts once.",
            "Select a group to open the date whose median is closest to the group median."),
          shiny::div(class = "vis-rank-head", shiny::span("Group"),
            shiny::span(if (aligned_measure()) "Filled slots" else "Readings"), shiny::span("Median")),
          lapply(seq_len(nrow(d)), function(i) {
            row <- shiny::tagList(shiny::tags$strong(visualization_group_label(basis()$group_names[d$group[i]])), shiny::span(format(d$n[i], big.mark = ",")),
              shiny::span(if (d$n[i]) format_value(d$midpoint[i]) else "N/A"))
            if (d$n[i]) shiny::actionButton(ns(paste0("pattern_pick",i)), row, class = "vis-rank-row")
            else shiny::div(class = "vis-rank-head", row)
          })))
      }
      x <- pattern_rows()
      dates <- range(x$date)
      period <- paste(format(dates, "%a %d %b %Y"), collapse = " to ")
      selected <- shiny::p(class = "vis-detail", paste("Selected", basis()$files[focus()$file],
        format(focus()$date, "%a %d %b %Y"), time, sep = " \u00b7 "))
      if (family() == "gaps") {
        g <- gaps()
        spacing <- g$timing$spacing[is.finite(g$timing$spacing)]
        return(shiny::tagList(shiny::p(class = "vis-intro", period),
          shiny::div(class = "vis-reading", shiny::tags$small(if (aligned_measure())
            if (g$regular) "Recording slots without a value" else "Timestamps without a value"
            else "Missing readings"),
            shiny::div(class = "vis-value", format(nrow(g$missing), big.mark = ","))),
          if (aligned_measure()) shiny::p(class = "vis-detail",
            "This includes unmatched times and recording gaps. A slower source can leave slots empty even with complete data."),
          shiny::p(if (g$regular && aligned_measure()) sprintf("Recording interval \u00b7 %s seconds.", format_value(g$epoch))
            else if (g$regular) sprintf("Expected spacing is %s seconds.", format_value(g$epoch)) else
            "Timing is irregular or unknown. Only missing values at retained timestamps can be counted."),
          if (length(spacing)) shiny::p(paste("The longest observed spacing was", format_value(max(spacing)), "seconds.")),
          if (nrow(g$runs)) shiny::tagList(shiny::p(class = "vis-detail",
            if (aligned_measure()) "Open the first empty slot in a run. Up to five runs are shown, longest first."
            else "Open a gap at its first missing reading. Up to five are shown, longest first."),
            lapply(seq_len(min(5L,nrow(g$runs))), function(i) shiny::actionButton(ns(paste0("pattern_pick",i)),
              shiny::tagList(shiny::strong(format(g$runs$date[i], "%d %b")), shiny::span(visualization_clock(g$runs$second[i])),
                shiny::span(paste(g$runs$n[i], if (aligned_measure()) "empty" else "missing"))), class = "vis-rank-row"))),
          selected))
      }
      s <- visualization_stats(day()[day()$second >= start() & day()$second < start() + width(), , drop = FALSE])
      shiny::tagList(shiny::p(class = "vis-intro", period), selected,
        shiny::div(class = "vis-reading", shiny::tags$small(paste("Mean", measure()$label, "in this interval")),
          shiny::div(class = "vis-value", if (s$n) format_value(s$mean) else "N/A", " ", shiny::tags$small(measure()$unit))),
        shiny::p(if (aligned_measure()) slot_summary(s)
          else if (is.finite(s$expected)) sprintf("%d of %d expected readings observed.", s$n, s$expected) else paste(s$n, "observed readings.")),
        if (family() == "double") shiny::p(class = "vis-detail", "The second date repeats at the start of the next row. Both appearances refer to the same readings."),
        if (!all(x$regular)) shiny::p(class = "vis-detail", "Timing is uncertain. Individual timestamps are shown as points."))
    })
    shiny::observeEvent(input$pattern_day, go("day"))
    shiny::observeEvent(input$pattern_coverage, go("coverage"))
    shiny::observeEvent(input$pattern_map, go("map"))
    settings <- shiny::reactive({
      b <- basis(); f <- focus()
      list(version = 2L, dataset = b$id, dataset_name = b$name, revision = b$revision,
        prepared = b$binding$prepared_checksum, recipe = b$binding$recipe, display_reference = b$display_reference,
        grouping_mode = b$rule, keys = as.list(b$keys), timezone = b$zone, variable = variable(), unit = measure()$unit,
        cadence_seconds = if (all(day()$regular) && nrow(day())) day()$epoch[1L] else NA_real_,
        aligned_slots = aligned_measure(), match_clock = b$match_clocks[[variable()]],
        display_groups = as.list(b$group_names[groups()]), file = b$files[f$file], date = as.character(f$date),
        view = mode(), bin_seconds = width(), start_seconds = start(), whole_day = whole_day(),
        typical = if (mode() == "typical") typical$settings(),
        overview_axis = if (mode() == "overview") overview_axis(),
        scale = scale(), scale_choice = scale_choice(),
        rendered_label = measure()$label, raw_labels = isTRUE(input$raw_labels),
        extent = if (full_extent()) "dataset" else "auto", reading_limits = if (full_extent()) reading_limits(),
        palette = palette(), layout = layout(), size = input$size %||% "standard",
        renderer = "static ggplot", resolution_choice = resolution(),
        day_resolution = if (mode() == "day" && compact_day()) "observed cell means" else "native",
        bands = is_banded(), band_labels = if (is_banded()) as.list(names(bands()$colours)),
        fill_limits = if (mode() == "map" && length(observed_range())) limits(),
        date_window = window(), question = input$question %||% "peak", geometry = input$style %||% "area", comparison = compare(),
        pattern = family(), overlays = as.list(overlay()), state_value = state_value(), distribution_window = range_mode(),
        distribution_clock = as.list(clock_range()), custom_from = state$range_from, custom_until = state$range_until,
        temporal_style_choice = input$temporal_style %||% "auto",
        temporal_geometry = if (mode() == "patterns" && family() %in% c("timeline","double")) temporal_style(),
        pattern_scope = if (mode() == "patterns" && family() != "distribution" && nrow(pattern_rows())) as.character(range(pattern_rows()$date)),
        pattern_statistic = if (mode() == "patterns") switch(family(), gaps = "Elapsed seconds between retained timestamps",
          distribution = if (aligned_measure()) "Equal weight per recording slot with a value in the selected clock interval. Type 7 quartiles, minimum and maximum."
            else "Equal weight per finite reading in the selected clock interval. Type 7 quartiles, minimum and maximum.",
          if (aligned_measure()) "Aligned values at recording timestamps" else "Individual prepared readings at their original timestamps"),
        peer = if (length(state$peer)) day_choices()$label[match(state$peer,day_choices()$key)] else NULL)
    })
    output$spec <- shiny::renderText(jsonlite::toJSON(settings(), auto_unbox = TRUE, pretty = TRUE, null = "null"))
    output$settings_note <- shiny::renderUI({
      if (mode() == "overview") return(shiny::p(
        "Lines connect the first and last prepared timestamps. A gap marks an explicit gap row or a missing scheduled timestamp on a regular clock.",
        "Short gaps appear as ticks. A missing measurement on a recorded row affects only the counts.",
        "From start aligns recordings by elapsed time. The selected date follows local midnight."))
      if (mode() == "typical") return(shiny::p(
        typical_text(typical$choice()), "\u00b7", measure()$label, "\u00b7", basis()$zone,
        "\u00b7 Local intervals include their start and exclude their end.",
        "The line and shading use the same contributions. Central percentages leave equal tails.",
        "Standard deviation bands are centred on the mean. Shading describes variation in the data."))
      if (mode() == "coverage" && basis()$day_only) return(shiny::p("Coverage uses the selected date only."))
      if (mode() == "coverage") return(shiny::p(paste("Coverage for", basis()$files[focus()$file], "uses the first and last retained timestamps.",
        "Each row is one local calendar date in", basis()$zone, "and reports the selected day alongside the full span.")))
      if (mode() == "day") return(shiny::p(paste("The profile shows", measure()$label, "from", variable(),
        "in", measure()$unit, "for", focus()$label, "in", basis()$zone, "."),
        if (compact_day()) compact_note() else if (aligned_measure())
          "The table counts each recording slot with a value once, including any repeated matches."
        else if (whole_day()) "The table uses all finite readings on the selected local date." else "The interval table uses finite original observations.",
        if (source_grid()) "For comparisons, complete intervals have all eligible matches and no recording gaps.",
        "Aggregated references use medians of complete intervals."))
      if (mode() == "patterns") {
        if (!is.null(pattern_issue())) return(shiny::p(pattern_issue()))
        if (family() == "distribution") return(shiny::p(sprintf("%s counts once in the %s local window across %s, in %s. The start is included and the end is excluded. The box spans the 25th to 75th percentiles in measurement units, the line marks the median, and the whiskers reach the minimum and maximum.",
          if (aligned_measure()) paste("Each recording slot with a value for", measure()$label) else paste("Each finite", measure()$label, "reading"),
          range_label(), distribution_dates(), basis()$zone)))
        x <- pattern_rows()
        if (!nrow(x)) return(shiny::p("There are no retained timestamps in this window."))
        dates <- paste(format(range(x$date), "%d %b %Y"), collapse = " to ")
        return(shiny::p(paste0(basis()$files[focus()$file], ", ", dates, " in ", basis()$zone, "."),
          switch(family(), gaps = if (aligned_measure())
              "Points follow the recording clock. Empty slots include unmatched times, missing values and recording gaps. With irregular timing only retained timestamps are counted."
            else "Points show elapsed seconds between consecutive retained timestamps. A regular schedule identifies missing readings inside the file. With irregular timing, only missing values at actual timestamps are counted.",
            double = "Each row uses two consecutive local dates. Adjacent rows repeat the shared date. The trace uses individual prepared readings and breaks at gaps and changes of local clock offset.",
            "The timeline follows individual prepared readings on an elapsed-time axis. Its ticks use the displayed timezone. The trace breaks at gaps."),
          if (family() != "gaps" && temporal_style() %in% c("line", "area"))
            trace_timing(),
          if (family() != "gaps") overlay_description(temporal_layers())))
      }
      shiny::p(if (aligned_measure()) "The map averages values over filled slots within each participant series, then weights those means equally. A white dot marks a cell with some values and a missing eligible reading or recording gap."
        else "The map averages readings within each participant series, then weights those means equally.",
      if (length(observed_range())) sprintf("The colour range across this dataset is %s %s.",
        paste(vapply(limits(), format_value, character(1)), collapse = " to "), measure()$unit) else "This measurement has no observed interval means.",
      if (source_grid()) "Times outside the selected matching limit between source readings are excluded from the completeness check.",
      "Local intervals include their start. Repeated clock hours share a cell. Dashed summaries use the median of each participant series across complete intervals, then the median across series.")
    })
    shiny::observeEvent(input$save, {
      if (mode() == "typical" && length(typical$issue())) return(notice(typical$issue()))
      saved(settings())
      notice("View saved in this session.")
    })
    shiny::observeEvent(input$replay, {
      s <- saved(); b <- basis()
      if (is.null(s)) { notice("Save a view first."); return() }
      if (s$dataset != b$id || s$grouping_mode != b$rule || s$timezone != b$zone || s$display_reference != b$display_reference ||
          s$prepared != b$binding$prepared_checksum || s$revision != b$revision ||
          !identical(s$unit, metadata_display_unit(dashboard_variable_metadata(committed(), s$variable)$unit))) {
        notice(paste("Saved for", s$dataset_name, "on its earlier prepared data and grouping. Return to that basis or save the current view.")); return()
      }
      if (identical(s$view, "typical")) typical$restore(s$typical)
      if (identical(s$view, "overview")) shiny::updateSelectInput(session, "overview_axis", selected = s$overview_axis)
      g <- match(unlist(s$display_groups), b$group_names)
      state$groups <- g; state$clock <- s$start_seconds
      state$whole_day <- isTRUE(s$whole_day)
      shiny::updateSelectizeInput(session, group_id(), selected = if (identical(g, available_groups())) character() else paste0(b$display_reference, "/", g))
      link_measure$select(s$variable)
      for (key in c("variable","question")) shiny::updateSelectInput(session, key, selected = s[[key]])
      shiny::updateSelectInput(session, "scale", selected = visualization_scale_choice(s$scale_choice %||% s$scale))
      for (key in c("extent","palette","layout","size")) {
        fallback <- c(extent = "auto", palette = "D", layout = "auto", size = "standard")
        shiny::updateSelectInput(session, key, selected = s[[key]] %||% fallback[[key]])
      }
      shiny::updateCheckboxInput(session, "raw_labels", value = isTRUE(s$raw_labels))
      shiny::updateSelectInput(session, "window", selected = s$date_window)
      shiny::updateSelectInput(session, "width", selected = s$bin_seconds)
      shiny::updateSelectInput(session, "resolution", selected = s$resolution_choice %||% "auto")
      shiny::updateRadioButtons(session, "style", selected = s$geometry)
      shiny::updateRadioButtons(session, "compare", selected = s$comparison)
      shiny::updateCheckboxInput(session, "banded", value = s$bands)
      shiny::updateRadioButtons(session, "family", selected = s$pattern %||% "timeline")
      shiny::updateRadioButtons(session, "range_mode", selected = s$distribution_window %||% "cell")
      state$range_from <- s$custom_from %||% 21600
      state$range_until <- s$custom_until %||% 36000
      sync_range(s$bin_seconds)
      state$restore_category <- NULL
      if (identical(as.list(overlay())$state, s$overlays$state)) set_categories(s$state_value)
      else if (length(s$state_value)) state$restore_category <- list(key = s$overlays$state, value = s$state_value)
      shiny::updateCheckboxGroupInput(session, "layers", selected = names(s$overlays) %||% character())
      for (kind in names(s$overlays)) shiny::updateSelectInput(session, paste0(kind, "_column"), selected = s$overlays[[kind]])
      shiny::updateRadioButtons(session, "temporal_style", selected = s$temporal_style_choice %||% "auto")
      set_day(visualization_day_key(match(s$file, b$files), s$date), follow = FALSE)
      if (length(s$peer)) {
        d <- day_choices(); state$peer <- d$key[match(s$peer,d$label)]
        shiny::updateSelectInput(session, "peer", selected = state$peer)
      }
      shiny::updateSelectInput(session, "clock", selected = if (isTRUE(s$whole_day)) "day" else s$start_seconds)
      go(s$view); notice("Replayed on the matching prepared data and applied grouping.")
    })
    output$save_note <- shiny::renderText(notice())
    list(
      basis = basis,
      linked_day = linked_day,
      settings = settings,
      saved = saved,
      resync_source = sync_source,
      snapshot = shiny::reactive({
        if (is.null(result()$basis))
          return(list(
            issue = if (isTRUE(result()$row_limit))
              "Open a single day from Summary to include a plot for this large dataset." else
              "Check the prepared rows in Visualize."
          ))
        issue <- scope_issue()
        if (is.null(issue) && mode() == "patterns") issue <- pattern_issue()
        if (is.null(issue) && mode() == "typical") issue <- typical$issue()
        if (!is.null(issue)) return(list(issue = issue))
        s <- settings()
        s$day_only <- basis()$day_only
        s$linked <- !is.null(linked_day())
        s$constant <- basis()$constant
        s$dark <- isTRUE(dark())
        if (mode() == "typical") {
          profile <- typical$profile()
          row <- typical_row(profile, profile_start())
          s$contributors <- typical_counts(row, s$typical$by)
        }
        s$peers <- state$peer
        s$pixels <- plot_width(switch(
          mode(),
          map = "map",
          typical = "typical_plot",
          day = "trace",
          overview = "overview",
          coverage = "coverage",
          patterns = "pattern_plot"
        ))
        m <- marked()
        if (
          mode() == "map" &&
            !is.null(m) &&
            identical(m$basis, basis()$display_reference)
        )
          s$mark <- m[c("file", "date", "second")]
        evidence <- switch(
          mode(),
          map = list(
            cells = cells(),
            mark = map_mark(),
            limits = limits(),
            bands = bands()
          ),
          day = list(
            day = day(),
            reference = ref(),
            direct = direct(),
            layers = day_layers(),
            selected = profile_stats(),
            comparison = comparison_stats()
          ),
          typical = typical$profile(),
          overview = overview(),
          coverage = coverage(),
          patterns = switch(
            family(),
            distribution = distribution(),
            gaps = list(gaps = gaps(), rows = pattern_rows()),
            list(rows = pattern_panels(), layers = temporal_layers())
          )
        )
        list(settings = s, reference = visual_evidence(evidence, s))
      }),
      file_dates = function() {
        b <- basis()
        d <- day_choices()
        data.frame(
          Id = b$people[d$file],
          file = b$files[d$file],
          date = as.character(d$date),
          status = ""
        )
      },
      file_layers = function() {
        s <- settings()
        x <- switch(
          mode(),
          map = list(
            cells = cells(),
            mark = map_mark(),
            limits = limits(),
            bands = bands()
          ),
          day = list(
            day = day(),
            reference = ref(),
            direct = direct(),
            layers = day_layers()
          ),
          typical = typical$profile(),
          overview = overview(),
          coverage = coverage(),
          patterns = switch(
            family(),
            distribution = distribution(),
            gaps = list(gaps = gaps(), rows = pattern_rows()),
            list(rows = pattern_panels(), layers = temporal_layers())
          )
        )
        list(
          kind = "visualize",
          data = x,
          basis = basis()[c("group_names", "zone")]
        )
      }
    )
  })
}

visualize_app <- function(record = NULL) {
  ui <- lightlogweb_page(bslib::page_fluid(theme = lightlogweb_theme(), lightlogweb_head(), visualize_ui("visualize")))
  shiny::shinyApp(ui, function(input, output, session) {
    visualize_server("visualize", shiny::reactive(record), shiny::reactive(TRUE),
      on_prepare = function() shiny::showNotification("Open Prepare in the full app."),
      on_group = function() shiny::showNotification("Open Group in the full app."))
  })
}
