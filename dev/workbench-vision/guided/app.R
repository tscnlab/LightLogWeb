# From the checkout root: Rscript --vanilla dev/workbench-vision/guided/app.R
project_lib <- renv::paths$library(project = normalizePath("."))
if (dir.exists(project_lib)) .libPaths(c(project_lib, .libPaths()))
options(sass.cache = file.path(tempdir(), "llw-workbench-sass"))
pkgload::load_all(".", quiet = TRUE)
library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(LightLogR)

vision_dir <- "dev/workbench-vision/guided"
runtime_files <- file.path(vision_dir, c("app.R", "measurements.R", "plots.R", "workbench.css"))
runtime_hashes <- vapply(runtime_files, function(file) digest::digest(file = file, algo = "sha256"), "")
build <- paste0("m10-guided-", substr(digest::digest(paste(runtime_hashes, collapse = "\n"),
  serialize = FALSE, algo = "sha256"), 1, 12))
source(file.path(vision_dir, "measurements.R"))
source(file.path(vision_dir, "plots.R"))
recordings <- load_recordings()
ids <- recordings$people
raw <- filter(recordings$calendar, Id %in% ids)
calendar_days <- distinct(recordings$calendar, Id, date)
all_days <- distinct(raw, Id, date)
file_bounds <- summarise(raw, first = min(Datetime), last = max(Datetime), .by = Id)
inspection_dates <- recordings$inspection_dates
window_choices <- c("All recorded dates" = "all", "First three dates per person" = "first",
                    "Last three dates per person" = "last")
comparison_choices <- c("Other dates for this person" = "person", "All selected people" = "people",
                        "Same calendar date" = "calendar", "A specific date" = "date", "No comparison" = "none")

ico <- function(name) bsicons::bs_icon(name, size = "1em", decorative = TRUE)
standard_select <- function(id, label, choices, selected = NULL)
  selectInput(id, label, choices, selected, selectize = FALSE, width = "100%")
neighbor <- function(title, copy) tags$main(class = "workbench", h1(title), p(copy),
  actionLink(paste0("return_", tolower(title)), "Return to Visualize", icon = ico("arrow-right")))
section_head <- function(title, text, id = NULL) div(class = "section-head",
  h2(title, id = id, tabindex = "-1"), p(text))
scale_key <- function(label, colour, line = FALSE) tags$span(class = "swatch-label",
  tags$i(class = if (line) "swatch comparison-line" else "swatch", `aria-hidden` = "true",
         style = paste0(if (line) "border-color:" else "background:", colour)), label)

map_panels <- lapply(ids, function(id) {
  id_label <- short_id(id)
  conditionalPanel(sprintf("input.people && [].concat(input.people).includes('%s')", id),
    div(class = "person-map",
    div(class = "map-heading", h3(id_label),
        textOutput(paste0("period_", id_label), inline = TRUE)),
    plotOutput(paste0("map_", id_label), height = "142px", click = paste0("cell_", id_label))))
})

map_view <- div(class = "view-grid",
  tags$section(class = "surface",
    section_head("Exposure by date and clock time",
                 "Read each date from left to right. Select a cell to inspect the measured minutes.", "map-title"),
    tags$a(class = "guide-jump", href = "#compare-patterns", "Jump to the guided comparison ↓"),
    div(class = "map-grid", map_panels),
    checkboxInput("banded", "Use light-level bands", FALSE),
    uiOutput("colour_key")),
  tags$aside(class = "surface guide",
    h2("Compare patterns", id = "compare-patterns", tabindex = "-1"),
    standard_select("question", "Find an interval", c("When is light usually brightest?" = "peak",
      "When do days differ most?" = "spread"), "peak"),
    p(class = "guide-prompt", textOutput("question_hint", inline = TRUE)),
    uiOutput("peaks"),
    tags$details(class = "explain", tags$summary("How intervals are chosen"),
      textOutput("method_note"))))

day_view <- div(class = "view-grid",
  tags$section(class = "surface",
    h2(textOutput("day_heading", inline = TRUE), id = "trace-title", tabindex = "-1"),
    div(class = "profile-controls",
      conditionalPanel("!output.no_profile", standard_select("style", "Show as", profile_styles, "ribbon")),
      standard_select("comparison", "Compare with", comparison_choices, "person"),
      conditionalPanel("input.comparison === 'date'",
        standard_select("reference_day", "Comparison person and date", NULL)),
      conditionalPanel("!output.no_profile",
        bslib::tooltip(tags$button(type = "button", id = "help_trigger", class = "profile-help",
          `aria-label` = "About this plot", ico("info-circle")),
          "Click a time on the plot to inspect its interval.", id = "plot_help", placement = "bottom",
          options = list(animation = FALSE)))),
    conditionalPanel("!output.no_profile", plotOutput("trace", height = "294px", click = "profile_click"), uiOutput("trace_legend")),
    conditionalPanel("output.no_profile", p(class = "empty-day", textOutput("empty_day", inline = TRUE)))),
  tags$aside(class = "surface guide",
    section_head("Inside this interval", textOutput("interval_name", inline = TRUE)),
    uiOutput("interval_readout"), uiOutput("contrast_link"),
    actionButton("to_coverage", "Check recording coverage", class = "btn-primary", icon = ico("calendar3")),
    actionLink("to_map", "Back to exposure map", icon = ico("arrow-left"))))

coverage_view <- div(class = "view-grid",
  tags$section(class = "surface",
    div(class = "section-head", h2(textOutput("coverage_heading", inline = TRUE), id = "coverage-title", tabindex = "-1"),
        p(textOutput("coverage_hint", inline = TRUE))),
    plotOutput("coverage", height = "282px", click = "coverage_click"),
    standard_select("coverage_channel", "Channel to inspect",
      c("Selected light measurement" = "active", "Auxiliary ambient channel" = "AMB.LIGHT"))),
  tags$aside(class = "surface guide",
    section_head("Minutes by status", "The overview covers the first through the last recording date."),
    div(`aria-live` = "polite", uiOutput("coverage_counts")),
    actionButton("to_day", "Open day profile", class = "btn-primary", icon = ico("activity")),
    actionLink("coverage_to_map", "Back to exposure map", icon = ico("arrow-left"))))

toolbar <- tagList(
  div(class = "workbench-toolbar",
    conditionalPanel("input.lens !== 'coverage' || input.coverage_channel !== 'AMB.LIGHT'",
      div(class = "toolbar-field", standard_select("variable", "Measurement (lx)", setNames(names(measure_names), measure_names), "MEDI"))),
    conditionalPanel("input.lens !== 'coverage'",
      div(class = "toolbar-field", standard_select("width", "Time per cell", width_choices, "60"))),
    conditionalPanel("input.lens !== 'map' && input.people && [].concat(input.people).length > 0",
      div(class = "toolbar-field", standard_select("inspected_day", "Participant and local date", NULL))),
    conditionalPanel("input.lens === 'day' && input.people && [].concat(input.people).length > 0",
      div(class = "toolbar-field", standard_select("clock", "Inspect interval", NULL))),
    tags$details(class = "adjust", tags$summary(ico("sliders"), " Adjust view"),
      div(class = "adjust-fields",
        checkboxGroupInput("people", "Participants", setNames(ids, short_id(ids)), selected = ids, inline = TRUE),
        conditionalPanel("input.lens !== 'coverage'",
          standard_select("window", "Dates in comparison", window_choices, "all"),
          conditionalPanel("input.lens !== 'map' || !input.banded",
            standard_select("scale", "Light scale", c("Symlog (includes zero)" = "symlog",
              "Linear" = "linear"), "symlog"))),
        checkboxInput("mask_high", "Mask readings above 5,000 lx", FALSE),
        actionButton("restore", "Restore defaults", class = "btn-outline-primary")))),
  uiOutput("scope"))

ui <- lightlogweb_page(page_navbar(
  title = lightlogweb_wordmark(), window_title = "Explore light exposure · LightLogWeb",
  theme = lightlogweb_theme(), id = "main_nav", selected = "visualize", fillable = FALSE,
  navbar_options = navbar_options(underline = TRUE),
  header = tagList(lightlogweb_head(), lightlogweb_skip_link(),
    tags$head(includeCSS(file.path(vision_dir, "workbench.css")),
      tags$script(HTML("$(document).on('shiny:connected', function () {
        Shiny.addCustomMessageHandler('workbench-focus', function (id) {
          requestAnimationFrame(function () { const el = document.getElementById(id); if (el) el.focus(); });
        });
      });
      $(function () {
        const help = document.getElementById('help_trigger');
        const visible = () => help.hasAttribute('aria-describedby');
        const tooltip = () => bootstrap.Tooltip.getInstance(help);
        let activated = false;
        help.addEventListener('click', function () {
          if (activated && visible()) {
            tooltip().hide();
          } else {
            activated = true;
            if (!visible()) tooltip().show();
          }
        });
        help.addEventListener('hidden.bs.tooltip', () => { activated = false; });
        document.addEventListener('keydown', function (event) {
          if (event.key === 'Escape' && visible()) tooltip().hide();
        });
        document.addEventListener('pointerdown', function (event) {
          if (!help.contains(event.target) && visible()) tooltip().hide();
        });
        const key = document.getElementById('colour_key');
        function fitScaleLabels() {
          const bar = key.querySelector('.gradient-wrap');
          if (!bar || !bar.offsetWidth) return;
          const ticks = Array.from(bar.querySelectorAll('.tick'));
          const limits = bar.getBoundingClientRect();
          ticks.forEach(tick => { tick.style.marginLeft = ''; });
          const placed = [];
          ticks.sort((a, b) => Number(a.dataset.priority) - Number(b.dataset.priority));
          for (const tick of ticks) {
            const rect = tick.getBoundingClientRect();
            const shift = Math.max(0, limits.left - rect.left) - Math.max(0, rect.right - limits.right);
            if (shift) tick.style.marginLeft = shift + 'px';
            const left = rect.left + shift, right = rect.right + shift;
            const fits = placed.every(other => right + 8 <= other.left || other.right + 8 <= left);
            tick.classList.toggle('fits', fits);
            if (fits) placed.push({left, right});
          }
        }
        new ResizeObserver(fitScaleLabels).observe(key.parentElement);
        new MutationObserver(fitScaleLabels).observe(key, { childList: true, subtree: true });
        document.fonts.addEventListener('loadingdone', fitScaleLabels);
      });")))),
  nav_panel("Dashboard", value = "dashboard",
    neighbor("Dashboard", "MeLiDos IZTECH. This development shell opens four complete near-eye light-glasses recordings from the pinned one-minute snapshot.")),
  nav_panel("Prepare", value = "prepare",
    neighbor("Prepare", "The vision uses the supplied one-minute stream. No additional preparation recipe, wear mask or interpolation has been applied here.")),
  nav_panel("Group", value = "group",
    neighbor("Group", "Display basis in this vision: participant. Local date and clock intervals organize that participant’s plot. Production applied Group preferences are a later slice.")),
  nav_panel("Visualize", value = "visualize",
    tags$main(id = "llw-main-content", tabindex = "-1", class = "workbench",
      h1("Explore light exposure"),
      p(class = "data-context", ico("database"), " MeLiDos IZTECH", tags$span(" / "),
        "Near-eye light glasses", tags$span(" / "), "Europe/Istanbul"),
      navset_tab(id = "lens", selected = "map", header = toolbar,
        nav_panel("Exposure map", value = "map", icon = ico("grid-3x3"), conditionalPanel("input.people && [].concat(input.people).length > 0", map_view)),
        nav_panel("Day profile", value = "day", icon = ico("activity"), conditionalPanel("input.people && [].concat(input.people).length > 0", day_view)),
        nav_panel("Recording coverage", value = "coverage", icon = ico("calendar3"), conditionalPanel("input.people && [].concat(input.people).length > 0", coverage_view))),
      tags$details(class = "footnote", tags$summary("Plot settings and source"), uiOutput("source_note"),
        verbatimTextOutput("spec"), p("Didikoglu, Akgun, Aydin, Kayar, Zauner and Spitschan (2025). Personal light exposure dataset for Izmir, Türkiye, v1.0.1. ",
          tags$a(href = "https://doi.org/10.5281/zenodo.16638739", "Dataset v1.0.1"), " · ",
          tags$a(href = "https://creativecommons.org/licenses/by/4.0/", "CC BY 4.0"))),
      tags$details(class = "footnote", tags$summary("Planned views"),
        p("Later slices add multi-day timelines, double plots across midnight, distributions, gap diagnostics, and photoperiod or recorded-state overlays where the data support them.")),
      tags$footer(paste("Development shell ·", build)))),
  nav_spacer(), nav_item(tags$span(class = "dev-label", "Development preview"))))

server <- function(input, output, session) {
  people <- reactive(intersect(ids, input$people))
  variable <- reactive({ req(input$variable %in% names(measure_names)); input$variable })
  width <- reactive({ req(input$width %in% width_choices); as.integer(input$width) })
  masked <- reactive(isTRUE(input$mask_high))
  calendar_data <- reactive(mask_high_readings(recordings$calendar, variable(), masked()))
  active_data <- reactive(filter(calendar_data(), Id %in% ids))
  dates <- reactive(available_dates(all_days, people(), input$window %||% "all"))
  calendar_bins <- reactive(exposure_bins(calendar_data(), variable(), width())) |>
    bindCache(variable(), width(), masked(), cache = "session")
  all_bins <- reactive(filter(calendar_bins(), Id %in% ids))
  bins <- reactive(semi_join(all_bins(), dates(), by = c("Id", "date")))
  guides <- reactive(guided_intervals(bins(), width(), req(input$question)))
  last_cell <- reactiveVal(NULL)
  upper <- reactive(map_domain(all_bins()))
  signature <- reactive(paste(variable(), width(), input$scale, input$window, isTRUE(input$banded), masked(),
                              paste(people(), collapse = "."), sep = "/"))
  ensure_people <- function() validate(need(length(people()) > 0,
    "Choose a participant under Adjust view, or restore the defaults."))

  replacement_note <- reactiveVal(NULL)
  profile_days <- reactive(filter(inspection_dates, Id %in% people()))
  update_day_choices <- function(days, selected, control = "inspected_day") {
    keys <- day_key(days$Id, days$date)
    labels <- paste(short_id(days$Id), "·", format(days$date, "%d %b %Y"))
    choices <- split(setNames(keys, labels), days$Id)
    updateSelectInput(session, control, choices = choices, selected = selected)
  }
  observeEvent(dates(), {
    days <- dates()
    known <- profile_days()
    if (!nrow(days)) {
      replacement_note(NULL)
      updateSelectInput(session, "inspected_day", choices = character())
      return()
    }
    keys <- day_key(days$Id, days$date)
    current <- isolate(input$inspected_day)
    selected <- eligible_day(days, current)
    old <- match(current %||% "", day_key(known$Id, known$date))
    note <- NULL
    if (length(current) && !is.na(old) && current != keys[selected] && known$Id[old] == days$Id[selected]) {
      note <- list(key = keys[selected], text = sprintf(
        "%s is outside this window. Showing %s, the nearest included date for %s.",
        format(known$date[old], "%d %b"), format(days$date[selected], "%d %b %Y"), short_id(days$Id[selected])))
    }
    replacement_note(note)
    update_day_choices(known, keys[selected])
  }, ignoreNULL = FALSE)
  observeEvent(input$inspected_day, {
    note <- replacement_note()
    if (!is.null(note) && !identical(input$inspected_day, note$key)) replacement_note(NULL)
  })
  observeEvent(width(), {
    slots <- seq(0L, 1440L - width(), by = width())
    old <- as.integer(isolate(input$clock) %||% "720")
    if (!length(old) || is.na(old)) old <- 720L
    updateSelectInput(session, "clock", choices = setNames(slots, interval_label(slots, width())),
                      selected = old %/% width() * width())
  })
  focus <- reactive({
    ensure_people()
    days <- profile_days()
    selected <- match(input$inspected_day %||% "", day_key(days$Id, days$date))
    if (is.na(selected)) {
      days <- dates()
      selected <- eligible_day(days, input$inspected_day)
    }
    start <- as.integer(input$clock %||% "720")
    if (is.na(start) || start < 0 || start >= 1440) start <- 720L
    list(Id = days$Id[selected], date = days$date[selected], start = start %/% width() * width())
  })
  day_has_readings <- reactive({
    f <- focus()
    b <- all_bins()
    any(b$Id == f$Id & b$date == f$date & b$observed > 0L)
  })
  reference_days <- reactive({
    f <- focus()
    filter(all_days, Id %in% people(), !(Id == f$Id & date == f$date))
  })
  reference_index <- function(days, current) {
    pos <- match(current %||% "", day_key(days$Id, days$date))
    if (length(pos) && !is.na(pos)) return(pos)
    eligible_day(days, day_key(focus()$Id, focus()$date))
  }
  observeEvent(list(input$comparison, reference_days()), {
    req(identical(input$comparison, "date"))
    days <- reference_days()
    req(nrow(days) > 0)
    i <- reference_index(days, isolate(input$reference_day))
    update_day_choices(days, day_key(days$Id[i], days$date[i]), "reference_day")
  })
  comparison <- reactive({ req(input$comparison %in% comparison_choices); input$comparison })
  observeEvent(input$comparison, {
    if (identical(input$comparison, "date")) updateSelectInput(session, "style", selected = "ribbon")
  }, ignoreInit = TRUE)
  calendar_peers <- reactive(filter(calendar_days, date == focus()$date, Id != focus()$Id))
  other_day <- reactive({
    days <- reference_days()
    req(nrow(days) > 0)
    days[reference_index(days, input$reference_day), ]
  })
  comparison_dates <- reactive({
    mode <- comparison()
    pool <- switch(mode, calendar = calendar_days, date = all_days, dates())
    comparison_members(pool, focus(), mode, if (mode == "date") other_day())
  })
  reference <- reactive({
    mode <- comparison()
    pool <- switch(mode, calendar = calendar_bins(), date = all_bins(), bins())
    comparison_bins(pool, focus(), width(), mode,
                    if (mode == "date") other_day())
  })
  single_reference <- reactive({
    if (comparison() == "date") return(other_day())
    if (comparison() == "calendar" && nrow(calendar_peers()) == 1L) return(calendar_peers())
    NULL
  })
  reference_minutes <- reactive({
    day <- single_reference()
    if (!is.null(day)) profile_minutes(calendar_data(), day, variable())
  })
  date_label <- function(day) paste(short_id(day$Id), format(day$date, "%d %b %Y"), sep = " · ")
  reference_label <- reactive({
    day <- single_reference()
    if (!is.null(day)) return(date_label(day))
    switch(comparison(), person = "Median on this person’s other dates",
      people = "Median of selected people’s profiles",
      calendar = if (nrow(calendar_peers())) "Median of others on this date" else "", none = "")
  })
  output$no_profile <- reactive(length(people()) > 0 && !day_has_readings())
  outputOptions(output, "no_profile", suspendWhenHidden = FALSE)
  output$empty_day <- renderText(sprintf("No %s readings are available on this date. You can still inspect a comparison for this interval.",
    measure_names[[variable()]]))
  go <- function(lens) {
    nav_select("lens", lens, session = session)
    target <- switch(lens, map = "map-title", day = "trace-title", coverage = "coverage-title")
    session$sendCustomMessage("workbench-focus", target)
  }
  inspect <- function(id, date, start) {
    key <- day_key(id, date)
    allowed <- dates()
    req(id %in% people(), key %in% day_key(allowed$Id, allowed$date))
    updateSelectInput(session, "inspected_day", selected = key)
    updateSelectInput(session, "clock", selected = start)
    go("day")
  }
  clicked_start <- function(seconds) {
    req(length(seconds) == 1L, is.finite(seconds), seconds >= 0, seconds <= 86400)
    step <- width()
    min(floor(seconds / (60 * step)) * step, 1440 - step)
  }
  observeEvent(input$to_map, go("map"))
  observeEvent(input$coverage_to_map, go("map"))
  observeEvent(input$to_day, go("day"))
  observeEvent(input$to_coverage, go("coverage"))
  observe({
    tracking <- input$lens %in% c("day", "coverage")
    if (isTRUE(tracking) && length(people())) last_cell(focus())
  })
  lapply(c("dashboard", "prepare", "group"), function(page) {
    observeEvent(input[[paste0("return_", page)]], nav_select("main_nav", "visualize", session = session))
  })
  observeEvent(input$restore, {
    updateCheckboxGroupInput(session, "people", selected = ids)
    updateSelectInput(session, "variable", selected = "MEDI")
    updateSelectInput(session, "width", selected = "60")
    updateSelectInput(session, "window", selected = "all")
    updateSelectInput(session, "scale", selected = "symlog")
    updateSelectInput(session, "style", selected = "ribbon")
    updateCheckboxInput(session, "mask_high", value = FALSE)
    updateCheckboxInput(session, "banded", value = FALSE)
    updateSelectInput(session, "question", selected = "peak")
    updateSelectInput(session, "coverage_channel", selected = "active")
    updateSelectInput(session, "comparison", selected = "person")
    update_day_choices(inspection_dates, day_key(ids[1], min(raw$date)))
    updateSelectInput(session, "clock", selected = "720")
    last_cell(NULL)
    replacement_note(NULL)
    go("map")
  })

  lapply(ids, function(id) {
    short <- short_id(id)
    output[[paste0("period_", short)]] <- renderText({
      d <- dates()$date[dates()$Id == id]
      if (length(d)) paste(length(d), "dates ·", format(d[1], "%Y"))
    })
    output[[paste0("map_", short)]] <- renderPlot({
      req(id %in% people())
      mark <- last_cell()
      if (!is.null(mark)) mark$start <- mark$start %/% width() * width()
      make_map(filter(bins(), Id == id), width(), input$scale, upper(), signature(), mark, isTRUE(input$banded))
    }, alt = reactive(paste(short, "exposure by local date and clock time in", width(), "minute cells.",
                            "Use the guided comparison or Day profile controls to inspect an interval.")))
    observeEvent(input[[paste0("cell_", short)]], {
      hit <- input[[paste0("cell_", short)]]
      req(identical(hit$panelvar1, signature()), is.finite(hit$x), is.finite(hit$y))
      # Shiny returns the transformed coordinate for LightLogR's reversed date axis.
      date <- as.Date(round(-hit$y), origin = "1970-01-01")
      start <- floor(hit$x / (width() * 60)) * width()
      req(start >= 0, start < 1440)
      inspect(id, date, start)
    })
    observeEvent(input[[paste0("peak_", short)]], {
      peak <- filter(guides(), Id == id)
      req(nrow(peak) == 1)
      inspect(id, peak$date, peak$start)
    })
  })
  output$scope <- renderUI({
    if (!length(people())) return(div(class = "empty-scope", role = "status",
      "No participants selected. Open Adjust view to choose participants or restore the defaults."))
    text <- if (identical(input$lens, "coverage")) {
      paste("Full recording for", short_id(focus()$Id), "· one-minute status")
    } else if (identical(input$lens, "day")) {
      scope <- switch(comparison(),
        person = paste(sum(dates()$Id == focus()$Id), "dates in this person’s window"),
        people = paste(length(people()), "selected people ·", nrow(dates()), "participant-days in the window"),
        date = paste("Comparison with", short_id(other_day()$Id), format(other_day()$date, "%d %b %Y")),
        calendar = if (nrow(calendar_peers())) paste("Same date across the dataset ·",
          paste(short_id(calendar_peers()$Id), collapse = ", ")) else "Same date across the dataset · no other participant",
        none = "No comparison")
      paste(short_id(focus()$Id), "· one-minute measurements ·",
        scope, "·", input$scale, "light scale")
    } else {
      paste(length(people()), if (length(people()) == 1) "participant" else "participants", "·",
            nrow(dates()), "participant-days ·", if (isTRUE(input$banded)) "fixed light-level bands" else
              if (input$scale == "linear") "linear light scale" else "symlog light scale")
    }
    note <- replacement_note()
    show_note <- !is.null(note) && input$lens %in% c("day", "coverage") &&
      identical(day_key(focus()$Id, focus()$date), note$key)
    div(p(class = "scope", text),
        if (masked()) p(class = "window-note mask-note", role = "status",
          paste0("Missing-data example · ", measure_names[[variable()]],
                 " readings above 5,000 lx are treated as missing. "),
          actionLink("clear_mask", "Show original readings")),
        if (show_note) p(class = "window-note", role = "status", note$text),
        if (identical(input$lens, "day") &&
            !day_key(focus()$Id, focus()$date) %in% day_key(dates()$Id, dates()$date))
          p(class = "window-note", "This day is outside the selected heatmap dates."))
  })
  # This small status is shared across nested tabs. Keep it current even
  # through a parent-tab hide/show that briefly reports the header as hidden.
  outputOptions(output, "scope", suspendWhenHidden = FALSE)
  observeEvent(input$clear_mask, updateCheckboxInput(session, "mask_high", value = FALSE))
  output$question_hint <- renderText(if (identical(input$question, "spread"))
    "Compare the widest difference between dates at the same clock time. Select a row to see the brighter date."
    else "Compare the brightest interval on a typical day. Select a row to see one contributing date.")
  output$method_note <- renderText(if (identical(input$question, "spread"))
    "For each clock interval, subtract the lowest date’s mean from the highest. The table shows the largest difference per person. The example is the date with the highest mean. Only complete bins count."
    else "Each date contributes a mean for each complete clock interval. The highest median across dates sets the peak time. The example is the date closest to that median. Tied intervals use the earlier time.")
  output$peaks <- renderUI({
    ensure_people()
    p <- guides()
    tagList(div(class = "peak-labels", span("Person"), span("Starts at"),
      span(if (identical(input$question, "spread")) "Difference (lx)" else "Median (lx)")),
      lapply(seq_len(nrow(p)), function(i) {
        id <- short_id(p$Id[i])
        tags$button(id = paste0("peak_", id), type = "button",
          strong(id), span(clock_label(p$start[i])), span(pretty_lux(p$score[i]), " ›"),
          class = "action-button peak-row",
          title = paste("Inspect", id, format(p$date[i], "%d %b %Y"), interval_label(p$start[i], width())))
      }))
  })
  output$colour_key <- renderUI({
    ensure_people()
    high <- upper()
    linear <- input$scale == "linear"
    interior <- if (linear) high / 2 else c(1, 10, 100, 1000)
    ticks <- c(0, interior[interior > 0 & interior < high], high)
    priority <- if (linear) match(ticks, c(0, high, high / 2)) else match(ticks, c(0, 1, 100, 1000, 10), nomatch = 6L)
    pos <- map_scale(input$scale)$transform(ticks) / map_scale(input$scale)$transform(high)
    div(class = "colour-key",
      strong(paste0("Mean ", measure_names[[variable()]], " (lx)")),
      if (isTRUE(input$banded)) div(class = "band-key", lapply(names(band_colours), function(band)
        scale_key(band, band_colours[[band]]))) else div(class = "gradient-wrap",
        title = paste0("Colour scale: 0 to ", pretty_lux(high), " lx"),
        div(class = "gradient", style = paste0("background:linear-gradient(to right,",
        paste(viridisLite::viridis(12), collapse = ","), ")")),
        lapply(seq_along(ticks), function(i) tags$span(class = paste("tick", if (i == 1) "first" else if (i == length(ticks)) "last"),
          `data-priority` = priority[i], style = sprintf("left:%.3f%%", pos[i] * 100), format(ticks[i], big.mark = ",", trim = TRUE)))),
      span(class = "legend-note",
          if (isTRUE(input$banded)) "Bands use mean light in lx." else if (input$scale == "linear") "Linear from zero." else "Linear to 1 lx, then logarithmic.",
          " Grey = incomplete.",
          if (!is.null(last_cell()) && last_cell()$Id %in% people() &&
              day_key(last_cell()$Id, last_cell()$date) %in% day_key(dates()$Id, dates()$date))
            " Outline = inspected interval."))
  })
  output$day_heading <- renderText(paste(short_id(focus()$Id), "·", format(focus()$date, "%A, %d %B %Y")))
  output$interval_name <- renderText(paste(interval_label(focus()$start, width()), "local time"))
  style <- reactive({ req(input$style %in% profile_styles); input$style })
  observe({
    comparison_help <- switch(comparison(),
      calendar = "Same calendar date uses every other participant in the source dataset recorded on this local date.",
      date = "The reference follows the other date’s measured minutes.",
      person = "The dashed reference uses complete interval means from this person’s other displayed dates. The table pools their observed minute readings.",
      people = "The dashed reference gives each contributing person equal weight. The table pools all observed minutes on the other selected participant-days.", none = "")
    bslib::update_tooltip("plot_help", paste(profile_description[[style()]], comparison_help,
      "Click or tap a time to inspect its interval."))
  })
  profile_key <- reactive(paste(signature(), day_key(focus()$Id, focus()$date), style(), comparison(), reference_label(), sep = "/"))
  output$trace <- renderPlot({
    req(day_has_readings())
    narrow <- (session$clientData$output_trace_width %||% Inf) < 310
    clickable_plot(make_profile(active_data(), focus(), variable(), width(), input$scale, style(), reference(), reference_minutes(), narrow),
                   profile_key())
  }, res = 96, alt = reactive(paste(short_id(focus()$Id), focus()$date, measure_names[[variable()]],
    names(profile_styles)[profile_styles == style()], "from measured minutes. Selected interval", interval_label(focus()$start, width()),
    "local time. Use Inspect interval to select a time by keyboard.")))
  observeEvent(input$profile_click, {
    hit <- input$profile_click
    req(input$main_nav == "visualize", input$lens == "day", length(people()),
        day_has_readings(), identical(hit$panelvar1, profile_key()))
    updateSelectInput(session, "clock", selected = clicked_start(hit$x))
  })
  output$trace_legend <- renderUI(tagList(
    if (style() != "tile") scale_key(date_label(focus()), teal),
    if (nzchar(reference_label())) scale_key(reference_label(), accent, line = TRUE),
    scale_key("Inspected interval", "#ecd7ab")))
  output$interval_readout <- renderUI({
    f <- focus()
    day <- tibble(Id = f$Id, date = f$date)
    bounds <- filter(file_bounds, Id == f$Id)
    stats <- interval_summary(calendar_data(), day, variable(), f$start, width())
    other <- single_reference()
    members <- comparison_dates()
    has_reference <- nrow(members) > 0L
    pooled <- has_reference && is.null(other)
    if (has_reference) peer_stats <- interval_summary(calendar_data(), members, variable(), f$start, width())
    stats_row <- function(label, detail, values) tags$tr(
      tags$th(scope = "row", label, tags$small(detail)),
      lapply(values[c("min", "median", "max")], function(x) tags$td(
        if (values$n) pretty_lux(x) else tags$span("n/a", title = "No observed readings"))))
    ref <- filter(reference(), start == f$start)
    note <- if (!is.null(other)) {
      if (peer_stats$n) sprintf("%s on %s had an interval mean of %s lx from %d of %d minutes.",
        short_id(other$Id), format(other$date, "%d %b %Y"), pretty_lux(peer_stats$mean), peer_stats$n, width())
      else paste(date_label(other), "has no observed minutes in this interval.")
    } else if (comparison() == "calendar" && !nrow(calendar_peers())) {
      "No other participant recorded on this calendar date in the source dataset."
    } else if (!has_reference && comparison() != "none") {
      "No other recorded dates are in this comparison."
    } else if (has_reference && !nrow(ref)) {
      "The reference has no complete interval at this time."
    } else if (nrow(ref)) switch(comparison(),
      person = sprintf("At the same time on this person’s %d other dates in the window, the median interval mean was %s lx.", ref$n_days, pretty_lux(ref$typical)),
      people = sprintf("The %s lx reference weights the %d contributing people equally and uses %d complete intervals.", pretty_lux(ref$typical), ref$n_people, ref$n_days),
      calendar = sprintf("Across %d other people recorded on this date, the median interval mean was %s lx.", ref$n_people, pretty_lux(ref$typical)))
    div(class = "reading",
      if (interval_outside_file(f$date, f$start, width(), bounds$first, bounds$last)) p(strong("Outside file"))
      else tagList(tags$small(paste("Mean", measure_names[[variable()]])),
        div(class = "big-number", if (stats$n) tagList(pretty_lux(stats$mean), tags$small(" lx")) else "No readings"),
        p(sprintf("%d of %d minutes observed.", stats$n, width()))),
      tags$table(class = "stat-table interval-stats",
        tags$caption(if (pooled) "Observed minutes pooled by row (lx)" else "Observed minutes (lx)"),
        tags$thead(tags$tr(lapply(c("Selection", "Min", "Median", "Max"), function(x) tags$th(scope = "col", x)))),
        tags$tbody(stats_row(short_id(f$Id), format(f$date, "%d %b"), stats),
          if (!is.null(other)) stats_row(short_id(other$Id), format(other$date, "%d %b"), peer_stats)
          else if (pooled) stats_row(switch(comparison(), person = "Other dates for this person",
              people = "All selected people", calendar = "Others on this date"),
            sprintf("%d participant-days · %d/%d min", nrow(members), peer_stats$n, nrow(members) * width()), peer_stats))),
      if (!is.null(note)) p(note))
  })
  contrasting <- reactive({
    if (!identical(input$question, "spread")) return(NULL)
    f <- focus()
    pair <- filter(guides(), Id == f$Id, start == f$start)
    if (!nrow(pair) || pair$score == 0) return(NULL)
    if (f$date == pair$date) return(list(date = pair$low_date, level = pair$low_level))
    if (f$date == pair$low_date) return(list(date = pair$date, level = pair$level))
    NULL
  })
  output$contrast_link <- renderUI({
    pair <- contrasting()
    if (!is.null(pair)) actionLink("contrast_day", paste0("Inspect ", format(pair$date, "%d %b"),
      " at the same time (", pretty_lux(pair$level), " lx)"), icon = ico("arrow-left-right"))
  })
  observeEvent(input$contrast_day, {
    pair <- req(contrasting())
    inspect(focus()$Id, pair$date, focus()$start)
  })
  channel <- reactive(if (identical(input$coverage_channel, "AMB.LIGHT")) "AMB.LIGHT" else variable())
  coverage_data <- reactive(recording_minutes(active_data(), focus()$Id, channel())) |>
    bindCache(focus()$Id, channel(), masked(), variable(), cache = "session")
  output$coverage_heading <- renderText(paste(short_id(focus()$Id), "·",
    if (channel() == "AMB.LIGHT") "auxiliary ambient channel" else measure_names[[channel()]]))
  output$coverage_hint <- renderText("Select a date or strip to see its counts. Grey marks time before the first timestamp or after the last.")
  coverage_key <- reactive(paste(signature(), focus()$Id, channel(), sep = "/"))
  output$coverage <- renderPlot(clickable_plot(make_coverage(coverage_data(), focus(),
    session$clientData$output_coverage_width %||% 650), coverage_key()), res = 96,
    alt = reactive(paste("Minute status for", focus()$Id, channel(), "with", format(focus()$date, "%d %b %Y"),
      "selected. Use Participant and local date to select a day by keyboard.")))
  observeEvent(input$coverage_click, {
    hit <- input$coverage_click
    req(input$main_nav == "visualize", input$lens == "coverage", length(people()),
        identical(hit$panelvar1, coverage_key()), is.finite(hit$y))
    days <- sort(unique(coverage_data()$date), decreasing = TRUE)
    row <- round(hit$y)
    req(row >= 1L, row <= length(days), abs(hit$y - row) <= .5, is.finite(hit$x), hit$x <= 24)
    updateSelectInput(session, "inspected_day", selected = day_key(focus()$Id, days[row]))
  })
  output$coverage_counts <- renderUI({
    g <- coverage_data()
    statuses <- if (channel() == "AMB.LIGHT") c("Channel present", "Missing", "Outside file") else setdiff(names(coverage_colours), "Channel present")
    counts <- coverage_counts(g, focus()$date, statuses)
    number <- function(n) format(n, big.mark = ",", trim = TRUE)
    tags$table(class = "stat-table coverage-stats",
      tags$caption(paste("Selected day ·", format(focus()$date, "%d %b %Y"))),
      tags$thead(tags$tr(lapply(c("Status", "Selected day", "Overview"), function(x) tags$th(scope = "col", x)))),
      tags$tbody(lapply(seq_len(nrow(counts)), function(i) tags$tr(class = "status-row",
        tags$th(scope = "row", scale_key(counts$state[i], coverage_colours[[counts$state[i]]])),
        tags$td(number(counts$selected[i])), tags$td(number(counts$overview[i]))))),
      tags$tfoot(tags$tr(tags$th(scope = "row", "Total minutes"), tags$td(number(sum(counts$selected))),
        tags$td(number(sum(counts$overview))))))
  })
  output$source_note <- renderUI(p("These recordings have one reading per minute. Time per cell groups those readings into 5, 15, 30 or 60 minutes. The map uses the first four sorted IDs. Same calendar date checks all 17 source participants."))
  output$spec <- renderText({
    lens <- input$lens
    s <- list(build = build, snapshot_sha256 = fixture_sha, timezone = zone, source_interval_seconds = 60L,
              view = lens, people = as.list(people()), display_group = "Id",
              missing_example = if (masked()) list(variable = variable(), rule = "strictly above 5000 lx treated as missing") else FALSE)
    if (lens == "coverage" && length(people())) {
      s <- c(s, list(variable = channel(), person = focus()$Id, marked_date = as.character(focus()$date),
        window = as.character(range(coverage_data()$date)), unit = "minute status",
        validity = "inside file; explicit row and finite value"))
    } else {
      s <- c(s, list(variable = variable(), unit = "lx", dates = split(as.character(dates()$date), dates()$Id),
        bin_minutes = width(), alignment = "local start inclusive, end exclusive", statistic = "arithmetic mean",
        scale = input$scale, symlog = "LightLogR threshold 1 lx, base 10, scale 1"))
      if (lens == "map") s <- c(s, list(engine = "LightLogR::gg_heatmap", fill_limits = c(0, upper()),
        colour_mode = if (isTRUE(input$banded)) "fixed bands in lx" else "continuous",
        bands_lx = if (isTRUE(input$banded)) names(band_colours),
        tile_rule = "full bin", guide_question = input$question, inspected_cell = last_cell()))
      if (lens == "day" && length(people())) s <- c(s, list(engine = "LightLogR::gg_day", focus = focus(),
        geometry = style(), interpretation = profile_description[[style()]],
        comparison = comparison(), comparison_label = reference_label(),
        interval_statistics = "Min, median and max of all observed minute readings in each selection, including partial intervals",
        same_date_participants = if (comparison() == "calendar") as.list(calendar_peers()$Id),
        comparison_date = if (comparison() == "date") day_key(other_day()$Id, other_day()$date)))
    }
    jsonlite::toJSON(s, auto_unbox = TRUE, pretty = TRUE)
  })
}
guided_vision_app <- function() shinyApp(ui, server)

if (sys.nframe() == 0L) {
  port <- as.integer(Sys.getenv("LLW_VISION_PORT", "7553"))
  runApp(guided_vision_app(), host = "127.0.0.1", port = port, launch.browser = FALSE)
}
