card_select <- function(id, label, choices, selected = NULL) {
  shiny::selectInput(id, label, choices, selected = selected, selectize = FALSE,
                     width = if (id != "view") "100%")
}

variable_choices <- stats::setNames(names(measurements), paste0(measurements, " (lx)"))
group_options <- c("Metric-specific default" = "default", "Applied groups (strict)" = "main", "Pool everything" = "pool")

card_library <- function(set) {
  tags$section(class = "mc-library", `aria-labelledby` = "library-title",
    tags$div(class = "mc-library-head",
      tags$h2(id = "library-title", tabindex = "-1", "Add a metric"),
      tags$div(class = "mc-switch mc-families",
        shiny::radioButtons("family", "Metric category", names(card_shelves),
          selected = if (set %in% c("starter", "episodes")) "Duration" else "Timing", inline = TRUE, width = "100%")),
      tags$button(type = "button", class = "btn btn-outline-secondary mc-preset",
        `data-bs-toggle` = "modal", `data-bs-target` = "#metric-presets", `aria-haspopup` = "dialog",
        visualization_icon("collection"), "Choose preset")),
    shiny::uiOutput("shelf_options"))
}

preset_picker <- function() {
  tags$div(id = "metric-presets", class = "modal", tabindex = "-1",
    `aria-labelledby` = "presets-title", `aria-hidden` = "true",
    tags$div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      tags$div(class = "modal-content",
        tags$div(class = "modal-header", tags$h2(id = "presets-title", class = "modal-title", "Choose a preset"),
          tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = "Close")),
        tags$div(class = "modal-body",
          card_select("preset", "Start with",
            c("Typical metrics · 15" = "typical", "Timing and rhythms · 5" = "timing",
              "Thresholds and level · 3" = "starter", "Episodes and smoothed light · 3" = "episodes")),
          shiny::conditionalPanel("input.preset === 'episodes'",
            tags$p("Compare pulses allowing short interruptions with uninterrupted episodes at 250 lx. See both against measured light and a 90-minute moving average.")),
          shiny::conditionalPanel("input.preset === 'typical'",
            tags$p("LightLogR 0.10.3 · summary_metrics(). Thirteen results per day and two rhythm indices per person."),
            tags$p("The brightest 10 h and darkest 5 h use log levels. The dark window can wrap past midnight. The two low-light ranges both include 1 lx."),
            shiny::textOutput("preset_coverage")),
          shiny::conditionalPanel("input.preset === 'timing'",
            tags$p("Compare half-dose time, light-weighted time and a bright window per day, then stability and variability across days.")),
          shiny::conditionalPanel("input.preset === 'starter'",
            tags$p("Compare time at or above 250 and 1,000 lx with the highest level sustained for 13 hours in total.")),
          tags$p("This replaces your selected cards and restores default grouping by metric. Your shared measurement and Dashboard rule stay the same. Calculate to update saved results.")),
        tags$div(class = "modal-footer",
          tags$button(type = "button", class = "btn btn-outline-secondary", `data-bs-dismiss` = "modal", "Cancel"),
          shiny::actionButton("use_preset", "Replace cards", class = "btn-primary", `data-bs-dismiss` = "modal")))))
}

card_picker <- function() {
  tags$div(id = "metric-picker", class = "modal mc-picker", tabindex = "-1",
    `aria-labelledby` = "metric-picker-title", `aria-hidden` = "true",
    tags$div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      tags$div(class = "modal-content",
        tags$div(class = "modal-header",
          tags$h2(id = "metric-picker-title", class = "modal-title", "Choose a metric to add"),
          tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal",
                      `aria-label` = "Close metric picker")),
        shiny::uiOutput("picker_options", class = "modal-body"))))
}

# Both Add routes point to the same focusable slot at the end of the list.
# The browser focuses it immediately. Tab then enters the new card.
card_slot <- function(number) {
  tags$div(id = paste0("new-card-", number), class = "mc-slot", tabindex = "-1")
}

picker_options <- function(number, shelf = FALSE) {
  target <- paste0("#new-card-", number)
  option <- function(entry) {
    card <- library_card(entry)
    d <- card_identity(card$type, card$field)
    result <- if (length(d$outputs)) field_name(d$outputs, card$field)
    detail <- paste(c(d$category, result), collapse = " · ")
    if (shelf) return(tags$span(id = paste0("add_", entry), class = "action-button",
      tags$a(href = target, class = paste("btn mc-tile", d$colour),
        `aria-label` = paste("Add", d$name, "·", detail),
        tags$span(class = "mc-tile-head", visualization_icon(d$icon),
                  tags$span(class = "mc-plus", visualization_icon("plus-lg"))),
        tags$span(class = "mc-category", result %||% d$category), tags$strong(d$name))))
    tags$span(id = paste0("append_", entry), class = "action-button", `data-bs-dismiss` = "modal",
      tags$a(href = target, class = "btn mc-pick",
        visualization_icon(d$icon),
        tags$span(class = "action-label", tags$strong(d$name), tags$small(detail))))
  }
  lapply(names(card_shelves), function(category) {
    entries <- lapply(card_shelves[[category]], option)
    if (shelf) shiny::conditionalPanel(sprintf("input.family === '%s'", category),
      tags$div(class = "mc-shelf", entries))
    else shiny::tagList(tags$h3(category), entries)
  })
}

category_badge <- function(card, field = card$field) {
  d <- card_identity(card$type, field)
  tags$span(class = paste("mc-id", d$colour), visualization_icon(d$icon),
    tags$span(card$id, "·", d$category))
}

# The shelf names a family. The selected card names the current question.
card_heading <- function(key, comparison, when = "first") {
  if (key == "level") {
    return(if (comparison == "below") "Lowest ceiling for duration" else "Highest level for duration")
  }
  subject <- if (key == "episode") "Episodes" else if (key == "spell") "Longest spell" else if (key == "minutes") "Time" else
    switch(when, first = "First time", mean = "Mean time", last = "Last time")
  paste(subject, switch(comparison,
    above = "at or above level", below = "at or below level", between = "between levels"))
}

dynamic_heading <- function(key) length(card_types[[key]]$modes) || key %in% c("window", "barroso")

# Browsers and base R plots use the same category palette.
card_palette_css <- function() {
  category <- paste0(".mc-cat-", tolower(names(card_colours)))
  rules <- sprintf("%s, .mc-active:has(%s) { --family: %s; }", category, category, card_colours)
  tags$style(htmltools::HTML(paste(rules, collapse = "\n")))
}

midnight_control <- function(id, key) {
  # Resolve the shared and per-card menus before offering the extra date rule.
  group <- sprintf("(input.%s_group === 'shared' ? input.shared_group : input.%s_group)", id, id)
  tags$div(class = "mc-midnight",
    shiny::conditionalPanel(paste0(group, " === 'default' && output.day_grouped === 'no'"),
      shiny::checkboxInput(paste0(id, "_across"),
        tags$span("⇥ Continue across days", tags$span(class = "visually-hidden", paste("for", id))), FALSE),
      tags$p(switch(key, ema = "Carry the moving average through midnight.",
        cross = "Count changes between the last minute of one day and the first minute of the next.",
        "Allow an interval to continue through midnight."),
        " You can still view each day in Timeline.")),
    shiny::conditionalPanel(paste0(group, " !== 'pool' && output.day_grouped === 'yes'"),
      tags$p("Local date in Prepare keeps days separate. Choose Participant there to allow calculations across days.")),
    shiny::conditionalPanel(paste0(group, " === 'main' && output.day_grouped === 'no'"),
      tags$p("⇥ Across days within each applied group. Choose Metric-specific default to calculate each day separately.")),
    shiny::conditionalPanel(paste0(group, " === 'pool'"),
      tags$p("Pooling needs one continuous recording. Days in that recording stay together.")))
}

card_controls <- function(card) {
  id <- card$id
  key <- card$type
  def <- card_types[[key]]
  field <- function(name) paste(id, name, sep = "_")
  control_label <- function(label) tags$span(label, tags$span(class = "visually-hidden", paste("for", id)))
  threshold <- function(label, upper = 1e6, lower = 0, step = .01) {
    shiny::numericInput(field("value"), control_label(label), card$setting, min = lower,
      max = upper, step = step, width = "100%", updateOn = "blur")
  }
  between <- sprintf("input.%s === 'between'", field("comparison"))
  conditional_label <- function(condition, text) {
    result <- shiny::conditionalPanel(condition, text)
    result$name <- "span"
    result
  }
  tags$article(id = paste0("card_", id), class = "mc-active", tabindex = "-1",
    `aria-labelledby` = field("title"),
    tags$div(class = "mc-row",
      tags$div(class = "mc-id-row",
        if (length(def$outputs)) shiny::uiOutput(field("badge"), inline = TRUE) else category_badge(card),
        shiny::conditionalPanel("output.completed === 'yes'",
          shiny::actionButton(field("focus"), "Calculate first", class = "mc-focus", disabled = TRUE))),
      tags$div(class = "mc-ident",
        if (dynamic_heading(key)) shiny::textOutput(field("title"), container = tags$h3)
        else tags$h3(id = field("title"), def$name)),
      if (key %in% c("minutes", "first", "spell", "pulse", "episode")) tags$div(class = "mc-levels",
        threshold(shiny::tagList(
          conditional_label(paste0("!(", between, ")"), "Threshold (lx)"),
          conditional_label(between, "From (lx)"))),
        shiny::conditionalPanel(between,
          shiny::numericInput(field("upper"), control_label("Under (lx)"),
            card$upper %||% max(1000, card$setting * 2), min = 0, max = 1e6, step = .01,
            width = "100%", updateOn = "blur"))),
      if (key == "cross") threshold("Threshold (lx)"),
      if (key == "ema") threshold("Half-life (min)", 1440, 1, 1),
      if (key == "level") threshold("Total time (h)", 24, 1, 1),
      if (key == "window") threshold("Window (h)", 23, 1, 1),
      if (key %in% c("half", "centroid", "barroso", "stability", "variability"))
        tags$span(class = "mc-unit", if (def$daily) "Full day" else "2+ full days"),
      if (key %in% c("disparity", "recorded")) tags$span(class = "mc-unit",
        if (key == "recorded") "Usable min" else "Unitless"),
      if (key == "dose") tags$span(class = "mc-unit", "lx·h"),
      if (key == "mder") tags$span(class = "mc-unit", "Median ratio"),
      tags$span(id = field("remove"), class = "action-button mc-remove",
        tags$a(href = "#selected", title = paste("Remove", id),
               `aria-labelledby` = paste(field("remove_name"), field("title")),
               tags$span(id = field("remove_name"), class = "visually-hidden", paste("Remove", id)),
               visualization_icon("x-lg")))),
    if (key %in% c("minutes", "first", "spell", "pulse", "episode"))
      shiny::conditionalPanel(between, tags$p(class = "mc-range", "Includes the lower level and excludes the upper level.")),
    if (key == "mder") tags$div(class = "mc-roles",
      card_select(field("numerator"), control_label("Melanopic EDI"),
        c("Choose input" = "", "MEDI (lx)" = "MEDI"), "MEDI"),
      card_select(field("denominator"), control_label("Photopic illuminance"),
        c("Choose input" = "", "LIGHT (lx)" = "LIGHT"), "LIGHT"),
      tags$p("One ratio per minute. A zero denominator gives no ratio.")),
    tags$details(class = "mc-settings",
      tags$summary(tags$span(class = "mc-settings-name", visualization_icon("sliders"), "Settings",
        tags$span(class = "visually-hidden", paste("for", id))),
        shiny::uiOutput(field("summary"), inline = TRUE)),
      tags$div(class = "mc-settings-body",
        if (key == "first") card_select(field("when"), control_label("Time to report"),
          c("First" = "first", "Mean" = "mean", "Last" = "last"), card$when),
        if (length(def$modes)) card_select(field("comparison"), control_label("Comparison"), def$modes, card$comparison),
        if (key %in% c("pulse", "episode")) shiny::tagList(
          tags$div(class = "mc-event-settings",
            shiny::numericInput(field("minimum"), control_label("Min length (min)"), 2,
              min = 1, max = 1440, step = 1, updateOn = "blur"),
            shiny::numericInput(field("interrupt"), control_label("Max break (min)"),
              if (key == "pulse") 8 else 0, min = 0, max = 1440, step = 1, updateOn = "blur")),
          if (key == "pulse") shiny::numericInput(field("percent"), control_label("Max interruption (%)"),
            25, min = 0, max = 100, step = 1, updateOn = "blur"),
          tags$p("A break is a measured spell outside the chosen levels. Set Max break to 0 for uninterrupted runs.")),
        if (key == "centroid") card_select(field("bin"), control_label("Average before weighting"),
          c("Use each minute" = "1", "15 minutes" = "15", "30 minutes" = "30", "1 hour" = "60")),
        if (key == "window") shiny::tagList(
          card_select(field("period"), control_label("Window"),
            c("Brightest" = "brightest", "Darkest" = "darkest"), card$period),
          card_select(field("scale"), control_label("Find and average on"),
            c("Original lux scale" = "raw", "Log scale · back to lux" = "log"), card$scale),
          shiny::checkboxInput(field("wrap"), control_label("Wrap to the start of the same day"), isTRUE(card$wrap))),
        if (length(def$outputs)) card_select(field("field"), control_label("Result to compare"), def$outputs, card$field),
        shiny::textInput(field("label"), control_label("Result name"), "", updateOn = "blur"),
        tags$p("Clear the field to follow the settings automatically."),
        if (key != "mder") card_select(field("variable"), control_label("Measurement"),
          c("Use shared measurement" = "shared", variable_choices)),
        card_select(field("group"), control_label("Grouping"),
          c("Use shared grouping" = "shared", group_options)),
        if (key %in% trace_metrics) midnight_control(id, key),
        tags$p(switch(key,
          minutes = "TAT counts minutes at or above a level. TBT counts minutes at or below it. Between includes the lower limit only.",
          level = "Find the highest level reached or exceeded, or the lowest level stayed at or below, for the total time. The minutes can be spread out.",
          first = "First and Last use matching readings. Mean averages their timestamps, including dates, and can fall between readings.",
          spell = "Longest unbroken run of matching minutes. A gap prevents a result. Daily groups stop at midnight.",
          episode = "Find start and end times. LightLogR centres each minute on its timestamp. The table compares counts.",
          pulse = "LightLogR checks both the length and proportion of interruptions. Its summary includes accepted breaks. See the included minutes on Timeline.",
          ema = "Exponential moving average (EMA). Longer half-lives smooth more. The filter starts from zero for each group. Use complete, consecutive days.",
          half = "The minute whose accumulated exposure is closest to half the day’s total. Needs positive exposure.",
          centroid = "Average time weighted by light level. Binning uses the mean light level at the start of each bin. Needs positive exposure.",
          window = "Find a consecutive window of 1 to 23 hours. Ties use the first window. Log uses log10(lux + 0.1) and reverses the transform for the mean. Wrap joins late and early minutes of this date.",
          barroso = "Bright and dark thresholds cover 6 h and 8 h respectively. Means trim 20% from each tail. Spells stop at midnight. Variation divides the standard deviation by the mean. Open a daily result to see all seven values.",
          stability = "How similar is the hourly pattern across days? Default groups by person. Needs at least two consecutive complete days with varying hourly means.",
          variability = "How much does light change from hour to hour? Default groups by person. Needs at least two consecutive complete days with varying hourly means.",
          cross = "Counts changes between below and at or above the threshold. Timeline marks the first reading on the new side of each change.",
          recorded = "Usable minutes after daily coverage checks. This counts measured zeros and skips missing minutes.",
          disparity = "Average absolute change in log light level between consecutive minutes. LightLogR adds 1 lx before taking ratios.",
          dose = "Adds observed light exposure in lux-hours. This example requires consecutive minutes.",
          mder = "The card uses its own two inputs. It summarizes the minute ratios by their median. Both readings must be from the same recording and minute.")),
        tags$a(href = def$reference, target = "_blank", rel = "noopener noreferrer",
          if (key == "mder") "CIE definition of MDER" else paste0("LightLogR::", def$public, "()")))))
}

card_spec_from_input <- function(card, input, has_date = FALSE) {
  get_field <- function(field) input[[paste(card$id, field, sep = "_")]]
  type <- card$type
  ready <- function(x) {
    shiny::req(length(x) == 1L)
    x
  }
  key <- if (type == "first") ready(get_field("when")) else type
  comparison <- if (length(card_types[[type]]$modes)) ready(get_field("comparison")) else "none"
  setting <- if (type == "centroid") as.numeric(ready(get_field("bin"))) else
    if (card_types[[type]]$parameter %in% c("duration", "threshold", "decay")) ready(get_field("value")) else card$setting
  card_spec(card$id, key, ready(get_field("label")), setting,
    if (type == "mder") "pair" else ready(get_field("variable")), ready(get_field("group")),
    input$variable, input$shared_group,
    if (type == "mder") ready(get_field("numerator")) else "",
    if (type == "mder") ready(get_field("denominator")) else "",
    comparison, if (comparison == "between") ready(get_field("upper")) else NA_real_,
    field = if (length(card_types[[type]]$outputs)) ready(get_field("field")),
    period_type = if (type == "window") ready(get_field("period")),
    light_scale = if (type == "window") ready(get_field("scale")),
    wrap = if (type == "window") ready(get_field("wrap")) else FALSE,
    min_length = if (type %in% c("pulse", "episode")) ready(get_field("minimum")),
    max_break = if (type %in% c("pulse", "episode")) ready(get_field("interrupt")),
    break_percent = if (type == "pulse") ready(get_field("percent")),
    across_days = !has_date && isTRUE(get_field("across")))
}

card_inputs_server <- function(input, output, session, starting = initial_cards, on_focus = function(id) NULL,
                               has_date = shiny::reactive(TRUE)) {
  # Only the new or removed element changes. Every other input retains its
  # own value, disclosure and focus. Removed numbers are never recycled.
  cards <- shiny::reactiveVal(starting)
  next_id <- shiny::reactiveVal(length(starting) + 1L)
  output$shelf_options <- shiny::renderUI(picker_options(next_id(), TRUE))
  output$picker_options <- shiny::renderUI(picker_options(next_id()))
  shiny::outputOptions(output, "picker_options", suspendWhenHidden = FALSE)
  notice <- shiny::reactiveVal("")
  output$day_grouped <- shiny::renderText(if (has_date()) "yes" else "no")
  shiny::outputOptions(output, "day_grouped", suspendWhenHidden = FALSE)
  specs <- shiny::reactive({
    shiny::req(input$variable, input$shared_group)
    name_cards(dplyr::bind_rows(lapply(cards(), card_spec_from_input, input = input, has_date = has_date())),
               has_date = has_date())
  })
  shiny::observe({
    draft <- specs()
    if (!nrow(draft)) return()
    for (i in which(draft$automatic))
      shiny::updateTextInput(session, paste0(draft$instance[i], "_label"), placeholder = draft$label[i])
  })
  focus_handlers <- new.env(parent = emptyenv())
  bind_card <- function(card) {
    force(card)
    focus_handlers[[card$id]] <- shiny::observeEvent(input[[paste0(card$id, "_focus")]],
      on_focus(card$id), ignoreInit = TRUE)
    if (length(card_types[[card$type]]$outputs)) {
      output[[paste0(card$id, "_badge")]] <- shiny::renderUI({
        category_badge(card, input[[paste0(card$id, "_field")]] %||% card$field)
      })
    }
    if (dynamic_heading(card$type)) {
      output[[paste0(card$id, "_title")]] <- shiny::renderText({
        if (card$type == "window") return(paste(
          if (identical(input[[paste0(card$id, "_period")]], "darkest")) "Darkest" else "Brightest",
          "window ·", tolower(field_name(window_fields, input[[paste0(card$id, "_field")]] %||% "mean"))))
        if (card$type == "barroso") return(paste("Barroso ·",
          field_name(barroso_fields, input[[paste0(card$id, "_field")]] %||% "bright_threshold")))
        if (card$type == "pulse") return(paste("Pulses ·",
          field_name(pulse_fields, input[[paste0(card$id, "_field")]] %||% card$field %||% "n")))
        card_heading(card$type, input[[paste0(card$id, "_comparison")]] %||% "above",
                     input[[paste0(card$id, "_when")]] %||% "first")
      })
    }
    output[[paste0(card$id, "_summary")]] <- shiny::renderUI({
      s <- specs()[specs()$instance == card$id, ]
      shiny::req(nrow(s))
      label <- s$label
      measure <- if (s$metric == "mder") {
        if (s$numerator == "" || s$denominator == "") "Inputs needed" else "MEDI / LIGHT"
      } else if (s$source == "shared") "Shared" else s$variable
      group <- if (s$group_mode == "default" && !card_type(s$metric)$daily) "Per person" else
        if (s$group_source == "shared") "Shared groups" else
        switch(s$group_mode, default = "Default", main = "Strict", pool = "Pooled")
      if (s$metric %in% trace_metrics) {
        group <- if (s$pooled) "Pooled" else if (continues_across_days(s, has_date())) {
          if (s$automatic) "Across days" else "⇥ Across days"
        } else "Daily"
      }
      description <- if (measure == "Shared" && group == "Shared groups") "Shared settings" else
        paste(if (measure == "Shared") "Shared input" else measure, group, sep = " · ")
      tags$span(class = "mc-applied", paste(label, description, sep = " · "))
    })
  }
  lapply(starting, bind_card)
  unbind_card <- function(card) {
    focus_handlers[[card$id]]$destroy()
    focus_handlers[[card$id]] <- NULL
    if (length(card_types[[card$type]]$outputs)) output[[paste0(card$id, "_badge")]] <- NULL
    if (dynamic_heading(card$type)) output[[paste0(card$id, "_title")]] <- NULL
    output[[paste0(card$id, "_summary")]] <- NULL
  }
  shiny::observeEvent(input$use_preset, {
    shiny::req(input$preset %in% c("typical", "timing", "starter", "episodes"))
    new <- starter_cards(input$preset, next_id())
    lapply(cards(), unbind_card)
    shiny::updateSelectInput(session, "shared_group", selected = "default")
    next_id(next_id() + length(new))
    shiny::removeUI("#card-list > *", multiple = TRUE, session = session)
    shiny::insertUI("#card-list", where = "beforeEnd", session = session,
      ui = shiny::tagList(lapply(new, card_controls), card_slot(next_id())))
    lapply(new, bind_card)
    cards(new)
    notice(paste(length(new), "preset cards selected."))
  }, ignoreInit = TRUE)
  for (entry in unlist(card_shelves, use.names = FALSE)) for (location in c("add_", "append_")) local({
    option <- library_card(entry)
    trigger <- paste0(location, entry)
    shiny::observeEvent(input[[trigger]], {
      def <- card_types[[option$type]]
      number <- next_id()
      id <- paste0("M", number)
      new <- c(option, list(id = id, setting = def$setting, slot = paste0("#new-card-", number)))
      shiny::insertUI(new$slot, where = "beforeEnd", ui = card_controls(new), session = session)
      next_id(number + 1L)
      shiny::insertUI("#card-list", where = "beforeEnd", ui = card_slot(next_id()), session = session)
      bind_card(new)
      cards(c(cards(), list(new)))
      notice(paste("Added", id, "·", def$name))
    }, ignoreInit = TRUE)
  })
  shiny::observe({
    current <- cards()
    remove <- vapply(current, function(card) isTRUE(input[[paste0(card$id, "_remove")]] > 0), logical(1))
    if (!any(remove)) return()
    for (card in current[remove]) {
      shiny::removeUI(card$slot %||% paste0("#card_", card$id), session = session)
      unbind_card(card)
      notice(paste("Removed", card$id, "·", card_types[[card$type]]$name))
    }
    cards(current[!remove])
  })
  output$notice <- shiny::renderText(notice())
  output$count <- shiny::renderText(length(cards()))
  list(specs = specs, ids = shiny::reactive(vapply(cards(), function(card) card$id, character(1))))
}
