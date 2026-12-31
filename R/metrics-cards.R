# Qualify the few input/output references in each fixed UI condition once.
# Passing ns to each panel instead makes Shiny copy the module's entire
# input and output scope on every message, even in inactive workspaces.
metric_panel <- function(condition, ..., ns) {
  prefix <- ns("")
  condition <- gsub("input['", paste0("input['", prefix), condition, fixed = TRUE)
  condition <- gsub("\\b(input|output)\\.([a-zA-Z0-9_]+)", paste0("\\1['", prefix, "\\2']"), condition)
  shiny::conditionalPanel(condition, ...)
}

card_select <- function(id, label, choices, selected = NULL) {
  shiny::selectInput(id, label, choices, selected = selected, selectize = FALSE,
                     width = if (!endsWith(id, "-view")) "100%")
}

metric_variables <- function(vars) stats::setNames(names(vars), vars)
group_options <- c("Metric-specific default" = "default", "Applied groups (strict)" = "main", "Pool everything" = "pool")

add_metric_button <- function(ns) {
  tags$button(type = "button", class = "btn btn-outline-secondary mc-add",
    `data-bs-toggle` = "modal", `data-bs-target` = paste0("#", ns("metric-picker")), `aria-haspopup` = "dialog",
    visualization_icon("plus-lg"), "Add a metric")
}

card_library <- function(ns) {
  tags$section(class = "mc-library", `aria-label` = "Metric library",
    tags$div(class = "mc-library-head",
      add_metric_button(ns),
      tags$div(class = "mc-families", role = "group", `aria-label` = "Browse by category",
        lapply(names(card_shelves), function(category) {
          first <- library_card(card_shelves[[category]][1])
          tags$button(type = "button", class = paste("mc-family", paste0("mc-cat-", tolower(category))),
            `data-family` = category, `aria-expanded` = "false", `aria-controls` = ns(paste0("shelf_", category)),
            visualization_icon(card_identity(first$type, first$field)$icon), category)
        })),
      tags$button(type = "button", class = "btn btn-outline-secondary mc-preset",
        `data-bs-toggle` = "modal", `data-bs-target` = paste0("#", ns("metric-presets")), `aria-haspopup` = "dialog",
        visualization_icon("collection"), "Choose preset")),
    shiny::uiOutput(ns("shelf_options")))
}

preset_picker <- function(ns) {
  tags$div(id = ns("metric-presets"), class = "modal", tabindex = "-1",
    `aria-labelledby` = ns("presets-title"), `aria-hidden` = "true",
    tags$div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      tags$div(class = "modal-content",
        tags$div(class = "modal-header", tags$h2(id = ns("presets-title"), class = "modal-title", "Choose a preset"),
          tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = "Close")),
        tags$div(class = "modal-body",
          card_select(ns("preset"), "Start with",
            c("Typical metrics \u00b7 15" = "typical", "Timing and rhythms \u00b7 5" = "timing",
              "Light responses \u00b7 2" = "response",
              "Thresholds and M10 \u00b7 3" = "starter", "Episodes and smoothed light \u00b7 3" = "episodes")),
          metric_panel(ns = ns, "input.preset === 'response'",
            tags$p("Calculate direct and circadian responses from paired melanopic EDI and illuminance. Enter a habitual sleep onset for nvRC.")),
          metric_panel(ns = ns, "input.preset === 'episodes'",
            tags$p("Compare pulses allowing short interruptions with uninterrupted episodes at 250 in the selected unit. See both against the readings and a 90-minute moving average.")),
          metric_panel(ns = ns, "input.preset === 'typical'",
            tags$p("Thirteen results per day and two rhythm indices per person. Both low-light ranges include a reading of 1."),
            tags$p("Bright and dark windows default to 10 h on the log scale. The dark window can wrap past midnight."),
            shiny::textOutput(ns("preset_coverage"))),
          metric_panel(ns = ns, "input.preset === 'timing'",
            tags$p("Compare half-dose time, light-weighted time and a bright window per day, then stability and variability across days.")),
          metric_panel(ns = ns, "input.preset === 'starter'",
            tags$p("Compare time at or above 250 and 1,000 in the selected unit with the mean over the brightest 10 consecutive hours of each day (M10).")),
          tags$p("This replaces your selected cards and restores default grouping by metric. Your shared measurement and Dashboard rule stay the same. Calculate to update saved results.")),
        tags$div(class = "modal-footer",
          tags$button(type = "button", class = "btn btn-outline-secondary", `data-bs-dismiss` = "modal", "Cancel"),
          shiny::actionButton(ns("use_preset"), "Replace cards", class = "btn-primary", `data-bs-dismiss` = "modal")))))
}

card_picker <- function(ns) {
  tags$div(id = ns("metric-picker"), class = "modal mc-picker", tabindex = "-1",
    `aria-labelledby` = ns("metric-picker-title"), `aria-hidden` = "true",
    tags$div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      tags$div(class = "modal-content",
        tags$div(class = "modal-header",
          tags$h2(id = ns("metric-picker-title"), class = "modal-title", "Choose a metric to add"),
          tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal",
                      `aria-label` = "Close metric picker")),
        shiny::uiOutput(ns("picker_options"), class = "modal-body"))))
}

# The catalogue and the category shortcuts share a focus target. It is
# present before the new card arrives, even with a slow connection.
card_slot <- function(number, ns) {
  tags$div(id = ns(paste0("new-card-", number)), class = "mc-slot", tabindex = "-1")
}

picker_options <- function(number, shelf = FALSE, ns) {
  target <- paste0("#", ns(paste0("new-card-", number)))
  option <- function(entry) {
    card <- library_card(entry)
    d <- card_identity(card$type, card$field)
    result <- if (length(d$outputs)) field_name(d$outputs, card$field)
    detail <- paste(c(d$category, result), collapse = " \u00b7 ")
    if (shelf) return(tags$span(id = ns(paste0("add_", entry)), class = "action-button",
      tags$a(href = target, class = paste("btn mc-tile", d$colour),
        `aria-label` = paste("Add", d$name, "\u00b7", detail),
        tags$span(class = "mc-tile-head", visualization_icon(d$icon),
                  tags$span(class = "mc-plus", visualization_icon("plus-lg"))),
        tags$span(class = "mc-category", result %||% d$category), tags$strong(d$name))))
    tags$span(id = ns(paste0("append_", entry)), class = "action-button", `data-bs-dismiss` = "modal",
      tags$a(href = target, class = "btn mc-pick",
        visualization_icon(d$icon),
        tags$span(class = "action-label", tags$strong(d$name), tags$small(detail))))
  }
  lapply(names(card_shelves), function(category) {
    entries <- lapply(card_shelves[[category]], option)
    if (shelf) tags$div(id = ns(paste0("shelf_", category)), class = "mc-shelf",
      `data-shelf` = category, entries)
    else shiny::tagList(tags$h3(category), entries)
  })
}

card_number_tag <- function(number) tags$span(class = "mc-number", number)

category_badge <- function(card, field = card$field, number = card$id) {
  d <- card_identity(card$type, field)
  tags$span(class = paste("mc-id", d$colour), visualization_icon(d$icon),
    tags$span(card_number_tag(number), " \u00b7 ", d$category))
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
  shelves <- sprintf('.mc-library:has([data-family="%s"][aria-expanded="true"]) [data-shelf="%s"] { display: grid; }',
    names(card_shelves), names(card_shelves))
  tags$style(htmltools::HTML(paste(c(rules, shelves), collapse = "\n")))
}

midnight_control <- function(id, key, ns, number, across = FALSE) {
  # Resolve the shared and per-card menus before offering the extra date rule.
  group <- sprintf("(input.%s_group === 'shared' ? input.shared_group : input.%s_group)", id, id)
  tags$div(class = "mc-midnight",
    metric_panel(ns = ns, paste0(group, " === 'default' && output.day_grouped === 'no'"),
      shiny::checkboxInput(ns(paste0(id, "_across")),
        tags$span("\u21e5 Continue across days", tags$span(class = "visually-hidden", "for ", card_number_tag(number))), isTRUE(across)),
      tags$p(switch(key, ema = "Carry the moving average through midnight.",
        cross = "Count changes between the last reading of one day and the first reading of the next.",
        "Allow an interval to continue through midnight."),
        " You can still view each day in Timeline.")),
    metric_panel(ns = ns, paste0(group, " !== 'pool' && output.day_grouped === 'yes'"),
      tags$p("Local date in Prepare keeps days separate. Choose Participant there to allow calculations across days.")),
    metric_panel(ns = ns, paste0(group, " === 'main' && output.day_grouped === 'no'"),
      tags$p("\u21e5 Across days within each applied group. Choose Metric-specific default to calculate each day separately.")),
    metric_panel(ns = ns, paste0(group, " === 'pool'"),
      tags$p("Pooling needs one continuous recording. Days in that recording stay together.")))
}

card_controls <- function(card, ns, variable_choices, epoch = 60, number = card$id, dates = character()) {
  id <- card$id
  number <- card$number %||% number
  values <- card$values
  key <- card$type
  def <- card_types[[key]]
  field <- function(name) ns(paste(id, name, sep = "_"))
  control_label <- function(label) tags$span(label, tags$span(class = "visually-hidden", "for ", card_number_tag(number)))
  threshold <- function(label, upper = NA, lower = NA, step = "any") {
    shiny::numericInput(field("value"), control_label(label), card$setting, min = lower,
      max = upper, step = step, width = "100%", updateOn = "blur")
  }
  between <- sprintf("input.%s_comparison === 'between'", id)
  conditional_label <- function(condition, text) {
    result <- metric_panel(ns = ns, condition, text)
    result$name <- "span"
    result
  }
  tags$article(id = ns(paste0("card_", id)), class = if (key %in% response_metrics) "mc-active mc-response" else "mc-active", tabindex = "-1",
    `aria-labelledby` = field("title"),
    tags$div(class = "mc-row",
      tags$div(class = "mc-id-row",
        if (length(def$outputs)) shiny::uiOutput(field("badge"), inline = TRUE) else category_badge(card, number = number),
        metric_panel(ns = ns, "output.completed === 'yes'",
          shiny::actionButton(field("focus"), "Calculate first", class = "mc-focus", disabled = TRUE))),
      tags$div(class = "mc-ident",
        if (dynamic_heading(key)) shiny::textOutput(field("title"), container = tags$h3)
        else tags$h3(id = field("title"), def$name)),
      if (key %in% c("minutes", "first", "spell", "pulse", "episode")) tags$div(class = "mc-levels",
        threshold(shiny::tagList(
          conditional_label(paste0("!(", between, ")"), "Threshold"),
          conditional_label(between, "From"), " ", shiny::textOutput(field("unit"), inline = TRUE))),
        metric_panel(ns = ns, between,
          shiny::numericInput(field("upper"), control_label(shiny::tagList("Under ", shiny::textOutput(field("upper_unit"), inline = TRUE))),
            card$upper %||% max(1000, card$setting * 2), step = "any",
            width = "100%", updateOn = "blur"))),
      if (key == "cross") threshold(shiny::tagList("Threshold ", shiny::textOutput(field("unit"), inline = TRUE))),
      if (key == "ema") threshold("Half-life (min)", 1440, 1, 1),
      if (key == "level") threshold("Total time (h)", 24, 1, 1),
      if (key == "window") threshold("Window (h)", 23, 1, 1),
      if (key %in% c("half", "centroid", "barroso", "stability", "variability"))
        tags$span(class = "mc-unit", if (def$daily) "Full day" else "2+ full days"),
      if (key %in% c("disparity", "recorded")) tags$span(class = "mc-unit",
        if (key == "recorded") "Usable min" else "Unitless"),
      if (key == "dose") tags$span(class = "mc-unit", shiny::textOutput(field("unit"), inline = TRUE)),
      if (key %in% response_metrics) tags$span(class = "mc-unit", "Full day"),
      if (key == "mder") tags$span(class = "mc-unit", "Median ratio"),
      tags$span(id = field("remove"), class = "action-button mc-remove",
        tags$a(href = paste0("#", ns("selected")), title = paste("Remove", number),
               `aria-labelledby` = paste(field("remove_name"), field("title")),
               tags$span(id = field("remove_name"), class = "visually-hidden", "Remove ", card_number_tag(number)),
               visualization_icon("x-lg")))),
    if (key %in% response_metrics)
      response_controls(card, variable_choices, dates, field, control_label, ns),
    if (key == "mder") tags$div(class = "mc-roles",
      card_select(field("numerator"), control_label("Numerator"),
        c("Choose input" = "", variable_choices), values$numerator %||% if ("MEDI" %in% variable_choices) "MEDI" else ""),
      card_select(field("denominator"), control_label("Denominator"),
        c("Choose input" = "", variable_choices), values$denominator %||% if ("LIGHT" %in% variable_choices) "LIGHT" else ""),
      tags$p("For melanopic DER, divide melanopic EDI by photopic illuminance, both in lux. A zero denominator gives no ratio.")),
    tags$details(class = "mc-settings",
      tags$summary(tags$span(class = "mc-settings-name", visualization_icon("sliders"), "Settings",
        tags$span(class = "visually-hidden", "for ", card_number_tag(number))),
        shiny::uiOutput(field("summary"), inline = TRUE)),
      tags$div(class = "mc-settings-body",
        if (key == "first") card_select(field("when"), control_label("Time to report"),
          c("First" = "first", "Mean" = "mean", "Last" = "last"), card$when),
        if (length(def$modes)) card_select(field("comparison"), control_label("Comparison"), def$modes, card$comparison),
        if ("between" %in% def$modes)
          metric_panel(ns = ns, between, tags$p(class = "mc-range", "Includes the lower level and excludes the upper level.")),
        if (key %in% c("pulse", "episode")) shiny::tagList(
          tags$div(class = "mc-event-settings",
            shiny::numericInput(field("minimum"), control_label("Min length (min)"), values$minimum %||% (ceiling(120 / epoch) * epoch / 60),
              min = 0, max = 1440, step = "any", updateOn = "blur"),
            shiny::numericInput(field("interrupt"), control_label("Max break (min)"),
              values$interrupt %||% (if (key == "pulse") ceiling(480 / epoch) * epoch / 60 else 0), min = 0, max = 1440, step = "any", updateOn = "blur")),
          if (key == "pulse") shiny::numericInput(field("percent"), control_label("Max interruption (%)"),
            values$percent %||% 25, min = 0, max = 100, step = 1, updateOn = "blur"),
          tags$p("A break is a measured spell outside the chosen levels. Set Max break to 0 for uninterrupted runs.")),
        if (key == "centroid") card_select(field("bin"), control_label("Average before weighting"),
          c("Use each reading" = "1", "15 minutes" = "15", "30 minutes" = "30", "1 hour" = "60"), values$bin),
        if (key == "window") shiny::tagList(
          card_select(field("period"), control_label("Window"),
            c("Brightest" = "brightest", "Darkest" = "darkest"), card$period),
          card_select(field("scale"), control_label("Find and average on"),
            c("Original scale" = "raw", "Log scale \u00b7 back to original units" = "log"), card$scale),
          shiny::checkboxInput(field("wrap"), control_label("Wrap to the start of the same day"), isTRUE(card$wrap))),
        if (length(def$outputs) && key != "nvrc") card_select(field("field"), control_label("Result to compare"), def$outputs, card$field),
        shiny::textInput(field("label"), control_label("Result name"), values$label %||% "", updateOn = "blur"),
        tags$p("Clear the field to follow the settings automatically."),
        if (!key %in% c("mder", response_metrics)) card_select(field("variable"), control_label("Measurement"),
          c("Use shared measurement" = "shared", variable_choices), values$variable),
        if (!key %in% response_metrics) card_select(field("group"), control_label("Grouping"),
          c("Use shared grouping" = "shared", group_options), values$group),
        if (key %in% response_metrics) tags$div(class = "mc-midnight",
          metric_panel(ns = ns, "output.day_grouped === 'no'",
            shiny::checkboxInput(field("across"), control_label("Continue across days"), card$values$across %||% TRUE),
            tags$p("Earlier light can affect the next day. Clear to restart each day at midnight.")),
          metric_panel(ns = ns, "output.day_grouped === 'yes'",
            tags$p("Grouping by day in Prepare restarts the model each day. Group by participant to continue across days."))),
        if (key %in% trace_metrics) midnight_control(id, key, ns, number, card$values$across),
        tags$p(switch(key,
          minutes = "TAT counts minutes at or above a level. TBT counts minutes at or below it. Between includes the lower limit only.",
          level = "Find the highest level reached or exceeded, or the lowest level stayed at or below, for the total time. The minutes can be spread out.",
          first = "First and Last use matching readings. Mean averages their timestamps, including dates, and can fall between readings.",
          spell = "Longest unbroken run of matching readings. A gap prevents a result. Daily groups stop at midnight.",
          episode = "Find start and end times. LightLogR centres each sample interval on its timestamp. The table compares counts.",
          pulse = "LightLogR checks both the length and proportion of interruptions. Its summary includes accepted breaks. See the included readings on Timeline.",
          ema = "Exponential moving average (EMA). Longer half-lives smooth more. The filter starts from zero for each group. Use complete, consecutive days.",
          half = "The reading whose accumulated exposure is closest to half the day\u2019s total. Needs positive exposure.",
          centroid = "Average time weighted by light level. Binning uses the mean light level at the start of each bin. Needs positive exposure.",
          window = "Find a consecutive window of 1 to 23 hours. Ties use the first window. Log uses log10(lux + 0.1) and reverses the transform for the mean. Wrap joins late and early readings of this date.",
          barroso = "Bright and dark thresholds cover 6 h and 8 h respectively. Means trim 20% from each tail. Spells stop at midnight. Variation divides the standard deviation by the mean. Open a daily result to see all seven values.",
          stability = "How similar is the hourly pattern across days? Default groups by person. Needs at least two consecutive complete days with varying hourly means.",
          variability = "How much does light change from hour to hour? Default groups by person. Needs at least two consecutive complete days with varying hourly means.",
          cross = "Counts changes between below and at or above the threshold. Timeline marks the first reading on the new side of each change.",
          recorded = "Usable minutes after daily coverage checks. This counts measured zeros and skips missing readings.",
          disparity = "Average absolute change in log light level between consecutive readings. LightLogR adds 1 before taking ratios.",
          dose = "Multiplies each observed level by the sampling interval in hours. Requires consecutive readings.",
          nvrd = "LightLogR models the direct response throughout each complete local day. The table shows its integral for that day in response hours.",
          nvrc = "Compare against a measured day from the same recording at identical local times. Each day uses the same habitual sleep onset. The peak is the maximum model output.",
          mder = "The card uses its own two inputs. It summarizes paired ratios by their median. Both readings must be from the same recording and timestamp.")),
        tags$a(href = def$reference, target = "_blank", rel = "noopener noreferrer",
          if (key == "mder") "CIE definition of MDER" else paste0("LightLogR::", def$public, "()")))))
}

card_spec_from_input <- function(card, input, has_date = FALSE, shared_variable = input$variable) {
  get_field <- function(field) input[[paste(card$id, field, sep = "_")]]
  type <- card$type
  ready <- function(x) {
    shiny::req(length(x) == 1L)
    x
  }
  paired <- type %in% c("mder", response_metrics)
  key <- if (type == "first") ready(get_field("when")) else type
  comparison <- if (length(card_types[[type]]$modes)) ready(get_field("comparison")) else "none"
  setting <- if (type == "centroid") as.numeric(ready(get_field("bin"))) else
    if (card_types[[type]]$parameter %in% c("duration", "threshold", "decay")) ready(get_field("value")) else card$setting
  card_spec(card$id, key, ready(get_field("label")), setting,
    if (paired) "pair" else ready(get_field("variable")),
    if (type %in% response_metrics) "default" else ready(get_field("group")),
    shared_variable, input$shared_group,
    if (paired) ready(get_field("numerator")) else "",
    if (paired) ready(get_field("denominator")) else "",
    comparison, if (comparison == "between") ready(get_field("upper")) else NA_real_,
    field = if (length(card_types[[type]]$outputs)) ready(get_field("field")),
    period_type = if (type == "window") ready(get_field("period")),
    light_scale = if (type == "window") ready(get_field("scale")),
    wrap = if (type == "window") ready(get_field("wrap")) else FALSE,
    min_length = if (type %in% c("pulse", "episode")) ready(get_field("minimum")),
    max_break = if (type %in% c("pulse", "episode")) ready(get_field("interrupt")),
    break_percent = if (type == "pulse") ready(get_field("percent")),
    across_days = !has_date && isTRUE(if (type %in% response_metrics) ready(get_field("across")) else get_field("across")),
    sleep_onset = if (type == "nvrc") trimws(ready(get_field("sleep_onset"))) else "",
    reference_day = if (type == "nvrc") ready(get_field("reference_day")) else "")
}

card_inputs_server <- function(input, output, session, starting = initial_cards, on_focus = function(id) NULL,
                               has_date, variables, basis, shared = shiny::reactive(input$variable)) {
  ns <- session$ns
  choices <- shiny::reactive(metric_variables(variables()))
  shiny::observeEvent(choices(), {
    vars <- choices()
    keep <- function(value, fallback) if (isTRUE(value %in% vars)) value else fallback
    shiny::updateSelectInput(session, "variable", choices = vars, selected = keep(shared(), vars[1]))
    # Keep an unavailable explicit choice visible, including both sides
    # of a ratio. Undo can restore the column without changing the card.
    refresh <- function(key, placeholder) {
      selected <- input[[key]] %||% unname(placeholder)
      options <- c(placeholder, vars)
      if (!selected %in% options)
        options <- c(options, stats::setNames(selected, paste("Unavailable", selected)))
      shiny::updateSelectInput(session, key, choices = options, selected = selected)
    }
    for (card in cards()) if (card$type %in% c("mder", response_metrics)) {
      for (role in c("numerator", "denominator"))
        refresh(paste0(card$id, "_", role), c("Choose input" = ""))
    } else {
      refresh(paste0(card$id, "_variable"), c("Use shared measurement" = "shared"))
    }
  }, ignoreInit = TRUE)
  # Only the new or removed element changes. Every other input retains its
  # own value, disclosure and focus. Never recycle an input binding.
  cards <- shiny::reactiveVal(starting)
  ids <- shiny::reactive(vapply(cards(), function(card) card$id, character(1)))
  dates <- shiny::reactive(sort(unique(basis()$frame$local_date)))
  shiny::observeEvent(dates(), {
    for (card in cards()) if (card$type == "nvrc") {
      key <- paste0(card$id, "_reference_day")
      value <- input[[key]] %||% ""
      shiny::updateSelectInput(session, key, choices = response_dates(dates(), value), selected = value)
    }
  }, ignoreInit = TRUE)
  numbers <- shiny::reactive(card_numbers(ids()))
  next_id <- shiny::reactiveVal(project_next(starting))
  # Only the next keyboard focus target changes on Add. Render the library
  # and its icons once per workspace, keeping the HTML dependencies intact.
  menu <- function(shelf) {
    template <- htmltools::renderTags(picker_options("NEXT", shelf, ns))
    function(number) {
      sub_target <- paste0("#", ns("new-card-NEXT"))
      html <- gsub(sub_target, paste0("#", ns(paste0("new-card-", number))), template$html, fixed = TRUE)
      htmltools::attachDependencies(htmltools::HTML(html), template$dependencies)
    }
  }
  shelf <- menu(TRUE)
  picker <- menu(FALSE)
  output$shelf_options <- shiny::renderUI(shelf(next_id()))
  shiny::outputOptions(output, "shelf_options", suspendWhenHidden = FALSE)
  output$picker_options <- shiny::renderUI(picker(next_id()))
  shiny::outputOptions(output, "picker_options", suspendWhenHidden = FALSE)
  notice <- shiny::reactiveVal("")
  output$day_grouped <- shiny::renderText(if (has_date()) "yes" else "no")
  shiny::outputOptions(output, "day_grouped", suspendWhenHidden = FALSE)
  specs <- shiny::reactive({
    shiny::req(shared(), input$shared_group)
    rows <- dplyr::bind_rows(lapply(cards(), card_spec_from_input, input = input,
      has_date = has_date(), shared_variable = shared()))
    name_cards(metric_spec_units(basis(), rows), has_date = has_date(), numbers = unname(numbers()))
  })
  # Names can depend on the other cards. Publish only changed rows, once
  # the new controls have bound, so existing units and labels stay in place.
  presentation <- shiny::reactiveValues()
  shiny::observe({
    draft <- specs()
    for (i in seq_len(nrow(draft))) {
      id <- draft$instance[i]
      row <- as.list(draft[i, , drop = FALSE])
      previous <- shiny::isolate(presentation[[id]])
      if (identical(row, previous)) next
      presentation[[id]] <- row
      if (row$automatic && (!isTRUE(previous$automatic) || !identical(row$label, previous$label)))
        shiny::updateTextInput(session, paste0(id, "_label"), placeholder = row$label)
    }
  }, priority = 1)
  focus_handlers <- new.env(parent = emptyenv())
  bind_card <- function(card) {
    force(card)
    if (card_types[[card$type]]$parameter == "threshold" || card$type == "dose") {
      unit_label <- shiny::reactive({
        s <- shiny::req(presentation[[card$id]])
        if (card$type == "dose") {
          s$unit
        } else paste0("(", s$input_unit, ")")
      })
      output[[paste0(card$id, "_unit")]] <- shiny::renderText(unit_label())
      if (length(card_types[[card$type]]$modes))
        output[[paste0(card$id, "_upper_unit")]] <- shiny::renderText(unit_label())
    }
    focus_handlers[[card$id]] <- shiny::observeEvent(input[[paste0(card$id, "_focus")]],
      on_focus(card$id), ignoreInit = TRUE)
    if (length(card_types[[card$type]]$outputs)) {
      output[[paste0(card$id, "_badge")]] <- shiny::renderUI({
        category_badge(card, input[[paste0(card$id, "_field")]] %||% card$field, numbers()[[card$id]])
      })
    }
    if (dynamic_heading(card$type)) {
      output[[paste0(card$id, "_title")]] <- shiny::renderText({
        if (card$type == "window") return(paste(
          if (identical(input[[paste0(card$id, "_period")]], "darkest")) "Darkest" else "Brightest",
          "window \u00b7", tolower(field_name(window_fields, input[[paste0(card$id, "_field")]] %||% "mean"))))
        if (card$type == "barroso") return(paste("Barroso \u00b7",
          field_name(barroso_fields, input[[paste0(card$id, "_field")]] %||% "bright_threshold")))
        if (card$type == "pulse") return(paste("Pulses \u00b7",
          field_name(pulse_fields, input[[paste0(card$id, "_field")]] %||% card$field %||% "n")))
        card_heading(card$type, input[[paste0(card$id, "_comparison")]] %||% "above",
                     input[[paste0(card$id, "_when")]] %||% "first")
      })
    }
    output[[paste0(card$id, "_summary")]] <- shiny::renderUI({
      s <- shiny::req(presentation[[card$id]])
      label <- s$label
      measure <- if (s$metric %in% response_metrics) response_measurement(s) else if (s$metric == "mder") {
        if (s$numerator == "" || s$denominator == "") "Inputs needed" else paste(s$numerator, "/", s$denominator)
      } else if (s$source == "shared") "Shared" else s$variable
      group <- if (s$group_mode == "default") {
          if (card_type(s$metric)$daily) "Daily" else "Multi-day"
        } else
        if (s$group_source == "shared") "Shared groups" else
        switch(s$group_mode, default = "Default", main = "Strict", pool = "Pooled")
      if (s$metric %in% response_metrics) group <- if (s$across_days) "Across days" else "Daily reset"
      if (s$metric %in% trace_metrics) {
        group <- if (s$pooled) "Pooled" else if (continues_across_days(s, has_date())) {
          if (s$automatic) "Across days" else "\u21e5 Across days"
        } else "Daily"
      }
      description <- if (measure == "Shared" && group == "Shared groups") "Shared settings" else
        paste(if (measure == "Shared") "Shared input" else measure, group, sep = " \u00b7 ")
      tags$span(class = "mc-applied", paste(label, description, sep = " \u00b7 "))
    })
  }
  lapply(starting, bind_card)
  unbind_card <- function(card) {
    focus_handlers[[card$id]]$destroy()
    output[[paste0(card$id, "_unit")]] <- NULL
    output[[paste0(card$id, "_upper_unit")]] <- NULL
    base::remove(list = card$id, envir = focus_handlers)
    if (length(card_types[[card$type]]$outputs)) output[[paste0(card$id, "_badge")]] <- NULL
    if (dynamic_heading(card$type)) output[[paste0(card$id, "_title")]] <- NULL
    output[[paste0(card$id, "_summary")]] <- NULL
    presentation[[card$id]] <- NULL
  }
  shiny::observeEvent(input$use_preset, {
    shiny::req(input$preset %in% c("typical", "timing", "starter", "episodes", "response"))
    new <- starter_cards(input$preset, next_id())
    lapply(cards(), unbind_card)
    shiny::updateSelectInput(session, "shared_group", selected = "default")
    next_id(next_id() + length(new))
    shiny::removeUI(paste0("#", ns("card-list"), " > *"), multiple = TRUE, session = session)
    shiny::insertUI(paste0("#", ns("card-list")), where = "beforeEnd", session = session,
      ui = shiny::tagList(lapply(seq_along(new), function(i)
        card_controls(new[[i]], ns, choices(), max(basis()$intervals), paste0("M", i), dates())), card_slot(next_id(), ns)))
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
      new <- c(option, list(id = id, setting = def$setting, slot = paste0("#", ns(paste0("new-card-", number)))))
      label <- paste0("M", length(cards()) + 1L)
      shiny::insertUI(new$slot, where = "beforeEnd", ui = card_controls(new, ns, choices(), max(basis()$intervals), label, dates()),
        session = session, immediate = TRUE)
      next_id(number + 1L)
      shiny::insertUI(paste0("#", ns("card-list")), where = "beforeEnd", ui = card_slot(next_id(), ns),
        session = session, immediate = TRUE)
      bind_card(new)
      cards(c(cards(), list(new)))
      notice(paste("Added", label, "\u00b7", def$name))
    }, ignoreInit = TRUE)
  })
  shiny::observe({
    current <- cards()
    remove <- vapply(current, function(card) isTRUE(input[[paste0(card$id, "_remove")]] > 0), logical(1))
    if (!any(remove)) return()
    for (card in current[remove]) {
      shiny::removeUI(card$slot %||% paste0("#", ns(paste0("card_", card$id))), session = session)
      unbind_card(card)
      notice(paste("Removed", numbers()[[card$id]], "\u00b7", card_types[[card$type]]$name))
    }
    cards(current[!remove])
    # Update labels in place so edits and expanded settings survive a removal.
    remaining <- numbers()
    session$sendCustomMessage("llw-metric-numbers", lapply(names(remaining), function(id)
      list(target = ns(paste0("card_", id)), number = remaining[[id]])))
  })
  output$notice <- shiny::renderText(notice())
  output$count <- shiny::renderText(length(cards()))
  list(specs = specs, ids = ids, numbers = numbers)
}
