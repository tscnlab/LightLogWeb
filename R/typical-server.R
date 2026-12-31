# Use the Visualize module's existing selection and session. The expensive
# per-date aggregation never depends on display style or the inspected clock.
typical_server <- function(input, output, session, mode, basis, obs, cells, groups,
                           width, start, set_clock, focus, set_day, go, measure,
                           aligned, scale, dark, plot_width, full_extent, reading_limits) {
  t <- shiny::tags
  state <- shiny::reactiveValues(group = NULL, person = NULL)
  current <- shiny::reactive({ shiny::req(mode() == "typical"); basis() })
  by <- shiny::reactive(input$typical_by %||% "participant")
  rows <- shiny::reactive(typical_window(obs(), cells()))
  levels <- shiny::reactive(typical_levels(current()))
  level <- shiny::reactive({
    if (by() == "group" && length(state$level) && state$level %in% levels()) state$level else ""
  })
  members <- shiny::reactive(typical_members(current(), rows(), level()))
  group <- shiny::reactive({
    if (length(state$group) && state$group %in% members()) state$group else ""
  })
  shiny::observeEvent(levels(), {
    opts <- levels()
    selected <- if (length(state$level) && state$level %in% opts) state$level else ""
    shiny::updateSelectInput(session, "typical_level", choices = c("Choose a level" = "", opts), selected = selected)
  })
  shiny::observeEvent(input$typical_level, {
    key <- input$typical_level
    if (key %in% c("", levels()) && !identical(key, state$level)) {
      state$group <- NULL
      state$level <- key
    }
  })
  shiny::observeEvent(members(), {
    shiny::updateSelectInput(session, "typical_group",
      choices = c("Choose a member" = "", members()), selected = group())
  })
  shiny::observeEvent(input$typical_group, {
    if (by() == "group" && input$typical_group %in% c("", members()))
      state$group <- input$typical_group
  })
  prompt <- shiny::reactive({
    if (by() != "group") return(NULL)
    if (!nzchar(level())) return("Choose a grouping level, then a group member to see their typical day.")
    if (!length(members())) return("No members have a value here. Choose another level or expand the dates or display groups.")
    if (!nzchar(group())) return(paste("Choose a member of", typical_level_name(level()), "to see the group\u2019s typical day."))
    NULL
  })
  output$typical_prompt <- shiny::renderUI({
    if (length(prompt())) t$p(class = "vis-empty td-prompt", role = "status", prompt())
  })
  dates <- shiny::reactive(typical_dates(obs(), current()$zone))
  intervals <- shiny::reactive({
    shiny::req(is.null(prompt()))
    typical_intervals(obs(), dates(), current(), cells(), width(), group(), level(), rows())
  })
  people <- shiny::reactive(sort(unique(intervals()$dates$person)))
  person <- shiny::reactive({
    options <- shiny::req(people())
    if (length(state$person) && state$person %in% options) return(state$person)
    preferred <- current()$people[focus()$file]
    if (preferred %in% options) preferred else options[1]
  })
  shiny::observeEvent(people(), {
    if (by() == "participant")
      shiny::updateSelectInput(session, "typical_person", choices = people(), selected = person())
  })
  shiny::observeEvent(input$typical_person, {
    if (by() == "participant" && input$typical_person %in% people()) state$person <- input$typical_person
  })
  coverage <- shiny::reactive(input$typical_coverage %||% "full")
  band <- shiny::reactive({
    style <- input$typical_bands %||% "percent"
    if (is.null(input$typical_bands)) return(list(bands = style, inner = 50, outer = 95))
    if (style == "sd") list(bands = style, inner = input$typical_inner_SD %||% NA_real_,
      outer = input$typical_outer_SD %||% NA_real_)
    else list(bands = style, inner = input$typical_inner_percent %||% NA_real_,
      outer = input$typical_outer_percent %||% NA_real_)
  })
  issue <- shiny::reactive(prompt() %||% typical_band_issue(band()))
  output$typical_band_warning <- shiny::renderUI({
    msg <- typical_band_issue(band())
    if (length(msg)) t$p(class = "td-warning", role = "alert", "Adjust bands.", msg)
  })
  shiny::observeEvent(band(), {
    valid <- is.null(typical_band_issue(band()))
    labels <- if (valid) typical_band_labels(band()) else c("Band 1", "Band 2")
    inks <- if (valid) typical_inks(band()) else c("inner","outer")
    for (i in 1:2) {
      key <- c("typical_half", "typical_wide")[i]
      label <- t$span(class = paste0("td-", inks[i]), labels[i])
      shiny::updateCheckboxInput(session, key, label = label)
    }
  })
  daily <- shiny::reactive(typical_daily(intervals(), coverage()))
  selection <- shiny::reactive({
    shiny::req(is.null(issue()))
    c(list(by = by(), level = level(), group = group(), person = person(),
      weight = input$typical_weight %||% "days", coverage = coverage(),
      line = input$typical_line %||% "median"), band())
  })
  choice <- shiny::reactive(c(selection(), list(
    half = isTRUE(input$typical_half %||% TRUE), wide = isTRUE(input$typical_wide %||% TRUE)
  )))
  # Reuse the date window and eligibility rules for one local-day bin.
  # Cache this separately so that changing the chart width or a line style
  # never replaces a daily median with a median of clock-bin medians.
  whole_intervals <- shiny::reactive({
    shiny::req(is.null(prompt()))
    typical_intervals(obs(), dates(), current(), cells(), 86400, group(), level(), rows())
  })
  whole_daily <- shiny::reactive(typical_daily(whole_intervals(), coverage()))
  curve <- shiny::reactive(typical_profile(daily(), selection(), width()))
  profile <- shiny::reactive({
    x <- curve()
    if (is.null(start())) x$whole <- typical_profile(whole_daily(), selection(), 86400)
    x
  })
  totals <- shiny::reactive(typical_date_totals(curve()$days))
  output$typical_title <- shiny::renderUI({
    s <- choice()
    n <- totals()
    who <- if (s$by != "participant") paste(n["people"], ngettext(n["people"], "person", "people"), "\u00b7")
    count <- paste(n["days"], "of", n["total"],
      if (s$by != "participant") ngettext(n["total"], "participant-day", "participant-days") else
        ngettext(n["total"], "date", "dates"), "included")
    shiny::tagList(t$h2(typical_label(s)),
      t$p(class = "vis-intro", who, count, "\u00b7", typical_weight(s)))
  })
  output$typical_note <- shiny::renderUI({
    s <- choice()
    d <- curve()$days
    t$div(class = "td-note",
      t$p(typical_description(s)),
      if (s$half || s$wide)
        t$p(class = "vis-detail", paste("Bands show variation where at least 3", typical_unit(s), "contribute at the same time.")),
      if (s$by == "everyone" && length(groups()) < length(current()$group_names))
        t$p(class = "vis-detail", "Everyone includes participants in the selected display groups and dates."),
      if (s$by == "group" && length(people()) == 1)
        t$p(class = "vis-detail", "One participant belongs to this group. Choose Everyone for the whole selection."),
      if ((s$half || s$wide) && s$bands == "sd") t$p(class = "vis-detail",
        "Bands use sample standard deviations around the mean. Their lower bounds can extend below zero."),
      if (aligned()) t$p(class = "vis-detail",
        "Coverage counts filled recording slots. Repeated matches count each time. A slower source can leave many empty slots."),
      if (any(is.na(d$expected)))
        t$p(class = "vis-detail", "Some recording dates have unknown timing. Include partial days to use their available values."))
  })
  output$typical_dates <- shiny::renderUI(typical_account(curve()$days, choice(), aligned()))
  output$typical_gap <- shiny::renderUI({
    if (any(!curve()$curve$n)) t$span(class = "td-gap", "No contributions")
  })
  output$typical_plot <- shiny::renderPlot({
    label <- paste0(measure()$label, " (", measure()$unit, ")")
    typical_plot(curve(), choice(), width(), start(), label, scale(), dark(),
      plot_width("typical_plot"), if (full_extent()) reading_limits())
  }, res = 96, alt = shiny::reactive(paste(typical_label(choice()), measure()$label,
    measure()$unit, typical_text(choice()), width()/60, "minute intervals.",
    if (is.null(start())) "Whole day." else paste("Contributions at", visualization_clock(start())),
    typical_counts(typical_row(profile(), start()), choice()$by),
    "Use Inspect interval to select a time or the whole day.")))
  shiny::observeEvent(input$typical_hit, {
    x <- input$typical_hit$x
    if (mode() == "typical" && length(x) == 1 && is.finite(x)) set_clock(x)
  })
  output$typical_readout <- shiny::renderUI(typical_card(profile(), choice(), start(),
    width(), measure()$unit, current()$zone))
  options_at <- shiny::reactive({
    dates <- curve()$days
    if (is.null(start())) {
      z <- dates[dates$used, c("file", "date")]
    } else {
      z <- daily()$files
      z <- z[z$bin == start() & z$file %in% dates$file, ]
    }
    z <- z[order(z$file, z$date), ]
    keys <- visualization_day_key(z$file, z$date)
    if (!length(keys)) return(character())
    stats::setNames(keys, paste(current()$files[z$file], format(z$date, "%d %b %Y"), sep = " \u00b7 "))
  })
  # A chosen date can temporarily drop out of the selected clock interval.
  # Keep the preference so that it returns when the interval has data again.
  selected_date <- shiny::reactive({
    keys <- options_at()
    if (!length(keys)) return("")
    for (key in list(state$target, focus()$key))
      if (length(key) && key %in% keys) return(unname(key))
    unname(keys[1])
  })
  shiny::observeEvent(options_at(), {
    shiny::updateSelectInput(session, "typical_date", choices = options_at(), selected = selected_date())
  })
  shiny::observeEvent(input$typical_date, {
    key <- input$typical_date
    if (length(key) && key %in% options_at() && key != selected_date()) state$target <- key
  })
  flag <- function(x) if (x) "yes" else "no"
  output$typical_level_set <- shiny::renderText(flag(nzchar(level())))
  output$typical_ready <- shiny::renderText(flag(is.null(prompt())))
  output$typical_has_dates <- shiny::renderText(flag(length(options_at()) > 0))
  output$typical_offer <- shiny::renderText(flag(!nrow(curve()$daily) && coverage() == "full"))
  for (key in c("typical_level_set", "typical_ready", "typical_has_dates", "typical_offer"))
    shiny::outputOptions(output, key, suspendWhenHidden = FALSE)
  shiny::observeEvent(input$typical_open, {
    key <- shiny::req(input$typical_date)
    if (key %in% options_at() && set_day(key)) {
      if (!is.null(start())) set_clock(start())
      go("day")
    }
  })
  shiny::observeEvent(input$typical_timeline, {
    key <- selected_date()
    if (length(key) && key %in% options_at()) {
      set_day(key)
    } else if (!focus()$file %in% profile()$days$file) {
      days <- profile()$days
      set_day(visualization_day_key(days$file[1], days$date[1]))
    }
    shiny::updateRadioButtons(session, "family", selected = "timeline")
    go("patterns")
  })
  shiny::observeEvent(input$typical_partial, {
    shiny::updateSelectInput(session, "typical_coverage", selected = "available")
  })
  # Carry an explicit change of recording into Typical day. Replay restores
  # its own group and participant independently of the timeline's anchor.
  follow <- function(file, key) {
    state$target <- key
    b <- basis()
    state$person <- b$people[file]
  }
  restore <- function(s = NULL) {
    # Early Slice 6 views saved a single applied display group.
    old <- is.null(s$level) && length(s$group)
    pooled <- old && identical(s$group, "All observations")
    target <- if (pooled && s$by == "group") "everyone" else s$by %||% "participant"
    state$level <- if (old && !pooled) "display" else s$level %||% ""
    state$group <- if (nzchar(state$level)) s$group else ""
    state$person <- s$person
    state$target <- s$inspect
    if (isTRUE(nzchar(s$inspect))) shiny::updateSelectInput(session, "typical_date", selected = s$inspect)
    shiny::updateRadioButtons(session, "typical_by", selected = target)
    shiny::updateSelectInput(session, "typical_level", selected = state$level)
    shiny::updateSelectInput(session, "typical_line", selected = s$line %||% "median")
    shiny::updateSelectInput(session, "typical_bands", selected = s$bands %||% "percent")
    sizes <- typical_widths(s)
    for (unit in c("SD", "percent")) {
      n <- if ((unit == "SD") == identical(s$bands, "sd")) sizes else
        if (unit == "SD") c(1, 2) else c(50, 95)
      shiny::updateNumericInput(session, paste0("typical_inner_", unit), value = n[1])
      shiny::updateNumericInput(session, paste0("typical_outer_", unit), value = n[2])
    }
    shiny::updateSelectInput(session, "typical_weight", selected = s$weight %||% "days")
    shiny::updateSelectInput(session, "typical_coverage", selected = s$coverage %||% "full")
    shiny::updateCheckboxInput(session, "typical_half", value = s$half %||% TRUE)
    shiny::updateCheckboxInput(session, "typical_wide", value = s$wide %||% TRUE)
    if (length(s$group)) shiny::updateSelectInput(session, "typical_group", selected = s$group)
    if (length(s$person)) shiny::updateSelectInput(session, "typical_person", selected = s$person)
  }
  settings <- shiny::reactive(c(choice(), list(inspect = selected_date())))
  list(choice = choice, settings = settings, profile = profile, issue = issue,
    restore = restore, follow = follow, options = options_at)
}
