# Presentation only. The persistent inputs below keep Prepare's existing draft,
# acknowledgement, Save and Apply lifecycle; opening a dialog changes no state.
grouping_settings_key <- function(key) {
  if (key %in% c("photoperiod", "photoperiod_counter")) "solar" else key
}

grouping_settings_button <- function(ns, key, label, icon_only = TRUE) {
  shiny::tags$button(type = "button", id = ns(paste0("grouping_open_", key)),
    class = if (icon_only) "btn btn-sm llw-group-icon llw-group-settings" else "btn btn-sm llw-group-shared-button",
    `data-bs-toggle` = "modal", `data-bs-target` = paste0("#", ns(paste0("grouping_settings_", grouping_settings_key(key)))),
    `aria-label` = paste(label, "settings"), title = paste(label, "settings"),
    shiny::icon("gear"), if (!icon_only) label)
}

grouping_settings_dialog <- function(ns, key, title, ..., note = NULL) {
  id <- ns(paste0("grouping_settings_", key))
  # Bootstrap's installed data API supplies focus trapping, Escape and return
  # to the invoking gear. Inputs remain bound while this dialog is closed.
  shiny::div(id = id, class = "modal llw-group-dialog", tabindex = "-1",
    `aria-labelledby` = paste0(id, "_title"), `aria-describedby` = paste0(id, "_note"),
    `aria-hidden` = "true",
    shiny::div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      shiny::div(class = "modal-content",
        shiny::div(class = "modal-header",
          shiny::tags$h3(class = "modal-title", id = paste0(id, "_title"), title),
          shiny::tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal",
            `aria-label` = paste("Close", title))),
        shiny::div(class = "modal-body", if (!is.null(note)) shiny::tags$p(class = "llw-group-scope", note), ...),
        shiny::div(class = "modal-footer",
          shiny::tags$p(id = paste0(id, "_note"), "Changes stay in this step. Save the step to update its preview."),
          shiny::tags$button(type = "button", class = "btn btn-primary", `data-bs-dismiss` = "modal", "Back to step")))))
}

grouping_key_help <- function(key) {
  switch(key,
    participant = "Keeps each participant separate. Remove this key to combine people within the other selected keys. Missing identities remain an explicit group.",
    local_date = "Keeps each calendar date separate in the shared calendar timezone. Add Participant to keep each person's days separate.",
    day_type = "Combines Monday to Friday as Weekday and Saturday/Sunday as Weekend. Add Local date when each day should remain separate before calculating daily averages later.",
    weekday = "Combines matching days of the week, such as all Mondays. Add Local date to keep individual dates separate.",
    iso_week = "Keeps each ISO calendar week separate, including its week-year. Weeks begin on Monday; the week-year can differ near New Year.",
    local_hour = "Keeps dated clock hours separate. Repeated hours at a clock change have different UTC offsets and remain distinct. Uses the shared calendar timezone.",
    interval = "Splits each local date into elapsed intervals beginning at midnight. Start is included; end is excluded. The final interval can be shorter on a clock-change day.",
    recording_day = "Moves the daily boundary to your chosen clock time. The group is labelled by its start date. With a 06:00 start, 02:00 belongs to the previous recording day. Start is included; the next start is excluded.",
    clock_window = "Separates Inside and Outside for each dated window. A window can cross midnight. Start is included; end is excluded. Outside belongs to the preceding window-start date. Both groups retain their observations.",
    photoperiod = "Combines solar Day observations and solar Night observations within the other keys. Day includes dawn and excludes dusk. Unavailable boundaries remain Unknown solar period; missing timestamps remain missing. Uses the shared solar location.",
    photoperiod_counter = "Keeps each consecutive physical day or night separate within each participant, even without a Participant key. Add a file identifier under Categories to keep files separate. Nights stay together across midnight. Day includes dawn and excludes dusk. Unknown solar periods remain explicit and split the sequence; missing identities must be resolved. Uses the shared solar location.",
    grouping_key_descriptor(key)$help)
}

grouping_key_pictogram <- function(key) {
  values <- switch(key,
    participant = c("Person A", "Person B", "Person A"),
    local_date = c("Mon 5", "Tue 6", "Wed 7"),
    day_type = c("Weekday", "Weekend", "Weekday"),
    weekday = c("Monday", "Tuesday", "Monday"),
    iso_week = c("2026 W01", "2026 W02", "2026 W03"),
    local_hour = c("01:00", "02:00 +02", "02:00 +01"),
    interval = c("00\u201301", "01\u201302", "02\u201303"),
    recording_day = c("Before 06", "06:00", "Next 06"),
    clock_window = c("22:00", "06:00", "22:00"),
    photoperiod = c("Night", "Day", "Night"),
    photoperiod_counter = c("Night 1", "Day 2", "Night 3"),
    numeric_bin = c("< 10", "10 to < 100", "\u2265 100"),
    category = c("awake \u00b7 in", "awake \u00b7 out", "asleep \u00b7 in"),
    source = c("Source A", "Source B", "Source A"),
    c("Group A", "Group B", "Group A"))
  caption <- switch(key,
    recording_day = "Example: 02:00 \u2192 previous day; 06:00 \u2192 new day",
    clock_window = "Example: 22:00\u201306:00 Inside; 06:00\u201322:00 Outside",
    local_hour = "Example: the repeated 02:00 hours stay separate",
    interval = "Example: three separate 60-minute intervals",
    photoperiod = "Same label, same group within the other keys",
    numeric_bin = "Example cuts: 10, 100. Exact cuts enter the bin on the right",
    category = "Example: each activity \u00d7 location combination is a group",
    "Example grouping labels; all observations are retained")
  fills <- c("var(--bs-tertiary-bg)", "var(--bs-secondary-bg)", "var(--bs-tertiary-bg)")
  svg <- shiny::tags$svg(viewBox = "0 0 330 68", role = "img", `aria-label` = caption,
    class = "llw-group-pictogram",
    shiny::tags$title(caption), lapply(seq_along(values), function(i) shiny::tagList(
      shiny::tags$rect(x = (i - 1) * 110 + 3, y = 8, width = 104, height = 42, rx = 7,
        fill = fills[[i]], stroke = "currentColor", `stroke-width` = 1),
      shiny::tags$text(x = (i - 1) * 110 + 55, y = 34, `text-anchor` = "middle", fill = "currentColor", values[[i]]))))
  shiny::tags$figure(class = "llw-group-figure", svg, shiny::tags$figcaption(caption))
}

grouping_info_button <- function(key) {
  label <- unname(grouping_keys()[key])
  bslib::popover(
    shiny::tags$button(type = "button", class = "btn btn-sm llw-group-icon",
      `aria-label` = paste("About", label, "grouping"), title = paste("About", label), shiny::icon("circle-info")),
    grouping_key_pictogram(key), shiny::tags$p(grouping_key_help(key)),
    title = label, placement = "auto", options = list(customClass = "llw-group-help"))
}

# These summaries validate one key at a time. An invalid sibling never hides
# another key's settings, and validation remains visible when dialogs are shut.
grouping_editor_summary <- function(key, form, context = list()) {
  if (identical(form$grouping_action, "remove")) return(list(text = "Remove this key from the entering grouping", invalid = FALSE))
  tryCatch({
    form$grouping_keys <- key
    args <- preparation_grouping_form_arguments(form)
    x <- args$temporal
    cols <- args$other$category$columns
    variable <- args$other$numeric_bin$variable
    if (key == "category" && any(!cols %in% names(context$variables)))
      abort_llw("Categories: a selected column is unavailable at this step.", "grouping")
    if (key == "numeric_bin") {
      if (!variable %in% names(context$variables)) abort_llw("Numeric bins: choose an available measurement.", "grouping")
      unit <- context$variables[[variable]]$grouping_unit %||% context$grouping_units[[variable]]
      if (isTRUE(unit$conflict)) abort_llw("Numeric bins: resolve conflicting units before saving.", "grouping")
    }
    text <- switch(key,
      participant = "One group per participant",
      local_date = "One group per calendar date",
      day_type = "Weekday / Weekend",
      weekday = "Monday through Sunday",
      iso_week = "ISO week and week-year",
      local_hour = "Dated hours; repeated hours stay separate",
      interval = paste(x$interval$minutes, "minutes \u00b7 from local midnight"),
      recording_day = paste("Day starts at", sub(":00$", "", x$recording_day$start)),
      clock_window = paste0(sub(":00$", "", x$clock_window$start), "\u2013", sub(":00$", "", x$clock_window$end), " \u00b7 Inside + Outside"),
      photoperiod =, photoperiod_counter = paste0("Shared solar \u00b7 ", x$solar$latitude, ", ", x$solar$longitude, " \u00b7 ", x$solar$depression, "\u00b0"),
      numeric_bin = paste0(variable, " \u00b7 ", unit$unit %||% "unit not specified", " \u00b7 cuts ", paste(grouping_numeric_text(utils::head(args$other$numeric_bin$cuts, 4L)), collapse = ", "),
        if (length(args$other$numeric_bin$cuts) > 4L) paste0(" (+", length(args$other$numeric_bin$cuts) - 4L, " more)") else ""),
      category = paste0(paste(cols, collapse = " + "), if (isTRUE(args$other$category$include_unused)) " \u00b7 keep unused levels" else " \u00b7 observed combinations"),
      source = "One group per source dataset",
      recording = "Saved source / participant / file identity",
      "Same values stay together")
    list(text = text, invalid = FALSE)
  }, error = function(e) list(text = conditionMessage(e), invalid = TRUE))
}

grouping_editor_summary_ui <- function(value) shiny::div(
  class = paste("llw-group-row-summary", if (value$invalid) "llw-group-needs-settings"),
  if (value$invalid) shiny::span(shiny::icon("circle-exclamation"), "Needs settings \u00b7 "), value$text)
