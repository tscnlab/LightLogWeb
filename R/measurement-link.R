# Session preferences are scoped to a library dataset. No choice or result is
# copied into a recipe, a duplicate, or another user's session.
measurement_session <- function(ids) {
  hub <- list(dashboard = shiny::reactiveValues(), pins = shiny::reactiveValues())
  shiny::observeEvent(ids(), {
    for (id in setdiff(names(hub$dashboard), ids())) hub$dashboard[[id]] <- NULL
    for (id in setdiff(names(hub$pins), ids())) hub$pins[[id]] <- NULL
  })
  hub
}

measurement_units <- function(units) {
  units <- trimws(units)
  units[tolower(units) %in% c("lx", "lux")] <- "lx"
  units
}

# The key is always the exact prepared column. A label match, an equivalent
# unit or a different dataset's primary measurement cannot establish identity.
measurement_resolve <- function(view, units, primary, dashboard, old = NULL) {
  units <- measurement_units(units)
  choices <- names(units)
  # Undo can bring back the exact removed column. Keep this recovery
  # available until a replacement is explicitly chosen.
  if (!is.null(old$lost) && old$lost$key %in% choices &&
      identical(old$lost$unit, units[[old$lost$key]])) old <- old$lost
  previous <- old$key %||% primary
  removed <- !previous %in% choices
  key <- if (removed) primary else previous
  pinned <- isTRUE(old$pinned)
  shared <- isTRUE(dashboard$share)
  target <- dashboard$key
  note <- NULL
  confirm <- FALSE
  if (removed) {
    note <- paste(previous, "is unavailable. Confirm", key, "or choose another measurement.")
    confirm <- TRUE
    pinned <- TRUE
  } else if (isTRUE(old$confirm) || (!is.null(old$unit) && !identical(units[[key]], old$unit))) {
    note <- if (isTRUE(old$confirm)) old$note else
      paste("The unit for", key, "changed to", paste0(units[[key]], "."), "Check the measurement and thresholds.")
    confirm <- TRUE
    pinned <- TRUE
  } else if (shared && !pinned) {
    if (!target %in% choices) {
      note <- if (view == "Summary") paste(target, "cannot be used here. Summary requires a confirmed lux measurement.") else
        paste(target, "is unavailable in this view.")
    } else if (units[[target]] %in% c("", "unit not specified") || isTRUE(dashboard$conflict)) {
      note <- paste("Check the recorded unit of", target, "before sharing.")
    } else if (view == "Metrics" && !identical(units[[target]], units[[key]])) {
      note <- paste("Dashboard uses", target, paste0("(", units[[target]], ")."),
        "Choose it here to switch units. Threshold numbers stay unchanged.")
    } else {
      key <- target
    }
  }
  list(key = key, unit = units[[key]], pinned = pinned, shared = shared,
    lost = if (removed) old else if (confirm) old$lost,
    note = note, confirm = confirm)
}

measurement_field <- function(ns, control) {
  tags$div(class = "llw-measure-field", control,
    shiny::uiOutput(ns("measurement_mode"), inline = TRUE, class = "llw-measure-mode"))
}

# Synchronize a single measurement selector. The resolved key supplies the
# plot or draft immediately. The later browser echo cannot turn it into a pin.
measurement_link <- function(input, output, session, hub, view, scope, active,
                             field = function() "variable", temporary = function() NULL) {
  state <- shiny::reactiveVal(NULL)
  read <- function(id) hub$pins[[id]][[view]]
  publish <- function(s, choice, save = TRUE) {
    if (save && !is.null(hub)) {
      prefs <- hub$pins[[s$id]] %||% list()
      prefs[[view]] <- choice
      hub$pins[[s$id]] <- prefs
    }
    choice$id <- s$id
    choice$visit <- !is.null(temporary())
    state(choice)
  }
  resolve <- function(s) {
    prior <- if (!is.null(hub)) read(s$id)
    board <- if (!is.null(hub)) hub$dashboard[[s$id]]
    value <- measurement_resolve(view, s$units, s$primary, board, prior)
    visit <- temporary()
    if (!is.null(visit) && visit$variable %in% names(s$units)) value$key <- visit$variable
    publish(s, value, is.null(visit))
    shiny::updateSelectInput(session, field(), selected = value$key)
  }
  shiny::observeEvent({
    shiny::req(active())
    s <- scope()
    list(s, temporary(), if (!is.null(hub)) hub$dashboard[[s$id]])
  }, resolve(scope()), priority = 150)
  select <- function(key) {
    s <- scope()
    if (!isTRUE(key %in% names(s$units))) return()
    next_choice <- measurement_resolve(view, s$units, s$primary,
      if (!is.null(hub)) hub$dashboard[[s$id]], list(key = key, pinned = TRUE))
    publish(s, next_choice, is.null(temporary()))
  }
  shiny::observeEvent(input[[field()]], {
    shiny::req(active())
    key <- input[[field()]]
    if (!identical(key, state()$key)) select(key)
  }, priority = 85)
  shiny::observeEvent(input$pin_here, {
    shiny::req(active(), is.null(temporary()))
    select(state()$key)
    # Resolve reactive inputs here. The focus callback runs after the flush.
    target <- if (state()$shared) "follow_dashboard" else field()
    coverage_focus(session, session$ns(target))
  })
  shiny::observeEvent(input$follow_dashboard, {
    shiny::req(active(), is.null(temporary()))
    s <- scope()
    old <- read(s$id)
    old$pinned <- FALSE
    old$confirm <- FALSE
    value <- measurement_resolve(view, s$units, s$primary, hub$dashboard[[s$id]], old)
    publish(s, value)
    shiny::updateSelectInput(session, field(), selected = value$key)
    coverage_focus(session, session$ns("pin_here"))
  })
  output$measurement_mode <- shiny::renderUI({
    x <- shiny::req(state())
    if (is.null(hub) || !x$shared || x$visit || x$confirm) return(NULL)
    mode <- if (x$pinned) "Pinned" else if (!is.null(x$note)) "Paused" else "Linked"
    hint <- paste0(mode, if (mode == "Linked") " to Dashboard" else " here",
      " \u00b7 ", x$key, " (", x$unit, "). ", if (x$pinned) "Follow Dashboard" else "Pin here")
    shiny::actionButton(session$ns(if (x$pinned) "follow_dashboard" else "pin_here"),
      shiny::tagList(visualization_icon(switch(mode,
        Pinned = "pin-angle-fill", Paused = "pause-circle", Linked = "link-45deg")),
        tags$span(class = "llw-mode-name", mode)),
      class = "llw-link-choice", title = hint, `aria-label` = hint)
  })
  # Reserve a separate line only for a temporary visit or a decision.
  output$measurement_notice <- shiny::renderUI({
    x <- shiny::req(state())
    if (is.null(hub) || (!x$visit && is.null(x$note))) return(NULL)
    tags$div(class = "llw-measure-note", role = "status",
      if (x$visit) "Inspecting a linked day. Your usual measurement is preserved." else
        shiny::tagList(tags$strong(if (x$confirm) "Check measurement" else "Sharing paused"),
          tags$span(x$note),
          if (x$confirm) shiny::actionButton(session$ns("pin_here"), paste("Use", x$key),
            class = "btn btn-sm btn-outline-secondary")))
  })
  list(key = shiny::reactive({
    x <- shiny::req(state())
    shiny::req(identical(x$id, scope()$id))
    x$key
  }), confirm = shiny::reactive(isTRUE(state()$confirm)), select = select, state = state)
}
