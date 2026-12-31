# Reuse is confined to the last accepted calculation in this session.
# The binding includes raw and prepared checksums and the applied recipe.
# A failed calculation can be retried. Eligibility decisions are reusable.
card_metadata <- c("label", "automatic", "source", "group_source")

metrics_current <- function(run, basis) {
  identical(run$revision, basis$revision) && identical(run$binding, basis$source$binding) &&
    identical(run$intervals, basis$intervals) && identical(run$excluded_files, basis$excluded_files) &&
    identical(run$main, basis$main) && identical(run$minimum, basis$minimum) &&
    identical(run$variables, basis$variables) && identical(run$zone, basis$zone) &&
    identical(run$response_channels, basis$response_channels)
}

metrics_reusable <- function(run, basis) {
  !is.null(run) && metrics_current(run, basis) &&
    identical(card_registry_version, run$registry) &&
    identical(as.character(utils::packageVersion("LightLogR")), run$version)
}

cards_to_run <- function(basis, specs, previous) {
  ids <- specs$instance
  if (!metrics_reusable(previous, basis)) return(ids)
  fields <- setdiff(names(specs), card_metadata)
  old <- previous$specs
  failed <- previous$results$instance[previous$results$status == "Failed"]
  index <- match(ids, old$instance)
  changed <- is.na(index) | ids %in% failed
  for (i in which(!changed)) {
    # Compare values without the row names, which change when a card is removed.
    changed[i] <- !identical(as.list(specs[i, fields]), as.list(old[index[i], fields]))
  }
  ids[changed]
}

# Reassemble in the requested order, even after removals and automatic
# renaming. Preserve the old labels until the new request is accepted.
combine_cards <- function(specs, previous, fresh = NULL) {
  ids <- specs$instance
  calculated <- fresh$specs$instance
  reused <- setdiff(ids, calculated)
  run <- if (is.null(fresh)) previous else fresh
  if (length(reused)) {
    retained <- previous$results[previous$results$instance %in% reused, ]
    rows <- dplyr::bind_rows(retained, fresh$results)
    index <- match(rows$instance, ids)
    rows[card_metadata] <- specs[index, card_metadata]
    run$results <- rows[order(index), ]
    rownames(run$results) <- NULL
    inputs <- unique(specs$variable[!specs$metric %in% c("mder", response_metrics)])
    coverage <- previous$coverage
    if (length(fresh$coverage)) coverage[names(fresh$coverage)] <- fresh$coverage
    run$coverage <- coverage[inputs]
    run$pairs <- c(previous$pairs[intersect(names(previous$pairs), reused)], fresh$pairs)
  }
  run$specs <- specs
  run$calculated <- calculated %||% character()
  run$reused <- reused
  run$outcomes <- metric_outcomes(run)
  run
}

# Execution and availability are separate. A missing ratio input can yield
# several explanatory rows without a single usable result. Count cards once,
# while retaining every cell and its original diagnostic for inspection.
metric_outcomes <- function(run) {
  specs <- run$specs
  cells <- split(seq_len(nrow(run$results)), run$results$instance)
  dplyr::bind_rows(lapply(seq_len(nrow(specs)), function(i) {
    card <- specs[i, , drop = FALSE]
    id <- card$instance
    j <- cells[[id]]
    statuses <- run$results$status[j]
    failed <- statuses == "Failed"
    usable <- !failed & (is.finite(run$results$value[j]) | statuses == "No match")
    missing <- input_problem(run, card)
    outcome <- if (!is.null(missing)) "incomplete" else if (any(failed)) "failed" else
      if (!any(usable)) "omitted" else if (id %in% run$reused) "reused" else "calculated"
    reasons <- run$results$reason[j[if (any(failed)) failed else !usable]]
    reason <- if (!is.null(missing)) missing else if (length(reasons)) {
      # Different dates can be unavailable for different reasons.
      notes <- table(reasons[nzchar(reasons)])
      paste(paste0(as.integer(notes), " \u00d7 ", names(notes)), collapse = " ")
    } else ""
    data.frame(instance = id, outcome = outcome, groups = length(j), available = sum(usable),
      failures = sum(failed), reason = reason)
  }))
}

calculation_status <- function(run) {
  counts <- table(factor(run$outcomes$outcome, levels = c("calculated","reused","failed","omitted","incomplete")))
  present <- counts > 0
  paste(c(sprintf("Calculation %d", run$number), sprintf("%.2f s", run$elapsed),
    paste(counts[present], names(counts)[present])), collapse = " \u00b7 ")
}

metric_outcomes_ui <- function(run) {
  items <- run$outcomes
  tags$details(class = "mc-outcomes",
    tags$summary(paste("Card outcomes", "\u00b7", nrow(items))),
    tags$ul(lapply(seq_len(nrow(items)), function(i) {
      s <- run$specs[i, ]
      row <- items[i, ]
      measurement <- if (s$metric %in% response_metrics) response_measurement(s) else if (s$metric == "mder")
        paste(if (nzchar(s$numerator)) s$numerator else "?", "/", if (nzchar(s$denominator)) s$denominator else "?") else
          paste(s$variable, s$input_unit)
      tags$li(tags$strong(paste(metric_number(s), s$label)), paste0(" (", measurement, ") "),
        tags$strong(row$outcome), paste0(" \u00b7 ", row$available, "/", row$groups, " groups with a result. "),
        row$reason, if (row$failures) " Calculate again to retry failed cards.")
    })))
}

# Use the app's per-session runtime and task lifecycle. Only serializable
# request data go to the worker.
metrics_worker <- function(payload, spec) {
  selected <- payload$cards
  result <- calculate_cards(payload$basis, selected[selected$instance %in% payload$calculate, ])
  result$worker_pid <- Sys.getpid()
  result
}

card_task <- function(input, session, basis, draft, problem, last, error, runtime, revision_lookup, active) {
  accept <- function(cards, fresh, started) {
    value <- combine_cards(cards, last(), fresh)
    value$elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    value$number <- if (is.null(last())) 1L else last()$number + 1L
    if (!identical(value$ids, last()$ids)) {
      choices <- c(if (isTRUE(value$environment_sample)) c("All recordings" = "all") else
        c("All participants" = "all"), stats::setNames(value$ids, value$ids))
      chosen <- if (length(input$view) && input$view %in% choices) input$view else "all"
      shiny::updateSelectInput(session, "view", choices = choices, selected = chosen)
    }
    error(NULL)
    last(value)
  }
  task <- new_long_task(metrics_worker, "metrics", runtime,
    revision_lookup = revision_lookup,
    on_result = function(value, spec) {
      # Preparation revisions are checked by the shared task manager.
      # A Dashboard coverage change also invalidates an outstanding request.
      if (!active(visible = FALSE) || !metrics_current(value, basis())) {
        error("The dataset or its settings changed during calculation. Calculate again.")
        return(invisible(NULL))
      }
      accept(spec$payload$cards, value, spec$queued_at)
    })
  busy <- shiny::reactive(task$state() %in% c("queued", "running", "finalizing"))
  reusable <- shiny::reactive(metrics_reusable(last(), basis()))
  settings_changed <- shiny::reactive({
    run <- last()
    !is.null(run) && (!reusable() || !identical(run$specs, draft()))
  })
  # A rename or removal still needs Calculate to commit the new card list.
  # Retries remain possible even when the submitted settings have not changed.
  button_state <- shiny::reactive({
    if (busy()) return("busy")
    if (!is.null(problem())) return("invalid")
    run <- last()
    if (is.null(run) || settings_changed() || !is.null(error()) ||
        any(run$results$status == "Failed")) return("ready")
    if (any(run$outcomes$outcome == "incomplete")) return("incomplete")
    "current"
  })
  # A bslib task button only disables its busy state. A native disabled
  # button also blocks pointer and keyboard activation of a current result.
  displayed <- "ready"
  shiny::observeEvent(button_state(), {
    state <- button_state()
    if (identical(state, displayed)) return()
    displayed <<- state
    shiny::updateActionButton(session, "calculate", disabled = state != "ready",
      label = switch(state, busy = "Calculating\u2026", current = "Up to date", incomplete = "Check inputs", "Calculate"),
      icon = switch(state,
        busy = tags$span(class = "spinner-border spinner-border-sm", `aria-hidden` = "true"),
        current = visualization_icon("check2"), visualization_icon("calculator")))
  }, priority = -1)
  shiny::observeEvent(input$calculate, {
    shiny::req(active(), button_state() == "ready")
    started <- Sys.time()
    error(NULL)
    cards <- draft()
    changed <- cards_to_run(basis(), cards, last())
    if (!length(changed) && identical(cards, last()$specs)) return(invisible(NULL))
    if (!length(changed)) return(accept(cards, NULL, started))
    task$invoke(metrics_payload(basis(), cards, changed), basis()$id)
  })
  shiny::observeEvent(task$state(), {
    if (task$state() == "stale") error("Preparation changed while calculating. Calculate again to use it.")
    if (task$state() == "error") error(paste("Calculation failed.", llw_public_message(task$error()), "Try Calculate again."))
  })
  list(busy = busy, state = task$state, button_state = button_state, settings_changed = settings_changed,
       background = !runtime$profile$synchronous, startup = runtime$startup_error)
}
