# Reuse is confined to the last accepted calculation in this session.
# The binding includes raw and prepared checksums and the applied recipe.
# A failed calculation can be retried. Eligibility decisions are reusable.
card_metadata <- c("label", "automatic", "source", "group_source")

cards_to_run <- function(basis, specs, previous) {
  ids <- specs$instance
  if (is.null(previous) || !identical(basis$source$binding, previous$binding) ||
      !identical(basis$revision, previous$revision) || !identical(basis$main, previous$main) ||
      !identical(basis$source$timezone, previous$zone) || !identical(basis$minimum, previous$minimum) ||
      !identical(basis$valid_lux, previous$valid_lux) || !identical(basis$cuts, previous$cuts) ||
      !identical(basis$six_days, previous$six_days) || !identical(card_registry_version, previous$registry) ||
      !identical(as.character(utils::packageVersion("LightLogR")), previous$version)) return(ids)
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
    inputs <- unique(specs$variable)
    coverage <- previous$coverage
    if (length(fresh$coverage)) coverage[names(fresh$coverage)] <- fresh$coverage
    run$coverage <- coverage[inputs]
    # Only a still-selected valid pair can retain the minute-level drill-down.
    keep_pairs <- any(specs$instance %in% reused & specs$metric == "mder" &
                        specs$numerator == "MEDI" & specs$denominator == "LIGHT")
    run["pairs"] <- list(if (!is.null(fresh$pairs)) fresh$pairs else if (keep_pairs) previous$pairs)
  }
  run$specs <- specs
  run$calculated <- calculated %||% character()
  run$reused <- reused
  run
}

calculation_status <- function(run, repeated = FALSE) {
  if (repeated) return(sprintf("Calculation %d · No changes · All %d reused", run$number, nrow(run$specs)))
  sprintf("Calculation %d · %.2f s · %d calculated · %d reused", run$number, run$elapsed,
          length(run$calculated), length(run$reused))
}

# Use the app's per-session runtime and task lifecycle. Only serializable
# request data go to the worker. The source root is set by the launcher.
scalar_worker <- function(payload, spec) {
  scope <- new.env(parent = asNamespace("LightLogWeb"))
  for (file in c("metrics-vision/fixture.R", "metrics-vision/calculation.R",
                 "metrics-cards/registry.R", "metrics-cards/events.R", "metrics-cards/calculation.R")) {
    sys.source(file.path(payload$root, "dev", file), envir = scope)
  }
  selected <- payload$cards
  result <- scope$calculate_cards(payload$basis, selected[selected$instance %in% payload$calculate, ])
  result$worker_pid <- Sys.getpid()
  result
}

card_task <- function(input, session, basis, record, draft, problem, last, error, workers) {
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = workers), session)
  cat("Metrics session", runtime$compute_profile, "workers", runtime$profile$workers, "\n")
  repeated <- shiny::reactiveVal(FALSE)
  accept <- function(cards, fresh, started) {
    value <- combine_cards(cards, last(), fresh)
    value$elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    value$number <- if (is.null(last())) 1L else last()$number + 1L
    if (!identical(value$ids, last()$ids)) {
      choices <- c("All participants" = "all", stats::setNames(value$ids, value$ids))
      chosen <- if (length(input$view) && input$view %in% choices) input$view else "all"
      shiny::updateSelectInput(session, "view", choices = choices, selected = chosen)
    }
    cat("Metrics calculation", value$number, "PID", fresh$worker_pid %||% "none", "seconds", value$elapsed,
        "calculated", length(value$calculated), "reused", length(value$reused), "\n")
    error(NULL)
    last(value)
  }
  task <- new_long_task(scalar_worker, "metrics", runtime,
    revision_lookup = function(id) record()$revision,
    on_result = function(value, spec) {
      # Preparation revisions are checked by the shared task manager.
      # A Dashboard coverage change also invalidates an outstanding request.
      if (!identical(value$minimum, basis()$minimum)) {
        error("Coverage changed during the calculation. Calculate again with the applied rule.")
        return(invisible(NULL))
      }
      accept(spec$payload$cards, value, spec$queued_at)
    })
  bslib::bind_task_button(task$extended_task, "calculate", session = session)
  busy <- shiny::reactive(task$state() %in% c("queued", "running", "finalizing"))
  shiny::observeEvent(input$calculate, {
    shiny::req(!busy(), is.null(problem()))
    started <- Sys.time()
    error(NULL)
    cards <- draft()
    changed <- cards_to_run(basis(), cards, last())
    repeated(!length(changed) && identical(cards, last()$specs))
    if (repeated()) return(invisible(NULL))
    if (!length(changed)) return(accept(cards, NULL, started))
    task$invoke(list(root = normalizePath("."), basis = basis(), cards = cards,
                     calculate = changed), record()$id)
  })
  shiny::observeEvent(task$state(), {
    if (task$state() == "stale") error("Preparation changed while calculating. Calculate again to use it.")
    if (task$state() == "error") error(paste("Calculation failed.", llw_public_message(task$error()), "Try Calculate again."))
  })
  list(busy = busy, state = task$state, repeated = repeated, background = !runtime$profile$synchronous,
       startup = runtime$startup_error)
}
