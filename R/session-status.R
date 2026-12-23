# Session-wide activity retains only descriptive fields. Never hold a second copy
# of a task payload, measurement table or result in the status row.
new_session_activity <- function(records) {
  log <- shiny::reactiveVal(list())
  report <- function(operation, status, spec) {
    id <- status$task_id
    if (is.null(id)) return(invisible(NULL))
    entries <- shiny::isolate(log())
    old <- entries[[id]]
    target <- if (!is.null(spec$dataset_id)) shiny::isolate(records())[[spec$dataset_id]]
    source <- old$source %||% if (!is.null(target))
      paste0(target$display_name, " \u00b7 r", spec$dataset_revision) else ""
    if (identical(operation, "Prepare") && is.list(spec$payload))
      operation <- paste("Prepare", spec$payload$action %||% "recording")
    entries[[id]] <- NULL
    item <- list(operation = operation, state = status$state, source = source,
      active = status$state %in% c("queued", "running", "finalizing"),
      started = if (length(status$queued_at)) format(status$queued_at, "%H:%M:%S") else "",
      note = if (status$state %in% c("error", "cancelled", "stale")) status$message else NULL)
    entries <- c(stats::setNames(list(item), id), entries)
    live <- vapply(entries, function(x) x$active, logical(1))
    running <- vapply(entries, function(x) x$state %in% c("running", "finalizing"), logical(1))
    log(c(entries[running], entries[live & !running], utils::head(entries[!live], 4L)))
    invisible(NULL)
  }
  list(report = report, entries = shiny::reactive(unname(log())))
}

session_number <- function(n) format(n, big.mark = ",", trim = TRUE, scientific = FALSE)

# Uses the already-built Dashboard table. Readiness is descriptive, never an
# admission test for another measurement, another revision, or a particular card.
session_coverage <- function(record, focus, coverage) {
  fallback <- list(label = paste(focus, "\u00b7 Not checked"), review = TRUE,
    detail = "Open Dashboard to check the selected measurement.")
  if (!NROW(coverage) || !identical(unique(as.character(coverage[["Focus variable"]])), focus))
    return(fallback)
  rule <- summary_coverage_minimum(record)
  counts <- attr(coverage, "gap_counts")
  scope <- NULL
  if (length(record$provenance$append_merge$source_records) && !"Status" %in% names(coverage))
    return(list(label = paste(focus, "\u00b7 Check sources"), review = TRUE,
      detail = "Open Dashboard to check the source mappings for this measurement."))
  if (length(record$provenance$append_merge$source_records) && "Status" %in% names(coverage)) {
    scope <- dashboard_channel_text(coverage, rule)
    coverage <- coverage[coverage$Status != channel_absence, , drop = FALSE]
    if (!nrow(coverage)) return(list(label = paste(focus, "\u00b7 No source"),
      review = TRUE, detail = scope))
  }
  percent <- coverage[["Focus coverage (%)"]]
  known <- is.finite(percent)
  pass <- sum(coverage_day_status(coverage, rule) == "Meets")
  total <- length(percent)
  meta <- dashboard_variable_metadata(record, focus)
  unit <- metadata_display_unit(meta$unit)
  count <- function(field) {
    x <- coverage[[field]]
    if (!length(x) || anyNA(x)) return(NA_real_)
    sum(x)
  }
  gaps <- count("Implicit gap epochs")
  missing <- count("Explicit missing focus epochs")
  jitter <- count("Irregular timestamps")
  # The session icon represents the daily rule in its label. Missing
  # readings, timing and metadata warnings stay in the detail panel.
  review <- !total || pass != total
  text <- function(n) if (is.na(n)) "unknown" else session_number(n)
  info <- measurement_labels(record, focus, list(meta))[[1L]]
  if (!identical(info, focus) && !startsWith(info, paste0(focus, " ")))
    info <- paste(focus, "\u00b7", info)
  list(label = if (!any(known)) paste(focus, "\u00b7 Not checked") else
      paste0(focus, " \u00b7 ", pass, "/", total, " days \u2265", rule, "%"),
    review = review,
    detail = paste0("Dashboard focus \u00b7 ", info, " (", unit, ")\n",
      scope %||% paste0(pass, " of ", total, " participant-days meet the applied ", rule, "% rule. "),
      if (any(!known)) paste(sum(!known), "could not be assessed. "),
      "\nMissing values \u00b7 ", text(missing),
      if (is.null(counts)) paste0("\nUnrecorded slots including day edges \u00b7 ", text(gaps)) else
        paste0("\nUnrecorded slots within participant spans \u00b7 ", text(counts[["internal"]]),
          "\nOutside participant spans on edge days \u00b7 ", text(counts[["edges"]])),
      "\nIrregular intervals \u00b7 ", text(jitter), "\n",
      if (isTRUE(meta$conflict)) "Measurement metadata conflict. ",
      "A qualifying day can still have gaps. Summary and Metrics check their own inputs."))
}

session_record_info <- function(snapshot, focus, coverage, budget) {
  record <- snapshot$record
  rows <- nrow(snapshot$prepared_data)
  people <- length(snapshot$participants)
  limit <- visualization_row_limit()
  estimate <- preparation_memory_estimate(length(record$raw_payload))
  list(id = record$id, name = record$display_name, revision = record$revision,
    people = people, zone = snapshot$display_timezone,
    rows = paste(session_number(rows), "rows"), over = rows > limit,
    limit = if (limit == 1e6) "1M" else paste0(session_number(limit/1000), "k"),
    size = paste0(session_number(rows), " prepared rows \u00b7 ", session_number(limit),
      " full-plot limit\n", if (rows > limit)
        "For a smaller view, open Dashboard coverage, a day from Summary or Metrics, or split the dataset.\n" else
        "The row count fits the standard view. Other plotting checks still apply.\n",
      "Visualize also checks ", session_number(visualization_slot_limit()),
      " timestamp positions, including unobserved slots.\n",
      "Prepare \u00b7 ", session_number(round(estimate / 1024^2, 1)), " MiB initial estimate / ",
      session_number(round(budget / 1024^2)), " MiB budget.",
      if (estimate > budget)
        " This exceeds the initial budget. Split the source into smaller copies before preparing it."
      else " Later checks include retained data."),
    quality = session_coverage(record, focus, coverage))
}

session_status_ui <- function() {
  control <- function(id, icon_name, label, title) {
    tags$button(id = paste0("llw-", id), type = "button", title = title,
      popovertarget = if (id != "library") paste0("llw-detail-", id),
      icon(icon_name, `aria-hidden` = "true"), tags$span(label))
  }
  detail <- function(id, heading, ...) {
    tags$section(id = paste0("llw-detail-", id), class = "llw-detail", popover = "auto",
      `aria-label` = heading, tags$h2(heading),
      tags$button(class = "btn-close", type = "button", `aria-label` = "Close",
        popovertarget = paste0("llw-detail-", id), popovertargetaction = "hide"),
      tags$div(class = "llw-detail-text"), ...)
  }
  tagList(tags$link(rel = "stylesheet", href = lightlogweb_asset_url("css/session.css")),
    tags$link(rel = "stylesheet", href = lightlogweb_asset_url("css/export.css")),
    tags$section(id = "llw-session", `aria-label` = "Session status",
      control("library", "database", "Opening session", "Show session datasets"),
      control("activity", "circle", "Starting", "Activity and recent work"),
      control("size", "table", "Checking size", "Prepared data and limits"),
      control("quality", "chart-line", "Checking coverage", "Dashboard coverage"),
      vision_trigger("m13"),
      tags$span(id = "llw-live", class = "visually-hidden", role = "status", `aria-atomic` = "true")),
    detail("activity", "Session activity",
      tags$p(class = "small", "Open the relevant tab for details, cancellation or retry.")),
    detail("size", "Prepared data and limits",
      tags$button(type = "button", id = "llw-open-split", class = "btn btn-primary", "Split or reduce this dataset")),
    detail("quality", "Coverage and timing",
      tags$button(type = "button", id = "llw-open-quality", class = "btn btn-primary", "Review on Dashboard")),
    tags$div(id = "llw-curtain", hidden = NA, tags$span(class = "spinner-border spinner-border-sm"),
      tags$span("Opening dataset")))
}

session_status_server <- function(session, input, store, dashboard, activity, waiting) {
  last <- NULL
  shiny::observe({
    current <- store$selected_committed_dataset()
    key <- list(id = current$id, revision = current$revision, name = current$display_name,
      overlay = current$metadata_bundle$overlay$revision)
    if (!identical(last, key)) {
      # Both Save and Undo advance the overlay and record together.
      # Never infer a local edit across a switch or skipped revisions.
      refresh <- !is.null(current) && identical(last$id, current$id) &&
        isTRUE(key$revision == last$revision + 1L) && isTRUE(key$overlay == last$overlay + 1L)
      last <<- key
      session$sendCustomMessage("llw-changing", c(key, list(refresh = refresh)))
    }
  }, priority = 150)
  shiny::observe({
    record <- store$selected_committed_dataset()
    state <- dashboard$session_info()
    same <- !is.null(record) && identical(state$id, record$id) &&
      identical(state$revision, record$revision)
    if (!same) {
      state <- if (is.null(record)) list(id = NULL, revision = NULL, name = "No recording") else
        list(id = record$id, revision = record$revision, name = record$display_name,
             unavailable = TRUE)
    }
    session$sendCustomMessage("llw-record", state)
  }, priority = -50)
  shiny::observe({
    queued <- waiting()
    entries <- activity$entries()
    if (!is.null(queued)) entries <- c(entries, list(queued))
    session$sendCustomMessage("llw-activity", list(entries = entries))
  }, priority = -30)
  shiny::observeEvent(input$llw_quality, {
    shiny::req(identical(store$selected_dataset_id(), input$llw_quality$id))
    bslib::nav_select("main_nav", selected = "dashboard", session = session)
    dashboard$open_daily_policy()
  })
}
