project_shared <- function(saved, primary) {
  s <- saved$cards
  list(
    variable = if (any(s$source == "shared"))
      s$variable[match("shared", s$source)] else
      saved$shared$variable %||%
        primary,
    group = if (any(s$group_source == "shared"))
      s$group_mode[match("shared", s$group_source)] else
      saved$shared$group %||%
        "default"
  )
}

project_starting <- function(saved) {
  specs <- saved$cards
  if (is.null(specs)) return(starter_cards(if (isTRUE(getOption("llw.response_trial"))) "response" else "starter"))
  lapply(seq_len(nrow(specs)), function(i) {
    s <- specs[i, , drop = FALSE]
    list(
      id = s$instance,
      type = if (s$metric %in% c("mean", "last")) "first" else s$metric,
      setting = s$setting,
      when = s$metric,
      field = s$field,
      comparison = s$comparison,
      upper = if (is.finite(s$upper)) s$upper,
      period = s$period_type,
      scale = s$light_scale,
      wrap = s$wrap,
      number = paste0("M", i),
      values = project_control_values(s)
    )
  })
}

project_next <- function(starting) {
  if (!length(starting)) return(1L)
  max(vapply(starting, function(item) as.integer(sub("^M", "", item$id)), 1L)) +
    1L
}

project_control_values <- function(s) {
  label <- if (isTRUE(s$automatic)) "" else s$label
  list(
    label = label,
    variable = s$source,
    group = s$group_source,
    when = s$metric,
    comparison = s$comparison,
    value = s$setting,
    upper = s$upper,
    field = s$field,
    period = s$period_type,
    scale = s$light_scale,
    wrap = s$wrap,
    minimum = s$min_length,
    interrupt = s$max_break,
    percent = s$break_percent,
    across = s$across_days,
    bin = as.character(s$setting),
    numerator = s$numerator,
    denominator = s$denominator,
    sleep_onset = s$sleep_onset, reference_day = s$reference_day
  )
}

project_return <- function(labels) {
  items <- lapply(names(labels), function(id) {
    tags$span(
      class = paste0("m13-back m13-back-", id),
      paste("Back to", labels[[id]])
    )
  })
  rules <- sprintf(
    "html:has(#main_nav .active[data-value='%s']) .m13-title .m13-back-%s {display:inline}\n     html:has(#main_nav .active[data-value='%s']) .m13-title .m13-close {display:none}",
    names(labels),
    names(labels),
    names(labels)
  )
  tagList(
    tags$style(HTML(paste(rules, collapse = "\n"))),
    modalButton(
      tagList(tags$span(class = "m13-close", "Close"), items),
      icon = icon("arrow-left")
    )
  )
}

project_server <- function(
  id,
  store,
  metrics,
  choices,
  original,
  back,
  activity
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    {
      record <- original$naming$record
      coverage_focus <- original$naming$focus
      observeEvent(input$cancel, original$naming$resume_edit())
    }
    stamp <- reactive(list(
      vision_key(record()),
      choices(),
      record()$analysis_settings$plot_grouping,
      glc_eligible(record()) && isTRUE(input$subset)
    ))
    result <- reactiveVal(NULL)
    busy <- reactiveVal(NULL)
    opening <- reactiveVal(FALSE)
    stage <- reactiveVal(NULL)
    root <- NULL
    worker <- NULL
    file_path <- function(name) file.path(root, name)
    clear <- function() {
      if (!is.null(worker) && worker$is_alive()) worker$kill()
      worker <<- NULL
      if (
        !is.null(root) &&
          identical(dirname(root), tempdir()) &&
          startsWith(basename(root), "llw-project-")
      )
        unlink(root, recursive = TRUE)
      root <<- NULL
    }
    session$onSessionEnded(clear)
    report <- function(job, state, message = NULL) {
      activity$report(
        if (job$mode == "save") "Save project" else "Check project",
        list(
          task_id = job$id,
          state = state,
          queued_at = job$started,
          message = message
        ),
        job
      )
    }
    finish <- function(value, state = "complete") {
      job <- isolate(busy())
      if (!is.null(job)) report(job, state, value$text)
      busy(NULL)
      if (!identical(value$type, "save")) clear()
      result(value)
      target <- switch(
        value$type,
        save = "download",
        open = "accept",
        if (identical(job$mode, "save")) "save" else "picker"
      )
      coverage_focus(session, ns(target))
    }
    problem <- function(text)
      finish(list(type = "problem", text = text), "error")
    start <- function(mode, file = NULL) {
      req(!opening())
      if (!is.null(busy())) finish(list(type = "cancel"), "cancelled")
      clear()
      result(NULL)
      root <<- tempfile("llw-project-")
      job <- list(mode = mode, id = basename(root), started = Sys.time())
      tryCatch(
        {
          stopifnot(dir.create(root, mode = "0700"))
          if (mode == "save") {
            x <- req(record())
            job$dataset_id <- x$id
            job$dataset_revision <- x$revision
            job$key <- stamp()
            x$history <- list()
            x["draft"] <- list(NULL)
            saveRDS(
              list(
                record = x,
                analysis = job$key[[2L]],
                subset = job$key[[4L]]
              ),
              file_path("trusted.rds"),
              compress = FALSE
            )
            stage("Preparing the project")
          } else {
            if (
              nrow(file) != 1L ||
                !grepl("[.]llwproj$", file$name, ignore.case = TRUE)
            )
              return(problem("Choose one .llwproj file saved by LightLogWeb."))
            if (!isTRUE(file$size > 0 && file$size <= project_limit))
              return(problem("Choose a nonempty project file up to 128 MiB."))
            stage_upload(file, file_path("file.llwproj"))
            stage("Checking the project")
          }
          worker <<- start_project_worker(mode, root)
          busy(job)
          report(job, "running")
          coverage_focus(session, ns("cancel"))
        },
        error = function(e)
          problem(
            "Could not start the project check. Try again with a smaller file."
          )
      )
    }
    observeEvent(input$save, {
      req(original$available(), is.null(busy()))
      start("save")
    })
    observeEvent(input$file, start("open", input$file))
    examples <- getOption("llw.trial_projects")
    lapply(seq_along(examples), function(i) {
      id <- paste0("example_", i)
      observeEvent(input[[id]], {
        req(is.null(busy()))
        start("open", examples[[i]])
      })
    })
    observeEvent(input$cancel, {
      req(busy())
      finish(
        list(type = "cancel", text = "Project check cancelled."),
        "cancelled"
      )
    })
    observeEvent(input$dismiss, {
      req(!opening(), identical(result()$type, "open"))
      result(NULL)
      coverage_focus(session, ns("picker"))
    })
    observe({
      job <- req(busy())
      tryCatch(
        {
          if (
            as.numeric(difftime(Sys.time(), job$started, units = "secs")) > 120
          )
            return(problem(
              "The check exceeded two minutes. Try a smaller project."
            ))
          if (worker$is_alive()) {
            if (file.exists(file_path("stage"))) {
              note <- readLines(file_path("stage"), n = 1L, warn = FALSE)
              if (length(note)) stage(note)
            }
            invalidateLater(200, session)
            return()
          }
          if (file.exists(file_path("error")))
            return(problem(readLines(file_path("error"), n = 1L)))
          if (
            !identical(worker$get_exit_status(), 0L) ||
              !file.exists(file_path("done"))
          )
            return(problem(
              "The project check stopped early. Try a smaller file."
            ))
          if (job$mode == "save") {
            unlink(file_path("trusted.rds"))
            finish(list(
              type = "save",
              key = job$key,
              size = paste(
                format(
                  file.size(file_path("file.llwproj")) / 1024^2,
                  digits = 3,
                  trim = TRUE
                ),
                "MiB"
              ),
              time = format(job$started, "%H:%M:%S"),
              filename = paste0(
                original$naming$prefix(),
                format(job$started, "%Y%m%d-%H%M%S"),
                ".llwproj"
              )
            ))
          } else {
            z <- readRDS(file_path("checked.rds"))
            finish(list(type = "open", checked = z))
          }
        },
        error = function(e)
          problem("The project check could not finish. Choose an intact copy.")
      )
    })
    proposed <- reactive({
      x <- req(result()$checked$record)
      used <- vapply(
        store$committed_datasets(),
        function(item) item$display_name,
        ""
      )
      if (!is.null(dataset_display_name_conflict(x$display_name, used)))
        vision_copy_name(x, used) else x$display_name
    })
    commit_copy <- function(z, label) {
      on.exit(opening(FALSE))
      ok <- tryCatch(
        {
          project_attach(store, metrics, z, label)
          TRUE
        },
        error = function(e) FALSE
      )
      if (!ok) {
        note <- "Could not add this copy. Check the available space and try again."
        problem(note)
        removeModal()
        showNotification(note, type = "error", duration = 10)
        return()
      }
      result(NULL)
      back()
      removeModal()
      showNotification(
        tagList(tags$strong(label, " opened."), project_resume(z$analysis)),
        type = "message",
        duration = 12
      )
    }
    observeEvent(
      input$accept,
      {
        req(!opening(), is.null(busy()))
        z <- req(result()$checked)
        label <- proposed()
        {
          opening(TRUE)
          removeModal()
        }
        showModal(modalDialog(
          footer = NULL,
          easyClose = FALSE,
          fade = FALSE,
          tags$div(
            id = ns("opening"),
            role = "status",
            class = "m13-opening",
            icon("spinner", class = "fa-spin"),
            " ",
            tags$strong(paste0("Opening ", label, "\u2026")),
            tags$div("Adding a separate copy to the library.")
          )
        ))
        session$onFlushed(
          function() {
            withReactiveDomain(session, isolate(commit_copy(z, label)))
          },
          once = TRUE
        )
      },
      priority = 200
    )
    observe({
      original$visit()
      updateActionButton(
        session,
        "save",
        disabled = !original$available() || !is.null(busy())
      )
    })
    output$contents <- renderUI({
      tags$div(
        `data-m13-visit` = as.integer(req(original$visit())),
        if (original$available())
          tagList(
            tags$strong("Current dataset \u00b7 ", record()$display_name),
            tags$span(" \u00b7 ", project_description(choices())),
            project_matches(record(), saving = TRUE)
          )
      )
    })
    output$stage <- renderText(paste0(stage(), "\u2026"))
    output$response <- renderUI({
      tags$div(
        `data-m13-visit` = as.integer(req(original$visit())),
        if (!is.null(busy()))
          tags$div(
            class = "m13-line m13-box",
            tags$progress(class = "llw-group-progress", `aria-label` = "Checking project"),
            tags$strong(textOutput(ns("stage"), inline = TRUE)),
            actionButton(ns("cancel"), "Cancel")
          ) else project_result(ns, result(), stamp, proposed)
      )
    })
    output$download <- downloadHandler(
      filename = function() req(result()$filename),
      contentType = "application/octet-stream",
      content = function(file) {
        req(
          original$available(),
          identical(result()$type, "save"),
          identical(result()$key, stamp())
        )
        stopifnot(file.copy(file_path("file.llwproj"), file, overwrite = TRUE))
      }
    )
    list(busy = busy, result = result)
  })
}

project_context <- function(store, metrics, tab, visualized, interval) {
  record <- store$selected_committed_dataset
  views <- reactiveValues()
  observe(
    {
      req(identical(tab(), "visualize"), is.null(interval()))
      # A visit from Metrics or Summary temporarily groups by participant in
      # the result's time zone. Keep the last view of the applied grouping.
      if (!is.null(visualized$linked_day())) return()
      x <- req(record())
      view <- tryCatch(visualized$settings(), error = function(e) NULL)
      if (identical(view$dataset, x$id) && identical(view$revision, x$revision))
        views[[x$id]] <- list(key = project_view_key(x), view = view)
    },
    priority = -10
  )
  observeEvent(
    visualized$basis(),
    {
      if (!is.null(visualized$linked_day())) return()
      b <- visualized$basis()
      restored <- metrics$restored[[b$id]]
      v <- restored$analysis$view
      if (
        !is.null(v) &&
          identical(b$revision, v$revision) &&
          identical(b$display_reference, v$display_reference)
      ) {
        visualized$saved(v)
      }
    },
    priority = 50
  )
  observeEvent(names(store$committed_datasets()), {
    ids <- names(store$committed_datasets())
    for (id in setdiff(ls(metrics$restored), ids)) {
      rm(list = id, envir = metrics$restored)
      views[[id]] <- NULL
    }
  })
  reactive({
    x <- record()
    if (is.null(x)) return(NULL)
    restored <- metrics$restored[[x$id]]
    m <- selected_metrics(x, metrics, restored)
    last <- views[[x$id]]
    view <- if (identical(last$key, project_view_key(x))) last$view else if (
      identical(restored$view_key, project_view_key(x))
    )
      restored$analysis$view
    board <- metrics$measurements$dashboard[[x$id]]
    if (!is.null(board))
      board <- list(key = board$key, share = isTRUE(board$share))
    pins <- Filter(
      Negate(is.null),
      metrics$measurements$pins[[x$id]] %||% list()
    )
    pins <- lapply(
      pins,
      function(p) list(key = p$key, unit = p$unit, pinned = isTRUE(p$pinned))
    )
    if (!is.null(m$cards)) {
      key <- project_shared(m, x$analysis_settings$primary_variable)$variable
      if (
        !identical(key, pins$Metrics$key) ||
          (isTRUE(board$share) && key != board$key)
      ) {
        unit <- metadata_display_unit(dashboard_variable_metadata(x, key)$unit)
        pins$Metrics <- list(
          key = key,
          unit = unname(measurement_units(unit)),
          pinned = TRUE
        )
      }
    }
    project_analysis(m, view, board, pins)
  })
}

project_attach <- function(store, metrics, z, label) {
  x <- z$record
  x$display_name <- assert_dataset_display_name_available(
    label,
    vapply(store$committed_datasets(), function(item) item$display_name, "")
  )
  a <- z$analysis
  if (!is.null(a$view)) a$view$dataset_name <- label
  resume <- list(
    key = vision_key(x),
    view_key = project_view_key(x),
    analysis = a
  )
  event <- new_session_event("add", value = x)
  store$dispatch(event)
  metrics$restored[[x$id]] <- resume
  if (!is.null(z$exclusion_binding)) {
    items <- metrics$exclusions()
    items[[x$id]] <- z$exclusion_binding
    metrics$exclusions(items)
  }
  if (!is.null(a$board)) metrics$measurements$dashboard[[x$id]] <- a$board
  if (length(a$pins)) metrics$measurements$pins[[x$id]] <- a$pins
  invisible(x$id)
}

project_description <- function(a) {
  cards <- NROW(a$metrics$cards)
  omit <- length(a$metrics$excluded)
  parts <- c(
    if (cards)
      paste(cards, if (cards == 1L) "metric card" else "metric cards") else
      "No calculated cards",
    if (omit) paste(omit, "time series excluded in Metrics"),
    if (length(a$metrics$focus))
      paste(
        "Focus",
        paste(
          card_numbers(a$metrics$cards$instance)[a$metrics$focus],
          collapse = ", "
        )
      ),
    if (!is.null(a$view)) "Saved plot settings"
  )
  tags$span(
    paste(parts, collapse = " \u00b7 "),
    if (cards) {
      labels <- a$metrics$cards$label
      tags$span(
        " \u00b7 ",
        paste(head(labels, 3L), collapse = ", "),
        if (cards > 3L) paste0(" +", cards - 3L)
      )
    }
  )
}

project_resume <- function(a) {
  tagList(
    if (NROW(a$metrics$cards))
      tags$div("In Metrics, choose Calculate to rebuild the results."),
    if (!is.null(a$view))
      tags$div(
        "In Visualize, open Plot settings and source \u2192 Replay saved view."
      )
  )
}

start_project_worker <- function(mode, root)
  start_export_worker("project", root, mode)
