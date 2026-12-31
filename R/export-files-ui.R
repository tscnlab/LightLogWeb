files_ui <- function(from, ready, visit, x) {
  ns <- NS("files")
  kind <- switch(
    from,
    visualize = "plot",
    summary = "summary",
    metrics = "metrics",
    metadata = "metadata",
    if (ready) "metrics" else "prepared"
  )
  session <- getDefaultReactiveDomain()
  last <- if (!is.null(session)) session$rootScope()$userData$last_file
  if (
    !is.null(x) &&
      identical(last$tab, from) &&
      identical(last$record, file_stamp(x))
  ) {
    opt <- last$opt
    kind <- opt$kind
  } else opt <- list()
  tags$section(
    class = "s6",
    id = ns("workspace"),
    onchange = "const a=this.querySelector('a.shiny-download-link');if(a)a.hidden=true;",
    tags$div(
      hidden = NA,
      textInput(ns("visit"), NULL, as.character(as.integer(visit)))
    ),
    tags$h3("Download a table or plot"),
    radioButtons(
      ns("kind"),
      "What do you need?",
      choices = file_kinds,
      selected = kind,
      inline = TRUE,
      width = "100%"
    ),
    tags$div(
      class = "s6-picker",
      uiOutput(ns("plots")),
      uiOutput(ns("daily")),
      uiOutput(ns("plot_controls"))
    ),
    tags$div(
      class = "s6-settings",
      lapply(
        names(file_types),
        function(k)
          tags$div(
            class = paste("s6-choice", paste0("s6-", k)),
            {
              has_source <- k == "metadata" && glc_eligible(x)
              formats <- if (k == "metadata" && !has_source)
                basic_metadata_formats else file_types[[k]]
              tagList(
                radioButtons(
                  ns(paste0("format_", k)),
                  "File format",
                  choices = formats,
                  selected = if (
                    identical(opt$kind, k) && opt$format %in% formats
                  )
                    opt$format else unname(formats[1]),
                  inline = TRUE,
                  width = "100%"
                ),
                if (has_source)
                  source_choice(
                    ns("subset"),
                    x$source_manifest,
                    isTRUE(opt$subset)
                  )
              )
            },
            switch(
              k,
              metrics = tags$div(
                class = "s6-focus",
                radioButtons(
                  ns("metric_scope"),
                  "Cards",
                  c(`All cards` = "all", `Focused cards` = "focus"),
                  selected = if (identical(opt$scope, "focus")) "focus" else
                    "all",
                  inline = TRUE,
                  width = "100%"
                )
              ),
              summary = tags$div(
                class = "s6-days",
                radioButtons(
                  ns("summary_scope"),
                  "Table",
                  c(Means = "Means", `Participant-days` = "Days"),
                  selected = if (identical(opt$scope, "Days")) "Days" else
                    "Means",
                  inline = TRUE,
                  width = "100%"
                )
              ),
              plot = tagList(
                selectInput(
                  ns("size"),
                  "Size in inches",
                  c(
                    "10 \u00d7 6" = "standard",
                    "12 \u00d7 7" = "wide",
                    "10 \u00d7 10" = "tall"
                  ),
                  selected = opt$size %||%
                    "standard",
                  selectize = FALSE,
                  width = "100%"
                ),
                tags$div(
                  class = "s6-raster",
                  selectInput(
                    ns("dpi"),
                    "DPI",
                    plot_resolution,
                    selected = opt$dpi %||% 150,
                    selectize = FALSE,
                    width = "100%"
                  )
                )
              )
            )
          )
      )
    ),
    uiOutput(ns("description")),
    tags$div(role = "status", class = "s6-action", uiOutput(ns("actions")))
  )
}

file_kinds <- c(
  `Prepared data` = "prepared",
  Metrics = "metrics",
  Summary = "summary",
  Metadata = "metadata",
  Plot = "plot"
)

file_stamp <- function(x)
  list(
    record = vision_key(x),
    checksum = x$raw_checksum,
    recipe = recipe_fingerprint(x$recipe),
    primary = x$analysis_settings$primary_variable
  )

file_types <- list(
  prepared = c(CSV = "csv", RDS = "rds"),
  metrics = c(CSV = "csv", XLSX = "xlsx"),
  summary = c(CSV = "csv", XLSX = "xlsx"),
  metadata = c(
    `Nested JSON` = "json",
    `Flat CSV` = "csv",
    `GLC source and edits (ZIP)` = "zip"
  ),
  plot = c(PNG = "png", JPEG = "jpeg", PDF = "pdf", SVG = "svg")
)

files_server <- function(
  id,
  store,
  original,
  activity,
  views,
  tab,
  metrics,
  summarized,
  visualized,
  dashboard
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    {
      record <- original$naming$record
      coverage_focus <- original$naming$focus
      observeEvent(input$cancel, original$naming$resume_edit())
    }
    busy <- reactiveVal(NULL)
    result <- reactiveVal(NULL)
    stage <- reactiveVal(NULL)
    notice <- reactiveVal(NULL)
    worker <- folder <- NULL
    out <- function(name) file.path(folder, name)
    visit <- reactive({
      current <- req(original$visit())
      req(identical(input$visit, as.character(as.integer(current))))
      as.integer(current)
    })
    opt <- reactive(file_options(input))
    catalog <- reactive({
      req(input$kind == "plot", original$available())
      tryCatch(
        plot_catalog(
          record(),
          tab(),
          views,
          summarized,
          visualized,
          metrics,
          dashboard,
          session_record = store$selected_committed_dataset()
        ),
        error = function(e) {
          if (!inherits(e, "shiny.silent.error"))
            message("Plot menu unavailable: ", conditionMessage(e))
          list(
            issue = list(
              issue = "Open Summary to refresh the selection and available plots.",
              destination = "summary"
            )
          )
        }
      )
    })
    menu <- reactiveVal()
    observe(
      {
        n <- visit()
        choices <- catalog()
        menu(list(
          visit = n,
          choices = choices[c(
            "labels",
            "source",
            "selected",
            "days",
            "cards",
            "settings"
          )]
        ))
      },
      priority = 60
    )
    menu_data <- reactive({
      m <- req(menu())
      req(identical(visit(), m$visit))
      m$choices
    })
    output$plots <- renderUI({
      visit()
      plot_menu(ns, menu_data())
    })
    output$daily <- renderUI({
      plot_options(ns, menu_data(), "day")
    })
    output$plot_controls <- renderUI({
      visit()
      if (
        length(input$figure) == 1L &&
          input$figure %in% c("distribution", "scatter")
      )
        plot_options(ns, menu_data(), input$figure)
    })
    output$dates <- renderUI({
      visit()
      plot_dates(ns, menu_data(), input$recording)
    })
    output$vertical <- renderUI({
      visit()
      plot_vertical(ns, menu_data(), input$horizontal)
    })
    snapshot <- reactive({
      kind <- req(input$kind)
      x <- record()
      if (!original$available() && !is.null(x))
        return(list(
          issue = "Close and reopen Save & export to review the selected dataset."
        ))
      tryCatch(
        if (kind == "plot" && !is.null(x)) plot_selection(catalog(), input) else
          file_capture(
            x,
            kind,
            tab(),
            views,
            metrics,
            summarized,
            visualized,
            dashboard
          ),
        error = function(e) {
          if (!inherits(e, "shiny.silent.error"))
            message("File view unavailable: ", conditionMessage(e))
          list(
            issue = "Wait for the current result or reopen its view and try again."
          )
        }
      )
    })
    choice <- reactive(file_available(snapshot(), opt()))
    key <- reactive({
      cap <- choice()
      if (is.null(cap$issue)) list(token = cap$token, opt = opt())
    })
    notice_current <- reactive({
      item <- notice()
      if (
        is.null(item) ||
          !identical(item$visit, original$visit()) ||
          !original$available()
      )
        return(FALSE)
      identical(item$settings, key())
    })
    observe(
      {
        if (length(notice()) && !notice_current()) notice(NULL)
      },
      priority = 80
    )
    clear <- function() {
      if (!is.null(worker) && worker$is_alive()) worker$kill()
      worker <<- NULL
      if (
        !is.null(folder) &&
          identical(dirname(folder), tempdir()) &&
          startsWith(basename(folder), "llw-file-")
      )
        unlink(folder, recursive = TRUE)
      folder <<- NULL
    }
    session$onSessionEnded(clear)
    report <- function(job, state, text = NULL)
      activity$report(
        "Data & plots",
        list(
          task_id = job$id,
          state = state,
          queued_at = job$started,
          message = text
        ),
        job
      )
    finish <- function(
      text,
      state = "complete",
      value = NULL,
      changed = FALSE
    ) {
      job <- isolate(busy())
      if (!is.null(job)) report(job, state, text)
      busy(NULL)
      if (is.null(value)) clear()
      result(value)
      notice(
        if (is.null(value) && !is.null(job)) {
          list(
            text = text,
            visit = job$visit,
            settings = if (changed) isolate(key()) else job$settings
          )
        }
      )
      coverage_focus(session, ns(if (length(value)) "download" else "build"))
    }
    stop_job <- function(
      text = "Cancelled. Your applied analysis is unchanged.",
      changed = FALSE
    ) finish(text, "cancelled", changed = changed)
    fail <- function(text) finish(text, "error")
    output$description <- renderUI({
      n <- visit()
      file_panel(
        tags$div(`data-m13-visit` = n, file_description(ns, choice(), opt())),
        "description",
        opt()
      )
    })
    observeEvent(input$return, {
      visit()
      go <- req(choice()$destination)
      removeModal()
      bslib::nav_select("main_nav", go, session = session$rootScope())
    })
    observeEvent(input$build, {
      visit()
      req(is.null(busy()), original$available())
      chosen <- req(key())
      cap <- snapshot()
      x <- req(record())
      state <- session$rootScope()$userData
      state$last_file <- list(
        tab = tab(),
        record = file_stamp(x),
        opt = chosen$opt
      )
      clear()
      result(NULL)
      notice(NULL)
      folder <<- tempfile("llw-file-")
      job <- list(
        id = basename(folder),
        started = Sys.time(),
        settings = chosen,
        visit = original$visit(),
        dataset_id = x$id,
        dataset_revision = x$revision
      )
      busy(job)
      stage("Preparing the file")
      report(job, "running")
      tryCatch(
        {
          stopifnot(dir.create(folder, mode = "0700"))
          item <- cap$make()
          if (
            length(item$day) ||
              chosen$opt$kind %in% c("prepared", "metrics", "metadata")
          ) {
            x$history <- list()
            x["draft"] <- list(NULL)
            item$unchanged <- identical(x$prepared_payload, x$raw_payload)
            if (item$unchanged) x["prepared_payload"] <- list(NULL)
            item$x <- x
          }
          item$revision <- x$revision
          item$opt <- chosen$opt
          saveRDS(item, out("request.rds"), compress = FALSE)
          worker <<- start_export_worker("file", folder)
          coverage_focus(session, ns("cancel"))
        },
        error = function(e)
          fail("Could not start this file. Check the selection and try again.")
      )
    })
    observeEvent(input$cancel, {
      req(busy())
      stop_job()
    })
    observe(
      {
        pending <- busy()
        saved <- result()
        req(!is.null(pending) || !is.null(saved))
        stamp <- if (length(pending)) pending$settings else saved$settings
        if (!identical(stamp, key()) || !original$available()) {
          if (length(pending))
            stop_job(
              "Selection changed. Prepare the new file.",
              changed = TRUE
            ) else {
            clear()
            result(NULL)
            notice(NULL)
          }
        }
      },
      priority = 70
    )
    observe({
      job <- req(busy())
      tryCatch(
        {
          if (!identical(job$settings, key()))
            return(stop_job(
              "Selection changed. Prepare the new file.",
              changed = TRUE
            ))
          if (
            as.numeric(difftime(Sys.time(), job$started, units = "secs")) > 120
          )
            return(fail(
              "This file took more than two minutes. Choose a smaller selection or a different format."
            ))
          if (worker$is_alive()) {
            if (file.exists(out("stage"))) {
              label <- readLines(out("stage"), n = 1, warn = FALSE)
              if (length(label)) stage(label)
            }
            invalidateLater(150, session)
            return()
          }
          if (file.exists(out("error")))
            return(fail(readLines(out("error"), n = 1)))
          if (
            !identical(worker$get_exit_status(), 0L) ||
              !file.exists(out("done"))
          )
            return(fail(
              "The file is incomplete. Check your selection and retry."
            ))
          z <- readRDS(out("result.rds"))
          unlink(out(c("request.rds", "result.rds", "worker.log", "stage")))
          z$settings <- job$settings
          chosen <- job$settings$opt
          z$filename <- paste0(
            original$naming$prefix(),
            chosen$kind,
            if (chosen$kind == "plot")
              paste0("-", sub("_", "-", chosen$figure)),
            "-r",
            job$dataset_revision,
            "-",
            format(job$started, "%Y%m%d-%H%M%S"),
            ".",
            chosen$format
          )
          finish("File ready", value = z)
        },
        error = function(e)
          fail(
            "Could not verify this file. Try another format or prepare it again."
          )
      )
    })
    output$stage <- renderText(paste0(stage(), "\u2026"))
    output$actions <- renderUI({
      n <- visit()
      z <- result()
      content <- if (length(busy())) {
        tagList(
          textOutput(ns("stage"), inline = TRUE),
          actionButton(ns("cancel"), "Cancel")
        )
      } else if (!is.null(choice()$issue)) NULL else if (
        length(z) && identical(z$settings, key())
      ) {
        size <- if (z$bytes >= 1048576)
          sprintf("%.1f MiB", z$bytes / 1048576) else
          sprintf("%.1f KiB", z$bytes / 1024)
        tagList(
          downloadButton(
            ns("download"),
            paste("Download", toupper(opt()$format)),
            class = "btn-primary"
          ),
          tags$span(
            class = "s6-ready",
            status_text(file_names(opt()$kind), size, z$zone)
          )
        )
      } else
        tagList(
          start_button(
            ns("build"),
            paste("Prepare", toupper(opt()$format)),
            "file-arrow-down"
          ),
          if (notice_current()) tags$span(class = "s6-message", notice()$text)
        )
      file_panel(
        tags$div(`data-m13-visit` = n, class = "m13-line", content),
        "actions",
        if (!length(busy())) opt()
      )
    })
    download <- function() {
      visit()
      z <- req(result())
      req(original$available(), identical(key(), z$settings), is.null(busy()))
      z
    }
    output$download <- downloadHandler(
      filename = function() download()$filename,
      content = function(file) {
        z <- download()
        src <- out(paste0("output.", z$settings$opt$format))
        stopifnot(
          file.size(src) == z$bytes,
          file.copy(src, file, overwrite = TRUE)
        )
      }
    )
    list(busy = busy, result = result, key = key, choice = choice)
  })
}

file_available <- function(cap, opt) {
  if (length(cap$issue)) return(cap)
  missing <- switch(
    opt$format,
    xlsx = !requireNamespace("writexl", quietly = TRUE),
    jpeg = ,
    png = !requireNamespace("ragg", quietly = TRUE),
    svg = !requireNamespace("svglite", quietly = TRUE),
    pdf = !capabilities("cairo"),
    FALSE
  )
  if (missing)
    return(list(
      issue = paste(
        toupper(opt$format),
        "is unavailable on this server. Choose a different format."
      )
    ))
  if (opt$kind == "metrics" && opt$scope == "focus" && !length(cap$focused))
    return(list(
      issue = "Choose All cards here, or focus at least one card in Metrics.",
      destination = "metrics"
    ))
  cap
}

file_capture <- function(
  x,
  kind,
  tab,
  views,
  metrics,
  summarized,
  visualized,
  dashboard
) {
  unavailable <- function(reason, destination = NULL)
    list(issue = reason, destination = destination)
  ready <- function(description, token = NULL, make = function() list(), ...)
    list(
      description = description,
      token = list(file_stamp(x), kind, token),
      make = make,
      ...
    )
  if (is.null(x))
    return(unavailable("Choose a dataset or reopen a project first.", "Import"))
  if (kind == "prepared") {
    info <- dashboard$session_info()
    n <- if (identical(info$id, x$id) && identical(info$revision, x$revision))
      info$rows
    return(ready(
      status_text(
        if (length(n)) n,
        "All participants and applied columns. Gaps and flags stay in the data."
      ),
      large = length(n) > 0L &&
        isTRUE(as.numeric(gsub("[^0-9]", "", n)) > 1048575)
    ))
  }
  if (kind == "metadata") {
    b <- x$metadata_bundle
    return(ready(status_text(
      paste(
        length(b$sources),
        if (length(b$sources) == 1L) "source" else "sources"
      ),
      paste(count_text(nrow(b$index$entries)), "metadata values"),
      paste("Applied edits r", b$overlay$revision, sep = "")
    )))
  }
  if (kind == "summary" && tab != "summary" && is.null(views()$summary))
    return(unavailable(
      "Open Summary and set the participants and focus metric. Return here for that selection.",
      "summary"
    ))
  use <- if (kind == "plot") tab else kind
  if (use == "visualize" || use == "summary") {
    selected <- views()[[use]]
    s <- selected$settings
    if (is.null(s))
      return(unavailable(
        selected$issue %||% "Wait for the view to finish, then try again.",
        if (isTRUE(grepl("from Summary", selected$issue, fixed = TRUE)))
          "summary" else use
      ))
    if (use == "summary") {
      v <- summarized$shown()
      if (!summary_matches(selected, summarized$snapshot(), kind))
        return(unavailable("Summary changed. Reopen this dialog.", "summary"))
      caption <- summary_caption(v, s)
      if (kind == "summary")
        return(ready(
          caption$title,
          selected,
          function() list(summary = v, settings = s),
          scope = status_text(caption$scope, summary_weight(v)),
          means = file_mean_count(v),
          participants = file_people(v, s),
          days = nrow(v$days)
        ))
      p <- summarized$plotted()
      if (length(p$plot_rows)) {
        caption$scope <- status_text(
          p$plot_scope,
          paste(length(unique(p$days$Id)), "participants"),
          file_person_label(unique(p$days$Id)),
          paste(nrow(p$days), "included participant-days")
        )
        caption$note <- status_text(
          v$zone,
          paste0(s$minimum_coverage_percent, "% daily minimum"),
          summary_weight(v)
        )
      }
      if (!any(p$days$status == "Included"))
        return(unavailable(
          "No eligible days in this plot. Check the selection in Summary.",
          "summary"
        ))
      return(ready(
        status_text(caption$title, caption$scope),
        selected,
        function()
          list(
            plot = list(
              kind = "summary",
              data = p,
              settings = s,
              caption = caption
            )
          )
      ))
    }
    if (!identical(selected, visualized$snapshot()))
      return(unavailable("The plot changed. Reopen this dialog.", "visualize"))
    overlays <- file_overlays(s, visualized$file_layers()$data$layers)
    caption <- visual_caption(s, overlays)
    return(ready(
      status_text(caption$title, caption$scope, overlays),
      selected,
      function() {
        plot <- visualized$file_layers()
        plot$settings <- s
        plot$caption <- caption
        list(plot = plot)
      }
    ))
  }
  if (use == "metrics") {
    panel <- metrics$panels()[[x$id]]
    m <- vision_metrics(x, panel)
    active <- views()$metrics
    s <- active$settings
    if (
      !isTRUE(m$ready) ||
        is.null(s) ||
        isTRUE(active$restored) ||
        isTRUE(active$draft)
    )
      return(unavailable(
        if (!isTRUE(m$ready)) m$note else
          "Calculate in Metrics to export the current results.",
        "metrics"
      ))
    token <- list(m$run, s)
    if (kind == "metrics") {
      rows <- m$rows
      selected <- rows$instance %in% s$focus
      focused <- unname(card_numbers(s$cards$instance)[s$focus])
      return(ready(
        file_card_count(rows, s),
        token,
        function()
          list(
            rows = rows[setdiff(
              names(rows),
              c("input_index", "related", "epoch_by_person", "dates")
            )],
            settings = s
          ),
        focused = focused,
        focus_description = if (length(focused))
          file_card_count(rows[selected, , drop = FALSE], s, focused),
        excluded = s$excluded,
        series = any(rows$metric %in% c(trace_metrics, response_metrics)),
        focus_series = any(
          rows$metric[selected] %in%
            c(trace_metrics, response_metrics)
        )
      ))
    }
    chart <- switch(
      panel$charts$mode(),
      timeline = panel$timeline$file_layers(),
      distribution = ,
      scatter = panel$charts$file_layers()
    )
    if (!length(chart))
      return(unavailable(
        "Select a distribution, scatterplot or timeline with results in Metrics.",
        "metrics"
      ))
    caption <- chart_caption_file(chart, s)
    chart$caption <- caption
    return(ready(
      status_text(caption$title, caption$scope),
      list(token, digest::digest(chart, algo = "xxhash64")),
      function() list(plot = chart)
    ))
  }
  unavailable(
    "Open the chart in Visualize, Summary or Metrics. Return here to save the view with its current settings.",
    "visualize"
  )
}

file_description <- function(ns, cap, opt) {
  if (!is.null(cap$issue))
    return(tags$div(
      class = "m13-warn",
      cap$issue,
      " ",
      if (length(cap$destination))
        actionLink(
          ns("return"),
          switch(
            cap$destination,
            metrics = "Go to Metrics",
            summary = "Go to Summary",
            visualize = "Go to Visualize",
            Import = "Go to Import"
          )
        )
    ))
  tags$div(
    class = "s6-notes",
    tags$div(
      class = "m13-box",
      tags$strong(file_heading(cap, opt)),
      tags$div(file_help(opt, cap))
    ),
    tags$p(
      class = "s6-private",
      icon("lock"),
      " Check IDs, dates and locations before sharing."
    ),
    if (opt$format == "csv")
      tags$details(
        tags$summary("Reading the CSV"),
        tags$p(
          "Import as UTF-8. Read IDs as text and use ",
          tags$code("\\N"),
          " for missing values. Text that could be read as a formula, a leading apostrophe or a literal ",
          tags$code("\\N"),
          " gets one protective apostrophe. Remove it only when reading as text."
        ),
        tags$p(
          "A spreadsheet can hide rows beyond its row limit. Use R for more than 1,048,575 data rows."
        )
      )
  )
}

file_names <- function(n) names(file_kinds)[match(n, file_kinds)]

file_options <- function(input) {
  opt <- previous_file_options(input)
  if (identical(opt$format, "zip")) opt$subset <- isTRUE(input$subset)
  opt
}

file_panel <- function(node, output, opt) {
  if (is.null(opt)) return(node)
  checked <- function(id, value)
    sprintf(":has(#files-%s input[value=\"%s\"]:checked)", id, value)
  selected <- paste0(
    checked("kind", opt$kind),
    checked(paste0("format_", opt$kind), opt$format),
    if (opt$kind == "metrics") checked("metric_scope", opt$scope),
    if (opt$kind == "summary" && opt$format == "csv")
      checked("summary_scope", opt$scope)
  )
  guard <- paste0("#files-workspace:not(", selected, ") #files-", output)
  htmltools::tagAppendChild(
    node,
    tags$style(HTML(paste0(
      guard,
      " > [data-m13-visit]{visibility:hidden;pointer-events:none;}"
    )))
  )
}

file_card_count <- function(rows, s, focused = NULL) {
  n <- nrow(s$cards)
  status_text(
    if (length(focused))
      paste("Focused", paste(focused, collapse = ", ")) else if (n == 1L)
      "1 card" else paste("All", n, "cards"),
    file_rows(nrow(rows)),
    paste(count_text(sum(!is.finite(rows$value))), "without a numeric value"),
    paste(length(s$excluded), "time series excluded")
  )
}

file_mean_count <- function(v) {
  if (!is.null(v$children)) return(nrow(v$overall) + nrow(v$children))
  nrow(v$overall) +
    nrow(v$people) +
    if (length(v$category)) nrow(v$groups) else 0L
}

file_overlays <- function(s, layers) {
  if (
    !length(s$overlays) ||
      !(s$view == "day" ||
        (s$view == "patterns" && s$pattern %in% c("timeline", "double")))
  )
    return(NULL)
  keys <- s$overlays
  status_text(
    if (length(keys$solar))
      if (NROW(layers$night)) paste("Night shading from", keys$solar) else if (
        keys$solar == "missing_solar"
      )
        "Night shading unavailable" else "No night shading on these dates",
    if (length(keys$state))
      if (length(s$state_value))
        paste(keys$state, "=", if (nzchar(trimws(s$state_value))) s$state_value else "(blank)",
          if (!NROW(layers$states)) "(no matches)" else "") else if (isTRUE(layers$combined))
        paste(keys$state, "\u00b7 any known value") else if (NROW(layers$states))
        paste(keys$state, "\u00b7", paste(unique(layers$states$level), collapse = ", ")) else if (
        keys$state == "missing_state"
      )
        "Category unavailable" else
        paste("No recorded values for", keys$state, "in this interval")
  )
}

file_people <- function(v, s) {
  ids <- unlist(s$participant_ids, use.names = FALSE)
  if (length(ids) == 1L || v$selected_count < v$dataset_count)
    as.character(ids) else character()
}

file_person_label <- function(ids) {
  if (length(ids) && length(ids) <= 3L) paste(ids, collapse = ", ")
}

file_heading <- function(cap, opt) {
  if (opt$kind == "metrics" && opt$scope == "focus")
    return(cap$focus_description)
  if (opt$kind == "summary")
    return(status_text(
      if (opt$scope != "Days")
        paste("Means", file_rows(cap$means), sep = " \u00b7 "),
      if (opt$scope != "Means")
        paste("Participant-days", file_rows(cap$days), sep = " \u00b7 ")
    ))
  cap$description
}

file_help <- function(opt, cap) {
  if (identical(opt$format, "zip"))
    return(
      if (isTRUE(opt$subset))
        "Only glc/ contains the original GLC subset. Edits stay in metadata/overlay.json." else
        "Reference and metadata only. No recordings or GLC package."
    )
  previous_file_help(opt, cap)
}

previous_file_options <- function(input) {
  k <- input$kind
  req(length(k) == 1L, k %in% names(file_types))
  f <- input[[paste0("format_", k)]]
  req(length(f) == 1L, f %in% file_types[[k]])
  opt <- list(kind = k, format = f)
  if (k == "metrics") {
    req(
      length(input$metric_scope) == 1L,
      input$metric_scope %in% c("all", "focus")
    )
    opt$scope <- input$metric_scope
  }
  if (k == "summary") {
    req(
      length(input$summary_scope) == 1L,
      input$summary_scope %in% c("Means", "Days")
    )
    opt$scope <- if (f == "xlsx") "Both" else input$summary_scope
  }
  if (k == "plot") {
    req(
      length(input$size) == 1L,
      input$size %in% names(plot_sizes),
      length(input$dpi) == 1L,
      input$dpi %in%
        plot_resolution
    )
    opt$figure <- input$figure
    opt$size <- input$size
    opt$dpi <- if (f %in% c("png", "jpeg")) as.integer(input$dpi) else NULL
  }
  opt
}

previous_file_help <- function(opt, cap) {
  switch(
    opt$kind,
    prepared = if (opt$format == "rds")
      "R keeps the original column types, explicit groups and time zone. Use attr(x, \"llw\") for the variable labels and units." else
      tagList(
        "CSV headers carry labels and units. Local times include the UTC offset. The unix_seconds column preserves each instant.",
        if (isTRUE(cap$large))
          tags$div(
            class = "m13-warn",
            "More rows than one Excel sheet can display. Open the full file in R."
          )
      ),
    metrics = tagList(
      tags$div("All groups are included, even when viewing one participant."),
      if (length(cap$excluded))
        tags$details(
          tags$summary("Excluded recordings"),
          tags$ul(lapply(cap$excluded, tags$li))
        ),
      tags$div(
        if (opt$format == "xlsx")
          "Separate sheets hold results, card settings, recordings and context." else
          "Each row includes its card, grouping, rule, status and unit. Clock values use Unix seconds."
      ),
      if (isTRUE(if (opt$scope == "focus") cap$focus_series else cap$series))
        tags$div("For event details and time series, use R & Quarto.")
    ),
    summary = tagList(
      tags$div(status_text(cap$description, cap$scope)),
      if (length(cap$participants) > 3L)
        tags$details(
          tags$summary("Selected participants"),
          tags$div(paste(cap$participants, collapse = ", "))
        ),
      if (opt$format == "xlsx") "Includes a separate context sheet." else if (
        opt$scope == "Means"
      )
        "Includes the overall mean and all pages of this selection." else
        "Excluded and unavailable days keep their status."
    ),
    metadata = if (opt$format == "json")
      "LightLogWeb metadata with separate source records, applied edits and current variable definitions. No readings or GLC package." else
      "One row per node, value or applied variable. Follow node_id and parent_node_id to trace nested fields. No readings.",
    plot = {
      dim <- plot_sizes[[opt$size]]
      status_text(
        if (opt$format %in% c("png", "jpeg"))
          paste0(paste(dim * opt$dpi, collapse = " \u00d7 "), " px") else
          "Vector file",
        "Includes the chart title, selection and time zone."
      )
    }
  )
}
