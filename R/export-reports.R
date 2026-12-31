# Present the selected results. Only formatted blocks and rendered figures go to Quarto.
report_ui <- function(x, visit) {
  if (is.null(x))
    return(tags$p("Import data or open a saved project to create a report."))
  ns <- NS("report")
  tags$section(
    class = "s8",
    NULL,
    tags$div(
      style = "display:none",
      textInput(ns("visit"), NULL, as.character(as.integer(visit)))
    ),
    tags$div(
      class = "s10-form",
      tags$h3("Finished report"),
      uiOutput(ns("form"))
    ),
    tags$section(
      class = "s10-selection",
      tags$h4("Report selection"),
      uiOutput(ns("scope")),
      tags$div(class = "s8-action", role = "status", uiOutput(ns("action")))
    )
  )
}

report_settings <- function(s, fields, name) {
  args <- vapply(
    fields,
    function(key) paste0("  ", key, " = ", setting_text(s[[key]])),
    ""
  )
  c(paste0(name, " <- list("), paste(args, collapse = ",\n"), ")")
}

report_server <- function(
  id,
  store,
  original,
  activity,
  views,
  tab,
  metrics,
  summarized,
  visualized,
  dashboard,
  build
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    root <- session$rootScope()
    record <- original$naming$record
    {
      preferences <- new.env(parent = emptyenv())
      delayedAssign("report_tools", report_capabilities())
    }
    visit <- reactive({
      n <- as.character(as.integer(original$visit()))
      req(identical(input$visit, n), original$available())
      n
    })
    src <- reactive({
      x <- store$selected_committed_dataset()
      if (is.null(x)) return(list(issue = "Choose a dataset first."))
      report_sources(x, views, metrics, summarized, visualized, dashboard, root)
    })
    catalog <- reactiveVal(NULL)
    observe(
      {
        visit()
        req(identical(root$input[["m13-route"]], "report"))
        s <- src()
        catalog(list(
          visit = visit(),
          menu = if (length(s$issue)) list(issue = s$issue) else
            report_catalog(s)
        ))
      },
      priority = 95
    )
    output$form <- renderUI({
      n <- visit()
      req(identical(catalog()$visit, n))
      menu <- catalog()$menu
      tags$div(
        `data-m13-visit` = n,
        if (length(menu$issue)) tags$p(menu$issue) else
          tagList(
            report_panel(ns, menu, preferences[[isolate(record()$id)]]),
            tags$div(style = "display:none", textInput(ns("bound"), NULL, n))
          )
      )
    })
    choice <- reactive(report_options(input))
    observe({
      req(
        identical(input$bound, visit()),
        input$format %in% names(report_formats)
      )
      preferences[[record()$id]] <- list(
        format = input$format,
        sections = input$sections,
        figures = input$figures,
        focus = input$focus
      )
    })
    observeEvent(input$all, {
      updateCheckboxGroupInput(
        session,
        "sections",
        selected = catalog()$menu$parts
      )
      updateCheckboxGroupInput(
        session,
        "figures",
        selected = catalog()$menu$charts
      )
      updateCheckboxInput(session, "focus", value = FALSE)
    })
    observeEvent(
      input$none,
      updateCheckboxGroupInput(session, "sections", selected = character())
    )
    for (k in c("summary", "visualize", "metrics"))
      local({
        target <- k
        observeEvent(input[[target]], {
          removeModal()
          bslib::nav_select("main_nav", target, session = root)
        })
      })
    key <- reactive({
      opt <- choice()
      if (
        !original$available() ||
          !opt$format %in% names(report_formats) ||
          nzchar(report_tools$reason[[opt$format]])
      )
        return(NULL)
      report_stamp(record(), src(), opt)
    })
    output$scope <- renderUI({
      visit()
      report_scope(src(), choice())
    })
    busy <- reactiveVal(NULL)
    result <- reactiveVal(NULL)
    stage <- reactiveVal("")
    notice <- reactiveVal(NULL)
    folder <- worker <- NULL
    out <- function(name) file.path(folder, name)
    cleanup <- function() {
      if (!is.null(worker) && worker$is_alive()) {
        try(worker$kill_tree(), silent = TRUE)
        if (worker$is_alive()) worker$kill()
        worker$wait(1000)
      }
      worker <<- NULL
      if (
        !is.null(folder) &&
          identical(dirname(folder), tempdir()) &&
          startsWith(basename(folder), "llw-report-")
      )
        unlink(folder, recursive = TRUE)
      folder <<- NULL
    }
    session$onSessionEnded(cleanup)
    signal <- function(job, state, text)
      activity$report(
        "Report",
        list(
          task_id = job$id,
          state = state,
          queued_at = job$started,
          message = text
        ),
        job
      )
    finish <- function(text, status = "complete", product = NULL) {
      job <- isolate(busy())
      if (!is.null(job)) signal(job, status, text)
      busy(NULL)
      if (is.null(product)) cleanup()
      result(product)
      notice(
        if (is.null(product))
          list(text = text, error = status == "error", key = isolate(key()))
      )
      if (
        !is.null(job) &&
          (status != "cancelled" || grepl("cancelled", text, fixed = TRUE))
      )
        original$naming$focus(
          session,
          ns(if (length(product)) "download" else "build")
        )
    }
    observeEvent(input$build, {
      req(
        is.null(busy()),
        is.null(result()),
        identical(input$bound, visit()),
        key()
      )
      x <- record()
      opt <- choice()
      folder <<- tempfile("llw-report-")
      job <- list(
        id = basename(folder),
        started = Sys.time(),
        settings = key(),
        export_name = x$display_name,
        dataset_id = x$id,
        dataset_revision = x$revision,
        visit = visit(),
        format = opt$format,
        filename = paste0(original$naming$prefix(), "report.", opt$format)
      )
      busy(job)
      notice(NULL)
      stage("Collecting the selected results")
      signal(job, "running", stage())
      tryCatch(
        {
          stopifnot(dir.create(folder, mode = "0700"))
          q <- report_capture(x, src(), opt, build, report_tools$version)
          saveRDS(q, out("request.rds"), compress = FALSE)
          worker <<- start_export_worker("report", folder)
          original$naming$focus(session, ns("cancel"))
        },
        error = function(e) {
          message("Report capture: ", conditionMessage(e))
          finish(
            "Could not collect this selection. Reopen the affected view and try again.",
            "error"
          )
        }
      )
    })
    observeEvent(input$cancel, {
      req(busy())
      finish(
        "Report cancelled. You can change the selection and try again.",
        "cancelled"
      )
      original$naming$resume_edit()
    })
    observeEvent(
      input$html,
      updateRadioButtons(session, "format", selected = "html")
    )
    valid <- function(job) identical(job$settings, key())
    observe(
      {
        job <- busy() %||% result()
        req(job)
        binding <- identical(
          input$visit,
          as.character(as.integer(original$visit()))
        ) &&
          !identical(input$bound, input$visit)
        if (!binding && !valid(job)) {
          finish(
            if (
              identical(job$dataset_id, record()$id) &&
                !identical(job$export_name, record()$display_name)
            )
              "Export name changed. Create the report again with the new name." else
              "Selection changed. Create a new report to include these changes.",
            "cancelled"
          )
          return()
        }
        if (is.null(busy())) {
          left <- as.numeric(difftime(job$expires, Sys.time(), units = "secs"))
          if (left <= 0)
            finish("Download expired. Create the report again.") else
            invalidateLater(ceiling(left * 1000), session)
          return()
        }
        if (worker$is_alive()) {
          if (
            as.numeric(difftime(Sys.time(), job$started, units = "secs")) > 180
          ) {
            finish(
              "Rendering took longer than three minutes. Try fewer plots or a shorter report.",
              "error"
            )
            return()
          }
          if (file.exists(out("stage"))) {
            text <- readLines(out("stage"), n = 1, warn = FALSE)
            if (length(text) && nzchar(text)) stage(text)
          }
          invalidateLater(240, session)
          return()
        }
        filename <- out(paste0("report.", job$format))
        if (
          !identical(worker$get_exit_status(), 0L) || !file.exists(filename)
        ) {
          note <- if (file.exists(out("problem")))
            readLines(out("problem"), n = 1, warn = FALSE)
          if (!length(note))
            note <- "The report worker stopped. Try fewer sections."
          message("Failed report stage: ", stage())
          finish(note, "error")
          return()
        }
        worker <<- NULL
        unlink(
          setdiff(
            list.files(
              folder,
              full.names = TRUE,
              all.files = TRUE,
              no.. = TRUE
            ),
            filename
          ),
          recursive = TRUE
        )
        job$path <- filename
        job$size <- format(
          structure(file.size(filename), class = "object_size"),
          units = "auto"
        )
        job$expires <- Sys.time() + 900
        finish("Report ready.", product = job)
      },
      priority = 70
    )
    {
      output$stage <- renderText(stage())
      displayed <- reactiveVal(NULL)
      observe(
        {
          visit()
          req(identical(root$input[["m13-route"]], "report"))
          displayed(key())
        },
        priority = 85
      )
    }
    output$action <- renderUI({
      n <- visit()
      req(identical(input$bound, n))
      fmt <- req(input$format)
      req(fmt %in% names(report_formats))
      kind <- report_formats[[fmt]]
      opt <- choice()
      item <- result()
      reason <- report_tools$reason[[fmt]]
      note <- notice()
      if (!is.null(note) && !identical(note$key, displayed())) note <- NULL
      fallback <- if (fmt != "html" && !nzchar(report_tools$reason[["html"]]))
        actionLink(ns("html"), "Switch to HTML")
      bar <- function(...) tags$div(class = "s8-bar", `data-m13-visit` = n, ...)
      if (nzchar(reason))
        return(bar(tags$span(class = "m13-warn", reason), fallback))
      if (!length(opt$sections)) return(bar("Choose at least one section."))
      if ("plots" %in% opt$sections && !length(opt$figures))
        return(bar("Select a plot or clear Plots."))
      if (is.null(displayed()))
        return(bar("Reopen Save & export to refresh this selection."))
      if (length(busy()))
        return(bar(
          tags$span(class = "spinner-border spinner-border-sm"),
          textOutput(ns("stage"), inline = TRUE),
          actionButton(ns("cancel"), "Cancel")
        ))
      if (length(item) && identical(item$settings, displayed()))
        return(bar(
          downloadButton(
            ns("download"),
            paste("Download", kind),
            class = "btn-primary"
          ),
          tags$span(
            class = "s8-text",
            item$size,
            " \u00b7 Available here for 15 minutes"
          )
        ))
      bar(
        start_button(
          ns("build"),
          paste("Create", kind, "report"),
          "file-lines"
        ),
        if (length(note))
          tags$span(
            class = "s8-text",
            note$text,
            if (note$error) tagList(" ", fallback)
          ) else
          tags$span(
            class = "s8-text",
            length(opt$sections),
            if (length(opt$sections) == 1) " section" else " sections",
            if (length(opt$figures))
              paste0(
                " \u00b7 ",
                length(opt$figures),
                if (length(opt$figures) == 1) " plot" else " plots"
              )
          )
      )
    })
    ready <- function() {
      item <- req(result())
      req(
        identical(input$bound, visit()),
        valid(item),
        Sys.time() < item$expires,
        file.exists(item$path)
      )
      item
    }
    output$download <- downloadHandler(
      filename = function() ready()$filename,
      content = function(file) {
        stopifnot(file.copy(ready()$path, file, overwrite = TRUE))
      }
    )
  })
}

report_capabilities <- function(
  quarto = unname(Sys.which("quarto")),
  run = processx::run
) {
  missing <- c(
    "knitr",
    "gt",
    "rmarkdown",
    "jsonlite",
    "htmltools",
    "tidyselect",
    "ragg",
    "ggplot2"
  )
  missing <- missing[!vapply(missing, requireNamespace, TRUE, quietly = TRUE)]
  fail <- function(text)
    list(reason = setNames(rep(text, 3), names(report_formats)))
  if (!nzchar(quarto))
    return(fail(
      "Quarto is missing on this server. You can still download editable sources in R & Quarto."
    ))
  if (length(missing))
    return(fail(paste(
      "The report runtime needs",
      paste(missing, collapse = ", ")
    )))
  root <- tempfile("report-check-")
  stopifnot(dir.create(root, mode = "0700"))
  on.exit(unlink(root, recursive = TRUE))
  call <- function(...)
    tryCatch(
      run(
        quarto,
        c(...),
        wd = root,
        env = report_env(root),
        timeout = 12000
      )$stdout,
      error = function(e) NULL
    )
  version <- call("--version")
  modes <- call("pandoc", "--list-output-formats")
  if (!length(version) || !length(modes))
    return(fail(
      "Quarto or its Pandoc converter could not start on this server."
    ))
  formats <- strsplit(trimws(modes), "[[:space:]]+")[[1]]
  reason <- setNames(rep("", 3L), names(report_formats))
  if (!"html" %in% formats)
    reason["html"] <- "This Quarto installation lacks the Pandoc HTML writer."
  if (!"docx" %in% formats)
    reason[
      "docx"
    ] <- "This Quarto installation lacks the Pandoc Word writer. Choose HTML."
  writeLines("LightLogWeb", file.path(root, "check.typ"))
  if (!"typst" %in% formats)
    reason[
      "pdf"
    ] <- "PDF needs the Pandoc Typst writer. It is missing on this server. Choose HTML or Word." else if (
    is.null(call("typst", "--version"))
  )
    reason[
      "pdf"
    ] <- "PDF requires Quarto\u2019s Typst engine. It is unavailable here. Choose HTML or Word." else if (
    is.null(call("typst", "compile", "check.typ", "check.pdf")) ||
      !file.exists(file.path(root, "check.pdf"))
  )
    reason[
      "pdf"
    ] <- "Typst could not compile a test PDF on this server. Choose HTML or Word."
  list(reason = reason, quarto = quarto, version = trimws(version))
}

report_env <- function(root) {
  home <- file.path(root, "render-home")
  if (!dir.exists(home)) stopifnot(dir.create(home, mode = "0700"))
  local <- "http://127.0.0.1:1"
  c(
    "current",
    HOME = home,
    TMPDIR = home,
    XDG_CACHE_HOME = home,
    R_USER_CACHE_DIR = home,
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
    R_LIBS_USER = home,
    R_PROFILE_USER = "/dev/null",
    R_ENVIRON_USER = "/dev/null",
    R_MAX_VSIZE = "2048M",
    QUARTO_R = R.home("bin"),
    http_proxy = local,
    https_proxy = local,
    HTTP_PROXY = local,
    HTTPS_PROXY = local
  )
}

report_data <- function(q, work) {
  z <- rcoverage(q)
  sections <- list()
  for (key in q$options$sections) {
    sections[[key]] <- switch(
      key,
      summary = rsummary(q),
      metrics = rmetrics(q),
      dashboard = rdashboard(q, z),
      quality = rquality(q, z),
      plots = rfigures(q, z, work),
      preparation = list(rblock(
        "Applied steps",
        paste0(rn(q$original), " source rows to ", rn(q$n), " prepared rows."),
        if (length(q$steps)) trimws(q$steps) else
          "No enabled preparation steps.",
        if (q$implicit)
          paste(rn(q$implicit), "rows carry the gap-expansion flag.")
      )),
      grouping = list(rblock(
        "Prepared time series",
        q$group$detail,
        if (length(q$group$columns))
          paste("Categories \u00b7", paste(q$group$columns, collapse = ", ")),
        if (q$group$legacy) "This saved analysis keeps files separate.",
        if (!q$group$date)
          "Daily calculations use local dates within the selected groups."
      )),
      provenance = {
        o <- q$origin
        list(rblock(
          switch(
            o$type,
            raw_upload = "Uploaded files",
            glc_import = "GLC package",
            if (length(o$repository)) "GLC package" else gsub("_", " ", o$type)
          ),
          rjoin(
            o$repository,
            if (length(o$schema)) paste("Schema", o$schema),
            if (length(o$selected)) paste(o$selected, "datasets")
          ),
          if (length(o$revision)) paste("Revision", o$revision),
          rjoin(
            if (o$files) paste(o$files, if (o$files == 1L) "file" else "files"),
            o$zone
          ),
          paste("Applied metadata revision", o$overlay)
        ))
      },
      metadata = {
        d <- q$dictionary
        t <- if (nrow(d))
          data.frame(
            Variable = d$variable,
            Label = d$label,
            Unit = d$unit,
            Source = ifelse(
              d$label_source == d$unit_source,
              d$label_source,
              paste(d$label_source, d$unit_source, sep = " / ")
            )
          )
        list(rblock(
          "Prepared variables",
          "Source gives the label and unit origins in that order. Applied edits leave the source metadata intact.",
          table = t
        ))
      },
      session = list(rblock(
        "Analysis environment",
        table = data.frame(
          Component = names(q$versions),
          Version = unlist(q$versions, use.names = FALSE)
        )
      ))
    )
  }
  list(
    format = q$options$format,
    name = q$name,
    extent = rjoin(
      paste("Dataset \u00b7 Applied revision", q$revision),
      paste(
        rn(q$participants),
        if (isTRUE(q$environment))
          "recordings (personal and environmental)" else if (
          q$participants == 1L
        )
          "participant" else "participants"
      ),
      paste(rn(q$n), "prepared rows"),
      paste(q$start, "to", q$end),
      q$zone
    ),
    sections = sections,
    labels = report_parts[names(sections)]
  )
}

report_capture <- function(x, src, opt, build, version) {
  a <- src$info$snapshot
  d <- a$prepared_data
  r <- opt$sections
  has <- function(id) id %in% r
  focus <- src$info$focus
  meta <- dashboard_variable_metadata(x, focus)
  m <- x$source_manifest
  q <- list(
    options = opt,
    name = x$display_name,
    revision = x$revision,
    zone = a$display_timezone,
    participants = length(a$participants),
    environment = isTRUE(src$environment),
    n = nrow(d),
    start = as.character(a$date_start),
    end = as.character(a$date_end),
    threshold = summary_coverage_minimum(x),
    focus = focus,
    label = meta$label,
    unit = metadata_display_unit(meta$unit)
  )
  if (has("session"))
    q$versions <- c(
      project_versions()[setdiff(names(project_versions()), "engine")],
      list(
        build = build,
        knitr = as.character(packageVersion("knitr")),
        gt = as.character(packageVersion("gt")),
        Quarto = version
      )
    )
  if (has("provenance")) {
    h <- m$details
    q$origin <- list(
      type = m$source_type,
      files = length(m$original_filenames),
      zone = m$source_timezone,
      repository = h$repository,
      revision = h$resolved_revision,
      schema = h$schema_version,
      selected = if (is.data.frame(h$actual_input_membership))
        length(unique(h$actual_input_membership$dataset_id)),
      overlay = x$metadata_bundle$overlay$revision
    )
  }
  if (has("metadata")) {
    keys <- setdiff(
      names(d),
      c(
        "Datetime",
        preparation_identity_columns(d),
        append_provenance_columns()
      )
    )
    keys <- keys[!startsWith(keys, ".llw_group_")]
    q$dictionary <- file_dictionary(
      x,
      as.data.frame(lapply(d[keys], function(y) y[0]), check.names = FALSE)
    )
    q$overlay <- x$metadata_bundle$overlay$revision
  }
  if (has("preparation")) {
    steps <- Filter(function(s) isTRUE(s$enabled), x$recipe$steps)
    q$steps <- vapply(
      seq_along(steps),
      function(i) preparation_step_label(steps[[i]], i),
      ""
    )
    if (identical(x$analysis_settings$timeline, "participant"))
      q$steps <- gsub(
        "within recording",
        "within each active group",
        q$steps,
        fixed = TRUE
      )
    q$original <- nrow(a$raw_data)
    q$implicit <- sum(d[["is.implicit"]] %in% TRUE)
  }
  if (has("grouping")) {
    g <- grouping_applied_spec(x)
    q$group <- list(
      detail = group_text(g),
      columns = g$other$category$columns %||% g$other$category$variable,
      zone = g$timezone,
      date = "local_date" %in% g$keys,
      legacy = !identical(x$analysis_settings$timeline, "participant")
    )
  }
  if (has("quality") || has("dashboard") || "coverage" %in% opt$figures) {
    if (src$valid) q$cv <- src$info$coverage
    q$missing <- sum(is.na(d[[focus]]))
  }
  if (has("summary")) q$summary <- src$summary$make()
  if (has("metrics")) {
    item <- src$metrics$make()
    rows <- item$rows
    if (any(rows$metric == "ema")) {
      all <- src$metrics$series_available
      stopifnot(length(all) == nrow(rows))
      rows$has_series <- all
    }
    if (!identical(src$policy$person, "all"))
      rows <- rows[
        rows$person == src$policy$person | !rows$by_person,
        ,
        drop = FALSE
      ]
    item$rows <- rows
    q$metrics <- c(item, src$policy)
  }
  if (has("plots"))
    q$plots <- lapply(
      src$figures[setdiff(opt$figures, "coverage")],
      function(p) p$make()$plot
    )
  q
}

report_catalog <- function(src) {
  parts <- names(report_parts)
  if (length(src$summary$issue)) parts <- setdiff(parts, "summary")
  if (length(src$metrics$issue)) parts <- setdiff(parts, "metrics")
  if (!length(src$figures)) parts <- setdiff(parts, "plots")
  list(
    parts = parts,
    charts = names(src$figures),
    focus = src$metrics$focused,
    over_limit = NROW(src$info$snapshot$prepared_data) >
      visualization_row_limit()
  )
}

report_formats <- c(html = "HTML", pdf = "PDF", docx = "Word")

report_options <- function(input) {
  r <- intersect(names(report_parts), as.character(input$sections))
  list(
    format = as.character(input$format)[1],
    sections = r,
    focus = "metrics" %in% r && isTRUE(input$focus),
    figures = if ("plots" %in% r)
      intersect(
        c("coverage", "summary", "visualize", "metrics"),
        input$figures
      ) else character()
  )
}

report_panel <- function(ns, catalog, previous) {
  choices <- catalog$parts
  sections <- if (is.null(previous))
    intersect(c("dashboard", "summary", "metrics", "plots"), choices) else
    intersect(previous$sections, choices)
  figures <- catalog$charts
  picked <- if (is.null(previous))
    intersect(figures, c("coverage", "summary")) else
    intersect(figures, previous$figures)
  keys <- c(
    coverage = "Daily coverage",
    summary = "Summary distribution",
    visualize = "Visualize",
    metrics = "Metrics chart"
  )
  tagList(
    tags$div(
      class = "s8-format",
      radioButtons(
        ns("format"),
        "Format",
        setNames(names(report_formats), report_formats),
        selected = previous$format %||% "html",
        inline = TRUE
      )
    ),
    tags$div(
      class = "s8-pick",
      tags$div(
        class = "s8-heading",
        tags$strong("Include in report"),
        tags$span(
          actionLink(ns("all"), "All available"),
          " \u00b7 ",
          actionLink(ns("none"), "Clear")
        )
      ),
      checkboxGroupInput(
        ns("sections"),
        NULL,
        setNames(choices, report_parts[choices]),
        selected = sections
      ),
      if (length(catalog$focus))
        conditionalPanel(
          "input.sections && input.sections.indexOf('metrics') >= 0",
          ns = ns,
          checkboxInput(
            ns("focus"),
            paste(
              "Only focused cards in Metrics",
              paste(catalog$focus, collapse = ", ")
            ),
            isTRUE(previous$focus)
          )
        ),
      if (length(figures))
        conditionalPanel(
          "input.sections && input.sections.indexOf('plots') >= 0",
          ns = ns,
          tags$div(
            class = "s8-fig",
            checkboxGroupInput(
              ns("figures"),
              "Which plots?",
              setNames(figures, keys[figures]),
              selected = picked
            )
          )
        )
    ),
    tags$div(
      class = "s8-help",
      if (!"summary" %in% choices)
        tagList(
          actionLink(ns("summary"), "Open Summary"),
          " to include its selection. "
        ),
      if (
        !"metrics" %in%
          choices
      )
        tagList(
          actionLink(ns("metrics"), "Calculate in Metrics"),
          " to include current results. "
        ),
      if (
        !"visualize" %in%
          figures &&
          catalog$over_limit
      )
        paste(
          "Visualize is unavailable above",
          count_text(visualization_row_limit()),
          "prepared rows."
        ) else if (!"visualize" %in% figures)
        tagList(
          actionLink(ns("visualize"), "Open Visualize"),
          " to add its plot."
        )
    )
  )
}

report_scope <- function(src, choice) {
  if (
    "summary" %in%
      choice$sections &&
      "summary" %in% choice$figures &&
      !length(src$summary$issue) &&
      length(src$summary$description)
  ) {
    title <- paste0(src$summary$description, " \u00b7 ")
    caption <- src$figures$summary$description
    if (length(caption) && isTRUE(startsWith(caption, title)))
      src$figures$summary$description <- substring(caption, nchar(title) + 1L)
  }
  original_report_scope(src, choice)
}

report_sources <- function(
  x,
  views,
  metrics,
  summarized,
  visualized,
  dashboard,
  root
) {
  info <- tryCatch(dashboard$report_view(), error = function(e) NULL)
  if (
    is.null(info) || !identical(file_stamp(x), file_stamp(info$snapshot$record))
  )
    return(list(issue = "Wait for Dashboard to finish updating this dataset."))
  environment_sample <- identical(
    x$source_manifest$source_type,
    "package_sample"
  ) &&
    identical(x$source_manifest$details$object, "sample.data.environment")
  known <- views()
  for (key in c("summary", "visualize")) {
    if (is.null(known[[key]]$settings)) next
    live <- tryCatch(
      if (key == "summary") summarized$snapshot() else visualized$snapshot(),
      error = function(e) NULL
    )
    if (!is.null(live$settings))
      known[[key]]$settings$pixels <- live$settings$pixels
  }
  capture <- function(kind, from = kind)
    tryCatch(
      file_capture(
        x,
        kind,
        from,
        function() known,
        metrics,
        summarized,
        visualized,
        dashboard
      ),
      error = function(e)
        list(issue = "Reopen the view to refresh its results.")
    )
  sm <- capture("summary")
  if (!length(sm$issue)) {
    sm$scope <- sub(
      " participants",
      " participants selected",
      sm$scope,
      fixed = TRUE
    )
    if (environment_sample) {
      sm$scope <- sub(
        " participants selected",
        " recordings selected",
        sm$scope,
        fixed = TRUE
      )
      sm$scope <- sub(
        " participant-days included",
        " recording-days included",
        sm$scope,
        fixed = TRUE
      )
      sm$scope <- sub(
        "Equal participants",
        "Equal recordings",
        sm$scope,
        fixed = TRUE
      )
    }
  }
  cards <- capture("metrics")
  panel <- metrics$panels()[[x$id]]
  policy <- NULL
  if (is.null(cards$issue)) {
    ns <- shiny::NS((shiny::NS("metrics"))(panel$id))
    who <- root$input[[ns("view")]]
    if (!length(who) || !who %in% panel$last()$ids) who <- "all"
    if (who != "all") {
      r <- panel$last()$results
      r <- r[r$person == who | !r$by_person, , drop = FALSE]
      s <- known$metrics$settings
      cards$description <- file_card_count(r, s)
      if (length(cards$focused))
        cards$focus_description <- file_card_count(
          r[r$instance %in% s$focus, , drop = FALSE],
          s,
          cards$focused
        )
    }
    series <- panel$last()$results
    people <- unique(series$person[series$by_person])
    policy <- list(
      person = who,
      people = people,
      environment = environment_sample,
      pooled = any(!panel$last()$results$by_person),
      by_day = identical(root$input[[ns("mean_weight")]], "days"),
      complete = isTRUE(root$input[[ns("complete_means")]])
    )
  }
  if (length(policy) && any(panel$last()$results$metric == "ema"))
    cards$series_available <- lengths(panel$last()$results$related) > 0
  cv <- info$coverage
  valid <- NROW(cv) > 0 &&
    identical(unique(as.character(cv[["Focus variable"]])), info$focus)
  pictures <- list()
  if (valid && any(is.finite(cv[["Focus coverage (%)"]])))
    pictures$coverage <- list(
      description = "Dashboard \u00b7 Daily coverage",
      token = info$focus
    )
  for (i in c("summary", "visualize", "metrics")) {
    if (is.null(known[[i]]$settings) || (i == "metrics" && length(cards$issue)))
      next
    p <- capture("plot", i)
    if (!length(p$issue)) pictures[[i]] <- p
  }
  list(
    info = info,
    environment = environment_sample,
    valid = valid,
    summary = sm,
    metrics = cards,
    figures = pictures,
    policy = policy
  )
}

report_stamp <- function(x, sources, opt) {
  if (length(sources$issue) || is.null(x) || !length(opt$sections)) return(NULL)
  r <- opt$sections
  token <- list(file_stamp(x), opt)
  if (any(c("dashboard", "quality", "metadata") %in% r))
    token$measurement <- sources$info$focus
  if ("summary" %in% r) {
    if (length(sources$summary$issue)) return(NULL)
    token$summary <- sources$summary$token
    token$summary[[3L]]$settings$pixels <- NULL
  }
  if ("metrics" %in% r) {
    if (
      length(sources$metrics$issue) ||
        (opt$focus && !length(sources$metrics$focused))
    )
      return(NULL)
    token$metrics <- list(sources$metrics$token, sources$policy)
  }
  if ("plots" %in% r) {
    if (!length(opt$figures) || !all(opt$figures %in% names(sources$figures)))
      return(NULL)
    token$figures <- lapply(sources$figures[opt$figures], function(z) {
      t <- z$token
      if (is.list(t) && length(t) >= 3L && is.list(t[[3]]))
        t[[3]]$settings$pixels <- NULL
      t
    })
  }
  token
}

rblock <- function(title, ..., table = NULL, figure = NULL)
  list(title = title, text = c(...), table = table, figure = figure)

rcoverage <- function(q) {
  cv <- q$cv
  if (!NROW(cv)) return(NULL)
  absent <- cv$Status %in% channel_absence
  gaps <- attr(cv, "gap_counts")
  cv <- cv[!absent, , drop = FALSE]
  p <- cv[["Focus coverage (%)"]]
  ok <- is.finite(p)
  pass <- ok & p > 0 & p >= q$threshold
  list(
    cv = cv,
    pass = pass,
    known = ok,
    p = p,
    gaps = gaps,
    absent = sum(absent),
    label = rjoin(q$label, q$unit),
    line = paste0(
      rn(sum(pass)),
      " of ",
      rn(length(p)),
      if (isTRUE(q$environment)) " recording-days met the " else
        " participant-days met the ",
      q$threshold,
      "% minimum with observed readings."
    ),
    note = rjoin(
      if (any(!ok)) paste(rn(sum(!ok)), "with unknown coverage"),
      if (any(absent)) paste(rn(sum(absent)), "without this channel left out")
    )
  )
}

rdashboard <- function(q, z) {
  if (is.null(z))
    return(list(rblock(
      q$label,
      "Daily coverage is unavailable for this measurement."
    )))
  participants <- unique(z$cv$Id)
  t <- if (length(participants)) {
    bind_rows(lapply(participants, function(id) {
      take <- z$cv$Id == id
      data.frame(
        Participant = as.character(id),
        Met = sum(z$pass[take]),
        Below = sum(
          z$known[take] &
            !z$pass[take]
        ),
        Unknown = sum(!z$known[take]),
        Days = sum(take)
      )
    }))
  }
  if (isTRUE(q$environment) && NROW(t)) names(t)[1] <- "Series"
  list(rblock(
    z$label,
    z$line,
    z$note,
    "Counts use full local days for the whole dataset. Summary and Metrics apply their own selections.",
    table = t
  ))
}

report_parts <- c(
  summary = "Summary",
  metrics = "Metrics",
  plots = "Plots",
  dashboard = "Dashboard",
  quality = "Quality",
  preparation = "Preparation",
  grouping = "Grouping",
  provenance = "Provenance",
  metadata = "Metadata",
  session = "Session"
)

rfigures <- function(q, z, work) {
  lapply(q$options$figures, function(k) {
    filename <- paste0(k, ".png")
    path <- file.path(work, filename)
    if (k == "coverage") {
      d <- ranked_coverage(z$cv, q$threshold)
      stopifnot(nrow(d) > 0)
      g <- daily_coverage_plot(d, q$threshold, isTRUE(q$environment))
      ggplot2::ggsave(
        path,
        g,
        width = 8,
        height = 4,
        dpi = 150,
        device = ragg::agg_png
      )
      return(rblock(
        paste("Daily coverage \u00b7", z$label),
        z$line,
        z$note,
        figure = filename
      ))
    }
    p <- q$plots[[k]]
    plot_file(
      p,
      list(format = "png", size = "standard", dpi = 150L),
      path,
      q$revision
    )
    block <- rblock(
      switch(
        k,
        summary = "Summary distribution",
        visualize = "Visualize",
        metrics = "Metrics chart"
      ),
      if (k == "visualize") day_comparison(p),
      figure = filename
    )
    block$alt <- rjoin(p$caption$title, p$caption$scope)
    block
  })
}

rjoin <- function(...)
  paste(
    Filter(function(v) length(v) && !is.na(v) && nzchar(v), list(...)),
    collapse = " \u00b7 "
  )

rmetrics <- function(q) {
  m <- q$metrics
  s <- m$settings
  rows <- m$rows
  ids <- card_numbers(s$cards$instance)
  if (q$options$focus) rows <- rows[rows$instance %in% s$focus, , drop = FALSE]
  if (!nrow(rows))
    return(list(rblock(
      "Selected cards",
      "No results for the selected participant and focus."
    )))
  stopifnot(all(rows$instance %in% names(ids)))
  daily <- any(rows$by_person & rows$daily)
  note <- rjoin(
    s$timezone,
    coverage_rule(s$minimum, rows$metric),
    if (daily)
      if (m$by_day) "Equal daily results" else if (isTRUE(m$environment))
        "Equal recordings" else "Equal participants",
    if (daily && m$complete && !all(rows$metric %in% response_metrics)) "Partial days omitted from means",
    if (any(rows$metric %in% response_metrics & rows$across_days)) "Response history continues across days until a gap or group change",
    if (any(rows$metric %in% response_metrics & !rows$across_days)) paste("Restart at midnight", paste(unique(rows$instance[rows$metric %in% response_metrics & !rows$across_days]), collapse = ", "), sep = " \u00b7 "),
    if (any(rows$metric == "nvrc" & rows$field != "peak")) "Reference date excluded from comparisons",
    if (any(rows$by_person & !rows$daily))
      "Across days, each contributing participant counts once"
  )
  omitted <- if (length(s$excluded))
    paste0(
      "Excluded for irregular sampling \u00b7 ",
      paste(s$excluded, collapse = ", ")
    )
  parts <- list(rblock(
    if (q$options$focus) "Focused cards" else "Calculated cards",
    note,
    if (
      length(m$person) &&
        m$person != "all"
    )
      rjoin(
        paste("Selected", m$person),
        if (any(!rows$by_person)) "Pooled results keep all participants"
      ),
    if (isTRUE(m$environment) && m$person == "all")
      "This example includes both personal and environmental measurements.",
    omitted,
    if (length(s$intervals))
      paste(
        "Sampling \u00b7",
        paste(
          metric_interval_label(sort(unique(unlist(s$intervals)))),
          collapse = ", "
        )
      )
  ))
  sets <- list()
  scope <- table_group(rows)
  for (sid in unique(scope)) {
    section <- rows[scope == sid, , drop = FALSE]
    if (
      length(unique(section$stratum)) > 1L &&
        section$daily[1] &&
        section$by_person[1] &&
        !anyDuplicated(section[c("person", "instance", "date")])
    ) {
      whole <- section
      whole$stratum <- "Overall"
      sets[[length(sets) + 1L]] <- whole
    }
    for (stratum in unique(section$stratum))
      sets[[length(sets) + 1L]] <- section[
        section$stratum == stratum,
        ,
        drop = FALSE
      ]
  }
  for (group in sets) {
    name <- rjoin(
      group$measurement[1],
      group$grouping[1],
      display_stratum(group),
      if (
        all(group$by_person) &&
          length(unique(group$person)) == 1L
      )
        group$person[1]
    )
    blocks <- lapply(intersect(names(ids), group$instance), function(i) {
      d <- group[group$instance == i, , drop = FALSE]
      bins <- if (!d$by_person[1] && nrow(d) > 1)
        split(
          seq_len(nrow(d)),
          factor(d$group_key, levels = unique(d$group_key))
        ) else list(seq_len(nrow(d)))
      bind_rows(lapply(
        bins,
        function(ix) rmetric(d[ix, , drop = FALSE], ids[[i]], m)
      ))
    })
    item <- rblock(name, table = bind_rows(blocks))
    item$notes <- result_reasons(group, ids)
    parts[[length(parts) + 1L]] <- item
  }
  parts
}

rn <- function(x)
  if (!length(x) || anyNA(x)) "Unknown" else
    format(x, big.mark = ",", trim = TRUE, scientific = FALSE)

rquality <- function(q, z) {
  text <- paste0(
    rn(q$missing),
    " of ",
    rn(q$n),
    " prepared rows have no ",
    q$focus,
    " value."
  )
  if (is.null(z))
    return(list(rblock(q$label, text, "Daily slot counts are unavailable.")))
  count <- function(field) rn(sum(z$cv[[field]]))
  t <- rfields(
    c(
      "Expected slots",
      "Observed readings",
      "Timestamp present, value missing",
      "Timestamp absent",
      "Irregular timestamps",
      "Duplicate rows"
    ),
    vapply(
      c(
        "Expected epochs",
        "Observed focus epochs",
        "Explicit missing focus epochs",
        "Implicit gap epochs",
        "Irregular timestamps",
        "Duplicate rows"
      ),
      count,
      "",
      USE.NAMES = FALSE
    )
  )
  list(rblock(
    paste("Coverage for", z$label),
    text,
    "Slot counts use full local days. Adding a timestamp keeps the measurement missing.",
    if (length(z$gaps) == 2L && !z$absent)
      paste0(
        "Absent timestamps \u00b7 ",
        rn(z$gaps[["internal"]]),
        " within the span and ",
        rn(z$gaps[["edges"]]),
        " outside it."
      ),
    z$note,
    table = t
  ))
}

rsummary <- function(q) {
  v <- q$summary$summary
  s <- q$summary$settings
  p <- summary_caption(v, s)
  p$scope <- sub(
    " participants",
    " participants selected",
    p$scope,
    fixed = TRUE
  )
  contributing <- length(unique(v$days$Id[v$days$status %in% "Included"]))
  people <- length(unique(v$days$Id))
  t <- summary_display(v)
  if (all(c("Recorded h", "Notes") %in% names(t))) {
    t[["Recorded h"]] <- NULL
    if (!any(nzchar(t$Notes))) t$Notes <- NULL
  }
  w <- switch(
    summary_weight(v),
    `Equal days` = "Each included daily result has equal weight.",
    `Equal groups` = "Each contributing group mean has equal weight.",
    "Each contributing participant\u2019s mean has equal weight."
  )
  if (isTRUE(q$environment)) {
    p$scope <- gsub("participants", "recordings", p$scope, fixed = TRUE)
    p$scope <- gsub("participant-days", "recording-days", p$scope, fixed = TRUE)
    names(t)[names(t) == "People"] <- "Series"
    w <- sub("participant\u2019s", "recording\u2019s", w, fixed = TRUE)
  }
  list(rblock(
    p$title,
    p$scope,
    paste0(
      v$zone,
      " \u00b7 ",
      s$minimum_coverage_percent,
      "% daily minimum. ",
      w
    ),
    "Summary counts dates with prepared rows in this selection.",
    if (contributing < people)
      paste(
        contributing,
        "of",
        people,
        if (isTRUE(q$environment)) "recordings" else "participants",
        "had at least one included day."
      ),
    if (v$overall$unmapped > 0)
      "Days without this measurement in the source are outside the denominator.",
    table = t
  ))
}

original_report_scope <- function(src, choice) {
  if (length(src$issue)) return(NULL)
  r <- choice$sections
  tagList(
    tags$div(
      class = "s8-scope",
      if ("summary" %in% r && !length(src$summary$issue))
        tags$div(
          tags$strong("Summary \u00b7 "),
          src$summary$description,
          " \u00b7 ",
          src$summary$scope
        ),
      if (
        "metrics" %in%
          r &&
          !length(src$metrics$issue)
      )
        tags$div(
          tags$strong("Metrics \u00b7 "),
          if (choice$focus) src$metrics$focus_description else
            src$metrics$description,
          if (!identical(src$policy$person, "all"))
            paste0(
              " \u00b7 ",
              src$policy$person,
              if (isTRUE(src$policy$pooled))
                " \u00b7 Pooled groups keep all participants"
            ) else if (length(src$policy$people) == 1L)
            paste0(" \u00b7 ", src$policy$people) else if (
            isTRUE(src$policy$environment)
          )
            " \u00b7 Both recordings" else if (length(src$policy$people) > 1L)
            paste0(
              " \u00b7 ",
              length(src$policy$people),
              " participants in calculation"
            ) else " \u00b7 All calculated groups",
          if (isTRUE(src$policy$by_day)) " \u00b7 Equal daily results" else if (
            isTRUE(src$policy$environment)
          )
            " \u00b7 Equal recordings" else " \u00b7 Equal participants",
          if (isTRUE(src$policy$complete)) " \u00b7 Complete means"
        ),
      if (
        "coverage" %in%
          choice$figures ||
          any(
            c("quality", "dashboard") %in%
              r
          )
      )
        tags$div(
          tags$strong("Coverage \u00b7 "),
          src$info$focus,
          if (isTRUE(src$environment)) " \u00b7 Both recordings" else
            " \u00b7 All participants"
        ),
      lapply(
        setdiff(choice$figures, "coverage"),
        function(k)
          tags$div(
            tags$strong(
              if (k == "visualize") "Visualize \u00b7 " else
                paste0(report_parts[[k]], " plot \u00b7 ")
            ),
            src$figures[[k]]$description
          )
      )
    ),
    if (length(r))
      tags$p(
        class = "m13-muted",
        icon("lock"),
        " Check labels, dates, locations and participant IDs before sharing. Raw files and code stay out."
      )
  )
}

day_comparison <- function(p) {
  s <- p$settings
  if (identical(s$view, "overview")) {
    return(paste(
      "Each line spans the first and last prepared timestamps of one recording.",
      "Gaps include explicit gap rows and absent timestamps on a regular clock.",
      "Short gaps appear as ticks. A recording gap is different from a missing value at an existing timestamp."
    ))
  }
  if (identical(s$view, "typical")) {
    whole <- isTRUE(s$whole_day)
    row <- typical_row(p$data, if (!whole) s$start_seconds)
    when <- if (whole) "For the whole day" else paste("At", visualization_clock(s$start_seconds))
    return(paste(
      typical_description(s$typical),
      if (whole) "The whole-day result uses the median of each recording's available readings per local date.",
      if (row$n > 0) paste(when, "the", tolower(typical_line(s$typical)), "is",
        paste0(typical_number(row$estimate), " ", s$unit, ".")) else
        if (whole) "No dates qualified." else "No eligible value contributed at the selected time.",
      paste0(typical_rule(s$typical), ". ", typical_spread(s$typical), "."),
      if (row$n > 0) paste0(typical_counts(row, s$typical$by), " contributed."),
      if (row$n %in% 1:2 && (s$typical$half || s$typical$wide))
        paste0("Bands need at least 3 ", typical_unit(s$typical), ".")
    ))
  }
  if (!identical(s$view, "day") || identical(s$comparison, "none")) return(NULL)
  value <- function(x) format(signif(x, 4), trim = TRUE, big.mark = ",")
  if (isTRUE(s$whole_day)) {
    if (is.null(p$data$direct)) return(
      if (nrow(p$data$reference))
        "The table pools comparison readings for the whole day. The dashed marks use complete intervals only." else
        "No complete intervals contributed to the dashed reference."
    )
    peer <- visualization_stats(p$data$direct)
    if (!peer$n) return("The comparison date has no observed readings.")
    return(paste("The comparison date averaged", value(peer$mean), s$unit, "across the whole day."))
  }
  if (!is.null(p$data$direct)) {
    peer <- inspect_interval(p$data$direct, s$start_seconds, s$bin_seconds)
    if (!peer$n)
      return(
        "The comparison date has no observed readings in the highlighted interval."
      )
    return(paste(
      "The comparison date averaged",
      value(peer$mean),
      s$unit,
      "in the highlighted interval."
    ))
  }
  ref <- p$data$reference
  at <- ref[ref$bin == s$start_seconds, , drop = FALSE]
  if (!nrow(at))
    return(
      "No complete interval contributed to the dashed reference at the highlighted time."
    )
  paste(
    "The dashed reference for the highlighted interval is",
    value(at$level),
    s$unit,
    "from",
    at$recordings,
    "series and",
    at$dates,
    "complete",
    if (at$dates == 1) "day interval." else "day intervals."
  )
}

display_stratum <- function(group) {
  label <- group$stratum[1]
  key <- group$group.category[1]
  if (!length(key) || is.na(key) || !nzchar(label)) return(label)
  key <- as.character(key)
  if (startsWith(key, "\"") && endsWith(key, "\"")) {
    decoded <- tryCatch(
      jsonlite::fromJSON(paste0("[", key, "]")),
      error = function(e) NULL
    )
    if (is.character(decoded) && length(decoded) == 1L && nzchar(decoded)) {
      if (identical(label, paste("Categories \u00b7", key))) return(decoded)
      label <- sub(key, decoded, label, fixed = TRUE)
    }
  }
  label
}

result_reasons <- function(group, ids) {
  keys <- intersect(names(ids), group$instance)
  details <- vapply(
    keys,
    function(id) {
      d <- group[group$instance == id, , drop = FALSE]
      if (all(d$metric == "ema")) return("")
      r <- d$reason[!is.finite(d$value)]
      r[is.na(r) | r == ""] <- "No result"
      r[startsWith(r, "Needs a complete day.")] <- "Complete day required"
      r[startsWith(
        r,
        "Check timestamps and the sampling interval in Prepare."
      )] <- "Timestamp, sampling or 24-hour day check failed"
      r[r == "No usable readings for this measurement."] <- "No usable readings"
      r[r == channel_absence] <- "Channel absent (outside denominator)"
      r <- sub("[.]$", "", r)
      counts <- sort(table(r), decreasing = TRUE)
      reason <- if (length(counts))
        paste(
          paste(as.integer(counts), names(counts), sep = " \u00d7 "),
          collapse = ", "
        )
      warnings <- unique(d$diagnostic[
        !is.na(d$diagnostic) & nzchar(d$diagnostic)
      ])
      rjoin(reason, if (length(warnings)) paste(warnings, collapse = " "))
    },
    ""
  )
  vapply(
    unique(details[nzchar(details)]),
    function(note)
      paste0(
        if (length(details) > 2L && all(details == note)) "All cards" else
          paste(ids[keys[details == note]], collapse = ", "),
        " \u00b7 ",
        note
      ),
    "",
    USE.NAMES = FALSE
  )
}

rmetric <- function(d, id, m) {
  col <- d[1, , drop = FALSE]
  col$related <- list(NULL)
  if (col$metric == "ema")
    return(data.frame(
      Card = rjoin(paste(id, col$label), metric_setting(col)),
      Result = "Time series",
      Used = paste(sum(d$has_series), "of", nrow(d), "groups with a series")
    ))
  calc <- metric_summary(d)
  overall <- if (isTRUE(m$complete) && length(calc$full)) calc$full else
    calc$rows
  stopifnot(nrow(overall) == 1L)
  raw <- isTRUE(calc$raw)
  if (raw) {
    label <- result_label(col)
    used <- if (col$daily) col$period else
      paste(col$included, "/", col$days, "days")
    if (!is.finite(col$value) && nzchar(col$reason))
      used <- rjoin(used, col$reason)
  } else {
    col$value <- if (m$by_day && length(overall$by_day)) overall$by_day else
      overall$value
    label <- if (!is.finite(col$value)) {
      if (overall$available > 0 && col$unit == "local time")
        "Times cancel out" else "No value"
    } else if (col$unit == "local time") {
      fine <- col$metric %in%
        c("mean", "centroid") ||
        isTRUE(metric_epoch(col) %% 60 != 0)
      step <- if (fine) 1 else 60
      seconds <- (round(col$value / step) * step) %% 86400
      format(
        as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC"),
        if (fine) "%H:%M:%S" else "%H:%M"
      )
    } else result_label(col, average = TRUE)
    used <- rjoin(
      if (col$daily) paste0(overall$available, "/", overall$days, " days"),
      if (!length(overall$people) && col$by_person)
        if (overall$available > 0) "1 contributor" else "0 contributors",
      if (length(overall$people))
        paste0(
          overall$contributors,
          "/",
          overall$people,
          if (isTRUE(m$environment)) " recordings" else " people"
        ),
      if (overall$partial) paste(overall$partial, "partial included"),
      if (overall$skipped) paste(overall$skipped, "partial omitted"),
      if (overall$shorter) paste(overall$shorter, "with fewer full days"),
      if (overall$warnings) paste(overall$warnings, "with warnings"),
      if (!overall$available) overall$missing
    )
  }
  name <- paste(id, col$label, sep = " \u00b7 ")
  data.frame(
    Card = rjoin(name, metric_setting(col)),
    Result = label,
    Used = used,
    check.names = FALSE
  )
}

rfields <- function(keys, values)
  data.frame(Measure = keys, Value = values, check.names = FALSE)
