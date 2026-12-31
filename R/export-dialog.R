# Bind one export dialog to the session. Capture the selected committed revision at open.
vision_mount <- function(
  store,
  prepared,
  metrics,
  tab,
  session,
  examples,
  build,
  dashboard,
  visualized,
  interval,
  output
) {
  record <- store$selected_committed_dataset
  pending <- reactive({
    !is.null(store$selected_dataset()$draft) || isTRUE(prepared$dirty())
  })
  status <- reactive({
    if (is.null(record())) return(vision_metrics(NULL, NULL))
    vision_metrics(record(), metrics$panels()[[record()$id]])
  })
  output$m13_metrics_pending <- renderUI({
    stamp <- sprintf("[data-m13-record='%s']", vision_stamp(record()))
    ready <- paste0(
      ":has(#metrics-context ",
      stamp,
      "):has(#metrics-sampling ",
      stamp,
      ")"
    )
    panel <- "#metrics-metrics-panel"
    guard <- paste0(
      panel,
      ready,
      " #m13_metrics_pending {display:none}",
      panel,
      ":not(",
      ready,
      ") > :is(.sum-context,#metrics-sampling,#metrics-workspaces)",
      "{visibility:hidden;pointer-events:none}"
    )
    tagList(
      tags$style(HTML(guard)),
      tags$div(
        role = "status",
        class = "m13-opening",
        if (is.null(record())) "Updating Metrics\u2026" else
          paste0("Opening Metrics for ", record()$display_name, "\u2026")
      )
    )
  })
  outputOptions(
    output,
    "m13_metrics_pending",
    suspendWhenHidden = FALSE,
    priority = -100
  )
  go <- function(where) bslib::nav_select("main_nav", where, session = session)
  add <- function(snapshot) {
    used <- vapply(store$committed_datasets(), function(x) x$display_name, "")
    label <- vision_copy_name(snapshot, used)
    copy <- duplicate_dataset_record(snapshot, label)
    store$dispatch(new_session_event("add", value = copy))
    label
  }
  view <- reactive({
    if (identical(tab(), "visualize") && is.null(interval()))
      tryCatch(visualized$settings(), error = function(e) NULL)
  })
  vision_server(
    "m13",
    record,
    pending,
    status,
    tab,
    go,
    add,
    examples,
    build,
    dashboard$session_info,
    view
  )
}

vision_trigger <- function(id) {
  actionButton(
    NS(id, "show"),
    "Save & export",
    icon = icon("arrow-up-from-bracket"),
    class = "m13-launch",
    `aria-haspopup` = "dialog",
    title = "Save or open a project, take code or share results"
  )
}

vision_stamp <- function(record)
  digest::digest(vision_key(record), algo = "xxhash64")

vision_copy_name <- function(record, used) {
  base <- paste0(record$display_name, " (reopened)")
  label <- base
  i <- 1L
  while (!is.null(dataset_display_name_conflict(label, used))) {
    i <- i + 1L
    label <- paste(base, i)
  }
  label
}

vision_metrics <- function(record, panel) {
  blocked <- function(reason) list(ready = FALSE, note = reason)
  missing <- blocked(
    "For metric results, check sampling and Calculate in Metrics."
  )
  if (
    is.null(record) || is.null(panel) || !identical(panel$basis()$id, record$id)
  )
    return(missing)
  if (isTRUE(panel$task$busy()))
    return(blocked("Calculating metrics\u2026 Check progress in Metrics."))
  result <- panel$last()
  if (is.null(result)) return(missing)
  if (
    !identical(result$binding$dataset_id, record$id) ||
      !identical(result$revision, record$revision) ||
      !identical(result$minimum, summary_coverage_minimum(record)) ||
      !identical(result$main, grouping_applied_spec(record)) ||
      isTRUE(panel$settings_changed())
  )
    return(blocked(
      "Metrics are out of date. Review the changes and Calculate again."
    ))
  if (!identical(panel$task$button_state(), "current"))
    return(blocked(
      "Check incomplete results and settings in Metrics before sharing."
    ))
  rows <- result$results
  if (!any(is.finite(rows$value)))
    return(blocked("No eligible metric values. Review inputs in Metrics."))
  selected <- if (is.function(panel$focus)) panel$focus() else character()
  labels <- if (length(selected))
    unname(card_numbers(panel$draft()$instance)[selected])
  n <- length(result$excluded_files)
  list(
    ready = TRUE,
    note = paste0(
      "Metrics current \u00b7 ",
      nrow(result$specs),
      if (nrow(result$specs) == 1L) " card" else " cards",
      " \u00b7 ",
      n,
      " time series excluded",
      if (length(labels) && !anyNA(labels))
        paste0(" \u00b7 Focus ", paste(labels, collapse = ", "))
    ),
    run = result$number,
    specs = result$specs,
    rows = rows
  )
}

vision_server <- function(
  id,
  record,
  draft,
  metrics_info,
  current_tab,
  go,
  add_copy,
  examples,
  build,
  info,
  plot_view
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    lapply(names(examples), function(key) {
      file <- file.path(example_directory(), "examples", key, "analysis.html")
      output[[paste0("example_", key)]] <- downloadHandler(
        filename = paste0(key, ".html"),
        content = function(target) stopifnot(file.copy(file, target))
      )
    })
    saved <- reactiveVal(NULL)
    stamp_key <- reactiveVal(NULL)
    failure <- reactiveVal(NULL)
    same <- reactive(identical(vision_key(record()), stamp_key()))
    {
      available <- reactive(!is.null(record()) && same())
      naming <- named_output(input, output, session, record, available, info)
    }
    current <- reactive({
      if (!available())
        return(list(ready = FALSE, note = "Choose a dataset first."))
      metrics_info()
    })
    update_checkpoint <- function() {
      updateActionButton(
        session,
        "save",
        label = if (is.null(saved())) "Save checkpoint" else
          "Replace checkpoint",
        disabled = !available()
      )
      updateActionButton(session, "open", disabled = is.null(saved()))
    }
    observeEvent(input$show, {
      failure(NULL)
      stamp_key(vision_key(record()))
      showModal(vision_dialog(
        ns,
        naming$record(),
        current_tab(),
        current()$ready,
        build,
        info(),
        examples,
        input$show
      ))
      update_checkpoint()
    })
    observeEvent(
      list(stamp_key(), vision_key(record())),
      {
        if (!same()) updateActionButton(session, "save", disabled = TRUE)
      },
      ignoreInit = TRUE
    )
    leave <- function(tab) {
      removeModal()
      go(tab)
    }
    observeEvent(input$prepare, leave("prepare"))
    observeEvent(input$metrics, leave("metrics"))
    observeEvent(input$import, leave("Import"))
    observeEvent(input$visualize, leave("visualize"))
    render_visit <- function(content) {
      renderUI(tags$div(
        `data-m13-visit` = as.integer(req(input$show)),
        content()
      ))
    }
    output$state <- render_visit(function() {
      if (!same())
        return(tags$p(
          class = "m13-warn m13-changed",
          role = "alert",
          tags$strong("Dataset changed. "),
          if (!is.null(record()))
            paste("Now selected", record()$display_name, "\u00b7"),
          "Close and reopen Save & export to review the new selection."
        ))
      if (!available())
        return(
          if (current_tab() != "Import")
            tags$p(actionLink(ns("import"), "Go to Import"))
        )
      m <- current()
      tagList(
        if (draft())
          tags$p(
            class = "m13-warn",
            "Prepare draft left out. ",
            actionLink(ns("prepare"), "Review and Apply")
          ),
        tags$p(
          class = if (grepl("out of date|incomplete", m$note)) "m13-warn" else
            "m13-muted",
          m$note,
          " ",
          if (current_tab() != "metrics")
            actionLink(ns("metrics"), "Open Metrics")
        )
      )
    })
    observeEvent(input$save, {
      req(available())
      x <- record()
      x["draft"] <- list(NULL)
      saved(list(record = x, time = format(Sys.time(), "%H:%M:%S")))
      failure(NULL)
      update_checkpoint()
    })
    output$held <- render_visit(function() {
      item <- saved()
      tagList(
        if (is.null(item))
          tags$p(
            class = "m13-muted",
            "No checkpoint yet. Closing or refreshing this tab loses session work."
          ) else
          tags$div(
            class = "m13-box",
            tags$strong("Checkpoint \u00b7 ", item$record$display_name),
            " \u00b7 ",
            item$time,
            tags$div(vision_scope(item$record)),
            if (!identical(vision_key(item$record), vision_key(record())))
              tags$p(
                "This checkpoint differs from the selected dataset or its settings."
              ),
            tags$p(
              "One checkpoint per tab. Refreshing or closing this tab loses it."
            )
          ),
        if (!is.null(failure())) tags$p(class = "m13-warn", failure())
      )
    })
    observeEvent(input$open, {
      item <- req(saved())
      name <- tryCatch(
        withProgress(message = "Opening a separate copy", value = 0.25, {
          add_copy(item$record)
        }),
        error = function(e) NULL
      )
      if (is.null(name)) {
        failure(
          "The copy could not be opened. Keep working with the original or try again."
        )
        return()
      }
      leave("dashboard")
      showNotification(
        paste(
          name,
          "is selected. The original stays in your library. Set up metric cards and exclusions again on the copy."
        ),
        type = "message",
        duration = 8
      )
    })
    list(
      checkpoint = saved,
      available = available,
      visit = reactive(input$show),
      naming = naming
    )
  })
}

vision_key <- function(x) {
  if (!is.null(x))
    list(
      id = x$id,
      revision = x$revision,
      name = x$display_name,
      overlay = x$metadata_bundle$overlay$revision,
      minimum = summary_coverage_minimum(x),
      groups = grouping_applied_spec(x)
    )
}

named_output <- function(input, output, session, record, available, info) {
  ns <- session$ns
  labels <- reactiveValues()
  editing <- reactiveVal(FALSE)
  observeEvent(input$show, editing(FALSE), priority = 200)
  name <- reactive({
    x <- record()
    if (is.null(x)) return(NULL)
    choice <- labels[[x$id]]
    if (identical(choice$original, x$display_name)) choice$name else
      x$display_name
  })
  copy <- reactive({
    x <- record()
    if (!is.null(x)) x$display_name <- name()
    x
  })
  prefix <- reactive({
    if (identical(name(), record()$display_name)) return("LightLogWeb-")
    paste0(substr(export_stem(name()), 1L, 60L), "-")
  })
  close_editor <- function() {
    editing(FALSE)
    coverage_focus(session, ns("rename"))
  }
  observeEvent(input$rename, {
    req(available())
    editing(TRUE)
    coverage_focus(session, ns("export_name"))
  })
  observeEvent(input$cancel_name, close_editor())
  observeEvent(input$reset_name, {
    req(available(), editing())
    labels[[record()$id]] <- NULL
    close_editor()
  })
  entered <- reactive(trimws(input$export_name %||% ""))
  problem <- reactive({
    label <- entered()
    if (!nzchar(label)) return("Enter an export name.")
    if (!grepl("[[:alnum:]]", label) || grepl("[[:cntrl:]]", label))
      return(
        "Use a name with at least one letter or number and no line breaks."
      )
    if (
      nchar(enc2utf8(export_stem(label)), type = "bytes") +
        nchar("_glc.metadata") >
        10000L
    )
      return("Choose a shorter name for the R objects.")
    NULL
  })
  observeEvent(input$apply_name, {
    {
      req(available(), editing())
      if (length(problem())) {
        coverage_focus(session, ns("export_name"))
        return()
      }
    }
    x <- record()
    labels[[x$id]] <- list(original = x$display_name, name = entered())
    close_editor()
  })
  output$name_hint <- renderUI({
    req(editing())
    err <- problem()
    NULL
    if (length(err)) return(tags$span(class = "s7-name-issue", err))
    tags$span("R object \u00b7 ", tags$code(replay_names(entered())$timeseries))
  })
  output$export_heading <- renderUI({
    visit <- as.integer(req(input$show))
    req(available())
    x <- record()
    custom <- !identical(x$display_name, name())
    tags$div(
      `data-m13-visit` = visit,
      if (editing())
        tags$div(
          class = "s7-naming m13-box",
          textInput(ns("export_name"), "Export name", name(), width = "100%"),
          tags$div(
            "This name applies to downloads, the dataset in the saved project and R objects. Your session keeps its name."
          ),
          tags$div(role = "status", uiOutput(ns("name_hint"))),
          tags$div(
            class = "m13-line",
            actionButton(
              ns("apply_name"),
              "Use name",
              class = "btn-primary s7-apply"
            ),
            actionButton(ns("cancel_name"), "Cancel", class = "s7-cancel"),
            if (custom) actionLink(ns("reset_name"), "Use session name")
          )
        ) else
        tagList(
          tags$div(
            class = "s7-name",
            tags$strong(
              if (custom) "Export as ",
              name(),
              vision_extent(x, info())
            ),
            actionLink(
              ns("rename"),
              "Rename",
              icon = icon("pen"),
              title = "Rename for export"
            )
          ),
          if (custom)
            tags$div(
              class = "m13-muted",
              "Session dataset \u00b7 ",
              x$display_name
            )
        )
    )
  })
  focus_download <- function(session, id, reveal = FALSE) {
    if (!isolate(editing())) coverage_focus(session, id, reveal)
  }
  resume_edit <- function() {
    if (editing()) coverage_focus(session, ns("export_name"), TRUE)
  }
  list(
    record = copy,
    prefix = prefix,
    focus = focus_download,
    resume_edit = resume_edit
  )
}

vision_dialog <- function(ns, x, from, ready, build, info, examples, visit) {
  current <- sprintf("[data-m13-visit='%d']", as.integer(visit))
  guard <- paste0(
    ".m13 [data-m13-visit]:not(",
    current,
    "),",
    ".m13 .m13-slot:has(",
    current,
    ") > .m13-wait {display:none!important}"
  )
  labels <- c(
    Import = "Import",
    glc_import = "GLC Import",
    dashboard = "Dashboard",
    prepare = "Prepare",
    group = "Group",
    visualize = "Visualize",
    summary = "Summary",
    metrics = "Metrics",
    metadata = "Metadata",
    append = "Append & Split"
  )
  matching <- !is.null(x) &&
    identical(info$id, x$id) &&
    identical(info$revision, x$revision)
  modalDialog(
    size = "l",
    easyClose = TRUE,
    fade = FALSE,
    footer = NULL,
    title = tags$div(
      class = "m13-title",
      tags$span("Save & export"),
      project_return(labels)
    ),
    tags$div(
      class = "m13",
      tags$style(HTML(guard)),
      tags$div(
        class = "m13-scope",
        if (is.null(x))
          tags$p(
            "Open a saved project here or choose a dataset on Import."
          ) else
          tagList(
            uiOutput(ns("export_heading")),
            tags$div(vision_scope(x, if (matching) info$zone)),
            if (!identical(x$analysis_settings$timeline, "participant"))
              tags$p(
                class = "m13-warn",
                "This earlier project keeps files separate. Start a new import to combine files by participant."
              )
          )
      ),
      tags$div(
        class = "m13-slot",
        if (!is.null(x))
          tags$p(
            class = "m13-wait m13-muted",
            "Checking current settings\u2026"
          ),
        uiOutput(ns("state"))
      ),
      navset_pill(
        id = ns("route"),
        nav_panel(
          "Project",
          value = "project",
          icon = icon("folder-open"),
          vision_project(ns, x)
        ),
        nav_panel(
          "R & Quarto",
          value = "source",
          icon = icon("code"),
          vision_code(ns, x, examples, build)
        ),
        nav_panel(
          "Report",
          value = "report",
          icon = icon("file-lines"),
          report_ui(x, visit)
        ),
        nav_panel(
          "Data & plots",
          value = "files",
          icon = icon("chart-column"),
          files_ui(from, ready, visit, x)
        )
      ),
      tags$div(
        class = "m13-foot",
        tags$span("Keep project files private."),
        tags$span(build)
      )
    )
  )
}

vision_glc <- function(x) {
  src <- x$source_manifest
  d <- src$details
  isTRUE(
    src$source_type %in%
      c("glc_registry_full_import", "glc_fixture_full_import")
  ) &&
    identical(d$validation_state, "passed") &&
    isTRUE(grepl("^[0-9a-f]{40}$", d$resolved_revision)) &&
    isTRUE(grepl(
      "^(?:[4-9]|[1-9][0-9]+)\\.[0-9]+\\.[0-9]+$",
      d$schema_version,
      perl = TRUE
    ))
}

vision_scope <- function(x, prepared_zone = NULL) {
  if (is.null(x)) return("No dataset selected")
  g <- grouping_applied_spec(x)
  keys <- g$keys
  labels <- unname(grouping_keys(legacy = TRUE)[keys])
  if ("category" %in% keys && length(g$other$category$columns))
    labels[keys == "category"] <- paste(
      sub("^study_site$", "Study site", g$other$category$columns),
      collapse = " + "
    )
  zone <- g$timezone
  if (is.null(zone) || zone == "prepared")
    zone <- prepared_zone %||% "Prepared time zone"
  applied <- NULL
  primary <- x$analysis_settings$primary_variable
  if (isTRUE(x$metadata_bundle$overlay$revision > 0) && length(primary) == 1L) {
    meta <- dashboard_variable_metadata(x, primary)
    if (
      "LightLogWeb overlay" %in% c(meta$label_provenance, meta$unit_provenance)
    )
      applied <- paste0(
        primary,
        " \u00b7 ",
        meta$label,
        " (",
        metadata_display_unit(meta$unit),
        ")"
      )
  }
  paste(
    c(
      paste0("Applied r", x$revision),
      paste(
        length(x$recipe$steps),
        if (length(x$recipe$steps) == 1L) "step" else "steps"
      ),
      if (length(keys)) paste(labels, collapse = " + ") else "All observations",
      zone,
      paste0("Dashboard minimum ", summary_coverage_minimum(x), "%"),
      applied
    ),
    collapse = " \u00b7 "
  )
}

export_stem <- function(label)
  sub("_timeseries$", "", replay_names(label)$timeseries)

vision_extent <- function(x, info) {
  if (is.null(x)) return(NULL)
  matching <- identical(info$id, x$id) && identical(info$revision, x$revision)
  if (matching && length(info$people) && length(info$rows))
    paste0(
      " \u00b7 ",
      info$people,
      if (info$people == 1L) " ID" else " IDs",
      " \u00b7 ",
      info$rows,
      " prepared"
    )
}

vision_code <- function(ns, x, examples, build) {
  e <- NS("export")
  tagList(
    if (!is.null(x))
      tags$section(
        class = "s3-work",
        tags$h3("Editable analysis"),
        tags$p(
          "The ZIP starts at import and includes all calculated groups, even with a card in focus."
        ),
        uiOutput(e("options")),
        tags$div(
          class = "m13-response",
          role = "status",
          uiOutput(e("response"))
        )
      ) else
      tags$p(
        "Choose a dataset or reopen a project to create editable sources."
      ),
    if (length(examples))
      tags$details(
        class = "s3-fixed",
        tags$summary("Explore fixed examples with metrics and plots"),
        fixed_examples(ns, x, examples, build)
      )
  )
}

vision_project <- function(ns, x) {
  project <- NS("project")
  tagList(
    tags$div(
      class = "m13-project",
      if (!is.null(x))
        tags$section(
          tags$h3(icon("box-archive"), "Save project"),
          tagList(
            tags$p(
              "Save readings, applied steps, metadata and analysis settings in a .llwproj file."
            ),
            tags$p(
              "Projects keep the last regular Visualize view. Opening a day from Metrics or Summary leaves it unchanged."
            ),
            if (glc_eligible(x))
              source_choice(project("subset"), x$source_manifest) else if (!is.null(match_glc_local(x)))
                tags$p("Local GLC project. Reopening uses the saved recording and selected fields. Reading a different group needs the same local package.") else if (
              is_glc_record(x)
            )
              tags$p(selection_issue)
          ),
          actionButton(
            project("save"),
            "Prepare project",
            icon = icon("box-archive"),
            class = "btn-primary"
          )
        ),
      tags$section(
        id = project("picker"),
        tabindex = "-1",
        tags$h3(icon("folder-open"), "Open project"),
        tags$p(
          "Choose a .llwproj file up to 128 MiB. Review it before adding a copy to this session."
        ),
        fileInput(
          project("file"),
          tags$span(class = "visually-hidden", "Open project file"),
          width = "100%",
          accept = ".llwproj",
          buttonLabel = "Choose file",
          placeholder = "Select a .llwproj file"
        ),
        if (length(getOption("llw.trial_projects")))
          tags$details(
            class = "mt-2",
            tags$summary("Try a saved example"),
            tags$p("Check a local project, then open a separate copy."),
            tags$div(
              class = "llw-project-samples",
              lapply(seq_along(getOption("llw.trial_projects")), function(i) {
                name <- names(getOption("llw.trial_projects"))[[i]]
                description <- switch(name,
                  "Paired sensors" = "Compare two sensors, diary and wear states, then inspect light responses.",
                  "Four people" = "Follow a CSV and Excel match through a filter to a typical day by site.",
                  "Thirty people" = "Compare sites and change how each person contributes.",
                  NULL
                )
                tags$div(
                  actionButton(
                    project(paste0("example_", i)), name, class = "btn-sm",
                    `aria-describedby` = if (!is.null(description)) project(paste0("example_note_", i))
                  ),
                  if (!is.null(description))
                    tags$span(id = project(paste0("example_note_", i)), description)
                )
              })
            )
          )
      )
    ),
    tags$div(
      role = "status",
      class = "m13-response",
      uiOutput(project("response"))
    ),
    if (!is.null(x))
      tags$div(
        class = "m13-contents",
        uiOutput(project("contents")),
        tags$p(
          if (glc_eligible(x))
            "Saves the last calculated card settings. Drafts, results and analysis code are left out." else
            "Saves the last calculated card settings. Drafts, results, original files and analysis code are left out."
        ),
        NULL
      ),
    tags$p(
      class = "m13-privacy",
      icon("lock"),
      tags$strong(" Private data. "),
      "Project files are unencrypted. They include readings, IDs, dates, metadata and selected GLC fields or the full parsed sheet of each matched table."
    ),
    tags$details(
      tags$summary("Keep a temporary checkpoint in this tab"),
      tags$p(
        "A checkpoint keeps applied preparation and metadata until you close or refresh this tab. The copy starts with fresh metric cards and exclusions."
      ),
      tags$div(
        class = "m13-line",
        actionButton(ns("save"), "Save checkpoint", disabled = is.null(x)),
        actionButton(ns("open"), "Reopen as copy", disabled = TRUE)
      ),
      tags$div(class = "m13-live", role = "status", uiOutput(ns("held")))
    )
  )
}

fixed_examples <- function(ns, x, examples, build) {
  key <- if (vision_glc(x)) "schema4" else if (
    isTRUE(x$display_name %in% c("MeLiDos both sites", "MeLiDos study groups"))
  )
    "both" else "pair"
  tags$div(
    class = "m13-code",
    tags$h3("Continue in R or edit the report"),
    tags$p(
      "The script leaves the data and results in R. The Quarto report runs the same steps and adds tables and figures."
    ),
    selectInput(
      ns("example"),
      "Source example",
      c(
        "ActLumus \u00b7 Two logger files" = "pair",
        "MeLiDos \u00b7 30 people grouped in Prepare" = "both",
        "GLC 4.0.0 \u00b7 IZTECH S011" = "schema4"
      ),
      selected = key,
      selectize = FALSE,
      width = "100%"
    ),
    checkboxGroupInput(
      ns("formats"),
      "Editable sources",
      c(
        `R script (.R)` = "analysis.R",
        `Quarto report (.qmd)` = "analysis.qmd"
      ),
      selected = c("analysis.R", "analysis.qmd"),
      inline = TRUE,
      width = "100%"
    ),
    tags$div(
      id = ns("sources"),
      tags$p(
        class = "m13-no-format m13-warn",
        role = "status",
        "Choose at least one source to inspect."
      ),
      lapply(
        names(examples),
        function(k) vision_source(examples[[k]], k, build)
      )
    )
  )
}

vision_source <- function(example, key, build) {
  stopifnot(key %in% c("pair", "both", "schema4"))
  channel <- if (key == "schema4") "LIGHT" else "MEDI"
  title <- switch(
    key,
    pair = "Two logger files",
    both = "30 people",
    schema4 = "IZTECH S011"
  )
  route <- switch(
    key,
    pair = "ActLumus \u2192 Choose variables \u2192 Metadata \u2192 Metrics \u2192 Day profile",
    both = "MeLiDos MEDI \u2192 Prepare \u2192 Grouping by study site and participant \u2192 Metrics",
    schema4 = "GLC 4.0.0 \u2192 Keep original time slots \u2192 Metrics"
  )
  tags$div(
    class = paste0("m13-preview m13-preview-", key),
    tags$div(
      class = "m13-box",
      tags$strong(route),
      tags$div(
        "Focus M1 \u00b7 ",
        channel,
        " \u2265 250 lx \u00b7 80% minimum"
      ),
      tags$div("Fixed example. Changes in this session are not included.")
    ),
    if (
      file.exists(file.path(
        example_directory(),
        "examples",
        key,
        "analysis.html"
      ))
    )
      tags$p(
        class = "m13-qmd",
        downloadLink(
          NS("m13", paste0("example_", key)),
          paste("Download formatted example for", title)
        ),
        ""
      ),
    lapply(
      names(example),
      function(name)
        tags$details(
          class = if (name == "analysis.R") "m13-r" else "m13-qmd",
          tags$summary(paste("Inspect", name)),
          tags$pre(
            tabindex = "0",
            `aria-label` = name,
            tags$code(example[[name]])
          )
        )
    ),
    tags$p(
      class = "m13-muted",
      "These examples illustrate later analysis steps. Use the controls above for your current dataset."
    )
  )
}

example_label <- function() {
  size <- sum(source_pin()$bytes) / 1024^2
  sprintf("Include original GLC subset (%.1f MiB)", size)
}

session_receipts <- function() {
  s <- shiny::getDefaultReactiveDomain()
  if (is.null(s$userData$glc_receipts)) {
    cache <- tempfile("llw-public-")
    stopifnot(dir.create(cache, mode = "0700"))
    s$userData$glc_receipts <- cache
    s$onSessionEnded(function() unlink(cache, recursive = TRUE))
  }
  s$userData$glc_receipts
}

only_name_changed <- function(before, after) {
  if (!length(before) || !length(after) || identical(before, after))
    return(FALSE)
  before[[1L]]$name <- after[[1L]]$name
  identical(before, after)
}

start_button <- function(id, label, glyph)
  bslib::input_task_button(
    id,
    label,
    icon = icon(glyph),
    label_busy = "Starting\u2026"
  )

mount_exports <- function(
  store,
  prepared,
  metrics,
  tab,
  session,
  dashboard,
  visualized,
  interval,
  output,
  activity,
  summarized
) {
  build <- paste("LightLogWeb", utils::packageVersion("LightLogWeb"))
  original <- vision_mount(
    store,
    prepared,
    metrics,
    tab,
    session,
    export_examples(),
    build,
    dashboard,
    visualized,
    interval,
    output
  )
  choices <- project_context(store, metrics, tab, visualized, interval)
  back <- function()
    bslib::nav_select("main_nav", "dashboard", session = session)
  project_server("project", store, metrics, choices, original, back, activity)
  views <- export_results(store, tab, interval, summarized, visualized, metrics)
  replay_server("export", store, original, activity, views)
  files_server(
    "files",
    store,
    original,
    activity,
    views,
    tab,
    metrics,
    summarized,
    visualized,
    dashboard
  )
  report_server(
    "report",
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
  )
}

example_directory <- function() {
  p <- Sys.getenv("LLW_EXAMPLE_DIR")
  if (nzchar(p) && dir.exists(p)) normalizePath(p)
}

export_examples <- function() {
  p <- example_directory()
  if (is.null(p)) return(NULL)
  keys <- c("pair", "both", "schema4")
  formats <- c("analysis.R", "analysis.qmd")
  files <- file.path(p, "examples", rep(keys, each = 2L), formats)
  if (!all(file.exists(files))) return(NULL)
  lapply(
    setNames(keys, keys),
    function(k)
      lapply(
        setNames(formats, formats),
        function(f)
          paste(
            readLines(
              file.path(p, "examples", k, f),
              warn = FALSE,
              encoding = "UTF-8"
            ),
            collapse = "\n"
          )
      )
  )
}

example_inputs <- function() {
  p <- example_directory()
  if (is.null(p)) return(NULL)
  file <- file.path(p, "inputs", "index.csv")
  if (!file.exists(file)) return(NULL)
  data <- utils::read.csv(file, stringsAsFactors = FALSE)
  stopifnot(all(grepl("^[a-z0-9_]+$", data$key)))
  data
}

example_loggers <- function(files, hashes) {
  base <- example_directory()
  if (is.null(base)) return(NULL)
  directory <- file.path(base, "examples", "pair", "raw")
  if (!all(files %in% list.files(directory))) return(NULL)
  paths <- file.path(directory, files)
  if (
    identical(
      unname(sub("^sha256:", "", hashes)),
      unname(vapply(paths, source_file_hash, ""))
    )
  )
    directory
}

start_export_worker <- function(kind, folder, mode = NULL) {
  stopifnot(kind %in% c("project", "report", "file", "export"))
  script <- system.file(
    "export",
    "worker.R",
    package = "LightLogWeb",
    mustWork = TRUE
  )
  vars <- c(
    "current",
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
    R_MAX_VSIZE = "2048M",
    LLW_JOB = kind
  )
  if (kind != "report") vars <- c(vars, LLW_GLC_RECEIPTS = session_receipts())
  processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, mode, folder),
    env = vars,
    stdout = file.path(folder, "worker.log"),
    stderr = "2>&1",
    cleanup = TRUE,
    cleanup_tree = kind == "report"
  )
}
