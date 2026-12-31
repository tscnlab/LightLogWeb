summary_evidence <- function(v, p, s) {
  list(
    table = result_signature(v[c(
      "focus",
      "variable",
      "label",
      "metric",
      "unit",
      "zone",
      "weighting",
      "days",
      "people",
      "groups",
      "children",
      "overall",
      "hist_days",
      "path"
    )]),
    plot = result_signature(list(
      p$bin_edges,
      summary_marks(p, s),
      s$plot,
      s$dark,
      s$page,
      s$histogram_layout,
      unlist(s$histogram_stack_bottom_to_top, use.names = FALSE)
    ))
  )
}

visual_evidence <- function(x, s) {
  standardize <- function(d) {
    if (is.data.frame(d)) {
      if (length(d$panel)) d$panel <- match(d$panel, unique(d$panel))
      return(d)
    }
    if (is.list(d)) lapply(d, standardize) else d
  }
  fields <- c(
    "view",
    "variable",
    "unit",
    "rendered_label",
    "timezone",
    "scale",
    "scale_choice",
    "extent",
    "reading_limits",
    "dark",
    "file",
    "date",
    "start_seconds",
    "bin_seconds",
    "date_window",
    switch(
      s$view,
      map = c("palette", "bands", "layout", "size"),
      overview = c("overview_axis", "size"),
      typical = c("typical", "size"),
      day = c("geometry", "comparison", "day_resolution", "overlays"),
      patterns = c(
        "pattern",
        "distribution_clock",
        "temporal_geometry",
        "overlays"
      )
    )
  )
  if (isTRUE(s$whole_day)) fields <- c(fields, "whole_day")
  if (length(s$state_value) && s$view %in% c("day", "patterns")) fields <- c(fields, "state_value")
  result_signature(list(
    standardize(x),
    lapply(fields, function(key) s[[key]]),
    unlist(s$display_groups, use.names = FALSE)
  ))
}

result_signature <- function(x) {
  clean <- function(d) {
    if (is.data.frame(d)) {
      d <- as.list(d)
      d[c("action", "diagnostic", "chart_key")] <- NULL
    }
    if (is.list(d)) return(lapply(d, clean))
    if (is.character(d) || is.factor(d)) return(enc2utf8(as.character(d)))
    if (is.numeric(d) || inherits(d, c("POSIXt", "Date"))) return(as.numeric(d))
    d
  }
  digest::digest(clean(x), algo = "xxhash64", serializeVersion = 2)
}

replay_names <- function(label) {
  stopifnot(is.character(label), length(label) == 1L, !is.na(label))
  stem <- gsub("[^[:alnum:]]+", "_", enc2utf8(label))
  stem <- gsub("^_|_$", "", stem)
  if (!nzchar(stem)) stem <- "dataset"
  if (!grepl("^[[:alpha:]]", stem)) stem <- paste0("data_", stem)
  fields <- c("timeseries", "metadata", "summary", "metrics")
  ids <- paste(stem, fields, sep = "_")
  stopifnot(
    identical(ids, make.names(ids)),
    all(grepl("^[[:alpha:]][[:alnum:]_]*$", ids))
  )
  as.list(setNames(ids, fields))
}

basic_metadata_formats <- c(`Nested JSON` = "json", `Flat CSV` = "csv")

stage_upload <- function(upload, destination) {
  path <- normalizePath(upload$datapath, mustWork = TRUE)
  stopifnot(
    length(path) == 1L,
    startsWith(path, paste0(normalizePath(tempdir()), "/")),
    !nzchar(Sys.readlink(upload$datapath)),
    !dir.exists(path),
    grepl("^[0-9]+[.]llwproj$", basename(path), ignore.case = TRUE),
    file.size(path) == upload$size,
    file.copy(path, destination)
  )
}

selected_metrics <- function(record, metrics, restored) {
  if (is.null(record)) return(NULL)
  panel <- metrics$panels()[[record$id]]
  if (!is.null(restored) && !identical(restored$key, vision_key(record)))
    restored <- NULL
  if (is.null(panel)) {
    if (
      is.null(metrics$exclusions()[[record$id]]) &&
        length(restored$analysis$metrics$excluded)
    )
      return(NULL)
    return(restored$analysis$metrics)
  }
  basis <- panel$basis()
  if (
    !identical(basis$id, record$id) ||
      !identical(basis$revision, record$revision) ||
      !identical(basis$minimum, summary_coverage_minimum(record)) ||
      !identical(basis$main, grouping_applied_spec(record))
  )
    return(NULL)
  if (
    length(basis$excluded_files) &&
      !identical(metrics$exclusions()[[record$id]], basis$source$binding)
  )
    return(NULL)
  run <- panel$last()
  if (!is.null(run) && metrics_reusable(run, basis)) {
    return(project_cards(run, panel$focus(), panel$project_shared()))
  }
  old <- restored$analysis$metrics
  if (
    is.null(run) &&
      !is.null(old) &&
      identical(old$excluded, basis$excluded_files)
  )
    return(old)
  if (length(basis$excluded_files))
    return(list(
      cards = NULL,
      focus = character(),
      shared = NULL,
      excluded = basis$excluded_files,
      intervals = basis$intervals,
      timezone = basis$zone,
      minimum = basis$minimum,
      grouping = basis$main
    ))
  NULL
}

check_membership <- function(paths, datasets, descriptor, ids) {
  declared <- lapply(datasets, function(dataset) {
    groups <- dataset$dataset_file
    do.call(
      rbind,
      lapply(seq_along(groups), function(i) {
        files <- unlist(groups[[i]]$dataset_file_names, use.names = FALSE)
        if (!length(files)) return(NULL)
        source_require(
          one_text(dataset$dataset_internal_id) && is.character(files)
        )
        data.frame(
          input_id = files,
          dataset_id = dataset$dataset_internal_id,
          file_group_id = paste0(dataset$dataset_internal_id, ":", i)
        )
      })
    )
  })
  declared <- do.call(rbind, declared)
  source_require(
    is.data.frame(declared) &&
      setequal(intersect(paths, declared$input_id), ids$input_id) &&
      !nrow(dplyr::anti_join(
        ids,
        declared,
        by = c("input_id", "dataset_id", "file_group_id")
      ))
  )
  resources <- unlist(
    lapply(descriptor$resources, function(z) z$path),
    use.names = FALSE
  )
  extra <- setdiff(paths, c(ids$input_id, resources, "datapackage.json"))
  source_require(all(grepl("[.](json|yaml|yml)$", extra, ignore.case = TRUE)))
}

export_results <- function(
  store,
  tab,
  interval,
  summarized,
  visualized,
  metrics
) {
  other <- current_results(store, tab, interval, summarized, visualized)
  reactive({
    views <- other()
    views$metrics <- captured_cards(
      req(store$selected_committed_dataset()),
      metrics
    )
    views
  })
}

replay_server <- function(
  id,
  store,
  original,
  activity,
  views = reactive(list())
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    {
      record <- original$naming$record
      coverage_focus <- original$naming$focus
      observeEvent(input$cancel, original$naming$resume_edit())
    }
    semantic <- function(value)
      lapply(value, function(item) {
        if (length(item$settings)) item$settings$pixels <- NULL
        item
      })
    scope <- reactiveVal(list())
    observe(
      {
        if (is.null(record())) scope(list()) else scope(semantic(views()))
      },
      priority = 150
    )
    stamp <- reactive({
      x <- req(record())
      list(
        vision_key(x),
        x$raw_checksum,
        x$analysis_settings$primary_variable,
        recipe_fingerprint(x$recipe),
        views = scope()
      )
    })
    plan <- reactive(tryCatch(
      input_plan(req(record()), previous_branches(store$committed_datasets())),
      unsupported_export = identity
    ))
    busy <- reactiveVal(NULL)
    result <- reactiveVal(NULL)
    stage <- reactiveVal(NULL)
    prefs <- reactiveVal(NULL)
    worker <- root <- NULL
    path <- function(file) file.path(root, file)
    clear <- function() {
      if (!is.null(worker) && worker$is_alive()) worker$kill()
      worker <<- NULL
      if (
        !is.null(root) &&
          identical(dirname(root), tempdir()) &&
          startsWith(basename(root), "llw-sources-")
      )
        unlink(root, recursive = TRUE)
      root <<- NULL
    }
    session$onSessionEnded(clear)
    report <- function(job, state, message = NULL)
      activity$report(
        "R & Quarto",
        list(
          task_id = job$id,
          state = state,
          queued_at = job$started,
          message = message
        ),
        job
      )
    finish <- function(value, state = "complete") {
      job <- isolate(busy())
      if (!is.null(job)) report(job, state, value$text)
      busy(NULL)
      if (is.null(value$preview)) clear()
      result(value)
      coverage_focus(
        session,
        ns(if (is.null(value$preview)) "build" else "download")
      )
    }
    problem <- function(text) finish(list(text = text), "error")
    current_form <- reactive(identical(
      input$form_visit,
      as.character(as.integer(original$visit()))
    ))
    settings <- reactive({
      req(current_form(), original$available(), !inherits(plan(), "error"))
      list(
        key = stamp(),
        formats = intersect(unname(format_choices), input$formats),
        inputs = isTRUE(plan()$includes) &&
          (isTRUE(input$inputs) || identical(input$inputs, "bundled"))
      )
    })
    observeEvent(
      list(input$form_visit, input$formats, input$inputs),
      {
        req(
          current_form(),
          original$available(),
          is.null(busy()),
          !inherits(plan(), "error")
        )
        last <- prefs()
        req(is.null(last) || identical(last$key, stamp()))
        if (!is.null(input$inputs) || !isTRUE(plan()$includes)) {
          now <- settings()
          {
            if (
              length(result()$text) &&
                (!identical(last, now) ||
                  (length(result()$note_visit) &&
                    !identical(result()$note_visit, original$visit())))
            )
              result(NULL)
            prefs(now)
          }
          if (!now$inputs && isTRUE(result()$settings$inputs)) {
            clear()
            result(list(
              note_visit = original$visit(),
              text = if (plan()$kind == "glc")
                "Prepare a new ZIP without the GLC subset." else
                "Prepare a new ZIP without the example files."
            ))
          }
        }
      },
      priority = 50
    )
    observeEvent(
      stamp(),
      {
        old <- prefs()
        if (!is.null(old) && !identical(old$key, stamp())) {
          {
            if (only_name_changed(old$key, stamp())) {
              old$key <- stamp()
              prefs(old)
            } else prefs(NULL)
            if (length(result()$text)) result(NULL)
          }
          if (is.null(busy()) && length(result()$preview)) {
            clear()
            result(list(
              text = if (only_name_changed(result()$settings$key, stamp()))
                "Export name changed. Prepare a new ZIP with this name." else
                "Selection changed. Prepare a new ZIP."
            ))
          }
        }
      },
      priority = 80
    )
    output$options <- renderUI({
      visit <- as.integer(req(original$visit()))
      req(original$available(), is.null(busy()))
      previous <- isolate(prefs())
      same <- identical(previous$key, stamp())
      tags$div(
        `data-m13-visit` = visit,
        tags$div(
          hidden = NA,
          textInput(ns("form_visit"), NULL, as.character(visit))
        ),
        tags$section(
          class = "s10-snapshot",
          tags$h4("Analysis settings"),
          result_scope(scope())
        ),
        export_options(
          ns,
          plan(),
          if (same) previous$formats else unname(format_choices),
          same && previous$inputs
        )
      )
    })
    observeEvent(input$build, {
      req(is.null(busy()))
      chosen <- settings()
      current_views <- views()
      req(
        length(chosen$formats) > 0L,
        identical(semantic(current_views), chosen$key$views)
      )
      prefs(chosen)
      clear()
      result(NULL)
      root <<- tempfile("llw-sources-")
      x <- req(record())
      job <- list(
        id = basename(root),
        started = Sys.time(),
        settings = chosen,
        dataset_id = x$id,
        dataset_revision = x$revision
      )
      tryCatch(
        {
          stopifnot(dir.create(root, mode = "0700"))
          x$history <- list()
          x["draft"] <- list(NULL)
          unchanged <- identical(x$raw_payload, x$prepared_payload)
          if (unchanged) x["prepared_payload"] <- list(NULL)
          saveRDS(
            list(
              x = x,
              unchanged = unchanged,
              formats = chosen$formats,
              inputs = chosen$inputs,
              views = current_views,
              ancestors = previous_branches(store$committed_datasets())
            ),
            path("request.rds"),
            compress = FALSE
          )
          stage("Preparing the selected sources")
          worker <<- start_export_worker("export", root)
          busy(job)
          report(job, "running")
          coverage_focus(session, ns("cancel"))
        },
        error = function(e)
          problem("Could not start the export. Try a smaller dataset.")
      )
    })
    observeEvent(input$cancel, {
      req(busy())
      finish(
        list(
          note_visit = original$visit(),
          text = "ZIP cancelled. Your applied dataset is unchanged."
        ),
        "cancelled"
      )
    })
    observe({
      job <- req(busy())
      tryCatch(
        {
          if (!identical(job$settings$key, stamp()))
            return(finish(
              list(
                text = if (only_name_changed(job$settings$key, stamp()))
                  "Export name changed. Prepare a new ZIP with this name." else
                  "The dataset or view changed. Prepare a new ZIP."
              ),
              "cancelled"
            ))
          if (
            as.numeric(difftime(Sys.time(), job$started, units = "secs")) > 120
          )
            return(problem(
              "Preparation exceeded two minutes. Try a smaller input."
            ))
          if (worker$is_alive()) {
            if (file.exists(path("stage"))) {
              text <- readLines(path("stage"), n = 1L, warn = FALSE)
              if (length(text)) stage(text)
            }
            invalidateLater(150, session)
            return()
          }
          if (file.exists(path("error")))
            return(problem(readLines(path("error"), n = 1L)))
          if (
            !identical(worker$get_exit_status(), 0L) ||
              !file.exists(path("done"))
          )
            return(problem("Could not finish the ZIP. Try again."))
          z <- readRDS(path("result.rds"))
          unlink(
            path(c("request.rds", "result.rds", "sources")),
            recursive = TRUE
          )
          z$settings <- job$settings
          z$filename <- paste0(
            paste0(original$naming$prefix(), "sources-"),
            format(job$started, "%Y%m%d-%H%M%S"),
            ".zip"
          )
          finish(z)
        },
        error = function(e) problem("Could not check the ZIP. Try again.")
      )
    })
    output$stage <- renderText(paste0(stage(), "\u2026"))
    output$response <- renderUI({
      req(original$available(), !inherits(plan(), "error"))
      visit <- as.integer(req(original$visit()))
      {
        z <- result()
        if (length(z$note_visit) && !identical(z$note_visit, original$visit()))
          z <- NULL
      }
      if (!is.null(busy())) {
        content <- tags$div(
          class = "m13-line m13-box s3-busy",
          tags$strong(textOutput(ns("stage"), inline = TRUE)),
          actionButton(ns("cancel"), "Cancel")
        )
      } else if (length(z$preview) && identical(z$settings, settings())) {
        content <- replay_result(ns, z)
      } else {
        content <- tagList(
          if (!is.null(z$text)) tags$p(class = "m13-warn", z$text) else if (
            length(z$preview) && length(settings()$formats)
          )
            tags$p(class = "m13-muted", "Selection changed. Prepare a new ZIP.")
        )
      }
      tags$div(`data-m13-visit` = visit, content)
    })
    output$download <- downloadHandler(
      filename = function() req(result()$filename),
      contentType = "application/zip",
      content = function(file) {
        req(
          original$available(),
          identical(result()$settings, settings()),
          !is.null(result()$preview)
        )
        stopifnot(file.copy(path("analysis.zip"), file, overwrite = TRUE))
      }
    )
    list(result = result, busy = busy)
  })
}

captured_cards <- function(record, metrics) {
  restored <- metrics$restored[[record$id]]
  panel <- metrics$panels()[[record$id]]
  current <- selected_metrics(record, metrics, restored)
  if (!NROW(current$cards)) {
    if (is.null(panel) && is.null(current)) return(NULL)
    return(list(issue = "Calculate in Metrics to include cards."))
  }
  list(
    settings = current,
    draft = !is.null(panel) && isTRUE(panel$settings_changed()),
    restored = is.null(panel) ||
      is.null(panel$last())
  )
}

current_results <- function(store, tab, interval, summarized, visualized) {
  record <- store$selected_committed_dataset
  seen <- reactiveValues()
  key <- function(x, kind) {
    list(
      if (kind == "summary") vision_key(x) else project_view_key(x),
      x$analysis_settings$primary_variable,
      x$raw_checksum,
      recipe_fingerprint(x$recipe)
    )
  }
  track <- function(kind, controller) {
    force(kind)
    observe(
      {
        req(identical(tab(), kind))
        x <- req(record())
        v <- if (kind == "visualize" && !is.null(interval()))
          list(
            issue = "Dashboard interval inspection is separate. Open Visualize to include a plot."
          ) else
          tryCatch(controller$snapshot(), error = function(e) {
            if (!inherits(e, "shiny.silent.error"))
              message("View unavailable: ", conditionMessage(e))
            list(
              issue = paste(
                "Check the current selection in",
                if (kind == "summary") "Summary." else "Visualize."
              )
            )
          })
        if (!is.null(v$settings))
          req(
            identical(v$settings$dataset, x$id),
            identical(
              v$settings$prepared_revision %||% v$settings$revision,
              x$revision
            )
          )
        seen[[paste(kind, x$id)]] <- list(key = key(x, kind), result = v)
      },
      priority = -5
    )
  }
  track("summary", summarized)
  track("visualize", visualized)
  read_view <- function(x, kind) {
    value <- seen[[paste(kind, x$id)]]
    if (is.null(value)) return(NULL)
    if (!identical(value$key, key(x, kind)))
      return(list(issue = "Settings changed. Reopen this view to refresh it."))
    value$result
  }
  reactive({
    x <- req(record())
    Filter(
      Negate(is.null),
      list(
        summary = read_view(x, "summary"),
        visualize = read_view(x, "visualize")
      )
    )
  })
}

export_options <- function(ns, plan, formats, inputs) {
  if (inherits(plan, "error"))
    return(tags$p(class = "m13-warn", conditionMessage(plan)))
  tagList(
    checkboxGroupInput(
      ns("formats"),
      "Editable sources",
      format_choices,
      selected = formats,
      inline = TRUE,
      width = "100%"
    ),
    tags$div(
      class = "s3-inputs",
      plan_description(plan),
      if (isTRUE(plan$has_matches)) tags$p(class = "s3-private",
        if (plan$kind=="glc_local") "Include inputs for the selected lookup columns as CSV. Otherwise supply the exact local package and any matching tables listed in the ZIP." else
        if (plan$includes) "Including inputs adds the selected lookup columns as CSV. Otherwise supply the original tables as listed in the ZIP." else
          "Supply the original matching tables at the paths listed in the ZIP."),
      if (plan$includes)
        (function(...) source_options(..., live = plan$live))(
          ns("inputs"),
          if (plan$kind == "glc") source_label(plan$manifest) else if (plan$kind=="glc_local") "Include the original recording and package metadata" else
            paste0(
              "Include example input files (",
              format(round(plan$bytes / 1024^2, 1), trim = TRUE),
              " MiB before packing)"
            ),
          value = inputs,
          width = "100%"
        ),
      tags$p(
        class = "s3-private",
        if (plan$kind == "glc")
          tagList(
            source_warning(),
            tags$span(
              class = "s7-included",
              "R and Quarto can use the included files offline."
            )
          ) else
          "Keep the ZIP private. Sources can contain dataset names, IDs and annotations."
      ),
      if (plan$includes)
        tags$span(
          class = "s3-omitted",
          if (plan$kind == "glc")
            "R or Quarto needs internet access once to retrieve this selection at the saved revision." else
            "Include the files to run this example directly."
        )
    ),
    tags$p(
      class = "s3-empty m13-warn",
      role = "status",
      "Choose at least one source."
    ),
    start_button(ns("build"), "Prepare ZIP", "file-zipper")
  )
}

format_choices <- c(
  `R script (.R)` = "analysis.R",
  `Quarto source (.qmd)` = "analysis.qmd"
)

replay_result <- function(ns, z) {
  sel <- z$settings
  codes <- format_code(sel)
  size <- if (z$size > 1024^2) sprintf("%.1f MiB", z$size / 1024^2) else
    sprintf("%.0f KiB", z$size / 1024)
  tags$div(
    class = paste0("s3-complete s3-set-", codes),
    tags$div(
      class = "m13-box",
      tags$div(
        class = "m13-line",
        tags$strong(paste(
          paste(sel$formats, collapse = " + "),
          "\u00b7",
          size
        )),
        downloadButton(ns("download"), "Download ZIP", class = "btn-primary")
      ),
      if (length(z$missing))
        tags$details(
          tags$summary("Original files needed after unzipping"),
          if (any(grepl("(^|/)raw/", z$missing)))
            tags$p(
              "Use the raw folder shown below. The note inside lists the filenames."
            ),
          tags$ul(lapply(z$missing, tags$li))
        ) else
        tags$div(
          "Use the extracted folder as your working directory. ",
          if ("analysis.R" %in% sel$formats)
            tagList("Run ", tags$code("source(\"analysis.R\")"), " in R. "),
          if ("analysis.qmd" %in% sel$formats)
            "Render analysis.qmd with Quarto and knitr."
        )
    ),
    lapply(
      names(z$preview),
      function(f)
        tags$details(
          tags$summary(paste("Inspect", f)),
          tags$pre(
            tabindex = "0",
            `aria-label` = f,
            tags$code(paste(z$preview[[f]], collapse = "\n"))
          )
        )
    )
  )
}

result_scope <- function(views) {
  m <- views$metrics
  previous <- prior_scope(views[intersect(
    c("summary", "visualize"),
    names(views)
  )])
  if (is.null(m)) return(previous)
  s <- m$settings
  if (is.null(s))
    return(tagList(
      tags$div(class = "m13-warn", tags$strong("Metrics omitted. "), m$issue),
      previous
    ))
  ids <- card_numbers(s$cards$instance)
  n <- nrow(s$cards)
  excluded <- length(s$excluded)
  focus <- if (length(s$focus))
    paste("Focus", paste(ids[s$focus], collapse = ", "))
  details <- paste(
    c(
      if (m$restored) "Saved project settings" else "Last calculation",
      if (n == 1) "1 card" else paste(n, "cards"),
      focus,
      coverage_rule(s$minimum, s$cards$metric),
      if (excluded) paste(excluded, "time series excluded")
    ),
    collapse = " \u00b7 "
  )
  tagList(
    tags$div(
      class = "s4-scope",
      tags$div(tags$strong("Metrics \u00b7 "), details),
      if (isTRUE(m$draft))
        tags$div(
          class = "m13-warn",
          "Card edits are pending. Calculate again to include them."
        ),
      tags$details(
        tags$summary("Metric settings"),
        tags$div(
          class = "s5-cards",
          tabindex = "0",
          role = "region",
          `aria-label` = "Calculated card settings",
          lapply(seq_len(n), function(i) {
            card <- s$cards[i, ]
            groups <- metric_groups(s$grouping, card)$keys
            card$continuous <- card$metric %in%
              trace_metrics &&
              !any(groups %in% c("local_date", "recording_day"))
            card$n_people <- 1L
            keys <- grouping_keys(legacy = TRUE)[groups]
            if (
              "category" %in%
                groups &&
                length(s$grouping$other$category$columns)
            )
              keys[groups == "category"] <- paste(
                sub(
                  "^study_site$",
                  "Study site",
                  s$grouping$other$category$columns
                ),
                collapse = " + "
              )
            rule <- if (card$metric == "level") paste(card$setting, "h") else
              metric_setting(card)
            input <- if (card$metric %in% response_metrics) response_measurement(card) else if (card$metric == "mder")
              paste(card$numerator, card$denominator, sep = " / ") else
              card$variable
            tags$div(
              tags$strong(paste(ids[i], card$label, sep = " \u00b7 ")),
              tags$span(paste(
                input,
                rule,
                if (length(groups)) paste(keys, collapse = " + ") else "Pooled",
                sep = " \u00b7 "
              ))
            )
          })
        )
      )
    ),
    previous
  )
}

format_replay <- function(b, formats, title, objects) {
  folder <- b$folder
  has <- length(b$files) > 0L
  if (has) {
    jsonlite::write_json(
      unname(b$files),
      file.path(folder, "inputs.json"),
      auto_unbox = TRUE,
      pretty = TRUE
    )
    b$pkgs <- c(b$pkgs, "digest")
  }
  automatic <- vapply(b$files, function(f) f$download, TRUE)
  manual <- vapply(b$files, function(f) !f$included && !f$download, TRUE)
  companions <- c(
    if (!isTRUE(b$glc) || length(b$definitions)) "variables.json",
    c(if (has) "inputs.json", if (isTRUE(b$glc)) source_names),
    if (length(b$extra)) "support.R"
  )
  files <- c(
    paste0("companions <- ", literal(companions)),
    "if (!all(file.exists(companions))) stop(\"Use the extracted ZIP folder as the working directory. Missing files: \",",
    "  paste(companions[!file.exists(companions)], collapse = \", \"), call. = FALSE)",
    if (has) "inputs <- jsonlite::fromJSON(\"inputs.json\")",
    if (any(!automatic))
      c(
        if (any(automatic)) "for (i in which(!inputs$download)) {" else
          "for (i in seq_len(nrow(inputs))) {",
        "  file <- inputs$path[i]",
        "  if (!file.exists(file)) stop(\"Place the original file at \", file, \" and run again.\")",
        "  if (digest::digest(file = file, algo = \"sha256\") != inputs$sha256[i])",
        "    stop(\"Check the original version of \", file, \". Its contents have changed.\")",
        "}"
      )
  )
  methods_at <- unlist(b$where, use.names = FALSE)
  parts <- b$parts
  chunks <- c(
    unlist(b$methods, use.names = FALSE),
    vapply(parts, function(p) p$code, "")
  )
  system_pkgs <- c(
    "base",
    "stats",
    "utils",
    "tools",
    "grid",
    "graphics",
    "grDevices",
    "methods"
  )
  pkgs <- setdiff(
    unique(c(b$pkgs, if (any(grepl("rlang::", chunks, fixed = TRUE))) "rlang")),
    system_pkgs
  )
  if (!length(b$extra) && !any(grepl("lubridate::", chunks, fixed = TRUE)))
    pkgs <- setdiff(pkgs, "lubridate")
  script <- c(
    "## Packages ----",
    package_lines(pkgs),
    if (length(files)) c("", "## Input files ----", files)
  )
  report_pkgs <- union(
    pkgs,
    c(setdiff(b$report_pkgs, system_pkgs), "knitr", "gt")
  )
  quarto <- c(
    "---",
    sprintf("title: \"%s\"", title),
    if (length(b$extra))
      "subtitle: \"Applied analysis \u00b7 LightLogWeb\"" else
      "subtitle: \"From import to prepared readings\"",
    "engine: knitr",
    "format:",
    "  html:",
    "    code-fold: show",
    "    grid:",
    "      body-width: 870px",
    "      margin-width: 245px",
    "    code-copy: false",
    "    code-tools:",
    "      source: false",
    "      toggle: true",
    "    code-overflow: wrap",
    "    embed-resources: true",
    "    toc: true",
    "    toc-title: \"Analysis steps\"",
    "    include-in-header:",
    "      text: |",
    "        <style>",
    "        body {color:#143039; line-height:1.55}",
    "        #title-block-header {border-top:5px solid #0b6675; padding-top:1.2rem}",
    "        h1,h2 {letter-spacing:-.025em} main h2 {border:0; font-size:1.55rem}",
    "        main details summary,main a,#TOC a.active {color:#0b6675}",
    "        div.sourceCode {background:#f4f8f6; border-left:3px solid #b8c7c9}",
    "        main pre.sourceCode {font-size:.84rem; padding:.75rem}",
    "        #TOC a.nav-link.active {border-left-color:#0b6675}",
    "        main section > details {margin-bottom:.8rem} main > p a {font-weight:600}",
    "        main .cell-output-display {overflow-x:auto}",
    "        main .gt_table {width:100% !important; color:#102a33 !important; font:inherit !important; font-size:.94rem !important; font-variant-numeric:tabular-nums; border-color:#b8c7c9 !important}",
    "        main th.gt_col_heading {background:#e6efeb !important; color:#102a33 !important; font-weight:600 !important; vertical-align:bottom !important}",
    "        main th.gt_column_spanner_outer {background:#0b6675 !important; color:white !important; font-weight:600 !important}",
    "        main .gt_table td, main .gt_table th {word-break:normal !important; overflow-wrap:normal !important; padding:.48rem .6rem !important}",
    "        main .gt_table td {max-width:28rem; overflow-wrap:break-word !important}",
    "        main div[tabindex]:has(> table.gt_table):focus-visible {outline:3px solid #0b6675; outline-offset:-3px}",
    "        main details div:has(> table.gt_table) {max-height:min(34rem,75vh);overflow:auto;padding-top:0 !important}",
    "        main details .gt_table thead {position:sticky;top:0;z-index:1;background:#e6efeb;box-shadow:0 -1rem white} main details.code-fold:not([open]) {margin-bottom:.55rem}",
    "        </style>",
    "execute:",
    "  echo: true",
    "  message: false",
    "---",
    "",
    paste(
      c(
        "[Row counts](#row-counts)",
        if ("summary" %in% b$views) "[Summary](#exposure)",
        c(
          if ("metrics" %in% b$views) "[Metrics](#named-cards)",
          if ("visualize" %in% b$views) "[Visualize](#figure)"
        )
      ),
      collapse = " \u00b7 "
    ),
    if (length(b$omitted)) c("", b$omitted)
  )
  first_table <- TRUE
  for (i in seq_along(parts)) {
    part <- parts[[i]]
    show <- part$show
    fig <- length(show) && startsWith(show, "@")
    if (fig) show <- substring(show, 2L)
    helpers <- unlist(b$methods[methods_at == i], use.names = FALSE)
    helper <- if (length(helpers)) paste(helpers, collapse = "\n\n")
    step <- if (is.null(part$script)) part else part$script
    script <- c(
      script,
      "",
      paste0("## ", step$title, " ----"),
      if (length(step$prose)) paste0("# ", step$prose),
      if (length(helper)) c(helper, ""),
      step$code,
      if (fig && is.null(part$script))
        c(
          if (show == "figure") "print(caption)",
          sprintf("if (interactive() && !is.null(%s)) print(%s)", show, show),
          if (show == "figure") "print(readout)"
        ) else if (length(step$show)) paste0("print(", step$show, ")"),
      if (identical(show, "measure")) "print(means)"
    )
    table_setup <- NULL
    if (first_table && length(show)) {
      table_setup <- c(
        "# Give each table its own column IDs for screen readers.",
        "report_table <- function(data, id) {",
        "  labels <- names(data)",
        "  names(data) <- paste(id, make.names(labels, unique = TRUE), sep = \"_\")",
        "  gt::gt(data) |>",
        "    gt::cols_label_with(fn = function(x) labels[match(x, names(data))])",
        "}",
        ""
      )
      first_table <- FALSE
    }
    quarto <- c(
      quarto,
      "",
      paste0(
        "## ",
        part$title,
        if (part$title == "Rows through preparation") " {#row-counts}",
        if (part$title == "Summary \u00b7 Means and coverage") " {#exposure}",
        c(
          if (part$title == "Metrics \u00b7 Eligible time series")
            " {#named-cards}",
          if (identical(show, "figure")) " {#figure}"
        )
      ),
      "",
      if (length(part$prose)) c(part$prose, ""),
      if (i == 1L)
        c(
          "```{r}",
          "#| label: input-checks",
          "#| code-fold: true",
          "#| code-summary: \"Check software and input files\"",
          package_lines(report_pkgs),
          files,
          "```",
          ""
        ),
      if (length(helper))
        c(
          "```{r}",
          paste0("#| label: helpers-", i),
          "#| code-fold: true",
          "#| code-summary: \"Supporting R functions\"",
          helper,
          "```",
          ""
        ),
      "```{r}",
      paste0("#| label: stage-", i),
      if (part$title == "Import \u00b7 Verify the package")
        c(
          "#| code-fold: true",
          "#| code-summary: \"Check revision and files\""
        ) else if (fig)
        c(
          "#| code-fold: true",
          "#| code-summary: \"Plot settings and code\""
        ) else if (identical(show, "spacing"))
        c("#| code-fold: true", "#| code-summary: \"Sampling code\"") else
        "#| code-summary: \"R code\"",
      "#| message: false",
      part$code,
      part$report_tail,
      if (identical(show, "figure"))
        paste0("view_caption <- ", gt_table_code("caption")),
      if (fig)
        c(
          "```",
          "",
          "```{r}",
          "#| echo: false",
          "#| fig-width: 8",
          paste0("#| fig-height: ", b$heights[[show]]),
          if (show == "figure")
            "#| fig-alt: \"The selected Visualize view with its measurement, scope and values in adjacent tables.\"" else
            "#| fig-alt: \"Distribution for included dates. Values by participant and date follow in the date table.\""
        ),
      if (fig)
        c(
          if (show == "figure") "view_caption",
          sprintf(
            "if (!is.null(%s)) print(%s) else cat(\"No included days in the plotted selection.\")",
            show,
            show
          )
        ),
      "```",
      if (!fig && length(show)) {
        id <- if (show == "split_counts") paste0(show, i) else show
        c("", table_chunk(show, table_setup, id))
      },
      if (length(part$check)) c("", part$check)
    )
  }
  data_name <- objects$timeseries
  {
    meta_name <- objects$metadata
    if (isTRUE(b$package_metadata)) {
      package_name <- sub("_metadata$", "_glc.metadata", meta_name)
      b$notes <- c(
        b$notes,
        paste(
          package_name,
          "contains the original package metadata. It may identify people outside the selection."
        ),
        if (isTRUE(b$glc))
          paste0(
            "See ",
            meta_name,
            "$glc for the selection and separate LightLogWeb edits."
          ) else "Appended GLC inputs are listed by input folder."
      )
    }
  }
  contents <- c(
    "imported = imported, flow = flow, variables = metadata,",
    if (isTRUE(b$glc))
      "measurement = measurement, sampling = sampling, glc = glc" else
      "measurement = measurement, sampling = sampling"
  )
  if (length(b$extra))
    contents <- c(
      contents[1],
      paste0(contents[2], ","),
      paste(b$extra, collapse = ", ")
    )
  has_summary <- "summary" %in% b$views
  has_view <- "visualize" %in% b$views
  day_view <- identical(b$visual$view, "day")
  if ("analysis.R" %in% formats) {
    fields <- c(
      "imported = imported, flow = flow, variables = metadata",
      if (isTRUE(b$glc))
        "measurement = measurement, sampling = sampling, glc = glc" else
        "measurement = measurement, sampling = sampling",
      if (has_summary)
        c(
          "daily = daily, files = basis$files",
          "chart = c(chart, list(marks = marks, bin_edges = result$bin_edges))",
          if (isTRUE(b$hierarchy))
            "group_path = result$path, subgroups = result$children"
        ),
      c(
        if (has_view) "visualize = exposure_view",
        if ("metrics" %in% b$views) "metric_intervals = recordings$grid"
      )
    )
    body <- strsplit(lines_of(script), "\n", fixed = TRUE)[[1]]
    body <- sub("[[:blank:]]+$", "", body)
    script <- c(
      paste0("# LightLogWeb \u00b7 ", title),
      "# From another directory, use source(\"path/to/analysis.R\", chdir = TRUE).",
      c(
        paste0("# ", data_name, " holds the final readings."),
        if ("metrics" %in% b$views)
          paste0(
            "# ",
            objects$metrics,
            " holds results by card and group. Use attr(",
            objects$metrics,
            ", \"settings\") for the calculation settings."
          )
      ),
      c(
        paste0(
          "# ",
          meta_name,
          " holds the import, variables, row counts and sampling."
        ),
        if (isTRUE(b$package_metadata))
          paste0(
            "# ",
            package_name,
            " holds the original GLC package metadata."
          )
      ),
      if (has_summary)
        paste0("# ", objects$summary, " holds the current Summary results."),
      "",
      "local({",
      ifelse(nzchar(body), paste0("  ", body), ""),
      "",
      "  ## Continue in R ----",
      "  list(",
      c(
        c(
          paste0("    ", data_name, " = prepared,"),
          if (isTRUE(b$package_metadata))
            paste0("    ", package_name, " = glc_metadata,")
        ),
        if ("metrics" %in% b$views)
          paste0("    ", objects$metrics, " = metrics,")
      ),
      paste0("    ", meta_name, " = list("),
      paste0("      ", paste(fields, collapse = ",\n      ")),
      if (has_summary)
        c(
          "    ),",
          paste0("    ", objects$summary, " = list("),
          "      days = result$days, people = result$people, groups = result$groups,",
          "      overall = result$overall, variable = result$variable, label = result$label,",
          "      focus = result$focus, metrics = result$metric, unit = result$unit,",
          "      zone = result$zone, trace = trace_day"
        ),
      "    )",
      "  )",
      "}) |> list2env(envir = environment())"
    )
    writeLines(script, file.path(folder, "analysis.R"), useBytes = TRUE)
  }
  if ("analysis.qmd" %in% formats) {
    pkgs <- report_pkgs
    quarto <- c(
      quarto,
      "",
      c(
        sprintf(
          paste0(
            "In R, `%s` contains the readings and `%s` holds the import, sampling and metadata.",
            if (isTRUE(b$package_metadata))
              paste0(" `", package_name, "` holds the original GLC metadata.")
          ),
          data_name,
          meta_name
        ),
        if ("metrics" %in% b$views)
          sprintf(
            "`%s` keeps the full result for each card and group, including exclusions. See `attr(%s, \"settings\")$cards` for the settings.",
            objects$metrics,
            objects$metrics
          )
      ),
      "",
      "```{r}",
      "#| label: handoff",
      "#| code-fold: true",
      "#| code-summary: \"R objects\"",
      c(
        c(
          paste0(data_name, " <- prepared"),
          if (isTRUE(b$package_metadata))
            paste0(package_name, " <- glc_metadata")
        ),
        if ("metrics" %in% b$views) paste0(objects$metrics, " <- metrics")
      ),
      paste0(meta_name, " <- list("),
      paste0("  ", contents),
      ")",
      "```",
      "",
      "```{=html}",
      "<script>",
      "  // Give only scrollable tables a keyboard stop, including inside opened details.",
      "  for (const table of document.querySelectorAll(\"main table.gt_table\")) {",
      "    const box = table.parentElement;",
      "    const label = table.closest(\"details\")?.querySelector(\"summary\") ||",
      "      table.closest(\"section\")?.querySelector(\"h2\");",
      "    const focusTable = () => {",
      "      const scrolls = box.scrollWidth > box.clientWidth || box.scrollHeight > box.clientHeight;",
      "      if (scrolls) {",
      "        box.tabIndex = 0;",
      "        box.setAttribute(\"role\", \"region\");",
      "        box.setAttribute(\"aria-label\", label?.textContent.trim() || \"Data table\");",
      "      } else {",
      "        for (const attr of [\"tabindex\", \"role\", \"aria-label\"]) box.removeAttribute(attr);",
      "      }",
      "    };",
      "    focusTable();",
      "    const observer = new ResizeObserver(focusTable);",
      "    observer.observe(box);",
      "    observer.observe(table);",
      "  }",
      "</script>",
      "```"
    )
    writeLines(quarto, file.path(folder, "analysis.qmd"), useBytes = TRUE)
  }
  required <- vapply(b$files[manual], `[[`, "", "path")
  writeLines(
    c(
      "LightLogWeb | Editable analysis",
      "",
      "Keep this folder private. It can contain identifiers, annotations and original readings.",
      "Extract the ZIP and use the extracted folder as the working directory.",
      if (length(required))
        c(
          "Restore these original files before running either source",
          paste0("  ", required)
        ) else if (!any(automatic))
        if (!isTRUE(b$package_metadata))
          "All required input files are included or available in the named R packages.",
      unique(b$notes),
      "",
      if ("analysis.R" %in% formats)
        c(
          c(
            "In R, run source(\"analysis.R\") from this folder.",
            "From another directory, use source(\"path/to/analysis.R\", chdir = TRUE) with the actual path."
          ),
          "A successful run creates or replaces the following objects.",
          sprintf(
            "%s holds the final readings. Run dplyr::group_vars(%s) to inspect groups.",
            data_name,
            data_name
          ),
          sprintf(
            "%s holds the imported table, flow, variables, measurement and sampling.",
            meta_name
          ),
          sprintf(
            "Use %s$variables to compare the source and applied labels and units.",
            meta_name
          ),
          if (has_summary)
            paste0(
              objects$summary,
              " holds the current Summary. The metrics field names the selected measure."
            ),
          c(
            if ("metrics" %in% b$views)
              paste0(
                objects$metrics,
                " contains the results. Use attr(",
                objects$metrics,
                ", \"settings\")$cards for one row of settings per card."
              ),
            "Spaces and punctuation become underscores. Similar names can refer to the same objects."
          )
        ),
      if ("analysis.qmd" %in% formats)
        "In Quarto, render analysis.qmd with knitr from this folder.",
      "variables.json separates source descriptions from the applied labels and units.",
      if (length(b$extra))
        c(
          "support.R contains the calculation and plot helpers used by these sources.",
          "The full time series stays intact. Each view retains its own selection.",
          if (
            has_summary &&
              "analysis.R" %in% formats
          )
            paste0(
              meta_name,
              "$daily records the applied settings, including weighting and coverage."
            ),
          if (has_summary && "analysis.qmd" %in% formats)
            paste0(
              "In the report, ",
              meta_name,
              "$summary holds the Summary results and plot data."
            ),
          if (has_view)
            paste0(
              meta_name,
              "$visualize holds the view settings, values and readout."
            ),
          if (
            day_view &&
              "analysis.R" %in% formats
          )
            if (isTRUE(b$visual$whole_day))
              "R returns the whole-day summary and comparison. Choose Quarto for the day profile plot." else
              "R returns the inspected interval and comparison. Choose Quarto for the day profile plot."
        ),
      "Named Metrics cards are separate from Summary.",
      "",
      R.version.string,
      vapply(pkgs, function(p) paste(p, as.character(packageVersion(p))), "")
    ),
    file.path(folder, "README.txt")
  )
}

replay_title <- function(origin, raw, revision) {
  label <- switch(
    origin$kind,
    logger = origin$title,
    table = {
      ids <- dplyr::n_distinct(raw$Id, na.rm = TRUE)
      paste(
        "MeLiDos \u00b7",
        ids,
        if (ids == 1) "participant ID" else "participant IDs"
      )
    },
    glc_local = ,
    glc = paste(
      "GLC",
      origin$manifest$details$schema_version,
      "\u00b7",
      length(origin$manifest$original_filenames),
      if (length(origin$manifest$original_filenames) == 1L) "file" else "files"
    ),
    sample = "LightLogR sample",
    append = paste("Append \u00b7", length(origin$children), "inputs")
  )
  stopifnot(
    length(label) == 1L,
    grepl("^[a-zA-Z0-9 _\u00b7.]+$", label),
    length(revision) == 1L,
    is.numeric(revision),
    is.finite(revision)
  )
  paste0(
    label,
    if (length(origin$splits)) " \u00b7 Split",
    " \u00b7 r",
    as.integer(revision)
  )
}

plan_description <- function(plan) {
  if (identical(plan$kind, "glc") && isTRUE(plan$includes))
    return(source_scope(plan$manifest, editable = TRUE))
  previous_description(plan)
}

reject_export <- function(text)
  stop(errorCondition(text, class = "unsupported_export"))

format_code <- function(sel) {
  paste0(
    as.integer("analysis.R" %in% sel$formats),
    as.integer("analysis.qmd" %in% sel$formats),
    as.integer(sel$inputs)
  )
}

prior_scope <- function(views) {
  describe <- function(key, label) {
    entry <- views[[key]]
    if (is.null(entry)) return(NULL)
    if (length(entry$issue))
      return(tags$div(
        class = "m13-warn",
        tags$strong(paste(label, "omitted. ")),
        entry$issue
      ))
    s <- entry$settings
    if (key == "summary") {
      n <- length(s$participant_ids)
      description <- c(
        s$label,
        summary_focus_labels[[s$focus]],
        if (n == 1L)
          paste(
            "1 participant",
            unlist(s$participant_ids, use.names = FALSE)
          ) else paste(n, "participants"),
        paste0(s$minimum_coverage_percent, "% daily minimum"),
        if (s$weighting == "groups")
          if (is.null(s$category) && !s$hierarchy) "equal participants" else
            "equal groups" else "equal days",
        unlist(s$group_path),
        switch(
          s$plot,
          dots = "dots",
          hist = "histogram",
          hist_groups = if (s$histogram_layout == "stacked")
            "stacked histogram" else "grouped histogram"
        ),
        if (length(s$page)) paste("plot page", s$page)
      )
    } else {
      description <- c(
        switch(
          s$view,
          map = "Exposure map",
          typical = "Typical day",
          day = "Day profile (plot in Quarto)",
          overview = "Recording overview",
          coverage = "Recording coverage",
          patterns = s$pattern
        ),
        s$rendered_label,
        if (
          s$view == "map" || s$view == "patterns" && s$pattern == "distribution"
        )
          unlist(s$display_groups) else if (s$view == "typical")
          c(typical_label(s$typical), typical_text(s$typical), paste(s$bin_seconds / 60, "min"),
            if (isTRUE(s$whole_day)) "Whole day")
        else if (s$view == "overview")
          c(s$file, s$date, if (s$overview_axis == "elapsed") "From start" else "Calendar dates")
        else c(s$file, s$date),
        if (s$view == "day")
          c(
            if (isTRUE(s$whole_day)) "Whole day" else paste(
              visualization_clock(s$start_seconds),
              visualization_clock(s$start_seconds + s$bin_seconds),
              sep = " to "
            ),
            s$geometry
          ),
        if (
          !s$view %in% c("coverage", "overview") && !(s$view == "patterns" && s$pattern == "gaps")
        )
          if (s$view == "map" && s$bands) "bands" else paste(s$scale, "scale"),
        if (s$day_only) "selected day only"
      )
    }
    tags$div(
      tags$strong(paste0(label, " \u00b7 ")),
      paste(description, collapse = " \u00b7 ")
    )
  }
  tags$div(
    class = "s4-scope",
    describe("summary", "Summary"),
    describe("visualize", "Visualize"),
    if (length(views) < 2L)
      tags$div(
        class = "m13-muted",
        paste(
          "Open",
          switch(
            names(views)[1] %||% "",
            summary = "Visualize",
            visualize = "Summary",
            "Summary or Visualize"
          ),
          "to include its current view."
        )
      )
  )
}

prepare_book <- function(b, x, raw, data) {
  active <- Filter(function(step) isTRUE(step$enabled), x$recipe$steps)
  spec <- x$analysis_settings$initial_grouping %||% new_grouping_spec()
  ctx <- list(
    columns = names(raw),
    identity_columns = preparation_identity_columns(raw),
    grouping_source_id = grouping_single_source_id(x)
  )
  if (
    any(vapply(
      active,
      function(step)
        step$type %in% c("select_variables", "add_metadata", "add_photoperiod", "match_table"),
      logical(1)
    ))
  )
    ctx <- preparation_context(x, raw)
  public <- if (any(vapply(active, function(s) s$type == "match_table", logical(1)))) spec else
    new_grouping_spec("participant", spec$timezone)
  internal <- needs_partitions(active) &&
    !is.null(x$analysis_settings$initial_grouping)
  first_group <- length(active) && active[[1L]]$type == "grouping"
  first_select <- length(active) && active[[1L]]$type == "select_variables"
  input_groups <- dplyr::group_vars(raw)
  current <- if (internal) spec else public
  initialized <- !first_group
  initial <- if (initialized)
    group_lines(
      b,
      current,
      ctx,
      input = "imported",
      native = !internal,
      existing = input_groups
    )
  direct_select <- first_select && identical(initial, "prepared <- imported")
  b$add(
    "Prepare",
    c(
      if (!direct_select) initial,
      "flow <- data.frame(Stage = \"Import\", Rows = nrow(imported))"
    ),
    if (internal)
      paste(
        group_text(spec),
        "This grouping applies to the preparation calculation."
      ) else if (!length(active)) "Keep the imported readings and gaps." else
      NULL
  )
  generated <- initialized && internal && length(spec$keys) > 0L
  measurements <- setdiff(names(raw), c("Datetime", ctx$identity_columns))
  simple_numeric <- length(measurements) > 0L &&
    all(vapply(
      raw[measurements],
      function(y)
        is.numeric(y) &&
          !is.object(y),
      logical(1)
    ))
  map <- preparation_call_map()
  {
    ctx$direct_gap <- direct_gap(active, raw, data)
    epoch <- NULL
  }
  for (i in seq_along(active)) {
    step <- active[[i]]
    type <- step$type
    a <- preparation_arguments(type, step$parameters$arguments)
    label <- map$label[match(type, map$type)]
    if (type == "grouping")
      label <- paste(
        "Grouping",
        switch(a$action, set = "Set", add = "Add", remove = "Remove"),
        sep = " \u00b7 "
      )
    stopifnot(length(label) == 1L, !is.na(label))
    text <- NULL
    if (type == "grouping") {
      previous <- if (!initialized) input_groups else if (!length(current$keys))
        character() else if (
        !generated && identical(current$keys, "participant")
      )
        "Id" else NULL
      spec <- preparation_change_grouping(spec, a)
      public <- preparation_change_grouping(public, a)
      remaining <- active[seq_along(active) > i]
      internal <- !isTRUE(ctx$direct_gap) && needs_partitions(remaining)
      current <- if (internal) spec else public
      text <- group_text(current)
      code <- group_lines(
        b,
        current,
        ctx,
        reset = generated,
        input = if (initialized) "prepared" else "imported",
        native = !internal,
        existing = previous
      )
      generated <- (internal && length(current$keys) > 0L) ||
        any(!current$keys %in% c("participant", "category")) ||
        isTRUE(current$other$category$include_unused)
      initialized <- TRUE
    } else {
      ctx$grouping <- spec
      ctx$partitions <- current$keys
      ctx$numeric_only <- simple_numeric &&
        !length(current$keys) &&
        identical(ctx$columns, names(raw))
      if (
        type %in%
          c(
            "match_table",
            "add_metadata",
            "add_photoperiod",
            "gaps",
            "annotate",
            "select_variables",
            "transform",
            "calibrate",
            "invalidate"
          )
      )
        simple_numeric <- FALSE
      expansion <- isTRUE(current$other$category$include_unused)
      refresh <- type %in%
        c("gaps", "aggregate") ||
        (type %in%
          c("timezone", "dst") &&
          any(
            !current$keys %in%
              c("participant", "category", "source", "recording", "numeric_bin")
          )) ||
        (type %in%
          c(
            "annotate",
            "calibrate",
            "invalidate",
            "variability",
            "transform"
          ) &&
          any(current$keys %in% c("category", "numeric_bin")))
      code <- c(
        if (expansion)
          "prepared <- group_by(prepared, across(all_of(group_vars(prepared))), .drop = TRUE)",
        if (direct_select && i == 1L)
          sprintf(
            "prepared <- imported |> select(all_of(%s))",
            literal(preparation_selected_columns(ctx, a))
          ) else
          step_code(b, type, a, ctx, step$parameters$mapping_version, epoch)
      )
      if (type == "aggregate")
        epoch <- a$length * preparation_coverage_seconds(a$unit)
      if (
        type %in%
          c(
            "match_table",
            "add_metadata",
            "add_photoperiod",
            "select_variables",
            "annotate",
            "invalidate",
            "calibrate",
            "variability",
            "transform"
          ) &&
          !is.null(ctx$variables)
      )
        ctx <- preparation_recipe_context(ctx, new_recipe(list(step)))
      if (
        (refresh || expansion) &&
          length(current$keys) &&
          !(type == "gaps" && internal && i == length(active))
      ) {
        code <- c(
          code,
          group_lines(
            b,
            current,
            ctx,
            reset = generated,
            native = !internal,
            existing = if (
              type %in%
                c("gaps", "aggregate")
            )
              character() else NULL
          )
        )
      }
      text <- switch(
        type,
        annotate = "Match fixed selections by recording and instant. Recheck threshold rules on the readings at this step.",
        invalidate = "Keep the rows and mark the selected measurements missing.",
        calibrate = "Apply the multiplier and offset to the selected measurement.",
        dates = "Keep both boundary dates.",
        datetimes = "Include the start and stop before the end.",
        gaps = if (
          length(gap_categories(spec, step$parameters$mapping_version))
        )
          "New timestamps keep the active categories. Light readings stay missing." else
          "Added timestamps make gaps explicit. Measurements stay missing.",
        aggregate = if (b$by_participant)
          "Each bin combines readings within a participant and the active groups." else
          "This saved recipe bins each source file separately.",
        coverage = if (a$basis %in% c("full_day", "observed_span"))
          "Check coverage by local day within each group. Keep the original rows of qualifying days." else
          "Check coverage for each entire group. Keep rows from qualifying groups.",
        timezone = if (a$method == "with")
          "Change the local clock display while preserving instants." else
          "Reinterpret the wall clock in the new time zone.",
        add_photoperiod = if (a$method == "manual")
          "Use the entered latitude and longitude for every recording. Keep the chosen column names." else
          "Calculate dawn, dusk, day length and day or night at each recording\u2019s location.",
        match_table = if (!is.null(a$point)) point_description(a) else if (!is.null(a$state))
          paste("Keep each timestamp. Attach the recorded label only within its window.", state_description(a)) else
          "Keep all recording rows. Match exact keys to at most one table row. Blank keys never match.",
        add_metadata = if (a$layer == "source")
          "Match the original field by recording identity." else
          "Match the field including applied edits by recording identity.",
        select_variables = if (a$mode == "necessary")
          "Keep the focus measurement and fields required for grouping and recording identity.",
        NULL
      )
    }
    code <- c(
      code,
      sprintf(
        "flow <- add_row(flow, Stage = %s, Rows = nrow(prepared))",
        literal(label)
      )
    )
    b$add(sprintf("Prepare %d \u00b7 %s", i, label), code, text)
  }
  if (
    !identical(
      grouping_migrate_spec(spec),
      grouping_migrate_spec(grouping_applied_spec(x))
    )
  )
    reject_export(
      "The final grouping differs from the applied steps. Reapply grouping in Prepare."
    )
  b$add(
    "Groups",
    c(
      if (internal && length(spec$keys))
        group_lines(b, public, ctx, reset = generated, native = TRUE),
      "group_sizes <- group_size(prepared)",
      "group_counts <- data.frame(Groups = length(group_sizes), Empty = sum(group_sizes == 0),",
      "                           Participants = n_distinct(prepared$Id, na.rm = TRUE))"
    ),
    if (identical(public$keys, "participant"))
      "The time series is grouped by participant (Id)." else group_text(public),
    show = "group_counts"
  )
  public
}

series_for <- function(d) {
  group_by(d, across(all_of(union(group_vars(d), "Id"))), .drop = TRUE)
}

epoch_seconds <- function(x) {
  times <- data.frame(Datetime = sort(unique(x)))
  as.numeric(LightLogR::dominant_epoch(times)$dominant.epoch[1])
}

lines_of <- function(...) paste(c(...), collapse = "\n")

literal <- function(x) {
  if (is.null(x)) return("NULL")
  if (is.factor(x)) x <- as.character(x)
  if (inherits(x, "Date"))
    return(sprintf("as.Date(%s)", literal(as.character(x))))
  if (inherits(x, "POSIXct"))
    return(sprintf(
      "as.POSIXct(%s, origin = \"1970-01-01\", tz = \"UTC\")",
      literal(as.numeric(x))
    ))
  if (
    !is.atomic(x) ||
      !typeof(x) %in% c("character", "integer", "double", "logical")
  )
    reject_export("A setting cannot be written as plain data.")
  if (!length(x)) return(paste0(typeof(x), "()"))
  if (is.character(x)) {
    values <- encodeString(enc2utf8(x), quote = "\"", na.encode = FALSE)
    for (code in c(96L, 60L, 62L, 123L, 125L, 8232L, 8233L))
      values <- gsub(
        intToUtf8(code),
        sprintf("\\u%04x", code),
        values,
        fixed = TRUE
      )
    values[is.na(x)] <- "NA_character_"
  } else if (is.double(x)) {
    values <- vapply(
      as.numeric(x),
      function(n) {
        if (is.na(n)) return("NA_real_")
        simple <- as.character(n)
        if (identical(as.numeric(simple), n)) simple else sprintf("%.17g", n)
      },
      ""
    )
  } else {
    values <- as.character(x)
    values[is.na(x)] <- if (is.integer(x)) "NA_integer_" else "NA"
  }
  if (length(values) == 1L) return(unname(values))
  paste0("c(", paste(values, collapse = ", "), ")")
}

needs_time_cleanup <- function(data, keys) {
  time <- as.numeric(data$Datetime)
  if (anyNA(time)) return(TRUE)
  if (!is.unsorted(time, strictly = TRUE)) return(FALSE)
  recordings <- dplyr::group_by(
    data,
    dplyr::across(dplyr::all_of(keys)),
    .drop = TRUE
  )
  any(vapply(
    dplyr::group_rows(recordings),
    function(i) is.unsorted(time[i], strictly = TRUE),
    TRUE
  ))
}

gt_table_code <- function(name, id = name) {
  if (
    !name %in% c("card_index", "card_preview", "all_results", "intervals_used")
  )
    return(prior_table(name, id))
  if (name %in% c("card_preview", "all_results"))
    return(sprintf(
      "report_table(%s, \"%s\") |> gt::fmt_integer(columns = \"%s_Readings.used\")",
      name,
      id,
      id
    ))
  sprintf("report_table(%s, \"%s\")", name, id)
}

table_chunk <- function(name, setup = NULL, id = name) {
  lines_of(
    "```{r}",
    "#| code-fold: true",
    "#| code-summary: \"Table formatting\"",
    setup,
    gt_table_code(name, id),
    "```"
  )
}

describe_variables <- function(variables, fields) {
  describe <- function(value, edited, missing, conflict) {
    keep <- !is.na(value) & nzchar(value)
    values <- unique(value[keep])
    layers <- rep("Immutable source", length(value))
    layers[edited %in% TRUE] <- "LightLogWeb overlay"
    origin <- unique(layers[keep])
    if (any(!keep)) origin <- c(origin, "Not specified")
    varies <- length(values) > 1 || (any(keep) && any(!keep))
    list(
      value = if (varies) conflict else if (length(values)) values[1] else
        missing,
      source = paste(origin, collapse = " + "),
      conflict = varies
    )
  }
  by_name <- split(variables, variables$name)
  dplyr::bind_rows(lapply(fields, function(field) {
    rows <- by_name[[field]]
    if (is.null(rows)) rows <- variables[NA_integer_, ]
    label <- describe(rows$label, rows[["label_edit"]], field, field)
    unit <- describe(
      rows$unit,
      rows[["unit_edit"]],
      "unit not specified",
      "varies by retained source"
    )
    cal <- describe(
      rows$calibration,
      FALSE,
      "not specified",
      "varies by retained source"
    )
    data.frame(
      variable = field,
      label = label$value,
      unit = unit$value,
      label_source = label$source,
      unit_source = unit$source,
      calibration = cal$value,
      conflict = label$conflict || unit$conflict || cal$conflict
    )
  }))
}

piece <- function(
  title,
  code,
  prose = NULL,
  show = NULL,
  check = NULL,
  report_tail = NULL,
  script = NULL
) {
  code <- code[
    !code %in%
      c(
        "stopifnot(packageVersion(\"glcdp\") == \"1.3.0\")",
        "stopifnot(!anyNA(from_file))",
        "stopifnot(identical(sun$Datetime, prepared$Datetime[timed]))"
      )
  ]
  code <- code[!endsWith(code, " | is.finite(calibrated)))")]
  code[
    code == "stopifnot(!anyNA(prepared$Datetime))"
  ] <- "if (anyNA(prepared$Datetime)) stop(\"A local time cannot be represented in the chosen zone.\")"
  code[
    code ==
      "stopifnot(all(is.na(value) | (is.finite(value) & is.finite(changed))))"
  ] <- "if (any(!is.na(value) & (!is.finite(value) | !is.finite(changed)))) stop(\"The selected transformation requires finite values.\")"
  if (title == "Import \u00b7 Verify the package") {
    code[
      code == "stopifnot(recording %in% paths, !anyDuplicated(paths))"
    ] <- "if (!recording %in% paths || anyDuplicated(paths)) stop(\"Restore the original inputs.json to identify the GLC recording.\")"
    code[
      code ==
        "if (source_dir != package_dir) stopifnot(setequal(received$path, paths))"
    ] <- "if (source_dir != package_dir && !setequal(received$path, paths)) stop(\"The download differs from the selected GLC files. Retry in a fresh folder.\")"
    code[
      code ==
        "  stopifnot(!file.exists(package_dir), file.rename(source_dir, package_dir))"
    ] <- "  if (file.exists(package_dir) || !file.rename(source_dir, package_dir)) stop(\"Could not save the checked GLC files. Retry in a fresh folder.\")"
  }
  part <- parent_piece(title, code, prose, show, check)
  part$report_tail <- report_tail
  part$script <- script
  part
}

previous_description <- function(plan) {
  if (plan$kind == "append")
    return(tagList(lapply(plan$children, plan_description)))
  tags$div(
    tags$strong(plan$title),
    if (length(plan$splits)) paste(" \u00b7 Split", length(plan$splits)),
    if (plan$kind == "glc")
      tags$p(
        "On first run, R or Quarto downloads the selected recording and metadata to glc/ at the original revision. Internet access is required once."
      ),
    if (plan$kind=="glc_local") tags$p("Run offline with included files or place the exact local package in glc/. Package metadata can include other participants."),
    if (plan$kind == "logger" && !plan$includes)
      tags$p(
        "After unzipping, open raw/ and follow \u201cStore raw files here.txt\u201d to add your original files."
      ),
    NULL
  )
}

direct_gap <- function(active, raw, data) {
  if (
    length(active) != 2L ||
      active[[1L]]$type != "grouping" ||
      active[[2L]]$type != "gaps" ||
      "is.implicit" %in%
        names(raw)
  )
    return(FALSE)
  group <- active[[1L]]$parameters$arguments
  gap <- active[[2L]]$parameters
  if (
    group$action != "set" ||
      !identical(group$keys, c("category", "participant")) ||
      !length(group$other$category$columns) ||
      isTRUE(group$other$category$include_unused) ||
      gap$mapping_version != 2L ||
      gap$arguments$bounds != "recording" ||
      gap$arguments$epoch != "dominant"
  )
    return(FALSE)
  fields <- union(
    group$other$category$columns,
    preparation_identity_columns(raw)
  )
  if (any(fields %in% c("Id2", "difftime", "group.indices", "dominant.epoch")))
    return(FALSE)
  rows <- dplyr::group_rows(dplyr::group_by(
    raw,
    dplyr::across(dplyr::all_of(fields)),
    .drop = TRUE
  ))
  if (!length(rows) || any(lengths(rows) < 2L)) return(FALSE)
  t <- as.numeric(raw$Datetime)
  if (
    any(vapply(
      rows,
      function(i) is.unsorted(t[i], strictly = TRUE),
      logical(1)
    ))
  )
    return(FALSE)
  order <- unlist(rows, use.names = FALSE)
  retained <- !data$is.implicit
  all(vapply(
    c(fields, "Datetime"),
    function(n) identical(raw[[n]][order], data[[n]][retained]),
    logical(1)
  ))
}

group_text <- function(spec) {
  if (!length(spec$keys)) return("All observations form one group.")
  keys <- grouping_keys(legacy = TRUE)[spec$keys]
  if ("category" %in% spec$keys)
    keys[spec$keys == "category"] <- if (
      identical(spec$other$category$columns, "study_site")
    )
      "Categories (study_site)" else "Categories"
  paste0("Group by ", paste(keys, collapse = " and "), ".")
}

needs_partitions <- function(steps) {
  for (step in steps) {
    if (step$type == "grouping") break
    if (
      step$type %in%
        c("coverage", "aggregate", "gaps", "dst", "variability", "match_table") ||
        (step$type == "duration" &&
          identical(step$parameters$arguments$scope, "group"))
    )
      return(TRUE)
  }
  FALSE
}

metric_constants <- function(x, s) {
  cards <- s$cards
  data <- dataset_prepared_data(x)
  vars <- setdiff(
    dashboard_numeric_focus_variables(data),
    grep("^\\.llw_", names(data), value = TRUE)
  )
  meta <- lapply(vars, function(v) dashboard_variable_metadata(x, v))
  units <- vapply(meta, function(m) trimws(metadata_display_unit(m$unit)), "")
  units[tolower(units) %in% c("lx", "lux")] <- "lx"
  units[vapply(
    meta,
    function(m) isTRUE(m$conflict),
    TRUE
  )] <- "unit not specified"
  labels <- measurement_labels(x, vars, meta)
  vars_used <- intersect(vars, metric_input_columns(cards))
  fields <- stats::setNames(paste0(labels, " (", units, ")"), vars)[vars_used]
  origins <- stats::setNames(
    lapply(
      vars_used,
      function(key)
        preparation_variable_lineage(x$recipe)[[key]]$source %||%
          key
    ),
    vars_used
  )
  sources <- lapply(x$provenance$append_merge$source_records, function(f) {
    list(
      dataset_id = f$dataset_id,
      mapping = f$mapping[c("measurement_target", "optional_targets")],
      unmapped_rows = f$unmapped_rows[intersect(
        unlist(origins),
        names(f$unmapped_rows)
      )]
    )
  })
  options <- list(
    groups = s$grouping,
    variables = fields,
    units = stats::setNames(units, vars)[vars_used],
    response_channels = response_channels(x, vars_used),
    source_id = if (any(s$grouping$keys %in% c("source", "recording")))
      grouping_single_source_id(x),
    sources = sources,
    origins = origins,
    focus = s$focus,
    numbers = card_numbers(cards$instance),
    cards = stats::setNames(
      lapply(
        seq_len(nrow(cards)),
        function(i) as.list(cards[i, , drop = FALSE])
      ),
      cards$instance
    )
  )
  types <- unique(ifelse(
    cards$metric %in% c("mean", "last"),
    "first",
    cards$metric
  ))
  list(
    metric_context = options,
    card_types = lapply(
      card_types[types],
      function(e)
        e[c("consecutive", "minimum", "scope", "outputs", "pool_people")]
    ),
    trace_metrics = trace_metrics,
    response_metrics = response_metrics,
    response_fields = response_fields,
    barroso_units = barroso_units,
    barroso_fields = barroso_fields,
    window_fields = window_fields,
    channel_absence = channel_absence
  )
}

prior_table <- function(name, id = name) {
  format <- switch(
    name,
    measure = c(
      "gt::cols_label(measure_Participants = \"Selected\", measure_Available = \"In dataset\", measure_Days = \"Considered\")",
      "gt::tab_spanner(\"Participants\", columns = c(measure_Participants, measure_Available))",
      "gt::tab_spanner(\"Participant-days\", columns = c(measure_Included, measure_Days))",
      "gt::fmt_integer(columns = c(measure_Participants, measure_Available, measure_Included, measure_Days))"
    ),
    measurement = "gt::cols_label(measurement_variable = \"Variable\", measurement_label = \"Label\", measurement_unit = \"Unit\", measurement_unit_source = \"Unit source\")",
    spacing = c(
      "gt::cols_label(spacing_seconds = \"Usual interval (s)\", spacing_regular = \"Even spacing\", spacing_recordings = \"Time series\")",
      "gt::fmt_tf(columns = spacing_regular, true_val = \"Yes\", false_val = \"No\")",
      "gt::sub_missing(columns = spacing_seconds, missing_text = \"Unknown\")"
    ),
    daily_rule = "gt::cols_label(daily_rule_Minimum = \"Daily minimum\", daily_rule_Rows_without_ID_or_time = \"Rows without ID or time\")",
    group_counts = c(
      "gt::cols_label(group_counts_Empty = \"Empty groups\")",
      "gt::fmt_integer(columns = everything())"
    ),
    split_counts = "gt::fmt_integer(columns = everything())",
    flow = c(
      "gt::fmt_integer(columns = c(flow_Rows, flow_Change))",
      "gt::sub_missing(columns = flow_Change, missing_text = \"\u2013\")"
    ),
    trace_day = "gt::fmt_integer(columns = where(is.integer))",
    readout = "gt::fmt_integer(columns = any_of(c(\"readout_Observed\", \"readout_Readings\", \"readout_Dates\", \"readout_Timestamps\")))",
    means = "gt::cols_align(\"right\", columns = any_of(c(\"means_Mean\", \"means_Days.used\", \"means_Recorded.h\")))",
    dates = "gt::cols_align(\"right\", columns = any_of(c(\"dates_Value\", \"dates_First.reached\", \"dates_Recorded.h\")))",
    caption = NULL,
    stop("Unknown report table")
  )
  paste(
    c(sprintf("report_table(%s, \"%s\")", name, id), format),
    collapse = " |>\n  "
  )
}

parent_piece <- function(title, code, prose = NULL, show = NULL, check = NULL)
  list(
    title = title,
    code = lines_of(code),
    prose = prose,
    show = show,
    check = check
  )

bin_key <- function(x, breaks) {
  cuts <- c(-Inf, breaks, Inf)
  labels <- paste0(
    "[",
    sprintf("%.17g", head(cuts, -1)),
    ", ",
    sprintf("%.17g", tail(cuts, -1)),
    ")"
  )
  labels[1] <- sub("[", "(", labels[1], fixed = TRUE)
  result <- rep(NA_character_, length(x))
  finite <- is.finite(x)
  result[finite] <- labels[findInterval(x[finite], cuts)]
  result[is.infinite(x) & x < 0] <- "Negative infinity"
  result[is.infinite(x) & x > 0] <- "Positive infinity"
  factor(result, levels = c(labels, "Negative infinity", "Positive infinity"))
}

category_key <- function(x, keep_levels = FALSE) {
  distinct <- unique(as.character(x))
  names <- encodeString(distinct, quote = "\"", na.encode = FALSE)
  key <- names[match(as.character(x), distinct)]
  key[is.na(x)] <- NA_character_
  if (is.factor(x) && keep_levels)
    key <- factor(key, levels = category_key(levels(x)), exclude = NULL)
  key
}

clock_group <- function(time, zone, minutes = NULL, start = NULL, end = NULL) {
  date <- as.Date(time, tz = zone)
  if (!is.null(minutes)) {
    midnight <- local_boundary(date, "00:00:00", zone)
    next_day <- local_boundary(date + 1, "00:00:00", zone)
    bin <- midnight +
      floor(
        as.numeric(difftime(time, midnight, units = "secs")) / (60 * minutes)
      ) *
        60 *
        minutes
    return(ifelse(
      is.na(time),
      NA_character_,
      paste(
        format(bin, "%Y-%m-%d %H:%M:%S %z", tz = zone),
        format(pmin(next_day, bin + minutes * 60), "%H:%M:%S %z", tz = zone),
        sep = " / "
      )
    ))
  }
  anchor <- date - as.integer(time < local_boundary(date, start, zone))
  if (is.null(end)) return(anchor)
  inside <- time >= local_boundary(anchor, start, zone) &
    time < local_boundary(anchor + as.integer(end < start), end, zone)
  ifelse(
    is.na(time),
    NA_character_,
    paste(
      anchor,
      paste(substr(start, 1, 5), substr(end, 1, 5), sep = "\u2013"),
      ifelse(inside, "Inside", "Outside"),
      sep = " \u00b7 "
    )
  )
}

include_empty <- function(data, columns) {
  levels <- vapply(data[columns], is.factor, logical(1))
  keys <- c(columns[!levels], columns[levels])
  groups <- group_data(group_by(data, across(all_of(keys)), .drop = FALSE))
  unknown <- Reduce(
    `|`,
    lapply(groups[columns[levels]], is.na),
    init = rep(FALSE, nrow(groups))
  )
  groups <- groups[!unknown | lengths(groups$.rows) > 0, , drop = FALSE]
  attr(groups, ".drop") <- FALSE
  new_grouped_df(data[c(names(data)[!names(data) %in% keys], keys)], groups)
}

local_boundary <- function(date, clock, zone) {
  wall <- as.POSIXct(
    paste(date, clock),
    format = "%Y-%m-%d %H:%M:%S",
    tz = "UTC"
  )
  instant <- lubridate::force_tz(wall, zone, roll_dst = "NA")
  stopifnot(!any(!is.na(date) & is.na(instant)))
  instant
}

map_input <- function(
  data,
  source_id,
  source_name,
  participant,
  prefix,
  input,
  output,
  as_text,
  device,
  source_zone,
  alignment,
  zone
) {
  adjust <- function(x)
    switch(
      alignment,
      preserve_instant = lubridate::with_tz(x, zone),
      preserve_clock = lubridate::force_tz(x, zone, roll_dst = c("NA", "NA")),
      keep_source = x
    )
  id <- as.character(data[[participant]])
  if (!is.null(prefix)) id <- paste(prefix, id, sep = "_")
  time <- data$Datetime
  part <- data.frame(
    Id = id,
    Datetime = adjust(time),
    llw_source_dataset_id = source_id,
    llw_source_dataset_name = source_name,
    llw_source_row = seq_len(nrow(data)),
    llw_source_timezone = source_zone,
    llw_source_datetime_timezone = lubridate::tz(time),
    llw_local_datetime = format(
      time,
      tz = lubridate::tz(time),
      format = "%Y-%m-%dT%H:%M:%S%z"
    ),
    llw_source_device = device
  )
  stopifnot(!any(is.na(part$Datetime) & !is.na(time)))
  if (is.null(prefix)) part$Source <- source_name
  for (i in seq_along(input)) {
    value <- data[[input[i]]]
    if (inherits(value, "POSIXct")) value <- adjust(value)
    if (output[i] %in% as_text) value <- as.character(value)
    part[[output[i]]] <- value
  }
  key <- paste(id, sprintf("%.9f", as.numeric(part$Datetime)), sep = "\r")
  part$llw_duplicate_key <- duplicated(key) | duplicated(key, fromLast = TRUE)
  part
}

aggregate_readings <- function(
  d,
  unit,
  align,
  numeric_rule,
  categorical,
  logical_rule,
  missing,
  limit
) {
  if (!nrow(d)) return(d)
  grouped <- recordings_for(d)
  skip <- function(x)
    all(is.na(x)) ||
      (missing == "propagate" && anyNA(x)) ||
      (missing == "threshold" &&
        100 * sum(is.na(x)) > limit * length(x))
  number <- function(x) {
    duration <- inherits(x, "Duration")
    if (duration) x <- as.numeric(x)
    value <- if (skip(x)) NA_real_ else numeric_rule(x[!is.na(x)])
    if (duration) lubridate::dseconds(value) else value
  }
  category <- function(x) {
    if (skip(x)) return(x[NA_integer_])
    x <- x[!is.na(x)]
    if (all(x == x[1L])) return(x[1L])
    switch(
      categorical,
      first = x[1],
      last = x[length(x)],
      mode = x[match(names(which.max(table(x))), as.character(x))]
    )
  }
  flag <- function(x) {
    if (skip(x)) return(NA)
    x <- x[!is.na(x)]
    switch(logical_rule, majority = mean(x) >= 0.5, any = any(x), all = all(x))
  }
  input <- if (categorical == "mode") grouped else
    grouped[order(grouped$Datetime, method = "radix"), ]
  result <- LightLogR::aggregate_Datetime(
    input,
    unit = unit,
    type = align,
    numeric.handler = number,
    character.handler = category,
    factor.handler = category,
    logical.handler = flag
  )
  if ("is.implicit" %in% names(d)) {
    bins <- LightLogR::cut_Datetime(
      grouped,
      unit = unit,
      type = align,
      group_by = TRUE
    )
    stopifnot(identical(
      as.numeric(result$Datetime),
      as.numeric(group_keys(bins)$Datetime.rounded)
    ))
    result$is.implicit <- vapply(
      group_rows(bins),
      function(i) all(d$is.implicit[i] %in% TRUE),
      TRUE
    )
  }
  ungroup(result)[names(d)]
}

recordings_for <- function(d) {
  identity <- intersect(
    c("Id", "llw_source_dataset_id", "file_group_id", "file.name"),
    names(d)
  )
  group_by(d, across(all_of(union(group_vars(d), identity))), .drop = TRUE)
}

matching_readings <- function(data, recordings, bounds, targets = NULL) {
  time <- as.numeric(data$Datetime)
  eligible <- which(time >= bounds[1] & time <= bounds[2])
  if ("is.implicit" %in% names(data))
    eligible <- eligible[data$is.implicit[eligible] %in% FALSE]
  selected <- lapply(seq_len(nrow(recordings)), function(i) {
    rows <- eligible
    for (key in names(recordings))
      rows <- rows[as.character(data[[key]][rows]) %in% recordings[[key]][i]]
    if (is.null(targets)) return(rows)
    hits <- rows[time[rows] %in% targets[[i]]]
    if (anyDuplicated(time[hits]) || !setequal(time[hits], targets[[i]]))
      stop(
        "A fixed annotation lost a reading or its instant is ambiguous. Check earlier steps."
      )
    hits
  })
  sort(unlist(selected, use.names = FALSE))
}

manual_coverage <- function(
  data,
  field,
  by_date,
  gaps,
  seconds,
  rule,
  threshold
) {
  if (by_date) {
    data$.day <- lubridate::date(data$Datetime)
    data <- group_by(data, .day, .add = TRUE)
  }
  pass <- function(rows) {
    part <- ungroup(data[rows, , drop = FALSE])
    if (length(unique(part$Datetime)) < 2) return(integer())
    if (gaps)
      part <- LightLogR::gap_handler(
        part,
        epoch = lubridate::dseconds(seconds),
        full.days = TRUE
      )
    available <- sum(!is.na(part[[field]])) * seconds
    missing <- sum(is.na(part[[field]])) * seconds
    keep <- switch(
      rule,
      available_duration = available >= threshold,
      missing_duration = missing <= threshold,
      percent = 100 * available / (available + missing) >= threshold
    )
    if (keep) rows else integer()
  }
  data[
    sort(unlist(lapply(group_rows(data), pass), use.names = FALSE)),
    ,
    drop = FALSE
  ]
}

photoperiod_by_location <- function(
  d,
  latitude,
  longitude,
  depression,
  columns
) {
  stopifnot(all(is.finite(latitude)), all(is.finite(longitude)))
  zone <- lubridate::tz(d$Datetime)
  missing <- rep(NA_real_, nrow(d))
  out <- data.frame(
    dawn = as.POSIXct(missing, origin = "1970-01-01", tz = zone),
    dusk = as.POSIXct(missing, origin = "1970-01-01", tz = zone),
    photoperiod = as.difftime(missing, units = "hours"),
    photoperiod.state = NA_character_
  )
  places <- split(
    seq_len(nrow(d)),
    interaction(latitude, longitude, drop = TRUE)
  )
  for (rows in places) {
    rows <- rows[!is.na(d$Datetime[rows])]
    if (!length(rows)) next
    coords <- c(latitude[rows[1]], longitude[rows[1]])
    solar <- LightLogR::add_photoperiod(
      data.frame(Datetime = d$Datetime[rows]),
      coords,
      solarDep = depression
    )
    stopifnot(identical(solar$Datetime, d$Datetime[rows]))
    out[rows, ] <- solar[names(out)]
  }
  for (i in seq_along(columns)) d[[columns[i]]] <- out[[i]]
  d
}

identity_match <- function(data, keys) {
  cols <- names(keys)
  left <- as.data.frame(lapply(ungroup(data)[cols], as.character))
  keys$.match <- seq_len(nrow(keys))
  left_join(left, keys, by = cols, relationship = "many-to-one")$.match
}

status_text <- function(..., sep = " \u00b7 ") {
  x <- as.character(c(...))
  paste(x[!is.na(x) & nzchar(x)], collapse = sep)
}

portable_sources <- function(x) {
  sources <- x$metadata_bundle$sources
  for (i in seq_along(sources)) {
    p <- sources[[i]]$provenance
    p <- p[setdiff(
      names(p),
      c(
        "registry_url",
        "cache",
        "cache_path",
        "cache_dir",
        "local_path",
        "download_path",
        "credentials",
        "token"
      )
    )]
    if (is.list(p$source_manifest)) {
      p$source_manifest <- p$source_manifest[intersect(
        names(p$source_manifest),
        c(
          "type",
          "kind",
          "source_type",
          "version",
          "schema",
          "checksums",
          "files",
          "fingerprint"
        )
      )]
    }
    sources[[i]]$provenance <- p
  }
  sources
}

count_text <- function(n)
  format(n, big.mark = ",", trim = TRUE, scientific = FALSE)

summary_matches <- function(saved, live, kind) {
  if (kind == "summary" && !is.null(live$settings))
    live$settings$pixels <- saved$settings$pixels
  identical(saved, live)
}

summary_weight <- function(v) {
  if (v$weighting != "groups") return("Equal days")
  if (length(v$category) || !is.null(v$children)) "Equal groups" else
    "Equal participants"
}

dashboard_dates <- function(x, dashboard) {
  v <- dashboard$file_snapshot()
  if (
    !inherits(v, "llw_dashboard_snapshot") ||
      !identical(file_stamp(v$record), file_stamp(x))
  )
    return(NULL)
  d <- v$prepared_data
  variable <- dashboard$focus_variable()
  metadata <- dashboard_variable_metadata(x, variable)
  unit <- metadata_display_unit(metadata$unit)
  files <- visualization_files(d, analysis_keys(x, d))
  dates <- lapply(files$rows, function(ix) unique(v$prepared_local_date[ix]))
  n <- lengths(dates)
  rows <- data.frame(
    Id = rep(files$people, n),
    file = rep(files$files, n),
    date = as.character(do.call(c, dates)),
    status = rep("", sum(n))
  )
  rows <- rows[
    !is.na(rows$date) & !is.na(rows$Id) & nzchar(trimws(rows$Id)),
    ,
    drop = FALSE
  ]
  list(
    rows = rows,
    variable = variable,
    rendered_label = metadata$label,
    unit = unit,
    timezone = v$display_timezone,
    dark = FALSE,
    geometry = "area",
    scale = if (tolower(trimws(unit)) %in% c("lx", "lux")) "symlog" else
      "linear"
  )
}

summary_dates <- function(days, files) {
  ix <- rep(seq_len(nrow(days)), lengths(days$files))
  unique(data.frame(
    Id = as.character(days$Id[ix]),
    file = files[unlist(days$files, use.names = FALSE)],
    date = as.character(days$date[ix]),
    status = as.character(days$status[ix])
  ))
}

summary_figures <- c(
  dots = "Dots by participant",
  hist = "Histogram",
  hist_groups = "Histogram by group"
)

axis_choices <- function(r)
  stats::setNames(
    r$instance,
    paste(metric_number(r), r$label, sep = " \u00b7 ")
  )

recordings <- function(days) unique(days$rows$file)
