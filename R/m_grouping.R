# Internal module contract: dataset is a reactive dataset record. Returns expose
# applied main/plot definitions, their computed results, serializable settings,
# and editor state. Navigation belongs to the parent via on_prepare().
# Main grouping comes from the committed recipe in the production composition.
grouping_server <- function(id, dataset, on_prepare = function() NULL, main_grouping = NULL,
                            on_plot = NULL, active = NULL) {
  if (!is.null(main_grouping)) stopifnot(shiny::is.reactive(main_grouping))
  if (!is.null(active)) stopifnot(shiny::is.reactive(active))
  if (!is.null(on_plot)) stopifnot(is.function(on_plot))
  stopifnot(shiny::is.reactive(dataset), is.function(on_prepare))
  shiny::moduleServer(id, function(input, output, session) {
    states <- new.env(parent = emptyenv())
    cache <- new.env(parent = emptyenv())
    state <- shiny::reactiveVal(NULL)
    plot_mode <- shiny::reactiveVal(NULL)
    source <- shiny::reactive({
      shiny::req(is.null(active) || isTRUE(active()), dataset())
      if (!is.null(main_grouping)) shiny::req(main_grouping())
      grouping_source(dataset())
    })
    output$available <- shiny::renderText({
      if (is.null(dataset())) "no" else if (!is.null(main_grouping) &&
        is.null(main_grouping())) "legacy" else "yes"
    })
    shiny::outputOptions(output, "available", suspendWhenHidden = FALSE)
    generation <- shiny::reactiveVal(0L)
    custom_generation <- shiny::reactiveVal(0L)
    prefix <- shiny::reactive(paste0("g", generation(), "_"))
    ns_current <- shiny::reactive(shiny::NS(session$ns(prefix())))
    # NS adds a separator; all dynamic inputs use this same function. A new
    # generation on dataset changes prevents late browser events crossing data.
    current_input <- function(name) input[[paste0(prefix(), "-", name)]]
    set_state <- function(value) {
      # The committed recipe can restore the preview on return. Keep drafts
      # for inactive records without retaining their full row partitions.
      saved <- value
      if (!is.null(main_grouping)) saved$main_preview <- NULL
      states[[source()$binding$dataset_id]] <- saved
      state(value)
      # Reactive expressions propagate invalidations even when their returned
      # mode is unchanged. A value keeps the live checkbox DOM stable while
      # keys change, preserving focus and rapid successive selections.
      plot_mode(value$plot_draft$mode)
    }
    transition <- function(fun, ...) {
      shiny::req(state())
      tryCatch(set_state(fun(state(), source(), ...)), error = function(e) {
        shiny::showNotification(llw_public_message(e), type = "error", duration = 7)
      })
    }
    compute <- function(spec, src = source()) {
      key <- grouping_reference(src, spec, TRUE)
      if (!exists(key, cache, inherits = FALSE)) {
        # A main grouping, a plot default and one in-progress plot edit.
        value <- grouping_evaluate(src, spec)
        bytes <- as.numeric(utils::object.size(value))
        if (bytes > 64 * 1024^2) return(value)
        if (length(ls(cache)) >= 3L ||
            bytes + as.numeric(utils::object.size(as.list(cache))) > 64 * 1024^2)
          rm(list = ls(cache), envir = cache)
        cache[[key]] <- value
      }
      cache[[key]]
    }
    shiny::observeEvent(source(), {
      src <- source()
      prior <- states[[src$binding$dataset_id]]
      saved_plot <- validate_plot_grouping(dataset()$analysis_settings$plot_grouping %||% new_plot_grouping())
      main <- if (is.null(main_grouping)) new_grouping_spec() else grouping_migrate_spec(main_grouping())
      next_state <- if (is.null(prior))
        new_grouping_state(src, main, saved_plot, compute(main, src)) else grouping_rebind_state(prior, src)
      if (!is.null(on_plot) && !identical(next_state$plot_applied, saved_plot)) {
        next_state$plot_draft <- next_state$plot_applied <- saved_plot
        next_state$plot_template <- if (saved_plot$mode == "custom") saved_plot$spec else NULL
      }
      if (!is.null(main_grouping)) {
        next_state$main_form <- next_state$main_saved <- next_state$main_applied <- main
        if (!is.null(prior)) next_state$main_preview <- compute(main, src)
      }
      set_state(next_state)
      next_generation <- shiny::isolate(generation()) + 1L
      next_custom <- shiny::isolate(custom_generation()) + 1L
      shiny::freezeReactiveValue(input, paste0("g", next_generation, "_-plot_keys_", next_custom))
      generation(next_generation)
      custom_generation(next_custom)
    }, priority = 100)
    shiny::observeEvent(input$go_prepare, on_prepare())
    output$notice <- shiny::renderText({ shiny::req(state()); state()$notice })
    output$chain <- shiny::renderUI({
      shiny::req(state())
      frame <- grouping_key_frame(source(), spec = state()$main_form)
      counts <- vapply(frame, function(x) length(unique(x[!is.na(x)])), integer(1))
      grouping_chain_ui(ns_current(), state()$main_form$keys, counts)
    })
    output$add_controls <- shiny::renderUI({
      ns <- ns_current()
      shiny::div(class = "llw-group-add",
        shiny::selectInput(ns("new_key"), "Add a grouping key",
          stats::setNames(setdiff(names(grouping_key_choices()), grouping_configured_keys()),
            grouping_key_choices()[setdiff(names(grouping_key_choices()), grouping_configured_keys())]), selected = "day_type", width = "100%"),
        shiny::actionButton(ns("add_key"), "Add key", class = "btn-sm"))
    })
    shiny::observeEvent(current_input("add_key"), {
      key <- current_input("new_key")
      if (!is.null(key) && key %in% names(grouping_key_choices()) && !key %in% state()$main_form$keys)
        transition(grouping_edit_main, c(state()$main_form$keys, key))
    }, ignoreInit = TRUE)
    for (key in names(grouping_keys())) local({
      selected_key <- key
      shiny::observeEvent(current_input(paste0("remove_", selected_key)), {
        if (selected_key %in% state()$main_form$keys)
          transition(grouping_edit_main, setdiff(state()$main_form$keys, selected_key))
      }, ignoreInit = TRUE)
    })
    shiny::observeEvent(current_input("step_order"), {
      keys <- current_input("step_order")
      old <- state()$main_form$keys
      if (is.character(keys) && !anyDuplicated(keys) && setequal(keys, old) && !identical(keys, old))
        transition(grouping_edit_main, keys)
    }, ignoreInit = TRUE)
    output$editor_actions <- shiny::renderUI({
      shiny::req(state())
      dirty <- !identical(state()$main_form, state()$main_saved)
      grouping_editor_actions_ui(ns_current(), dirty || is.null(state()$main_preview))
    })
    output$recipe_bar <- shiny::renderUI({
      shiny::req(state())
      shiny::div(class = "llw-group-recipe", shiny::tags$strong("Your recipe"),
        shiny::span("Prepared observations \u2192 Group observations"),
        shiny::tags$details(shiny::tags$summary("Recipe actions"),
          shiny::actionButton(ns_current()("undo"), "Undo recipe edit", class = "btn-sm",
            disabled = if (!length(state()$main_history) || !identical(state()$main_form, state()$main_saved)) TRUE else NULL)))
    })
    output$preview_heading <- shiny::renderUI({
      shiny::req(state())
      ready <- !is.null(state()$main_preview) && identical(state()$main_form, state()$main_saved)
      shiny::div(class = "llw-group-heading", shiny::tags$h2("Recipe preview"),
        shiny::actionButton(ns_current()("apply_main"), "Apply", class = "btn-primary",
          disabled = if (ready && !identical(state()$main_saved, state()$main_applied)) NULL else TRUE))
    })
    output$preview <- shiny::renderUI({
      shiny::req(state())
      result <- state()$main_preview
      if (is.null(result)) return(shiny::div(class = "llw-group-notice", "Prepared data changed. Save the step to refresh this preview."))
      shiny::tagList(grouping_summary_ui(result, "Grouping after this recipe"),
        if (!identical(state()$main_form, state()$main_saved))
          shiny::div(class = "llw-group-notice", "Unsaved changes. Save or discard before Apply; this preview still shows the saved recipe."),
        if (identical(state()$main_form, state()$main_saved) &&
            !identical(state()$main_saved, state()$main_applied))
          shiny::div(class = "llw-group-notice", "Preview ready. Apply to use this grouping in Group and Metrics."),
        if (all(c("local_date", "day_type") %in% result$spec$keys))
          shiny::div(class = "llw-group-notice", "Dates remain separate within weekday/weekend. Calculate daily metrics first, then summarise those daily results by day type. No average is calculated here."),
        grouping_details_ui(result))
    })
    shiny::observeEvent(current_input("save_step"), transition(grouping_save_main), ignoreInit = TRUE)
    shiny::observeEvent(current_input("new_step"), transition(grouping_discard_main), ignoreInit = TRUE)
    shiny::observeEvent(current_input("apply_main"), transition(grouping_apply_main), ignoreInit = TRUE)
    shiny::observeEvent(current_input("undo"), transition(grouping_undo_main), ignoreInit = TRUE)

    plot_keys_id <- shiny::reactive(paste0("plot_keys_", custom_generation()))
    output$plot_controls <- shiny::renderUI({
      ns <- ns_current()
      rule <- shiny::isolate({ shiny::req(state()); state()$plot_draft })
      shiny::tagList(
        shiny::radioButtons(ns("plot_mode"), "Display grouping rule", c(
          "Participant only" = "participant", "Follow main grouping" = "inherit",
          "Choose display keys" = "custom", "One pooled display group" = "pooled"), selected = rule$mode),
        shiny::uiOutput(session$ns("display_keys")))
    })
    output$display_keys <- shiny::renderUI({
      if (plot_mode() != "custom") return(NULL)
      id <- ns_current()(plot_keys_id())
      selected <- shiny::isolate(state()$plot_draft$spec$keys)
      available <- shiny::isolate(union(setdiff(names(grouping_key_choices()), grouping_configured_keys()),
        union((state()$plot_template %||% state()$main_applied)$keys, selected)))
      shiny::tagList(shiny::checkboxGroupInput(id, "Display keys",
        stats::setNames(available, grouping_keys()[available]), selected = selected),
        shiny::tags$p(class = "llw-group-muted", "Key settings are copied from the applied main grouping. Configure new keys in Prepare. Follow main grouping tracks later changes."))
    })
    shiny::observeEvent(current_input("plot_mode"), {
      mode <- current_input("plot_mode")
      if (!identical(mode, state()$plot_draft$mode)) {
        next_custom <- custom_generation() + 1L
        shiny::freezeReactiveValue(input, paste0(prefix(), "-plot_keys_", next_custom))
        custom_generation(next_custom)
        transition(grouping_edit_plot, mode)
      }
    }, ignoreInit = TRUE)
    shiny::observeEvent(current_input(plot_keys_id()), {
      shiny::req(state(), plot_mode() == "custom")
      keys <- current_input(plot_keys_id()) %||% character()
      if (!setequal(keys, state()$plot_draft$spec$keys)) {
        ordered <- c(intersect(state()$plot_draft$spec$keys, keys), setdiff(keys, state()$plot_draft$spec$keys))
        transition(grouping_edit_plot, "custom", ordered)
      }
    }, ignoreNULL = FALSE, ignoreInit = FALSE)
    plot_preview <- shiny::reactive({
      shiny::req(state())
      tryCatch(compute(resolve_plot_grouping(state()$plot_draft, state()$main_applied)), error = identity)
    })
    output$plot_actions <- shiny::renderUI({
      shiny::req(state())
      changed <- !identical(state()$plot_draft, state()$plot_applied)
      shiny::tagList(
        if (changed) shiny::div(class = "llw-group-notice", role = "status",
          "Unapplied plot changes. Visualize still uses the applied default."),
        shiny::actionButton(ns_current()("apply_plot"), "Apply plot default", class = "btn-primary",
          disabled = if (changed && !inherits(plot_preview(), "error")) NULL else TRUE))
    })
    shiny::observeEvent(current_input("apply_plot"), transition(function(value, src) {
      updated <- grouping_apply_plot(value, src, function(source, spec) compute(spec, source))
      if (!is.null(on_plot)) on_plot(updated$plot_applied, src$binding)
      updated
    }), ignoreInit = TRUE)
    applied_main <- shiny::reactive({ shiny::req(source(), state()); state()$main_applied })
    applied_plot <- shiny::reactive({ shiny::req(source(), state()); state()$plot_applied })
    main_result <- shiny::reactive(compute(applied_main()))
    plot_result <- shiny::reactive({
      value <- tryCatch(compute(resolve_plot_grouping(applied_plot(), applied_main())), error = identity)
      shiny::validate(shiny::need(!inherits(value, "error"), if (inherits(value, "error"))
        paste(llw_public_message(value), "Choose and apply a valid plot default in Group.") else ""))
      value
    })
    output$overview <- shiny::renderUI({
      shiny::req(state())
      shiny::tagList(shiny::div(class = "llw-group-summaries",
        grouping_summary_ui(main_result(), "Main grouping \u00b7 metrics"),
        if (inherits(plot_preview(), "error")) shiny::div(class = "llw-group-notice", role = "alert",
          paste(llw_public_message(plot_preview()), "Choose valid display keys or re-enter Choose display keys to copy the current main grouping.")) else
          grouping_summary_ui(plot_preview(),
            if (identical(state()$plot_draft, state()$plot_applied)) "Plot default" else "Plot default preview")),
        grouping_details_ui(main_result()))
    })
    settings_json <- shiny::reactive(grouping_settings_json(applied_main(), applied_plot()))
    list(main = applied_main, plot = applied_plot, main_result = main_result,
      plot_result = plot_result, settings_json = settings_json,
      state = shiny::reactive(state()), source = source)
  })
}

grouping_example_record <- function() {
  data <- data.frame(Id = rep(c("Example A", "Example B"), each = 4L),
    Datetime = as.POSIXct("2025-01-01", tz = "UTC") + rep(0:3 * 86400, 2L),
    MEDI = c(10, 20, NA, 40, 15, 25, 35, 45))
  new_dataset_record(data, "Synthetic constructor example", new_source_manifest("synthetic"))
}

grouping_app <- function(records = list(grouping_example_record()), build_id = "m9-s2-working") {
  stopifnot(is.list(records), length(records) > 0L)
  invisible(lapply(records, validate_dataset_record))
  ids <- vapply(records, `[[`, "", "id")
  if (anyDuplicated(ids)) abort_llw("Showcase dataset IDs must be unique.", "grouping")
  names(records) <- ids
  ui <- lightlogweb_page(bslib::page_navbar(
    title = lightlogweb_wordmark(), id = "workflow", selected = "group",
    theme = lightlogweb_theme(), fillable = FALSE,
    window_title = paste("LightLogWeb \u00b7 Grouping core", build_id),
    navbar_options = bslib::navbar_options(theme = "auto", underline = TRUE),
    header = shiny::tagList(lightlogweb_head(),
      shiny::div(class = "llw-group-build", shiny::tags$strong("Development showcase \u00b7 Core grouping"),
        shiny::span("Live R results. Ordered recipe operations come in Slice 3."), shiny::tags$code(build_id))),
    sidebar = bslib::sidebar(width = 225, open = "desktop", title = "Session dataset",
      shiny::selectInput("dataset", "Offline example", stats::setNames(ids, vapply(records, `[[`, "", "display_name"))),
      shiny::uiOutput("source_context")),
    bslib::nav_panel("Prepare", grouping_prepare_ui("grouping"), value = "prepare"),
    bslib::nav_panel("Group", grouping_overview_ui("grouping"), value = "group"),
    bslib::nav_panel("Visualize", value = "visualize", shiny::tags$main(class = "llw-group",
      shiny::tags$h1("Plot grouping context"), shiny::tags$p("This slice supplies the grouping contract. Chart controls arrive in the visualization milestone."),
      shiny::uiOutput("plot_context"))),
    bslib::nav_panel("Metrics", value = "metrics", shiny::tags$main(class = "llw-group",
      shiny::tags$h1("Metric grouping context"), shiny::tags$p("Metrics will inherit the applied main grouping. This slice does not calculate exposure metrics."),
      shiny::uiOutput("metric_context"))),
    bslib::nav_panel("Development", value = "development", shiny::tags$main(class = "llw-group",
      shiny::tags$h1("Contract inspection"), shiny::tags$p("Applied settings only. JSON round trips through the same validated R contract used by tests."),
      shiny::verbatimTextOutput("settings"), shiny::verbatimTextOutput("references")))
  ))
  server <- function(input, output, session) {
    dataset <- shiny::reactive({ shiny::req(input$dataset); records[[input$dataset]] })
    group <- grouping_server("grouping", dataset,
      on_prepare = function() bslib::nav_select("workflow", "prepare", session = session))
    output$source_context <- shiny::renderUI({
      src <- group$source()
      shiny::tagList(shiny::tags$strong(src$label),
        shiny::tags$p(paste(grouping_number(nrow(src$data)), "prepared rows")),
        shiny::tags$p(src$timezone), shiny::tags$p("Offline fixture. Original observations are retained."))
    })
    output$plot_context <- shiny::renderUI(grouping_summary_ui(group$plot_result(), "Applied plot default"))
    output$metric_context <- shiny::renderUI(grouping_summary_ui(group$main_result(), "Applied metric grouping"))
    output$settings <- shiny::renderText(group$settings_json())
    output$references <- shiny::renderPrint({
      decoded <- grouping_settings_from_json(group$settings_json())
      list(json_roundtrip = identical(decoded, list(main = group$main(), plot = group$plot())),
        prepared_content = group$source()$reference,
        metrics_calculation = group$main_result()$calculation_ref,
        main_presentation = group$main_result()$presentation_ref,
        plot_calculation = group$plot_result()$calculation_ref)
    })
  }
  shiny::shinyApp(ui, server)
}
