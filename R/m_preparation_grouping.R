# Retained composition for the ordered-grouping slice. Prepare owns recipe
# drafts and commits; Group receives only the applied record and definition.
preparation_grouping_app <- function(records = list(grouping_example_record()),
                                    build_id = "m9-s3-working", workers = 1L,
                                    showcase_title = "Grouping in Prepare",
                                    showcase_subtitle = "Live recipe execution \u00b7 Slice 3") {
  stopifnot(length(records) > 0L)
  records <- lapply(records, function(record) {
    record$analysis_settings$initial_grouping <-
      record$analysis_settings$initial_grouping %||% new_grouping_spec()
    record
  })
  names(records) <- vapply(records, `[[`, "", "id")
  ui <- lightlogweb_page(bslib::page_navbar(
    title = lightlogweb_wordmark(), id = "workflow", selected = "prepare",
    theme = lightlogweb_theme(), fillable = FALSE,
    window_title = paste("LightLogWeb \u00b7 Ordered grouping", build_id),
    navbar_options = bslib::navbar_options(theme = "auto", underline = TRUE),
    header = shiny::tagList(lightlogweb_head(), grouping_dependency(),
      shiny::div(class = "llw-group-build",
        shiny::tags$strong(paste("Development showcase \u00b7", showcase_title)),
        shiny::span(showcase_subtitle), shiny::tags$code(build_id))),
    sidebar = bslib::sidebar(width = 225, open = "desktop", title = "Session dataset",
      shiny::selectInput("dataset", "Offline example",
        stats::setNames(names(records), vapply(records, `[[`, "", "display_name"))),
      shiny::uiOutput("source_context")),
    bslib::nav_panel("Prepare", value = "prepare",
      shiny::tags$main(class = "llw-group", shiny::uiOutput("example_note"), prepare_flow_ui("prepare"))),
    bslib::nav_panel("Group", value = "group", grouping_overview_ui("grouping")),
    bslib::nav_panel("Visualize", value = "visualize", shiny::tags$main(class = "llw-group",
      shiny::tags$h1("Plot grouping context"), shiny::uiOutput("plot_context"))),
    bslib::nav_panel("Metrics", value = "metrics", shiny::tags$main(class = "llw-group",
      shiny::tags$h1("Metric grouping context"),
      shiny::tags$p("Metrics inherit the applied final grouping. Exposure metric calculation follows in its own milestone."),
      shiny::uiOutput("metric_context"))),
    bslib::nav_panel("Development", value = "development", shiny::tags$main(class = "llw-group",
      shiny::tags$h1("Applied contract"), shiny::verbatimTextOutput("settings"),
      shiny::verbatimTextOutput("runtime")))
  ))
  server <- function(input, output, session) {
    values <- shiny::reactiveVal(records)
    selected <- shiny::reactive(values()[[input$dataset %||% names(records)[[1L]]]])
    save_record <- function(record) {
      all <- values(); all[[record$id]] <- record; values(all); record
    }
    runtime <- new_session_runtime(resolve_runtime_profile("local", workers = workers), session)
    prepared <- prepare_server("prepare", selected, runtime,
      on_commit = function(candidate, expected)
        save_record(preparation_commit_record(selected(), candidate, expected)),
      on_draft = function(recipe, expected)
        save_record(preparation_stage_recipe(selected(), recipe, expected)),
      active = shiny::reactive(input$workflow == "prepare"), flow = TRUE)
    group <- grouping_server("grouping", selected,
      on_prepare = function() bslib::nav_select("workflow", "prepare", session = session),
      main_grouping = shiny::reactive(preparation_recipe_grouping(selected()$recipe,
        selected()$analysis_settings$initial_grouping)))
    output$example_note <- shiny::renderUI({
      note <- selected()$source_manifest$details$showcase_note
      if (!is.null(note)) shiny::div(class = "llw-group-notice", note)
    })
    output$source_context <- shiny::renderUI(shiny::tagList(
      shiny::tags$strong(selected()$display_name),
      shiny::tags$p(paste(grouping_number(nrow(dataset_prepared_data(selected()))), "applied rows")),
      shiny::tags$p(group$source()$timezone),
      shiny::tags$p("Offline example. Apply updates Group and Metrics; plot preferences have their own Apply button.")))
    output$plot_context <- shiny::renderUI(grouping_summary_ui(group$plot_result(), "Applied plot default"))
    output$metric_context <- shiny::renderUI(shiny::tagList(
      grouping_summary_ui(group$main_result(), "Applied metric grouping"),
      grouping_details_ui(group$main_result())))
    output$settings <- shiny::renderText(group$settings_json())
    output$runtime <- shiny::renderPrint(list(
      example_source = selected()$source_manifest$details$source,
      applied_recipe = selected()$recipe,
      saved_recipe = prepared$recipe(), task = prepared$status()$state,
      raw_checksum = selected()$raw_checksum, revision = selected()$revision))
  }
  shiny::shinyApp(ui, server)
}

# Retained constructor for the temporal grouping slice; it composes the same
# Prepare/Group modules with boundary fixtures supplied by the development app.
temporal_grouping_app <- function(records = list(grouping_example_record()),
                                  build_id = "m9-s4-working", workers = 1L) {
  preparation_grouping_app(records, build_id, workers,
    showcase_title = "Temporal grouping", showcase_subtitle = "Live recipe execution \u00b7 Slice 4")
}

other_grouping_app <- function(records, build_id = "m9-s5-working", workers = 1L) {
  preparation_grouping_app(records, build_id, workers,
    showcase_title = "Other grouping keys",
    showcase_subtitle = "Numeric bins, source identity, and categorical combinations. Editor presentation is refined in Slice 6.")
}

# Slice 6 prototype: the actual Prepare lifecycle and stage-aware group preview.
grouping_editor_app <- function(records, build_id = "m9-s6-preview-working", workers = 1L) {
  preparation_grouping_app(records, build_id, workers,
    showcase_title = "Grouping journey \u00b7 Slice 6",
    showcase_subtitle = "Grouping controls and preview prototype. Save updates the preview; Apply publishes the recipe.")
}
