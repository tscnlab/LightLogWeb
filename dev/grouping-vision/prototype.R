# Development-only finite-state vision. Source from the repository root.
# No production app/module, metric, plotting or general grouping engine.
library(shiny)
library(bslib)
source("dev/grouping-vision/vision-model.R")
source("dev/grouping-vision/recipe-sketch.R")
source("dev/grouping-vision/prepare-reuse.R")
gv_number <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
gv_notice <- function(..., warning = FALSE) div(
  class = paste("gv-notice", if (warning) "gv-warning"), ...)
gv_table <- function(data, caption = NULL) div(class = "gv-table-scroll", tabindex = "0",
  tags$table(class = "table table-sm",
    if (!is.null(caption)) tags$caption(caption),
    tags$thead(tags$tr(lapply(names(data), function(x) tags$th(scope = "col", x)))),
    tags$tbody(lapply(seq_len(nrow(data)), function(i)
      tags$tr(lapply(data[i, , drop = FALSE], function(x) tags$td(as.character(x))))))))
gv_group_table <- function(dataset, keys) {
  g <- gv_view(dataset, keys)$groups
  if (length(keys)) g <- dplyr::arrange(g, dplyr::across(dplyr::all_of(keys)))
  labels <- if (length(keys)) apply(g[keys], 1, paste, collapse = " / ") else "All observations"
  gv_table(data.frame(Group = labels, Rows = gv_number(g$rows),
    `Observed h` = round(g$observed_h, 2), Coverage = paste0(round(g$coverage * 100, 1), "%"),
    check.names = FALSE), "All units. Observed hours are available MEDI participant-time.")
}
gv_preview_card <- function(title, keys, dataset) {
  s <- gv_view(dataset, keys)$summary
  hierarchy <- gv_hierarchy(dataset, keys)
  div(class = "gv-unit-card",
    div(class = "gv-card-heading", tags$strong(title),
      span(class = "gv-count", paste(s$n, if (s$n == 1L) "group" else "groups"))),
    tags$p(class = "gv-unit", gv_key_label(keys)),
    tags$p(class = "gv-key-counts", if (length(keys)) paste(
      paste(unname(gv_keys[keys]), dataset$key_counts[keys], sep = ": "), collapse = " · ") else
        "One pooled group across all participants and dates."),
    tags$p(class = "gv-small", paste("Observed combinations at each level:",
      paste(hierarchy$Groups, collapse = " → "))),
    tags$p(class = "gv-small", paste0("Rows per group: ", gv_number(s$size_min),
      "–", gv_number(s$size_max), "; median ", gv_number(s$size_median), ".")),
    tags$p(class = "gv-small", paste0("Observed per group: ", s$duration_min,
      "–", s$duration_max, " h. Coverage: ", round(s$coverage * 100), "% overall.")))
}
gv_proposals <- function(bundle) tagList(
  tags$p("Available in this vision: participant, local date, weekday/weekend, named day of week and ISO calendar week. Other keys below are planned."),
  tags$details(tags$summary("Time intervals, recording days and recurring windows"),
    tags$p("Add hourly intervals, day number since a stated recording start, and recurring windows. Hour intervals must include their date and UTC offset so different days or repeated DST hours do not merge. Hour of day is a separate pooling choice."),
    gv_table(bundle$window_example, "Synthetic UTC window: 22:00 inclusive to 06:00 exclusive, labelled by start date. Outside-window observations remain available.")),
  tags$details(tags$summary("Solar periods and consecutive episodes"),
    tags$p("Require location and time zone. Default solar depression: 6°, configurable. Derive after the time transformations and aggregation it depends on; later changes invalidate that derivation. A consecutive-period counter distinguishes successive nights from a pooled night label. No solar metadata are invented.")),
  tags$details(tags$summary("Source, categories, bins and attached states"),
    tags$p("Source or recording identity can prevent unintended pooling. Categorical columns, explicit numeric bins, intervention periods and attached sleep/non-wear states can refine units. Missing labels remain an explicit category; state overlap and bin boundaries require stated policies. Device STATE is not automatically wear or sleep.")),
  tags$details(tags$summary("Time zones, gaps and sparse groups"),
    gv_table(bundle$dst_example, "Synthetic local-day duration in Europe/Berlin."),
    tags$p("Choose source-local or a common analysis zone explicitly. Coverage uses intended windows and actual elapsed time, including DST. Removed groups stay excluded when regrouping. Empty groups and unknown cadence must remain visible; a single timestamp cannot establish duration. A generic six-hour notice is not a suitability rule for deliberately hourly groups.")))

gv_server <- function(bundle) {
  force(bundle)
  function(input, output, session) {
    states <- reactiveVal(lapply(bundle$datasets, function(x) gv_new_state()))
    dataset <- reactive({ req(input$dataset %in% names(bundle$datasets)); bundle$datasets[[input$dataset]] })
    state <- reactive({ req(input$dataset %in% names(states())); states()[[input$dataset]] })
    key_render <- reactiveVal(0L)
    put <- function(value) {
      all <- isolate(states()); id <- isolate(input$dataset)
      if (!identical(all[[id]]$main_draft, value$main_draft))
        key_render(isolate(key_render()) + 1L)
      all[[id]] <- value; states(all)
    }
    sync <- function(s) {
      freezeReactiveValue(input, "plot_mode"); freezeReactiveValue(input, "plot_keys")
      freezeReactiveValue(input, "mean_scope"); freezeReactiveValue(input, "threshold_scope")
      updateRadioButtons(session, "plot_mode", selected = s$plot_draft$mode)
      updateCheckboxGroupInput(session, "plot_keys", selected = s$plot_draft$keys)
      updateSelectInput(session, "mean_scope", selected = s$instance_draft[["mean"]])
      updateSelectInput(session, "threshold_scope", selected = s$instance_draft[["threshold"]])
    }
    observeEvent(input$dataset, sync(state()), priority = 100)
    observeEvent(input$add_key, {
      req(input$new_key %in% names(gv_keys)); s <- state()
      if (input$new_key %in% s$main_draft) {
        s$notice <- "That key is already included. The draft hierarchy is unchanged."
      } else {
        s$main_draft <- c(s$main_draft, input$new_key)
        s$selected_key <- input$new_key
        s$notice <- "Key added to the draft hierarchy. No observations were removed."
      }
      put(s)
    })
    observeEvent(input[["keys-step_order"]], {
      s <- state(); order <- input[["keys-step_order"]]
      if (identical(order, s$main_draft)) return()
      key_render(key_render() + 1L)
      if (!gv_valid_order(order, s$main_draft)) {
        s$notice <- "That key order is stale or invalid. The current settings have been restored."
      } else {
        s$main_draft <- order
        s$notice <- "Key order changed. Save the step to update the recipe preview."
      }
      put(s)
    })
    for (key in names(gv_keys)) local({
      k <- key
      observeEvent(input[[paste0("remove_key_", k)]], {
        s <- state(); if (!k %in% s$main_draft) return()
        s$main_draft <- setdiff(s$main_draft, k)
        s$selected_key <- if (length(s$main_draft)) s$main_draft[1] else ""
        s$notice <- paste(gv_keys[[k]], "removed from the step settings. Save to preview the combined units.")
        put(s)
      })
    })
    observeEvent(input$save_step, put(gv_save_step(state())))
    observeEvent(input$apply, put(gv_apply_main(state())))
    observeEvent(input$new_step, {
      s <- state(); s$main_draft <- s$main_recipe
      s$selected_key <- if (length(s$main_draft)) s$main_draft[1] else ""
      s$notice <- "Unsaved settings discarded. The saved grouping step is restored."; put(s)
    })
    observeEvent(input$undo_edit, put(gv_undo_recipe(state())))
    observe({
      s <- state()
      updateActionButton(session, "save_step", label = "Save changes and preview", disabled = !gv_dirty(s))
      updateActionButton(session, "new_step", label = "Discard changes", disabled = !gv_dirty(s))
      updateActionButton(session, "apply", disabled = gv_dirty(s) || identical(s$main, s$main_recipe))
      updateActionButton(session, "undo_edit", disabled = gv_dirty(s) || !length(s$main_history))
    })
    observeEvent(input$plot_mode, {
      req(input$plot_mode %in% c("participant", "inherit", "custom", "pooled"))
      s <- state(); if (identical(s$plot_draft$mode, input$plot_mode)) return()
      s$plot_draft$mode <- input$plot_mode
      if (input$plot_mode == "custom") {
        s$plot_draft$keys <- s$main
        freezeReactiveValue(input, "plot_keys")
        updateCheckboxGroupInput(session, "plot_keys", selected = s$main)
      }
      s$notice <- "Plot-default draft updated. Prepared data and main grouping are unchanged."; put(s)
    }, priority = 10)
    observeEvent(input$plot_keys, {
      req(identical(state()$plot_draft$mode, "custom"))
      req(all(input$plot_keys %in% names(gv_keys)))
      s <- state(); keys <- if (is.null(input$plot_keys)) character() else input$plot_keys
      if (identical(s$plot_draft$keys, keys)) return()
      s$plot_draft$keys <- keys; put(s)
    }, ignoreNULL = FALSE)
    observeEvent(input$apply_plot, put(gv_apply_plot(state())))
    observeEvent(input$restore_plot, {
      s <- state(); s$plot_draft <- s$plot
      s$notice <- "Saved plot rule restored. Unapplied display edits discarded."; put(s); sync(s)
    })
    observeEvent(input$undo_plot, { s <- gv_undo(state(), "plot"); put(s); sync(s) })
    for (name in c("mean", "threshold")) local({
      instance <- name
      observeEvent(input[[paste0(instance, "_scope")]], {
        value <- input[[paste0(instance, "_scope")]]
        req(value %in% c("inherit", "ungrouped"))
        s <- state(); s$instance_draft[[instance]] <- value; put(s)
      })
    })
    observeEvent(input$save_instances, {
      s <- state(); s$instances <- s$instance_draft; put(s)
      showNotification("Metric instance choices applied in this prototype session.")
    })
    for (button in c("return_plot", "return_metrics")) local({
      id <- button; observeEvent(input[[id]], nav_select("workflow", "group", session = session))
    })
    observeEvent(input$go_prepare, nav_select("workflow", "prepare", session = session))
    observeEvent(input$go_plot, nav_select("workflow", "visualize", session = session))
    observeEvent(input$go_metrics, nav_select("workflow", "metrics", session = session))

    output$source_context <- renderUI({
      d <- dataset()
      tagList(tags$strong("Prepared observations"), tags$p(d$label),
        tags$p(class = "gv-small", paste(gv_number(d$rows), "rows ·", length(d$ids),
          if (length(d$ids) == 1L) "participant" else "participants")),
        tags$p(class = "gv-small", paste(d$start, "to", d$end)),
        tags$p(class = "gv-small", d$zone), tags$code(d$prepared_ref),
        tags$hr(), tags$p(class = "gv-small", "Offline full recordings. The synthetic recipe example is separate."))
    })
    output$main_chain <- bindEvent(renderUI({ s <- state(); keys <- s$main_draft
      gv_order_ui("keys", keys, lapply(keys, function(k)
        span(class = "llw-prepare-recipe-label", tags$strong(unname(gv_keys[k])),
          tags$small(paste(dataset()$key_counts[k], "distinct values")))),
        s$selected_key, "Grouping keys", removable = TRUE)
    }), input$dataset, key_render())
    output$main_preview <- renderUI({
      s <- state(); d <- dataset(); keys <- s$main_recipe
      tagList(if (gv_dirty(s)) gv_notice("Unsaved step settings. Save changes to refresh this recipe preview.", warning = TRUE),
        gv_preview_card("Grouping after this recipe", keys, d),
        if (!identical(s$main, keys)) gv_notice("Preview ready. Apply to use this recipe in Group and Metrics."),
        if (!"Id" %in% keys && length(d$ids) > 1L) gv_notice("Participants are combined within these groups. Hours remain summed participant-time."),
        if (all(c("day", "day_type") %in% keys)) gv_notice(
          "Dates remain separate within weekday/weekend. Calculate daily metrics first, then summarize those daily results by day type. No average is calculated here."),
        if ("day_type" %in% keys && !"day" %in% keys)
          gv_notice("This pools observations from different dates of the same day type. It is a different unit from an average of daily metric values.", warning = TRUE),
        gv_group_table(d, keys))
    })
    output$main_status <- renderText(paste("Last action:", state()$notice))
    output$plot_status <- renderText(paste("Last action:", state()$notice))
    output$group_status <- renderUI({
      s <- state()
      tagList(tags$p(paste("Applied main grouping:", gv_key_label(s$main))),
        if ((gv_dirty(s) || !identical(s$main, s$main_recipe))) gv_notice(
          "There are unapplied grouping edits in Prepare. These summaries still use the applied main grouping.", warning = TRUE))
    })
    output$plot_rule <- renderUI({
      s <- state()
      tagList(tags$p(gv_plot_difference(s$main, s$plot_draft)),
        if (s$plot_draft$mode == "pooled") gv_notice(
          if (length(dataset()$ids) > 1L) "This pools participants as well as dates for display." else
            "This pools all dates for the selected participant for display.", warning = TRUE),
        if (!identical(s$plot, s$plot_draft)) gv_notice("Plot default has unapplied changes. Visualize keeps the saved rule until Apply.", warning = TRUE))
    })
    output$preview_cards <- renderUI({
      s <- state(); d <- dataset()
      div(class = "gv-preview-cards", gv_preview_card("Main grouping · metrics", s$main, d),
        gv_preview_card(if (identical(s$plot, s$plot_draft)) "Default plot groups" else "Plot-default draft",
          gv_plot_keys(s$main, s$plot_draft), d))
    })
    output$decomposition <- renderUI({
      d <- dataset(); per <- d$participant_days
      tagList(tags$p(class = "gv-total", paste0(gv_number(d$rows), " rows retained · ", d$observed_h,
        " observed participant-hours")),
        tags$p(paste(nrow(d$daily), "participant-days across", d$key_counts[["day"]],
          "distinct calendar dates. Dates shared by participants count once in the date total.")),
        gv_table(data.frame(Participant = per$Id, `Recorded days` = per$days, check.names = FALSE),
          "Observed participant-date combinations. The dataset does not contain every participant on every date."),
        tags$details(tags$summary("Coverage and source limitations"),
          tags$p("Observed duration uses public LightLogR durations() on MEDI within participant-days. Coverage sums elapsed intended local days; pooled weekday segments do not bridge intervening days. Zero values count as present, not necessarily worn."),
          tags$p("The first three sorted IZTECH participants retain their complete recordings, values and columns. This source has no missing MEDI or absent minutes. It cannot validate gap handling. No coordinates are inferred.")))
    })
    output$group_detail <- renderUI({
      req(input$inspect %in% c("main", "plot")); s <- state()
      keys <- if (input$inspect == "main") s$main else gv_plot_keys(s$main, s$plot_draft)
      tagList(gv_table(gv_hierarchy(dataset(), keys), "Cumulative observed groups through the hierarchy. Distinct-key counts are not multiplied."),
        gv_group_table(dataset(), keys))
    })
    context <- function(destination) {
      s <- state(); d <- dataset()
      keys <- if (destination == "metric") s$main else gv_plot_keys(s$main, s$plot)
      tagList(gv_preview_card(if (destination == "metric") "Applied main grouping" else "Applied plot default", keys, d),
        tags$code(paste(d$prepared_ref, if (destination == "metric") s$mref else s$pref, sep = " / ")),
        if ((gv_dirty(s) || !identical(s$main, s$main_recipe))) gv_notice("Unapplied main-group draft in Prepare. This view uses the applied grouping.", warning = TRUE),
        if (destination == "plot" && !identical(s$plot, s$plot_draft))
          gv_notice("Unapplied plot default on Group. This view uses the saved display rule.", warning = TRUE))
    }
    output$plot_context <- renderUI(context("plot"))
    output$metric_context <- renderUI(context("metric"))
    output$plot_units <- renderUI(gv_group_table(dataset(), gv_plot_keys(state()$main, state()$plot)))
    output$instance_context <- renderUI({
      s <- state(); d <- dataset()
      tagList(if (!identical(s$instances, s$instance_draft))
        gv_notice("Unapplied instance choices. Use Apply metric instance choices.", warning = TRUE),
        lapply(names(s$instances), function(id) div(class = "gv-unit-card",
          tags$strong(if (id == "mean") "Mean MEDI" else "Time above threshold"),
          if (s$instances[[id]] == "ungrouped") tagList(
            tags$p("Applied: all prepared observations in one pooled unit."),
            gv_notice(if (length(d$ids) > 1L) "This pools different participants and all their dates." else
              "This pools all retained dates for this participant.", warning = TRUE),
            tags$code(paste(d$prepared_ref, id, "ungrouped", sep = " / "))) else
            tagList(tags$p(paste("Applied: inherit main grouping ·", gv_key_label(s$main))),
              tags$code(paste(d$prepared_ref, id, s$mref, sep = " / "))),
          tags$p(class = "gv-small", "Context demonstration only; no metric value calculated."))))
    })

    # An isolated, finite illustration, never an operation on the real dataset.
    recipe_order <- reactiveVal(gv_recipe_orders[[1]])
    recipe_selected <- reactiveVal("hourly")
    recipe_render <- reactiveVal(0L)
    observeEvent(input[["example-selected_step"]], {
      if (input[["example-selected_step"]] %in% recipe_order())
        recipe_selected(input[["example-selected_step"]])
    })
    observeEvent(input[["example-step_order"]], {
      order <- input[["example-step_order"]]
      if (identical(order, recipe_order())) return()
      recipe_render(recipe_render() + 1L)
      if (gv_valid_order(order, recipe_order())) recipe_order(order)
    })
    for (direction in c("earlier", "later")) local({
      way <- direction
      observeEvent(input[[paste0("example_", way)]], {
        recipe_order(gv_move_key(recipe_order(), recipe_selected(),
          if (way == "earlier") -1L else 1L))
      })
    })
    observe({
      i <- match(recipe_selected(), recipe_order())
      updateActionButton(session, "example_earlier", disabled = i <= 1L)
      updateActionButton(session, "example_later", disabled = i >= length(recipe_order()))
    })
    observeEvent(input$reset_recipe, {
      recipe_order(gv_recipe_orders[[1]]); updateSelectInput(session, "coverage", selected = "50")
    })
    recipe <- reactive({
      req(input$coverage %in% c("50", "80", "100"))
      bundle$recipes[[gv_recipe_id(recipe_order(), as.numeric(input$coverage))]]
    })
    output$recipe_chain <- bindEvent(renderUI({
      gv_order_ui("example", recipe_order(), unname(gv_recipe_names[recipe_order()]),
        recipe_selected(), "Select an example step")
    }), recipe_order(), recipe_render())
    output$recipe_result <- renderUI({
      r <- recipe()
      tagList(gv_notice(tags$strong(paste(gv_number(r$rows), "of 2,880 rows retained")),
          tags$p(paste(r$removed, "rows removed. Final grouping:", if (r$scope == "hourly")
            "participant + date + hour." else "participant + date."))),
        div(class = "gv-recipe-table", gv_table(r$stages, "Recorded R results for this exact order and threshold. Grouping steps never remove rows.")),
        gv_table(data.frame(Date = r$daily$day, `Rows retained` = r$daily$rows,
          `Recorded minutes` = r$daily$recorded_minutes,
          `Full-day coverage` = paste0(round(100 * r$daily$coverage, 2), "%"), check.names = FALSE),
          "Original intended UTC days remain the denominator, including days with no retained rows."),
        if (!r$rows) gv_notice("No observations survive this recipe. Regrouping cannot recover them.", warning = TRUE))
    })
  }
}

grouping_vision_app <- function(root = getwd(), build_id = "m9-s1-vision-r6") {
  root <- normalizePath(root)
  bundle <- readRDS(file.path(root, "dev/grouping-vision/recorded-previews.rds"))
  design <- new.env(parent = environment())
  sys.source(file.path(root, "R/conditions.R"), envir = design)
  sys.source(file.path(root, "R/value-validation.R"), envir = design)
  sys.source(file.path(root, "R/design-system.R"), envir = design)
  design$lightlogweb_asset_dir <- function() file.path(root, "inst/app/www")
  design$lightlogweb_sass_file <- function() file.path(root, "inst/app/scss/lightlogweb.scss")
  scope_choices <- c("Use applied main grouping" = "inherit", "Ungrouped: all prepared rows" = "ungrouped")
  shell <- function(...) tags$main(class = "gv-root", ...)
  ui <- design$lightlogweb_page(page_navbar(
    title = design$lightlogweb_wordmark(), id = "workflow", selected = "group",
    window_title = paste("LightLogWeb · Grouping vision", build_id),
    theme = design$lightlogweb_theme(), fillable = FALSE,
    navbar_options = navbar_options(theme = "auto", underline = TRUE),
    header = tagList(design$lightlogweb_head(),
      includeCSS(file.path(root, "dev/grouping-vision/prototype.css")),
      div(class = "gv-build", tags$strong("Development shell · Revised grouping vision"),
        span("Recorded previews; preparation chain and downstream workbenches are sketches."), tags$code(build_id))),
    sidebar = sidebar(width = 225, open = "desktop", title = "Session dataset",
      selectInput("dataset", "Offline example", choices = setNames(names(bundle$datasets),
        vapply(bundle$datasets, `[[`, "", "label"))), uiOutput("source_context")),
    nav_panel("Prepare", value = "prepare", shell(
      tags$p(class = "gv-eyebrow", "PREPARE · GROUPING STEP"), tags$h1("Group observations"),
      tags$p("Edit the grouping at this point in your recipe. The final grouping supplies the metric groups."),
      div(class = "gv-prepare-context",
        tags$strong("Your recipe"), span("Prepared observations → Group observations"),
        tags$details(tags$summary("Recipe actions"),
          actionButton("undo_edit", "Undo recipe edit", icon = icon("rotate-left"), class = "btn-sm", disabled = TRUE))),
      div(role = "status", `aria-live` = "polite", class = "gv-small gv-feedback", textOutput("main_status")),
      div(class = "gv-workspace llw-prepare",
        div(class = "gv-editor", tags$h2("Grouping keys"),
          uiOutput("main_chain"),
          div(class = "gv-add-key",
            selectInput("new_key", "Add a grouping key", choices = setNames(names(gv_keys), gv_keys), selected = "day_type"),
            actionButton("add_key", "Add key", class = "btn-sm")),
          tags$p(class = "gv-small", "All keys are optional. Key order changes nesting, not membership. Removing a key combines units without averaging observations."),
          gv_editor_actions()),
        div(class = "gv-preview",
          div(class = "gv-preview-heading", div(tags$h2("Recipe preview"),
            tags$p(class = "gv-small", "Save a step to refresh. Apply when ready.")),
            actionButton("apply", "Apply", class = "btn-primary", disabled = TRUE)),
          uiOutput("main_preview"))),
      tags$details(class = "gv-roadmap", tags$summary("Explore grouping between preparation steps"),
        tags$h2("Group by hour → require coverage → regroup by day"),
        gv_notice("Isolated synthetic example. These controls do not alter the IZTECH dataset or its main grouping."),
        tags$p("One participant, two intended UTC days, 2,880 one-minute rows. On day 1, the 02:00 hour has 29 recorded minutes; all other hours are complete. On day 2, every hour has exactly 30 recorded minutes. Missing epochs remain rows with missing readings."),
        tags$p("Input grouping is participant + date. Each filter reads the groups at its position. Grouping preserves the one-minute observations; no aggregation happens."),
        selectInput("coverage", "Minimum coverage of the intended group duration", c("50%" = "50", "80%" = "80", "100%" = "100")),
        div(class = "gv-workspace llw-prepare", div(class = "gv-editor", uiOutput("recipe_chain"),
          div(class = "gv-recovery",
            actionButton("example_earlier", "Earlier", class = "btn-sm", `aria-label` = "Move selected example step earlier"),
            actionButton("example_later", "Later", class = "btn-sm", `aria-label` = "Move selected example step later")),
          actionButton("reset_recipe", "Restore hourly example", class = "btn-sm")),
          div(class = "gv-preview", uiOutput("recipe_result"))),
        tags$p("Try moving the coverage step after regrouping by day. The filter now tests complete intended days instead of hours. Removing hour from the grouping never restores excluded observations or resets coverage to 100%.")))),
    nav_panel("Group", value = "group", shell(
      tags$p(class = "gv-eyebrow", "GROUPING OVERVIEW"), tags$h1("Your groups at a glance"),
      tags$p("Metrics use the main grouping from Prepare. Plot defaults control how those observations are arranged for display."),
      uiOutput("group_status"), actionButton("go_prepare", "Edit grouping step in Prepare", class = "btn-primary"),
      div(class = "gv-workspace",
        div(class = "gv-editor", tags$h2("Default for plotting"),
          radioButtons("plot_mode", "Display grouping rule", c("Participant only" = "participant",
            "Follow main grouping" = "inherit", "Choose display keys" = "custom", "One pooled display group" = "pooled")),
          conditionalPanel("input.plot_mode === 'custom'", tags$p(class = "gv-small", "Select the keys to keep separate. All keys, including Participant, are optional."),
            checkboxGroupInput("plot_keys", "Display keys", choices = setNames(names(gv_keys), gv_keys), selected = "Id")),
          uiOutput("plot_rule"), actionButton("apply_plot", "Apply plot default", class = "btn-primary"),
          div(class = "gv-recovery", actionButton("restore_plot", "Restore saved rule", class = "btn-sm"),
            actionButton("undo_plot", "Undo plot apply", class = "btn-sm")),
          div(role = "status", `aria-live` = "polite", class = "gv-small", textOutput("plot_status")),
          tags$p(class = "gv-small", "This default can later be overridden by an individual plot. It never filters observations, changes metric groups or silently averages daily values."),
          div(class = "gv-recovery", actionButton("go_plot", "View plot context", class = "btn-sm"),
            actionButton("go_metrics", "View metric context", class = "btn-sm"))),
        div(class = "gv-preview", uiOutput("preview_cards"), uiOutput("decomposition"),
          radioButtons("inspect", "Inspect grouping", c("Main grouping" = "main", "Plot default" = "plot"), inline = TRUE),
          uiOutput("group_detail"))),
      tags$details(class = "gv-roadmap", tags$summary("Other grouping options and boundary policies"), gv_proposals(bundle)))),
    nav_panel("Visualize", value = "visualize", shell(
      tags$p(class = "gv-eyebrow", "DOWNSTREAM CONTEXT SKETCH"), tags$h1("Plot display groups"),
      uiOutput("plot_context"), actionButton("return_plot", "Return to grouping summary", class = "btn-primary"),
      div(class = "gv-placeholder", tags$h2("Chart workbench comes later"),
        tags$p("The applied display rule and unit list are working. No chart or pooled summary value has been generated.")), uiOutput("plot_units"))),
    nav_panel("Metrics", value = "metrics", shell(
      tags$p(class = "gv-eyebrow", "DOWNSTREAM CONTEXT SKETCH"), tags$h1("Metrics inherit the main grouping"),
      uiOutput("metric_context"), actionButton("return_metrics", "Return to grouping summary", class = "btn-primary"),
      tags$p(class = "gv-placeholder", "Illustrative instances only. No metric values or averages are calculated. Daily metrics can later be summarized by weekday/weekend with an explicit weighting rule."),
      div(class = "gv-instance-editors", selectInput("mean_scope", "Mean MEDI · grouping", scope_choices),
        selectInput("threshold_scope", "Time above threshold · grouping", scope_choices)),
      actionButton("save_instances", "Apply metric instance choices", class = "btn-primary"), uiOutput("instance_context"))),
    nav_spacer(), nav_item(input_dark_mode(id = "mode", mode = "light"))
  ))
  shinyApp(ui, gv_server(bundle))
}
