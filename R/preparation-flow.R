# The recipe workspace shares the classic form controls and their server bindings.
preparation_flow_catalog <- function() {
  list(
    grouping = list(title = "Choose the groups for the next steps",
      note = "Group observations here, apply filters, then regroup when needed.",
      operations = list(
        grouping = c("Group observations", "Set, add or remove grouping keys", "object-group"))),
    filter = list(
      title = "Keep the observations you need",
      note = "Remove rows by participant, time or a condition.",
      operations = list(
        participants = c(
          "Participants",
          "Choose people and recordings",
          "users"
        ),
        dates = c(
          "Date & time",
          "Choose dates or a daily time window",
          "calendar"
        ),
        duration = c(
          "Duration",
          "Keep a length from the start or end",
          "hourglass-half"
        ),
        photoperiod = c("Day / night", "Select light or dark periods", "sun"),
        variable = c(
          "Variable condition",
          "Keep rows matching a condition",
          "filter"
        ),
        coverage = c("Coverage", "Require enough available data", "chart-bar")
      )
    ),
    values = list(
      title = "Work on measurement values",
      note = "Choose, change or add variables while keeping the observations.",
      operations = list(
        match_table = c("Add matching columns", "Match a CSV or Excel table by key or time", "link"),
        select_variables = c("Choose variables", "Keep or drop optional variables", "table-columns"),
        add_photoperiod = c("Add photoperiod", "Add dawn, dusk and day/night", "sun"),
        add_metadata = c("Add metadata", "Attach a field by recording identity", "tags"),
        invalidate = c("Valid range", "Mask values using a condition", "ruler"),
        calibrate = c(
          "Transform",
          "Scale, offset or transform values",
          "sliders"
        ),
        variability = c(
          "Variability",
          "Mask using a moving-window check",
          "wave-square"
        )
      )
    ),
    sampling = list(
      title = "Adjust time and sampling",
      note = "Change timestamps, declare gaps or combine readings.",
      operations = list(
        timezone = c(
          "Time zone",
          "Change the zone or clock interpretation",
          "globe"
        ),
        dst = c(
          "Device DST",
          "Correct a device's daylight-saving shift",
          "clock"
        ),
        gaps = c("Gaps", "Add rows for missing timestamps", "equals"),
        aggregate = c(
          "Aggregate",
          "Summarise into a longer interval",
          "layer-group"
        )
      )
    )
  )
}

prepare_flow_ui <- function(id) {
  ns <- shiny::NS(id)
  controls_ui <- prepare_ui(id)
  take <- function(selector)
    htmltools::tagQuery(controls_ui)$find(selector)$selectedTags()
  by_id <- function(name) take(paste0("#", ns(name)))

  editor <- htmltools::tagQuery(take(".llw-prepare-editor-card"))
  editor$find(".card-header")$before(shiny::tags$header(
    class = "llw-flow-panel-heading llw-flow-editor-heading",
    shiny::tags$div(
      shiny::tags$h3(
        id = ns("flow_heading_edit"),
        class = "llw-flow-destination",
        tabindex = "-1",
        shiny::textOutput(ns("flow_operation"), inline = TRUE)
      ),
      shiny::tags$span(class = "llw-flow-eyebrow", by_id("editor_title"))
    ),
    shiny::actionButton(
      ns("flow_change"),
      "Change operation",
      shiny::icon("arrows-rotate"),
      class = "btn-outline-secondary"
    )
  ))
  editor$find(".card-header")$remove()
  editor$find(".llw-prepare-save-actions")$remove()
  editor$find(paste0("#", ns("new_step")))$remove()
  # The operation catalogue drives the existing radio/tab controls. They stay
  # mounted for acknowledgements and switching an operation never rebuilds them.
  editor$find(paste0("#", ns("preparation_category")))$addClass(
    "llw-flow-binding d-none nav-hidden"
  )
  for (name in c("step_type", "value_type", "sampling_type"))
    editor$find(paste0("#", ns(name)))$addClass("llw-flow-binding d-none")

  editor$find(".llw-prepare-target")$prepend(shiny::tags$h4("Variables"))
  sections <- c(
    "input.value_type === 'variability'" = "Window and condition",
    "input.value_type === 'invalidate'" = "Condition",
    "input.value_type === 'calibrate'" = "Transformation",
    "input.sampling_type === 'aggregate'" = "Aggregation",
    "input.sampling_type === 'gaps'" = "Gap handling",
    "input.sampling_type === 'timezone'" = "Time interpretation"
  )
  editor$find(".shiny-panel-conditional")$each(function(tag, i) {
    condition <- tag$attribs[["data-display-if"]]
    # Only the main settings sections contain inputs. Explanatory conditional
    # text in disclosures keeps its existing hierarchy.
    controls <- htmltools::tagQuery(tag)
    if (condition %in% names(sections) &&
        (length(controls$find("input")$selectedTags()) ||
         length(controls$find("select")$selectedTags()))) {
      tag$attribs$class <- paste(tag$attribs$class, "llw-flow-settings-group")
      tag$children <- c(list(shiny::tags$h4(sections[[condition]])), tag$children)
    }
  })

  preview <- htmltools::tagQuery(take(".llw-prepare-impact-card"))
  preview$find(".card-header")$remove()
  preview$find(paste0("#", ns("action_status")))$remove()
  plot_controls <- preview$find(".llw-prepare-plot-controls")$selectedTags()
  day_actions <- preview$find(".llw-prepare-day-actions")$selectedTags()
  preview$find(".llw-prepare-plot-controls")$remove()
  preview$find(".llw-prepare-day-actions")$remove()
  preview$find(paste0("#", ns("view_status")))$before(
    shiny::tags$details(
      class = "llw-flow-preview-controls",
      shiny::tags$summary(shiny::icon("sliders"), "Comparison and day"),
      plot_controls,
      day_actions
    )
  )

  pick <- lapply(preparation_flow_catalog(), function(group) {
    shiny::tags$section(
      class = "llw-flow-operation-group",
      shiny::tags$h4(group$title),
      shiny::tags$p(group$note),
      shiny::tags$div(
        class = "llw-flow-operation-grid",
        lapply(names(group$operations), function(key) {
          item <- group$operations[[key]]
          shiny::actionButton(
            ns(paste0("flow_pick_", key)),
            shiny::tagList(
              shiny::icon(item[[3L]], class = "llw-flow-tile-icon"),
              shiny::tags$span(
                class = "llw-flow-tile-copy",
                shiny::tags$strong(item[[1L]]),
                if(key == "match_table") shiny::textOutput(ns("join_tile"), container = shiny::tags$small, inline=TRUE) else shiny::tags$small(item[[2L]])
              ),
              shiny::icon("arrow-right", class = "llw-flow-tile-arrow")
            ),
            class = "llw-flow-operation-tile"
          )
        })
      )
    )
  })
  shiny::tags$section(
    id = ns("flow_root"),
    class = "llw-prepare llw-prepare-flow",
    `aria-label` = "Prepare dataset",
    htmltools::htmlDependency(
      name = "llw-prepare-flow-navigation",
      version = "0.1.0",
      src = c(file = lightlogweb_asset_dir()),
      script = "js/prepare-flow-navigation.js",
      all_files = FALSE
    ),
    shiny::tags$header(
      class = "llw-flow-intro",
      shiny::tags$h2("Prepare your data"),
      shiny::conditionalPanel(
        "output.flow_has_observations === 'yes'", ns = ns,
        shiny::tags$p("Steps run in order from the original observations.")
      ),
      shiny::conditionalPanel(
        "output.flow_has_observations === 'no'", ns = ns,
        shiny::tags$p("Choose a dataset containing observations to prepare data.")
      )
    ),
    by_id("heading"),
    shiny::conditionalPanel("output.over_budget === 'yes'", ns = ns, class = "llw-prepare-over-budget",
      shiny::tags$section(class = "llw-flow-result-card",
        shiny::tags$h3("Prepare a smaller copy"),
        shiny::uiOutput(ns("split_reason")),
        shiny::tags$p("Choose participants, local dates or categories. The original remains in your library."),
        shiny::actionButton(ns("open_split"), "Split or reduce this dataset",
          shiny::icon("scissors"), class = "btn-primary"))),
    shiny::tags$div(
      class = "llw-flow-workspace",
      shiny::tags$aside(
        class = "llw-flow-rail",
        `aria-label` = "Recipe workspace",
        shiny::tags$div(
          class = "llw-flow-rail-intro",
          shiny::tags$header(
            class = "llw-flow-panel-heading",
            shiny::tags$h3(shiny::icon("list-check"), "Your recipe")
          ),
          by_id("chain_changes"),
          by_id("recipe_list")
        ),
        shiny::tags$div(
          class = "llw-flow-sequence",
          preparation_recipe_source_ui(),
          shiny::conditionalPanel(
            "output.has_steps === 'yes'",
            ns = ns,
            class = "llw-prepare-recipe-choices",
            by_id("recipe_choices")
          ),
          shiny::actionButton(
            ns("flow_add"), "Add step", shiny::icon("plus"),
            class = "btn-primary llw-flow-add-step"
          )
        ),
        by_id("pending_removals"),
        shiny::actionButton(
          ns("flow_result"),
          "Review result",
          shiny::icon("chart-line"),
          class = "llw-flow-review-link"
        ),
        shiny::tags$details(
          class = "llw-flow-recipe-tools",
          shiny::tags$summary("Recipe actions"),
          by_id("undo_edit"),
          by_id("reset"),
          shiny::tags$p(
            "Reset restores the original data and clears this recipe."
          )
        )
      ),
      shiny::tags$div(
        class = "llw-flow-feedback",
        by_id("action_status"),
        shiny::conditionalPanel(
          "output.flow_dirty === 'yes' && input.flow_view !== 'edit'",
          ns = ns,
          shiny::tags$div(
            class = "llw-flow-draft-note",
            role = "status",
            shiny::tags$span("You have unsaved step settings."),
            shiny::actionButton(
              ns("flow_resume"),
              "Return to step",
              shiny::icon("pen")
            )
          )
        )
      ),
      shiny::tags$div(
        class = "llw-flow-main",
        shiny::tags$div(
          class = "llw-flow-content",
          bslib::navset_hidden(
            id = ns("flow_view"),
            selected = "result",
            bslib::nav_panel(
              "Review",
              value = "result",
              shiny::tags$div(
                class = "llw-flow-stage-heading",
                shiny::tags$div(
                  shiny::tags$h3(
                    id = ns("flow_heading_result"),
                    class = "llw-flow-destination",
                    tabindex = "-1",
                    "Review your recipe"
                  ),
                  shiny::conditionalPanel(
                    "output.flow_has_observations === 'no'", ns = ns,
                    shiny::tags$p("This source is empty. Your saved recipe remains available for review.")
                  )
                ),
                shiny::conditionalPanel(
                  "output.flow_can_return === 'yes' && output.flow_dirty !== 'yes'",
                  ns = ns,
                  shiny::actionButton(ns("flow_back"), "Back to settings",
                    shiny::icon("pen"))
                )
              )
            ),
            bslib::nav_panel(
              "Choose",
              value = "choose",
              shiny::tags$div(
                class = "llw-flow-stage-heading",
                shiny::tags$div(
                  shiny::tags$span(
                    class = "llw-flow-eyebrow",
                    "Choose an operation"
                  ),
                  shiny::tags$h3(
                    id = ns("flow_heading_choose"),
                    class = "llw-flow-destination",
                    tabindex = "-1",
                    "What would you like to do?"
                  )
                )
              ),
              shiny::div(class = "ann-route",
                shiny::actionButton(ns("ann_route"), "Annotate readings", shiny::icon("tag"),
                  class = "btn-outline-primary"),
                shiny::span("Choose a date in Quality & coverage and open it in Visualize.")),
              shiny::uiOutput(ns("pending_operation")),
              pick
            ),
            bslib::nav_panel(
              "Configure",
              value = "edit",
              shiny::conditionalPanel(
                "output.flow_has_observations === 'yes'", ns = ns,
                class = "llw-prepare-workflow llw-flow-editor",
                editor$allTags(),
                shiny::tags$div(
                  class = "llw-flow-editor-actions",
                  shiny::uiOutput(ns("join_check_at_save"), class = "llw-join-check-action"),
                  shiny::conditionalPanel(
                    "output.flow_editing === 'yes'",
                    ns = ns,
                    by_id("save_step")
                  ),
                  by_id("save_new"),
                  by_id("new_step")
                )
              )
            )
          ),
          shiny::conditionalPanel(
            "input.flow_view !== 'choose'", ns = ns,
            class = "llw-flow-preview-pane",
            shiny::tags$section(
              class = "llw-flow-result-card",
              `aria-label` = "Recipe preview",
              shiny::tags$header(
                class = "llw-flow-panel-heading llw-flow-result-heading",
                shiny::tags$div(
                  shiny::conditionalPanel("input.flow_view === 'edit'", ns = ns,
                    shiny::tags$h3(shiny::icon("chart-line"), "Recipe preview")),
                  shiny::conditionalPanel(
                    "input.flow_view !== 'edit' && output.flow_has_observations === 'yes'", ns = ns,
                    shiny::tags$p("Compare counts and a day of readings before applying the recipe.")
                  ),
                  shiny::conditionalPanel(
                    "output.flow_has_observations === 'no'", ns = ns,
                    shiny::tags$p("There are no observations to prepare or apply.")
                  )
                ),
                by_id("apply")
              ),
              shiny::conditionalPanel(
                "input.flow_view === 'edit'", ns = ns,
                shiny::actionButton(ns("flow_expand"), "Expand preview",
                  shiny::icon("expand"), class = "btn-outline-secondary btn-sm")
              ),
              shiny::uiOutput(ns("join_scope")),
              shiny::uiOutput(ns("join_recheck")),
              shiny::uiOutput(ns("join_preview")),
              preview$allTags(),
              shiny::tags$div(class = "llw-flow-axis-note", by_id("plot_axis_label"))
            )
          )
        )
      )
    )
  )
}

# UI navigation only. Operation selection goes through the same acknowledged
# form transaction; saves, previews and commits remain in prepare_server().
preparation_flow_navigation <- function(
  input,
  output,
  session,
  context,
  form_type,
  editing_id,
  loading_form,
  dirty,
  new_form_defaults,
  set_form,
  opening,
  active_key,
  join_blocked = function() FALSE
) {
  # The operation catalogue contains no data. Let people browse it while
  # inspection runs. A choice opens settings only for that same source.
  choice <- shiny::reactiveVal(NULL)
  view <- shiny::reactiveVal("result")
  has_observations <- shiny::reactive(!is.null(context()) && context()$rows > 0L)
  go <- function(to) {
    if (to != "choose") choice(NULL)
    if (to != "result" && !has_observations() &&
        !(to == "choose" && opening())) to <- "result"
    view(to)
    bslib::nav_select("flow_view", selected = to, session = session)
    session$onFlushed(
      function()
        session$sendCustomMessage(
          "llw-prepare-flow-navigate",
          list(
            root = session$ns("flow_root"),
            target = session$ns(paste0("flow_heading_", to))
          )
        ),
      once = TRUE
    )
  }
  # Empty sources have no editable operation. Keep their saved recipe and
  # zero-row result visible, without showing another dataset's retained form.
  shiny::observeEvent(context(), {
    if (!has_observations() && !opening()) go("result")
  })
  start <- function() {
    shiny::req(context(), is.null(loading_form()))
    set_form(new_form_defaults())
    go("choose")
  }
  shiny::observeEvent(input$flow_add, {
    if (opening()) {
      choice(list(source = active_key()))
      go("choose")
    } else if (dirty()) {
      shiny::showModal(shiny::modalDialog(
        title = "Start a new step?",
        "Your current step has unsaved changes. Save them first, or discard them to start another step.",
        footer = shiny::tagList(
          shiny::modalButton("Keep editing"),
          shiny::actionButton(
            session$ns("flow_discard"),
            "Discard and start new step",
            class = "btn-danger"
          )
        )
      ))
    } else start()
  })
  shiny::observeEvent(input$flow_discard, {
    shiny::removeModal()
    start()
  })
  shiny::observeEvent(input$flow_change, go("choose"))
  shiny::observeEvent(input$flow_result, go("result"))
  shiny::observeEvent(input$flow_expand, go("result"))
  shiny::observeEvent(input$flow_back, go("edit"))
  shiny::observeEvent(input$flow_resume, go("edit"))
  select_operation <- function(group, key) {
    bslib::nav_select("preparation_category", selected = group, session = session)
    control <- switch(group, grouping = NULL, filter = "step_type",
      values = "value_type", sampling = "sampling_type")
    if (!is.null(control)) shiny::updateRadioButtons(
      session, control, selected = if (key == "dates") "time" else key)
    go("edit")
  }
  for (category in names(preparation_flow_catalog()))
    for (operation in names(preparation_flow_catalog()[[category]]$operations))
      local({
        key <- operation
        group <- category
        shiny::observeEvent(input[[paste0("flow_pick_", key)]], {
          if (opening() || !is.null(loading_form())) {
            if (identical(view(), "choose") && !is.null(active_key()))
              choice(list(source = active_key(), group = group, key = key))
            return()
          }
          shiny::req(has_observations())
          select_operation(group, key)
        })
      })
  shiny::observe({
    selected <- choice()
    if (is.null(selected)) return()
    if (!identical(selected$source, active_key()) || (!opening() && !has_observations())) {
      # Do not strand a new dataset on the old chooser after a switch,
      # a failed inspection or a cancelled source check.
      shiny::isolate(go("result"))
    } else if (has_observations() && is.null(loading_form())) {
      if (is.null(selected$key)) choice(NULL) else
        shiny::isolate(select_operation(selected$group, selected$key))
    }
  })
  output$pending_operation <- shiny::renderUI({
    selected <- choice()
    if (is.null(selected$key)) return(NULL)
    label <- preparation_flow_catalog()[[selected$group]]$operations[[selected$key]][[1L]]
    shiny::tags$p(role = "status", shiny::tags$strong(label),
      "selected. Settings will open when the source check finishes.")
  })
  output$flow_operation <- shiny::renderText({
    type <- form_type()
    key <- if (type %in% c("datetimes", "clock")) "dates" else if (
      type == "transform"
    )
      "calibrate" else type
    for (group in preparation_flow_catalog())
      if (!is.null(group$operations[[key]]))
        return(group$operations[[key]][[1L]])
    "Configure step"
  })
  output$flow_dirty <- shiny::renderText(if (dirty()) "yes" else "no")
  output$flow_editing <- shiny::renderText(
    if (is.null(editing_id())) "no" else "yes"
  )
  # A new match can have an unread selection without a saved step ID.
  # Keep the editor reachable from both ways of opening the full review.
  output$flow_can_return <- shiny::renderText({
    if (!is.null(editing_id()) ||
        (has_observations() && identical(form_type(), "match_table"))) "yes" else "no"
  })
  # A pending, failed or cancelled inspection cannot certify an empty source.
  output$flow_has_observations <- shiny::renderText({
    if (is.null(context())) "unknown" else if (has_observations()) "yes" else "no"
  })
  for (name in c("flow_dirty", "flow_editing", "flow_can_return", "flow_has_observations"))
    shiny::outputOptions(output, name, suspendWhenHidden = FALSE)
  shiny::observe({
    shiny::updateActionButton(
      session,
      "flow_add",
      disabled = !opening() && (!has_observations() || !is.null(loading_form()))
    )
    shiny::updateActionButton(
      session,
      "save_new",
      label = if (is.null(editing_id())) "Add step and preview" else
        "Save as another step",
      disabled = !has_observations() || !is.null(loading_form()) || join_blocked()
    )
    shiny::updateActionButton(
      session,
      "new_step",
      label = "Discard changes",
      disabled = !dirty()
    )
  })
  list(
    view = shiny::reactive(view()),
    # Saving in the editor updates the adjacent preview without moving focus
    # or scroll. A save requested from Review keeps the full-width result.
    saved = function() invisible(NULL),
    edit = function() go("edit"),
    cleared = function() go("result")
  )
}
