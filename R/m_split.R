split_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$section(class = "llw-split", `aria-labelledby` = ns("title"),
    shiny::tags$h2(id = ns("title"), tabindex = "-1", "Split or reduce a dataset"),
    shiny::uiOutput(ns("source")),
    shiny::tags$p("Use the original rows. Each copy keeps the full source metadata, including records beyond the selection. Recipes, drafts and history stay with the original."),
    shiny::uiOutput(ns("feedback"), `aria-live` = "polite"),
    shiny::conditionalPanel("output.working === 'yes'", ns = ns,
      shiny::actionButton(ns("cancel"), "Cancel", shiny::icon("stop"))),
    shiny::conditionalPanel("output.retry === 'yes'", ns = ns,
      shiny::actionButton(ns("retry"), "Read source choices again", shiny::icon("rotate-right"))),
    shiny::conditionalPanel("output.working !== 'yes'", ns = ns, shiny::uiOutput(ns("controls"))))
}

split_server <- function(id, source, active, runtime, on_add, on_done, library_names) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    index <- shiny::reactiveVal(NULL)
    error <- shiny::reactiveVal(NULL)
    review <- shiny::reactiveVal(NULL)
    budget <- runtime$profile$cache_max_bytes
    done <- function(value, spec) {
      sent <- spec$payload
      if (!isTRUE(active()) || !identical(sent$record, source()))
        abort_llw("The source changed. Review the split again.", "validation")
      if (!is.null(value$index)) {
        index(value$index)
      } else {
        on_add(sent$record, value$records)
        # Selection changes before the client's tab acknowledgement. Do not
        # start another source scan on the way out of Split.
        previous <<- source()
        index(NULL)
        shiny::showNotification(paste("Created", paste(sent$plan$names, collapse = " and "),
          "from the original rows. The source remains in the library."), type = "message", duration = 8)
        on_done()
      }
    }
    task <- new_long_task(split_worker, "append_merge", runtime,
      revision_lookup = function(id) {
        record <- source()
        if (isTRUE(active()) && identical(record$id, id)) record$revision
      }, on_result = done, operation = "Split")
    working <- shiny::reactive(task$state() %in% c("queued", "running", "finalizing") ||
      identical(task$extended_task$status(), "running"))
    submit <- function(plan = NULL) {
      shiny::req(source(), active())
      error(NULL)
      tryCatch({
        split_budget(source(), budget)
        if (identical(FALSE, task$invoke(list(record = source(), budget = budget, plan = plan),
             dataset_id = source()$id))) error("Wait for the previous task to finish and retry.")
      }, error = function(e) error(llw_public_message(e)))
    }
    # Keep the choice list local to this source. Invalidate an open confirmation
    # on switch, including a change to the same entry's overlays or revision.
    previous <- NULL
    shiny::observe({
      record <- if (isTRUE(active())) source()
      if (identical(previous, record)) return()
      previous <<- record
      shiny::isolate({
        if (!is.null(review())) shiny::removeModal()
        review(NULL)
        index(NULL)
        error(NULL)
        if (working()) task$cancel()
        if (!is.null(record) && isTRUE(active())) submit()
      })
    }, priority = 10)
    shiny::observeEvent(input$retry, submit())
    shiny::observeEvent(input$cancel, task$cancel())
    output$working <- shiny::renderText(if (working()) "yes" else "no")
    output$retry <- shiny::renderText(if (!is.null(source()) && !working() && is.null(index())) "yes" else "no")
    for (name in c("working", "retry")) shiny::outputOptions(output, name, suspendWhenHidden = FALSE)
    output$source <- shiny::renderUI({
      record <- source()
      if (is.null(record)) return(shiny::tags$p("Select a dataset in the library first."))
      shiny::tags$strong(paste(record$display_name, if (!is.null(index()))
        paste("\u00b7", session_number(index()$rows), "source rows")))
    })
    output$feedback <- shiny::renderUI({
      if (is.null(source())) return(NULL)
      if (!is.null(error())) return(shiny::tags$p(role = "alert", error()))
      if (working()) return(shiny::tags$p(if (task$state() == "cancelled") "Stopping the split\u2026" else
        if (is.null(index())) "Reading participant IDs, local dates and categories\u2026" else
          "Checking the memory budget and creating the selected copies\u2026"))
      if (task$state() %in% c("stale", "error", "cancelled"))
        shiny::tags$p(role = "alert", paste(task$status()$message, "No copies were added."))
    })
    output$controls <- shiny::renderUI({
      if (is.null(index())) return(NULL)
      fields <- index()$fields
      base <- source()$display_name
      shiny::tags$fieldset(
        bslib::layout_columns(col_widths = c(6, 6), fill = FALSE,
          bslib::card(fill = FALSE, bslib::card_header("Choose source rows"),
            shiny::selectInput(ns("field"), "Select by",
              stats::setNames(names(fields), vapply(fields, `[[`, "", "label")), width = "100%"),
            shiny::uiOutput(ns("choices")),
            shiny::radioButtons(ns("mode"), "Create in the library",
              c("Two copies, selected and remaining" = "both", "One copy of selected rows" = "keep",
                "One copy excluding selected rows" = "remove")),
            shiny::tags$small("A participant ID includes every source with that ID. Local dates use the original time zone. Searchable groups use source categories with up to 512 values.")),
          bslib::card(fill = FALSE, bslib::card_header("Review the result"),
            shiny::textInput(ns("first"), "First copy name", paste(base, "A"), width = "100%"),
            shiny::conditionalPanel("input.mode === 'both'", ns = ns,
              shiny::textInput(ns("second"), "Second copy name", paste(base, "B"), width = "100%")),
            shiny::uiOutput(ns("counts"), `aria-live` = "polite"),
            # Keep keyboard focus here while a name edit refreshes the counts.
            shiny::actionButton(ns("review"), "Review copies", class = "btn-primary",
              disabled = TRUE))))
    })
    output$choices <- shiny::renderUI({
      f <- index()$fields[[shiny::req(input$field)]]
      if (is.null(f)) return(NULL)
      shiny::div(class = "llw-split-search",
        shiny::selectizeInput(ns("selected"), "Search and select one or more values",
          choices = stats::setNames(paste0(input$field, "_", seq_along(f$levels)), f$text),
          multiple = TRUE, width = "100%",
          options = list(plugins = list("remove_button"), placeholder = "Type to search",
            onType = I("function(query) {
              this.$input.closest('.llw-split-search').find('[role=status]').text(
                query.trim() && !this.hasOptions ? 'No matches. Try fewer characters or a different field.' : '');
            }"),
            onBlur = I("function() {
              this.$input.closest('.llw-split-search').find('[role=status]').empty();
            }"))),
        shiny::tags$div(role = "status", class = "small"))
    })
    plan <- shiny::reactive({
      shiny::req(index(), input$field, input$mode)
      tryCatch({
        p <- split_plan(index(), input$field, input$selected, input$mode,
          input$first %||% "", input$second %||% "")
        for (name in p$names) assert_dataset_display_name_available(name, library_names())
        p
      }, error = identity)
    })
    totals <- function(p) {
      labels <- if (length(p$names) == 1L) c(p$names, "Left out") else p$names
      side <- if (p$mode == "remove") c("Remaining", "Selected") else c("Selected", "Remaining")
      shiny::tagList(lapply(1:2, function(i) shiny::tags$p(shiny::tags$strong(paste(labels[i], "\u00b7", side[i])),
        shiny::tags$br(), paste(session_number(p$rows[i]), "rows \u00b7",
          p$people[i], if (p$people[i] == 1) "participant ID" else "participant IDs"))),
        if (p$overlap) shiny::tags$p(paste(p$overlap,
          if (p$overlap == 1L) "participant ID appears on both sides." else "participant IDs appear on both sides.",
          "No observation is duplicated.")),
        if (index()$missing_id) shiny::tags$p("ID counts include missing or blank IDs."),
        if (any(p$rows[seq_along(p$names)] > visualization_row_limit()))
          shiny::tags$p(paste("At least one copy exceeds the", session_number(visualization_row_limit()),
            "row limit for full plots in Visualize.")))
    }
    output$counts <- shiny::renderUI({
      p <- plan()
      if (inherits(p, "error")) return(shiny::tags$p(llw_public_message(p)))
      totals(p)
    })
    shiny::observe({
      shiny::updateActionButton(session, "review", disabled = inherits(plan(), "error"))
    })
    shiny::observeEvent(input$review, {
      p <- plan()
      shiny::req(!working(), !inherits(p, "error"))
      review(p)
      selected <- if (p$mode == "remove") !p$take else p$take
      values <- index()$fields[[p$field]]$text[selected]
      shiny::showModal(shiny::modalDialog(title = "Create from the original rows?", easyClose = TRUE, fade = FALSE,
        shiny::tags$p(source()$display_name, "\u00b7", p$label),
        shiny::tags$p(class = "text-break",
          shiny::tags$strong(if (p$mode == "remove") "Exclude" else "Selected"),
          paste(utils::head(values, 6L), collapse = ", "),
          if (length(values) > 6L) paste("and", length(values) - 6L, "more")),
        totals(p),
        shiny::tags$p("Prepare will open the first copy. If a copy exceeds the preparation budget, nothing will be added. The original stays in the library."),
        footer = shiny::tagList(shiny::modalButton("Back"),
          shiny::actionButton(ns("create"), "Create and open Prepare", class = "btn-primary"))))
    })
    shiny::observeEvent(input$create, {
      p <- review()
      shiny::removeModal()
      review(NULL)
      if (is.null(p) || !identical(p, plan())) {
        error("Your choices changed. Review the split again.")
        return()
      }
      submit(p)
    })
  })
}
