summary_method_panel <- function(ns) {
  shiny::div(class = "sum-help",
    shiny::tags$button(type = "button", class = "btn btn-outline-secondary sum-help-trigger",
      popovertarget = ns("methods"), visualization_icon("info-circle"), "How it works"),
    shiny::div(id = ns("methods"), class = "sum-methods", popover = "auto",
      role = "group", `aria-labelledby` = ns("methods_title"),
      shiny::div(class = "sum-method-head",
        shiny::tags$h2(id = ns("methods_title"), "How the summary is calculated"),
        shiny::tags$button(type = "button", class = "btn-close", popovertarget = ns("methods"),
          popovertargetaction = "hide", `aria-label` = "Close calculation details")),
      shiny::tags$h3(shiny::textOutput(ns("table_basis"), inline = TRUE)),
      shiny::p(shiny::textOutput(ns("method"), inline = TRUE)),
      shiny::tags$h3("Daily coverage"),
      shiny::p(shiny::textOutput(ns("coverage_note"), inline = TRUE),
        " A measured zero counts. Partial days contribute their recorded exposure. Excluded days fall below the rule. An unavailable value could not be calculated."),
      shiny::tags$h3("Inspect a day"),
      shiny::p("Open a group and a participant to see dates. Select a date or a dot to open its day profile in Visualize. Back to Summary returns you to the same selection.")))
}

summary_ui <- function(id) {
  ns <- shiny::NS(id)
  when <- function(condition, ...) shiny::conditionalPanel(condition, ns = ns, ...)
  control <- function(id, label, options) shiny::selectInput(ns(id), label, options, selectize = FALSE)
  panel_title <- function(heading, picker) shiny::div(class = "sum-panel-title", heading, picker)
  results <- "output.has_results === 'yes'"
  shiny::tags$main(class = "llw-main-shell llw-summary",
    shiny::tags$link(rel = "stylesheet", href = lightlogweb_asset_url("css/summary.css")),
    shiny::div(class = "sum-page-head", shiny::tags$h1("Exposure summary"),
      when(results, summary_method_panel(ns))),
    shiny::div(class = "sum-context", shiny::uiOutput(ns("source_control")), shiny::uiOutput(ns("context"))),
    when("output.has_basis === 'yes'",
      shiny::div(class = "sum-toolbar", role = "group", `aria-label` = "Summary selection",
        measurement_field(ns, shiny::uiOutput(ns("measure_control"))), shiny::uiOutput(ns("people_control")),
        control("focus", "Focus metric", stats::setNames(names(summary_focus_labels), summary_focus_labels)))),
    when("output.has_basis === 'yes'", shiny::uiOutput(ns("measurement_notice"))),
    shiny::div(role = "status", shiny::uiOutput(ns("notice"))),
    when(results,
      shiny::tags$nav(class = "sum-jumps", `aria-label` = "Summary results",
        shiny::tags$a(href = paste0("#", ns("distribution_heading")), "Jump to distribution", visualization_icon("arrow-down"))),
      shiny::div(class = "sum-grid",
        bslib::card(class = "sum-card sum-means", fill = FALSE,
          bslib::card_header(
            panel_title(shiny::tags$h2(id = ns("means_heading"), tabindex = "-1", "Mean daily exposure"),
              control("weight", "Average weighting",
                c("Equal group weight" = "groups", "Equal participant-day weight" = "days"))),
            shiny::textOutput(ns("counts"), inline = TRUE)),
          bslib::card_body(
            shiny::uiOutput(ns("group_note")),
            shiny::div(id = ns("table_start"), class = "sum-tree", tabindex = "-1",
              role = "region", `aria-label` = "Means and daily coverage", shiny::uiOutput(ns("tree"))),
            shiny::uiOutput(ns("pages")),
            shiny::p(class = "sum-explainer", shiny::textOutput(ns("weight_note"), inline = TRUE)),
            shiny::div(class = "sum-rule sum-coverage-rule",
              shiny::textOutput(ns("coverage_short"), inline = TRUE),
              shiny::actionLink(ns("policy"), "Dashboard coverage settings")))),
        bslib::card(class = "sum-card sum-distribution", fill = FALSE,
          bslib::card_header(
            panel_title(shiny::tags$h2(id = ns("distribution_heading"), tabindex = "-1",
              shiny::span(`data-selected-group` = "participant-days", "Distribution of daily values")),
              control("chart", "Plot type",
                c("Dots by participant" = "dots", "Histogram, all days" = "hist", "Histogram by group" = "hist_groups"))),
            shiny::div(class = "sum-chart-context", shiny::textOutput(ns("chart_caption"), inline = TRUE),
              shiny::div(class = "sum-chart-options",
                when("output.has_pages === 'yes'", bslib::input_switch(ns("page_only"), "Table range only", value = FALSE)),
                when("input.chart === 'hist_groups'", bslib::input_switch(ns("stacked"), "Stack bars", value = TRUE))))),
          bslib::card_body(shiny::uiOutput(ns("plot_region")),
            shiny::p(class = "sum-rule", shiny::textOutput(ns("plot_basis"), inline = TRUE)),
            shiny::div(class = "sum-jumps", shiny::tags$a(href = paste0("#", ns("means_heading")),
              "Back to table", visualization_icon("arrow-up"))))))))
}

summary_server <- function(id, dataset, active, runtime, revision_lookup, on_day, on_prepare, on_group,
                           on_policy, sources = NULL, on_source = NULL, dashboard_focus = shiny::reactive(NULL),
                           dark = shiny::reactive(FALSE), on_unit = NULL, measurements_hub = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    committed <- shiny::reactiveVal(NULL)
    shiny::observe({ shiny::req(active()); committed(dataset()) }, priority = 200)
    context <- shiny::reactive(tryCatch(summary_basis(committed()), error = identity))
    basis <- shiny::reactive({ value <- context(); shiny::req(!inherits(value, "error")); value })
    output$has_basis <- shiny::renderText(if (inherits(context(), "error")) "no" else "yes")
    shiny::outputOptions(output,"has_basis",suspendWhenHidden = FALSE)
    source_options <- shiny::reactive(if (is.null(sources)) character() else sources())
    output$source_control <- shiny::renderUI({
      choices <- source_options()
      if (!length(choices)) return(NULL)
      shiny::div(class = "sum-source", visualization_icon("database"),
        shiny::selectInput(ns("source"), "Session dataset", choices, selected = dataset()$id, selectize = FALSE))
    })
    shiny::observeEvent(input$source, {
      if (!is.null(on_source) && input$source %in% source_options() && !identical(input$source, dataset()$id))
        on_source(input$source)
    }, ignoreInit = TRUE)
    sync_source <- function() shiny::updateSelectInput(session, "source", selected = dataset()$id)
    shiny::observeEvent(input$prepare, on_prepare())
    shiny::observeEvent(input$group, on_group())
    shiny::observeEvent(input$policy, on_policy())
    output$context <- shiny::renderUI({
      r <- context()
      if (inherits(r, "error")) return(NULL)
      grouping <- if (!is.null(r$hierarchy)) paste(r$hierarchy$titles, collapse = " then ") else if (!is.null(r$category)) paste(tools::toTitleCase(r$category), "then participant") else
        if (!length(r$spec$keys)) "All participants" else paste(unname(grouping_keys()[r$spec$keys]), collapse = " + ")
      sep <- shiny::span(`aria-hidden` = "true", "/")
      shiny::tagList(sep, shiny::actionLink(ns("prepare"), paste("Prepared revision", r$revision)),
        sep, shiny::actionLink(ns("group"), grouping, title = "Review the applied grouping"),
        sep, shiny::span(r$zone), sep, shiny::textOutput(ns("window"), inline = TRUE))
    })

    control_id <- function(type) paste0(type, "_", substr(grouping_hash(basis()$id),1,12))
    default_measure <- function(b) {
      focus <- shiny::isolate(dashboard_focus())
      if (length(focus) == 1L && focus %in% names(b$variables)) focus else b$primary
    }
    link_measure <- measurement_link(input, output, session, measurements_hub, "Summary",
      shiny::reactive({
        b <- basis()
        list(id = b$id, primary = default_measure(b),
          units = stats::setNames(rep("lx", length(b$variables)), names(b$variables)))
      }), active, function() control_id("measurement"))
    variable <- link_measure$key
    output$measure_control <- shiny::renderUI({
      b <- basis(); key <- control_id("measurement")
      chosen <- shiny::isolate(variable())
      shiny::selectInput(ns(key), "Measurement", stats::setNames(names(b$variables), paste0(b$variables, " (lx)")),
        selected = chosen, selectize = FALSE)
    })
    all_members <- shiny::reactive({
      b <- basis()
      m <- b$members
      # Suspended HTML outputs are cached by their DOM id. Scope each branch
      # to its applied data so a daily table cannot rebind to another person.
      scope <- substr(grouping_hash(list(b$id, b$revision, b$binding$prepared_checksum,
        b$spec, b$zone, b$minimum)), 1, 16)
      m$person_key <- paste0("p", seq_len(nrow(m)), "_", scope)
      m$group_key <- paste0("g", match(m$category, unique(m$category)), "_", scope)
      m
    })
    output$people_control <- shiny::renderUI({
      m <- all_members()
      key <- control_id("participants")
      choices <- stats::setNames(paste0("id:", m$Id), m$Id)
      selected <- intersect(as.character(shiny::isolate(input[[key]])), unname(choices))
      shiny::div(class = "sum-people-filter",
        shiny::selectizeInput(ns(key), "Filter participants", choices, selected = selected, multiple = TRUE,
          options = list(placeholder = paste("All", nrow(m), if (nrow(m) == 1L) "participant" else "participants"),
            plugins = list("remove_button"), selectOnTab = FALSE, closeAfterSelect = TRUE)),
        shiny::uiOutput(ns("filter_reset"), inline = TRUE))
    })
    selected_ids <- shiny::reactive({
      key <- control_id("participants")
      intersect(substring(as.character(input[[key]]), 4L), all_members()$Id)
    })
    members <- shiny::reactive({
      m <- all_members()
      ids <- selected_ids()
      if (length(ids)) m[m$Id %in% ids, , drop = FALSE] else m
    })
    output$filter_reset <- shiny::renderUI({
      if (length(selected_ids())) shiny::actionLink(ns("clear_person"), "Clear participant filter")
    })
    shiny::observeEvent(input$clear_person,
      shiny::updateSelectizeInput(session, control_id("participants"), selected = character()))
    focus <- shiny::reactive(input$focus %||% names(summary_focus_labels)[1])
    weight <- shiny::reactive(input$weight %||% "groups")
    chart <- shiny::reactive(input$chart %||% "dots")
    key <- shiny::reactive({
      b <- basis()
      grouping_hash(list(id = b$id, revision = b$revision, binding = b$binding, grouping = b$spec,
        zone = b$zone, minimum = b$minimum, variable = variable(), label = b$variables[[variable()]]))
    })
    cache <- shiny::reactiveVal(list())
    last_request <- shiny::reactiveVal(NULL)
    retry <- shiny::reactiveVal(0L)
    task <- new_long_task(summary_worker, "metrics", runtime, revision_lookup,
      operation = "Summary",
      on_result = function(value, spec) {
        cache_key <- spec$payload$key
        entries <- shiny::isolate(cache())
        entries[[cache_key]] <- NULL
        entries <- c(stats::setNames(list(value), cache_key), entries)
        # Only compact participant-day results are retained. The daemon input is never cached.
        sizes <- vapply(entries, function(x) as.numeric(utils::object.size(x)), numeric(1))
        keep <- seq_along(entries) <= 6L & cumsum(sizes) <= as.numeric(runtime$profile$cache_max_bytes)
        keep[1L] <- TRUE
        cache(entries[keep])
      })
    calculated <- shiny::reactive(cache()[[key()]])
    shiny::observe({
      shiny::req(active(), !inherits(context(), "error"))
      target <- key()
      if (!is.null(cache()[[target]]) || task$state() %in% c("queued","running","finalizing")) return()
      attempt <- list(key = target, retry = retry())
      if (identical(attempt, last_request())) return()
      last_request(attempt)
      b <- basis(); payload <- summary_payload(b, variable()); payload$key <- target
      shiny::isolate(task$invoke(payload, b$id))
    })
    shiny::observeEvent(input$retry, retry(retry() + 1L))
    output$notice <- shiny::renderUI({
      b <- context()
      if (inherits(b,"error")) return(llw_status_callout("idle",
        if (inherits(b,"llw_error")) llw_public_message(b) else conditionMessage(b),
        heading = "Summary is unavailable", compact = TRUE,
        action = if (!is.null(committed())) {
          primary <- committed()$analysis_settings$primary_variable
          if (is.function(on_unit) && length(primary) && !is.na(primary) &&
              inherits(b, "llw_summary_unit"))
            shiny::actionLink(ns("check_unit"), paste("Review", primary, "unit"))
          else shiny::actionLink(ns("repair"), "Review preparation")
        }))
      if (!is.null(calculated())) {
        if (b$excluded_rows) return(shiny::p(class = "sum-warning", paste(b$excluded_rows, "rows lack a participant or timestamp.")))
        return(NULL)
      }
      if (task$state() == "error" && identical(last_request()$key,key()))
        return(llw_status_callout("error", llw_public_message(task$error()), heading = "Summary could not be calculated",
          action = shiny::actionButton(ns("retry"), "Try again", class = "btn-outline-secondary"), compact = TRUE))
      llw_status_callout("running", paste("Calculating participant-days for", b$variables[[variable()]], "from the prepared readings."),
        heading = "Calculating summary", compact = TRUE)
    })
    shiny::observeEvent(input$repair, on_prepare())
    shiny::observeEvent(input$check_unit, {
      shiny::req(active(), is.function(on_unit))
      on_unit(committed()$id, committed()$analysis_settings$primary_variable)
    })
    output$has_results <- shiny::renderText(if (!inherits(context(),"error") && !is.null(calculated())) "yes" else "no")
    shiny::outputOptions(output,"has_results",suspendWhenHidden = FALSE)
    # A date link opens the same physical day when the measurement changes.
    # Collapsed tables can briefly show their earlier HTML when reopened.
    day_links <- shiny::reactive({
      b <- basis()
      people <- all_members()
      days <- unique(data.frame(Id = b$ids, date = as.Date(b$data$Datetime, tz = b$zone)))
      person_key <- people$person_key[match(days$Id, people$Id)]
      days$action <- paste("day", person_key, as.integer(days$date), sep = "_")
      days
    })
    leaf_rows <- shiny::reactive(dplyr::left_join(shiny::req(calculated()), day_links(),
      by = c("Id", "date"), relationship = "one-to-one"))
    current_node <- shiny::reactiveVal(0L)
    group_page <- shiny::reactiveVal(1L)
    browse_key <- shiny::reactive(substr(grouping_hash(list(all_members()$person_key,members()$Id)), 1L, 14L))
    shiny::observeEvent(browse_key(), { current_node(0L); group_page(1L) }, priority = 80)
    tree_data <- shiny::reactive(summary_hierarchy_data(leaf_rows(), basis(), focus(), members()$Id, weight()))
    view <- shiny::reactive({
      if (is.null(basis()$hierarchy)) return(summary_view(leaf_rows(), basis(), variable(), focus(), members()$Id, weight()))
      summary_browse_view(tree_data(), basis(), variable(), focus(), weight(), current_node())
    })
    output$window <- shiny::renderText({
      if (is.null(calculated())) return("Finding recorded dates")
      dates <- view()$days$date
      if (!length(dates)) return("No recorded dates in this group")
      paste("Recorded dates", paste(format(unique(range(dates)), "%d %b %Y"), collapse = " to "))
    })
    paged <- shiny::reactive(NROW(view()$children) > 12L)
    output$has_pages <- shiny::renderText(if (paged()) "yes" else "no")
    shiny::outputOptions(output, "has_pages", suspendWhenHidden = FALSE)
    # Leave the plot and its controls in place when only the table changes.
    plot_page <- shiny::reactive(if (paged() && isTRUE(input$page_only)) group_page())
    plot_view <- shiny::reactive(summary_plot_view(view(), plot_page()))
    histogram_groups <- shiny::reactive(levels(summary_histogram_days(plot_view(), "hist_groups")$panel))
    stacked <- shiny::reactive(chart() == "hist_groups" && isTRUE(input$stacked %||% TRUE))
    stack_order <- shiny::reactive({
      if (stacked()) summary_stack_order(histogram_groups(), input$bottom)
    })
    # Ignore clicks sent by a previous plot while the new image is loading.
    scope_key <- shiny::reactive(grouping_hash(list(key(), members()$Id, focus(), chart(),
      current_node(), plot_page(), stack_order())))
    browse_action <- function(node) paste0("browse_", browse_key(), "_", node)
    output$tree <- shiny::renderUI({
      if (is.null(basis()$hierarchy)) return(summary_tree_ui(ns, members(), !is.null(basis()$category)))
      summary_browse_table(ns, view(), browse_action, group_page())
    })
    go_to_group <- function(target) {
      current_node(target)
      group_page(1L)
    }
    shiny::observeEvent(input$empty_parent, {
      path <- view()$path
      shiny::req(nrow(path) > 0L)
      go_to_group(utils::tail(path$parent, 1L))
    })
    branch_observers <- list()
    shiny::observeEvent(list(browse_key(), current_node(), group_page(), !is.null(calculated())), {
      lapply(branch_observers, function(o) o$destroy())
      branch_observers <<- list()
      if (is.null(basis()$hierarchy) || is.null(calculated())) return()
      nodes <- basis()$hierarchy$nodes
      current <- current_node()
      parents <- 0L
      while (current > 0L) {
        current <- nodes$parent[match(current, nodes$node)]
        parents <- c(parents, current)
      }
      children <- view()$children$node
      children <- children[summary_page_rows(length(children), group_page())]
      scope <- browse_key()
      branch_observers <<- lapply(unique(c(parents,children)), function(target) {
        id <- browse_action(target)
        shiny::observeEvent(input[[id]], {
          shiny::req(active(), identical(scope, browse_key()))
          go_to_group(target)
        }, ignoreInit = TRUE)
      })
    })
    # Keep the range control and its keyboard focus until the groups change.
    output$pages <- shiny::renderUI({
      shiny::req(!is.null(calculated()))
      summary_page_picker(ns, NROW(view()$children), group_page())
    }) |> shiny::bindEvent(browse_key(), current_node(), !is.null(calculated()), ignoreNULL = FALSE)
    shiny::observeEvent(input$page, {
      page <- suppressWarnings(as.integer(input$page))
      shiny::req(active(), length(page) == 1L, is.finite(page), page >= 1L,
        page <= ceiling(NROW(view()$children) / 12L))
      group_page(page)
    })
    output$counts <- shiny::renderText({
      v <- view()
      if (length(basis()$mapping$provenance$append_merge$source_records)) {
        d <- v$days
        mapped <- d$note != channel_absence
        return(paste(channel_counts(d$Id, mapped, d$status == "Included"),
          if (!any(mapped)) "Choose a different measurement or participant.",
          if (any(mapped & d$status != "Included")) paste(sum(d$status == "Excluded"),
            "below the daily minimum,", sum(mapped & d$status == "Unavailable"), "unavailable.")))
      }
      paste(summary_scope_label(v), summary_count_label(v$overall), sep = " \u00b7 ")
    })
    output$table_basis <- shiny::renderText(paste(view()$metric, paste0(view()$label," (lx)"), sep = " \u00b7 "))
    output$weight_note <- shiny::renderText({
      v <- view()
      if (v$weighting == "days") "Every included participant-day counts once in each average."
      else if (isTRUE(v$overlapping)) "Contributions are added for each day, then each participant counts equally."
      else if (!is.null(v$children)) "Each eligible group counts equally at the next level up."
      else if (!is.null(v$category)) paste0("Each ",v$category," group counts equally overall. Within a group, each participant counts equally.")
      else "Each participant counts equally overall. Their included days count equally within their mean."
    })
    output$coverage_note <- shiny::renderText(paste0("A day contributes when at least ",basis()$minimum,"% of its calendar hours have a reading."))
    output$coverage_short <- shiny::renderText(paste0("Minimum daily coverage: ",basis()$minimum,"%"))
    output$group_note <- shiny::renderUI({
      v <- view()
      note <- if (isTRUE(v$within_day)) "These daily values count only readings in this group. Coverage is assessed on the whole day."
        else if (isTRUE(v$overlapping)) "A day can contribute to several groups. The total counts each whole day once."
      if (length(note)) shiny::p(class = "sum-notes", note)
    })
    output$method <- shiny::renderText(paste(
      if (focus() == "dose") "LightLogR multiplies each reading by the time it represents and adds the results in lux-hours."
      else paste("LightLogR counts recorded minutes", sub("^Time ", "", view()$metric), "each day."),
      if (!is.null(basis()$hierarchy)) "Coverage is tested on the whole local participant-day. Within-day groups show only the exposure recorded in that group. Overall retains whole days."))
    # Have the current rule and measurement ready as soon as the help opens.
    for (id in c("method", "table_basis", "coverage_note"))
      shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
    output$plot_basis <- shiny::renderText(paste(paste0(view()$label," (lx)"), view()$metric, view()$zone, sep = " \u00b7 "))
    output$chart_caption <- shiny::renderText(summary_chart_caption(plot_view(), chart(), stacked()))
    output$plot_region <- shiny::renderUI({
      v <- plot_view()
      if (v$overall$days == 0L && NROW(v$path)) {
        parent <- if (nrow(v$path) == 1L) "all groups" else v$path$label[nrow(v$path) - 1L]
        return(shiny::p(class = "sum-empty", "This group has no recorded days.",
          summary_branch_link(ns, "empty_parent", paste("Back to", parent))))
      }
      if (nrow(v$days) && "note" %in% names(v$days) && all(v$days$note == channel_absence))
        return(shiny::p(class = "sum-empty", "This source has no such channel. Change the measurement or clear the participant filter."))
      if (!any(v$days$status == "Included")) return(shiny::p(class = "sum-empty",
        if (length(v$plot_rows)) "No eligible days in this range. Choose another range or turn off Table range only."
        else "No eligible day to plot. Select another participant or review the coverage rule."))
      height <- if (chart() == "dots") max(250, nrow(v$people) * 30 + 70) else 250
      legend <- if (chart() == "hist_groups") {
        labels <- histogram_groups()
        if (!length(labels)) return(shiny::p(class = "sum-empty", "These groups have no eligible days to plot."))
        colours <- summary_group_colours(v$group_levels, dark())
        title <- shiny::strong(tools::toTitleCase(v$category %||% "Participant"))
        swatches <- lapply(labels, function(label) visualization_swatch(label, colours[[label]]))
        if (stacked() && length(labels) > 1L) {
          # Keep the controls and keyboard focus in place when the order changes.
          shiny::div(class = "sum-legend sum-stack-legend",
            shiny::radioButtons(ns("bottom"),
              shiny::tagList(title, " \u00b7 Choose the bottom group here or in the plot."),
              choiceNames = swatches, choiceValues = as.list(labels),
              selected = shiny::isolate(stack_order()[1L]), inline = TRUE))
        } else {
          shiny::div(class = "sum-legend", role = "group", `aria-label` = "Histogram groups", title, swatches)
        }
      }
      clickable <- chart() == "dots" || (stacked() && length(histogram_groups()) > 1L)
      plot <- shiny::plotOutput(ns("distribution"), height = paste0(height,"px"),
        click = if (clickable) ns("point"))
      if (chart() == "dots" && nrow(v$people) > 12L) plot <- shiny::div(class = "sum-plot-scroll",
        tabindex = "0", role = "region", `aria-label` = "Daily values by participant", plot)
      details <- if (chart() == "hist_groups" && length(labels) > 4L) summary_interval_counts(v)
      shiny::tagList(plot, legend, details)
    })
    output$distribution <- shiny::renderPlot({
      shiny::req(any(plot_view()$days$status == "Included"))
      if (chart() == "hist_groups") shiny::req(length(histogram_groups()) > 0L)
      pixels <- session$clientData[[paste0("output_", ns("distribution"), "_width")]]
      summary_plot(plot_view(), chart(), scope_key(), dark(), stack_order(), pixels) +
        ggplot2::theme(legend.position = "none")
    }, alt = shiny::reactive(summary_chart_alt(plot_view(), chart(), stack_order())), res = 96)

    # Outputs are bound to physical rows of this dataset, keeping disclosure
    # buttons in place when just the statistic, plot or weighting changes.
    output_ids <- character()
    shiny::observeEvent(all_members(), {
      for (name in output_ids) output[[name]] <- NULL
      output_ids <<- character()
      register <- function(row_key, kind, value = NULL) {
        force(kind); force(value); force(row_key)
        row <- shiny::reactive({
          v <- view()
          x <- switch(kind, overall = v$overall, person = v$people[v$people$Id == value,,drop=FALSE],
            group = v$groups[match(value,v$groups$category),,drop=FALSE])
          shiny::req(nrow(x) == 1L && !is.na(x$days))
          x
        })
        ids <- paste0(c("value_","coverage_"),row_key)
        output[[ids[1]]] <- shiny::renderUI(summary_metric_cell(row(), view()))
        output[[ids[2]]] <- shiny::renderUI(summary_coverage_cell(row()))
        if (kind == "person") {
          days_id <- paste0("dates_",row_key)
          output[[days_id]] <- shiny::renderUI({
            v <- view(); d <- v$days[v$days$Id == value,,drop = FALSE]; shiny::req(nrow(d))
            summary_days_ui(ns,d,v,d$action)
          })
          ids <- c(ids, days_id)
        }
        output_ids <<- c(output_ids,ids)
      }
      if (!is.null(basis()$hierarchy)) return()
      register("overall","overall")
      m <- all_members()
      for (i in seq_len(nrow(m))) register(m$person_key[i],"person",m$Id[i])
      if (!is.null(basis()$category)) for (i in which(!duplicated(m$category)))
        register(m$group_key[i],"group",m$category[i])
    })

    choice <- shiny::reactiveVal(NULL)
    open_days <- function(d, origin = NULL) {
      b <- basis()
      routes <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) {
        f <- d$files[[i]]; data.frame(Id = d$Id[i], date = d$date[i], file = f, label = b$file_names[f])
      }))
      routes <- unique(routes)
      if (nrow(routes) > 1L) {
        choice(list(key = scope_key(), routes = routes, origin = origin))
        shiny::showModal(shiny::modalDialog(title = "Choose a participant and date",
          shiny::selectInput(ns("route"), "Day profile", choices = stats::setNames(seq_len(nrow(routes)),
            paste(routes$label, format(routes$date,"%d %b %Y"), sep = " \u00b7 ")), selectize = FALSE),
          footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("open_route"), "Open day profile", class = "btn-primary"))))
        return()
      }
      row <- routes[1L,,drop=FALSE]
      on_day(list(dataset_id = b$id, revision = b$revision, prepared = b$binding$prepared_checksum,
        participant = row$Id, file = row$label, date = as.character(row$date), zone = b$zone, variable = variable(),
        return_id = ns(origin %||% "distribution_heading"),
        return_group = if (is.null(origin)) "participant-days" else row$Id))
    }
    shiny::observeEvent(input$open_route, {
      pick <- choice(); shiny::removeModal(); choice(NULL)
      shiny::req(identical(pick$key, scope_key()))
      i <- suppressWarnings(as.integer(input$route)); shiny::req(length(i) == 1L, !is.na(i), i %in% seq_len(nrow(pick$routes)))
      row <- pick$routes[i,]; row$files <- list(row$file)
      open_days(row, pick$origin)
    })
    day_observers <- list()
    shiny::observeEvent(day_links(), {
      lapply(day_observers,function(w) w$destroy())
      day_observers <<- lapply(day_links()$action, function(id) {
        force(id)
        shiny::observeEvent(input[[id]], {
          shiny::req(active())
          visible <- view()$days
          row <- visible[visible$action == id,,drop=FALSE]
          if (nrow(row)) open_days(row, id)
        }, ignoreInit = TRUE)
      })
    })
    shiny::observeEvent(input$point, {
      hit <- input$point
      shiny::req(active(), identical(hit$panelvar1, scope_key()))
      if (stacked()) {
        bars <- summary_stack_bins(summary_bins(plot_view(), "hist_groups"), stack_order())
        label <- summary_stack_hit(bars, hit$x, hit$y)
        if (length(label) == 1L && label != stack_order()[1L])
          shiny::updateRadioButtons(session, "bottom", selected = label)
        return()
      }
      shiny::req(chart() == "dots")
      points <- summary_points(plot_view(),scope_key())
      nearest <- shiny::nearPoints(points, hit, xvar = "value", yvar = "y", threshold = 12, addDist = TRUE)
      if (nrow(nearest)) open_days(nearest[nearest$dist_ <= min(nearest$dist_) + 1,,drop=FALSE])
    })
    settings <- shiny::reactive({
      b <- basis(); v <- view()
      list(version = 1L, dataset = b$id, prepared_revision = b$revision, prepared_checksum = b$binding$prepared_checksum,
        recipe = b$binding$recipe, grouping = b$spec, timezone = b$zone, participant_ids = as.list(members()$Id),
        measurement = variable(), window = "all prepared dates", minimum_coverage_percent = b$minimum,
        focus = focus(), unit = v$unit, weighting = weight(), plot = chart(), observation = "included participant-day",
        coverage_basis = "whole local participant-day",
        group_value = if (isTRUE(v$within_day) || isTRUE(v$overlapping)) "exposure contributed inside the group" else "whole local participant-day",
        group_path = if (NROW(v$path)) as.list(v$path$label),
        plot_scope = if (is.null(plot_page())) "all_groups" else "table_range",
        plot_range = if (length(plot_view()$plot_rows)) as.list(range(plot_view()$plot_rows)),
        plot_groups = if (length(plot_view()$plot_rows)) as.list(v$children$label[plot_view()$plot_rows]),
        histogram_groups = if (chart() == "hist_groups") as.list(histogram_groups()),
        histogram_layout = if (chart() == "hist_groups") if (stacked()) "stacked" else "side_by_side",
        histogram_stack_bottom_to_top = if (stacked()) as.list(stack_order()),
        histogram_bar_width = if (chart() == "hist_groups") "equal_within_plot",
        histogram_group_position = if (chart() == "hist_groups" && !stacked()) "fixed_in_legend_order",
        histogram_ticks = if (chart() != "dots") "bin_edges",
        bin_reference = if (chart() != "dots") "prepared dataset, measurement, focus metric and applied coverage",
        bin_edges = if (chart() != "dots") v$bin_edges)
    })
    list(
      settings = settings,
      resync_source = sync_source,
      shown = view,
      plotted = plot_view,
      snapshot = shiny::reactive({
        if (inherits(context(), "error"))
          return(list(issue = "Check the measurement and its unit in Summary."))
        if (is.null(calculated()))
          return(list(
            issue = "Return to Summary and wait for the calculation to finish."
          ))
        s <- settings()
        s$label <- view()$label
        s$category <- basis()$category
        s$hierarchy <- !is.null(basis()$hierarchy)
        s$node <- current_node()
        s$table_page <- group_page()
        s$page <- plot_page()
        s$dark <- isTRUE(dark())
        s$pixels <- session$clientData[[paste0(
          "output_",
          ns("distribution"),
          "_width"
        )]] %||%
          800
        list(settings = s, reference = summary_evidence(view(), plot_view(), s))
      }),
      file_names = shiny::reactive(basis()$file_names)
    )
  })
}
