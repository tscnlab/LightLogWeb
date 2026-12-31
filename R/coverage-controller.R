coverage_record_key <- function(record) paste(record$id, record$revision, sep = "_")

coverage_only_change <- function(previous, record) {
  if (identical(summary_coverage_minimum(previous), summary_coverage_minimum(record))) return(FALSE)
  previous$analysis_settings$daily_coverage_percent <- NULL
  record$analysis_settings$daily_coverage_percent <- NULL
  previous$draft <- record$draft <- NULL
  identical(previous, record)
}

coverage_focus <- function(session, id, reveal = FALSE) {
  session$onFlushed(function() session$sendCustomMessage("llw-coverage-focus",
    list(id = id, reveal = reveal)), once = TRUE)
}

# In the Dashboard module. The applied rule belongs to the committed record.
# A draft lives only in the editor until the user submits it explicitly.
coverage_controller <- function(input, output, session, dataset, view, snapshot,
                                on_daily_coverage, on_interval) {
  policy <- reactiveVal(NULL)
  source_key <- reactiveVal(NULL)
  observe({
    r <- dataset()
    source_key(if (!is.null(r)) coverage_record_key(r))
    policy(if (!is.null(r)) list(key = coverage_record_key(r), minimum = summary_coverage_minimum(r)))
  }, priority = 25)
  output$daily_policy <- renderUI({
    p <- policy()
    if (is.null(on_daily_coverage) || is.null(p)) return(NULL)
    coverage_rule_ui(session$ns, isolate(dataset()), p$key)
  })
  observeEvent(input$apply_rule, {
    x <- input$apply_rule
    r <- req(dataset())
    req(on_daily_coverage)
    if (!identical(x$key, coverage_record_key(r)) ||
        !identical(as.numeric(x$previous), summary_coverage_minimum(r))) {
      showNotification("The dataset or rule changed. Check the current minimum.", type = "warning")
      return()
    }
    tryCatch({
      value <- summary_validate_coverage(suppressWarnings(as.numeric(x$value)))
      on_daily_coverage(value, r$id, r$revision)
      coverage_focus(session, session$ns(paste0("minimum_", x$key)))
    }, error = function(e) {
      showNotification("Enter a percentage between 0 and 100.", type = "error")
    })
  })

  # Small per-scope navigation state. The participant clock depends only on
  # the prepared focus and the selected ID. Changing a date never re-scans it.
  person <- reactiveVal(NULL)
  detail <- reactiveVal(NULL)
  ordering <- reactiveVal("risk")
  context <- reactive({
    s <- view()$snapshot
    list(key = req(source_key()), variable = view()$focus_variable, zone = s$display_timezone)
  })
  track <- reactive({
    selection <- person()
    v <- view()
    id <- if (identical(selection$scope, context())) selection$id else coverage_people(v$coverage)$id[1]
    coverage_track(v, id)
  })
  current <- reactive({
    t <- track()
    x <- detail()
    if (!identical(x$scope, context()) || !identical(x$id, t$id)) {
      x <- list(scope = context(), id = t$id, index = if (NROW(t$events)) t$events$first[1] else 1L,
        event = 0L)
    }
    x$sort <- ordering()
    x
  })
  finder <- reactive({
    p <- req(policy())
    req(identical(p$key, coverage_record_key(snapshot()$record)))
    # A second render of the same state can arrive while a control change
    # travels to the server. Reject a different target, never a repaint.
    state <- current()
    # A new minimum changes eligibility, never the underlying time selection.
    token <- grouping_hash(list(state$scope, state$id, state$index, state$event, state$sort, state$first))
    list(token = token, ui = coverage_finder_ui(session$ns, view(), state, track(), p$minimum, token))
  })
  output$coverage_finder <- renderUI(finder()$ui)
  output$coverage_counts <- renderUI({
    v <- view()
    d <- v$coverage
    counts <- attr(d, "gap_counts")
    if (is.null(counts) || !any(is.finite(d[["Expected epochs"]]))) return(NULL)
    tags$p(tags$strong(paste(v$focus_variable, "\u00b7 Full local days across assessed participants.")),
      paste(" Missing slots include", session_number(sum(d[["Explicit missing focus epochs"]], na.rm = TRUE)),
        "timestamps without usable observations,", session_number(counts[["internal"]]),
        "slots inside recordings or between files and", session_number(counts[["edges"]]),
        "outside the recorded spans. Use the summary card above to change the denominator."))
  })

  open_day <- function() {
    r <- req(dataset())
    req(on_interval, identical(context()$key, coverage_record_key(r)))
    t <- track()
    if (!is.null(t$problem)) annotation_abort(t$problem)
    state <- current()
    state$event <- 0L
    request <- annotation_visit(coverage_visit(t, state, r), view(), r)
    if (!request$limited) request$source <- annotation_source(view(), r)
    request$editing <- !request$limited && nrow(request$shown) > 0L
    on_interval(request, session$ns("open"))
  }
  observeEvent(input$coverage_action, {
    action <- input$coverage_action
    r <- req(dataset())
    if (!identical(action$token, finder()$token) || !identical(context()$key, coverage_record_key(r))) {
      showNotification(if (identical(action$key, "person"))
        "Coverage changed. The participant was not changed. Select the participant again." else
        "Coverage changed. Choose the interval again.", type = "warning")
      return()
    }
    x <- current()
    t <- track()
    key <- action$key
    value <- action$value
    target <- key
    if (key == "person") {
      req(value %in% view()$coverage$Id)
      person(list(scope = context(), id = value))
      detail(NULL)
    } else if (key == "sort") {
      req(value %in% c("risk", "id"))
      ordering(value)
    } else if (key == "suggest") {
      req(value %in% snapshot()$focus_variables)
      updateSelectizeInput(session, "focus_variable", choices = coverage_choices(snapshot()), selected = value, server = TRUE)
      target <- "person"
    } else {
      req(is.null(t$problem))
      if (key == "open") {
        req(on_interval)
        request <- annotation_visit(coverage_visit(t, x, r), view(), r)
        if (!request$limited) request$source <- annotation_source(view(), r)
        on_interval(request, session$ns("open"))
        return()
      }
      n <- suppressWarnings(as.integer(value))
      if (key %in% c("date", "day", "earlier", "later")) {
        count <- nrow(t$days)
        page <- coverage_calendar(count, x$index, x$first)
        if (key %in% c("earlier", "later")) {
          # Keep the selection in its column, even on the last overlapping week.
          first <- req(page[[key]])
          n <- first + (x$index - page$shown[1L])
          if (is.null(coverage_calendar(count, n, first)[[key]])) target <- paste0("day_", n)
        } else {
          req(n %in% seq_len(count))
          first <- coverage_calendar(count, n, page$shown[1L])$shown[1L]
          if (key == "day") target <- paste0("day_", n)
        }
        x$first <- first
        x$index <- n
        x$event <- 0L
      } else {
        events <- coverage_day_events(t, x$index)
        if (key %in% c("previous", "nextpage")) {
          page <- (match(x$event, events) - 1L) %/% 100L
          n <- events[(page + if (key == "previous") -1L else 1L) * 100L + 1L]
          target <- "interval"
        }
        req(n %in% c(0L, events))
        x$event <- n
      }
      detail(x)
    }
    coverage_focus(session, session$ns(target))
  })
  coverage_rank_server(
    input,
    output,
    session,
    view,
    policy,
    context,
    current,
    track,
    person,
    detail
  )
  open_day
}
