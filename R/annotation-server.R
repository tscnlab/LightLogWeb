annotation_server <- function(input, output, session, visit, dataset, prepare, budget, library_ids = NULL,
                              open_day = NULL) {
  editor <- reactiveVal(NULL)
  picked <- reactiveVal(NULL)
  message <- reactiveVal(NULL)
  problem <- reactiveVal(NULL)
  reviewed <- reactiveVal(NULL)
  paused <- reactiveVal(NULL)
  refresh_nav <- reactiveVal(0L)
  # One collection per library dataset in this session. Keep the saved recipe
  # separate from the draft until Prepare accepts the entire transaction.
  books <- reactiveValues()
  previous <- reactiveValues()
  # Zoom is a session display preference. Keep it out of the replay rules,
  # including when the same selection is reopened after a Prepare Apply.
  windows <- list()
  colours <- list()
  window_key <- function(b, p) grouping_hash(list(b$binding$raw_checksum,
    p$channel, p$zone, p$column, p$files, p$bounds))
  if (!is.null(library_ids)) observeEvent(library_ids(), {
    windows <<- windows[intersect(names(windows), library_ids())]
    colours <<- colours[intersect(names(colours), library_ids())]
    for (id in setdiff(names(books), library_ids()))
      books[[id]] <- previous[[id]] <- NULL
  }, ignoreNULL = FALSE)
  book <- reactive({
    record <- dataset()
    if (is.null(record)) return(NULL)
    b <- books[[record$id]]
    if (!is.null(b) && identical(b$binding$revision, record$revision) &&
        identical(b$binding$raw_checksum, record$raw_checksum)) b
  })
  observeEvent(dataset(), {
    r <- req(dataset())
    if (!identical(paused()$v$key, coverage_record_key(r))) paused(NULL)
    if (!is.null(books[[r$id]]) && is.null(book())) {
      books[[r$id]] <- previous[[r$id]] <- NULL
      showNotification("The dataset revision changed. The previous section draft was cleared.", type = "warning")
    }
  }, priority = 85)
  store <- function(b, undo = TRUE, in_review = FALSE) {
    id <- req(dataset())$id
    previous[[id]] <- if (undo) book()
    books[[id]] <- b
    reviewed(if (in_review) b$token)
    problem(NULL)
  }
  compatible <- function(v, b) {
    is.null(b) || (identical(v$step, b$step) && identical(v$variable, b$source$focus_variable) &&
      identical(v$zone, b$source$snapshot$display_timezone))
  }
  active <- reactive(!is.null(editor()) && !is.null(visit()))
  allowed <- reactive(active() && !editor()$pending && compatible(visit(), book()))
  modifying <- reactive(!is.null(editor()$index))
  replacing <- reactive(modifying() && !isTRUE(editor()$copy))
  original <- reactive(if (modifying()) book()$parts[[editor()$index]])
  # Editing section N must see only labels that precede N. The full list
  # (including the old section) stays intact until a replacement is confirmed.
  prior <- reactive({
    b <- book()
    if (!replacing()) return(b)
    before <- seq_len(editor()$index - 1L)
    annotation_book(b$source, b$binding, b$parts[before], b$rows[before], b$step)
  })
  overlay <- reactive({
    v <- req(visit())
    if (!compatible(v, book())) return(v)
    annotation_overlay(v, prior())
  })
  begin <- function(bounds = NULL, edit = NULL) {
    v <- req(visit())
    b <- book()
    req(!v$limited, !is.null(v$annotation), compatible(v, b))
    picked(bounds)
    message(NULL)
    pending <- is.null(v$step) && !is.null(prepare) && prepare$annotation_pending(req(dataset()))
    editor(list(token = new_stable_id("selection"), initial = bounds, pending = pending,
      index = edit$index, copy = edit$copy, fields = edit$fields))
  }
  observeEvent(visit(), {
    editor(NULL)
    picked(NULL)
    message(NULL)
    v <- visit()
    if (!is.null(v)) paused(NULL)
    if (isTRUE(v$editing)) begin(v$restart$bounds, v$restart)
  }, ignoreNULL = FALSE, priority = 50)
  output$annotating <- renderText(if (active()) "yes" else "no")
  outputOptions(output, "annotating", suspendWhenHidden = FALSE)
  resume_ui <- function(id) {
    b <- book()
    if (is.null(b)) return(NULL)
    tags$div(class = "ann-resume",
      tags$span(icon("tags"), paste(length(b$parts), "annotation sections in Visualize"),
        if (!is.null(b$step)) " \u00b7 Editing a saved step"),
      actionButton(id, "Resume sections", class = "btn-outline-primary btn-sm"))
  }
  output$ann_dashboard_resume <- renderUI(resume_ui("ann_dashboard_return"))
  output$ann_prepare_resume <- renderUI(resume_ui("ann_prepare_return"))
  output$ann_entry <- renderUI({
    v <- req(visit())
    if (!compatible(v, book())) return(actionButton("ann_return", "Resume sections", class = "btn-primary"))
    if (v$limited || !nrow(v$shown) || is.null(v$annotation)) return(NULL)
    if (active() && editor()$pending) return(NULL)
    if (active()) return(tags$p(class = "cov-guide", "Purple marks the current selection."))
    actionButton("ann_open", if (is.null(book())) "Annotate readings" else "Continue annotating",
      icon = icon("tag"), class = "btn-outline-primary")
  })
  observeEvent(input$ann_open, {
    begin()
    target <- if (editor()$pending) "ann_prepare" else "ann_start"
    coverage_focus(session, target, TRUE)
  }, ignoreInit = TRUE)
  observeEvent(input$ann_prepare, {
    req(active(), editor()$pending)
    nav_select("main_nav", selected = "prepare", session = session)
  }, ignoreInit = TRUE)
  observeEvent(input$ann_cancel, {
    if (modifying()) {
      begin()
      review(FALSE)
      return()
    }
    if (!is.null(book())) {
      begin()
      coverage_focus(session, "ann_start")
    } else {
      editor(NULL)
      coverage_focus(session, "ann_open")
    }
  }, ignoreInit = TRUE)
  choose <- function(x) {
    v <- req(visit())
    req(!v$limited, length(x))
    if (!compatible(v, book())) {
      showNotification("Resume your saved list or discard it before changing the measurement.", type = "warning")
      return()
    }
    bounds <- annotation_pick(v, x, session$clientData$output_coverage_plot_width %||% 800)
    if (is.null(bounds)) {
      showNotification("No recorded reading there. The previous selection is unchanged.", type = "warning")
    } else if (is.null(editor())) begin(bounds) else if (!editor()$pending) {
      picked(bounds)
      message(NULL)
      label <- annotation_stamp(v, bounds)
      updateTextInput(session, "ann_start", value = label[1])
      updateTextInput(session, "ann_end", value = label[2])
    }
  }
  observeEvent(input$ann_point, choose(input$ann_point$x))
  observeEvent(input$ann_drag, choose(c(input$ann_drag$xmin, input$ann_drag$xmax)))

  # The fields currently displayed by the browser must still match the
  # preview when Keep is pressed. Only an in-place replacement is locked.
  normalize <- function(x) {
    v <- overlay()
    fixed <- if (replacing()) original()$column
    if (!is.null(fixed)) {
      x$column <- fixed
      x$use <- if (fixed %in% v$annotation$labels) fixed else ""
    } else if (!length(v$annotation$labels)) x$use <- ""
    if (!nzchar(x$use)) x$policy <- "" else x$column <- ""
    if (length(unique(v$shown$file)) <= 1L) x$file <- ""
    x
  }
  form <- reactive({
    req(allowed(), !is.null(input$ann_start), !is.null(input$ann_label))
    normalize(list(start = trimws(input$ann_start), end = trimws(input$ann_end %||% ""),
      operator = input$ann_operator %||% "all", threshold = input$ann_threshold %||% "",
      file = input$ann_file %||% "", use = input$ann_use %||% "", column = input$ann_column %||% "",
      label = input$ann_label, policy = input$ann_policy %||% ""))
  })
  preview <- reactive({
    settings <- form()
    tryCatch({
      result <- annotation_preview(overlay(), settings, picked(), original())
      if (isTRUE(editor()$copy) && identical(result$args$column, original()$column))
        annotation_abort("Choose another column for the copy.")
      result
    }, llw_error = function(e) llw_public_message(e))
  })
  blocked <- reactive({
    r <- req(dataset())
    preparation_memory_estimate(length(r$raw_payload)) > budget || as.numeric(utils::object.size(r)) > budget
  })
  output$ann_navigation <- renderUI({
    if (!allowed()) return(NULL)
    refresh_nav()
    annotation_nav(visit(), book(), editor()$token, modifying())
  })
  output$ann_editor <- renderUI({
    if (!active()) return(NULL)
    if (editor()$pending) return(tags$section(class = "ann-result ann-hint", role = "status",
      tags$p(tags$strong("Prepare has pending changes. "),
        "Apply or discard those edits before selecting readings to label."),
      actionButton("ann_prepare", "Return to Prepare", class = "btn-primary")))
    b <- book()
    last <- if (length(b$parts)) b$parts[[length(b$parts)]]
    annotation_ui(overlay(), editor()$initial, editor()$token, blocked(), last,
      if (replacing()) original()$column, editor())
  })
  token <- reactive(grouping_hash(list(editor()$token, book()$token, form(), picked())))
  observeEvent(form(), message(NULL), ignoreInit = TRUE)
  output$ann_quick <- renderUI({
    result <- preview()
    n <- if (is.list(result)) length(result$hit$rows) else 0L
    tagList(if (n) tags$strong(paste(session_number(n), "selected")),
      tags$button(type = "button", class = "btn btn-primary", id = "ann_keep",
        `data-preview` = token(), disabled = if (!is.list(result) || !result$ready) "disabled",
        icon(if (replacing()) "check" else "plus"), if (replacing()) "Update section" else
          if (isTRUE(editor()$copy)) "Keep copy" else "Keep section"))
  })
  output$ann_review <- renderUI({
    req(allowed())
    tagList(if (!is.null(message())) tags$p(class = "ann-hint", role = "alert", message()),
      annotation_review_ui(overlay(), preview(), blocked(), token(), !is.null(book()), replacing()))
  })
  send <- function(b) {
    r <- req(dataset())
    id <- r$id
    sent <- b$token
    force(sent)
    prepare$add_annotation(r, b$groups, b$step, b$binding, function() {
      if (identical(books[[id]]$token, sent)) books[[id]] <- previous[[id]] <- NULL
    })
    removeModal()
    editor(NULL)
    nav_select("main_nav", selected = "prepare", session = session)
  }
  observeEvent(input$ann_submit, {
    request <- input$ann_submit
    v <- req(visit())
    r <- req(dataset())
    req(allowed(), !blocked(), identical(input$main_nav, "visualize"))
    if (!identical(coverage_record_key(r), v$key) || !identical(request$preview, token()) ||
        !identical(form(), normalize(request$values[names(form())]))) {
      message("The selection changed. Review the current preview and try again.")
      return()
    }
    result <- preview()
    req(is.list(result), result$ready)
    tryCatch({
      b <- book() %||% annotation_book(v$source, preparation_binding(r))
      if (is.null(b$step) && prepare$annotation_pending(r))
        annotation_abort("Prepare has pending changes. Apply or discard those edits first.")
      editing <- modifying()
      at <- if (replacing()) editor()$index else length(b$parts) + 1L
      next_book <- annotation_change(b, at, result$args, v$shown$row[result$hit$rows])
      key <- window_key(b, result$args)
      windows[[r$id]][[key]] <<- list(span = v$span %||% 0, anchor = mean(v$xlim))
      if (isTRUE(request$keep)) {
        store(next_book)
        begin()
        if (editing) review(FALSE) else coverage_focus(session, "ann_start")
      } else {
        req(is.null(book()))
        send(next_book)
      }
    }, llw_error = function(e) message(llw_public_message(e)))
  })

  # Cache just the current participant's clock while moving among dates.
  last_track <- NULL
  observeEvent(dataset(), last_track <<- NULL, ignoreNULL = FALSE)
  move <- function(source, id, date, step = NULL, focus = "ann_date",
                   position = NULL, restart = NULL, part = NULL) {
    r <- req(dataset())
    if (is.null(last_track) || !identical(last_track$id, id) ||
        !identical(last_track$variable, source$focus_variable) ||
        !identical(last_track$origin, step)) {
      last_track <<- coverage_track(source, id)
      last_track$origin <<- step
    }
    v <- annotation_day(source, r, id, date, step, last_track, position$span %||% 0,
      position$anchor, position$bounds)
    if (!is.null(part)) {
      restart$fields <- annotation_restore(v, part, restart$copy)
      restart$bounds <- part$bounds
    }
    v$restart <- restart
    v$editing <- TRUE
    v$navigation <- new_stable_id("date")
    visit(v)
    if (!identical(input$main_nav, "visualize"))
      nav_select("main_nav", selected = "visualize", session = session)
    force(focus)
    reveal <- is.null(position) || !is.null(part)
    coverage_focus(session, focus, reveal)
  }
  resume <- function(b = book(), i = 1L, action = "show") {
    req(b)
    if (!length(b$parts)) {
      move(b$source, as.character(b$source$coverage$Id[1]), NULL, b$step)
    } else {
      p <- b$parts[[i]]
      date <- coverage_clock(p$bounds[1], p$zone, "%Y-%m-%d")
      if (!date %in% as.character(b$source$coverage$Date[b$source$coverage$Id == p$files$Id[1]]))
        date <- coverage_clock(p$bounds[2], p$zone, "%Y-%m-%d")
      if (action == "show") {
        move(b$source, p$files$Id[1], date, b$step)
      } else {
        position <- windows[[b$binding$dataset_id]][[window_key(b, p)]]
        position$bounds <- p$bounds
        move(b$source, p$files$Id[1], date, b$step, "ann_start",
          position = position, restart = list(index = i, copy = action == "copy"), part = p)
      }
    }
  }
  safe_resume <- function() tryCatch(resume(i = length(book()$parts)), llw_error = function(e)
    showNotification(llw_public_message(e), type = "error"))
  # The workspace can temporarily replace a detail view. Only restore its
  # fields for the very same dataset revision and collection.
  pause <- function() {
    v <- visit()
    if (is.null(v) || !compatible(v, book())) return()
    v$editing <- isTRUE(allowed())
    v$restart <- NULL
    if (v$editing) {
      state <- editor()
      state$fields <- tryCatch(form(), shiny.silent.error = function(e) NULL)
      state$bounds <- picked()
      v$restart <- state
    }
    paused(list(v = v, token = book()$token))
  }
  saved_view <- reactive({
    x <- paused()
    if (!is.null(x) && identical(x$v$key, coverage_record_key(req(dataset()))) &&
        identical(x$token, book()$token)) x$v
  })
  output$ann_workspace <- renderUI({
    if (is.null(dataset())) return(NULL)
    text <- if (!is.null(saved_view())) "Return to review" else if (!is.null(book()))
      "Resume annotations" else "Review & annotate"
    tagList(actionButton("ann_workspace_return", tagList(visualization_icon("tags"), text), class = "btn-outline-primary"),
      actionButton("ann_coverage", tagList(visualization_icon("calendar3"), "Dashboard coverage"), class = "btn-outline-secondary"))
  })
  shiny::outputOptions(output, "ann_workspace", suspendWhenHidden = FALSE)
  observeEvent(input$ann_workspace_return, {
    req(identical(input$main_nav, "visualize"), is.null(visit()))
    v <- saved_view()
    if (!is.null(v)) {
      v$navigation <- new_stable_id("return")
      visit(v)
      coverage_focus(session, if (v$editing) "ann_start" else "coverage_back", TRUE)
    } else if (!is.null(book())) safe_resume() else if (!is.null(open_day)) {
      tryCatch(open_day(), llw_error = function(e) showNotification(llw_public_message(e), type = "warning"),
        shiny.silent.error = function(e) showNotification("Open Dashboard coverage to choose a recording.", type = "message"))
    }
  }, ignoreInit = TRUE)
  observeEvent(input$ann_dashboard_return, safe_resume(), ignoreInit = TRUE)
  observeEvent(input$ann_prepare_return, safe_resume(), ignoreInit = TRUE)
  observeEvent(input$ann_return, safe_resume(), ignoreInit = TRUE)
  reopen <- function(value) {
    if (!is.null(book())) {
      showNotification("Resume or discard your current section list first.", type = "warning")
      return()
    }
    b <- annotation_book(value$source, value$binding, value$parts, value$rows, value$step)
    last_track <<- NULL
    resume(b)
    store(b, FALSE)
  }

  review <- function(unkept = NULL) {
    problem(NULL)
    reviewed(req(book())$token)
    if (is.null(unkept)) unkept <- any(nzchar(c(form()$start, form()$end))) || form()$operator != "all"
    showModal(annotation_list_dialog(unkept, !is.null(book()$step)))
  }
  # Clear the browser's last review when this dataset or list changes.
  # Build the long list only when requested, not on every Keep.
  current_review <- reactive({
    b <- book()
    if (!is.null(b) && identical(reviewed(), b$token)) b
  })
  output$ann_problem <- renderUI({
    if (!is.null(problem())) tags$p(role = "alert", class = "ann-hint", problem())
  })
  output$ann_items <- renderUI({
    b <- current_review()
    if (is.null(b)) return(NULL)
    annotation_list_ui(b, !is.null(previous[[b$binding$dataset_id]]))
  })
  output$ann_finish <- renderUI({
    b <- current_review()
    if (is.null(b)) return(NULL)
    count <- length(b$parts)
    action <- if (is.null(b$step)) "Send" else "Update"
    text <- if (count > 1L) paste(action, "all", count, "sections") else
      if (is.null(b$step)) "Send to Prepare" else "Update in Prepare"
    annotation_action("send", text,
      class = "btn-primary", icon_name = "list-check", id = "ann_send",
      disabled = !length(b$parts) || (!is.null(b$step) && !b$column %in% names(b$effects)))
  })
  for (id in c("ann_items", "ann_finish", "ann_problem"))
    outputOptions(output, id, suspendWhenHidden = FALSE)
  observeEvent(input$ann_action, {
    x <- input$ann_action
    v <- req(visit())
    req(allowed(), identical(input$main_nav, "visualize"),
      identical(v$key, coverage_record_key(req(dataset()))))
    key <- x$action
    b <- book()
    navigation <- key %in% c("person", "date", "earlier", "later", "span", "review")
    req(identical(x$token, if (navigation) editor()$token else b$token))
    problem(NULL)
    tryCatch({
      if (modifying() && key != "span") return()
      if (key == "review") return(review())
      if (navigation) {
        id <- if (key == "person") x$value else v$id
        table <- v$source$coverage
        req(id %in% table$Id)
        dates <- table$Date[table$Id == id]
        if (key == "person") {
          move(v$source, id, dates[1], v$step, "ann_person")
          return()
        }
        restart <- NULL
        bounds <- NULL
        if (key == "span") {
          f <- form()
          restart <- editor()
          restart$fields <- f
          restart$bounds <- picked()
          if (nzchar(f$start) || nzchar(f$end)) {
            p <- preview()
            if (!is.list(p)) annotation_abort("Complete or clear the current times before zooming.")
            bounds <- p$args$bounds
          }
        }
        pos <- annotation_position(v, dates, key, x$value, bounds)
        focus <- paste0("ann_", key)
        move(v$source, id, pos$date, v$step, focus, pos, restart)
        return()
      }
      req(b, !blocked())
      if (key == "continue") {
        removeModal()
        coverage_focus(session, "ann_manage")
        return()
      }
      if (key == "send") {
        req(length(b$parts), !is.null(current_review()))
        return(send(b))
      }
      if (key == "confirm_discard") {
        req(current_review())
        removeModal()
        store(NULL, FALSE)
        editor(NULL)
        if (!is.null(b$step)) {
          prepare$annotation_discarded(b$binding)
          nav_select("main_nav", selected = "prepare", session = session)
        } else coverage_focus(session, "ann_open")
        return()
      }
      if (key == "undo") {
        old <- req(previous[[b$binding$dataset_id]])
        old$token <- new_stable_id("sections")
        store(old, FALSE, in_review = TRUE)
        begin()
        return()
      }
      i <- suppressWarnings(as.integer(x$index))
      req(length(i) == 1L, i %in% seq_along(b$parts))
      if (key %in% c("show", "edit", "copy")) {
        resume(b, i, key)
        removeModal()
      } else if (key == "remove") {
        store(annotation_change(b, i), in_review = TRUE)
        begin()
      } else if (key == "change") {
        p <- b$parts[[i]]
        p$label <- trimws(x$fields$label %||% "")
        if (!nzchar(p$label)) annotation_abort("Enter a label.")
        if (p$operator != "all") p$threshold <- suppressWarnings(as.numeric(x$fields$threshold))
        if (!p$create) p$policy <- x$fields$policy
        p <- annotation_section(p)
        rows <- annotation_matches(b$source$data, p)$rows
        store(annotation_change(b, i, p, rows), in_review = TRUE)
        begin()
      }
    }, llw_error = function(e) {
      if (navigation) {
        refresh_nav(refresh_nav() + 1L)
        showNotification(llw_public_message(e), type = "warning")
      } else
        problem(llw_public_message(e))
    })
  })
  list(reopen = reopen, pause = pause, selection = reactive({
    if (!allowed()) return(integer())
    result <- preview()
    if (is.list(result)) result$hit$rows else integer()
  }), tracks = reactive({
    v <- req(visit())
    b <- book()
    id <- req(dataset())$id
    if (compatible(v, b)) {
      parts <- c(v$annotation$applied, b$parts)
      colours[[id]] <<- annotation_colours(parts, colours[[id]] %||% integer())
      annotation_tracks(v, b, colours[[id]])
    } else annotation_tracks(v)
  }))
}
