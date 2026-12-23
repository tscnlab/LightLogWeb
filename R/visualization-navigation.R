# Keep the clock fixed when moving through a physical recording. Across files,
# prefer the same calendar date, then the closest available local date.
visualization_record_date <- function(days, file, date) {
  candidates <- days[days$file == file, , drop = FALSE]
  if (!nrow(candidates)) return(NULL)
  candidates$key[which.min(abs(as.numeric(candidates$date - date)))]
}

visualization_navigation_ui <- function(ns) {
  arrow <- function(id, label, icon) {
    shiny::actionButton(ns(id), NULL, icon = visualization_icon(icon), disabled = TRUE,
      class = "vis-nav-arrow", title = label, `aria-label` = label)
  }
  axis <- function(id, label, before, after) {
    shiny::div(class = "vis-nav-axis", shiny::tags$label(`for` = ns(id), label),
      shiny::div(class = "vis-nav-axis-line",
        arrow(before, paste("Previous", tolower(label)), "chevron-left"),
        shiny::selectInput(ns(id), NULL, character(), selectize = FALSE, width = "100%"),
        arrow(after, paste("Next", tolower(label)), "chevron-right")))
  }
  shiny::tags$nav(class = "vis-navigator", `aria-label` = "Participant and date navigation",
    axis("recording", "Participant", "previous_record", "next_record"),
    axis("day", "Local date", "previous_date", "next_date"))
}

visualization_navigation_server <- function(input, session, days, focus, file_names, set_day, visit = shiny::reactive(NULL)) {
  records <- shiny::reactive(sort(unique(days()$file)))
  # A browser can acknowledge a previous set of options after a new Summary
  # route has arrived. Only accept selections issued for this visit.
  choices_for <- function(values, scope) {
    if (is.null(scope)) values else paste0(scope, "/", values, recycle0 = TRUE)
  }
  selected <- function(value) {
    scope <- visit()
    if (length(value) != 1L) return(NULL)
    if (is.null(scope)) return(value)
    prefix <- paste0(scope, "/")
    if (startsWith(value, prefix)) substring(value, nchar(prefix) + 1L)
  }
  # Update the options only when the set of available dates or recordings changes.
  file_page <- shiny::reactiveVal(NULL)
  shiny::observe({
    current <- focus()
    all <- days()
    file_dates <- all[all$file == current$file, c("date", "key"), drop = FALSE]
    ids <- records()
    file_page(list(names = file_names()[ids], current = file_names()[current$file], dates = file_dates, visit = visit()))
    index <- match(current$key, file_dates$key)
    position <- match(current$file, ids)
    disabled <- c(previous_record = position == 1L, next_record = position == length(ids),
      previous_date = index == 1L, next_date = index == nrow(file_dates))
    for (id in names(disabled)) shiny::updateActionButton(session, id, disabled = disabled[[id]])
  })
  shiny::observeEvent(file_page(), {
    page <- file_page()
    shiny::updateSelectInput(session, "recording", choices = stats::setNames(choices_for(page$names, page$visit), page$names),
      selected = choices_for(page$current, page$visit))
    shiny::updateSelectInput(session, "day", choices = stats::setNames(choices_for(page$dates$key, page$visit),
      format(page$dates$date, "%a %d %b %Y")), selected = choices_for(focus()$key, page$visit))
  })
  shiny::observeEvent(focus()$key, {
    shiny::updateSelectInput(session, "day", selected = choices_for(focus()$key, visit()))
  }, priority = -1)
  select_file <- function(file) {
    if (length(file) == 1L && file %in% records())
      set_day(visualization_record_date(days(), file, focus()$date))
  }
  # updateSelectInput also sends the displayed selection back to Shiny.
  # Those acknowledgements can arrive several clicks late. Only native menu
  # choices (including keyboard changes) should act as navigation requests.
  shiny::observeEvent(input$recording_pick, select_file(match(selected(input$recording_pick), file_names())))
  shiny::observeEvent(input$day_pick, set_day(selected(input$day_pick)))
  move_record <- function(step) {
    ids <- records()
    index <- match(focus()$file, ids) + step
    if (index >= 1L && index <= length(ids)) select_file(ids[index])
  }
  move_date <- function(step) {
    keys <- days()$key[days()$file == focus()$file]
    index <- match(focus()$key, keys) + step
    if (index >= 1L && index <= length(keys)) set_day(keys[index])
  }
  shiny::observeEvent(input$previous_record, move_record(-1L))
  shiny::observeEvent(input$next_record, move_record(1L))
  shiny::observeEvent(input$previous_date, move_date(-1L))
  shiny::observeEvent(input$next_date, move_date(1L))
}
