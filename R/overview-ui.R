overview_panel <- function(ns) {
  turn <- function(key, name, arrow) {
    shiny::actionButton(
      ns(key),
      NULL,
      icon = visualization_icon(arrow),
      title = name,
      `aria-label` = name,
      class = "vis-nav-arrow"
    )
  }
  shiny::div(
    class = "vis-grid ov-grid",
    shiny::tags$section(
      class = "vis-surface",
      shiny::div(
        class = "ov-head",
        shiny::tags$h2("Recording spans"),
        shiny::div(
          class = "ov-paging",
          shiny::conditionalPanel(
            "output.overview_pages === 'yes'",
            ns = ns,
            turn(
              "overview_previous",
              "Previous page of recordings",
              "chevron-left"
            )
          ),
          shiny::textOutput(ns("overview_count"), inline = TRUE),
          shiny::conditionalPanel(
            "output.overview_pages === 'yes'",
            ns = ns,
            turn("overview_next", "Next page of recordings", "chevron-right")
          )
        )
      ),
      shiny::uiOutput(ns("overview_key")),
      shiny::plotOutput(
        ns("overview"),
        click = ns("overview_click"),
        height = "auto"
      ),
      shiny::uiOutput(ns("overview_hint"))
    ),
    shiny::tags$aside(
      class = "vis-surface vis-guide",
      shiny::uiOutput(ns("overview_readout")),
      shiny::conditionalPanel(
        "output.overview_gap_count > 0",
        ns = ns,
        shiny::div(
          class = "ov-gap",
          shiny::uiOutput(ns("overview_bounds")),
          shiny::div(
            class = "ov-links",
            shiny::actionLink(ns("overview_gap"), "Select gap start"),
            shiny::conditionalPanel(
              "output.overview_gap_count > 1",
              ns = ns,
              shiny::actionLink(
                ns("overview_next_gap"),
                "Next gap",
                icon = visualization_icon("arrow-right")
              )
            )
          )
        )
      ),
      shiny::p(
        class = "ov-date",
        shiny::textOutput(ns("overview_date"), inline = TRUE)
      ),
      shiny::div(
        class = "ov-links",
        shiny::actionButton(
          ns("overview_day"),
          "Open day profile",
          class = "btn-primary vis-next",
          icon = visualization_icon("activity")
        ),
        shiny::actionLink(
          ns("overview_coverage"),
          "Check coverage",
          icon = visualization_icon("calendar3")
        )
      )
    )
  )
}

overview_details <- function(x, focus, zone, measure) {
  file <- focus$file
  z <- x$rows[x$rows$file == file, ]
  stamp <- function(t) format(t, "%d %b %Y \u00b7 %H:%M:%S", tz = zone)
  row <- function(name, value) {
    shiny::tags$tr(shiny::tags$th(scope = "row", name), shiny::tags$td(value))
  }
  count <- function(name, n) row(name, session_number(n))
  shiny::tagList(
    shiny::tags$h2(z$label),
    shiny::tags$dl(
      class = "ov-limits",
      shiny::tags$dt("Start"),
      shiny::tags$dd(stamp(z$start)),
      shiny::tags$dt("End"),
      shiny::tags$dd(stamp(z$end))
    ),
    shiny::tags$table(
      class = "vis-stat-table",
      shiny::tags$caption(paste(
        measure$label,
        "\u00b7",
        if (z$regular) "Full span" else "Known rows"
      )),
      shiny::tags$tbody(
        count("With a value", z$filled),
        count("Missing value", z$missing),
        count("Explicit gap rows", z$explicit),
        if (z$regular) count("Absent timestamps", z$absent)
      ),
      shiny::tags$tfoot(count(
        if (z$regular) "Recording slots" else "Rows",
        z$slots
      ))
    ),
    if (!z$regular)
      shiny::p(
        class = "vis-intro",
        "Timing is irregular. Only explicit gap rows are marked."
      ),
    if (!z$gaps && z$regular)
      shiny::p(class = "vis-intro", "No recording gaps.")
  )
}

overview_bounds <- function(gaps, i, zone) {
  g <- gaps[i, ]
  start <- format(g$start, "%d %b %Y %H:%M:%S", tz = zone)
  offsets <- format(c(g$start, g$end), "%z", tz = zone)
  same <- length(unique(format(c(g$start, g$end), "%Y-%m-%d", tz = zone))) == 1L
  end <- format(g$end, if (same) "%H:%M:%S" else "%d %b %Y %H:%M:%S", tz = zone)
  if (offsets[1] != offsets[2]) {
    start <- paste(start, offsets[1])
    end <- paste(end, offsets[2])
  }
  shiny::tagList(
    shiny::tags$strong(
      if (nrow(gaps) == 1) "Gap" else
        paste("Gap", session_number(i), "of", session_number(nrow(gaps)))
    ),
    paste(
      "\u00b7",
      session_number(g$slots),
      if (g$slots == 1) "slot" else "slots"
    ),
    shiny::p(start, if (g$end > g$start) paste("to", end))
  )
}

overview_target <- function(rows, x, y, axis, zone) {
  if (length(x) != 1L || length(y) != 1L || !is.finite(x) || !is.finite(y))
    return(NULL)
  i <- nrow(rows) + 1L - floor(y + .5)
  if (i < 1L || i > nrow(rows)) return(NULL)
  from <- as.numeric(rows$start[i])
  to <- as.numeric(rows$end[i])
  instant <- if (axis == "elapsed") x + from else x
  clock <- visualization_local_clock(
    .POSIXct(min(to, max(from, instant)), tz = zone),
    zone
  )
  list(
    key = visualization_day_key(rows$file[i], clock$date),
    second = clock$second
  )
}

overview_server <- function(
  input,
  output,
  session,
  mode,
  basis,
  obs,
  groups,
  focus,
  days,
  set_day,
  set_clock,
  go,
  axis,
  dark,
  plot_width,
  measure
) {
  files <- shiny::reactive(sort(unique(days()$file)))
  data <- shiny::reactive({
    overview_data(obs(), basis(), groups(), focus()$file)
  })
  key <- shiny::reactive(substr(
    grouping_hash(list(
      basis()$id,
      basis()$revision,
      basis()$display_reference,
      groups(),
      data()$page,
      axis(),
      basis()$zone
    )),
    1,
    16
  ))
  output$overview_pages <- shiny::renderText(
    if (length(files()) > 15L) "yes" else "no"
  )
  shiny::outputOptions(output, "overview_pages", suspendWhenHidden = FALSE)
  output$overview_count <- shiny::renderText(overview_page_label(data()))
  shiny::observe({
    shiny::req(mode() == "overview", length(files()))
    x <- data()
    shiny::updateActionButton(
      session,
      "overview_previous",
      disabled = min(x$page) == 1L
    )
    shiny::updateActionButton(
      session,
      "overview_next",
      disabled = max(x$page) == x$total
    )
  })
  turn <- function(forward) {
    shiny::req(mode() == "overview")
    page <- data()$page
    i <- if (forward) max(page) + 1L else min(page) - 15L
    shiny::req(i >= 1L, i <= length(files()))
    set_day(visualization_record_date(days(), files()[i], focus()$date))
  }
  shiny::observeEvent(input$overview_previous, turn(FALSE))
  shiny::observeEvent(input$overview_next, turn(TRUE))
  output$overview_key <- shiny::renderUI({
    inks <- overview_inks(dark())
    mark <- function(kind, text)
      shiny::span(
        shiny::span(
          class = paste("ov-symbol", kind),
          style = paste0("background:", inks[[kind]])
        ),
        text
      )
    shiny::div(
      class = "ov-key",
      mark("start", "Start"),
      mark("end", "End"),
      mark("gap", "Recording gap"),
      mark("selected", "Selected date")
    )
  })
  output$overview <- shiny::renderPlot(
    {
      overview_plot(
        data(),
        focus()$file,
        focus()$date,
        axis(),
        basis()$zone,
        key(),
        dark(),
        plot_width("overview")
      )
    },
    height = function() {
      tall <- identical(input$size, "tall")
      max(if (tall) 240 else 156, 80 + nrow(data()$rows) * if (tall) 38 else 26)
    },
    res = 96,
    execOnResize = TRUE,
    alt = "Prepared recording spans by participant. Choose a participant for exact start, end and gap counts."
  )
  output$overview_hint <- shiny::renderUI({
    rows <- data()$rows
    span <- as.numeric(max(rows$end)) - as.numeric(min(rows$start))
    widths <- as.numeric(rows$end) - as.numeric(rows$start)
    shiny::p(
      class = "vis-intro ov-hint",
      "Select a time on a line or use the participant and date controls.",
      if (axis() == "calendar" && any(widths > 0 & widths < span / 30))
        shiny::actionLink(
          session$ns("overview_align"),
          "Align starts to compare short recordings."
        )
    )
  })
  shiny::observeEvent(input$overview_align, {
    shiny::updateSelectInput(session, "overview_axis", selected = "elapsed")
  })
  output$overview_readout <- shiny::renderUI(
    overview_details(data(), focus(), basis()$zone, measure())
  )
  output$overview_date <- shiny::renderText(format(
    focus()$date,
    "%A, %d %B %Y"
  ))
  gaps <- shiny::reactive({
    g <- data()$gaps
    g[g$file == focus()$file, , drop = FALSE]
  })
  output$overview_gap_count <- shiny::renderText({
    if (mode() == "overview" && length(files())) nrow(gaps()) else 0L
  })
  shiny::outputOptions(output, "overview_gap_count", suspendWhenHidden = FALSE)
  chosen <- shiny::reactiveVal(NULL)
  gap_index <- shiny::reactive({
    g <- gaps()
    shiny::req(nrow(g) > 0L)
    remembered <- chosen()
    if (
      identical(remembered$key, key()) && identical(focus()$key, remembered$day)
    )
      return(remembered$index)
    date <- as.Date(g$start, tz = basis()$zone)
    which.min(abs(as.numeric(date - focus()$date)))
  })
  output$overview_bounds <- shiny::renderUI(
    overview_bounds(gaps(), gap_index(), basis()$zone)
  )
  shiny::observeEvent(input$overview_click, {
    hit <- input$overview_click
    shiny::req(mode() == "overview", identical(hit$panelvar1, key()))
    target <- shiny::req(overview_target(
      data()$rows,
      hit$x,
      hit$y,
      axis(),
      basis()$zone
    ))
    if (set_day(target$key)) set_clock(target$second)
  })
  select_gap <- function(advance) {
    shiny::req(mode() == "overview")
    i <- gap_index()
    if (advance) i <- i %% nrow(gaps()) + 1L
    clock <- visualization_local_clock(gaps()$start[i], basis()$zone)
    day <- visualization_day_key(focus()$file, clock$date)
    if (set_day(day)) {
      chosen(list(key = key(), day = day, index = i))
      set_clock(clock$second)
    }
  }
  shiny::observeEvent(input$overview_gap, select_gap(FALSE))
  shiny::observeEvent(input$overview_next_gap, select_gap(TRUE))
  shiny::observeEvent(input$overview_day, go("day"))
  shiny::observeEvent(input$overview_coverage, go("coverage"))
  data
}
