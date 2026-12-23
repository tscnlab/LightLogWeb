# Keep participant and date with each rank, including tied coverage values.
coverage_rank_panel <- function(ns, model) {
  d <- model$points
  if (!nrow(d))
    return(tags$p(
      class = "cov-rank-empty",
      "Daily coverage has no known percentages for this measurement. Inspect the dates below."
    ))
  count <- function(n) format(n, big.mark = ",", trim = TRUE)
  labels <- c(
    paste0(
      count(sum(d$met == "Meets minimum")),
      " of ",
      count(model$total),
      " ",
      if (model$environment) "recording-days" else "participant-days",
      " met the ",
      model$minimum,
      "% minimum"
    ),
    if (model$unknown) paste(count(model$unknown), "unknown"),
    if (model$absent)
      paste(count(model$absent), "without this channel left out")
  )
  tags$section(
    class = "cov-rank",
    `aria-labelledby` = ns("rank_title"),
    tags$div(
      class = "cov-rank-heading",
      tags$h2(id = ns("rank_title"), "Daily coverage"),
      tags$span(paste(labels, collapse = " \u00b7 "))
    ),
    tags$div(
      class = "cov-rank-header",
      tags$span(
        "Select a dot to inspect that day below. Days run from lowest to highest coverage."
      ),
      tags$div(
        class = "cov-rank-key",
        tags$span(class = "cov-rank-low", "Below minimum"),
        tags$span(class = "cov-rank-met", "Meets minimum")
      )
    ),
    plotOutput(ns("rank_plot"), height = "195px", click = ns(model$click)),
    tags$div(
      class = "cov-rank-nav",
      tags$div(
        class = "cov-rank-arrows",
        actionButton(
          ns("rank_prev"),
          "Previous dot",
          icon = icon("chevron-left"),
          class = "btn-sm btn-outline-primary"
        ),
        actionButton(
          ns("rank_next"),
          "Next dot",
          icon = icon("chevron-right"),
          class = "btn-sm btn-outline-primary"
        )
      ),
      tags$div(role = "status", textOutput(ns("rank_selected"), inline = TRUE)),
      actionLink(ns("rank_day"), "Show day", icon = icon("arrow-down"))
    )
  )
}

coverage_rank_server <- function(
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
) {
  generation <- 0L
  model <- reactive({
    p <- req(policy())
    key <- context()
    req(identical(key$key, p$key))
    v <- view()
    req(identical(coverage_record_key(v$snapshot$record), p$key))
    cv <- v$coverage
    points <- ranked_coverage(cv, p$minimum)
    source <- v$snapshot$record$source_manifest
    absent <- sum(cv$Status %in% channel_absence)
    generation <<- generation + 1L
    list(
      points = points,
      minimum = p$minimum,
      total = nrow(cv) - absent,
      absent = absent,
      unknown = nrow(cv) -
        absent -
        nrow(points),
      scope = key,
      environment = identical(source$source_type, "package_sample") &&
        identical(source$details$object, "sample.data.environment"),
      click = paste0("rank_pick_", generation)
    )
  })
  selected <- reactive({
    d <- model()$points
    state <- current()
    t <- track()
    if (!is.null(t$problem)) return(integer())
    which(d$Id == t$id & d$Date == t$days$Date[state$index])
  })
  output$rank_panel <- renderUI(coverage_rank_panel(session$ns, model()))
  output$rank_plot <- renderPlot(
    {
      m <- model()
      req(nrow(m$points) > 0)
      daily_coverage_plot(
        m$points,
        m$minimum,
        m$environment,
        TRUE,
        selected(),
        identical(session$rootScope()$input$color_mode, "dark")
      )
    },
    bg = "transparent",
    alt = "Daily coverage ordered from lowest to highest. Use Previous dot or Next dot to select a day."
  )
  output$rank_selected <- renderText({
    i <- selected()
    if (!length(i)) return("This date has no known coverage.")
    d <- model()$points
    paste(
      paste0("Dot ", i, " of ", nrow(d)),
      d$Id[i],
      format(d$Date[i], "%d %b %Y"),
      paste0(format(round(d$coverage[i], 2), trim = TRUE), "%"),
      d$met[i],
      sep = " \u00b7 "
    )
  })
  select <- function(i) {
    m <- model()
    req(length(i) == 1, i %in% m$points$day, identical(m$scope, context()))
    day <- m$points[i, , drop = FALSE]
    person(list(scope = m$scope, id = day$Id))
    t <- track()
    j <- match(day$Date, t$days$Date)
    req(identical(as.character(t$id), day$Id), !is.na(j))
    detail(list(scope = m$scope, id = t$id, index = j, event = 0L))
  }
  observeEvent(input[[model()$click]], {
    m <- model()
    hit <- shiny::nearPoints(
      m$points,
      input[[m$click]],
      xvar = "day",
      yvar = "coverage",
      threshold = 14,
      maxpoints = 1
    )
    if (nrow(hit)) select(hit$day)
  })
  step <- function(delta) {
    n <- nrow(model()$points)
    req(n > 0)
    i <- selected()
    if (!length(i)) i <- if (delta > 0L) 0L else n + 1L
    select((i - 1L + delta) %% n + 1L)
  }
  observeEvent(input$rank_prev, step(-1L))
  observeEvent(input$rank_next, step(1L))
  observeEvent(input$rank_day, {
    key <- if (is.null(track()$problem)) paste0("day_", current()$index) else
      "person"
    coverage_focus(session, session$ns(key), reveal = TRUE)
  })
}

daily_coverage_plot <- function(
  d,
  minimum,
  environment = FALSE,
  interactive = FALSE,
  selected = integer(),
  dark = FALSE
) {
  ink <- if (dark) "#ecf6f7" else "#173b45"
  colors <- if (dark)
    c(`Meets minimum` = "#65dbd7", `Below minimum` = "#ffab6d") else
    c(`Meets minimum` = "#07687a", `Below minimum` = "#b04d12")
  g <- ggplot2::ggplot(d, ggplot2::aes(x = day, y = coverage, colour = met)) +
    ggplot2::geom_hline(
      yintercept = minimum,
      linetype = 2,
      colour = if (dark) "#bbd0d5" else "#465e65"
    ) +
    ggplot2::geom_point(size = if (interactive) 2.2 else 2.6, alpha = 0.86) +
    ggplot2::scale_colour_manual(values = colors) +
    ggplot2::scale_y_continuous(
      limits = c(0, NA),
      breaks = seq(0, 100, 20),
      expand = ggplot2::expansion(mult = if (interactive) 0.085 else 0.05)
    ) +
    ggplot2::expand_limits(y = 100) +
    ggplot2::labs(
      x = if (environment) "Recording-days ordered by coverage" else
        "Participant-days ordered by coverage",
      y = "Daily coverage (%)",
      colour = NULL
    ) +
    ggplot2::theme_minimal(base_size = if (interactive) 11 else 14) +
    ggplot2::theme(
      legend.position = if (interactive) "none" else "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(
        fill = if (interactive) "transparent" else "white",
        colour = NA
      )
    )
  if (!interactive) return(g)
  g <- g +
    ggplot2::scale_x_continuous(breaks = function(limits) {
      if (nrow(d) <= 6) return(d$day)
      ix <- pretty(c(1, nrow(d)), n = 5)
      ix[ix >= 1 & ix <= nrow(d)]
    }) +
    ggplot2::labs(y = "Coverage (%)", x = NULL) +
    ggplot2::theme(
      axis.text = ggplot2::element_text(colour = ink, size = 11),
      axis.title = ggplot2::element_text(colour = ink),
      panel.grid.major = ggplot2::element_line(
        colour = if (dark) "#365358" else "#e2eaeb"
      )
    )
  if (length(selected))
    g <- g +
      ggplot2::geom_point(
        data = d[selected, , drop = FALSE],
        shape = 21,
        stroke = 1.6,
        size = 4.8,
        colour = ink,
        fill = if (dark) "#192d30" else "white"
      ) +
      ggplot2::geom_point(data = d[selected, , drop = FALSE], size = 2.2)
  g
}

ranked_coverage <- function(cv, minimum) {
  eligible <- is.finite(cv[["Focus coverage (%)"]]) &
    !cv$Status %in% channel_absence
  d <- data.frame(
    Id = as.character(cv$Id[eligible]),
    Date = cv$Date[eligible],
    coverage = cv[["Focus coverage (%)"]][eligible],
    met = ifelse(
      coverage_day_status(cv[eligible, , drop = FALSE], minimum) == "Meets",
      "Meets minimum",
      "Below minimum"
    )
  )
  d <- d[order(d$coverage, d$Id, d$Date, method = "radix"), , drop = FALSE]
  rownames(d) <- NULL
  d$day <- seq_len(nrow(d))
  d
}
