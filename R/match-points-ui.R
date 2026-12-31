point_examples <- function() {
  c(
    "Glasses \u00b7 glasses.csv" = "glasses.csv",
    "Two clocks \u00b7 streams.xlsx" = "streams.xlsx",
    "Test \u00b7 equidistant points" = "test-tie.csv",
    "Test \u00b7 duplicate times" = "test-duplicate.csv"
  )
}

point_example <- function(a, recording_zone) {
  chest <- a$source$sheet == "Chest"
  test <- startsWith(a$source$name, "test-")
  a$fields <- if (test) "test_value" else if (chest) "chest_copy" else
    "glasses_lx"
  a$targets <- a$fields
  a$types <- "number"
  a$point <- list(
    time = "at",
    zone = "Europe/Istanbul",
    record_zone = recording_zone,
    direction = if (chest) "exact" else "nearest",
    seconds = if (chest) 0 else if (test) 1 else 4,
    ties = "block",
    reuse = TRUE,
    device = if (test) "Synthetic test" else if (chest)
      "Chest \u00b7 IZTECH_S011" else "Glasses \u00b7 IZTECH_S011_h",
    units = if (test) "" else "lx"
  )
  a
}

point_controls <- function(a, id, ns, recording_zone) {
  t <- shiny::tags
  p <- a$point
  g <- a$source$glc
  fields <- names(a$source$data)
  allowed <- if (is.null(g)) fields else g$fields[g$types == "datetime"]
  choices <- stats::setNames(as.character(match(allowed, fields)), allowed)
  select <- function(name, label, options, value) {
    shiny::selectInput(
      ns(id(name)),
      label,
      options,
      selected = value,
      width = "100%",
      selectize = FALSE
    )
  }
  shiny::conditionalPanel(
    paste0("input.", id("method"), " === 'points'"),
    ns = ns,
    t$h4(shiny::icon("clock"), "Which reading should match?"),
    t$small(paste("Recording \u00b7 Datetime in", recording_zone)),
    t$div(
      class = "llw-clock-fields",
      select(
        "point_time",
        "Source timestamp",
        c("Choose a column" = "0", choices),
        as.character(match(p$time %||% "", fields, nomatch = 0L))
      ),
      if (is.null(g))
        select(
          "point_zone",
          "Source time zone",
          c(
            "Choose a time zone" = "",
            unique(c("UTC", recording_zone, sort(preparation_timezones())))
          ),
          p$zone %||% ""
        ) else t$small(paste("Source time \u00b7", g$zone, "(from package)")),
      select(
        "point_direction",
        "Match by time",
        c(
          "Exact time" = "exact",
          "Nearest" = "nearest",
          "Previous or exact" = "previous",
          "Next or exact" = "next"
        ),
        p$direction %||% "exact"
      ),
      shiny::conditionalPanel(
        paste0("input.", id("point_direction"), " !== 'exact'"),
        ns = ns,
        shiny::numericInput(
          ns(id("point_seconds")),
          "Maximum difference (seconds)",
          if (is.null(p) || p$direction == "exact") NA_real_ else p$seconds,
          min = 0,
          step = "any",
          width = "100%"
        ),
        t$small("Includes the limit.")
      )
    ),
    shiny::conditionalPanel(
      paste0("input.", id("point_direction"), " === 'nearest'"),
      ns = ns,
      select(
        "point_ties",
        "Tie between equally close source readings",
        c(
          "Stop and review" = "block",
          "Earlier reading" = "earlier",
          "Later reading" = "later"
        ),
        p$ties %||% "block"
      ),
      t$small("One recording row can use only one source reading.")
    ),
    shiny::checkboxInput(
      ns(id("point_reuse")),
      "Allow reusing a source reading",
      value = p$reuse %||% FALSE,
      width = "100%"
    ),
    t$small("Reuse lets one source reading fill several recording rows."),
    shiny::uiOutput(ns("join_time_issue")),
    shiny::conditionalPanel(
      paste0("input.", id("point_direction"), " === 'nearest'"),
      ns = ns,
      t$details(
        class = "llw-clock-guide",
        t$summary("Timing examples with these settings"),
        shiny::uiOutput(ns("join_clock_guide"))
      )
    ),
    t$details(
      t$summary(
        if (is.null(g)) "Source device and time format" else
          "Device and sampling"
      ),
      if (is.null(g))
        shiny::textInput(
          ns(id("point_device")),
          "Device or source (optional)",
          p$device %||% "",
          width = "100%"
        ) else
        t$p(
          if (nzchar(point_device(g))) point_device(g) else
            "Device unspecified in package."
        ),
      t$p(
        "Use YYYY-MM-DD HH:MM:SS. Seconds are optional. Supply UTC for a repeated local time. Excel times need whole seconds and a date. Use text for midnight-only columns."
      ),
      t$p(
        "Matching keeps the current sampling. Use Aggregate as a separate earlier step to compare at coarser clock intervals."
      )
    )
  )
}

point_unit_ui <- function(a, i, j, id, ns) {
  g <- a$source$glc
  field <- names(a$source$data)[i]
  hint <- if (!is.null(g)) {
    value <- g$units[match(field, g$fields)]
    if (is.na(value) || !nzchar(value)) "Unit unspecified" else
      paste("Package unit \u00b7", value)
  }
  shiny::conditionalPanel(
    paste0(
      "input.",
      id("method"),
      " === 'points' && input.",
      id(paste0("type", i)),
      " === 'number'"
    ),
    ns = ns,
    if (is.null(g))
      shiny::textInput(
        ns(id(paste0("unit", i))),
        "Unit (optional)",
        if (!is.null(a$point) && !is.na(j)) a$point$units[j] else "",
        width = "100%"
      ) else shiny::tags$small(hint)
  )
}

point_draft <- function(a, previous, read, selected, recording_zone) {
  p <- previous$point
  g <- a$source$glc
  column <- read("point_time")
  field <- if (is.null(column)) p$time %||% "" else if (column == "0") "" else
    names(a$source$data)[as.integer(column)]
  direction <- read("point_direction") %||% p$direction %||% "exact"
  units <- if (!is.null(g)) point_units(a) else
    vapply(
      seq_along(selected),
      function(j) {
        if (a$types[j] == "text") return("")
        old <- match(a$fields[j], previous$fields)
        trimws(
          read(paste0("unit", selected[j])) %||%
            (if (!is.null(p) && !is.na(old)) p$units[old] else "")
        )
      },
      ""
    )
  a$point <- list(
    time = field,
    zone = g$zone %||% read("point_zone") %||% p$zone %||% "",
    record_zone = p$record_zone %||% recording_zone,
    direction = direction,
    seconds = if (direction == "exact") 0 else
      as.numeric(
        read("point_seconds") %||%
          (if (!is.null(p) && p$direction != "exact") p$seconds else NA_real_)
      ),
    ties = if (direction == "nearest")
      read("point_ties") %||% p$ties %||% "block" else "block",
    reuse = read("point_reuse") %||% p$reuse %||% FALSE,
    device = if (!is.null(g)) point_device(g) else
      trimws(read("point_device") %||% p$device %||% ""),
    units = units
  )
  a
}

point_guidance <- function(a) {
  t <- shiny::tags
  p <- a$point
  shiny::tagList(
    if (p$direction == "exact") t$p("Only identical instants can match.") else
      t$p(switch(
        p$direction,
        previous = "Look back from each recording timestamp, including the same instant.",
        "next" = "Look forward from each recording timestamp, including the same instant.",
        nearest = "Search both sides of each recording timestamp."
      )),
    if (!any(match_levels(a$spec)$key == "participant" & nzchar(a$mapping)))
      t$p(
        class = "llw-join-caution",
        "Participant ID is ignored. Anyone sharing the mapped key can match the same source readings."
      ),
    if (any(match_levels(a$spec)$key == "local_date" & nzchar(a$mapping)))
      t$p(
        "With Local date mapped, the date must also match, even around midnight."
      ),
    t$small(
      "No resampling or interpolation. Gaps and missing values stay empty."
    )
  )
}

point_impact_ui <- function(note, ns) {
  m <- note$match
  p <- m$rule
  t <- shiny::tags
  n <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  examples <- m$examples
  for (i in seq_along(p$units)) {
    j <- i + 4L
    if (is.numeric(examples[[j]])) examples[[j]] <- signif(examples[[j]], 5)
    if (nzchar(p$units[i]))
      names(examples)[j] <- paste0(names(examples)[j], " (", p$units[i], ")")
  }
  t$section(
    class = "llw-join-review",
    id = ns(paste0("join_step_", note$step)),
    tabindex = "-1",
    t$h4(paste("Step", note$step, "\u00b7", m$source)),
    t$p(class = "llw-join-count", note$text),
    t$p(
      t$strong(switch(
        p$direction,
        exact = "Exact",
        nearest = "Nearest",
        previous = "Previous or exact",
        "next" = "Next or exact"
      )),
      if (p$direction != "exact")
        paste0(" \u00b7 up to ", p$seconds, " s inclusive"),
      paste0(" \u00b7 largest difference ", m$max, " s")
    ),
    t$small(paste(m$spacing, "\u00b7 no resampling")),
    t$small(paste(
      n(m$earlier),
      "earlier \u00b7",
      n(m$exact),
      "exact \u00b7",
      n(m$later),
      "later \u00b7",
      n(m$ties),
      ngettext(m$ties, "tie", "ties"),
      if (m$ties) paste("resolved using the", p$ties, "reading") else ""
    )),
    if (m$reused > 0)
      t$p(
        class = "llw-join-caution",
        paste(
          n(m$reused),
          if (m$reused == 1) "source reading used more than once \u00b7" else
            "source readings used more than once \u00b7",
          n(m$extra),
          ngettext(m$extra, "repeat match.", "repeat matches."),
          "Reusing a value adds no independent measurements."
        )
      ) else t$small("No source readings reused."),
    t$p(paste(
      "Source minus recording in seconds. Both clocks shown in",
      paste0(p$record_zone, "."),
      if (p$zone != p$record_zone)
        paste("Source converted from", paste0(p$zone, "."))
    )),
    t$div(
      class = "llw-point-examples",
      match_table_ui(examples, nrow(examples))
    ),
    t$small(paste(
      c(
        paste("Unmatched \u00b7", n(m$gaps), ngettext(m$gaps, "recording gap", "recording gaps")),
        paste(n(m$too_far), "too far"),
        if (m$no_key) paste(n(m$no_key), "without a matching key"),
        if (m$no_side)
          paste(
            n(m$no_side),
            if (p$direction == "previous") "with no earlier time" else
              "with no later time"
          )
      ),
      collapse = " \u00b7 "
    )),
    t$details(
      t$summary("Rows by participant and source usage"),
      match_table_ui(m$people, nrow(m$people)),
      t$p(paste(
        n(m$used),
        ngettext(m$used, "distinct source row used \u00b7", "distinct source rows used \u00b7"),
        n(m$unused),
        "unused \u00b7",
        n(m$reused),
        "reused \u00b7 0 duplicate times per key."
      )),
      t$p(paste(n(m$blank), ngettext(m$blank, "match has", "matches have"), "a missing source value.")),
      if (nrow(m$remaining))
        t$div(
          t$small(paste("Unused source examples in", p$zone)),
          match_table_ui(m$remaining)
        ),
      t$small(
        "Only displayed examples are rounded. The recipe keeps the original precision."
      ),
      t$small(m$settings)
    )
  )
}
