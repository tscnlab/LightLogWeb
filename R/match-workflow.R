# Summarise the current form without executing a join or replacing inputs.
# The editor owns the controls; only this readout changes while typing.
match_plan_ui <- function(a) {
  t <- shiny::tags
  p <- a$point
  w <- a$state
  lev <- match_levels(a$spec)
  mapped <- which(nzchar(a$mapping))
  item <- function(label, ...) t$div(t$dt(label), t$dd(...))
  field <- function(x) if (length(x) && nzchar(trimws(x))) x else "\u2026"
  pair <- function(left, right)
    t$span(
      class = "llw-map-pair",
      field(left),
      t$span(class = "llw-map-arrow", " \u2192 "),
      field(right)
    )
  time_rule <- if (!is.null(p)) {
    direction <- switch(
      p$direction,
      exact = "Exact time",
      nearest = "Nearest",
      previous = "Previous or exact",
      "next" = "Next or exact"
    )
    limit <- if (p$direction != "exact") {
      if (is.finite(p$seconds) && p$seconds >= 0)
        paste0(" \u00b7 up to ", p$seconds, " s") else " \u00b7 choose a limit"
    }
    t$div(
      pair("Datetime", p$time),
      t$span(paste0(direction, limit)),
      t$small(paste(
        c(
          if (p$direction == "nearest")
            switch(
              p$ties,
              block = "Stop at ties",
              earlier = "Earlier on ties",
              later = "Later on ties"
            ),
          if (isTRUE(p$reuse)) "Reuse allowed" else "No reuse"
        ),
        collapse = " \u00b7 "
      ))
    )
  } else if (!is.null(w)) {
    if (w$kind == "changes")
      paste("From", field(w$start), "to the next change") else
      paste("From", field(w$start), "up to but excluding", field(w$end))
  }
  added <- if (!is.null(w)) {
    pair(if (length(a$fields)) a$fields else w$fixed, a$targets)
  } else if (length(a$fields)) {
    lapply(seq_along(a$fields), function(j) {
      type <- if (a$types[j] == "number") "number" else "text"
      unit <- if (!is.null(p)) p$units[j]
      t$div(
        if (identical(a$fields[[j]], a$targets[[j]])) a$fields[[j]] else
          pair(a$fields[j], a$targets[j]),
        t$span(
          class = "llw-map-type",
          paste(c(type, unit[nzchar(unit)]), collapse = " \u00b7 ")
        )
      )
    })
  } else "Choose at least one column"
  t$section(
    class = "llw-match-plan",
    t$h4("Match plan"),
    t$dl(
      item(
        "Match on",
        if (!length(mapped)) "Choose at least one key" else
          lapply(mapped, function(i) pair(lev$label[i], a$mapping[i]))
      ),
      if (!is.null(time_rule)) item("Time", time_rule),
      item("Add", added)
    )
  )
}

# These are teaching examples from the bundled S011 and synthetic fixtures.
# They are independent of any uploaded file and never stand in for a preview.
# Only the action text changes with the current nearest-time settings.
match_clock_guide <- function(p) {
  if (is.null(p) || p$direction != "nearest") return(NULL)
  t <- shiny::tags
  valid <- is.finite(p$seconds) && p$seconds >= 0
  tie <- if (!valid) "Set the maximum difference to try the example." else if (
    p$seconds < 1
  )
    "Both readings are outside this limit." else
    switch(
      p$ties,
      earlier = "Earlier selects 10:00:05.",
      later = "Later selects 10:00:07.",
      "The preview stops for you to choose a reading."
    )
  reuse <- if (!valid) "Set a limit to compare the two rows." else if (
    p$seconds < 4
  )
    "Neither recording row is close enough." else if (p$seconds < 6)
    "Only the row 4 s before qualifies." else if (isTRUE(p$reuse))
    "Both rows can use the same reading." else
    "Both rows qualify. Reuse is off, so the preview stops."
  timeline <- function(title, clocks, recording, note) {
    t$div(
      class = "llw-clock-case",
      t$strong(title),
      t$div(
        class = "llw-clock-axis",
        lapply(
          seq_along(clocks),
          function(i)
            t$span(
              class = if (recording[i]) "llw-clock-record" else
                "llw-clock-source",
              if (recording[i]) "Recording" else "Source",
              t$b(clocks[i])
            )
        )
      ),
      t$p(note)
    )
  }
  shiny::tagList(
    timeline(
      "Tie \u00b7 two source readings, each 1 s away",
      c("10:00:05", "10:00:06", "10:00:07"),
      c(FALSE, TRUE, FALSE),
      tie
    ),
    timeline(
      "Reuse \u00b7 two recording rows, 4 s before and 6 s after",
      c("23:59:56", "00:00:00", "00:00:06"),
      c(TRUE, FALSE, TRUE),
      reuse
    ),
    t$small(
      "Examples only \u00b7 synthetic tie and S011 glasses at midnight, 14\u201315 April in Europe/Istanbul. Times shown in order, not to scale."
    )
  )
}

match_source_heading <- function(source) {
  count <- nrow(source$data)
  paste(
    "Source preview \u00b7",
    session_number(count),
    ngettext(count, "row", "rows")
  )
}

match_source_note <- function(source, first = TRUE) {
  package <- !is.null(source$glc)
  shiny::tagList(
    shiny::tags$small(paste(
      if (first) "First rows \u00b7",
      if (package) "Selected data SHA-256" else "SHA-256",
      substr(source$sha, 1, 12)
    )),
    shiny::tags$small(
      if (package)
        "Text keys match exactly. Project files retain the selected fields." else
        "Text keys match exactly. Project files keep every column in the parsed sheet."
    )
  )
}
