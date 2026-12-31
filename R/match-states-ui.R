state_examples <- function() {
  c(
    "Wear intervals \u00b7 wear.csv" = "wear.csv",
    "Diary windows \u00b7 diary.xlsx" = "diary.xlsx",
    "Recorded changes \u00b7 changes.csv" = "changes.csv",
    "Check overlap \u00b7 overlap.csv" = "overlap.csv",
    "Check missing end \u00b7 missing-end.csv" = "missing-end.csv"
  )
}

state_example_text <- function(name) {
  switch(
    name,
    "wear.csv" = "The wear log reports sleep and off for IZTECH S011. Attach these labels to chest timestamps. Leave all other times unknown.",
    "diary.xlsx" = "Use sleep preparation and awakening to mark the reported diary window. This does not establish sleep throughout the window or wake outside it.",
    "changes.csv" = "Each start and end comes from the wear log. A blank label closes a state. Compare these changes with wear.csv.",
    "overlap.csv" = "The wear log and diary describe overlapping times. Check why they need separate columns.",
    "missing-end.csv" = "This test copy of the changes omits the last closing marker. Check why a final time is required."
  )
}

state_example <- function(a, recording_zone = a$zone) {
  name <- a$source$name
  changes <- name %in% c("changes.csv", "missing-end.csv")
  diary <- name == "diary.xlsx"
  a$state <- list(
    kind = if (changes) "changes" else "interval",
    start = if (changes) "at" else if (diary) "sleepprep" else "from",
    end = if (changes) "" else if (diary) "wake" else "until",
    zone = "Europe/Istanbul",
    fixed = if (diary) "Diary window" else "",
    bounds = "[)",
    record_zone = recording_zone
  )
  a$fields <- if (diary) character() else "wear"
  a$targets <- if (diary) "diary_window" else "wear_state"
  a$types <- "text"
  a
}

state_controls <- function(a, id, ns, recording_zone) {
  rule <- a$state
  s <- a$source
  columns <- names(s$data)
  t <- shiny::tags
  choices <- stats::setNames(as.character(seq_along(columns)), columns)
  field <- function(key, label, value, fixed = FALSE) {
    selected <- if (fixed && nzchar(rule$fixed %||% "")) "-1" else
      as.character(match(value %||% "", columns, nomatch = 0L))
    shiny::selectInput(
      ns(id(key)),
      label,
      c(
        "Choose a column" = "0",
        if (fixed) c("One label for all intervals" = "-1"),
        choices
      ),
      selected = selected,
      width = "100%",
      selectize = FALSE
    )
  }
  zones <- unique(c("UTC", recording_zone, sort(preparation_timezones())))
  shiny::conditionalPanel(
    paste0("input.", id("method"), " === 'interval' || input.", id("method"), " === 'changes'"),
    ns = ns,
    t$h4(shiny::icon("clock"), "When does the label apply?"),
    t$small(paste("Recording time \u00b7 Datetime in", recording_zone)),
    if (!is.null(s$glc))
      t$small(paste("Source time \u00b7", s$glc$zone, "(from package)")) else
      shiny::selectInput(
        ns(id("state_zone")),
        "Time zone of this table",
        c("Choose a time zone" = "", zones),
        selected = rule$zone %||% "",
        width = "100%",
        selectize = FALSE
      ),
    shiny::conditionalPanel(
      paste0("input.", id("method"), " === 'interval'"),
      ns = ns,
      t$div(
        class = "llw-join-pair",
        field("state_start", "Start \u00b7 included", rule$start),
        field("state_end", "End \u00b7 excluded", rule$end)
      ),
      field(
        "interval_label",
        "State label",
        if (length(a$fields) && !is.null(rule)) a$fields,
        TRUE
      ),
      shiny::conditionalPanel(
        paste0("input.", id("interval_label"), " === '-1'"),
        ns = ns,
        shiny::textInput(
          ns(id("state_fixed")),
          "Label for every window",
          rule$fixed %||% "",
          width = "100%"
        )
      )
    ),
    shiny::conditionalPanel(
      paste0("input.", id("method"), " === 'changes'"),
      ns = ns,
      t$div(
        class = "llw-join-pair",
        field("change_time", "Change time", rule$start),
        field(
          "change_label",
          "New state",
          if (length(a$fields) && !is.null(rule)) a$fields
        )
      ),
      t$p(
        "Each change starts a state until the next timestamp for that key. A blank label ends coverage. Finish each key with a dated blank label."
      )
    ),
    shiny::textInput(
      ns(id("state_target")),
      "New column",
      if (is.null(rule)) "state" else a$targets,
      width = "100%"
    ),
    t$small(
      "Start included, end excluded. Other times stay unknown. A state can label an explicit gap without creating a new observation. Missing light readings stay missing."
    ),
    t$details(
      t$summary("Time format and boundaries"),
      t$p(
        "Use both date and time, for example 2025-04-15 01:59:00. Seconds are optional. For an overnight window, supply the next date."
      ),
      t$p(
        "Use local clock times in the selected zone. Supply UTC times and choose UTC if the clock repeats. Excel date-time cells need whole seconds. Use explicit text for midnight-only columns."
      ),
      t$p(
        "Use one row per window or change. No intervals may overlap within a mapped key. A shared key applies to all recordings with that value."
      )
    )
  )
}

# The key-join controls stay mounted, so switching methods does not reset them.
state_draft <- function(a, method, read, recording_zone) {
  rule <- a$state
  changes <- method == "changes"
  column <- function(id, fallback) {
    n <- read(id)
    if (is.null(n)) return(fallback %||% "")
    if (!n %in% as.character(seq_along(a$source$data))) return("")
    names(a$source$data)[as.integer(n)]
  }
  constant <- !changes &&
    identical(
      read("interval_label") %||%
        (if (nzchar(rule$fixed %||% "")) "-1" else "0"),
      "-1"
    )
  default <- if (!is.null(rule) && length(a$fields)) a$fields else ""
  a$fields <- if (constant) character() else
    column(if (changes) "change_label" else "interval_label", default)
  a$targets <- read("state_target") %||%
    (if (is.null(rule)) "state" else a$targets)
  a$types <- "text"
  a$state <- list(
    kind = method,
    start = column(if (changes) "change_time" else "state_start", rule$start),
    end = if (changes) "" else column("state_end", rule$end),
    zone = a$source$glc$zone %||% read("state_zone") %||% rule$zone %||% "",
    fixed = if (constant) read("state_fixed") %||% rule$fixed %||% "" else "",
    bounds = "[)",
    record_zone = recording_zone
  )
  a
}

state_impact_ui <- function(note, ns) {
  t <- shiny::tags
  m <- note$match
  t$section(
    class = "llw-join-review",
    id = ns(paste0("join_step_", note$step)),
    tabindex = "-1",
    t$h4(paste("Step", note$step, "\u00b7", m$source)),
    t$p(class = "llw-join-count", note$text),
    t$small(paste(
      nrow(m$bounds),
      if (nrow(m$bounds) == 1L) "interval" else "intervals",
      "\u00b7 0 overlaps \u00b7 0 duplicates \u00b7",
      m$unused,
      "unused"
    )),
    if (nrow(m$counts) > 0)
      t$p(
        class = "llw-state-counts",
        paste(
          utils::head(paste(m$counts$Label, session_number(m$counts$Rows)), 4L),
          collapse = " \u00b7 "
        ),
        if (nrow(m$counts) > 4L) " \u2026"
      ),
    t$small(paste("Times in", m$zone, "\u00b7 start included, end excluded.")),
    match_table_ui(m$examples, nrow(m$examples)),
    if (m$unknown)
      t$p(
        "Missing means no label covers this timestamp. Uncovered time stays unknown."
      ),
    if (m$gaps > 0)
      t$p(paste(
        session_number(m$labelled_gaps),
        "of",
        session_number(m$gaps),
        "gap rows have a label. Their light readings stay missing."
      )),
    t$details(
      t$summary("Review intervals and source rows"),
      t$small(
        "Row counts refer to timestamps, including explicit gap rows. Row numbers start below the table header."
      ),
      match_table_ui(m$bounds, nrow(m$bounds))
    ),
    t$details(
      t$summary("Rows by participant and matching rules"),
      match_table_ui(m$people, nrow(m$people)),
      match_table_ui(m$counts, nrow(m$counts)),
      t$small(m$settings)
    ),
    t$small(
      "After Apply, open Visualize \u2192 Day profile and turn on States and categories."
    ),
    t$small(
      "Variable condition keeps unknown states by default. To keep only one label, select it and choose Remove missing values."
    )
  )
}
