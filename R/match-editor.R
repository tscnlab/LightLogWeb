match_examples <- function(iz = FALSE, glc = FALSE) {
  path <- Sys.getenv("LLW_MATCH_EXAMPLES")
  if (!nzchar(path) || !dir.exists(path)) return(character())
  c(
    if (glc && file.exists(file.path(path, "glasses.csv"))) point_examples(),
    if (glc && file.exists(file.path(path, "chest-device.csv")))
      c("Example \u00b7 chest-device.csv" = "chest-device.csv"),
    if (iz) state_examples(),
    "Example \u00b7 sites.csv" = "sites.csv",
    "Example \u00b7 people-eu.csv" = "people-eu.csv",
    "Example \u00b7 by-site.csv" = "by-site.csv",
    "Example \u00b7 sites.xlsx" = "sites.xlsx",
    "Example \u00b7 sites.xls" = "sites.xls"
  )
}

match_editor_ui <- function(ns) {
  shiny::div(
    class = "llw-join",
    shiny::uiOutput(ns("join_editor")),
    shiny::uiOutput(ns("join_issue"), `aria-live` = "polite")
  )
}

match_table_ui <- function(x, n = 5L, show_types = FALSE, row_numbers = NULL) {
  t <- shiny::tags
  label <- function(i) {
    kind <- if (is.double(x[[i]])) "number" else if (is.logical(x[[i]]))
      "logical" else "text"
    t$th(scope = "col", names(x)[i], if (show_types) t$small(kind))
  }
  cell <- function(x)
    if (is.na(x)) t$span(class = "text-muted", "Missing") else as.character(x)
  t$div(
    class = "llw-join-table",
    tabindex = "0",
    t$table(
      class = "table table-sm",
      t$thead(t$tr(
        if (length(row_numbers)) t$th(scope = "col", "Row"),
        lapply(seq_along(x), label)
      )),
      t$tbody(lapply(
        seq_len(min(n, nrow(x))),
        function(i)
          t$tr(
            if (length(row_numbers)) t$th(scope = "row", row_numbers[i]),
            lapply(x, function(col) t$td(cell(col[[i]])))
          )
      ))
    )
  )
}

match_mapping_ui <- function(a, id, ns, recording_zone = a$zone) {
  t <- shiny::tags
  s <- a$source
  lev <- match_levels(a$spec)
  choices <- c(
    "Ignore" = "0",
    stats::setNames(as.character(seq_along(s$data)), names(s$data))
  )
  shiny::tagList(
    t$div(
      class = "llw-join-file",
      t$div(
        t$strong(shiny::icon("table"), s$name),
        t$small(
          if (!is.null(s$glc)) paste("GLC \u00b7", s$glc$group) else
            sub(
              " \u00b7 decimal (point|comma)",
              "",
              substring(match_source_label(s), nchar(s$name) + 4L)
            )
        )
      ),
      shiny::actionButton(
        ns("join_change"),
        "Change source",
        class = "btn-sm btn-outline-secondary"
      )
    ),
    if (!is.null(s$glc)) match_glc_details(s$glc),
    shiny::conditionalPanel(
      paste0("input.", id("method"), " === 'points'"),
      ns = ns,
      t$details(
        class = "llw-source-sample",
        t$summary(match_source_heading(s)),
        match_table_ui(s$data, show_types = TRUE),
        match_source_note(s)
      )
    ),
    shiny::selectInput(
      ns(id("method")),
      "How should rows match?",
      c(
        "Join by keys" = "keys",
        "Align measurements" = "points",
        "Attach states \u00b7 start and end" = "interval",
        "Attach states \u00b7 recorded changes" = "changes"
      ),
      selected = a$state$kind %||%
        (if (!is.null(a$point)) "points" else "keys"),
      width = "100%",
      selectize = FALSE
    ),
    t$h4(shiny::icon("link"), "Match keys"),
    t$small("Match at least one group to a source column."),
    if (!is.null(s$glc))
      t$small(paste(
        "Id matches the recording key",
        s$glc$dataset,
        "for",
        s$glc$participant
      )),
    t$div(
      class = "llw-match-keys",
      lapply(
        seq_len(nrow(lev)),
        function(i)
          shiny::selectInput(
            ns(id(paste0("key", i))),
            lev$label[i],
            choices,
            selected = as.character(match(
              a$mapping[i],
              names(s$data),
              nomatch = 0L
            )),
            selectize = FALSE,
            width = "100%"
          )
      )
    ),
    t$small(paste("Local dates use", a$zone, "\u00b7 YYYY-MM-DD")),
    state_controls(a, id, ns, recording_zone),
    point_controls(a, id, ns, recording_zone),
    shiny::conditionalPanel(
      paste0(
        "input.",
        id("method"),
        " === 'keys' || input.",
        id("method"),
        " === 'points'"
      ),
      ns = ns,
      t$h4(shiny::icon("table-columns"), "Columns to add"),
      if (is.null(s$glc) && !nzchar(s$sheet))
        shiny::selectInput(
          ns(id("number_decimal")),
          "Decimal mark for all numeric columns",
          c("Point" = ".", "Comma" = ","),
          selected = s$decimal,
          selectize = FALSE,
          width = "100%"
        ),
      t$div(
        class = "llw-join-fields",
        lapply(seq_along(s$data), function(i) {
          name <- names(s$data)[i]
          on <- id(paste0("add", i))
          j <- match(name, a$fields)
          chosen <- !is.na(j)
          t$div(
            class = "llw-join-field",
            shiny::checkboxInput(ns(on), name, chosen, width = "100%"),
            shiny::conditionalPanel(
              paste0("input.", on),
              ns = ns,
              t$div(
                class = "llw-join-pair llw-field-settings",
                shiny::textInput(
                  ns(id(paste0("as", i))),
                  "New name",
                  if (chosen) a$targets[j] else name,
                  width = "100%"
                ),
                shiny::selectInput(
                  ns(id(paste0("type", i))),
                  "Read as",
                  c("Text" = "text", "Number" = "number"),
                  selected = if (chosen) a$types[j] else if (
                    is.double(s$data[[i]])
                  )
                    "number" else "text",
                  selectize = FALSE,
                  width = "100%"
                ),
                point_unit_ui(a, i, j, id, ns)
              )
            )
          )
        })
      )
    )
  )
}

match_impact_ui <- function(note, ns) {
  t <- shiny::tags
  m <- note$match
  if (isTRUE(m$point)) return(point_impact_ui(note, ns))
  if (isTRUE(m$state)) return(state_impact_ui(note, ns))
  t$section(
    class = "llw-join-review",
    id = ns(paste0("join_step_", note$step)),
    tabindex = "-1",
    t$h4(paste("Step", note$step, "\u00b7", m$source)),
    t$p(class = "llw-join-count", note$text),
    t$small(
      "Exact keys, with spaces and case preserved. Unmatched rows get missing values."
    ),
    match_table_ui(m$examples, show_types = TRUE),
    t$details(
      t$summary("Rows by participant and missing keys"),
      match_table_ui(m$people, nrow(m$people)),
      if (nrow(m$unused))
        t$div(
          t$small("Examples of unused source keys"),
          match_table_ui(m$unused)
        ),
      t$p(paste(
        m$missing,
        "source rows with incomplete keys \u00b7",
        m$blank,
        "matched readings with a missing value in the added columns."
      )),
      t$small(m$settings)
    )
  )
}

match_block_ui <- function(title, ...) {
  t <- shiny::tags
  t$div(
    class = "llw-join-block",
    t$strong(shiny::icon("triangle-exclamation"), title),
    ...
  )
}

# Use the same timestamp comparison beside Apply and in the time editor.
match_times_ui <- function(p) {
  t <- shiny::tags
  if (!length(p$example)) return(NULL)
  t$div(
    class = "llw-match-times",
    t$small(paste("Times in", p$zone)),
    lapply(seq_along(p$example), function(i)
      t$div(t$span(names(p$example)[i]), t$span(p$example[[i]])))
  )
}

# The same failed preview can be seen beside Apply, in the expanded result
# and beside Save. Only link to controls in the open, matching step.
match_failure_ui <- function(failure, link = NULL, compact = FALSE) {
  t <- shiny::tags
  p <- failure$point
  title <- paste0(
    "Apply blocked",
    if (!is.null(failure$step)) paste0(" \u00b7 Step ", failure$step),
    if (!is.null(p)) paste0(" \u00b7 ", p$title)
  )
  if (is.null(p)) return(match_block_ui(title, t$p(failure$message)))
  match_block_ui(
    title,
    if (!compact) t$p(p$reason),
    if (!compact || is.null(link)) t$p(t$strong(p$action)),
    if (!is.null(link)) t$a(href = link, switch(p$field,
      point_seconds = "Change maximum difference",
      point_ties = "Choose how to handle ties",
      point_reuse = "Review reuse",
      point_direction = "Change time rule"
    )),
    if (!compact) match_times_ui(p),
    if (!compact && !is.null(p$note)) t$p(p$note)
  )
}

match_editor_server <- function(
  input,
  output,
  session,
  editor_context,
  form_type,
  dirty,
  preview,
  ui_state,
  runtime,
  edit_index = function() NA_integer_,
  feedback = function() NULL,
  failure = function() NULL
) {
  ns <- session$ns
  t <- shiny::tags
  template <- shiny::reactiveVal(NULL)
  revision <- shiny::reactiveVal(0L)
  undo <- shiny::reactiveVal(NULL)
  issue <- shiny::reactiveVal(NULL)
  # A fresh set of control IDs keeps late uploads and delayed acknowledgements
  # bound to their own read, including when moving between records or steps.
  id <- function(name) paste0("join", revision(), "_", name)
  read_input <- function(name) input[[id(name)]]
  picker <- shiny::reactiveVal(NULL)
  restore <- function(a, choice = NULL) {
    revision(shiny::isolate(revision()) + 1L)
    template(a)
    issue(NULL)
    picker(choice)
    undo(choice$previous)
  }
  glc <- match_glc_editor(
    input,
    output,
    session,
    editor_context,
    form_type,
    id,
    read_input,
    template,
    undo,
    restore,
    issue,
    runtime,
    picker
  )
  draft <- shiny::reactive({
    a <- template()
    if (is.null(a$source)) return(a)
    if (is.null(a$source$glc) && !nzchar(a$source$sheet))
      a$source$decimal <- read_input("number_decimal") %||% a$source$decimal
    names <- names(a$source$data)
    for (i in seq_along(a$mapping)) {
      z <- read_input(paste0("key", i))
      if (!is.null(z))
        a$mapping[i] <- if (z == "0") "" else names[as.integer(z)]
    }
    method <- read_input("method") %||% a$state$kind %||% (if (!is.null(a$point)) "points" else "keys")
    previous <- a
    a$point <- NULL
    if (!method %in% c("keys", "points"))
      return(state_draft(
        a,
        method,
        read_input,
        a$state$record_zone %||% editor_context()$timezone
      ))
    a$state <- NULL
    selected <- which(vapply(
      seq_along(names),
      function(i)
        isTRUE(read_input(paste0("add", i)) %||% (names[i] %in% a$fields)),
      logical(1)
    ))
    field_setting <- function(i, which, old, default)
      read_input(paste0(which, i)) %||%
        (if (names[i] %in% a$fields) old[match(names[i], a$fields)] else
          default)
    a$targets <- vapply(
      selected,
      function(i) field_setting(i, "as", a$targets, names[i]),
      ""
    )
    a$types <- vapply(
      selected,
      function(i)
        field_setting(
          i,
          "type",
          a$types,
          if (is.double(a$source$data[[i]])) "number" else "text"
        ),
      ""
    )
    a$fields <- names[selected]
    if (identical(method, "points"))
      return(point_draft(a, previous, read_input, selected, editor_context()$timezone))
    a
  })
  input_file <- shiny::reactive({
    pick <- read_input("pick")
    if (!is.null(pick) && pick %in% match_examples(TRUE, TRUE))
      return(list(
        name = pick,
        datapath = file.path(Sys.getenv("LLW_MATCH_EXAMPLES"), pick),
        example = TRUE
      ))
    f <- read_input("upload")
    if (!is.null(f) && identical(pick %||% "upload", "upload"))
      list(name = f$name, datapath = f$datapath, example = FALSE)
  })
  # Bind dialect, sheet and header acknowledgements to the chosen file.
  # A fast source switch cannot read with a previous file's controls.
  settings_id <- function(name) {
    f <- input_file()
    token <- digest::digest(list(f$name, f$datapath), algo = "xxhash64")
    id(paste0("file_", token, "_", name))
  }
  setting <- function(name) input[[settings_id(name)]]
  file_info <- shiny::reactive({
    f <- input_file()
    if (is.null(f)) return(NULL)
    tryCatch(
      {
        ext <- match_file_type(f$datapath, f$name)
        list(
          ext = ext,
          sheets = if (ext != "csv") readxl::excel_sheets(f$datapath)
        )
      },
      llw_error = function(e) llw_public_message(e),
      error = function(e)
        "Cannot open the file. Check the workbook and its format."
    )
  })
  output$join_editor <- shiny::renderUI({
    a <- template()
    revision()
    ctx <- shiny::isolate(editor_context())
    if (!is.null(a$source))
      return(match_mapping_ui(a, id, ns, ctx$timezone %||% a$zone))
    choices <- c(
      if (!is.null(ctx$glc)) {
        opts <- match_examples(glc = TRUE)
        opts[opts %in% c("chest-device.csv", point_examples())]
      } else match_examples(identical(ctx$dataset_id, "dataset_m16iztech")),
      "Upload a file" = "upload"
    )
    upload <- shiny::fileInput(
      ns(id("upload")),
      "CSV or Excel file \u00b7 up to 1 MiB",
      accept = c(".csv", ".xls", ".xlsx"),
      width = "100%"
    )
    table <- shiny::tagList(
      if (length(choices) > 1L) shiny::tagList(
        shiny::selectInput(
          ns(id("pick")), "CSV or Excel table", choices,
          selectize = FALSE, width = "100%"
        ),
        shiny::conditionalPanel(
          paste0("input.", id("pick"), " === 'upload'"), ns = ns, upload
        )
      ) else upload,
      shiny::uiOutput(ns("join_settings")),
      t$details(
        t$summary("Table limits and privacy"),
        t$p(
          "Use 2 to 40 columns and up to 12,000 rows (120,000 cells). IDs must be text to keep leading zeros. Blank keys never match."
        ),
        t$p(
          "Project files keep the whole parsed sheet, including unused columns. Remove private fields before upload."
        )
      )
    )
    heading <- t$h4(shiny::icon("table"), "Where are the extra columns?")
    if (is.null(ctx$glc)) return(shiny::tagList(heading, table))
    shiny::tagList(
      heading,
      shiny::radioButtons(
        ns(id("origin")),
        NULL,
        c("Another file group" = "glc", "CSV or Excel table" = "table"),
        selected = "glc",
        inline = TRUE
      ),
      shiny::conditionalPanel(
        paste0("input.", id("origin"), " === 'glc'"),
        ns = ns,
        shiny::isolate(glc$controls())
      ),
      shiny::conditionalPanel(
        paste0("input.", id("origin"), " === 'table'"),
        ns = ns,
        table
      )
    )
  })
  output$join_example <- shiny::downloadHandler(
    filename = function() shiny::req(input_file()$name),
    content = function(file) {
      f <- input_file()
      shiny::req(isTRUE(f$example), f$name %in% match_examples(TRUE, TRUE))
      file.copy(f$datapath, file)
    }
  )
  output$join_settings <- shiny::renderUI({
    f <- input_file()
    info <- file_info()
    back <- if (!is.null(undo()))
      shiny::actionButton(
        ns("join_back"),
        "Back to table",
        class = "btn-outline-secondary"
      )
    if (is.null(info)) return(back)
    if (is.character(info))
      return(shiny::tagList(t$p(role = "alert", info), back))
    eu <- isTRUE(f$example) && f$name == "people-eu.csv"
    shiny::tagList(
      if (info$ext == "csv")
        t$div(
          class = "llw-join-pair",
          shiny::selectInput(
            ns(settings_id("sep")),
            "Separator",
            c("Comma" = ",", "Semicolon" = ";", "Tab" = "tab", "Pipe" = "|"),
            selected = if (eu) ";" else ",",
            selectize = FALSE,
            width = "100%"
          ),
          shiny::selectInput(
            ns(settings_id("decimal")),
            "Decimal mark",
            c("Point" = ".", "Comma" = ","),
            selected = if (eu) "," else ".",
            selectize = FALSE,
            width = "100%"
          )
        ) else
        shiny::selectInput(
          ns(settings_id("sheet")),
          "Worksheet",
          info$sheets,
          selectize = FALSE,
          width = "100%"
        ),
      shiny::numericInput(
        ns(settings_id("header")),
        "Header row",
        1,
        min = 1,
        max = 50,
        step = 1,
        width = "100%"
      ),
      if (f$example)
        shiny::downloadLink(ns("join_example"), paste("Download", f$name)),
      t$p(
        if (info$ext == "csv")
          "Use UTF-8. The decimal mark applies to all numeric columns." else
          "Store IDs as text. For time matching, include the date and time in each timestamp."
      ),
      t$div(
        class = "llw-join-actions",
        shiny::actionButton(
          ns("join_read"),
          "Read table",
          class = "btn-primary"
        ),
        back
      )
    )
  })
  shiny::observeEvent(input$join_read, {
    shiny::req(
      !glc$active(),
      identical(form_type(), "match_table"),
      is.null(template()$source)
    )
    tryCatch(
      {
        f <- input_file()
        match_check(!is.null(f), "Choose a local table to read.")
        info <- file_info()
        match_check(is.list(info), "Check the selected file and its format.")
        ctx <- editor_context()
        spec <- ctx[["grouping"]]
        levels <- match_levels(spec)
        spec <- grouping_migrate_spec(spec)
        match_check(
          !is.null(setting("header")) &&
            if (info$ext == "csv")
              !is.null(setting("sep")) && !is.null(setting("decimal")) else
              !is.null(setting("sheet")),
          "Wait for the file settings, then read the table."
        )
        sep <- setting("sep") %||% ","
        s <- match_read(
          f$datapath,
          f$name,
          setting("sheet") %||% "",
          setting("header"),
          if (sep == "tab") "\t" else sep,
          setting("decimal") %||% "."
        )
        mapping <- rep("", nrow(levels))
        fields <- types <- character()
        if (f$example) {
          if ("subject" %in% names(s$data))
            mapping[levels$key == "participant"] <- "subject"
          if ("local_day" %in% names(s$data))
            mapping[levels$key == "local_date"] <- "local_day"
          if (f$name == "by-site.csv")
            mapping[
              levels$key == "category" & levels$column == "study_site"
            ] <- "study_site"
          if (f$name == "people-eu.csv")
            mapping[
              levels$key == "category" & levels$column == "study_site"
            ] <- "site"
          fields <- if (f$name == "people-eu.csv") "mean_medi_lx" else if (
            f$name == "by-site.csv"
          )
            "people" else tail(names(s$data), 1)
          fields <- setdiff(fields, mapping)
          types <- ifelse(
            fields %in% c("site", "chest_device"),
            "text",
            "number"
          )
        }
        args <- list(
          source = s,
          spec = spec,
          zone = if (spec$timezone == "prepared") ctx$timezone else
            spec$timezone,
          mapping = mapping,
          fields = fields,
          targets = fields,
          types = types
        )
        if (isTRUE(f$example) && f$name %in% state_examples())
          args <- state_example(args, ctx$timezone)
        if (isTRUE(f$example) && f$name %in% point_examples())
          args <- point_example(args, ctx$timezone)
        restore(args)
      },
      llw_error = function(e) issue(llw_public_message(e)),
      error = function(e)
        issue(
          "Could not read the table. Check the header, file format and selected worksheet."
        )
    )
  })
  shiny::observeEvent(input$join_change, {
    current <- draft()
    shiny::req(!is.null(current$source))
    restore(list(pending = TRUE))
    undo(current)
  })
  shiny::observeEvent(input$join_back, {
    old <- shiny::req(undo())
    restore(old)
  })
  shiny::observeEvent(
    list(
      input_file(),
      setting("header"),
      setting("sheet"),
      setting("sep"),
      setting("decimal")
    ),
    issue(NULL),
    ignoreInit = TRUE,
    priority = 10
  )
  validation <- shiny::reactive({
    a <- draft()
    if (is.null(a$source)) return(list(message = issue()))
    tryCatch(
      {
        check <- match_arguments(a)
        match_glc_bind(a, editor_context())
        if (any(check$targets %in% names(editor_context()$variables)))
          return(list(
            message = "Choose a new name. A column already exists in this recording."
          ))
        list()
      },
      llw_error = function(e)
        list(message = llw_public_message(e), rows = e$diagnostics$table_rows)
    )
  })
  problem <- shiny::reactive(validation()$message)
  current_notes <- shiny::reactive({
    if (!dirty() && identical(ui_state$preview_visible, "yes"))
      Filter(function(n) !is.null(n$match), preview()$comparison$column_notes)
  })
  time_link <- shiny::reactive({
    p <- failure()$point
    if (!is.null(p) && identical(form_type(), "match_table") &&
        identical(input$flow_view, "edit") && !is.null(draft()$point) &&
        identical(failure()$step, edit_index()))
      paste0("#", ns(id(p$field)))
  })
  output$join_clock_guide <- shiny::renderUI(match_clock_guide(draft()$point))
  output$join_time_issue <- shiny::renderUI({
    if (is.null(time_link())) return(NULL)
    p <- failure()$point
    match_block_ui(
      paste("Apply blocked \u00b7", p$title),
      if (!length(p$example)) t$p(p$reason),
      t$p(p$action),
      if (length(p$example)) t$details(
        t$summary("Compare timestamps"),
        match_times_ui(p),
        if (!is.null(p$note)) t$p(p$note)
      )
    )
  })
  output$join_issue <- shiny::renderUI({
    z <- problem()
    if (
      is.null(z) &&
        identical(form_type(), "match_table") &&
        !is.null(draft()$source)
    )
      z <- feedback()
    if (!is.null(z)) return(if (!is.null(problem()) && !is.null(draft()$source))
      match_block_ui("Save blocked \u00b7 Check this match", t$p(z)) else t$p(class = "llw-join-caution", z))
    if (is.null(draft()$source)) return(NULL)
    entry <- Filter(
      function(n) identical(n$step, edit_index()),
      current_notes()
    )
    if (length(entry)) {
      n <- entry[[1L]]
      return(t$div(
        class = "llw-join-outcome",
        t$p(n$text),
        t$a(
          href = paste0("#", ns(paste0("join_step_", n$step))),
          paste("Review matches for step", n$step)
        )
      ))
    }
    NULL
  })
  output$join_preview <- shiny::renderUI({
    editing <- identical(form_type(), "match_table") &&
      identical(input$flow_view, "edit")
    a <- draft()
    if (editing && is.null(a$source)) {
      if (glc$active()) return(glc$preview())
      f <- input_file()
      spec <- editor_context()[["grouping"]]
      has_site <- "study_site" %in% spec$other$category$columns
      has_id <- "participant" %in% spec$keys
      return(t$section(
        class = "llw-join-review",
        t$h4("Add columns to this recording"),
        t$p(
          if (!length(spec$keys))
            "Use Group observations first to choose at least one grouping level." else if (
            isTRUE(f$example) && f$name == "by-site.csv" && !has_site
          )
            "This example needs a study_site group. Add that category in Group observations first or choose a different table." else if (
            isTRUE(f$example) && f$name != "by-site.csv" && !has_id
          )
            "This example uses Participant ID. Add Participant in Group observations first or choose a table for your current groups." else if (
            isTRUE(f$example)
          )
            switch(
              f$name,
              "glasses.csv" = paste(
                "Compare S011\u2019s glasses with the chest sensor. The glasses recorded once a minute on 15\u201320 April, the chest every 10 seconds.",
                "Start with Nearest at 4 seconds. Try Exact, then 6 seconds and check how many readings are reused.",
                "Source \u00b7 Didikoglu et al. (2025), MeLiDos IZTECH, CC BY 4.0, doi.org/10.5281/zenodo.16568109. Selected fields with the verified recording ID."
              ),
              "streams.xlsx" = "Glasses has one day of readings on 18 April. Chest is a one-hour copy of the recording for testing Exact. Both use the recording key and local time in Europe/Istanbul.",
              "test-tie.csv" = "Synthetic tie test only. Two readings sit one second either side of the same recording time. Choose how to handle the tie.",
              "test-duplicate.csv" = "Synthetic duplicate test only. Two readings share the same key and time. Resolve the duplicate in the source before matching.",
              "wear.csv" = ,
              "changes.csv" = ,
              "overlap.csv" = ,
              "missing-end.csv" = ,
              "diary.xlsx" = state_example_text(f$name),
              "chest-device.csv" = "Match the recording key to the chest device ID from the local inventory. For your own table, use the same Id values as the recording.",
              "people-eu.csv" = "Three participants have a mean melanopic EDI in lx. Check decimal commas and see who is missing.",
              "by-site.csv" = paste(
                "Match each study site to its participant count.",
                if (has_id) "You can ignore Participant ID."
              ),
              "sites.csv" = "Add a site by participant ID. Preview which people match this recording.",
              "People has one row per participant. Dates adds a local day to the key for daily reading counts."
            ) else
            "First read your file. Then choose the grouping levels to match and preview the result before Apply."
        ),
        t$small(
          "The recording keeps its rows and grouping. Both inputs stay unchanged."
        )
      ))
    }
    notes <- current_notes()
    if (length(notes)) {
      comparison <- preview()$comparison
      many <- nrow(comparison$steps) > 1L
      current <- vapply(
        notes,
        function(n) identical(n$step, edit_index()),
        logical(1)
      )
      # Keep the active match open. Once a later filter is selected its
      # final row count must be visible beside Apply, above earlier matches.
      return(shiny::tagList(
        if (many)
          t$p(
            class = "llw-join-count",
            paste(
              "Whole recipe \u00b7",
              session_number(comparison$after$rows),
              if (comparison$after$rows == 1L) "row after all steps" else
                "rows after all steps",
              "\u00b7",
              session_number(comparison$after$participants),
              if (
                comparison$before$participants == 1L &&
                  comparison$after$participants == 1L
              )
                "participant" else
                paste(
                  "of",
                  session_number(comparison$before$participants),
                  "participants"
                )
            )
          ),
        lapply(order(!current), function(i) {
          n <- notes[[i]]
          impact <- match_impact_ui(n, ns)
          if (!many || current[i]) return(impact)
          t$details(
            t$summary(paste(
              "Review match in step",
              n$step,
              "\u00b7",
              n$match$source
            )),
            impact
          )
        })
      ))
    }
    show_error <- identical(input$flow_view, "result") && dirty() &&
      identical(form_type(), "match_table") && !is.null(problem())
    if ((!editing && !show_error) || is.null(a$source)) return(NULL)
    rows <- validation()$rows
    if (!is.null(a$point) && !length(rows) && is.null(failure()) && is.null(problem())) {
      return(t$section(
        class = "llw-join-review llw-match-source",
        match_plan_ui(a),
        point_guidance(a),
        if (a$point$direction == "nearest")
          t$div(
            class = "llw-example-panel",
            t$h4("Timing examples with these settings"),
            match_clock_guide(a$point)
          ),
        if (!is.null(feedback())) t$p(feedback())
      ))
    }
    source <- t$section(
      class = "llw-join-review llw-match-source",
      if (is.null(failure()) && !length(rows)) match_plan_ui(a),
      t$h4(match_source_heading(a$source)),
      if (!is.null(a$point)) point_guidance(a),
      if (!is.null(a$state))
        t$p(
          if (a$state$kind == "changes")
            "Read in time order within each key. Blank labels close coverage. Nothing extends past the last change." else
            "Each timestamp receives a label only from the start up to, but excluding, the end."
        ),
      if (
        !is.null(a$state) &&
          !any(match_levels(a$spec)$key == "participant" & nzchar(a$mapping))
      )
        t$p(
          class = "llw-join-caution",
          "Participant ID is not mapped. Everyone sharing the mapped key receives the same intervals."
        ),
      if (
        !is.null(a$state) &&
          any(match_levels(a$spec)$key == "local_date" & nzchar(a$mapping))
      )
        t$small(
          "A mapped local date must match every reading. Ignore it for windows that span midnight."
        ),
      if (length(rows))
        shiny::tagList(
          t$small("Rows to check \u00b7 row 1 is the first row below the header."),
          match_table_ui(
            a$source$data[rows, , drop = FALSE],
            show_types = TRUE,
            row_numbers = rows
          )
        ) else
        shiny::tagList(
          match_table_ui(a$source$data, show_types = TRUE),
          if (is.null(problem()) && is.null(failure()))
            t$p(feedback() %||% "Save the step to preview matched and unmatched readings before Apply.")
        ),
      match_source_note(a$source, !length(rows)),
      if (!is.null(a$source$glc)) match_glc_details(a$source$glc)
    )
    if (!is.null(problem()))
      return(shiny::tagList(match_block_ui("Save blocked \u00b7 Check this match", t$p(problem())), source))
    if (!is.null(failure())) return(t$details(t$summary("Review source rows"), source))
    source
  })
  blocked <- shiny::reactive(
    identical(form_type(), "match_table") &&
      (is.null(draft()$source) || !is.null(problem()))
  )
  list(
    draft = draft,
    restore = restore,
    blocked = blocked,
    time_link = time_link,
    remember = glc$remember
  )
}
