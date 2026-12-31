match_glc_defaults <- function(sel) {
  fields <- sel$variables$name
  if (all(c("start", "end", "state") %in% fields))
    return(c("start", "end", "state"))
  if (all(c("sleepprep", "wake") %in% fields)) return(c("sleepprep", "wake"))
  character()
}

match_glc_args <- function(s, ctx) {
  spec <- grouping_migrate_spec(ctx[["grouping"]] %||% ctx$initial_grouping)
  lev <- match_levels(spec)
  g <- s$glc
  map <- rep("", nrow(lev))
  map[lev$key == "participant"] <- "Id"
  if (nzchar(g$date)) map[lev$key == "local_date"] <- "local_day"
  candidates <- setdiff(g$fields, g$fields[g$types == "datetime"])
  a <- list(
    source = s,
    spec = spec,
    zone = match_zone(spec, ctx$timezone),
    mapping = map,
    fields = candidates,
    targets = candidates,
    types = unname(vapply(
      candidates,
      function(x) if (is.double(s$data[[x]])) "number" else "text",
      ""
    ))
  )
  wear <- all(c("start", "end", "state") %in% g$fields)
  diary <- all(c("sleepprep", "wake") %in% g$fields)
  if (!nzchar(g$date) && (wear || diary)) {
    a$state <- list(
      kind = "interval",
      start = if (wear) "start" else "sleepprep",
      end = if (wear) "end" else "wake",
      zone = g$zone,
      fixed = if (wear) "" else "Diary window",
      bounds = "[)",
      record_zone = ctx$timezone
    )
    a$fields <- if (wear) "state" else character()
    a$targets <- if (wear) "wear_state" else "diary_window"
    a$types <- "text"
  }
  a
}

match_glc_details <- function(g) {
  t <- shiny::tags
  t$details(
    t$summary("Package and selected fields"),
    t$small(g$pin$repo),
    t$small(paste("Revision", g$pin$revision)),
    t$small(paste("Schema", g$pin$schema, "\u00b7 glcdp", g$pin$version)),
    t$small(paste("Source group", g$group, "\u00b7", g$participant)),
    if (length(g$device))
      t$small(paste("Device", paste(g$device, collapse = ", "))),
    t$small(paste("Source time", g$zone)),
    t$small(paste("Fields", paste(g$fields, collapse = ", "))),
    if (nzchar(g$date)) t$small(paste("local_day uses", g$date, "in", g$zone)),
    lapply(
      seq_along(g$files),
      function(i) t$small(basename(g$files[i]), " \u00b7 SHA-256 ", g$hashes[i])
    )
  )
}

match_glc_editor <- function(
  input,
  output,
  session,
  ctx,
  form_type,
  id,
  read,
  template,
  undo,
  restore,
  issue,
  runtime,
  picker
) {
  t <- shiny::tags
  ns <- session$ns
  pin <- shiny::reactive(ctx()$glc)
  active <- shiny::reactive(
    !is.null(pin()) &&
      is.null(template()$source) &&
      identical(read("origin") %||% "glc", "glc")
  )
  catalog <- shiny::reactive({
    if (is.null(pin())) return(NULL)
    tryCatch(
      {
        index <- match_glc_inventory(pin(), runtime$cache)
        list(index = index, groups = match_glc_groups(pin(), index))
      },
      llw_error = function(e) list(message = llw_public_message(e)),
      error = function(e)
        list(
          message = "The exact package could not be checked. Use a CSV or Excel table."
        )
    )
  })
  selection <- shiny::reactive({
    if (!active()) return(NULL)
    g <- read("group")
    cat <- catalog()
    if (is.null(g) || !nzchar(g) || is.null(cat$index)) return(NULL)
    tryCatch(
      match_glc_selection(pin(), cat$index, g),
      llw_error = function(e) list(message = llw_public_message(e))
    )
  })
  token <- function(sel, key)
    id(paste0("glc_", digest::digest(sel$id, algo = "xxhash64"), "_", key))
  pick <- shiny::reactive({
    sel <- selection()
    if (is.null(sel$id)) return(NULL)
    list(
      pin = pin(),
      cache = runtime$cache[c("path", "max_bytes")],
      group = sel$id,
      fields = input[[token(sel, "fields")]],
      date = input[[token(sel, "date")]] %||% "",
      editor = id("origin"),
      dataset = ctx()$dataset_id
    )
  })
  # These inputs start from the cached selection only when the editor or
  # source changes. Applying a saved recipe also updates ctx(), and must
  # leave any newer fields and date in the browser intact.
  output$join_group_variables <- shiny::renderUI({
    sel <- selection()
    actions <- t$div(
      class = "llw-join-actions",
      if (!is.null(sel$id))
        shiny::actionButton(ns("join_group_read"), "Read selected group", class = "btn-primary"),
      if (!is.null(undo()))
        shiny::actionButton(
          ns("join_group_back"), "Back", title = "Back to previous source",
          class = "btn-outline-secondary"
        )
    )
    if (!is.null(sel$message))
      return(shiny::tagList(t$p(role = "alert", sel$message), actions))
    if (is.null(sel$id)) return(actions)
    v <- sel$variables
    stamps <- v$name[v$type == "datetime"]
    retained <- shiny::isolate(picker())
    same <- identical(retained$group, sel$id) && identical(retained$pin, pin())
    fields <- if (same) intersect(retained$fields, v$name) else
      match_glc_defaults(sel)
    date <- if (same && retained$date %in% stamps) retained$date else ""
    choices <- stats::setNames(
      v$name,
      paste0(
        v$name,
        " \u00b7 ",
        v$type,
        ifelse(is.na(v$unit), "", paste0(" \u00b7 ", v$unit))
      )
    )
    shiny::tagList(
      shiny::selectizeInput(
        ns(token(sel, "fields")),
        "Variables to keep",
        choices,
        selected = fields,
        multiple = TRUE,
        width = "100%",
        options = list(placeholder = "Choose variables")
      ),
      t$small("The recording key Id is included automatically."),
      if (length(stamps))
        shiny::selectInput(
          ns(token(sel, "date")),
          "Add a local date for daily matches",
          c(
            "No extra date" = "",
            stats::setNames(stamps, paste("From", stamps))
          ),
          selected = date,
          selectize = FALSE,
          width = "100%"
        ),
      t$p(
        class = "small",
        paste("Read selected group loads", length(sel$paths),
              if (length(sel$paths) == 1L) "file" else "files",
              "and the package metadata. The recipe keeps the selected fields and matching keys.")
      ),
      actions
    )
  }) |>
    shiny::bindEvent(read("group"), read("origin"), ignoreNULL = FALSE)
  controls <- function() {
    cat <- catalog()
    groups <- cat$groups
    if (!is.null(cat$message))
      return(t$p(class = "llw-join-caution", cat$message))
    rows <- groups[groups$status == "Available", , drop = FALSE]
    saved <- picker()
    chosen <- if (
      identical(saved$pin, pin()) && isTRUE(saved$group %in% rows$id)
    )
      saved$group else ""
    labels <- paste(rows$name, rows$person, sep = " \u00b7 ")
    if (anyDuplicated(labels)) labels <- paste(labels, rows$id, sep = " \u00b7 ")
    shiny::tagList(
      if (nrow(rows))
        shiny::selectInput(
          ns(id("group")),
          "File group",
          c("Choose a file group" = "", stats::setNames(rows$id, labels)),
          selected = chosen,
          selectize = FALSE,
          width = "100%"
        ) else
        t$p(
          "No other file group is available for this recording. Try CSV or Excel."
        ),
      shiny::uiOutput(ns("join_group_variables")),
      if (any(groups$status != "Available"))
        t$details(
          class = "llw-join-search",
          t$summary("Search unavailable groups"),
          t$p(
            "Search the inventory here. Files marked Metadata only are absent from this copy."
          ),
          shiny::textInput(
            ns(id("search")),
            "Participant, group, file or variable",
            width = "100%"
          ),
          shiny::uiOutput(ns("join_group_search"))
        )
    )
  }
  output$join_group_search <- shiny::renderUI({
    shiny::req(active())
    cat <- catalog()
    others <- cat$groups[cat$groups$status != "Available", , drop = FALSE]
    query <- tolower(trimws(read("search") %||% ""))
    if (!nzchar(query))
      return(t$small(paste(nrow(others), "groups outside this selection.")))
    v <- cat$index$variables
    f <- cat$index$files
    has <- function(x) grepl(query, tolower(x), fixed = TRUE)
    ids <- unique(c(
      v$file_group_id[has(paste(v$name, v$label, v$term))],
      f$file_group_id[has(f$declared_path)]
    ))
    rows <- others[
      has(paste(others$id, others$name, others$person)) | others$id %in% ids,
      ,
      drop = FALSE
    ]
    shiny::tagList(
      t$small(paste(nrow(rows), "results \u00b7 showing up to 12")),
      lapply(
        seq_len(min(12L, nrow(rows))),
        function(i)
          t$details(
            t$summary(rows$name[i], " \u00b7 ", rows$person[i]),
            t$small(rows$id[i], " \u00b7 ", rows$status[i]),
            t$small(paste(
              v$name[v$file_group_id == rows$id[i]],
              collapse = ", "
            ))
          )
      )
    )
  })
  preview <- function() {
    cat <- catalog()
    sel <- selection()
    current <- pin()
    available <- cat$groups[cat$groups$status == "Available", , drop = FALSE]
    t$section(
      class = "llw-join-review",
      t$h4(
        if (is.null(sel$id)) "From this recording\u2019s GLC package" else sel$name
      ),
      if (!is.null(cat$message)) t$p(cat$message) else if (is.null(sel$id))
        shiny::tagList(
          t$p(
            "Choose one file group and the variables you need. Only the inventory is open."
          ),
          lapply(
            seq_len(nrow(available)),
            function(i)
              t$p(
                t$strong(available$name[i]),
                " \u00b7 ",
                available$person[i],
                t$small(available$id[i])
              )
          )
        ) else {
        vars <- sel$variables
        chosen <- pick()$fields
        date <- pick()$date
        shown <- vars[
          match(intersect(chosen, vars$name), vars$name),
          ,
          drop = FALSE
        ]
        shiny::tagList(
          t$p(
            t$strong(sel$person),
            " \u00b7 ",
            if (length(current$ids) == 1L) "Matches this recording" else
              paste("Matches 1 of", length(current$ids), "recording IDs"),
            t$small(sel$id, " \u00b7 ", sel$zone)
          ),
          if (nzchar(date))
            t$p(
              t$strong("local_day"), " uses ", t$strong(date), " in ", sel$zone, ".",
              if (!date %in% chosen) paste0(" Only the date is kept from ", date, ".")
            ) else if (identical(sel$name, "Sleep diary"))
            t$p(
              "Use sleepprep and wake for diary windows. For a daily match, choose daytype2 and a timestamp for the date. To align a value at one instant, keep wake and sleep_duration, then choose Align measurements."
            ) else if (identical(sel$name, "Wear log"))
            t$p(
              "Use start, end and state for the reported wear intervals. Uncovered times stay unknown."
            ),
          if (nrow(shown))
            match_table_ui(
              stats::setNames(
                data.frame(
                  shown$name,
                  shown$type,
                  ifelse(is.na(shown$unit), "", shown$unit)
                ),
                c("Variable", "Type", "Unit")
              ),
              n = nrow(shown)
            ) else t$p("Choose at least one variable."),
          t$details(
            t$summary(paste("All", nrow(vars), "available variables")),
            lapply(
              seq_len(nrow(vars)),
              function(i)
                t$small(
                  t$strong(vars$name[i]),
                  " \u00b7 ",
                  vars$type[i],
                  if (!is.na(vars$unit[i])) paste0(" \u00b7 ", vars$unit[i]),
                  if (!is.na(vars$label[i])) paste0(" \u00b7 ", vars$label[i])
                )
            )
          ),
          t$small(
            paste(basename(sel$paths), collapse = ", "),
            " \u00b7 Up to 12,000 rows and 120,000 cells. Projects retain the selected fields."
          )
        )
      },
      t$small(paste(current$repo, "\u00b7 schema", current$schema)),
      t$small(paste("Revision", current$revision)),
      t$small(paste("Current group", paste(current$groups, collapse = ", ")))
    )
  }
  pending <- shiny::reactiveVal(NULL)
  current <- function(request)
    identical(form_type(), "match_table") &&
      identical(input$flow_view, "edit") &&
      !is.null(request) &&
      identical(request, pick())
  task <- new_long_task(
    match_glc_worker,
    "glc_read",
    runtime,
    operation = "Read file group",
    on_result = function(value, spec) {
      if (current(spec$payload)) {
        restore(match_glc_args(value, ctx()))
      } else if (active())
        issue(
          "The selection changed while reading. Read the selected group again."
        )
    }
  )
  shiny::observeEvent(input$join_group_read, {
    shiny::req(
      is.null(pending()),
      active(),
      identical(form_type(), "match_table")
    )
    request <- pick()
    if (!length(request$fields))
      return(issue("Choose at least one variable to keep."))
    if (!length(ctx()[["grouping"]]$keys))
      return(issue(
        "Use Group observations first to choose at least one grouping level."
      ))
    issue(NULL)
    pending(request)
    shiny::showModal(shiny::modalDialog(
      title = paste("Reading", selection()$name),
      t$div(
        role = "status",
        t$progress(class = "llw-group-progress", `aria-label` = "Reading file group"),
        t$p("Checking the package and reading the selected fields\u2026")
      ),
      t$p(request$group, " \u00b7 ", paste(request$fields, collapse = ", ")),
      if (nzchar(request$date)) t$p("Local date from ", request$date, " in ", selection()$zone),
      t$small("The recording stays unchanged until you apply the recipe."),
      easyClose = FALSE,
      footer = shiny::actionButton(ns("join_group_cancel"), "Cancel read")
    ))
    if (identical(task$invoke(request), FALSE)) {
      shiny::removeModal()
      pending(NULL)
      issue("The previous read is finishing. Wait for Idle and try again.")
    }
  })
  shiny::observeEvent(input$join_group_cancel, {
    if (!is.null(pending())) task$cancel()
  })
  shiny::observeEvent(task$status(), {
    p <- pending()
    if (
      is.null(p) ||
        task$state() %in% c("queued", "running", "finalizing", "idle")
    )
      return()
    shiny::removeModal()
    pending(NULL)
    if (current(p) && task$state() == "cancelled")
      issue("Read cancelled. Your selection is ready to retry.")
    if (current(p) && task$state() %in% c("error", "stale"))
      issue(
        "The selected files could not be verified and read. Check the selection or use a local table."
      )
  })
  shiny::observeEvent(input$join_group_back, restore(shiny::req(undo())))
  shiny::observeEvent(
    list(read("origin"), read("group"), pick()$fields, pick()$date),
    {
      if (is.null(template()$source)) issue(NULL)
    },
    ignoreInit = TRUE,
    priority = 10
  )
  # An unread choice belongs to the session's editor only. It must not
  # become a recipe step, a worker request or a project input on its own.
  remember <- function() {
    if (!identical(form_type(), "match_table") || !active()) return(NULL)
    choice <- pick()
    if (is.null(choice)) return(NULL)
    list(
      pin = choice$pin,
      group = choice$group,
      fields = choice$fields %||% character(),
      date = choice$date,
      previous = undo()
    )
  }
  list(
    active = active,
    controls = controls,
    preview = preview,
    remember = remember
  )
}
