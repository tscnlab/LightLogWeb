annotation_action <- function(action, text, i = NULL, class = "btn-outline-primary", icon_name = NULL,
                              disabled = FALSE, title = NULL, id = NULL) {
  tags$button(type = "button", class = paste("btn", class), `data-ann-action` = action,
    `data-index` = i, id = id, title = title, `aria-label` = title,
    disabled = if (disabled) "disabled", if (!is.null(icon_name)) icon(icon_name), text)
}

annotation_nav <- function(v, b, token, editing = FALSE) {
  table <- v$source$coverage
  ids <- unique(as.character(table$Id[!table$Status %in% c(channel_absence, channel_mixed)]))
  dates <- table$Date[table$Id == v$id]
  index <- match(v$date, dates)
  whole <- v$event$kind == "day"
  n <- length(b$parts)
  span <- v$span %||% 0
  first <- index == 1L && (span == 0 || v$xlim[1] <= v$day[1])
  last <- index == length(dates) && (span == 0 || v$xlim[2] >= v$day[2])
  select <- function(id, title, action, values, names, current) {
    tags$label(tags$span(title), tags$select(id = id, class = "form-select", `data-ann-action` = action,
      disabled = if (editing && action != "span") "disabled",
      lapply(seq_along(values), function(i) tags$option(value = values[i],
        selected = if (values[i] == current) "selected", names[i]))))
  }
  tags$div(class = "ann-nav", `data-ann-token` = token,
    select("ann_person", "Participant", "person", ids, ids, v$id),
    select("ann_date", "Local day", "date", c(if (!whole) "interval", as.character(dates)),
        c(if (!whole) paste("Issue", format(v$date, "%d %b")),format(dates,"%a %d %b %Y")),
        if (whole) as.character(v$date) else "interval"),
    tags$div(class = "ann-dates",
      annotation_action("earlier", NULL, icon_name = "chevron-left", disabled = first || editing,
        title = if (span == 0) "Previous local day" else "Previous time window", id = "ann_earlier"),
      select("ann_span", "Time span", "span", c(if (!whole) "interval", "0","21600","3600","900"),
        c(if (!whole) "Issue", "Whole day", "6 hours", "1 hour", "15 minutes"),
        if (whole) as.character(span) else "interval"),
      annotation_action("later", NULL, icon_name = "chevron-right", disabled = last || editing,
        title = if (span == 0) "Next local day" else "Next time window", id = "ann_later")),
    if (is.null(b)) tags$p(class = "cov-guide", "Keep each section to build a list across days and participants.") else
      annotation_action("review", paste("Review", n, if (n == 1L) "section" else "sections"),
        icon_name = "list", id = "ann_manage", class = "btn-primary", disabled = editing))
}

annotation_section_text <- function(p) {
  x <- unique(annotation_display_time(p$bounds, p$zone, "%d %b %Y %H:%M:%S"))
  paste0(p$files$Id[1], " \u00b7 ", paste(x, collapse = " to "))
}

annotation_section_list <- function(parts, book = NULL) {
  tags$ol(class = "ann-list", lapply(seq_along(parts), function(i) {
    p <- parts[[i]]
    n <- if (!is.null(book)) length(book$rows[[i]])
    rule <- if (p$operator == "all") "Fixed readings" else
      paste(p$channel, p$operator, p$threshold, p$unit,
        if (is.null(p$targets)) "in window" else "within selection")
    tags$li(
      tags$div(class = "ann-row",
        tags$div(tags$strong(paste(p$column, "=", p$label)), tags$div(annotation_section_text(p)),
          tags$small(paste(rule,
            if (length(n)) paste("\u00b7", session_number(n), "matched"),
            if (!is.null(book) && book$conflicts[i] > 0) paste("\u00b7", book$conflicts[i], "conflicts"),
            if (!p$create) paste("\u00b7", if (p$policy == "fill") "fill unlabelled" else "replace")))),
        if (!is.null(book)) tags$div(class = "ann-actions",
          annotation_action("show", "Show", i, "btn-outline-primary btn-sm",
            title = paste("Show day for section", i)),
          annotation_action("edit", "Edit", i, "btn-outline-primary btn-sm",
            title = paste("Edit section", i, "on plot")),
          annotation_action("copy", "Copy", i, "btn-outline-primary btn-sm",
            title = paste("Copy section", i, "to another column")),
          annotation_action("remove", "Remove", i, "btn-outline-danger btn-sm",
            title = paste("Remove section", i)))),
      tags$details(tags$summary(if (is.null(book)) "Recordings" else "Edit label or rule"),
        lapply(seq_len(nrow(p$files)), function(j)
          tags$small(paste(unlist(p$files[j, ]), collapse = " \u00b7 "))),
        if (!is.null(book)) tags$div(class = "ann-fields ann-modify",
          tags$label("Label", tags$input(class = "form-control", name = "label", value = p$label)),
          if (p$operator != "all") tags$label(paste(p$channel, p$operator, p$unit),
            tags$input(class = "form-control", name = "threshold", value = as.character(p$threshold))),
          if (!p$create) tags$label("Existing labels",tags$select(name = "policy", class = "form-select",
            lapply(annotation_policies(), function(value) tags$option(value = value,
              selected = if (value == p$policy) "selected",
              if (value == "fill") "Fill unlabelled only" else "Replace selected labels")))),
          annotation_action("change", "Update section", i, "btn-outline-primary"),
          tags$button(type = "button", class = "btn btn-link ann-reset", "Reset fields"))))
  }))
}

annotation_list_ui <- function(b, undo) {
  count <- length(b$parts)
  people <- unique(vapply(b$parts, function(x) x$files$Id[1], ""))
  n <- function(field) sum(vapply(b$effects, function(e) e$counts[[field]], 0))
  quantity <- function(value, word) paste(session_number(value), paste0(word, if (value != 1L) "s" else ""))
  distinct <- length(unique(unlist(b$rows, use.names = FALSE)))
  tags$div(`data-ann-token` = b$token, tags$div(class = "ann-summary", role = "status",
      tags$strong(paste(count, if (count == 1L) "section" else "sections", "\u00b7",
        length(people), if (length(people) == 1L) "participant" else "participants")),
      tags$p(paste(quantity(distinct, "distinct reading"), "\u00b7", quantity(n("written"), "label"),
        "changed \u00b7", paste0(quantity(n("conflicts"), "conflict"), "."))),
      tags$p(if (!count) "Keep a section to continue, or remove the whole step in Prepare." else
        if (!is.null(b$step) && !b$column %in% names(b$effects))
          paste("Keep a section for", b$column, "or remove the original step in Prepare.") else
        if (!is.null(b$step)) paste("Update this step for", b$column,
          "with all its sections. Each additional column gets a step immediately after it, before later filters.") else
        "Prepare receives all kept sections, including those hidden by search. Each column becomes one step.")),
    tags$div(class = "ann-actions",
      tags$input(id = "ann_search", type = "search", class = "form-control",
        placeholder = "Find a participant, date or label", `aria-label` = "Find a participant, date or label"),
      annotation_action("undo", "Undo last change", disabled = !undo, icon_name = "rotate-left"),
      annotation_action("discard", if (is.null(b$step)) "Discard list" else "Discard edits",
        class = "btn-outline-danger")),
    tags$small(id = "ann_found", role = "status"),
    annotation_section_list(b$parts, b))
}

annotation_list_dialog <- function(unkept, saved = FALSE) {
  modalDialog(title = "Review sections", size = "l", easyClose = FALSE, fade = FALSE,
    tags$div(id = "ann_list",
      if (unkept) tags$p(role = "alert", "Your current selection is outside this list. Choose Keep annotating to add it first."),
      uiOutput("ann_items"), uiOutput("ann_problem"),
      tags$p(id = "ann_unsaved", role = "alert")),
    tags$div(id = "ann_discard_prompt", hidden = "hidden",
      tags$p(role = "alert", tags$strong(if (saved) "Discard these edits?" else "Discard all kept sections?"),
        " The recipe in Prepare will stay unchanged."),
      tags$div(class = "ann-actions",
        annotation_action("cancel_discard", "Cancel", id = "ann_cancel_discard"),
        annotation_action("confirm_discard", "Discard", class = "btn-danger", id = "ann_confirm_discard"))),
    footer = tagList(annotation_action("continue", "Keep annotating", id = "ann_continue"),
      uiOutput("ann_finish", inline = TRUE)))
}
