annotation_operators <- function() c("Below" = "<", "At most" = "<=",
  "Equal to" = "=", "At least" = ">=", "Above" = ">")
annotation_policies <- function() c("Fill unlabelled only" = "fill", "Replace selected labels" = "replace")

annotation_display_time <- function(time, zone, pattern = "%d %b %Y %H:%M:%S") {
  paste(coverage_clock(time, zone, pattern), coverage_offset_text(coverage_clock(time, zone, "%z")))
}

annotation_ui <- function(v, initial, token, blocked, last = NULL, fixed = NULL, edit = NULL) {
  named <- v$annotation$labels
  multiple <- unique(v$shown$file)
  fields <- edit$fields
  changing <- !is.null(edit$index)
  copy <- isTRUE(edit$copy)
  times <- if (is.null(initial)) c("", "") else annotation_stamp(v, initial)
  field <- function(name, label, value = "", hint = "") {
    textInput(paste0("ann_", name), label, value = fields[[name]] %||% value, placeholder = hint, width = "100%")
  }
  menu <- function(name, label, choices, selected = NULL) {
    tags$div(class = "ann-choice", selectInput(paste0("ann_", name), label, choices,
      selected = fields[[name]] %||% selected, selectize = FALSE, width = "100%"))
  }
  use <- if (length(last$column) && last$column %in% named) last$column else ""
  lock <- !is.null(fixed)
  tags$section(id = "ann_form", class = "ann-form", `data-visit` = token, `aria-label` = "Annotate readings",
    tags$div(class = "ann-form-head",
      tags$h2(icon("tag"), if (copy) "Copy to another column" else if (changing)
        paste("Edit section", edit$index) else "Annotate readings"),
      if (!blocked) uiOutput("ann_quick"),
      actionButton("ann_cancel", if (changing) "Cancel edit" else if (is.null(last)) "Cancel" else "Clear selection", class = "btn-link")),
    if (blocked) tags$div(class = "ann-result ann-hint",
      tags$p(tags$strong("Preview only. "), "This dataset exceeds the Prepare memory budget.",
        " To save labels, first split the source, then select readings again in the smaller copy."),
      actionButton("ann_split", "Split or reduce first", class = "btn-outline-primary")),
    tags$p(class = "cov-guide", if (changing) {
      if (copy) "Choose another destination and a label. The original section stays in place." else
        "Drag a replacement or edit the fields. Update replaces this section in its original position."
    } else paste("Click or drag, or enter local times. Both ends count.",
      "Leave both times blank for a threshold across this plot.")),
    tags$div(class = "ann-fields ann-times",
      field("start", "From", times[1], "HH:MM:SS"),
      field("end", "Through", times[2], "Same reading"),
      menu("operator", v$variable, c("Any reading" = "all", annotation_operators())),
      field("threshold", paste0("Threshold (", v$unit, ")"), hint = "Select a condition")),
    if (length(multiple) > 1L)
      menu("file", "Recording", c("All visible recordings" = "",
        stats::setNames(as.character(multiple), v$files[multiple]))),
    tags$div(class = "ann-fields ann-labels",
      if (lock) tags$div(class = "ann-fixed", tags$strong("Column"), tags$span(fixed)),
      if (length(named) && !lock)
        menu("use", "Destination", c("New column" = "", stats::setNames(named, named)), use),
      if (!lock && length(named)) conditionalPanel("input.ann_use === ''",
        field("column", "New column", hint = "wear_status")) else
        if (!lock) field("column", "New column", if (copy) "" else "wear_status"),
      field("label", "Label", last$label %||% "", hint = "e.g. off wrist"),
      if (length(named) && !lock) conditionalPanel("input.ann_use !== ''",
        menu("policy", "Existing labels", c("Choose if needed" = "", annotation_policies()))),
      if (lock && fixed %in% named)
        menu("policy", "Existing labels", c("Choose if needed" = "", annotation_policies()))),
    if (!is.null(v$step) && !changing) tags$p(class = "cov-guide",
      "Another destination adds a step here, before later filters. Use the other step\u2019s gear for a column created later."),
    uiOutput("ann_review", `aria-live` = "polite"))
}

annotation_table <- function(v, result) {
  hit <- result$hit
  sample <- unique(c(utils::head(seq_along(hit$rows), 3L),
    utils::head(which(hit$conflict), 2L), utils::tail(seq_along(hit$rows), 2L)))
  sample <- sort(sample)
  d <- v$shown[hit$rows[sample], , drop = FALSE]
  old <- hit$old[sample]
  proposed <- if (result$choose || !result$labelled) rep("Pending", length(old)) else
    ifelse(hit$write[sample], result$args$label, old)
  tags$details(class = "ann-table",
    tags$summary(paste("Inspect selected readings", if (nrow(d) < length(hit$rows))
      paste0(" (", nrow(d), " examples of ", session_number(length(hit$rows)), ")"))),
    tags$table(class = "table table-sm ann-readings",
      tags$thead(tags$tr(lapply(c("Local time", v$variable, "Previous", "Proposed", "Recording"), tags$th))),
      tags$tbody(lapply(seq_len(nrow(d)), function(i) {
        cell <- function(x) tags$td(if (is.na(x)) "Unlabelled" else x)
        tags$tr(tags$td(annotation_display_time(d$time[i], v$zone, "%d %b %H:%M:%S")),
          tags$td(if (is.finite(d$value[i])) format(d$value[i], digits = 8) else "Missing"),
          cell(old[i]), cell(proposed[i]), tags$td(v$files[d$file[i]]))
      }))))
}

annotation_review_ui <- function(v, result, blocked, token, collecting = FALSE, replacing = FALSE) {
  if (is.character(result)) return(tags$p(class = "ann-hint", result))
  hit <- result$hit
  a <- result$args
  if (!length(hit$rows)) return(tags$p(class = "ann-hint", "No recorded readings match this condition."))
  count <- function(key) session_number(hit$counts[[key]])
  period <- unique(annotation_display_time(range(v$shown$time[hit$rows]), v$zone))
  existing <- sort(table(hit$old), decreasing = TRUE)
  tags$div(class = "ann-review",
    tags$div(class = "ann-result",
      tags$div(
        tags$strong(paste(count("selected"), "selected", "\u00b7", v$id)),
        tags$p(paste(period, collapse = " to ")),
        tags$p(paste(unique(v$files[v$shown$file[hit$rows]]), collapse = ", ")),
        tags$p(if (!a$create) paste(count("existing"), "already labelled.",
          if (result$labelled) paste(count("conflicts"), "conflicts. "),
          if (result$choose) "Choose how to handle existing labels."),
          if (!result$named && !result$labelled) "Enter a column name and label." else
            if (!result$named) "Enter a column name." else
            if (!result$labelled) "Enter a label." else
            if (!result$choose && !any(hit$write)) "No labels would change." else
            if (!result$choose) paste(count("written"), "to label.")),
        if (length(existing)) tags$p("Existing labels \u00b7 ",
          paste(paste0(names(existing), " (", as.integer(existing), ")"), collapse = ", ")),
        tags$p(class = "cov-guide", if (a$operator == "all") "Exact readings stay fixed." else
          paste("The threshold runs again", if (is.null(a$targets)) "in this time window." else "on the hand-selected readings."),
          if (blocked) "Preview only. Nothing will be saved." else if (replacing)
            "Update this section or cancel to keep the original." else if (collecting)
            "Keep this section before moving on." else "Keep several sections or send just this one.")),
      if (!blocked && !collecting)
        tags$button(type = "button", class = "btn btn-primary", id = "ann_save",
          `data-preview` = token, disabled = if (!result$ready) "disabled",
          icon("list-check"), "Add to Prepare")),
    annotation_table(v, result))
}

annotation_edit_ui <- function(ns, a) {
  more <- actionButton(ns("ann_edit_sections"), "Edit sections on plot", icon = icon("pen"),
    class = "btn-outline-primary")
  if (!is.null(a$sections)) return(modalDialog(title = "Edit annotation sections", easyClose = FALSE, fade = FALSE,
    tags$p(tags$strong(annotation_description(a))),
    tags$p("Add, change or remove sections using the readings just before this step.",
      " Later filters stay in the recipe."),
    annotation_section_list(a$sections), uiOutput(ns("ann_edit_error")),
    footer = tagList(modalButton("Cancel"), more)))
  t <- unique(annotation_display_time(a$bounds, a$zone))
  modalDialog(title = "Edit annotation", size = "l", easyClose = FALSE, fade = FALSE,
    tags$p(tags$strong(a$column), " \u00b7 ", a$files$Id[1], " \u00b7 ", a$zone),
    tags$p(paste(t, collapse = " to ")),
    tags$p(if (is.null(a$targets)) "Re-evaluate within this time window." else
      paste(session_number(sum(lengths(a$targets))), "hand-selected readings stay fixed.")),
    tags$details(tags$summary("Recordings"), lapply(seq_len(nrow(a$files)), function(i)
      tags$p(paste(unlist(a$files[i, ]), collapse = " \u00b7 ")))),
    tags$div(class = "ann-edit-values",
      textInput(ns("ann_edit_label"), "Label", value = a$label, width = "100%"),
      if (a$operator != "all") tags$div(class = "ann-fields",
        selectInput(ns("ann_edit_operator"), a$channel, annotation_operators(), a$operator, selectize = FALSE),
        textInput(ns("ann_edit_threshold"), paste("Threshold", a$unit), as.character(a$threshold))),
      if (!a$create) selectInput(ns("ann_edit_policy"), "Existing labels", annotation_policies(),
        a$policy, selectize = FALSE, width = "100%"),
      tags$div(class = "ann-edit-pending", hidden = "hidden", role = "status",
        "To edit sections on the plot, save these changes and reopen this step, or restore the saved fields.",
        tags$button(type = "button", class = "btn btn-link ann-revert", "Restore saved fields"))),
    tags$p("Save to recalculate the preview. Check matches and conflicts before Apply. Later filters keep their saved labels."),
    uiOutput(ns("ann_edit_error")),
    footer = tagList(more, modalButton("Cancel"), actionButton(ns("ann_edit_save"), "Save and preview", class = "btn-primary")))
}
