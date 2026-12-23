grouping_dependency <- function() htmltools::htmlDependency(
  "lightlogweb-grouping", "0.1.0", src = c(file = lightlogweb_asset_dir()),
  stylesheet = "css/grouping.css")

grouping_chain_ui <- function(ns, keys, counts, settings_ns = NULL) {
  if (!length(keys)) return(shiny::tags$p("No grouping keys. All retained observations are pooled."))
  labels <- lapply(keys, function(key) shiny::tagList(
    shiny::tags$strong(grouping_keys()[[key]]),
    if (!is.na(counts[[key]])) shiny::tags$small(paste(counts[[key]], "distinct known values"))))
  # Reuse the M8 sortable component, including its grip, stable ranks and
  # installed sortable callbacks. Trash buttons belong inside each direct row.
  ui <- preparation_recipe_choices_ui(ns, labels, keys, selected = keys[[1L]])
  query <- htmltools::tagQuery(shiny::div(class = "llw-prepare-recipe-choices", ui))
  query$find(".control-label")$remove()
  query$find(".llw-prepare-hint")$each(function(tag, i)
    tag$children <- list("Drag the grip to reorder grouping keys."))
  query$find(".radio > label > input")$remove()
  query$find(".shiny-input-radiogroup")$each(function(tag, i) {
    tag$attribs$class <- paste("llw-group-key-list", if (!is.null(settings_ns)) "llw-group-key-cards")
    tag$attribs$role <- "group"
    tag$attribs[["aria-label"]] <- "Grouping keys"
    tag$attribs[["aria-labelledby"]] <- NULL
  })
  query$find(".radio > label")$each(function(tag, i) {
    tag$name <- "div"
    tag$attribs$class <- "llw-group-key-label"
  })
  query$find(".radio")$each(function(tag, i) {
    key <- keys[[i]]
    label <- paste("Remove", grouping_keys()[[key]], "grouping key")
    if (!is.null(settings_ns)) {
      tag$children <- c(tag$children, list(shiny::div(class = "llw-group-key-tools",
        grouping_info_button(key),
        if (key %in% grouping_configured_keys()) shiny::conditionalPanel(
          "input.grouping_action !== 'remove'", ns = settings_ns,
          grouping_settings_button(settings_ns, key, unname(grouping_keys()[key]))))))
    }
    tag$children <- c(tag$children, list(shiny::actionButton(
      ns(paste0("remove_", keys[[i]])), NULL, icon = shiny::icon("trash-can"),
      class = "btn-sm llw-group-delete", title = label, `aria-label` = label)))
    if (!is.null(settings_ns)) tag$children <- c(tag$children,
      list(shiny::uiOutput(settings_ns(paste0("grouping_summary_", key)))))
  })
  query$allTags()
}

grouping_editor_actions_ui <- function(ns, dirty) {
  actions <- htmltools::tagQuery(preparation_editor_actions_ui(ns))
  save <- actions$find(paste0("#", ns("save_step")))$selectedTags()[[1L]]
  save$children <- list(shiny::icon("pen"), "Save changes and preview")
  save$attribs$disabled <- if (dirty) NULL else "disabled"
  discard <- actions$reset()$find(paste0("#", ns("new_step")))$selectedTags()[[1L]]
  discard$children <- list("Discard changes")
  discard$attribs$disabled <- if (dirty) NULL else "disabled"
  shiny::div(class = "llw-group-editor-actions", save, discard)
}

grouping_path <- function(spec) if (length(spec$keys))
  paste(unname(grouping_keys(legacy = TRUE)[spec$keys]), collapse = " \u2192 ") else "All observations pooled"

grouping_number <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

grouping_summary_ui <- function(result, title) {
  marginal <- result$marginal
  shiny::div(class = "llw-group-summary",
    shiny::div(class = "llw-group-summary-title", shiny::tags$strong(title),
      shiny::tags$strong(paste(grouping_number(result$groups), if (result$groups == 1L) "group" else "groups"))),
    shiny::tags$p(grouping_path(result$spec)),
    if (isTRUE(result$spec$other$category$include_unused)) shiny::tags$p(
      paste(grouping_number(result$observed_groups), "observed groups \u00b7", grouping_number(result$empty_groups), "empty groups")),
    if (nrow(marginal)) shiny::tags$p(paste(paste0(
      unname(grouping_keys()[marginal$key]), ": ", marginal$distinct,
      ifelse(marginal$missing_rows > 0L, " + missing", "")), collapse = " \u00b7 ")),
    if (nrow(result$hierarchy)) shiny::tags$p(class = "llw-group-muted",
      paste("Observed combinations at each level:", paste(result$hierarchy$observed %||% result$hierarchy$groups, collapse = " \u2192 "))),
    if (!is.null(result$category_counts)) shiny::tags$p(class = "llw-group-muted",
      paste(paste0(result$category_counts$column, ": ", result$category_counts$observed,
        " observed values", ifelse(result$category_counts$missing > 0L, " + missing", "")), collapse = " \u00b7 ")),
    shiny::tags$p(class = "llw-group-muted", if (length(result$sizes))
      paste0("Rows per group: ", grouping_number(min(result$sizes)), "\u2013",
        grouping_number(max(result$sizes)), "; median ", grouping_number(stats::median(result$sizes)), ".")
      else "No observations remain. There are no observed groups."),
    if (isTRUE(result$empty_groups > 0L)) shiny::tags$p(class = "llw-group-muted",
      "Row-count summaries include empty groups with zero rows. No observations or measurement values are added."),
    shiny::tags$p(class = "llw-group-muted", paste("Calendar timezone:", result$timezone)),
    lapply(c(result$temporal_notes, result$other_notes), function(note) shiny::tags$p(class = "llw-group-muted", note)),
    if (isTRUE(result$unknown_solar_rows > 0L)) shiny::div(class = "llw-group-notice", role = "note",
      paste(result$unknown_solar_rows, "rows have Unknown solar period because dawn/dusk boundaries are unavailable. They remain in explicit groups.")))
}

grouping_table_ui <- function(data, caption = NULL) {
  shiny::div(class = "llw-group-table", tabindex = "0", role = "region", `aria-label` = caption %||% "Grouping table",
    shiny::tags$table(class = "table table-sm",
      if (!is.null(caption)) shiny::tags$caption(caption),
      shiny::tags$thead(shiny::tags$tr(lapply(names(data), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(data)), function(i)
        shiny::tags$tr(lapply(data, function(x) shiny::tags$td(
          if (is.na(x[[i]])) "(missing)" else as.character(x[[i]]))))))))
}

grouping_details_ui <- function(result) {
  keys <- result$group_keys
  names(keys) <- if (length(result$spec$keys)) unname(grouping_keys()[result$spec$keys]) else "Group"
  keys$Rows <- result$sizes
  days <- result$participant_days
  names(days) <- c("Participant", "Recorded dates")
  shiny::tagList(
    shiny::tags$p(shiny::tags$strong(paste(grouping_number(result$rows), "rows retained"))),
    shiny::tags$p(paste(result$participants, "known participants,", result$dates,
      "distinct calendar dates and", result$n_participant_days, "participant-days.")),
    if (result$rows && !all(is.na(result$date_range)))
      shiny::tags$p(paste("Date range:", paste(result$date_range, collapse = " to "))),
    if (result$missing_participant_rows || result$missing_timestamp_rows)
      shiny::div(class = "llw-group-notice", role = "note",
        paste("Rows without participant identity:", result$missing_participant_rows,
          "; without a timestamp:", result$missing_timestamp_rows, ". Missing keys form explicit groups.",
          "Unknown identities may belong to different people; their rows are pooled within the other selected keys.",
          "Participant-day counts require both known identity and date.")),
    shiny::div(class = "llw-group-notice", result$coverage_note),
    grouping_table_ui(utils::head(keys, 20L), paste("First", min(20L, nrow(keys)),
      if (isTRUE(result$empty_groups > 0L)) "groups (including empty groups)" else "observed groups")),
    shiny::tags$details(shiny::tags$summary("Participant days and missing measurements"),
      grouping_table_ui(days, "Shared calendar dates count once in the date total."),
      grouping_table_ui(data.frame(Variable = names(result$missing_values),
        `Missing rows` = unname(result$missing_values), check.names = FALSE),
        "Missing values in numeric columns are retained. No measurement average is calculated.")))
}

grouping_prepare_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$main(class = "llw-group llw-prepare", grouping_dependency(),
    shiny::tags$h1("Group observations"),
    shiny::tags$p("The final grouping supplies the metric groups. All keys, including Participant, are optional."),
    shiny::uiOutput(ns("recipe_bar")),
    shiny::div(role = "status", `aria-live` = "polite", shiny::textOutput(ns("notice"))),
    shiny::div(class = "llw-group-workspace",
      shiny::div(class = "llw-group-editor", shiny::tags$h2("Grouping keys"),
        shiny::uiOutput(ns("chain")), shiny::uiOutput(ns("add_controls")),
        shiny::tags$p(class = "llw-group-muted", "Key order changes nesting, not group membership. Removing a key combines units without averaging observations."),
        shiny::uiOutput(ns("editor_actions"))),
      shiny::div(shiny::uiOutput(ns("preview_heading")), shiny::uiOutput(ns("preview")))))
}

grouping_overview_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$main(class = "llw-group",
    grouping_dependency(),
    shiny::tags$header(class = "llw-group-head",
      shiny::tags$h1("Your groups at a glance"),
      shiny::conditionalPanel("output.available !== 'no'", ns = ns,
        shiny::actionButton(ns("go_prepare"), "Edit grouping step in Prepare", class = "btn-primary llw-group-prepare-link"))),
    shiny::tags$p("Metrics use the applied grouping from Prepare. Plot defaults arrange those observations for display."),
    shiny::conditionalPanel("output.available === 'no'", ns = ns,
      shiny::tags$p(role = "status", "Select a dataset in the session library to review its groups.")),
    shiny::conditionalPanel("output.available === 'legacy'", ns = ns,
      shiny::tags$div(class = "llw-group-notice", role = "status",
        shiny::tags$strong("Legacy grouping"),
        shiny::tags$p("This recipe retains its source grouping. Add and apply a grouping step in Prepare to define the metric groups and plot defaults here."))),
    shiny::conditionalPanel("output.available === 'yes'", ns = ns,
    shiny::div(class = "llw-group-workspace",
      shiny::div(class = "llw-group-editor", shiny::tags$h2("Default for plotting"),
        shiny::uiOutput(ns("plot_controls")), shiny::uiOutput(ns("plot_actions")),
        shiny::tags$p(class = "llw-group-muted", "Plot defaults do not change the main grouping or prepared observations.")),
      shiny::div(shiny::uiOutput(ns("overview"))))))
}
