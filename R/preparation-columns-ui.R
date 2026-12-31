preparation_columns_ui <- function(ns) {
  shiny::tagList(
    shiny::conditionalPanel("input.value_type === 'match_table'", ns = ns, match_editor_ui(ns)),
    shiny::conditionalPanel("input.value_type === 'select_variables'", ns = ns,
      shiny::selectInput(ns("columns_mode"), "Choose variables to retain",
        c("Keep selected" = "keep", "Drop selected" = "drop", "Drop everything unnecessary" = "necessary"), selected = "drop"),
      shiny::conditionalPanel("input.columns_mode !== 'necessary'", ns = ns,
        shiny::selectizeInput(ns("columns_selected"), "Optional variables", character(), multiple = TRUE)),
      shiny::uiOutput(ns("columns_required")),
      shiny::tags$p(class = "llw-prepare-hint", "Required columns stay at this step. If a later step needs a removed variable, saving or reordering will explain what must be kept. Source data and source metadata remain available.")),
    shiny::conditionalPanel("input.value_type === 'add_photoperiod'", ns = ns,
      shiny::selectInput(ns("photo_add_method"), "Where are the observations recorded?",
        c("Use metadata coordinates" = "metadata", "Metadata, with a fallback location" = "fallback", "One location for all observations" = "manual")),
      shiny::conditionalPanel("input.photo_add_method !== 'metadata'", ns = ns,
        shiny::div(class = "llw-prepare-field-pair",
          shiny::numericInput(ns("photo_add_latitude"), "Latitude", NA_real_, min = -90, max = 90),
          shiny::numericInput(ns("photo_add_longitude"), "Longitude", NA_real_, min = -180, max = 180))),
      shiny::selectInput(ns("photo_add_solar"), "Twilight boundary", c("Civil \u00b7 6\u00b0" = 6, "Nautical \u00b7 12\u00b0" = 12, "Astronomical \u00b7 18\u00b0" = 18, "Horizon \u00b7 0\u00b0" = 0), selected = 6),
      shiny::textInput(ns("photo_add_prefix"), "Column prefix (optional)", ""),
      shiny::uiOutput(ns("photo_add_plan")),
      shiny::tags$p(class = "llw-prepare-hint", "Adds dawn, dusk, photoperiod length and day/night state. Coordinates are matched by source and recording identity. Missing or conflicting locations need an explicit fallback.")),
    shiny::conditionalPanel("input.value_type === 'add_metadata'", ns = ns,
      shiny::selectizeInput(ns("metadata_field"), "Find a metadata field", character(),
        options = list(placeholder = "Search field, source, table or example\u2026", plugins = list("clear_button"))),
      shiny::selectInput(ns("metadata_layer"), "Metadata values", c("Effective (including edits)" = "effective", "Original source" = "source")),
      shiny::textInput(ns("metadata_output"), "New variable name", "", updateOn = "blur"),
      shiny::uiOutput(ns("metadata_plan")),
      shiny::tags$p(class = "llw-prepare-hint", "Adds one value per observation using its recorded identity. Unmatched observations keep NA; duplicate metadata matches must be resolved first."))
  )
}

preparation_metadata_choices <- function(metadata) {
  fields <- metadata$fields
  data.frame(value = names(fields), label = vapply(fields, function(x) {
    values <- utils::head(unique(as.character(x$value[!is.na(x$value)])), 2L)
    paste(x$source, x$table, x$label, if (length(values)) paste0("[", paste(values, collapse = ", "), "]") else "[no matched values]", sep = " \u00b7 ")
  }, ""), search = vapply(fields, function(x) x$search, ""), stringsAsFactors = FALSE)
}

preparation_update_metadata_choices <- function(session, inputId, choices, selected) {
  if (is.null(choices)) return(shiny::updateSelectInput(session, inputId, selected = selected))
  shiny::updateSelectizeInput(session, inputId, choices = choices, selected = selected,
    server = TRUE, options = list(labelField = "label", valueField = "value",
      searchField = c("label", "search"), searchConjunction = "and"))
}
