dashboard_value_box <- function(
  title,
  value,
  icon_name,
  explanation,
  tone = c("neutral", "success", "warning"),
  outcome = NULL,
  control = NULL
) {
  tone <- match.arg(tone)
  if (!is.null(outcome)) {
    if (
      !is.character(outcome) ||
        length(outcome) != 1L ||
        is.na(outcome) ||
        !nzchar(outcome)
    ) {
      abort_llw(
        "`outcome` must be `NULL` or one non-empty string.",
        type = "validation"
      )
    }
  }
  box <- tags$div(
    class = paste(
      "llw-dashboard-value-box",
      paste0("llw-dashboard-value-box--", tone)
    ),
    tooltip2(
      tags$div(
        class = "llw-dashboard-value-box__icon",
        role = "button",
        tabindex = "0",
        `aria-label` = paste("About", title),
        icon(icon_name)
      ),
      explanation,
      placement = "bottom"
    ),
    tags$div(
      class = "llw-dashboard-value-box__body",
      tags$div(
        class = "llw-dashboard-value-box__title-row",
        tags$div(class = "llw-dashboard-value-box__title", title),
        control
      ),
      tags$div(
        class = "llw-dashboard-value-box__value-row",
        tags$div(class = "llw-dashboard-value-box__value", value),
        if (!is.null(outcome)) {
          tags$span(
            class = "llw-dashboard-value-box__outcome",
            outcome
          )
        }
      )
    )
  )
  box
}

dashboard_quality_tone <- function(value) {
  if (
    is.numeric(value) &&
      length(value) == 1L &&
      !is.na(value) &&
      is.finite(value) &&
      value == 0
  ) {
    "success"
  } else {
    "warning"
  }
}

dashboard_page_select_renderers <- function() {
  page_icon <- paste0(
    '<span class="llw-dashboard-page-option__icon" aria-hidden="true">',
    '<svg viewBox="0 0 16 16" fill="none" focusable="false">',
    '<path d="M3.5 1.5h5.25l3.75 3.75V14.5h-9z"/>',
    '<path d="M8.75 1.5v3.75h3.75"/>',
    '<path d="M5.75 8h4.5M5.75 10.5h4.5"/>',
    "</svg>",
    "</span>"
  )
  renderer <- function(css_class) {
    paste0(
      "function(item, escape) {",
      "var label = item.label == null ? ",
      "(item.text == null ? item.value : item.text) : item.label;",
      "return '<div class=\"llw-dashboard-page-option ",
      css_class,
      "\">",
      page_icon,
      "<span class=\"llw-dashboard-page-option__label\">' + ",
      "escape(label) + '</span></div>';",
      "}"
    )
  }
  I(paste0(
    "{option:",
    renderer("llw-dashboard-page-option--dropdown"),
    ",item:",
    renderer("llw-dashboard-page-option--selected"),
    "}"
  ))
}

dashboard_page_select_input <- function(
  input_id,
  label,
  choices,
  selected,
  width = "100%"
) {
  selectizeInput(
    input_id,
    label = label,
    choices = choices,
    selected = selected,
    width = width,
    options = list(
      dropdownParent = "body",
      render = dashboard_page_select_renderers()
    )
  )
}

dashboard_metadata_value_text <- function(value) {
  if (is.null(value) || length(value) == 0L) return("---")
  if (inherits(value, "POSIXct")) {
    return(format(value, tz = lubridate::tz(value), usetz = TRUE))
  }
  if (inherits(value, "Date")) return(format(value, "%Y-%m-%d"))
  if (is.factor(value)) value <- as.character(value)
  if (is.logical(value)) {
    return(ifelse(is.na(value), "---", ifelse(value, "TRUE", "FALSE")))
  }
  if (is.numeric(value)) {
    return(ifelse(
      is.na(value),
      "---",
      format(value, digits = 15L, scientific = FALSE, trim = TRUE)
    ))
  }
  value <- as.character(value)
  value[is.na(value) | !nzchar(value)] <- "---"
  value
}

dashboard_metadata_table_ui <- function(data, max_rows = 10L) {
  if (!is.data.frame(data)) {
    abort_llw(
      "Metadata table display requires a data frame.",
      type = "validation"
    )
  }
  max_rows <- as.integer(max_rows)
  shown <- utils::head(data, max_rows)
  shown[] <- lapply(shown, function(value) {
    if (is.list(value) && !is.data.frame(value)) {
      vapply(
        value,
        function(item) {
          paste(dashboard_metadata_value_text(item), collapse = ", ")
        },
        character(1)
      )
    } else {
      dashboard_metadata_value_text(value)
    }
  })
  header <- tags$tr(lapply(names(shown), tags$th))
  body <- if (nrow(shown) == 0L) {
    tags$tr(tags$td(colspan = max(1L, ncol(shown)), "No rows recorded"))
  } else {
    lapply(seq_len(nrow(shown)), function(index) {
      cells <- unname(as.list(shown[index, , drop = FALSE]))
      tags$tr(lapply(cells, tags$td))
    })
  }
  tags$div(
    class = "table-responsive llw-dashboard-appended-metadata-table",
    tags$table(
      class = "table table-striped table-sm mb-0",
      tags$thead(header),
      tags$tbody(body)
    )
  )
}

dashboard_metadata_value_ui <- function(value, depth = 0L) {
  if (is.data.frame(value)) {
    return(tagList(
      tags$p(
        class = "llw-secondary small mb-2",
        paste0(
          format(nrow(value), big.mark = ","),
          " row(s) x ",
          format(ncol(value), big.mark = ","),
          " column(s). The complete table remains stored; up to 10 rows are shown."
        )
      ),
      dashboard_metadata_table_ui(value)
    ))
  }
  if (is.list(value)) {
    labels <- names(value)
    if (is.null(labels)) labels <- paste0("Item ", seq_along(value))
    if (length(value) == 0L) {
      return(tags$p(class = "llw-secondary small mb-0", "No values recorded"))
    }
    if (depth >= 3L) {
      return(tags$pre(
        class = "llw-dashboard-metadata-code mb-0",
        paste(
          utils::capture.output(utils::str(value, give.attr = FALSE)),
          collapse = "\n"
        )
      ))
    }
    return(tags$div(
      class = "llw-dashboard-appended-metadata-tree",
      lapply(seq_along(value), function(index) {
        tags$details(
          class = "llw-dashboard-appended-metadata-item",
          tags$summary(labels[[index]]),
          tags$div(
            class = "llw-dashboard-appended-metadata-item__body",
            dashboard_metadata_value_ui(value[[index]], depth + 1L)
          )
        )
      })
    ))
  }
  text <- dashboard_metadata_value_text(value)
  shown <- utils::head(text, 50L)
  tagList(
    tags$p(
      class = "llw-dashboard-metadata-values mb-0",
      paste(shown, collapse = ", ")
    ),
    if (length(text) > length(shown)) {
      tags$p(
        class = "llw-secondary small mb-0",
        paste(
          format(length(text), big.mark = ","),
          "values remain stored; the first",
          length(shown),
          "are shown."
        )
      )
    }
  )
}

dashboard_appended_source_metadata_ui <- function(
  inventory,
  heading_id = "llw_appended_sources_heading"
) {
  if (is.null(inventory)) return(NULL)
  if (!inherits(inventory, "llw_dashboard_append_sources")) {
    abort_llw(
      "Appended source metadata inventory is invalid.",
      type = "validation"
    )
  }
  if (
    !is.character(heading_id) ||
      length(heading_id) != 1L ||
      is.na(heading_id) ||
      !nzchar(heading_id)
  ) {
    abort_llw("`heading_id` must be one non-empty string.", type = "validation")
  }
  tags$section(
    class = "llw-dashboard-appended-sources",
    `aria-labelledby` = heading_id,
    tags$div(
      class = "llw-dashboard-appended-sources__heading",
      tags$h2(
        id = heading_id,
        class = "h5 mb-1",
        "Preserved source metadata and row lineage"
      ),
      tags$p(
        class = "llw-secondary small mb-0",
        paste(
          "Each source namespace is retained exactly under",
          "factual_metadata$source_metadata[[source_dataset_id]].",
          "Rows point back through llw_source_dataset_id and llw_source_row.",
          "No metadata values are flattened, reconciled, deduplicated, or inferred."
        )
      )
    ),
    dashboard_metadata_table_ui(inventory$overview, max_rows = 50L),
    tags$div(
      class = "llw-dashboard-appended-source-details",
      lapply(inventory$sources, function(source) {
        namespaces <- source$metadata_namespaces
        tags$details(
          class = "llw-dashboard-appended-source",
          tags$summary(
            paste0(source$display_name, " (", source$dataset_id, ")")
          ),
          tags$div(
            class = "llw-dashboard-appended-source__body",
            tags$dl(
              class = "llw-dashboard-appended-source__facts",
              tags$div(
                tags$dt("Stable source dataset ID"),
                tags$dd(source$dataset_id)
              ),
              tags$div(
                tags$dt("Rows in appended table"),
                tags$dd(format(source$row_count, big.mark = ","))
              ),
              tags$div(
                tags$dt("Source-row cross-reference"),
                tags$dd(paste0(
                  "llw_source_dataset_id = ",
                  source$dataset_id,
                  "; llw_source_row ",
                  source$source_row_min,
                  "-",
                  source$source_row_max
                ))
              ),
              tags$div(
                tags$dt("Source checksum"),
                tags$dd(source$raw_checksum)
              ),
              tags$div(
                tags$dt("Original source files"),
                tags$dd(dashboard_format_available(
                  source$source_files,
                  "No source filename supplied"
                ))
              ),
              tags$div(
                tags$dt("Source time zone"),
                tags$dd(dashboard_format_available(
                  source$source_timezone,
                  "Not supplied"
                ))
              )
            ),
            tags$details(
              class = "llw-dashboard-appended-source__metadata",
              tags$summary(paste0(
                "Preserved factual metadata (",
                length(namespaces),
                " namespace(s))"
              )),
              tags$div(
                class = "llw-dashboard-appended-source__metadata-body",
                if (length(namespaces) == 0L) {
                  tags$p(
                    class = "llw-secondary small mb-0",
                    "This source recorded no factual metadata namespaces."
                  )
                } else {
                  lapply(namespaces, function(namespace) {
                    tags$details(
                      class = "llw-dashboard-appended-metadata-namespace",
                      tags$summary(namespace),
                      tags$div(
                        class = "llw-dashboard-appended-metadata-namespace__body",
                        dashboard_metadata_value_ui(
                          source$factual_metadata[[namespace]]
                        )
                      )
                    )
                  })
                }
              )
            ),
            tags$details(
              class = "llw-dashboard-appended-source__provenance",
              tags$summary("Exact source manifest and provenance"),
              tags$div(
                class = "llw-dashboard-appended-source__provenance-body",
                dashboard_metadata_value_ui(list(
                  source_manifest = source$source_manifest,
                  provenance = source$provenance,
                  append_mapping = source$mapping
                ))
              )
            )
          )
        )
      })
    )
  )
}

datasetDashboardUI <- function(id, start = "explore") {
  ns <- NS(id)
  defaults <- dashboard_view_defaults()
  limits <- dashboard_plot_limits()

  tagList(
    tags$header(
      class = "llw-view-header",
      uiOutput(ns("dataset_name")),
      tags$details(
        class = "llw-preview-guide",
        tags$summary(class = "llw-preview-help", "About the preview"),
        tags$p(
          "Explore source or pre-processed measurements without changing the stored dataset.",
          "The plot identifies its scale and any reduction used for display."
        )
      )
    ),
    uiOutput(ns("dashboard_error")),
    uiOutput(ns("dashboard_switch_status")),
    uiOutput(ns("channel_scope")),
    layout_column_wrap(
      fill = FALSE,
      width = "15rem",
      gap = "0.75rem",
      class = "llw-dashboard-value-grid",
      htmltools::tagAppendAttributes(
        dashboard_value_box(
          "Measurement",
          selectizeInput(
            ns("focus_variable"),
            label = NULL,
            choices = NULL,
            multiple = FALSE,
            options = list(placeholder = "Choose a numeric measurement")
          ),
          "bullseye",
          paste(
            "The selected metric drives missingness, coverage, the plot, and",
            "compact table columns. Its recorded unit remains visible in",
            "the plot and data views."
          )
        ),
        class = paste(
          "llw-dashboard-value-box--focus",
          "llw-dashboard-value-slot",
          "llw-dashboard-value-slot--focus"
        )
      ),
      uiOutput(
        ns("summary_participants"),
        class = paste(
          "llw-dashboard-value-slot",
          "llw-dashboard-value-slot--participants"
        )
      ),
      uiOutput(
        ns("summary_date_span"),
        class = paste(
          "llw-dashboard-value-slot",
          "llw-dashboard-value-slot--date"
        )
      ),
      uiOutput(
        ns("summary_sampling"),
        class = paste(
          "llw-dashboard-value-slot",
          "llw-dashboard-value-slot--sampling"
        )
      ),
      uiOutput(
        ns("summary_missingness"),
        class = paste(
          "llw-dashboard-value-slot",
          "llw-dashboard-value-slot--missingness"
        )
      )
    ),
    htmltools::tagAppendAttributes(
      navset_card_pill(
        id = ns("dashboard_tabs"),
        selected = start,
        nav_panel(
          title = "Explore",
          value = "explore",
          tags$div(
            class = "llw-explorer-workbench",
            htmltools::tagAppendAttributes(
              layout_sidebar(
                sidebar = sidebar(
                  title = NULL,
                  width = 300,
                  padding = 0,
                  gap = 0,
                  class = "llw-explorer-sidebar",
                  tags$div(
                    class = "llw-explorer-sidebar__header",
                    tags$div(
                      class = "llw-explorer-sidebar__title",
                      tags$span(
                        class = "llw-explorer-sidebar__eyebrow",
                        icon("sliders"),
                        "Explorer"
                      ),
                      tags$h2(class = "h5 mb-0", "View controls")
                    ),
                    uiOutput(ns("view_recommendation"))
                  ),
                  tags$section(
                    class = paste(
                      "llw-explorer-control-group",
                      "llw-explorer-control-group--display"
                    ),
                    `aria-label` = "Display controls",
                    htmltools::tagAppendAttributes(
                      radioButtons(
                        ns("view_mode"),
                        "View",
                        choiceNames = list(
                          tags$span(
                            class = "llw-dashboard-view-mode__option",
                            `data-view-mode` = "auto",
                            title = "Choose the view from the focus-metric span",
                            icon("wand-magic-sparkles"),
                            tags$span("Auto")
                          ),
                          tags$span(
                            class = "llw-dashboard-view-mode__option",
                            `data-view-mode` = "detailed",
                            title = "Always show the detailed timeline",
                            icon("chart-line"),
                            tags$span("Timeline")
                          ),
                          tags$span(
                            class = "llw-dashboard-view-mode__option",
                            `data-view-mode` = "availability",
                            `aria-label` = "Coverage overview",
                            title = "Always show the focus-coverage overview",
                            icon("circle-half-stroke"),
                            tags$span("Coverage")
                          )
                        ),
                        choiceValues = c("auto", "detailed", "availability"),
                        selected = defaults$view_mode,
                        inline = TRUE
                      ),
                      class = "llw-dashboard-view-mode"
                    ),
                    tags$div(
                      class = "llw-explorer-display-options",
                      uiOutput(ns("scale_control")),
                      uiOutput(ns("y_range_control"))
                    )
                  ),
                  tags$section(
                    class = paste(
                      "llw-explorer-control-group",
                      "llw-explorer-control-group--data"
                    ),
                    `aria-label` = "Data controls",
                    selectInput(
                      ns("data_stage"),
                      "Data stage",
                      choices = c(
                        `Pre-processed` = "preprocessed",
                        Source = "source"
                      ),
                      selected = "preprocessed",
                      selectize = FALSE
                    )
                  ),
                  tags$section(
                    class = paste(
                      "llw-explorer-control-group",
                      "llw-explorer-control-group--time"
                    ),
                    `aria-label` = "Time controls",
                    tags$div(
                      class = "llw-explorer-time-reference",
                      bslib::popover(
                        tags$button(
                          type = "button",
                          class = paste(
                            "btn btn-sm btn-link",
                            "llw-explorer-info-trigger"
                          ),
                          title = "Explain time scope and page navigation",
                          `aria-label` = "Explain time scope and page navigation",
                          icon("circle-info")
                        ),
                        title = "Time scope and navigation",
                        placement = "right",
                        tags$div(
                          class = "llw-explorer-time-help",
                          uiOutput(ns("time_basis_context")),
                          tags$p(
                            class = "llw-secondary small mb-0",
                            paste(
                              "Participant pages move up/down.",
                              "Time pages move left/right.",
                              "Automatic view uses each participant's available",
                              "focus-metric duration."
                            )
                          )
                        )
                      ),
                      selectInput(
                        ns("time_basis"),
                        "Time reference",
                        choices = c(
                          `Own recording dates` = "participant",
                          `Shared calendar dates` = "calendar",
                          `Days from first measurement` = "elapsed",
                          `Day of week (calendar weeks)` = "week"
                        ),
                        selected = defaults$time_basis,
                        selectize = FALSE
                      )
                    ),
                    uiOutput(ns("date_window_ui")),
                    tags$div(
                      class = "llw-explorer-time-actions",
                      tags$label(
                        class = paste(
                          "control-label",
                          "llw-explorer-time-actions__label"
                        ),
                        `for` = ns("days_per_page"),
                        "Max. days per time page"
                      ),
                      selectInput(
                        ns("days_per_page"),
                        NULL,
                        choices = c(
                          `1 day` = "1",
                          `3 days` = "3",
                          `7 days` = "7",
                          `14 days` = "14",
                          `30 days` = "30",
                          `90 days` = "90",
                          `1 year` = "365"
                        ),
                        selected = as.character(defaults$days_per_page),
                        selectize = FALSE
                      ),
                      actionButton(
                        ns("fit_time_scope"),
                        tags$span(
                          class = "llw-explorer-fit-time__label",
                          "Fit window"
                        ),
                        icon = icon("expand"),
                        title = "Fit the time window to the selected participants",
                        `aria-label` = paste(
                          "Fit the time window to the selected participants"
                        ),
                        class = paste(
                          "btn-outline-secondary",
                          "llw-explorer-fit-time"
                        )
                      )
                    )
                  ),
                  tags$section(
                    class = paste(
                      "llw-explorer-control-group",
                      "llw-explorer-control-group--participants"
                    ),
                    `aria-label` = "Participant controls",
                    tags$div(
                      class = "llw-dashboard-participant-control",
                      conditionalPanel(
                        condition = "!input.show_all_participants",
                        ns = ns,
                        selectizeInput(
                          ns("participants"),
                          "Participant IDs",
                          choices = NULL,
                          multiple = TRUE,
                          options = list(
                            placeholder = "Choose participant IDs",
                            closeAfterSelect = TRUE
                          )
                        )
                      ),
                      conditionalPanel(
                        condition = "input.show_all_participants",
                        ns = ns,
                        uiOutput(ns("show_all_warning"))
                      )
                    ),
                    tags$div(
                      class = "llw-explorer-participant-options",
                      htmltools::tagAppendAttributes(
                        checkboxInput(
                          ns("show_all_participants"),
                          tagList(
                            tags$span(
                              class = "visually-hidden",
                              "Plot all participants"
                            ),
                            tags$span(
                              class = "llw-explorer-show-all__label",
                              "Plot all"
                            )
                          ),
                          value = FALSE
                        ),
                        class = paste(
                          "llw-dashboard-checkbox",
                          "llw-explorer-show-all"
                        )
                      ),
                      tags$div(
                        class = "llw-dashboard-participants-per-page",
                        tags$label(
                          class = "control-label",
                          `for` = ns("participants_per_page"),
                          "Max. participants per page"
                        ),
                        tags$div(
                          class = paste(
                            "llw-dashboard-participants-per-page-control"
                          ),
                          selectInput(
                            ns("participants_per_page"),
                            label = NULL,
                            choices = c(
                              `1 participant` = "1",
                              `2 participants` = "2",
                              `4 participants` = "4",
                              `6 participants` = "6",
                              `8 participants` = "8",
                              `12 participants` = "12"
                            ),
                            selected = as.character(limits$facets_per_page),
                            selectize = FALSE
                          )
                        )
                      )
                    )
                  ),
                  uiOutput(
                    ns("participant_pagination"),
                    class = "llw-explorer-participant-pagination"
                  )
                ),
                tags$section(
                  class = "llw-explorer-canvas",
                  `aria-labelledby` = ns("explorer_heading"),
                  tags$header(
                    class = "llw-explorer-canvas__header",
                    tags$div(
                      class = "llw-dashboard-heading-group",
                      tags$h2(
                        id = ns("explorer_heading"),
                        class = "h5 mb-1",
                        "Focus metric over time"
                      ),
                      uiOutput(ns("explore_context"))
                    ),
                    tags$div(
                      class = "llw-explorer-canvas__status",
                      uiOutput(ns("log_omission_badge"))
                    )
                  ),
                  tags$div(
                    class = "llw-explorer-canvas__body",
                    tags$div(
                      class = "llw-plot-stage",
                      tags$nav(
                        class = paste(
                          "llw-participant-rail",
                          "llw-participant-rail--vertical"
                        ),
                        `aria-label` = "Participant pages",
                        uiOutput(
                          ns("participant_previous_control"),
                          class = paste(
                            "llw-participant-rail__slot",
                            "llw-participant-rail--previous"
                          )
                        ),
                        uiOutput(
                          ns("participant_next_control"),
                          class = paste(
                            "llw-participant-rail__slot",
                            "llw-participant-rail--next"
                          )
                        )
                      ),
                      tags$div(
                        class = "llw-dashboard-plot",
                        role = "region",
                        `aria-label` = paste(
                          "Dataset coverage and measurement preview"
                        ),
                        tabindex = "0",
                        plotOutput(ns("dashboard_plot"), height = "auto")
                      )
                    )
                  ),
                  tags$footer(
                    class = "llw-explorer-pager-strip",
                    tags$nav(
                      class = "llw-explorer-pager",
                      `aria-label` = "Time and page navigation",
                      uiOutput(ns("facet_pagination"))
                    )
                  )
                ),
                border = FALSE,
                border_radius = FALSE
              ),
              class = paste(
                "llw-dashboard-layout",
                "llw-explorer-workbench__layout"
              )
            )
          )
        ),
        nav_panel(
          title = "Quality & coverage",
          value = "quality",
          tags$div(
            class = "cov-panel",
            `data-prefix` = ns(""),
            tagList(uiOutput(ns("rank_panel")), uiOutput(ns("coverage_finder"))),
            uiOutput(ns("daily_policy")),
            tags$details(
              class = "cov-evidence",
              tags$summary("How to read these counts"),
              uiOutput(ns("coverage_counts")),
              tags$p(
                "Days use the actual hours between local midnights. The percentage counts usable timestamps once, including measured zeros. Expected slots include gaps and both day edges. Timing jitter alone adds no missing slots."
              ),
              tags$p(
                "The focus menu ranks missing values. Participants are ranked by internal gap slots, missing values, irregular intervals and duplicate rows, then by edge time. Intervals within each date show larger internal problems first. Counts can overlap."
              ),
              tags$p(
                "Short interruptions are marked with a minimum visible width. Use the times and counts for precision. A gap does not establish non-wear or sleep."
              )
            )
          ),
          tags$details(
            class = "cov-evidence cov-tables",
            tags$summary(
              "All checks, variable inventory, related metadata and daily table"
            ),
            layout_column_wrap(
              fill = FALSE,
              width = "15rem",
              gap = "0.75rem",
              class = "llw-dashboard-value-grid",
              uiOutput(ns("quality_explicit_missing")),
              uiOutput(ns("quality_implicit_gaps")),
              uiOutput(ns("quality_irregular")),
              uiOutput(ns("quality_dst"))
            ),
            uiOutput(ns("quality_note")),
            card(
              class = paste(
                "llw-dashboard-inventory-card",
                "llw-dashboard-auto-height-card"
              ),
              fill = FALSE,
              full_screen = TRUE,
              card_header(tags$div(
                class = "llw-dashboard-heading-group",
                tags$h2(class = "h5 mb-1", "Pre-processed variable inventory"),
                tags$p(
                  class = "llw-secondary small mb-0",
                  paste(
                    "Missing values and exact measured zeros stay separate.",
                    "Units remain explicit when they were not supplied."
                  )
                )
              )),
              tags$div(
                class = paste(
                  "llw-dashboard-flat-table-region",
                  "llw-dashboard-variable-inventory",
                  "llw-dashboard-auto-height-table"
                ),
                role = "region",
                `aria-label` = "Pre-processed variable inventory and missingness",
                tabindex = "0",
                DT::dataTableOutput(ns("variable_inventory"), fill = FALSE)
              ),
              uiOutput(ns("variable_inventory_metadata_action"))
            ),
            card(
              class = paste(
                "llw-dashboard-relationship-card",
                "llw-dashboard-auto-height-card"
              ),
              fill = FALSE,
              full_screen = TRUE,
              card_header(tags$div(
                class = "llw-dashboard-heading-group",
                tags$h2(class = "h5 mb-1", "Related metadata by file group"),
                tags$p(
                  class = "llw-secondary small mb-0",
                  paste(
                    "This disposable context table is derived with exported",
                    "glcdp relationship traversal. It does not modify source",
                    "or pre-processed measurements."
                  )
                )
              )),
              uiOutput(ns("relationship_context_note")),
              tags$div(
                class = paste(
                  "llw-dashboard-flat-table-region",
                  "llw-dashboard-relationship-table",
                  "llw-dashboard-auto-height-table"
                ),
                role = "region",
                `aria-label` = "Related metadata by file group",
                tabindex = "0",
                DT::dataTableOutput(
                  ns("relationship_context_table"),
                  fill = FALSE
                )
              )
            ),
            card(
              class = paste(
                "llw-dashboard-coverage-card",
                "llw-dashboard-auto-height-card"
              ),
              fill = FALSE,
              full_screen = TRUE,
              card_header(tags$div(
                class = "llw-dashboard-heading-group",
                tags$h2(class = "h5 mb-1", "Participant-day coverage"),
                tags$p(
                  class = "llw-secondary small mb-0",
                  paste(
                    "Coverage uses non-missing focus values, consecutive",
                    "dominant-epoch intervals, and full participant-local day",
                    "boundaries. Exact zero counts as observed; timing jitter",
                    "remains a separate diagnostic."
                  )
                )
              )),
              tags$div(
                class = paste(
                  "llw-dashboard-flat-table-region",
                  "llw-dashboard-coverage-table",
                  "llw-dashboard-auto-height-table"
                ),
                role = "region",
                `aria-label` = "Participant-day coverage table",
                tabindex = "0",
                DT::dataTableOutput(ns("coverage_table"), fill = FALSE)
              )
            )
          )
        ),
        nav_panel(
          title = "Pre-processed data",
          value = "prepared",
          tags$section(
            class = paste(
              "llw-dashboard-data-view",
              "llw-dashboard-data-view--preprocessed"
            ),
            `aria-labelledby` = ns("prepared_heading"),
            tags$div(
              class = "llw-dashboard-data-view__header",
              tags$div(
                tags$p(class = "llw-eyebrow", "Active analysis table"),
                tags$h2(
                  id = ns("prepared_heading"),
                  class = "h4 mb-1",
                  "Pre-processed data"
                ),
                tags$p(
                  class = "llw-secondary mb-0",
                  paste(
                    "This is the active result used by later analyses. Search,",
                    "sort, paginate, and choose a compact or full column view",
                    "without changing the data."
                  )
                )
              ),
              tags$div(
                class = "llw-dashboard-data-view__counts",
                tags$span("Rows"),
                textOutput(ns("prepared_rows"), inline = TRUE),
                tags$span("Revision"),
                textOutput(ns("revision"), inline = TRUE),
                tags$span("Time zone"),
                textOutput(ns("prepared_timezone"), inline = TRUE)
              )
            ),
            tags$div(
              class = "llw-dashboard-state-note",
              uiOutput(ns("prepared_state_note"))
            ),
            tags$div(
              class = paste(
                "llw-dashboard-table-mode",
                "llw-dashboard-table-toolbar"
              ),
              input_switch(
                ns("preprocessed_main_only"),
                "Main columns only",
                value = TRUE
              ),
              tags$span(
                class = "llw-secondary small",
                "Grouping / Id \u00b7 Datetime \u00b7 focus metric"
              ),
              uiOutput(ns("preprocessed_column_selector"))
            ),
            tags$div(
              class = paste(
                "llw-data-region llw-dashboard-wide-table",
                "llw-dashboard-auto-height-table"
              ),
              role = "region",
              `aria-label` = paste(
                "Pre-processed dataset table with server-side search, sorting,",
                "column visibility, and pagination"
              ),
              tabindex = "0",
              DT::dataTableOutput(ns("prepared_table"), fill = FALSE)
            ),
            layout_columns(
              col_widths = c(5, 7),
              class = "llw-dashboard-preprocessed-support",
              card(
                class = "llw-dashboard-preprocessed-state",
                full_screen = TRUE,
                card_header(tags$h2(
                  id = ns("preprocessed_state_heading"),
                  class = "h5 mb-0",
                  "Recipe & grouping state"
                )),
                tags$div(
                  class = paste(
                    "llw-dashboard-support-region",
                    "llw-dashboard-summary-table"
                  ),
                  role = "region",
                  `aria-labelledby` = ns("preprocessed_state_heading"),
                  tabindex = "0",
                  tableOutput(ns("state_table"))
                )
              ),
              card(
                class = "llw-dashboard-preprocessed-integrity",
                full_screen = TRUE,
                card_header(tags$div(
                  class = "llw-dashboard-heading-group",
                  tags$h2(
                    id = ns("preprocessed_integrity_heading"),
                    class = "h5 mb-1",
                    "Pre-processed integrity"
                  ),
                  tags$p(
                    class = "llw-secondary small mb-0",
                    paste(
                      "Checks the active result after recipe application.",
                      "These are not source import diagnostics."
                    )
                  )
                )),
                tags$div(
                  class = paste(
                    "llw-dashboard-support-region",
                    "llw-dashboard-integrity-region"
                  ),
                  role = "region",
                  `aria-labelledby` = ns("preprocessed_integrity_heading"),
                  tabindex = "0",
                  uiOutput(ns("preprocessed_integrity"))
                )
              )
            )
          )
        ),
        nav_panel(
          title = "Source data",
          value = "raw",
          tags$section(
            class = "llw-dashboard-data-view llw-dashboard-data-view--source",
            `aria-labelledby` = ns("raw_heading"),
            tags$div(
              class = "llw-dashboard-data-view__header",
              tags$div(
                tags$p(class = "llw-eyebrow", "Immutable imported source"),
                tags$h2(id = ns("raw_heading"), class = "h4 mb-1", "Source data"),
                tags$p(
                  class = "llw-secondary mb-0",
                  paste(
                    "This view preserves imported values and types. It is",
                    "visually separated from the active pre-processed result."
                  )
                )
              ),
              tags$div(
                class = "llw-dashboard-data-view__counts",
                tags$span("Rows"),
                textOutput(ns("raw_rows"), inline = TRUE),
                tags$span("Stable ID"),
                textOutput(ns("dataset_id"), inline = TRUE),
                tags$span("Time zone"),
                textOutput(ns("source_timezone"), inline = TRUE)
              )
            ),
            tags$div(
              class = "llw-dashboard-state-note",
              uiOutput(ns("raw_state_note"))
            ),
            tags$div(
              class = paste(
                "llw-dashboard-table-mode",
                "llw-dashboard-table-toolbar"
              ),
              input_switch(
                ns("source_main_only"),
                "Main columns only",
                value = TRUE
              ),
              tags$span(
                class = "llw-secondary small",
                "Grouping / Id \u00b7 Datetime \u00b7 focus metric"
              ),
              uiOutput(ns("source_column_selector"))
            ),
            tags$div(
              class = paste(
                "llw-data-region llw-dashboard-wide-table",
                "llw-dashboard-auto-height-table"
              ),
              role = "region",
              `aria-label` = paste(
                "Source dataset table with server-side search, sorting,",
                "column visibility, and pagination"
              ),
              tabindex = "0",
              DT::dataTableOutput(ns("raw_table"), fill = FALSE)
            ),
            uiOutput(ns("appended_source_metadata")),
            tags$div(
              class = "llw-dashboard-source-support",
              card(
                class = "llw-dashboard-source-provenance",
                full_screen = TRUE,
                card_header(tags$h2(
                  id = ns("source_provenance_heading"),
                  class = "h5 mb-0",
                  "Source provenance"
                )),
                tags$div(
                  class = paste(
                    "llw-dashboard-support-region",
                    "llw-dashboard-summary-table"
                  ),
                  role = "region",
                  `aria-labelledby` = ns("source_provenance_heading"),
                  tabindex = "0",
                  tableOutput(ns("provenance_table"))
                )
              ),
              accordion(
                id = ns("source_import_checks"),
                open = FALSE,
                class = paste(
                  "llw-dashboard-import-checks",
                  "llw-dashboard-source-import-checks"
                ),
                accordion_panel(
                  title = "Source import checks",
                  tags$p(
                    class = "llw-secondary small",
                    paste(
                      "Gap counts use complete dominant-epoch intervals between",
                      "consecutive timestamps; phase shifts remain separate",
                      "timing diagnostics. Nothing is imputed or turned into",
                      "darkness."
                    )
                  ),
                  uiOutput(ns("merged_import_note")),
                  tags$div(
                    class = paste(
                      "llw-dashboard-support-region",
                      "llw-dashboard-diagnostics"
                    ),
                    role = "region",
                    `aria-label` = "Source import-quality diagnostics",
                    tabindex = "0",
                    uiOutput(ns("quality_diagnostics"))
                  )
                )
              )
            )
          )
        ),
        bslib::nav_spacer(),
        bslib::nav_item(uiOutput(ns("sharing"), inline = TRUE))
      ),
      class = "llw-dashboard-tabs"
    ),
    tags$section(
      class = "llw-dashboard-metadata-context d-grid gap-3",
      `aria-label` = "Metadata context and crosslinks",
      uiOutput(ns("metadata_context")),
      tags$div(
        class = "llw-dashboard-metadata-context__primary-actions",
        actionButton(
          ns("open_source_metadata"),
          "Source metadata",
          icon = icon("database"),
          class = "btn-outline-secondary btn-sm",
          disabled = TRUE
        ),
        actionButton(
          ns("open_dataset_metadata"),
          "Dataset metadata",
          icon = icon("table-list"),
          class = "btn-outline-secondary btn-sm",
          disabled = TRUE
        ),
        actionButton(
          ns("open_variable_metadata"),
          "Focus variable metadata",
          icon = icon("bullseye"),
          class = "btn-outline-secondary btn-sm",
          disabled = TRUE
        ),
        actionButton(
          ns("adjust_variable_metadata"),
          "Create",
          icon = icon("bullseye"),
          class = "llw-overlay-edit btn-outline-secondary btn-sm",
          disabled = TRUE,
          title = "Set the focus variable label and unit in the LightLogWeb overlay"
        )
      ),
      uiOutput(ns("metadata_entities"))
    )
  )
}

new_dashboard_event <- function(
  type,
  focus_request = NULL,
  dataset_id = NULL,
  variable = NULL
) {
  type <- match.arg(
    type,
    c("open_import", "open_metadata", "edit_focus_metadata")
  )
  if (identical(type, "open_metadata")) {
    focus_request <- validate_metadata_focus_request(focus_request)
  } else if (!is.null(focus_request)) {
    abort_llw(
      "Only an open-metadata dashboard event accepts metadata focus.",
      type = "validation"
    )
  }
  if (identical(type, "edit_focus_metadata")) {
    assert_scalar_string(dataset_id, "dataset_id")
    assert_scalar_string(variable, "variable")
  } else if (!is.null(dataset_id) || !is.null(variable)) {
    abort_llw(
      "Only a focus-metadata edit accepts a dataset and variable.",
      type = "validation"
    )
  }
  event <- structure(
    list(
      id = new_stable_id("dashboard_event"),
      type = type,
      focus_request = focus_request,
      dataset_id = dataset_id,
      variable = variable
    ),
    class = c("llw_dashboard_event", "list")
  )
  assert_serializable_value(event, "dashboard event")
  event
}

dashboard_metadata_identity_request <- function(
  record,
  entity = c("dataset", "participant", "device", "study"),
  identity = NULL,
  namespace_id = NULL,
  label = NULL
) {
  entity <- match.arg(entity)
  bundle <- metadata_bundle_for_record(record)
  if (is.null(namespace_id)) {
    if (length(bundle$sources) != 1L) return(NULL)
    namespace_id <- names(bundle$sources)[[1L]]
  }
  if (!namespace_id %in% names(bundle$sources)) return(NULL)
  if (!is.null(identity)) assert_scalar_string(identity, "identity")
  contract <- list(
    dataset = c("dataset_internal_id", "/core_metadata/datasets"),
    participant = c(
      "participant_internal_id",
      "/core_metadata/participants"
    ),
    device = c("device_internal_id", "/core_metadata/devices"),
    study = c("study_internal_id", "/core_metadata/study")
  )[[entity]]
  request <- new_metadata_focus_request(
    dataset_id = record$id,
    namespace_id = namespace_id,
    field = contract[[1L]],
    path_contains = contract[[2L]],
    record_identity = identity,
    label = label %||% paste("Related", entity, "metadata")
  )
  if (
    !identical(
      metadata_resolve_focus_request(bundle, request)$state,
      "resolved"
    )
  ) {
    return(NULL)
  }
  request
}

dashboard_related_metadata_input_id <- function(
  request,
  entity = c("participant", "device")
) {
  entity <- match.arg(entity)
  request <- validate_metadata_focus_request(request)
  identity <- request[c(
    "request_schema",
    "request_version",
    "dataset_id",
    "namespace_id",
    "field",
    "path_contains",
    "record_identity",
    "group_id"
  )]
  paste0(
    "open_",
    entity,
    "_metadata_",
    digest::digest(identity, algo = "sha256", serialize = TRUE)
  )
}

dashboard_participant_metadata_input_id <- function(request) {
  dashboard_related_metadata_input_id(request, "participant")
}

dashboard_device_metadata_input_id <- function(request) {
  dashboard_related_metadata_input_id(request, "device")
}

dashboard_metadata_entity_limit <- function() 4L

dashboard_metadata_entity_group_ui <- function(
  items,
  entity = c("participant", "device"),
  ns = identity,
  limit = dashboard_metadata_entity_limit()
) {
  entity <- match.arg(entity)
  if (!is.list(items)) {
    abort_llw("Metadata action items must be a list.", type = "validation")
  }
  if (!is.function(ns)) {
    abort_llw("`ns` must be a function.", type = "validation")
  }
  if (
    length(limit) != 1L ||
      is.na(limit) ||
      !is.numeric(limit) ||
      limit < 1 ||
      limit != as.integer(limit)
  ) {
    abort_llw("`limit` must be a positive integer.", type = "validation")
  }
  limit <- as.integer(limit)
  if (length(items) == 0L) return(NULL)

  plural <- if (identical(entity, "participant")) "Participants" else "Devices"
  icon_name <- if (identical(entity, "participant")) "user" else "microchip"
  content <- if (length(items) > limit) {
    instruction <- if (identical(entity, "participant")) {
      "Reduce the participant selection to four or fewer to open individual participant metadata."
    } else {
      paste(
        "Reduce the participant selection until four or fewer related",
        "devices remain to open individual device metadata."
      )
    }
    tags$div(
      class = "llw-dashboard-metadata-context__reduction",
      role = "status",
      `aria-live` = "polite",
      tags$strong(paste(length(items), tolower(plural), "in this context")),
      tags$span(instruction)
    )
  } else {
    tags$div(
      class = "llw-dashboard-metadata-context__entity-actions",
      lapply(items, function(item) {
        request <- item$request %||% NULL
        if (is.null(request)) {
          return(tags$button(
            type = "button",
            class = "btn btn-outline-secondary btn-sm",
            disabled = "disabled",
            title = paste(
              "No exact retained metadata target is available for",
              item$label
            ),
            icon(icon_name),
            item$label
          ))
        }
        actionButton(
          ns(dashboard_related_metadata_input_id(request, entity)),
          item$label,
          icon = icon(icon_name),
          class = "btn-outline-secondary btn-sm",
          title = paste("Open", item$title, "in the Metadata tab")
        )
      })
    )
  }
  tags$section(
    class = "llw-dashboard-metadata-context__entity-group",
    `aria-label` = paste(plural, "metadata links"),
    tags$h4(plural),
    content
  )
}

dashboard_record_signature <- function(record) {
  if (!inherits(record, "llw_dataset_record") || !is.list(record)) {
    abort_llw(
      "Dashboard records must be immutable dataset records.",
      type = "validation"
    )
  }
  required <- c(
    "id",
    "display_name",
    "raw_checksum",
    "prepared_payload",
    "revision",
    "source_manifest",
    "factual_metadata",
    "metadata_bundle",
    "analysis_settings",
    "recipe",
    "provenance"
  )
  if (!all(required %in% names(record)) || !is.raw(record$prepared_payload)) {
    abort_llw(
      "The dashboard record contract is incomplete.",
      type = "validation"
    )
  }
  paste0(
    "sha256:",
    digest::digest(
      list(
        id = record$id,
        display_name = record$display_name,
        revision = record$revision,
        raw_checksum = record$raw_checksum,
        prepared_checksum = sha256_raw(record$prepared_payload),
        source_manifest = record$source_manifest,
        factual_metadata = record$factual_metadata,
        metadata_bundle = record$metadata_bundle,
        analysis_settings = record$analysis_settings,
        recipe = record$recipe,
        provenance = record$provenance
      ),
      algo = "sha256",
      serialize = TRUE
    )
  )
}

new_dashboard_snapshot_cache <- function(
  max_bytes = 192 * 1024^2,
  max_entries = 2L,
  builder = dashboard_dataset_snapshot,
  record_bytes = function(record) as.numeric(utils::object.size(record))
) {
  if (
    !is.numeric(max_bytes) ||
      length(max_bytes) != 1L ||
      is.na(max_bytes) ||
      !is.finite(max_bytes) ||
      max_bytes < 1
  ) {
    abort_llw("`max_bytes` must be positive and finite.", type = "validation")
  }
  if (
    !is.numeric(max_entries) ||
      length(max_entries) != 1L ||
      is.na(max_entries) ||
      max_entries < 1 ||
      max_entries != floor(max_entries)
  ) {
    abort_llw(
      "`max_entries` must be a positive whole number.",
      type = "validation"
    )
  }
  if (!is.function(builder)) {
    abort_llw("`builder` must be a function.", type = "validation")
  }

  values <- new.env(parent = emptyenv())
  bytes <- new.env(parent = emptyenv())
  fixed_bytes <- new.env(parent = emptyenv())
  touched <- new.env(parent = emptyenv())
  clock <- 0L
  build_count <- 0L
  hit_count <- 0L

  keys <- function() ls(values, all.names = TRUE)
  total_bytes <- function() {
    present <- keys()
    if (length(present) == 0L) return(0)
    sum(vapply(present, function(key) get(key, bytes), numeric(1)))
  }
  touch <- function(key) {
    clock <<- clock + 1L
    assign(key, clock, envir = touched)
  }
  remove_key <- function(key) {
    for (where in list(values, bytes, fixed_bytes, touched)) {
      if (exists(key, envir = where, inherits = FALSE)) {
        rm(list = key, envir = where)
      }
    }
  }
  presentation_fields <- c(
    "record",
    "primary_label",
    "primary_unit",
    "variable_metadata_provenance",
    "metadata_context",
    "focus_variable_choices",
    "variable_inventory",
    "recipe",
    "variable_metadata"
  )
  presentation_bytes <- function(value) {
    parts <- value[intersect(
      names(value),
      presentation_fields
    )]
    parts["record"] <- list(NULL)
    as.numeric(utils::object.size(parts)) + record_bytes(value$record)
  }
  prune <- function(protect = character()) {
    repeat {
      present <- keys()
      over_entries <- length(present) > as.integer(max_entries)
      over_bytes <- total_bytes() > as.numeric(max_bytes)
      if (!over_entries && !over_bytes) break
      candidates <- setdiff(present, protect)
      if (length(candidates) == 0L) break
      ages <- vapply(candidates, function(key) get(key, touched), integer(1))
      remove_key(candidates[[which.min(ages)]])
    }
    invisible(NULL)
  }
  get_value <- function(record, active = NULL, signature = NULL) {
    # The current screen already owns its snapshot even when it cannot
    # fit in the switch cache. Only re-resolve metadata on this path.
    if (!is.null(signature) && inherits(active, "llw_dashboard_snapshot") &&
        dataset_record_same_data(active$record, record)) {
      hit_count <<- hit_count + 1L
      return(list(value = dashboard_refresh_snapshot(active, record),
        signature = signature, cache_hit = TRUE))
    }
    for (key in keys()) {
      value <- get(key, envir = values, inherits = FALSE)
      if (
        inherits(value, "llw_dashboard_snapshot") &&
          dataset_record_same_data(value$record, record)
      ) {
        if (!identical(value$record, record)) {
          value <- dashboard_refresh_snapshot(value, record)
          # Separate-list sizing is conservative (shared attributes are counted
          # twice). The unchanged measurement tables are sized only at startup,
          # not traversed again for each metadata-only revision.
          size <- get(key, envir = fixed_bytes) + presentation_bytes(value)
          if (size <= as.numeric(max_bytes)) {
            assign(key, value, envir = values)
            assign(key, size, envir = bytes)
            prune(protect = key)
          } else remove_key(key)
        }
        hit_count <<- hit_count + 1L
        if (key %in% keys()) touch(key)
        return(list(value = value, signature = key, cache_hit = TRUE))
      }
    }
    key <- dashboard_record_signature(record)
    if (exists(key, envir = values, inherits = FALSE)) {
      hit_count <<- hit_count + 1L
      touch(key)
      return(list(
        value = get(key, envir = values, inherits = FALSE),
        signature = key,
        cache_hit = TRUE
      ))
    }
    build_count <<- build_count + 1L
    value <- builder(record)
    fixed <- if (inherits(value, "llw_dashboard_snapshot")) {
      as.numeric(utils::object.size(value[setdiff(
        names(value),
        presentation_fields
      )])) +
        as.numeric(utils::object.size(attributes(value)))
    } else 0
    size <- if (inherits(value, "llw_dashboard_snapshot")) {
      fixed + presentation_bytes(value)
    } else as.numeric(utils::object.size(value))
    if (size <= as.numeric(max_bytes)) {
      assign(key, value, envir = values)
      assign(key, size, envir = bytes)
      assign(key, fixed, envir = fixed_bytes)
      touch(key)
      prune(protect = key)
    }
    list(value = value, signature = key, cache_hit = FALSE)
  }
  stats <- function() {
    list(
      entries = length(keys()),
      bytes = total_bytes(),
      max_bytes = as.numeric(max_bytes),
      max_entries = as.integer(max_entries),
      builds = build_count,
      hits = hit_count,
      signatures = keys()
    )
  }
  clear <- function() {
    present <- keys()
    if (length(present) > 0L) {
      for (key in present) remove_key(key)
    }
    invisible(NULL)
  }
  list(get = get_value, stats = stats, clear = clear, keys = keys)
}

datasetDashboardServer <- function(
  id,
  dataset,
  active_panel,
  color_mode = reactive("light"),
  snapshot_cache_max_bytes = 192 * 1024^2,
  snapshot_cache_max_entries = 2L,
  snapshot_builder = dashboard_dataset_snapshot,
  record_bytes = function(record) as.numeric(utils::object.size(record)),
  on_daily_coverage = NULL,
  on_interval = NULL,
  preparation_budget = 1024^3,
  measurements = NULL
) {
  reactive_inputs <- list(
    dataset = dataset,
    active_panel = active_panel,
    color_mode = color_mode
  )
  invalid <- names(reactive_inputs)[
    !vapply(
      reactive_inputs,
      shiny::is.reactive,
      logical(1)
    )
  ]
  if (length(invalid) > 0L) {
    abort_llw(
      paste0(
        "Dashboard input(s) must be reactive: ",
        paste(invalid, collapse = ", "),
        "."
      ),
      type = "validation"
    )
  }

  moduleServer(id, function(input, output, session) {
    limits <- dashboard_plot_limits()
    table_contract <- dashboard_table_contract()
    event_value <- reactiveVal(NULL)
    related_metadata_click_state <- reactiveVal(list(
      scope = NULL,
      counts = integer()
    ))
    empty_modal_visible <- reactiveVal(FALSE)
    focus_cache <- new.env(parent = emptyenv())
    focus_cache_touched <- new.env(parent = emptyenv())
    focus_cache_clock <- 0L
    snapshot_cache <- new_dashboard_snapshot_cache(
      max_bytes = snapshot_cache_max_bytes,
      max_entries = snapshot_cache_max_entries,
      builder = snapshot_builder,
      record_bytes = record_bytes
    )
    active_snapshot_result <- reactiveVal(NULL)
    active_snapshot_signature <- reactiveVal(NULL)
    dashboard_switch_state <- reactiveVal(NULL)
    dashboard_ready_revision <- reactiveVal(0L)
    scope_revision <- reactiveVal(0L)
    plot_scale_preference <- reactiveVal(NULL)
    symlog_threshold_preference <- reactiveVal(NULL)
    page_state <- reactiveVal(c(participant = 1L, time = 1L))
    previous_measurement_window <- reactiveVal(NULL)
    previous_date_window <- reactiveVal(NULL)

    observe({
      is_dashboard <- identical(active_panel(), "dashboard")
      missing_dataset <- is.null(dataset())
      if (is_dashboard && missing_dataset && !empty_modal_visible()) {
        empty_modal_visible(TRUE)
        showModal(modalDialog(
          title = "No dataset selected",
          easyClose = TRUE,
          footer = NULL,
          p("Import a dataset or load the test data to continue."),
          actionButton(
            session$ns("to_import"),
            "Go to import",
            class = "btn-primary",
            icon = icon("file-import"),
            width = "100%"
          )
        ))
      }
      if ((!is_dashboard || !missing_dataset) && empty_modal_visible()) {
        removeModal()
        empty_modal_visible(FALSE)
      }
    })

    observe({
      removeModal()
      empty_modal_visible(FALSE)
      event_value(new_dashboard_event("open_import"))
    }) |>
      bindEvent(input$to_import, ignoreInit = TRUE)

    prepare_dashboard_record <- function(record) {
      tryCatch(
        snapshot_cache$get(record, isolate(active_snapshot_result()), isolate(active_snapshot_signature())),
        llw_error = identity,
        error = function(cnd) normalize_task_error(cnd, "preparation")
      )
    }

    activate_dashboard_result <- function(prepared) {
      if (inherits(prepared, "error")) {
        active_snapshot_result(prepared)
        active_snapshot_signature(NULL)
      } else {
        active_snapshot_result(prepared$value)
        active_snapshot_signature(prepared$signature)
      }
      dashboard_ready_revision(dashboard_ready_revision() + 1L)
      invisible(prepared)
    }

    observe({
      record <- dataset()
      if (is.null(record)) {
        active_snapshot_result(NULL)
        active_snapshot_signature(NULL)
        dashboard_switch_state(NULL)
        dashboard_ready_revision(dashboard_ready_revision() + 1L)
        return()
      }
      current_state <- isolate(dashboard_switch_state())
      if (is.list(current_state) && isTRUE(current_state$active)) {
        return()
      }
      active <- isolate(active_snapshot_result())
      if (
        inherits(active, "llw_dashboard_snapshot") &&
          # Draft settings do not change any committed dashboard content. Keep
          # the active snapshot stable while Prepare edits its saved recipe.
          identical(
            record[setdiff(names(record), "draft")],
            active$record[setdiff(names(active$record), "draft")]
          )
      ) {
        dashboard_switch_state(list(
          active = FALSE,
          state = "complete",
          target = record$display_name,
          message = paste0("Now showing `", record$display_name, "`.")
        ))
        return()
      }
      # Changing only Group's plot default has no effect on Dashboard. The
      # active snapshot can be larger than the switch cache. Preserve its
      # measurement signature while giving consumers the current record.
      if (inherits(active, "llw_dashboard_snapshot") &&
          (dashboard_plot_only_change(active$record, record) ||
           coverage_only_change(active$record, record))) {
        active$record <- record
        active_snapshot_result(active)
        return()
      }
      prepared <- prepare_dashboard_record(record)
      if (inherits(prepared, "error")) {
        # A committed change differs from a rejected switch. Never retain
        # the previous Dashboard under the new record's identity.
        activate_dashboard_result(prepared)
        dashboard_switch_state(list(
          active = FALSE,
          state = "error",
          target = record$display_name,
          message = paste(
            llw_public_message(prepared),
            "The current Dashboard is unavailable. Switch datasets to retry."
          )
        ))
        return()
      }
      activate_dashboard_result(prepared)
      dashboard_switch_state(list(
        active = FALSE,
        state = "complete",
        target = record$display_name,
        message = paste0("Now showing `", record$display_name, "`.")
      ))
    }) |>
      bindEvent(dataset(), ignoreInit = FALSE)

    snapshot_result <- reactive(active_snapshot_result())

    snapshot <- reactive({
      value <- snapshot_result()
      req(inherits(value, "llw_dashboard_snapshot"))
      value
    })

    request_switch <- function(
      record,
      on_success = function() TRUE,
      on_error = function(condition) invisible(NULL)
    ) {
      if (!is.function(on_success) || !is.function(on_error)) {
        abort_llw(
          "Dashboard switch callbacks must be functions.",
          type = "validation"
        )
      }
      current_state <- shiny::isolate(dashboard_switch_state())
      if (is.list(current_state) && isTRUE(current_state$active)) {
        return(invisible(FALSE))
      }
      if (!inherits(record, "llw_dataset_record")) {
        condition <- normalize_task_error(
          simpleError("The selected dataset record is unavailable."),
          "preparation"
        )
        dashboard_switch_state(list(
          active = FALSE,
          state = "error",
          target = "the selected dataset",
          message = llw_public_message(condition)
        ))
        on_error(condition)
        return(invisible(FALSE))
      }
      target <- record$display_name
      dashboard_switch_state(list(
        active = TRUE,
        state = "running",
        target = target,
        message = paste0(
          "Opening ", target, ". Checking the prepared recording."
        )
      ))
      session$onFlushed(
        function() {
          shiny::withReactiveDomain(
            session,
            shiny::isolate({
              prepared <- prepare_dashboard_record(record)
              if (inherits(prepared, "error")) {
                dashboard_switch_state(list(
                  active = FALSE,
                  state = "error",
                  target = target,
                  message = paste(
                    llw_public_message(prepared),
                    "The previous dashboard is unchanged. Choose the dataset again to retry."
                  )
                ))
                on_error(prepared)
                return(invisible(NULL))
              }
              applied <- tryCatch(on_success(), error = identity)
              if (inherits(applied, "error") || !isTRUE(applied)) {
                condition <- if (inherits(applied, "error")) {
                  normalize_task_error(applied, "preparation")
                } else {
                  normalize_task_error(
                    simpleError("The selected dataset could not be activated."),
                    "preparation"
                  )
                }
                dashboard_switch_state(list(
                  active = FALSE,
                  state = "error",
                  target = target,
                  message = paste(
                    llw_public_message(condition),
                    "The previous dashboard is unchanged. Choose the dataset again to retry."
                  )
                ))
                on_error(condition)
                return(invisible(NULL))
              }
              activate_dashboard_result(prepared)
              dashboard_switch_state(list(
                active = FALSE,
                state = "complete",
                target = target,
                message = paste0("Now showing `", target, "`.")
              ))
              invisible(NULL)
            })
          )
        },
        once = TRUE
      )
      invisible(TRUE)
    }

    dashboard_key <- reactiveVal(NULL)
    remember_measurement <- function(value, key, toggle = FALSE, picked = FALSE) {
      if (is.null(measurements)) return()
      id <- value$record$id
      old <- isolate(measurements$dashboard[[id]])
      share <- isTRUE(old$share)
      if (toggle) share <- !share
      lost <- old$lost
      if (!is.null(old$key) && !old$key %in% value$focus_variables) lost <- old$key
      if (identical(lost, key) || (picked && !identical(key, old$key))) lost <- NULL
      meta <- dashboard_variable_metadata(value$record, key)
      measurements$dashboard[[id]] <- list(key = key, share = share, lost = lost,
        conflict = isTRUE(meta$conflict), unit = metadata_display_unit(meta$unit))
      dashboard_key(key)
    }
    observeEvent(input$share_measurement, {
      req(!is.null(measurements), identical(active_panel(), "dashboard"))
      remember_measurement(snapshot(), req(dashboard_key()), toggle = TRUE)
      coverage_focus(session, session$ns("share_measurement"))
    })
    output$sharing <- renderUI({
      req(!is.null(measurements))
      board <- req(measurements$dashboard[[snapshot()$record$id]])
      paused <- board$share && (board$conflict || board$unit %in% c("", "unit not specified"))
      action <- if (board$share) "Stop sharing" else "Share measurement"
      status <- if (paused) paste0("Sharing ", board$key, " is paused. Check its unit in Metadata.") else
        if (board$share) paste("Sharing", board$key, "with compatible views. Pinned choices and individual card inputs stay independent.")
        else "Off for this dataset. Visualize, Summary and Metrics keep their own measurements."
      hint <- if (board$share) paste(action, status, sep = ". ") else
        paste("Share", board$key, "with compatible views in Visualize, Summary and Metrics. Pinned choices stay independent.")
      tags$span(class = "llw-share-measure",
        actionButton(session$ns("share_measurement"),
          tags$span(if (board$share && !paused) paste("Sharing", board$key) else action),
          icon = icon("link"), class = if (board$share) "btn-primary btn-sm" else "btn-outline-secondary btn-sm",
          title = hint, `aria-label` = hint, `aria-pressed` = if (board$share) "true" else "false"),
        tags$span(role = "status", class = if (!paused && is.null(board$lost)) "visually-hidden",
          if (!is.null(board$lost)) paste0(board$lost, " is unavailable. Showing ", board$key, ". "),
          if (paused || is.null(board$lost)) status))
    })
    input_snapshot_signature <- NULL
    input_snapshot_recipe <- NULL
    input_snapshot_choices <- NULL
    observe({
      value <- snapshot()
      signature <- active_snapshot_signature()
      # Applying just a minimum leaves the two menus unchanged. Rebinding
      # them would send transient focus selections back to the server.
      if (identical(signature, input_snapshot_signature) &&
          identical(input_snapshot_choices, value$focus_variable_choices)) return()
      current_focus <- isolate(input$focus_variable)
      if (!is.null(measurements)) {
        board <- isolate(measurements$dashboard[[value$record$id]])
        current_focus <- if (isTRUE(board$lost %in% value$focus_variables)) board$lost else board$key
      }
      if (
        !is.null(input_snapshot_recipe) &&
          identical(input_snapshot_recipe$id, value$record$id) &&
          !identical(input_snapshot_recipe$recipe, value$record$recipe) &&
          !annotation_only_change(input_snapshot_recipe$recipe, value$record$recipe)
      )
        current_focus <- preparation_follow_focus(
          current_focus,
          value$record$recipe,
          input_snapshot_recipe$recipe
        )
      selected_focus <- if (
        is.character(current_focus) &&
          length(current_focus) == 1L &&
          current_focus %in% value$focus_variables
      ) {
        current_focus
      } else {
        value$primary_variable
      }
      remember_measurement(value, selected_focus)
      updateSelectizeInput(
        session,
        "focus_variable",
        choices = coverage_choices(value),
        selected = selected_focus,
        server = TRUE
      )
      updateSelectizeInput(
        session,
        "participants",
        choices = value$participants,
        selected = if (identical(signature, input_snapshot_signature)) {
          intersect(
            isolate(input$participants) %||% character(),
            value$participants
          )
        } else
          utils::head(
            value$participants,
            dashboard_view_defaults(limits)$participants_per_page
          ),
        server = TRUE
      )
      input_snapshot_signature <<- signature
      input_snapshot_choices <<- value$focus_variable_choices
      input_snapshot_recipe <<- list(
        id = value$record$id,
        recipe = value$record$recipe
      )
    })

    snapshot_signature <- reactive({
      req(active_snapshot_signature())
      active_snapshot_signature()
    })
    data_snapshot <- reactive(snapshot()) |>
      bindEvent(snapshot_signature())

    observeEvent(
      snapshot_signature(),
      {
        event_value(NULL)
      },
      ignoreInit = FALSE
    )

    observeEvent(input$focus_variable, {
      req(!is.null(measurements), identical(active_panel(), "dashboard"))
      value <- snapshot()
      if (isTRUE(input$focus_variable %in% value$focus_variables))
        remember_measurement(value, input$focus_variable, picked = TRUE)
    })
    selected_focus_variable <- reactive({
      value <- data_snapshot()
      requested <- if (is.null(measurements)) input$focus_variable else dashboard_key()
      if (
        is.character(requested) &&
          length(requested) == 1L &&
          !is.na(requested) &&
          nzchar(requested) &&
          requested %in% value$focus_variables
      ) {
        requested
      } else {
        value$primary_variable
      }
    })

    focus_view_for <- function(data_stage) {
      value <- data_snapshot()
      focus <- selected_focus_variable()
      key <- paste(snapshot_signature(), data_stage, focus, sep = "::")
      if (!exists(key, envir = focus_cache, inherits = FALSE)) {
        assign(
          key,
          dashboard_focus_view(
            value,
            focus_variable = focus,
            data_stage = data_stage
          ),
          envir = focus_cache
        )
      }
      focus_cache_clock <<- focus_cache_clock + 1L
      assign(key, focus_cache_clock, envir = focus_cache_touched)
      present <- ls(focus_cache, all.names = TRUE)
      if (length(present) > 12L) {
        ages <- vapply(
          present,
          function(candidate) get(candidate, envir = focus_cache_touched),
          integer(1)
        )
        stale <- present[[which.min(ages)]]
        rm(list = stale, envir = focus_cache)
        rm(list = stale, envir = focus_cache_touched)
      }
      cached <- get(key, envir = focus_cache, inherits = FALSE)
      if (!identical(cached$snapshot$record, value$record)) {
        cached <- dashboard_refresh_focus_view(cached, value)
        assign(key, cached, envir = focus_cache)
      }
      cached
    }

    preprocessed_data_view <- reactive(focus_view_for("preprocessed"))
    # A date alone cannot supply an elapsed timeline. Hide and invalidate
    # coverage controls until this exact revision has a usable snapshot.
    coverage_record <- reactive({
      r <- dataset()
      shown <- snapshot_result()
      if (inherits(shown, "llw_dashboard_snapshot") &&
          identical(shown$record$id, r$id) &&
          identical(shown$record$revision, r$revision)) r
    })
    open_review <- coverage_controller(input, output, session, coverage_record, preprocessed_data_view, snapshot,
      on_daily_coverage, on_interval)

    explore_data_view <- reactive({
      stage <- input$data_stage %||% "preprocessed"
      if (!stage %in% c("preprocessed", "source")) stage <- "preprocessed"
      focus_view_for(stage)
    })
    preprocessed_focus_view <- reactive(dashboard_refresh_focus_view(
      preprocessed_data_view(),
      snapshot()
    ))
    explore_focus_view <- reactive(dashboard_refresh_focus_view(
      explore_data_view(),
      snapshot()
    ))

    selected_participants <- reactive({
      dashboard_requested_participants(
        data_snapshot(),
        participants = input$participants %||% character(),
        show_all = input$show_all_participants %||% FALSE,
        fallback_count = participants_per_page(),
        limits = limits
      )
    })

    metadata_entities <- reactive({
      dashboard_relationship_entities(
        snapshot()$relationship_view,
        selected_participants()
      )
    })

    metadata_entity_refs <- reactive({
      relationship_view <- snapshot()$relationship_view
      dataset_ids <- selected_participants()
      list(
        participants = dashboard_relationship_entity_refs(
          relationship_view,
          dataset_ids,
          "participant"
        ),
        devices = dashboard_relationship_entity_refs(
          relationship_view,
          dataset_ids,
          "device"
        )
      )
    })

    metadata_requests <- reactive({
      value <- snapshot()
      record <- value$record
      entities <- metadata_entities()
      refs <- metadata_entity_refs()
      bundle <- metadata_bundle_for_record(record)
      entity_items <- function(entity_refs, entity) {
        if (nrow(entity_refs) == 0L) return(list())
        duplicate_identity <- duplicated(entity_refs$identity) |
          duplicated(entity_refs$identity, fromLast = TRUE)
        lapply(seq_len(nrow(entity_refs)), function(index) {
          identity <- entity_refs$identity[[index]]
          namespace_id <- entity_refs$namespace_id[[index]]
          if (is.na(namespace_id) || !nzchar(namespace_id)) {
            namespace_id <- NULL
          }
          source_label <- if (
            !is.null(namespace_id) && namespace_id %in% names(bundle$sources)
          ) {
            bundle$sources[[namespace_id]]$label
          } else {
            "retained source"
          }
          entity_label <- paste(
            if (identical(entity, "participant")) "Participant" else "Device",
            identity
          )
          visible_label <- if (duplicate_identity[[index]]) {
            paste(entity_label, paste0("(", source_label, ")"))
          } else {
            entity_label
          }
          request <- dashboard_metadata_identity_request(
            record,
            entity,
            identity,
            namespace_id,
            entity_label
          )
          list(
            entity = entity,
            identity = identity,
            namespace_id = namespace_id,
            source_label = source_label,
            label = visible_label,
            title = paste(entity_label, "from", source_label),
            request = request
          )
        })
      }
      entity_namespace_id <- if (length(entities$namespace_ids) == 1L) {
        entities$namespace_ids[[1L]]
      } else {
        value$relationship_view$namespace_id %||% NULL
      }
      dataset_identity <- if (length(entities$dataset_ids) == 1L) {
        entities$dataset_ids[[1L]]
      } else {
        NULL
      }
      dataset <- dashboard_metadata_identity_request(
        record,
        "dataset",
        dataset_identity,
        entity_namespace_id,
        if (is.null(dataset_identity)) {
          "Included dataset metadata"
        } else {
          paste("Dataset", dataset_identity)
        }
      )
      study_identity <- if (length(entities$study_ids) == 1L) {
        entities$study_ids[[1L]]
      } else {
        NULL
      }
      study <- dashboard_metadata_identity_request(
        record,
        "study",
        study_identity,
        entity_namespace_id,
        "Published source metadata"
      )
      factual <- metadata_context_target(record, value$metadata_context, selected_participants())
      variable <- preprocessed_focus_view()$metadata_target
      list(
        dataset = dataset,
        study = study %||% factual$study,
        variable = variable,
        participants = if (nrow(refs$participants)) entity_items(refs$participants, "participant")
          else factual$participants,
        devices = entity_items(refs$devices, "device")
      )
    })

    output$metadata_context <- renderUI({
      focus <- preprocessed_focus_view()
      tags$div(
        class = "llw-dashboard-metadata-context__summary",
        tags$div(
          tags$p(class = "llw-eyebrow mb-1", "Metadata context"),
          tags$p(
            class = "mb-0",
            tags$strong(focus$focus_label),
            if (!identical(focus$focus_label, focus$focus_variable)) {
              paste0(" [", focus$focus_variable, "]")
            },
            paste0(" \u00b7 ", focus$focus_unit)
          ),
          tags$p(
            class = "llw-secondary small mb-0",
            paste0(
              metadata_context_label(snapshot()$metadata_context), ". Label and unit \u00b7 ",
              focus$metadata_provenance,
              ". Source metadata stay immutable; settings do not alter it."
            )
          )
        )
      )
    })

    output$metadata_entities <- renderUI({
      requests <- metadata_requests()
      tags$div(
        class = "llw-dashboard-metadata-context__entity-groups",
        dashboard_metadata_entity_group_ui(
          requests$participants,
          "participant",
          session$ns
        ),
        dashboard_metadata_entity_group_ui(
          requests$devices,
          "device",
          session$ns
        )
      )
    })
    # These buttons are static DOM nodes. Metadata refreshes update their state
    # without destroying the opener used by the existing modal focus return.
    observe({
      if (is.null(dataset())) {
        for (id in c(
          "open_source_metadata",
          "open_dataset_metadata",
          "open_variable_metadata",
          "adjust_variable_metadata"
        ))
          updateActionButton(session, id, disabled = TRUE)
        return(invisible(NULL))
      }
      requests <- metadata_requests()
      for (name in c("source", "dataset", "variable")) {
        request <- if (name == "source")
          requests$study %||% requests$dataset else requests[[name]]
        updateActionButton(
          session,
          paste0("open_", name, "_metadata"),
          disabled = is.null(request)
        )
      }
      focus <- preprocessed_focus_view()
      metadata <- snapshot()[["variable_metadata"]][[focus$focus_variable]] %||%
        dashboard_variable_metadata(snapshot()$record, focus$focus_variable)
      present <- any(
        c(metadata$label_provenance, metadata$unit_provenance) !=
          "Not specified"
      )
      updateActionButton(
        session,
        "adjust_variable_metadata",
        label = if (present) "Adjust" else "Create",
        disabled = FALSE
      )
    })
    observeEvent(
      input$adjust_variable_metadata,
      {
        focus <- preprocessed_focus_view()
        event_value(new_dashboard_event(
          "edit_focus_metadata",
          dataset_id = snapshot()$record$id,
          variable = focus$focus_variable
        ))
      },
      ignoreInit = TRUE
    )

    emit_metadata_request <- function(request) {
      if (is.null(request)) {
        showNotification(
          paste(
            "No exact metadata target is available for the current context.",
            "The dashboard selection is unchanged."
          ),
          type = "warning",
          duration = 7
        )
        return(invisible(FALSE))
      }
      event_value(new_dashboard_event("open_metadata", request))
      invisible(TRUE)
    }

    observeEvent(
      input$open_source_metadata,
      emit_metadata_request(
        metadata_requests()$study %||% metadata_requests()$dataset
      ),
      ignoreInit = TRUE
    )
    observeEvent(
      input$open_dataset_metadata,
      emit_metadata_request(metadata_requests()$dataset),
      ignoreInit = TRUE
    )
    observeEvent(
      input$open_variable_metadata,
      emit_metadata_request(metadata_requests()$variable),
      ignoreInit = TRUE
    )
    related_metadata_actions <- reactive({
      request_sets <- metadata_requests()[c("participants", "devices")]
      actions <- list()
      for (entity_plural in names(request_sets)) {
        items <- request_sets[[entity_plural]]
        if (length(items) > dashboard_metadata_entity_limit()) next
        entity <- if (identical(entity_plural, "participants")) {
          "participant"
        } else {
          "device"
        }
        for (item in items) {
          request <- item$request %||% NULL
          if (is.null(request)) next
          action_id <- dashboard_related_metadata_input_id(request, entity)
          if (action_id %in% names(actions)) {
            abort_llw(
              "Related metadata actions must have unique identities.",
              type = "validation"
            )
          }
          actions[[action_id]] <- request
        }
      }
      actions
    })

    observe({
      requests <- related_metadata_actions()
      action_ids <- names(requests)
      if (is.null(action_ids)) action_ids <- character()
      current <- vapply(
        action_ids,
        function(action_id) {
          as.integer(input[[action_id]] %||% 0L)
        },
        integer(1)
      )
      names(current) <- action_ids
      scope <- paste(
        snapshot_signature(),
        paste(selected_participants(), collapse = "\r"),
        paste(action_ids, collapse = "\r"),
        sep = "::"
      )
      previous <- isolate(related_metadata_click_state())
      if (!identical(previous$scope, scope)) {
        related_metadata_click_state(list(scope = scope, counts = current))
        return()
      }
      counts <- previous$counts
      if (!identical(names(counts), names(current))) counts <- current
      changed <- which(current > counts)
      related_metadata_click_state(list(scope = scope, counts = current))
      if (length(changed) > 0L) {
        emit_metadata_request(requests[[changed[[1L]]]])
      }
    })

    view_recommendation <- reactive({
      dashboard_view_recommendation(
        data_snapshot(),
        focus_view = explore_data_view(),
        participants = selected_participants(),
        show_all = FALSE,
        limits = limits
      )
    })

    axis_snapshot <- NULL
    observeEvent(
      snapshot_signature(),
      {
        value <- snapshot()
        focus <- isolate(selected_focus_variable())
        # A label edit or an exclusion on that label leaves the measurement
        # and its units intact. Keep the chosen scale for the return visit.
        current <- value$record[c("id", "raw_checksum", "recipe")]
        keep_axis <- !is.null(axis_snapshot) &&
          identical(axis_snapshot$id, current$id) &&
          identical(axis_snapshot$raw_checksum, current$raw_checksum) &&
          !identical(axis_snapshot$recipe, current$recipe) &&
          annotation_only_change(axis_snapshot$recipe, current$recipe)
        axis_snapshot <<- current
        recommended_participants_per_page <- dashboard_view_defaults(
          limits
        )$participants_per_page
        initial_participants <- utils::head(
          value$participants,
          recommended_participants_per_page
        )
        initial_view <- dashboard_focus_view(
          value,
          focus_variable = focus,
          data_stage = "preprocessed"
        )
        recommendation <- dashboard_view_recommendation(
          value,
          focus_view = initial_view,
          participants = initial_participants,
          limits = limits
        )
        updateSelectInput(
          session,
          "data_stage",
          selected = recommendation$data_stage
        )
        updateCheckboxInput(
          session,
          "show_all_participants",
          value = FALSE
        )
        updateSelectInput(
          session,
          "participants_per_page",
          selected = as.character(recommendation$participants_per_page)
        )
        updateSelectInput(
          session,
          "time_basis",
          selected = recommendation$time_basis
        )
        updateRadioButtons(
          session,
          "view_mode",
          selected = recommendation$view_mode
        )
        updateSelectInput(
          session,
          "days_per_page",
          selected = as.character(recommendation$days_per_page)
        )
        if (!keep_axis) {
          plot_scale_preference(recommendation$plot_scale)
          symlog_threshold_preference(recommendation$symlog_threshold)
          updateSelectInput(session, "plot_scale", selected = recommendation$plot_scale)
          updateSelectInput(session, "symlog_threshold", selected = as.character(recommendation$symlog_threshold))
          updateRadioButtons(session, "y_axis_scope", selected = "shared")
          updateTextInput(session, "y_axis_min", value = "")
          updateTextInput(session, "y_axis_max", value = "")
        }
        page_state(c(participant = 1L, time = 1L))
        scope_revision(scope_revision() + 1L)
      },
      ignoreInit = FALSE
    )

    time_basis <- reactive({
      value <- input$time_basis %||% "participant"
      allowed <- c(
        "calendar",
        "participant",
        "elapsed",
        "week",
        "month",
        "year"
      )
      if (value %in% allowed) value else "participant"
    })

    view_mode <- reactive({
      value <- input$view_mode %||% "auto"
      if (value %in% c("auto", "detailed", "availability")) value else "auto"
    })

    days_per_page <- reactive({
      dashboard_days_per_page(input$days_per_page %||% 7L)
    })

    participants_per_page <- reactive({
      dashboard_participants_per_page(
        input$participants_per_page,
        fallback = limits$facets_per_page
      )
    })

    missingness_scope <- reactive({
      value <- input$missingness_scope %||% "full_days"
      if (value %in% c("recorded", "regular", "full_days")) {
        value
      } else {
        "full_days"
      }
    })

    output$date_window_ui <- renderUI({
      value <- data_snapshot()
      participant_ids <- selected_participants()
      scope_revision()
      if (time_basis() %in% c("participant", "elapsed")) {
        ranges <- value$participant_ranges
        ranges <- ranges[ranges$Id %in% participant_ids, , drop = FALSE]
        maximum <- if (nrow(ranges) == 0L) {
          1L
        } else {
          max(ranges[["Measurement days"]])
        }
        return(sliderInput(
          session$ns("measurement_window"),
          "Measurement duration (days from start)",
          min = 1L,
          max = maximum,
          value = c(1L, maximum),
          step = 1L,
          ticks = FALSE,
          sep = ""
        ))
      }
      default <- dashboard_participant_date_window(value, participant_ids)
      dateRangeInput(
        session$ns("date_window"),
        "Participant-local date window",
        start = default[[1L]],
        end = default[[2L]],
        min = value$date_start,
        max = value$date_end,
        separator = " to ",
        format = "yyyy-mm-dd",
        weekstart = 1
      )
    })

    observeEvent(
      input$fit_time_scope,
      {
        scope_revision(scope_revision() + 1L)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$apply_recommendation,
      {
        recommendation <- view_recommendation()
        updateSelectInput(
          session,
          "participants_per_page",
          selected = as.character(recommendation$participants_per_page)
        )
        updateSelectInput(
          session,
          "time_basis",
          selected = recommendation$time_basis
        )
        updateRadioButtons(
          session,
          "view_mode",
          selected = recommendation$view_mode
        )
        updateSelectInput(
          session,
          "days_per_page",
          selected = as.character(recommendation$days_per_page)
        )
        plot_scale_preference(recommendation$plot_scale)
        symlog_threshold_preference(recommendation$symlog_threshold)
        updateSelectInput(
          session,
          "plot_scale",
          selected = recommendation$plot_scale
        )
        updateSelectInput(
          session,
          "symlog_threshold",
          selected = as.character(recommendation$symlog_threshold)
        )
        updateRadioButtons(
          session,
          "y_axis_scope",
          selected = "shared"
        )
        updateTextInput(session, "y_axis_min", value = "")
        updateTextInput(session, "y_axis_max", value = "")
        page_state(c(participant = 1L, time = 1L))
        scope_revision(scope_revision() + 1L)
        showNotification(
          tags$div(
            tags$div(class = "fw-semibold", recommendation$summary),
            tags$p(
              class = "small mb-0 mt-1",
              paste(recommendation$reasons, collapse = " ")
            )
          ),
          type = "message",
          duration = 9,
          closeButton = TRUE
        )
      },
      ignoreInit = TRUE
    )

    output$time_basis_context <- renderUI({
      value <- snapshot()
      participant_ids <- selected_participants()
      ranges <- value$participant_ranges[
        value$participant_ranges$Id %in% participant_ids,
        ,
        drop = FALSE
      ]
      envelope <- if (nrow(ranges) == 0L) {
        "No participant range is available"
      } else {
        paste0(
          format(min(ranges[["Date start"]]), "%d %b %Y"),
          "\u2013",
          format(max(ranges[["Date end"]]), "%d %b %Y")
        )
      }
      duration <- if (nrow(ranges) == 0L) {
        "unknown"
      } else {
        duration_range <- range(ranges[["Measurement days"]])
        if (duration_range[[1L]] == duration_range[[2L]]) {
          paste(duration_range[[1L]], "day(s) each")
        } else {
          paste0(
            duration_range[[1L]],
            "\u2013",
            duration_range[[2L]],
            " days per participant"
          )
        }
      }
      text <- switch(
        time_basis(),
        participant = paste(
          "Each facet retains its own recorded dates. Selected calendar",
          "envelope:",
          paste0(envelope, ";"),
          "recording duration:",
          paste0(duration, ".")
        ),
        elapsed = paste(
          "Aligns every participant to measurement day 1. Selected recordings",
          "span",
          paste0(envelope, ";"),
          "individual duration:",
          paste0(duration, ".")
        ),
        calendar = paste(
          "Uses one shared absolute date axis. Changing participants resets the",
          "window to their combined calendar envelope:",
          paste0(envelope, ".")
        ),
        week = paste(
          "Uses calendar-aligned pages with weekday labels. Selected calendar",
          "envelope:",
          paste0(envelope, ".")
        ),
        month = paste(
          "Uses month-aligned pages with day-of-month labels. Selected calendar",
          "envelope:",
          paste0(envelope, ".")
        ),
        year = paste(
          "Uses year-aligned pages while retaining recorded dates. Selected",
          "calendar envelope:",
          paste0(envelope, ".")
        )
      )
      tags$p(class = "llw-secondary small mb-0", text)
    })

    output$view_recommendation <- renderUI({
      recommendation <- view_recommendation()
      state <- recommendation_state()
      trigger <- if (state$active) {
        tags$span(
          class = paste(
            "btn btn-sm w-100 llw-recommended-view-action",
            "llw-recommended-view-action--current is-current"
          ),
          role = "status",
          tabindex = "0",
          `aria-disabled` = "true",
          icon("magic"),
          tags$span("Recommended view")
        )
      } else {
        actionButton(
          session$ns("apply_recommendation"),
          "Recommended view",
          icon = icon("magic"),
          class = paste(
            "btn-sm w-100 llw-recommended-view-action",
            "btn-outline-primary llw-recommended-view-action--available"
          )
        )
      }
      detail <- if (state$active) {
        paste(
          "The recommended view is already active.",
          recommendation$summary
        )
      } else {
        paste0(
          "Apply the recommended view. Current differences: ",
          paste(state$differences, collapse = ", "),
          ". Recommendation: ",
          recommendation$summary
        )
      }
      tooltip2(
        trigger,
        detail,
        placement = "right"
      )
    })

    output$participant_previous_control <- renderUI({
      participant_pages <- sort(unique(
        available_page_navigator()$participant_page
      ))
      if (length(participant_pages) <= 1L) return(NULL)
      current <- current_page_state()[["participant"]]
      actionButton(
        session$ns("participant_previous"),
        label = tags$span(class = "visually-hidden", "Previous participants"),
        icon = tagList(icon("users"), icon("arrow-up")),
        title = "Show the previous participant page",
        disabled = identical(current, participant_pages[[1L]]),
        class = "llw-participant-rail__button"
      )
    })

    output$participant_next_control <- renderUI({
      participant_pages <- sort(unique(
        available_page_navigator()$participant_page
      ))
      if (length(participant_pages) <= 1L) return(NULL)
      current <- current_page_state()[["participant"]]
      actionButton(
        session$ns("participant_next"),
        label = tags$span(class = "visually-hidden", "Next participants"),
        icon = tagList(icon("users"), icon("arrow-down")),
        title = "Show the next participant page",
        disabled = identical(
          current,
          participant_pages[[length(participant_pages)]]
        ),
        class = "llw-participant-rail__button"
      )
    })
    outputOptions(
      output,
      "participant_previous_control",
      suspendWhenHidden = FALSE
    )
    outputOptions(
      output,
      "participant_next_control",
      suspendWhenHidden = FALSE
    )

    base_selection <- reactive({
      value <- data_snapshot()
      dashboard_plot_selection(
        value,
        participants = input$participants %||% character(),
        show_all = input$show_all_participants %||% FALSE,
        date_window = input$date_window %||%
          dashboard_default_date_window(value),
        facet_page = 1L,
        participants_per_page = participants_per_page(),
        limits = limits,
        time_basis = time_basis(),
        measurement_window = input$measurement_window,
        view_mode = view_mode(),
        time_page = 1L,
        days_per_page = days_per_page(),
        focus_view = explore_data_view()
      )
    })

    page_navigator_data <- reactive({
      dashboard_page_navigator(
        explore_data_view(),
        base_selection()
      )
    })

    available_page_navigator <- reactive({
      dashboard_nonempty_page_navigator(page_navigator_data())
    })

    normalize_page_state <- function(requested) {
      navigator <- available_page_navigator()
      participant <- dashboard_nearest_available_page(
        requested[["participant"]],
        navigator$participant_page
      )
      time <- dashboard_nearest_available_page(
        requested[["time"]],
        navigator$time_page[
          navigator$participant_page == participant
        ]
      )
      c(participant = participant, time = time)
    }

    current_page_state <- reactive({
      normalize_page_state(page_state())
    })

    set_page_state <- function(participant = NULL, time = NULL) {
      current <- current_page_state()
      requested <- c(
        participant = if (is.null(participant)) {
          current[["participant"]]
        } else {
          participant
        },
        time = if (is.null(time)) {
          current[["time"]]
        } else {
          time
        }
      )
      next_state <- normalize_page_state(requested)
      if (!identical(as.integer(next_state), as.integer(current))) {
        freezeReactiveValue(input, "participant_page")
        freezeReactiveValue(input, "time_page")
        freezeReactiveValue(input, "page_navigator")
        page_state(next_state)
      }
      invisible(next_state)
    }

    observe({
      current <- current_page_state()
      requested <- page_state()
      if (!identical(as.integer(current), as.integer(requested))) {
        page_state(current)
      }
    })

    output$participant_pagination <- renderUI({
      value <- base_selection()
      navigator <- available_page_navigator()
      participant_pages <- sort(unique(navigator$participant_page))
      if (length(participant_pages) <= 1L) {
        return(NULL)
      }
      participant_choices <- as.list(as.character(participant_pages))
      participant_starts <- (participant_pages - 1L) *
        value$participants_per_page +
        1L
      participant_ends <- pmin(
        length(value$participants),
        participant_starts + value$participants_per_page - 1L
      )
      names(participant_choices) <- paste0(
        "Participants ",
        participant_starts,
        "\u2013",
        participant_ends,
        " of ",
        length(value$participants)
      )
      current_participant <- current_page_state()[["participant"]]
      tags$div(
        class = "llw-explorer-participant-page-control",
        tags$div(
          class = paste(
            "llw-dashboard-page-axis",
            "llw-dashboard-page-axis--participants",
            "llw-explorer-pager__participants"
          ),
          tags$span(
            class = "visually-hidden",
            "Participant page"
          ),
          dashboard_page_select_input(
            session$ns("participant_page"),
            label = tags$span(
              class = "visually-hidden",
              "Participant page"
            ),
            choices = participant_choices,
            selected = as.character(current_participant),
            width = "100%"
          )
        )
      )
    })
    outputOptions(
      output,
      "participant_pagination",
      suspendWhenHidden = FALSE
    )

    output$facet_pagination <- renderUI({
      value <- base_selection()
      # Keep empty cells so participant rows and time columns stay aligned.
      navigator <- page_navigator_data()
      available <- available_page_navigator()
      if (nrow(navigator) <= 1L) {
        return(NULL)
      }
      participant_starts <- (seq_len(value$participant_pages) - 1L) *
        value$participants_per_page +
        1L
      participant_ends <- pmin(
        length(value$participants),
        participant_starts + value$participants_per_page - 1L
      )
      pages <- current_page_state()
      current_participant <- pages[["participant"]]
      current_time <- pages[["time"]]
      participant_pages <- sort(unique(available$participant_page))
      time_pages <- sort(unique(available$time_page[
        available$participant_page == current_participant
      ]))
      time_choices <- as.list(as.character(time_pages))
      names(time_choices) <- value$time_chunks$Label[time_pages]
      navigator_names <- lapply(seq_len(nrow(navigator)), function(index) {
        participant_page <- navigator$participant_page[[index]]
        time_page <- navigator$time_page[[index]]
        current <- identical(participant_page, current_participant) &&
          identical(time_page, current_time)
        label <- paste0(
          "Participants ",
          participant_starts[[participant_page]],
          "\u2013",
          participant_ends[[participant_page]],
          ", ",
          value$time_chunks$Label[[time_page]],
          ", ",
          format(
            navigator$observed_focus_values[[index]],
            big.mark = ",",
            scientific = FALSE
          ),
          " observed focus value(s)",
          if (!navigator$has_data[[index]]) "; unavailable" else ""
        )
        tags$span(
          class = paste(
            "llw-dashboard-page-navigator__cell",
            if (navigator$has_data[[index]]) {
              "llw-dashboard-page-navigator__cell--available"
            } else {
              "llw-dashboard-page-navigator__cell--empty"
            },
            if (current) {
              "llw-dashboard-page-navigator__cell--current"
            }
          ),
          `data-participant-page` = participant_page,
          `data-time-page` = time_page,
          `aria-current` = if (current) "page" else NULL,
          title = label,
          tags$span(class = "visually-hidden", label)
        )
      })
      navigator_values <- paste(
        navigator$participant_page,
        navigator$time_page,
        sep = ":"
      )
      navigator_control <- htmltools::tagAppendAttributes(
        radioButtons(
          session$ns("page_navigator"),
          label = tags$span(
            class = "visually-hidden",
            "Participant and time page map"
          ),
          choiceNames = navigator_names,
          choiceValues = navigator_values,
          selected = paste(current_participant, current_time, sep = ":"),
          inline = TRUE
        ),
        class = "llw-dashboard-page-navigator",
        `aria-label` = "Participant and time page map",
        style = paste0(
          "--llw-time-page-count:",
          value$time_pages,
          ";--llw-participant-page-count:",
          value$participant_pages,
          ";--llw-navigator-width:",
          max(3, min(18, 1.1 * value$time_pages)),
          "rem;--llw-navigator-row-size:",
          max(0.32, min(0.9, 3.5 / value$participant_pages)),
          "rem;"
        )
      )
      navigator_control <- htmltools::tagQuery(navigator_control)$find(
        "input"
      )$filter(function(tag, index) {
        tag$attribs$value %in% navigator_values[!navigator$has_data]
      })$addAttrs(disabled = "disabled")$allTags()
      pagination_class <- paste(
        "llw-dashboard-pagination",
        if (
          length(participant_pages) > 1L &&
            length(time_pages) > 1L
        ) {
          "llw-dashboard-pagination--2d"
        } else {
          "llw-dashboard-pagination--single"
        },
        if (length(participant_pages) <= 1L) {
          "llw-dashboard-pagination--time-only"
        } else if (length(time_pages) <= 1L) {
          "llw-dashboard-pagination--participants-only"
        }
      )
      tags$div(
        class = paste(pagination_class, "llw-explorer-pager__dock"),
        tags$div(
          class = "llw-explorer-pager__main",
          navigator_control,
          if (length(time_pages) > 1L) {
            tags$div(
              class = paste(
                "llw-dashboard-page-axis llw-dashboard-page-axis--time",
                "llw-explorer-pager__time"
              ),
              tags$span(
                class = "visually-hidden",
                "Time page"
              ),
              actionButton(
                session$ns("time_previous"),
                label = tagList(
                  tags$span(
                    class = "llw-dashboard-time-page-button__icons",
                    `aria-hidden` = "true",
                    icon("arrow-left"),
                    icon("calendar")
                  ),
                  tags$span(
                    class = "visually-hidden",
                    "Previous time page"
                  )
                ),
                title = "Show the previous time page",
                disabled = identical(current_time, time_pages[[1L]]),
                class = paste(
                  "llw-dashboard-time-page-button",
                  "llw-dashboard-time-page-button--previous",
                  "btn-secondary"
                )
              ),
              tags$div(
                class = "llw-dashboard-time-page-control",
                dashboard_page_select_input(
                  session$ns("time_page"),
                  label = tags$span(
                    class = "visually-hidden",
                    "Time page"
                  ),
                  choices = time_choices,
                  selected = as.character(current_time),
                  width = "100%"
                )
              ),
              actionButton(
                session$ns("time_next"),
                label = tagList(
                  tags$span(
                    class = "llw-dashboard-time-page-button__icons",
                    `aria-hidden` = "true",
                    icon("calendar"),
                    icon("arrow-right")
                  ),
                  tags$span(
                    class = "visually-hidden",
                    "Next time page"
                  )
                ),
                title = "Show the next time page",
                disabled = identical(
                  current_time,
                  time_pages[[length(time_pages)]]
                ),
                class = paste(
                  "llw-dashboard-time-page-button",
                  "llw-dashboard-time-page-button--next",
                  "btn-secondary"
                )
              )
            )
          } else {
            NULL
          }
        )
      )
    })
    outputOptions(output, "facet_pagination", suspendWhenHidden = FALSE)

    observeEvent(
      list(
        input$participants,
        input$show_all_participants,
        input$time_basis,
        input$days_per_page
      ),
      {
        set_page_state(time = 1L)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$measurement_window,
      {
        current <- suppressWarnings(as.integer(input$measurement_window))
        if (length(current) < 2L || anyNA(current[1:2])) return()
        current <- current[1:2]
        previous <- previous_measurement_window()
        previous_measurement_window(current)
        if (is.null(previous) || identical(current, previous)) return()
        lower_changed <- !identical(current[[1L]], previous[[1L]])
        upper_changed <- !identical(current[[2L]], previous[[2L]])
        if (lower_changed || !upper_changed) {
          set_page_state(time = 1L)
        } else {
          set_page_state(time = base_selection()$time_pages)
        }
      },
      ignoreInit = FALSE,
      ignoreNULL = TRUE
    )

    observeEvent(
      input$date_window,
      {
        if (length(input$date_window) < 2L) return()
        current <- c(
          dashboard_date_value(input$date_window[[1L]], as.Date(NA)),
          dashboard_date_value(input$date_window[[2L]], as.Date(NA))
        )
        if (length(current) < 2L || anyNA(current)) return()
        previous <- previous_date_window()
        previous_date_window(current)
        if (is.null(previous) || identical(current, previous)) return()
        lower_changed <- !identical(current[[1L]], previous[[1L]])
        upper_changed <- !identical(current[[2L]], previous[[2L]])
        if (lower_changed || !upper_changed) {
          set_page_state(time = 1L)
        } else {
          set_page_state(time = base_selection()$time_pages)
        }
      },
      ignoreInit = FALSE,
      ignoreNULL = TRUE
    )

    observeEvent(
      list(
        input$participants,
        input$show_all_participants,
        input$participants_per_page
      ),
      {
        set_page_state(participant = 1L)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$participant_page,
      {
        set_page_state(participant = input$participant_page)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$time_page,
      {
        set_page_state(time = input$time_page)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$page_navigator,
      {
        value <- as.character(input$page_navigator %||% "")
        pages <- strsplit(value, ":", fixed = TRUE)[[1L]]
        if (length(pages) != 2L) return()
        participant_page <- suppressWarnings(as.integer(pages[[1L]]))
        time_page <- suppressWarnings(as.integer(pages[[2L]]))
        if (is.na(participant_page) || is.na(time_page)) return()
        navigator <- page_navigator_data()
        if (
          !any(
            navigator$has_data &
              navigator$participant_page == participant_page &
              navigator$time_page == time_page
          )
        )
          return()
        set_page_state(
          participant = participant_page,
          time = time_page
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$participant_previous,
      {
        current <- current_page_state()[["participant"]]
        pages <- sort(unique(available_page_navigator()$participant_page))
        index <- match(current, pages)
        if (!is.na(index) && index > 1L) {
          set_page_state(participant = pages[[index - 1L]])
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$participant_next,
      {
        current <- current_page_state()[["participant"]]
        pages <- sort(unique(available_page_navigator()$participant_page))
        index <- match(current, pages)
        if (!is.na(index) && index < length(pages)) {
          set_page_state(participant = pages[[index + 1L]])
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$time_previous,
      {
        current <- current_page_state()
        navigator <- available_page_navigator()
        pages <- sort(unique(navigator$time_page[
          navigator$participant_page == current[["participant"]]
        ]))
        index <- match(current[["time"]], pages)
        if (!is.na(index) && index > 1L) {
          set_page_state(time = pages[[index - 1L]])
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$time_next,
      {
        current <- current_page_state()
        navigator <- available_page_navigator()
        pages <- sort(unique(navigator$time_page[
          navigator$participant_page == current[["participant"]]
        ]))
        index <- match(current[["time"]], pages)
        if (!is.na(index) && index < length(pages)) {
          set_page_state(time = pages[[index + 1L]])
        }
      },
      ignoreInit = TRUE
    )

    selection <- reactive({
      value <- data_snapshot()
      pages <- current_page_state()
      dashboard_plot_selection(
        value,
        participants = input$participants %||% character(),
        show_all = input$show_all_participants %||% FALSE,
        date_window = input$date_window %||%
          dashboard_default_date_window(value),
        facet_page = pages[["participant"]],
        participants_per_page = participants_per_page(),
        limits = limits,
        time_basis = time_basis(),
        measurement_window = input$measurement_window,
        view_mode = view_mode(),
        time_page = pages[["time"]],
        days_per_page = days_per_page(),
        focus_view = explore_data_view()
      )
    })

    data_preview <- reactive({
      dashboard_plot_preview(
        data_snapshot(),
        selection(),
        limits = limits,
        focus_view = explore_data_view()
      )
    })
    preview <- reactive({
      value <- data_preview()
      focus <- explore_focus_view()
      value$focus_label <- focus$focus_label
      value$focus_unit <- focus$focus_unit
      value
    })

    resolved_color_mode <- reactive({
      value <- color_mode()
      if (
        is.character(value) &&
          length(value) == 1L &&
          value %in% c("light", "dark")
      ) {
        value
      } else {
        "light"
      }
    })

    output$dashboard_error <- renderUI({
      value <- snapshot_result()
      if (is.null(value)) return(tags$p("Choose an example in Session datasets or open Import."))
      if (!inherits(value, "error")) return(NULL)
      llw_status_callout(
        "error",
        llw_public_message(value),
        heading = "Dashboard unavailable",
        live = TRUE
      )
    })

    output$dashboard_switch_status <- renderUI({
      state <- dashboard_switch_state()
      if (is.null(state)) return(NULL)
      if (isTRUE(state$active)) {
        return(llw_status_callout(
          "running",
          state$message,
          heading = paste("Switching to", state$target),
          live = TRUE,
          compact = TRUE
        ))
      }
      if (identical(state$state, "error")) {
        return(llw_status_callout(
          "error",
          state$message,
          heading = paste("Could not switch to", state$target),
          live = TRUE,
          compact = TRUE
        ))
      }
      NULL
    })

    # The session indicator announces the matching view after the browser
    # settles. A success toast here could outlive a removed recording.
    output$dataset_name <- renderUI({
      value <- snapshot()
      tags$h1(value$record$display_name)
    })
    output$dataset_id <- renderText(snapshot()$record$id)
    output$revision <- renderText(paste0("r", snapshot()$record$revision))
    output$prepared_timezone <- renderText(snapshot()$display_timezone)
    output$source_timezone <- renderText({
      timezone <- snapshot()$source_timezone
      if (
        is.character(timezone) &&
          length(timezone) == 1L &&
          !is.na(timezone) &&
          nzchar(timezone)
      ) {
        timezone
      } else {
        "not specified"
      }
    })
    output$raw_rows <- renderText(format(
      nrow(snapshot()$raw_data),
      big.mark = ",",
      scientific = FALSE
    ))
    output$prepared_rows <- renderText(format(
      nrow(snapshot()$prepared_data),
      big.mark = ",",
      scientific = FALSE
    ))
    # A matched value can be present at a timestamp created for a gap.
    # Row counts describe the column. Coverage still needs recorded samples.
    matched_focus <- reactive({
      record <- snapshot()$record
      if (!length(record$recipe$steps)) return(NULL)
      variable <- selected_focus_variable()
      if (is.null(variable)) return(NULL)
      lineage <- preparation_variable_lineage(record$recipe)[[variable]]
      if (is.null(lineage) || !identical(lineage$history[[1L]]$type, "match_table"))
        return(NULL)
      view <- preprocessed_focus_view()
      values <- view$data[[variable]]
      gaps <- coverage_generated(view$data, seq_along(values))
      list(variable = variable, rows = length(values), missing = sum(is.na(values)),
        clock = point_clock_note(record$recipe, lineage),
        filled = sum(gaps & is.finite(values)))
    })
    output$channel_scope <- renderUI({
      record <- snapshot()$record
      matched <- matched_focus()
      appended <- length(record$provenance$append_merge$source_records) > 0L
      if (is.null(matched) && !appended) return(NULL)
      focus <- preprocessed_focus_view()
      tags$div(class = "small mb-2 text-break", role = "status",
        if (!is.null(matched)) tags$div(
          tags$strong(paste(matched$variable, "\u00b7", session_number(matched$rows),
            "prepared rows \u00b7", session_number(matched$missing),
            if (matched$missing == 1) "missing value." else "missing values.")),
          if (matched$filled > 0L)
            paste("Coverage excludes", session_number(matched$filled),
              if (matched$filled == 1L) "gap row with a value." else "gap rows with values.")
          else if (!is.null(matched$clock)) "Coverage uses the recording clock. Unmatched times count as gaps."
          else "Coverage counts recorded timestamps with a value.",
          matched$clock
        ),
        if (appended) tags$div(
          tags$strong(paste(focus$focus_variable, "\u00b7 All prepared participants.")),
          dashboard_channel_text(focus$coverage, summary_coverage_minimum(record)))
      )
    })
    output$summary_participants <- renderUI({
      count <- length(snapshot()$participants)
      dashboard_value_box(
        "Participants",
        format(count, big.mark = ",", scientific = FALSE),
        "users",
        "Number of distinct participant IDs in the pre-processed data."
      )
    })
    output$summary_date_span <- renderUI({
      endpoints <- strsplit(
        dashboard_compact_span_label(snapshot()),
        " \u2013 ",
        fixed = TRUE
      )[[1L]]
      dashboard_value_box(
        "Date span",
        paste(
          gsub(" ", "\u00a0", endpoints, fixed = TRUE),
          collapse = " \u2013 "
        ),
        "calendar",
        paste(
          dashboard_span_label(snapshot()),
          "Earliest through latest participant-local date, displayed in the",
          "dataset analysis timezone.",
          sep = ". "
        )
      )
    })
    output$summary_sampling <- renderUI({
      dashboard_value_box(
        "Sampling",
        dashboard_sampling_label(snapshot()$prepared_quality),
        "history",
        paste(
          "Distinct dominant timestamp epochs estimated per participant.",
          "Irregular timestamps are reported separately."
        )
      )
    })
    # The browser echoes the initial focus and basis after the card appears.
    # Replacing an unchanged card closes its popover during the first click.
    missingness_selection <- reactiveVal(NULL)
    observe({
      signature <- active_snapshot_signature()
      missingness_selection(if (!is.null(signature)) list(
        signature = signature, focus = selected_focus_variable(), scope = missingness_scope()
      ))
    })
    output$summary_missingness <- renderUI({
      req(missingness_selection())
      value <- preprocessed_focus_view()
      scope <- missingness_scope()
      missingness <- value$missingness[
        value$missingness$scope == scope,
        ,
        drop = FALSE
      ]
      req(nrow(missingness) == 1L)
      missing_count <- missingness$missing_count[[1L]]
      missing_percent <- missingness$missing_percent[[1L]]
      display <- if (
        !is.finite(missing_count) ||
          !is.finite(missing_percent)
      ) {
        "Not estimable"
      } else {
        paste0(
          format(missing_count, big.mark = ",", scientific = FALSE),
          " (",
          format(round(missing_percent, 2), trim = TRUE, nsmall = 2),
          "%)"
        )
      }
      diagnostic <- if (
        is.finite(missingness$off_grid_count[[1L]]) &&
          missingness$off_grid_count[[1L]] > 0
      ) {
        paste0(
          " ",
          format(
            missingness$off_grid_count[[1L]],
            big.mark = ",",
            scientific = FALSE
          ),
          " irregular interval(s) are reported separately and are not ",
          "automatically treated as missing."
        )
      } else {
        ""
      }
      matched <- !is.null(matched_focus())
      dashboard_value_box(
        if (matched) "Coverage gaps" else paste0("Missing ", value$focus_variable),
        tagList(display, tags$span(class = "cov-basis",
          switch(scope, recorded = if (matched) "Prepared timestamps" else "Recorded timestamps",
            regular = "Recording span", full_days = "Full local days"),
          if (is.finite(missingness$expected_count[[1L]]))
            paste0(" \u00b7 ", session_number(missingness$expected_count[[1L]]),
              if (scope == "recorded") " times" else " slots"))),
        "question-circle",
        paste0(
          missingness$label[[1L]],
          ". ",
          if (matched && scope == "recorded") "Each distinct timestamp in the prepared recording counts once." else
            missingness$denominator[[1L]],
          if (matched) paste0(" A time is covered when a recorded row has a finite value for ",
            value$focus_variable, ". A match on a gap row adds no observation.") else
            " Missingness concerns the selected pre-processed focus metric only.",
          diagnostic
        ),
        control = htmltools::tagAppendAttributes(
          bslib::popover(
            tags$button(
              type = "button",
              class = paste(
                "btn btn-sm btn-outline-secondary",
                "llw-dashboard-missingness-trigger"
              ),
              title = paste0(
                if (matched) "Change coverage denominator (current: " else "Change missingness denominator (current: ",
                missingness$label[[1L]],
                ")"
              ),
              `aria-label` = paste0(
                if (matched) "Change coverage denominator, current selection: " else "Change missingness denominator; current selection: ",
                missingness$label[[1L]]
              ),
              icon("chevron-down")
            ),
            title = if (matched) "Coverage denominator" else "Missingness denominator",
            placement = "bottom",
            tags$div(
              class = "llw-dashboard-missingness-popover",
              radioButtons(
                session$ns("missingness_scope"),
                label = NULL,
                choices = c(
                  stats::setNames("recorded", if (matched) "Based on prepared timestamps" else "Based on observations"),
                  "Based on observed time span" = "regular",
                  "Based on full observed days" = "full_days"
                ),
                selected = scope
              )
            )
          ),
          class = "llw-dashboard-missingness-scope"
        )
      )
    }) |>
      bindEvent(missingness_selection(), ignoreNULL = FALSE)

    output$explore_context <- renderUI({
      value <- explore_focus_view()
      chosen <- selection()
      page_note <- NULL
      if (length(snapshot()$record$provenance$append_merge$source_records)) {
        d <- value$coverage
        page <- d[dashboard_rows_in_windows(d$Id, d$Date, chosen$participant_windows), , drop = FALSE]
        if (nrow(page) && any(page$Status == channel_absence)) {
          ids <- unique(page$Id[page$Status == channel_absence])
          page_note <- if (all(page$Status == channel_absence))
            " No channel on this page. Choose another participant or measurement."
          else paste0(" No channel on this page for ", paste(utils::head(ids, 3L), collapse = ", "),
            if (length(ids) > 3L) paste0(" and ", length(ids) - 3L, " more"), ".")
        }
      }
      resolved <- if (identical(chosen$mode, "detailed")) {
        "Detailed timeline"
      } else {
        "Focus coverage overview"
      }
      resolved_label <- if (identical(chosen$view_mode, "auto")) {
        paste0(resolved, " (automatic)")
      } else {
        paste0(resolved, " (selected)")
      }
      resolved_detail <- if (!identical(chosen$view_mode, "auto")) {
        paste(resolved, "was selected explicitly.")
      } else if (identical(chosen$mode, "detailed")) {
        paste0(
          "Automatic chose the detailed timeline because the longest ",
          "available focus-metric span in scope is ",
          chosen$available_span_days,
          " day(s)."
        )
      } else {
        paste0(
          "Automatic chose the focus coverage overview because the longest ",
          "available focus-metric span in scope is ",
          chosen$available_span_days,
          " day(s)."
        )
      }
      tags$p(
        class = "llw-secondary small mb-0",
        tags$span(paste0(
          "Showing ",
          tolower(value$stage_label),
          " \u00b7 focus metric ",
          if (!identical(value$focus_label, value$focus_variable)) {
            paste0(value$focus_label, " [", value$focus_variable, "]")
          } else {
            value$focus_variable
          },
          " \u00b7 ",
          value$focus_unit,
          " \u00b7 "
        )),
        tooltip2(
          tags$span(
            class = "llw-dashboard-resolved-view",
            icon(
              if (identical(chosen$mode, "detailed")) {
                "chart-line"
              } else {
                "table-list"
              }
            ),
            paste0(resolved_label, ".")
          ),
          resolved_detail,
          placement = "bottom"
        ),
        page_note,
        if (identical(value$data_stage, "source")) {
          dashboard_source_focus_note(snapshot(), selected_focus_variable())
        }
      )
    })

    # Mount the selectors when the display changes between coverage and
    # timeline. Rebuilding them on every click can send stale selections
    # back from the browser while a previous plot is still being drawn.
    timeline_controls <- reactiveVal(FALSE)
    observe({
      req(identical(active_panel(), "dashboard"),
        identical(input$dashboard_tabs %||% "explore", "explore"))
      timeline_controls(identical(selection()$mode, "detailed"))
    })
    output$scale_control <- renderUI({
      if (!timeline_controls()) return(NULL)
      selectInput(
        session$ns("plot_scale"),
        "Scale",
        choices = c(
          "Symlog" = "symlog",
          "Linear" = "linear",
          "Logarithmic" = "log"
        ),
        selected = isolate(plot_scale_preference() %||% view_recommendation()$plot_scale),
        selectize = FALSE
      )
    })

    output$symlog_threshold_control <- renderUI({
      if (
        !timeline_controls() ||
          !identical(plot_scale(), "symlog")
      ) {
        return(NULL)
      }
      selectInput(
        session$ns("symlog_threshold"),
        "Symlog linear range",
        choices = c(
          "\u00b110" = "10",
          "\u00b11 (default)" = "1",
          "\u00b10.1" = "0.1",
          "\u00b10.01" = "0.01",
          "\u00b10.001" = "0.001"
        ),
        selected = as.character(
          isolate(symlog_threshold_preference() %||% view_recommendation()$symlog_threshold)
        ),
        selectize = FALSE
      )
    })

    output$log_omission_badge <- renderUI({
      if (
        !identical(selection()$mode, "detailed") ||
          !identical(plot_scale(), "log")
      ) {
        return(NULL)
      }
      values <- preview()$data[["Value"]]
      zero_count <- sum(values == 0, na.rm = TRUE)
      negative_count <- sum(values < 0, na.rm = TRUE)
      omitted_count <- zero_count + negative_count
      detail <- tags$div(
        tags$ul(
          class = "mb-1 ps-3",
          tags$li(
            format(zero_count, big.mark = ",", scientific = FALSE),
            " exact zero value(s)"
          ),
          tags$li(
            format(negative_count, big.mark = ",", scientific = FALSE),
            " negative value(s)"
          )
        ),
        tags$p(
          class = "mb-0",
          paste(
            "Both counts are omitted from this logarithmic display only.",
            "The recorded values remain unchanged."
          )
        )
      )
      tooltip2(
        tags$span(
          class = paste(
            "badge llw-log-omission-badge",
            if (omitted_count > 0L) {
              "text-bg-warning"
            } else {
              "text-bg-success"
            }
          ),
          paste(
            format(omitted_count, big.mark = ",", scientific = FALSE),
            if (omitted_count == 1L) "value omitted" else "values omitted"
          )
        ),
        detail,
        placement = "bottom"
      )
    })

    output$y_range_control <- renderUI({
      if (!timeline_controls()) return(NULL)
      bslib::popover(
        trigger = tags$button(
          type = "button",
          class = paste(
            "btn btn-sm btn-outline-secondary",
            "llw-dashboard-y-range-trigger"
          ),
          icon("sliders"),
          "Y range"
        ),
        title = "Manual y-axis range",
        placement = "bottom",
        tags$div(
          class = "llw-dashboard-y-range",
          radioButtons(
            session$ns("y_axis_scope"),
            "Automatic range",
            choices = c(
              "Shared across pages" = "shared",
              "Fit the current page" = "page"
            ),
            selected = isolate(input$y_axis_scope %||% "shared")
          ),
          uiOutput(session$ns("symlog_threshold_control")),
          textInput(
            session$ns("y_axis_min"),
            "Minimum (optional)",
            value = isolate(input$y_axis_min %||% "")
          ),
          textInput(
            session$ns("y_axis_max"),
            "Maximum (optional)",
            value = isolate(input$y_axis_max %||% "")
          ),
          tags$p(
            class = "llw-secondary small mb-0",
            "Leave either field blank to retain the automatic limit."
          )
        )
      )
    })

    output$plot_mode <- renderUI({
      value <- selection()
      resolved <- if (identical(value$mode, "detailed")) {
        "Detailed timeline"
      } else {
        "Focus coverage overview"
      }
      label <- if (identical(value$view_mode, "auto")) {
        paste("Automatic", "\u2192", resolved)
      } else {
        resolved
      }
      explanation <- if (!identical(value$view_mode, "auto")) {
        paste(resolved, "was selected explicitly.")
      } else if (identical(value$mode, "detailed")) {
        paste0(
          "Automatic chose the detailed timeline because no selected ",
          "participant has more than ",
          value$available_span_days,
          " day(s) of available focus-metric data in the selected scope."
        )
      } else {
        paste0(
          "Automatic chose the coverage overview because at least one selected ",
          "participant spans ",
          value$available_span_days,
          " day(s) of available focus-metric data in the selected scope."
        )
      }
      tooltip2(
        tags$span(class = "llw-dashboard-resolved-view", label),
        explanation,
        placement = "bottom"
      )
    })

    observeEvent(
      input$plot_scale,
      {
        plot_scale_preference(dashboard_plot_scale_value(input$plot_scale))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$symlog_threshold,
      {
        symlog_threshold_preference(
          dashboard_symlog_threshold_value(input$symlog_threshold)
        )
      },
      ignoreInit = TRUE
    )

    plot_scale <- reactive({
      dashboard_plot_scale_value(
        plot_scale_preference(),
        fallback = view_recommendation()$plot_scale
      )
    })

    symlog_threshold <- reactive({
      dashboard_symlog_threshold_value(
        symlog_threshold_preference(),
        fallback = view_recommendation()$symlog_threshold
      )
    })

    y_axis_limits <- reactive({
      dashboard_y_axis_limits(
        minimum = input$y_axis_min,
        maximum = input$y_axis_max,
        scale = plot_scale()
      )
    })

    y_axis_scope <- reactive({
      value <- input$y_axis_scope %||% "shared"
      if (value %in% c("shared", "page")) value else "shared"
    })

    recommendation_state <- reactive({
      state <- dashboard_recommendation_state(
        selection(),
        view_recommendation(),
        plot_scale = plot_scale(),
        symlog_threshold = symlog_threshold()
      )
      range <- y_axis_limits()
      if (isTRUE(range$active)) {
        state$active <- FALSE
        state$differences <- unique(c(
          state$differences,
          "manual y-axis range"
        ))
      }
      if (!identical(y_axis_scope(), "shared")) {
        state$active <- FALSE
        state$differences <- unique(c(
          state$differences,
          "page-specific y-axis range"
        ))
      }
      state
    })

    output$show_all_warning <- renderUI({
      value <- selection()
      warning <- value$show_all_warning
      if (!isTRUE(value$show_all) || is.null(warning)) return(NULL)
      tooltip2(
        tags$div(
          class = paste(
            "llw-dashboard-participant-scope--all",
            "llw-participant-scope__all"
          ),
          role = "status",
          tabindex = "0",
          icon("users"),
          tags$span(
            tags$strong(
              paste(
                "All",
                format(
                  length(value$participants),
                  big.mark = ",",
                  scientific = FALSE
                ),
                "participants"
              )
            ),
            tags$small(
              paste0(
                value$participant_pages,
                " page(s) \u00b7 max ",
                value$participants_per_page,
                "/page"
              )
            )
          )
        ),
        warning,
        placement = "right"
      )
    })

    output$dashboard_plot <- renderPlot(
      {
        value <- preview()
        if (identical(value$mode, "detailed")) {
          focus_values <- value$data[["Value"]]
          has_focus <- any(
            !is.na(focus_values) &
              if (is.numeric(focus_values)) {
                is.finite(focus_values)
              } else {
                rep(TRUE, length(focus_values))
              }
          )
          validate(need(
            has_focus,
            paste(
              "No focus measurements are available for this participant and",
              "time page. Move to another participant or time page."
            )
          ))
          range <- y_axis_limits()
          validate(need(is.null(range$message), range$message))
          plot_dashboard_timeline(
            snapshot(),
            value,
            mode = resolved_color_mode(),
            scale = plot_scale(),
            symlog_threshold = symlog_threshold(),
            y_limits = range,
            y_scope = y_axis_scope()
          )
        } else {
          plot_dashboard_availability(
            snapshot(),
            value,
            mode = resolved_color_mode()
          )
        }
      },
      height = function() {
        dashboard_plot_height(preview())
      },
      res = 96
    )

    output$provenance_table <- renderTable(
      dashboard_provenance_table(snapshot()),
      striped = TRUE,
      bordered = FALSE,
      spacing = "s"
    )
    output$appended_source_metadata <- renderUI({
      dashboard_appended_source_metadata_ui(
        snapshot()$append_sources,
        heading_id = session$ns("appended_sources_heading")
      )
    })
    output$state_table <- renderTable(
      dashboard_state_table(snapshot()),
      striped = TRUE,
      bordered = FALSE,
      spacing = "s"
    )

    preprocessed_integrity_item <- function(
      check,
      title,
      status,
      summary,
      detail
    ) {
      tags$div(
        class = paste(
          "llw-preprocessed-integrity__item",
          paste0("llw-preprocessed-integrity__item--", status),
          "list-group-item"
        ),
        role = "listitem",
        `data-check` = check,
        `data-status` = status,
        tags$div(
          class = "llw-preprocessed-integrity__item-heading",
          tags$h3(class = "h6 mb-0", title),
          raw_import_diagnostic_status_ui(status)
        ),
        tags$p(
          class = "llw-preprocessed-integrity__summary mb-1",
          summary
        ),
        tags$p(
          class = "llw-preprocessed-integrity__detail llw-secondary small mb-0",
          detail
        )
      )
    }

    output$preprocessed_integrity <- renderUI({
      value <- snapshot()
      data <- value$prepared_data
      source <- value$raw_data
      focus <- selected_focus_variable()
      count_label <- function(number) {
        format(number, big.mark = ",", scientific = FALSE, trim = TRUE)
      }

      row_count <- nrow(data)
      source_row_count <- nrow(source)
      row_delta <- row_count - source_row_count
      row_status <- if (row_count == 0L) {
        "warning"
      } else if (
        row_delta != 0L &&
          (isTRUE(value$recipe$unchanged) ||
            value$recipe$step_count == 0L)
      ) {
        "warning"
      } else if (row_delta == 0L) {
        "pass"
      } else {
        "information"
      }
      row_difference <- if (row_delta == 0L) {
        "the row count matches the source"
      } else {
        direction <- if (row_delta > 0L) "more" else "fewer"
        paste(
          count_label(abs(row_delta)),
          direction,
          "row(s) than the source"
        )
      }
      row_detail <- if (row_delta == 0L) {
        paste(
          "Equal row counts do not imply equal values; recipe provenance",
          "below remains authoritative."
        )
      } else if (value$recipe$step_count > 0L) {
        paste(
          "A changed row count can be valid when it is explained by committed",
          "filtering, aggregation, or expansion steps."
        )
      } else {
        paste(
          "No committed recipe step explains this row-count difference.",
          "Review the active result before analysis."
        )
      }

      id_present <- "Id" %in% names(data)
      id_values <- if (id_present) as.character(data$Id) else character()
      missing_identity <- if (id_present) {
        sum(is.na(id_values) | !nzchar(trimws(id_values)))
      } else {
        row_count
      }
      participant_count <- if (id_present) {
        length(unique(id_values[
          !is.na(id_values) &
            nzchar(trimws(id_values))
        ]))
      } else {
        0L
      }
      identity_status <- if (
        !id_present ||
          missing_identity > 0L ||
          participant_count == 0L
      ) {
        "warning"
      } else {
        "pass"
      }

      datetime_present <- "Datetime" %in% names(data)
      datetime_is_posix <- datetime_present &&
        inherits(data$Datetime, "POSIXct")
      datetime_numeric <- if (datetime_is_posix) {
        as.numeric(data$Datetime)
      } else {
        rep(NA_real_, row_count)
      }
      missing_datetime <- if (datetime_present) {
        sum(is.na(data$Datetime))
      } else {
        row_count
      }
      nonfinite_datetime <- if (datetime_is_posix) {
        sum(!is.na(datetime_numeric) & !is.finite(datetime_numeric))
      } else {
        0L
      }
      valid_key <- id_present &&
        datetime_is_posix
      duplicate_keys <- if (isTRUE(valid_key)) {
        usable <- !is.na(id_values) &
          nzchar(trimws(id_values)) &
          is.finite(datetime_numeric)
        if (any(usable)) {
          sum(duplicated(data.frame(
            Id = id_values[usable],
            Datetime = datetime_numeric[usable],
            stringsAsFactors = FALSE
          )))
        } else {
          0L
        }
      } else {
        NA_integer_
      }
      timestamp_status <- if (
        !datetime_is_posix ||
          missing_datetime > 0L ||
          nonfinite_datetime > 0L ||
          is.na(duplicate_keys) ||
          duplicate_keys > 0L
      ) {
        "warning"
      } else {
        "pass"
      }

      focus_present <- focus %in% names(data)
      focus_numeric <- focus_present && is.numeric(data[[focus]])
      focus_values <- if (focus_numeric) {
        data[[focus]]
      } else {
        rep(NA_real_, row_count)
      }
      mapped <- channel_mask(value$record, data, focus)
      if (!is.null(mapped)) focus_values <- focus_values[mapped]
      focus_missing <- sum(is.na(focus_values))
      focus_nonfinite <- sum(
        !is.na(focus_values) &
          !is.finite(focus_values)
      )
      focus_finite <- sum(is.finite(focus_values))
      focus_status <- if (
        !focus_numeric ||
          focus_finite == 0L ||
          focus_nonfinite > 0L
      ) {
        "warning"
      } else if (focus_missing > 0L) {
        "information"
      } else {
        "pass"
      }

      recipe_unexplained <- !isTRUE(value$recipe$unchanged) &&
        value$recipe$step_count == 0L
      recipe_status <- if (recipe_unexplained) {
        "warning"
      } else if (isTRUE(value$recipe$unchanged)) {
        "pass"
      } else {
        "information"
      }

      tags$div(
        class = paste(
          "llw-preprocessed-integrity__list",
          "list-group list-group-flush"
        ),
        role = "list",
        preprocessed_integrity_item(
          "rows",
          "Active rows",
          row_status,
          paste0(
            count_label(row_count),
            " active row(s); ",
            row_difference,
            "."
          ),
          row_detail
        ),
        preprocessed_integrity_item(
          "identity",
          "Participant identity",
          identity_status,
          paste0(
            count_label(participant_count),
            " participant identity value(s); ",
            count_label(missing_identity),
            " row(s) have a missing or blank Id."
          ),
          paste(value$grouping$label, value$grouping$detail)
        ),
        preprocessed_integrity_item(
          "timestamps",
          "Participant timestamps",
          timestamp_status,
          paste0(
            if (datetime_is_posix) "POSIXct timestamps; " else
              "Datetime is not POSIXct; ",
            count_label(missing_datetime + nonfinite_datetime),
            " missing or non-finite timestamp(s); ",
            if (is.na(duplicate_keys)) {
              "duplicate keys not estimable."
            } else {
              paste0(
                count_label(duplicate_keys),
                " repeated participant\u2013timestamp key(s)."
              )
            }
          ),
          paste(
            "Checks the active Id-Datetime key after recipe application.",
            "Repeated keys are reported for review and are not removed here."
          )
        ),
        preprocessed_integrity_item(
          "focus",
          paste("Focus metric:", focus),
          focus_status,
          paste0(
            count_label(focus_finite),
            " finite value(s); ",
            count_label(focus_missing),
            " missing; ",
            count_label(focus_nonfinite),
            " non-finite.",
            if (!is.null(mapped)) paste0(" ", count_label(sum(!mapped)), " rows without this channel.")
          ),
          paste(
            "Missing values can be an intentional result of masking. Exact",
            "zero remains a valid finite observation and is not called missing."
          )
        ),
        preprocessed_integrity_item(
          "recipe",
          "Recipe traceability",
          recipe_status,
          paste0(
            value$recipe$label,
            "; ",
            count_label(value$recipe$enabled_count),
            " enabled step(s), revision r",
            value$recipe$dataset_revision,
            "."
          ),
          paste(value$recipe$detail, value$grouping$detail)
        )
      )
    })

    coverage_total <- function(column) {
      values <- preprocessed_focus_view()$coverage[[column]]
      if (length(values) == 0L || all(is.na(values))) return(NA_real_)
      sum(values, na.rm = TRUE)
    }

    quality_box <- function(title, value, icon_name, explanation) {
      display <- if (is.na(value)) {
        "Not estimable"
      } else {
        format(value, big.mark = ",", scientific = FALSE)
      }
      outcome <- if (is.na(value)) {
        "Review"
      } else if (value == 0) {
        "None detected"
      } else {
        "Review"
      }
      dashboard_value_box(
        title,
        display,
        icon_name,
        explanation,
        tone = dashboard_quality_tone(value),
        outcome = outcome
      )
    }

    output$quality_explicit_missing <- renderUI({
      focus <- preprocessed_focus_view()$focus_variable
      quality_box(
        paste0("Explicit missing ", focus, " epochs"),
        coverage_total("Explicit missing focus epochs"),
        "minus-circle",
        paste(
          "Timestamps without a usable value, including rows added for previously implicit gaps.",
          "At tied times a usable reading takes precedence."
        )
      )
    })
    output$quality_implicit_gaps <- renderUI({
      quality_box(
        "Implicit gap epochs",
        coverage_total("Implicit gap epochs"),
        "arrows-alt",
        paste(
          "Complete dominant-epoch positions absent between consecutive",
          "timestamps, plus unrecorded full-day boundary epochs. Ordinary",
          "phase shifts do not count. Zero is a positive result."
        )
      )
    })
    output$quality_irregular <- renderUI({
      quality_box(
        "Timing-jitter intervals",
        coverage_total("Irregular timestamps"),
        "shuffle",
        paste(
          "Consecutive timestamp intervals that are not a whole multiple of",
          "the participant's dominant epoch. They are reported separately,",
          "not treated as missing. Zero is a positive result."
        )
      )
    })
    output$quality_dst <- renderUI({
      value <- preprocessed_focus_view()$quality$summary$dst_transitions
      if (is.null(value) || length(value) != 1L) value <- NA_real_
      quality_box(
        "DST transitions",
        as.numeric(value),
        "clock",
        paste(
          "Detected daylight-saving transitions requiring local-time review.",
          "Zero is shown as a positive result."
        )
      )
    })

    output$quality_note <- renderUI({
      value <- preprocessed_focus_view()$quality
      if (length(value$warnings) == 0L) {
        return(llw_status_callout(
          "complete",
          paste(
            "No quality warning is recorded for the active pre-processed",
            "table. Darkness, missing sensor values, gaps, non-wear, and sleep",
            "remain distinct states."
          ),
          heading = "Pre-processed quality checks",
          compact = TRUE
        ))
      }
      llw_status_callout(
        "warning",
        paste(
          length(value$warnings),
          "recorded warning(s):",
          paste(value$warnings, collapse = " | ")
        ),
        heading = "Pre-processed quality checks need review",
        compact = TRUE
      )
    })

    output$merged_import_note <- renderUI({
      if (
        !identical(
          snapshot()$record$source_manifest$source_type,
          "append_merge"
        )
      ) {
        return(tags$p(
          class = "llw-secondary small",
          "These checks describe the immutable imported source table."
        ))
      }
      llw_status_callout(
        "idle",
        paste(
          "For an appended dataset, these checks are recomputed on the combined",
          "source table. Source-specific manifests and checks remain retained",
          "under append provenance."
        ),
        heading = "Combined-source checks",
        compact = TRUE
      )
    })

    output$quality_diagnostics <- renderUI({
      raw_import_diagnostics_table_ui(
        snapshot()$quality$diagnostics
      )
    })

    output$variable_inventory <- DT::renderDataTable(
      {
        inventory <- preprocessed_focus_view()$variable_inventory
        widget <- dashboard_datatable(
          inventory,
          "Pre-processed variable inventory and missingness",
          column_visibility = FALSE,
          selection = "single"
        )
        widget$x$options$dom <- "ftip"
        widget$x$options$paging <- TRUE
        widget$x$options$pageLength <- table_contract$page_length
        widget
      },
      server = table_contract$server
    )

    selected_inventory_variable <- reactive({
      row <- input$variable_inventory_rows_selected %||% integer()
      inventory <- preprocessed_focus_view()$variable_inventory
      if (length(row) != 1L || row < 1L || row > nrow(inventory)) return(NULL)
      as.character(inventory$Variable[[row]])
    })

    output$variable_inventory_metadata_action <- renderUI({
      variable <- selected_inventory_variable()
      actionButton(
        session$ns("open_inventory_metadata"),
        if (is.null(variable)) {
          "Select a variable row to explore its metadata"
        } else {
          paste("Explore metadata for", variable)
        },
        icon = icon("up-right-from-square"),
        class = "btn-outline-secondary btn-sm mt-2",
        disabled = is.null(variable)
      )
    })

    observeEvent(
      input$open_inventory_metadata,
      {
        variable <- selected_inventory_variable()
        if (is.null(variable)) return()
        request <- dashboard_variable_metadata(
          snapshot()$record,
          variable
        )$target
        emit_metadata_request(request)
      },
      ignoreInit = TRUE
    )

    output$relationship_context_note <- renderUI({
      relationship <- snapshot()$relationship_view
      if (identical(relationship$state, "ready")) {
        details <- paste(
          nrow(relationship$data),
          "file-group row(s) and",
          length(relationship$added_fields),
          "related field(s)."
        )
        if (length(relationship$warnings) == 0L) {
          return(llw_status_callout(
            "complete",
            details,
            heading = "Related metadata ready",
            compact = TRUE
          ))
        }
        return(llw_status_callout(
          "warning",
          paste(details, paste(relationship$warnings, collapse = " | ")),
          heading = "Related metadata are partial",
          compact = TRUE
        ))
      }
      llw_status_callout(
        if (identical(relationship$state, "error")) "error" else "idle",
        paste(relationship$warnings, collapse = " | "),
        heading = if (identical(relationship$state, "error")) {
          "Related metadata unavailable"
        } else {
          "No row-level relationship table"
        },
        compact = TRUE
      )
    })

    output$relationship_context_table <- DT::renderDataTable(
      {
        relationship <- snapshot()$relationship_view
        if (!identical(relationship$state, "ready")) return(NULL)
        widget <- dashboard_datatable(
          relationship$data,
          paste(
            "Disposable related metadata context by file group; immutable",
            "measurements are not included"
          ),
          column_visibility = FALSE
        )
        widget$x$options$dom <- "ftip"
        widget$x$options$pageLength <- table_contract$page_length
        widget
      },
      server = table_contract$server
    )

    output$coverage_table <- DT::renderDataTable(
      dashboard_datatable(
        dashboard_coverage_display(preprocessed_focus_view()$coverage),
        paste0(
          "Participant-day focus coverage in ",
          snapshot()$display_timezone
        ),
        column_visibility = FALSE
      ),
      server = table_contract$server
    )

    output$prepared_state_note <- renderUI({
      value <- snapshot()
      llw_status_callout(
        if (value$recipe$unchanged) "complete" else "warning",
        paste0(
          value$recipe$detail,
          " Recipe schema v",
          value$recipe$schema_version,
          "; dataset/recipe revision r",
          value$recipe$dataset_revision,
          ". ",
          value$grouping$label,
          ": ",
          value$grouping$detail
        ),
        heading = value$recipe$label,
        compact = TRUE
      )
    })

    output$raw_state_note <- renderUI({
      value <- snapshot()
      llw_status_callout(
        "idle",
        paste0(
          "Source checksum: ",
          value$record$raw_checksum,
          ". This view is not modified by table search, sorting, visibility, ",
          "or pagination. ",
          dashboard_source_focus_note(value, selected_focus_variable()) %||% ""
        ),
        heading = "Immutable source data",
        compact = TRUE
      )
    })

    preprocessed_column_selection <- reactiveVal(list(
      initialized = FALSE,
      selected = character()
    ))
    source_column_selection <- reactiveVal(list(
      initialized = FALSE,
      selected = character()
    ))
    table_schema_revision <- reactiveVal(0L)

    observeEvent(
      snapshot_signature(),
      {
        preprocessed_column_selection(list(
          initialized = FALSE,
          selected = character()
        ))
        source_column_selection(list(
          initialized = FALSE,
          selected = character()
        ))
        updateCheckboxInput(
          session,
          "preprocessed_main_only",
          value = TRUE
        )
        updateCheckboxInput(session, "source_main_only", value = TRUE)
        table_schema_revision(table_schema_revision() + 1L)
      },
      ignoreInit = TRUE
    )

    table_column_spec <- function(stage) {
      value <- snapshot()
      if (identical(stage, "preprocessed")) {
        data <- value$prepared_data
      } else {
        data <- value$raw_data
      }
      main <- dashboard_main_columns(
        value,
        selected_focus_variable(),
        stage
      )
      list(
        data = data,
        main = main,
        additional = setdiff(names(data), main)
      )
    }

    column_selection_state <- function(stage) {
      if (identical(stage, "preprocessed")) {
        preprocessed_column_selection()
      } else {
        source_column_selection()
      }
    }

    selected_table_columns <- function(stage) {
      spec <- table_column_spec(stage)
      main_only_id <- if (identical(stage, "preprocessed")) {
        "preprocessed_main_only"
      } else {
        "source_main_only"
      }
      if (isTRUE(input[[main_only_id]] %||% TRUE)) {
        return(spec$main)
      }
      state <- column_selection_state(stage)
      additional <- if (isTRUE(state$initialized)) {
        intersect(state$selected, spec$additional)
      } else {
        spec$additional
      }
      requested <- unique(c(spec$main, additional))
      names(spec$data)[names(spec$data) %in% requested]
    }

    column_selector_ui <- function(stage) {
      spec <- table_column_spec(stage)
      preprocessed <- identical(stage, "preprocessed")
      main_only_id <- if (preprocessed) {
        "preprocessed_main_only"
      } else {
        "source_main_only"
      }
      selector_id <- if (preprocessed) {
        "preprocessed_columns"
      } else {
        "source_columns"
      }
      state <- isolate(column_selection_state(stage))
      if (isTRUE(input[[main_only_id]] %||% TRUE)) {
        return(tags$button(
          type = "button",
          class = paste(
            "btn btn-outline-secondary btn-sm",
            "llw-dashboard-column-selector"
          ),
          disabled = "disabled",
          title = "Turn off Main columns only to choose additional columns.",
          icon("columns"),
          "Choose columns"
        ))
      }
      if (length(spec$additional) == 0L) {
        return(tags$button(
          type = "button",
          class = paste(
            "btn btn-outline-secondary btn-sm",
            "llw-dashboard-column-selector"
          ),
          disabled = "disabled",
          title = "This dataset has no additional columns.",
          icon("columns"),
          "No additional columns"
        ))
      }
      selected <- if (isTRUE(state$initialized)) {
        intersect(state$selected, spec$additional)
      } else {
        spec$additional
      }
      bslib::popover(
        tags$button(
          type = "button",
          class = paste(
            "btn btn-outline-secondary btn-sm",
            "llw-dashboard-column-selector"
          ),
          icon("columns"),
          "Choose columns"
        ),
        title = "Visible additional columns",
        tags$p(
          class = "llw-secondary small",
          paste(
            "Grouping, Id, Datetime, and the focus metric remain visible.",
            "Select any additional columns to show."
          )
        ),
        selectizeInput(
          session$ns(selector_id),
          "Additional columns",
          choices = spec$additional,
          selected = selected,
          multiple = TRUE,
          options = list(closeAfterSelect = TRUE)
        )
      )
    }

    output$preprocessed_column_selector <- renderUI({
      column_selector_ui("preprocessed")
    })
    output$source_column_selector <- renderUI({
      column_selector_ui("source")
    })

    observeEvent(
      input$preprocessed_columns,
      {
        if (!isTRUE(input$preprocessed_main_only %||% TRUE)) {
          preprocessed_column_selection(list(
            initialized = TRUE,
            selected = input$preprocessed_columns %||% character()
          ))
        }
      },
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )
    observeEvent(
      input$source_columns,
      {
        if (!isTRUE(input$source_main_only %||% TRUE)) {
          source_column_selection(list(
            initialized = TRUE,
            selected = input$source_columns %||% character()
          ))
        }
      },
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )
    preprocessed_table_data <- reactive({
      table_schema_revision()
      value <- snapshot()
      data <- value$prepared_data
      columns <- selected_table_columns("preprocessed")
      columns <- intersect(columns, names(data))
      dashboard_metadata_display_table(
        data[, columns, drop = FALSE],
        value$record
      )
    })

    source_table_data <- reactive({
      table_schema_revision()
      value <- snapshot()
      data <- value$raw_data
      columns <- selected_table_columns("source")
      columns <- intersect(columns, names(data))
      dashboard_metadata_display_table(
        data[, columns, drop = FALSE],
        value$record,
        prepared = FALSE
      )
    })

    table_view_states <- list(
      source = new_dashboard_table_view_state(),
      preprocessed = new_dashboard_table_view_state()
    )
    table_view_options <- function(stage, data) {
      table_id <- if (identical(stage, "source")) "raw_table" else
        "prepared_table"
      identity <- list(
        signature = snapshot_signature(),
        schema_revision = table_schema_revision()
      )
      # DT's native state input is populated even with stateSave = FALSE in
      # the installed binding. Isolate it to avoid search/draw feedback loops.
      isolate(table_view_states[[stage]](
        input[[paste0(table_id, "_state")]],
        identity,
        attr(data, "llw_raw_column_names", exact = TRUE) %||% names(data),
        nrow(data),
        filtered_rows = length(input[[paste0(table_id, "_rows_all")]])
      ))
    }

    output$prepared_table <- DT::renderDataTable(
      dashboard_datatable(
        preprocessed_table_data(),
        paste0(
          "Active pre-processed data with Datetime displayed in ",
          snapshot()$display_timezone
        ),
        column_visibility = FALSE,
        display_timezone = snapshot()$display_timezone,
        view_options = table_view_options(
          "preprocessed",
          preprocessed_table_data()
        )
      ),
      server = table_contract$server
    )

    output$raw_table <- DT::renderDataTable(
      dashboard_datatable(
        source_table_data(),
        paste0(
          "Immutable source data with Datetime displayed in ",
          snapshot()$display_timezone
        ),
        column_visibility = FALSE,
        display_timezone = snapshot()$display_timezone,
        view_options = table_view_options("source", source_table_data())
      ),
      server = table_contract$server
    )

    list(
      event = reactive(event_value()),
      focus_variable = selected_focus_variable,
      session_info = reactive({
        value <- snapshot_result()
        if (!inherits(value, "llw_dashboard_snapshot")) return(NULL)
        focus <- selected_focus_variable()
        coverage <- if (identical(focus, value$primary_variable))
          value$coverage else preprocessed_data_view()$coverage
        session_record_info(value, focus, coverage, preparation_budget)
      }),
      open_review = open_review,
      review_settings = reactive(list(
        scale = plot_scale(),
        symlog_threshold = symlog_threshold(),
        y_limits = y_axis_limits(),
        y_scope = y_axis_scope(),
        variable = selected_focus_variable()
      )),
      open_daily_policy = function(editor = FALSE) {
        bslib::nav_select("dashboard_tabs", "quality", session = session)
        r <- dataset()
        if (!is.null(r))
          coverage_focus(
            session,
            session$ns(
              if (editor) paste0("minimum_", coverage_record_key(r)) else "person"
            ),
            TRUE
          )
      },
      plot_settings = reactive(list(
        scale = plot_scale(),
        symlog_threshold = symlog_threshold(),
        y_limits = y_axis_limits(),
        y_scope = y_axis_scope(),
        domain = preview()$focus_domain,
        positive_domain = preview()$positive_focus_domain
      )),
      recommendation = reactive(view_recommendation()),
      request_switch = request_switch,
      switching = reactive({
        state <- dashboard_switch_state()
        is.list(state) && isTRUE(state$active)
      }),
      ready = reactive(list(
        revision = dashboard_ready_revision(),
        signature = active_snapshot_signature(),
        dataset_id = if (inherits(snapshot_result(), "llw_dashboard_snapshot")) {
          snapshot_result()$record$id
        } else {
          NULL
        }
      )),
      cache_stats = snapshot_cache$stats,
      status = reactive({
        value <- snapshot_result()
        if (is.null(value)) {
          return(list(state = "empty", ready = FALSE))
        }
        if (inherits(value, "error")) {
          return(list(
            state = "error",
            ready = FALSE,
            message = llw_public_message(value)
          ))
        }
        chosen <- selection()
        shown <- preview()
        recommended <- view_recommendation()
        recommendation_status <- recommendation_state()
        list(
          state = "ready",
          ready = TRUE,
          dataset_id = value$record$id,
          plot_mode = chosen$mode,
          focus_variable = shown$focus_variable,
          missingness_scope = missingness_scope(),
          data_stage = shown$data_stage,
          plot_scale = if (identical(chosen$mode, "detailed")) {
            plot_scale()
          } else {
            "not_applicable"
          },
          symlog_threshold = if (
            identical(chosen$mode, "detailed") && identical(plot_scale(), "symlog")
          ) {
            symlog_threshold()
          } else {
            NA_real_
          },
          y_axis_limits = if (
            identical(chosen$mode, "detailed") && isTRUE(y_axis_limits()$active)
          ) {
            y_axis_limits()$limits
          } else {
            c(NA_real_, NA_real_)
          },
          requested_participants = length(chosen$participants),
          time_basis = chosen$time_basis,
          view_mode = chosen$view_mode,
          available_span_days = chosen$available_span_days,
          participant_page = chosen$participant_page,
          participant_pages = chosen$participant_pages,
          participants_per_page = chosen$participants_per_page,
          time_page = chosen$time_page,
          time_pages = chosen$time_pages,
          time_page_label = chosen$time_page_label,
          days_per_page = chosen$days_per_page,
          recommendation_active = recommendation_status$active,
          recommendation_summary = recommended$summary,
          recommendation_differences = recommendation_status$differences,
          facet_page = chosen$facet_page,
          facet_pages = chosen$facet_pages,
          source_plot_rows = shown$source_rows,
          displayed_plot_rows = shown$displayed_rows,
          plot_reduced = shown$reduced,
          prepared_rows = nrow(value$prepared_data),
          raw_rows = nrow(value$raw_data),
          recipe_state = value$recipe$state,
          grouping_state = value$grouping$state
        )
      }),
      file_snapshot = snapshot_result,
      report_view = shiny::reactive({
        a <- snapshot()
        focus <- selected_focus_variable()
        coverage <- if (identical(focus, a$primary_variable)) a$coverage else
          preprocessed_data_view()$coverage
        list(snapshot = a, focus = focus, coverage = coverage)
      })
    )
  })
}

dashboard_showcase_record <- function(
  participants = 2L,
  days = 2L,
  epoch_seconds = 900,
  display_name = "Small dashboard fixture"
) {
  participant_ids <- sprintf("P%02d", seq_len(participants))
  instants <- seq(
    as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
    by = epoch_seconds,
    length.out = days * 86400 / epoch_seconds
  )
  data <- data.frame(
    Id = rep(participant_ids, each = length(instants)),
    Datetime = rep(instants, times = participants),
    MEDI = unlist(lapply(seq_len(participants), function(index) {
      phase <- seq_along(instants) / (86400 / epoch_seconds) * 2 * pi
      pmax(0, 120 + 100 * sin(phase - pi / 2) + index * 5)
    })),
    stringsAsFactors = FALSE
  )
  quality <- summarize_raw_import_quality(data, "UTC")
  new_dataset_record(
    raw_data = data,
    display_name = display_name,
    source_manifest = new_source_manifest(
      source_type = "dashboard_showcase",
      source_timezone = "UTC",
      details = list(epoch_seconds = epoch_seconds)
    ),
    analysis_settings = list(
      primary_variable = "MEDI",
      analysis_timezone = "UTC"
    ),
    provenance = list(
      LightLogR_version = installed_package_version("LightLogR"),
      raw_import_quality = quality,
      primary_variable_eligibility = quality$eligibility
    )
  )
}

dashboard_showcase_catalog <- function(project_root = NULL) {
  catalog <- dataset_example_catalog(project_root)
  keys <- c(
    "sample",
    "iztech",
    "actlumus_all",
    "speccy_all",
    "veet_02_als",
    "veet_02_pho"
  )
  catalog <- catalog[match(keys, catalog$key), , drop = FALSE]
  catalog <- catalog[!is.na(catalog$key) & catalog$available, , drop = FALSE]
  showcase_labels <- c(
    sample = "LightLogR testdata - sample.data.environment",
    iztech = "IZTECH light glasses - 151,200 rows",
    actlumus_all = "All ActLumus files - 839,607 rows / 20 IDs",
    speccy_all = "All Speccy files - 121,060 rows / 3 IDs",
    veet_02_als = "02_VEET_L ambient-light sensor - 173,007 rows",
    veet_02_pho = "02_VEET_L spectral sensor - 173,013 rows"
  )
  catalog$label <- unname(showcase_labels[catalog$key])
  catalog$description <- vapply(
    catalog$key,
    function(key) {
      switch(
        key,
        sample = paste(
          "Installed LightLogR sample with 69,120 recorded rows, two series,",
          "MEDI metadata, and Europe/Berlin local time."
        ),
        iztech = paste(
          "Pinned CC BY 4.0 MeLiDos IZTECH snapshot with 151,200 recorded",
          "rows, 37 variables, 17 anonymous participants, and",
          "Europe/Istanbul local time. Missing metadata remain unknown."
        ),
        actlumus_all = paste(
          "All 20 repository-provided ActLumus exports imported together",
          "through the validated LightLogR boundary: 839,607 rows, 27 columns,",
          "filename-stem IDs, and Europe/Berlin source time."
        ),
        speccy_all = paste(
          "All eight repository-provided Speccy exports imported together:",
          "121,060 rows and 92 columns. The expression ^(ID[0-9]{2}) combines",
          "file parts into ID01, ID02, and ID04. UTC is a visible development",
          "placeholder because no IANA timezone is recorded in the files."
        ),
        veet_02_als = paste(
          "The repository-provided 02_VEET_L source imported as ambient-light",
          "sensor data: 173,007 rows, 14 columns, focus default Lux, and",
          "Europe/Berlin source time."
        ),
        veet_02_pho = paste(
          "The same 02_VEET_L source imported as spectral-sensor data:",
          "173,013 rows, 18 columns, focus default Clear, and Europe/Berlin",
          "source time."
        )
      )
    },
    character(1)
  )
  rownames(catalog) <- NULL
  catalog
}

dataset_dashboard_app <- function(project_root = NULL, ...) {
  catalog <- dashboard_showcase_catalog(project_root)
  fixture_choices <- stats::setNames(catalog$key, catalog$label)
  fixture_choices <- c(
    fixture_choices,
    stats::setNames("empty", "No selected dataset")
  )
  ui <- lightlogweb_page(page_sidebar(
    title = "Real-data dashboard showcase",
    theme = lightlogweb_theme(),
    sidebar = sidebar(
      title = "Real local datasets",
      selectInput(
        "fixture",
        "Dataset state",
        choices = fixture_choices
      ),
      uiOutput("fixture_description"),
      tags$p(
        class = "llw-secondary small mb-0",
        paste(
          "These choices use the same immutable records as the dataset",
          "library. No rows are synthesized, filled, or imputed for this",
          "showcase."
        )
      ),
      tags$span(class = "visually-hidden", "Interface color mode"),
      input_dark_mode(id = "color_mode")
    ),
    lightlogweb_head(),
    lightlogweb_skip_link(),
    tags$main(
      id = "llw-main-content",
      class = "llw-main-shell llw-dashboard-shell",
      tabindex = "-1",
      tags$div(
        id = "llw-dashboard-showcase-loading",
        class = "llw-dashboard-loading-status",
        role = "status",
        `aria-live` = "polite",
        `aria-atomic` = "true",
        `aria-busy` = "false",
        hidden = "hidden",
        tags$span(
          class = "llw-dashboard-loading-status__icon",
          `aria-hidden` = "true",
          icon("spinner", class = "fa-spin")
        ),
        tags$div(
          tags$strong(
            id = "llw-dashboard-showcase-loading-label",
            "Loading selected dataset"
          ),
          tags$span(
            class = "llw-dashboard-loading-status__detail",
            paste(
              "The current dashboard remains visible until the replacement",
              "dataset is ready."
            )
          )
        )
      ),
      tags$script(HTML(
        "
        (() => {
          const statusId = 'llw-dashboard-showcase-loading';
          const labelId = 'llw-dashboard-showcase-loading-label';
          const showLoading = (select) => {
            const status = document.getElementById(statusId);
            const label = document.getElementById(labelId);
            if (!status || !label) return;
            const option = select.options[select.selectedIndex];
            const name = option ? option.textContent.trim() : 'selected dataset';
            label.textContent = `Loading ${name}`;
            status.hidden = false;
            status.setAttribute('aria-busy', 'true');
          };
          const hideLoading = () => {
            const status = document.getElementById(statusId);
            if (!status) return;
            status.hidden = true;
            status.setAttribute('aria-busy', 'false');
          };
          document.addEventListener('change', (event) => {
            if (event.target && event.target.id === 'fixture') {
              showLoading(event.target);
            }
          });
          if (window.jQuery) {
            window.jQuery(document).on(
              'shiny:inputchanged.llwDashboardLoading',
              (event) => {
                if (event.name === 'fixture') {
                  const select = document.getElementById('fixture');
                  if (select) showLoading(select);
                }
              }
            );
            window.jQuery(document).on(
              'shiny:value.llwDashboardLoading',
              (event) => {
                if (event.name === 'fixture_ready_signal') {
                  hideLoading();
                }
              }
            );
          }
        })();
        "
      )),
      tags$span(
        class = "visually-hidden",
        textOutput("fixture_ready_signal", inline = TRUE)
      ),
      datasetDashboardUI("dashboard"),
      card(
        class = "llw-dashboard-development-status",
        card_header("Development status (not shown in production)"),
        tableOutput("status")
      )
    )
  ))
  server <- function(input, output, session) {
    records <- new.env(parent = emptyenv())
    active_record <- reactive({
      key <- input$fixture %||% catalog$key[[1L]]
      if (identical(key, "empty")) return(NULL)
      if (!exists(key, envir = records, inherits = FALSE)) {
        record <- withProgress(
          message = "Importing the selected real dataset",
          detail = "This dataset is cached for the rest of this session.",
          value = 0.2,
          {
            value <- load_dataset_example(key, project_root)
            incProgress(0.8, detail = "Building dashboard summaries")
            value
          }
        )
        assign(key, record, envir = records)
      }
      get(key, envir = records, inherits = FALSE)
    })
    output$fixture_description <- renderUI({
      if (identical(input$fixture, "empty")) {
        return(tags$p(
          class = "llw-secondary small",
          "Use this state to inspect the dashboard's recoverable empty path."
        ))
      }
      selected <- catalog[catalog$key == input$fixture, , drop = FALSE]
      req(nrow(selected) == 1L)
      llw_status_callout(
        "idle",
        selected$description[[1L]],
        heading = "Recorded source",
        compact = TRUE
      )
    })
    dashboard <- datasetDashboardServer(
      "dashboard",
      dataset = active_record,
      active_panel = reactive("dashboard"),
      color_mode = reactive(input$color_mode %||% "light")
    )
    output$fixture_ready_signal <- renderText({
      key <- input$fixture %||% catalog$key[[1L]]
      record <- active_record()
      status <- dashboard$status()
      ready <- if (identical(key, "empty")) {
        identical(status$state, "empty")
      } else {
        isTRUE(status$ready) &&
          identical(status$dataset_id, record$id)
      }
      req(ready)
      paste(key, status$dataset_id %||% "empty", sep = ":")
    })
    outputOptions(
      output,
      "fixture_ready_signal",
      suspendWhenHidden = FALSE
    )
    output$status <- renderTable({
      value <- dashboard$status()
      data.frame(
        Field = names(value),
        Value = vapply(
          value,
          function(item) {
            paste(as.character(item), collapse = ", ")
          },
          character(1)
        ),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
  }
  shinyApp(ui, server, ...)
}
