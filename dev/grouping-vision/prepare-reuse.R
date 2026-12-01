# Reuse Milestone 8's actual R component and installed sortable dependency.
# No production files or browser-side code are changed by the vision.
gv_prepare_ui <- new.env(parent = environment())
sys.source("R/preparation-ui.R", envir = gv_prepare_ui)

gv_order_ui <- function(id, ids, labels, selected, label, removable = FALSE) {
  if (!length(ids)) return(tags$p("No grouping keys. All observations form one pooled group."))
  ui <- gv_prepare_ui$preparation_recipe_choices_ui(
    NS(id), labels, ids, selected = selected)
  query <- htmltools::tagQuery(div(class = "llw-prepare-recipe-choices", ui))
  query$find(".control-label")$each(function(tag, i) tag$children <- list(label))
  if (removable) {
    # Keep M8's direct sortable rows and stable IDs. The key cards no longer
    # need radio selection; each native delete button names its own key.
    query$find(".llw-prepare-hint")$each(function(tag, i)
      tag$children <- list("Drag the grip to reorder grouping keys."))
    query$find(".control-label")$remove()
    query$find(".radio > label > input")$remove()
    query$find(".shiny-input-radiogroup")$each(function(tag, i) {
      tag$attribs$class <- "gv-key-list"
      tag$attribs$role <- "group"
      tag$attribs[["aria-label"]] <- "Grouping keys"
      tag$attribs[["aria-labelledby"]] <- NULL
    })
    query$find(".radio > label")$each(function(tag, i) {
      tag$name <- "div"
      tag$attribs$class <- "gv-key-label"
    })
    query$find(".radio")$each(function(tag, i) {
      key <- ids[[i]]
      tag$children <- c(tag$children, list(actionButton(
        paste0("remove_key_", key), label = NULL, icon = icon("trash-can"),
        class = "btn-sm gv-key-delete",
        title = paste("Remove", gv_keys[[key]]),
        `aria-label` = paste("Remove", gv_keys[[key]], "grouping key"))))
    })
  }
  query$allTags()
}

gv_editor_actions <- function() {
  actions <- htmltools::tagQuery(gv_prepare_ui$preparation_editor_actions_ui(identity))
  div(class = "llw-flow-editor-actions",
    actions$find("#save_step")$selectedTags(),
    actions$reset()$find("#new_step")$selectedTags())
}
