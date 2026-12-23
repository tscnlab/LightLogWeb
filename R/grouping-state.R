# Prepare owns ordered main grouping. The retained final-step showcase also uses
# these form/preview states. Display defaults remain separate from recipes.
grouping_initialize_record <- function(record) {
  # Only fresh records acquire the new default. Existing recipes retain the
  # grouping under which their earlier operations were defined.
  if (is.null(record$analysis_settings$initial_grouping) &&
      !any(c("active_grouping", "grouping") %in% names(record$analysis_settings)) &&
      identical(record$revision, 0L) && !length(record$recipe$steps) &&
      !length(record$history) && is.null(record$draft))
    {
      record$analysis_settings$initial_grouping <- new_grouping_spec("participant")
      record$analysis_settings$timeline <- "participant"
    }
  # Share the raw bytes until a preparation step changes them.
  if (is.raw(record$raw_payload) && identical(record$prepared_payload, record$raw_payload))
    record$prepared_payload <- record$raw_payload
  record
}

grouping_applied_spec <- function(record) {
  if (is.null(record$analysis_settings$initial_grouping) &&
      !any(vapply(record$recipe$steps, function(step)
        isTRUE(step$enabled) && step$type == "grouping", logical(1))))
    return(NULL)
  preparation_recipe_grouping(record$recipe,
    record$analysis_settings$initial_grouping %||% new_grouping_spec())
}

grouping_store_plot <- function(record, rule, expected) {
  if (is.null(record) || !identical(record$id, expected$dataset_id) ||
      !identical(record$raw_checksum, expected$raw_checksum) ||
      !identical(sha256_raw(record$prepared_payload), expected$prepared_checksum) ||
      !identical(recipe_fingerprint(record$recipe), expected$recipe) ||
      !identical(grouping_source(record)$binding, expected))
    abort_llw("Prepared data changed. Review the plot default again before Apply.", "grouping")
  record$analysis_settings$plot_grouping <- validate_plot_grouping(rule)
  # Display preferences neither advance the preparation revision nor replace
  # its saved draft. Keep its serializable snapshot consistent with the record.
  if (!is.null(record$draft))
    record$draft$values$analysis_settings$plot_grouping <- record$analysis_settings$plot_grouping
  record
}

new_grouping_state <- function(source, main = new_grouping_spec(), plot = new_plot_grouping(),
                               preview = grouping_evaluate(source, main)) {
  main <- grouping_migrate_spec(main)
  plot <- validate_plot_grouping(plot)
  list(source_ref = source$reference, main_form = main, main_saved = main,
    main_applied = main, main_preview = preview,
    main_history = list(), plot_draft = plot, plot_applied = plot,
    plot_template = if (plot$mode == "custom") plot$spec else NULL,
    notice = "Grouping is up to date.")
}

grouping_assert_source <- function(state, source) {
  if (!identical(state$source_ref, source$reference))
    abort_llw("Prepared data changed. Refresh the grouping preview before applying.", "grouping")
}

grouping_edit_main <- function(state, source, keys) {
  grouping_assert_source(state, source)
  state$main_form <- new_grouping_spec(keys, state$main_form$timezone, temporal = state$main_form$temporal, other = state$main_form$other)
  state$notice <- "Grouping has unsaved changes. Save to refresh the preview."
  state
}

grouping_save_main <- function(state, source) {
  grouping_assert_source(state, source)
  preview <- grouping_evaluate(source, state$main_form)
  if (!identical(state$main_form, state$main_saved))
    state$main_history <- utils::tail(c(state$main_history, list(state$main_saved)), 30L)
  state$main_saved <- state$main_form
  state$main_preview <- preview
  state$notice <- "Step saved. Preview updated; Apply when ready."
  state
}

grouping_apply_main <- function(state, source) {
  grouping_assert_source(state, source)
  if (!identical(state$main_form, state$main_saved))
    abort_llw("Save or discard the grouping changes before Apply.", "grouping")
  if (is.null(state$main_preview) || !identical(state$main_preview$presentation_ref,
      grouping_reference(source, state$main_saved, TRUE)))
    abort_llw("Refresh the grouping preview before Apply.", "grouping")
  state$main_applied <- state$main_saved
  state$notice <- "Grouping applied. Group and Metrics now use this grouping."
  state
}

grouping_discard_main <- function(state, source) {
  grouping_assert_source(state, source)
  state$main_form <- state$main_saved
  state$notice <- "Unsaved grouping changes discarded."
  state
}

grouping_undo_main <- function(state, source) {
  grouping_assert_source(state, source)
  if (!identical(state$main_form, state$main_saved))
    abort_llw("Save or discard the grouping changes before Undo.", "grouping")
  if (!length(state$main_history)) return(state)
  state$main_form <- state$main_saved <- state$main_history[[length(state$main_history)]]
  state$main_history <- utils::head(state$main_history, -1L)
  state$main_preview <- grouping_evaluate(source, state$main_saved)
  state$notice <- "Previous grouping restored in the recipe. Apply when ready."
  state
}

grouping_edit_plot <- function(state, source, mode, keys = NULL) {
  grouping_assert_source(state, source)
  # Entering custom mode seeds from applied main, not an unfinished main form.
  if (mode == "custom" && state$plot_draft$mode != "custom") {
    state$plot_template <- state$main_applied
    keys <- state$plot_template$keys
  }
  if (mode == "custom") {
    # Keep the entry snapshot even when its last temporal key is deselected.
    # Re-selecting a key must not silently import newer main settings.
    template <- state$plot_template %||% state$plot_draft$spec
    keys <- keys %||% state$plot_draft$spec$keys
    zone <- template$timezone
    temporal <- template$temporal
    other <- template$other
  } else {
    keys <- keys %||% state$plot_draft$spec$keys
    zone <- "prepared"
    temporal <- NULL
    other <- NULL
  }
  state$plot_draft <- new_plot_grouping(mode, keys, zone, temporal, other)
  state
}

grouping_apply_plot <- function(state, source, evaluate = grouping_evaluate) {
  grouping_assert_source(state, source)
  # One explicit Apply, with no plot history or changes to recipe state/notices.
  evaluate(source, resolve_plot_grouping(state$plot_draft, state$main_applied))
  state$plot_applied <- validate_plot_grouping(state$plot_draft)
  state
}

grouping_rebind_state <- function(state, source) {
  if (identical(state$source_ref, source$reference)) return(state)
  state$source_ref <- source$reference
  state$main_preview <- NULL
  state$notice <- "Prepared data changed. Save the step to refresh its preview."
  state
}
