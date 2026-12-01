# Finite development-preview contracts. No production grouping engine.
gv_keys <- c(Id = "Participant", day = "Local date", day_type = "Weekday/weekend",
  weekday = "Day of week", week = "Calendar week")
gv_initial_keys <- c("Id", "day")
gv_key_id <- function(keys) if (!length(keys)) "all" else
  paste(names(gv_keys)[names(gv_keys) %in% keys], collapse = "|")
gv_key_label <- function(keys) if (!length(keys)) "All observations pooled" else
  paste(unname(gv_keys[keys]), collapse = " → ")
gv_plot_default <- function() list(mode = "participant", keys = "Id")
gv_plot_keys <- function(main, spec) switch(spec$mode, participant = "Id",
  inherit = main, custom = spec$keys, pooled = character())
gv_new_state <- function(keys = gv_initial_keys) list(main = keys,
  main_recipe = keys, main_draft = keys, selected_key = if (length(keys)) keys[1] else "",
  plot = gv_plot_default(), plot_draft = gv_plot_default(),
  main_history = list(), plot_history = list(), revision = 0L, mref = "M0", pref = "V0",
  instances = c(mean = "inherit", threshold = "inherit"),
  instance_draft = c(mean = "inherit", threshold = "inherit"),
  notice = "Default main grouping and plot view are ready.")
gv_dirty <- function(s) !identical(s$main_draft, s$main_recipe)
gv_save_step <- function(s) {
  if (!gv_dirty(s)) return(s)
  s$main_history <- append(s$main_history, list(s$main_recipe))
  s$main_recipe <- s$main_draft
  s$notice <- "Step saved. Recipe preview updated; Apply when ready."
  s
}
gv_undo_recipe <- function(s) {
  if (gv_dirty(s)) {
    s$notice <- "Save or discard the step settings before undoing a recipe edit."
    return(s)
  }
  if (!length(s$main_history)) return(s)
  s$main_recipe <- tail(s$main_history, 1L)[[1L]]
  s$main_draft <- s$main_recipe
  s$main_history <- head(s$main_history, -1L)
  s$selected_key <- if (length(s$main_draft)) s$main_draft[1] else ""
  s$notice <- "Recipe edit undone. Preview updated; applied groups stay unchanged until Apply."
  s
}
gv_apply_main <- function(s) {
  if (gv_dirty(s)) {
    s$notice <- "Save or discard the step settings before applying the recipe preview."
    return(s)
  }
  if (identical(s$main, s$main_recipe)) {
    s$notice <- "This recipe is already applied."
    return(s)
  }
  old_plot <- gv_plot_keys(s$main, s$plot)
  old_main <- s$main
  s$main <- s$main_recipe
  s$revision <- s$revision + 1L
  if (gv_key_id(old_main) != gv_key_id(s$main)) s$mref <- paste0("M", s$revision)
  if (gv_key_id(old_plot) != gv_key_id(gv_plot_keys(s$main, s$plot)))
    s$pref <- paste0("V", s$revision)
  s$notice <- if (gv_key_id(old_main) == gv_key_id(s$main))
    "Hierarchy order applied. Group membership and result references are unchanged." else
    "Main grouping applied. Metrics inherit it; the plot uses its saved display rule."
  s
}
gv_apply_plot <- function(s) {
  if (identical(s$plot, s$plot_draft)) {
    s$notice <- "Plot default is already applied. There are no pending changes."
    return(s)
  }
  s$plot_history <- append(s$plot_history, list(s$plot))
  old <- gv_plot_keys(s$main, s$plot)
  s$plot <- s$plot_draft
  s$revision <- s$revision + 1L
  if (gv_key_id(old) != gv_key_id(gv_plot_keys(s$main, s$plot)))
    s$pref <- paste0("V", s$revision)
  s$notice <- "Plot default applied. Main grouping, metric references and prepared rows are unchanged."
  s
}
gv_undo <- function(s, destination = "plot") {
  stopifnot(identical(destination, "plot"))
  history <- paste0(destination, "_history")
  if (!length(s[[history]])) { s$notice <- "Nothing to undo yet."; return(s) }
  previous <- tail(s[[history]], 1L)[[1L]]
  remaining <- head(s[[history]], -1L)
  s[[paste0(destination, "_draft")]] <- previous
  s <- gv_apply_plot(s)
  s[[history]] <- remaining
  s$notice <- paste(if (destination == "main") "Main grouping" else "Plot default", "restored by Undo.")
  s
}
gv_move_key <- function(keys, key, delta) {
  i <- match(key, keys); j <- i + delta
  if (is.na(i) || j < 1L || j > length(keys)) return(keys)
  keys[c(i, j)] <- keys[c(j, i)]
  keys
}
gv_valid_order <- function(order, current) is.character(order) &&
  length(order) == length(current) && !anyNA(order) &&
  !anyDuplicated(order) && setequal(order, current)
gv_view <- function(dataset, keys) dataset$views[[gv_key_id(keys)]]
gv_hierarchy <- function(dataset, keys) {
  if (!length(keys)) return(data.frame(Level = "All observations", Groups = 1L))
  data.frame(Level = unname(gv_keys[keys]), Groups = vapply(seq_along(keys),
    function(i) nrow(unique(dataset$daily[keys[seq_len(i)]])), 1L))
}
gv_plot_difference <- function(main, spec) {
  keys <- gv_plot_keys(main, spec)
  removed <- setdiff(main, keys); added <- setdiff(keys, main)
  if (!length(keys)) return("Combine all participants and dates into one display group. Main grouping is unchanged.")
  if (!length(removed) && !length(added)) return("Use the main groups unchanged for display.")
  paste(c(if (length(removed)) paste("Combine across", paste(gv_keys[removed], collapse = ", ")),
    if (length(added)) paste("Split further by", paste(gv_keys[added], collapse = ", "))), collapse = ". ")
}
