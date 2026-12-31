# Keep keys intact. Name the original column when labels collide, and show
# the applied operations on each branch, even if its parent was filtered out.
measurement_labels <- function(record, keys, details) {
  plain <- vapply(details, function(m) m$label, character(1))
  shared <- duplicated(plain) | duplicated(plain, fromLast = TRUE)
  lineage <- preparation_variable_lineage(record$recipe)
  operation <- function(event) {
    a <- event$arguments
    switch(event$type,
      calibrate = paste0("\u00d7", as.character(a$multiplier),
        if (a$offset != 0) paste0(if (a$offset > 0) "+" else "", a$offset)),
      transform = gsub("_", " ", a$operation),
      invalidate = "masked", variability = "variability filter",
      aggregate = "aggregated", add_metadata = "metadata", match_table = "matched table",
      add_photoperiod = "photoperiod", event$type)
  }
  labels <- vapply(seq_along(keys), function(i) {
    key <- keys[[i]]
    label <- plain[[i]]
    branch <- lineage[[key]]
    if (!shared[[i]] && !length(branch$history)) return(label)
    # Put the unique key first so a narrow native selector cannot hide it.
    name <- if (identical(label, key)) key else paste0(key, " \u00b7 ", label)
    if (!length(branch$history)) return(name)
    steps <- vapply(branch$history, operation, character(1))
    paste0(key, " ", paste(steps, collapse = " \u2192 "),
      if (!identical(label, key)) paste0(" \u00b7 ", label))
  }, character(1))
  stats::setNames(labels, keys)
}
