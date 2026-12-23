# Applicability is a property of the Append map, never of the measured values.
# NULL is the common path. It allocates no mask for an ordinary dataset.
channel_mask <- function(record, data, variable) {
  sources <- record$provenance$append_merge$source_records
  if (!length(sources) || !"llw_source_dataset_id" %in% names(data)) return(NULL)
  origin <- preparation_variable_lineage(record$recipe)[[variable]]$source %||% variable
  supplies <- vapply(sources, function(s) {
    origin %in% c(s$mapping$measurement_target, s$mapping$optional_targets)
  }, logical(1))
  if (!any(supplies)) return(NULL) # e.g. a calculated sun position
  ids <- vapply(sources, function(s) s$dataset_id, "")
  absent <- ids[!supplies]
  nested <- lapply(sources, function(s) s$unmapped_rows[[origin]])
  if (!length(absent) && !any(lengths(nested))) return(NULL)
  from <- data$llw_source_dataset_id
  mapped <- !from %in% absent
  for (i in which(lengths(nested) > 0L)) {
    missing <- nested[[i]]
    rows <- which(from == ids[i])
    key <- data[["llw_source_row"]][rows]
    # Prepared aggregates may retain only the source and participant.
    mapped[rows] <- if (length(key)) !key %in% missing$index else TRUE
    unknown <- if (length(key)) rows[is.na(key)] else rows
    mapped[unknown] <- !as.character(data$Id[unknown]) %in% missing$ids
  }
  mapped
}

# A nested Append replaces the inner provenance columns with outer keys.
# Retain the inner mapping by original row number while it is still known.
append_unmapped_rows <- function(record, mapping, policy) {
  if (!length(record$provenance$append_merge$source_records)) return(NULL)
  data <- dataset_raw_data(record)
  columns <- c(mapping$measurement_column, mapping$optional_columns)
  names(columns) <- c(mapping$measurement_target, mapping$optional_targets)
  lapply(columns, function(variable) {
    mapped <- channel_mask(record, data, variable)
    if (is.null(mapped) || all(mapped)) return(NULL)
    id <- as.character(data[[mapping$participant_column]])
    ids <- setdiff(id[!mapped], id[mapped])
    if (length(ids) && policy == "prefix_source")
      ids <- paste(mapping$participant_prefix, ids, sep = "_")
    list(index = which(!mapped), ids = ids)
  })
}

channel_absence <- "Channel not mapped for this source"
channel_mixed <- "Mixed source mappings for this ID. Use distinct prefixes to check coverage."

# A participant can contribute on some days and fall below the rule on others.
# The two counts concern people and person-days respectively.
channel_counts <- function(id, applies, contributes, noun = "contributing") {
  stopifnot(length(id) == length(applies), length(id) == length(contributes))
  people <- function(keep) length(unique(id[keep]))
  if (!any(applies)) return(paste0(length(unique(id)), " selected \u00b7 0 with channel \u00b7 0 ", noun,
    ". All ", length(id), " participant-days are outside the source mapping."))
  paste0(length(unique(id)), " selected \u00b7 ", people(applies), " with channel \u00b7 ",
    people(contributes), " ", noun, ". Participant-days \u00b7 ",
    sum(contributes), " of ", sum(applies), " ", noun, ", ",
    sum(applies & !contributes), " ", if (noun == "contributing") "excluded or unavailable" else "below or unassessed",
    if (any(!applies)) paste0(", ", sum(!applies), " without channel"), ".")
}

dashboard_channel_text <- function(coverage, rule) {
  applicable <- coverage$Status != channel_absence
  pct <- coverage[["Focus coverage (%)"]]
  pass <- applicable & is.finite(pct) & pct >= rule & coverage[["Observed focus epochs"]] > 0
  paste0(channel_counts(coverage$Id, applicable, pass, paste0("meeting ", rule, "%")),
    if (any(!applicable)) " Unmapped days are outside the missingness counts.",
    if (any(coverage$Status == channel_mixed)) paste0(" ", channel_mixed),
    if (!any(applicable)) " Choose a different measurement or participant.")
}
