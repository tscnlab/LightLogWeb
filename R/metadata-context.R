# Factual study fields and participant links are independent of whether the
# primary measurement carries an analysis unit. Never join on row order.
record_metadata_context <- function(record, data) {
  bundle <- record$metadata_bundle %||% metadata_bundle_for_record(record)
  entries <- bundle$index$entries
  facts <- entries$resource == "factual_metadata" &
    grepl("/factual_metadata/(study|site|institution|country|study_site)$", entries$path)
  study <- entries[facts | grepl("/core_metadata/study(\\[|/)", entries$path), , drop = FALSE]
  id <- as.character(data$Id)
  sources <- record$provenance$append_merge$source_records
  people <- entries[entries$resource == "factual_metadata" &
    grepl("/participants\\[[0-9]+\\]/Id$", entries$path), , drop = FALSE]
  people$output <- people$value
  if (length(sources) && nrow(people)) {
    people$output[] <- NA_character_
    for (s in sources) {
      if (!identical(s$mapping$participant_column, "Id")) next
      i <- which(people$namespace_id == s$dataset_id)
      key <- people$value[i]
      prefix <- s$mapping$participant_prefix
      if (length(prefix) && nzchar(prefix)) key <- paste(prefix, key, sep = "_")
      valid <- key %in% id[data$llw_source_dataset_id == s$dataset_id]
      people$output[i[valid]] <- key[valid]
    }
  }
  multiple <- duplicated(people$output) | duplicated(people$output, fromLast = TRUE)
  people <- people[!multiple & !is.na(people$output) & people$output %in% id, , drop = FALSE]
  links <- unique(people$output)
  if (any(grepl("/core_metadata/participants", entries$path, fixed = TRUE))) {
    related <- dashboard_relationship_view(record, data)$data
    if (NROW(related) && "participant_internal_id" %in% names(related)) {
      known <- entries$value[entries$field == "participant_internal_id" &
        grepl("/core_metadata/participants", entries$path, fixed = TRUE)]
      key <- related[["Id"]] %||% related[["dataset_internal_id"]]
      links <- union(links, intersect(id, as.character(key[related$participant_internal_id %in% known])))
    }
  }
  list(study = study, people = people, linked = length(links), total = length(unique(id)),
       sources = length(bundle$sources), fields = nrow(entries))
}

metadata_context_label <- function(x) {
  paste0(if (nrow(x$study)) paste(nrow(x$study), if (nrow(x$study) == 1L) "study field" else "study fields") else
    paste(x$fields, if (x$fields == 1L) "indexed field" else "indexed fields"),
    " \u00b7 ", x$linked, "/", x$total, if (x$total == 1L) " participant ID linked" else " participant IDs linked",
    if (x$sources > 1L) paste0(" \u00b7 ", x$sources, " sources"))
}

metadata_context_target <- function(record, info, selected) {
  study <- info$study
  people <- info$people
  people <- people[people$output %in% selected, , drop = FALSE]
  if (length(unique(people$namespace_id)) == 1L)
    study <- study[study$namespace_id == people$namespace_id[1], , drop = FALSE]
  list(study = if (nrow(study) && length(unique(study$namespace_id)) == 1L)
      new_metadata_focus_request(record$id, group_id = study$group_id[1], label = "Study details"),
    participants = lapply(seq_len(nrow(people)), function(i) {
      label <- paste("Participant", people$output[i])
      request <- new_metadata_focus_request(record$id,
        namespace_id = people$namespace_id[i], group_id = people$group_id[i],
        record_identity = people$value[i], label = label)
      list(label = label, title = label, request = request)
    }))
}
