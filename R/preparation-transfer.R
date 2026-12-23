# Internal wire format for a Prepare task. Its request stays in the launching
# session until revision and generation checks have passed. Only transport
# fields for which we have an exact copy there can be omitted from the reply.
preparation_pack <- function(value, request) {
  if (!identical(value$action, "preview")) return(value)
  record <- request$record
  candidate <- value$candidate
  if (!identical(candidate$raw_payload, record$raw_payload) ||
      !identical(candidate$history, push_dataset_history(record, dataset_snapshot(record))$history))
    return(value)

  value$candidate[c("raw_payload", "history")] <- list(NULL, NULL)
  value$packed <- TRUE
  cache <- value$view_cache
  # Only the whole recipe compares these exact two tables. Prefix and
  # single-step views may depend on intermediate data. Leave those intact.
  if (!identical(cache$key$step, "all")) return(value)
  data <- cache$data
  data$raw <- NULL
  data$evaluated <- data$evaluated[c("source_rows", "source_membership",
    "removed_at", "aggregated", "grouping")]
  for (side in c("before", "after")) {
    stage <- data$groups[[side]]
    stage$run <- stage$index <- NULL
    stage$points <- stage$points[c("Group", "Recording", "Run", "Row")]
    data$groups[[side]] <- stage
  }
  value$view_cache$data <- data
  value$view_cache$packed <- TRUE
  value
}

preparation_unpack <- function(value, request) {
  if (!isTRUE(value$packed)) return(value)
  record <- request$record
  if (!preparation_preview_matches(value, record, request$recipe) ||
      !identical(value$candidate$recipe, request$recipe) ||
      !identical(value$candidate$id, record$id) ||
      !identical(value$candidate$revision, record$revision + 1L))
    abort_llw("The comparison changed. Preview the saved recipe again.", "preparation")
  value$candidate$raw_payload <- record$raw_payload
  value$candidate$history <- push_dataset_history(record, dataset_snapshot(record))$history
  if (isTRUE(value$view_cache$packed))
    value$view_cache$prepared_payload <- value$candidate$prepared_payload
  value$packed <- NULL
  value
}

# Rebuild only when a different day is requested. Decoding stays in the
# worker. The original, fully expanded cache already passed its size check.
preparation_unpack_view <- function(cache, record) {
  data <- cache$data
  if (!isTRUE(cache$packed)) return(data)
  data$raw <- unserialize(record$raw_payload)
  data$evaluated$data <- unserialize(cache$prepared_payload)
  for (side in c("before", "after")) {
    table <- if (side == "before") data$raw else data$evaluated$data
    stage <- data$groups[[side]]
    stage$index <- stage$points$Group
    stage$run <- stage$points$Run
    stage$points <- data.frame(Datetime = table$Datetime, Id = as.character(table$Id),
      stage$points)
    data$groups[[side]] <- stage
  }
  data
}
