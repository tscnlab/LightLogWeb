# A bin containing more than one file has no single file of origin. Keep
# common identifiers, including any the user chose as grouping fields.
bin_origin <- function(result, data, rows, constant = character()) {
  fields <- intersect(
    c("file_group_id", "file.name", "llw_source_dataset_id"),
    names(data)
  )
  for (field in setdiff(fields, constant)) {
    values <- data[[field]]
    mixed <- vapply(
      rows,
      function(i) length(unique(values[i][!is.na(values[i])])) > 1L,
      TRUE
    )
    if (any(mixed)) result[[field]][mixed] <- NA
  }
  result
}
