# The group definitions at this position are the only ones that can
# supply categories for new slots. Calendar and solar keys are recomputed
# from the new instants, and a numeric bin never determines a measurement.
gap_categories <- function(spec, version) {
  if (
    is.null(spec) ||
      !identical(version, 2L) ||
      !any(c("category", "attached_state") %in% spec$keys)
  )
    return(character())
  fields <- grouping_migrate_spec(spec)$other$category$columns
  setdiff(fields, "is.implicit")
}
