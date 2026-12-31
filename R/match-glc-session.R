# Only an inspection in this session may supply a registry, revision and
# cache directory. A saved recipe contains an inert identity and projection.
match_glc_cache_key <- function(repo, revision) {
  paste0("match-", digest::digest(list(repo, revision), algo = "sha256"))
}

match_glc_index <- function(source, files, variables) {
  list(
    repo = source$repository,
    revision = source$resolved_revision,
    schema = source$schema_version,
    source = source,
    files = as.data.frame(files)[c(
      "dataset_id", "participant_id", "file_group_id", "declared_path",
      "timezone", "device_id", "modalities", "available", "temporal_type",
      "expected_bytes"
    )],
    variables = as.data.frame(variables)[c(
      "file_group_id", "name", "type", "unit", "label", "timezone"
    )]
  )
}

match_glc_cache_inspection <- function(inspection, cache) {
  source <- glc_inspection_source_spec(inspection, cache$path)
  key <- match_glc_cache_key(source$repository, source$resolved_revision)
  index <- match_glc_index(source, inspection$files, inspection$variables)
  cache$set(key, index)
}

# Recheck the fully scoped file list before transfer. Use glcdp's verified
# subset for the read and record the actual file digests with the projection.
match_glc_reopen <- function(source, pin, sel, api) {
  source <- validate_glc_source_spec(source)
  match_check(
    identical(source$requested_revision, "exact") &&
      identical(source$validation_state, "passed") &&
      identical(source$repository, pin$repo) &&
      identical(source$resolved_revision, pin$revision) &&
      identical(source$schema_version, pin$schema) &&
      identical(source$glcdp_version, pin$version),
    "Inspect this recording's exact package revision again in GLC Import."
  )
  handle <- glcdp_reopen_source(source, api)
  match_check(
    isTRUE(handle$verified) && identical(handle$repo, pin$repo) &&
      identical(handle$commit, pin$revision),
    "The verified package revision for this recording is unavailable."
  )
  files <- api$glc_files(handle, dataset_id = sel$dataset, file_group = sel$id)
  match_check(
    setequal(files$declared_path, sel$paths) &&
      all(files$available) && all(files$participant_id == sel$person) &&
      all(files$dataset_id == sel$dataset) && all(files$file_group_id == sel$id) &&
      !anyNA(files$expected_bytes) && sum(files$expected_bytes) <= 1024^2,
    "The selected group no longer matches the inspected files or exceeds the table limit."
  )
  handle
}

match_glc_download <- function(handle, sel, api, destination) {
  received <- api$glc_download(
    handle, dest_dir = destination, include = "data",
    dataset_id = sel$dataset, file_group = sel$id, files = sel$paths
  )
  rows <- match(sel$paths, received$path)
  expected <- received$sha256[rows]
  paths <- file.path(destination, sel$paths)
  match_check(
    !anyNA(rows) && !anyDuplicated(received$path) &&
      all(file.exists(paths)) && sum(file.size(paths)) <= 1024^2 &&
      identical(unname(expected), unname(vapply(paths, match_glc_sha, ""))),
    "The selected files could not be verified or exceeded the table limit."
  )
  stats::setNames(expected, sel$paths)
}
