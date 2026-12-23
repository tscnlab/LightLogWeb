# The public registry is an application constant. No credentials or local paths
# from an uploaded project may select a registry, cache or download destination.
glc_eligible <- function(x) {
  if (!is_glc_record(x)) return(FALSE)
  tryCatch(
    if (identical(x$source_manifest$details$registry_url, public_registry))
      registry_source(x) else legacy_provider(x),
    error = function(e) FALSE
  )
}

source_choice <- function(id, m, value = FALSE)
  tags$div(
    class = "s7-choice",
    source_scope(m),
    checkboxInput(id, source_label(m), value = value, width = "100%"),
    source_warning()
  )

is_glc_record <- function(x)
  isTRUE(
    x$source_manifest$source_type %in%
      c("glc_registry_full_import", "glc_fixture_full_import")
  )

selection_issue <- "The saved GLC reference cannot identify this exact import. Check the revision and selected files in Metadata. Prepared data is still available under Data & plots."

legacy_provider <- function(x) {
  if (!is_glc_record(x) || !is.list(x$source_manifest$details)) return(FALSE)
  p <- source_pin()
  m <- x$source_manifest
  m$details$registry_url <- NULL
  m$details$declared_size_evidence <- NULL
  m$imported_at <- NULL
  identical(m, p$origin) &&
    identical(x$raw_checksum, p$raw) &&
    identical(x$factual_metadata$glc_metadata, p$original)
}

public_registry <- "https://globallightcommons.github.io/glc-framework/registry/registry.json"

registry_source <- function(x) {
  m <- x$source_manifest
  h <- m$details
  a <- m$import_arguments
  ids <- h$actual_input_membership
  meta <- x$factual_metadata$glc_metadata
  isTRUE(
    identical(m$source_type, "glc_registry_full_import") &&
      identical(h$registry_url, public_registry) &&
      identical(h$execution_mode, "runtime") &&
      identical(h$validation_state, "passed") &&
      one_text(h$repository) &&
      grepl(
        "^[A-Za-z0-9][A-Za-z0-9-]*/[A-Za-z0-9_][A-Za-z0-9._-]*$",
        h$repository
      ) &&
      one_text(h$resolved_revision) &&
      grepl("^[0-9a-f]{40}$", h$resolved_revision) &&
      one_text(h$schema_version) &&
      grepl("^[0-9]+[.][0-9]+[.][0-9]+$", h$schema_version) &&
      utils::compareVersion(h$schema_version, "4.0.0") >= 0L &&
      identical(
        h$glcdp_version,
        as.character(utils::packageVersion("glcdp"))
      ) &&
      identical(a$standardize, "lightlogr") &&
      identical(a$problems, "error") &&
      isFALSE(a$preview_result_used) &&
      identical(a$n_max, Inf) &&
      is.data.frame(ids) &&
      all(c("input_id", "dataset_id", "file_group_id") %in% names(ids)) &&
      safe_names(ids$input_id) &&
      !any(
        ids$input_id %in%
          c("datapackage.json", "glcdp-manifest.json", "data/datasets.json")
      ) &&
      length(m$original_filenames) == nrow(ids) &&
      setequal(m$original_filenames, ids$input_id) &&
      all(vapply(
        ids[c("dataset_id", "file_group_id")],
        function(v) is.character(v) && !anyNA(v) && all(nzchar(v)),
        TRUE
      )) &&
      setequal(ids$file_group_id, h$file_group_ids) &&
      is.character(h$selected_source_variables) &&
      length(h$selected_source_variables) > 0L &&
      !anyNA(h$selected_source_variables) &&
      all(nzchar(h$selected_source_variables)) &&
      identical(a$selected_source_variables, h$selected_source_variables) &&
      is.list(meta) &&
      one_text(meta$fingerprint) &&
      identical(meta$fingerprint, h$metadata$selected_metadata_fingerprint) &&
      identical(meta$upstream_fingerprint, h$metadata$upstream_fingerprint)
  )
}

source_label <- function(m) {
  if (!identical(m$details$registry_url, public_registry))
    return(example_label())
  "Include original GLC subset"
}

source_scope <- function(m, editable = FALSE) {
  h <- m$details
  ids <- h$actual_input_membership
  n <- nrow(ids)
  line <- function(value, unit)
    paste(value, paste0(unit, if (value != 1) "s" else ""))
  tags$div(
    class = "s7-source",
    tags$details(
      tags$summary(paste(
        "GLC",
        h$schema_version,
        "\u00b7",
        line(n, "file"),
        "from",
        line(length(unique(ids$dataset_id)), "dataset"),
        "\u00b7",
        substr(h$resolved_revision, 1L, 12L)
      )),
      tags$div(h$repository),
      tags$code(h$resolved_revision),
      tags$div(
        style = "max-height:10rem; overflow:auto",
        lapply(
          seq_len(n),
          function(i)
            tags$div(paste(ids$file_group_id[i], "\u00b7", ids$input_id[i]))
        )
      ),
      tags$div(
        "Imported columns \u00b7 ",
        paste(h$selected_source_variables, collapse = ", ")
      )
    ),
    if (editable)
      tags$div(
        "R and Quarto read the package metadata first. Your edits stay separate in the analysis."
      ) else tags$div("Original metadata and your edits are kept separately."),
    if (identical(h$registry_url, public_registry))
      tags$div(
        "Including originals fetches the files from GLC once per session."
      )
  )
}

source_warning <- function()
  tags$div(
    class = "s7-warning",
    "Original files include all recorded columns. Package metadata can identify other participants."
  )

source_pin <- function() {
  {
    folder <- example_directory()
    source_require(
      !is.null(folder),
      "This older example needs its original verified package. Use a public GLC import to create a new project."
    )
  }
  root <- file.path(folder, "examples", "schema4", "glc")
  example <- file.path(folder, "schema4.rds")
  manifest <- file.path(root, "glcdp-manifest.json")
  source_require(
    identical(
      source_file_hash(example),
      "43750df5359c604bd226ad2d3de1acaa28e20dc0f2ca4d2b0d1984b99f7ceec2"
    ) &&
      identical(
        source_file_hash(manifest),
        "9db5a20f58c69caf1e51973e55dd6be2ed8bef67bfa947438a9d41be6882f2f2"
      ),
    "The original selection is unavailable. Restore the verified local example before exporting a source."
  )
  example <- readRDS(example)
  m <- example$source_manifest
  ref <- jsonlite::read_json(manifest)
  h <- m$details
  ids <- h$actual_input_membership
  source_require(
    identical(h$validation_state, "passed") &&
      isTRUE(ref$registry_verified) &&
      identical(ref$source_ref, "commit") &&
      identical(ref$repository, h$repository) &&
      identical(ref$commit, h$resolved_revision) &&
      grepl("^[0-9a-f]{40}$", ref$commit) &&
      identical(ref$schema_version, "4.0.0") &&
      identical(h$schema_version, ref$schema_version) &&
      identical(h$glcdp_version, "1.3.0") &&
      identical(ids$input_id, m$original_filenames)
  )
  files <- Filter(
    function(e) !startsWith(e$path, "data/files/") || e$path %in% ids$input_id,
    ref$files
  )
  paths <- vapply(files, function(e) e$path, "")
  source_require(
    !anyDuplicated(paths) &&
      setequal(paths[startsWith(paths, "data/files/")], ids$input_id)
  )
  m$details$registry_url <- NULL
  m$details$declared_size_evidence <- NULL
  m$imported_at <- NULL
  pin <- list(
    root = root,
    origin = m,
    raw = example$raw_checksum,
    original = example$factual_metadata$glc_metadata,
    files = files,
    paths = paths,
    bytes = vapply(files, function(e) e$bytes, 0),
    hashes = vapply(files, function(e) e$sha256, ""),
    registry = ref
  )
  pin
}

one_text <- function(v)
  is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)

safe_names <- function(n) {
  is.character(n) &&
    length(n) > 0L &&
    length(n) <= 2048L &&
    !anyNA(n) &&
    !anyDuplicated(tolower(n)) &&
    all(nzchar(n)) &&
    all(nchar(n, type = "bytes") <= 1024L) &&
    !any(grepl("(^|/)[.]([.]?)(/|$)|^/|/$|//|[\\\\:[:cntrl:]]|[. ](/|$)", n)) &&
    !any(grepl("(^|/)[.]", n))
}

source_file_hash <- function(path) digest::digest(file = path, algo = "sha256")

source_require <- function(
  ok,
  message = "The selected GLC files or metadata have changed. Use the original verified copy or leave the subset out."
) {
  if (!isTRUE(ok)) source_error(message)
}

source_error <- function(message)
  stop(errorCondition(message, class = "selection_error"))

source_members <- function(x, subset, progress = function(...) NULL) {
  source_require(glc_eligible(x), selection_issue)
  if (!registry_source(x)) return(legacy_source_members(x, subset, progress))
  if (!subset) return(selection_files(x))
  parts <- public_subset(x, progress)
  files <- check_download(parts, x$source_manifest$details)
  names(parts) <- file.path("glc", names(parts))
  c(selection_files(x, TRUE, files), parts)
}

registry_notes <- function(subset)
  c(
    "source.json records the registry revision, files and variables.",
    "metadata/original.json holds the original metadata for this selection.",
    "metadata/overlay.json holds the applied edits separately.",
    if (subset)
      "Only glc/ is the GLC subset. It includes the full selected files and required metadata. See its manifest for hashes." else
      "The original files are omitted. Source metadata may still identify people and locations.",
    "Check the study information in the original metadata for attribution and licensing."
  )

source_names <- c(
  "source.json",
  "metadata/original.json",
  "metadata/overlay.json"
)

check_download <- function(parts, h) {
  ref <- bounded_json(parts[["glcdp-manifest.json"]])
  paths <- inventory_paths(ref, h)
  source_require(
    identical(names(parts), c("glcdp-manifest.json", paths)) &&
      identical(
        as.numeric(lengths(parts[-1L])),
        vapply(ref$files, function(f) as.numeric(f$bytes), 0)
      ) &&
      identical(
        unname(vapply(parts[-1L], source_digest, "")),
        vapply(ref$files, function(f) f$sha256, "")
      )
  )
  descriptor <- bounded_json(parts[["datapackage.json"]], 2 * 1024^2)
  source_require(identical(descriptor$schema_version, h$schema_version))
  check_membership(
    paths,
    bounded_json(parts[["data/datasets.json"]], 16 * 1024^2),
    descriptor,
    h$actual_input_membership
  )
  ref$files
}

legacy_source_members <- function(x, subset, progress = function(...) NULL) {
  parts <- selection_files(x, subset)
  if (subset) {
    bytes <- download_subset(progress = progress)
    names(bytes) <- file.path("glc", names(bytes))
    parts <- c(parts, bytes)
  }
  parts
}

public_subset <- function(x, progress) {
  h <- x$source_manifest$details
  cache <- Sys.getenv("LLW_GLC_RECEIPTS", unset = tempdir())
  path <- file.path(
    cache,
    source_digest(serialize(
      list(h$repository, h$resolved_revision, h$actual_input_membership),
      NULL
    ))
  )
  tryCatch(
    {
      if (dir.exists(path)) {
        progress("Verifying this session\u2019s GLC files")
        return(read_download(path, h))
      }
      parts <- pull_selection(h, cache, progress)
      stage <- tempfile("checked-", tmpdir = cache)
      on.exit(unlink(stage, recursive = TRUE))
      source_require(dir.create(stage, mode = "0700"))
      write_members(parts, stage)
      if (!dir.exists(path)) source_require(file.rename(stage, path))
      parts
    },
    selection_error = function(e) stop(e),
    error = function(e) source_error(subset_issue)
  )
}

selection_files <- function(x, subset = FALSE, files = list()) {
  source_require(glc_eligible(x), selection_issue)
  p <- if (registry_source(x)) live_reference(x, files) else source_pin()
  m <- p$origin
  h <- m$details
  ids <- h$actual_input_membership
  original <- source_json(p$original)
  edits <- x$metadata_bundle$overlay
  edits$source_fingerprint <- NULL
  edits$original_sha256 <- source_digest(original)
  overlay <- source_json(edits)
  status <- p$original$tables$resource_status
  spec <- list(
    format = "LightLogWeb GLC source",
    version = "1.0.0",
    repository = h$repository,
    commit = h$resolved_revision,
    schema_version = h$schema_version,
    glcdp_version = h$glcdp_version,
    source_type = m$source_type,
    verification = list(
      validation_state = h$validation_state,
      registry_verified = p$registry$registry_verified,
      attestation_verified = h$attestation_verified,
      registry_generated_at = h$registry_generated_at,
      source_ref = p$registry$source_ref,
      full_import_fingerprint = h$full_import_fingerprint,
      upstream_fingerprint = h$metadata$upstream_fingerprint,
      selected_metadata_fingerprint = h$metadata$selected_metadata_fingerprint
    ),
    selection = list(
      include = "data",
      resources = I(status$resource[status$declared]),
      dataset_id = I(ids$dataset_id),
      file_group = I(ids$file_group_id),
      files = I(ids$input_id),
      variables = I(h$selected_source_variables),
      membership = ids,
      compatibility_id = h$compatibility_id,
      unit_id = h$unit_id,
      read_columns = h$read_columns,
      output_columns = h$output_columns,
      standardize = m$import_arguments$standardize,
      problems = m$import_arguments$problems,
      timezone = m$source_timezone,
      units = h$units
    ),
    metadata = list(
      original = source_names[2],
      original_sha256 = source_digest(original),
      overlay = source_names[3],
      overlay_sha256 = source_digest(overlay)
    ),
    subset_included = subset,
    manifest = if (subset) "glc/glcdp-manifest.json",
    files = p$files
  )
  setNames(list(source_json(spec), original, overlay), source_names)
}

glc_paths <- function(p) c("glcdp-manifest.json", p$paths)

source_readme <- function(subset)
  paste(
    c(
      "LightLogWeb portable project, version 1.1",
      "Open through the validated project loader. Keep this archive private.",
      "Canonical readings and applied settings are included. Results are recomputed.",
      source_notes(subset)
    ),
    collapse = "\n"
  )

inventory_paths <- function(ref, h) {
  source_require(
    is.list(ref) &&
      identical(ref$manifest_version, "1.0") &&
      identical(ref$repository, h$repository) &&
      identical(ref$commit, h$resolved_revision) &&
      identical(ref$schema_version, h$schema_version) &&
      isTRUE(ref$registry_verified) &&
      identical(ref$source_ref, "commit") &&
      identical(ref$selection$include, "data") &&
      is.list(ref$files) &&
      length(ref$files) > 0L &&
      length(ref$files) <= 2048L
  )
  source_require(all(vapply(
    ref$files,
    function(f)
      is.list(f) &&
        one_text(f$path) &&
        one_text(f$sha256) &&
        grepl("^[a-f0-9]{64}$", f$sha256) &&
        is.numeric(f$bytes) &&
        length(f$bytes) == 1L &&
        is.finite(f$bytes) &&
        f$bytes > 0,
    TRUE
  )))
  paths <- vapply(ref$files, function(f) f$path, "")
  source_require(
    safe_names(paths) &&
      identical(ref$selection$paths, as.list(paths)) &&
      all(c("datapackage.json", "data/datasets.json") %in% paths) &&
      all(h$actual_input_membership$input_id %in% paths) &&
      all(
        paths %in%
          h$actual_input_membership$input_id |
          grepl("[.](json|csv|tsv|yaml|yml)$", paths, ignore.case = TRUE)
      ) &&
      !"glcdp-manifest.json" %in% paths
  )
  paths
}

source_digest <- function(bytes)
  digest::digest(bytes, algo = "sha256", serialize = FALSE)

download_subset <- function(p = source_pin(), progress = function(...) NULL) {
  progress("Checking the original GLC recording and metadata")
  work <- tempfile("llw-subset-")
  source_require(dir.create(work, mode = "0700"))
  on.exit(unlink(work, recursive = TRUE))
  tryCatch(
    {
      source_require(
        identical(
          as.character(utils::packageVersion("glcdp")),
          p$origin$details$glcdp_version
        ),
        "Reopen with glcdp 1.3.0 to include this subset, or leave it out."
      )
      paths <- file.path(p$root, p$paths)
      source_require(
        all(file.exists(paths)) &&
          !any(nzchar(Sys.readlink(paths))) &&
          identical(unname(vapply(paths, source_file_hash, "")), p$hashes),
        subset_issue
      )
      api <- glcdp_api()
      ids <- p$origin$details$actual_input_membership
      handle <- api$glc_open(
        normalizePath(p$root, mustWork = TRUE),
        ref = p$registry$commit,
        cache_dir = work,
        quiet = TRUE
      )
      files <- api$glc_files(
        handle,
        dataset_id = ids$dataset_id,
        file_group = ids$file_group_id
      )
      resources <- api$glc_resources(handle)
      source_require(
        identical(
          api$glc_summary(handle)$schema_version,
          p$registry$schema_version
        ) &&
          all(
            resources$path %in%
              p$paths
          ) &&
          all(ids$input_id %in% files$path[files$available]),
        subset_issue
      )
      progress("Collecting the original recording and required metadata")
      dest <- file.path(work, "glc")
      chosen <- list(
        dataset_ids = ids$dataset_id,
        file_group_ids = ids$file_group_id,
        files = ids$input_id
      )
      received <- glcdp_download_selection(
        handle,
        chosen,
        dest,
        list(cache_dir = work),
        api
      )
      names <- glc_paths(p)
      full <- file.path(dest, names)
      source_require(
        setequal(received$path, p$paths) &&
          !anyDuplicated(received$path) &&
          setequal(
            list.files(dest, recursive = TRUE, all.files = TRUE, no.. = TRUE),
            names
          ) &&
          !any(nzchar(Sys.readlink(full))) &&
          all(file.size(full) <= c(32768, p$bytes)),
        subset_issue
      )
      progress("Verifying the GLC manifest and file hashes")
      parts <- setNames(
        lapply(full, function(f) readBin(f, "raw", file.size(f))),
        names
      )
      verify_subset(parts, p)
      parts
    },
    selection_error = function(e) stop(e),
    error = function(e) source_error(subset_issue)
  )
}

pull_selection <- function(h, where, progress) {
  progress("Checking the recorded revision in the GLC registry")
  api <- glcdp_api()
  packages <- glcdp_registry_load(public_registry, refresh = TRUE)
  match <- glc_registry_select_repository(
    packages,
    h$repository,
    public_registry
  )
  source_require(
    isTRUE(match$has_latest_pass) &&
      identical(match$resolved_revision, h$resolved_revision),
    "The registry has changed. Use the original subset or omit the files. A newer revision will not be substituted."
  )
  work <- tempfile("public-", tmpdir = where)
  source_require(dir.create(work, mode = "0700"))
  on.exit(unlink(work, recursive = TRUE))
  source_require(!file.exists(h$repository))
  handle <- api$glc_open(
    h$repository,
    ref = h$resolved_revision,
    registry = public_registry,
    cache_dir = work,
    quiet = TRUE
  )
  source_require(identical(
    api$glc_summary(handle)$schema_version,
    h$schema_version
  ))
  ids <- h$actual_input_membership
  chosen <- list(
    dataset_ids = unique(ids$dataset_id),
    file_group_ids = unique(ids$file_group_id),
    files = ids$input_id
  )
  catalogue <- api$glc_files(
    handle,
    dataset_id = chosen$dataset_ids,
    file_group = chosen$file_group_ids
  )
  rows <- match(ids$input_id, catalogue$path)
  source_require(
    !anyNA(rows) &&
      all(catalogue$available[rows]) &&
      identical(catalogue$dataset_id[rows], ids$dataset_id) &&
      identical(catalogue$file_group_id[rows], ids$file_group_id)
  )
  progress("Collecting the selected GLC files and required metadata")
  dest <- file.path(work, "glc")
  received <- glcdp_download_selection(
    handle,
    chosen,
    dest,
    list(cache_dir = work),
    api
  )
  source_require(all(ids$input_id %in% received$path))
  progress("Checking the GLC file hashes")
  parts <- read_download(dest, h)
  parts
}

read_download <- function(root, h) {
  names <- list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  full <- file.path(root, names)
  source_require(
    safe_names(names) &&
      !any(nzchar(Sys.readlink(full))) &&
      all(file.size(full) > 0L) &&
      sum(file.size(full)) < 512 * 1024^2 &&
      "glcdp-manifest.json" %in% names
  )
  m <- file.path(root, "glcdp-manifest.json")
  paths <- inventory_paths(
    bounded_json(readBin(m, "raw", min(1024^2 + 1L, file.size(m)))),
    h
  )
  required <- c("glcdp-manifest.json", paths)
  source_require(setequal(names, required))
  parts <- setNames(
    lapply(
      file.path(root, required),
      function(f) readBin(f, "raw", file.size(f))
    ),
    required
  )
  check_download(parts, h)
  parts
}

subset_issue <- "The original selection could not be verified. Retry with a connection to GLC or leave the original files out."

write_members <- function(parts, folder) {
  for (n in names(parts)) {
    target <- file.path(folder, n)
    if (!dir.exists(dirname(target)))
      stopifnot(dir.create(dirname(target), recursive = TRUE, mode = "0700"))
    stopifnot(!file.exists(target))
    writeBin(parts[[n]], target)
    stopifnot(identical(source_file_hash(target), source_digest(parts[[n]])))
  }
}

live_reference <- function(x, files = list()) {
  m <- x$source_manifest
  m$details$declared_size_evidence <- NULL
  m$imported_at <- NULL
  list(
    origin = m,
    original = x$factual_metadata$glc_metadata,
    files = files,
    registry = list(registry_verified = TRUE, source_ref = "commit")
  )
}

verify_subset <- function(parts, p = source_pin()) {
  source_require(identical(names(parts), glc_paths(p)))
  raw <- parts[[1L]]
  source_require(
    length(raw) <= 32768 &&
      !any(raw == as.raw(0)) &&
      sum(raw %in% charToRaw("[{")) < 64L
  )
  actual <- tryCatch(
    jsonlite::parse_json(rawToChar(raw), simplifyVector = FALSE),
    error = function(e) NULL
  )
  source_require(
    is.list(actual) &&
      is.character(actual$generated_at_utc) &&
      length(actual$generated_at_utc) == 1L &&
      grepl(
        "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$",
        actual$generated_at_utc
      )
  )
  expected <- p$registry
  expected$generated_at_utc <- actual$generated_at_utc
  expected$source_ref <- "local"
  expected$files <- p$files
  expected$selection <- list(include = "data", paths = as.list(p$paths))
  source_require(
    identical(actual, expected) &&
      identical(as.numeric(lengths(parts[-1L])), as.numeric(p$bytes)) &&
      identical(unname(vapply(parts[-1L], source_digest, "")), p$hashes)
  )
  invisible(TRUE)
}

source_notes <- function(subset)
  c(
    "source.json records the registry revision, selection and SHA-256 file hashes.",
    "metadata/original.json holds the original metadata for the selection.",
    "metadata/overlay.json holds the applied LightLogWeb edits separately.",
    if (subset)
      c(
        "Only glc/ is the GLC subset. Open that folder with glcdp.",
        "It contains the complete selected file and required metadata, including other participants.",
        "The manifest records a local download from the verified revision."
      ) else
      "The original GLC package files are omitted. The metadata can include IDs and locations.",
    "Didikoglu et al. (2025), Personal light exposure dataset for Izmir, T\u00fcrkiye. CC BY 4.0."
  )

source_json <- function(value) {
  plain <- function(x) {
    if (is.data.frame(x)) {
      x[] <- lapply(x, plain)
      return(as.data.frame(x))
    }
    if (is.list(x)) return(lapply(unclass(x), plain))
    x
  }
  out <- as.character(jsonlite::toJSON(
    plain(value),
    pretty = TRUE,
    auto_unbox = TRUE,
    digits = NA,
    null = "null",
    na = "null",
    POSIXt = "ISO8601",
    dataframe = "rows"
  ))
  charToRaw(enc2utf8(out))
}

glc_variable_recipe <- function(book, x) {
  if (!isTRUE(book$glc)) return(invisible(NULL))
  inventory <- x$metadata_bundle$sources[[1L]]$records$variable_inventory
  description <- jsonlite::fromJSON(file.path(book$folder, "variables.json"))
  original <- description$source
  book$applied <- description$applied
  fields <- original$variable
  derived <- names(preparation_variable_lineage(x$recipe))
  raw <- describe_variables(as.data.frame(inventory), fields)
  different <- Reduce(
    `|`,
    Map(
      function(a, b) is.na(a) != is.na(b) | (!is.na(a) & !is.na(b) & a != b),
      raw[names(original)],
      original
    )
  )
  book$glc_fields <- fields
  book$definitions <- fields[different | fields %in% derived]
  edits <- x$metadata_bundle$overlay$tables$variables
  book$variable_edits <- any(edits$name %in% fields)
  if ("source_scope" %in% names(edits))
    book$glc_scope <- metadata_overlay_scope(names(x$metadata_bundle$sources))
  invisible(NULL)
}

source_options <- function(id, label, value, width, live) {
  if (!isTRUE(live)) return(checkboxInput(id, label, value, width))
  shiny::radioButtons(
    id,
    "GLC data",
    choices = c(
      `Download with glcdp on first run` = "reference",
      `Include the original files in the ZIP` = "bundled"
    ),
    selected = if (isTRUE(value)) "bundled" else "reference",
    width = width
  )
}

import_package <- function(book, plan, prefix) {
  if (!isTRUE(plan$live)) return(legacy_add_glc(book, plan, prefix))
  h <- plan$manifest$details
  ids <- h$actual_input_membership
  path <- paste0(prefix, "glc")
  standalone <- isTRUE(plan$includes)
  if (standalone) book$glc <- TRUE
  bundled <- standalone && isTRUE(book$include)
  book$pkgs <- c(book$pkgs, "glcdp", "jsonlite", "digest")
  book$notes <- c(
    book$notes,
    paste(h$repository, h$resolved_revision),
    if (bundled) "Use the included GLC files offline." else
      paste(
        "On first run, R or Quarto downloads the recorded selection to",
        paste0(path, "/."),
        "Internet access is required once."
      ),
    if (standalone) registry_notes(bundled)
  )
  book$add(
    "Import \u00b7 GLC selection",
    c(
      paste0("repository <- ", literal(h$repository)),
      paste0("revision <- ", literal(h$resolved_revision)),
      paste0("dataset_id <- ", literal(unique(ids$dataset_id))),
      paste0("file_group <- ", literal(unique(ids$file_group_id))),
      paste0("recording <- ", literal(ids$input_id)),
      paste0("package_dir <- ", literal(path)),
      "source_dir <- package_dir",
      if (bundled)
        "if (!dir.exists(package_dir)) stop(\"Extract the entire ZIP, including the glc folder, to use the original files offline.\")" else
        c(
          "if (!dir.exists(package_dir)) {",
          "  dir.create(dirname(package_dir), recursive = TRUE, showWarnings = FALSE)",
          "  source_dir <- tempfile(\"glc-\", tmpdir = dirname(package_dir))",
          "  package <- glcdp::glc_open(repository, ref = revision, quiet = TRUE,",
          paste0("    registry = ", literal(public_registry), ")"),
          "  invisible(glcdp::glc_download(package, dest_dir = source_dir, include = \"data\",",
          "    dataset_id = dataset_id, file_group = file_group, files = recording))",
          "}"
        )
    ),
    if (bundled)
      "Use the included files at the recorded revision. The source metadata and applied edits are separate." else
      "Retrieve the selected files at the recorded revision. Later runs reuse the local copy."
  )
  book$add(
    "Import \u00b7 Verify the package",
    c(
      if (standalone)
        c(
          "glc <- list(",
          "  source = jsonlite::read_json(\"source.json\", simplifyVector = TRUE),",
          "  original = jsonlite::read_json(\"metadata/original.json\", simplifyVector = TRUE),",
          "  overlay = jsonlite::read_json(\"metadata/overlay.json\", simplifyVector = TRUE)",
          ")",
          "if (!identical(glc$source$commit, revision) || !identical(glc$source$repository, repository) ||",
          "    digest::digest(file = \"metadata/original.json\", algo = \"sha256\") != glc$source$metadata$original_sha256 ||",
          "    digest::digest(file = \"metadata/overlay.json\", algo = \"sha256\") != glc$source$metadata$overlay_sha256)",
          "  stop(\"Source files differ. Use the same extracted folder for all files.\")"
        ),
      "manifest <- jsonlite::read_json(file.path(source_dir, \"glcdp-manifest.json\"))",
      "descriptor <- jsonlite::read_json(file.path(source_dir, \"datapackage.json\"))",
      "datasets <- jsonlite::read_json(file.path(source_dir, \"data\", \"datasets.json\"))",
      "declared <- unlist(lapply(datasets, function(d) lapply(d$dataset_file, function(g) g$dataset_file_names)))",
      "paths <- vapply(manifest$files, function(x) x$path, \"\")",
      "hashes <- vapply(manifest$files, function(x) x$sha256, \"\")",
      "if (!identical(manifest$repository, repository) || !identical(manifest$commit, revision) ||",
      paste0(
        "    !identical(manifest$schema_version, ",
        literal(h$schema_version),
        ") ||"
      ),
      "    !identical(descriptor$schema_version, manifest$schema_version) ||",
      "    !identical(manifest$selection$include, \"data\") || !identical(unlist(manifest$selection$paths), paths) ||",
      "    !setequal(intersect(paths, declared), recording) || anyDuplicated(paths) ||",
      if (bundled)
        "    !identical(paths, glc$source$files$path) || !identical(hashes, glc$source$files$sha256) ||",
      "    !setequal(list.files(source_dir, recursive = TRUE), c(\"glcdp-manifest.json\", paths)))",
      "  stop(\"The GLC files differ from the original selection. Retry in a fresh folder.\")",
      "for (i in seq_along(paths)) {",
      "  file <- file.path(source_dir, paths[i])",
      "  if (digest::digest(file = file, algo = \"sha256\") != hashes[i]) stop(\"Changed GLC file: \", paths[i])",
      "}",
      if (!bundled)
        c(
          "if (source_dir != package_dir && (file.exists(package_dir) || !file.rename(source_dir, package_dir)))",
          "  stop(\"Could not save the checked GLC files. Retry in a fresh folder.\")"
        )
    ),
    "Check the revision, schema and files before reading."
  )
  book$add(
    "Import \u00b7 Read the recordings",
    c(
      "package <- glcdp::glc_open(package_dir, quiet = TRUE)",
      "imported <- glcdp::glc_read(",
      "  package, dataset_id = dataset_id, file_group = file_group, files = recording,",
      paste0("  variables = ", literal(h$selected_source_variables), ","),
      "  problems = \"error\", progress = FALSE",
      ") |> glcdp::glc_collect(standardize = \"lightlogr\")"
    ),
    sprintf(
      "Read %d selected variables from %d source files across %d datasets. The import retains the required identifiers and time columns.",
      length(h$selected_source_variables),
      nrow(ids),
      length(unique(ids$dataset_id))
    )
  )
}

legacy_add_glc <- function(book, plan, prefix) {
  m <- plan$manifest
  h <- m$details
  ids <- h$actual_input_membership
  path <- paste0(prefix, "glc")
  p <- source_pin()
  if (isTRUE(plan$includes)) book$glc <- TRUE
  bundled <- isTRUE(plan$includes) && isTRUE(book$include)
  for (i in seq_along(p$files)) {
    target <- file.path(path, p$paths[i])
    book$require(target, p$hashes[i], download = TRUE)
    book$files[[target]]$included <- bundled
  }
  book$pkgs <- c(book$pkgs, "glcdp")
  book$notes <- c(
    book$notes,
    paste(h$repository, h$resolved_revision),
    if (bundled)
      "R and Quarto verify and reuse the included files offline." else
      paste(
        "On first run, R or Quarto downloads the original selection to",
        paste0(path, "/."),
        "Internet access is required once."
      ),
    "Keep the folder intact. If verification fails, move it aside and rerun in a fresh folder.",
    if (isTRUE(plan$includes))
      "The glc entry in the R metadata list holds the source specification, original metadata and separate edits.",
    if (isTRUE(plan$includes)) source_notes(bundled) else
      "Didikoglu et al. (2025), Personal light exposure dataset for Izmir, T\u00fcrkiye. CC BY 4.0."
  )
  book$add(
    "Import \u00b7 GLC selection",
    c(
      "stopifnot(packageVersion(\"glcdp\") == \"1.3.0\")",
      paste0("repository <- ", literal(h$repository)),
      paste0("revision <- ", literal(h$resolved_revision)),
      paste0("dataset_id <- ", literal(ids$dataset_id)),
      paste0("file_group <- ", literal(ids$file_group_id)),
      paste0("recording <- ", literal(ids$input_id)),
      paste0("package_dir <- ", literal(path)),
      "source_dir <- package_dir",
      "if (!dir.exists(package_dir)) {",
      "  source_dir <- tempfile(\"glc-\", tmpdir = dirname(package_dir))",
      "  received <- glcdp::glc_download(",
      "    glcdp::glc_open(repository, ref = revision, quiet = TRUE),",
      "    dest_dir = source_dir, include = \"data\",",
      "    dataset_id = dataset_id, file_group = file_group, files = recording",
      "  )",
      "}"
    ),
    if (bundled)
      "Use the included chest recording and its metadata. If the glc folder is absent, R retrieves the same selection at the recorded revision." else
      "Download the selected chest recording and required metadata at the original revision. Later runs reuse the checked files."
  )
  book$add(
    "Import \u00b7 Verify the package",
    c(
      if (isTRUE(plan$includes))
        c(
          "glc <- list(",
          "  source = jsonlite::read_json(\"source.json\", simplifyVector = TRUE),",
          "  original = jsonlite::read_json(\"metadata/original.json\", simplifyVector = TRUE),",
          "  overlay = jsonlite::read_json(\"metadata/overlay.json\", simplifyVector = TRUE)",
          ")",
          "if (!identical(glc$source$commit, revision) || !identical(glc$source$repository, repository) ||",
          "    digest::digest(file = \"metadata/original.json\", algo = \"sha256\") != glc$source$metadata$original_sha256 ||",
          "    digest::digest(file = \"metadata/overlay.json\", algo = \"sha256\") != glc$source$metadata$overlay_sha256)",
          "  stop(\"The source or metadata files have changed. Use the same extracted folder for all files.\")"
        ),
      "manifest <- jsonlite::read_json(file.path(source_dir, \"glcdp-manifest.json\"))",
      "descriptor <- jsonlite::read_json(file.path(source_dir, \"datapackage.json\"))",
      "if (!identical(manifest$repository, repository) || !identical(manifest$commit, revision) ||",
      "    !identical(descriptor$schema_version, \"4.0.0\") || !identical(manifest$schema_version, \"4.0.0\"))",
      "  stop(\"The local GLC package does not match the recorded revision or schema. Retry in a fresh folder.\")",
      "expected <- inputs[startsWith(inputs$path, paste0(package_dir, \"/\")), ]",
      "paths <- substring(expected$path, nchar(package_dir) + 2L)",
      "stopifnot(recording %in% paths, !anyDuplicated(paths))",
      "if (source_dir != package_dir) stopifnot(setequal(received$path, paths))",
      "inventory <- vapply(manifest$files, function(x) x$path, \"\")",
      "hashes <- vapply(manifest$files, function(x) x$sha256, \"\")",
      "if (!isTRUE(manifest$registry_verified) || !identical(manifest$selection$include, \"data\") ||",
      if (isTRUE(plan$includes))
        "    !identical(inventory, glc$source$files$path) || !identical(hashes, glc$source$files$sha256) ||",
      "    !identical(unlist(manifest$selection$paths), paths) || !identical(inventory, paths) ||",
      "    !identical(hashes, expected$sha256) ||",
      "    !setequal(list.files(source_dir, recursive = TRUE), c(\"glcdp-manifest.json\", paths)))",
      "  stop(\"The GLC manifest or file selection has changed. Retry in a fresh folder.\")",
      "for (i in seq_along(paths)) {",
      "  file <- file.path(source_dir, paths[i])",
      "  if (!file.exists(file) || digest::digest(file = file, algo = \"sha256\") != expected$sha256[i])",
      "    stop(\"Missing or changed GLC file: \", paths[i], \". Keep this folder and retry in a fresh one.\")",
      "}",
      "if (source_dir != package_dir) {",
      "  stopifnot(!file.exists(package_dir), file.rename(source_dir, package_dir))",
      "  rm(received)",
      "}"
    ),
    "Check the revision, schema and file contents before reading the recording."
  )
  book$add(
    "Import \u00b7 Read the recording",
    c(
      "package <- glcdp::glc_open(package_dir, ref = revision, quiet = TRUE)",
      "imported <- glcdp::glc_read(",
      "  package, dataset_id = dataset_id, file_group = file_group, files = recording,",
      paste0(
        "  variables = ",
        literal(m$import_arguments$selected_source_variables),
        ","
      ),
      "  problems = \"error\", progress = FALSE",
      ") |> glcdp::glc_collect(standardize = \"lightlogr\")"
    ),
    "Read LIGHT, MEDI and is.implicit from the chest recording. LightLogWeb edits stay separate from the source metadata."
  )
}

glc_field <- function(f, layer) {
  if (any(f$ambiguous) || !length(f$source_value)) return(NULL)
  key <- f$field
  if (f$resource == "dataset_inventory") {
    if (
      !key %in%
        c(
          "study_id",
          "participant_id",
          "schema_version",
          "participant_associated",
          "timezone",
          "latitude",
          "longitude",
          "file_group_count",
          "file_count",
          "recording_duration",
          "recording_duration_unit",
          "recording_contiguity"
        )
    )
      return(NULL)
    code <- c(
      "datasets <- glcdp::glc_datasets(package, dataset_id = dataset_id)",
      sprintf(
        "metadata_values <- datasets[[%s]][match(source_keys$Id, datasets$dataset_id)]",
        literal(key)
      )
    )
  } else {
    if (all(is.na(f$source_value))) return(NULL)
    resource <- if (startsWith(key, "participant_")) "participants" else if (
      startsWith(key, "device_")
    )
      "devices" else if (key == "dataset_internal_id") "datasets" else if (
      startsWith(key, "study_")
    )
      "study" else NULL
    if (is.null(resource)) return(NULL)
    by <- if (f$resource == "relationship_context/datasets") "Id" else
      "file_group_id"
    code <- c(
      "linked <- glcdp::extract_metadata(source_keys, package,",
      sprintf(
        "  fields = %s, by = %s, resource = %s)",
        literal(key),
        literal(by),
        literal(resource)
      ),
      sprintf(
        "metadata_values <- linked[[%s]][match(source_keys$%s, linked$%s)]",
        literal(key),
        by,
        by
      )
    )
  }
  if (layer == "effective") {
    changed <- which(f$overridden)
    if (length(changed))
      code <- c(
        code,
        "# Apply the saved field edits to the corresponding identities.",
        sprintf(
          "metadata_values[%s] <- %s",
          literal(changed),
          literal(f$value[changed])
        )
      )
  }
  code
}

glc_identity <- function(b, keys) {
  b$helper("identity_match", identity_match)
  create <- if (!isTRUE(b$has_identity))
    c(
      "source_keys <- imported |> ungroup() |>",
      sprintf("  select(all_of(%s)) |>", literal(names(keys))),
      "  mutate(across(everything(), as.character)) |> distinct()"
    )
  b$has_identity <- TRUE
  c(create, "position <- identity_match(prepared, source_keys)")
}

legacy_metadata_lines <- function(b, type, a, ctx) {
  meta <- ctx$metadata_columns
  if (type == "add_photoperiod" && a$method == "manual")
    return(c(
      sprintf(
        "location <- c(%s, %s)",
        literal(a$latitude),
        literal(a$longitude)
      ),
      "timed <- which(!is.na(prepared$Datetime))",
      "sun <- LightLogR::add_photoperiod(",
      "  data.frame(Datetime = prepared$Datetime[timed]),",
      sprintf(
        "  coordinates = location, solarDep = %s)",
        literal(a$solar_depression)
      ),
      "stopifnot(identical(sun$Datetime, prepared$Datetime[timed]))",
      "fields <- c(\"dawn\", \"dusk\", \"photoperiod\", \"photoperiod.state\")",
      sprintf("prepared[%s] <-", literal(preparation_photoperiod_names(a))),
      "  sun[match(seq_len(nrow(prepared)), timed), fields]"
    ))
  if (type == "add_photoperiod")
    b$helper("photoperiod_by_location", photoperiod_by_location)
  b$helper("identity_match", identity_match)
  lookup <- meta$identities
  join <- c(
    paste0("identity <- ", plain_frame(lookup)),
    "position <- identity_match(prepared, identity)"
  )
  if (type == "add_metadata") {
    f <- meta$fields[[a$field]]
    values <- if (a$layer == "source") f$source_value else f$value
    if (is.object(values) && !inherits(values, "Date"))
      reject_export(
        "This metadata field has a type that cannot be replayed. Keep the project for this analysis."
      )
    return(c(
      join,
      paste0("metadata_field <- ", literal(f$label)),
      paste0("metadata_values <- ", literal(values)),
      sprintf("prepared[[%s]] <- metadata_values[position]", literal(a$output))
    ))
  }
  p <- preparation_coordinate_values(lookup, meta, a)
  c(
    join,
    paste0("latitude <- ", literal(p$latitude), "[position]"),
    paste0("longitude <- ", literal(p$longitude), "[position]"),
    sprintf(
      "prepared <- photoperiod_by_location(prepared, latitude, longitude, depression = %s,",
      literal(a$solar_depression)
    ),
    sprintf("  columns = %s)", literal(preparation_photoperiod_names(a)))
  )
}

source_zip <- function(x, subset, path, progress = function(...) NULL) {
  stage <- tempfile("llw-source-")
  stopifnot(dir.create(stage, mode = "0700"))
  on.exit(unlink(stage, recursive = TRUE))
  write_members(source_members(x, subset, progress), stage)
  writeLines(
    c(
      "LightLogWeb | GLC source and edits",
      "",
      if (registry_source(x)) registry_notes(subset) else source_notes(subset)
    ),
    file.path(stage, "README.txt")
  )
  pack_replay(stage, path)
  list(entries = nrow(x$metadata_bundle$index$entries), subset = subset)
}

handoff_reference <- function(x, data, spec) {
  plain <- dplyr::ungroup(data)
  plain <- plain[!startsWith(names(plain), ".llw_group_")]
  if (!length(spec$keys)) return(plain)
  if (identical(spec$keys, "participant"))
    return(dplyr::group_by(plain, Id, .drop = TRUE))
  ref <- grouping_materialize(grouping_source_data(x, plain), spec)
  if (isTRUE(spec$other$category$include_unused)) return(ref$data)
  categories <- spec$other$category$columns %||% spec$other$category$variable
  keys <- character()
  for (key in spec$keys) {
    columns <- unname(ref$columns[names(ref$columns) == key])
    if (key == "participant") columns <- "Id" else if (key == "category")
      columns <- categories else plain[columns] <- ref$data[columns]
    keys <- c(keys, columns)
  }
  dplyr::group_by(
    plain,
    dplyr::across(dplyr::all_of(unique(keys))),
    .drop = TRUE
  )
}
