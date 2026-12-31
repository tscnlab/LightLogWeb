# Local trials never substitute a registry or another revision. A project can
# replay its saved projections even without access to the package.
match_glc_local <- function(x) {
  if (
    !is_glc_record(x) ||
      !identical(x$source_manifest$details$registry_url, "offline-registry")
  )
    return(NULL)
  tryCatch(
    {
      idx <- readRDS(file.path(match_glc_root(), "inventory.rds"))
      if (
        identical(x$raw_checksum, idx$primary$raw) &&
          identical(x$source_manifest$details, idx$primary$source)
      )
        idx
    },
    error = function(e) NULL
  )
}

match_glc_origin <- function(book, plan, prefix) {
  h <- plan$manifest$details
  ids <- h$actual_input_membership
  folder <- paste0(prefix, "glc")
  index <- readRDS(file.path(match_glc_root(), "inventory.rds"))
  stopifnot(
    identical(h, index$primary$source),
    identical(plan$raw, index$primary$raw)
  )
  selected <- ids$input_id
  parts <- c(setdiff(names(index$hashes), index$files$declared_path), selected)
  if (book$include) {
    root <- match_glc_verify(index, selected)
    pkg <- glcdp::glc_open(root, quiet = TRUE)
    stopifnot(
      identical(pkg$source_type, "local"),
      isTRUE(pkg$verified),
      identical(pkg$repo, h$repository),
      identical(pkg$commit, h$resolved_revision)
    )
    subset <- tempfile("local-glc-")
    on.exit(unlink(subset, recursive = TRUE))
    # glcdp makes a portable package from the local files, with no registry call.
    glcdp::glc_download(
      pkg,
      dest_dir = subset,
      include = "data",
      dataset_id = unique(ids$dataset_id),
      file_group = unique(ids$file_group_id),
      files = selected
    )
    manifest <- "glcdp-manifest.json"
    stopifnot(setequal(
      list.files(subset, recursive = TRUE),
      c(parts, manifest)
    ))
    book$require(
      file.path(folder, manifest),
      match_glc_sha(file.path(subset, manifest)),
      file.path(subset, manifest)
    )
  }
  for (path in parts)
    book$require(
      file.path(folder, path),
      index$hashes[[path]],
      if (book$include) file.path(subset, path)
    )
  book$pkgs <- c(book$pkgs, "glcdp")
  note <- if (book$include)
    "The local GLC subset contains the original recording and package metadata. Additional groups use the selected lookup columns." else
    paste(
      "Place the extracted GLC package at the recorded revision in",
      paste0(folder, "/"),
      "including glcdp-manifest.json and the required file groups."
    )
  book$notes <- c(book$notes, note, paste(h$repository, h$resolved_revision))
  book$add(
    "Import \u00b7 Local GLC package",
    c(
      paste0("repository <- ", literal(h$repository)),
      paste0("revision <- ", literal(h$resolved_revision)),
      paste0("dataset_id <- ", literal(unique(ids$dataset_id))),
      paste0("file_group <- ", literal(unique(ids$file_group_id))),
      paste0("recording <- ", literal(selected)),
      paste0("package_dir <- ", literal(folder)),
      "package <- glcdp::glc_open(package_dir, quiet = TRUE)",
      "stopifnot(isTRUE(package$verified), identical(package$repo, repository),",
      paste0(
        "  identical(package$commit, revision), identical(package$schema_version, ",
        literal(h$schema_version),
        "))"
      ),
      "imported <- glcdp::glc_read(package, dataset_id = dataset_id, file_group = file_group,",
      paste0(
        "  files = recording, variables = ",
        literal(h$selected_source_variables),
        ","
      ),
      "  problems = 'error', progress = FALSE) |> glcdp::glc_collect(standardize = 'lightlogr')"
    ),
    note
  )
}

# In an analysis without bundled inputs, read the exact secondary file
# from the owner's local package. Never take a fetch URI from a project.
match_glc_lookup <- function(b, g) {
  b$pkgs <- c(b$pkgs, "glcdp")
  for (i in seq_along(g$files))
    b$require(file.path("glc", g$files[i]), g$hashes[i])
  lines <- c(
    "# Read the selected fields from the same package and verify both identifiers.",
    "group_package <- glcdp::glc_open('glc', quiet = TRUE)",
    sprintf(
      "stopifnot(isTRUE(group_package$verified), group_package$repo == %s,",
      literal(g$pin$repo)
    ),
    sprintf(
      "  group_package$commit == %s, group_package$schema_version == %s)",
      literal(g$pin$revision),
      literal(g$pin$schema)
    ),
    "lookup <- glcdp::glc_read(group_package,",
    sprintf(
      "  dataset_id = %s, file_group = %s,",
      literal(g$dataset),
      literal(g$group)
    ),
    sprintf(
      "  files = %s, variables = %s,",
      literal(g$files),
      literal(union(g$fields, g$date[nzchar(g$date)]))
    ),
    "  n_max = 12001L, problems = 'error', progress = FALSE) |>",
    "  glcdp::glc_collect(standardize = 'lightlogr') |> ungroup()",
    sprintf(
      "stopifnot(nrow(lookup) <= 12000L, all(lookup$Id == %s),",
      literal(g$dataset)
    ),
    sprintf(
      "  all(lookup$participant_Id == %s), all(lookup$file_group_id == %s))",
      literal(g$participant),
      literal(g$group)
    ),
    if (nzchar(g$date))
      sprintf(
        "lookup$local_day <- format(lookup[[%s]], '%%Y-%%m-%%d', tz = %s)",
        literal(g$date),
        literal(g$zone)
      ),
    paste0(
      "lookup <- select(lookup, all_of(",
      literal(c("Id", if (nzchar(g$date)) "local_day", g$fields)),
      "))"
    ),
    "lookup <- mutate(lookup, across(everything(), function(x) {",
    sprintf(
      "  if (inherits(x, 'POSIXct')) return(format(x, '%%Y-%%m-%%d %%H:%%M:%%S', tz = %s))",
      literal(g$zone)
    ),
    "  if (is.numeric(x)) return(ifelse(is.na(x), NA_character_, sprintf('%.17g', x)))",
    "  as.character(x)",
    "}))"
  )
  lines
}
