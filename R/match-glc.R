# Local, already-verified GLC inventory. The trusted directory comes from the
# app, never from an editor field, a recipe, or a reopened project.
match_glc_identity <- function(record, raw) {
  if (!is_glc_record(record)) return(NULL)
  d <- record$source_manifest$details
  list(
    repo = d$repository,
    revision = d$resolved_revision,
    schema = d$schema_version,
    version = d$glcdp_version,
    groups = d$file_group_ids,
    inputs = d$actual_input_membership,
    ids = unique(as.character(raw$Id)),
    people = unique(as.character(raw[["participant_Id"]]))
  )
}

match_glc_root <- function() {
  dir <- Sys.getenv("LLW_GLC_GROUPS")
  match_check(
    nzchar(dir) && dir.exists(dir),
    "This package is unavailable offline. Use a CSV or Excel table."
  )
  dir
}

match_glc_inventory <- function(pin, cache = NULL) {
  index <- if (!is.null(cache))
    cache$get(match_glc_cache_key(pin$repo, pin$revision))
  if (is.null(index) && nzchar(Sys.getenv("LLW_GLC_GROUPS"))) {
    path <- file.path(match_glc_root(), "inventory.rds")
    if (file.exists(path)) index <- readRDS(path)
  }
  match_glc_check_inventory(pin, index)
}

match_glc_check_inventory <- function(pin, x) {
  missing <- paste(
    "Inspect the same package revision in GLC Import to read another group.",
    "You can also match a CSV or Excel table."
  )
  match_check(
    !is.null(pin) &&
      identical(pin$repo, x$repo) &&
      identical(pin$revision, x$revision) &&
      identical(pin$schema, x$schema) &&
      identical(pin$version, "1.3.0") &&
      utils::packageVersion("glcdp") == "1.3.0",
    missing
  )
  check_glc_package_schema(pin$schema)
  f <- x$files
  src <- pin$inputs
  m <- match(src$input_id, f$declared_path)
  match_check(
    length(m) > 0L &&
      !anyNA(m) &&
      !anyDuplicated(m) &&
      all(
        f$file_group_id[m] == src$file_group_id &
          f$dataset_id[m] == src$dataset_id
      ) &&
      setequal(pin$groups, src$file_group_id) &&
      setequal(pin$ids, src$dataset_id) &&
      (!length(pin$people) || setequal(pin$people, f$participant_id[m])),
    missing
  )
  x
}

match_glc_title <- function(f) {
  modalities <- unlist(f$modalities, use.names = FALSE)
  if ("wear_log" %in% modalities) return("Wear log")
  if (
    "diary" %in%
      modalities &&
      any(grepl("sleep", f$declared_path, ignore.case = TRUE))
  )
    return("Sleep diary")
  tools::file_path_sans_ext(basename(f$declared_path[1]))
}

match_glc_groups <- function(pin, index) {
  files <- index$files[!index$files$file_group_id %in% pin$groups, , drop = FALSE]
  ids <- unique(files$file_group_id)
  out <- lapply(ids, function(id) {
    f <- files[files$file_group_id == id, , drop = FALSE]
    local <- isTRUE(all(f$available))
    eligible <- all(f$dataset_id %in% pin$ids) &&
      (!length(pin$people) || all(f$participant_id %in% pin$people))
    data.frame(
      id = id,
      name = match_glc_title(f),
      person = paste(unique(f$participant_id), collapse = ", "),
      status = if (!local) "Metadata only" else if (!eligible)
        "No matching participant" else if (
        any(f$temporal_type %in% "fixed_interval")
      )
        "Measurement stream" else if (
        anyNA(f$expected_bytes) || sum(f$expected_bytes) > 1024^2
      )
        "Outside table limit" else "Available"
    )
  })
  if (!length(out))
    return(data.frame(
      id = character(),
      name = character(),
      person = character(),
      status = character()
    ))
  dplyr::bind_rows(out) |>
    dplyr::arrange(
      dplyr::desc(.data$status == "Available"),
      dplyr::desc(.data$name == "Wear log"),
      .data$id
    )
}

match_glc_selection <- function(pin, index, id) {
  groups <- match_glc_groups(pin, index)
  match_check(
    length(id) == 1L && id %in% groups$id[groups$status == "Available"],
    "Choose an available group for this recording. Metadata alone cannot be read."
  )
  f <- index$files[index$files$file_group_id == id, , drop = FALSE]
  vars <- index$variables
  vars <- vars[
    vars$file_group_id == id &
      !vars$name %in% c("Id", "participant_Id", "file.name", "file_group_id"),
    ,
    drop = FALSE
  ]
  zone <- unique(f$timezone)
  match_check(
    length(unique(f$dataset_id)) == 1L &&
      length(unique(f$participant_id)) == 1L &&
      nrow(vars) > 0 &&
      !anyDuplicated(vars$name) &&
      length(zone) == 1L &&
      !is.na(zone) &&
      preparation_valid_timezone(zone),
    "This file group needs a single dataset, participant and declared time zone with unambiguous fields."
  )
  list(
    id = id,
    name = match_glc_title(f),
    dataset = f$dataset_id[1],
    person = f$participant_id[1],
    paths = f$declared_path,
    device = unique(stats::na.omit(f$device_id)) |> as.character(),
    zone = zone,
    variables = vars
  )
}

match_glc_sha <- function(file) digest::digest(file = file, algo = "sha256")

match_glc_verify <- function(index, paths) {
  root <- file.path(match_glc_root(), "package")
  files <- c(
    "glcdp-manifest.json",
    setdiff(names(index$hashes), index$files$declared_path),
    paths
  )
  expected <- c(index$manifest, index$hashes[files[-1]])
  actual <- file.path(root, files)
  match_check(
    !anyNA(expected) &&
      all(file.exists(actual)) &&
      all(vapply(actual, match_glc_sha, "") == expected),
    "The local package has missing or changed files. No data was read. Choose another source."
  )
  root
}

# Standardized Id is the dataset key used by LightLogWeb's Participant
# grouping. participant_Id is separate and is checked alongside the key.
match_glc_project <- function(x, sel, fields, date) {
  match_check(
    nrow(x) > 0L &&
      nrow(x) <= 12000L &&
      all(
        c("Id", "participant_Id", "file_group_id", "file.name", fields, date[nzchar(date)]) %in%
          names(x)
      ) &&
      all(
        as.character(x$Id) == sel$dataset &
          x$participant_Id == sel$person &
          x$file_group_id == sel$id
      ) &&
      setequal(x$file.name, basename(sel$paths)),
    "Check the selected participant, group and file membership. This step accepts up to 12,000 source rows."
  )
  data <- data.frame(Id = as.character(x$Id))
  if (nzchar(date)) {
    match_check(
      inherits(x[[date]], "POSIXct"),
      "The date key needs a timestamp from the selected file group."
    )
    data$local_day <- format(x[[date]], "%Y-%m-%d", tz = sel$zone)
  }
  for (field in fields) {
    y <- x[[field]]
    if (inherits(y, "POSIXct")) {
      text <- format(y, "%Y-%m-%d %H:%M:%S", tz = sel$zone)
      ok <- !is.na(y)
      if (any(ok))
        match_check(
          all(state_times(text[ok], sel$zone, field) == y[ok]),
          "These timestamps cannot be represented unambiguously at whole-second precision."
        )
      y <- text
    } else if (is.factor(y) || inherits(y, "Date"))
      y <- as.character(y) else if (is.numeric(y)) y <- as.double(y)
    data[[field]] <- y
  }
  match_data_check(data)
  data
}

match_glc_worker <- function(payload, spec = NULL, api = NULL) {
  pin <- payload$pin
  # Resolve the scope from trusted session metadata again, including
  # when the editor or another recording has changed in the meantime.
  cache <- if (!is.null(payload$cache))
    new_session_cache(payload$cache$path, payload$cache$max_bytes)
  index <- match_glc_inventory(pin, cache)
  sel <- match_glc_selection(pin, index, payload$group)
  source <- index$source
  v <- sel$variables
  fields <- payload$fields
  date <- payload$date
  match_check(
    is.character(fields) &&
      length(fields) > 0 &&
      !anyDuplicated(fields) &&
      all(fields %in% v$name) &&
      length(fields) <= 38L &&
      is.character(date) && length(date) == 1L && !is.na(date) &&
      date %in% c("", v$name[v$type == "datetime"]) &&
      (!nzchar(date) || !"local_day" %in% fields),
    "Choose the variables to keep and use a declared timestamp for a local date."
  )
  vars <- v[match(fields, v$name), , drop = FALSE]
  # A timestamp can supply the date key without becoming a saved column.
  inputs <- union(fields, date[nzchar(date)])
  zones <- v$timezone[v$type == "datetime" & v$name %in% inputs]
  match_check(
    all(zones == sel$zone),
    "The timestamps must share the declared source time zone."
  )
  if (is.null(source)) {
    root <- match_glc_verify(index, sel$paths)
  } else {
    api <- glcdp_api(api)
    handle <- match_glc_reopen(source, pin, sel, api)
    root <- tempfile("matching-group-", tmpdir = source$cache_dir)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    index$hashes <- match_glc_download(handle, sel, api, root)
  }
  pkg <- glcdp::glc_open(root, quiet = TRUE)
  match_check(
    isTRUE(pkg$verified) &&
      identical(pkg$repo, pin$repo) &&
      identical(pkg$commit, pin$revision) &&
      identical(pkg$schema_version, pin$schema),
    "The package no longer matches this recording."
  )
  # One explicit selection, never an unscoped read of the package.
  x <- glcdp::glc_read(
    pkg,
    dataset_id = sel$dataset,
    file_group = sel$id,
    files = sel$paths,
    variables = inputs,
    n_max = 12001L,
    problems = "error",
    progress = FALSE
  ) |>
    suppressMessages(classes = "glcdp_local_subset") |>
    glcdp::glc_collect(standardize = "lightlogr")
  data <- match_glc_project(x, sel, fields, date)
  audit <- list(
    pin = pin,
    group = sel$id,
    dataset = sel$dataset,
    participant = sel$person,
    device = sel$device,
    zone = sel$zone,
    files = sel$paths,
    hashes = unname(index$hashes[sel$paths]),
    fields = fields,
    units = as.character(vars$unit),
    types = as.character(vars$type),
    date = date
  )
  if (nzchar(date) && !date %in% fields)
    audit$date_input <- list(name = date, type = "datetime", zone = sel$zone)
  list(
    name = sel$name,
    sheet = "",
    header = 1L,
    delimiter = ",",
    decimal = ".",
    sha = digest::digest(list(audit, data), algo = "sha256"),
    data = data,
    glc = audit
  )
}

match_glc_validate <- function(s, rule) {
  g <- s$glc
  text <- function(x)
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  match_check(
    is.list(g) &&
      text(g$pin$repo) &&
      text(g$pin$revision) &&
      grepl("^[0-9a-f]{40}$", g$pin$revision) &&
      identical(g$pin$version, "1.3.0") &&
      text(g$group) &&
      !g$group %in% g$pin$groups &&
      text(g$dataset) &&
      g$dataset %in% g$pin$ids &&
      all(s$data$Id == g$dataset) &&
      text(g$participant) &&
      (!length(g$pin$people) || g$participant %in% g$pin$people) &&
      text(g$zone) &&
      preparation_valid_timezone(g$zone) &&
      is.character(g$fields) &&
      length(g$fields) > 0 &&
      !anyDuplicated(g$fields) &&
      length(g$fields) == length(g$units) &&
      length(g$fields) == length(g$types) &&
      is.character(g$date) && length(g$date) == 1L && !is.na(g$date) &&
      (if (nzchar(g$date) && !g$date %in% g$fields)
        identical(g$date_input, list(name = g$date, type = "datetime", zone = g$zone))
       else is.null(g$date_input) && g$date %in% c("", g$fields[g$types == "datetime"])) &&
      identical(
        names(s$data),
        c("Id", if (nzchar(g$date)) "local_day", g$fields)
      ) &&
      is.character(g$files) &&
      length(g$files) > 0 &&
      length(g$files) == length(g$hashes) &&
      all(grepl("^[0-9a-f]{64}$", g$hashes)) &&
      identical(s$decimal, ".") &&
      identical(s$delimiter, ",") &&
      identical(s$sha, digest::digest(list(g, s$data), algo = "sha256")),
    "The saved GLC selection is incomplete or changed. Read the file group again."
  )
  check_glc_package_schema(g$pin$schema)
  if (!is.null(rule)) {
    match_check(
      identical(rule$zone, g$zone),
      "Keep the package time zone for this file group."
    )
    match_check(
      all(
        c(rule$start, if (rule$kind == "interval") rule$end) %in%
          g$fields[g$types == "datetime"]
      ),
      "Choose declared timestamps for the start and end. Use Change source to read additional times."
    )
  }
}

match_glc_bind <- function(a, context) {
  if (!is.null(a$source$glc))
    match_check(
      identical(a$source$glc$pin, context$glc),
      "This match belongs to another recording or package revision. Choose a file group from this recording."
    )
}

match_glc_label <- function(s) {
  g <- s$glc
  paste(
    c(
      s$name,
      g$group,
      g$participant,
      g$zone,
      g$pin$repo,
      g$pin$revision,
      paste("Schema", g$pin$schema),
      paste("glcdp", g$pin$version),
      g$device,
      paste(basename(g$files), g$hashes),
      paste("Kept", paste(g$fields, collapse = ", ")),
      if (nzchar(g$date)) paste("local_day from", g$date)
    ),
    collapse = " \u00b7 "
  )
}
