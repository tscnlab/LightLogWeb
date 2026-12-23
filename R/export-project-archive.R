# Project archives use an exact member order and bounded stored entries.
# Check the directory and payloads before decoding. Never source project contents.
project_write <- function(
  record,
  analysis,
  file,
  progress = function(...) NULL,
  subset = FALSE
) {
  layout <- project_layout()
  parts <- list()
  if (glc_eligible(record)) {
    parts <- tryCatch(
      source_members(record, subset, progress),
      selection_error = function(e) reject_project(conditionMessage(e))
    )
    layout <- if (registry_source(record))
      registry_layout(c(project_files, names(parts))) else source_layout(subset)
  } else project_require(!subset, selection_issue)
  progress("Collecting applied settings")
  state <- project_state(record, analysis)
  check_portable(state)
  progress("Packing canonical readings")
  raw <- project_encode(
    unserialize(record$raw_payload),
    layout$member_limits[2]
  )
  spec <- project_encode(state, layout$member_limits[3])
  rest <- c(
    list(
      raw.rds = raw$data,
      state.rds = spec$data,
      README.txt = charToRaw(layout$project_readme)
    ),
    parts
  )
  manifest <- project_manifest(rest, raw, spec, layout$schema)
  write_project_zip(
    file,
    c(list(manifest.json = manifest_json(manifest)), rest),
    layout
  )
  invisible(manifest)
}

project_limit <- 134217728

project_files <- c("manifest.json", "raw.rds", "state.rds", "README.txt")

registry_layout <- function(entries) {
  fixed <- c(project_files, source_names)
  count <- length(entries) - length(fixed)
  project_require(count >= 0L && identical(head(entries, length(fixed)), fixed))
  if (count > 0L) {
    extra <- tail(entries, count)
    project_require(
      count > 1L &&
        identical(extra[1L], "glc/glcdp-manifest.json") &&
        all(startsWith(extra, "glc/")) &&
        safe_names(substring(extra, 5L))
    )
  }
  limits <- c(
    1024^2,
    member_limits[-1],
    4 * 1024^2,
    8 * 1024^2,
    8 * 1024^2,
    if (count) c(1024^2, rep(project_limit, count - 1L))
  )
  readme <- paste(
    c(
      "LightLogWeb portable project, version 1.2",
      "Keep this file private. Open it through the project loader to rebuild the analysis from saved readings.",
      registry_notes(count > 0L)
    ),
    collapse = "\n"
  )
  project_layout("1.2.0", entries, limits, readme)
}

reject_project <- function(message) {
  stop(structure(
    list(message = message, call = NULL),
    class = c("project_error", "error", "condition")
  ))
}

project_unpack <- function(file, progress = function(...) NULL) {
  n <- project_count(file)
  if (n == length(project_files)) return(v1_unpack(file, progress))
  tryCatch(
    {
      m <- source_header(file)
      if (!identical(m$schema, "1.2.0")) return(legacy_unpack(file, progress))
      layout <- registry_layout(c("manifest.json", names(m$files)))
      project_require(n == length(layout$entries))
      z <- v1_unpack(file, progress, layout)
      progress("Checking the original selection, metadata and edits")
      x <- list(
        source_manifest = z$state$source,
        raw_checksum = z$state$raw_checksum,
        factual_metadata = z$state$metadata,
        metadata_bundle = list(overlay = z$state$overlay)
      )
      source_require(registry_source(x))
      parts <- z$extra[-seq_along(source_names)]
      z$subset <- length(parts) > 0L
      files <- list()
      if (z$subset) {
        names(parts) <- substring(names(parts), 5L)
        files <- check_download(parts, x$source_manifest$details)
      }
      source_require(identical(
        z$extra[source_names],
        selection_files(x, z$subset, files)
      ))
      z$extra <- NULL
      z
    },
    selection_error = function(e)
      reject_project(
        "The saved GLC source, metadata or file inventory is inconsistent. Choose an intact copy."
      )
  )
}

project_require <- function(
  ok,
  message = "Project contents are incomplete or damaged. Choose an intact copy."
) {
  if (!isTRUE(ok)) reject_project(message)
}

source_layout <- function(subset) {
  p <- source_pin()
  project_layout(
    "1.1.0",
    c(project_files, source_names, if (subset) file.path("glc", glc_paths(p))),
    c(
      32768,
      member_limits[-1],
      65536,
      2 * 1024^2,
      8 * 1024^2,
      if (subset) c(32768, p$bytes)
    ),
    source_readme(subset)
  )
}

member_limits <- c(8192, 167772160, 25165824, 8192)

project_manifest <- function(contents, raw, state, schema = "1.0.0") {
  list(
    format = "LightLogWeb",
    schema = schema,
    versions = project_versions(),
    files = lapply(
      contents,
      function(x) list(bytes = length(x), sha256 = project_hash(x))
    ),
    expanded = list(
      raw = raw[c("bytes", "hash")],
      state = state[c("bytes", "hash")]
    )
  )
}

read_project_zip <- function(path, layout = project_layout()) {
  size <- file.size(path)
  project_require(
    is.finite(size) && size > 0 && size <= project_limit,
    "Choose a non-empty .llwproj file up to 128 MiB."
  )
  connection <- file(path, "rb", raw = TRUE)
  on.exit(close(connection))
  index <- raw()
  position <- 0
  contents <- list()
  for (i in seq_along(layout$entries)) {
    name <- layout$entries[i]
    header <- readBin(connection, "raw", 30L + nchar(name, type = "bytes"))
    issue <- "This file has an unsafe or unsupported archive layout. Choose an original .llwproj file."
    project_require(
      length(header) == 30L + nchar(name, type = "bytes") &&
        identical(
          header[-(15:26)],
          zip_headers(name, raw(), 0)$header[-(15:26)]
        ),
      issue
    )
    n <- sum(as.numeric(header[19:22]) * 256^(0:3))
    project_require(
      n > 0 &&
        n <= layout$member_limits[i] &&
        n <= size - position - length(header) &&
        identical(header[19:22], header[23:26]),
      "Project file sizes are invalid or exceed the allowed limits."
    )
    bytes <- readBin(connection, "raw", n)
    info <- zip_headers(name, bytes, position)
    project_require(
      length(bytes) == n && identical(header, info$header),
      "A project checksum failed. Choose an intact copy."
    )
    index <- c(index, info$central)
    position <- position + length(header) + n
    contents[[name]] <- bytes
  }
  end <- zip_tail(index, position, length(layout$entries))
  project_require(
    position + length(end) == size &&
      identical(readBin(connection, "raw", length(end)), end),
    "The project directory is damaged or contains unexpected entries."
  )
  contents
}

write_project_zip <- function(path, contents, layout = project_layout()) {
  stopifnot(
    identical(names(contents), layout$entries),
    all(vapply(contents, is.raw, logical(1)))
  )
  connection <- file(path, "wb")
  on.exit(close(connection))
  index <- raw()
  position <- 0
  for (name in names(contents)) {
    bytes <- contents[[name]]
    info <- zip_headers(name, bytes, position)
    writeBin(info$header, connection)
    writeBin(bytes, connection)
    index <- c(index, info$central)
    position <- position + length(info$header) + length(bytes)
  }
  end <- zip_tail(index, position, length(layout$entries))
  project_require(
    position + length(end) <= project_limit,
    "This project exceeds the 128 MiB file limit. Choose a smaller dataset."
  )
  writeBin(end, connection)
  invisible(path)
}

zip_number <- function(n, width = 4L) {
  as.raw(floor(n / 256^(seq_len(width) - 1L)) %% 256)
}

zip_short <- function(...) unlist(lapply(c(...), zip_number, width = 2L))

check_portable <- function(x) {
  if (is.character(x)) {
    project_require(
      !any(grepl(
        "^(file:|/Users/|/home/|/private/|/var/|/tmp/|[A-Za-z]:[/\\\\])|://[^/ ]+:[^/ ]+@",
        x
      )),
      "The source contains a private computer path or sign-in detail. It cannot be included."
    )
  } else if (is.list(x)) {
    project_require(
      !any(
        tolower(names(x)) %in%
          c(
            "password",
            "authorization",
            "token",
            "api_key",
            "secret",
            "access_token",
            "cache_path",
            "datapath"
          )
      ),
      "Private session or sign-in details cannot be included in a project."
    )
    for (i in seq_along(x)) check_portable(.subset2(x, i))
  }
  invisible(NULL)
}

manifest_json <- function(m)
  charToRaw(as.character(jsonlite::toJSON(m, auto_unbox = TRUE, pretty = TRUE)))

project_encode <- function(value, cap) {
  plain <- serialize(value, NULL, version = 2)
  project_require(
    length(plain) <= cap,
    "The data exceed this project version\u2019s expanded size limit. Choose a smaller dataset."
  )
  path <- tempfile(tmpdir = tempdir())
  on.exit(unlink(path))
  stream <- gzfile(path, open = "wb", compression = 1L)
  tryCatch(writeBin(plain, stream), finally = close(stream))
  list(
    data = readBin(path, "raw", file.size(path)),
    bytes = length(plain),
    hash = project_hash(plain)
  )
}

project_readme <- "LightLogWeb portable project, version 1\nKeep this file private. It contains readings, identifiers, times and metadata.\nIn LightLogWeb choose Save & export, then Open project. Check the preview and open a copy.\nThe raw.rds file holds canonical readings. state.rds holds applied preparation, metadata,\nsettings, and any saved metric and view specifications. The manifest lists versions and SHA-256 checksums.\nUse Metrics > Calculate to rebuild results. In Visualize use Replay saved view for a stored chart.\nThis development version includes no original files, cached results or generated analysis code.\nOnly open projects through the validated loader. Do not execute files from an untrusted source."

bad_data <- "This project contains unsupported or invalid data. Save it again from a compatible LightLogWeb version."

project_hash <- function(bytes)
  digest::digest(bytes, "sha256", serialize = FALSE)

legacy_unpack <- function(file, progress = function(...) NULL) {
  n <- project_count(file)
  if (n == length(project_files)) return(v1_unpack(file, progress))
  subset <- n > length(project_files) + length(source_names)
  layout <- source_layout(subset)
  project_require(
    n == length(layout$entries),
    "Unexpected project contents. Choose an original .llwproj file."
  )
  z <- v1_unpack(file, progress, layout)
  progress("Checking the GLC selection and original metadata")
  tryCatch(
    {
      x <- list(
        source_manifest = z$state$source,
        raw_checksum = z$state$raw_checksum,
        factual_metadata = z$state$metadata,
        metadata_bundle = list(overlay = z$state$overlay)
      )
      source_require(identical(
        z$extra[source_names],
        selection_files(x, subset)
      ))
      if (subset) {
        bytes <- z$extra[-seq_along(source_names)]
        names(bytes) <- substring(names(bytes), 5L)
        verify_subset(bytes)
      }
    },
    selection_error = function(e)
      reject_project(
        "The GLC source, edits or original files differ from the saved selection. Choose an intact project."
      )
  )
  z$extra <- NULL
  z$subset <- subset
  z
}

project_count <- function(path) {
  size <- file.size(path)
  project_require(
    is.finite(size) && size <= project_limit,
    "Choose a .llwproj file up to 128 MiB."
  )
  damaged <- "The project directory is damaged or incomplete. Choose an intact copy."
  project_require(size >= 22L, damaged)
  con <- file(path, "rb", raw = TRUE)
  on.exit(close(con))
  seek(con, size - 22L, origin = "start")
  footer <- readBin(con, "raw", 22L)
  project_require(
    length(footer) == 22L &&
      identical(footer[1:8], zip_short(19280, 1541, 0, 0)) &&
      identical(footer[9:10], footer[11:12]) &&
      identical(footer[21:22], zip_short(0)),
    damaged
  )
  sum(as.numeric(footer[11:12]) * c(1, 256))
}

source_header <- function(file) {
  con <- file(file, "rb", raw = TRUE)
  on.exit(close(con))
  name <- project_files[1L]
  header <- readBin(con, "raw", 30L + nchar(name))
  project_require(length(header) == 30L + nchar(name))
  n <- sum(as.numeric(header[19:22]) * 256^(0:3))
  project_require(n > 0 && n <= 1024^2)
  bytes <- readBin(con, "raw", n)
  project_require(
    length(bytes) == n && identical(header, zip_headers(name, bytes, 0)$header)
  )
  bounded_json(bytes)
}

v1_unpack <- function(
  file,
  progress = function(...) NULL,
  layout = project_layout()
) {
  progress("Checking file layout and checksums")
  files <- read_project_zip(file, layout)
  m <- files[[1L]]
  problem <- "The project manifest is invalid. Choose an intact copy."
  project_require(
    !any(m == as.raw(0)) &&
      (if (layout$schema == "1.2.0") length(m) <= 1024^2 else
        sum(m %in% charToRaw("[{")) < 80),
    problem
  )
  manifest <- tryCatch(
    jsonlite::parse_json(rawToChar(m), simplifyVector = FALSE),
    error = function(e) reject_project(problem)
  )
  project_require(
    is.list(manifest) && identical(manifest$format, "LightLogWeb"),
    problem
  )
  project_require(
    identical(manifest$schema, layout$schema),
    "Unsupported project version. Use a LightLogWeb version that supports this file."
  )
  project_require(
    identical(manifest$versions, project_versions()),
    "These R or package versions differ. Open the project with the versions listed in its manifest."
  )
  project_require(
    identical(m, manifest_json(manifest)) &&
      identical(files[[4L]], charToRaw(layout$project_readme)),
    problem
  )
  details <- manifest$expanded
  project_require(
    is.list(details) && is.list(details$raw) && is.list(details$state),
    problem
  )
  expected <- project_manifest(
    files[-1L],
    details$raw,
    details$state,
    layout$schema
  )
  project_require(
    identical(manifest, expected),
    "The project inventory or checksum does not match. Choose an intact copy."
  )
  decode <- function(i, entry) {
    plain <- project_inflate(
      files[[i]],
      entry$bytes,
      entry$hash,
      layout$member_limits[i]
    )
    read_project_data(plain)
  }
  progress("Checking metadata and data types")
  state <- decode(3L, details$state)
  raw <- decode(2L, details$raw)
  list(state = state, raw = raw, extra = files[-seq_len(4L)], schema = layout$schema)
}

project_versions <- function() {
  versions <- lapply(
    c("LightLogWeb", "LightLogR", "dplyr", "lubridate", "glcdp", "shiny"),
    function(p) as.character(utils::packageVersion(p))
  )
  names(versions) <- c(
    "LightLogWeb",
    "LightLogR",
    "dplyr",
    "lubridate",
    "glcdp",
    "shiny"
  )
  c(
    list(R = as.character(getRversion()), engine = "m125-s10-348ceadda7ff"),
    versions
  )
}

zip_headers <- function(name, bytes, offset) {
  size <- zip_number(length(bytes))
  path <- charToRaw(name)
  crc <- rev(digest::digest(
    bytes,
    algo = "crc32",
    serialize = FALSE,
    raw = TRUE
  ))
  fields <- c(
    zip_short(20, 0, 0, 0, 33),
    crc,
    size,
    size,
    zip_short(length(path), 0)
  )
  list(
    header = c(zip_short(19280, 1027), fields, path),
    central = c(
      zip_short(19280, 513, 20),
      fields,
      zip_short(0, 0, 0, 0, 0),
      zip_number(offset),
      path
    )
  )
}

zip_tail <- function(index, offset, n) {
  c(
    index,
    zip_short(19280, 1541, 0, 0, n, n),
    zip_number(length(index)),
    zip_number(offset),
    zip_short(0)
  )
}

bounded_json <- function(bytes, limit = 1024^2) {
  source_require(
    is.raw(bytes) &&
      length(bytes) > 0L &&
      length(bytes) <= limit &&
      !any(bytes == as.raw(0))
  )
  tokens <- as.integer(bytes)
  i <- seq_along(tokens)
  slashes <- i - cummax(ifelse(tokens == 92L, 0L, i))
  escaped <- c(FALSE, head(slashes, -1L) %% 2L == 1L)
  outside <- cumsum(tokens == 34L & !escaped) %% 2L == 0L
  depth <- cumsum(
    outside * ((tokens %in% c(91L, 123L)) - (tokens %in% c(93L, 125L)))
  )
  source_require(all(depth >= 0L & depth < 32L) && tail(depth, 1L) == 0L)
  tryCatch(
    jsonlite::parse_json(rawToChar(bytes), simplifyVector = FALSE),
    error = function(e) source_error(subset_issue)
  )
}

project_inflate <- function(bytes, size, hash, cap) {
  project_require(
    is.integer(size) &&
      length(size) == 1L &&
      size > 14 &&
      size <= cap &&
      identical(bytes[1:4], as.raw(c(31, 139, 8, 0))) &&
      identical(tail(bytes, 4L), zip_number(size)),
    "The expanded project size or encoding is invalid."
  )
  stream <- gzcon(rawConnection(bytes, open = "rb"), allowNonCompressed = FALSE)
  on.exit(close(stream))
  plain <- readBin(stream, "raw", size + 1L)
  project_require(
    length(plain) == size && identical(project_hash(plain), hash),
    "The expanded project failed its checksum. Choose an intact copy."
  )
  plain
}

read_project_data <- function(bytes) {
  con <- rawConnection(bytes, "rb")
  on.exit(close(con))
  expect <- function(ok) if (!isTRUE(ok)) reject_project(bad_data)
  take <- function(n = 1L) {
    v <- readBin(con, "integer", n, endian = "big")
    expect(length(v) == n && !anyNA(v))
    v
  }
  expect(
    identical(readBin(con, "raw", 2L), charToRaw("X\n")) && take(3L)[1L] == 2L
  )
  symbols <- character()
  nodes <- 0L
  remaining <- length(bytes)
  strings <- 0L
  string <- function() {
    h <- readBin(con, "integer", 2L, endian = "big")
    if (
      length(h) != 2L ||
        !h[1L] %in% c(9L, 262153L, 32777L) ||
        is.na(h[2L]) ||
        h[2L] < -1L ||
        h[2L] > 1024^2
    )
      reject_project(bad_data)
    if (h[2L] == -1L) return(NA_character_)
    b <- readBin(con, "raw", h[2L])
    if (length(b) != h[2L] || any(b == as.raw(0))) reject_project(bad_data)
    value <- rawToChar(b)
    if (h[1L] == 32777L) Encoding(value) <- "UTF-8"
    value
  }
  attribute_name <- function() {
    id <- take()
    if (id == 1L) {
      key <- string()
      expect(key %in% project_attrs && !key %in% symbols)
      symbols <<- c(symbols, key)
      return(key)
    }
    i <- id %/% 256L
    expect(id %% 256L == 255L && i >= 1L && i <= length(symbols))
    symbols[[i]]
  }
  value <- function(depth = 0L) {
    nodes <<- nodes + 1L
    expect(depth <= 48L && nodes <= 60000L)
    tag <- take()
    if (tag == 254L) return(NULL)
    kind <- tag %% 256L
    expect(tag >= 0L && tag < 1024L && kind %in% c(10L, 13L, 14L, 16L, 19L))
    n <- take()
    expect(n >= 0L && n <= 4000000L)
    remaining <<- remaining - n * if (kind %in% c(14L, 16L)) 8 else 4
    expect(remaining >= 0)
    if (kind == 19L) {
      expect(n <= 40000L)
      x <- lapply(seq_len(n), function(i) value(depth + 1L))
    } else if (kind == 16L) {
      strings <<- strings + n
      expect(strings <= 4500000L)
      x <- character(n)
      for (i in seq_len(n)) x[i] <- string()
      expect(all(validUTF8(x)))
    } else {
      x <- readBin(
        con,
        if (kind == 14L) "double" else "integer",
        n,
        endian = "big"
      )
      expect(length(x) == n)
      if (kind == 10L) {
        expect(all(is.na(x) | x == 0L | x == 1L))
        x <- as.logical(x)
      }
    }
    if (tag >= 512L) {
      a <- list()
      repeat {
        header <- take()
        if (header == 254L) break
        expect(header == 1026L)
        key <- attribute_name()
        expect(!key %in% names(a))
        item <- value(depth + 1L)
        expect(!is.null(item))
        a[[key]] <- item
      }
      x <- project_attributes(x, a)
    }
    expect(is.object(x) == (bitwAnd(tag, 256L) != 0L))
    x
  }
  result <- value()
  expect(!length(readBin(con, "raw", 1L)))
  expect(identical(serialize(result, NULL, version = 2), bytes))
  result
}

project_attrs <- c(
  "names",
  "class",
  "levels",
  "row.names",
  "tzone",
  "groups",
  "ptype",
  ".drop",
  "units"
)

project_list_classes <- c(
  "llw_source_manifest",
  "llw_raw_import_preflight",
  "llw_source_metadata",
  "llw_metadata_overlay",
  "llw_metadata_bundle",
  "llw_metadata_index",
  "llw_grouping_spec",
  "llw_plot_grouping",
  "llw_recipe",
  "llw_recipe_step",
  "llw_raw_import_quality",
  "llw_glc_selected_metadata",
  "llw_metadata_relationships",
  "llw_glcdp_runtime_provenance",
  "llw_glc_library_integration",
  "llw_analysis_settings",
  "llw_append_source_mapping",
  "llw_append_spec",
  "llw_dataset_inventory",
  "llw_append_mapping",
  "llw_append_plan",
  "llw_column_mapping"
)

project_layout <- function(
  schema = "1.0.0",
  entries = project_files,
  limits = member_limits,
  readme = project_readme
) {
  list(
    schema = schema,
    entries = entries,
    member_limits = limits,
    project_readme = readme
  )
}
