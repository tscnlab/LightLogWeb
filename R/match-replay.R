# Export the selected projection when input files are requested. Otherwise read
# the byte-checked original supplied by its owner. No local paths enter code.
match_replay <- function(b, a) {
  s <- a$source
  ext <- tolower(tools::file_ext(s$name))
  b$match_number <- (b$match_number %||% 0L) + 1L
  base <- sprintf("lookup/table-%02d", b$match_number)
  keys <- a$mapping[nzchar(a$mapping)]
  fields <- c(
    keys,
    a$fields,
    a$point$time,
    if (!is.null(a$state))
      c(a$state$start, if (nzchar(a$state$end)) a$state$end)
  )
  path <- paste0(base, ".", if (b$include) "csv" else ext)
  b$notes <- c(
    b$notes,
    if (!is.null(s$glc))
      paste(
        if (b$include) path else "Local GLC group",
        "from",
        match_source_label(s),
        "\u00b7 projection SHA-256",
        s$sha
      ) else
      paste(path, "from", match_source_label(s), "\u00b7 original SHA-256", s$sha)
  )
  if (b$include) {
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp))
    selected <- s$data[fields]
    for (field in names(selected)) {
      x <- selected[[field]]
      if (is.double(x))
        selected[[field]] <- ifelse(
          is.na(x),
          NA_character_,
          sprintf("%.17g", x)
        )
      if (is.logical(x)) selected[[field]] <- as.character(x)
    }
    readr::write_delim(
      selected,
      tmp,
      delim = s$delimiter,
      na = "",
      quote = "all",
      num_threads = 1
    )
    b$require(path, digest::digest(file = tmp, algo = "sha256"), tmp)
  } else if (is.null(s$glc)) b$require(path, s$sha)
  code <- if (!is.null(s$glc) && !b$include)
    match_glc_lookup(b, s$glc) else if (b$include || ext == "csv") {
    b$pkgs <- c(b$pkgs, "readr")
    c(
      if (!is.null(s$glc) && nzchar(s$glc$date) && "local_day" %in% fields)
        sprintf("# local_day was derived from %s in %s.", literal(s$glc$date), literal(s$glc$zone)),
      sprintf("lookup <- readr::read_delim(%s,", literal(path)),
      sprintf(
        "  delim = %s, skip = %d, na = \"\", trim_ws = FALSE, skip_empty_rows = FALSE,",
        literal(s$delimiter),
        if (b$include) 0L else s$header - 1L
      ),
      "  col_types = readr::cols(.default = readr::col_character()))"
    )
  } else {
    b$pkgs <- c(b$pkgs, "readxl")
    c(
      sprintf(
        "lookup <- readxl::read_excel(%s, sheet = %s, trim_ws = FALSE,",
        literal(path),
        literal(s$sheet)
      ),
      sprintf(
        "  range = readxl::cell_limits(c(%dL, 1L), c(NA_integer_, NA_integer_)), col_types = \"list\", .name_repair = \"minimal\")",
        s$header
      ),
      "cell_text <- function(x, time) {",
      "  if (is.na(x)) return(NA_character_)",
      "  if (inherits(x, 'POSIXct')) {",
      "    fmt <- if (time) '%Y-%m-%d %H:%M:%S' else '%Y-%m-%d'",
      "    return(format(round(x, 'secs'), fmt, tz = 'UTC'))",
      "  }",
      "  if (is.numeric(x)) return(sprintf('%.17g', x))",
      "  na_if(as.character(x), '')",
      "}",
      "# Preserve the entire clock if any Excel date in the column has a time of day.",
      "excel_column <- function(cells) {",
      "  has_time <- function(x) inherits(x, 'POSIXct') && !is.na(x) && round(as.numeric(x)) %% 86400 != 0",
      "  time <- any(vapply(cells, has_time, logical(1)))",
      "  vapply(cells, cell_text, character(1), time = time)",
      "}",
      "lookup[] <- lapply(lookup, excel_column)"
    )
  }
  for (i in which(a$types == "number")) {
    b$pkgs <- c(b$pkgs, "readr")
    lhs <- sprintf("lookup[[%s]]", literal(a$fields[i]))
    code <- c(
      code,
      sprintf(
        "%s <- readr::parse_double(%s, na = \"\", locale = readr::locale(decimal_mark = %s))",
        lhs,
        lhs,
        literal(s$decimal)
      )
    )
  }
  layout <- match_levels(a$spec)
  use <- layout[nzchar(a$mapping), , drop = FALSE]
  helper <- make.unique(c(keys, ".lookup_row"))[length(keys) + 1L]
  code <- c(
    code,
    "# Match the grouping labels chosen in Prepare, in recording order.",
    "recording_keys <- tibble::tibble(.rows = nrow(prepared))"
  )
  b$pkgs <- c(b$pkgs, "tibble")
  for (i in seq_along(keys)) {
    field <- sprintf("prepared[[%s]]", literal(use$column[i]))
    rhs <- if (use$active[i]) sprintf("as.character(%s)", field) else
      sprintf(
        "format(prepared$Datetime, '%%Y-%%m-%%d', tz = %s)",
        literal(a$zone)
      )
    code <- c(
      code,
      sprintf("recording_keys[[%s]] <- %s", literal(keys[i]), rhs)
    )
  }
  if (!is.null(a$point)) {
    b$pkgs <- c(b$pkgs, "lubridate")
    b$notes <- c(b$notes, match_description(a))
    return(c(code, point_replay(a, keys)))
  }
  if (!is.null(a$state)) {
    b$pkgs <- c(b$pkgs, "LightLogR", "lubridate")
    return(c(code, state_replay(a, keys)))
  }
  code <- c(
    code,
    sprintf("table_keys <- lookup[%s]", literal(keys)),
    sprintf("table_keys[[%s]] <- seq_len(nrow(lookup))", literal(helper)),
    "matched <- left_join(recording_keys, table_keys, by = names(recording_keys),",
    "  na_matches = 'never', relationship = 'many-to-one')",
    sprintf("position <- matched[[%s]]", literal(helper)),
    "stopifnot(length(position) == nrow(prepared))",
    "print(table(matched = !is.na(position)))"
  )
  for (i in seq_along(a$fields))
    code <- c(
      code,
      sprintf(
        "prepared[[%s]] <- lookup[[%s]][position]",
        literal(a$targets[i]),
        literal(a$fields[i])
      )
    )
  code
}
