# Small local lookups. Keep a plain, bounded copy of the parsed sheet. No upload
# path, workbook code or external reference is used when replaying a project.
match_check <- function(ok, message) {
  if (!isTRUE(ok)) abort_llw(message, "preparation")
}

match_file_type <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  match_check(
    length(path) == 1L &&
      file.exists(path) &&
      file.size(path) <= 1024^2 &&
      length(ext) == 1L &&
      ext %in% c("csv", "xls", "xlsx") &&
      nchar(name) <= 180 &&
      !grepl("[/\\\\[:cntrl:]]", name),
    "Choose a CSV, XLS or XLSX file up to 1 MiB with a short file name."
  )
  if (ext != "csv") {
    match_check(
      identical(readxl::format_from_signature(path), ext),
      "The Excel file does not match the selected format."
    )
    if (ext == "xlsx") {
      index <- utils::unzip(path, list = TRUE)
      match_check(
        nrow(index) < 200 &&
          sum(index$Length) < 8 * 1024^2 &&
          "xl/workbook.xml" %in% index$Name,
        "Choose a small, unencrypted workbook."
      )
    }
  }
  ext
}

match_excel_column <- function(cells) {
  kinds <- vapply(
    cells,
    function(cell) {
      if (is.na(cell)) return("missing")
      if (inherits(cell, "POSIXct")) return("date")
      typeof(cell)
    },
    ""
  )
  types <- setdiff(unique(kinds), "missing")
  match_check(
    length(types) <= 1L,
    "A column mixes Excel types. Use one type per column and store identifiers as text."
  )
  if (!length(types)) return(rep(NA_character_, length(cells)))
  if (types == "date") {
    # readxl stores Excel wall clocks on a UTC carrier. Keep the clock text
    # until the user supplies the source zone. Do not truncate a time to a day.
    seconds <- vapply(cells, as.numeric, numeric(1))
    match_check(
      all(is.na(seconds) | abs(seconds - round(seconds)) < 1e-5),
      "Use whole-second timestamps for Excel dates and times."
    )
    has_time <- any(round(seconds) %% 86400 != 0, na.rm = TRUE)
    fmt <- if (has_time) "%Y-%m-%d %H:%M:%S" else "%Y-%m-%d"
    return(format(
      as.POSIXct(round(seconds), origin = "1970-01-01", tz = "UTC"),
      fmt,
      tz = "UTC"
    ))
  }
  unlist(cells, use.names = FALSE)
}

match_data_check <- function(data) {
  match_check(
    identical(class(data), "data.frame") &&
      ncol(data) %in% 2:40 &&
      nrow(data) > 0L && nrow(data) <= 12000L &&
      nrow(data) * ncol(data) <= 120000L,
    "Use 2 to 40 columns and 1 to 12,000 data rows (up to 120,000 cells). Check the header and separator."
  )
  match_check(
    !anyNA(names(data)) &&
      all(nzchar(trimws(names(data)))) &&
      !anyDuplicated(names(data)) &&
      all(nchar(names(data)) <= 60) &&
      !any(grepl("[[:cntrl:]]", names(data))),
    "Use distinct, non-empty headings up to 60 characters. Check the header row."
  )
  match_check(
    all(vapply(
      data,
      function(x)
        is.null(attributes(x)) &&
          length(x) == nrow(data) &&
          (is.character(x) ||
            is.logical(x) ||
            (is.double(x) && all(is.na(x) | is.finite(x)))) &&
          all(is.na(x) | nchar(x) <= 256),
      logical(1)
    )),
    "Use plain text or numbers and cells up to 256 characters long."
  )
}

match_read <- function(
  path,
  name,
  sheet = "",
  header = 1L,
  delimiter = ",",
  decimal = "."
) {
  ext <- match_file_type(path, name)
  match_check(
    length(header) == 1L && header %in% 1:50,
    "Choose a header row from 1 to 50."
  )
  if (ext == "csv") {
    match_check(
      delimiter %in% c(",", ";", "\t", "|") && decimal %in% c(".", ","),
      "Choose the separator and decimal mark."
    )
    # All fields start as characters. Only designated value fields can become numbers.
    x <- readr::read_delim(
      path,
      delim = delimiter,
      skip = header - 1L,
      n_max = 12001,
      name_repair = "minimal",
      na = "",
      trim_ws = FALSE,
      skip_empty_rows = FALSE,
      col_types = readr::cols(.default = readr::col_character()),
      locale = readr::locale(decimal_mark = decimal, encoding = "UTF-8"),
      progress = FALSE,
      show_col_types = FALSE,
      num_threads = 1
    )
    match_check(
      nrow(readr::problems(x)) == 0L,
      "Some rows have different numbers of fields. Check the separator, quotes and header row."
    )
    sheet <- ""
  } else {
    delimiter <- ","
    decimal <- "."
    match_check(
      sheet %in% readxl::excel_sheets(path),
      "Select a sheet in the workbook."
    )
    # Verify a physical header row and constrain sparse sheets before reading
    # the values. A blank line must not silently change which row is the header.
    limits <- readxl::cell_limits(
      c(as.integer(header), 1L),
      c(as.integer(header), 41L)
    )
    heading <- readxl::read_excel(
      path,
      sheet = sheet,
      range = limits,
      col_names = FALSE,
      col_types = "text",
      trim_ws = FALSE,
      .name_repair = "minimal",
      progress = FALSE
    )
    labels <- unlist(heading, use.names = FALSE)
    match_check(
      !is.na(labels[1]) && is.na(labels[41L]),
      "Check the header row. The first heading must be in column A and there can be up to 40 columns."
    )
    x <- readxl::read_excel(
      path,
      sheet = sheet,
      skip = header - 1L,
      n_max = 12001L,
      col_types = "list",
      trim_ws = FALSE,
      .name_repair = "minimal",
      progress = FALSE
    )
    match_check(
      nrow(x) <= 12000 &&
        ncol(x) <= 40 &&
        identical(names(x), labels[seq_along(x)]),
      "Limit the sheet to 12,000 data rows and 40 columns."
    )
    for (j in seq_along(x)) x[[j]] <- match_excel_column(x[[j]])
  }
  for (j in seq_along(x))
    if (is.character(x[[j]])) {
      field <- x[[j]]
      match_check(
        all(validUTF8(field)),
        "Save text in UTF-8 and read the table again."
      )
      field[!is.na(field) & field == ""] <- NA_character_
      x[[j]] <- field
    }
  data <- as.data.frame(x, check.names = FALSE, stringsAsFactors = FALSE)
  attributes(data) <- list(
    names = names(x),
    row.names = seq_len(nrow(x)),
    class = "data.frame"
  )
  match_data_check(data)
  list(
    name = name,
    sheet = sheet,
    header = as.integer(header),
    delimiter = delimiter,
    decimal = decimal,
    sha = digest::digest(file = path, algo = "sha256"),
    data = data
  )
}

match_source_label <- function(source) {
  if (!is.null(source$glc)) return(match_glc_label(source))
  fmt <- if (nzchar(source$sheet)) source$sheet else
    paste(
      switch(
        source$delimiter,
        "," = "comma",
        ";" = "semicolon",
        "\t" = "tab",
        "|" = "pipe"
      ),
      "separator \u00b7 decimal",
      if (source$decimal == ",") "comma" else "point"
    )
  paste(source$name, fmt, paste("header", source$header), sep = " \u00b7 ")
}

match_values <- function(a) {
  if (!is.null(a$state)) {
    return(stats::setNames(data.frame(label = state_labels(a)), a$targets))
  }
  v <- a$source$data[a$fields]
  for (i in seq_along(v)) {
    x <- v[[i]]
    if (a$types[i] == "number") {
      if (is.character(x)) {
        normalized <- if (a$source$decimal == ",")
          sub(",", ".", x, fixed = TRUE) else x
        invalid <- if (a$source$decimal == ",") grepl(".", x, fixed = TRUE) else
          grepl(",", x, fixed = TRUE)
        ok <- !invalid &
          grepl(
            "^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$",
            normalized
          )
        match_check(
          all(is.na(x) | ok),
          paste(
            "Check the decimal mark for",
            names(v)[i],
            "or choose Text. Use numbers without thousands separators."
          )
        )
        x <- as.numeric(normalized)
      }
      match_check(
        is.numeric(x) && all(is.na(x) | is.finite(x)),
        "Only finite numeric values can be added as numbers."
      )
      v[[i]] <- x
    } else if (is.double(x)) {
      v[[i]] <- ifelse(is.na(x), NA_character_, sprintf("%.17g", x))
    } else v[[i]] <- as.character(x)
  }
  names(v) <- a$targets
  v
}
