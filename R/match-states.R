# The editor can show the offending rows even when they lie beyond its
# first five examples. Only source row indices travel with the error.
state_check_rows <- function(rows, message) {
  if (length(rows))
    abort_llw(
      message,
      "preparation",
      diagnostics = list(table_rows = utils::head(rows, 5L))
    )
}

# One explicit time zone for each table. Treat wall times as labels until
# the user supplies it. Do not repair invalid dates, DST gaps or folds.
state_times <- function(x, zone, field) {
  match_check(is.character(x), paste("Use dated timestamps for", field))
  text <- sub("T", " ", x, fixed = TRUE)
  minute <- !is.na(text) &
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}$", text)
  text[minute] <- paste0(text[minute], ":00")
  pattern <- "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$"
  bad <- which(is.na(text) | !grepl(pattern, text))
  state_check_rows(
    bad,
    paste0(
      field,
      ", data row ",
      bad[1],
      ". Supply a complete date and time, ",
      "for example 2025-04-15 01:59:00. Include the date after midnight."
    )
  )
  fmt <- "%Y-%m-%d %H:%M:%S"
  clock <- as.POSIXct(text, format = fmt, tz = "UTC")
  instant <- lubridate::force_tz(clock, tzone = zone, roll_dst = c("NA", "NA"))
  bad <- which(is.na(instant) | format(instant, fmt, tz = zone) != text)
  state_check_rows(
    bad,
    paste0(
      field,
      ", data row ",
      bad[1],
      ". Invalid, skipped or ambiguous local time in ",
      zone,
      ". Check the calendar or supply unambiguous UTC times and choose UTC."
    )
  )
  instant
}

state_labels <- function(a) {
  if (length(a$fields)) a$source$data[[a$fields]] else
    rep(a$state$fixed, nrow(a$source$data))
}

# Validate the small source before it goes to the worker. Source row numbers
# survive sorting, so each reading can be traced to its original label.
state_windows <- function(a, lookup, convert = FALSE) {
  rule <- a$state
  table <- a$source$data
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  match_check(
    is.list(rule) &&
      identical(
        names(rule),
        c("kind", "start", "end", "zone", "fixed", "bounds", "record_zone")
      ) &&
      all(vapply(rule, scalar, logical(1))) &&
      rule$kind %in% c("interval", "changes") &&
      identical(rule$bounds, "[)") &&
      identical(a$types, "text") &&
      scalar(a$targets),
    "Check the state method, label and new column name."
  )
  match_check(
    preparation_valid_timezone(rule$record_zone),
    "Review the recording time zone before attaching states."
  )
  changes <- rule$kind == "changes"
  match_check(
    preparation_valid_timezone(rule$zone),
    "Choose the time zone used by the source timestamps."
  )
  match_check(
    rule$start %in% names(table),
    if (changes) "Choose the change time." else "Choose the start time."
  )
  if (changes) {
    match_check(
      !nzchar(rule$end) && !nzchar(rule$fixed),
      "Changes need a time and a label column, including an empty closing label."
    )
  } else {
    match_check(rule$end %in% names(table), "Choose the end time.")
  }
  match_check(
    is.character(a$fields) &&
      ((length(a$fields) == 1L &&
        a$fields %in% names(table) &&
        !nzchar(rule$fixed)) ||
        (!length(a$fields) &&
          nzchar(trimws(rule$fixed)) &&
          nchar(rule$fixed) <= 80L &&
          !grepl("[[:cntrl:]]", rule$fixed))),
    "Choose a label column or enter a short label for all intervals."
  )
  key_fields <- a$mapping[nzchar(a$mapping)]
  match_check(
    !anyDuplicated(c(key_fields, rule$start, if (!changes) rule$end, a$fields)),
    "Use separate columns for keys, times and labels."
  )
  state_check_rows(
    which(!stats::complete.cases(lookup)),
    "An interval or change has a missing key. Supply all mapped keys so its owner is clear."
  )
  label <- state_labels(a)
  match_check(
    is.character(label) && !any(!is.na(label) & !nzchar(trimws(label))),
    "Use text labels. Remove spaces from empty closing cells."
  )
  keys <- paste0("key", seq_along(lookup))
  names(lookup) <- keys
  windows <- lookup
  windows$start <- state_times(table[[rule$start]], rule$zone, rule$start)
  windows$source_row <- seq_len(nrow(windows))
  if (!changes) {
    state_check_rows(
      which(is.na(label)),
      "Give every interval a label. Outside the intervals the state stays unknown."
    )
    windows$end <- state_times(table[[rule$end]], rule$zone, rule$end)
    invalid <- which(windows$end <= windows$start)
    state_check_rows(
      invalid,
      paste0(
        "Data row ",
        invalid[1],
        " needs an end after its start. For an overnight interval, enter the next date explicitly."
      )
    )
  }
  windows <- windows[do.call(order, windows[c(keys, "start")]), , drop = FALSE]
  key <- windows[keys]
  first <- !duplicated(key)
  last <- !duplicated(key, fromLast = TRUE)
  if (changes) {
    ties <- which(duplicated(windows[c(keys, "start")]))
    state_check_rows(
      windows$source_row[sort(unique(c(ties - 1L, ties)))],
      paste0(
        "Found ",
        length(ties),
        " duplicate change timestamp",
        if (length(ties) != 1L) "s",
        ". Check data row ",
        windows$source_row[ties[1]],
        ". Keep one change per key and timestamp."
      )
    )
    blank <- is.na(label[windows$source_row])
    missing <- which(last & !blank)
    state_check_rows(
      windows$source_row[missing],
      paste0(
        "Missing closing marker after data row ",
        windows$source_row[missing[1]],
        ". End each key with a dated change and an empty label."
      )
    )
    state_check_rows(
      windows$source_row[first & blank],
      "Begin each key with a labelled change before the closing marker."
    )
    if (!convert) return(invisible(NULL))
    events <- windows[keys]
    events$Datetime <- windows$start
    events$State <- windows$source_row
    z <- events |>
      dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
      LightLogR::sc2interval(full = FALSE, length.restriction = Inf) |>
      dplyr::ungroup()
    windows <- as.data.frame(z[keys])
    windows$start <- lubridate::int_start(z$Interval)
    windows$end <- lubridate::int_end(z$Interval)
    windows$source_row <- z$State
    # A blank change closes the preceding label. Never bridge the next gap.
    windows <- windows[!is.na(label[windows$source_row]), , drop = FALSE]
  } else {
    duplicates <- duplicated(windows[c(keys, "start", "end")])
    ends <- stats::ave(as.numeric(windows$end), cumsum(first), FUN = cummax)
    overlaps <- which(!first & as.numeric(windows$start) < dplyr::lag(ends))
    if (length(overlaps)) {
      i <- overlaps[1]
      previous <- which.max(ifelse(
        seq_len(nrow(windows)) < i &
          cumsum(first) == cumsum(first)[i],
        as.numeric(windows$end),
        -Inf
      ))
      state_check_rows(
        windows$source_row[c(previous, i)],
        paste0(
          length(overlaps),
          " overlapping ",
          if (length(overlaps) == 1) "interval" else "intervals",
          " \u00b7 ",
          sum(duplicates),
          if (sum(duplicates) == 1) " duplicate" else " duplicates",
          ". Data rows ",
          windows$source_row[previous],
          " and ",
          windows$source_row[i],
          " overlap at ",
          format(windows$start[i], "%Y-%m-%d %H:%M:%S", tz = rule$zone),
          ". Correct the bounds, map another key or use separate columns."
        )
      )
    }
  }
  windows
}

state_description <- function(a) {
  rule <- a$state
  paste(
    if (rule$kind == "changes")
      paste("Recorded changes at", rule$start, "\u00b7 blank closes a state") else
      paste(rule$start, "to", rule$end),
    rule$zone,
    "\u00b7 Datetime in",
    rule$record_zone,
    "\u00b7 start included, end excluded \u00b7",
    if (length(a$fields)) a$fields else shQuote(rule$fixed),
    "\u2192",
    a$targets,
    "\u00b7 uncovered time stays unknown"
  )
}

state_join <- function(data, a, main, lookup) {
  windows <- state_windows(a, lookup, convert = TRUE)
  keys <- names(main)
  main$Datetime <- data$Datetime
  match_check(
    inherits(main$Datetime, "POSIXct") && !anyNA(main$Datetime),
    "Use a recording with a valid Datetime on every row."
  )
  match_check(
    !a$targets %in% names(data),
    "Choose a new name. The recording already has this column."
  )
  attached <- main |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    LightLogR::add_states(windows, bounds = "[)", force.tz = FALSE) |>
    dplyr::ungroup()
  stopifnot(
    nrow(attached) == nrow(main),
    identical(attached$Datetime, main$Datetime),
    all(vapply(
      keys,
      function(k) identical(attached[[k]], main[[k]]),
      logical(1)
    ))
  )
  pos <- attached$source_row
  hit <- !is.na(pos)
  stamp <- function(x) format(x, "%Y-%m-%d %H:%M:%S", tz = a$state$zone)
  if (nrow(main) && !any(hit))
    abort_llw(
      paste0(
        "0 of ",
        nrow(main),
        " rows match. Check keys, dates and time zones. ",
        "First recording time in ",
        a$state$zone,
        " is ",
        stamp(main$Datetime[1]),
        ". First interval starts at ",
        stamp(min(windows$start)),
        "."
      ),
      "preparation",
      subclass = "llw_match_empty_error"
    )
  labels <- state_labels(a)
  data[[a$targets]] <- labels[pos]
  gap <- if ("is.implicit" %in% names(data)) data$is.implicit %in% TRUE else
    rep(FALSE, length(hit))
  people <- dplyr::summarise(
    data.frame(Participant = as.character(data$Id), hit = hit, gap = gap),
    Before = dplyr::n(),
    Labelled = sum(.data$hit),
    Unknown = sum(!.data$hit),
    After = dplyr::n(),
    Labelled_gaps = sum(.data$hit & .data$gap),
    .by = "Participant"
  )
  # Show the first window at recording resolution, including the nearest
  # timestamp on either side. Never insert a fictitious boundary reading.
  examples <- integer()
  if (any(hit)) {
    first <- which(hit)[1]
    person <- as.character(data$Id) == as.character(data$Id[first])
    selected <- which(person & !is.na(pos) & pos == pos[first])
    lo <- min(data$Datetime[selected])
    hi <- max(data$Datetime[selected])
    before <- which(person & data$Datetime < lo)
    after <- which(person & data$Datetime > hi)
    examples <- unique(c(
      before[which.max(data$Datetime[before])],
      selected[which.min(data$Datetime[selected])],
      selected[which.max(data$Datetime[selected])],
      after[which.min(data$Datetime[after])],
      utils::head(which(!hit), 1L),
      utils::head(which(hit & gap), 1L)
    ))
  }
  counts <- dplyr::summarise(
    data.frame(Label = data[[a$targets]][hit]),
    Rows = dplyr::n(),
    .by = "Label"
  )
  sample <- data.frame(
    ID = as.character(data$Id[examples]),
    Datetime = stamp(data$Datetime[examples]),
    State = data[[a$targets]][examples],
    check.names = FALSE
  )
  if (any(gap)) sample$Slot <- ifelse(gap[examples], "Gap", "Source")
  bounds <- data.frame(
    Row = windows$source_row,
    Start = stamp(windows$start),
    End = stamp(windows$end),
    Label = labels[windows$source_row],
    Rows = tabulate(pos, nrow(lookup))[windows$source_row]
  )
  names(sample)[3] <- a$targets
  shown <- a$mapping[nzchar(a$mapping)]
  bounds <- cbind(
    bounds,
    a$source$data[windows$source_row, shown, drop = FALSE]
  )
  count <- function(n) format(n, big.mark = ",", scientific = FALSE)
  unknown <- sum(!hit)
  note <- paste(
    count(sum(hit)),
    "labelled \u00b7",
    count(unknown),
    "unknown \u00b7",
    count(length(hit)),
    "rows kept"
  )
  list(
    data = data,
    note = note,
    match = list(
      state = TRUE,
      settings = match_description(a),
      examples = sample,
      people = people,
      counts = counts,
      source = a$source$name,
      bounds = bounds,
      zone = a$state$zone,
      unknown = unknown,
      gaps = sum(gap),
      labelled_gaps = sum(hit & gap),
      unused = sum(bounds$Rows == 0L)
    )
  )
}
