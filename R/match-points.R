# A point has a clock and a value. Never expand a reading to an interval.
point_times <- function(a) {
  rule <- a$point
  values <- a$source$data[[rule$time]]
  if (is.character(values)) {
    fractional <- which(grepl(":[0-9]{2}[.,][0-9]+$", values))
    state_check_rows(
      fractional,
      paste0(
        rule$time,
        ", data row ",
        fractional[1],
        ". This source has fractional seconds. Supply a complete date and time at whole-second precision. ",
        "No timestamps were rounded."
      )
    )
  }
  state_times(values, rule$zone, rule$time)
}

point_validate <- function(a, keys) {
  rule <- a$point
  g <- a$source$glc
  text <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  match_check(
    is.list(rule) &&
      identical(
        names(rule),
        c(
          "time",
          "zone",
          "record_zone",
          "direction",
          "seconds",
          "ties",
          "reuse",
          "device",
          "units"
        )
      ) &&
      all(vapply(
        rule[c("time", "zone", "record_zone", "direction", "ties", "device")],
        text,
        logical(1)
      )) &&
      rule$direction %in% c("exact", "previous", "next", "nearest") &&
      rule$ties %in% c("block", "earlier", "later") &&
      (rule$direction == "nearest" || rule$ties == "block") &&
      is.logical(rule$reuse) &&
      length(rule$reuse) == 1L &&
      !is.na(rule$reuse),
    "Check the time rule, tie choice and reuse setting."
  )
  match_check(
    rule$time %in% names(a$source$data),
    "Choose the source timestamp."
  )
  match_check(
    !rule$time %in% c(names(keys), a$fields),
    "Use separate columns for the timestamp, matching keys and values."
  )
  match_check(
    preparation_valid_timezone(rule$zone) &&
      preparation_valid_timezone(rule$record_zone),
    "Choose the time zone used by the source timestamps."
  )
  match_check(
    is.numeric(rule$seconds) &&
      length(rule$seconds) == 1L &&
      is.finite(rule$seconds) &&
      rule$seconds >= 0 &&
      (rule$direction != "exact" || rule$seconds == 0),
    "Enter a maximum difference in seconds, zero or greater."
  )
  match_check(
    is.character(rule$units) &&
      length(rule$units) == length(a$fields) &&
      !anyNA(rule$units) &&
      all(nchar(rule$units) <= 32L) &&
      nchar(rule$device) <= 120L &&
      !any(grepl("[[:cntrl:]]", c(rule$device, rule$units))) &&
      !any(nzchar(rule$units[a$types != "number"])),
    "Use a short device name and a unit of up to 32 characters per number column."
  )
  if (!is.null(g)) {
    match_check(
      identical(rule$zone, g$zone) &&
        rule$time %in% g$fields[g$types == "datetime"],
      "Use a timestamp and time zone declared in the file group. Read the timestamp first."
    )
    match_check(
      identical(rule$units, point_units(a)) &&
        identical(rule$device, point_device(g)),
      "Use the device and units provided by the file group."
    )
  }
  missing <- which(!stats::complete.cases(keys))
  state_check_rows(
    missing,
    paste(
      "Missing source key on data row",
      missing[1],
      "\u00b7 complete the mapped keys before aligning."
    )
  )
  at <- point_times(a)
  key_time <- keys
  key_time[[rule$time]] <- as.numeric(at)
  duplicates <- which(
    duplicated(key_time) | duplicated(key_time, fromLast = TRUE)
  )
  state_check_rows(
    duplicates,
    paste(
      length(duplicates),
      "source rows have duplicate timestamps for the same key.",
      "Map another group or resolve the duplicates before aligning."
    )
  )
  invisible(TRUE)
}

point_device <- function(g) {
  devices <- unique(g$device[!is.na(g$device) & nzchar(g$device)])
  paste(devices, collapse = ", ")
}

point_units <- function(a) {
  g <- a$source$glc
  unit <- g$units[match(a$fields, g$fields)]
  unit[is.na(unit) | a$types != "number"] <- ""
  unname(unit)
}

point_description <- function(a) {
  p <- a$point
  info <- ifelse(
    nzchar(p$units),
    p$units,
    ifelse(a$types == "number", "unit unspecified", "text")
  )
  paste(
    c(
      paste("Align", p$time, "in", p$zone, "to Datetime in", p$record_zone),
      paste(p$direction, "within", p$seconds, "s inclusive"),
      if (p$direction == "nearest") paste("ties", p$ties),
      if (p$reuse) "reuse allowed" else "no reuse",
      "skip recording gaps, no resampling",
      if (nzchar(p$device)) p$device,
      paste0(a$fields, " \u2192 ", a$targets, " (", info, ")", collapse = ", ")
    ),
    collapse = " \u00b7 "
  )
}

# Join only the mapped key columns and numeric instants. The source position
# links to the original (possibly unsorted) row. Equal instants qualify on
# either side. An exact match is never counted as a tie.
point_candidates <- function(main, lookup, recorded, at, gap, p) {
  keys <- names(main)
  main$recorded <- as.numeric(recorded)
  lookup$at <- as.numeric(at)
  lookup$position <- seq_len(nrow(lookup))
  candidate <- function(by) {
    dplyr::left_join(
      main,
      lookup,
      by = by,
      na_matches = "never",
      relationship = "many-to-one"
    )$position
  }
  earlier <- candidate(dplyr::join_by(!!!keys, closest("recorded" >= "at")))
  later <- candidate(dplyr::join_by(!!!keys, closest("recorded" <= "at")))
  before <- main$recorded - lookup$at[earlier]
  after <- lookup$at[later] - main$recorded
  before[is.na(before)] <- Inf
  after[is.na(after)] <- Inf
  tied <- p$direction == "nearest" &
    !gap &
    before == after &
    before > 0 &
    before <= p$seconds
  nearest <- ifelse(
    before < after | (before == after & p$ties != "later"),
    earlier,
    later
  )
  chosen <- switch(p$direction, previous = earlier, "next" = later, nearest)
  offset <- lookup$at[chosen] - main$recorded
  eligible <- !gap & is.finite(offset) & abs(offset) <= p$seconds
  position <- chosen
  position[!eligible] <- NA_integer_
  list(
    position = position,
    candidate = chosen,
    offset = offset,
    tied = tied,
    earlier = earlier,
    later = later
  )
}

# Describe observed spacing within the actual identity, without changing or
# inferring a sampling rate. Missing intervals can make the spacing irregular.
point_steps <- function(times, keys) {
  group <- dplyr::group_indices(dplyr::group_by(
    keys,
    dplyr::across(dplyr::everything())
  ))
  order <- order(group, times)
  diff(as.numeric(times)[order])[diff(group[order]) == 0]
}

point_spacing <- function(times, keys) {
  steps <- point_steps(times, keys)
  if (!length(steps)) return("single points")
  if (min(steps) == max(steps)) return(paste(min(steps), "s apart"))
  paste0("irregular, ", min(steps), " to ", max(steps), " s apart")
}

# A shared clock can rule out a match between consecutive source readings.
# Use it only for display. It never changes the recording clock or coverage.
point_plot_clocks <- function(recipe, variables) {
  lineage <- preparation_variable_lineage(recipe)
  ids <- vapply(recipe$steps, function(step) step$id, character(1))
  clocks <- list()
  for (variable in intersect(variables, names(lineage))) {
    start <- lineage[[variable]]$history[[1L]]
    if (is.null(start$arguments$point)) next
    i <- match(start$step_id, ids)
    clocks[[variable]] <- list(step = 0)
    # After resampling or changing clock times the original phase may no
    # longer apply. A transformed value at the same instant retains it.
    later <- recipe$steps[seq_along(ids) > i]
    if (any(vapply(later, function(s)
      s$enabled && s$type %in% c("aggregate", "dst", "timezone"), logical(1)))) next
    a <- recipe$steps[[i]]$parameters$arguments
    at <- as.numeric(point_times(a))
    steps <- point_steps(at, match_source_keys(a))
    if (length(steps) < 2L) next
    step <- min(steps)
    # Admit missing whole cycles, never jitter or a different phase by key.
    if (step <= 0 || sum(steps == step) <= length(steps) / 2 ||
        any((at - at[1L]) %% step != 0)) next
    clocks[[variable]] <- list(
      step = step, phase = at[1L] %% step, limit = a$point$seconds,
      direction = a$point$direction
    )
  }
  clocks
}

# Read the original clock from the applied step. The prepared column already
# follows the recording clock, and a later transform can give it a new name.
point_clock_note <- function(recipe, lineage) {
  history <- lineage$history
  if (!length(history) || is.null(history[[1L]]$arguments$point))
    return(NULL)
  ids <- vapply(recipe$steps, function(step) step$id, character(1))
  a <- recipe$steps[[match(history[[1L]]$step_id, ids)]]$parameters$arguments
  spacing <- point_spacing(point_times(a), match_source_keys(a))
  paste(
    "Source timestamps \u00b7", paste0(spacing, "."),
    if (a$point$reuse) "Reuse allowed. A source reading can count in several slots."
    else "Each source reading can match only once."
  )
}

point_join <- function(data, a, main, lookup, values) {
  p <- a$point
  at <- point_times(a)
  recorded <- data$Datetime
  match_check(
    inherits(recorded, "POSIXct") && !anyNA(recorded),
    "Each recording row needs a valid timestamp."
  )
  match_check(
    !any(a$targets %in% names(data)),
    "Choose new column names. A variable already exists."
  )
  gap <- if ("is.implicit" %in% names(data)) data$is.implicit %in% TRUE else
    rep(FALSE, nrow(data))
  z <- point_candidates(main, lookup, recorded, at, gap, p)
  pos <- z$position
  hit <- !is.na(pos)
  count <- function(n)
    format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  time <- function(x) {
    fmt <- if (any(as.numeric(x) %% 1 != 0, na.rm = TRUE))
      "%Y-%m-%d %H:%M:%OS6" else "%Y-%m-%d %H:%M:%S"
    format(x, fmt, tz = p$record_zone)
  }
  # The worker sends a short public explanation plus the actual conflicting
  # times for the editor. No source table or raw record travels with an error.
  block <- function(title, reason, action, field, example = NULL, note = NULL) {
    detail <- list(
      title = title, reason = reason, action = action, field = field,
      zone = p$record_zone, example = example, note = note
    )
    abort_llw(
      paste(reason, action), "preparation",
      diagnostics = list(point = detail), subclass = "llw_match_empty_error"
    )
  }
  if (any(z$tied) && p$ties == "block") {
    i <- which(z$tied)[1]
    block(
      "Two source readings tie",
      paste(
        count(sum(z$tied)), ngettext(sum(z$tied), "tie.", "ties."),
        "One recording row is equidistant from two source readings."
      ),
      "Choose Earlier reading or Later reading for ties, or reduce Maximum difference.",
      "point_ties",
      c("Recording" = time(recorded[i]), "Earlier source" = time(at[z$earlier[i]]),
        "Later source" = time(at[z$later[i]]))
    )
  }
  if (nrow(data) && !any(hit)) {
    available <- which(!gap & is.finite(z$offset))
    if (!length(available))
      block(
        "No matches",
        paste(
          "0 matches. No eligible source reading in this direction for the mapped keys.",
          count(sum(gap)),
          ngettext(sum(gap), "recording gap was excluded.", "recording gaps were excluded.")
        ),
        "Check the mapped keys, dates and time zones, then review Match by time.",
        "point_direction"
      )
    i <- available[which.min(abs(z$offset[available]))]
    limit <- abs(z$offset[i])
    exact <- p$direction == "exact"
    block(
      "No matches",
      paste(
        if (exact) "0 matches at Exact time." else
          paste0("0 matches within ", p$seconds, " s."),
        "The closest eligible pair is", limit, "s apart."
      ),
      paste(
        if (exact) "For this pair, choose Nearest and set" else "For this pair, set",
        "Maximum difference to", limit, "s if that fits your measurements."
      ),
      if (exact) "point_direction" else "point_seconds",
      c("Recording" = time(recorded[i]), "Source" = time(at[z$candidate[i]])),
      "Check both time zones before widening the match."
    )
  }
  uses <- tabulate(pos, nbins = nrow(lookup))
  if (!p$reuse && any(uses > 1L)) {
    # A smaller inclusive limit only removes matches. The first repeated
    # position in distance order sets a strict upper bound for avoiding reuse.
    i <- which(hit)
    i <- i[order(abs(z$offset[i]))]
    distance <- abs(z$offset[i])
    first <- which(duplicated(pos[i]))[1L]
    repeated <- pos[i[first]]
    j <- utils::head(i[pos[i] == repeated], 2L)
    j <- j[order(recorded[j])]
    keep <- distance < distance[first]
    suggest <- any(keep) && p$direction != "exact"
    action <- if (suggest) paste(
      "Set Maximum difference to", max(distance[keep]), "s for", count(sum(keep)),
      ngettext(sum(keep), "match", "matches"), "without reuse, or allow reusing a source reading."
    ) else paste(
      "A smaller limit cannot keep a match without reuse.",
      "Check the mapped keys or allow reusing a source reading."
    )
    n <- sum(uses > 1L)
    relative <- ifelse(
      z$offset[j] == 0, "same time",
      paste(abs(z$offset[j]), "s", ifelse(z$offset[j] > 0, "before", "after"))
    )
    block(
      "Reuse is off",
      paste(count(n), ngettext(n, "source reading", "source readings"),
        "would be used more than once. One source reading matches",
        count(uses[repeated]), "recording rows."),
      action,
      if (suggest) "point_seconds" else "point_reuse",
      c("Source" = time(at[repeated]),
        stats::setNames(time(recorded[j]), paste("Recording \u00b7", relative))),
      if (p$direction == "nearest")
        "Earlier and Later only resolve a tie between two source readings for one recording row."
    )
  }
  stopifnot(length(pos) == nrow(data), !any(hit & gap))
  for (name in names(values)) data[[name]] <- values[[name]][pos]
  delta <- z$offset[hit]
  people <- dplyr::summarise(
    data.frame(Participant = as.character(data$Id), hit = hit, gap = gap),
    Before = dplyr::n(),
    Matched = sum(.data$hit),
    Unmatched = sum(!.data$hit),
    Gaps = sum(.data$gap),
    After = dplyr::n(),
    .by = "Participant"
  )
  missing <- !hit & !gap & is.finite(z$offset)
  no_key <- !gap & is.na(z$earlier) & is.na(z$later)
  no_side <- !hit & !gap & !missing & !no_key
  stopifnot(
    sum(hit) + sum(gap) + sum(missing) + sum(no_key) + sum(no_side) ==
      nrow(data)
  )
  take <- function(mask) utils::head(which(mask), 1L)
  rows <- unique(c(
    take(z$tied),
    take(hit & z$offset < 0),
    take(hit & z$offset > 0),
    take(hit & z$offset == 0),
    utils::head(which(hit), 2L),
    if (any(missing)) which.min(ifelse(missing, abs(z$offset), Inf)),
    take(no_key),
    take(no_side),
    take(gap)
  ))
  status <- ifelse(
    hit[rows],
    "Match",
    ifelse(
      gap[rows],
      "Gap",
      ifelse(
        missing[rows],
        "Too far",
        ifelse(
          no_key[rows],
          "No key",
          if (p$direction == "previous") "No earlier time" else "No later time"
        )
      )
    )
  )
  shown <- z$candidate[rows]
  shown[gap[rows]] <- NA_integer_
  example <- data.frame(
    Recording = time(recorded[rows]),
    Source = time(at[shown]),
    Seconds = ifelse(
      is.na(shown),
      NA_character_,
      sprintf("%+g", z$offset[rows])
    ),
    Result = status,
    values[pos[rows], , drop = FALSE],
    check.names = FALSE,
    row.names = NULL
  )
  unmatched <- which(uses == 0)
  note <- paste(
    count(sum(hit)),
    "matched \u00b7",
    count(sum(!hit)),
    "unmatched \u00b7",
    count(nrow(data)),
    ngettext(nrow(data), "row kept", "rows kept")
  )
  if (nrow(people) > 1L) example$Participant <- as.character(data$Id[rows])
  ids <- data.frame(id = as.character(data$Id))
  if ("file.name" %in% names(data)) ids$file <- data$file.name
  list(
    data = data,
    note = note,
    match = list(
      point = TRUE,
      source = a$source$name,
      settings = match_description(a),
      examples = example,
      rule = p,
      people = people,
      gaps = sum(gap),
      blank = sum(!stats::complete.cases(values)[pos[hit]]),
      used = sum(uses > 0L),
      reused = sum(uses > 1L),
      unused = length(unmatched),
      extra = sum(pmax(uses - 1L, 0L)),
      ties = sum(z$tied),
      earlier = sum(delta < 0),
      later = sum(delta > 0),
      exact = sum(delta == 0),
      too_far = sum(missing),
      no_key = sum(no_key),
      no_side = sum(no_side),
      max = if (length(delta)) max(abs(delta)) else NA_real_,
      spacing = paste(
        "Recording",
        point_spacing(recorded, ids),
        "\u00b7 source",
        point_spacing(at, lookup)
      ),
      remaining = a$source$data[
        utils::head(unmatched, 3L),
        c(a$mapping[nzchar(a$mapping)], p$time),
        drop = FALSE
      ]
    )
  )
}
