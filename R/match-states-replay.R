# The lookup bytes were verified when the analysis opened. Keep the two
# explicit calls in the exported lesson and never manufacture a closing time.
state_replay <- function(a, keys) {
  rule <- a$state
  changes <- rule$kind == "changes"
  c(
    "# Read wall clocks in the table's declared time zone. Reject DST gaps and folds.",
    sprintf("table_zone <- %s", literal(rule$zone)),
    "table_time <- function(text) {",
    "  text <- sub('T', ' ', text, fixed = TRUE)",
    "  text <- ifelse(nchar(text) == 16L, paste0(text, ':00'), text)",
    "  fmt <- '%Y-%m-%d %H:%M:%S'",
    "  clock <- as.POSIXct(text, format = fmt, tz = 'UTC')",
    "  instant <- lubridate::force_tz(clock, table_zone, roll_dst = c('NA', 'NA'))",
    "  stopifnot(!anyNA(instant), all(format(instant, fmt, tz = table_zone) == text))",
    "  instant",
    "}",
    sprintf("events <- lookup[%s]", literal(keys)),
    "stopifnot(all(complete.cases(events)))",
    "# Use the same key names on both sides. Keep the recording rows in order.",
    "keys <- paste0('key', seq_along(events))",
    "names(recording_keys) <- names(events) <- keys",
    "recording_keys$Datetime <- prepared$Datetime",
    if (length(a$fields))
      sprintf("labels <- lookup[[%s]]", literal(a$fields)) else
      sprintf("labels <- rep(%s, nrow(events))", literal(rule$fixed)),
    if (changes)
      c(
        "# The next change ends the current state. An empty label closes coverage.",
        sprintf(
          "events$Datetime <- table_time(lookup[[%s]])",
          literal(rule$start)
        ),
        "events$State <- seq_len(nrow(events))",
        "stopifnot(!anyDuplicated(events[c(keys, 'Datetime')]))",
        "changes <- events |> group_by(across(all_of(keys))) |> arrange(Datetime, .by_group = TRUE)",
        "last_rows <- changes |> slice_tail(n = 1) |> pull(State)",
        "stopifnot(all(is.na(labels[last_rows])))",
        "windows <- changes |>",
        "  LightLogR::sc2interval(full = FALSE, length.restriction = Inf) |>",
        "  transmute(start = lubridate::int_start(Interval), end = lubridate::int_end(Interval),",
        "            source_row = State) |> ungroup() |> filter(!is.na(labels[source_row]))"
      ) else
      c(
        sprintf(
          "events$start <- table_time(lookup[[%s]])",
          literal(rule$start)
        ),
        sprintf("events$end <- table_time(lookup[[%s]])", literal(rule$end)),
        "events$source_row <- seq_len(nrow(events))",
        "windows <- events"
      ),
    "windows <- windows |> group_by(across(all_of(keys))) |> arrange(start, .by_group = TRUE)",
    "check <- windows |> summarise(overlap = any(start < lag(end), na.rm = TRUE), .groups = 'drop')",
    "stopifnot(all(windows$start < windows$end), !any(check$overlap))",
    "# Include the start and exclude the end. Uncovered timestamps stay unknown.",
    "tagged <- recording_keys |> group_by(across(all_of(keys))) |>",
    "  LightLogR::add_states(ungroup(windows), bounds = '[)', force.tz = FALSE) |> ungroup()",
    "stopifnot(nrow(tagged) == nrow(prepared), identical(tagged$Datetime, prepared$Datetime))",
    sprintf("prepared[[%s]] <- labels[tagged$source_row]", literal(a$targets)),
    "print(table(labelled = !is.na(tagged$source_row)))"
  )
}
