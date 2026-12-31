# Selecting a single level in Typical day leaves the applied Group rule intact.
# The shared toolbar still determines which group/date pairs can enter.
typical_levels <- function(basis) {
  eligible <- visualization_overlay_choices(basis$data, basis$attached_states)$state
  columns <- setdiff(eligible, c("Id", "is.implicit"))
  columns <- Filter(function(name) {
    values <- unique(basis$data[[name]])
    any(!is.na(values) & nzchar(trimws(as.character(values)))) && length(values) <= 2000L
  }, columns)
  keys <- setdiff(names(basis$group_keys), c("participant", "day_type", "weekday",
    "local_date", "iso_week", "category"))
  options <- c(if (length(columns)) paste0("column:", columns),
    "day_type", "weekday", "iso_week", "local_date",
    if (length(keys)) paste0("key:", keys),
    if (length(basis$group_names) > 1L) "display")
  labels <- vapply(options, typical_level_name, character(1), USE.NAMES = FALSE)
  stats::setNames(options, make.unique(labels))
}

typical_level_name <- function(level) {
  switch(level, day_type = "Weekday or weekend", weekday = "Day of week",
    iso_week = "Calendar week", local_date = "Local date", display = "Display group",
    if (startsWith(level, "key:")) paste("Applied", gsub("_", " ", substring(level, 5)))
    else substring(level, 8))
}

# Return one value per prepared row. Reuse the actual grouping key table for
# configured levels, including bins and temporal rules. Never parse captions.
typical_values <- function(basis, level) {
  if (level == "display") return(basis$group_names[basis$groups])
  if (startsWith(level, "column:"))
    return(as.character(basis$data[[substring(level, 8)]]))
  if (startsWith(level, "key:"))
    return(as.character(basis$group_keys[[substring(level, 5)]])[basis$groups])
  day <- as.Date(basis$data$Datetime, tz = basis$zone)
  dates <- unique(day)
  weekday <- as.integer(format(dates, "%u"))
  values <- switch(level,
    day_type = ifelse(weekday >= 6L, "Weekend", "Weekday"),
    weekday = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")[weekday],
    iso_week = format(dates, "%G-W%V"),
    local_date = as.character(dates))
  values[match(day, dates)]
}

typical_window <- function(obs, cells) {
  pairs <- unique(cells[c("group", "date")])
  dplyr::semi_join(obs, pairs, by = c("group", "date"))
}

typical_members <- function(basis, rows, level) {
  if (!nzchar(level)) return(character())
  x <- typical_values(basis, level)[rows$row]
  values <- unique(x[!is.na(x) & nzchar(trimws(x))])
  if (level == "weekday")
    return(intersect(c("Monday","Tuesday","Wednesday","Thursday","Friday","Saturday","Sunday"), values))
  sort(values)
}
