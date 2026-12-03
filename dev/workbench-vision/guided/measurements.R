zone <- "Europe/Istanbul"
fixture <- "dev/fixtures/melidos-iztech-light-glasses-1minute.rds"
fixture_sha <- "939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8"
measure_names <- c(MEDI = "Melanopic EDI", LIGHT = "Photopic illuminance")
width_choices <- c("1 hour" = 60L, "30 minutes" = 30L, "15 minutes" = 15L, "5 minutes" = 5L)

load_recordings <- function() {
  stopifnot(identical(digest::digest(file = fixture, algo = "sha256"), fixture_sha))
  source <- readRDS(fixture)
  stopifnot(identical(dim(source), c(151200L, 37L)), lubridate::tz(source$Datetime) == zone,
            n_distinct(source$Id) == 17L)
  people <- head(sort(unique(source$Id)), 4)
  source <- source |> ungroup() |> mutate(date = as.Date(Datetime, tz = zone))
  inspection_dates <- source |> filter(Id %in% people) |>
    reframe(date = seq(min(date), max(date), by = "day"), .by = Id) |> arrange(Id, date)
  data <- source |>
    filter(date %in% inspection_dates$date) |>
    select(Id, Datetime, date, MEDI, LIGHT, AMB.LIGHT, is.implicit) |>
    arrange(Id, Datetime) |>
    mutate(minute = lubridate::hour(Datetime) * 60L + lubridate::minute(Datetime))
  stopifnot(nrow(data) <= 50000L, !anyDuplicated(data[c("Id", "Datetime")]),
            all(data$Datetime == lubridate::floor_date(data$Datetime, "minute")))
  quality <- data |> filter(Id %in% people) |>
    summarise(usable = any(is.finite(MEDI) & !is.implicit), .by = c(Id, date))
  stopifnot(all(quality$usable), n_distinct(quality$Id) == 4L)
  list(people = people, calendar = data, inspection_dates = inspection_dates)
}

mask_high_readings <- function(data, variable, enabled) {
  if (enabled) {
    values <- data[[variable]]
    data[[variable]][is.finite(values) & values > 5000] <- NA_real_
  }
  data
}

clock_label <- function(minute) sprintf("%02d:%02d", minute %/% 60L, minute %% 60L)
interval_label <- function(start, width) paste(clock_label(start), clock_label(start + width), sep = "–")
short_id <- function(id) sub("^IZTECH_", "", id)
day_key <- function(id, date) paste(id, date, sep = "/", recycle0 = TRUE)
pretty_lux <- function(x) {
  vapply(x, function(value) {
    if (!is.finite(value)) return("Unavailable")
    if (value > 0 && value < .01) return("<0.01")
    digits <- if (value < 10) 2 else 0
    format(round(value, digits), trim = TRUE, big.mark = ",", scientific = FALSE)
  }, character(1), USE.NAMES = FALSE)
}

available_dates <- function(data, people, window) {
  days <- data |> distinct(Id, date) |> filter(Id %in% people) |> arrange(Id, date)
  switch(window, first = slice_head(days, n = 3, by = Id),
         last = slice_tail(days, n = 3, by = Id), days)
}

# Keep a still-eligible day. Otherwise stay with the same person and choose
# their nearest date in this window. Days are ordered, so a tie favours the earlier one.
eligible_day <- function(days, current) {
  if (!length(current)) return(1L)
  matched <- match(current, day_key(days$Id, days$date))
  if (!is.na(matched)) return(matched)
  parts <- strsplit(current, "/", fixed = TRUE)[[1]]
  same_person <- which(days$Id == parts[1])
  if (length(parts) != 2L || !length(same_person)) return(1L)
  distances <- abs(as.numeric(days$date[same_person] - as.Date(parts[2], format = "%Y-%m-%d")))
  if (all(is.na(distances))) return(same_person[1])
  same_person[which.min(distances)]
}

exposure_bins <- function(data, variable, width) {
  stopifnot(variable %in% names(measure_names), width %in% width_choices)
  # Floor before passing bin starts to gg_heatmap, whose ordinary raw-input
  # aggregation rounds timestamps. A 14:00 cell covers [14:00, 15:00).
  data |>
    mutate(start = minute %/% width * width,
           Datetime = lubridate::floor_date(Datetime, paste(width, "minutes")),
           value = if_else(!is.implicit & is.finite(.data[[variable]]),
                           .data[[variable]], NA_real_)) |>
    summarise(observed = sum(!is.na(value)),
              level = if (observed > 0) mean(value, na.rm = TRUE) else NA_real_,
              .by = c(Id, date, start, Datetime)) |>
    arrange(Id, date, start)
}

guided_intervals <- function(bins, width, question = "peak") {
  # Only full bins inform the comparison. Each date contributes once per slot.
  complete <- filter(bins, observed == width)
  slots <- complete |>
    summarise(typical = median(level), spread = max(level) - min(level),
              days = n(), .by = c(Id, start)) |>
    filter(question == "peak" | days >= 2L) |>
    mutate(score = if (question == "peak") typical else spread) |>
    arrange(Id, desc(score), start) |>
    slice_head(n = 1, by = Id)
  examples <- inner_join(complete, slots, by = c("Id", "start"))
  lower <- examples |> arrange(Id, level, date) |> slice_head(n = 1, by = Id) |>
    select(Id, low_date = date, low_level = level)
  examples |>
    mutate(distance = if (question == "peak") abs(level - typical) else -level) |>
    arrange(Id, distance, date) |>
    slice_head(n = 1, by = Id) |>
    left_join(lower, by = "Id")
}

profile_minutes <- function(data, focus, variable) {
  data |>
    filter(Id == focus$Id, date == focus$date, !is.implicit, is.finite(.data[[variable]])) |>
    arrange(Datetime) |>
    mutate(reading = .data[[variable]], Time = minute * 60,
           run = cumsum(minute != lag(minute, default = -2L) + 1L))
}

interval_summary <- function(data, days, variable, start, width) {
  in_slot <- filter(data, minute >= start, minute < start + width,
                    !is.implicit, is.finite(.data[[variable]]))
  observed <- semi_join(in_slot, days, by = c("Id", "date"))
  v <- observed[[variable]]
  if (!length(v)) return(list(n = 0L, mean = NA_real_, min = NA_real_, median = NA_real_, max = NA_real_))
  list(n = length(v), mean = mean(v), min = min(v), median = median(v), max = max(v))
}

comparison_members <- function(data, focus, mode, other_day = NULL) {
  others <- filter(data, !(Id == focus$Id & date == focus$date))
  switch(mode, person = filter(others, Id == focus$Id), people = others,
    calendar = filter(others, date == focus$date, Id != focus$Id),
    date = filter(others, Id == other_day$Id, date == other_day$date),
    none = slice_head(others, n = 0L))
}

comparison_bins <- function(bins, focus, width, mode, other_day = NULL) {
  comparison_members(bins, focus, mode, other_day) |>
    filter(observed == width) |>
    summarise(person_median = median(level), days = n(), .by = c(Id, start)) |>
    summarise(typical = median(person_median), n_people = n(), n_days = sum(days), .by = start) |>
    arrange(start)
}

coverage_counts <- function(grid, date, states) {
  state_index <- match(grid$state, states)
  tibble(state = states, selected = tabulate(state_index[grid$date == date], length(states)),
         overview = tabulate(state_index, length(states)))
}

coverage_colours <- c("Above zero" = "#00747b", "Measured zero" = "#283951",
                      "Below zero" = "#a64f83", "Missing" = "#b05217",
                      "Outside file" = "#dce1e0", "Channel present" = "#00747b")

light_status <- function(value) {
  case_when(!is.finite(value) ~ "Missing", value < 0 ~ "Below zero",
            value == 0 ~ "Measured zero", .default = "Above zero")
}

interval_outside_file <- function(date, start, width, first, last) {
  from <- as.POSIXct(paste(date, clock_label(start)), format = "%Y-%m-%d %H:%M", tz = zone)
  from + width * 60 <= first || from > last
}

recording_minutes <- function(data, id, variable) {
  x <- filter(data, Id == id)
  lower <- min(x$Datetime)
  upper <- max(x$Datetime)
  start <- lubridate::floor_date(lower, "day")
  end <- lubridate::floor_date(upper, "day") + lubridate::days(1)
  grid <- tibble(Datetime = seq(start, end - 60, by = "min"))
  grid |>
    left_join(select(x, Datetime, all_of(variable), is.implicit), by = "Datetime") |>
    mutate(date = as.Date(Datetime, tz = zone),
           minute = lubridate::hour(Datetime) * 60L + lubridate::minute(Datetime),
           state = case_when(
             Datetime < lower | Datetime > upper ~ "Outside file",
             is.na(is.implicit) | is.implicit | !is.finite(.data[[variable]]) ~ "Missing",
             variable == "AMB.LIGHT" ~ "Channel present",
             .default = light_status(.data[[variable]])
           ))
}
