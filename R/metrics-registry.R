# Explicit choices for regularly spaced recordings. The registry
# describes supported science and UI defaults, never arbitrary R arguments.
card_registry_version <- "m16.7"
response_metrics <- c("nvrd", "nvrc")
response_fields <- c("Peak nvRC" = "peak", "Circadian disturbance" = "disturbance",
  "Circadian bias" = "bias", "Relative amplitude error" = "amplitude")
trace_metrics <- c("pulse", "episode", "ema", "cross")
card_colours <- c(Duration = "#157576", Level = "#9b5a13", Timing = "#395b9c",
                  Dynamics = "#7e508b", History = "#986042", Spectrum = "#477437", Response = "#255d89")
day_grouped <- function(spec) any(spec$keys %in% c("local_date", "recording_day"))
pulse_fields <- c("Count" = "n", "Mean level" = "mean_level", "Mean duration" = "mean_duration",
  "Total duration" = "total_duration", "Mean start" = "mean_onset",
  "Mean midpoint" = "mean_midpoint", "Mean end" = "mean_offset")
pulse_units <- stats::setNames(c("pulses", "lx", "min", "min", rep("local time", 3)), pulse_fields)
threshold_modes <- c("At or above" = "above", "At or below" = "below", "Between" = "between")
window_fields <- c("Mean level" = "mean", "Midpoint" = "midpoint",
                   "First reading" = "onset", "Last reading" = "offset")
barroso_fields <- c("Bright threshold" = "bright_threshold", "Dark threshold" = "dark_threshold",
  "Bright trimmed mean" = "bright_mean_level", "Dark trimmed mean" = "dark_mean_level",
  "Longest bright spell" = "bright_cluster", "Longest dark spell" = "dark_cluster",
  "Circadian variation" = "circadian_variation")
barroso_units <- stats::setNames(c(rep("lx", 4), "min", "min", "index"), barroso_fields)
field_name <- function(choices, key) names(choices)[match(key, choices)]

card_definition <- function(category, name, icon, public, unit, setting = 0, parameter = "none",
                            modes = character(), consecutive = FALSE, minimum = 1L,
                            scope = "daily", outputs = NULL, shape = "scalar") {
  list(category = category, name = name, icon = icon, public = public,
    unit = unit, setting = setting, parameter = parameter, modes = modes,
    setting_unit = switch(parameter, threshold = "lx", duration = "h", epoch = "min", decay = "min", ""),
    minimum = minimum, consecutive = consecutive || scope != "daily", shape = shape,
    scope = scope, daily = scope != "rhythm", outputs = outputs,
    pool_people = public %in% c("duration_above_threshold", "threshold_for_duration", "durations", "MEDI / LIGHT"),
    inputs = if (public %in% c("nvRC","nvRD")) c("melanopic EDI (lx)", "photopic illuminance (lx)") else
      if (public == "MEDI / LIGHT") c("numeric numerator", "numeric denominator") else "numeric measurement",
    reference = if (public == "MEDI / LIGHT") "https://files.cie.co.at/CIE_TN_015_2023.pdf#page=13" else
      paste0("https://tscnlab.github.io/LightLogR/reference/", public, ".html"))
}
card_types <- list(
  nvrd = card_definition("Response", "Direct response \u00b7 nvRD", "activity", "nvRD", "nvRD\u00b7h",
    scope = "whole_day", shape = "series and cumulative response"),
  nvrc = card_definition("Response", "Circadian response \u00b7 nvRC", "moon-stars", "nvRC", "nvRC",
    scope = "whole_day", outputs = response_fields, shape = "series and comparison"),
  minutes = card_definition("Duration", "Time by light level", "stopwatch",
    "duration_above_threshold", "min", 250, "threshold", threshold_modes),
  level = card_definition("Level", "Level for duration", "brightness-high",
    "threshold_for_duration", "lx", 13, "duration", threshold_modes[1:2]),
  first = card_definition("Timing", "First, mean or last time", "clock",
    "timing_above_threshold", "local time", 250, "threshold", threshold_modes),
  cross = card_definition("Dynamics", "Threshold crossings", "activity",
    "frequency_crossing_threshold", "crossings", 250, "threshold", consecutive = TRUE, minimum = 2L),
  dose = card_definition("History", "Light dose", "sunrise",
    "dose", "lx\u00b7h", consecutive = TRUE, minimum = 2L),
  mder = card_definition("Spectrum", "Melanopic DER", "rainbow",
    "MEDI / LIGHT", "ratio"),
  disparity = card_definition("Dynamics", "Disparity index", "graph-up",
    "disparity_index", "index", consecutive = TRUE, minimum = 2L),
  recorded = card_definition("Duration", "Recorded time", "hourglass-split",
    "durations", "min"),
  spell = card_definition("Duration", "Longest spell", "stopwatch",
    "period_above_threshold", "min", 250, "threshold", threshold_modes, consecutive = TRUE),
  half = card_definition("Timing", "Half-dose time", "clock",
    "midpointCE", "local time", scope = "whole_day", minimum = 1440L),
  centroid = card_definition("Timing", "Light-weighted time", "clock",
    "centroidLE", "local time", 1, "epoch", scope = "whole_day", minimum = 1440L),
  window = card_definition("Level", "Bright or dark window", "brightness-high",
    "bright_dark_period", "lx", 10, "duration", scope = "whole_day", minimum = 1440L, outputs = window_fields),
  barroso = card_definition("Level", "Barroso metrics", "sunrise",
    "barroso_lighting_metrics", "lx", scope = "whole_day", minimum = 1440L, outputs = barroso_fields),
  stability = card_definition("Dynamics", "Interdaily stability", "calendar-week",
    "interdaily_stability", "index", scope = "rhythm", minimum = 2880L),
  variability = card_definition("Dynamics", "Intradaily variability", "activity",
    "intradaily_variability", "index", scope = "rhythm", minimum = 2880L),
  pulse = card_definition("Dynamics", "Light pulses", "activity", "pulses_above_threshold",
    "pulses", 250, "threshold", threshold_modes, consecutive = TRUE, minimum = 2L,
    outputs = pulse_fields, shape = "pulse summary"),
  episode = card_definition("Duration", "Light episodes", "stopwatch", "extract_clusters",
    "episodes", 250, "threshold", threshold_modes, consecutive = TRUE, minimum = 2L, shape = "intervals"),
  ema = card_definition("History", "Smoothed light", "graph-up", "exponential_moving_average",
    "lx", 90, "decay", minimum = 1440L, scope = "continuous", shape = "series")
)
card_type <- function(key) card_types[[if (key %in% c("mean", "last")) "first" else key]]

# Each entry describes one initial result. A repeated entry still
# creates an independent card.
card_shelves <- list(
  Duration = c("minutes", "spell", "episode", "pulse_duration", "recorded", "barroso_spell"),
  Level = c("level", "window", "barroso", "pulse_level"),
  Timing = c("first", "half", "centroid", "window_time", "pulse_time"),
  Dynamics = c("stability", "variability", "cross", "disparity", "barroso_variation", "pulse"),
  History = c("dose", "ema"),
  Spectrum = "mder",
  Response = c("nvrd", "nvrc")
)

library_card <- function(entry) {
  switch(entry,
    nvrc = list(type = "nvrc", field = "peak"),
    pulse = list(type = "pulse", field = "n"),
    pulse_duration = list(type = "pulse", field = "mean_duration"),
    pulse_level = list(type = "pulse", field = "mean_level"),
    pulse_time = list(type = "pulse", field = "mean_midpoint"),
    window = list(type = "window", field = "mean"),
    window_time = list(type = "window", field = "midpoint"),
    barroso = list(type = "barroso", field = "bright_threshold"),
    barroso_spell = list(type = "barroso", field = "bright_cluster"),
    barroso_variation = list(type = "barroso", field = "circadian_variation"),
    list(type = entry))
}

# Use the selected result for both the editable card and the saved column.
card_identity <- function(key, field = NULL) {
  def <- card_type(key)
  if (is.null(field)) field <- ""
  if (key == "pulse" && field %in% pulse_fields) {
    def$category <- switch(pulse_units[[field]], "lx" = "Level", "min" = "Duration",
                           "local time" = "Timing", "Dynamics")
    def$icon <- switch(def$category, Level = "brightness-high", Duration = "stopwatch",
                       Timing = "clock", "activity")
  } else if (key == "window" && field %in% c("onset", "midpoint", "offset")) {
    def$category <- "Timing"
    def$icon <- "clock"
  } else if (key == "barroso" && field %in% c("bright_cluster", "dark_cluster")) {
    def$category <- "Duration"
    def$icon <- "stopwatch"
  } else if (key == "barroso" && identical(field, "circadian_variation")) {
    def$category <- "Dynamics"
    def$icon <- "activity"
  }
  def$colour <- paste0("mc-cat-", tolower(def$category))
  def
}

initial_cards <- list(
  list(id = "M1", type = "minutes", setting = 250),
  list(id = "M2", type = "minutes", setting = 1000),
  list(id = "M3", type = "window", setting = 10, period = "brightest",
       field = "mean", scale = "raw", wrap = FALSE)
)

# The start sets contain editable cards. Each card has one plotted field.
# Preset order also sets which columns are compared together.
starter_cards <- function(set, start = 1L) {
  item <- function(type, setting = card_types[[type]]$setting, ...)
    list(type = type, setting = setting, ...)
  cards <- switch(set,
    response = list(item("nvrd"), item("nvrc", field = "peak")),
    episodes = list(item("pulse", field = "n"), item("episode"), item("ema")),
    timing = list(item("half"), item("centroid"), item("window"),
                  item("stability"), item("variability")),
    typical = list(
      item("minutes"), item("minutes", 1000), item("spell"),
      item("first"), item("first", when = "mean"), item("first", when = "last"),
      item("dose"), item("minutes", 1, comparison = "below"),
      item("minutes", 1, comparison = "between", upper = 10),
      item("window", scale = "log"), item("window", period = "darkest", scale = "log", wrap = TRUE),
      item("window", scale = "log", field = "midpoint"),
      item("window", period = "darkest", scale = "log", wrap = TRUE, field = "midpoint"),
      item("stability"), item("variability")),
    initial_cards)
  lapply(seq_along(cards), function(i) {
    cards[[i]]$id <- paste0("M", start + i - 1L)
    cards[[i]]
  })
}

continues_across_days <- function(s, has_date) {
  s$metric %in% trace_metrics && !has_date && (s$across_days || s$group_mode == "main")
}

automatic_name <- function(s, has_date = FALSE) {
  plain <- function(x) if (is.finite(x)) format(x, scientific = FALSE, trim = TRUE, digits = 12) else "?"
  x <- plain(s$setting)
  unit <- s$input_unit %||% "lx"
  if (unit == "unit not specified") unit <- ""
  band <- trimws(paste0(x, "\u2013<", plain(s$upper), " ", unit))
  suffix <- switch(s$comparison, above = x, below = paste0("\u2264", x), between = paste0(" ", band), "")
  name <- switch(s$metric,
    nvrd = "Cumulative nvRD", nvrc = field_name(response_fields, s$field),
    pulse = , episode = {
      name <- if (s$metric == "episode") "Episodes" else switch(s$field, n = "Pulses",
        mean_duration = "Pulse duration", total_duration = "Pulse total", mean_level = "Pulse level",
        mean_onset = "Pulse start", mean_offset = "Pulse end", mean_midpoint = "Pulse midpoint")
      paste(name, switch(s$comparison, above = paste0("\u2265", x), below = paste0("\u2264", x), between = band))
    },
    ema = paste("EMA", x, "min"),
    minutes = switch(s$comparison, above = paste0("TAT", x), below = paste0("TBT", x),
                     between = paste("Time", band)),
    level = paste(if (s$comparison == "below") "Low level" else "Level", x, "h"),
    first = paste0("FLiT", suffix), mean = paste0("MLiT", suffix), last = paste0("LLiT", suffix),
    spell = paste0("Longest ", switch(s$comparison, above = "\u2265", below = "\u2264", between = ""),
                   if (s$comparison == "between") band else trimws(paste(x, unit))),
    half = "Half-dose time", centroid = if (s$setting == 1) "Light-weighted time" else paste("Centroid", x, "min"),
    window = paste0(if (s$period_type == "brightest") "M" else "L", x,
      if (s$light_scale == "log") " log" else "", " ", switch(s$field,
        mean = "mean", midpoint = "midpoint", onset = "start", offset = "end"),
      if (s$wrap) " \u21bb" else ""),
    barroso = field_name(barroso_fields, s$field),
    stability = "Stability (IS)", variability = "Variability (IV)",
    cross = paste0("Crossings ", x), dose = "Light dose",
    mder = if (s$numerator == "MEDI" && s$denominator == "LIGHT") "MDER" else "Median ratio",
    disparity = "Disparity index", recorded = "Recorded time")
  if (continues_across_days(s, has_date)) paste(name, "\u21e5") else name
}

# Card positions are for people. The keys of this map stay with the
# original Shiny inputs, calculations and links for the entire session.
card_numbers <- function(ids) {
  stats::setNames(paste0("M", seq_along(ids), recycle0 = TRUE), ids)
}

metric_number <- function(rows) rows$display_id %||% rows$instance

# Blank text follows the settings. Custom names win. Repeating a card must
# not rename the older automatic instance just because it moved down the list.
name_cards <- function(specs, has_date = FALSE, numbers = specs$instance) {
  if (!nrow(specs)) return(specs)
  reserved <- tolower(specs$label[!specs$automatic])
  for (i in order(as.integer(sub("^M", "", specs$instance)))) {
    if (!specs$automatic[i]) next
    name <- automatic_name(specs[i, ], has_date)
    if (tolower(name) %in% reserved) name <- paste0(name, " (", numbers[i], ")")
    while (tolower(name) %in% reserved) name <- paste0(name, "+")
    specs$label[i] <- name
    reserved <- c(reserved, tolower(name))
  }
  specs
}
