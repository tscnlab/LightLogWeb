# Deterministic simulated signals. The channels have separate units.
# No conversion factors or actual participant data are implied.
metric_intervals <- c(1, 10, 60, 300, 900, 3600)

metrics_interval_record <- function(seconds, gaps = FALSE) {
  stopifnot(is.finite(seconds), seconds > 0)
  elapsed <- (seq_len(ceiling(2 * 86400 / seconds)) - 1) * seconds
  hour <- (elapsed %% 86400) / 3600
  day <- elapsed %/% 86400
  sun <- pmax(0, sin(pi * (hour - 6 - day) / 13))
  pulse <- (hour >= 20 & hour < 21) * (310 + day * 90)
  data <- data.frame(Id = "A", Datetime = as.POSIXct("2025-01-03", tz = "UTC") + elapsed,
    MEDI = 2 + sun * (1500 - day * 400) + pulse,
    LIGHT = 5 + sun * 1800 + pulse, IRRAD = .02 + sun * 5 + pulse / 500,
    LUMINANCE = 2 + 450 * sun + pulse / 2,
    TEMP = hour - 8 - day, ACTIVITY = round(sun * 100))
  # A single qualifying observation on Friday becomes an explicit missing
  # value on Saturday. This channel intentionally has no declared unit.
  hit <- (elapsed %% 86400) == 6 * 3600 + seconds
  data$PROBE <- as.numeric(hit)
  data$PROBE[hit & day == 1] <- NA_real_
  if (gaps) {
    # B lacks a timestamp. C has all timestamps with one missing reading.
    b <- transform(data[-10, ], Id = "B")
    c <- transform(data, Id = "C")
    c[10, c("MEDI", "TEMP", "ACTIVITY")] <- NA_real_
    data <- rbind(data, b, c)
  }
  unit <- function(label, unit) list(label = label, unit = unit)
  name <- if (gaps) "Simulated · Gap check" else paste("Simulated ·", metric_interval_label(seconds))
  new_dataset_record(data, name, new_source_manifest("test", source_timezone = "UTC"),
    id = paste0("dataset_m12sim", if (gaps) "gaps" else seconds),
    factual_metadata = list(variables = list(
      MEDI = unit("Melanopic EDI", "lx"), LIGHT = unit("Photopic illuminance", "lx"),
      IRRAD = unit("Irradiance", "W/m²"), LUMINANCE = unit("Luminance", "cd/m²"),
      TEMP = unit("Temperature", "°C"), ACTIVITY = unit("Activity", "counts"),
      PROBE = list(label = "Single hit"))),
    analysis_settings = list(primary_variable = "MEDI", daily_coverage_percent = 80,
      initial_grouping = new_grouping_spec("participant")))
}

# A single dataset with three different regular sampling schedules.
metrics_mixed_record <- function() {
  a <- metrics_interval_record(45)
  b <- transform(dataset_raw_data(metrics_interval_record(90)), Id = "B")
  c <- transform(dataset_raw_data(metrics_interval_record(1800)), Id = "C")
  new_dataset_record(rbind(dataset_raw_data(a), b, c), "Simulated · Mixed intervals",
    new_source_manifest("test", source_timezone = "UTC"), id = "dataset_m12simmixed",
    factual_metadata = a$factual_metadata, analysis_settings = a$analysis_settings)
}

# A regular peer remains available for an explicit, reversible exclusion.
metrics_spacing_record <- function() {
  base <- metrics_interval_record(300)
  a <- dataset_raw_data(base)
  off <- transform(a, Id = "Off-grid")
  off$Datetime[10] <- off$Datetime[10] + 1
  duplicate <- transform(a, Id = "Duplicate")
  duplicate$Datetime[10] <- duplicate$Datetime[9]
  changed <- transform(a[c(1:288, seq(289, 576, 3)), ], Id = "Changed interval")
  new_dataset_record(rbind(a, off, duplicate, changed), "Simulated · Spacing issues",
    new_source_manifest("test", source_timezone = "UTC"), id = "dataset_m12simspacing",
    factual_metadata = base$factual_metadata, analysis_settings = base$analysis_settings)
}
