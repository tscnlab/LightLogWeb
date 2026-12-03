# Offline integration inputs. The package UI reads them through its normal session store.
m10_prepared_fixtures <- function() {
  path <- "dev/fixtures/melidos-iztech-light-glasses-1minute.rds"
  sha <- digest::digest(file = path, algo = "sha256", serialize = FALSE)
  stopifnot(identical(sha, "939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8"))
  raw <- readRDS(path)
  zone <- "Europe/Istanbul"
  stopifnot(nrow(raw) == 151200L, length(unique(raw$Id)) == 17L, identical(lubridate::tz(raw$Datetime), zone))
  data <- raw[raw$Id %in% sprintf("IZTECH_S%03d", 1:5), c("Id","Datetime","MEDI","LIGHT","AMB.LIGHT","TEMPERATURE","is.implicit")]
  source <- new_source_manifest("local fixture", basename(path), paste0("sha256:",sha), source_timezone = zone,
    details = list(citation = "Didikoglu et al. (2025), Personal light exposure dataset for Izmir, Türkiye, v1.0.1",
      doi = "10.5281/zenodo.16638739", license = "CC BY 4.0", selection = "IDs IZTECH_S001 through IZTECH_S005"))
  facts <- list(variables = list(MEDI = list(label = "Melanopic EDI", unit = "lx"),
    LIGHT = list(label = "Photopic illuminance", unit = "lx"), AMB.LIGHT = list(label = "Auxiliary ambient light", unit = "lx"),
    TEMPERATURE = list(label = "Temperature", unit = "\u00b0C")))
  record <- function(x, label, manifest, id, metadata = facts)
    new_dataset_record(x, label, manifest, factual_metadata = metadata,
      analysis_settings = list(primary_variable = "MEDI"), id = id)
  ordinary <- record(data, "IZTECH · light glasses", source, "dataset_m10iztech")
  mixed <- LightLogR::sample.data.environment
  mixed <- mixed[as.Date(mixed$Datetime, tz = "Europe/Berlin") %in% as.Date(c("2023-08-29","2023-08-30")), ]
  native <- record(mixed, "ActLumus · 10 s person and 30 s environment",
    new_source_manifest("LightLogR package example", "sample.data.environment", source_timezone = "Europe/Berlin",
      details = list(citation = "LightLogR::sample.data.environment, TSCN Lab ActLumus data", dates = "29–30 August 2023")),
    "dataset_m10native", list(variables = facts$variables["MEDI"]))
  t <- function(clock) as.POSIXct(clock, tz = zone)
  slice <- data[data$Id == "IZTECH_S003" & data$Datetime >= t("2025-01-07 13:00:00") &
      data$Datetime < t("2025-01-08 14:00:00"), ]
  keep <- as.integer(format(slice$Datetime, "%M", tz = zone)) %% 5L == 0L &
    slice$Datetime != t("2025-01-08 12:05:00")
  source$details$selection <- "S003 from 7 January at 13:00 to 8 January 2025 at 13:55. Retain every fifth original reading and omit 8 January at 12:05."
  five <- record(slice[keep, ], "IZTECH · five-minute gap", source, "dataset_m10five")
  source$details$selection <- paste(source$details$selection, "Also retain the original 12:01 reading on 8 January.")
  irregular <- record(slice[keep | slice$Datetime == t("2025-01-08 12:01:00"), ],
    "IZTECH · irregular sampling", source, "dataset_m10irregular")
  list(ordinary, native, five, irregular)
}
