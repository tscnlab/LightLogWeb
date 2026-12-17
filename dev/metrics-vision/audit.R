# Run in the local project library with Rscript --vanilla dev/metrics-vision/audit.R.
source("dev/summary-vision/runtime.R")
source("dev/metrics-vision/fixture.R")
stopifnot(renv::lockfile_read("renv.lock")$Packages$LightLogR$Version == "0.10.3")
suppressPackageStartupMessages(library(LightLogR))
cat(R.version.string, "LightLogR", as.character(packageVersion("LightLogR")), "\n")
exports <- sort(getNamespaceExports("LightLogR"))
topics <- tools::Rd_db("LightLogR")
aliases <- lapply(topics, function(doc) {
  tags <- Filter(function(x) identical(attr(x, "Rd_tag"), "\\alias"), doc)
  vapply(tags, function(tag) paste(unlist(tag), collapse = ""), character(1))
})
stopifnot(length(exports) == 101L, all(exports %in% unlist(aliases)),
          identical(LightLogR::summarise_numeric, LightLogR::summarize_numeric))
cat(length(exports), "exports, all covered by installed help\n")
for (name in exports) {
  topic <- names(aliases)[vapply(aliases, function(x) name %in% x, logical(1))]
  cat(name, paste(topic, collapse = ", "), "\n")
}
invisible(utils::example("duration_above_threshold", package = "LightLogR",
                         run.dontrun = FALSE, echo = FALSE, ask = FALSE))
invisible(utils::example("threshold_for_duration", package = "LightLogR",
                         run.dontrun = FALSE, echo = FALSE, ask = FALSE))

# Use full recordings for the package's multi-day reference, separate from
# the deliberately cut noon-to-noon comparison in the app.
stopifnot(identical(digest::digest(file = iztech_file, algo = "sha256"), iztech_hash))
recordings <- readRDS(iztech_file) |>
  dplyr::ungroup() |>
  dplyr::filter(Id %in% people[2:3]) |>
  dplyr::select(Id, Datetime, MEDI)
preset <- LightLogR::summary_metrics(recordings, programmatic.use = TRUE)
print(dplyr::select(preset, name, type))
stopifnot(setequal(preset$name, c("brightest_10h_mean", "brightest_10h_midpoint",
  "darkest_5h_mean", "darkest_5h_midpoint", "dose", "duration_above_1000",
  "duration_above_250", "duration_below_1", "duration_within_1-10",
  "first_timing_above_250", "last_timing_above_250", "mean_timing_above_250",
  "period_above_250", "interdaily_stability", "intradaily_variability")))
day <- dplyr::filter(recordings, Id == people[2],
                     as.Date(Datetime, tz = "Europe/Istanbul") == as.Date("2025-01-08"))
print(names(LightLogR::pulses_above_threshold(day$MEDI, day$Datetime, threshold = 250,
                                             return.indices = TRUE)))
stopifnot(length(LightLogR::frequency_crossing_threshold(day$MEDI, 250)) == 1L)
edge <- function(values, comparison, threshold) {
  as.numeric(LightLogR::duration_above_threshold(values, day$Datetime[seq_along(values)],
    comparison, threshold, epoch = "1 min"), units = "minutes")
}
stopifnot(edge(c(249, 250, 251), "above", 250) == 2,
          edge(c(0, 1, 2), "below", 1) == 2,
          edge(c(1, 1, 10), "above", c(1, 10)) == 2)
cat("Verified the public examples, boundaries, preset and pulse output names.\n")
