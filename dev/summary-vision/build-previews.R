source("dev/summary-vision/runtime.R")
source("dev/summary-vision/fixture.R")
source("dev/summary-vision/summary.R")
source("dev/summary-vision/views.R")

# The native and UTC calendars have different participant-day boundaries.
# A public table supplies every focus metric in one call per leaf.
record <- vision_record()
rows <- list()
for (zone in c(source_zone, "UTC")) {
  configured <- apply_vision_group(record, "sex", zone)
  for (variable in names(measure_labels)) {
    leaves <- summary_adapter(dataset_prepared_data(configured), variable,
      grouping_applied_spec(configured), vision_missing, measure_labels[[variable]], "lx")
    rows[[length(rows) + 1L]] <- dplyr::mutate(leaves, zone = .env$zone, variable = .env$variable)
    message(paste(zone, variable, nrow(leaves), "participant-days"))
  }
}
book <- list(source_sha256 = fixture_sha, sex_sha256 = sex_sha,
  input_key = vision_data_key(dataset_prepared_data(record)),
  adapter_hash = digest::digest(file = file.path(vision_dir, "summary.R"), algo = "sha256"),
  lightlogr = as.character(packageVersion("LightLogR")), threshold_missing = vision_missing,
  days = dplyr::bind_rows(rows))
saveRDS(book, preview_file, version = 3)
default <- vision_view(book, vision_basis(record), "MEDI", "duration_above_250", vision_ids)
jsonlite::write_json(vision_spec(default, "dots"), file.path(vision_dir, "example-spec.json"),
  auto_unbox = TRUE, pretty = TRUE, digits = NA)
print(default$groups)
print(default$overall)
