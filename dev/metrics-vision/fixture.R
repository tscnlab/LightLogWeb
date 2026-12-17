# Keep the source clock and the original missing-channel and implicit-row
# flags in both the 48-hour excerpt and the larger six-day example.
iztech_file <- "dev/fixtures/melidos-iztech-light-glasses-1minute.rds"
iztech_hash <- "939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8"
people <- sprintf("IZTECH_S%03d", 1:4)
measurements <- c(MEDI = "Melanopic EDI", LIGHT = "Photopic illuminance",
                  AMB.LIGHT = "Auxiliary ambient light")
group_choices <- c("Participant + local date" = "daily", "Participant" = "person")

# Deliberately shorten the ends of three otherwise complete recordings.
# These are local, end-exclusive excerpts of the unchanged source file.
partial_windows <- data.frame(
  Id = c("IZTECH_S002", "IZTECH_S003", "IZTECH_S005"),
  start = c("2025-01-07 06:00", "2025-01-07 02:00", "2025-01-21 04:48"),
  until = c("2025-01-12 20:00", "2025-01-12 16:00", "2025-01-26 19:11"))

metric_record <- function(six_days = FALSE, partial = FALSE) {
  stopifnot(!partial || six_days)
  stopifnot(identical(digest::digest(file = iztech_file, algo = "sha256"), iztech_hash))
  raw <- dplyr::ungroup(readRDS(iztech_file))
  stopifnot(identical(dim(raw), c(151200L, 37L)), dplyr::n_distinct(raw$Id) == 17L,
            identical(lubridate::tz(raw$Datetime), "Europe/Istanbul"))
  # First ten IDs with exactly six full local days in the pinned recording.
  ids <- if (six_days) sprintf("IZTECH_S%03d", c(2:3, 5:8, 10:13)) else people
  sample <- raw |>
    dplyr::filter(Id %in% ids) |>
    dplyr::select(Id, Datetime, MEDI, LIGHT, AMB.LIGHT, file.name, position, is.implicit)
  if (!six_days) sample <- sample |>
    dplyr::filter(Datetime >= min(Datetime) + 12 * 3600,
                  Datetime < min(Datetime) + 60 * 3600, .by = Id)
  minutes <- if (six_days) 8640L else 2880L
  stopifnot(identical(sort(unique(sample$Id)), ids), all(table(sample$Id) == minutes),
            !anyDuplicated(sample[c("Id", "Datetime")]), !any(sample$is.implicit),
            all(is.finite(sample$MEDI)), all(is.finite(sample$LIGHT)), all(is.na(sample$AMB.LIGHT)))
  cuts <- if (partial) partial_windows
  if (partial) {
    bounds <- cuts |>
      dplyr::mutate(dplyr::across(c(start, until), function(x) as.POSIXct(x, tz = "Europe/Istanbul")))
    sample <- sample |>
      dplyr::left_join(bounds, by = "Id", relationship = "many-to-one") |>
      dplyr::filter(is.na(start) | (Datetime >= start & Datetime < until)) |>
      dplyr::select(-start, -until)
  }
  manifest <- new_source_manifest("offline fixture", basename(iztech_file), paste0("sha256:", iztech_hash),
    source_timezone = "Europe/Istanbul", details = list(
      citation = "Didikoglu et al. (2025), Personal light exposure dataset for Izmir, Türkiye, v1.0.1",
      doi = "10.5281/zenodo.16568109", license = "CC BY 4.0", participants = ids, six_days = six_days,
      cuts = cuts,
      selection = if (partial) "Six dates per person. The first and last dates of S002, S003 and S005 were shortened for this example." else
        if (six_days) "Six complete local days per person" else
        "48 h from the first local noon, end exclusive", epoch_seconds = 60))
  # Same channel labels and lux metadata as the M10 offline recording.
  facts <- list(variables = lapply(as.list(measurements), function(label) list(label = label, unit = "lx")))
  record <- new_dataset_record(sample, "MeLiDos IZTECH", manifest,
    id = if (partial) "dataset_m12iztechpartial" else if (six_days) "dataset_m12iztechsix" else "dataset_m12iztech",
    factual_metadata = facts, analysis_settings = list(primary_variable = "MEDI",
      initial_grouping = new_grouping_spec(), daily_coverage_percent = if (partial) 80 else 50))
  apply_metric_example(record, "all", "daily")
}

# Only the two example choices below are editable in this development shell.
# They go through the same preparation evaluator and committed record as the app.
apply_metric_example <- function(record, selection, grouping) {
  stopifnot(selection %in% c("all", record$source_manifest$details$participants, "empty"),
            grouping %in% group_choices)
  context <- preparation_context(record, dataset_raw_data(record))
  steps <- list()
  if (selection == "empty") {
    filter <- list(variable = "MEDI", mode = "range", lower = 100000, upper = 200000,
                   values = character(), outside = FALSE, missing = "drop")
    steps <- list(new_preparation_step("variable", filter, context, id = "step_m12empty"))
  } else if (selection != "all") {
    ids <- context$identities
    keep <- list(identity_columns = context$identity_columns,
                 identities = ids[ids$Id == selection, , drop = FALSE])
    steps <- list(new_preparation_step("participants", keep, context, id = "step_m12person"))
  }
  keys <- if (grouping == "daily") c("participant", "local_date") else "participant"
  steps[[length(steps) + 1L]] <- new_preparation_step("grouping",
    list(action = "set", keys = keys), context, id = "step_m12group")
  recipe <- new_recipe(steps)
  if (identical(record$recipe, recipe)) return(record)
  draft <- stage_dataset_draft(record, list(recipe = recipe))
  preview <- preview_dataset_draft(draft, function(raw_data, recipe, ...) {
    evaluate_preparation(raw_data, recipe, context)
  })
  apply_dataset_draft(preview)
}

metric_basis <- function(record) {
  main <- grouping_applied_spec(record)
  source <- grouping_source(record)
  stopifnot(identical(main$keys, c("participant", "local_date")) ||
              identical(main$keys, "participant"), identical(main$timezone, "prepared"),
            identical(source$timezone, "Europe/Istanbul"),
            record$source_manifest$details$epoch_seconds == 60)
  lux <- vapply(names(measurements), function(name) {
    meta <- dashboard_variable_metadata(record, name)
    is.numeric(source$data[[name]]) && !isTRUE(meta$conflict) &&
      metadata_display_unit(meta$unit) %in% c("lx", "lux")
  }, logical(1))
  list(source = source, main = main, revision = record$revision, valid_lux = lux,
       six_days = isTRUE(record$source_manifest$details$six_days),
       cuts = record$source_manifest$details$cuts,
       minimum = summary_coverage_minimum(record), frame = grouping_key_frame(source, spec = main))
}
