vision_dir <- "dev/summary-vision"
fixture_path <- "dev/fixtures/melidos-iztech-light-glasses-1minute.rds"
fixture_sha <- "939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8"
sex_path <- file.path(vision_dir, "participant-sex.csv")
sex_sha <- "2dab21b75a18d6980ec74d7ea267117b8843601408cddf2563b303a4fe9045ed"
vision_ids <- sprintf("IZTECH_S%03d", c(1:4, 6:7))
source_zone <- "Europe/Istanbul"
measure_labels <- c(MEDI = "Melanopic EDI", LIGHT = "Photopic illuminance")
group_labels <- c(sex = "Sex, then participant", person = "Participant")
vision_missing <- 0.20

vision_record <- function() {
  stopifnot(identical(digest::digest(file = fixture_path, algo = "sha256"), fixture_sha))
  source <- dplyr::ungroup(readRDS(fixture_path))
  stopifnot(identical(dim(source), c(151200L, 37L)), dplyr::n_distinct(source$Id) == 17L,
            identical(lubridate::tz(source$Datetime), source_zone))
  stopifnot(identical(digest::digest(file = sex_path, algo = "sha256"), sex_sha))
  participants <- utils::read.csv(sex_path, stringsAsFactors = FALSE)
  stopifnot(identical(participants$Id, vision_ids), !anyNA(participants$sex))
  selected <- source |>
    dplyr::filter(Id %in% vision_ids) |>
    dplyr::select(Id, Datetime, MEDI, LIGHT, file.name, position, is.implicit) |>
    dplyr::left_join(participants, by = "Id", relationship = "many-to-one")
  stopifnot(identical(sort(unique(selected$Id)), vision_ids),
            nrow(selected) == 51840L, !anyDuplicated(selected[c("Id", "Datetime")]))
  manifest <- new_source_manifest("offline fixture", basename(fixture_path), paste0("sha256:", fixture_sha),
    source_timezone = source_zone, details = list(
      citation = "Didikoglu et al. (2025), Personal light exposure dataset for Izmir, Türkiye, v1.0.1",
      doi = "10.5281/zenodo.16568109", license = "CC BY 4.0", participants = vision_ids,
      sex_sha256 = sex_sha))
  record <- new_dataset_record(selected, "MeLiDos IZTECH", manifest, id = "dataset_m11iztech",
    factual_metadata = list(variables = lapply(as.list(measure_labels), function(label) {
      list(label = label, unit = "lx")
    })), analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
  apply_vision_group(record, "sex", source_zone)
}

# This shell edits only the grouping step of this one recipe. Apply goes
# through the same recipe evaluator and versioned record functions as Prepare.
apply_vision_group <- function(record, grouping, zone) {
  stopifnot(grouping %in% names(group_labels), zone %in% c(source_zone, "UTC"))
  keys <- if (grouping == "sex") c("category", "participant") else "participant"
  other <- if (grouping == "sex") list(category = list(columns = "sex", include_unused = FALSE))
  spec <- new_grouping_spec(keys, zone, other = other)
  if (identical(grouping_applied_spec(record), spec)) return(record)
  context <- preparation_context(record, dataset_raw_data(record))
  step <- new_preparation_step("grouping", list(action = "set", keys = keys,
    timezone = zone, temporal = list(), other = other), context, id = "step_m11groups")
  draft <- stage_dataset_draft(record, list(recipe = new_recipe(list(step))))
  preview <- preview_dataset_draft(draft, function(raw_data, recipe, ...) {
    evaluate_preparation(raw_data, recipe, context)
  })
  apply_dataset_draft(preview)
}

vision_data_key <- function(prepared) {
  values <- dplyr::ungroup(prepared)[c("Id", "Datetime", "MEDI", "LIGHT", "sex")]
  digest::digest(as.data.frame(values), algo = "sha256", serializeVersion = 2L)
}
