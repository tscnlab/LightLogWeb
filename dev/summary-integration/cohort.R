# The three source files are frozen offline fixtures. All sample selection and
# timezone conversion happen here in R and leave the measured values intact.
extra_fixtures <- file.path("tests/testthat/fixtures/milestone-7",
  c("tum-medi-only.rds","ucr-all-light-variables.rds"))

summary_extra_records <- function() {
  expected <- c(fixture_sha, "664660fc59204eae7298adc8f83ac934bb7024d1f3d50f6a2bdad57011f56e04",
    "754c7ad5e028807c11821aec4b98cd6ad682a74d2223871e3fc0b310a3ab9581")
  stopifnot(identical(unname(vapply(c(fixture_path,extra_fixtures), function(f) digest::digest(file=f,algo="sha256"), character(1))), expected))
  iz <- dplyr::ungroup(readRDS(fixture_path))
  iz <- dplyr::transmute(iz, Id = as.character(Id), Datetime = lubridate::with_tz(Datetime,"UTC"),
    MEDI, file.name, is.implicit, study_site = "IZTECH", date = as.Date(Datetime, tz = "UTC"))
  retained <- iz |>
    dplyr::summarise(minutes = dplyr::n_distinct(Datetime), .by = c(Id,date)) |>
    dplyr::filter(minutes == 1440L) |>
    dplyr::mutate(weekend = lubridate::wday(date, week_start = 1) >= 6) |>
    dplyr::slice_min(date, n = 1L, by = c(Id,weekend))
  selected <- dplyr::semi_join(iz, retained, by = c("Id","date")) |> dplyr::select(-date)
  sites <- lapply(extra_fixtures, function(path) {
    x <- readRDS(path)
    d <- x$data
    participants <- vapply(x$selection$cases, `[[`, character(1), "participant_id")
    names(participants) <- vapply(x$selection$cases, `[[`, character(1), "dataset_id")
    data.frame(Id = unname(participants[as.character(d$Id)]), Datetime = lubridate::with_tz(d$Datetime,"UTC"),
      MEDI = d$MEDI, file.name = as.character(d$file_group_id), is.implicit = d$is.implicit %||% FALSE,
      study_site = if (x$fixture_id == "tum-medi-only") "TUM" else "UCR")
  })
  cohort <- dplyr::bind_rows(selected, sites)
  stopifnot(!anyNA(cohort$Id), dplyr::n_distinct(cohort$Id) == 27L, !anyDuplicated(cohort[c("Id","Datetime")]))
  manifest <- new_source_manifest("offline fixture", "MeLiDos IZTECH, TUM and UCR", source_timezone = "UTC",
    details = list(sources = c("10.5281/zenodo.16568109",vapply(extra_fixtures,function(p) readRDS(p)$source$citation_doi,character(1))),
      license = "CC BY 4.0", participants = sort(unique(cohort$Id))))
  record <- function(data, name, id, spec, manifest) {
    raw <- new_dataset_record(data, name, manifest, id = id,
      factual_metadata = list(variables = list(MEDI = list(label = "Melanopic EDI", unit = "lx"))),
      analysis_settings = list(primary_variable = "MEDI", initial_grouping = new_grouping_spec()))
    context <- preparation_context(raw, data)
    step <- new_preparation_step("grouping", list(action = "set", keys = spec$keys, timezone = spec$timezone,
      temporal = spec$temporal, other = spec$other), context, id = sub("^dataset_", "step_", id))
    draft <- stage_dataset_draft(raw, list(recipe = new_recipe(list(step))))
    apply_dataset_draft(preview_dataset_draft(draft, function(raw_data, recipe, ...) evaluate_preparation(raw_data, recipe, context)))
  }
  site_spec <- new_grouping_spec(c("category","day_type","participant"), "UTC",
    other = list(category = list(columns = "study_site", include_unused = FALSE)))
  morning <- iz |>
    dplyr::filter(Id %in% c("IZTECH_S001","IZTECH_S007")) |>
    dplyr::mutate(Datetime = lubridate::with_tz(Datetime, source_zone),
      clock_period = factor(ifelse(lubridate::hour(Datetime) < 12, "Morning", "Afternoon and evening"),
        levels = c("Morning","Afternoon and evening","Unassigned (empty example)"))) |>
    dplyr::select(Id, Datetime, MEDI, file.name, is.implicit, clock_period)
  period_spec <- new_grouping_spec(c("category","participant"), source_zone,
    other = list(category = list(columns = "clock_period", include_unused = TRUE)))
  period_manifest <- new_source_manifest("offline fixture", basename(fixture_path), paste0("sha256:",fixture_sha),
    source_timezone = source_zone, details = list(citation = "Didikoglu et al. (2025), MeLiDos IZTECH", license = "CC BY 4.0",
      doi = "10.5281/zenodo.16568109", grouping = "Two clock periods derived from local time, plus one deliberately unused factor level."))
  list(record(cohort, "MeLiDos · 27 participants (UTC)", "dataset_m11cohort", site_spec, manifest),
    record(morning, "IZTECH · morning and afternoon", "dataset_m11period", period_spec, period_manifest))
}
