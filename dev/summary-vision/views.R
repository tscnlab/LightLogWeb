preview_file <- file.path(vision_dir, "previews.rds")

read_vision_previews <- function(record) {
  book <- readRDS(preview_file)
  stopifnot(identical(book$source_sha256, fixture_sha), identical(book$sex_sha256, sex_sha),
    identical(book$input_key, vision_data_key(dataset_prepared_data(record))),
    identical(book$adapter_hash, digest::digest(file = file.path(vision_dir, "summary.R"), algo = "sha256")),
    identical(book$lightlogr, as.character(utils::packageVersion("LightLogR"))))
  book
}

vision_basis <- function(record) {
  spec <- grouping_applied_spec(record)
  list(id = record$id, revision = record$revision, grouping = unclass(spec),
    input_key = vision_data_key(dataset_prepared_data(record)),
    prepared_sha256 = sha256_raw(record$prepared_payload), recipe = recipe_fingerprint(record$recipe))
}

available_mean <- function(values) {
  values <- values[is.finite(values)]
  if (length(values)) mean(values) else NA_real_
}

known_sum <- function(values) if (all(is.na(values))) NA_real_ else sum(values, na.rm = TRUE)

# Count days and people through the hierarchy, but take the mean of each
# immediate child's unrounded mean. Groups with no estimate keep their counts.
roll_up <- function(children, weighting, by = character()) {
  children |>
    dplyr::summarise(value = if (weighting == "groups") available_mean(value) else {
      valid <- is.finite(value) & used > 0
      if (any(valid)) stats::weighted.mean(value[valid], used[valid]) else NA_real_
    },
      dplyr::across(c(days, used, excluded, unavailable, partial, recorded_h, expected_h,
        contributing_h, n_people, used_people), known_sum), .by = dplyr::all_of(by))
}

vision_view <- function(book, basis, variable, focus, people, weighting = "groups") {
  stopifnot(identical(book$input_key, basis$input_key), variable %in% names(measure_labels),
    focus %in% names(focus_labels), length(people) > 0L, all(people %in% vision_ids),
    weighting %in% c("groups", "days"))
  zone <- basis$grouping$timezone
  by_sex <- "category" %in% basis$grouping$keys
  days <- book$days |>
    dplyr::filter(.data$variable == .env$variable, .data$zone == .env$zone, Id %in% people) |>
    dplyr::arrange(Id, date) |>
    dplyr::mutate(value = .data[[focus]],
      missing_metric = status == "Included" & !is.finite(value),
      note = dplyr::if_else(missing_metric, "No metric value for this day", note),
      status = dplyr::if_else(missing_metric, "Unavailable", status))
  persons <- days |>
    dplyr::summarise(value = available_mean(.data$value[status == "Included"]),
      days = dplyr::n(), used = sum(status == "Included"), excluded = sum(status == "Excluded"),
      unavailable = sum(status == "Unavailable"), partial = sum(note == "Partial day included"),
      contributing_h = sum(recorded_h[status == "Included"]), expected_h = known_sum(expected_h),
      recorded_h = known_sum(recorded_h), first = min(date), last = max(date),
      n_people = 1L, used_people = as.integer(used > 0), .by = c(Id, sex))
  groups <- if (by_sex) roll_up(persons, weighting, "sex") else persons
  overall <- roll_up(groups, weighting)
  overall$n_groups <- nrow(groups)
  overall$used_groups <- sum(is.finite(groups$value))
  list(days = days, persons = persons, groups = groups, overall = overall, by_sex = by_sex,
    variable = variable, label = unname(measure_labels[variable]), focus = focus,
    metric = unname(focus_labels[focus]), unit = focus_unit(focus), zone = zone, basis = basis,
    weighting = weighting, threshold_missing = book$threshold_missing, lightlogr = book$lightlogr)
}

histogram_breaks <- function(values) {
  limit <- max(c(4, values[is.finite(values)]))
  breaks <- pretty(c(0, limit), n = 7L)
  breaks[breaks >= 0]
}

participant_scope <- function(view) {
  people <- view$persons$Id
  ids <- sub("^IZTECH_", "", people)
  if (length(ids) == 1L) return(paste("Participant", ids))
  if (setequal(people, vision_ids)) return(sprintf("All %d participants", length(ids)))
  paste("Participants", paste(ids, collapse = ", "))
}

histogram_counts <- function(view, split_groups) {
  days <- view$days
  labels <- if (!split_groups) rep(participant_scope(view), nrow(days)) else
    if (view$by_sex) days$sex else sub("^IZTECH_", "", days$Id)
  included <- days$status == "Included"
  breaks <- histogram_breaks(days$value[included])
  observed <- dplyr::tibble(panel = labels[included], bin = as.integer(cut(days$value[included],
    breaks = breaks, include.lowest = TRUE, right = FALSE))) |>
    dplyr::count(panel, bin, name = "days")
  tidyr::expand_grid(panel = unique(labels), bin = seq_len(length(breaks) - 1L)) |>
    dplyr::left_join(observed, by = c("panel", "bin")) |>
    dplyr::mutate(days = dplyr::coalesce(days, 0L), left = breaks[bin], right = breaks[bin + 1L])
}

vision_spec <- function(view, plot) {
  stopifnot(plot %in% c("dots", "hist", "hist_groups"))
  grouping <- view$basis$grouping
  grouping$keys <- I(grouping$keys)
  if (view$by_sex) grouping$other$category$columns <- I(grouping$other$category$columns)
  list(version = 2L, dataset = view$basis$id, prepared_revision = view$basis$revision,
    prepared_sha256 = view$basis$prepared_sha256, recipe = view$basis$recipe,
    fixture_sha256 = fixture_sha, participant_sex_sha256 = sex_sha,
    grouping = grouping, participant_ids = I(view$persons$Id),
    measurement = list(column = view$variable, label = view$label, unit = "lx"),
    window = "all recorded dates in the prepared selection", calendar_timezone = view$zone,
    threshold_missing = view$threshold_missing, coverage_basis = "full represented participant-day",
    lightlogr = view$lightlogr, public_metric = view$focus, display_unit = view$unit,
    table = list(levels = if (view$by_sex) c("overall", "sex", "participant", "day")
      else c("overall", "participant", "day"), weighting = view$weighting,
      weighting_unit = if (view$weighting == "days") "each included participant-day" else
        "each eligible immediate group at each level"),
    plot = list(mark = plot, observation = "one included participant-day with an available metric",
      group = if (plot == "hist_groups" && view$by_sex) "sex" else if (plot == "hist") "all" else "participant",
      x = view$focus, histogram_breaks = if (plot != "dots") histogram_breaks(view$days$value[view$days$status == "Included"]),
      histogram_interval = if (plot != "dots") "left closed; final right endpoint included"))
}
