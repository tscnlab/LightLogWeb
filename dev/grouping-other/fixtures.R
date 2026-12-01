# Small declared synthetic examples supplement complete authorized offline data.
m9_other_stage <- function(record, spec, note) {
  record$analysis_settings$initial_grouping <- new_grouping_spec()
  ctx <- preparation_context(record, unserialize(record$raw_payload))
  step <- new_preparation_step("grouping", list(action = "set", keys = spec$keys,
    timezone = spec$timezone, temporal = spec$temporal %||% list(), other = spec$other), ctx)
  record <- preparation_stage_recipe(record, new_recipe(list(step)), preparation_binding(record, record$recipe))
  record$source_manifest$details$showcase_note <- note
  record
}

m9_other_fixtures <- function() {
  source("dev/grouping-core/fixtures.R", local = TRUE)
  core <- m9_core_fixtures()
  data <- dataset_prepared_data(core[[1L]])
  variable <- if ("MEDI" %in% names(data)) "MEDI" else preparation_measurement_columns(data)[[1L]]
  core[[1L]]$analysis_settings$primary_variable <- variable
  numeric_spec <- function(name, keys = c("participant", "numeric_bin"), cuts = c(10, 100, 250))
    new_grouping_spec(keys, other = list(numeric_bin = list(variable = name, cuts = cuts)))
  real <- m9_other_stage(core[[1L]], numeric_spec(variable),
    "Full offline IZTECH recordings. Numeric bins retain every reading, including missing values. Save or preview, inspect the grouping summary, then Apply. Cut points use the selected variable's prepared unit.")
  values <- c(-1, 0, 9.999, 10, 99.999, 100, 249.999, 250, 300, NA, NaN, -Inf, Inf)
  n <- length(values)
  synthetic <- data.frame(Id = rep("A", n),
    Datetime = as.POSIXct("2026-01-05", tz = "Europe/Berlin") + seq_len(n) * 60,
    MEDI = values, file_group_id = "recording1",
    activity = rep(c("awake", "asleep", "", "Unknown", "(missing)", NA), length.out = n),
    indoors = rep(c(TRUE, TRUE, TRUE, FALSE, FALSE, NA), length.out = n),
    asleep = rep(c(TRUE, FALSE, NA, FALSE, NA, TRUE), length.out = n))
  record <- function(raw, label, id) new_dataset_record(raw, label,
    new_source_manifest("synthetic", source_timezone = "Europe/Berlin"),
    factual_metadata = list(variables = list(MEDI = list(unit = "lx", label = "Synthetic light"))),
    analysis_settings = list(primary_variable = "MEDI"), id = id)
  bins <- m9_other_stage(record(synthetic, "Synthetic · numeric boundaries", "dataset_m9bins"),
    numeric_spec("MEDI", "numeric_bin", c(0, 10, 100, 250)),
    "13 synthetic rows: exact boundaries at 0, 10, 100 and 250; NA and NaN; negative and positive infinity. All 13 rows must remain across eight observed groups. Exact cut values enter the bin on their right.")
  categories <- m9_other_stage(record(synthetic, "Synthetic · categories and overlapping states", "dataset_m9states"),
    new_grouping_spec("category", other = list(category = list(columns = c("activity", "indoors", "asleep"), include_unused = FALSE))),
    "One Categories key combines activity, indoors and asleep. Literal labels, blank values and missing values stay distinct. TRUE/FALSE combinations retain every row, including overlaps; no rows are duplicated.")
  factor_data <- synthetic[1:4, ]
  factor_data$activity <- factor(c("awake", "awake", "asleep", "asleep"), levels = c("awake", "asleep", "rest"))
  factor_data$location <- factor(c("indoors", "indoors", "outdoors", "outdoors"), levels = c("indoors", "outdoors"))
  factors <- m9_other_stage(record(factor_data, "Synthetic · factor combinations", "dataset_m9factors"),
    new_grouping_spec("category", other = list(category = list(columns = c("activity", "location"), include_unused = FALSE))),
    "Four rows, two observed combinations. Keep unused factor levels adds the full three-by-two factor combinations: six groups, four empty. It adds no observations. Turn the option off to return to two groups.")
  identities <- synthetic[1:8, ]
  identities$MEDI <- 1:8
  identities$llw_source_dataset_id <- c("source_A", "source_B", "source_A", "source_A", NA, " ", "source_A", "source_B")
  identities$file_group_id <- c("one", "one", "two", NA, "one", "one", "two", "two")
  identities$file.name <- "fallback.csv"
  streams <- m9_other_stage(record(identities, "Synthetic · recording identifier columns", "dataset_m9identity"),
    new_grouping_spec(c("source", "category"), other = list(category = list(
      columns = c("Id", "file_group_id"), include_unused = FALSE))),
    "Categories uses Id and file_group_id, with Source dataset keeping reused identifiers separate across sources. Group by the joint columns that identify the recording in your data. Missing values remain groups.")
  empty <- m9_other_stage(record(synthetic[FALSE, ], "Empty source · configured keys", "dataset_m9otherempty"),
    numeric_spec("MEDI", c("numeric_bin", "local_date")), "Empty source. There are no observed groups; Prepare does not apply empty previews.")
  derived_data <- synthetic[1:4, ]; derived_data$MEDI <- c(2, 8, 12, 18)
  derived <- record(derived_data, "Synthetic · derived variable dependency", "dataset_m9otherderived")
  derived <- m9_other_stage(derived, numeric_spec("MEDI_twice", "numeric_bin", 10),
    "Synthetic four-row recipe: a calibration creates MEDI_twice, then Numeric bins uses it. Disabling, removing or moving the creator after grouping must report that MEDI_twice is unavailable. Recipe Undo restores it.")
  ctx <- preparation_context(derived, derived_data)
  creator <- new_preparation_step("calibrate", list(variable = "MEDI", multiplier = 2,
    offset = 0, reference = "Synthetic example", output = "MEDI_twice"), ctx)
  derived <- preparation_stage_recipe(derived,
    new_recipe(c(list(creator), preparation_saved_recipe(derived)$steps)), preparation_binding(derived, derived$recipe))
  conflict <- new_dataset_record(derived_data, "Synthetic · conflicting unit metadata",
    new_source_manifest("synthetic"), factual_metadata = list(variables = list(MEDI = list(unit = c("lx", "W/m2")))),
    analysis_settings = list(primary_variable = "MEDI"), id = "dataset_m9otherunits")
  conflict <- m9_other_stage(conflict, new_grouping_spec("source"),
    "Synthetic conflicting unit metadata. Add Numeric bins and choose MEDI: common cut points must be rejected. Removing Numeric bins restores a valid recipe. This showcase does not convert units or edit metadata.")
  mixed_data <- derived_data
  mixed_data$llw_source_dataset_id <- c("a", "a", "b", "b")
  mixed_data$file_group_id <- c("D1:1", "D1:1", "D2:1", "D2:1")
  unit_source <- function(ns, id, unit) new_metadata_source_namespace(ns, ns, "synthetic",
    records = list(dataset_inventory = data.frame(dataset_id = id),
      variable_inventory = data.frame(dataset_id = id, file_group_id = paste0(id, ":1"), name = "MEDI", unit = unit)))
  mixed <- new_dataset_record(mixed_data, "Synthetic · filter to one source unit", new_source_manifest("synthetic"),
    metadata_bundle = new_metadata_bundle(list(a = unit_source("a", "D1", "lx"), b = unit_source("b", "D2", "W/m2"))),
    analysis_settings = list(primary_variable = "MEDI"), id = "dataset_m9otherfilterunits")
  mixed <- m9_other_stage(mixed, numeric_spec("MEDI", "numeric_bin", 5),
    "Synthetic two-source units. The first step keeps source a (lx); Numeric bins then uses those two rows. Disable or move that filter after grouping to see the conflicting-unit error. Undo recovers. No conversion occurs.")
  ctx <- preparation_context(mixed, mixed_data)
  keep <- new_preparation_step("participants", list(identity_columns = ctx$identity_columns,
    identities = ctx$identities[ctx$identities$llw_source_dataset_id == "a", , drop = FALSE]), ctx)
  mixed <- preparation_stage_recipe(mixed, new_recipe(c(list(keep), preparation_saved_recipe(mixed)$steps)),
    preparation_binding(mixed, mixed$recipe))
  list(real, bins, categories, factors, streams, derived, conflict, mixed, empty)
}
