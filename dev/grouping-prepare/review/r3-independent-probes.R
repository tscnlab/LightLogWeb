options(width = 120)
app_root <- "/private/tmp/llw-m9-s3-r3-tjzrha1_/source"
setwd(app_root)
pkgload::load_all(app_root, quiet = TRUE, export_all = FALSE)
ns <- asNamespace("LightLogWeb")
f <- function(name) get(name, envir = ns)
cat(R.version.string, "\n")
for (p in c("LightLogR", "dplyr", "lubridate", "pkgload"))
  cat(p, as.character(packageVersion(p)), "\n")
cat("Input: synthetic data constructed in this file; no imported research data.\n")
coverage <- f("preparation_filter_coverage")
check <- function(ok, text) { if (!isTRUE(ok)) stop(text); cat("PASS:", text, "\n") }
err <- function(expr) tryCatch({force(expr); NA_character_}, error = conditionMessage)

# R05: one timestamp is insufficient even when repeated, at permissive thresholds.
one <- data.frame(Id = "A", Datetime = as.POSIXct("2026-01-05 12:00:00", tz = "UTC"), MEDI = 1)
for (raw in list(one, one[c(1, 1), ])) {
  for (basis in c("full_day", "observed_span", "full_group", "observed_group")) {
    cases <- list(list(minimum = 0),
      list(mode = "available_duration", threshold = 1, unit = "seconds"),
      list(mode = "missing_duration", threshold = 0, unit = "seconds"))
    for (threshold in cases) {
      args <- c(list(variable = "MEDI", basis = basis, epoch_seconds = 60), threshold)
      out <- coverage(raw, args, list(rows = nrow(raw), identity_columns = "Id"), 4L, details = TRUE)
      check(nrow(out$data) == 0 && all(is.na(out$note$coverage$`Coverage (%)`)) &&
        all(out$note$coverage$Result == "Remove (unevaluable)"),
        paste("singleton/duplicate-only removal", nrow(raw), basis, threshold$mode %||% "percentage"))
    }
  }
}

# Independent public-function reference for legacy grouping/version behavior.
raw <- data.frame(Id = rep(c("A", "B"), each = 4), bucket = rep(c("X", "X", "Y", "Y"), 2),
  Datetime = as.POSIXct("2026-01-05", tz = "UTC") + rep(c(0, 60, 120, 180), 2),
  MEDI = c(1, NA, 1, NA, 1, 1, 1, 1), row_id = 1:8)
pooled <- dplyr::group_by(raw, bucket)
for (version in 1:3) {
  args <- if (version < 3) list(variable = "MEDI", minimum = 75, basis = "observed_span") else
    list(variable = "MEDI", mode = "available_duration", threshold = 2, unit = "minutes", basis = "observed_group")
  reference_input <- if (version == 1) dplyr::group_by(raw, Id) else pooled
  threshold <- if (version < 3) .25 else -lubridate::dminutes(2)
  reference <- suppressMessages(LightLogR::remove_partial_data(reference_input,
    Variable.colname = MEDI, threshold.missing = threshold,
    by.date = version < 3, handle.gaps = FALSE))
  actual <- suppressMessages(coverage(pooled, args, list(rows = 8, identity_columns = "Id"),
    as.integer(version), details = TRUE))
  check(identical(actual$data$row_id, reference$row_id), paste("public Automatic retention parity version", version))
}

# Native-minute synthetic fixture, with a weak and an exact-half hour.
hours <- data.frame(Id = "A", Datetime = as.POSIXct("2026-01-05", tz = "UTC") + 0:1439 * 60,
  MEDI = 1, original = seq_len(1440))
minute <- as.integer(format(hours$Datetime, "%M", tz = "UTC"))
clock <- format(hours$Datetime, "%H", tz = "UTC")
hours$MEDI[(clock == "10" & minute >= 15) | (clock == "11" & minute >= 30)] <- NA_real_
hours$hour <- clock
grouped <- dplyr::group_by(hours, Id, hour)
args <- list(variable = "MEDI", mode = "available_duration", threshold = 30, unit = "minutes", basis = "observed_group")
auto <- coverage(grouped, args, list(rows = 1440, identity_columns = "Id"), 3L, details = TRUE)
args$epoch_seconds <- 30
manual <- coverage(grouped, args, list(rows = 1440, identity_columns = "Id"), 4L, details = TRUE)
args$epoch_seconds <- 60
restored <- coverage(grouped, args, list(rows = 1440, identity_columns = "Id"), 4L, details = TRUE)
check(nrow(auto$data) == 1380 && nrow(manual$data) == 1320 && nrow(restored$data) == 1380,
  "30-minute threshold: Automatic 1380, manual30s 1320, manual60s 1380")
check(identical(manual$data$Datetime, hours$Datetime[manual$data$original]), "timestamps preserved exactly")

# Explicit grid plus observed daily coverage replaces, rather than hides, the removed basis.
daily <- dplyr::group_by(dplyr::ungroup(auto$data), Id)
gapped <- LightLogR::gap_handler(daily, epoch = lubridate::dseconds(60), full.days = TRUE)
gaps_report <- coverage(gapped, list(variable = "MEDI", minimum = 94, basis = "observed_group"),
  list(rows = nrow(gapped), identity_columns = "Id"), 2L, details = TRUE)
check(nrow(gapped) == 1440 && nrow(gaps_report$data) == 0 &&
  identical(gaps_report$note$coverage$`Coverage (%)`, 93.75),
  "explicit gaps:1440 rows,93.75%,94% removes day")

tiny <- err(coverage(hours[1:2, ], list(variable = "MEDI", minimum = 50,
  basis = "full_day", epoch_seconds = 1e-9), list(rows = 2), 4L))
check(grepl("too many temporary rows", tiny), "tiny manual interval rejected before allocation")
retired <- err(f("preparation_arguments")("group_coverage", list()))
check(grepl("retired.*not converted automatically", retired), "retired operation rejects explicit conversion")
record <- f("new_dataset_record")(hours[c("Id", "Datetime", "MEDI")], "Review synthetic",
  f("new_source_manifest")("synthetic"),
  analysis_settings = list(primary_variable = "MEDI", initial_grouping = f("new_grouping_spec")()))
ctx <- f("preparation_context")(record, unserialize(record$raw_payload))
old_step <- f("new_recipe_step")("group_coverage", list(mapping_version = 1L,
  dataset_id = ctx$dataset_id, raw_checksum = ctx$raw_checksum,
  arguments = list(variable = "MEDI", minimum = 50, epoch_seconds = 60, basis = "source_calendar_days")))
old_error <- err(f("validate_preparation_recipe")(f("new_recipe")(list(old_step)), ctx))
check(grepl("retired.*not converted automatically", old_error), "stored legacy step gets explicit retirement message")
manual_step <- f("new_preparation_step")("coverage", list(variable = "MEDI", minimum = 50,
  basis = "observed_group", epoch_seconds = 30), ctx)
check(identical(manual_step$parameters$mapping_version, 4L) &&
  identical(unserialize(serialize(manual_step, NULL)), manual_step), "manual v4 serialized settings round trip")
check(!exists("preparation_group_coverage", envir = ns, inherits = FALSE) &&
  !exists("preparation_group_windows", envir = ns, inherits = FALSE), "old fixed-window engine absent")

# Note inherited public behavior for duplicate-only timestamps, without changing Automatic.
duplicate_auto <- err(suppressMessages(coverage(one[c(1, 1), ],
  list(variable = "MEDI", minimum = 0, basis = "full_day"), list(rows = 2), 2L)))
cat("Automatic duplicate-only full-day diagnostic:", duplicate_auto, "\n")
cat("All bounded independent probes passed.\n")
