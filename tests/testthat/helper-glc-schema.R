# The local manifest and registry describe synthetic revisions. The only
# transport substitution maps an exact repository and SHA to a local package.
llw_glc_local <- function(root, repository, revision) {
  registry <- tempfile(fileext = ".json")
  pass <- list(status = "pass", commit_sha = revision)
  jsonlite::write_json(list(
    generated_at_utc = "2026-12-14T00:00:00Z",
    datasets = list(list(
      id = "offline", repo = repository, branch = "main",
      current = pass, latest_pass = pass
    ))
  ), registry, auto_unbox = TRUE)
  selected <- glc_registry_select_repository(
    glcdp_registry_load(registry), repository, registry
  )
  request <- new_glc_inspection_request(
    registry_url = registry, repository = selected$repository,
    resolved_revision = selected$resolved_revision,
    registry_generated_at = selected$registry_generated_at,
    glcdp_version = selected$glcdp_version, cache_dir = tempfile()
  )
  api <- glcdp_api()
  api$glc_open <- function(source, ref, cache_dir, registry, quiet) {
    stopifnot(identical(source, repository), identical(ref, revision))
    glcdp::glc_open(root, cache_dir = cache_dir, quiet = quiet)
  }
  list(
    root = root, repository = repository, revision = revision,
    registry = registry, api = api, request = request
  )
}

# Small artificial packages exercising the public glcdp 1.3 import contracts.
# Separate source columns allow projections to require hidden date inputs.
llw_glc_fixture <- function(case = "default") {
  version <- "4.0.0"
  root <- tempfile("llw-schema-")
  dir.create(file.path(root, "data"), recursive = TRUE)
  write_json <- function(path, object) {
    jsonlite::write_json(object, file.path(root, path), auto_unbox = TRUE)
  }
  repository <- "example/lightlogweb"
  revision <- digest::digest(list(version, case), algo = "sha1")
  write_json("glcdp-manifest.json", list(
    manifest_version = "1.0", repository = repository,
    commit = revision, registry_verified = TRUE
  ))
  core <- c("study", "participants", "devices", "datasets")
  resources <- lapply(core, function(name) {
    format <- if (name == "participants") "csv" else "json"
    list(name = name, path = paste0("data/", name, ".", format), format = format)
  })
  descriptor <- list(
    name = "offline", title = "Offline fixture", resources = resources,
    schema_version = version
  )
  descriptor$profile <- paste0("schemas/", version, "/glc-dp-profile.json")
  write_json("datapackage.json", descriptor)
  write_json("data/study.json", list(
    study_internal_id = "S1", study_title = "Light"
  ))
  writeLines(c(
    "participant_internal_id,participant_age",
    c("P1,56- 60", "P2,65-inf", "P3,35")
  ), file.path(root, "data/participants.csv"))
  first_device <- if (case == "age_collision") "P2" else "D1"
  calibration <- "uncalibrated"
  write_json("data/devices.json", list(
    list(device_internal_id = first_device, device_calibration_date = calibration),
    list(device_internal_id = "D2", device_calibration_date = "2025-02-14")
  ))

  variable <- function(name, type, ...) {
    fields <- list(name = name, labels = name, ...)
    fields$type <- type
    fields$term <- if (name == "lux") {
      list(variable_term = "photopic illuminance")
    } else {
      list(variable_term = "other", variable_name = name)
    }
    names(fields) <- paste0("dataset_file_variables_", names(fields))
    fields
  }
  lux <- variable("lux", "numeric", units = "lx")
  variables <- list(
    variable("timestamp", "datetime", format = "YYYY-MM-DDTHH:mm:ss%z",
             timezone = "UTC"),
    lux,
    variable("wake", "time", format = "HH:mm%z", time_standalone = FALSE,
             date_column = "day", timezone = "America/New_York"),
    variable("day", "date", format = "YYYY-MM-DD"),
    variable("bed", "time", format = "HH:mm", time_standalone = FALSE,
             date_column = "day", timezone = "Europe/Berlin"),
    variable("usual", "time", format = "HH:mm", time_standalone = TRUE),
    variable("offset", "time", format = "HH:mm%z", time_standalone = TRUE),
    variable("custom", "string")
  )
  if (case == "wrong_pair") {
    variables[[3]]$dataset_file_variables_date_column <- "timestamp"
  }
  if (case == "missing_zone") {
    variables[[3]]$dataset_file_variables_timezone <- NULL
  }
  if (case == "contradictory") {
    variables[[3]]$dataset_file_variables_time_standalone <- TRUE
  }
  rows <- c(
    "timestamp,lux,wake,day,bed,usual,offset,custom",
    "2026-07-14T03:00:00Z,10,07:00-04:00,2026-07-13,22:30,23:10,14:05+07:00,2026-07-13 22:30",
    "2026-12-01T22:00:00Z,11,07:00-0500,2026-12-01,01:00,00:00,14:05+0700,01:00",
    "2026-12-01T23:00:00Z,12,08:00-0500,,23:30,,,"
  )
  if (case == "bad_offset") rows <- sub("-04:00", "-05:00", rows)

  dataset <- function(i) {
    id <- paste0("DS", i)
    group <- list(
      dataset_file_names = list(paste0("data/", id, ".csv")),
      dataset_file_format = "csv", dataset_file_encoding = list("UTF-8"),
      dataset_file_variables = variables, primary_variables = list("lux")
    )
    record <- list(
      dataset_internal_id = id, dataset_location = list(48.1, 11.5),
      dataset_crossref = list(
        dataset_crossref_participant_id = paste0("P", i),
        dataset_crossref_study_id = "S1"
      )
    )
    record$schema_version <- version
    record$dataset_participant_associated <- TRUE
    group$dataset_file_crossref_device_id <- if (i == 1) first_device else "D2"
    group$dataset_file_modality <- list("light")
    group$dataset_file_role <- "primary"
    group$dataset_file_data_state <- "raw"
    reference <- list(
      dataset_file_datetime_source = "column",
      dataset_file_datetime_date =
        if (case %in% c("date", "pair")) "day" else "timestamp"
    )
    if (case == "pair") reference$dataset_file_datetime_time <- "wake"
    if (case == "fixed") {
      reference <- list(
        dataset_file_datetime_source = "collection",
        dataset_file_datetime_date = "2026-01-03 14:30",
        dataset_file_datetime_dateformat = "YYYY-MM-DD hh:mm",
        dataset_file_datetime_type = "datetime",
        dataset_file_datetime_timezone = "Asia/Tokyo"
      )
    }
    group$dataset_file_datetime <- reference
    if (case == "incompatible" && i == 2) {
      group$dataset_file_variables[[5]]$dataset_file_variables_timezone <-
        "Europe/London"
    }
    if (case != "empty" && (i == 1 || case %in% c("ages", "incompatible"))) {
      record$dataset_file <- list(group)
      writeLines(rows, file.path(root, group$dataset_file_names[[1L]]))
    }
    record
  }
  count <- if (case == "ages") 3L else 2L
  write_json("data/datasets.json", lapply(seq_len(count), dataset))
  llw_glc_local(root, repository, revision)
}

# The handcrafted projection fixtures already store the MEDI-only read table.
# Real package fixtures exercise glcdp's saved-plan checks and dependencies.
glc_fixture_read_columns <- function(plan, variables, file_group = NULL) {
  stopifnot(
    identical(variables, "MEDI") || setequal(variables, c("MEDI", "Datetime"))
  )
  columns <- plan$read_columns
  if (!is.null(file_group)) {
    columns <- columns[columns$file_group_id %in% file_group, , drop = FALSE]
  }
  if ("Datetime" %in% variables) {
    columns$automatic <- FALSE
    columns$selected_for_output <- TRUE
    columns$origin <- "selected_name"
    columns$message <- "Both fixture columns selected."
  }
  columns
}
# Async fixture workers should serialize only this self-contained stub,
# without the test helper environment or its attached development package.
environment(glc_fixture_read_columns) <- baseenv()

glc_fixture_summary <- function(x) {
  data.frame(schema_version = "4.0.0", dataset_count = 1L,
             file_count = 1L, declared_bytes = 100)
}
environment(glc_fixture_summary) <- baseenv()
glc_fixture_versions <- function() {
  data.frame(version = "4.0.0", status = "stable", notes = "")
}
environment(glc_fixture_versions) <- baseenv()
