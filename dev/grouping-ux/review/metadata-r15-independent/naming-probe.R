options(width = 140)
root <- "/private/tmp/llw-m9-s6-metadata-r15-sr250ozs/source"
cat("Exact source:", root, "\n", R.version.string, "\n")
for (p in c("shiny", "dplyr", "LightLogR", "jsonlite"))
  cat(p, as.character(utils::packageVersion(p)), "\n")
pkgload::load_all(root, export_all = TRUE, quiet = TRUE)
source(file.path(root, "tests/testthat/helper-milestone-8.R"))
source(file.path(root, "dev/grouping-ux/column-fixtures.R"))
record <- shiny::reactiveVal(m9_column_fixture())
runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
mock <- shiny::MockShinySession$new()
mock$userData$name_updates <- character()
mock$sendInputMessage <- function(inputId, message) {
  if (endsWith(inputId, "metadata_output") && !is.null(message$value))
    mock$userData$name_updates <- c(mock$userData$name_updates, message$value)
}
shiny::testServer(prepare_server,
  args = list(dataset = shiny::reactive(record()), runtime = runtime, on_commit = m8_commit(record)),
  session = mock, {
    result <- session$getReturned()
    m8_wait(session, function() !is.null(result$context()))
    m8_set_form(session, result$context())
    fields <- result$context()$metadata_columns$fields
    sex <- Filter(function(x) x$field == "participant_sex", fields)[[1L]]
    cohort <- Filter(function(x) x$field == "cohort", fields)[[1L]]
    updates <- function() mock$userData$name_updates
    passed <- 0L
    check <- function(ok, label) {
      stopifnot(isTRUE(ok))
      passed <<- passed + 1L
      cat("PASS", label, "\n")
    }
    session$setInputs(preparation_category = "values", value_type = "add_metadata", metadata_field = sex$id)
    check(identical(tail(updates(), 1L), sex$field), "first valid selection suggests the raw field name")
    session$setInputs(metadata_output = "custom_sex")
    n <- length(updates())
    session$setInputs(metadata_layer = "source")
    session$setInputs(metadata_layer = "effective")
    check(length(updates()) == n, "layer changes retain the custom name")
    session$setInputs(metadata_field = "")
    check(length(updates()) == n, "clearing the selector retains the name")
    session$setInputs(metadata_field = sex$id)
    check(length(updates()) == n, "reselecting the same stable field retains the name")
    session$setInputs(metadata_field = "unavailable-field")
    check(length(updates()) == n, "an invalid field cannot replace the name")
    session$setInputs(metadata_field = cohort$id)
    check(identical(tail(updates(), 1L), cohort$field), "a different valid field replaces a custom name")
    session$setInputs(metadata_output = cohort$field)
    session$setInputs(metadata_field = sex$id)
    session$setInputs(metadata_field = cohort$id)
    session$setInputs(metadata_field = sex$id)
    check(identical(tail(updates(), 3L), c(sex$field, cohort$field, sex$field)), "successive selections leave the final raw name suggested")
    session$setInputs(metadata_output = "")
    n <- length(updates())
    session$setInputs(metadata_field = "")
    session$setInputs(metadata_field = sex$id)
    check(length(updates()) == n, "same-field reselection does not overwrite an intentionally empty name")
    session$setInputs(metadata_field = cohort$id)
    check(identical(tail(updates(), 1L), cohort$field), "a different field recovers from an empty name")
    values <- form()
    values$metadata_field <- sex$id
    values$metadata_output <- "saved_custom_name"
    set_form(values, "existing-step")
    do.call(session$setInputs, values)
    m8_wait(session, function() is.null(loading_form()))
    check(identical(form()$metadata_output, "saved_custom_name"), "restoring a saved step retains its custom name")
    cat("Diagnostic testServer mask value:", metadata_name_field, "\n")
    cat("Diagnostic closure value:", get("metadata_name_field", envir = environment(set_form)), "\n")
    n <- length(updates())
    session$setInputs(metadata_layer = "source")
    session$setInputs(metadata_field = "")
    session$setInputs(metadata_field = sex$id)
    check(length(updates()) == n, "restored saved name survives layer and same-field reselection")
    session$setInputs(metadata_field = cohort$id)
    check(identical(tail(updates(), 1L), cohort$field), "a deliberate different selection replaces a restored custom name")
    values$metadata_output <- sex$field
    set_form(values, "existing-raw-name")
    do.call(session$setInputs, values)
    m8_wait(session, function() is.null(loading_form()))
    check(identical(form()$metadata_output, sex$field), "a saved raw-field name restores unchanged")
    session$setInputs(metadata_field = cohort$id)
    check(identical(tail(updates(), 1L), cohort$field), "a different field also replaces a restored raw-field name")
    cat("Independent naming checks passed:", passed, "\n")
  })
runtime$cleanup()
cat("Completed. No source or data files changed.\n")
