options(width = 140)
root <- "/private/tmp/llw-m9-s6-metadata-r16-qx0d8i_4/source"
cat("Exact source:", root, "\n", R.version.string, "\n")
for (p in c("shiny", "dplyr", "LightLogR", "jsonlite"))
  cat(p, as.character(utils::packageVersion(p)), "\n")
pkgload::load_all(root, export_all = TRUE, quiet = TRUE)
source(file.path(root, "tests/testthat/helper-milestone-8.R"))
source(file.path(root, "dev/grouping-ux/column-fixtures.R"))
original <- m9_column_fixture()
record <- shiny::reactiveVal(original)
runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0), start_workers = FALSE)
shiny::testServer(prepare_server,
  args = list(dataset = shiny::reactive(record()), runtime = runtime, on_commit = m8_commit(record)), {
    result <- session$getReturned()
    m8_wait(session, function() !is.null(result$context()))
    m8_set_form(session, result$context())
    passed <- 0L
    check <- function(ok, label) {
      stopifnot(isTRUE(ok))
      passed <<- passed + 1L
      cat("PASS", label, "\n")
    }
    ctx <- result$context()
    fields <- ctx$metadata_columns$fields
    sex <- Filter(function(x) x$field == "participant_sex", fields)[[1L]]
    cohort <- Filter(function(x) x$field == "cohort", fields)[[1L]]
    steps <- lapply(list(sex, cohort), function(f)
      new_preparation_step("add_metadata", list(field = f$id, layer = "effective", output = f$field), ctx))
    stage <- function(steps, value) {
      recipe(new_recipe(steps))
      values <- new_form_defaults()
      set_form(values)
      do.call(session$setInputs, values)
      m8_wait(session, function() is.null(loading_form()))
      session$setInputs(preview = value)
      m8_wait(session, function() !is.null(result$preview()) && !result$active() &&
        preparation_preview_matches(result$preview(), record(), recipe()))
    }
    header <- function() gsub("[[:space:]]+", " ", output$heading$html)
    count_is <- function(n) identical(result$context()$prepared_columns, as.integer(n)) &&
      grepl(paste("prepared rows ·", n, "variables"), header(), fixed = TRUE)
    source_is_original <- function() identical(record()$raw_payload, original$raw_payload) &&
      grepl("source rows · 7 variables", header(), fixed = TRUE)
    check(count_is(7), "initial header agrees with original seven-column prepared payload")
    stage(steps, 1L)
    check(count_is(7), "previewing two added columns leaves the applied header at seven")
    session$setInputs(apply = 1L)
    check(count_is(9), "one Apply refreshes the header to nine")
    actual <- unserialize(record()$prepared_payload)
    check(all(c("participant_sex", "cohort") %in% names(actual)), "committed payload contains both selected metadata columns")
    check(nrow(actual) == 96L && identical(actual$Datetime, unserialize(original$raw_payload)$Datetime),
      "Apply preserves every original timestamp and row")
    check(source_is_original(), "source payload and source-column header remain unchanged")
    stage(steps[1L], 2L)
    check(count_is(9), "previewing a removed metadata step leaves the applied header at nine")
    session$setInputs(apply = 2L)
    check(count_is(8), "one subsequent Apply decreases the prepared header to eight")
    actual <- unserialize(record()$prepared_payload)
    check("participant_sex" %in% names(actual) && !"cohort" %in% names(actual),
      "decreased header agrees with the committed column removal")
    saved <- record()
    record(m8_record(days = 1L))
    m8_wait(session, function() identical(dataset()$id, "dataset_m8synthetic") && !result$active())
    record(saved)
    m8_wait(session, function() identical(dataset()$id, saved$id) && !result$active() &&
      identical(result$context()$prepared_columns, 8L))
    check(count_is(8), "dataset return reconstructs the same eight-column header")
    session$setInputs(undo = 1L)
    m8_wait(session, function() record()$revision > saved$revision && !result$active())
    check(count_is(9), "Undo of the last applied removal restores the nine-column header")
    check(source_is_original(), "source stays unchanged after decrease, dataset return and Undo")
    cat("Independent count checks passed:", passed, "\n")
  })
runtime$cleanup()
cat("Completed. No source or data files changed.\n")
