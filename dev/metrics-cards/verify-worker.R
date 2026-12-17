# Run from the repository root. This starts one session worker and no HTTP server.
# Use a real worker here so a synchronous fallback cannot hide a race.
source("dev/metrics-cards/app.R")
initial <- metric_record()
cat(metric_build(), "test PID", Sys.getpid(), "mirai", as.character(packageVersion("mirai")), "\n")
shiny::testServer(metrics_cards_server(initial), {
  wait_for_result <- function() {
    limit <- Sys.time() + 25
    while (task$busy() && Sys.time() < limit) {
      later::run_now(.025)
      session$flushReact()
    }
    stopifnot(!task$busy())
  }
  stopifnot(task$background)
  session$setInputs(variable = "MEDI", shared_group = "default", view = "all",
    selection = "all", grouping = "daily", minimum = 50,
    M1_comparison = "above", M2_comparison = "above", M3_comparison = "above",
    M1_label = "", M1_value = 250, M1_variable = "shared", M1_group = "shared",
    M2_label = "", M2_value = 1000, M2_variable = "shared", M2_group = "shared",
    M3_label = "", M3_value = 13, M3_variable = "shared", M3_group = "shared")
  stopifnot(is.null(problem()), identical(draft()$label, c("TAT250", "TAT1000", "Level 13 h")))
  stopifnot(output$M1_title == "Time at or above level", output$M2_title == output$M1_title,
            output$M3_title == "Highest level for duration")
  # Try a repeated click and an edit before delivery. The first request wins.
  session$setInputs(calculate = 1L)
  stopifnot(task$busy())
  session$setInputs(M1_comparison = "below", M1_value = 1, calculate = 2L)
  wait_for_result()
  first <- last()
  stopifnot(is.null(error()), first$number == 1L, first$worker_pid != Sys.getpid(),
            first$specs$label[1] == "TAT250", draft()$label[1] == "TBT1", settings_changed())
  stopifnot(output$M1_title == "Time at or below level", output$M2_title == "Time at or above level")
  session$setInputs(M1_label = "My limit", M1_value = 5)
  session$setInputs(M1_value = 10)
  stopifnot(draft()$label[1] == "My limit", identical(first, last()))
  session$setInputs(M1_label = "")
  stopifnot(draft()$label[1] == "TBT10")
  # Changing a committed coverage rule while the worker is busy rejects delivery.
  session$setInputs(calculate = 3L)
  stopifnot(task$busy())
  session$setInputs(minimum = 80, apply_minimum = 1L)
  wait_for_result()
  stopifnot(identical(first, last()), grepl("Coverage changed", error()))
  # Likewise, replacing the prepared recording invalidates the pending request.
  session$setInputs(calculate = 4L)
  stopifnot(task$busy())
  session$setInputs(selection = people[2], grouping = "person", apply = 1L)
  wait_for_result()
  stopifnot(identical(first, last()), task$state() == "stale", grepl("Preparation changed", error()))
  # Add from the lower picker and mix all three grouping choices in the new run.
  session$setInputs(append_minutes = 1L)
  session$setInputs(M4_label = "", M4_comparison = "between", M4_value = 250, M4_upper = 1000,
                    M4_variable = "shared", M4_group = "shared", M2_group = "main", M3_group = "pool")
  session$setInputs(calculate = 5L)
  wait_for_result()
  current <- last()
  stopifnot(is.null(error()), !settings_changed(), current$number == 2L,
    current$worker_pid == first$worker_pid, current$minimum == 80, identical(current$ids, people[2]),
    identical(current$specs$instance, paste0("M", 1:4)),
    identical(as.integer(table(current$results$instance)), c(3L, 1L, 1L, 3L)),
    identical(current$results$value[current$results$instance == "M4" & is.finite(current$results$value)], 12))
  stopifnot(output$M4_title == "Time between levels")
  session$setInputs(M3_comparison = "below", add_first = 1L)
  session$setInputs(M5_comparison = "between", M5_when = "last", M5_label = "Evening",
                    M5_value = 1, M5_upper = 10, M5_variable = "shared", M5_group = "shared")
  stopifnot(output$M3_title == "Lowest ceiling for duration", output$M5_title == "Last time between levels")
  session$setInputs(M5_comparison = "above", M5_when = "first")
  stopifnot(output$M5_title == "First time at or above level", draft()$label[5] == "Evening",
            identical(draft()$instance, paste0("M", 1:5)), identical(current, last()))
  session$setInputs(M5_when = "mean", M5_label = "", M5_value = 250)
  stopifnot(output$M5_title == "Mean time at or above level", draft()$label[5] == "MLiT250",
            identical(current, last()))
  session$setInputs(calculate = 6L)
  wait_for_result()
  stopifnot(last()$number == 3L, identical(last()$specs$instance, paste0("M", 1:5)),
            grepl("12:47:27", output$comparison$html, fixed = TRUE))
  current <- last()
  stopifnot(identical(current$calculated, c("M3", "M5")),
    identical(current$reused, c("M1", "M2", "M4")),
    identical(current$results, calculate_cards(basis(), draft())$results))
  session$setInputs(calculate = 7L)
  stopifnot(!task$busy(), task$repeated(), identical(current, last()))
  session$setInputs(M5_remove = 1L)
  stopifnot(identical(current, last()), nrow(draft()) == 4L,
    !grepl('href="#card_M5"', output$comparison$html, fixed = TRUE))
  session$setInputs(M2_label = "My recording", calculate = 8L)
  stopifnot(!task$busy(), !task$repeated(), !length(last()$calculated), length(last()$reused) == 4L,
    identical(last()$results, calculate_cards(basis(), draft())$results))
  session$setInputs(M2_variable = "MEDI", variable = "LIGHT", calculate = 9L)
  wait_for_result()
  stopifnot(identical(last()$reused, "M2"), identical(last()$calculated, c("M1", "M3", "M4")),
    identical(last()$results, calculate_cards(basis(), draft())$results))
  cat("Worker passed concurrent edits, no-op, selective updates, stale coverage and preparation, and retry.\n")
})
