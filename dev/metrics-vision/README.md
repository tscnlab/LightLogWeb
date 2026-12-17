# Exposure metrics · Milestone 12 vision

This is the original Slice 1 proposal. See the [final integration and verification record](../metrics-integration/README.md) for all six completed slices.

[Local review build and restart instructions](freeze.md) · [LightLogR inventory](inventory.md) · [Independent review contract](review-contract.md)

**How long was each person at or above a chosen light level on each recorded day?** A useful first answer is a person, a date and two numbers that can fairly be compared. On 8 January 2025, S002 had 44 minutes of melanopic EDI at or above 250 lx and 32 minutes at or above 1,000 lx. Both came from the same 24 hours. A third question reverses the comparison. The highest level reached for at least 13 hours in total was 6.84 lx. Those minutes can be spread across the day.

## From a question to a result

1. Start in **Metrics**. The strip above the questions links to the committed preparation, applied groups and Dashboard coverage. Choose one prepared measurement and keep or edit the questions. The defaults give an answer with one click. **How it works** explains the terms and gives the R function names.
2. Click **Calculate**. The table aligns comparable results by person and period. Minute bars share one scale across the whole calculation. Lux values have their own labelled column. The complete days come first. **Show results for** filters the saved table immediately and opens that person's partial dates. On phones, the same labels and units appear with each value.
3. To investigate, open **R calculation for one group** or **Tidy results and calculation details**. The first shows a runnable example for an eligible result. The second carries the measurement, calculation identity, settings, grouping, usable minutes, precision, status and conditions. Return to the controls to try another setting.

**A demanding case.** On 9 January, S002 has 12 recorded hours. The measured result at 1,000 lx is 0 min. Thirteen hours cannot be assessed. Set the target to 6 h and calculate again. Then apply 80% in Dashboard. After Calculate, the same date is excluded from all three questions. The auxiliary channel demonstrates no observations. An empty preparation explains how to return to measured data. Under **Labels and grouping**, pool only B. Multiple recordings are unsafe to pool here. Apply S002 alone to compare the entire recording with its daily results in separate sections.

**Why this layout.** Thresholds alongside the results make a second comparison quick. A wizard would hide the previous setting just as the user wants to change it. Starting with the complete days makes comparisons easier to read. The partial-date disclosure gives the count and reason up front, with exact clock windows underneath. Showing every date immediately is a reasonable alternative if exclusions are the primary concern. Names and exceptional grouping sit behind one disclosure. The summary above the table and each column remain tied to the last calculation.

## What changes the answer?

- **Prepare** applies a real recipe to select people and analysis groups. **Group** shows those committed keys. Each question resolves its grouping independently. Plot grouping has no effect. Dashboard applies the minimum recorded percentage to each local day before a metric's own checks.
- **Edits** to settings, active questions, names, measurement or grouping leave the old table intact. Numeric fields and names update on leaving the field or pressing Enter. The status identifies changes, including a new applied preparation or a new coverage rule. Invalid settings explain how to recover. Only Calculate replaces the snapshot. Viewing another person, changing theme, navigating the shell or opening details does not calculate.
- **Observed time** is the sum of eligible one-minute readings. A participant total combines readings on included dates. There is no average across people or weighting of daily means here. The accepted [Summary](../summary-integration/README.md) provides weighted tables and distributions. Its profile round trip is the model for a future day link into Visualize and back with the same settings, selection and keyboard focus.
- **Scope** is one session, one local fixture and two public calculations. The small example runs synchronously on request with a busy button. Later full batches need background execution with a stable request and partial results. Visualize and Summary here are labelled context previews. The main app, network acquisition, project files, exports, reporting and multi-stream models are outside this showcase.

## Six proposed slices

The split lets Johannes choose the journey early, check the scientific requirements for each kind of result separately, and judge the finished experience after integration. Each slice has its own independent review and owner decision.

| Slice and usable outcome | Dependency and main risk | Acceptance check |
| --- | --- | --- |
| **1. Runnable vision.** Compare two levels and a duration on real days. | Committed preparation, applied groups, coverage and the locked package. The main risk is confusing an observed zero with an unknown period. | A first-time user can read one row, find a limitation and recover. Direct R calls, a second calculation and changed drafts agree with the display. |
| **2. Scalar metrics.** Choose more questions and add distinct, named settings. | Accepted journey, versioned catalogue and explicit background requests. Mislabelled units or a failed cell could spoil a batch. | Verify every offered output, parameter, grouping override and condition against public R calls. Preserve successful cells, distinct instances and the previous request during edits. Measure a realistic batch. |
| **3. Timing and coverage.** Read clock times, windows and rhythms, or start from the matching typical preset. | Scalar workflow, local clock, intended window, gaps and masks. A high coverage percentage can conceal a missing hour. | Test incomplete days, midnight, clock changes, missing hours and zero variance. Match the package's daily and participant-level preset results, including messages and omissions. |
| **4. Episodes and series.** Inspect intervals and follow a signal over time. | Validated cadence, ordering and grouping. Averaging away intervals or bridging a gap would change the question. | Match endpoints, interruption rules, empty groups, pulse summaries and time-aligned series to public outputs. Keep interval and series detail available. |
| **5. Integration.** Follow the active dataset through Dashboard, Prepare, Group, Metrics and Visualize. | Separate authorization and accepted features. Risks include stale results after changing datasets and lost context on return. | Check preparation, coverage, distinct instances, grouping, warnings and exact date return across sessions and dataset switches. Preserve a serializable specification for Milestone 13. |
| **6. Final styling and workflow.** Revisit the complete experience after Johannes accepts the features and integration. | Compare frozen before and after builds against the original goal and Dashboard, Summary and Visualize. Reorganization can hide controls or break focus. | Compare ordinary and demanding journeys at 1366 × 768 and 1600 × 1000, plus narrow screens. Check scrolling, repeated use, hierarchy, alignment, overlays, disclosure, keyboard and accessibility. Preserve every capability and scientific result. Independently review before final owner acceptance. |

Only Slice 1 is implemented here. Remaining decisions include how many comparisons to show initially, whether to expand limited days by default and where a per-question grouping choice belongs. No work on Slice 2 begins before Johannes approves the direction.

## Data and numerical trace

Didikoglu, A., Akgun, S. G., Aydin, S. N., Kayar, Z., Zauner, J., & Spitschan, M. (2025). [Personal light exposure dataset for Izmir, Türkiye, v1.0.1](https://doi.org/10.5281/zenodo.16568109). [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The [pinned IZTECH snapshot](../fixtures/README.md#iztech-light-glasses-snapshot) comes from `light_glasses_1minute`. SHA-256 `939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`. No new data were acquired.

[fixture.R](fixture.R) keeps S001 to S004, the first local noon through 48 hours later, end exclusive. It selects the original timestamps, measurements, participant, file, position and implicit-row flag. Four people each contribute 2,880 measured minutes, one full local day and two half-days in Europe/Istanbul. These edges are cuts made for the example. They are not observed device outages. The RDS has no unit attributes on these columns. The lux mapping for MEDI, LIGHT and AMB.LIGHT comes from the [M10 prepared fixture](../workbench-prepared/fixtures.R) and is cross-checked against the record in R. No usable AMB.LIGHT readings are present.

[calculation.R](calculation.R) keeps the two direct calls separate from the small catalogue, eligibility checks and per-group condition handling. The coverage check uses `LightLogR::remove_partial_data` on local participant-days, including gaps. These dates have 24 hours. Nonfinite and implicit readings cannot contribute. The one-minute grid, unique timestamps, group identity, units and measured seconds are checked. The example deliberately starts at 50% so 12 hours qualify for duration but fall short of 13. The usual Dashboard setting is 80%. These demonstration thresholds and hours are editable examples, not recommendations.

Run the following from the LightLogWeb root using the project library. The on-screen example also selects the exact excerpt and eligible dates when groupings change.

```r
library(dplyr)
x <- readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds") |>
  ungroup() |>
  filter(Id == "IZTECH_S002",
         as.Date(Datetime, tz = "Europe/Istanbul") == as.Date("2025-01-08"),
         !is.implicit, is.finite(MEDI))
x |> summarise(
  A_min = as.numeric(LightLogR::duration_above_threshold(
    MEDI, Datetime, "above", 250, epoch = "1 min"), units = "minutes"),
  B_min = as.numeric(LightLogR::duration_above_threshold(
    MEDI, Datetime, "above", 1000, epoch = "1 min"), units = "minutes"),
  C_lx = LightLogR::threshold_for_duration(
    MEDI, Datetime, "13 hours", "above", epoch = "1 min")
)
```

Run `Rscript --vanilla dev/metrics-vision/audit.R` for the package inventory and `Rscript --vanilla dev/metrics-vision/verify.R` for fixture checks, direct comparisons, missing data and Shiny session tests. R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, lubridate 1.9.5, shiny 1.15.0 and bslib 0.11.0 were used. [Build, measured timings and test routes](freeze.md).
