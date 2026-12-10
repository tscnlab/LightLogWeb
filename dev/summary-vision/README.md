# Milestone 11 · Summary vision

[Open the local showcase](http://127.0.0.1:7594/). [Frozen build and restart](freeze.md). [Numerical and browser checks](checks.md). [Independent reviews](review.md).

## Vision

A researcher opens Summary from an applied preparation and can answer three questions. Whose recordings contributed? What does a typical daily value mean? Which days had enough recording to enter that value? The table follows the applied hierarchy from the overall mean to a sex group, a person and that person’s dates. The distribution shows the underlying daily observations for the same people, measurement and calendar.

The first view uses all recorded dates for six real light-glasses participants, melanopic equivalent daylight illuminance (EDI) and time at or above 250 lx. A measured zero, a missing first crossing and an excluded day have distinct labels. The grouping and time zone come from the versioned preparation. Drafting a new grouping leaves the applied summary available until Apply. The local shell uses the app’s actual record, grouping and recipe interfaces.

## Try the current vision

1. Read the overall estimate and the two sex-group estimates. Choose **Equal participant-day weight** beside the table and return to **Equal group weight**. With the default measurement, the overall means are 97.9 and 113.9 min, respectively. All 36 participant-days appear on the plot in either case.
2. Open **Female → S001**. Its 24 and 25 December recordings each contain 24 hours and zero minutes at the threshold. **Not reached** records the missing crossing time. Switch the focus to **Daily light dose** or the other two threshold durations. The open person stays open, values and units change, and the first-crossing column appears only for the 250 lx duration.
3. Choose **Histogram by group**. Bin boundaries and both axes are shared. Each bar counts included participant-days in an interval. A group with more dates can supply more observations to a histogram. The pooled histogram combines the days and the dot view identifies each person.
4. Open **Review preparation**, choose **UTC**, then **Apply and open Summary**. The first three hours of each recording now fall on a separate calendar date. Six such dates are excluded. Thirty-six of 42 participant-days remain available, including six 21-hour days. Open S001 to compare an exclusion, an observed zero and a positive day. Reapply **Europe/Istanbul** to return to 36 of 36. Choosing **Participant** as the applied grouping also allows the overall mean to be computed directly over the six participants.

## Means, coverage and public package behavior

- Each leaf comes from the installed public `LightLogR::summary_table()` in the project’s R environment. Durations use minutes after conversion from seconds. The four fixed choices are time at or above 250 lx, time at or above 1,000 lx, time at or below 1 lx and daily light dose in lux-hours. Dose sums exposure over the recorded intervals. Both light measurements have units of lux. Threshold comparisons include equality.
- **Equal group weight** averages the available daily values within each participant, each contributing participant equally within a sex group, and each eligible sex group equally overall. With participant-only grouping, each eligible participant has one vote overall. **Equal participant-day weight** assigns each included daily value one vote throughout the table. Both rules use unrounded results. A measured zero counts. A missing metric or excluded day is absent from the estimate and stays visible with its reason and coverage.
- The display follows the applied hierarchy when combining child estimates. LightLogR 0.10.3’s `mean_daily()` itself addresses weekday/weekend standardization, with weights 5/7 and 2/7 and no argument to change them. The two Summary options act on the daily metrics returned by the public summary-table interface.
- Coverage comes from `LightLogR::remove_partial_data()` with the selected measurement and gap handling on. Its documented threshold is a tolerated missing fraction per participant-day. The local fixture uses 0.20. Exactly 80% qualifies. Recorded zeros contribute to coverage. Trends and elapsed durations use the instants in the source; changing the calendar uses `with_tz()`. The installed summary table groups internally by participant and date, so the adapter runs it on explicit leaves and isolates per-day errors.
- Coverage is calculated on represented calendar dates and the full length of each date. The fixture has continuous one-minute recordings. Status and hours use the same measurement and time zone as the value. Recorded hours in excluded days remain visible. Eligible partial days contribute the measured exposure in their recorded hours. When no day supplies a value, the estimate has an explicit status.
- The dates and values under each person are available by keyboard and in a phone-sized list. The chart and table use one selection. The chart always shows actual daily observations; its bar heights count days, independent of which average the table shows.

## Offline source and participant selection

Didikoglu, A., Akgun, S. G., Aydin, S. N., Kayar, Z., Zauner, J., and Spitschan, M. (2025). *Personal light exposure dataset for Izmir, Türkiye*, v1.0.1. The source records are public under CC BY 4.0. [Dataset](https://doi.org/10.5281/zenodo.16568109). [License](https://creativecommons.org/licenses/by/4.0/). [Pinned measurement source and original loader](../fixtures/README.md).

The unmodified development RDS holds 151,200 one-minute rows, 37 columns and 17 participants. The showcase keeps all 51,840 rows for the following six study IDs. The four original participants were retained. S006 and S007 are the first two participants in the source’s ID order with a different recorded sex, giving a real example with unequal group sizes. The subset is for interface review.

| Study ID | Source glasses file | Study sex | Native dates | Readings |
| --- | --- | --- | ---: | ---: |
| IZTECH_S001 | IZTECH_S001_h | Female | 7 | 10,080 |
| IZTECH_S002 | IZTECH_S002_h | Female | 6 | 8,640 |
| IZTECH_S003 | IZTECH_S003_h | Female | 6 | 8,640 |
| IZTECH_S004 | IZTECH_S004_h_2 | Female | 5 | 7,200 |
| IZTECH_S006 | IZTECH_S006_h | Male | 6 | 8,640 |
| IZTECH_S007 | IZTECH_S007_h | Male | 6 | 8,640 |

The R subset retains `Id`, `Datetime`, `MEDI`, `LIGHT`, `file.name`, `position` and `is.implicit`, then joins only ID and sex from the same IZTECH study’s retained demographics. The study distinguishes sex and gender. The grouping uses its sex field. Source snapshot SHA-256 is `939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`. The two-column [local sex extract](participant-sex.csv) is included in the fingerprint. Its SHA-256 is `2dab21b75a18d6980ec74d7ea267117b8843601408cddf2563b303a4fe9045ed`. The first four IDs and sex values also match the independent Milestone 7 study metadata.

The source of the six-row extract is the offline `IZTECH` member of `../LLR_Wiki/staging/repositories/biorxiv/live-input-cache/demographics.rds`, SHA-256 `6e1c98be2fc5d8dfbfe3949a335566f1646aacd502c66e1aa745ef8b3a94a141`. Its R reproduction from the project root is below. The running app uses the included extract.

```r
source("dev/summary-vision/runtime.R")
source("dev/summary-vision/fixture.R")
original <- "../LLR_Wiki/staging/repositories/biorxiv/live-input-cache/demographics.rds"
people <- readRDS(original)$IZTECH |>
  dplyr::filter(Id %in% vision_ids) |>
  dplyr::transmute(Id = as.character(Id), sex = as.character(sex)) |>
  dplyr::arrange(Id)
stopifnot(identical(as.data.frame(people), utils::read.csv(sex_path)))
```

## Slice map

There are four slices. On 8 December 2026 Johannes accepted the Slice 1 Summary vision in principle. On 10 December he added a [final styling and workflow slice](../../project-plan.md#29-final-slice-styling-and-workflow). It starts once he accepts the features in the combined Slices 2 and 3 showcase.

For Slice 2, use the Dashboard’s page heading and dataset context, the Visualizer’s compact selection toolbar, and the shared theme for card spacing, borders and keyboard focus. Keep the table and distribution together and the daily detail under its participant. [Dashboard](../../R/m_dataset_dashboard.R) · [Visualizer](../../R/m_visualize.R) · [Shared theme](../../R/design-system.R)

| Slice | User-facing outcome | Reason for the split |
| --- | --- | --- |
| 1 · Runnable vision | Compare a metric across groups and people, choose how to average, and open the exact days and coverage behind a number. | The owner can settle the scientific meaning and navigation on real recordings before the main app changes. |
| 2 · Summary in the main workflow | Open Summary on the active prepared revision, inherit the Dashboard’s applied coverage policy, and open a participant-day from the plot or its accessible day-table action in the Visualizer. | These journeys need the main app’s shared dataset, settings, selection and navigation. The Visualizer should receive the dataset/revision, participant, measurement, local date and time zone. Returning should restore the Summary selection. |
| 3 · Broader inputs and larger groups | Work with other applied hierarchies, partial recordings and larger cohorts while retaining interpretable totals, group warnings and responsive navigation. | Arbitrary preparation keys, missing grouping values, empty branches and bigger workloads require separate correctness and performance checks. Large groups open on totals, allow participant search and reveal individual days on demand. |
| 4 · Styling and workflow | Compare the table and histogram, expand a group, inspect a day in Visualize and return with the same context. Keep Summary consistent with Dashboard and Visualize. | Review the complete flow afresh at realistic screen heights. Reorganize controls and detail as needed to reduce scrolling while preserving every feature, result and warning. |

For a large cohort the existing participant selector narrows the tree to one person. In the prototype, more than 12 selected participants starts sex groups folded. A branch with more than 12 people uses batches of 10 IDs, then individual days appear only on expansion. A 42-ID structural check exercises this behavior without inventing light measurements. Testing production performance with dozens of real participants is part of Slice 3.

## Running and reproducing

From the repository root, `Rscript --vanilla dev/summary-vision/app.R 7594` starts the local development build. The [freeze notice](freeze.md) has the command for the exact review copy on this Mac. The shell uses the project library. A deterministic recorded preview keeps edits responsive while using actual public-table results. The source hash, participant metadata hash, prepared-input hash, adapter hash and LightLogR version are checked when the app opens.

```sh
Rscript --vanilla dev/summary-vision/build-previews.R
Rscript --vanilla dev/summary-vision/verify.R
Rscript --vanilla dev/summary-vision/verify-browser.R 7594
```

[Reusable example specification](example-spec.json) records the prepared revision and fingerprint, selection, grouping, date scope, coverage rule, measurement, focus, weighting and unit of observation. Histogram specifications also record common edges and endpoint behavior. Project persistence and report export belong to later work. The current build is a local, fixed-source vision. The links into Visualizer and the Dashboard setting are planned for Slice 2.
