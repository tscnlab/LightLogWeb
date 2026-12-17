# Milestone 12 · Slice 3 · Timing and coverage

**Closed by Johannes on 14 December 2026** · `m12-timing-12a88acbbad1` · [Timing and rhythms](http://127.0.0.1:7662/?sample=timing) · [Partial days](http://127.0.0.1:7662/?sample=partial-days&set=timing) · [Typical metrics](http://127.0.0.1:7662/?sample=six-days&set=typical) · [Restart](#restart-and-cleanup)

**[Independent review passed on 7662](review-slice-3.md#14-december-2026--shelf-clocks-and-keyboard-navigation-on-7662)** for the tile labels, clock alignment and keyboard navigation. The [previous review](review-slice-3.md#14-december-2026--categories-focus-and-weighting-on-7661) covered categories, Focus and both weighting options. The accepted trial had six cards for all participants. Dynamics was selected, M1 and M2 were in focus and S002 was expanded. The links above require a restart. R13 through R15 are closed. Two earlier issues remain for the final workflow pass. Pressing Tab immediately after adding a card can skip it. The MDER detail table needs sideways scrolling on narrow screens. The reviewer tested keyboard controls and phone widths without a dedicated screen-reader pass. Johannes approved moving to [Slice 4](slice-4.md).

Johannes accepted [Slice 2](slice-2.md#owner-closeout--14-december-2026). This slice tested whether people can understand a clock time, an interval and a multi-day result together, and tell which dates each one uses. The [six slices](../metrics-vision/README.md#six-proposed-slices) and [independent review contract](../metrics-vision/review-contract.md) apply. The local showcase uses the existing applied grouping resolver, committed preparation and Dashboard minimum. The example limits Prepare and Group to selecting recordings, participant and local date. Visualize and Summary show context previews. The production app, dependency files and installed libraries are unchanged.

## Find a metric by its result

The six tabs are **Duration**, **Level**, **Timing**, **Dynamics**, **History** and **Spectrum**. The last three refer to temporal dynamics, exposure history and spectral composition in [Hartmeyer and Andersen](README.md#six-ways-to-look-for-a-metric). There are 18 ways to add 15 types of cards. Both the tabs above the cards and the **Add a metric** picker below them use the same starting settings. Tiles with several possible results show the starting field above the metric name. The active tab, accessible name and picker give the category.

| Metric | Start under | Initial result | Alternatives in Settings |
| --- | --- | --- | --- |
| Bright or dark window | Level | M10 mean in lx | Midpoint, first or last included minute |
| Bright or dark window | Timing | M10 midpoint | First or last included minute, mean level |
| Barroso metrics | Level | Bright threshold | Dark threshold, trimmed means, longest spells, circadian variation |
| Barroso metrics | Duration | Longest bright spell | Longest dark spell, thresholds, trimmed means, circadian variation |
| Barroso metrics | Dynamics | Circadian variation | Thresholds, trimmed means, longest spells |

Selecting a field changes the card's category, colour, icon, title and automatic name. The saved column keeps its original identity until Calculate. For example, a saved M10 midpoint still links to its card while the draft changes to a mean level. **Focus** sits in a common column beside the category. A selection number or a reason for an unavailable comparison occupies the same space.

## Overview and focus

The [timing starter](http://127.0.0.1:7662/?sample=timing) opens with five cards. To reproduce the six-card trial, choose **Darkest** and **Wrap** in M3 Settings, set 8 h on the original lux scale, add **Barroso metrics** under **Level**, calculate and select **All participants**. On the ten complete IZTECH recordings the default weighting gives these answers.

| Table | Cards | Overall | What opens below |
| --- | --- | --- | --- |
| Daily time and level | M1, M2, M3 | 13:35 half-dose, 13:50:21 light-weighted, 3.79 lx darkest 8 h | Ten participant means. Each expands to six dates with times and actual window bands. |
| Daily bright threshold | M6 | 109 lx | Participant means, then all seven Barroso fields for each date. |
| Recording rhythms | M4, M5 | 0.33 stability, 1.45 variability | Ten individual recordings with their periods and coverage. |

With several tables, only the Overall rows and column headings open initially. With one table, Overall starts open. The app preserves matching table and participant folds when recalculating. It keeps separate folds for the overview, column selector and focused comparison. A new table has a new starting state. On larger sets Shiny waits to draw hidden details until they are opened.

Select **M6**, **M1** and **M2** on their cards to bring the two daily tables together in that order. Click the card face or press Enter on **Focus**. A check mark and position identify each choice. When the table sits below the cards, use **Jump to results**. Follow a coloured ID and category in its heading to return to the card. Choose the same card again to remove its column, or **Show overview** for every table. The other cards explain whether the measurement, grouping or three-column limit prevents comparison. Their Settings, inputs and removal controls stay available.

Compatibility follows the measurement, including both MDER inputs, and the resolved groups in the last calculation. A draft can differ from that calculation. The previous labels and values stay together until **Calculate**. A removed card’s saved column loses its return link. If settings change the groups or inputs, only cards that still fit the first focused card remain in focus after calculation. Focus changes the table and its R and tidy details. The two chart views retain access to every saved card.

### How the means work

For **Equal per person**, average each person’s usable daily results first. For clock columns, take the circular mean of their daily times, then the circular mean of the unrounded participant directions. For **Equal per daily result**, take the circular mean directly over all eligible daily times. This preserves the spread within each person. The two approaches can give slightly different clock times even with six dates for everyone. Opposing directions can leave a mean undefined. A person without a defined mean cannot contribute a direction to the equal-person calculation. The participant and day counts identify the available results. Numeric values use arithmetic means.

Each rhythm index contributes at most one result per person. Pooling preserves the single pooled result. **Use complete days only for means** applies to daily results, including clock times. A shared reason for an entirely unavailable column appears beside its count. Expand the table for each affected group, its dates and the original warnings.

### Weighting check

With the six cards above, switch between the two Overall weights in the table. The timing example gives each of the ten people six complete days. Both choices give 3.79 lx for the wrapped L8 level. The half-dose directions give 13:34:31.242 and 13:34:43.704 before display rounding. Both appear as **13:35**. The light-weighted time changes from **13:50:21** to **13:50:24**. The display keeps the precision of the original metric. The note beside the weight choices describes which daily results can differ.

Repeat with the [shortened sample](http://127.0.0.1:7662/?sample=partial-days&set=timing) at 80%. S002, S003 and S005 have four complete days, the others have six. The window needs a complete day. Time by light level can describe an eligible partial day. The [duration example](http://127.0.0.1:7662/?sample=partial-days) shows how the optional filter changes those means.

| Example at 80% | Daily results used | Equal per person | Equal per daily result |
| --- | --- | --- | --- |
| Wrapped L8, original scale, shortened sample | 54 | 3.87 lx | 4.18 lx |
| Bright threshold, shortened sample | 54 | 111 lx | 114 lx |
| TAT250 including eligible partial days | 57 | 149.1 min | 153.5 min |
| TAT250 with complete days only | 54 | 149.7 min | 158.9 min |

Both weights use the unrounded saved daily results. Each metric has its own set of available dates. The table setting has no effect on a single participant, a pooled result or the two recording indices.

### What Calculate reuses

Each session retains its latest accepted calculation. A matching card ID, function, parameters, resolved measurement and grouping can reuse the same result rows and diagnostics. Renaming a card or deleting a different card needs no metric calculation. A failed calculation is retried. New cards, including replacement presets, get fresh IDs. A changed input binding, prepared revision, applied grouping, units, coverage rule, time zone, sample, registry version or LightLogR version invalidates the previous calculation.

The background worker evaluates changed cards for all prepared participants and checks coverage once per needed measurement. The server combines results in card order only after checking for stale preparation and coverage. With no changes, the same calculation stays on screen and the worker receives no job. The status shows the counts. **Tidy results and calculation details** lists the reused IDs after a partial update. Reuse lasts for the current session only.

## Three things to try

1. **Read one day.** Open Timing and rhythms. Choose Calculate. S002 appears first. Open Overall. On 8 January 2025, half-dose time is 11:45 and light-weighted time is 13:21:27. The brightest ten consecutive hours average 270 lx, with the first included minute at 10:17, midpoint at 15:16 and last minute at 20:16. The combined six-day indices below are 0.255 and 1.9. Change the window to 5 hours, select Darkest and wrap in Settings. Compare the draft with the saved answer before and after Calculate. Choose All participants, then use Distribution to compare times or Scatterplot to compare the two rhythm indices.
2. **Find a missing hour.** In Partial days, calculate and open Overall for S002. On 7 January, 18 h is below 80%. On 12 January, 20 h passes 80%, but a complete-day calculation is still unavailable. Add Longest spell under Duration for a calculation that can describe the 20 observed hours. The rhythm results expose the original LightLogR warnings. Set the Dashboard minimum to 100%, apply, then calculate again. The four complete dates from 8 through 11 January give stability 0.310 and variability 1.93. An excluded day in the middle would interrupt the sequence.
3. **Choose a comparison.** Choose preset, Typical metrics and Replace cards. This action explicitly replaces draft cards, assigns fresh IDs and resets shared grouping to Default. The measurement, coverage rule and saved results remain. Calculate for an overview of six comparisons. Open Overall, choose Table columns or focus individual cards. The R examples and tidy results follow the selected columns. Both charts have access to every saved card. Try strict grouping on just the stability card. Daily strict groups are too short, while the other results remain available.

**A real window that wraps.** In the typical preset on full dates, select IZTECH_S006 and the table columns for M10 and L5 log means. On 23 February 2025, the L5 band spans 22:52 through 03:51, with midpoint 01:21 and a back-transformed mean of 1.05 lx. Both pieces come from 23 February. A direct `LightLogR::bright_dark_period(LightLogR::log_zero_inflated(MEDI), Datetime, "darkest", "5 hours", loop = TRUE, epoch = "1 min")` on those rows returned the same endpoints and midpoint. Use `LightLogR::exp_zero_inflated()` on its mean to return to lux.

## Overall for one person

Selecting one participant in **Show results for** or applying a single recording in **Prepare** puts a highlighted **Overall** row above the dates in each daily table. Each card shows the number of dates with usable results. Each available daily value has equal weight. Measured zeros count. Missing, excluded, insufficient and failed results stay visible on their original dates. A single participant’s rhythm result covers the selected period. Expand Overall for dates and recording details. Pooled results retain their original scope.

On the timing starter, the six dates for S002 give **12:24**, **13:15:05** and **290 lx**. Keep M3 at 10 h without wrapping. Change it to Darkest and add Barroso metrics from Level with the bright threshold. After Calculate, the two level means are **4.83 lx** and **60.6 lx**. Only an observed daily window has a band. The mean level alone cannot identify a start or end time.

Clock means use the local 24-hour circle. Times of 23:55 and 00:05 average to midnight. Opposite times can cancel out, in which case the cell explains that the mean is undefined. This is a descriptive summary of daily results. A timing card set to **Mean** still averages qualifying timestamps within its own group using LightLogR. The same circular averaging applies across people.

On the [shortened duration example](http://127.0.0.1:7662/?sample=partial-days), select S002. **Use complete days only for means** changes TAT250 from 57.8 min on five days to 67.8 min on four. The 18 min on 12 January remain visible. The checkbox appears only when a partial date could contribute to a displayed mean. On the shortened timing starter, all three daily cards already require complete days and show 4/6 each.

The participant filter, focus selection, column selector, weighting, complete-day switch and charts all use the saved results. See [what Calculate reuses](#what-calculate-reuses).

Run this example on the complete S002 recording from the project root. The workbench checks for a vanishing circular resultant with `circular::rho.circular()` before taking the mean and rounds the display to the precision of the daily column.

```r
s002 <- readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds") |>
  dplyr::ungroup() |>
  dplyr::filter(Id == "IZTECH_S002") |>
  dplyr::mutate(day = as.Date(Datetime, tz = "Europe/Istanbul"))
stopifnot(nrow(s002) == 8640, all(table(s002$day) == 1440),
          all(diff(as.numeric(s002$Datetime)) == 60),
          all(!s002$is.implicit, is.finite(s002$MEDI), s002$MEDI >= 0))
daily <- s002 |>
  dplyr::summarise(
    half = LightLogR::midpointCE(MEDI, Datetime),
    centre = LightLogR::centroidLE(MEDI, Datetime),
    M10 = LightLogR::bright_dark_period(MEDI, Datetime, "brightest",
                                         "10 hours", epoch = "1 min")$mean,
    .by = day)
daily |>
  LightLogR::Datetime2Time(circular = TRUE) |>
  dplyr::summarise(half = mean(half), centre = mean(centre), M10 = mean(M10)) |>
  LightLogR::Circular2Time()
```

## What the cards measure

| New card | Public call and result | Eligibility in this workbench |
| --- | --- | --- |
| Longest spell | `period_above_threshold()` gives consecutive minutes at or above, at or below or in a range. The lower boundary is inclusive and the upper exclusive. | One continuous sequence. A partial date describes only the observed interval. No wrapping. |
| Half-dose time | `midpointCE()` gives the first timestamp whose cumulative exposure is closest to half the total. | One complete local day with positive exposure. |
| Light-weighted time | `centroidLE()` weights timestamps by light. Optional 15, 30 and 60 minute bins use the start of each bin and its average level. | One complete local day with positive exposure. |
| Bright or dark window | `bright_dark_period()` returns the mean, midpoint, first and last included minutes. Choose any one as the result for a comparison. Each daily row keeps all four. | One complete date. Whole hours from 1 to 23 ensure a shorter, even number of one-minute samples. A tie uses the first window. Wrap reuses the start of the same date and can produce a split band. |
| Barroso metrics | `barroso_lighting_metrics()` returns bright and dark thresholds for 6 h and 8 h, means trimmed by 20% from each end, longest bright and dark spells, and circadian variation. Choose a result to compare, then expand All seven for a date. | One complete day. Zero mean makes the variation undefined. Other fields can still be read. |
| Interdaily stability | `interdaily_stability()` compares variation in the average daily profile with overall hourly variation. | At least two consecutive complete days per person, with nonconstant hourly means. |
| Intradaily variability | `intradaily_variability()` compares successive hourly changes with hourly variation. | Same requirement. Gaps and excluded dates cannot be bridged. |

The day and rhythm requirements are conservative workbench choices for these local, one-minute observations. Each date here has 24 hours. An offset change, duplicate time, irregular cadence, missing or masked reading, invalid unit or pooling across people can make a result unavailable. Unobserved light never contributes zero. A fully measured dark day can have a true 0 lx window or zero qualifying minutes. The clock scale runs from midnight to midnight, with a mark at noon. Window endpoints include both the first and last recorded minute. For an even window LightLogR reports the earlier central minute.

Default grouping adds local date for daily questions and removes it for the two rhythms, keeping participant. Applied groups (strict) uses the committed keys as they stand. Pool everything cannot make a single timeline from several people. Each instance records the resolved group, eligible dates, input, comparison, settings, unit, value, reason, original condition text and associated fields. If only a subset of days contributed to a rhythm, the row identifies the original period and the value gives the actual dates used. A partial cycle can trigger a public function warning. The workbench keeps the diagnostic and withholds the estimate.

### Matching the typical set

The preset maps the [15 fields in LightLogR 0.10.3](../metrics-vision/inventory.md#what-the-typical-preset-actually-returns) to editable cards. Thirteen fields apply to participant-days, two to participants. The four window fields use `log_zero_inflated()` and `exp_zero_inflated()` to return means in lux. The darkest five hours allow wrapping. The 1 to under 10 lx range and the at-or-below 1 lx result both include exactly 1 lx.

The showcase retains the underlying observations and lets people choose their summary. The package uses one contribution per daily result for daily fields. Select **Equal per daily result** to obtain that weighting for available numeric daily results. The table defaults to equal weight per person. Circular summaries of clock times can differ from the arithmetic mean of local seconds used in the package preset. Counts show how many results contributed. The exact local times remain in the daily table and plots. The preset keeps the applied Dashboard rule, with an explicit reference to the package's usual 80%. The direct entry starts at 80%. Complete-day and continuity checks can withhold estimates on incomplete recordings.

### One day in R

Run from the checkout root with the project library. The source values are melanopic EDI in lux. The app supplies matching code below the table for each eligible section.

```r
library(dplyr)
d <- readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds") |>
  ungroup() |>
  filter(Id == "IZTECH_S002",
         as.Date(Datetime, tz = "Europe/Istanbul") == as.Date("2025-01-08"),
         !is.implicit, is.finite(MEDI), MEDI >= 0)
stopifnot(nrow(d) == 1440, all(diff(as.numeric(d$Datetime)) == 60))
with(d, LightLogR::midpointCE(MEDI, Datetime))
with(d, LightLogR::centroidLE(MEDI, Datetime))
with(d, LightLogR::bright_dark_period(MEDI, Datetime, "brightest", "10 hours",
                                      epoch = "1 min"))
```

## Verification

The source is [Didikoglu et al. (2025), IZTECH v1.0.1](https://doi.org/10.5281/zenodo.16568109), CC BY 4.0, Europe/Istanbul. [Local fixture record](../fixtures/README.md#iztech-light-glasses-snapshot). The SHA-256 of `dev/fixtures/melidos-iztech-light-glasses-1minute.rds` is `939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`. Six complete dates each for S002, S003, S005, S006, S007, S008, S010, S011, S012 and S013 give 86,400 minutes. The [shortened example](slice-2.md#partial-days-at-80) has 84,623 minutes. Its first and last dates for three people were deliberately trimmed in memory. All source files are unchanged.

Run with R 4.6.1, LightLogR 0.10.3, shiny 1.15.0, bslib 0.11.0, mirai 2.7.2, dplyr 1.2.1, lubridate 1.9.5, circular 0.5.2, hms 1.1.4 and ggplot2 4.0.3.

```sh
Rscript --vanilla dev/metrics-cards/verify-timing.R
Rscript --vanilla dev/metrics-cards/verify-scalar.R
Rscript --vanilla dev/metrics-cards/verify-large.R
Rscript --vanilla dev/metrics-cards/verify-partial.R
Rscript --vanilla dev/metrics-cards/verify-worker.R
Rscript --vanilla dev/metrics-cards/freeze.R
```

On `m12-timing-12a88acbbad1`, the runtime comparison with 7661 identified three changed files. The help in `app.R`, card labels and links in `cards.R` and styling in `cards.css` changed. The calculation, grouping and table code stayed identical. For this presentation change the programmer ran the opening checks in `verify-timing.R` through the six-category check and verified all 131 runtime files with `freeze.R`. The updated checks cover the visible and accessible names and the card navigation. The [closeout checks](#owner-closeout) followed the layout review.

At 1120 × 1089 CSS pixels all six categories occupied a single 60 px row. Calculate stayed at the same height when switching tabs. With M1 and M2 selected, both clock tracks measured 184 px across Overall, S002 and its first date. The tracks also lined up with one and three focused metrics. At 390 and 320 px the stacked results used aligned tracks of 150 and 115 px respectively. At 320 px two longer metric names wrapped, while Circadian variation stayed on one line. The programmer used keyboard focus, the column heading link, **Show overview**, **Jump to results** and **Back to cards**. The browser reported no warnings or errors.

On `m12-timing-825dec417d03`, all five focused scripts passed. The scalar script includes `verify.R`. The timing checks use independent public calls on the original recordings for the [eight-hour comparison](#weighting-check) and a separate unit-vector calculation for circular means. A second check compared the workbench with direct summaries of saved results across 25 columns covering all 13 daily card types, every window and Barroso field, an empty column, multiple thresholds and measured zero. It ran both weighting modes with and without partial days. Single-person, strict, pooled and recording-level results have separate checks.

At 1060 × 1089 CSS pixels all six Focus buttons began at x = 193.3 px and 9 px below the top of each card. At 320 and 390 CSS pixels the six buttons still lined up and the categories fit on two rows. The programmer checked all six tabs, both ways to add a card, manual field changes and the saved heading before and after Calculate. The complete and shortened L8 comparisons and all four TAT250 weighting and filter combinations matched R in the browser. The switches used the original calculation throughout. No console errors or warnings appeared in the tests.

On `m12-timing-c2ad19dfda33`, standalone public calls matched all 200 timing results and all 800 typical results. After converting minutes to seconds and timestamps to local seconds after midnight, all 15 means, SDs, minima and maxima matched `summary_metrics(..., programmatic.use = TRUE)` to an absolute tolerance of 1e-10. The full preset raised no warnings or messages. Six warnings on admitted partial days matched direct IS and IV calls for the three affected participants. At 80%, 54 complete days and seven complete participants supplied results for the five-card set. At 100%, all ten people had sufficient consecutive complete days. The two coverage choices were checked separately from the table-only mean filter.

On the shortened sample at 80%, all four statistics still matched for the nine daily fields covering durations, the longest spell, threshold times and dose. LightLogR also returned four window fields on admitted partial days and rhythm estimates with six warnings. The workbench withholds those four fields on each of three partial dates and both rhythm estimates for the three affected people. Each withheld index retains the corresponding warning. This distinction matters when comparing results with a direct package summary on incomplete data.

The additional cases cover all seven Barroso fields, four window fields, three bin sizes, threshold equality and ranges, wrapping at midnight, missing hours, interior exclusions, implicit and negative readings, off-grid and duplicate times, constant and all-zero data, both daylight-saving transitions, invalid settings, empty preparation, incompatible groups, strict and pooled overrides, generated R examples, preset replacement and backtracking. The worker check exercises repeated activation, stale preparation and coverage, concurrent draft edits and retry. The scalar, large-sample, partial-day and worker regression checks all passed on this candidate.

After independent review, `m12-timing-79719f83a7ed` distinguishes periods that use fewer complete days from periods that include partial days. At 100% in the shortened example, seven full periods use circles and three shorter periods use squares. All ten use only complete days. Both distribution styles and the scatterplot use this classification. Point details and omissions show a shared period note once and retain distinct warnings. The calculation itself is unchanged. For large sets, expanded participants stay open when switching table columns. At that stage a new calculation or participant filter reset that choice. The current build preserves matching folds. The clock caption spacing was corrected.

On `m12-timing-8720cd37d7b6`, the five scripts passed again. The new tests compare the participant means with direct LightLogR calls on the original dates and an independent vector calculation in R for the clocks. The unrounded S002 values are 12:23:50.965, 13:15:05.115 and 290.4401 lx. The one-person preparation and the filtered table give identical result sections with distinct preparation references. The tests cover the six-card setup, partial-only results, no values, midnight, opposing times, and the complete-day switch. The programmer checked the timing and Barroso sections at 1422 and 390 CSS pixels, plus keyboard toggling and return to All participants at 1256. No browser warnings or errors appeared.

On `m12-timing-cabbaa5360e3`, all five focused scripts passed. The scalar script also runs `verify.R`. The timing script checked both weighting choices against independent unit-vector calculations in R for every clock column in the timing and typical sets. The ten-person means before rounding are 13:34:31.242 and 13:50:21.116. The two recording means match the means of ten independent public calls per index. The wrapped L10 and Barroso means match direct calls for all sixty dates.

Combining four retained and two new or changed cards gave exactly the same results and coverage as calculating the six from scratch. Editing M1 in the 15-card set matched a fresh run for all 800 rows. The worker tests covered repeated clicks, renaming, deletion, changed coverage and stale preparation. Changing a shared measurement left a fixed card alone. A separate check confirmed that a failed card is queued for retry. Renaming a rhythm card preserved the exact warnings on the shortened sample. The data and display checks cover MDER minute-pair retention and removal, missing inputs, greyed cards and removal of a return link when its card is gone.

On the shortened sample at 80%, 56 of 60 dates supplied a first match at or above 250 lx. With complete days only, 53 supplied a match. Both weighting methods matched a separate calculation from the original matching minute readings, including all three eligible partial dates when the filter was off.

At 1060 × 1089 CSS pixels the six-card test showed all three Overall rows and preserved the open first table and S002 after a 10 h to 6 h edit. Selecting M6, M2 and M1 put the results in that order. The selected card’s Results link focused the Results heading. The coloured column link returned to that card and Tab reached its focus button. The 320 × 700 dark view kept the page within the viewport width. The 15-card preset started with all six sections collapsed. No browser warnings or errors appeared. Checks cover the standalone showcase. Full app integration and the final accessibility and styling pass remain separate.

| Run | First | Repeat | Typical set |
| --- | --- | --- | --- |
| Direct R on 7655 build, 86,400 minutes | 1.45 s | 1.41 s | 4.20 s |
| Browser with a dedicated worker on 7655, shortened sample | 1.95 s at 80% | 1.65 s at 100% | 4.44 s at 100% |
| Direct R on 7656 build, 86,400 minutes | 1.58 s | 1.35 s | 4.12 s |
| Browser with a dedicated worker on 7656, 86,400 minutes | 2.00 s for the five timing cards | 1.84 s after changing M3 and adding Barroso | See direct R above |
| Browser on 7657, first focus test | 2.52 s for six cards | 1.25 s for M3 only | 4.85 s for all 15, 0.77 s for M1 only |
| Direct R on 7658 build, 86,400 minutes | 1.65 s for five cards | 1.54 s forcing all five | 4.39 s for all 15, 0.57 s for M1 only |
| Browser on 7658, 86,400 minutes | 2.49 s for six cards | 1.24 s for M3 only, five reused | 4.84 s for all 15, 0.78 s for M1 only, 14 reused. An unchanged click reused all 15. |
| Direct R on 7661 build, 86,400 minutes | 1.57 s for five cards | 1.46 s forcing all five | 4.43 s for all 15, 0.55 s for M1 only |
| Browser on 7661, 86,400 minutes | 2.51 s for the six-card L8 example | 1.24 s for two new cards, six reused | 1.03 s for one changed field, seven reused |
| Browser on 7661, 84,623 minutes | 2.39 s for six cards | 1.25 s for the three duration and level cards in a fresh session | Both weights and the complete-day switch used the saved results. |
| Browser on 7662, 86,400 minutes | 2.36 s for six cards including wrapped L8 | Focus, folds and Overview used the same saved result | Presentation changes only |

Browser timings measure request to result in the app, excluding final painting. The initial visible test on 7653 also checked preset selection, the date filter, the clock bands at 1256 CSS pixels, keyboard return at 390, all seven Barroso values and a warning that named 12 January. The retest on 7654 checked the exact retained period, keyboard activation, preset coverage and the participant table in dark mode. No browser warnings or errors were seen in those sessions.

## Restart and cleanup

The branch is `dev` at `fc05fb4df333ef46375057cb028217c6801490b5` plus local showcase files. Each frozen directory contains 131 matching runtime inputs. Check the footer for the exact ID. Run from a frozen directory with the matching library and an unused port. Stop with Ctrl+C. Temporary folders can expire. From the project root, the freeze command above checks the current source, which now follows Slice 4. Use the preserved directory for Slice 3. Confirm the ID before using it as a comparison.

```sh
cd /private/tmp/m12-timing-12a88acbbad1
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/metrics-cards/app.R 7662
```

Use the same command with the build directory and port from each row. This is a local, loopback-only Shiny app. Each active session has one dedicated worker. The programmer owns process cleanup.

| Build | Port | PID | Purpose and status |
| --- | --- | --- | --- |
| `m12-timing-de9faf60722b` | 7653 | 26533 | Initial browser check. Workers 26586 and 26615, server and listener released after verification. |
| `m12-timing-c2ad19dfda33` | 7654 | 26982 | First independent review. Verified command, directory and port. Server, listener and workers 27115, 27289 and 27566 released. |
| `m12-timing-79719f83a7ed` | 7655 | 27999 | Focused review passed. Verified command, directory and port. Programmer worker 28077 and review workers 28355, 28695 and 28716 exited. Owner trial worker 29085 opened on S002 with Calculation 1 in 1.84 s. The owner worker, server and listener were released. |
| `m12-timing-8720cd37d7b6` | 7656 | 31070 | One-person Overall revision. Verified command, directory and port. Programmer workers 31258 and 31287 and independent review workers 31468, 31739 and 31771 exited. Review passed. Owner trial worker 31997 opened on S002 with Darkest 10 h and Barroso bright threshold, Calculation 1 in 2.08 s. The owner worker, server and listener were released. |
| `m12-timing-02f072048e0a` | 7657 | 33858 | Programmer focus, fold and selective calculation tests. Workers 34021 and 34072 exited. Server stopped after identity check. Verified port release. |
| `m12-timing-cabbaa5360e3` | 7658 | 34425 | Focused comparison and Overall revision with a return link on selected cards and shared reasons on unavailable columns. Verified command, directory and port. Programmer workers 34483 and 34536 and independent review workers 34656, 35151 and 35188 exited. Review passed. Owner trial worker 35430 opened the six-card example on All participants in 2.26 s. The owner worker, server and listener were released. |
| `m12-timing-cb9c1ceb19b1` | 7659 | 36710 | Initial five-tab and seconds display check. Workers 36801 and 36843 exited. Server and port released after verification. |
| `m12-timing-5006ed2c9600` | 7660 | 37221 | Six long labels and original rounding. Layout check only, no calculation. The test tab closed and its worker exited. After checking the replacement on 7661, the server stopped and port release was verified. |
| `m12-timing-825dec417d03` | 7661 | 37679 | Six short labels, category defaults, Focus alignment and weighting check. Programmer workers 37880, 37939 and 37958 exited. Independent review passed. Workers 38177, 38840 and 38862 exited. The owner trial and its worker 39208 opened with six cards and All participants in 2.32 s. A second session used worker 39518 for the partial days. After both workers exited, the programmer verified ownership, stopped the idle server and confirmed release of port 7661. |
| `m12-timing-12a88acbbad1` | 7662 | 40127 | Single-line tile labels, aligned comparison tables and simplified card navigation. Programmer worker 40175 and independent review worker 40362 exited. Review passed. The owner trial uses worker 41331. It calculated all six cards in 2.29 s. The trial tab and worker, server and listener were released at closeout. |

Johannes asked to keep only the newest trial available. The servers on 7655, 7656 and 7658 were identified by PID, directory and port and stopped after their sessions closed. The three workers had already exited. Verified that all three ports were free. The previous handoff left only 7661 open. Port 7662 superseded it for the layout review.

The latest worker test used PID 37801 with worker 37816. The synchronous checks used PIDs 37525 and 37789. The preceding test on 7660 used PID 37272 with worker 37287. All tests finished without HTTP listeners.

Worker-only checks during this revision used PIDs 32491, 33176, 33761 and 34336 with workers 32537, 33232, 33824 and 34372 respectively. Synchronous timing checks used 33424, 33905 and 34254. All exited without a Shiny listener.

On 7656 the worker-only test used PID 31132 with worker 31188. The synchronous checks used PIDs 30744, 31116 and 31646. All exited without a listener. The final timing check compared all clock summaries for all ten participants across the timing and typical presets. Each table page displayed the one-person summary only for daily groups. Both active owner tabs were still connected at handoff.

The worker-only tests ran as PID 27024 with worker 27041 and PID 28369 with worker 28384. Both pairs exited without listeners. The timing server tests used PIDs 27064, 27442, 27725, 28036 and 28410 in synchronous mode without listeners. All five focused R scripts passed on the handoff build. The [independent review](review-slice-3.md) belongs to thread `01a24fa6-8e86-7933-b4cc-cd0b201a762a` on the local host.
## Owner closeout

Johannes accepted `m12-timing-12a88acbbad1` on 14 December 2026 after the [independent review](review-slice-3.md#14-december-2026--shelf-clocks-and-keyboard-navigation-on-7662). The timing, scalar, large, partial and worker scripts passed on the accepted code before the Slice 4 changes. The worker check in the sandbox fell back to synchronous execution and stopped at its background assertion. The local rerun used PID 42243 and dedicated worker 42258 and passed. Both exited. After closing the accepted tab, the programmer verified the launch command, PID and working directory, stopped the server and confirmed that port 7662 and worker 41331 were released. Keep R10 and R11 for the final workflow pass. This approval covers the standalone timing and coverage slice.
