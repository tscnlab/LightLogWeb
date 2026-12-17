# Milestone 12 · Slice 2 · Single values and comparisons

**Weighting daily results · 14 December 2026.** [10 people with partial days](http://127.0.0.1:7652/?sample=partial-days) · [10 people × 6 complete days](http://127.0.0.1:7652/?sample=six-days) · [4 people × 48 h](http://127.0.0.1:7652/) · [Restart](#launch-and-cleanup) · `m12-scalar-937f29e465d9` · `dev` at `fc05fb4df333ef46375057cb028217c6801490b5` plus local showcase files. All 131 runtime input hashes matched `/private/tmp/m12-scalar-937f29e465d9`. The matching ID appears in the footer. Independent reviewer `01a24fa6-8e86-7933-b4cc-cd0b201a762a` on the local host follows the [review contract](../metrics-vision/review-contract.md). See the [independent review log](review-slice-2.md). Johannes accepted this build on 14 December 2026 and authorized Slice 3. All Slice 2 servers are closed.

Johannes selected the [card alternative](freeze.md). The immediate question is how much time people spent in different light ranges. The three starting cards compare two thresholds with a level that requires 13 hours of data. One click calculates the cards. Changing a card leaves the saved results, names and chart axes attached to the original calculation. Changing the view never runs LightLogR again.

## What to try

**Compare partial days.** In the [80% example](http://127.0.0.1:7652/?sample=partial-days), calculate the three defaults. Expand S002 and switch **Overall mean** from **Equal per person** to **Equal per daily result**. Toggle **Use complete days only for means**. Compare Overall and S002 and inspect the same six dates. Expand S005 for a one-minute difference at the cutoff. In Scatterplot toggle **Show complete days only** independently.

**Start with ten people.** Calculate the three defaults in the [complete six-day example](http://127.0.0.1:7652/?sample=six-days). Open **S002** with the pointer, Enter or Space. Read the six dates, including the zero level with its explanation on 10 January. Switch to **Scatterplot** to compare all 60 participant-days and try **Show regression line**. Use **Show results for** to isolate one person's six dates. Choose **Try 4 people × 48 h** to open the shorter example in a separate tab for the following checks.

1. **Compare three numbers.** Calculate, select IZTECH_S002, and read 8 January 2025. Use **Add a metric** below the last card. In the picker choose **Time by light level**. Open **Settings** and set **Comparison** to **Between**. Leave 250 and 1,000 lx. Calculate again. Compare the range with the first two columns. Try **At or below** with 1 lx. Open **Settings**, give the result your own name, then clear the field to recover the automatic name.
2. **Compare pictures.** Show all participants. Use **Distribution** to see dots by person or a histogram. Choose **Scatterplot** and select TAT250 and TAT1000. Click a point or open **Values and omissions**. Try the 13 h level on one axis. The two half-days per person do not contain 13 hours. The four remaining observations are complete days. Change the target to 6 h and calculate again. A saved plot keeps the original target until then.
3. **Try different groups.** In Prepare, group the four recordings by Participant and apply. Leave one duration at **Default · add date**, change a second card to **Applied groups (strict)** and a third to **Pool everything**. Calculate. These give 12 dates, four participant results and one pooled result. A scatterplot explains an incompatible pairing. Try pooling a crossing count, or remove one required input from **Melanopic DER**. Other valid results survive. Apply an 80% minimum in Dashboard to exclude the cut dates.
4. **Try a mean time.** Use the original daily grouping and melanopic EDI. Add **First, mean or last time**. In **Settings**, choose **Mean** under **Time to report**. The title and automatic name change immediately. At 250 lx on 8 January, S002 gives 12:47:27. Change **Comparison** to **Between**. The two limits stay on the closed card. The old result stays labelled 250 lx until Calculate produces 13:57:55 for 250 to under 1,000 lx.

The top tiles and the full-width **Add a metric** button both append at the bottom. Add a timing card from the top, another from the picker and a duration card from the top. Check that the cards run from M1 to M6. Remove M4. M5 and M6 keep their numbers, and the next card is M7. For an empty start, remove all cards, then open **Add a metric**. The most recent successful results remain available during invalid drafts and failed requests.

## What is calculated

The [registry](registry.R) is version `m12.2.2`. It assigns each card to a [Hartmeyer and Andersen category](README.md#six-ways-to-look-for-a-metric) and declares the input, units, supported settings, output, minimum sample size, cadence and grouping requirements. The [calculation](calculation.R) passes eligible readings to public LightLogR 0.10.3 functions. [Settings](cards.R), [background work](tasks.R), [result tables and R examples](results.R) and [chart views](charts.R) live separately.

| Card | Settings and interpretation |
| --- | --- |
| Time by light level | At or above (`TAT250`), at or below (`TBT1`), or a range such as `Time 250–<1000 lx`. Lower inclusive and upper exclusive. Count observed one-minute epochs. |
| Level for duration | Highest level reached or lowest ceiling met for a total of 1 to 24 whole hours. Separate minutes count. A zero level differs from too little time to meet the target. |
| First, mean or last time | First, mean or last matching timestamp with the same three comparisons. Local clock axes show time of day. Exact dates and times remain in the details. No match gives no timestamp. |
| Threshold crossings, light dose, disparity index | Require one chronological series with consecutive usable minutes. The index compares successive log levels with the package's one-lux offset. |
| Recorded time | Sum the eligible durations measured by `LightLogR::durations()` per recording. Confirm a dominant one-minute step. The recorded-time card shows time used after exclusions. The coverage column still describes the original recorded span. |
| Melanopic DER | The two role-specific inputs stay separate from the shared measurement. The example uses the median of defined same-minute MEDI/LIGHT ratios. The [CIE definition and zero rule](README.md#why-mder-has-two-fields) apply to individual ratios. This is the one card that uses ordinary R arithmetic. |

All eight cards use daily defaults. The default adds local date only when missing. The registry can retain longer periods for future rhythm metrics. Strict grouping follows the applied keys without change. Pooling combines eligible observations across people for duration, recorded time, level and MDER. Totals use person-minutes or person-hours. Each defined MDER minute contributes once. The display filter cannot change pool membership. Timing, crossings, dose and disparity need one timeline here, so pooling multiple recordings leaves those values unavailable with an explanation.

The plots draw calculated groups with equal visual weight. A participant can supply multiple dates. The two axes match by resolved grouping, participant and date membership, then require identical included dates. A group with no finite value on either axis cannot supply a point. The count, table and notes identify omissions. Complete and partial windows use different colours and point shapes. The chart checkbox hides partial days in the plot only. The table and plots share stable instance IDs even for repeated or renamed metrics.

## Evidence and reproduction

[Didikoglu et al. (2025), IZTECH v1.0.1](https://doi.org/10.5281/zenodo.16568109), CC BY 4.0. The [local fixture record](../fixtures/README.md#iztech-light-glasses-snapshot) and [exact cut dates and SHA-256](freeze.md#reproduce-the-checks) apply. The source is `dev/fixtures/melidos-iztech-light-glasses-1minute.rds`. R independently selected S001 through S004 by clock time, verified 2,880 consecutive minutes each, no implicit readings, two valid lux channels on all 11,520 rows and an empty auxiliary channel. Excerpts run noon to noon for 48 hours in Europe/Istanbul. The 50% demonstration rule admits both half-days. The usual 80% minimum excludes them.

Run at the project root in R 4.6.1 with LightLogR 0.10.3, shiny 1.15.0, bslib 0.11.0, mirai 2.7.2, dplyr 1.2.1, lubridate 1.9.5 and ggplot2 4.0.3.

```sh
Rscript --vanilla dev/metrics-cards/verify-scalar.R
Rscript --vanilla dev/metrics-cards/verify-large.R
Rscript --vanilla dev/metrics-cards/verify-partial.R
Rscript --vanilla dev/metrics-cards/verify-worker.R
Rscript --vanilla dev/metrics-cards/freeze.R
```

The scalar checks include [the original parity suite](verify.R), both measurements, daily and participant groups at both coverage rules, mixed and pooled groups, every comparison, direct calls and execution of displayed R examples. Additional tests cover exact boundaries, duplicate names, missing inputs, masks, units, irregular timestamps, empty preparation, warning and error isolation, zero and no-match cases, shuffled rows, differing dates, histogram counts and chart pairs. The separate worker test uses a real background session. It checks a double click, edits during calculation, a changed Dashboard rule, a replaced preparation, a retry, appended cards and three grouping modes.

| S002 · 8 January 2025 · melanopic EDI | Verified in R |
| --- | --- |
| At least 250 lx, at least 1,000 lx and 250 to under 1,000 lx | 44, 32 and 12 minutes |
| At most 1 lx and 1 to under 10 lx | 573 and 106 minutes. Both thresholds include exactly 1 lx. |
| Highest level for 13 h total and lowest ceiling for 6 h total | 6.84 lx and 0 lx |
| First, mean and last at or above 250 lx | 11:13, 12:47:27 and 17:39 local time |
| Crossings, dose, disparity and time used | 16 crossings, about 2,773 lx·h, 0.188 and 1,440 min |
| MDER | 0.651 from 931 minute ratios. Zero photopic illuminance left 509 ratios undefined. |

On `m12-scalar-4481d72436da`, the first three-card R calculation took 0.262 s and a changed target took 0.178 s. Eight configurations took 0.570 s, twelve took 0.557 s. These are individual measurements, excluding startup. In the in-app browser the three defaults took 0.43 s in the app and about 0.68 s from click to completion. Adding the range took 0.24 s and about 0.48 s respectively. A one-card retry took 0.18 s. The programmer checked the saved result views at 320 × 700 and the populated table at 1054 × 1089. The dedicated worker was separate from the Shiny server and exited after closing the test tab.

### Scatterplot revision

During independent review the second axis selection sometimes reverted on a quick change. The programmer reproduced this by choosing TAT1000 for X and immediately choosing the 13 h level for Y. The first implementation refreshed Y after each X change. A late response could replace the newer Y choice. Only `charts.R` changed between the frozen copies. Both selectors now refresh only on a completed calculation. Picking the same card on both axes shows a correction and no chart. A Shiny test records outgoing selector updates. The R suite also checks 90 ordered pairs, including no match, a missing channel, an unassigned MDER input and a measured zero.

On `m12-scalar-b22438bf5629` both R suites passed. Three cards took 0.269 s and 0.189 s, eight took 0.575 s. The in-app browser reported 0.41 s and 0.23 s for three defaults and a 6 h repeat, about 0.69 and 0.49 s to visible completion excluding startup. The rapid X and Y choices matched the plot. Assigning the same card to both axes cleared it and a valid choice recovered. Swapping axes and changing 13 to 6 h kept the card IDs and changed the plot from four to twelve eligible pairs. The histogram showed four complete days when filtered. No browser errors or warnings appeared.

### Picker and count axis revision

Independent review closed **M12-UX-R07** on port 7639. Two other findings led to `m12-scalar-8fa3c404218c`. The calculation, grouping, source and settings did not change.

- **M12-UX-R08.** The lower Add button could move offscreen as it regained focus, skipping the newly inserted card on Tab. The picker now uses native links to a focusable insertion point. Enter focuses the appended card and the next Tab reaches its first control. Escape returns to the opener. The programmer checked this at 1054 × 1089 and 320 × 700 with repeated additions, removal and a new calculation. No custom JavaScript was added.
- **M12-UX-R09.** Filtering automatically suggested ticks to exact integers sometimes left only zero. The histogram now uses integer ticks including the largest stacked count. One observation shows a count of 1 and a corrected caption. The initial TAT250 histogram shows a maximum of 9. Both are covered by R checks using the built graph, plus in-app inspection of the phone and desktop views.

Both R suites passed on this revision. The three-card calculations took 0.284 s initially and 0.188 s after changing the target. Eight configurations took 0.593 s and twelve took 0.572 s. Six cards in the in-app browser took 0.58 s initially and 0.36 s on repeat, approximately 0.92 and 0.64 s from click to the completion message. No browser errors or warnings appeared.

### Timing and card settings refinement

On `m12-scalar-2afc7ef4e624`, the comparison for duration, level and timing is in Settings. The timing choice is there too. The title describes the draft even when Settings is closed. A custom result name stays fixed. Calculated headings, chart labels and values change only on Calculate.

The timing card selects `$first`, `$mean` or `$last` from the same `LightLogR::timing_above_threshold()` call. MLiT averages the dated timestamps of every qualifying measurement in the group, rounded to the nearest second. An average can fall between readings or in a gap. The package gives 23:59:30 for 23:59 and the following midnight. On a multi-day recording it averages positions along the timeline. The result includes the date. A daily clock comparison should use daily grouping. No matches, a coverage exclusion and an unsafe pool remain distinct.

The R tests checked both lux inputs, all three comparisons, daily and strict grouping, 50% and 80% coverage, one-person and mixed pools, no matches, midnight, the R example and the plotted seconds. The background test also exercised card titles, custom and automatic names, saved results and removal. On S002 at or above 250 lx, MLiT was 12:47:27 for 8 January and 8 January 06:31:12 over the full 48-hour excerpt at 50%. At or below 1 lx on 8 January the result was 04:51:24. Between 250 and 1,000 lx it was 13:57:55. For a prepared group with the two columns below, the corresponding public calls are

```r
LightLogR::timing_above_threshold(x$MEDI, x$Datetime, "above", 250)$mean
LightLogR::timing_above_threshold(x$MEDI, x$Datetime, "below", 1)$mean
LightLogR::timing_above_threshold(x$MEDI, x$Datetime, "above", c(250, 1000))$mean
```

The first and repeated three-card R runs took 0.260 and 0.169 s. Eight configurations took 0.550 s and twelve took 0.504 s. The programmer’s browser check with four cards including MLiT reported 0.41 s and 0.23 s. Editing the comparison changed the title while preserving the previously calculated MLiT250. No browser warnings or errors appeared.

### Card order and scatterplot refinement

On 14 December, `m12-scalar-ff7e5582e132` changed the card controls, layout, help, results labels and charts. The fixture, registry, grouping, calculations and worker files are identical to the reviewed timing build. Both Add routes use the same insertion point and keyboard order. Tab enters the added card. The lower button spans the list. The table and plots explain that a partial date has under 24 hours recorded on these local dates. The Dashboard cutoff determines eligibility independently. Invalid cadence or duplicate timestamps still require correction.

The coverage check in [verify-scalar.R](verify-scalar.R) held the four full and eight partial dates constant when the minimum went from 50% to 80%. All eight half-days then changed from observed-only duration to excluded. In separate in-memory checks, a zero reading kept the middle date complete, masking a single minute left 1,439 measured minutes and a partial date that still qualified, and moving one timestamp off the one-minute grid made the affected result unavailable. This fixture has 24-hour days throughout. Other calendars and cadences need their own expected recording grid.

**Scatterplot** shows the descriptive Pearson correlation and R² for the currently visible matching pairs. **Show regression line** draws the fitted Y values across the observed range of X. These summaries use the original unrounded values, with one contribution per pair even when plotted symbols coincide. Changing axes, person or complete-day filter updates the description without recalculating metrics. Several days can come from the same person, and duration can depend on recorded time. No inference about independent subjects is intended. This showcase requires three pairs and variation on both axes to avoid a trivial two-point line or undefined correlation. Local clock axes wrap at midnight, so they retain the points and omit the linear statistics.

For example, after sourcing `dev/metrics-cards/verify.R`, reproduce the first two duration cards in R. Repeat with the last argument set to `TRUE` for complete days.

```r
pairs <- chart_model(baseline, "all", "M1", "M2", full = FALSE)$points
stats::cor(pairs$x, pairs$y, method = "pearson")
fit <- stats::lm(y ~ x, data = pairs)
summary(fit)$r.squared
stats::predict(fit, data.frame(x = range(pairs$x)))
```

The scalar and background suites passed. In R and in the browser, TAT250 versus TAT1000 gave r = 0.932 and R² = 0.869 with all 12 pairs, and r = 0.923 and R² = 0.852 with four full days. R also checked swapped axes, missing pairs, repeated coordinates, a negative association, a perfect fit, one or two observations, constant values, clock times, filters, plot layers and recovery. The three-card calculation took 0.309 s initially and 0.216 s on repeat in R. In the browser, three cards took 0.47 s and six took 0.42 s. Pointer and keyboard checks covered alternating both routes, repeated types, removed cards, preserved results, point details with the line enabled, and a narrow layout. No browser warnings or errors appeared.

**M12-UX-R10 remains nonblocking.** On a phone, pressing Tab immediately after Enter can skip the threshold before the card appears. Wait for the card or use Shift+Tab to return. Two headings on a long phone list were clipped once, then visible on replay. Recheck rapid insertion and focus under slower response during the mandatory final workflow review.

### Six-day example and scatterplot legend

The [larger example](http://127.0.0.1:7652/?sample=six-days) takes the first ten IDs in the same pinned IZTECH file with exactly six complete local days in one recording. The dates differ among people. [The R check](verify-large.R) independently selected S002, S003, S005, S006, S007, S008, S010, S011, S012 and S013. It verified 8,640 consecutive one-minute observations per person, 86,400 in total, 1,440 per local date, finite nonnegative melanopic EDI and photopic illuminance in lux, no implicit rows and an empty auxiliary channel. The sample illustrates layout and repeated observations. Selecting on completeness limits interpretation beyond this example.

**Reading the table.** When a daily table has multiple people and more than 12 participant-days, show a mean per person and an overall mean. Use unrounded daily values for each metric independently. Measured zeros count. Each available day contributes equally within a person. By default each person with at least one result contributes equally to Overall. Choosing **Equal per daily result** gives each contributing daily value the same weight. Missing results reduce the displayed counts. For clock times, count the days with a time and show the actual timestamps on expansion. A daily MDER result is a median of minute ratios, so the participant mean averages those daily medians. Expand a person for individual results, usable time, reasons and diagnostics. The bars retain the common daily scale. Selecting a single person shows their dates directly. Strict participant results and pooled measurements keep their original interpretation.

**R checks.** All 180 default daily values matched standalone LightLogR 0.10.3 calls without warnings. The participant means, equally weighted overall means and displayed R example matched the reference data. In a separate in-memory check, six zero days for one person and a single value of 10 for another gave an overall mean of 5. Eight people without results did not enter the mean. The check also covers clock times, warnings, a partial date, a one-person preparation and empty data.

| Daily means | TAT250 | TAT1000 | Highest level for 13 h total |
| --- | ---: | ---: | ---: |
| Overall, ten people | 149.5 min | 41 min | 16.7 lx |
| S002, six days | 52.8 min | 20.7 min | 6.48 lx |

**Scatterplot.** Both charts use the original daily results. For 60 daily pairs, TAT250 versus TAT1000 gave Pearson r = 0.428 and R² = 0.183. With Level 13 h on Y the values were 0.429 and 0.184. Independent R checks used `stats::cor()` and `summary(stats::lm(...))$r.squared`. These descriptive comparisons include six observations per person. The fit statistics sit to the right of the legend symbols below the plot, or on their own centred line on a phone. At 1256 CSS pixels the statistics stayed at the same position in the four-person example after filtering and changing Y to Level 13 h. The programmer checked keyboard expansion, per-person filtering, recalculation and the narrow table and legend at 350 CSS pixels. No browser errors or warnings were recorded.

**One-minute MDER detail.** The 7644 review accepted the grouped table and legend at 1256 × 1000 and 390 × 844. A separate mixed-measurement test then exposed a Shiny warning for a single list of 1,440 hours. During testing on 7645, a late update to the hour choices could replace a rapid selection. On 7646 the six-day route has two independent lists of 60 person-dates and 24 hours. Every date in this example has all 24 hours. The shorter route keeps only the specific recorded date and hour combinations, including its half-days. The change is confined to the optional MDER detail in `results.R`, `app.R` and `cards.css`.

The larger R check verifies every recorded hour and the first and last half-days, tests missing inputs alongside successful means, and checks a pooled duration and a mean of daily MDER medians. On 7646 the programmer changed from S013 on 27 April at 23:00 to S002 on 8 January at 01:00 in quick succession and verified the selected time and minute table. The short example showed S002's 11:59 on 9 January and switched to 01:00 on 8 January. No browser errors or warnings appeared.

The in-app background task on 7646 reported 1.27 s and 0.97 s for the first and repeated three-card requests on the larger sample. Adding MDER took 1.69 s. The same four cards on the shorter sample took 0.62 s. These times exclude rendering. Assembling the larger three-card table separately took about 0.51 s in R.

**Accepted for owner trial.** The [independent review of the grouped results and legend](review-slice-2.md#14-december-2026--daily-summaries-and-scatterplot-legend-on-7644) and [follow-up on the minute controls](review-slice-2.md#14-december-2026--one-minute-mder-controls-on-7646) found no blockers. **M12-UX-R11** joins R10 for the final workflow pass. At phone width the minute table scrolls sideways. Reading the full MDER ratio can move the corresponding time out of view. The reviewer verified keyboard access with Tab and Right Arrow.

### Partial days at 80%

For `?sample=partial-days` the [fixture selection](../metrics-vision/fixture.R) takes shorter excerpts at the beginning and end of three complete IZTECH recordings. These six illustrative cuts leave 84,623 original one-minute records. The other seven recordings and the source file are unchanged. Each window uses local Istanbul time, including the first minute and ending just before the stated end time. The saved source details and runnable R examples retain the selected windows.

| Person | Local date in 2025 | Window | Recorded | Coverage | TAT250 at 80% minimum |
| --- | --- | --- | --- | ---: | ---: |
| S002 | 7 Jan | 06:00 to midnight | 18 h | 75% | Excluded |
| S002 | 12 Jan | 00:00 to 20:00 | 20 h | 83.3% | 18 min |
| S003 | 7 Jan | 02:00 to midnight | 22 h | 91.7% | 27 min |
| S003 | 12 Jan | 00:00 to 16:00 | 16 h | 66.7% | Excluded |
| S005 | 21 Jan | 04:48 to midnight | 19 h 12 min | 80% | 124 min |
| S005 | 26 Jan | 00:00 to 19:11 | 19 h 11 min | 79.9% | Excluded |

[The R test](verify-partial.R) selects minutes independently by index, checks the coverage decisions against 1,152 minutes and compares all three defaults with public LightLogR 0.10.3 calls. At 80%, 54 complete and three partial days contribute. The three excluded dates stay visible. A partial day that qualifies contributes its observed value once to the participant mean. By default each participant contributes equally overall. Overall means are 149.1 min, 41.5 min and 16.7 lx. The checks include generated daily and pooled R examples, a separate 50% and 100% run, and the 57 versus 54 scatterplot pairs. The chart filter affects the chart alone.

The programmer verified that changing Dashboard from 80% to 100% preserves the old result labels until Calculate and then excludes all six cut dates. MDER minute details show the actual window for an unrecorded hour. S005 on 21 January has only 12 readings in the 04:00 hour. The first and repeated three-card R calculations took 0.86 and 0.76 s. The background tasks took 1.26 s for three cards, 1.66 s including MDER and 1.54 s after changing coverage, excluding rendering. Both earlier routes retained their 50% defaults.

The [independent review](review-slice-2.md#14-december-2026--partial-days-at-80-on-7647) confirmed the table and cutoff at 1256 × 1000 and 390 × 844. **M12-UX-R12** prompted a clearer chart caption. On 7648 it separates partial days hidden by the chart filter from unavailable observations. The only other change is punctuation in the MDER no-recording message. The focused R test passed again, including checks for a single hidden date and for all three hidden dates. The first and repeated calculations took 0.92 and 0.77 s in R.

The [independent recheck](review-slice-2.md#14-december-2026--r12-recheck-on-7648) closed R12 on 7648, including both viewport sizes and the accessible chart description. The trial opened with the defaults calculated in 1.15 s and S002 expanded.

### Complete days only for means

On the [partial-day example](http://127.0.0.1:7652/?sample=partial-days), **Table → Use complete days only for means** changes participant and overall means immediately. The option starts off and appears only if a grouped numeric mean has an eligible partial day. It retains its state through a change of view, participant selection and subsequent calculations in the same session. A band across the full width of the table separates Overall from the expandable participant rows.

The 80% Dashboard rule admits three of the six partial dates. The table can leave those three out of the means while retaining their observed results. Expand S002 to see 18 min on 12 January marked **Left out of means**. The excluded 7 January still has its original coverage reason. A complete day here has 1,440 usable minutes. These comparisons use the default equal weight per person. A participant with no remaining result drops out of that metric’s overall mean. Daily values, warnings, clock match counts, R examples, tidy results and chart filters stay unchanged.

| Default melanopic EDI cards | Days used | TAT250 | TAT1000 | Level 13 h |
| --- | ---: | ---: | ---: | ---: |
| Overall, eligible days | 57/60 | 149.1 min | 41.5 min | 16.7 lx |
| Overall, complete days only | 54/60 | 149.7 min | 41.7 min | 16.9 lx |
| S002, eligible days | 5/6 | 57.8 min | 20.8 min | 5.9 lx |
| S002, complete days only | 4/6 | 67.8 min | 25.8 min | 7.38 lx |

The [partial-day checks](verify-partial.R) compare each person and Overall against independently grouped LightLogR calls. They also cover missing contributors, measured zero, clock counts, MDER, pooled results, changing coverage and the original saved values. The large and scalar checks also passed on `m12-scalar-a22dcef3f4ae`. Two consecutive calculations on the partial-day example took 0.80 and 0.74 s in R and 1.18 and 0.93 s in the background task, excluding rendering. The programmer checked light and dark themes, the stacked phone layout, keyboard focus, opening dates, a single participant, repeat calculation and both chart filter states. Toggling the means kept the open dates and calculation number. The browser reported no warnings or errors.

The [independent review](review-slice-2.md#14-december-2026--complete-days-in-table-means-on-7650) accepted the revision for Johannes to try. It confirmed the band at 1256 × 1000 and 390 × 844, keyboard toggling with S002 open, both day counts, the retained 18 min on 12 January and independent chart filtering. The owner trial opened on Calculation 1 with S002 expanded, the table checkbox off and a 1.24 s calculation time.

### Weighting daily results

The [80% example](http://127.0.0.1:7652/?sample=partial-days) offers two choices under **Overall mean**. **Equal per person** averages the available participant means. **Equal per daily result** averages every available daily metric value. For each card the [table](results.R) uses [Summary’s weighted mean](../../R/summary-data.R) with each person’s count of usable results as the weight on their unrounded mean. The complete-day option determines which numeric results can contribute before either average. Zeros count. A missing value affects only its own card. Daily MDER results are medians, so a recorded minute supplies no extra weight to that day. Clock columns remain counts of dates with matches.

| Weight in Overall | Days used | TAT250 | TAT1000 | Level 13 h |
| --- | ---: | ---: | ---: | ---: |
| Equal per person | 57/60 | 149.1 min | 41.5 min | 16.7 lx |
| Equal per daily result | 57/60 | 153.5 min | 42.2 min | 17.1 lx |
| Equal per person, complete days only | 54/60 | 149.7 min | 41.7 min | 16.9 lx |
| Equal per daily result, complete days only | 54/60 | 158.9 min | 43.1 min | 17.6 lx |

The checkbox sits beside the view selector when space allows. On narrow screens it wraps below. The coverage line counts complete days and reports how many partial days met the saved minimum or fell below it. **How it works** explains the deliberate example cuts and duration scale. In the default partial-day calculation the full track represents 485 min, the TAT250 result for S011 on 17 April 2025. S002’s TAT1000 bar represents the mean of 32, 37, 33, 1 and 1 min on 8–12 January, or 20.8 min. The scale stays fixed across weighting choices, filters and expanded days.

On `m12-scalar-937f29e465d9`, [verify-partial.R](verify-partial.R) checked both Overall methods against direct LightLogR daily results, including the complete-day subset. The tests cover missing values on one card, a participant with only partial results, measured zeros, MDER and the 50%, 80% and 100% rules. [verify-large.R](verify-large.R) confirmed agreement with equal counts and different weights for a six-day versus one-day test. [verify-scalar.R](verify-scalar.R) passed. The first and repeated partial-day calculations took 0.78 and 0.67 s in R, and 1.21 and 0.98 s in the background task, excluding rendering.

The programmer checked keyboard operation, light desktop and dark narrow layouts, checkbox centring, all four means, participant selection, repeat calculation and both plots. Changing the weight left S002 open. The display kept the same calculation number and participant values. No browser warnings or errors were logged.

The [independent review](review-slice-2.md#14-december-2026--overall-weighting-and-coverage-wording-on-7652) accepted the revision for Johannes to try with no new findings. It verified all four combinations, keyboard operation and the chart filter. At 1256 and 1054 px the checkbox aligned with the view buttons. At 390 and 320 px it wrapped below. The owner trial opened at 80% with the default weight per person, S002 expanded and a 1.23 s calculation time.

#### Weekday and weekend preview for Slice 5

This is a numerical preview of **Weekday/weekend → Participant → Local date**. Slice 5 will connect additional grouping levels to Group. The proposal keeps Overall at the top. Open Weekday or Weekend for participant means, then a person for their individual dates. With Participant first, the same dates would sit under each person’s Weekday and Weekend rows. Each row gives the mean minutes per day at or above 250 lx melanopic EDI and how many dates contributed. Overall uses each person’s mean over all their contributing dates. The two day types can have different numbers of dates per person.

| Row | Eligible at 80% | Complete days only |
| --- | ---: | ---: |
| **Overall** | **149.1 min · 57/60** | **149.7 min · 54/60** |
| Weekday | 160.0 min · 39/40 | 160.6 min · 37/40 |
| Weekend | 120.8 min · 18/20 | 125.0 min · 17/20 |
| Weekend → S002 | 59.5 min · 2/2 | 101 min · 1/2 |
| Weekend → S002 → Sat 11 Jan | 101 min | 101 min |
| Weekend → S002 → Sun 12 Jan | 18 min | 18 min · left out of means |

Run this in R at the project root for the preview. The dates use Europe/Istanbul. For these fixed 24-hour days the 100% filter identifies the complete subset of already calculated results. Both day types have ten contributing people in either view.

```r
source("dev/metrics-cards/verify-partial.R")
dates <- days |>
  left_join(direct, by = c("Id", "day")) |>
  mutate(type = if_else(as.integer(format(day, "%u")) >= 6, "Weekend", "Weekday"))
print(count(dates, type))
for (cutoff in c(80, 100)) {
  by_person <- dates |>
    filter(coverage >= cutoff) |>
    summarise(used = n(), tat = mean(M1), .by = c(type, Id))
  print(by_person |>
    summarise(people = n(), used = sum(used), TAT250 = round(mean(tat), 1), .by = type) |> as.data.frame())
  print(filter(by_person, Id == "IZTECH_S002"))
}
print(filter(dates, Id == "IZTECH_S002", type == "Weekend"))
```

## Boundaries

**For integration.** The current grouping covers participants and their dates. Revisit additional group levels, the two weighting choices within each branch and long lists of participants in Slice 5 with Summary’s grouping conventions.

This is a development showcase. The limited Prepare, Group and Dashboard routes use the pinned local fixture. Summary and Visualize are labelled context previews. See the [version audit](../metrics-vision/inventory.md) and the [six slices and acceptance checks](../metrics-vision/README.md#six-proposed-slices). The remaining timing, windows and rhythms, coverage edge cases and typical preset belong to Slice 3. Episodes and series need separate displays in Slice 4. Integration is Slice 5. The mandatory final styling and workflow review follows feature and integration acceptance in Slice 6. Projects and exports remain in Milestone 13. Cross-device alignment and spectral modelling remain in Milestone 16.

## Launch and cleanup

The project root now tracks Slice 3. Use the frozen command below for another Slice 2 trial. Open [the partial-day example](http://127.0.0.1:7652/?sample=partial-days) once the server is listening. Check the footer for `m12-scalar-937f29e465d9`. Stop it with Ctrl+C after the trial.

For the frozen copy, use a free port and the matching project library. Temporary directories can expire. The freeze script verifies an existing copy or makes a fresh copy of current inputs. Confirm its ID before relying on a recreated build.

```sh
cd /private/tmp/m12-scalar-937f29e465d9
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/metrics-cards/app.R 7652
```

On 14 December 2026 the freeze script recreated the expired temporary copy `m12-scalar-2afc7ef4e624` with all 131 inputs matching. The same frozen command with that ID and port 7642 started PID 22581 for Johannes’s trial. Its connected owner session was preserved during the revision.

Using the same command with `m12-scalar-ff7e5582e132` and port 7643 started PID 60209 on 14 December for testing and independent review. The command, working directory and loopback listener were verified for both builds. The separate background test ran as PID 60335 with worker 60351 after the sandbox prevented a worker start for PID 59799. These tests ended without a web listener. The programmer’s browser used worker 61153 and the test tab was closed.

The reviewer released 7643 for the owner trial. The browser test and review workers 61153, 62474, 67246, 67573, 67850, 68678 and 69406 exited. The earlier 7642 owner tab disconnected after handover. The programmer verified ownership and closed that server. PID 22581, worker 23017 and listener 7642 were released.

For the following 14 December runs, use each frozen directory and port with the command above. The programmer verified the process, directory and loopback listener for each launch. The worker-only tests ran as PID 85701 with worker 85716 and PID 90298 with worker 90322. Both pairs exited without a listener.

| Build on 14 December | PID | Port | Purpose and status |
| --- | --- | --- | --- |
| `m12-scalar-3b49729cd5c8` | 86311 | 7644 | Daily summaries and scatterplot review. Programmer workers 86546 and 86968 and review workers 90241 and 91713 exited. Both review tabs closed. Server and port released. |
| `m12-scalar-54c870f5c021` | 92274 | 7645 | Two-stage hour picker test. Server and workers 92399 and 92457 exited. Port released. |
| `m12-scalar-a6bd2fb31575` | 93856 | 7646 | Independent date and hour controls, larger and smaller examples. The programmer verified that test workers 94327 and 94996 and review workers 94581 and 95317 exited. Johannes’s trial opened on the six-day table with worker 96366. The existing 7643 owner session with worker 73386 stayed connected. |
| `m12-scalar-641c12ef0269` | 2380 | 7647 | Partial-day comparison at 80%. Test workers 2728 and 3025 and review worker 2817 exited. Test and review tabs closed. Server and port released after review. |
| `m12-scalar-8cbb0a9725aa` | 9873 | 7648 | Partial-day trial with the revised chart caption. Review worker 12717 exited. Owner trial worker 13927 opened on S002. The 7643 and 7646 owner sessions stayed connected. |
| `m12-scalar-b0d150b1c3bf` | 18035 | 7649 | First complete-day means and Overall styling test. A cell background obscured part of the band. Server and worker 18083 exited. Port released. |
| `m12-scalar-a22dcef3f4ae` | 18505 | 7650 | Full-width Overall band and complete-day means. Test worker 18573 and review worker 18820 exited. Owner trial worker 19997 opened with S002 expanded. The three earlier owner sessions on 7643, 7646 and 7648 stayed connected. |
| `m12-scalar-27be04caae20` | 21356 | 7651 | Weighting and new control layout. The app’s default top margin still shifted the checkbox. Server and worker 21446 exited. Port released. |
| `m12-scalar-937f29e465d9` | 22293 | 7652 | Daily weighting, coverage wording, centred checkbox and help. Programmer worker 22510 and reviewer worker 23259 exited. Owner trial worker 23709 opened with S002 expanded. The 7643, 7646, 7648 and 7650 owner sessions stayed connected. |

| Build on 10 December | PID | Port | Purpose and status |
| --- | --- | --- | --- |
| `m12-scalar-32a48601e9a1` | 85547 | 7637 | Development and point inspection. Server, worker 85590 and listener released. Run `Rscript --vanilla dev/metrics-cards/app.R 7637` at the project root for the current development version. |
| `m12-scalar-4481d72436da` | 87310 | 7638 | Frozen review candidate. Verified command, working directory and listener. Released after first review. Server, listener and workers 87603, 88203, 89790, 91277 and 91812 exited. |
| `m12-scalar-b22438bf5629` | 90921 | 7639 | Independent axis retest. Verified command, working directory and listener. Released after retest. Server, listener and workers 91021 and 92512 exited. |
| `m12-scalar-8fa3c404218c` | 93017 | 7640 | Passed independent retest. Verified command, working directory and listener. Programmer and reviewer sessions closed, including workers 93083, 93869, 94157 and 94449. Owner trial ended. Server, worker 94710 and listener released. |
| `m12-scalar-770a90eb3b4e` | 95633 | 7641 | Interim card titles and settings. Stopped when mean time was requested. No browser worker. PID and port released. |
| `m12-scalar-2afc7ef4e624` | 96256 | 7642 | Timing refinement accepted for later trial. Verified command, directory and listener. Test and review workers 96665 and 96885 exited. Server stopped and port released. |
| `m12-vision-69789affbdb8` | 75785 | 7633 | Previous Slice 1 trial retired at handoff. Tab closed, PID and port released. [Frozen restart](../metrics-vision/freeze.md#restart-and-cleanup). |
| `m12-cards-5af746ea2e20` | 79946 | 7636 | Previous Slice 1 trial retired at handoff. Tab closed, PID and port released. [Frozen restart](freeze.md#restart-and-cleanup). |

To restart an earlier frozen Slice 2 revision, substitute its directory under `/private/tmp` and its own port in the frozen launch command. The worker-only tests used process and worker pairs 88314/88347, 90847/90862, 93511/93529, 95751/95766, 96130/96145 and 96308/96392 without a web listener. All exited. Shiny keeps one local worker per active session and cleans up on disconnect. A failed worker startup shows a synchronous fallback notice.

## Owner closeout · 14 December 2026

Johannes accepted the card workflow, saved result views, coverage explanations and both weighting options on `m12-scalar-937f29e465d9`. The final worker check passed double activation, edits, stale coverage and preparation, and retry. Test PID 24179 and worker 24196 exited. The five owner trials were closed after acceptance. After checking identity, the programmer stopped each task-owned server and verified that all listed processes and listeners had gone.

| Port | Server | Last worker |
| --- | --- | --- |
| 7643 | 60209 | 73386 |
| 7646 | 93856 | 96366 |
| 7648 | 9873 | 13927 |
| 7650 | 18505 | 19997 |
| 7652 | 22293 | 23709 |

Carry forward the rapid Tab path immediately after Add and sideways scrolling in narrow MDER detail for the final workflow review. Weekday and weekend grouping belongs with the applied grouping integration in Slice 5. The next owner decision covers [timing and eligibility](slice-3.md).
