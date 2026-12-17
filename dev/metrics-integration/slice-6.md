# Exposure metrics · Slice 6

Johannes accepted [Slice 5](README.md#owner-closeout) and authorized this final workflow pass on 16 December 2026. The [original question](../metrics-vision/README.md) is how much time each person spent above two light levels on each recorded day. Keep it possible to find a day, change one setting, check the result against the measured profile and return to the same date.

**Slice 6 and Milestone 12 closed on 17 December 2026.** Johannes accepted the [7704 trial](review.md#L394) subject to fixing the clipped ×4 in Distribution and authorized commit and push. The [independent reviewer](review.md#L414) (task `01a24fa6-8e86-7933-b4cc-cd0b201a762a`) verified the fix on 7706 and [accepted the final copy](review.md#L424) `m12-integrated-62cbbd7c075a`. No blockers remain. All trial servers and dedicated workers have stopped.

**Follow-up R40.** The [chart review](review.md#L402) found that repeat counts can overlap in dense scatterplots. Two adjacent ×2 labels for S012 also touch at 320 px in Distribution. **Inspect point** still lets users select each result by date.

The [initial review](review.md#L323) closed R10, R11, R27, R35 and R36. The [first retest](review.md#L362) on 7699 closed R38, the off-screen validation message, and R39, the clipped focus outline after returning from Visualize. The full outline is visible, with little space before the Timeline metadata.

## Try the workflow

1. In **Metrics**, calculate the three starter cards. Expand S002, change M2 from 1,000 to 750 lx and calculate again. Open a date and choose **Back to Metrics**. Look for that date, the revised threshold and one recalculated card.
2. Select a category such as **Timing** to reveal its shortcuts. Choose the category again or press Escape to close it. **Add a metric** above or below the cards opens the full list. With a keyboard, Enter on a category focuses its first metric. Press Enter to add it, then Tab to edit it.
3. Use **Choose preset** to replace the cards with **Typical metrics** and calculate. M9 puts **From** and **Under** side by side. Open **Settings** for the boundary rule. M11 (darkest mean) and M13 (darkest midpoint) both start at 10 h. Try 0 h on M13 and move out of the field. The correction beside Calculate gives the card and the 1 to 23 h range. **View previous results** opens the saved run. Restore 10 h for **Up to date**, or change to 4 h and calculate to reuse fourteen cards.
4. In **Distribution** or **Scatterplot**, select a point directly or use **Inspect point**. A black ring marks the selection. Click a shared point to see all its dates. To inspect one date, choose it in the list. Tab to a date link and press Enter. If the axes use different measurements, choose which one to open. Histogram bins represent several results and have no unique day.
5. Replace the cards with **Episodes and smoothed light** and calculate. On **Timeline**, expand **Episode boundaries** and **Readings and interval membership**. Switch between **Selected day**, **Zoom to events** and **Selected hour**. The readings follow the plot. The hour picker and arrows appear in **Selected hour**. Step to another hour with the sections open. Episode boundaries still describe the entire period.
6. Remove M3 and add another metric. The new card becomes M3. The old result appears as P3 until you calculate again. Remove M1 and check that the remaining cards become M1 and M2. A result link should still lead to its own card. The internal identifiers in the browser and the earlier test records stay with the original cards.

## Comparison

The [workflow check](verify-workflow.R) used the same IZTECH subset of ten people with six days each in fresh sessions on the accepted Slice 5 build `m12-integrated-b52417a16271` and Slice 6 build `m12-integrated-3ff6730078d8`. See [source and scope](README.md#scope-and-inputs). The route started with Dashboard and Summary, then followed the starter cards, a date in Visualize, the return and the long preset. Measurements below are CSS pixels from the top of the viewport at normal zoom.

| Viewport and task | Slice 5 | Slice 6 |
| --- | --- | --- |
| 1366 × 768 after Calculate | Card three ended at 806. S002 began at 799. | All three cards, Overall and S002 fit. Card three ends at 759. S002 runs from 716 to 765. |
| 1600 × 1000 after Calculate | Overall began at 692, S002 at 801. | Overall begins at 611, S002 at 720. One more participant fits. |
| 390 × 844 before Calculate | Calculate began at 759. | Calculate begins at 515. |
| 320 × 690 before Calculate | Calculate began at 825, below the screen. | Calculate begins at 513. |
| Editing M16 in the long preset | Calculate scrolled away. | The button stays at the top on all four screens. |

The context row follows Summary and links back to the applied grouping and Dashboard coverage setting. Success appears beside Results. Warnings have their own line. A long list still scrolls with the page. On phones the cards precede the results, with links in both directions. The flat table keeps participant and date in view as the result columns scroll. In **Ratios by reading**, local time and ratio come first. On phones scroll sideways for the two underlying readings.

The LightLogR environmental sample now distinguishes the two recordings and explains how to view personal exposure alone. This is a label change for that example. Sampling, eligibility, weights and calculations stay the same. In Day profile, one hint at a time follows pointer or keyboard focus and Escape clears it.

## Reproduction

The [build log](README.md#local-build-and-server-record) records local ports, processes and cleanup. The revised trial has 139 verified inputs. Restart the retained copy from its directory with the project library.

```sh
cd /private/tmp/m12-integrated-62cbbd7c075a
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/metrics-integration/app.R 7706
```

Run the checks from the project root using R 4.6.1, LightLogR 0.10.3, Shiny 1.15.0, dplyr 1.2.1, lubridate 1.9.5, ggplot2 4.0.3 and Chromote 0.5.1. The fixture and package inputs are listed in the [journey record](journeys.md). For the baseline use `verify-workflow.R` on 7696 with a separate capture directory and no mode argument.

```sh
Rscript --vanilla dev/metrics-integration/freeze.R
Rscript --vanilla dev/metrics-integration/verify-workflow.R 7706 /private/tmp/metrics-flow-7706 points
Rscript --vanilla dev/metrics-integration/verify-browser.R 7706 days
Rscript --vanilla dev/metrics-integration/verify-browser.R 7706 timeline
# Earlier browser checks on 7704
Rscript --vanilla dev/metrics-integration/verify-browser.R 7704 numbering
Rscript --vanilla dev/metrics-integration/verify-browser.R 7704 timeline
Rscript --vanilla dev/metrics-integration/verify-browser.R 7704 days
Rscript --vanilla dev/metrics-integration/verify-browser.R 7704 lightlogr
Rscript --vanilla dev/metrics-integration/verify-workflow.R 7704 /private/tmp/metrics-flow-7704 points
Rscript --vanilla dev/metrics-integration/verify-workflow.R 7704 /private/tmp/metrics-flow-7704 ranges
Rscript --vanilla dev/metrics-integration/verify-workflow.R 7704 /private/tmp/metrics-flow-7704 recovery
Rscript --vanilla dev/metrics-integration/verify-workflow.R 7704 /private/tmp/metrics-flow-7704 keys
Rscript --vanilla dev/metrics-integration/verify-browser.R 7704 typical
# Earlier browser checks on the first owner trial
Rscript --vanilla dev/metrics-integration/verify-order.R 7699 /private/tmp/metrics-flow-7699
Rscript --vanilla dev/metrics-integration/verify-controls.R 7699 /private/tmp/metrics-flow-7699
Rscript --vanilla dev/metrics-integration/verify-browser.R 7699
Rscript --vanilla dev/metrics-integration/verify-browser.R 7699 lightlogr
Rscript --vanilla dev/metrics-integration/verify-browser.R 7699 adding
Rscript --vanilla dev/metrics-integration/verify-browser.R 7699 timeline
Rscript --vanilla dev/metrics-integration/verify-browser.R 7699 days
# Numerical comparisons and targeted tests
Rscript --vanilla dev/metrics-integration/verify.R
Rscript --vanilla dev/metrics-integration/verify-traces.R
Rscript --vanilla dev/metrics-integration/verify-lightlogr.R
Rscript --vanilla dev/metrics-integration/verify-journeys.R
Rscript --vanilla dev/metrics-integration/verify-scalars.R
Rscript --vanilla dev/metrics-integration/verify-profiles.R
Rscript --vanilla -e 'source("dev/summary-vision/runtime.R"); testthat::test_local(filter="metrics|module-contracts|app-smoke|visualiz|summary-integration|metadata-explorer", reporter="summary")'
Rscript --vanilla -e 'source("dev/summary-vision/runtime.R"); testthat::test_local(reporter="summary")'
```

## Verification

### Top count and final checks on 7705 and 7706

In **Distribution → Dots by person**, four S002 dates share the point at four pulses. The chart now reserves room above the top count and increases the spacing between people when repeat counts are present. Scatterplots also leave room above the highest repeated point. Selecting a point leaves its position and the chart height unchanged.

The [browser test](verify-workflow.R) on the final build checked the ×4 above the black ring and the links for 7, 10, 11 and 12 January 2025 at widths of 1381, 390 and 320 px. On phones the same tap can reach nearby points. The reviewer checked the date links, keyboard focus on return from Visualize and the agreement between Table and Timeline. The automated day and Timeline routes passed again.

After the R source portability changes, the chart images matched the previous build at 256 and 703 px. The R checks matched all 1,220 rows across 18 card types and every daily smoothed series against Slice 4. The tests also compared both 10 h darkest-window results against LightLogR for all 60 participant-days and exercised the two-interval sample, reordered groups, mixed pools and timelines from 1 second to 1 hour.

On 7706, 1,765 focused expectations passed with one expected warning for the malformed import fixture. The only difference between the browser build `m12-integrated-d8a0ea7e2fc8` and the final copy was a trailing blank line removed from `R/metrics-intervals.R`. Both files parsed identically in R. The other 138 files were byte-identical.

The full suite on the 7705 revision passed 9,692 expectations with no failures, errors or skips. Five expected warnings came from testing a worker failure, a malformed import and three cancelled operations. All 420 Metrics expectations passed again on the final copy without warnings. The package built with `R CMD build --no-manual --no-build-vignettes` and returned **Status OK** from `R CMD check --no-manual --no-tests --no-vignettes` using the installed project library. Remote package indexes were unreachable during that check. Tests ran separately with testthat 3.3.2.

### Card numbers, Timeline and chart selection on 7703 and 7704

Card numbers describe the current list. Shiny input bindings, focus, sorting, day links and calculation reuse still follow the original card identity. Project settings keep both the stable ID and the number at Calculate. The last calculated result of a removed card has a P prefix and no link to a replacement. The 7704 revision also updates duplicate automatic name suffixes on the saved results. A custom name stays as entered.

On 7704, the browser test replaced Typical with Episodes, removed the third card and added Level for duration. The new card was M3. Deleting the first card preserved the remaining edits, open Settings and Focus. Calculate reused the unchanged result and calculated just the new card. Clearing the entire list and adding a metric restarted at M1. The LightLogR sample check passed with the 10 s and 30 s recordings, the Timing and rhythms preset and corrections after editing.

Both arrows and the time field aligned at 40 CSS pixels high at 1381, 390 and 320 px. The displayed series and readings table use the same range. Event sections, Readings and R kept their separate states during navigation. The browser checks found the black selection ring at the clicked position in both charts and followed each date into Visualize and back. The keyboard and correction checks on 7703 also passed. See the [independent review](review.md#L383) for phone and overlapping-point checks.

The targeted tests on 7704 passed 1,937 expectations with no errors, failures or skips. The malformed input test for `P01_bad.txt` produced its expected warning. The R checks matched all 1,220 rows across 18 card types and every daily smoothed series against Slice 4. Simulated timelines from 1 second to 1 hour passed, including dense tables, negative readings and stepping across midnight.

### Range card and darkest windows on 7701

Both dark cards use the registry’s 10 h window, retain the log scale and can wrap to the start of the same day. When several positions tie during a long spell of darkness, LightLogR chooses the first. A longer window reduces the opportunity for such ties. LightLogR 0.10.3 still uses 5 h inside `summary_metrics()`. Johannes requested the change here and declined a separate compatibility option. The two window lengths remain independently editable.

The [direct comparison](verify.R) checks the mean and midpoint for each of the 60 IZTECH participant-days against `LightLogR::bright_dark_period()` with a 10 h darkest window, the log transform and wrapping enabled. The mean is converted back to the original units. All 120 values matched. A separate [regression test](../../tests/testthat/test-metrics-integration.R) uses a dark interval from 22:00 to 06:00 that crosses midnight.

The targeted tests passed 1,899 expectations with no errors, failures or skips. The expected warning came from the malformed import fixture `P01_bad.txt`. The initial browser run timed out during startup. The fresh run of `ranges` verified both bounds, switching to a single threshold and back, the inclusion rule under Settings, Focus and reuse of the other fourteen cards. At 1358 × 1089, 1366 × 768 and 1600 × 1000, M11, M12 and M13 were each 100 CSS pixels high. Both fields remained side by side at 390 and 320 px. See `/private/tmp/metrics-flow-7701`. The preset, keyboard and correction checks also passed.

### First owner trial on 7699

The targeted tests passed 1,887 expectations with no failures, errors or skips. The deliberately malformed import fixture `P01_bad.txt` produced the expected warning. R comparisons covered 18 card types, 1,220 rows and all daily smoothed series against Slice 4. Additional checks covered the IZTECH subsets, scalar examples, LightLogR's two recording intervals, pooled durations, responses across midnight, explicit gaps and generated R for reordered recordings. The browser check restored the 750 lx setting and the same date, kept the correction and keyboard focus visible at all four sizes, and recalculated just M16 on the valid edit.

Browser checks covered the two routes to add a card, the jump from Results back to the first card, point selection by typing in the native selector, day links for both measurements, grouping, sorting, timeline navigation, controls in Visualize and the LightLogR preset. On the flat table, Tab and Shift+Tab now scroll the whole focused column clear of the person column. The check covered 320, 390 and 540 px as well as a 1366 px return to the sorted dates. Earlier browser runs lost their connections during an interruption. Fresh sessions completed those checks.

The [repeated-use check](README.md#repeated-use) kept the calculated table intact when adding more drafts. In the fourth workspace, with the 10-second temperature example, M6 appeared after 139 ms and its summary after 569 ms in the final sequential run. Interruptions during earlier runs prevent a reliable speed comparison. The [workflow script](verify-workflow.R) reproduces the captures in `/private/tmp/metrics-flow-7696` and `/private/tmp/metrics-flow-7699`.

The shared measurement across tabs, Dashboard quality overview and Prepare performance remain [separate follow-ups](README.md#follow-up-questions-from-the-owner).
