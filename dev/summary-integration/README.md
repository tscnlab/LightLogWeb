# Milestone 11 Summary showcase

**Accepted and closed on 10 December 2026.** Johannes accepted all four slices with `m11-integrated-ce96c10b0b58`. All local Summary showcases and their dedicated workers are stopped. The [handoff](freeze.md) records the final checks and restart instructions.

Summary is a top-level page in the main LightLogWeb app, beside Visualize. It reads the active dataset's committed preparation, analysis grouping, measurement units, time zone and daily coverage rule. Its header, cards, native controls, focus styling and light and dark colours use the app's design system. The paired table and plot start with the same selected participants and local dates.

[Frozen showcase and restart instructions](freeze.md) · [Independent UX review](review.md) · [Accepted Slice 1 vision and slice map](../summary-vision/README.md#slice-map)

## Four slices for Milestone 11

1. **Runnable vision.** Follow a prepared dataset through grouping to a daily summary and its distribution. Johannes accepted the direction in principle.
2. **Main app integration.** Use the active preparation and Dashboard coverage rule, then visit the recording in Visualize and return to the same result.
3. **Explore groups and compare distributions.** Filter people, follow nested groups, inspect an individual day and compare stacked or side-by-side histograms. Johannes accepted Slices 2 and 3 on 10 December 2026 on `m11-integrated-5316a63f5406`.
4. **Styling and workflow.** Keep filters and results together on a monitor and make expanded details, return navigation and keyboard focus work on narrow screens. The independent reviewer passed the workflow and plot scope. Johannes accepted the final selector spacing without another review round. [Project plan, section 2.9](../../project-plan.md#29-final-slice-styling-and-workflow)

## Slice 4 styling and workflow

[Local showcase after restart](http://127.0.0.1:7623/) · [Build ID, restart and review route](freeze.md)

The opening view answers three questions together. The active dataset, preparation and grouping identify whose recordings are shown. The measurement and focus metric define the value. The table gives days included and hours recorded alongside the mean, with the Dashboard rule below. The chart uses the same selection and dates.

- Change the weighting beside **Mean daily exposure** and the plot type beside **Distribution of daily values**. For the calculation, coverage and day inspection instructions, open **How it works** beside the page title. Escape returns to that button. Calculation warnings remain with the affected participant.
- Expand **Female → IZTECH_S001**. The daily table repeats the participant, measurement, metric and time zone. On wider screens the plot stays beside the dates as you scroll. Opening **25 Dec 2024** and coming back from Visualize returns to that date. On narrower screens **Jump to distribution** and **Back to table** move between the two results.
- Open **MeLiDos · 27 participants (UTC) → IZTECH → Weekday**. Choose **1–12** or **13–17** below the rows, or use Left and Right. Tab continues to the Dashboard coverage link, then the plot type. More than four ranges use a native drop-down. Scroll within long lists to see the other rows under the same column headings. On phones the list keeps its height when you change ranges. By default, the plot keeps all 17 groups when the table moves. Turn on **Table range only** in the chart header to limit dots or either histogram to the displayed range. Turn it off to compare all 17 again. The Weekday mean and its coverage always describe the full selected branch.

### How the plot follows the table

The chart switch appears only where the table has more than one range. With **Table range only** off, the current participant filter and group path define the plot. Changing pages preserves the plot, the chosen stack order and any open interval details. With the switch on, the caption identifies the plotted range and its own participant and day counts. The switch applies to dots, pooled bars and grouped bars. It has no effect on the means, eligibility or coverage in the table.

If an eligible day spans several groups, a grouped histogram counts the separate contributions. A dot or pooled bar counts the day once. With the switch on, that daily value is the sum of the eligible contributions inside the chosen range. A range with no eligible days shows a message. Turn the switch off to recover the full branch.

### What fits on a monitor

The same two routes ran in the main app at 100% zoom on the accepted feature build `m11-integrated-5316a63f5406` and the workflow build `m11-integrated-d4a41676ba16`. Positions below are CSS pixels from the top of the visible browser area. A negative position is above the screen.

| Checkpoint | 1366 × 768, before → after | 1600 × 1000, before → after |
| --- | --- | --- |
| Bottom of the opening dot plot | 898 → 661 | 903 → 644 |
| Bottom of the stacked group legend | 1,026 → 721 | 1,030 → 704 |
| Top of S001’s 25 December link after Back | 0 → 292 | 147 → 380 |
| Top of S001’s name after Back | −178 → 118 | −31 → 206 |
| Bottom of the weekday range control | 1,067 → 696 | 1,068 → 907 |

The six-person comparison now fits on both screens. The daily list can still extend below the fold. On return, the participant, focused day and histogram are visible together. The weekday ranges remain within reach while the longer list and per-interval detail can be scrolled independently of the short overview. The native group links target a persistent table region, so the app no longer schedules a second focus move after the rows arrive. This slice changed the app in R and CSS only.

## Try the grouped histogram

On the opening six-person dataset, choose **Histogram by group**. **Stack bars** starts on. The first interval contains 14 Female and 2 Male participant-days. Click **Male** in the legend or any orange segment to put Male at the bottom wherever it contributes. Click a blue segment to put Female back. With keyboard focus in the legend, use the arrow keys. The selected group is underlined. Reordering leaves colours, counts, filters and table values intact.

Turn **Stack bars** off for the side-by-side view. Female bars keep the left position and Male bars the right, including the single orange bar at 350 to 400 min. The legend is now a key only. Filter to **IZTECH_S007** for a single series, then clear the filter to restore both groups. In the 27-person dataset, open **IZTECH → Weekday** and use **Group counts by interval** below the plot to read the names and counts.

## Try the participant filter

Open **MeLiDos · 27 participants (UTC)** and add **IZTECH_S002** and **IZTECH_S007**. With the default melanopic 250 lx metric and equal group weighting, the four selected days give **111.2 min per day**. Remove S007. Both cards now name **1 of 27 participants, IZTECH_S002**, and its two days give **64.5 min per day**. The session dataset retains its original name in the picker. The dates above the controls follow the current selection. Clearing the filter restores 34 included days out of 44.

## What changed in Slices 2 and 3

**Slice 2** connects Summary, Dashboard and Visualize. Start on the active prepared revision, compare the same people and dates in the table and distribution, and open the recording behind a value. The initial table shows Overall and the highest applied groups. With stacking off, each group has an equal-width position in legend order inside every interval. A group with zero days in an interval leaves its position empty. The legend includes groups with eligible days on the current plot. Both histograms mark every interval boundary. The boundaries stay fixed across the prepared dataset for each measurement, focus metric and applied coverage rule. In Visualize the day profile shows its y-axis range beside the graph. **Use full dataset range** shares the setting with **Appearance** and carries it to the next date.

**Slice 3** follows the applied grouping order. Open a group to see its immediate children, then a participant and the dates behind their mean. The breadcrumb returns to any ancestor. A group with more than 12 children splits the table into ranges. Both histograms keep the same bin edges across ranges. Type an ID in **Filter participants** and press Enter. Each chosen ID stays in the field while you add others. Remove one ID to keep the rest, or use **Clear participant filter** to show everyone. Both result cards name the people they summarize. The date range above the controls follows the same selection. For a histogram with five or more groups, open a row under **Group counts by interval** to read the names and counts for that bin. The pooled plot counts each eligible participant-day once within the chosen plot scope. A group with too little recording shows its exclusions and an empty plot. A declared level with no participant-days reads **No observations**.

| Session dataset | A short route | What to look for |
| --- | --- | --- |
| **MeLiDos IZTECH** | Select **Histogram by group**, then open **Male → IZTECH_S007 → 02 Mar 2025**. | The first bin contains 14 Female and 2 Male participant-days. In the day profile, set **Use full dataset range** and step back one date. **Back to Summary** restores the initiating date or plot. |
| **MeLiDos · 27 participants (UTC)** | Open **IZTECH → Weekday**, move to the next group page, then search for **S007**. | With all 17 IZTECH participants plotted, five fall in the 100 to under 150 min interval. With **Table range only** on, the first page contributes four days and the second one. All three sites together have 34 included days out of 44. TUM and UCR keep their recorded dates and exclusion information. |
| **IZTECH · morning and afternoon** | Compare **Histogram, all days** with **Histogram by group**, then open **Morning → IZTECH_S007**. | The pooled view counts 13 whole days. The two measured clock periods contribute 26 values to the grouped plot. The overall group-weighted mean is 79.9 min. The detail shows the hours from the selected period inside each eligible day. |

### Why some rows expand and others open a group

**Three or more applied levels always open one branch at a time.** With **Sex → Participant → Local date**, opening **Male** focuses both cards on its two participants. Opening a participant then shows their dates. **All groups** returns to the overview. The count comes from the grouping recipe applied in Prepare and shown in Group. Overall and an individual’s day-by-day details sit outside that count. Filtering the participants keeps the navigation chosen for that prepared dataset.

With one or two applied levels, **Participant** and **Participant → Local date** expand in place. **Categories** alone or **Categories → Participant** can also expand in place when they use one field, each person has one nonempty category value, and the recipe omits unused categories. The six-person **Sex → Participant** example works this way. Expanding **Male** shows its participants under the same overall chart.

Other groupings open a branch even at one or two levels. These include weekday/weekend, day of week, calendar week, recording day, local hour, time intervals, clock windows and solar periods. Source dataset, saved recording, numeric bins and attached states in older recipes also use branches. Different orders such as **Local date → Participant** or **Participant → Categories**, and **Local date** on its own, use branches. Categories use branches if they combine multiple fields, have missing or changing labels, or retain unused categories. In **IZTECH · morning and afternoon**, each person contributes to both clock periods, and the recipe retains an empty **Unassigned** category. Opening **Morning** shows that period’s contributions in both cards.

### How within-day groups are averaged

The applied Dashboard coverage rule admits or excludes the whole local participant-day. Summary then partitions an eligible day's threshold minutes or light dose among the groups to which its readings belong. A day with observed readings and zero qualifying minutes contributes zero. A group with no measured readings on an otherwise eligible day has an unavailable contribution. A declared but unused group has no observations.

With **Equal participant-day weight**, each eligible day counts once in the current group or overall. With **Equal group weight**, each eligible child group gets equal weight when its days are distinct. Where children share a day, their exposure is combined for that day, each participant's day values are averaged, and each eligible participant gets equal weight. This preserves the whole-day overall the owner requested. At the top of the clock-period example, a day in both morning and afternoon still counts once. The group histograms explicitly count contributions for this case. The four showcase metrics are additive within a day.

### Sources for the added datasets

**For reuse in a later milestone**, select TUM and UCR recordings with usable measured days and verify in R that both sites contribute under the applied coverage rule. The short extracts in the current Milestone 11 example exercise exclusions.

The 27-person dataset uses all 17 actual IDs in the offline, one-minute IZTECH light-glasses sample. For each person the showcase takes the first complete UTC weekday and weekend day, retaining every original reading on those dates. TUM and UCR each contribute five people from short repository extracts. Each extract contains 32 timestamps. All five TUM extracts lack a usable melanopic EDI reading. In all five UCR extracts the 32 timestamps are marked as gap-filled. Each of those ten days has 0 of 24 measured hours under the 80% calendar-day rule. These counts describe the selected extracts. The fixture selection, checksums and UTC conversion are reproduced in R. All three study sources use CC BY 4.0. [Fixture selection](cohort.R) · [IZTECH](https://doi.org/10.5281/zenodo.16568109) · [TUM](https://doi.org/10.5281/zenodo.16893901) · [UCR](https://doi.org/10.5281/zenodo.17289456)

The clock-period example uses the unaltered IZTECH recordings from S001 and S007, with seven and six complete dates respectively in Europe/Istanbul. Group membership is derived from the local clock before or after 12:00. **Unassigned (empty example)** is a deliberately unused factor level. The [example table and plot specification](example-spec.json) records the actual prepared revision and checksum, applied grouping, measurement, unit, participant IDs, coverage and weighting rules, common histogram edges, displayed groups, layout and bottom-to-top order. [Recreate the specification in R](write-example-spec.R)

## Try the integrated workflow

1. Start on **MeLiDos IZTECH**. Across six people the mean daily time at or above 250 lx of melanopic equivalent daylight illuminance is **113.9 min** with equal group weight. Switch to **Equal participant-day weight** for **97.9 min**. Both plots represent the same 36 participant-days across 864 recorded hours. With equal group weight each person counts equally within their sex group, then each sex group counts equally overall. With equal participant-day weight every eligible day counts once.
2. Select **IZTECH_S001** and expand the participant. Open **25 Dec 2024**, a fully recorded day with **0 min** at or above 250 lx. Visualize opens the same glasses recording, local date and measurement. **Back to Summary** returns the keyboard to **25 Dec**. Tab reaches **26 Dec**. A dot opens its day too. Try switching to **IZTECH_S007** and opening **27 Feb 2025** on the first visit. The daily table also opens excluded dates so the available recording can be inspected.
3. Choose **IZTECH · S002 and S004 (UTC)**. Photopic illuminance and UTC come from this second session record. At the default 80% minimum, 11 of 13 dates contribute. Open **Dashboard coverage settings**, enter **95** and choose **Apply coverage rule**. Return via **Summary**. Nine dates now contribute. Set 80% again to restore the original 11. The other dataset keeps its own policy. Entering a value without Apply leaves the prior rule in effect.

## Data and calculations

The local startup uses the normal application with four preloaded library records. The two original examples read the documented offline MeLiDos IZTECH one-minute light-glasses sample and join the six study sex labels by ID. The six actual participants are IZTECH_S001, S002, S003, S004, S006 and S007, with 51,840 readings across 36 native dates. The two-person UTC example reuses recordings from S002 and S004. Its exclusions come from the original timestamps crossing UTC midnight. The source authors are Didikoglu, Akgun, Aydin, Kayar, Zauner and Spitschan (2025), version 1.0.1, CC BY 4.0. [Study record](https://doi.org/10.5281/zenodo.16568109) · [Fixture provenance](../fixtures/README.md#iztech-light-glasses-snapshot) · [Subset and demographic source](../summary-vision/README.md)

R calculates daily coverage with public `LightLogR::remove_partial_data()` and the four focus values with public `LightLogR::summary_table()` version 0.10.3. Dates use the applied grouping time zone. Durations are in minutes and light dose in lux-hours. Measured zeros count toward coverage and means. Missing readings and implicit gaps count toward missing time. The selection includes dates with prepared records. Each excluded or unavailable day remains in its participant's details with its reason. A failure in one participant-day leaves other eligible days available.

The first calculation for a measurement runs through the app's task manager. The four results per day are retained together for the session. Changing the focus, participant, weighting or chart reuses those daily values. The dataset, prepared revision and fingerprint, applied hierarchy, measurement and coverage policy identify the calculation. An unapplied preparation draft preserves the current result. The module returns a serializable table and plot specification with the selection, revision, rule, units, weighting and histogram edges. It records the plot scope, including the row range and group labels when the switch is on.

The four fixed focus values come from the public summary table and require a prepared measurement with confirmed lux units. The performance example exercises 27 real people and the bounded single-session inputs described above.

Johannes accepted the stacked histogram feature build on 10 December 2026. The [review log](review.md) records the six widths, first-bin counts, both ways to move a group, fixed positions with stacking off and recovery from the empty clock period. The [handoff](freeze.md) includes the Slice 4 keyboard checks for returning to all groups and changing ranges.

## Reproduce the checks

Run these commands from the project root. For the browser checks, [restart the accepted build](freeze.md) on port 7623 first. The 10 December checks used R 4.6.1, LightLogR 0.10.3, ggplot2 4.0.3, Shiny 1.15.0 and bslib 0.11.0.

```sh
Rscript --vanilla dev/summary-integration/verify.R
Rscript --vanilla dev/summary-integration/verify-broader.R
Rscript --vanilla dev/summary-integration/verify-browser.R 7623
Rscript --vanilla dev/summary-integration/verify-browser.R 7623 broader
Rscript --vanilla dev/summary-integration/verify-browser.R 7623 grouping
Rscript --vanilla dev/summary-integration/verify-browser.R 7623 repeats
Rscript --vanilla dev/summary-integration/verify-browser.R 7623 workflow 1366
Rscript --vanilla dev/summary-integration/verify-browser.R 7623 workflow 1600
Rscript --vanilla dev/summary-integration/verify-browser.R 7623 workflow 320
Rscript --vanilla dev/summary-integration/verify-browser.R 7623 workflow 390
Rscript --vanilla dev/summary-integration/write-example-spec.R
Rscript --vanilla -e 'source("dev/summary-vision/runtime.R"); testthat::test_local(filter="summary-integration")'
Rscript --vanilla -e 'source("dev/summary-vision/runtime.R"); testthat::test_local(reporter="summary")'
```

Use the 1366 and 1600 `workflow` commands with port 7612 for the accepted feature baseline. The same script prints the position of each result and checks which elements fit together on the final layout. On the revised build it tabs through both ranges in both directions, checking the focused link against the visible rows and sticky header. The phone variants resize to 320 × 700 or 390 × 844 at the Weekday step. To save screenshots, set `LLW_SUMMARY_CAPTURE_DIR` to an existing directory before running the commands. Use a different directory for each build.

### Plot scope checks on 10 December

On `m11-integrated-6674fef630ba`, the R comparisons against public LightLogR calls checked all 17 Weekday values and both ranges of 12 and 5. The table kept its 17-day result. With the switch off, changing ranges preserved the open interval and S017 at the bottom of the stack. At 1366 × 768 the 17-entry legend ended at 746 px and the range control at 696 px. At 1600 × 1000 they ended at 804 and 907 px. At 320 × 700 the focused selector stayed between 346 and 386 px in both directions.

The Summary test suite also covered dated hours that overlap within a day, a range without observations and the saved plot settings. A test initially assumed the two dates shared 24 hour labels. The applied **Local hour** key keeps each date separate. The corrected check exercises all 48 hours across four ranges. The package check ran separately with `--no-tests --no-manual --no-vignettes` and returned `Status: OK` using installed dependencies. The external package indexes were unavailable.

### Earlier Slice 4 checks on 10 December

The full package test suite passed with no skips. Five warnings came from deliberate failure and cancellation tests. An earlier run overlapped development, loaded an older version of the chart helper and timed out on a GLC inspection retry. Both cases passed in the clean rerun. The package built and installed. `R CMD check --no-manual --no-tests --no-vignettes` returned `Status: OK` using the installed dependencies. The external repository indexes were unavailable during that offline check.

In the first Slice 4 browser run, the first participant filter change took 0.87 seconds. A repeat took 5.20 seconds while several other checks ran. In the separate `repeats` route, the first edit took 0.89 seconds and four repeats took 0.65 to 0.69 seconds. The revised CSS build took 0.89 seconds for the first edit and 0.64 seconds for the repeat. These are local timings from entering S007 until both the table and chart identified the participant. In the 27-person example, searching for S007 took 0.46 seconds.

At 1366 × 768 and 1600 × 1000, the updated checks followed keyboard focus through the 12 weekday rows on page one and the five rows on page two, in both directions. At 320 × 844 and 390 × 844 the selected range stayed at the same screen position when changing pages. The 768 px check displayed **Photopic illuminance (lx)**, **Time at or above 1,000 lx** and **Equal participant-day weight** in full. The earlier workflow build changed `R/m_summary.R`, `R/summary-display.R` and `inst/app/www/css/summary.css`. The plot scope revision also updates `R/summary-hierarchy.R`.

### Calculation checks and earlier builds

The R checks compare every included day in both records, both measurements and all four focus metrics with independent public LightLogR calls. A separate public summary table on each person's recording checks their mean. The checks cover group weights, pooled weights, first crossing times, histogram totals and coverage recovery. The three-level browser check adds Local date to the original six-person recipe in Prepare, applies the change, then visits Male, IZTECH_S007 and 2 March. The package tests also exercise a day exactly at the minimum, overlapping timestamps, unsupported units, and a real preparation preview followed by Apply.

On the participant-filter revision, direct LightLogR calculations reproduced **111.2 min** for IZTECH_S002 and IZTECH_S007 together and **64.5 min** for IZTECH_S002 alone. The broader browser route checked both selected IDs, their date ranges, removal of an ID, restoration of the filter after a dataset switch, and a two-site selection containing an excluded day. In that run, selecting S007 among 27 people took 0.51 seconds from typing to the updated cards. The histogram checks also verify that only the four contributing groups share the first weekday page’s 100 to under 150 min interval.

On the combined showcase, R 4.6.1 and LightLogR 0.10.3 reproduced the broader results for all four metrics from public duration and dose calls. Each group's contributions summed to the corresponding whole-day value. The R checks also compared both weightings and all included day counts. On this Mac the first melanopic calculation took 10.3 seconds for the 27-person dataset and 3.7 seconds for the two-person clock-period dataset. In Chromium, searching the prepared 27-person result for S007 and updating the table and histogram took about 0.4 seconds using keystrokes and Enter. Repeat participant edits in the six-person example took 0.4 to 1.1 seconds across local runs. The browser checks covered widths from 320 to 1440 CSS pixels, both colour modes, the shared range switch, fixed-bin paging, empty and excluded groups, nested dates, keyboard return and restoration of the starting selection. The package built and installed, and `R CMD check --no-manual --no-tests --no-vignettes` returned `Status: OK`. The full R suite finished with zero failures during this combined review. Its five warnings came from intentional background-task failures and cancellations. The Summary and Visualizer tests were run again on the final revision.

R 4.6.1 and LightLogR 0.10.3 reproduced both default means and all four metric checks. The Berlin clock-change check used 23 and 25 calendar hours on its two test dates. The package built, installed, and passed `R CMD check --no-tests --no-manual --no-vignettes`. The app and numerical tests run separately.

On frozen build `m11-integrated-8b51bdb5f0d8`, Chrome exercised widths from 320 to 1440 CSS pixels and both colour modes. Selecting S007 a second time took 0.69 seconds for the table and chart to show the selection. On the first visit after switching people, Visualize opened S007 on 27 February and S001 on 28 December. Its next and previous day controls also worked. Switching to photopic illuminance opened S007's 26 February profile. S001's measured-zero dot opened 25 December on the first click after S007. Both keyboard returns to that December date restored focus to its link, and Tab reached 26 December. Returning from a dot focused the distribution heading. After the UTC coverage change and recovery, S001's first expansion showed all seven of its December dates.

For the earlier Slice 2 freeze, the full package test suite had zero failures. The default sandbox skipped 18 cases that require local worker sockets. All seven affected test files passed on a second run with sockets available, with zero skips. Warnings came from tests that intentionally fail or cancel background tasks to check recovery.
