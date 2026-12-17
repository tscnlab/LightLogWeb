# Milestone 12 · Slice 4 · Episodes and time series

**15 December 2026 · Closed standalone showcase** `m12-episodes-ca7cf01c6803`. Johannes [closed Slice 3](slice-3.md#owner-closeout) and asked to move on. After a standalone restart, try [the complete recordings](http://127.0.0.1:7671/?sample=episodes) or [the shortened dates](http://127.0.0.1:7671/?sample=partial-days&set=episodes). The question for this slice is whether the counts, exact timings, breaks and changing light levels are easy to follow together.

The [six-slice plan](../metrics-vision/README.md#six-proposed-slices) and [review contract](../metrics-vision/review-contract.md) apply. The developer showcase uses the existing grouping resolver, committed preparation and Dashboard coverage settings. Prepare and Group are limited to recording selection, participant and local date. Visualize and Summary are context previews. Johannes approved app integration in Slice 5. Final styling and workflow review remains a separate Slice 6. Exports, project reload and report generation belong to later work.

**[Independent review passed on 7671](review-slice-4.md#15-december-2026--final-crossing-list-and-legend-on-7671)** for `m12-episodes-ca7cf01c6803`. The reviewer confirmed that daily and continuous results can share a timeline, plot colours match card categories and hour navigation preserves the date. R21 and R22 are closed. The crossing list fits narrow phones and adding two cards reuses all three earlier results. The reviewer released all test sessions. Two earlier issues remain for the final workflow review. Pressing Tab immediately after adding a card can skip it. The MDER detail table scrolls sideways on narrow screens. The review did not include a screen reader. See the owner decision below.

## Owner closeout

On 15 December 2026 Johannes accepted the trial and requested one naming change before integration. **⇥ Continue across days** now adds ⇥ to automatic names for pulses, episodes, threshold crossings and smoothed light. Clear a custom name to restore the automatic one. The distinct ↻ on a bright or dark window still means wrap within the same day. The standalone naming check ran on `m12-episodes-7b995f88f9a9` with `Rscript --vanilla dev/metrics-cards/verify-episodes.R` (R process 98073, no server). The updated controls are part of the [Slice 5 integrated trial](../metrics-integration/README.md).

## Daily comparison and threshold crossings

You can inspect a single day even when a metric was calculated over the whole recording. The source is the [local IZTECH fixture](../metrics-vision/fixture.R), Didikoglu et al. (2025), v1.0.1, CC BY 4.0. It uses 10 participants with six consecutive days each. The shortened example changes recording edges for testing only.

1. Calculate the starter set. Focus M3, M1 and M2 in that order. Match History to the brown M3 curve, Dynamics to the purple M1 strip and Duration to the teal M2 strip. Reorder the cards or switch themes. Each label, strip and curve follows its card category. Two smoothed series have distinct strokes.
2. With Participant applied, check **Continue across days** for M3. Calculate again. The same day and hour are still available alongside M1 and M2. Select **Selected day** to see 1,440 smoothed readings. Focus M3 alone for **Whole recording** with 8,640 readings. Return to the day or hour without a calculation.
3. Add **Threshold crossings** from **Dynamics**, calculate and focus it with M3. On 8 January 2025, S002 has 16 crossings at 250 lx. Inspect 11:00. The first three markers are up at 11:13, down at 11:21 and up at 11:26. Open the crossing list for each pair of readings, or check the hourly table. A marker identifies the later reading. The exact instant between observations is unknown.

Each day uses the saved minute values. On continuous cards the date selector also retains exclusions. Episodes touching a day show both original endpoints. Their daily minute totals include only the selected day. Pulse strips use the original included indices, with the selected day's minutes shown above them. Table retains each whole calculation result, including pulse summaries. A crossing at midnight belongs to the new day when the calculation continues. The R examples preserve the full calculation range. Table and Scatterplot keep daily and recording-level results separate.

## Midnight and the hour controls

This revision opens with **Participant** applied in Prepare. **Metric-specific default** adds a date for each of the three starting cards. In the **Table** view, **Open timeline** takes you to the chosen smoothed series. The summary boxes are neutral. Their headings share category colours with card labels and plot marks.

1. Calculate, choose **Selected hour** in Timeline and select 00:00 on 8 January for S002. **Previous hour** takes you to 23:00 on 7 January. **Next hour** returns to midnight. The arrows only step between consecutive recorded minutes of the same person, recording and grouping. An excluded date or a gap stops them. Use the date menu to inspect unavailable dates.
2. Open **Minute values and interval membership**. At 00:00 the measured value is 0 lx. The daily EMA starts at 0 lx. In M3 Settings, select **⇥ Continue across days** and calculate again. The same minute now has an EMA of 24.4611 lx. Only M3 is recomputed. M1 and M2 remain available on the same timeline.
3. For an overnight episode, set M2 to **At or below**, 10 lx, minimum 2 minutes and no breaks. Enable **⇥ Continue across days** and calculate. The episode from 7 January at 23:56:30 to 8 January at 00:08:30 appears as one interval in the whole-period list. Daily grouping splits it.
4. In Prepare, apply **Participant + local date**. All three cards respect this date boundary. Their settings explain why the across-days choice is unavailable. Restoring **Participant** makes the choice available again.

## Try it

1. **Find a break.** Calculate the three starting cards. In Timeline, S002 on 8 January 2025 opens first. Set View to Selected hour. Inspect 11:00. From 11:21 through 11:25 the measured light falls below 250 lx. The pulse includes the five-minute interruption. The uninterrupted episodes end at 11:20:30 and restart at 11:25:30. Open the two lists or the minute values to check. The plot shows light in lux with a separate strip for each event card.
2. **Compare rules.** At the default settings there are 5 pulses with 47 included minutes and 6 episodes covering 42 minutes. In M1 Settings set Max break to 0. The earlier result stays visible until Calculate. Both counts become 6. With the original pulse settings, allowing a five-minute break in M2 instead brings the episode count to 5.
3. **Compare smoothing.** Change the M3 half-life from 90 to 15 minutes. Calculate. M1 and M2 are reused. The new curve responds faster. To see the two together, add Smoothed light from History, keep 90 minutes and calculate. Focus the two History cards. Distinct card IDs identify the lines and their values in the hourly table. Change the view or person without calculating.

In the shortened example S002 on 7 January has 18 h, or 75%, and is excluded at 80%. On 12 January 20 h, or 83.3%, clear that minimum. Both event cards use only observed minutes. The smoothing card explains why no curve is available. The [six deliberately trimmed dates](slice-2.md#partial-days-at-80) leave 57 paired event results, 54 on complete days. All 54 full days have series.

## What the cards return

The [small registry](registry.R) has 18 card types. Seventeen use public LightLogR 0.10.3 functions, including all 15 named in Milestone 12. The other card is the [two-channel MDER calculation](README.md#why-mder-has-two-fields). The three additions use [direct calls](events.R) with [eligibility checks](calculation.R) and [saved timeline views](timeline.R). No runtime form generation or second pulse algorithm is needed.

| Card | Settings | Saved result and presentation |
| --- | --- | --- |
| Light pulses | At or above, at or below or between two levels, minimum length, maximum break and interruption percentage | `pulses_above_threshold()` returns count, mean level, mean and total duration, mean onset, mean midpoint, mean offset and sample indices. Choose any one of the seven summary fields for the comparison table. The other values remain in Pulse summary. The strips group adjacent returned indices for display. |
| Light episodes | Same comparisons, minimum length and maximum break | `extract_clusters()` supplies the exact starts, ends, epochs and durations. Each boundary is half an epoch from the corresponding sample, including at the recording edge. The table compares counts. Timeline keeps every interval and its measured minutes. |
| Smoothed light | Half-life in whole minutes | `exponential_moving_average()` returns one value per timestamp. The chart and hourly detail show the series next to the original input. The table lists availability and reasons. Distribution and Scatterplot only use scalar results. |
| Threshold crossings | Threshold in lux | `frequency_crossing_threshold()` returns the count. The workbench compares adjacent readings using ≥ for the upper side and checks the number of changes against that count. Each point has a direction and two supporting readings. |

Daily grouping stops at the local date boundary. When Participant is applied, choose **⇥ Continue across days** on an individual card, or use **Applied groups (strict)** for all cards that inherit the shared setting. A missing or masked reading cannot count as a break of known light level. All four timeline cards require a single ordered one-minute recording. The events and crossings can use the observed portion of a date that clears Dashboard coverage. Internal gaps block a continuous result. The EMA starts from a zero initial state for each group. The first output includes the first reading. This showcase requires consecutive complete days for EMA because the public function warns and replaces missing light with zero. This condition is a workbench decision. There is no reconstruction of unobserved light before a recording.

An empty episode list and zero pulses give real zero counts. On zero pulses LightLogR can return an index of 1. The raw output is preserved for inspection. No sample is highlighted and no pulse mean is reported. The pulse total in LightLogR 0.10.3 multiplies the rounded mean in seconds by the pulse count. A note explains any discrepancy with the number of included minutes. These two quantities remain separate. Within a group the package averages dated pulse timestamps. Table summaries of daily clock results continue to use circular time.

A saved timeline holds up to three cards with the same measurement, participant and recording. A change of calculation period alone keeps the cards compatible on a daily clock. Additional sets can be selected. The light curve uses `log(1 + lux)` by default with labels in lux and a linear option. The graph uses every eligible sample. The hourly table gives the readings, smoothed values and event membership without requiring a mouse. The R disclosure for the chosen group follows the last calculation. The chart, table, filters and drill-down controls use that snapshot until another calculation succeeds.

## Reproduce the first example

From the project root with the locked library, run the following. The generated examples under **R for these calculations** use the exact selected group, measurement and saved settings.

```r
library(dplyr)
x <- readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds") |>
  ungroup() |>
  filter(Id == "IZTECH_S002",
         as.Date(Datetime, tz = "Europe/Istanbul") == as.Date("2025-01-08"))
p <- LightLogR::pulses_above_threshold(
  x$MEDI, x$Datetime, "above", threshold = 250, min.length = "2 min",
  max.interrupt = "8 min", prop.interrupt = 0.25, epoch = "1 min",
  return.indices = TRUE)
p$n
length(p$pulse_indices)
changes <- which(diff(x$MEDI >= 250) != 0L) + 1L
stopifnot(length(changes) == LightLogR::frequency_crossing_threshold(x$MEDI, 250))
data.frame(before = x$Datetime[changes - 1L], after = x$Datetime[changes],
           direction = ifelse(x$MEDI[changes] >= 250, "Up", "Down"))
x |>
  group_by(Id) |>
  LightLogR::extract_clusters(MEDI >= 250, cluster.duration = "2 min",
    interruption.duration = 0, drop.empty.groups = FALSE)
x |>
  transmute(Datetime, MEDI, EMA = LightLogR::exponential_moving_average(
    MEDI, Datetime, decay = "90 min", epoch = "1 min"))
```

## Check midnight in R

The two calls below use the same measured series. The first call spans the whole recording. The second starts anew for each local date. The output shows the same minute used in the test above.

```r
library(dplyr)
smooth_light <- function(level, time) {
  LightLogR::exponential_moving_average(level, time, decay = "90 min", epoch = "1 min")
}
readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds") |>
  ungroup() |>
  filter(Id == "IZTECH_S002") |>
  mutate(date = as.Date(Datetime, tz = "Europe/Istanbul"),
         across_days = smooth_light(MEDI, Datetime)) |>
  mutate(daily = smooth_light(MEDI, Datetime), .by = date) |>
  select(Datetime, MEDI, daily, across_days) |>
  filter(Datetime == as.POSIXct("2025-01-08 00:00:00", tz = "Europe/Istanbul")) |>
  as.data.frame()
```

## Source and verification

[Didikoglu et al. (2025), IZTECH v1.0.1](https://doi.org/10.5281/zenodo.16568109) · CC BY 4.0 · Europe/Istanbul. [Local fixture record](../fixtures/README.md#iztech-light-glasses-snapshot). The SHA-256 of `dev/fixtures/melidos-iztech-light-glasses-1minute.rds` is `939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`. Six full days each for S002, S003, S005, S006, S007, S008, S010, S011, S012 and S013 give 86,400 one-minute readings per variable. MEDI is melanopic EDI and LIGHT is photopic illuminance, both in lx. The shortened example keeps 84,623 minutes. The source remains intact.

Run with R 4.6.1, LightLogR 0.10.3, shiny 1.15.0, bslib 0.11.0, mirai 2.7.2, dplyr 1.2.1, lubridate 1.9.5, circular 0.5.2, hms 1.1.4 and ggplot2 4.0.3.

```sh
Rscript --vanilla dev/metrics-cards/verify-episodes.R
Rscript --vanilla dev/metrics-cards/verify-timing.R
Rscript --vanilla dev/metrics-cards/verify-scalar.R
Rscript --vanilla dev/metrics-cards/verify-large.R
Rscript --vanilla dev/metrics-cards/verify-partial.R
Rscript --vanilla dev/metrics-cards/verify-worker.R
Rscript --vanilla dev/metrics-cards/freeze.R
```

All six scripts passed on each revision from 7667 through 7671. The checks compare crossing counts with LightLogR on all 60 participant-days and test exact threshold values, direction, midnight, coverage, daily views of continuous results and reuse after adding cards. The [episode checks](verify-episodes.R) compared each of 60 independent calls per metric to the saved pulse fields and indices, interval endpoints, durations, epochs and every time-aligned EMA value. They also ran the displayed R examples and tested the interruption limits, equality and half-open ranges, missing inputs, exclusions, failed calculations, retries, masks, absent or irregular minutes, empty preparation, different channels, series alone, single-person continuity, pooled people and Shiny interaction. New cases cover daily and continuous calculations on the same input, an overnight episode, an explicitly applied date and two-way navigation at hour, day, recording, person and group boundaries. The other checks cover daily weighting, circular timing, mixed grouping, all preset fields, real worker reuse and stale results.

| Run | First calculation | Repeat |
| --- | --- | --- |
| Direct R, 86,400 rows, 7665 | 7.21 s for three cards | 0.59 s for M3 only, including reuse of M1 and M2 |
| Browser, complete example, 7663 | 8.04 s with one worker | All three reused unchanged. Changing only the half-life took 0.87 s. |
| Browser, shortened example, 7663 | 7.70 s with one worker | Changing the date revealed the exclusion and the separate smoothing rule without recalculation. |
| Browser, complete example, 7665 | 7.55 s with one worker | Selected hour showed the 11:00 period on calculation 1. |
| Browser, shortened example, 7665 | 8.09 s with one worker | Changing the date, zoom and hour together preserved the new selections on calculation 1. |
| Browser, complete example, 7666 | 8.13 s with one worker | Continuing M3 across days took 0.76 s. M1 and M2 were reused. |
| Browser, shortened example, 7667 | 7.98 s with one worker | Continuing M3 across days took 0.74 s. M1 and M2 were reused. |
| Browser, complete example, 7669 | 8.19 s for the three starter cards | 0.75 s to carry M3 across days with M1 and M2 reused. |
| Browser, complete example, 7670 | 8.24 s with M3 continuous | Adding M4 and M5 took 1.99 s and reused the first three. Editing M5 to 249.75 lx took 0.68 s and reused the other four. |
| Browser, complete example, 7671 | 8.10 s with M3 continuous | Adding M4 and M5 took 1.97 s and reused the first three. |

The browser times measure the app request through the saved result, excluding final painting. The programmer checked the event strips, six-tile rows at 1120 CSS pixels, keyboard switching, selected hour, episode boundaries, membership table, Focus, plot options and 390 and 320 pixel layouts. Neither phone width caused page overflow. The browser console showed no errors or warnings during those checks.

## Review changes

On 7663 the reviewer found a case in which clicking an unrecorded minute could leave the previous measured zero on screen. The revision on 7664 identifies the selected minute and reports the recording edge. In the shortened example S005 on 21 January starts at 04:48. At 04:30 Timeline says there is no reading. At 04:53 the measured value is 0 lx. Both the R tests and the visible retest covered repeated switches between the two states.

The revision also labels the **Whole period** values and lists separately from the visible hour or event window. A key uses the card IDs and the same solid, dashed and dotted strokes as the smoothed curves. It follows the order of the focused cards. The [independent retest](review-slice-4.md#14-december-2026--focused-retest-on-7664) closed R16 through R18.

On 7664 the programmer also reproduced a race between changing the date and immediately changing the zoom. Shiny could return the previous zoom choice after the newer selection. On 7665 the timeline only replaces choices when they change and keeps an available hour across daily groups. In the shortened example the programmer switched directly from S005 on 21 January at 05:00 to 22 January and Zoom to events, then back to the original date and Selected hour. The controls and plot agreed in both directions. The original 05:00 selection stayed in place until changed to 04:00. No browser warnings or errors appeared. A directory comparison with 7664 found changes only in the timeline module and launcher port. The calculation files are identical.

On 7667 the programmer checked that S002 could not step back from 8 January into an excluded day and could still inspect the exclusion by date. On 12 January the observed minutes supported the event cards while the EMA was unavailable. The six-day hour menu opened above the field. In the complete S006 recording, stepping back from 19 February 00:00 selected 18 February 23:00. At 23:00 on the last day the forward arrow was disabled. **Open timeline** returned to that hour from Table. The browser reported no warnings or errors.

The [7667 review](review-slice-4.md#15-december-2026--midnight-and-hour-controls-on-7667) raised two small improvements. The 7668 revision retains the last usable hour when returning to the same recording from an excluded day. In the daily interval list, an interval spanning midnight now has a date at both ends. Other daily rows keep the short time format. The frozen copies differ only in `timeline.R` and the default launcher port.

On 7668 the programmer repeated the shortened S002 example at ≤10 lx with no breaks. The 8 January list showed **07 Jan 23:59:30** and **08 Jan 00:08:30** together and retained compact times for the later intervals. A return from the excluded 7 January restored 00:00 on 8 January in the plot and open minute table. The previous hour remained unavailable. The browser reported no errors or warnings. The independent reviewer also checked the interval at 320 pixels.

On 7669 the programmer selected M3, M1 and M2, carried M3 through midnight and checked that the day, 00:00 hour and selection stayed in place. The 8 January midnight EMA was 24.4611 lx. Switching to the six-day view and back restored the same hour. At 11:00 the measured curve, smoothed curve and crossing markers were distinct. The list showed both readings and each direction. Changing the focus order to M2, M1 and M3 worked on 9 January.

The same trial exposed unnecessary recalculation when adding Light dose and Threshold crossings together. R changed the storage type of the earlier integer settings when the new cards were added. On 7670 the card definitions normalize numeric settings before the reuse check. A directory comparison found only that change and the default launcher port. The programmer repeated the five-card setup, checked the reuse counts above and verified the return from a whole recording to 8 January with M3, M5 and M1. In dark mode, crossings and pulses share their Dynamics colour, with separate labelled rows and distinct marks. No browser warnings or errors appeared.

On 7671 the crossing key identifies the card. The list pairs each timestamp with its own lux reading under **Before** or **After**. The programmer checked both directions at 320 and 390 CSS pixels. The reviewer confirmed the keyboard navigation, the phone layout, both themes and the five-card calculation. At handover S002 on 8 January 2025 opens at 11:00 with continuous M3, daily M5 and daily M2 in focus.

## Restart and cleanup

The branch is `dev` at `fc05fb4df333ef46375057cb028217c6801490b5` plus the local showcase files. The freeze command verifies 134 runtime files against the frozen copy. The build identifier is in the footer. For an exact restart, use the matching temporary directory while available, with its library and an unused loopback port. From the project root the freeze command can recreate the copy if the source still matches.

```sh
cd /private/tmp/m12-episodes-ca7cf01c6803
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/metrics-cards/app.R 7671
```

Use the same command with the build directory and port for each row below. Stop with Ctrl+C after confirming PID, command, folder and port. The programmer checks that the listener and session workers exit. Active owner or reviewer sessions stay protected.

| Build | Port | Server PID | Purpose and lifecycle |
| --- | --- | --- | --- |
| `m12-episodes-613a074e6a28` | 7663 | 45427 | Programmer tests and independent review. Verified command, directory and port. Programmer workers 45489 and 46002, review workers 47974 and 50409, server and listener released. |
| `m12-episodes-fe9eceb89a86` | 7664 | 51973 | Gap selection, scope and curve legend. R16 through R18 passed. Verified command, directory and port. Workers 52258, 52355 and 52409, server and listener released. |
| `m12-episodes-c136fe3bc751` | 7665 | 53098 | Date and zoom changes. Verified command, directory and port. Programmer worker 53153 exited. Independent review passed and the reviewer released the session. On 14 December Johannes paused the trial. Closed the tab and verified that server 53098 and worker 54043 exited and port 7665 was free. The frozen build was retained. |
| `m12-episodes-c136fe3bc751` | 7665 | 60742 | Restarted for Johannes on 15 December 2026 with the command above. All 134 inputs matched. Verified the listener and frozen directory. Worker 60795 calculated the three starting cards in 7.67 s. Both processes had exited and port 7665 was free before the next restart. |
| `m12-episodes-c136fe3bc751` | 7665 | 89390 | Restarted for Johannes on 15 December 2026 using the command above after a detached attempt (89372) exited before listening. Verified the build, directory and listener. Worker 89490 calculated all three starter cards in 7.75 s. Restored S002 on 8 January at 11:00 in the existing tab. Johannes requested only the new trial. Tab closed after acceptance of 7671. Worker, listener and server exited. |
| `m12-episodes-a28c892a7c37` | 7666 | 91122 | Programmer trial of midnight navigation and series links. Worker 91201. Verified command, directory and port, closed the test tab, then verified both processes exited and the port was free. The six-day picker needed more space below the plot. |
| `m12-episodes-66606cb9b3c3` | 7667 | 91422 | Verified command, directory and listener for programmer tests and independent review. Programmer worker 91819 exited after the shortened example. Independent review passed with R19 and R20. Verified release of review workers 91801 and 92003, server and port. |
| `m12-episodes-0deeaae6ef88` | 7668 | 92180 | Verified command, directory and listener for the focused retest of R19 and R20. Review worker 92334 and programmer worker 92394 exited. Owner trial on worker 92502 calculated all three cards in 7.71 s. Tab closed after acceptance of 7671. Worker, listener and server exited. |
| `m12-episodes-5911d03da468` | 7669 | 95814 | Verified command, directory and listener for the daily comparison, category colours and crossing markers. Programmer checks and independent review completed. Workers, listener and server released. |
| `m12-episodes-bd0a6b060d53` | 7670 | 96331 | Verified command, directory and listener for the five-card reuse fix and independent retest. Workers, listener and server released. |
| `m12-episodes-ca7cf01c6803` | 7671 | 96981 | Verified command, directory and listener for the final review. Test workers exited. Johannes accepted the slice. The former owner tab was closed after restoring the comparison in Slice 5. Server 96981 and worker 97473 exited and port 7671 was released. Starter set took 7.54 s. M4 and M5 took 1.88 s with three reused. |

The 15 December tests ran without HTTP listeners. The episode suites used PIDs 90762, 90851, 91397, 92120, 95567, 95747, 96271 and 96883. The worker tests used 90938 with worker 90953, 91715 with worker 91752, 92149 with worker 92164, 95783 with worker 95799, 96296 with worker 96311 and 96919 with worker 96951. All exited.

Worker tests used PIDs 47988, 52009 and 53247 with dedicated workers 48009, 52024 and 53303 respectively. The synchronous Shiny checks used PIDs 45020, 45540, 49070, 51761, 52046, 52340, 52491, 53136 and 53181. These processes exited without HTTP listeners. The [independent review](review-slice-4.md) belongs to thread `01a24fa6-8e86-7933-b4cc-cd0b201a762a` on the local host.
