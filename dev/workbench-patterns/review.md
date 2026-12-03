# Milestone 10 · Slice 3 independent UX review

## Explore patterns · 2 December 2026

**Revision requested on `m10-patterns-219ddf40b43c`.** The across-midnight selection, cohort drill-down, gap inspection and prepared overlays worked. Two issues need a retest before independent acceptance. The double plot’s light-scale labels overlap at phone widths, and the distribution’s accessible name identifies a single recording and date for a cohort-wide chart. I left a fresh desktop session on the default four-person IZTECH map with 24 dated rows and one-hour melanopic EDI cells. [Open the reviewed build on port 7571](http://127.0.0.1:7571/)

### Findings

| ID | Reproduction and user impact | Retest |
|---|---|---|
| **M10-UX-R30 · Blocks reading the double plot on a phone** | From the opening map, inspect S004, open **Explore patterns**, and choose **Double plot** with the default melanopic EDI scale and no overlay. At 320 × 800 and 390 × 844 CSS pixels, the upper lux labels, including 1,000, 10,000 and 100,000, overlap on each of the three rows. I could pick a date and time, but could not read the light scale reliably. The same scale was legible at 1405 × 800. | Each displayed intensity label should be legible at both phone widths. Preserve the paired dates, midnight marker and right-half selection. |
| **M10-UX-R31 · The distribution chart’s accessible name gives the wrong scope** | Choose **Distributions**, all four groups, all dates and **12:00–13:00**. After inspecting S004, the browser’s accessibility tree named the chart “Distributions for IZTECH_S004 · 23 Jan 2025 using Melanopic EDI in lx and Europe/Istanbul”. Open S001’s row and return. The name now identifies S001 on 25 December, while all four boxes, counts and medians are the same. The accessible name also omits the noon interval. | The name should describe the displayed groups, selected dates and clock interval, with the measurement and units. Changing only the recording open in Day profile should preserve that cohort description. |
| **M10-UX-R32 · Minor. The distribution rows split the participant suffix** | At 320 pixels, use **Jump to the plot summary**. Each row wraps after `IZTECH_S00`, putting the distinguishing digit on a line by itself. Tab and Enter still opened the correct group. | Keep `S001` through `S004` together, as on the accepted exposure-map guide. |
| **M10-UX-R33 · Minor. The source explanation describes the exposure map while viewing distributions** | Open **Plot settings and source** beneath a distribution. Its prose explains equal weighting of recording means, a colour range and dashed summaries. The distribution card says each observed reading counts once and shows boxes with minimum and maximum whiskers. I also saw the map explanation under **Double plot**. | In Explore patterns, describe the selected plot’s readings and date scope in the disclosure. For distributions, make the weighting agree with the summary card. |

### Evidence from the visible routes

- **Across midnight and back.** On S004’s first paired row, I clicked just after noon on the right half of **22 Jan + 23 Jan**. Both appearances of the inspected hour were highlighted. The summary and Day profile showed **23 January, 12:00–13:00, 249 lx from 60 of 60 readings**. Returning to the map outlined one cell on S004’s 23 January row. Clicking it reopened the same hour and value. At 320 pixels I also picked the right half of **23 Jan + 24 Jan**. The summary showed **24 January, 12:00–12:30, 429.7 lx from 30 of 30 readings**.
- **Cohort distributions.** At noon, S002’s median was **144.3 lx across 360 readings**, compared with **69.76 lx across 420** for S001. Clicking S002’s box opened 10 January at noon. Activating S003’s row by keyboard opened 8 January at noon. The controls distinguished the group median from the example date’s observations. Choosing **First three dates** updated all four counts to 180. Returning to **All dates** restored the original counts.
- **Known gap and irregular timing.** The five-minute dataset showed an expected spacing of **300 seconds**, a longest spacing of **600 seconds**, and one missing reading at **08 Jan 12:05**. Activating that row with 30-minute cells opened **59.41 lx from 5 of 6 expected readings**. The irregular dataset showed a longest spacing of **540 seconds** and counted missing values only at retained timestamps. Its timeline used points. The same noon interval opened **64.17 lx from 6 observed readings** with the expected count unavailable. In five-minute cells, noon contained two observed readings and 12:05 contained none.
- **Overlay, prerequisites and replay.** In **IZTECH · daylight and device state**, revision 1, the timeline showed alternating Day and Night bands and named the prepared source, reference coordinates and 0° solar boundary. **Recorded state** showed a single colour keyed to code **0** on both the timeline and double plot. In a saved double plot, changing the plot and overlay and then using **Replay saved view** restored the paired dates, noon interval and STATE layer. On the ordinary IZTECH dataset the trace remained visible. Choosing day/night prompted me to prepare a photoperiod with a documented location. Choosing recorded state explained the required state column.

The shared workbench tabs, summary cards, interval highlight and routes to Day profile and the exposure map carried through to the new views. The phone distribution rows were reachable with the plot-summary jump and keyboard. R31 records the browser-exposed chart name. A spoken screen-reader session and testing on physical phones were outside this browser review.

## Double plot and cohort description retest · 2 December 2026

**Accepted for Johannes’s Slice 3 review on `m10-patterns-011d3e5f4813`. R30 through R33 are closed.** I left a fresh desktop session on the default IZTECH exposure map with four participants, 24 dated rows and one-hour melanopic EDI cells. [Open the reviewed workbench on port 7572](http://127.0.0.1:7572/)

| Finding | Evidence on this build |
|---|---|
| **M10-UX-R30 · Closed** | At both 320 × 800 and 390 × 844 CSS pixels, I could read **0, 10, 1,000 and 100,000 lx** on every S004 date pair. Scrolling inside the plot exposed the last row and the **00:00 next day** axis label. At 390 pixels, Tab focused the plot and Home and End reached both ends. At 320 pixels I clicked the right half of **23 Jan + 24 Jan**. Day profile opened **24 January, 12:00–12:30, 429.7 lx from 30 of 30 readings**. On desktop, selecting noon on the right half of **22 Jan + 23 Jan** highlighted both appearances of the hour and opened **23 January, 249 lx from 60 of 60 readings**. |
| **M10-UX-R31 · Closed** | The distribution chart’s accessible name included all four group IDs, melanopic EDI in lx, noon to 13:00 in Europe/Istanbul, and 24 group-date combinations from 24 December to 26 January. It stayed the same after I opened S001’s example date and returned. Selecting **First three dates** reduced the scope to 12 group-date combinations. Switching to temperature at 09:00–10:00 and removing S004 named the remaining three groups, °C, the new hour and nine group-date combinations. |
| **M10-UX-R32 · Closed** | At 320 pixels the four summary rows wrapped after `IZTECH_`, keeping each suffix from `S001` to `S004` together. From **Jump to the plot summary**, Tab focused the first row and Enter opened S001 on 25 December at noon. |
| **M10-UX-R33 · Closed** | **Plot settings and source** gave a different explanation in each view. Distributions described one contribution per finite reading, the selected clock interval and dates, quartiles in the original units and minimum-to-maximum whiskers. The timeline explained elapsed time and gaps. The double plot explained the repeated local date and breaks at clock-offset changes. Gaps and timing distinguished timestamp spacing from missing readings and explained what can be counted on an irregular stream. |

**Trace styles and overlays.** Light opened as a teal area down to zero. On the prepared S004 timeline, the Day and Night bands remained distinguishable behind the fill. Switching to **Line** removed the fill and preserved the selected result. On the double plot, the uniform **STATE 0** layer, violet midnight line and inspected hour remained visible together. Selecting the right half still gave 249 lx on 23 January. **Points** showed individual readings on the five-minute dataset. Returning to **Area to zero** kept its noon result at **59.41 lx from 5 of 6 expected readings**. The irregular dataset displayed separate points and explained the uncertain timing. Temperature opened as a line.

The phone checks used the in-app browser at the stated CSS dimensions. The accessibility check used the chart name exposed by the browser.

## Distribution windows, overlays and symbol descriptions · 3 December 2026

**Accepted for Johannes’s Slice 3 review on `m10-patterns-8072656a646d`.** R34 is closed. R35 is a minor label clip at 320 pixels. A fresh desktop session opens on the four-person IZTECH exposure map with 24 dated rows and one-hour melanopic EDI cells. [Open the reviewed build on port 7575](http://127.0.0.1:7575/)

| Finding | Reproduction and disposition |
|---|---|
| **M10-UX-R34 · Closed on 7575** | On 7574, keyboard focus on **Recorded state** opened a narrow tooltip over S004’s profile. At 320 pixels it hid part of the participant and date, and Escape left it there. On 7575 I opened **IZTECH · daylight and device state → Day profile**, enabled both overlays and moved focus from **Photoperiod** to **Recorded state**. The description appeared below the controls after half a second, on one line at 1405 pixels and two at 320. The buttons, full date and plot stayed visible while focus remained on the symbol, including after Escape. Tab moved to **About this plot** and cleared the description. Hovering the neighboring symbols replaced the text in the same space and preserved both checked states. |
| **M10-UX-R35 · Minor, open** | At 320 × 800, open the prepared S004 **Double plot** on 24 January and scroll inside the chart to **Sat 25 Jan + Sun 26 Jan**. The right edge cuts through the final letter of the second “Jan”. Both weekdays and day numbers are readable. The summary gives the complete date range, and the same label fitted at 390 pixels on 7574. Allow the full pair label to fit at 320 pixels. |

### Distribution windows and replay

I read these counts from the four group rows in **IZTECH · light glasses → Explore patterns → Distributions**, with all dates selected in Europe/Istanbul. I checked the whole-day and morning rows again on 7575. The remaining windows, drill-downs and replay were exercised on `m10-patterns-62f39373eb7d` on port 7574.

| Local clock window | S001 | S002 | S003 | S004 |
|---|---:|---:|---:|---:|
| Inspected interval, 12:00–13:00 | 420 | 360 | 360 | 300 |
| Whole day, 00:00–24:00 | 10,080 | 8,640 | 8,640 | 7,200 |
| Custom, 06:00–10:00 | 1,680 | 1,440 | 1,440 | 1,200 |
| Custom, 06:00–10:05, five-minute cells | 1,715 | 1,470 | 1,470 | 1,225 |
| Custom, 06:55–06:05 overnight, five-minute cells | 9,730 | 8,340 | 8,340 | 6,950 |

Activating S002’s row by keyboard opened Tuesday 7 January at 06:00–06:05 with 5 of 5 readings. Returning to Distributions restored the 06:00–10:05 window. I then saved the 06:55–06:05 overnight view and changed to one-hour cells. The selectors, chart description and counts all showed the whole day. **Replay saved view** restored five-minute cells, both overnight endpoints and all four original counts. On the earlier `m10-patterns-20bfb20a699c` build at port 7573, I also replayed the daytime 06:00–10:05 window after switching to whole days and one-hour cells.

### Overlay and selection evidence

On 7574, S004’s **Day profile**, **Multi-day timeline** and **Double plot** each showed white daylight, grey night and a separate pink **STATE · 0** band below zero. The weekday stayed visible in the profile title, timeline axis and paired-row headings. Friday 24 January, 12:00–12:30, stayed selected across all three views at **429.7 lx from 30 of 30 readings**. Choosing the line style and a specific comparison date kept the interval and both layers. The comparison for 25 January showed **77.41 lx from 30 of 30**. Clicking noon on the right half of **Fri 24 Jan + Sat 25 Jan** then opened the same Saturday interval and value in Day profile.

Arrow keys changed the plot family, and Space toggled each overlay independently. At 320 pixels I could reach the lower paired dates with End and use **Jump to the plot summary** to reach the result and **Open day profile**. On 7575 I checked the prepared Friday profile and double plot again, including both overlay names, the selected noon interval and the 429.7 lx day result. The phone samples used browser viewport sizes. The counts and measurements above are values displayed by the workbench.

## R35 mobile date heading retest · 3 December 2026

**M10-UX-R35 closed. Accepted `m10-patterns-3802db6106c5` for Johannes’s Slice 3 review.** At 320 × 800 CSS pixels, I opened the prepared S004 double plot on 24 January and used End to reach the last pair. **Sat 25 + Sun 26 Jan** fitted on one line with room after “Jan”. Clicking the Sunday half at noon and opening Day profile showed **Sunday, 26 January 2025, 12:00–12:30**, with 30 of 30 readings. S001’s **Sun 29 + Mon 30 Dec** also fitted.

The showcase has no recording across a month boundary. The programmer reports an R regression for that two-line heading. The other routes retain their 7575 acceptance. I left a fresh desktop session on the opening four-person map. [Open the reviewed build on port 7576](http://127.0.0.1:7576/)

## Two derived state sources · 3 December 2026

**Accepted the added example on `m10-patterns-d2715fb981a3` for Johannes’s Slice 3 review.** On **IZTECH · two derived states → Day profile**, I selected S004 on Friday 24 January 2025, 13:00–13:05 in Europe/Istanbul, and enabled **Photoperiod** and **Recorded state**. Switching **State source** back and forth changed the strip below zero and its legend. The three photopic light categories were 0 to below 10, 10 to below 100, and 100 lx or more. The two sensor temperature categories were below 25 °C and 25 °C or more. Across switches the grey night shading, highlighted interval and mean melanopic EDI of **2,940 lx from 5 of 5 readings** stayed in place.

At 13:00 the light strip showed **100 lx or more** and the temperature strip showed **Below 25 °C**. Selecting each underlying measurement showed a photopic range of **109 to 13,000 lx** and a sensor temperature range of **20.31 to 20.93 °C** for those five readings. The multi-day timeline retained the selected temperature source. Switching back to light there carried the three-category legend into the double plot. Switching to temperature on the double plot and returning to Day profile preserved both overlays and the Friday interval. A fresh desktop session is open on the four-person map. [Open the reviewed build on port 7577](http://127.0.0.1:7577/)
