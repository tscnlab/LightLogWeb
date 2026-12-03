# Milestone 10 · Slice 4 independent UX review

## Final workbench · 3 December 2026

**Accepted `m10-final-00f48f4986b3` for Johannes’s final review.** The date grid and empty-selection recovery both passed on port 7580 after failing on `m10-final-b3848c634d58` on port 7578. One minor label issue remains at laptop width. I left a fresh desktop session on the opening four-person exposure map with 24 dated rows and one-hour melanopic EDI cells. [Open the reviewed workbench](http://127.0.0.1:7580/)

| Finding | Reproduction and disposition |
|---|---|
| **M10-UX-R36 · Closed. Calendar dates aligned under the wrong weekdays** | On 7578 at 320 and 390 CSS pixels, S017’s May grid placed Tuesday 27 under Monday and wrapped each two-digit date onto two lines. June 1 also appeared under Monday although the selector said Sunday. On 7580 all five May dates fitted on one line beneath the correct weekday at desktop, 320 and 390 pixels. At 320, Tab entered on the selected Wednesday 28. Successive Right arrows moved focus, the checked date and coverage counts through Thursday, Friday and Saturday. **Next local date** moved to Sunday 1 June in the Sunday column and disabled at the end of the recording. |
| **M10-UX-R37 · Closed. Recovery could disconnect a populated session** | On 7578, after replaying a map and changing to the 17-recording source, I selected nine groups, removed the ninth, cleared the remaining eight, then chose S017. Its chip appeared beside the empty-state message and the session disconnected. On 7580 I repeated that sequence. Nine groups produced the eight-group limit message. Clearing the groups produced the empty-selection guidance. Choosing S017 directly restored its six-date map. Its 28 May profile and coverage opened. After adding S005 in **View options**, I could navigate to S005 on 26 January and back to S017 on 27 May in the same session. |
| **M10-UX-R38 · Minor, open. The first map question is clipped at 1024 pixels** | On the full-source exposure map at 1024 × 800 CSS pixels, the closed **Find an interval** selector showed “When is light usually brighte” and cut off the rest. The explanatory sentence underneath was readable. Choosing **When do days differ most?** showed the full second question and updated the guided results. Let the first question fit in the closed control at this width. |

### Evidence on the accepted build

- **Recording navigation and coverage.** S002 and S003 both retained Saturday 11 January at noon. Moving to S004 selected its first recorded date, 22 January. Switching back to S001 selected its last date, 30 December. For S017, moving from 28 to 29 May changed the selected day’s measured zeros from **301 to 313**. The recording total stayed at **1,942**. The five-minute gap example showed **59.41 lx from 5 of 6 readings** at noon on 8 January. Moving back to 7 January showed **0 missing and 780 minutes outside the file** for that day, alongside **1 missing and 1,380 minutes outside** for the recording.
- **Group and individual views.** With all 17 recordings pooled, the whole-day distribution showed **151,200 readings**. Enter on its only row opened S010 on 18 April at midnight, with all 17 recordings available in the individual navigator. Applying participant-by-date grouping instead gave four selected S001 dates, 24–27 December. The profile explained that the navigator includes every date in contributing recordings. I could inspect 30 December and return to the distribution, which still covered the original four dates.
- **Appearance and replay.** One inline **View options** panel presented palette and panel layout on the map, styles and comparisons on Day profile, and recording-level settings on coverage. The familiar plot and summary cards stayed together. Saving a one-column, tall, linear Magma map with source column names, restoring defaults, then replaying recovered those choices. With the full source and four groups displayed, **Full dataset readings** changed the map’s upper limit from **21,410 to 96,330 lx**. Returning to **Plot default** restored 21,410 lx. The page also fitted at 768, 1024, 1200 and 1440 CSS pixels.
- **State sources and saved selection.** On Friday 24 January at 13:00–13:05, S004’s strip and legend switched between three light categories and two temperature categories. Grey night shading and **2,940 lx from 5 of 5 readings** persisted. After changing the date, cell width, height and source, replay restored Friday, five-minute cells, standard height, `temperature.state` and both overlays. The phone timeline retained the temperature legend, and the double plot showed the light legend after switching back.

On the ActLumus ten-second participant profile, the help explained the dashed comparison marks and the count-tile plot showed them. At noon on 29 August the focus and its 30 August comparison each reported 180 of 180 readings. The documented examples did not reach the separate 65,000-slot day-profile fallback in these browser checks. Phone sizes were tested in the in-app browser. All quantities above came from the visible workbench.

## R38 map question retest · 3 December 2026

**R38 closed. Accepted `m10-final-62bc75b97c97` for Johannes’s final review.** On **IZTECH · all 17 recordings → Exposure map** at 1024 × 800 CSS pixels, the closed selector showed “When is light brightest?”, “When are values highest?” and “When do days differ most?” in full, including the question marks.

With melanopic EDI selected, switching to the day-to-day question changed S004’s 14:00 result from a typical-day median of **3,196 lx** to a range of **14,450 lx**. Switching back restored the median and its explanation. With temperature selected, the same round trip changed S004’s **19:00 median of 25.77 °C** to a **15:00 range of 8.025 °C** and back.

The other Slice 4 findings retain their 7580 dispositions. The programmer separately reported a synthetic one-second browser check of the dense-day fallback and direct comparison. I left a fresh desktop session on the opening four-person map. [Open the reviewed build on port 7581](http://127.0.0.1:7581/)

## Shared controls across Visualize tabs · 3 December 2026

**`m10-final-68bc9979af58` passed the functional review. I recommend one layout revision before final approval.** On all four tabs I could recognize the dataset, measurement and participants, with the plot on the left and its interpretation or next action on the right. At 320 CSS pixels the cards stacked in that order. The map and distribution both offered a link directly to the summary. I left a fresh desktop session on the four-person map with 24 dated rows and one-hour cells. [Open the reviewed build on port 7582](http://127.0.0.1:7582/)

### M10-UX-R39 · Open. Shared controls move between tabs

On **IZTECH · light glasses**, select S004 on **Day profile**, then switch to **Explore patterns → Timeline** and back. On desktop, **Time per cell** moves about 160 pixels left into the place occupied by **Dates per group**. **Inspect interval** moves about 415 pixels right to make way for the plot-family buttons. The recording, local date and interval stay selected. At 320 pixels the same four **Display groups** switch from two rows of two on Day profile to four rows of one on Timeline. Repeated tab changes made me look again for controls I had just used.

Keep the shared fields in the same order and position at each width. Give the group selector the same phone width on both tabs, and place the plot-family choices after the shared interval control. The map question, comparison choices and coverage counts can still appear where they apply.

### Checks on this build

- **Distributions.** With Appearance closed, the labelled **Distributions** button led directly to **Clock window**. S004 showed **7,200** readings for **Whole day**, **1,200** for **06:00–10:00** and **900** after moving the start to **07:00**. Restoring 06:00 restored 1,200. Enter on S004’s row opened its day profile at 06:00. Returning to Distributions restored the custom window and counts. I also reached the 1,200-reading row on the phone.
- **Day profile, dates and coverage.** The inline **Boxplots** and **Same calendar date** controls showed S004 and S005 on 26 January at 16:00–16:30. The summary identified S005’s mean as **868.4 lx from 30 of 30 readings** and gave each recording its own minimum, median and maximum. The date arrows moved to 25 January and back with the interval intact. Coverage opened on S004’s selected date.
- **Overlays.** On **IZTECH · two derived states**, S004’s 24 January profile at 13:00–13:05 showed grey night shading and a separate state band below zero. Switching from `light.state` to `temperature.state` changed the legend from three light categories to two temperature categories. Timeline retained the date, interval, both overlays and **2,940 lx from 5 of 5 readings**. Switching its state source back restored the light legend.
- **Appearance.** The map offered scale, range, colours, panel layout, height and source names. Coverage offered height and source names. The explicit **Linear** and **Symlog** choices changed the map key. The symlog key explained the transition at 1 lx. On desktop and at 320 pixels, Escape closed Appearance and returned focus to its button. The phone popover fitted within the viewport, including its last checkbox. All quantities above were read from the visible app.

## R39 retest · 3 December 2026

**M10-UX-R39 closed. Accepted `m10-final-c04227068d1f` for Johannes’s final design feedback.** I left a fresh desktop session on the opening four-person exposure map with 24 dated rows and one-hour melanopic EDI cells. [Open the reviewed build on port 7583](http://127.0.0.1:7583/)

### Shared controls

On the four-person dataset I switched from **Day profile** to **Explore patterns → Timeline** and back, first at 1405 × 800 and then at 320 × 800 CSS pixels. Both views kept S004 on Sunday 26 January 2025 at **16:00–16:30**, and both summaries showed **29,040 lx from 30 of 30 readings**. Measurement, Display groups, Time per cell and Inspect interval held their positions and sizes in both directions. So did the recording and date selectors. The four participant labels stayed in one row on desktop and in the same two-by-two arrangement on the phone. The controls specific to each plot followed the navigator.

On the phone, Measurement and Display groups also kept their positions on the exposure map and recording coverage. Coverage retained S004’s date. Its recording and date selectors sat five pixels higher in the same column at the same width.

### Distribution window

With Appearance closed on the phone, **Distributions → Whole day** showed **7,200** readings for S004. **Custom range → 06:00–10:00** showed **1,200**. The boxplot and summary both named the morning window, and the jump link reached the summary below the plot.

### Appearance

The labelled button sat beside the title on desktop and immediately below it on the phone. At 320 pixels the map popover fitted on screen through the last checkbox. Choosing **Linear** updated the map scale. On both tested widths Escape from inside the popover returned focus to **Appearance**.

## Dates per group and R39 follow-up · 3 December 2026

**Accepted `m10-final-b2dcf8444e69` for Johannes’s final design feedback. R39 stays closed.** I left a fresh desktop map showing all four participants, all 24 dated rows and one-hour melanopic EDI cells. [Open the reviewed build on port 7584](http://127.0.0.1:7584/)

### Dates per group

The filter stayed in the same position at the same width on **Exposure map**, **Day profile** and **Explore patterns → Distributions**, both at 1405 × 800 and at 320 × 800 CSS pixels. Choosing **First three dates** on the map reduced it from 24 dated rows to 12. Day profile retained that choice. With S004’s distribution set to **06:00–10:00**, **First three dates** showed **720 readings** and **All dates** restored **1,200**. The boxplot description kept the morning hours and named the active date range in both cases.

### Day profile and Timeline

I switched from Day profile to Timeline and back on each screen size. **Inspect interval** held its position and showed **16:00–16:30** throughout. Both summaries showed S004 on Sunday 26 January with **29,040 lx from 30 of 30 readings**. Each participant label kept its size and position, with four across on desktop and two per row on the phone.

## Recording, local date and plot choices · 3 December 2026

**Accepted `m10-final-1e0f3e12fbb9` for Johannes’s final design feedback.** I left a fresh desktop session on the opening four-person exposure map. [Open the reviewed build on port 7585](http://127.0.0.1:7585/)

### Desktop navigation

I opened S004 from the map at 1405 × 800 CSS pixels. On **Day profile**, **Recording** and **Local date** shared one row with **Show as**, **Compare with** and **Overlays**. Switching to **Timeline** kept the two selectors in place and put **Plot**, **Show as** and **Overlays** alongside them. The separate date grid was gone in both views. The local-date menu listed the weekday for each of S004’s five dates. I chose Saturday 25 January and used the next-date arrow to reach Sunday 26 January, where the arrow disabled. Switching to Timeline kept **16:00–16:30** and the summary of **29,040 lx from 30 of 30 readings**.

### Phone navigation

At 320 × 800 CSS pixels, Recording and Local date each occupied a line with their arrows. The labelled plot choices wrapped beneath them and the page fitted the screen. On Timeline I used the previous-date arrow and selected **Points**. Returning to Day profile kept Saturday 25 January, **16:00–16:30** and **405.9 lx from 30 of 30 readings**. I could select **Boxplots** and **Same calendar date** from the wrapped controls. Moving to Sunday updated the focus and S005 comparison together. The optional specific-date selector also fitted within the phone width.

## Overlay help and phone navigator · 3 December 2026

**The phone navigator passed on `m10-final-0601ed8e8ab8`. One minor help-alignment issue remains at 390 CSS pixels.** I left a fresh desktop session on the opening four-person map for Johannes. [Open the reviewed build on port 7586](http://127.0.0.1:7586/)

### Help beside the overlays

On S004’s Day profile at 1405 × 800, **About this plot**, **Photoperiod** and **Recorded state** shared the same vertical centre. Enter opened the plot explanation. Escape closed it and returned focus to the help button. The icon also sat alongside the two overlays at 320 pixels.

**M10-UX-R40 · Minor, open. Help wraps onto a line by itself at 390 pixels.** In a fresh 390 × 844 session, choose S004’s guided row on the four-person map. On Day profile, the overlay buttons share a row with **Compare with**, while the help icon sits alone at the left edge of the next row, 48 CSS pixels below their centres. I reproduced this in two sessions. The icon still opened the help. Keep it with the overlay buttons when the group wraps.

### Phone navigator

At both 320 and 390 CSS pixels the navigator filled the available content width. **Recording** and **Local date** each had a full row with both arrows visible. I advanced S004 from 22 to 23 January and switched to S003 and back. The plot followed the selected recording and date, **14:00–15:00** stayed selected, and the page fitted both widths.

## R40 retest · 3 December 2026

**M10-UX-R40 closed. Accepted `m10-final-f09ae87dc7ec` for Johannes’s final design feedback.** I left a fresh desktop map showing four participants, 24 dated rows and one-hour melanopic EDI cells. [Open the reviewed build on port 7587](http://127.0.0.1:7587/)

### Day profile help

At 390 × 844 CSS pixels, I opened S004 from the map’s guided comparison. **About this plot** sat immediately to the right of **Recorded state**, on the same row as both overlay buttons. Enter opened the explanation and Escape returned focus to the help button. The three controls also stayed together at 320 × 800 and 1405 × 800.

### Timeline at 1,280 pixels

**Recording**, **Local date**, **Plot**, **Show as** and **Overlays** fitted on one row, both with a 1,280-pixel content area and in a 1,280-pixel browser window with a scrollbar. Selecting **Points** kept S004 on Wednesday 22 January at **14:00–15:00**.
