# Guided workbench · independent Slice 1 review

**Revision required before owner handoff.** Reviewed frozen build `m10-guided-4f9b51168d32` on 1 December 2026 in a fresh in-app browser session. The heatmap supports a meaningful four-person comparison. Two issues affect the interpretation of the recording selected from it. [Frozen candidate](http://127.0.0.1:7541)

## Open findings

**M10-UX-R02 · The minute and coverage plots need readable axes.** From the default map, select S004 under “When is light usually brightest?”. The Day profile opens on 22 January at 14:00–15:00. I could see the points, gridlines, highlighted hour and axis titles. I could not read clock times along the horizontal axis or light levels along the vertical axis. Choose **Check recording coverage**. The colours and counts distinguish measured zero, low light, missing, and time outside the file, but the strips have no legible dates or clock ticks. The selected-date arrow looks like a speck. A reader can quote the selected hour's mean from the adjacent card but cannot read the time and magnitude of a different peak or locate a dark stretch by date and hour.

Reproduced on a 1440 CSS-pixel page, on a 390-pixel profile and on 320-pixel coverage. The profile also showed the problem with photopic illuminance and a linear scale. For acceptance, show readable clock and light-level ticks on the minute plot, and clock ticks, dates and a clear selected-date marker on coverage. Recheck both scales, the auxiliary channel and the dated heatmap labels.

**M10-UX-R03 · Changing the date window moves the inspection to another person.** Open S004's default peak on 22 January. Under **Adjust view**, change **Dates in comparison** to **Last three dates per person**. The profile moves to S001 on 28 December. Then select S004 on 26 January and choose **First three dates per person**. The profile moves to S001 on 24 December, although the date selector still offers S004 on 22, 23 and 24 January. The heading identifies the new person, but the date-only action gives no reason for replacing S004.

For acceptance, keep the inspected participant when that person still has eligible dates and identify the replacement date when the inspected day falls outside the new window. Recheck the day readout, coverage marker and outlined map cell after both window changes.

**M10-UX-R04 · Nonblocking improvement to empty-state guidance.** On a populated Day profile, clear all participants under **Adjust view**. The yellow status identifies the recovery. The plot title, plot body and three places in the interval card repeat the instruction, while the blank chart reserves its full height. Coverage also repeats the message. One instruction beside the filters and a compact empty result would make recovery easier, especially on a phone. Selecting one person with Space restored the result. **Restore defaults** brought back all four maps.

## What worked

- The opening table made the heatmap interpretable on first use. With hourly melanopic EDI, the typical brightest hour starts at noon for S002 and S003, at 14:00 for S004 and at 15:00 for S001. The panels give each person's own dates and year. The shared legend gives mean light in lx, and the header gives Europe/Istanbul. The visible settings name `LightLogR::gg_heatmap`.
- Under **When do days differ most?**, S004 opened on 26 January at 14:00–15:00 with a displayed mean of 14,508 lx. The link opened 25 January at the same hour with 55 lx and led back to the brighter date. Both showed 60 of 60 minutes observed. Clicking the bright S002 cell for 9 January at noon also opened that date and hour. Returning outlined the inspected cell.
- For S004 the coverage counts showed 300 positive minutes below 1 lx, 2,772 measured zeros, zero missing melanopic minutes and 2,880 minutes outside the file. The auxiliary channel showed 7,200 missing minutes and the same outside-file count. These are readings from the app. The supplied primary channels contain no internal missing interval to inspect.
- Melanopic and photopic measures, 60-, 30- and 15-minute bins, linear and symlog scales, participant filtering and the comparison overlay all updated on repeat use. The filtered 15-minute profile kept its person, date, interval and light scale on return through Prepare and Group. Both pages identified the fixed data basis. The planned views disclosure labelled the later plot families.
- Forward and reverse Tab connected the date and interval controls. Arrow keys and Return changed the inspected interval. Enter opened the guided row and both contrast dates. Space changed a checkbox. At 390 CSS pixels the jump link moved focus and scroll to **Compare patterns**. The map or the downstream views were sampled at measured widths of 320, 390, 768, 1024, 1200 and 1440 CSS pixels. The viewport override was cleared. The keyboard evidence covers the exercised paths.

The four-slice plan gives each stage a distinct outcome and gate. R01 belongs to the historical four-profile opening screen. The next frozen review can focus on R02 and R03 and their return paths. Independent acceptance opens Johannes's feedback on the vision.

## Follow-up · 1 December 2026

**Accepted for Johannes’s Slice 1 vision feedback.** The footer identified frozen build `m10-guided-e9ac72902a2a` on port 7542. I closed R02, R03 and R04 in the running workbench. A separate fresh tab opened with all four heatmaps, 24 participant-days, one-hour bins and the default brightest-hour question. [Open the reviewed build](http://127.0.0.1:7542/)

| Finding | Independent visible evidence |
|---|---|
| **R02 · Closed** | At 1440 CSS pixels, S004’s profile showed clock ticks from 00:00 through 24:00. The symlog axis separated 0, 1, 10 and higher powers of ten. Switching to linear showed 0, 20,000 and 40,000 lx for the same day. The 390-pixel profile retained readable clock and lux ticks. On coverage, I could read the 21–27 January rows and follow the actual border around the selected strip at 390 pixels on the melanopic channel and 320 pixels on the missing auxiliary channel. The five clock labels were close together at 320 pixels but remained distinguishable. The heatmap row labels, panel years and local clock ticks also remained readable. |
| **R03 · Closed** | Starting from S004 on 22 January at 14:00–15:00, choosing the last three dates kept S004 and that hour. The notice named 24 January as the nearest included date. Coverage outlined 24 January, and the map outlined the 14:00 cell on the first of its three rows. Manually selecting 26 January moved the coverage border to the 26th. Choosing the first three dates then named the move from 26 to 24 January, kept S004 and 14:00–15:00, outlined the 24th in coverage and marked the same hour on the last heatmap row. |
| **R04 · Closed** | With all people cleared, each detail view showed one compact recovery message beside **Adjust view**. I tested Day profile on desktop and Recording coverage at 320 CSS pixels. In each, I reopened **Adjust view** with Return, tabbed to S001 and pressed Space. The day plot and the recording counts reappeared on their respective screens. |

As a check on the guided route, Enter on S004’s default comparison row opened 22 January at 14:00–15:00. The interval card showed 3,196 lx and 60 of 60 minutes observed. This was a targeted retest of the revised screens. The viewport override was cleared before the fresh owner tab opened. The next decision is Johannes’s feedback on the vision.

## Owner-requested plot and coverage revision · 1 December 2026

**Revision required.** I reviewed frozen build `m10-guided-e2c5adebc7a2` on the four-person local route. The two dated areas support the requested comparison. Hex bins on the default scale can give the opposite impression about an observed dark interval. [Reviewed build on port 7543](http://127.0.0.1:7543/)

| Finding | How to reproduce and what to recheck |
|---|---|
| **M10-UX-R05 · Blocking. Hex bins fill the light axis at every hour on symlog.** | Open S004 on 26 January, choose 30 minutes, **Hex bins**, **No comparison** and the default symlog scale. Click 04:00–04:30. The card reports 0 lx and 30 of 30 minutes observed. A dark column fills the chart from 0 to 100,000 lx at that time, just as it does at the bright afternoon peak. The highlighted interval also disappears behind the fill. **Count tiles** confines those early readings to the baseline. Switching Hex bins to linear shows a baseline and separate afternoon peaks. Returning to symlog reproduces the full-height columns. Recheck that occupied hexagons show where the readings fall and that the selected interval is visible on each scale. |
| **M10-UX-R06 · Keyboard users cannot open every dated coverage strip.** | With S004 selected, coverage draws 21–27 January. In a fresh session the date picker lists only 22–26 January. With **First three dates per person** it lists only 22–24 January. Tab moves from **Adjust view** to **Channel to inspect** and then **Return to day profile**, skipping the strips. Clicking grey 21 January opened the explicit outside-file state. Clicking 26 January under the three-date filter opened its measured profile. Recheck that a keyboard user can open both kinds of date while preserving the map window and inspected interval. |
| **M10-UX-R07 · Minor. Clock labels run together on a 320-pixel profile.** | At 320 CSS pixels, open **Area to zero** for S004 on 26 January with a specific comparison. The five clock labels from 00:00 to 24:00 touch, making them read like one string. At 390 pixels there is space between them. The interval selector, plot legend and values remain readable at 320 pixels. Fewer labels on the narrow plot would allow a reader to locate an afternoon peak by eye. |
| **M10-UX-R08 · Minor. A specific comparison starts on a different participant.** | In a fresh session, choose **When do days differ most?**, open S004 on 26 January, and choose **A specific date** for the first time. The selected reference is S001 on 25 December, although S004 has a reading on 25 January. The chart names the reference accurately and manual selection works. Recheck that this day-to-day route initially offers the nearest other date for the inspected person. |

**Interactions to preserve.** On the 1440-pixel desktop, the map’s fixed bands changed the colours and showed six labelled ranges from under 1 to 10,000 lx and above. The guide still showed S004’s 14:00 peak at 3,196 lx. On 26 January, clicking the 16:00–16:30 interval in **Area to zero** moved the stripe, selector and readout together. The teal solid-edged profile and the ochre dashed profile for 25 January both filled to zero. The card showed 29,036 lx on the 26th, 30 of 30 minutes observed, and 406 lx on the 25th. Switching the reference gave a median of 294 lx across S004’s four other dates and 102 lx across four equally weighted people and 23 other participant-days. Turning comparison off removed the reference. Points, Line, interval Boxplots and Count tiles each redrew. The boxplot explanation identified the middle 50% and median, while the card identified its statistic as the mean.

S004’s light-channel counts were 4,428 above zero, 2,772 measured zeros, zero below zero, zero missing and 2,880 outside the file. The auxiliary channel showed zero present, 7,200 missing and 2,880 outside. Its strip instruction explicitly names the melanopic profile that a click opens. From light coverage, 23 January at 04:00 opened 0 lx with 30 observed minutes. Returning outlined that date. Grey 21 January instead named the 22–26 January recording limits and offered a way back. At 390 CSS pixels, clicking 26 January under the first-three-date filter opened the real 16:00 profile and labelled it outside the selected heatmap dates. At 320 pixels, keyboard type-ahead in **Inspect interval** changed the paired profiles to 04:00. Both sampled phone layouts fit the page after the charts finished resizing.

These are displayed values from the frozen build. The four primary recordings contain no below-zero reading or internal missing interval to inspect visually. The auxiliary channel supplies a genuine example of a missing channel. Disposition applies to this candidate and the Slice 1 feedback gate.

## Corrected hex bins and keyboard date selection · 1 December 2026

**Accepted for Johannes’s Slice 1 vision feedback.** The footer in a fresh browser session identified `m10-guided-0d80faa75e9a`. The misleading hex display and the keyboard gap are resolved. One minor issue with the clock labels at 320 pixels remains. The opening tab is ready with all four participants, 24 participant-days, one-hour bins and the brightest-hour question. [Open the reviewed workbench on port 7544](http://127.0.0.1:7544/)

| Finding | Evidence on this freeze |
|---|---|
| **R05 · Closed** | I opened S004 on 26 January, chose **Hex bins** and **No comparison**, then inspected 04:00 on a 1440-pixel page. At 15, 30 and 60 minutes on both symlog and linear, the early-morning hexagons lay along zero, the afternoon peaks occupied separate light levels, and the inspected interval was visible. At 04:00 the card reported 0 lx with 15 of 15, 30 of 30 and 60 of 60 minutes observed at the respective widths. The bin widths visibly changed the horizontal detail. |
| **R06 · Closed** | With **First three dates per person** selected, S004’s map window covered 22–24 January. In coverage I used Space, the Down arrow and Return to select 26 January. Three Tabs and Return opened its day profile at the preserved 16:00–16:30 interval. It said the date was outside the selected heatmap dates and showed 29,036 lx and 30 observed minutes. I used the same keys to select **27 Jan 2025 (outside file)**. The coverage outline moved to the grey 27 January row. Opening it named the 22–26 January recording limits and showed **Outside file**. The Up arrow and Return restored 26 January and its measured value. Returning to the map still showed the first three dates and 12 participant-days. |
| **R08 · Closed** | On first entering **A specific date** from S004’s guided 26 January profile, the picker and legend both chose S004 on 25 January. With 30-minute bins and **Area to zero**, clicking 16:00 on the plot moved the stripe, selector and interval card. The solid teal profile and dashed ochre profile both filled to zero. The card reported 29,036 lx on 26 January and 406 lx on 25 January. |
| **R07 · Open, nonblocking for owner feedback** | In the paired area view at 320 × 800 CSS pixels, the five clock labels still run together. The same profile at 390 × 844 had visible space between the ticks. The selector, legend and both dated values remained readable at both widths, and the pages fit horizontally after rendering. |

I also revisited the map’s six fixed bands and the phone coverage counts. The S004 light channel showed 4,428 above zero, 2,772 measured zeros, zero below zero, zero missing and 2,880 outside the file. The auxiliary channel showed 7,200 missing and 2,880 outside. The earlier results for the other comparison modes, boxplots, count tiles and direct strip clicks are recorded under port 7543. The four real primary recordings still provide no negative value or internal missing interval to inspect. This acceptance opens owner feedback only. Later implementation, a push and deployment are separate decisions.

## Final phone clock labels · 1 December 2026

**Accepted for Johannes’s Slice 1 vision feedback. M10-UX-R07 is closed.** The footer identified frozen build `m10-guided-1d4050b3785e`. The opening map showed S001, S002, S003 and S004 across 24 participant-days, with one-hour bins and the brightest-hour question. A fresh tab with that opening is ready for Johannes. [Open the reviewed workbench on port 7545](http://127.0.0.1:7545/)

| Measured viewport | What I could read and do |
|---|---|
| **320 × 800 CSS pixels** | From **When do days differ most?**, I opened S004 on 26 January, chose 30-minute bins, **Area to zero** and **A specific date**. It offered S004 on 25 January. The clock axis showed three clearly separated labels, 00:00, 12:00 and 24:00. Clicking the afternoon peak selected 16:00–16:30 and moved the shaded interval. The card showed 29,036 lx on 26 January, 30 of 30 minutes observed, and 406 lx on 25 January. |
| **390 × 844 CSS pixels, same session** | The axis restored the 06:00 and 18:00 ticks with visible space between all five labels. The date pair and selected half hour survived resizing. Using the keyboard in **Inspect interval**, I selected 04:00–04:30. The card showed 0 lx for both dates and 30 observed minutes for 26 January. Both page widths fit without horizontal scrolling once the charts rendered. |

R05, R06 and R08 retain their 7544 dispositions. On this freeze I also saw the 04:00 symlog hexagons at zero, opened the grey 27 January date by keyboard at the preserved half hour, and confirmed the outside-file message gave S004’s actual recording limits of 22–26 January. The full bin-width and filtered-date checks are recorded in the 7544 review above. All findings from the guided workbench review are closed for this gate. The next decision is Johannes’s feedback on the vision.

## Revised comparisons, missing readings and recording coverage · 2 December 2026

**Accepted for Johannes’s Slice 1 vision feedback, with one minor help-control finding.** I reviewed frozen build `m10-guided-501cf45a6721` on a 1405 × 800 CSS-pixel desktop and at 390 × 844 and 320 × 800 phone widths. A fresh tab opens on the original readings for S001–S004 across 24 participant-days, with the mask off. [Open the reviewed workbench on port 7546](http://127.0.0.1:7546/)

**Day profile and comparisons.** I followed **When do days differ most?** to S004 on 26 January. The profile opened in **Area to zero**. Only the inspected day was filled. The comparison appeared as a dashed line both for the median on S004’s other dates and for the measured profile of 25 January. The legend named each individual series by participant and date. **Show as**, **Compare with**, the specific-date selector when needed, and the help button appeared above the plot. I switched through Area to zero, Points, Line, Boxplots and Count tiles. Each redrew at the selected interval. Those five options were the complete menu.

For 16:00–16:30 on 26 January, **Same calendar date** found S005 even though the opening map contained S001–S004. The help text says it looks across the source dataset, which the handoff identifies as 17 people. Both means were based on 30 observed minutes. The statistics below are the entries I read from the interval card and its aligned **Min**, **Median** and **Max** columns. All values are melanopic EDI in lx.

| Person and date | Interval mean | Min | Median | Max |
|---|---:|---:|---:|---:|
| S004, 26 January | 29,036 | 41 | 584 | 82,034 |
| S005, 26 January, same-date comparison | 868 | 334 | 771 | 2,356 |
| S004, 25 January, specific-date comparison | 406 | 17 | 146 | 2,725 |

On S001’s 25 December profile, the same control said that no other participant recorded on that date. The selected day’s area and statistics stayed visible. The reference line, legend entry and table row cleared. At 320 pixels the dates, both rows of the S004/S005 table and all three statistics remained readable without horizontal scrolling.

**Switchable missing-data example.** On S004, 24 January, 10:00–10:30, the original melanopic mean was 7,145 lx with 30 of 30 minutes observed. **Adjust view → Mask readings above 5,000 lx** identified the active example in a banner. The card changed to 489 lx with 21 of 30 minutes observed. The displayed min, median and max changed from 2.7, 640 and 48,154 lx to 2.7, 564 and 1,095 lx. The removed peaks left visible breaks in the area and line. **Show original readings** restored the original coverage, mean and extrema at the same date and time. The missing minutes in this example arise from the selected mask.

**Recording coverage.** Clicking the body of the 25 January strip and then the text label for grey 27 January kept coverage open. The violet diamond moved beside the bold date while every status strip kept the same height. On the masked light channel, **Missing** showed 18 minutes for 24 January and 127 for the overview. On 25 January the same columns showed 0 and 127. On exterior 27 January, **Outside file** showed 1,440 and 2,880. Selecting the auxiliary channel there showed 0 and 7,200 missing. At 390 pixels clicking the 24 January label changed the auxiliary counts to 1,440 and 7,200 missing, with zero outside-file minutes on that day. **Open day profile** was a separate action. It preserved 10:00–10:30 for both the recorded day and the explicit outside-file state. Restoring the original light readings brought the two missing counts for 24 January back to 0 and 0.

**M10-UX-R09 · Minor. Plot help stays over the chart after Escape or a second click.** Tab from **Compare with** to **About this plot**. The explanation opens and describes the active comparison. Press Escape while focus remains on the button. The help stays visible on both desktop and at 390 pixels, where it covers much of the plot. A second pointer click on the same button also leaves it open. Tab to the next control or click the heading to dismiss it. Let Escape and a second activation dismiss the help in place. The phone interaction used the in-app browser’s pointer at phone width. Physical touchscreen behaviour remains unverified.

R09 is nonblocking for this feedback session. This review opens the owner’s decision on the Slice 1 vision only.

## Plot help dismissal · 2 December 2026

**Accepted for Johannes’s Slice 1 vision feedback. M10-UX-R09 is closed.** The footer identified frozen build `m10-guided-322326ef57fb`. I left a fresh tab on the original four heatmaps, S001–S004 across 24 participant-days, with one-hour bins and the brightest-hour question. [Open the reviewed workbench on port 7547](http://127.0.0.1:7547/)

- **Desktop, 1405 × 800 CSS pixels.** On S004’s 26 January Day profile, Tab from **Compare with** opened **About this plot**. Escape dismissed the explanation and left keyboard focus on the help button. Enter reopened it, and a second Enter closed it with focus still there. Starting from the day heading, two successive pointer clicks on the button also opened and closed the help.
- **Phone width, 390 × 844 CSS pixels.** On S004’s same-date comparison with S005, a click opened the comparison-specific help above the chart. A second click uncovered the plotted lines and kept focus on the button. I repeated the keyboard route. Escape closed the help in place, and the next Tab reached **Inspect 24 Jan at the same time**. The selected interval remained 16:00–16:30, with 29,036 lx for S004 and 868 lx for S005. This was an in-app browser pointer and keyboard check at phone width. Physical touchscreen behaviour remains unverified.

The 7546 findings on the comparisons, missing-data example and recording coverage carry forward. All recorded findings are closed for this owner feedback gate.

## Comparison groups and five-minute cells · 2 December 2026

**Superseded before owner handoff.** I reviewed frozen build `m10-guided-442da0e1c680` on a 1405 × 800 CSS-pixel desktop and at 390 × 844 and 320 × 800 phone widths. The interval table, five-minute display and card backgrounds worked on the documented one-minute recordings. The map legend and the wording for complete intervals were referred to the next freeze. [Reviewed build on port 7548](http://127.0.0.1:7548/)

**Comparison readout.** I chose S004 on 24 January, 10:00–10:30, and enabled **Mask readings above 5,000 lx**. The focus stayed at 489 lx from 21 of 30 minutes as I changed **Compare with**. Its min, median and max were 2.7, 564 and 1,095 lx. The rows below are the comparison values shown in the app. Each statistic is in lx.

| Compare with | Observations in the comparison | Min | Median | Max | Plotted reference or other day’s mean |
|---|---|---:|---:|---:|---:|
| All selected people | 23 participant-days, 690/690 min | 0 | 23 | 4,567 | 70 |
| Other dates for this person | 4 participant-days, 120/120 min | 0.02 | 39 | 4,567 | 128 |
| Same calendar date | S005, 24 January, 30/30 min | 76 | 135 | 267 | 145 |
| A specific date | S004, 25 January, 30/30 min | 15 | 27 | 75 | 39 |

**No comparison** left only S004’s row and removed the dashed series and its legend entry. With a group selected, the caption explained that each row pooled observed minutes. The help distinguished those minutes from the equally weighted dashed reference. Selecting 25 January as the focus brought the partly observed 24 January into the comparison. The group row then showed 681/690 minutes from 23 participant-days, while the reference used 22 complete intervals.

**Fully masked focus.** With five-minute display cells, S004 on 24 January at 10:25–10:30 showed **No readings**, 0 of 5 observed, and `n/a` for each focus statistic. S004’s four other dates still supplied 20/20 minutes and min/median/max of 46/138/4,567 lx. **All selected people** supplied 115/115 minutes and 0/40/4,567 lx. The header continued to identify one-minute measurements.

**Appearance.** The solid swatch, dashed sample and inspected-interval key lined up with their labels. At 390 pixels the labels wrapped into separate, readable lines. Both the interval table and recording-coverage table shared the surrounding card colour, with light rules separating their rows. The coverage table still showed 18 missing minutes for the selected day and 127 for the overview.

- **M10-UX-R10 · Continuous map scale lost its interior labels.** With 30-minute cells and symlog selected, the masked desktop and phone maps showed only 0 and 4,000 lx. The unmasked map showed only 0 and 30,000 lx. The endpoints and grey-incomplete explanation were legible. With no values inside the gradient, I could not read an intermediate light level from its colour. Recheck interior labels, endpoint spacing and the linear scale on the replacement build.
- **M10-UX-R11 · Clarify the unit of completeness in the grouped reference.** The 70 lx explanation described “23 complete participant-days” while inspecting a single half hour. The relevant requirement is a complete interval on a contributing day. Recheck the sentence with the partly observed date both inside and outside the comparison group.

## Final candidate · 2 December 2026

**Accepted for Johannes’s Slice 1 vision feedback.** I reviewed frozen build `m10-guided-334111ba7498` in the visible in-app browser. R10 and R11 are closed. A fresh owner tab opens on the original melanopic EDI readings for S001–S004 across 24 participant-days, with one-hour cells, Europe/Istanbul time and the brightest-hour question. [Open the reviewed workbench on port 7549](http://127.0.0.1:7549/)

**M10-UX-R10 · Closed.** From **Exposure map**, I selected 30-minute cells and left **Use light-level bands** off. I checked the labels under the continuous gradient with the original readings, then used **Adjust view** to mask readings above 5,000 lx and change the light scale. These are the labels I could read, from left to right.

| Readings | Scale | Viewport width in CSS pixels | Visible labels in lx |
|---|---|---|---|
| Masked | Symlog | 1405, 390 and 320 | 0 · 10 · 4,000 |
| Original | Symlog | 1405 and 390 | 0 · 10 · 1,000 · 30,000 |
| Masked | Linear | 1405 | 0 · 2,000 · 4,000 |
| Original | Linear | 390 | 0 · 15,000 · 30,000 |

Both endpoints stayed inside the gradient’s width. On the masked symlog map at 320 pixels, there were 98 and 110 CSS pixels of clear space on either side of the 10 lx label. Across the combinations above, the closest pair was 1,000 and 30,000 lx on the original symlog map, with 25 CSS pixels between their text boxes. The grey-cell explanation remained legible at both phone widths, and the settled map fit without horizontal scrolling. These phone checks used the in-app browser at 320 × 800 and 390 × 844 CSS pixels.

**M10-UX-R11 · Closed.** With the mask active, I followed S004’s row from the map, chose **24 Jan 2025**, **10:00–10:30** and **All selected people**. The focus mean was 489 lx from 21 of 30 minutes. The group row showed 690/690 observed minutes across the other 23 participant-days, with a minimum of 0, median of 23 and maximum of 4,567 lx. Below it, the 70 lx dashed reference was described as weighting the four contributing people equally and using 23 complete intervals.

Choosing **25 Jan 2025** at the same time put the partly observed 24 January into the comparison. The table still included its available readings and showed 681/690 minutes across 23 participant-days. Its median moved to 24 lx. The separate 70 lx reference now reported **22 complete intervals**. This made it clear which readings contributed to each summary. These values were read from the running app.

The 7548 findings on the other comparison choices, the fully masked five-minute interval, the day controls and both sidebar tables carry forward. The recordings reviewed here have a one-minute sampling interval. Other source intervals belong to Slice 2. Johannes’s feedback on this local vision is the next decision in the four-slice plan. Work on later slices, a push and deployment each require separate authorization.

## Same-date comparison before S004’s recording · 2 December 2026

**Accepted for Johannes’s Slice 1 vision feedback.** The footer and handoff identify frozen build `m10-guided-6fcf66458f6e`. I left a fresh tab on the four original heatmaps for S001–S004 across 24 participant-days, with one-hour melanopic EDI cells and Europe/Istanbul time. [Open the reviewed workbench on port 7550](http://127.0.0.1:7550/)

**M10-UX-R12 · Closed.** From S004’s guided row, I selected 30-minute cells, **10:00–10:30**, **21 Jan 2025 (outside file)** and **Same calendar date**. The Day profile gave S004’s recording dates as 22–26 January and labelled the interval **Outside file**. Its minimum, median and maximum each showed `n/a`. The next row named S005 on 21 January and showed a minimum of 77, median of 140 and maximum of 248 lx. The text below gave S005’s mean as **144 lx from 30 of 30 minutes**. Recording coverage also showed all 1,440 minutes of 21 January outside S004’s file. Opening that day from coverage let me inspect S005 for the same half hour.

**Clearing and returning.** Choosing **No comparison** removed S005 from the header and table and cleared its mean. S004 stayed on the outside-file date. Re-selecting **Same calendar date** and switching to 24 January kept the comparison and showed S005’s new mean of 145 lx. I then chose **All selected people**, enabled the 5,000 lx mask, and moved from 24 to 21 January and back. The date changes preserved the group and the half hour. On return, S004 showed 489 lx from 21/30 minutes. The group row showed 690/690 minutes across 23 other participant-days, with minimum 0, median 23 and maximum 4,567 lx. The separate reference was 70 lx.

These are values read from the running app. The 7549 legend, card and responsive findings carry forward. This acceptance opens owner feedback on the local vision only.

## Five-minute map labels and recording dates · 2 December 2026

**Accepted for Johannes’s Slice 1 vision feedback.** The footer and handoff identify frozen build `m10-guided-610cfea1bbca`. I left a fresh tab on the original one-hour melanopic EDI heatmaps for four people across 24 participant-days. [Open the reviewed workbench on port 7551](http://127.0.0.1:7551/)

**M10-UX-R13 · Crowded symlog labels resolved.** On the exposure map, I chose **5 minutes**, left **Use light-level bands** off and enabled **Mask readings above 5,000 lx**. The continuous legend showed 0, 10, 100 and 1,000 lx on a 1405-pixel desktop and at 390 and 320 CSS pixels. At 320 pixels I measured 31 CSS pixels of clear space between 100 and 1,000. The gradient continued beyond 1,000 and omitted the crowded 5,000 tick. Its accessible label gave the full range of 0 to 5,000 lx. I also opened **Plot settings and source** with the keyboard and found `fill_limits` of `[0, 5000]` on desktop and at 320 pixels. On the masked linear scale at 320 pixels the ticks were 0, 2,500 and 5,000. Restoring the original readings on symlog displayed 70,000 lx at the end alongside 100 and 1,000.

**M10-UX-R14 · Coverage dates and end-strip navigation resolved.** With the mask active, I chose **Recording coverage** and **S003 · 09 Jan 2025**. The selector and strips both began on 7 January and ended on 12 January. The date selector also offered 24–30 December for S001, 7–12 January for S002 and 22–26 January for S004. The former padded 21 January route for S004 belongs to the historical 7550 build.

| S003 coverage in minutes | Selected 9 Jan | Overview, 7–12 Jan |
|---|---:|---:|
| Above zero | 999 | 5,847 |
| Measured zero | 419 | 2,748 |
| Below zero | 0 | 0 |
| Missing | 22 | 45 |
| Outside file | 0 | 0 |
| Total minutes | 1,440 | 8,640 |

Clicking the **12 Jan** strip left coverage open, moved the violet diamond and bold date to the last row, and showed 14 missing minutes for that day and 45 for the overview. **Open day profile** took me to S003 on 12 January at the previously selected **10:00–10:05**, with a mean of 13 lx from five of five minutes. Back on 9 January, **Show original readings** cleared both missing counts. The measured-zero counts stayed at 419 and 2,748. These are readings from the app.

**M10-UX-R15 · Nonblocking, finding the upper limit on a phone.** When the 5,000 lx tick was suppressed, the visible legend explained the grey cells and symlog scale. It gave no cue about where to find the upper limit. The keyboard route worked, but it required finding `fill_limits` in the settings JSON. A plain-language colour range in the existing disclosure would make that route easier to use.

The live recordings span whole local days. Partial first and last dates and a wholly missing interior day are separate cases in the programmer’s cropped-source R regression. This review covered the visible full-day route. [Cropped-source regression](verify-data.R)

## Slice 1 closeout · 2 December 2026

**Accepted. M10-UX-R16 is closed.** I reviewed frozen build `m10-guided-52936a6ed850` in the in-app browser and left the desktop tab on Johannes’s annotated example. [Open the reviewed workbench on port 7552](http://127.0.0.1:7552/)

On **Exposure map**, I selected **Melanopic EDI**, **15 minutes**, the continuous **Symlog** scale and **Mask readings above 5,000 lx**. At 1405 × 800 and 320 × 800 CSS pixels, I could read **0, 1, 10, 100 and 1,000 lx** in order. The 1 lx tick matched the legend’s explanation of where the scale changes from linear to logarithmic. At 320 pixels the clear space on each side of the 1 lx label was 46 CSS pixels.

With the mask applied, the crowded **4,000 lx** scale maximum was omitted from the tick labels at both widths. The gradient’s accessible label gave the full 0–4,000 lx range, and **Plot settings and source** showed `fill_limits` of `[0, 4000]`. With the original readings, **50,000 lx** appeared as a separate rightmost label at both widths alongside all five other values. R15 remains a nonblocking note about finding a hidden maximum on a phone.

This completes the independent Slice 1 review. Johannes authorized the programming chat to continue with Slice 2 once the correction was integrated. Slice 2 will have its own frozen build and review.

## Final Slice 1 setup and session check · 2 December 2026

**Accepted and closed on frozen build `m10-guided-60bca508f937`.** Both in-app browser tabs showed this build in the footer. The owner tab is open on the original one-hour measurements for S001–S004 across 24 participant-days. [Open the reviewed workbench on port 7553](http://127.0.0.1:7553/)

In the first tab, I selected 15-minute melanopic EDI cells, enabled **Mask readings above 5,000 lx** and kept the continuous symlog scale. At 1405 CSS pixels I could read **0, 1, 10, 100 and 1,000 lx**. The accessible range ended at 4,000 lx and its crowded upper tick was omitted. The 320-pixel spacing check carries forward from 7552. R16 stays closed. R15 remains a nonblocking note about finding a hidden maximum on a phone.

With that tab still open, a second fresh tab started with **1 hour** selected and the mask unchecked. It displayed all four heatmaps and S004’s original brightest-hour result of 3,196 lx at 14:00. I temporarily chose **15 minutes** in the second tab to compare the same measurement and cell width across sessions. Its original scale ended at **50,000 lx**, and S004’s guided row showed **4,584 lx at 14:00**. Returning to the first tab, I still saw the mask banner, the **4,000 lx** range and **517 lx at 11:00** for S004. I restored the second tab to its one-hour opening.

I also sourced `app.R` from the checkout root in R 4.6.1 with Shiny 1.15.0. Calling `guided_vision_app()` returned a `shiny.appobj` and the computed build ID matched both footers. The map summaries and recording-coverage summaries each use a session-scoped cache in the server function. Johannes’s authorization for the programming chat to continue with Slice 2 stands.
