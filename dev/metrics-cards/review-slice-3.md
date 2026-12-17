# Milestone 12 · Slice 3 independent UX review

## 14 December 2026 · Timing and eligibility on 7654

**Revision requested before Johannes's trial of `m12-timing-c2ad19dfda33`.** R13 is the only acceptance issue. The daily table makes the measurement, times and missing results understandable. The rhythm charts need to distinguish a shortened analysis period from a partial day used in a calculation.

### M12-UX-R13 · Open · Explain the period behind a rhythm point

1. In the [partial-day example](http://127.0.0.1:7654/?sample=partial-days&set=timing), calculate for S002. At 80%, open both rhythm warnings. Each names 12 January. Follow the suggestion to apply 100% in Dashboard, return to Metrics and calculate again.
2. The table gives stability **0.31** and variability **1.93**. Both cells say four complete days were used, 8–11 January. The 7 and 12 January rows show coverage exclusions.
3. In **Scatterplot**, put Stability (IS) on X and Variability (IV) on Y. At 390 × 844 and 1440 × 900 the caption says “0 complete · 1 partial” and the triangle is labelled “Partial”. With all participants, the caption says “7 complete · 3 partial”. The stability dot plot and histogram use the same classification. Select S002's triangle or open **Values and omissions**. The identical four-day note appears twice.

**Impact and requested outcome.** The help says that an included partial day blocks the index. The chart can therefore suggest the recovered result used an ineligible day. Keep the distinction between six-day and shorter recordings. Label what differs directly beside the plot, for example “7 full periods · 3 shorter periods” and “Rhythm indices use complete days only”. Give the dates used once in point details and notes when both axes agree. Preserve distinct reasons when they differ.

**Focused retest.** Check one person and all ten at 100%, both distribution displays, scatterplot, point details and captions at desktop and phone widths. Preserve the seven available pairs at 80%, the ten full periods on the uncut sample and the separate hidden and unavailable counts for ordinary daily metrics. This is a presentation finding. The programmer owns numerical parity.

### Non-blocking improvements

- **M12-UX-R14 · Keep a person open across comparable daily columns.** With **Typical metrics · 15** and all participants, open S006 on the complete sample at 768 × 1024 or S002 on the shortened sample at 1440 × 900. Switch **Table columns** between log means and midpoints, then return. The person closes each time, so comparing the same date requires repeatedly finding and reopening the row. Preserve open people when the same participant and date groups remain available. Switching to Scatterplot and back already keeps the row open. Check changing participant, switching to rhythms and replacing the preset separately.
- **M12-UX-R15 · Clock caption spacing.** In the first, mean and last time columns at 320 × 700 and 390 × 844, the caption ends with “time .” Remove the extra space before the full stop. The window version already reads cleanly.

### Evidence from implemented paths

- **First calculation.** In the [timing example](http://127.0.0.1:7654/?sample=timing), the opening question and five cards gave a clear starting point. For S002, 8 January 2025, the table showed melanopic EDI, half-dose at **11:45**, light-weighted time **13:21:27** and M10 on the original scale **270 lx**, 10:17 through 20:16 inclusive. The separate unitless rhythm row showed **0.255** and **1.9** for 7–12 January. Mixed daily and participant axes explained the grouping mismatch. The two rhythm axes recovered ten pairs.
- **Editing and repeating.** A zero-hour window prompted for 1–23 whole hours. Setting M3 to darkest 5 h, log scale and wrap kept M10 in the saved table and chart until Calculate. A repeated bright window allowed a direct comparison. S006 on 23 February showed 22:52–03:51 with the band split at midnight and a 01:21 midpoint. Switching shelves preserved the calculation. **All seven** on the Barroso card exposed both thresholds, both trimmed means, both spells and circadian variation.
- **Eligibility and recovery.** At 80%, S002's 18 h on 7 January showed **Excluded**. The 20 h on 12 January passed coverage but the daily cards showed **Insufficient** with the full-day requirement. Both rhythm warnings opened beside the results. Other participants retained their results. Applying 100% clearly marked the previous 80% results until recalculation. Applying strict date grouping to stability alone preserved variability at 1.93. Shared strict grouping made both indices unavailable and the daily rows explained the correction. Returning to default grouping restored both.
- **Preset and keyboard.** Replacement kept the previous seven-card calculation labelled. The app disabled Calculate while busy and reported 1.93 s on the first run and 4.29 s for the 15-card run. One Tab reached **View results** and Enter focused Results. All six column groups were reachable, including clocks, log means and midpoints. Tab, Shift+Tab, native selection, Space, Enter, Escape and Cancel worked. Native arrow selection varied with the browser driver. Typing the option's initial and selecting the named option worked. No screen-reader pass.

### Scope and release

Visible in-app browser review on the programmer's frozen local showcase, base `fc05fb4`, LightLogR 0.10.3. Both footers matched. The pinned IZTECH v1.0.1 example uses one-minute readings for ten people over six local dates in Europe/Istanbul. The partial example deliberately shortens six dates. These are screen readings. No live acquisition or production integration. Dashboard, Prepare and Group are limited and Summary and Visualize are previews.

Sampled light and dark modes and CSS viewports **320 × 700, 390 × 844, 768 × 1024, 1024 × 768, 1200 × 820, 1366 × 768, 1440 × 900 and 1600 × 1000**. R10 and R11 remain for the separate final workflow pass.

**Released `m12-timing-c2ad19dfda33` on 7654 from review.** I restored the viewport and verified my only review tab had closed. Other sessions and servers were untouched. Please provide a frozen revision for the R13 retest before the owner trial. Johannes retains the Slice 4 decision.

## 14 December 2026 · Focused retest on 7655

**Accepted `m12-timing-79719f83a7ed` for Johannes to try.** R13, R14 and R15 are closed. No remaining blocker in these paths. The footer matched on all three routes. This review used the same local IZTECH examples and LightLogR 0.10.3. Values below are screen readings. The programmer checked numerical parity separately.

### M12-UX-R13 · Closed

- In the [shortened sample](http://127.0.0.1:7655/?sample=partial-days&set=timing), calculate at 80%, select **All participants** and plot Stability against Variability. Seven pairs appeared and three were unavailable. Applying 100% by keyboard kept the previous 80% results labelled until Calculate. The new S002 table excluded 7 and 12 January and reported four complete days, 8–11 January.
- At **1440 × 900** and **390 × 844**, the scatterplot and both stability distributions explained that rhythms use complete days only. All ten people now had results. Seven had all days complete and three had fewer full days. Hollow squares distinguished the shorter periods from filled circles in both point plots. The histogram used the same categories. Selecting S002 showed **0.31** and **1.93**, the prepared period of 7–12 January and one note for the four days used. **Values and omissions** gave that note once per row. On the phone the table scrolls sideways to Notes, and the selected point shows the dates directly below the plot. The one-person charts retained the qualification.
- The [uncut timing sample](http://127.0.0.1:7655/?sample=timing) showed ten complete pairs and ten complete stability results. In the shortened sample at 80%, **Typical metrics · 15** kept daily coverage distinct. TAT250 against TAT1000 showed 57 of 60 pairs, including three partial days marked by triangles. **Show complete days only** gave 54 shown, three partial days hidden and three unavailable.

### M12-UX-R14 and R15 · Closed

- **R14.** In [Typical metrics · 15](http://127.0.0.1:7655/?sample=six-days&set=typical) at **768 × 1024**, S006 stayed open across log means, midpoints, rhythms and back. On 23 February both views linked M10 **83.1 lx** to **13:48** and the overnight L5 **1.05 lx** to **01:21**. With S002 also open, Space closed S006. After another trip through rhythms only S002 reopened. Changing the participant filter and recalculating each cleared the open rows as intended. S002 also stayed open across column changes on the shortened sample at **1440 × 900**.
- **R15.** At **320 × 700** and **390 × 844**, the first, mean and last time caption read “The dot marks the time.” The window caption still explained the midpoint and band.

**Released `m12-timing-79719f83a7ed` on 7655 from review.** I restored the viewport and verified closure of my only review tab. I left the server and other sessions untouched. R10 and R11 remain for the final styling and workflow pass. Johannes retains the Slice 4 decision.

## 14 December 2026 · Single-participant Overall on 7656

**Accepted `m12-timing-8720cd37d7b6` for Johannes to try.** No new blocker in this focused review. The highlighted Overall row names the person, labels the daily mean and gives the number of contributing days for each metric. The dates remain visible below it.

- **Filter and Prepare.** In the [timing starter](http://127.0.0.1:7656/?sample=timing), Calculate showed S002's half-dose time **12:24**, light-weighted time **13:15:05** and M10 **290 lx**, each for 6/6 days. The midnight example explained the circular clock mean. Stability **0.255** and variability **1.9** appeared separately for 7–12 January. Switching to all participants, S003 and back updated the table without recalculating. Preparing only S002 marked the old revision until Calculate, then gave the same means without a redundant participant selector or weighting choice.
- **Six cards.** Changing M3 to Darkest 10 h and adding Barroso kept the previous result labelled until Calculate. The two daily sections then showed **4.83 lx** and **60.6 lx** for the dark window and bright threshold respectively. Reapplying all recordings and calculating restored the participant filter. Selecting all ten restored the weighting controls and expandable rows. Returning to S002 retained both means and the separate rhythms.
- **Eligibility.** In the [partial-day example](http://127.0.0.1:7656/?sample=partial-days), filter to S002. Tab from the filter through Table to **Use complete days only for means**. Space changed TAT250 from **57.8 min on 5/6 days** to **67.8 min on 4/6** in the same calculation. The checkbox kept focus. The 12 January result stayed visible at **18 min** with “Left out of means”. The 7 January row remained excluded. A pointer click restored the five-day mean. In [timing on the same recordings](http://127.0.0.1:7656/?sample=partial-days&set=timing), all three daily means showed **4/6** with no redundant toggle. The 18 h on 7 January failed the 80% rule. The 20 h on 12 January passed coverage but were insufficient for a full-day metric.

Checked **1365 × 768, 1255 × 800, 1440 × 900, 390 × 844 and 320 × 700** in the visible in-app browser. At phone widths the stacked rows kept the names, units and counts together. Tab and Enter reached Results and returned to the cards. All three footers matched. These are screen readings from the pinned local IZTECH examples. The programmer owns the separate R checks.

**Released `m12-timing-8720cd37d7b6` on 7656 from review.** I reset the viewport and verified my only review tab closed. The owner's 7655 session and all servers were untouched. Johannes retains the Slice 4 decision.

## 14 December 2026 · Folded Overall rows and card focus on 7658

**Accepted `m12-timing-cabbaa5360e3` for Johannes to try.** No new issue in the requested paths. The current design starts with Overall rows folded and preserves open sections and dates across recalculation. This supersedes the earlier opening and reset behaviour.

- **Six-card overview.** In [Timing](http://127.0.0.1:7658/?sample=timing), choose Darkest 10 h on the original lux scale, enable wrap, add the Barroso bright threshold and calculate. S002 had three folded rows. **All participants** showed the two daily clock means **13:35** and **13:50:21**, the dark-window and bright-threshold means **6.42 lx** and **109 lx**, and the separate participant means **IS 0.33** and **IV 1.45** for 10/10 people.
- **Repeat calculation.** Enter opened the first Overall and Space opened S002. Editing M3 to 5 h left the saved 10 h label and values in place until Calculate. The app reported **1 calculated · 5 reused**, then **No changes · All 6 reused** on repeat. Both rows stayed open, with the five-hour interval shown for each date.
- **Focus and return.** Card body clicks for M6 and M1 followed by keyboard Focus on M2 produced one table in that order. Tab and Enter reached Results. The coloured M6 and M1 headings returned focus to their cards. Space removed a card from the comparison. Overview restored the saved sections. The unavailable choices said “3 selected”, “Different groups” or “Different input” after a photopic override. Editing settings and hours and removing M3 left M1 focused. The next calculation reused the five remaining cards.
- **Limited recordings.** On [shortened dates](http://127.0.0.1:7658/?sample=partial-days&set=timing), S002's daily means showed **4/6**. Expanding distinguished 7 January below 80% from 12 January meeting coverage with only 20 h. The folded recording row already showed **Insufficient** and a recovery step. At 320 px, Tab and Enter exposed the warning naming 12 January. The group rhythm means retained **7/10 people** and pointed to participant warnings.
- **Long preset.** [Typical metrics · 15](http://127.0.0.1:7658/?sample=six-days&set=typical) opened with six folded Overall rows. Comparing M11 and M13 brought the overnight level and midpoint together. Returning to Overview restored the open log means and S006's six dates.

Visible review at **1060 × 900, 1440 × 900, 390 × 844 and 320 × 700**. All three footers matched the frozen build on the local IZTECH examples. The values and reuse counts above are UI readings. The programmer checked R parity and worker behaviour separately.

**Released `m12-timing-cabbaa5360e3` on 7658 from review.** I reset the viewport and verified that my only review tab closed. Both owner sessions and all servers were untouched. Johannes retains the Slice 4 decision.

## 14 December 2026 · Categories, Focus and weighting on 7661

**Accepted `m12-timing-825dec417d03` for Johannes to try.** No new issue in the requested paths. I checked the visible interface at **1060 × 1089, 390 × 844 and 320 × 700**. All three footers matched. The values below are readings from the local IZTECH examples. The programmer checked numerical parity separately in R.

- **Finding a metric.** Duration, Level, Timing, Dynamics, History and Spectrum fit in one row at the owner width and two rows on the phone. Both the category tiles and the lower **Add a metric** picker worked. Windows started with mean level under Level and midpoint under Timing. Barroso started with bright threshold under Level, longest bright spell under Duration and circadian variation under Dynamics. Arrow keys switched categories. Escape returned to the lower picker button, and Tab and Enter selected circadian variation.
- **Drafts and Focus.** Changing M6 from bright threshold to longest bright spell left the saved Level heading and **109 lx** under the settings-change notice until Calculate. The result then read Duration and **98.1 min**. On the phone, changing a window from midpoint to mean kept the saved **14:37** until the calculated result became **674 lx**. Focus stayed aligned beside the categories, including M4–M6. Selecting M4 left M5 available and marked the daily cards “Different groups”. Selecting the daily Barroso cards together worked by pointer and keyboard.
- **Six-card comparison.** In [Timing](http://127.0.0.1:7661/?sample=timing), set M3 to Darkest 8 h, original scale, with wrap. Add Barroso from Level, calculate and select **All participants**. With six usable days per person the note explained that only clock means could change. Moving from equal per person to equal per daily result kept half-dose at **13:35** and L8 at **3.79 lx**. Light-weighted time changed from **13:50:21** to **13:50:24**. Both settings kept the same saved calculation.
- **Unequal coverage.** At 80% in the [shortened sample](http://127.0.0.1:7661/?sample=partial-days), TAT250 showed **149.1 / 153.5 min** for equal per person / equal per daily result on 57/60 days. With **Use complete days only for means** it showed **149.7 / 158.9 min** on 54/60. Arrow keys, Shift+Tab, Space and pointer changes updated the explanation and counts without recalculating. In [Timing on those recordings](http://127.0.0.1:7661/?sample=partial-days&set=timing), the same L8 setup gave **3.87 / 4.18 lx** on 54/60 days. The rhythm results retained their separate **7/10 people** and warning cue.

**Released `m12-timing-825dec417d03` on 7661 from review.** I restored the viewport, verified closure of my only test tab and left server control to the programmer. R10 and R11 remain for the final workflow pass. Johannes retains the Slice 4 decision.

## 14 December 2026 · Shelf, clocks and keyboard navigation on 7662

**Accepted `m12-timing-12a88acbbad1` for Johannes to try.** No blocker in the three presentation changes. The footer matched on the [timing starter](http://127.0.0.1:7662/?sample=timing). I used the five default cards and the local six-day IZTECH sample for this visible review.

- At **1120 × 1089**, switching Timing → Dynamics → Timing kept the shelf at 114.2 CSS px high. Selected metrics stayed in place. “Circadian variation” fit on one line above “Barroso metrics” here and at **390 × 844** and **320 × 700**. The accessible name retained both Dynamics and Circadian variation. On phones the fifth tile occupies a third row.
- After Calculate → All participants, I focused M1 and M2 and opened S002. Times and clock tracks lined up across Overall, S002 and the daily rows. Adding M3 kept the desktop columns aligned. The stacked phone view also kept consistent track widths.
- The redundant card links were gone. Tab moved from the selected M2 Focus button to Remove M2. Enter on the M1 and M2 column links returned focus to the matching cards. On the phone, **View results** and **Jump to results** reached the Results heading. Tab then Enter on **Back to cards** reached Selected metrics. **Show overview** restored the full table.

**Released `m12-timing-12a88acbbad1` on 7662 from review.** I restored the viewport and verified closure of my only test tab. The 7661 session and all servers were untouched. Johannes retains the Slice 4 decision.
