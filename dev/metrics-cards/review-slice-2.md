# Milestone 12 · Slice 2 · Independent review

## 10 December 2026 · Original pass on 7638

**Revision requested on [`m12-scalar-4481d72436da`](http://127.0.0.1:7638/).** The paired cards and saved results make it possible to explain one person's exposure without knowing a function name. Three issues need a focused retest before the owner trial.

### Findings for the programmer

- **M12-UX-R07 · High · Open. A quick second axis choice can be lost.** With the three defaults calculated, open Scatterplot. From X = TAT250 and Y = TAT1000, choose X = TAT1000 and immediately Y = Level 13 h. At 1440 × 900 the settled Y and plot used TAT250. At 1366 × 768, append First or last time, choose Last at ≥250 lx, calculate and start from the two defaults. Select Level 13 h then LLiT250 in quick succession. Both choices appeared, then Y reverted to TAT1000. These two new choices were distinct from both original axes. I also reproduced the reset with seven cards at 1054 × 1089. Waiting for X to finish before changing Y worked. Preserve the last valid choice on each axis and keep the plot, labels, point selection and omissions consistent. Recheck swaps, equal axes, renamed and removed cards, grouping and repeat calculations.
- **M12-UX-R08 · Medium · Open. The lower picker can return focus below the screen.** At 1054 × 1089, start at the top with three defaults. Tab from M3 through Remove and Settings to the visible lower **Add a metric** (y = 1004 to 1050). Enter, four Tabs and Enter append **First or last time**. The heading appeared at the bottom, but focus stayed on the displaced opener (y = 1229 to 1275). The First/Last control started at y = 1141. The next Tab skipped the new card and reached **About these categories**. At 320 × 700, append Recorded time, reopen the picker and append First or last time. Focus settled at y = 816 to 863 and Tab jumped to **Jump to results**. Bring the appended card and keyboard focus into view together, with its settings next in the forward path. Keep Escape returning to the opener, upper insertion first, and repeated additions usable.
- **M12-UX-R09 · Medium · Open. Sparse histogram bars have no readable count.** Calculate the defaults at 50%, select all participants, then Distribution, Level 13 h and Histogram. At 1054 × 1089 and 320 × 700 the four bars had a vertical scale labelled only **0**. Filtering to S002 also gave a full-height bar and only zero on the count axis. The caption gives the overall sample size. A reader has to infer individual bin counts. Show a positive integer tick at the observed maximum or print counts on the bars. Recheck a single observation, complete-only filtering, multiple counts per bin and narrow screens. The one-observation caption also had a doubled full stop before the unavailable count.

### Visible evidence

- **First result and limits.** At 1054 × 1089 the eight choices, three starter cards and the full-day comparison were together. For IZTECH_S002 on 8 January 2025 the table showed 24 h of melanopic EDI, 44 min at ≥250 lx, 32 min at ≥1,000 lx and 6.84 lx as the highest level for 13 h total. On the morning of 9 January, 0 min at ≥1,000 lx and **Insufficient** for 13 h were distinct. The latter explained 12 usable hours. With Dashboard at 80%, both short dates showed **Excluded** and the reason in the table and in **Values and omissions**. The full day survived.
- **Editing.** Upper tiles prepended and the lower picker appended. On 8 January, Between from 250 up to but excluding 1,000 lx showed 12 min. Equal endpoints produced a specific M1 correction and preserved the saved comparison. At or below 1,000 lx showed 1,408 min. First/Last at ≥250 lx gave 11:13 and 17:39. I also tried Between and ≤ for timing, both level directions, Disparity index (0.188) and Recorded time (1,440 min). The low 6 h result explained its 0 lx. A custom name persisted, a duplicate gave a correction, clearing resumed automatic naming, and a repeated TAT250 retained its M6 identity. The saved names, directions and durations stayed in place during edits.
- **Groups and recovery.** With Participant applied in Prepare, Default added local date. A strict Recorded time card showed 2,880 min for S002 across dates. Mixing this with a daily card explained why the scatterplot could not match groups. Shared strict gave four pairs. Pooling expressed totals in person-minutes and explained why timing and disparity needed one recording. A person filter left the pool identified as all participants. Other cards remained available. Empty preparation and removal of the last card both preserved the saved result with a way back. Reapplying S002 and adding a new card recovered.
- **Views and feedback.** Dots and scatter points identified the person and date, including coincident observations. Filtering cleared the prior point detail. The 13 h view accounted for four of twelve dates and explained the eight omissions. One card gave an instruction to add a second for Scatterplot, and Distribution still worked. The disabled **Calculating** button and status appeared during work. The app reported 0.42 s on the initial owner-size run, 0.21 to 0.39 s on sampled repeats and 0.43 s for seven cards on the narrow screen. These are displayed times.
- **Protected paths.** R05 and R06 remain closed. At 390 × 844 with three cards and 320 × 700 with seven, a single Tab after Calculate reached **View results**. Enter focused Results, Tab reached **Back to cards**, and returning put Calculate one Tab away. A draft gave **View previous results**. **Total time (h)** and the saved **Highest level for 13 h total** remained legible. Calculating a 6 h draft updated the chart and its explanation together.

**Evidence boundary.** I used the visible in-app browser, keyboard and pointer on the [four local 48 h IZTECH excerpts](freeze.md), both themes and CSS sizes 320 × 700, 390 × 844, 768 × 960, 1024 × 800, 1054 × 1089, 1200 × 800, 1366 × 768, 1440 × 900 and 1600 × 1000. Values here are screen readings. The [programmer's direct R and worker checks](slice-2.md) cover parity and injected failures. I did not induce a worker failure. Summary and Visualize remain previews. Further metrics, presets, integration and export are outside this pass. The [six-slice contract](../metrics-vision/review-contract.md), final styling and workflow review and Johannes's gates remain in force.

**Release.** I verified the footer, reset the viewport, closed my test tab and checked it was gone. **`m12-scalar-4481d72436da` on 7638 is released from review.** I left the owner tabs on 7633 and 7636 untouched. The programmer manages server and worker cleanup.

## 10 December 2026 · Focused retest on 7639

**Revision requested on [`m12-scalar-b22438bf5629`](http://127.0.0.1:7639/).** The chart selection fix passes. R08 and R09 still need a frozen revision before the owner trial.

**M12-UX-R07 · Closed by visible evidence.** All three rapid changes now settled on the requested pair, with matching selectors, definitions and plots. I repeated TAT1000 against Level 13 h at 1440 × 900, Level 13 h against LLiT250 at 1366 × 768 and the seven-card switch from FLiT≤250 and Recorded time to Disparity index and TAT250 at 1054 × 1089. Swapping axes worked. Choosing one card twice hid the plot and asked for a different card on one axis. At 390 × 844 I used Tab, Shift+Tab, arrows and Enter to swap Bright and Recorded time through that state. The corrected plot returned with 12 pairs.

- **Repeat use.** Editing 13 h to 6 h preserved the saved 13 h axis and four pairs. Calculate changed the target and displayed 12 pairs. Complete days only showed four. Dots and Histogram followed the selected metric. Renaming TAT1000 to Bright affected the axis only on Calculate. Removing the X card retained the chosen Y and supplied a valid X. With one card the app explained how to get a scatterplot. Distribution remained available. At 320 × 700 adding M8 and calculating restored M3 against M8 on the first try.
- **Grouping.** A daily axis paired with strict Participant gave a specific correction. Matching strict groups restored four pairs. Pooling made the single-recording requirement clear for Disparity index. Recorded time against TAT1000 gave one pooled observation. Returning to daily groups restored all 12 pairs.
- **M12-UX-R08 · Still open.** At 1054 × 1089 with a calculated table, appending First or last time again left the focused button below the viewport at y = 1229 to 1275. The next Tab went to **Show results for** and skipped M4.
- **M12-UX-R09 · Still open.** The Level 13 h histogram still showed **0** as its only count tick with four observations and with one at 1054 × 1089. I also saw it at 320 × 700. The one-observation caption still had the doubled full stop.

**Release.** The footer confirmed `m12-scalar-b22438bf5629` on the same local IZTECH example. I reset the viewport, closed the sole retest tab and verified its removal. **7639 is released from review** for the programmer's cleanup check. Both Slice 1 tabs remain untouched. Please return a frozen R08/R09 revision for a focused pass including the R07 axis swap and R05 results shortcut.

## 10 December 2026 · Focused retest on 7640

**Accepted for Johannes to try on [`m12-scalar-8fa3c404218c`](http://127.0.0.1:7640/).** R08 and R09 are closed by visible evidence. R07 remains closed. No open Slice 2 acceptance findings remain.

**M12-UX-R08 · Closed.** At 1054 × 1089, I opened the lower picker near the bottom of the screen, pressed Enter on First or last time and saw a focus outline on the appended M4. Tab reached its Comparison control, then the threshold, Remove, First/Last and Settings. Adding another card and removing it by keyboard returned focus to Selected metrics, with Calculate next. I repeated the append by pointer with a saved table. At 320 × 700 I appended Recorded time, then opened the picker again near the bottom edge. The new timing card settled in view at y = 16 to 273. Tab and the arrow keys let me change its comparison to At or below immediately. Escape returned to the visible opener. Repeated additions, appending after removal, rebuilding an empty list and prepending Disparity index all kept the intended order.

**M12-UX-R09 · Closed.** At both 1054 × 1089 and 320 × 700, the Level 13 h histogram labelled 0 and 1 for the four full days and for S002 alone. The single-observation caption read cleanly. The omissions table showed 6.84 lx on 8 January and explained that the other two dates had 12 h usable against 13 h needed. The all-participant TAT250 histogram marked its tallest bin at 9. With complete days only it marked 3. The sparse scale was also readable in dark mode at 1366 × 768.

**Regression checks.** Rapidly selecting TAT1000 and Level 13 h, reversing them, choosing the same card twice and recovering all preserved the requested axes or displayed the correction. The seven-card switch from timing and Recorded time to Disparity index and TAT250 also held. At 320 × 700 with three and seven cards, one Tab from Calculate reached View results. Enter focused Results and the next Tab reached Back to cards. The seven-card run reported 0.40 s in the app. The saved total-duration wording remained clear.

**Try it.** Calculate the defaults, choose **IZTECH_S002** and read 8 January. Use the lower **Add a metric** to append **Time by light level**, choose **Between**, leave 250 and 1,000 lx and calculate again. The table showed 12 min in that range alongside 44 min at ≥250 lx and 32 min at ≥1,000 lx. In **Distribution**, choose **Level 13 h** and **Histogram**. Open **Values and omissions** to see why one date contributes. These are screen readings from the same four local IZTECH excerpts. The programmer's R checks and the scope limits above still apply.

**Release.** After resetting the viewport I verified the direct Metrics entry, three defaults, 50% minimum and matching footer. I closed the review-only tab and verified it was gone. **`m12-scalar-8fa3c404218c` on 7640 is released from review** for the programmer to manage for the owner trial. The owner's Slice 1 tabs were untouched. Johannes decides whether to proceed to Slice 3. The separate final styling and workflow review still follows feature and integration acceptance.

## 10 December 2026 · Timing and settings refinement on 7642

**Accepted for Johannes's later trial on `m12-scalar-2afc7ef4e624`.** No new acceptance findings. At 1140 × 1089, 390 × 844 and 320 × 700 I checked the revised cards and results. **Comparison** in Settings updated duration, level and timing titles. Saved names, table values and chart labels followed only on Calculate. An invalid range kept the previous chart and explained how to correct it. Escape returned to the lower picker opener. Keyboard append focused the new card, and I could set **Time to report** and **Comparison** with Tab, arrows and Enter.

**Try after restart.** Append **First, mean or last time** from the lower picker. In Settings select **Mean**, calculate and choose IZTECH_S002. On 8 January 2025 I read **12:47:27** at ≥250 lx and **13:57:55** after switching to **Between** from 250 to under 1,000 lx and recalculating. The explanation covered dated timestamps and times between readings. Distribution and Scatterplot used local time. The same-range scatterplot details paired 13:57:55 with 12 min. At ≥1,000 lx, 9 January showed **No match** beside a valid zero-minute duration, and the other two dates still plotted. These are UI readings. The programmer verified numerical parity separately.

**Release.** I confirmed the footer, reset the viewport and verified my review tab was closed. **`m12-scalar-2afc7ef4e624` on 7642 is released from review for shutdown.** I left 7640 and all server cleanup to the programmer. No owner trial was opened.

## 14 December 2026 · Card order and scatterplot refinement on 7643

**Accepted for Johannes to try on `m12-scalar-ff7e5582e132`.** No blocking findings in the revised paths. I reviewed the [frozen showcase](slice-2.md#card-order-and-scatterplot-refinement) in the in-app browser at 1256 × 1000, 390 × 844 and 320 × 700 with the four local IZTECH recordings. These are screen readings. Direct R checks remain separate.

**Adding and editing.** The new order supersedes the earlier top-first preference. Upper tiles and the full-width lower picker both appended and focused the new card. I mixed pointer and keyboard additions, repeated the same metric, used Escape to return to the opener and removed cards. After removing M3 and M7 the list and saved chart choices read M1, M2, M4, M5, M6, M8, M9. Editing M5 from TAT500 to **Bright time** at 600 lx preserved the labelled 500 lx comparison and fit until Calculate. Recalculation retained M5 on X, M2 on Y and the selected line. On the phone, View results and Back to cards still worked in one Tab from Calculate and Results respectively.

**M12-UX-R10 · Non-blocking timing observation.** At 390 × 844, open the lower picker after calculating, choose Time by light level and send Enter and Tab back to back before the field appears. Focus can reach **Add a metric** ahead of the new threshold. Shift+Tab returns through Settings and Remove to the field. On one long mixed list I also saw the top of M11 and M12 clipped after insertion. A fresh replay of that list kept both in view. Normal keyboard additions, including short Enter presses of 75 to 140 ms, reached the threshold with its label visible. For the final workflow pass, recheck rapid additions with a slower response and keep the new field and label together as the card appears.

**Coverage and comparison.** S002 on 9 January showed 12 h of 24 h. At the 50% minimum, the observed result was 0 min at ≥1,000 lx while Level 13 h said **Insufficient** with 13 h needed and 12 h usable. At 80%, both short dates showed **Excluded** and the saved 8 January values remained. The scatterplot explained equal weight per pair and that one person could contribute multiple dates.

**Try it.** Calculate the defaults at 50%, open **Scatterplot** and select **Show regression line**. TAT250 against TAT1000 showed 12 pairs, Pearson r = 0.932 and R² = 0.869. **Show complete days only** gave four pairs, r = 0.923 and R² = 0.852, and cleared the selected partial point. Swapping axes redrew the line and reversed S002's 8 January point detail from 44 and 32 min to 32 and 44 min. Changing views retained the comparison. With only one pair, constant Recorded time on either axis or a clock axis, the plot kept the points and explained why no fit was available. Restoring a valid comparison restored the selected line.

**Release.** I checked the footer, reset the viewport, closed my only review tab and verified it was gone. **`m12-scalar-ff7e5582e132` on 7643 is released from review.** The owner's active 7642 session was untouched. The programmer manages the servers. Johannes retains the Slice 3 decision.

## 14 December 2026 · Daily summaries and scatterplot legend on 7644

**Accepted for Johannes to try on `m12-scalar-3b49729cd5c8`.** No new findings in these paths. I checked both local IZTECH v1.0.1 examples at 1256 × 1000 and 390 × 844. These are screen readings. The programmer checked numerical parity separately.

**[Six-day example](http://127.0.0.1:7644/?sample=six-days).** Calculate showed ten expandable participant rows and an overall daily mean of **149.5 min, 41 min and 16.7 lx** for TAT250, TAT1000 and Level 13 h. The table explained equal weight per person. S002 showed **52.8 min, 20.7 min and 6.48 lx**. Tab and Shift+Tab moved between people. Space and Enter opened and closed the six dates with focus visible. The 10 January row explained its 0 lx. **Show results for** S002 gave the same dates. Returning to all participants restored the collapsed overview. The phone repeated each setting beside its value.

**Daily values and timing.** Scatterplot used 60 daily pairs, with Pearson r = 0.428 and R² = 0.183. Adding **First, mean or last time** at ≥250 lx gave 59/60 days with a match overall. S007 showed 5/6. Opening that row on the phone revealed five clock times and **No match** on 2 March with the reason.

**[Four-person example](http://127.0.0.1:7644/).** In Scatterplot, TAT250 against TAT1000 showed four complete and eight partial pairs. I clicked the regression and complete-day checkboxes directly at both widths. The legend stayed below the plot and dropped the partial marker when only the four complete days remained. With complete-only cleared and Y set to **Level 13 h**, the longer notice identified eight unavailable pairs. The four plotted pairs showed **r = 0.960 and R² = 0.922**. The notice, legend and statistics stayed readable on the phone. **Values and omissions** explained 13 h needed against 12 h usable alongside the available durations.

**Release.** Both footers matched. I reset the viewport and verified both review tabs were closed. **`m12-scalar-3b49729cd5c8` on 7644 is released from review.** I left the owner's 7643 session untouched and server control with the programmer. R10 remains for the final workflow pass. Johannes retains the Slice 3 decision.

## 14 December 2026 · One-minute MDER controls on 7646

**Accepted for Johannes to try on `m12-scalar-a6bd2fb31575`.** No blocking findings. In the [six-day example](http://127.0.0.1:7646/?sample=six-days), add **Melanopic DER**, calculate and open **One-minute MDER values**. At 1256 × 1000, Tab reached **Person and date** (60 options), **Local hour** (24), then the minute table. S013 on 27 April showed 23:00 through 23:59. Rapid changes settled on S002, 8 January, 21:00 through 21:59. Filtering to S013 closed the detail. Reopening offered just its six dates and all 24 hours. The last hour matched the earlier display. Returning to everyone restored 60 dates. The [short example](http://127.0.0.1:7646/) kept its combined selector, ending at S004, 24 January, 11:00 through 11:59.

**M12-UX-R11 · Non-blocking phone readability.** At 390 × 844 both selectors fit, but the minute table initially cut off the MDER heading and decimals. Tab into the table and Right Arrow revealed the full ratios while moving the time out of view. In the final styling pass, keep local time and the full ratio visible together, for example by wrapping the measurement headers or keeping the time column fixed during horizontal scrolling.

**Release.** These are UI observations on the two local IZTECH examples. The programmer checked numerical parity separately. I verified both footers, reset the viewport and confirmed both review tabs had closed. **`m12-scalar-a6bd2fb31575` on 7646 is released from review.** The owner's 7643 session was untouched. Server control remains with the programmer.

## 14 December 2026 · Partial days at 80% on 7647

**Accepted for Johannes to try on `m12-scalar-641c12ef0269`.** No blocking findings. At 1256 × 1000 and 390 × 844, I calculated the defaults in the [partial-day example](http://127.0.0.1:7647/?sample=partial-days). The app identified the deliberately shortened recordings. The saved table kept the 80% minimum and showed **54 complete, 3 partial included and 3 excluded by coverage**. Each overall result showed 57/60 days. The text explained equal weight for included days within each person and for people overall.

**Open S002, then S005.** S002 showed 18 h on 7 January as excluded and 20 h on 12 January as observed only. S005 showed 19 h 12 min on 21 January at **80%**, with results of 124 min, 54 min and 19.3 lx. On 26 January, 19 h 11 min at **79.9%** gave an exclusion reason for each metric. The times and reasons stayed readable on the phone. Tab, Enter and Space worked on the desktop rows. Returning from Scatterplot preserved the expanded S002 row and saved minimum.

**M12-UX-R12 · Non-blocking chart caption.** For TAT250 against TAT1000, **Show complete days only** changed 57 pairs to 54. At both widths the caption reported 54 of 60 shown and 3 unavailable, leaving the three hidden partial pairs implicit. **Values and omissions** distinguished “Partial day hidden” from “Excluded”. In the final workflow pass, add “3 partial days hidden” beside the unavailable count so both reasons are clear before opening the details.

**Release.** I reviewed only this local IZTECH route. Direct R checks remain with the programmer. I verified the footer, reset the viewport and confirmed my sole review tab was closed. **`m12-scalar-641c12ef0269` on 7647 is released from review.** The owner's 7643 and 7646 sessions were untouched. The programmer manages the servers.

## 14 December 2026 · R12 recheck on 7648

**M12-UX-R12 · Closed on `m12-scalar-8cbb0a9725aa`.** Accepted for Johannes to try. In the [80% partial-day example](http://127.0.0.1:7648/?sample=partial-days), **Show complete days only** changed the scatterplot from 57 of 60 pairs to **54 shown, 3 partial days hidden and 3 unavailable**. The caption and accessible chart description agreed. At 1256 × 1000 and 390 × 844 the counts were readable without clipping. Switching off and back on restored each caption.

**Release.** I checked only R12, verified the footer, reset the viewport and confirmed my review tab had closed. **7648 is released from review.** I left 7643, 7646 and all servers untouched.

## 14 December 2026 · Complete days in table means on 7650

**Accepted for Johannes to try on `m12-scalar-a22dcef3f4ae`.** No new findings. In the [80% partial-day example](http://127.0.0.1:7650/?sample=partial-days), the shaded background, border and prominent **Overall** label separated the summary from the participant rows at 1256 × 1000 and kept all three summary values together at 390 × 844.

**Calculate and open S002.** Shift+Tab reached **Use complete days only for means**, initially off. Space changed overall TAT250 from 149.1 min (57/60 days) to 149.7 min (54/60), and S002 from 57.8 min (5/6) to 67.8 min (4/6). Focus stayed on the checkbox, S002 stayed open and the results remained on Calculation 1. The 12 January row kept its 18 min and added **Left out of means**. The 7 January row still said **Excluded** and explained the 80% minimum. Space restored the original values and counts.

**Switch views.** With the table restricted to complete days, Scatterplot still showed 57 pairs. With only the chart filter selected, the chart retained 54 pairs while the table used 57 days and kept S002 expanded. These are screen readings. The programmer checked numerical parity separately.

**Release.** I verified the footer, reset the viewport and confirmed my only review tab had closed. **`m12-scalar-a22dcef3f4ae` on 7650 is released from review.** I left the owner's 7643, 7646 and 7648 sessions and all servers untouched.

## 14 December 2026 · Overall weighting and coverage wording on 7652

**Accepted for Johannes to try on `m12-scalar-937f29e465d9`.** No new findings. In the [partial-day example](http://127.0.0.1:7652/?sample=partial-days), calculate and open S002. Shift+Tab reached **Overall mean**. The arrow keys changed the weight. Shift+Tab and Space toggled **Use complete days only for means**. These are TAT250 screen readings from Calculation 1. The programmer checked numerical parity separately.

| Days used | Equal per person (default) | Equal per daily result | S002 with either weight |
| --- | ---: | ---: | ---: |
| All eligible (57/60) | 149.1 min | 153.5 min | 57.8 min (5/6) |
| Complete only (54/60) | 149.7 min | 158.9 min | 67.8 min (4/6) |

S002 stayed expanded across changes and view switches. The 12 January result remained visible with **Left out of means** when appropriate. Scatterplot initially kept 57 pairs with the table restricted to complete days. After I selected the chart filter and restored the table defaults, the chart retained 54 pairs.

**Readability.** The checkbox aligned vertically with the view buttons at 1256 × 1000 and 1054 × 768. It wrapped below them at 390 × 844 and 320 × 700 with both weighting choices readable. The coverage line separated 54 complete days, three partial days meeting the 80% minimum and three below it. **How it works** explained the shortened dates, weighting example and fixed duration scale. The table kept its 0 to 485 min scale. Escape returned focus to the help button.

**Release.** I verified the footer, reset the viewport and confirmed my only review tab had closed. **`m12-scalar-937f29e465d9` on 7652 is released from review.** I left the owner's 7643, 7646, 7648 and 7650 sessions and all servers untouched.
