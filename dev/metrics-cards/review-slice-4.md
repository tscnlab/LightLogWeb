# Milestone 12 · Slice 4 independent UX review

## 14 December 2026 · Episodes and series on 7663

**Revision requested before Johannes tries `m12-episodes-613a074e6a28`.** R16 is the acceptance issue. Keep the shared Timeline. Comparing the intervals against the measured minutes answered the opening question without requiring a function name. The main risk is mistaking a previous measured zero for a reading in an unrecorded part of the hour.

### M12-UX-R16 · Open · Give feedback when a selected time has no observation

1. In the [shortened example](http://127.0.0.1:7663/?sample=partial-days&set=episodes), Calculate at 80%. Choose IZTECH_S005, 21 January 2025, **Selected hour** and **04:00**. Open **Minute values and interval membership**. The first entry is 04:48. The measured line begins there at 0 lx.
2. Select the line near 04:53, then click inside the plot at 04:30 at the same height. At 1365 × 768 the caption continued to read “21 Jan 04:53 · measured 0 lx”. At 390 × 844 a tap in the gap after selecting 04:55 or 04:50 likewise left the previous zero visible. With no prior selection the gap left the general prompt unchanged.
3. The old timestamp is still present, but there is no feedback that the requested time falls outside the recording. The same hour contains both missing minutes and genuine zeros. A user following “Select a time on the plot” has to check the table to tell what happened.

**Requested outcome and retest.** Replace the old readout on a gap click with the requested local time and a brief explanation such as “04:30 · No reading. Recording starts at 04:48”. Keep the real zeros selectable. Check gap → measured zero → gap → measured zero on desktop and phone, then change hour, date and view. Preserve measured values, interval membership and the keyboard route through the minute table. This concerns visible feedback. The table and line already show the correct distinction.

### Non-blocking improvements

- **M12-UX-R17 · Label the scope of totals when zooming.** On the same S005 hour, the cards above an empty pair of event lanes show **8 pulses · 125 min** and **14 episodes · 113 min**. Those totals cover the date. The selector says “Selected hour” and the cards give no explicit time scope. A similar case on the full sample was S002, 9 January at 09:00 with M1 breaks set to zero, **5 pulses · 60 min** above an empty lane. Label the totals and interval lists “Whole period” and identify the visible hour by the plot. Preserve the full-period figures when changing the hour or zooming to events. Check both widths from R16.
- **M12-UX-R18 · Identify smoothed lines directly.** On the [full sample](http://127.0.0.1:7663/?sample=episodes), compare two History cards with 30 and 90 minute half-lives using Focus. At 1200 × 820 and 390 × 844 both History headings have the same category colour. The top borders carry the two trace colours, and only measured light has a line key. A point click and the minute table identify both results, but following one curve relies on colour. Add a compact card ID and line sample with a distinct stroke for each series. Check reversed Focus order, mixed events and series, both themes and phone fit.

### Evidence from implemented paths

- **First calculation.** Calculate → S002 → 8 January 2025 → Timeline → Selected hour → 11:00. The display identified melanopic EDI in lx, Europe/Istanbul, 24 h of 24 h and the 80% minimum. At ≥250 lx for at least 2 min, M1 allowed breaks up to 8 min with a 25% limit and showed **5 pulses · 47 min**. M2 allowed no breaks and showed **6 episodes · 42 min**. M3 showed **1,440 readings**, a 90 min half-life and a zero start at local midnight.
- **Interpretation.** The pulse from 11:13 through 11:47 spans two episodes with boundaries at 11:12:30–11:20:30 and 11:25:30–11:47:30. The disclosure explained the half-minute edges. A click at 11:23 showed **159 lx** measured and **211.7 lx** smoothed. The keyboard-scrollable minute table showed **Yes** for M1 and **No** for M2. Moving the hour cleared the old point. Linear and log scales and event zoom worked.
- **Draft, recovery and repeat.** A half-life of zero prompted for 1 to 1,440 whole minutes and kept the saved 90 min result. I corrected it to 30, set M1 breaks to zero and added a second pulse and smoothing card. The prior calculation stayed labelled until Calculate. The app disabled Calculate while busy and reported **7.77 s** on the first run, then **2.73 s · 4 calculated · 1 reused**. S002, 8 January, 11:00 stayed selected. M1 changed to **6 pulses · 42 min** and 11:23 changed to **No**. The repeated pulse still included it. Focus showed **563.6 lx** and **211.7 lx** for the two half-lives at 11:23. Raising only M4 to 100,000 lx produced **0 pulses · 0 min** and “No matching intervals in the observed minutes”. Four other cards were reused.
- **Eligibility.** On the shortened sample at 80%, S002 on 7 January showed **Excluded** beside all three results at 18 h. On 12 January, 20 h qualified for **4 pulses and 4 episodes**, each 14 min, marked “Observed minutes only”. M3 said **Insufficient** and explained the complete-day requirement. The available hours ended at 19:00, with a final minute at 19:59. Table showed **4 of 6 groups have a series** and distinct reasons on both dates. S005's 19 h 12 min qualified on 21 January. The 19 h 11 min on 26 January were excluded.
- **Views and return.** Table and Scatterplot had separate complete-day controls. S002's daily means went from 5/6 to 4/6 with 12 January still inspectable. Scatterplot went from five pairs to four, one hidden and one unavailable. Distribution and Scatterplot offered the event counts. Table directed users to Timeline for the series. Switching to Table and back kept the selected date and hour. Changing M3 to photopic illuminance kept M1's saved melanopic result, marked M3 “Different input” in Focus and made the separate photopic timeline reachable from Overview.
- **Layout and keyboard.** I sampled light and dark modes at **320 × 700, 390 × 844, 768 × 1024, 1024 × 768, 1200 × 820, 1365 × 768, 1440 × 900 and 1600 × 1000** CSS pixels. The shorter monitor showed the first summaries before scrolling to the plot. Phone shelves wrapped to two columns. At 320 px the five minute-table columns fit and the page stayed within the viewport. Category arrows, Enter to add, Tab to the new threshold, Escape back to the lower picker, Space for Focus and scale, Page Down in the minute table and the stacked results and return links worked.

### Scope and release

Both footers matched the frozen build and LightLogR 0.10.3. The programmer supplied the freeze on dev `fc05fb4` plus local showcase files and the pinned offline Didikoglu et al. (2025) IZTECH v1.0.1 example, CC BY 4.0, ten people × six dates of one-minute readings. The second route deliberately shortens six dates. These are visible in-app browser observations. The programmer owns R parity. I did not induce a worker failure or test a screen reader. Dashboard, Prepare and Group are limited here. Summary and Visualize are previews. R10 and R11 remain for the final workflow review.

**Released `m12-episodes-613a074e6a28` on 7663 from review.** I restored light mode and the viewport, closed my only review tab and verified it was gone. Server control remains with the programmer. Retest R16 and any other changes on a new frozen build before the owner trial. Johannes retains the Slice 5 decision.

## 14 December 2026 · Focused retest on 7664

**Accepted `m12-episodes-fe9eceb89a86` for Johannes to try.** R16, R17 and R18 are closed. No new blocker in the changed paths. Both local IZTECH examples showed the expected build and LightLogR 0.10.3. These are visible UI checks. The programmer owns the separate R comparisons.

- **M12-UX-R16 · Closed.** In the [shortened sample](http://127.0.0.1:7664/?sample=partial-days&set=episodes), Calculate at 80% → S005 → 21 January → Selected hour → 04:00. At **1366 × 768** and **390 × 844**, selecting 04:15, 04:53, 04:30 and 04:48 in sequence gave two explicit gaps alternating with two measured zeros. At 04:30 the old zero disappeared and the message named 04:48 as the start. Tab reached the minute table, which began at 04:48 with 0 lx and “No” for both intervals. Changing to 05:00 cleared the point and updated the minute rows. For the opposite edge I applied 75% in my temporary session and recalculated. On 26 January the plot identified the last reading at **19:10**. Selecting it gave **27.63 lx**. Both 19:11 and 19:30 reported no reading and named 19:10. Changing view cleared the message.
- **M12-UX-R17 · Closed.** The date totals and both interval lists say “Whole period”. The graph labels the selected hour and the first or last reading for a cut hour. On 21 January, the 8 pulses and 14 episodes stayed attached to the date while the hour changed. On the [full sample](http://127.0.0.1:7664/?sample=episodes), S002 on 9 January with M1 breaks set to zero showed **5 pulses · 60 min** for the day above empty **09:00–10:00** lanes. The distinction held at **320 × 700** and **1366 × 768**. Zoom to events gave the graph its own “Event window” label.
- **M12-UX-R18 · Closed.** For S002, 8 January at 11:00, I focused M3 (30 min) and M4 (90 min), then reversed them by keyboard. At **1200 × 820** and **390 × 844** in light and dark modes the solid and dashed samples, traces, card IDs and minute columns followed Focus order. The reversed 11:23 point read **M4 211.7 lx · M3 563.6 lx**. Adding M5 (180 min) gave a distinct dotted line. All three keys fit at **320 × 700**. The mixed overview also identified the measured line, M3 and the two event lanes.

**Released `m12-episodes-fe9eceb89a86` on 7664 from review.** I restored light mode and the viewport, closed my only test tab and verified its closure. Server control remains with the programmer. Johannes retains the Slice 5 decision.

## 14 December 2026 · Rapid timeline changes on 7665

**Accepted `m12-episodes-c136fe3bc751` for Johannes to try.** The footer matched on the [shortened IZTECH example](http://127.0.0.1:7665/?sample=partial-days&set=episodes). Focused visible retest at **1422 × 800**, 80% coverage.

- After Calculate, I chose S005, 21 January, Selected hour, 05:00. Switching to 22 January and immediately selecting **Zoom to events** showed the new date’s event window. Returning just as quickly to 21 January and **Selected hour** restored 05:00–06:00. Repeating at 04:00 kept that hour. The plot reported no reading at 04:47 and **0 lx** at 04:48. When 00:00 was unavailable on 21 January, the selector and plot both moved to 11:00.
- Focusing M3 alone on 22 January removed event zoom. With M1 alone at 100,000 lx, zoom showed **0 pulses** and **No events · Whole period** over the full day. Selected hour remained usable.

**Released `m12-episodes-c136fe3bc751` on 7665 from review.** I verified closure of my only tab. No viewport override or server changes. The programmer retains server control and Johannes retains the Slice 5 decision.

## 15 December 2026 · Midnight and hour controls on 7667

**Accepted `m12-episodes-66606cb9b3c3` for Johannes to try.** The daily reset and continuous result were distinguishable at the same measured minute. Both footers matched the frozen build. This focused review used the pinned local IZTECH examples at **1422 × 800, 1366 × 768, 1366 × 650 and 390 × 844**. Values below are screen readings. The programmer owns R verification.

- **Reset and carry.** In the [full example](http://127.0.0.1:7667/?sample=episodes), Prepare applied Participant. Shared and per-card menus offered **Metric-specific default**. Calculate → S002 → 8 January → Selected hour → 00:00 → Minute values showed measured light and M3 at **0 lx**. Tab and Space enabled **⇥ Continue across days** in M3 Settings. The previous daily result stayed labelled until Calculate. The app reported **1 calculated · 2 reused** and selected M3 for 7–12 January. At the same minute measured light stayed at **0 lx** and M3 showed **24.4611 lx**. The explanation changed from restarting at midnight to starting once per recording.
- **Navigation.** Previous and Next reached 7 January at 23:00 and returned to midnight in both daily and continuous views. The date, hour, plot and minute rows agreed. The six-day picker opened above the field over the plot, including on the short monitor and phone. Escape preserved the selection. The arrows stopped at the first and last hour, including with all people visible. From the daily M1/M2 set, Table → **Open timeline** for M3 selected its separate series and focused Results. Neutral boxes left the coloured card links distinct from the labelled plot lines.
- **Applied date.** With M2 at ≤10 lx, 2 min minimum, no breaks and continuation enabled, one interval ran from **7 January 23:56:30 to 8 January 00:08:30**. Applying **Participant + local date** in Prepare replaced continuation on all three cards with a reason and recovery step. Recalculation split the episode into 3 and 9 minutes and reset M3 at midnight. Restoring Participant recovered both continuation choices. After recalculation the M3 link reached the combined M2/M3 timeline at the original hour.

### Non-blocking improvements

- **M12-UX-R19 · Remember the hour after inspecting an exclusion.** At 1366 × 768 in the [shortened example](http://127.0.0.1:7667/?sample=partial-days&set=episodes), select S002 on 8 January at 00:00. Previous hour is correctly disabled. Select 7 January by date to see the 75% exclusion at the 80% minimum, then return to 8 January. Twice the picker and plot returned to **11:00**. An open minute table followed. Reselecting 00:00 worked. Retain the last usable hour for the same recording when it is available again. Keep the exclusion and arrow boundary intact.
- **M12-UX-R20 · Date both ends of a midnight interval.** At 1366 × 768, open the 8 January daily episode boundaries after the explicit-date calculation above. The first row shows **07 Jan 23:59:30** under Start and **00:08:30** under End. The duration and half-minute explanation clarify the boundary. Adding **08 Jan** to that end would make the date change clear when reading the row alone. Preserve the existing timestamps, durations and compact same-day rows. Check the narrow table too.

**Released `m12-episodes-66606cb9b3c3` on 7667 from review.** I restored the viewport and verified closure of my only review tab. The owner session on 7665 and all servers were untouched. R10 and R11 remain for the final workflow pass. Johannes retains the Slice 5 decision.

## 15 December 2026 · R19 and R20 retest on 7668

**Accepted `m12-episodes-0deeaae6ef88` for Johannes to try.** The footer matched on the [shortened IZTECH example](http://127.0.0.1:7668/?sample=partial-days&set=episodes). I set M2 to **At or below 10 lx** and kept daily grouping and 80% coverage.

- **M12-UX-R19 · Closed.** At **1366 × 768** and **390 × 844**, I selected 00:00 on 8 January for S002, viewed the 75% exclusion on 7 January and returned to 8 January. The picker, plot and expanded minute table stayed at midnight. Previous hour remained disabled and Next hour was available.
- **M12-UX-R20 · Closed.** The first daily episode showed **07 Jan 23:59:30** to **08 Jan 00:08:30**, 9 minutes. Both timestamps and the duration fit at **1366, 390 and 320 px**. Later same-day rows showed times only.

**Released `m12-episodes-0deeaae6ef88` on 7668 from review.** I restored the viewport and verified closure of my only test tab. The owner session on 7665 and all servers were untouched.

## 15 December 2026 · Daily comparison and threshold crossings on 7669

**Superseded `m12-episodes-5911d03da468` before the owner trial.** Keep the common day and hour for daily and continuous cards. The user can explain events against the same measured minutes while seeing which series carries light across midnight. I found two issues on the [full IZTECH example](http://127.0.0.1:7669/?sample=episodes).

- **Comparison and return.** With Participant applied, I calculated the three defaults and selected S002, 8 January 2025, 11:00. I used Space to enable **Continue across days** in M3 Settings. The saved result still described a midnight reset until Calculate. The app reported **1 calculated · 2 reused**. M3 showed 1,440 readings for the selected date beside 5 daily pulses and 6 episodes. Focusing M3 alone made **Whole recording** available with 8,640 readings over 7–12 January. Previous from 8 January at 00:00 took me to 7 January at 23:00. Returning to Selected hour and pressing Next brought me back to midnight without Calculate.
- **Colour and meaning.** In light and dark modes, changing Focus order from M3, M1, M2 to M3, M2, M1 kept History brown, Dynamics purple and Duration teal. I added **Dynamics → Threshold crossings** alone as M4 at 250 lx. Table showed 16 crossings for 8 January. **Open timeline** for M3 returned to the same comparison and 11:00 hour. Clicking the four triangles gave **11:13 Up, 11:21 Down, 11:26 Up and 11:48 Down**. The explanation and paired readings identify the first observation on the new side. The instant between readings is unknown. Desktop checks used **1422 × 800 and 1366 × 768**.
- **M12-UX-R21 · Split readings on phones.** Expand the crossing list at **390 × 844** and **320 × 700**. The five columns broke “Direction” and the first pair of numbers across lines. At 320 px, the last digits of 11.3917 and 1,993.7200 appeared on separate lines. The hourly table remained readable. Keep each number intact and pair it with its timestamp.
- **M12-UX-R22 · Unchanged cards reran.** I reproduced the programmer’s report in a fresh session. Enable continuation on M3, Calculate, then add **History → Light dose** as M4 and **Dynamics → Threshold crossings** as M5 before calculating again. The app reported **9.17 s · 5 calculated · 0 reused**. Only the two additions needed calculation. Adding just the crossing card on the earlier run reused all three.

**Released 7669 from review** by leaving that session for 7670.

## 15 December 2026 · Reuse and comparison on 7670

**M12-UX-R22 closed on `m12-episodes-bd0a6b060d53`. R21 remained open.** The same [five-card route](http://127.0.0.1:7670/?sample=episodes) gave **1.87 s · 2 calculated · 3 reused**. At **1366 × 768**, M3 and M5 shared 8 January, 11:00. The whole-recording round trip restored 1,440 daily readings and 16 crossings on the same saved calculation. The crossing list still split values at **390 and 320 px**.

- A second 90 min series, M6 with daily reset, gave **1 calculated · 5 reused**. At midnight on 8 January, measured light was **0 lx**, M3 **24.4611 lx** and M6 **0 lx**. The solid and dashed strokes, key and minute columns distinguished both series after reversing their order in dark mode.
- In the [shortened sample](http://127.0.0.1:7670/?sample=partial-days&set=episodes) at 80%, 7 January remained selectable and excluded at 18 h. On 12 January, 20 h supported 4 pulses and 4 episodes. The warning beside M3 explained why missing light elsewhere in the recording prevented continuous smoothing. Returning to 8 January restored 5 pulses and 6 episodes with that same recording-level warning.

**Released 7670 from review** by leaving that session for the layout retest on 7671.

## 15 December 2026 · Final crossing list and legend on 7671

**Accepted `m12-episodes-ca7cf01c6803` for Johannes to try. M12-UX-R21 closed and R22 confirmed.** No remaining blocker in these paths. I carried forward the unchanged comparison and coverage checks above.

- **Short route.** In the [full example](http://127.0.0.1:7671/?sample=episodes), enable M3 continuation and Calculate. Add Light dose and Threshold crossings together, then Calculate. The app reported **1.98 s · 2 calculated · 3 reused**. Focus M3 and M5 → S002 → 8 January → Selected hour → 11:00. The day still showed 1,440 readings and 16 crossings. The purple **M5 ▲ Up · ▼ Down** key names the card and explains where the marker is placed.
- **R21 retest.** At **1366 × 768, 390 × 844 and 320 × 700**, the first row read **Up**, with **08 Jan 11:12 · 11.3917 lx** under Before and **08 Jan 11:13 · 1,993.72 lx** under After. On phones each value sat below its own timestamp, with the number and unit intact. Tab entered the list. End reached the last downward crossing at 17:40 and Home returned to the first. Light and dark themes kept the pairs legible.
- **Other timeline tables.** With M5, M2 and M1 in that order, the triangles and solid interval strips stayed identifiable. At 11:21 the minute row showed **127.9620 lx · Down · No · Yes**. The first episode ended at 11:20:30, while the first pulse included readings through 11:47:00. Those rows and the five minute-table columns fit at 320 px. Tab and Page Down worked in the minute table.

All three footers matched the requested builds and LightLogR 0.10.3. These are visible UI observations on the programmer’s frozen showcases from dev `fc05fb4` plus local files, using the same offline IZTECH v1.0.1 sample described above. Times are local to Europe/Istanbul. The programmer owns R parity. R10 and R11 remain for the final workflow pass.

**Released 7669, 7670 and 7671 from independent review.** I restored light mode and the viewport, closed my only review tab and verified no review tabs remained on those ports. Owner sessions on 7665 and 7668 were untouched. Server control remains with the programmer. Johannes retains the Slice 5 decision.
