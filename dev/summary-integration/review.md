# Milestone 11 independent Summary integration review

## Slice 4 refinement, plot scope on paged tables, 10 December 2026

**Passed independent UX review on `m11-integrated-6674fef630ba` (7622).** No new blocking findings. Johannes has the final decision. [Open Summary](http://127.0.0.1:7622/) · [Freeze and restart](freeze.md)

**For Johannes.** Choose **MeLiDos · 27 participants (UTC) → IZTECH → Weekday → Histogram by group**. Choose **IZTECH_S017** in the legend and open **100 to under 150 min**. Change the table to **13–17**. The five names stay visible and S017 stays at the bottom of the stack. Turn on **Table range only** and reopen the interval to see just S017.

| Plot scope | Table range | Days on the plot | Contributors shown for 100 to under 150 min |
| --- | --- | --- | --- |
| All 17 groups, the default | Either | 17 | S005, S007, S008, S010 and S017, one day each |
| Table range only | 1–12 | 12 | S005, S007, S008 and S010, one day each |
| Table range only | 13–17 | 5 | S017, one day |

The Weekday table kept **138.9 min** and **17/17 days** throughout. With all groups plotted, paging in either direction left the legend, blue S017 base and open interval intact. When the plotted participants changed, the interval closed and reopened with the new names. The pooled histogram showed the same five, four and one days in that interval. Dots followed the same switch. Turning it off restored all 17 groups on either range.

I checked S017’s **140 min** against the date shown in its daily table. With the table on **1–12**, the S017 dot opened **IZTECH_S017_h** on **27 May 2025** in UTC. The date selector, heading and profile agreed. I repeated the trip from the five-person plot on **13–17** on the laptop and at 320 px. Back retained the range and scope and focused **Distribution of daily values**. The next Tab reached **Plot type**.

At **1366 × 768**, **390 × 844** and **320 × 700**, arrow keys changed ranges without losing the focused control. At 320 px, Shift+Tab reached S012 and S017 from their respective ranges. Tab continued through coverage and plot type to **Table range only**, which responded to Space. The phone jumps reached the matching headings. I also checked the grouped plot at 768, 1024, 1200 and 1440 px. Filtering to S017 hid paging and the switch. Clearing the filter and reopening Weekday retained my explicit range preference. The six-person overview showed 36 days with no range switch across all three plot types.

I used the visible in-app browser and local recordings. I checked rendered CSS sizes and calibrated pointer placement against the range control because display scaling was active. Phone views used keyboard and pointer emulation. Counts and values are observations from the interface and its plot descriptions. The programmer owns the R comparisons.

## Slice 4 final retest, 10 December 2026

**Passed independent UX review on `m11-integrated-d4a41676ba16` (7621). M11-UX-R12, R13 and R14 are closed. R10 and R11 passed again.** The final decision on Milestone 11 is Johannes’s. [Open Summary](http://127.0.0.1:7621/) · [Freeze and restart](freeze.md)

**For Johannes.** The review tab shows all six people and the stacked histogram. In a fresh session choose **Histogram by group**. Select **Male** in the legend, expand **Female → IZTECH_S001** and open **25 Dec 2024**. Choose **Back to Summary**, then press Tab to compare **26 Dec**. For the longer route, choose **MeLiDos · 27 participants (UTC) → IZTECH → Weekday** and use the arrow keys on **1–12** and **13–17**.

| Check | What I observed on 7621 |
| --- | --- |
| **R12 · Focused rows** | At **1366 × 768** and **1600 × 1000**, I tabbed forward and backward through all 17 Weekday participant links across both ranges. Each focused link stayed below the sticky headings and inside the visible list. Shift+Tab from the two ranges visibly outlined **S012** and **S017**. The laptop also showed **S005** as focus moved past S004. |
| **R13 · Phone paging** | At **320 × 700**, **320 × 844** and **390 × 844**, Right and Left changed the participant rows, chart, legend and interval counts while the focused range stayed on screen. At 320 × 700 the selector stayed at the same height in both directions. The IDs fitted on one line, including **IZTECH_S012** and **IZTECH_S017**. The **100–150 min** interval went from four days to one and back. |
| **R14 · Measurement and threshold** | At **768 × 960** the closed controls showed **Photopic illuminance (lx)** and **Time at or above 1,000 lx** together in dark mode. Both labels also fitted at 320, 390 and 1024 px. Two selected IZTECH IDs wrapped as complete chips at 768 px. Removing S007 changed four days to S002’s two. Clearing the filter restored 34 of 44 days. |
| **R10 and R11 · Continuing by keyboard** | Tab when the 34-of-44 overview appeared reached **IZTECH** and stayed there. After switching ranges, Tab continued through **Dashboard coverage settings**, **Plot type**, **Stack bars** and the selected legend item. The phone jumps focused the matching table and distribution headings. |

From Dashboard, Summary showed **113.9 min** with equal group weights and **97.9 min** with equal participant-day weights. Clicking the orange segment moved Male to the base of the first stack with **2 Male** and **14 Female** days. Switching stacking off restored the fixed positions. Escape from the help popover returned focus to **How it works** on desktop and phone.

The laptop’s whole grouped histogram and expanded **25 Dec** link fitted without scrolling. Both desktop sizes opened **IZTECH_S001_h** on that date. Back showed the participant name, daily values and chart together, retained the chosen weighting and Male base, and focused the originating date. Tab reached **26 Dec**. On the phone, S002’s excluded **06 Jan** opened its UTC profile and returned to the same link beside the reason and **3 of 24 h**. Tab reached **07 Jan**. I also recovered from excluded TUM and from **Unassigned**. The latter restored **13 days, 26 contributions** and the selected clock-period base.

I used the visible in-app browser with local recordings. Display scaling was active, so I verified the rendered CSS dimensions. Narrow screens used emulated sizes, keyboard and pointer. Values came from the interface and plot descriptions. The programmer owns the numerical and source checks.

## Slice 4 first review, 10 December 2026

**Revision requested on `m11-integrated-d75a814ef71b` (7616).** I compared the visible app with Johannes’s accepted feature build `m11-integrated-5316a63f5406` (7612) using the same local recordings. The opening page made it possible to read the exposure measure, time zone, applied grouping, six people and 36 included days together. The dataset and revision links were familiar from Visualize. The grouping link led to Group and then the applied sex and participant keys in Prepare.

### First visit and repeat use

With **Histogram by group**, equal group weights and the page at the top, I recorded the vertical positions below in CSS pixels. A value beyond the viewport height required scrolling.

| Visible landmark | 1366 × 768, accepted → 7616 | 1600 × 1000, accepted → 7616 |
| --- | --- | --- |
| Bottom of the histogram image, groups folded | 948 → 678 | 952 → 661 |
| Bottom of the Dashboard coverage link, groups folded | 964 → 648 | 968 → 651 |
| Top of the **25 Dec** link after expanding Female and S001 | 1028 → 713 | 1032 → 716 |

From Dashboard, I could see both results and change their controls without scrolling on the laptop. The two weightings showed **113.9 min** and **97.9 min**. The first pooled interval held 16 days. Grouped bars showed 14 Female and 2 Male days, retained colours on reordering and returned to fixed slots with stacking off. **How it works** explained the threshold, coverage and measured zero. Escape returned focus to the button on desktop and at 320 px.

I opened S001’s **25 Dec 2024** and the next day. Back restored the date, expanded rows and chart. The 25 December return on the monitor also retained participant-day weighting and Male at the bottom. The upper zero dot opened 25 December and returned to the distribution heading. S007’s photopic **26 Feb** opened its own profile. After advancing a day in Visualize, Back focused the original link. The full-dataset range agreed with Appearance and persisted on the next date.

On the 27-person dataset I tried a cross-site pair, the four-day IZTECH pair, removal to S002 alone, clearing, excluded TUM, nested Weekday and S012’s **22 Apr**. The two-person UTC route showed **11 → 9 → 11** eligible days at **80% → 95% → 80%**. S002’s excluded **06 Jan** showed **3 of 24 h** and **Unavailable** beside **137 min** on 07 Jan. The clock-period example recovered **26 contributions from 13 days** and its chosen stack after Unassigned. Both phone jumps landed on the requested heading. I inspected dark mode, the six established widths and both requested desktop sizes. The browser used display scaling, so I matched the rendered CSS viewport dimensions. Phone checks used pointer and keyboard emulation.

### Keyboard and label findings

**M11-UX-R10 and R11 closed on their original routes.** Tab as the 34-of-44 overview appeared reached IZTECH and stayed there. The range control retained keyboard focus through both arrow directions. Tab continued through coverage, plot type, stacking and the legend. The following visibility problems still required revision.

- **M11-UX-R12 · High · Participant focus disappears in the scrolling table.** At 1366 × 768 in **27 participants → IZTECH → Weekday**, Tab from S004 to S005. S004 remained the last readable row. Further Tabs could put the focused link below the list again. Shift+Tab from **1–12** or **13–17** hid S012 or S017 behind the controls. Enter opened that unseen person. Scrolling the table by pointer exposed the focus ring. The accepted build scrolled S005 and S012 into view. Keep the entire focused link between the sticky header and the lower edge in both directions, on both ranges and desktop heights.
- **M11-UX-R13 · Medium · The focused range moves off screen.** At 320 × 700, Tab from S012 to **1–12**. Right selected **13–17** and moved the selector above the viewport. Left selected **1–12** and moved it below the viewport. The next Tab reached coverage. At 390 × 844 the control stayed visible. Keep the selection and ring on screen as the row count changes. At 320 px the last digit of each participant ID also wrapped onto its own line.
- **M11-UX-R14 · Medium · The selected threshold is cut short.** At 768 × 960 on the two-person UTC dataset, select **Photopic illuminance (lx)** and **Time at or above 1,000 lx**. The closed measurement field lost its unit and the metric field cut into the last digit of the threshold. Even **250 lx** lost the end of its unit. The open detail and plot caption carried the full text. Both closed controls should identify the complete measurement and threshold without requiring a trip to the plot.

## Stacked group histograms, 10 December 2026

**The stacked histogram passed independent feature review on `m11-integrated-5316a63f5406` for Slices 2 and 3.** Johannes decides on the features before the separate Slice 4 workflow review. [Open the reviewed build](http://127.0.0.1:7612/) · [Freeze and restart](freeze.md)

| Journey | Visible result |
| --- | --- |
| Six people, both ways to reorder | **Histogram by group** opened with **Stack bars** on and Female at the bottom. The plot description gave **14 Female** and **2 Male** days in **0–50 min**. Selecting **Male** in the legend or clicking the orange cap moved orange to the bottom of every shared bar. Clicking blue reversed it. The legend followed the plot, Female stayed blue and Male orange, and the table kept **113.9 min** and **36 of 36 days**. |
| Keyboard and side-by-side mode | Tab reached the selected legend item with a visible focus ring. Left and Right changed the bottom group. Shift+Tab returned to **Stack bars** and Space switched it off. Female kept the left slot even alone at **250–300 min**, and Male kept the right slot alone at **350–400 min**. Clicking a bar or the plain legend left the order fixed. Switching stacking back on restored the chosen base. |
| Filter and clear | S007 alone showed six orange days. S001 alone showed seven blue days even when Male had been selected as the base. Clearing brought back both groups, the prior choice and 36 days. |
| **27 participants (UTC) → IZTECH → Weekday** | At 320 px I clicked S008’s segment inside the **100–150 min** stack, then used the keyboard to put S007 at the bottom. Enter on the interval showed **S005, S007, S008 and S010**, one day each. The second page showed groups 13–17 and **S017** alone in that interval. Choosing S016 reordered the **50–100 min** bar. Returning restored the first page’s colours and four-day interval. |
| Clock periods and recovery | The table showed **13 of 13 days** and **79.9 min**. The plot showed **26 contributions** and labelled its vertical axis **Contributions**. The legend listed **Morning** and **Afternoon and evening**. **Unassigned** showed **No observations** in the table. In the empty chart, Enter on **Back to all groups** restored all 26 contributions with **Afternoon and evening** still at the bottom. |

**M11-UX-R11 · Minor keyboard improvement, open.** On the Weekday route at 320 and 1440 px, press Enter on **Next groups** or **Previous groups**. Once the page changes, focus leaves the controls. The next Tab goes to **All groups**. After returning to page one, I had to pass **IZTECH** and all 12 participant buttons to reach **Next groups** again. Keep focus near the page controls when the list updates so a keyboard user can continue to the chart or reverse direction. Retest both directions and Tab through to the legend. The chart and disclosures remained operable.

I inspected the local app at 320, 390, 768, 1024, 1200 and 1440 CSS pixels, including dark mode on the clock-period route. Phone widths were emulated with pointer and keyboard input. I read counts from the interface and its plot descriptions.

**For Johannes.** The review tab is on the six-person stacked histogram. Click the orange top of the first bar, select **Female** in the legend, then turn **Stack bars** off. In a fresh session, choose **Histogram by group** first.

## First date after changing measurements, 9 December 2026

**The day-link fix passed independent UX review on `m11-integrated-48996c157212`.** One Enter on S007’s **26 Feb 2025** link opened the correct profile after each measurement switch. **Back to Summary** focused 26 February, and the next Tab reached 27 February. [Open the reviewed Summary](http://127.0.0.1:7611/)

On the six-person dataset, I chose **Daily light dose** and **Histogram by group**. I opened S007’s **27 Feb 2025**, returned, opened S001’s **28 Dec 2024**, returned, then selected S007 again and changed the measurement before reopening the participant.

| Browser width | What happened on the first Enter on 26 February |
| --- | --- |
| 1200 px, melanopic to photopic | **Calculating summary** cleared the old rows. When the daily links appeared, Enter opened **IZTECH_S007_h**. The selector and heading showed Wednesday, 26 February, and the profile identified **Photopic illuminance in lx** in **Europe/Istanbul**. |
| 390 px, photopic to melanopic | After the same two visits in reverse measurement order, the first Enter opened **IZTECH_S007_h** on **26 Feb**. The measurement selector and profile both identified **Melanopic EDI**. |
| 320 px, melanopic to photopic | I reopened S007 by keyboard, tabbed to **26 Feb** and pressed Enter once. The recording, date, heading and photopic profile all matched. On the first rapid expansion, one Tab briefly put focus on the page before reaching **25 Feb**, then **26 Feb**. Reopening the settled table took two Tabs to reach 26 Feb. Both phone widths were emulated. |

The six-person grouped histogram kept **14 Female** days on the left and **2 Male** days on the right in the first interval. The lone Female bar at **250–300 min** stayed left and the lone Male bar at **350–400 min** stayed right. After I added **Local date** in Prepare and applied the recipe, Summary showed **Prepared revision 2**. The table and chart showed **36, 12, 6 and 1** included days as I opened **Male → IZTECH_S007 → 02 Mar 2025**. Enter opened that photopic day in Visualize, and Back focused its link in the same branch.

**For Johannes.** The open review tab is on S007’s **26 Feb 2025** with the date link focused. Press **Enter**, check the photopic profile, then choose **Back to Summary**. A fresh session starts with the original two grouping levels. [Freeze and restart](freeze.md)

## Fixed histogram positions and applied grouping, 9 December 2026

**Both changes passed independent UX review on `m11-integrated-3d2496457767`.** The review tab is open on the six-person overview with the three-level grouping applied in this browser session. [Open the reviewed Summary](http://127.0.0.1:7610/)

| What I tested | What I observed |
| --- | --- |
| Female and Male positions | The first interval showed **14 Female** days on the left and **2 Male** days on the right. At **250–300 min**, the lone Female bar stayed in the left half. At **350–400 min**, the lone Male bar stayed in the right half. Filtering to **IZTECH_S007** showed six days, a Male-only legend, and orange bars using the full interval width. **Clear participant filter** restored the original positions and all 36 days. |
| Weekday histogram on a phone | In **MeLiDos · 27 participants (UTC) → IZTECH → Weekday**, the first page reserved a position for each of the 12 people shown. A lone **S012** bar sat at the far right of **150–200 min**. At **320 px** the bars were thin enough that I used **Group counts by interval** to identify the four people at **100–150 min**. Opening it by keyboard at 390 px and by pointer at 320 px showed **S005, S007, S008 and S010**, one day each. On the second page the same disclosure showed **S017** alone. |
| Expand with two keys, navigate with three | With **Sex then participant**, expanding **Male** revealed **S006** and **S007** in the table. The chart still showed both sex groups and all **36** days. From the grouping link I opened **Edit grouping step in Prepare**, added **Local date** after Participant, chose **Save changes and preview**, then **Apply**. Summary identified **Prepared revision 2** and **Sex then Participant then Local date**. The table showed **36 of 36** days overall, **12 of 12** under **Male**, **6 of 6** under **IZTECH_S007**, and **1 of 1** under **02 Mar 2025**. The chart named each branch and showed the same included-day counts. The breadcrumbs restored the counts in reverse. |
| One date and one clock period | The **02 Mar** table row showed **0 min**, **Not reached**, **24 of 24 h** and **Included**. Its date link opened **IZTECH_S007_h** on **2 March 2025** in Istanbul time. Back restored the branch and focused the date link. In **IZTECH · morning and afternoon**, the two-key overview showed **26 group contributions from 13 days**. Opening **Morning** scoped both cards to that period. The table showed **156 h used in this group** and the chart showed the 13 morning values across S001 and S007. |

Phone widths were emulated. Counts and values were read from the interface. The earlier **M11-UX-R10** keyboard timing note was outside this retest.

**Short route for Johannes.** In the open review tab, choose **Male → IZTECH_S007 → 02 Mar 2025** and watch both cards narrow together. A fresh session starts with two keys. To recreate the three-level view there, follow **Sex then participant → Edit grouping step in Prepare**, select **Local date** under **Add a grouping key**, then choose **Add key → Save changes and preview → Apply → Summary**. [Freeze and restart](freeze.md)

## Equal bar widths, bin edges and legend, 9 December 2026

**The histogram refinement passed independent UX review on `m11-integrated-567c207fe837`.** The six-person grouped histogram is open for Johannes’s decision. [Open the reviewed Summary](http://127.0.0.1:7609/)

| What I compared | What I observed |
| --- | --- |
| Six-person grouped histogram | In **MeLiDos IZTECH**, the first interval showed **14 Female** and **2 Male** days. The lone Male bar for **350–400 min** was centred and visibly the same width as either bar in the first pair. Every 50-minute edge from **0 to 400** had a tick and vertical grid line, including both sides of the empty **300–350 min** interval. |
| Four weekday bars and one | In **MeLiDos · 27 participants (UTC) → IZTECH → Weekday**, the first page showed four equal-width bars at **100–150 min**. The lone bar at **150–200 min** had the same width and sat in the centre of its interval. The keyboard-opened interval rows named **S005, S007, S008 and S010** in the first interval and **S012** in the next, one day each. Switching to **Histogram, all days** kept the **0–500 min** scale. On both plots, the lines and ticks at **300, 350, 400 and 450** marked three consecutive empty intervals. On the dark phone view, every edge was still marked even where a numeric label was skipped. |
| Groups with no eligible days | In **IZTECH · morning and afternoon**, the table retained **Unassigned (empty example)** with **0 participants**, **No observations** and **No recordings**. The grouped legend listed only **Morning** and **Afternoon and evening**. Opening the empty row cleared the chart and legend. **Back to all groups** restored both legend entries and **26 contributions** from **13 days**. In the 27-person overview, **TUM** and **UCR** each retained five exclusions in the table and the grouped legend contained only **IZTECH**. |

I inspected the rendered charts at **320, 390, 768, 1024, 1200 and 1440 CSS pixels**. Phone widths were emulated. The earlier **M11-UX-R10** keyboard note concerns returning to all groups and was outside this histogram retest.

**Short route for Johannes.** On the six-person dataset, choose **Histogram by group** and compare the last orange bar with the first orange bar. Then choose **MeLiDos · 27 participants (UTC) → IZTECH → Weekday** and compare the four bars at **100–150 min** with the single bar immediately to their right. [Freeze and restart](freeze.md)

## Participant filtering and grouped histograms, 9 December 2026

**Johannes’s three changes passed independent UX review on `m11-integrated-bc269e5484b2`.** The participant filter, date line and histogram are ready for his decision. R10 is a minor keyboard improvement on the return to all groups. [Open the reviewed Summary](http://127.0.0.1:7607/)

| What I tested | What I observed on this freeze |
| --- | --- |
| Select two people, then remove one | In **MeLiDos · 27 participants (UTC)**, I typed **IZTECH_S002** and **IZTECH_S007**, pressing Enter after each. Both IDs stayed in the filter. Both cards named them. The table showed **4 of 4 participant-days**, the chart showed **4 included**, and **Recorded dates** ran from **07 Jan to 01 Mar 2025**. Backspace on desktop and a click on S007’s × at 320 px each left S002, **2 of 2 days** and **07–11 Jan 2025**. At 390 px, Left then Backspace removed the earlier chip and kept S007. |
| Change site, dataset and date | With **IZTECH_S002** and **TUM_S001** selected, the overview kept the two healthy days visible beside the one exclusion. Opening **TUM** changed both cards to **1 of 2 selected participants · TUM_S001**, with **0 of 1** included, and the date line to **12 May 2024**. Opening **IZTECH** showed S002’s two January dates. **Clear participant filter** restored **34 of 44** days. Switching away from a selected S002/S007 pair showed the six-person dataset’s own **36 of 36** days. Switching back restored the pair. From **IZTECH → Weekday → IZTECH_S007**, Enter opened the **25 Feb 2025** UTC profile. Back restored both chips and focus to that date. |
| Read and compare histograms | On **IZTECH → Weekday**, the grouped and pooled charts used the same **0–500 min** axis and **50-minute** intervals for time at or above 250 lx. At 320 px I could count four adjacent bars in **100 to under 150 min**. I opened the interval to identify **S005, S007, S008 and S010**, one day each. The adjacent **150 to under 200 min** bar filled its interval and belonged to **S012**. On page two, **S017** filled the 100–150 interval alone. Filtering to S002/S007 also gave S007 a full-width bar there in its legend colour. Changing the focus to 1,000 lx and back restored the 50-minute intervals. The six-person first bin still displayed adjacent bars for **14 Female** and **2 Male** days. |

**M11-UX-R10 · Minor keyboard improvement.** At 1200 px, open **IZTECH**, activate **All groups** with Enter, then press Tab as soon as the overview results reappear. Twice, focus landed on **Overall** and a second Tab was needed to reach **IZTECH**. When I waited for focus to land on **Overall** before pressing Tab, one Tab reached IZTECH. Preserve a forward Tab made during the return while keeping the usual focus on Overall for someone who waits. The filter and results stayed intact.

The table, chart and both selected IDs fit at **320, 390, 768, 1024, 1200 and 1440 CSS pixels**. I read the phone histogram in light and dark modes. On the first switch to the 27-person cohort, **Calculating summary** replaced the previous results while the new ones loaded. Phone widths and pointer taps were emulated. Values and counts were read from the interface.

**Short route for Johannes.** Select **MeLiDos · 27 participants (UTC)** and add **IZTECH_S002** and **IZTECH_S007**. Remove S007 to see the date line and both cards narrow to S002. Choose **Clear participant filter → IZTECH → Weekday**, select **Histogram by group**, then open **100 to under 150 min** below the legend. [Freeze and restart](freeze.md)

## Combined build accepted for Johannes's review, 9 December 2026

**The visible Summary review passed on `m11-integrated-3fc2c9188ffb`.** R07, R08 and R09 remain closed. The opening six-person overview is ready for Johannes's decision. [Open the reviewed Summary](http://127.0.0.1:7606/)

| Route | What I observed on this freeze |
| --- | --- |
| Empty grouped histogram and recovery | In **IZTECH · morning and afternoon → Histogram by group**, I opened **Unassigned (empty example)** with Enter at 1200 px. The chart disappeared and the view showed **0 of 0**, **No observations**, **No recordings** and an explanation that this group contains no participant-days. **Back to all groups** restored **13 of 13 days**, **26 group contributions** and **79.9 min**, with keyboard focus on **Overall**. At 320 px I switched to the pooled histogram and back to the grouped one while the group was empty. The recovery button remained available and a click restored all 13 days and 26 contributions again. |
| Participant search and interval counts | In **MeLiDos · 27 participants (UTC)**, typing **S007** and pressing Enter selected **IZTECH_S007**. Typing **IZTECH_S002** directly over that selection selected S002. Both showed **2 of 2 days**. **Show all 27 participants** restored **34 of 44**. At 320 px, I opened **IZTECH → Weekday → Histogram by group**, then opened **100 to under 150 min** with the keyboard. Page one named **S005, S007, S008 and S010**, one day each. On the second page the same interval named **S017** alone. |
| First click on S001's measured zero | Twice at 1440 px, I opened S007's **26 Feb 2025** photopic profile, returned to Summary, then chose **Melanopic EDI (lx) → IZTECH_S001 → Dots by participant**. I clicked the upper of the two dots at zero once, the second time as soon as the new S001 plot appeared. Both first clicks opened **IZTECH_S001_h** on **25 Dec 2024**. The date selector, heading and profile agreed. The profile named melanopic EDI in lx and Istanbul time. Back focused **Distribution of daily values**, and Tab reached **Plot type**. S001's corresponding table row read **0 min**, **Not reached**, **24 of 24 h**, **Included**. |

Phone width was emulated in the visible local browser. Server logs, the programmer’s automated pointer check and numerical parity with LightLogR are separate from these observations.

**Short route for Johannes.** From the opening overview, choose **Histogram by group** to see Female and Male side by side. Switch **Session dataset** to **IZTECH · morning and afternoon**, open **Unassigned (empty example)**, then use **Back to all groups** to recover the 13 days and 26 contributions. [Freeze and restart](freeze.md)

## Previous combined build accepted, 9 December 2026

**The combined Slice 2 changes and Slice 3 passed independent review on `m11-integrated-fecbda1e9d8c`. M11-UX-R07, R08 and R09 are closed.** The visible browser is on a fresh six-person overview, with Female and Male folded, equal group weights and **36 of 36 participant-days**. Johannes's approval is the next decision. [Open the reviewed Summary](http://127.0.0.1:7605/)

### New findings closed on this freeze

| Finding | What I observed |
| --- | --- |
| **R07 · Participant search** | At 390 CSS pixels I clicked **Find a participant**, typed **S007** directly and pressed Enter. The field reported **Selected participant IZTECH_S007** and the chart showed that person's two days. I then typed **IZTECH_S002** without clearing S007. The selected label and chart changed to S002 on the first attempt. **Show all 27 participants** restored the full cohort. On desktop, searching for **TUM_S001** showed its excluded day and the same return action. |
| **R08 · Readable histogram bins** | At 320 pixels I opened **IZTECH → Weekday → Histogram by group**. In the first page's **Group counts by interval**, **100 to under 150 min · 4 days** listed **IZTECH_S005, S007, S008 and S010**, each with **1 day**. Enter and Space operated the disclosure and a pointer click reopened it. On page two, the same interval contained only **S017**. With the focus changed to **Time at or above 1,000 lx**, **0 to under 20 min** listed **S016** and **S017**. The first page's four names and counts were also legible in dark mode at 390 pixels. The two-sex view kept its adjacent coloured bars and its **14 Female / 2 Male** first bin. |
| **R09 · Empty-group recovery** | At 320 pixels, **Unassigned (empty example)** displayed **No observations** and **No recordings**. Activating **Back to all groups** from the chart recovered **13 of 13 days**, **26 group contributions** and **79.9 min**, and placed keyboard focus on **Overall**. TUM and UCR each separately retained five real excluded days and their coverage explanation. |

### Protected journeys

- On S007's **02 Mar** profile, the inline full-range switch also selected **Full dataset readings** in Appearance. The setting persisted on **01 Mar** and after returning through Summary to **02 Mar**. Choosing **Plot default** in Appearance restored the profile range.
- The morning/afternoon dataset showed **13 whole participant-days** pooled and **26 contributions** grouped. The overall mean was **79.9 min** with equal group weights and **76.9 min** with equal participant-day weights. In **Morning → IZTECH_S007**, the **27 Feb** value was **52 min**, with **12 h in the group** on a fully recorded day. Visualize opened S007's 27 February recording. Back focused that date and Tab moved to **28 Feb**. Changing to daily light dose and dots kept the group and showed **lx·h**.
- The nested table and chart fit at **320, 390, 768, 1024, 1200 and 1440** CSS pixels. They stacked at the first three widths and sat side by side at the other three. All measurements and counts in this report were read from the interface. Phone sizes were emulated. Direct LightLogR comparisons belong to the programmer.

**Short route for Johannes.** From the opening view, choose **Histogram by group** to see the two sex groups in one plot. Then select **MeLiDos · 27 participants (UTC)**, open **IZTECH → Weekday**, and open **100 to under 150 min · 4 days** below the legend to see who is in that bin. To compare whole days with within-day groups, select **IZTECH · morning and afternoon** and switch between the two histograms. [Frozen build and restart](freeze.md)

## Combined build returned for revision, 9 December 2026

**Revision requested on `m11-integrated-30c77b75a705`.** The folded overview, adjacent group bars, shared profile range, nested dates and whole-day denominators passed. Two issues affect finding someone and reading the larger grouped histogram on a phone. [Frozen candidate](http://127.0.0.1:7604/)

The review contract for this build covers going from the opening view to one physical recording, keeping the display range across a return, and identifying which days and groups contribute at each level. The 27-person UTC dataset supplies paging and real exclusions. The morning/afternoon dataset supplies shared days and a declared empty group. I used the visible local app and emulated phone widths. I read the displayed values and did not rerun the scientific calculations.

### Findings

| Finding | Reproduction and requested result |
| --- | --- |
| **M11-UX-R07 · Medium · Participant search discards typing until the current item is cleared.** | In **MeLiDos · 27 participants (UTC)**, click **Find a participant** with **All participants (27)** displayed and type **S007**. The box retained the original item and the open list still ran from IZTECH through UCR. Enter kept all participants selected. Pressing Backspace once and typing exactly the same four characters immediately narrowed the list to **IZTECH_S007**. Enter then selected that person's two days. I repeated this with individual keystrokes at 320 pixels and saw the same behavior when changing an existing S007 selection to **TUM_S001** on desktop. Allow a new query to start directly when the control has focus, from both the default and an existing participant. |
| **M11-UX-R08 · Medium · Individual group bars cannot be reliably matched to participants on a phone.** | At **320** or **390** CSS pixels, open **MeLiDos · 27 participants (UTC) → IZTECH → Weekday → Histogram by group**, page **1 to 12 of 17**. The plot fits horizontally, but the twelve series are drawn as fine vertical lines. Several hues in the legend differ only slightly. I could read the axes and twelve names but could not reliably tell which people occupied the **100–150 min** interval from the bars. The accessible image description identified S005, S007, S008 and S010 there. Provide a visible, keyboard- and touch-usable way to read a bin's group names and counts on a phone, or show fewer series together at this width. Keep the adjacent two-group overview and identify which groups are shown on each page. |
| **M11-UX-R09 · Minor improvement · The empty-group chart points to coverage settings.** | Select **IZTECH · morning and afternoon → Unassigned (empty example)** on a phone. The table accurately says **No observations** and **No recordings**. The chart suggests reviewing the coverage rule, which cannot create recordings for this level. **All groups** above the table recovered all 13 days. Name or offer that working action beside the empty chart. |

### Checks that passed on this freeze

- **Opening and histogram.** The opening table showed Overall and the closed **Female** and **Male** groups, **113.9 min**, and **36 of 36 participant-days**. The single histogram had adjacent blue and orange bars with a sex legend. The **0–50 min** interval contained **14 Female** and **2 Male** days. Equal participant-day weight showed **97.9 min** with the same counts. These two series remained distinguishable at 320 pixels.
- **Range and return.** S007's **02 Mar 2025** link opened **IZTECH_S007_h** in Istanbul time. With the profile fitted, the highest labelled y-axis tick was **100 lx**. **Use full dataset range** extended the labelled axis to **100,000 lx**, and Appearance read **Full dataset readings**. The range persisted on **01 Mar** and after returning to Summary and reopening **02 Mar**. Choosing **Plot default** in Appearance restored the fitted axis and its inline action.
- **Larger cohort.** The UTC overview showed **34 of 44** eligible participant-days. IZTECH had **34 of 34**. TUM and UCR each had **0 of 5**, labelled **Excluded**, alongside the healthy IZTECH result. **All groups** recovered the overview from either site. **IZTECH → Weekday** showed 17 people and 17 eligible days. Next showed S013–S017 on **13 to 17 of 17** and Previous restored S001–S012. The grouped chart followed the page. Dots and the pooled histogram described the full 17-person selection. Changing the focus to **1,000 lx** updated the unit-labelled chart and kept the group path.
- **Whole days and within-day contributions.** The morning/afternoon dataset showed **79.9 min** with equal group weights and **76.9 min** with equal participant-day weights. The pooled histogram counted **13** whole days. The grouped caption explicitly identified **26** contributions from those days, and the empty level remained named. **Morning → IZTECH_S007** showed **72 h used in this group** across six days. On **27 Feb**, the morning value was **52 min** from **12 h in this group**, with **24 of 24 h** recorded on the calendar day. On **28 Feb**, **0 min** and **Not reached** remained distinct from the excluded cohort records and the empty level.
- **Return and widths.** At 320 pixels, S007's nested **27 Feb** link opened the correct physical recording and date. **Back to Summary** restored **Morning / IZTECH_S007** and focused **27 Feb**. Tab reached **28 Feb**. Switching to daily dose and dots kept the group path, six included days and **lx·h**. The nested table and chart fit at **320, 390, 768, 1024, 1200 and 1440** CSS pixels. The cards stacked at the first three widths.

## Accepted for Johannes's review, 8 December 2026

**Build `m11-integrated-8b51bdb5f0d8` passes the independent Slice 2 review. M11-UX-R04, R05 and R06 are closed.** The visible browser is back on **MeLiDos IZTECH**, all six participants, equal group weight and the default dot plot. Johannes's approval is the next decision. [Open the reviewed Summary](http://127.0.0.1:7602/)

**Short route for Johannes.** Change **Average weighting** to **Equal participant-day weight**. The overall mean changes from **113.9 to 97.9 min** across the same **36 participant-days**. Select **IZTECH_S007**, expand its row under **Male**, and open **27 Feb 2025**. The physical recording, date selector and plot identify that day. Choose **Back to Summary**. The same date has focus, and Tab moves to **28 Feb**.

| What I retested on this build | Result |
| --- | --- |
| First date opened after changing people | At **320 CSS pixels**, I went from S001 to S007's **27 Feb** and back to S001's **28 Dec** with melanopic EDI. I then changed both participant and measurement and opened S007's **26 Feb** with photopic illuminance. On the first activation in all three cases, the selected date, heading and profile agreed on the date and physical recording. In Visualize, the date arrows took S007 from 27 to 28 Feb and back again. |
| Measured zero and keyboard return | After the S007 photopic visit I clicked the upper of S001's two zero dots. It opened **25 Dec** on the first attempt. S001's table showed **0 min**, **Not reached** and a fully recorded day. Back focused **Distribution of daily values**, then Tab reached **Plot type**. At 390 pixels, two consecutive keyboard visits to **25 Dec** each returned focus to that date. Tab moved to **26 Dec** both times. On the phone, Back from S007's **26 Feb** likewise returned to the date and Tab reached **27 Feb**. |
| UTC exclusion, recovery and participant identity | The direct switch opened the two-person dataset on photopic illuminance with **11 of 13** eligible dates. Typing 95 and leaving Dashboard kept the 80% result. Applying 95% gave **9 of 13** eligible dates. S002's **06 Jan**, with **3 of 24 h**, showed **Excluded** and **Unavailable** beside **07 Jan** with **137 min**. Visualize opened S002's **06 Jan** in UTC. Back returned focus to 06 Jan, then Tab reached 07 Jan. Restoring 80% recovered 11 dates. Back in the six-person dataset, S001's first expansion showed only its seven December dates and each link named S001. |
| Scope, units and layout | The six-person **0–50 min** bin held **16** days, split **14 Female** and **2 Male**. S007's filtered photopic dose histograms named S007, used **lx·h**, and showed the Male panel when grouped. The table and chart fit at **320, 390, 768, 1024, 1200 and 1440** CSS pixels. The cards stacked at the first three widths. Dark mode kept the histogram, units, participant caption and selected control readable. |

Phone sizes were emulated in the visible local browser. All values above were read from the interface. LightLogR numerical parity belongs to the programmer. The real UTC exclusions supplied the warning case. A forced analysis failure was outside the two seeded examples. Broader grouping and cohort-scale performance are deferred. [Freeze and restart](freeze.md) · [Integration scope](README.md)

## Review contract

The [Milestone 11 review contract](../summary-vision/review-contract.md#four-slices-and-owner-decisions) records Johannes’s 10 December 2026 decision. Slices 2 and 3 cover the feature review, including outstanding histogram feedback. The separate final styling and workflow review starts after Johannes accepts the features and authorizes Slice 4.

Follow a first-time user from six people to one recorded day, into Visualize and back. Check that the selected dataset, applied grouping, measurement, units, dates and coverage rule agree in the table and plot. Exercise both weighting options, both histogram modes, the UTC exclusions, keyboard navigation and the six established widths. Use the visible frozen app and its seeded local recordings. The programmer owns numerical parity with LightLogR. Johannes decides whether to approve the slice. [Frozen build and route](freeze.md)

## Revision requested on `m11-integrated-258e236ede3a`, 8 December 2026

**M11-UX-R05 is closed and R04 still passes. M11-UX-R06 requires a correction before owner review.** On a 390-pixel viewport, I opened S001's **25 Dec** twice from the keyboard. Both returns focused **25 Dec**, and Tab moved to **26 Dec**. Returning from S002's excluded **06 Jan** at 95% focused **06 Jan**, then Tab moved to the healthy **07 Jan**. On a 320-pixel phone, returning from S007's **26 Feb** focused **26 Feb**, then Tab moved to **27 Feb**. Clicking S001's lower zero dot at desktop width opened **24 Dec**. Back focused **Distribution of daily values**, and Tab reached **Plot type** with the participant row still closed. After visiting S002's UTC dates, S001's December rows and all seven links were correct on first expansion. The 80% to 95% to 80% route and the six-person histogram counts also passed on this freeze.

**M11-UX-R06 | High | After a participant switch, a date link can open that person's first day.** In **MeLiDos IZTECH**, open a day for S001 in Visualize, return to Summary, change **Participants** to **IZTECH_S007**, expand that row and activate **27 Feb 2025**. With the measurement kept on melanopic EDI, Visualize selected **IZTECH_S007_h**, but its **Local date**, heading and plot showed **25 Feb**, the first day in that recording. Back focused the originally requested **27 Feb** link. Activating that same link again opened **27 Feb**. The photopic route from another recording also showed **25 Feb** for the first activation of **26 Feb**. In the reverse direction, S001's **28 Dec** link opened **24 Dec** on first activation and **28 Dec** on the second. I observed all three cases at 320 CSS pixels. The displayed wrong date persisted after the profile had loaded.

Validate the requested participant, date and measurement together on the first opening. For retest, use non-first dates in both directions between S001 and S007, including a measurement switch, plus a non-first plot dot from a newly targeted recording. Preserve the restored keyboard focus and the UTC exclusion route.

## Revision requested on `m11-integrated-3e082365ff4b`, 8 December 2026

**M11-UX-R04 is closed. M11-UX-R05 remains open for keyboard navigation.** After the full UTC and Dashboard sequence below, the first expansion of **IZTECH_S001** immediately showed S001's seven dates, **24–30 Dec 2024**, beside its seven-day plot. Every date link named S001. The first Tab off the disclosure reached **24 Dec 2024**. On the separate return from Visualize, focus went back to the document. The next Tab reached **Session dataset** after S001's **25 Dec**, S002's excluded **06 Jan**, and S007's **26 Feb** on a 320-pixel phone layout. This makes comparing adjacent days by keyboard require another trip through the filters and disclosure controls each time. Please restore focus to the date used to enter Visualize once the daily table is ready.

| Journey | What I observed on this freeze |
| --- | --- |
| First visit and applied data | **MeLiDos IZTECH** showed melanopic EDI in lx, Istanbul dates, the prepared revision and sex followed by participant. The Group and Prepare links opened their respective pages. All six people contributed **36 of 36 days**. The two weighting options showed **113.9 min** and **97.9 min**. |
| Chart scope and units | In the **0–50 min** interval, the all-days histogram reported **16** days, and the group panels reported **14 Female** and **2 Male**. Filtering to S007 named the person in both histogram descriptions. With photopic illuminance and **Daily light dose**, the table and charts used **lx·h**, and the grouped chart showed only the Male panel. |
| Two ways into Visualize | Clicking S001's lower zero dot opened its physical recording **IZTECH_S001_h** on **24 Dec**, with melanopic EDI in Istanbul time. Tab and Enter opened **25 Dec**. Both dates were recorded for **24 of 24 h** and showed **0 min** and **Not reached**. S007's date link opened **IZTECH_S007_h**, **25 Feb**, for photopic illuminance. Back restored the chosen participant, metric, weight, chart and expanded row. |
| Coverage and recovery | Directly choosing the two-person UTC dataset selected photopic illuminance and **11 of 13 days**. I typed **95** in Dashboard and left before applying. Summary still showed **80%** and **11 of 13**. Applying **95%** gave **9 of 13** and four exclusions. S002's **06 Jan** showed **Excluded**, **Unavailable** and **3 of 24 h**, beside **137 min** and **24 of 24 h** on **07 Jan**. Its date link opened the **06 Jan** UTC recording. Restoring **80%** recovered 11 days. Switching back recovered the six-person dataset, its original measurement and 36 days. |
| Styling, keyboard and widths | Summary used the same top navigation, heading treatment, controls, card borders and light/dark palette as Dashboard and Visualize. The two Summary cards sat side by side at **1024, 1200 and 1440** CSS pixels and stacked at **320, 390 and 768**. At all six widths the open detail and plot fit within the page. At 320 the date, daily value, recorded hours and inclusion status remained readable as a card. Focus was visible on date links. The phone navigation opened by keyboard, and the dark histogram retained readable axes and units. |

These are visible results from the local in-app browser. Phone widths were emulated. Excluded and healthy dates were exercised together. A calculation failure isolated to one day is outside the two seeded examples.

## Findings from the first two freezes, 8 December 2026

**M11-UX-R04 | High | A December participant row can show another person's January recording.** On `m11-integrated-42ad06586068`, switch directly to **IZTECH · S002 and S004 (UTC)**, apply 95% in Dashboard, expand **IZTECH_S002** and open **06 Jan 2025** in Visualize. Return, restore 80%, and switch to **MeLiDos IZTECH**. In the observed run I visited the Group and Prepare links, returned to Summary, chose equal participant-day weight, tried both histograms, selected **IZTECH_S001**, returned to dots and expanded the participant. The heading and plot said **IZTECH_S001** and **7 included participant-days**. The nested heading said **IZTECH_S002 · Time at or above 250 lx · UTC**. The first date was **06 Jan 2025**, **Excluded**, **3 of 24 h**. Tab on the S001 disclosure focused a link explicitly named **Open IZTECH_S002 06 Jan 2025 in Visualize**. That state persisted through a 15-second wait. Closing and reopening S001 restored its seven December dates. A shorter dataset-only switch worked in a separate session. The first expansion must show S001's December dates and actions together with its own plot without requiring a second toggle.

**M11-UX-R05 | Medium | Back to Summary loses the keyboard reader's place.** On both `m11-integrated-b115c3549428` and `m11-integrated-42ad06586068`, open S001, Tab to **25 Dec 2024**, press Enter, and activate **Back to Summary**. The selected participant, date table, weighting and chart survived. Browser focus landed on the document, and the next Tab reached **Session dataset** at the top. I also observed this after opening S002's excluded **06 Jan** in UTC. Returning focus to the initiating date would let the next Tab reach the next day. For a pointer-opened dot, an associated date or participant control would give the keyboard a meaningful starting place.

The programmer reported a measurement carryover on the first freeze. On `m11-integrated-42ad06586068` I independently observed a direct switch from the six-person melanopic dataset to the UTC dataset open **Photopic illuminance (lx)**. Returning to the original dataset restored its melanopic measurement, 80% rule and 36 included days.
