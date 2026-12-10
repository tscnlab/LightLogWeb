# Milestone 11 Summary handoff

**Accepted and closed on 10 December 2026.** Johannes accepted `m11-integrated-ce96c10b0b58` as the final integrated Summary build. All 126 application and offline fixture files matched the frozen copy at closeout. All local iterations and their dedicated workers are stopped. The links below work after restarting the corresponding build.

## Selector spacing, 10 December 2026

[Open the accepted build after restart](http://127.0.0.1:7623/) · `m11-integrated-ce96c10b0b58`. Only the Summary stylesheet changed from the reviewed plot revision. At 1295, 1024 and 1366 px, Chromium measured 16 px between each selector and both the top and right inner edges of its card. At 390 px the selectors stayed below their headings with matching side insets. Johannes requested no further review round for this spacing change.

To restart this copy on this Mac, run the following from the project root and confirm the build ID.

```sh
Rscript --vanilla dev/summary-integration/freeze.R
cd /private/tmp/m11-integrated-ce96c10b0b58
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/summary-integration/app.R 7623
```

## Plot scope on paged tables, 10 December 2026

**Passed independent review.** [Open Summary on port 7622](http://127.0.0.1:7622/). The footer reads `m11-integrated-6674fef630ba`. Its 126 application and fixture inputs matched the frozen copy. The [Milestone 11 Reviewer](review.md) verified all three plot types, both scopes, keyboard paging, phone layouts and S017’s 27 May return from Visualize. No new findings remain.

1. Select **MeLiDos · 27 participants (UTC)** and open **IZTECH → Weekday**. Choose **Histogram by group**. With **Table range only** off, all 17 participants appear. Select S017 as the bottom group. Open the **100 to under 150 min** interval. Switching the table from **1–12** to **13–17** should leave all five contributors, the stack and the disclosure in place.
2. Turn **Table range only** on. The second range shows five participants, with only S017 contributing to that interval. Return to the first range to see 12 participants and four contributors. The table's Weekday mean and 17-day total stay fixed.
3. Try the pooled histogram and dots. The switch follows the plot type. Turn it off to recover the complete branch on either page. Compare with the six-person overview, where the table fits on one page and the switch stays hidden.

The Summary tests, saved specification, both direct LightLogR comparisons, package build and check, and main and broader browser routes passed. The browser checks covered both directions of keyboard paging at 1366 × 768, 1600 × 1000 and 320 × 700. The main route returned to 36 days and 113.9 min without a visible Shiny error or browser exception. The server logged a background task cancellation during testing. [Details and commands](README.md#plot-scope-checks-on-10-december)

Restart the exact revision from the project root on this Mac after checking the printed build ID.

```sh
Rscript --vanilla dev/summary-integration/freeze.R
cd /private/tmp/m11-integrated-6674fef630ba
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/summary-integration/app.R 7622
```

## Slice 4, styling and workflow, 10 December 2026

**The Milestone 11 Reviewer passed this build for Johannes’s review.** [Open the local showcase](http://127.0.0.1:7621/). The footer reads `m11-integrated-d4a41676ba16`. The copy in `/private/tmp/m11-integrated-d4a41676ba16` matched all 126 application and offline fixture inputs. Johannes accepted the features in Slices 2 and 3 on `m11-integrated-5316a63f5406`. [Workflow comparison](README.md#slice-4-styling-and-workflow) · [Independent review log](review.md)

The independent retest closed M11-UX-R12 through R14 and confirmed the fixes for R10 and R11. All 17 participant links stayed visible while tabbing in both directions at both monitor sizes. The phone range selector stayed in view and the tablet controls showed the selected measurement and threshold in full. The reviewer verified the return from Visualize with the chosen weighting, histogram order and date focus intact. No open findings remain from this pass.

1. From Dashboard, open Summary. Compare the two weights on the six-person overview, switch to **Histogram by group** and choose **Male** as the bottom group. Open **How it works**, then dismiss with Escape.
2. Open **Female → IZTECH_S001 → 25 Dec 2024**. Use **Back to Summary**. Check the date, participant and chart together. Tab should reach 26 December.
3. Choose **MeLiDos · 27 participants (UTC) → IZTECH → Weekday**. Select the **13–17** range, then **1–12**. Use Left and Right with keyboard focus in the range selector. Tab should continue to the coverage link, then the plot controls. Activate **All groups** and Tab as the overview appears. Check that the first group keeps focus.
4. Try the narrow layout's **Jump to distribution** and **Back to table** links and recover from **Unassigned** in the clock-period example. Check both common and long journeys at 1366 × 768 and 1600 × 1000, then check the small-screen layout.

The first Slice 4 candidate, `m11-integrated-d75a814ef71b` on port 7616, remains a separate snapshot. In that build, Shift+Tab from the second range could place S017 below the laptop table. On a 320 px phone the range could disappear above the screen after an arrow key. At 768 px the longest measurement and threshold labels could be clipped.

Only `inst/app/www/css/summary.css` changed between the two snapshots. The revision gives table links room for the focus ring, reserves the larger return offset for dates, keeps the paged list a stable height on narrow screens and gives more room to the two long selectors. To retest, check S017 and S012 via Shift+Tab from each range, change ranges in both directions at 320 and 390 px, and select **Photopic illuminance (lx)** and **Time at or above 1,000 lx** together at 768 px.

The R comparisons with public LightLogR functions, package suite and package check passed. The main, broader and applied-grouping browser routes passed on port 7621. The scrolling checks covered each of the 17 Weekday participants with Tab and Shift+Tab at 1366 × 768, 1600 × 1000, 320 × 700, 320 × 844 and 390 × 844. After Tab from S012 on the smallest screen, switching ranges in either direction left the selected control between 346 and 386 px from the top. The Shiny log recorded background task cancellations during the test sessions. The completed browser checks showed no calculation errors. [Commands and timings](README.md#reproduce-the-checks)

To restart, run the following from the project root and confirm the printed ID before starting the app.

```sh
Rscript --vanilla dev/summary-integration/freeze.R
cd /private/tmp/m11-integrated-d4a41676ba16
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/summary-integration/app.R 7621
```

### Local servers at closeout, 10 December

The closeout check found no listeners on ports 7590 to 7623 and no dedicated R workers in the Summary snapshot directories. The last three servers and their workers had already exited. The process IDs below are historical. Use port 7623 to restart the accepted build.

| Port | Server PID | Build suffix | Purpose and status |
| --- | --- | --- | --- |
| 7623 | 67581 | `ce96c10b0b58` | Accepted showcase with equal selector spacing, stopped |
| 7622 | 57891 | `6674fef630ba` | Plot scope revision, stopped |
| 7621 | 51737 | `d4a41676ba16` | Previous Slice 4 review, stopped |
| 7612 | 31353 | `5316a63f5406` | Accepted features, stopped after the session ended |
| 7616 | 45950 | `d75a814ef71b` | First Slice 4 review, stopped after comparison |
| 7611 | 21053 | `48996c157212` | Earlier day-link review, stopped with no connected clients |
| 7613 | 40814 | `8a87ba47070b` | Layout check, stopped |
| 7614 | 41565 | `7855208bd035` | Layout check, stopped |
| 7615 | 44789 | `d77bd68fee97` | Layout check, stopped |
| 7617 | 49419 | `4c4283794e4e` | Focus check, stopped |
| 7618 | 50037 | `17dec63b20bb` | Phone layout check, stopped |
| 7619 | 50821 | `03749b740aaf` | Phone layout check, stopped |
| 7620 | 51366 | `2b45d48f6230` | Phone layout check, stopped |

To revisit a stopped copy on this Mac, use its suffix and an unused port. For example, this starts the first Slice 4 comparison. Frozen copies live in temporary storage. The freeze script can recreate a snapshot only from a checkout with matching inputs.

```sh
restart_summary_showcase() (
  cd "/private/tmp/m11-integrated-$1" || exit 1
  env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/summary-integration/app.R "$2"
)
restart_summary_showcase d75a814ef71b 7616
```

## Stacked group histograms, 10 December 2026

The **Milestone 11 Reviewer** accepted the combined Slices 2 and 3 feature build for Johannes’s decision on 10 December. Open [http://127.0.0.1:7612/](http://127.0.0.1:7612/) and check the footer for `m11-integrated-5316a63f5406`. All 126 runtime and fixture inputs match the copy in `/private/tmp/m11-integrated-5316a63f5406`. [Independent review log](review.md) · [Four-slice plan](README.md#four-slices-for-milestone-11)

1. On **MeLiDos IZTECH**, select **Histogram by group**. **Stack bars** starts on. The first 50-minute interval contains 14 Female and 2 Male days. Click the orange segment or **Male** in the legend to put Male at the bottom across the chart. Use the blue segment or the keyboard to put Female back. The table, colours and 36-day total stay the same.
2. Turn **Stack bars** off. Female keeps the left position and Male the right, including single bars. The legend and bars no longer change the order. Switch back on and try filtering to one participant, then clearing the filter.
3. In **MeLiDos · 27 participants (UTC)**, open **IZTECH → Weekday**. Choose a participant in a stack and check both group pages and the counts by interval. In the clock-period example, compare 26 contributions with 13 whole days. Try **Unassigned** and return to all groups.

The Summary integration tests, public LightLogR comparisons, stack geometry and click checks, saved specification and three browser routes passed. An initial run sent Enter to **Clear participant filter** while focus was still returning to **Overall**. The rerun verified that focus arrived at **Overall** before checking the clear action. The app stayed frozen. The server logged task cancellation warnings during testing. No calculation or chart error appeared in the completed browser routes.

Two nonblocking keyboard issues remain for the separate workflow slice after feature approval. **M11-UX-R10** covers an early Tab or Enter interrupted by focus returning to **Overall**. Test both immediate and settled keypresses. **M11-UX-R11** covers losing focus after **Next groups** or **Previous groups**. Test both directions at phone and monitor widths and continue by keyboard into the legend without passing through the whole table again.

To restart the frozen copy, run the following from the project root. If recreating the copy, confirm the printed ID before launching.

```sh
Rscript --vanilla dev/summary-integration/freeze.R
cd /private/tmp/m11-integrated-5316a63f5406
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/summary-integration/app.R 7612
```

## Group navigation and day links after a measurement change

The independent reviewer accepted `m11-integrated-48996c157212` on 9 December 2026 for Johannes’s review. At his request, all six running Milestone 11 showcases were stopped. Their ports and background workers were checked after shutdown. The reviewed build uses [port 7611 after restart](http://127.0.0.1:7611/). Its 126 runtime and fixture inputs match the copy in `/private/tmp/m11-integrated-48996c157212`. [Independent review](review.md)

The port 7610 reviewer confirmed the three-level navigation and fixed group positions. A further browser check caught a keyboard activation of S007’s 26 February date immediately after a switch to photopic illuminance. The reopened table briefly retained the melanopic link, which could no longer open the day. Date links now identify the person and local date in the prepared revision across measurements. Opening a date uses the current selection and measurement.

On **MeLiDos IZTECH**, select **IZTECH_S007**. Open a February date with melanopic EDI and return. Visit S001, then select S007 again, switch to **Photopic illuminance**, expand S007 and press Enter on **26 Feb 2025**. The first activation should open **IZTECH_S007_h**, **26 Feb** and **Photopic illuminance**. Back should restore focus to the same date. The [group and histogram route below](#fixed-group-positions-and-three-level-navigation) runs on this candidate too.

All three automated browser routes passed on this build. The independent reviewer also checked the date in both measurement-switch directions, the fixed histogram positions and the three-level route. The 26 February keyboard activation opened the photopic profile on the first attempt, and Back focused the same link. At 320 px a Tab immediately after one expansion briefly moved to the page while the daily rows appeared. The grouped view narrowed from 36 to 12, 6 and 1 participant-days under the applied third level. The broader route checked the selected site's scope, excluded days, both clock periods and the return from a day profile. R 4.6.1 and LightLogR 0.10.3 reproduced the fixture results with both weighting options. [Commands and fixture details](README.md#reproduce-the-checks)

To restart the exact build on this Mac, run:

```sh
cd /private/tmp/m11-integrated-48996c157212
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla dev/summary-integration/app.R 7611
```

In the project checkout, `Rscript --vanilla dev/summary-integration/freeze.R` verifies the copy and recreates it if missing. The matching fingerprint is `m11-integrated-48996c157212`.

## Fixed group positions and three-level navigation

The independent reviewer accepted the histogram positions and three-level navigation on 9 December 2026 on `m11-integrated-3d2496457767`, [port 7610](http://127.0.0.1:7610/). The 126 runtime and fixture inputs match the copy in `/private/tmp/m11-integrated-3d2496457767`. [Review log](review.md)

1. On **MeLiDos IZTECH**, select **Histogram by group**. The first interval has 14 Female and 2 Male days. Compare it with the lone Female bar at 250 to 300 min and the lone Male bar at 350 to 400 min. Each group keeps its side of every interval and every bar has the same width. Filtering to **IZTECH_S007** leaves one active group, with the full bar position and the same Male colour. Clear the filter to recover the original view.
2. Expand **Male** with the two-level setup. The plot still includes all six people. To try three levels on the very same recordings, follow the grouping link to **Group → Edit grouping step in Prepare**. Under **Add a grouping key**, choose **Local date**, then **Add key**. Select **Save changes and preview**, then **Apply**. Return to **Summary** and open **Male → IZTECH_S007 → 02 Mar 2025**. The breadcrumb, table and plot follow the branch. The counts from the overview to the date are 36, 12, 6 and 1 eligible participant-days. Only this local browser session is affected.
3. **IZTECH · morning and afternoon** illustrates a two-level grouping where each person contributes to both categories. Open **Morning** to see those contributions in both cards. The [showcase guide](README.md#why-some-rows-expand-and-others-open-a-group) explains the rule for all grouping keys.

The direct checks in R 4.6.1 and LightLogR 0.10.3 reproduced both overall means and every level down to the selected date. In ggplot2 4.0.3 the centres of the Female and Male bars are respectively one-quarter and three-quarters of the way through each occupied bin. The 12-group weekday page preserves the legend positions for all its bars. The browser check applied the third level using the six-person dataset’s existing recipe. Filtering, paging, empty-group recovery and the morning/afternoon day-profile round trip passed on desktop and phone. [Reproducible checks](README.md#reproduce-the-checks)

To restart this exact build on this Mac, run:

```sh
cd /private/tmp/m11-integrated-3d2496457767
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla dev/summary-integration/app.R 7610
```

## Equal-width bars and bin edges

The independent reviewer accepted the histogram refinement on 9 December 2026 for Johannes’s decision. The reviewed build is `m11-integrated-567c207fe837` on [port 7609](http://127.0.0.1:7609/). Its 126 runtime and fixture inputs match the copy in `/private/tmp/m11-integrated-567c207fe837`. [Independent findings](review.md)

On the opening **MeLiDos IZTECH** dataset, choose **Histogram by group**. The first 50-minute interval contains 14 Female and 2 Male days. Compare either bar with the lone Male bar in the final interval. Every bar on the plot has the same width. A tick and a vertical grid line identify every edge from 0 to 400 min. At narrow widths some numeric labels can be skipped while the ticks stay visible.

In **MeLiDos · 27 participants (UTC)**, open **IZTECH → Weekday**. There are four bars from 100 to under 150 min. The single bar in the following interval is centred and has the same width as each of those four. Switch to **Histogram, all days** to see the same boundaries through 500 min. Groups without an eligible day are omitted from the grouped chart and its legend. Their coverage remains in the table. The deliberately unused group in **IZTECH · morning and afternoon** illustrates this case.

The focused Summary tests and both offline fixture checks passed in R 4.6.1 with ggplot2 4.0.3 and LightLogR 0.10.3. The reviewer checked six widths from 320 to 1440 CSS pixels, with light and dark phone views. Broader app verification is deferred for this visual iteration. The previously recorded R10 concerns keyboard focus when returning to **All groups**.

To restart the exact build on this Mac, run the following in a terminal.

```sh
cd /private/tmp/m11-integrated-567c207fe837
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla dev/summary-integration/app.R 7609
```

From the checkout, `Rscript --vanilla dev/summary-integration/freeze.R` verifies the copy and recreates it if missing. [Independent review log](review.md)

## Previous participant-filter revision

The independent reviewer accepted the three participant-filter and histogram changes on 9 December 2026. Build `m11-integrated-bc269e5484b2` is running at [the reviewed local showcase](http://127.0.0.1:7607/). The 126 runtime and fixture inputs match the copy in `/private/tmp/m11-integrated-bc269e5484b2`. One minor keyboard issue remains. Pressing Tab immediately after returning to **All groups** can take an extra Tab to reach **IZTECH**. [Independent observations and R10](review.md)

In **MeLiDos · 27 participants (UTC)**, use **Filter participants** to add **IZTECH_S002** and **IZTECH_S007**. Both IDs stay in the field. The table and chart identify the two participants and their four included days. The group-weighted mean is **111.2 min**. Remove S007 to see S002's two dates, **7–11 January 2025**, and its mean of **64.5 min**. Use **Clear participant filter** to show the full dataset. The dataset picker identifies the source. The date range and both cards describe the current selection and group.

With the filter clear, open **IZTECH → Weekday → Histogram by group**. The first page's 100 to under 150 min interval has four adjacent bars. An interval containing just one group uses its width for that group. The bin edges and horizontal scale are fixed for the prepared dataset, measurement, focus metric and applied coverage. The interval list beneath the plot names the people and counts. Paging and filtering retain their colours.

To restart the exact build on this Mac, run the following in a terminal.

```sh
cd /private/tmp/m11-integrated-bc269e5484b2
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla dev/summary-integration/app.R 7607
```

From the checkout, `Rscript --vanilla dev/summary-integration/freeze.R` creates the frozen copy and verifies its hashes.

## Combined Slice 2 feedback and Slice 3

The independent reviewer accepted `m11-integrated-3fc2c9188ffb` for Johannes’s review on 9 December 2026. It is running at [the combined showcase](http://127.0.0.1:7606/). All 126 runtime and fixture inputs match the copy in `/private/tmp/m11-integrated-3fc2c9188ffb`. The build includes the three requested Slice 2 changes and two additional offline datasets for broader groupings. The reviewer closed R07, R08 and R09 on the preceding build `m11-integrated-fecbda1e9d8c` at port 7605. The final correction keeps empty group labels typed as text so that the chart description and specification can be generated with zero rows. The reviewer verified empty-group recovery on desktop and at 320 pixels. Two independent visible trips from S007’s photopic recording to the upper S001 zero dot opened 25 December on the first click. [Independent verdict](review.md)

Start with the six-person dataset. Check the folded top-level groups and the colours and counts in **Histogram by group**. Open S007's **02 Mar 2025** in Visualize, select **Use full dataset range**, and step back one date. The control in **Appearance** uses the same range.

Choose **MeLiDos · 27 participants (UTC)**. There are 34 eligible dates out of 44. Open **IZTECH → Weekday** and page between 17 people, then search for S007. TUM and UCR show the exclusions from their short extracts. Choose **IZTECH · morning and afternoon** and compare the pooled histogram's 13 whole days with the grouped histogram's 26 contributions. Open **Morning → IZTECH_S007** to see how much of a day contributed. Select the date to open its recording. The declared empty group is labelled and can be left via **All groups**.

To restart this frozen copy from the project environment on this Mac:

```sh
cd /private/tmp/m11-integrated-3fc2c9188ffb
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla dev/summary-integration/app.R 7606
```

In the checkout, `Rscript --vanilla dev/summary-integration/freeze.R` verifies the copy and recreates it if missing. The [showcase guide](README.md) includes the subset selection, weighting rules and checks.

This revision adds a new search field that accepts an ID immediately and keeps the selected participant visible below it. On a group histogram with five or more series, **Group counts by interval** lists the occupied bins. Open **100 to under 150 min** on the first IZTECH weekday page to read S005, S007, S008 and S010, each with one day. The empty clock-period plot now offers **Back to all groups**.

The preceding combined build, `m11-integrated-30c77b75a705` on port 7604, received R07, R08 and R09 in the [independent review](review.md). Both freezes use the same offline recordings and scientific calculations.

## Previously reviewed Slice 2 build

**Reviewed build `m11-integrated-8b51bdb5f0d8`** runs at [the local Slice 2 showcase](http://127.0.0.1:7602/). The independent reviewer accepted this build for Johannes's review on 8 December 2026 and closed M11-UX-R04, R05 and R06. Its footer shows the build ID. The server and background R worker load the same frozen source from `/private/tmp/m11-integrated-8b51bdb5f0d8`. All 122 runtime and fixture inputs match the freeze byte for byte. [Independent verdict and owner route](review.md)

The first freeze, `m11-integrated-b115c3549428`, could inherit the previous dataset's measurement on a direct switch from Summary. Revision `m11-integrated-42ad06586068` only takes a Dashboard focus from a dataset the user actually viewed in Dashboard. The two-person fixture therefore starts with its own photopic primary on a direct switch.

The independent review of that revision found that returning to S001 could leave S002's dates in the expanded table. Groups and participant disclosures now have distinct identities for each dataset, prepared revision and coverage policy. The reviewer closed M11-UX-R04 on `m11-integrated-3e082365ff4b` after inspecting all seven December dates and their links on the first expansion after S002's UTC January dates.

The reviewer closed M11-UX-R05 on `m11-integrated-258e236ede3a`. **Back to Summary** returns focus to the initiating date or, following a plot dot, the distribution heading. The implementation uses the same guarded focus handler as the Dashboard's route to Metadata.

The reviewer closed M11-UX-R06 on this freeze. At 320 CSS pixels, S007's 27 February, S001's 28 December and S007's photopic 26 February each opened on the first attempt after a participant change. The local date selector, heading and profile agreed. The upper S001 dot at zero opened 25 December. The date, recording and display-group controls distinguish separate visits so a response from an earlier participant cannot replace the requested date.

For review, open the six-person dataset, switch the weighting and plot type, and inspect a measured zero in the Visualizer via both the dot and its date link. Try S007 with photopic illuminance to exercise a person beyond the Visualizer's normal initial group selection. Check the return to Summary, including the open participant. Switch to the two-person UTC dataset and apply 95% instead of 80% under Dashboard's **Quality & coverage**. At 95%, open S002's excluded 6 January UTC date in Visualize, restore the 80% rule and return to the six-person dataset. Check the nested daily display and histogram captions on a phone. [Test route and numerical reference](README.md)

To restart the exact frozen local copy on this Mac:

```sh
cd /private/tmp/m11-integrated-8b51bdb5f0d8
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla dev/summary-integration/app.R 7602
```

From the checkout, `Rscript --vanilla dev/summary-integration/freeze.R` reproduces the fingerprinted copy and verifies its hashes. Running `Rscript --vanilla dev/summary-integration/app.R 7595` from the repository root starts a working-tree instance.
