# Visualize workbench, Milestone 10, Slice 4

Johannes accepted Slice 4 and closed Milestone 10 on 3 December 2026. All four slices are complete. In the main app, open **Visualize** with a session dataset to explore its prepared measurements and applied grouping. The offline showcase opens the same workbench with four IZTECH recordings. Its footer identifies the accepted build as `m10-final-f09ae87dc7ec`. [Open the local showcase](http://127.0.0.1:7587/) · [Slice 3 closeout](../workbench-patterns/README.md) · [Original four-slice map](../workbench-vision/guided/README.md#delivery-map)

## Try the workbench

1. From the opening four-person map, choose **Explore patterns → Distributions**. Under **Clock window**, select **Whole day**, then **Custom range** from **06:00** until **10:00**. S004 contributes 7,200 readings across its five full dates and 1,200 across the five mornings. Select its result to open a contributing day. Switching back to Distributions restores the morning window.
2. On **Day profile**, choose any recorded date from **Local date**, or move one day with the arrows. The menu shows the weekday. On a wide screen, the same row holds **Show as**, **Compare with** and **Overlays**. Choose **Boxplots** or change the comparison, then move to the next date. The inspected time carries over. The same navigator appears on **Recording coverage**, the timeline, the double plot and the gap plot.
3. Use the dataset picker to choose **IZTECH · two derived states**. On **Day profile**, enable **Photoperiod** and **Recorded state**, then change **State source** between `light.state` and `temperature.state`. Switch to the timeline to follow the same selection over several dates. The source rules use measured photopic illuminance and sensor temperature. The solar layer uses the prepared Izmir reference site.
4. Choose **IZTECH · all 17 recordings**. Use **Display groups** above the map to select up to eight groups. Open **Appearance** to try **Cividis**, **One column** or the full dataset measurement range. **Plot settings and source** identifies the measurement column, units, range and display grouping. Save a view, change its appearance, then replay it.

## Controls and data

The shared row gives Measurement, Time per cell, Display groups, Dates per group and Inspect interval a consistent position wherever each applies. Participant chips keep the same width when switching tabs on a phone. The active plot’s choices follow these fields. For a whole-day distribution every observed reading counts once regardless of cell size. A custom window uses the selected cell size to set the available endpoints. The band switch sits beside the map’s colour key. **Appearance**, beside the page title, opens the settings for scale, range, chart height, source names and map presentation. It closes with Escape, the close control or a click elsewhere.

Recording-specific plots offer the physical recordings within the selected display groups. Changing recordings keeps the same calendar date when possible and otherwise selects the nearest local date, with an earlier date winning a tie. The date menu reaches every date in the recording. The arrows are disabled at the first and last choices. On a phone the recording and date controls precede the plot choices.

Light in lux defaults to the LightLogR symlog scale. Other measurements default to linear. Users can choose either scale explicitly. The optional fill bands have fixed boundaries for lux and data-dependent boundaries for other units. Variable labels and units come from the measurement metadata. Prepare supplies the values and Group supplies the display groups and effective timezone. Both are linked from the source line. A saved view belongs to its session, dataset, prepared revision and grouping.

## What informed the layout

The design review on 3 December 2026 compared the documented workflows in Tableau and Grafana with published interaction-design guidance. Tableau puts active filters directly in the view and gives each filter its own presentation settings. Grafana shows the time picker on the dashboard for repeated range changes. These precedents informed the visible group and clock controls. [Tableau’s interactive filters](https://help.tableau.com/current/pro/desktop/en-us/filtering.htm#display-interactive-filters-in-the-view) · [Grafana’s dashboard controls](https://grafana.com/docs/learning-paths/read-dashboard-panels/find-dashboard-controls/)

In an experiment using the periodic table, Ahlberg, Williamson and Shneiderman found that students completed searches faster with directly adjustable graphical queries than with either of two form-based interfaces. In this workbench, the corresponding design choice is to let people change the clock window and see both the plot and denominators update immediately. [Dynamic Queries for Information Exploration](https://www.cs.umd.edu/~ben/papers/Ahlberg1992Dynamic.pdf)

Heer and Shneiderman describe filtering and selecting as recurring activities in visual analysis. Nielsen recommends disclosing infrequent choices on demand. We kept the current plot’s questions together, including which recordings, which hours, which comparison and which overlay. Appearance holds persistent presentation choices. Johannes’s boxplot task provides the practical test of that distinction. [Interactive Dynamics for Visual Analysis](https://idl.uw.edu/papers/interactive-dynamics) · [Progressive Disclosure](https://www.nngroup.com/articles/progressive-disclosure/)

The independent reviewer found that the interval picker moved about 415 pixels when switching from Day profile to Timeline on the first revision. The shared fields now occupy fixed positions at each layout width, followed by the active plot’s choices. W3C gives a related rationale for keeping repeated navigation predictable. [Consistent navigation](https://www.w3.org/WAI/WCAG22/Understanding/consistent-navigation.html)

All IZTECH examples use the pinned one-minute MeLiDos light-glasses snapshot in Europe/Istanbul. The initial four panels contain 34,560 observed melanopic EDI readings on 24 participant-dates. S001 has 24–30 December 2024, S002 and S003 have 7–12 January 2025, and S004 has 22–26 January 2025. The ordinary source also retains S005 for calendar-date comparisons. The full source has all 151,200 rows from 17 recordings. The remaining examples include the 10-second and 30-second LightLogR streams, S003’s five-minute demonstration with one omitted timestamp, an irregular variant, and the two S004 daylight examples. [Snapshot provenance and SHA-256](../fixtures/README.md) · [Didikoglu et al., IZTECH v1.0.1, CC BY 4.0](https://doi.org/10.5281/zenodo.16638739)

## Size, gaps and reproducibility

The static plots use native Shiny selection and keyboard controls. At most eight groups and 160 group-date rows are displayed at once. The prepared-input guards are 500,000 rows, one million native slots, 366 local dates per recording and 2,000 candidate groups. The UI offers a route to a smaller view when a guard is reached. The eight-group limit applies to an active selection, so the complete 17-person dataset stays available in the picker.

Temporal plots shorten dense windows around the inspected date to stay within 65,000 slots. If even one date, or a required pair for a double plot, exceeds the budget, the workbench offers the day profile or distributions. A day profile above 65,000 slots across its focus and direct comparison draws one mean per observed time cell. The readout retains the original readings. Gaps are preserved and a cell without an observation contributes no point. The interval table, distribution and coverage use each source’s sampling cadence. An irregular source reports the available observations and timestamp spacing.

## Build and verification

At closeout the full browser journey on the accepted build opened the four-recording map in 5.91 s, an S004 day in 0.79 s and the timeline with both overlays in 0.57 s. Switching to the 17-recording source took 4.69 s and selecting eight groups took 0.69 s. The dense-day check recovered from a fully missing interval and displayed all 300 recorded observations in the following five minutes. R verified the pinned snapshot, the 34,560 readings in the default selection, the distribution counts and the fixtures’ sampling intervals. [Verification manifest](handoff.json)

The staged source reproduced the accepted build identity and its 111 checked app and project files matched the repository manifest. The R source package check finished with status OK, with tests run separately. Chrome also exercised the installed package through its public launcher, from an empty session through loading the built-in sample to its exposure map and day profile.

The full R suite passed 9,012 expectations across 677 test cases, with no failures, errors or skips. Five warnings came from tests that trigger a worker failure, a malformed import and three cancellations. All 177 visualization expectations passed without warnings.

The independent reviewer accepted the compact control row in `m10-final-f09ae87dc7ec` on 3 December 2026. They confirmed the timeline controls fitted beside the date at a 1,280-pixel window width. At both 320 and 390 pixels the help button stayed beside the overlays. Enter opened the help and Escape returned keyboard focus to the button. [Independent review](review.md#r40-retest--3-december-2026)

The navigation check ran at 320, 390, 768, 1,024, 1,280, 1,390 and 1,540 CSS pixels. At the three widest sizes Day profile and Timeline each fitted their plot choices beside the recording and date menus. The other widths kept controls in reading order and kept the help button beside the overlays. Choosing a local date, stepping by keyboard and changing recordings all preserved the inspected interval. The opening map on this build took 6.22 seconds and the relevant R test file passed all 36 expectations.

On 3 December 2026 the independent reviewer accepted `m10-final-b2dcf8444e69` for Johannes’s final design feedback. On desktop and phone, they confirmed that Dates per group stays in place on the map, day profile and distributions. The inspected time and participant chips also held their positions between Day profile and Timeline. This closes R39 alongside the earlier findings on weekday placement, group recovery and laptop-width question labels. [Build manifest](handoff.json) · [Independent review](review.md)

On `m10-final-b2dcf8444e69`, the opening map took 6.42 s, the S004 day profile took 0.82 s and switching to the timeline with both overlays took 0.58 s. Opening the full source took 5.17 s. Selecting eight groups within that source took 0.79 s. The browser exercised all three distribution windows, both overlays, saved appearance and empty-group recovery. R verified the whole-day and morning sample counts, the source dates and the mixed sampling cadences. The focused visualization suite on that build passed 177 expectations and the source package check finished with status OK. [Test counts and versions](handoff.json)

From the repository root with the project R environment restored, start the four-recording showcase in a terminal.

```sh
Rscript dev/workbench-final/app.R 7587
```

In a second terminal, use the same directory and R library for the checks.

```sh
Rscript dev/workbench-final/verify-browser.R --navigation
Rscript dev/workbench-final/verify-data.R
Rscript dev/workbench-final/verify-browser.R
Rscript dev/workbench-final/verify-dense.R
```

The browser check uses a separate local Chrome session. Set `LLW_FINAL_PORT` when testing a different port. The separate dense-day check starts and stops its own local server with two labelled synthetic one-second traces. It verifies the 65,000-slot fallback, the comparison crosses, a completely missing cell and the count of 300 original readings in the next five minutes. Plot specifications can be saved and replayed in the same session. Project-file persistence and export belong to Milestone 13.
