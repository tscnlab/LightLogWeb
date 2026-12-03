# Explore patterns across recordings

Milestone 10, Slice 3 adds four plot families under **Visualize → Explore patterns**. Build `m10-patterns-d2715fb981a3` adds a dataset for switching between two state columns with photoperiod on. The showcase opens on four participants and 24 local recording dates. [Local showcase](http://127.0.0.1:7577/) · [Slice 2 closeout](../workbench-prepared/README.md) · [Four-slice map](../workbench-vision/guided/README.md#delivery-map)

## Try it

Johannes accepted this build on 3 December 2026 and authorized Slice 4. The frozen Slice 3 launcher and its test route remain available for comparison.

To try the two-state example, select **IZTECH · two derived states** in the dataset picker. Open **Day profile** and select **24 Jan 2025**. Under **Overlays**, switch on **Photoperiod** (moon) and **Recorded state** (stacked layers). Change **State source** from `light.state` to `temperature.state`. All 30 readings from 16:30 to 17:00 local time are in **100 lx or more** for light and **Below 25 °C** for temperature. The night shading stays in place. The same controls work on **Multi-day timeline** and **Double plot**.

Hover over a symbol or focus it for half a second to read its description beneath the controls. The radio groups support arrow keys. Space toggles each overlay independently. [Independent review and phone retest of the preceding build](review.md#r35-mobile-date-heading-retest--3-december-2026)

1. On the opening exposure map, choose the guided row for **IZTECH_S004**. Open **Explore patterns → Double plot**. Follow the teal area across midnight from one labeled weekday into the next. Select the right half of a row and open **Day profile** to see that date. Under **Show as**, try a line or points. Light defaults to an area down to zero, temperature to a line, and irregular timestamps appear as points.
2. Select **Distributions** (the third plot symbol). Under **Clock window** try **Whole day**, then **Custom range**, which opens at **06:00–10:00**. S004 contributes 7,200 readings in the first case and 1,200 in the second. Set **Time per cell** to **5 minutes** to try **06:05–10:05**. Selecting a box or summary row opens an observed interval from a representative date. Returning to Distributions preserves the range.
3. Use **Session dataset → IZTECH · five-minute gap**. Select **Gaps and timing**. The ordinary spacing is 300 seconds. A single 600-second spacing spans the deliberately omitted reading at **12:05 on 8 January**. Choose the gap in the right card and inspect the day profile with 30-minute cells. Five of six expected readings are present from noon. The irregular example also retains the original 12:01 reading and has an unknown denominator.
4. Choose **IZTECH · daylight and device state**. In **Day profile** select both the moon and the layers symbols under **Overlays**. Night has neutral shading, daylight stays clear, and the device state appears in a separate band ending at −0.1 on the measurement axis. Open the timeline or double plot with both still selected. On the ordinary IZTECH dataset, the legend explains which sources are missing. **Plot settings and source** saves the window and both overlay sources for replay in this session.

## Data and interpretation

The opening data use the same local IZTECH snapshot and four selected participants as Slice 2. Distribution comparisons match local clock time across their individual recording dates. The five-minute gap and irregular example reuse the documented selections of original readings. The opening map also offers the native ActLumus 10-second and 30-second streams through the dataset picker. [Fixture attribution, license and pinned SHA-256](../fixtures/README.md#iztech-light-glasses-snapshot) · [Slice 2 data profile](../workbench-prepared/README.md)

The daylight example uses the 7,200 recorded minutes of S004 from 22 through 26 January 2025 in Europe/Istanbul. Prepared revision 1 adds solar day/night using the published Izmir study location (38.3° N, 26.6° E) and a 0° boundary. This represents daylight at the reference site. The recorded STATE column contains only code 0 across these dates. The showcase assigns it no sleep or wear meaning. [Study site](https://ore.eu/article/view/1528) · [LightLogR photoperiod](https://tscnlab.github.io/LightLogR/articles/photoperiod.html)

**IZTECH · two derived states** uses these same readings and solar times. The example classifies each minute of photopic illuminance (`LIGHT`) into three bands, 0 to below 10, 10 to below 100, and 100 lx or more. It classifies sensor temperature (`TEMPERATURE`) as below 25 °C or 25 °C and above. Missing inputs stay missing. These cutoffs were chosen to demonstrate switching, and every band occurs on every retained date. The light trace initially shows melanopic EDI. Choose photopic illuminance under **Measurement** to see the readings that generated `light.state`.

Timeline and gap views show up to seven local dates around the selected date, bounded by the recording. The double plot shows up to three consecutive pairs over four dates. A repeated date in a double plot uses the same observations each time. Timeline spacing uses elapsed seconds. The paired plot uses local clock time and splits at a clock change, so the two occurrences of a repeated hour appear on the same clock axis. Finite, consecutive regular readings can form a line. Irregular readings appear as individual points. A gap at a known cadence can be counted. On an irregular stream only a missing value at a retained timestamp is counted. Outside-file time stays in Recording coverage. [LightLogR double plots and multi-day timelines](https://tscnlab.github.io/LightLogR/articles/Visualizations.html)

Distributions include finite readings from the start up to, and excluding, the end. An overnight range includes the early and late hours of each displayed local date. Each reading counts once, including readings in a repeated local hour. Quantiles use the original measurement units. The example link chooses the recording-date whose median is closest to the group median, with ties resolved by date then recording order. It opens the first contributing cell in clock-window order. Changing to coarser cells rounds the start down and the end up.

Night uses the applied dawn and dusk, full-height neutral shading and opacity 0.2, following the defaults of `gg_photoperiod()`. A categorical band can show up to eight recorded states. Unknown states leave gaps. On recordings with irregular timing, state markers appear only at their observed timestamps. The temporal rendering limit is 65,000 sampling slots in the date window. [LightLogR’s photoperiod examples](https://tscnlab.github.io/LightLogR/articles/photoperiod.html)

Johannes reserved two interaction changes for the final slice. Review all option sections together, then provide previous and next recording/date controls and a compact date grid following Dashboard. Their milestone acceptance checks are in the [project plan](../../project-plan.md).

## Build and verification

The build fingerprint includes all package R sources, app assets, the lockfile, both fixture recipes, the launcher and the pinned RDS. [Build manifest and restart command](handoff.json)

To restart the revised showcase, use the existing project library and the frozen working directory.

```sh
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
cd /private/tmp/lightlogweb-m10-patterns-d2715fb981a3
Rscript --vanilla dev/workbench-patterns/app.R 7577
```

In the development checkout, `Rscript --vanilla dev/workbench-patterns/verify-data.R` checks the pinned observations, paired dates, natural sampling intervals, gap, distributions and calculated daylight. With the server running, `Rscript --vanilla dev/workbench-patterns/verify-browser.R` follows the actual plot and keyboard-equivalent controls. The focused package command is `Rscript --vanilla -e 'testthat::test_local(filter="^(visualize.*|grouping-integration|app-smoke)$")'`.

On the frozen two-state build, both verification scripts passed. R checked every state against its source reading on all five dates and matched the night spans between sources. The browser check exercised the source selector across all three temporal views. The independent reviewer also switched columns in a five-minute interval and confirmed that the shading, selected time and melanopic EDI result persisted. [Two-state review](review.md#two-derived-state-sources--3-december-2026)

On the preceding build, `m10-patterns-3802db6106c5`, all 345 focused R expectations passed without warnings or skips. The packaged source also passed `R CMD check --no-manual --no-tests --no-build-vignettes` with status OK. These checks used R 4.6.1, LightLogR 0.10.3, ggplot2 4.0.3, Shiny 1.15.0 and dplyr 1.2.1.

On that build, in a fresh local Chrome session the four-group map appeared in 6.22 seconds. Switching from Day profile to the timeline took 0.75 seconds, and the noon distributions appeared in 0.42 seconds. The browser check covers 320 and 390 CSS pixel widths, native keyboard selection, delayed hover, caption clearance above the chart, distribution drill-downs and both layers together. [Review record](review.md)
