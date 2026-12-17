# Exposure metrics with cards

**Slice 4 accepted on 15 December 2026.** The [Slice 5 integration](../metrics-integration/README.md) runs inside LightLogWeb. The following review instructions describe the frozen standalone trial. [Episodes and smoothed light](http://127.0.0.1:7671/?sample=episodes) · [Build, checks and restart](slice-4.md) · [Accepted Slice 3](slice-3.md) · [Accepted Slice 2](slice-2.md) · [Card vision](freeze.md). This standalone workbench uses the project's preparation, grouping and worker code with local recordings.

[Try an overnight calculation](slice-4.md#midnight-and-the-hour-controls). **Metric-specific default** calculates each date separately. Under Participant grouping, choose **⇥ Continue across days** on a pulse, episode, threshold crossing or smoothed light card. Timeline keeps the date and hour selectors. A continuous curve can appear alongside daily events. Focus the continuous card alone for **Whole recording**.

## When do short interruptions make a difference?

1. Open [Episodes and smoothed light](http://127.0.0.1:7671/?sample=episodes) and choose **Calculate**. In **Timeline** look at S002 on 8 January 2025. Five pulses include 47 minutes. Six uninterrupted episodes cover 42 minutes.
2. Choose **Selected hour** in **View**. The first pulse spans a five-minute break. Open **Episode boundaries** and **Minute values and interval membership**. From 11:21 through 11:25 the readings count for M1 alone. Set M1’s **Max break (min)** to 0 in **Settings**. Calculate again. Both cards now count six events.
3. Change the **Half-life** of M3 from 90 to 15 minutes. Calculate to see the curve respond faster to changes in the readings. The previous two results are reused. **Table** compares counts across days and gives the availability of the time series. Only scalar results appear in **Distribution** and **Scatterplot**.
4. Add **Threshold crossings** from **Dynamics** and calculate. Focus it with M3. The [crossing list](slice-4.md#daily-comparison-and-threshold-crossings) gives both readings behind each marker. The first upward change at 250 lx on 8 January is at 11:13.

Try the [shortened dates](http://127.0.0.1:7671/?sample=partial-days&set=episodes). S002 on 7 January falls below the 80% minimum. On 12 January there is enough coverage for observed events. A missing part of the day prevents a full-day smoothed curve.

Find **Light episodes** under Duration and **Smoothed light** under History. **Light pulses** starts with count in Dynamics, mean duration in Duration, mean level in Level and mean midpoint in Timing. Settings also offers total duration and mean start and end times. See [the definitions and checks](slice-4.md#what-the-cards-return).

## Move between the overview and a comparison

1. In the [timing showcase](http://127.0.0.1:7671/?sample=timing), set M3 to **Darkest**, change it to 8 h and tick **Wrap**. From **Level** add **Barroso metrics**, choose **Calculate**, then **All participants**. Compare the three [Overall rows](slice-3.md#overview-and-focus).
2. Select the face of M6, M1 and M2 in that order, or use their **Focus** buttons. The three columns appear together. The check marks show selection order. The other cards explain why they cannot join. All settings remain editable. When the table sits below the cards, use **Jump to results**. Follow a coloured column heading back to its card.
3. Use **Show overview**. Open the first **Overall**, then **S002**. Change M3 to 6 h and calculate again. Both rows stay open. Only M3 runs again. Calculate once more to see that all six can be reused.

Try **Equal per daily result**. Each of the ten people has six complete days. Both choices give 3.79 lx for the wrapped L8 level and 13:35 for the rounded half-dose time. Light-weighted time changes from 13:50:21 to 13:50:24. [See the same cards with unequal day counts](slice-3.md#weighting-check).

## Compare timing and rhythms

Choose **Calculate**. S002’s highlighted **Overall** row shows the [means across six days](slice-3.md#overall-for-one-person). Half-dose time is 12:24, light-weighted time is 13:15:05 and the brightest ten-hour window averages 290 lx. Each daily result has equal weight. Clock times use a circular mean so 23:55 and 00:05 average to midnight.

Open **Overall** and compare 8 January. The cumulative exposure was closest to half the day’s total at 11:45. Light-weighted time was 13:21:27. The brightest ten-hour window began at 10:17 and included the minute at 20:16. The two rhythm indices use all six days together. Their own Overall row expands to show the recording period.

In the [shortened example](http://127.0.0.1:7671/?sample=partial-days&set=timing), compare the excluded and insufficient results. Open a LightLogR warning. Change the Dashboard minimum from 80% to 100%, apply and calculate again. Four full days remain for S002.

**Calculate** reuses unchanged cards from the last calculation in this session. The status shows how many ran and how many were reused. A change to the committed data, grouping or coverage rule requires a fresh calculation. **Show results for**, table options and charts use the saved results. Editing settings leaves those results and their labels in place until the next calculation.

**Choose preset** offers four editable sets. **Typical metrics** uses the 15 settings from LightLogR 0.10.3. Replace the cards, then **Calculate**. All six tables start with their Overall rows folded. Open a row for details or use **Table columns** to choose a set. Alternatively open the [typical set on all six complete days](http://127.0.0.1:7671/?sample=six-days&set=typical). Find light dose under **History**, threshold crossings under **Dynamics** and MDER under **Spectrum**.

## Compare ten people over six days

Open the [partial-day example at 80%](http://127.0.0.1:7671/?sample=partial-days) and choose **Calculate**. This example deliberately shortens the first and last dates of three recordings. Open **S002** for a day with 75% coverage and another with 83.3%. Open **S005** for the [one-minute difference at the cutoff](slice-2.md#partial-days-at-80).

In **Table**, choose **Equal per daily result** under **Overall mean**. Overall TAT250 changes from 149.1 to 153.5 min. Each person’s own row stays the same. Select **Use complete days only for means** and Overall becomes 158.9 min. S002’s 12 January value stays visible with **Left out of means**. The Dashboard rule and plot filters stay unchanged. [See the weighting checks](slice-2.md#weighting-daily-results) and the [weekday/weekend preview](slice-2.md#weekday-and-weekend-preview-for-slice-5).

The [complete six-day example](http://127.0.0.1:7671/?sample=six-days) uses all the original dates. The first row shows the overall mean. Each of the next ten rows gives one person's daily mean. Open **S002** to see how its six dates contribute. Select one person under **Show results for** to see their Overall row and dates directly. The [smaller example](http://127.0.0.1:7671/) keeps the original complete and partial dates. The links between examples open a separate session so the current settings and results stay available.

The [calculation checks](slice-2.md#six-day-example-and-scatterplot-legend) explain which days count. Table summaries do not enter either chart. In **Scatterplot**, Pearson r and R² sit with the legend below the plot. Each of the 60 dates contributes one pair for the two starting duration cards.

## Try a question

**How long was each person at or above a chosen light level on each recorded date?**

1. Click **Calculate** for the two duration cards and a comparison level. The two times are minutes at or above the thresholds. Their bars have a common scale, even across tables. Compare one person's full day with the two partial dates. Try 6 h instead of 13 h on the third card. The saved answer keeps its name and settings until you calculate again.
2. Choose a tile above the list or use **Add a metric** below it. Both add a card at the end and move focus to it. Try adding the same type twice. The × removes just that instance, leaving the other numbers unchanged. Open **Settings** and change **Comparison** to **At or below** or **Between**. The card title follows the choice. Names follow the settings until you enter your own. Clear the name to resume automatic naming. Change thresholds or hours directly on a card. **Settings** also contains the result name, measurement and grouping. Choosing an explicit measurement keeps it fixed when the shared measurement changes. Use **Show results for** to read one person's dates.
3. Add **Melanopic DER**. Its two inputs always appear together. Try leaving photopic illuminance unassigned, calculate, then restore it. Other cards still calculate. Open **One-minute MDER values** to inspect the individual readings.

The settings summary distinguishes inherited choices from fixed choices. Prepare applies a recording and analysis grouping. Group shows those applied keys. Dashboard controls the daily minimum. These operate on committed state. Each card can follow the shared grouping, add local date for daily metrics, keep exactly the applied groups or pool eligible observations. Metrics requiring one timeline cannot pool across people. Calculations use the resolved measurement, the per-instance grouping resolver and the same pinned input throughout a request. Separate tables identify different measurements and groupings. Tables split after three result columns to keep the numbers legible. For a different view of the same calculation, choose **Distribution** for dots or a histogram, or **Scatterplot** to pair two cards. The R and tidy views preserve the connection between IDs, labels, parameters, groups and outcomes.

## Compare the same two metrics across days

Choose **Scatterplot** with the two starting durations. Try **Show regression line**, then **Show complete days only**. Pearson’s r, R² and the optional line refer to the visible pairs. Each pair counts once, including observations at the same coordinates. A person can contribute several days. These are descriptive statistics. See [the calculation and limits](slice-2.md#card-order-and-scatterplot-refinement).

On these dates in Istanbul, a complete date has 1,440 usable one-minute readings for the selected measurement. A partial date has fewer. The Dashboard minimum decides whether a date qualifies. In this example the first and last dates each have 12 hours. They pass at 50% and are excluded at 80%. Even when they pass, a metric requiring 13 hours has insufficient time.

## Six ways to look for a metric

[Hartmeyer and Andersen (2024), *Towards a framework for light-dosimetry studies: Quantification metrics*](https://doi.org/10.1177/14771535231170500) discuss six characteristics in [sections 4.1 to 4.6](https://infoscience.epfl.ch/bitstreams/097828f2-e448-40a3-9892-8d92d0be1163/download#page=2). The six tabs use short names. **Dynamics** means temporal dynamics, **History** means exposure history and **Spectrum** means spectral composition.

Choose **Bright or dark window** under **Timing** for the M10 midpoint or under **Level** for the M10 mean. **Settings** also offers the first or last included minute. **Barroso metrics** starts with the bright threshold under Level, the longest bright spell under Duration and circadian variation under Dynamics. Both ways to add a card offer these same choices. The card’s category follows the selected field. The column heading keeps the saved category until you calculate.

| Category | Working example | What the result means |
| --- | --- | --- |
| Duration | Time by light level | `duration_above_threshold()` counts minutes at or above, at or below, or between two levels. A range includes its lower boundary and excludes its upper boundary. Zero minutes means no observed hit. |
| Level | Level for duration | `threshold_for_duration()` finds the highest level reached or the lowest ceiling met for the requested total time. Separate minutes can contribute. A zero level and too little time are different results. |
| Timing | First, mean or last time | Under **Settings**, choose **Time to report** and **Comparison**. `timing_above_threshold()` returns the first, mean or last qualifying timestamp. The mean uses dates and times and is rounded to the nearest second. No qualifying minute is labelled **No match**. |
| Dynamics | Threshold crossings | `frequency_crossing_threshold()` counts changes between below and at or above a level. This example requires consecutive minutes. |
| History | Light dose | `dose()` sums measured light over time in lx·h. This is cumulative exposure. The example checks continuity and uses a one-minute epoch. |
| Spectrum | Melanopic DER | One dimensionless ratio per eligible original measurement pair. The headline is the median of these minute ratios for the group. |

**Disparity index** compares consecutive readings under Dynamics. **Recorded time** counts usable minutes under Duration. The [timing and rhythm cards](slice-3.md#what-the-cards-measure) and [three new cards](slice-4.md#what-the-cards-return) bring the total to 18. Seventeen call public LightLogR functions, covering the 15 roadmap functions, recorded time and episode extraction. The remaining card is MDER. See the [version audit](../metrics-vision/inventory.md) for aliases and scope, and the [Slice 2 notes](slice-2.md) for the original settings.

### Why MDER has two fields

[CIE TN 015:2023, Table 2](https://files.cie.co.at/CIE_TN_015_2023.pdf#page=13) defines the daylight efficacy ratio using equivalent daylight illuminance divided by photopic illuminance. LightLogR 0.10.3 has no public MDER function. This example applies the definition to the prepared MEDI and LIGHT values in lx from the same device and minute. Both roles are prefilled because this fixture has only one confirmed channel for each. The shared measurement cannot overwrite either one.

A valid photopic zero counts toward recording coverage. It gives no ratio. A melanopic zero with positive photopic illuminance gives a real zero. Missing, nonfinite, negative and implicit readings cannot enter the ratio. A very small denominator can amplify measurement noise. The card uses no invented noise cutoff. **The group median is a proposed display choice.** A ratio of group averages would answer a different question. The definition applies to the individual minute values. This limited example needs no spectral reconstruction, model or alignment across instruments. Those remain with Milestone 16.

```r
# For a prepared, observed group with both columns in lx
ok <- with(x, is.finite(MEDI) & MEDI >= 0 & is.finite(LIGHT) & LIGHT > 0)
minute_ratios <- with(x, MEDI[ok] / LIGHT[ok])
if (length(minute_ratios)) median(minute_ratios) else NA_real_
```

## Boundaries and decisions

The [Slice 4 record](slice-4.md) covers eligibility, numerical checks, the source and server log. The [six-slice plan with acceptance checks](../metrics-vision/README.md#six-proposed-slices) still applies. Slice 5 connects these cards to the active dataset and adds weekday and weekend summaries. The last slice remains a separate styling and workflow review after Johannes accepts the features and integration.

The programmer owns the local Shiny servers. Keep only active work, review, owner trial or requested comparison sessions. Verify the build, process, command and working directory, stop unused instances and their dedicated workers, and check that their ports are released. Leave other projects and active owner sessions alone. Restart from the frozen files when needed.
