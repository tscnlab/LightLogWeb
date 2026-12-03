# Milestone 10 · Visualization workbench vision

The owner closed Slice 1. Slice 2 carries the journey into the active prepared dataset. [Prepared workbench and test route](../workbench-prepared/README.md)

The current vision opens with four interactive LightLogR heatmaps. Pick a day, compare its minutes with another person or a group, and check its recording coverage. The material below documents the first prototype. [Current vision, data, evidence and restart](guided/README.md) · [Open the redesigned workbench](http://127.0.0.1:7553/)

**Owner trial and independent review, 1 December 2026.** Frozen build
`m10-s1-3edf433ee1dc` is listening at <http://127.0.0.1:7540>.
The footer identifies the first 12 hex digits of the executable app.R SHA-256.
The existing dev checkout supplies the Milestone 9 wordmark and typeface.
From the repository root, restart a stopped listener with
`Rscript --vanilla dev/workbench-vision/app.R`. Use a fresh browser session
for the initial view. No credentials or live data access are needed.

## Owner and reviewer route

1. Open Visualize. Compare four measured daily profiles on common axes.
   Read each panel's date. Switch to day 2, try the linear light scale,
   then restore pseudo-log. Uncheck and recheck a participant.
2. Open Recording coverage, select IZTECH_S004 and read its dated rows.
   Across 22–26 January the MEDI series has 4,128 minutes at or above 1 lx,
   300 positive minutes below 1 lx, 2,772 measured zeros, and zero missing.
   The two surrounding days contribute 2,880 minutes outside the file.
3. Choose Auxiliary ambient channel. All 7,200 in-file minutes have missing
   AMB.LIGHT values. This is a channel availability check. The neighbouring
   days remain outside the file. Neither state estimates wear time.
4. Visit Prepare and Group to inspect the basis, then return to Visualize.
   Return to Daily profiles. Participants, day and scale carry through.
   To test recovery, clear all four participants and select one again.

## Vision

A researcher comparing people should see the shape of the day before choosing
a plotting function. Small multiples preserve each person's identity while
exposing both the true date and a common clock axis. Points reveal observed
minutes without drawing a line through an unobserved interval. The dated
coverage view replaces magnitude with minute status for closer inspection.
The adjacent counts make narrow intervals readable. Choose the active view
once, then adjust only controls that affect it. Settings disclose the exact
source hash, view, variable, participant, window, time zone and rendering
convention. The source and working selection survive navigation in this session.

In the intended app the selected prepared measurement revision and applied
Group plot preference feed a reproducible specification. Changing that basis
invalidates a previous result. Navigation and unapplied drafts preserve it.
Here Dashboard, Prepare and Group are read-only context pages and the data
basis is fixed. Plot choices take effect immediately and affect only this
browser session. Refresh resets them. Static ggplot2 is sufficient for the
vision. Later families should use public LightLogR functions where their
semantics match the selected operation. Longer renders need explicit execution
and a stale-result check before replacing the current chart. Metric computation,
reports, export, production deployment and live import are outside this slice.

## Real data and selection

In R, verify the pinned snapshot before subsetting. Sort anonymous IDs and take
the first four. Retain every row for each, using Id, Datetime, MEDI, AMB.LIGHT
and is.implicit. Local dates and minutes use Europe/Istanbul. Daily comparison
offers recording days 1–5, which exist for every person. The coverage grid uses
each person's full time span plus a day on either side. Dates below are inclusive.

| ID | First local date | Last local date | Finite explicit MEDI minutes | Day 1 minutes |
|---|---|---|---:|---:|
| IZTECH_S001 | 2024-12-24 | 2024-12-30 | 10,080 | 1,440 |
| IZTECH_S002 | 2025-01-07 | 2025-01-12 | 8,640 | 1,440 |
| IZTECH_S003 | 2025-01-07 | 2025-01-12 | 8,640 | 1,440 |
| IZTECH_S004 | 2025-01-22 | 2025-01-26 | 7,200 | 1,440 |

All retained MEDI minutes have a finite source observation. The MEDI view
preserves zeros and positive values with ggplot2's pseudo-log axis (sigma 1 lx,
base 10) or a linear axis. Missing means an absent minute within file bounds,
an implicit row, or a nonfinite channel value. No values are imputed. Bounds
describe the supplied file. No intended wear schedule is assumed.

Didikoglu, Akgun, Aydin, Kayar, Zauner and Spitschan (2025), *Personal light
exposure dataset for Izmir, Türkiye*, v1.0.1, CC BY 4.0.
[Dataset](https://doi.org/10.5281/zenodo.16568109) ·
[Snapshot identity, source commit, license and regeneration](../fixtures/README.md).
The R loader verifies SHA-256
`939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`,
151,200 rows, 37 columns, 17 IDs and the source timezone. It checks unique
timestamps within person, a 50,000-row subset ceiling and at least one usable
minute on every participant-day. Empty selections have a recovery prompt.
The bounded synchronous render follows the latest selection without a worker.

## Provisional four-slice map

| Slice and useful result | Depends on | Material risk | Gate |
|---|---|---|---|
| 1. Compare daily profiles and inspect recording coverage | Pinned fixture, familiar app navigation | Mistaking alignment for simultaneous wear, or missing for zero | Independent browser walkthrough and Johannes's feedback on this vision |
| 2. Plot the active prepared dataset reproducibly | Owner-approved journey, M9 applied references and per-recording sampling intervals | Stale plot, wrong Group inheritance, or a coverage denominator that assumes one-minute sampling | Prepare/Group round trip and replay, five-minute and ten-second recordings, mixed rates and gaps. Owner review |
| 3. Explore the remaining plot families | Shared spec and verified time/variable semantics | Overcrowding, misleading alignment or overlays | Real-data cases for timelines, double plots, heatmaps, distributions, gaps and overlays; verify shared controls, labels, units and scale alternatives; owner review |
| 4. Use the complete workbench at supported sizes | Accepted families and explicit budgets | Slow renders, excess trace size and small-screen legibility | Integrated app, empty/large cases, replay and static fallback; independently reviewed owner release gate |

## Verification on the frozen build

From the repository root run `Rscript --vanilla dev/workbench-vision/verify-browser.R`
against the running listener. A fresh local headless Chrome session loaded the
default result in 0.723 s from navigation. Day 2 settled in 0.173 s, the
coverage switch in 0.256 s, selecting S004 in 0.252 s, the missing channel in
0.260 s and the return to all four day-2 profiles in 0.169 s. Completion
required a decoded nonempty chart, matching result-specific settings and an
idle Shiny session. These are individual samples on the 34,560-row subset
with the R process running. R 4.6.1, shiny 1.14.0, bslib 0.11.0, ggplot2 4.0.3,
chromote 0.5.1 and digest 0.6.39. Source the app in R to repeat the SHA,
data contract and per-day checks. Reviewer findings and owner acceptance are
separate gates. The frozen listener stays available for Johannes.
