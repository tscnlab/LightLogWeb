# Summary vision checks

## R and public LightLogR results

For the 8 December 2026 vision, `Rscript --vanilla dev/summary-vision/verify.R` passed against **`m11-vision-6f060a092d86`** with R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, lubridate 1.9.5, gt 1.3.0, Shiny 1.15.0, bslib 0.11.0 and ggplot2 4.0.3. The app and tests used the project library. [Fixture files, exact hashes and reproduction](README.md#offline-source-and-participant-selection).

| Check | Observed result |
| --- | --- |
| Source and subset | Six study IDs, six verified ID/sex pairs, 51,840 consecutive one-minute observations, 36 participant-days. All selected readings are recorded glasses values. Four original participants also agree with the Milestone 7 study metadata. |
| Public values | Every eligible daily value for both measurements and both time zones agrees with direct `duration_above_threshold()` and `dose()` calls. Independent calls to the public `summary_table()` on each person’s source data confirm all four unrounded participant estimates. First 250 lx crossings also match source timestamps. |
| Weighting | With equal group weight, the two sex groups contribute 78.32976 and 149.41667 min to a grand mean of 113.87321 min. Equal participant-day weight gives 97.91667 min over the 36 daily values. The test checks the direct arithmetic at each level, including the participant-only grouping, for both measurements, calendars and all four focuses. |
| Distributions | Pooled and separate-group bin counts equal the eligible daily records and group totals. Both weight modes use identical plot observations. Included zeros appear at zero. Shared bins include both endpoints of the plotted domain. |
| Exclusion and recovery | The source zone has 36/36 days. In UTC the six three-hour first dates fall below the threshold and six 21-hour last dates qualify. The table keeps useful neighbours and shows the recorded and contributing hours. Returning to the original grouping and zone restores the original values and raw payload. |
| Separate constructed cases | Exact 80% qualifies. One minute below the boundary excludes a day. Exact 1, 250 and 1,000 lx readings meet their respective thresholds. All-missing and one-row failure cases remain identifiable. An unavailable metric on a coverage-eligible day removes only its own contribution. An empty selection of eligible values has no estimate. These data are confined to tests. |
| Reactive and scale checks | Shiny’s test server covers weight, metric, measurement, person, draft, Apply, grouping and independent recovery. A structural layout with 42 identifiers, without any light readings, starts folded and exposes nested batches. It checks display behavior only. |
| Rebuild | Rebuilding the previews in a separate temporary directory reproduced both the RDS and example table/plot specification byte for byte. All 124 fingerprinted checkout inputs matched the frozen server copy. |

## Browser behavior and repeat edit

The programmer drove local Chrome with `Rscript --vanilla dev/summary-vision/verify-browser.R 7594` on the frozen build. The displayed overall result changed between **113.9 min** and **97.9 min**. The previously opened participant stayed open during weight and focus changes. S001’s original zero and **Not reached** were visible, while the applied UTC branch showed **Excluded**, **Unavailable** for the crossing, and **3 of 24 h** recorded.

The browser exercised all four focus metrics, both measurements, both weighting rules, both applied groupings, the three plot types, and the return to the opening values. The histogram kept its bins aligned across groups. At 320, 390, 768, 1024, 1200 and 1440 CSS pixels the expanded table fit the page. At phone widths each day had a labelled list of values and coverage. The browser reported no JavaScript exceptions or Shiny output errors. Selecting S002 took **0.21 s**. Restoring all six and selecting S002 again took **0.21 s**. The interval ends when the table and plotted selection agree. These timings apply to the six-person recorded fixture.

The focused phone regression ran against the revised server at 390 CSS pixels. With S002’s dates open and then with S003’s dates open, the caption and accessible plot description identified the person in the pooled histogram, the Female histogram and the dot plot. Returning to all six restored the cohort label in all three views.

## Independent visible review

The separate **Milestone 11: Reviewer** chat accepted `m11-vision-6f060a092d86` for owner feedback on 8 December. Its visible retest closed M11-UX-R03 and confirmed the selected person’s name, histogram counts, weighting and recovery. [Review record](review.md).
