# Recorded preview provenance

Input: dev/fixtures/melidos-iztech-light-glasses-1minute.rds
SHA-256: 939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8
Source: Didikoglu et al. (2025), IZTECH light_glasses_1minute v1.0.1.
DOI: https://doi.org/10.5281/zenodo.16568109. License: CC BY 4.0.
Retained local snapshot retrieved 2026-07-20; no live transfer here.
See dev/fixtures/README.md for source commit, loader and provenance.

Selection: IZTECH_S001, IZTECH_S002, IZTECH_S003
Rows: 27360 Original columns: 37
All rows across each selected participant's entire recording; no date restriction.
All columns and values retained during derivation; no cleaning or interpolation.
Prepared-0 is an identity recipe on this already one-minute source snapshot.
The app displays only recorded summaries and example assignments, not a row sample labelled as a full dataset.
The S001-only dataset is a second explicit full-recording subset.

Observed duration: LightLogR::durations(MEDI), count.NA = FALSE, per participant/local date.
A recorded zero counts as present. This does not establish wear or measurement validity.
Coverage denominator: elapsed duration of represented complete local days, per participant.
Pooling days sums their durations; it does not count intervening non-selected days as gaps.
Duration summed across participants is participant-time, not the union of calendar time.
Rows include all input rows. Missing values and implicit flags are preserved.
Regularity: all within-participant timestamps are 60 seconds apart, verified in R.
No absent minutes, missing MEDI values or implicit rows occur in this source snapshot.
The source's absence of gaps cannot validate behavior on missing or irregular input.
Weekday/weekend: Monday-Friday and Saturday-Sunday, in Europe/Istanbul.
Daily-key views: all combinations of participant, local date, weekday/weekend, day of week and ISO calendar week.
Distinct dates count calendar labels once across participants; participant-days count actual observed pairs.
Adding date to day type preserves daily units. Reordering keys changes hierarchy, not membership.
Participant is an optional key. Removing it pools participant-time within the remaining keys; no rows are removed.
No solar context is inferred; location is intentionally unspecified.

Synthetic examples: UTC cross-midnight boundaries, Berlin DST day lengths, and an isolated coverage recipe.
Coverage recipe: one participant, two complete intended UTC days, one-minute epochs, 2880 input rows.
Jan 5 has 29 present minutes at 02:00 and complete observations in every other hour.
Jan 6 has 30 present minutes per hour. All other epochs are explicitly missing; zeros are not used as missingness.
The filter is inclusive (coverage >= threshold), removes entire failing groups, and retains one-minute rows.
Denominators are intended full hours (60 minutes) or days (1440 minutes), never surviving-row spans.
Grouping does not aggregate; removing the hour key cannot restore filtered rows or improve coverage.
All six step orders at 50, 80 and 100 percent are recorded in R. These never modify the real-data previews.
These are proposed policy illustrations, not evidence of a production implementation.

R: R version 4.6.1 (2026-06-24)
dplyr: 1.2.1
LightLogR: 0.10.3
lubridate: 1.9.4
shiny: 1.14.0
bslib: 0.11.0
sass: 0.4.10
htmltools: 0.5.9
testthat: 3.3.2

Reproduce from repository root:
`Rscript --vanilla dev/grouping-vision/build-previews.R`

The installed packages above are used because project renv activation waits on a sandbox lock.
No dependencies were installed or updated. No change to renv.lock.
