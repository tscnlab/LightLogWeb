# Slice 5 categorical grouping revision

2026-11-30. Frozen candidate `m9-s5-r6-c64f4596b018`, port 7514, 178 indexed
files. Source index SHA256:
`c64f4596b018f75ff82f7adc80728f4a1f29f65cf835e389199e77ec855d7fa0`.
The independent disposition is recorded separately in `r6-report.md`.
Owner acceptance is pending. Slice 6 has not started.

## Change and semantics

Categories accepts multiple character, factor, logical or numeric 0/1 columns.
Each combination is one group, retaining false, zero and missing values.
The separate Attached states editor is removed. Existing version 3 definitions
and relative Add/Remove recipes remain executable; unchanged legacy step saves
preserve their original operation. Complete definitions and plot copies migrate
to the unified version 4 representation with their own settings.

Observed combinations remain the default. Keep unused factor levels expands
stored factor levels within observed joint values of other keys and selected
nonfactor columns. Empty groups contain zero row indices, not synthetic
observations or metric zeros. Ordinary missing factor codes occur only in
observed combinations. An explicit stored NA factor level expands. Empty source
data has zero groups. A preallocation bound rejects products above 50,000 groups
with a named error; it never truncates silently.

Independent R5 review found an ordinary-NA cross-factor counterexample. R6 shares
one group-construction helper between evaluation and materialization, removing
only unobserved combinations with ordinary missing factor codes. Explicit NA
levels remain in the declared product and use consistent missing labels.

## R verification

All analytical calculations and checks used R. Python was used only to copy
files, calculate file hashes and maintain evidence records. R 4.6.1; LightLogR
0.10.3; dplyr 1.2.1; lubridate 1.9.5; shiny 1.15.0; bslib 0.11.0; sortable 0.6.0;
testthat 3.3.2; jsonlite 2.0.0. The existing project library is recorded in
`../handoff.json`. No dependencies were installed or changed for this revision.

Final command, from `/private/tmp/llw-m9-s5-r6-3iqball1/source`:

```sh
Rscript --vanilla /Users/zauner/Documents/Arbeit/12-TUM/LightLogR/LightLogWeb/dev/grouping-other/review/r6-focused.R
```

Exact R6 passed 1,282 assertions across nine affected test files, zero failures,
errors or skips, all nine fixture previews and the application constructor.
The three worker-cancellation warnings are expected tests. Raw fixture payloads
remain identical. The IZTECH fixture checksum and complete package versions are
in `r6-verification.log`. The new categorical tests contribute 85 assertions,
including the Prepare module's legacy unchanged-save behavior, explicit main
Apply boundary, factor products, missingness, resource bound and downstream
Coverage/value operations. R5's preceding 1,269 assertions overlap this gate
and are not added to it. Full R CMD check was not run.

## Browser verification

The independent reviewer specified the cases and reviewed the unedited evidence.
The programmer operated the in-app browser. `r5-browser/` records the unified
state-column flow, and `r6-browser/` records the final factor/copy/layout flows.
Each capture includes its exact build, URL, action and measured CSS viewport.

- Only `asleep` yields three groups including missing values, retaining all
  thirteen rows. Adding `indoors` yields six combinations. Clearing the
  selection gives a named local error and disabled Apply; keyboard restoration
  and Save recover. Group and Metrics retain applied data before main Apply.
- The new four-row factor fixture starts with two observed groups. Enabling
  unused levels gives six groups, two observed and four empty. The table shows
  zero rows for empty groups. Original rows and values remain unchanged.
- Custom plots copy both columns and the unused-level policy. They retain the
  six-group copy when main changes to observed-only, after key reselection and
  a dataset return. Explicit Custom reentry seeds the current main policy as a
  draft. Development JSON confirms the independent saved policies.
- Measured widths 1366, 1024 and 320 at height 768 cover the populated selector,
  checkbox, Save and local validation/recovery. Tab, Space and Enter work. At
  320 the table wraps within its container; ArrowDown scrolls vertically inside
  it. ArrowRight correctly has no effect because there is no horizontal
  overflow. Viewport overrides were reset.
- Empty configured data shows zero groups and rows. Real IZTECH entry retains
  its 12-group preview and all 27,360 observations.

First attempts are retained. The R5 Preview details locator expected a button,
while its DOM role is generic. One R6 narrow Apply updated Prepare/Development
before the offscreen Group summary. Captures 18–22 preserve that delay and its
eventual update after the same Apply. The cause is unverified. After the test
gate finished, one repeat with the main summary brought into view showed the
correct Group result in 1,018 ms after Apply and Metrics in 650 ms after tab
selection. Apply was not repeated to force completion. Those timings are one
interaction sample, not a performance benchmark.

Browser logs contain the existing datepicker deprecation warnings, with no
errors. The R6 server log is clean. `git diff --check` passes. All indexed
workspace and frozen files match. Prior user R4 edits and session are preserved.

## Scope retained

This revision stays within Slice 5. Key-local gear/help, pictograms, automatic
group preview and the existing R05 plot-unit-label issue remain required Slice
6 work. Full downstream visualization and exposure-metric engines remain in
their planned milestones. No commit, push, release or deployment was performed.
