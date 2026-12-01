# Slice 2 programmer verification

2026-11-23. R 4.6.1; project library, no dependency changes. Consequential
versions: dplyr 1.2.1, shiny 1.14.0, bslib 0.11.0, sortable 0.6.0,
jsonlite 2.0.0, testthat 3.3.2 and LightLogR 0.10.3.

Input: `dev/fixtures/melidos-iztech-light-glasses-1minute.rds`, SHA256
`939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`.
Complete S001–S003 recordings, with no date restriction, and S001 alone are
selected in R. Boundary data are explicitly synthetic. All expected counts,
data comparisons and performance measurements were calculated in R.

## Checks

`dev/grouping-core/verify.R` verifies independent base-R participant/date pairs,
row retention, original serialized payload identity and fixture expectations.
It runs the focused grouping, session-model, preparation-integration and
design-system tests, including a module constructor smoke check.

The initial pass contained 103 new grouping assertions plus 141 session-model,
79 Prepare-integration and 78 design-system assertions. After the browser fix,
the grouping suite passed 106 assertions, including stability of the custom-key
controls during successive changes. The final R3 readiness regression adds four
assertions. The exact frozen R3 candidate passes all 110. The total is 408
assertions across the final focused suite and unchanged
related suites. No full R CMD check or whole-application acceptance is claimed.

| Fixture | Rows | Default groups | Known participants | Distinct dates | Participant-days |
|---|---:|---:|---:|---:|---:|
| Full S001–S003 recordings | 27,360 | 19 | 3 | 13 | 19 |
| Full S001 recording | 10,080 | 7 | 1 | 7 | 7 |
| Empty prepared subset | 0 | 0 | 0 | 0 | 0 |
| Synthetic boundary fixture | 8 | 5 | 2 | 3 | 3 |

The real three-participant dataset has 7, 6 and 6 recorded dates by participant.
The synthetic fixture retains two rows with unknown identity and one with a
missing timestamp. Missing key combinations are explicit groups; distinct-key
and participant-day counts retain the stated known-value policies.

Five timing observations per size, on this machine, excluding browser rendering:

| Prepared rows | Source validation median / maximum | All-five-key grouping median / maximum |
|---|---:|---:|
| 27,360 | 0.101 / 0.102 s | 0.175 / 0.183 s |
| 151,200, full local snapshot | 0.550 / 0.552 s | 0.882 / 0.911 s |

These are local timing observations, not a production concurrency guarantee.
The module uses a bounded session-local result cache. Coverage remains
unavailable without the intended-window contract; no prototype percentage is
carried into the computed results.

## Browser and review provenance

Programmer browser checks found and fixed display controls rebuilding when
state changed. R2 separates the stable live controls from changing summaries.
The independent reviewer has no direct browser surface and is directing bounded
journeys whose full AX/DOM, unedited screenshots, actions, viewport and console
observations are retained. The independent report distinguishes those
operator-assisted checks from direct source inspection and programmer tests.
The final independent report, `review/r3-report.md`, accepts
`m9-s2-r3-a8b6803c1ded` for owner review and closes all three findings. R3 fixes
the contradictory readiness instruction and contains narrow-grid overflow.
Native keyboard scrolling exposes the table's rightmost columns at 320 pixels.

R1 source and evidence are retained under `/private/tmp/llw-m9-s2-r1-1kxgpy0m`.
One attempted R2 batch was misrouted by a recorder closure to the R1 tab/path.
That batch is invalid as R2 evidence and was repeated from a fresh R2 session
with explicit tab/path arguments. The correct R2 evidence is under
`/private/tmp/llw-m9-s2-r2-p5w4l35f/browser`; metadata is checked against port 7494
and build `m9-s2-r2-81c569a749eb` before review.

Final proportional evidence is under `/private/tmp/llw-m9-s2-r3-0ecj31ny/browser`
and archived in `review/r3-browser-evidence.tar.gz`. Review scope includes the
dirty/saved/Apply/Undo boundary and measured 320, 390, 768, 1024, 1366×768 and
2200×1000 layouts, with valid 1200 and 1440 evidence carried from unchanged R2
surfaces. Mobile sidebars were closed before evaluating the main content.
No dark-theme, screen-reader, touch-input or production integration claim is made.

## Owner closure corrections, 2026-11-24

Frozen R4: `m9-s2-r4-c5337ffac95b`, source
`/private/tmp/llw-m9-s2-r4-t2dwvr0e/source`, 153-file index SHA256
`c5337ffac95b0f9cc1773be217fb587a30f456acd8abaf66a55ff5294eb82ee6`.
Plot choices now take effect immediately, with no Apply, Restore or Undo
controls or draft state. Prepare's Apply header has a bottom margin.

The exact frozen source passed `dev/grouping-core/verify.R`: 121 grouping,
141 session-model, 79 preparation-integration and 78 design-system assertions,
419 in total. Fixture expectations, payload immutability and the retained
module constructor also passed. The R and package versions and input file
checksum above are unchanged. No full R CMD check was run for these focused
changes.

The verification command, run from the frozen source, was:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/grouping-core/verify.R
```

The full log is retained at
`/private/tmp/llw-m9-s2-r4-t2dwvr0e/verification.log`. Regression checks cover
immediate returned and serialized plot settings, unchanged metric references
and prepared payloads, custom seeding from applied main despite a different
pending preview, consecutive checkbox edits, pooled output, dataset retention
and rejection of stale dataset events. Browser evidence is under the same
candidate's `browser/` directory. The final independent disposition and closure
status are recorded in `review/r4-report.md` and `handoff.json`.


## R5 owner correction, 2026-11-24

The owner clarified that plotting keeps one Apply button; only Undo and Restore
are removed. R5 restores draft/applied isolation, pending feedback and custom-key
seeding from applied main grouping. The R4 immediate-apply interpretation above
is historical and superseded. Frozen build `m9-s2-r5-09964fa354db` passes 132
focused grouping assertions. Browser captures 01–19 exercise pending and applied
outputs, main recipe isolation, dataset returns, keyboard Apply and 320px layout.
Capture 17 AX is transitional; capture 19 is the settled-state confirmation.
The independent report `review/r5-report.md` accepts this exact candidate.
Related checks (298 assertions) remain the prior R4 evidence. Slice 3 is authorized.
