# Slice 4 R3 review progress

2026-11-25. Reviewer `/root/m9_vision_review`.

**Final R3 disposition: revision required for M9-S4-R07.** The completed assessment is in `report.md`. Exact candidate `m9-s4-r3-23e0d54976a8`, port 7505, source `/private/tmp/llw-m9-s4-r3-c00rbfly/source`. All 169 indexed files match SHA256 `23e0d54976a8d91e62bffc2a50ed5606afeb38400d5143d502b5bd135ba32c50`. Independent comparison confirms only R/preparation-preview.R and tests/testthat/test-grouping-temporal.R changed from R2.

R2's independent temporal probes, full related programmer gate and unaffected browser passes are protected. R3 changes the chart's treatment of unavailable or repeated civil midnights, not the analytical rejection policy or temporal definitions.

The independent R3 `plot-probes.R` exercises actual ggplot builds for the days before/after Sao Paulo's midnight gap, Havana's repeated midnight, and ordinary Berlin spring/autumn transitions. All five cases pass. The exceptional cases use the observed point range and explicit elapsed-hour tick positions; ordinary cases retain civil-day limits. The original source-point ranges and input rows remain unchanged. Output and consequential package versions are in plot-probes-output.txt.

Separate programmer R3 targeted results report 128 temporal, 32 gap-preview, 229 preparation-time and 154 owner-review assertions, all without failures/errors. These overlapping regression tests are not added to R2's 2,863 assertions as a unique total. R2's exact full gate covered nine fixtures and constructor, with no failures/errors/skips and three expected worker-cancellation warnings.

R03/R04 are closed by their independently reproduced and corrected R paths. R05 is closed by R2 visible evidence b14/b15, including dataset return and zero-key recovery, and its deliberate mode re-entry/Apply neighbors. R06 is closed by R3 c02/c03 and the independent plot probes. R01's error/UTC grouping recovery, solar Unknown presentation and new-control layout/keyboard checks passed. The final settled c28 confirmation establishes R07: Empty shows an unrelated editable solar form. Its zero-row result and disabled Apply remain correct.

The final browser scope is the original new temporal controls, one altered-value native Save and first Custom selection, window equality recovery, solar missing-coordinate recovery and one nonlocal calendar, optional Participant, Unknown/empty contexts, and proportional layout samples at 320/390/1024/wide. The shared layout and old journeys at other widths remain protected because no stylesheet changed. No upload/download, live data call or production integration is part of this review.
