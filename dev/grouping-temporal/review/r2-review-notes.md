# Milestone 9 Slice 4 R2: review progress

2026-11-25. Independent reviewer `/root/m9_vision_review`.

Exact candidate: `m9-s4-r2-82724f84bfdc`, port 7504, source `/private/tmp/llw-m9-s4-r2-ywi_xv2e/source`. Independent audit matches all 169 files and index SHA256 `82724f84bfdc44e2303c40287d320c421521fb1533d5855cd740cd0a47b0f7e6`. The eight changed files relative to R1 are listed in source-audit.json.

**R2 requires revision.** Scientific re-probes and the full programmer R gate pass. Batch B closes R05 visibly, but exposes M9-S4-R06 in the midnight fixture's preview chart. The remaining new-control/layout journeys move to frozen R3. No owner handoff is authorized by this R2 pass.

## Independent R evidence

The R1 probe script was copied into this review directory, bound to the frozen R2 source, and extended to assert the R05 reselect expectation. It did not change candidate source. All 17 recorded checks pass, using R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, lubridate 1.9.5 and pkgload 1.5.3. Synthetic inputs and commands remain fully declared in independent-probes.R and independent-probes-output.txt.

- R01: next-midnight rejection passes; legacy Local hour remains usable on the same observation.
- R02: an entirely unobserved polar Unknown span still restarts numbered sections, while dated Unknown groups remain separate by recording and carry no ordinal.
- R03: the Outside segment now rejects its nonexistent next-start boundary.
- R04: Day membership matches the union of physical public dawn/dusk intervals in Europe/Berlin, Pacific/Honolulu, Pacific/Kiritimati and America/New_York. Source rows remain unchanged.
- R05: the pure state deselect/reselect path retains the copied interval rather than importing the changed main setting. Applied Custom and Follow main retain their distinct ownership rules.

R03/R04 are closed by independent R evidence at their original reproduction level. R05 still requires its visible original path. R01 and R02 also have visible validation/Unknown presentation paths pending.

## Browser scope

Review is reviewer-directed and operator-assisted on a dedicated R2 tab, with full visible AX/DOM, unedited JPEGs and explicit action/build/URL/actual viewport metadata. No hidden state establishes a user-facing pass. Protected R1 Batch A passes remain applicable to unchanged behavior, with proportional R05 and adjacent checks.

Requested Batch B: Custom copied-setting reselect, zero keys, dataset return, deliberate mode re-entry and keyboard Apply; 25-hour interval preview and validation/recovery; 23-hour and half-hour samples; the new historical midnight fixture's Local hour baseline, invalid Time interval and UTC recovery. Window/solar/error/layout checks follow after this batch.

No direct reviewer browser control, full responsive pass or final runtime acceptance is claimed yet. Slice 3 R4 and its owner draft remain protected.

## Batch B adjudication

Captures b01–b18, plus the two labelled intermediate records, are under the frozen R2 browser directory. Actual viewport is 1365×768 CSS pixels, and the operator reports reset afterwards. The reviewer independently inspected key unedited JPEGs, visible AX and metadata.

R05 is closed visibly. b13 shows applied main 06:00 and copied custom 12:00. b14 retains 12:00 after deselecting Recording day, switching datasets and returning before reselection. b15 retains it after all custom keys are cleared/reselected; the plot Apply is disabled again. b16 deliberately re-enters Custom and seeds current main 06:00. Visualize stays at applied 12:00 in b17, then one keyboard plot Apply publishes 06:00 in b18.

The 25-hour fixture's interval preview changes to 50 half-hour groups. Zero-minute validation blocks an invalid Save; recovery retains the intended 30-minute setting. The applied grouping stays at its prior baseline until keyboard main Apply. The visible table distinguishes both 02:00 UTC offsets. The unchanged spring and fractional-transition previews show 23 hourly and 49 half-hour groups respectively. All source rows remain.

R01's visible rejection and recovery are supported: the midnight fixture initially evaluates valid Local hour groups; Time interval gives the explicit 2018-11-04 America/Sao_Paulo boundary error with disabled Apply; choosing UTC restores grouping preview and all 1,380 rows. This does not close the adjacent chart problem below.

Timing observations are retained without an unsupported cause claim. b02a shows an immediate automation fill/Save leaving input 30 unsaved with old 60 saved; b02 was captured after another Save from an observed settled form. It is not a first-save pass. Native corrected-input recovery is separately recorded. b12a is the successful settled Custom selection, not evidence of the previously reported reset during source rebinding. That earlier action and a tool shadow-root navigation failure are unclassified controller/timing observations, not demonstrated app defects. A changed native numeric entry followed by one native Save, and first Custom selection after visible main Apply, are included in R3's remaining journey.

## M9-S4-R06: valid midnight-transition preview has a broken chart

Importance: acceptance defect, visible output failure. In the historical midnight fixture, Local hour successfully previews 23 groups and retains 1,380 rows, but b09's rendered Plot panel contains `Error: character string is not in a standard unambiguous format`. The visible AX records this error; the screenshot captures the normal ready editor above that panel. The programmer also reports the corresponding chart-rendering traceback and recurrence after UTC grouping recovery.

Expected: the valid observations and grouping preview must remain inspectable in the chart, including civil days with unavailable or repeated midnight. Analytical Time interval rejection is a distinct policy and must stay intact. Recover with a truthful plotted time range and valid ticks, without censoring source/preview points or changing their timestamps.

Diagnostic inspection after the visible symptom finds the chart's civil-midnight parsing in `preparation_preview_plot()` scale limits. R3 changes only this plotting path and its tests. Retest the visible midnight chart and UTC recovery, plus adjacent R checks for skipped/repeated midnights and ordinary spring/autumn days. Preserve the protected R2 grouping and state passes.

The exact frozen R2 full related gate finishes at 2,863 assertions, zero failures/errors/skips, nine fixture previews and constructor success. Three expected worker-cancellation warnings are separate from the browser chart defect. Log: `/private/tmp/llw-m9-s4-r2-ywi_xv2e/verification.log`.
