# Milestone 9 Slice 4 R1: independent findings

2026-11-25. Reviewer `/root/m9_vision_review`.

Candidate: `m9-s4-r1-5376f0eb4b2c`, `http://127.0.0.1:7503/`.
Frozen source: `/private/tmp/llw-m9-s4-r1-o3gbtc3w/source`.
All 169 indexed files match index SHA256 `5376f0eb4b2c9debc1da201ea1894db17eebed0e925e07b18bbc90c0b13bc58b`.

**R1 disposition: revision required.** Two independent R counterexamples violate the stated temporal contract, and the bounded browser batch confirms a custom-plot state defect. No visual pass is inferred from source or R probes. Broader boundary/layout acceptance continues on the revised frozen candidate rather than extending this superseded pass.

## Evidence method

The separately authorized scientific/source review used R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, lubridate 1.9.5 and pkgload 1.5.3. All input instants, coordinates and identities are synthetic and declared in `independent-probes.R`. No research payload or implementation file was changed. Command:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla /private/tmp/llw-m9-s4-r1-review/independent-probes.R
```

Output: `independent-probes-output.txt`. The initial version of the R02 probe selected the entire year's Unknown dates and could not find surrounding valid dates; it was corrected to select an internal Unknown run. The current output includes the actual R02 checks. This was a reviewer probe correction, not an application failure.

## M9-S4-R03: Outside window accepts an invalid next boundary

Importance: acceptance defect, temporal correctness. Evidence: independent R counterexample, not a browser observation.

Input: Europe/Berlin, one observation at 2026-03-28 23:00, Clock window 02:30–03:30. The current occurrence's Outside segment runs until the next window start, which is nonexistent at 2026-03-29 02:30.

Observed: the key is accepted as `2026-03-28 · 02:30–03:30 · Outside`. Recording day with the same 02:30 clock correctly rejects its next boundary. The Time interval path also correctly checks its next midnight.

Expected: apply the promised ambiguous/nonexistent boundary rejection to both boundaries that define the assigned Inside or Outside segment, including the next start when relevant. Give the existing actionable clock/timezone correction message. Do not silently imply a resolved occurrence whose boundary does not exist.

Diagnostic lead: `grouping_temporal_frame()` validates the window's anchored start and end but not the next start delimiting Outside. Regression surface: ordinary and cross-midnight windows, exact endpoints, spring and autumn transitions, and unaffected Recording day/Time interval behavior.

## M9-S4-R04: Solar grouping uses the row date instead of the containing physical period

Importance: acceptance defect, incorrect scientific group membership. Evidence: independent R counterexample against actual public LightLogR dawn/dusk intervals.

Input: coordinates latitude 48.1, longitude 11.5, depression 6; explicit analysis calendar Pacific/Honolulu; observation 2026-01-05 20:30 HST.

Observed: R1 assigns Night. The public solar interval for date 2026-01-06 begins at 2026-01-05 20:27:37 HST and ends at 2026-01-06 06:12:14 HST, so the observation is inside Day. A two-day half-hour grid has 14 mismatched rows out of 96. Pacific/Kiritimati has 26 mismatches out of 96; Europe/Berlin and America/New_York pass this grid. Consecutive-period membership inherits the incorrect state.

Expected: assign observations to the containing actual dawn/dusk or dusk/next-dawn interval across the already calculated adjacent dates. The shared calendar is an explicit supported choice and cannot silently alter the physical day/night assignment. Preserve half-open boundaries, dated recording-qualified period identity, Unknown spans and ordinal gaps/restarts.

Diagnostic lead: `grouping_solar_frame()` calculates adjacent dates but obtains the state only from `match(dates, calendar)`. Its before-dawn date adjustment does not resolve events that cross the selected calendar's midnight. Regression surface: both solar keys; exact dawn/dusk; nonlocal calendar zones; night continuity; polar Unknown transitions; copies in applied plot settings.

## Protected independent R passes

- M9-S4-R01 now passes the next-midnight rejection path for America/Sao_Paulo 2018-11-03/04. Legacy Local hour remains usable on the same observation.
- M9-S4-R02 passes an unobserved Unknown span from 2026-04-29 through 2026-08-14 at 69.65/18.96, Europe/Oslo. The valid Day periods immediately before and after start at period 1 in separate dated sections.
- Unknown keys remain separately dated and recording-qualified, with no ordinal.
- Evaluating the solar cases leaves source rows and timestamps unchanged.
- Existing applied custom settings survive a main change, and Follow main resolves the new settings in the pure state path. Browser evidence is still required.

## M9-S4-R05: Reselecting a custom key silently replaces its copied settings

Importance: acceptance defect, applied/draft ownership. Evidence: reviewer-directed, operator-assisted browser captures `a14-main06-custom12` and `a15-custom-reselect`, inspected as unedited JPEGs with visible AX and action metadata.

Journey: real offline IZTECH three-participant data, measured 1365×768 CSS pixels. Apply main Recording day at 12:00, enter Choose display keys and Apply its copied settings. Then change main to 06:00 and Apply. Main correctly shows 06:00 while the applied custom plot still shows 12:00. Within Custom mode, uncheck Recording day and recheck it without leaving the mode or applying between those actions.

Observed: the plot preview now shows 06:00, and an unapplied change is created despite returning to the same key selection. The last temporal-key removal discarded its copied settings. Visualize still correctly retains the applied 12:00 result until the plot Apply.

Expected: retain the copied temporal template through custom-key edits and dataset returns. Rechecking the same key within the current Custom session must recover its copied setting. Deliberate departure from and re-entry into Custom may reseed from current applied main as promised. Regression surface: zero custom keys; last temporal key removed/re-added; parameter changes in main; tab/dataset return; mode re-entry; Follow main; applied JSON and references.

## Bounded browser evidence and protected passes

The programmer operated a dedicated tab at `http://127.0.0.1:7503/?session=review-s4-r1-batch-a`; the reviewer inspected screenshots, visible AX and action metadata independently. Captures a01–a18 are canonical Batch A evidence. Preliminary numeric captures 01–04 are not used as the reviewer-directed Batch A record. Source data are the authorized offline IZTECH recordings, with 27,360 retained rows. Actual viewport was 1365×768 CSS pixels, not the requested 1366×768; the operator reset the override afterwards.

- Initial saved 06:00 Recording day preview has 22 groups while applied main remains 19 Participant + Local date groups and plot remains three participants.
- One native 12:00 edit, blur and Save updates the preview. Group and Metrics remain at the applied daily definition; returning to Prepare retains the saved 12:00 setting. One main Apply publishes 22 Recording day groups to Group/Metrics. All original rows remain.
- Entering Custom copies the applied 12:00 rule. One plot Apply publishes it to Visualize and the exposed applied JSON. Main then returns to 06:00 while the custom plot retains 12:00 until R05's checkbox path is exercised.
- Selecting Follow main leaves Visualize at the applied 12:00 rule until one plot Apply, then it shows 06:00. The final exposed JSON names main 06:00 and plot mode inherit.
- The programmer reported an ambiguous wait locator that also matched a hidden retained panel. The wait was narrowed to the visible panel without repeating the action. Hidden matches were not accepted as visible evidence.

These passes are protected proportionally for unchanged code. No complete responsive matrix, remaining temporal fixtures, error-recovery suite or keyboard acceptance is claimed on R1. Findings R03–R05 remain open until the relevant R and visible paths pass on a new exact candidate.

The programmer's full related R gate was still running when reviewed and contained Prepare integration timeout errors. Its final result and diagnosis are required before an acceptance claim. No failed test is classified as an application crash or environment issue without evidence.
