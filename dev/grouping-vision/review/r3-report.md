# Milestone 9 Slice 1 final UX acceptance

**Accepted for owner direction: `m9-s1-r3-39d8658adbd4`.** M9-UX-R01, R02 and R03 are closed. No blocking acceptance defect remains within the vision-prototype boundary. The next gate is the owner's direction check only. Slice 2 and production implementation remain paused.

**Origin:** http://127.0.0.1:7483/  
**Supplied frozen source:** `/private/tmp/llw-m9-s1-r3-6to0_5d2/source`  
**Supplied source-index SHA256:** `39d8658adbd43dfffe6e6008d5960c0a1b613d37e573f275a4b0e503abb009fa`  
**Review date:** 2026-11-18.

## Evidence and independence

This was a reviewer-directed, operator-assisted visual review. The independent reviewer could not bind an in-app browser in its own agent environment. The coordinator performed the reviewer's specified ordinary mouse/keyboard journeys in separate reviewer-only browser sessions. The reviewer independently inspected the saved unedited screenshots and visible accessibility states. The method is operator-assisted, not direct reviewer browser control.

This final acceptance combines the accepted r1 journey pass, the r2 wording and adjacent-state checks, and the r3 table regression pass. The supplied r3 change from r2 is limited to a first-column minimum width and development build tag. R01/R02 wording and reactive/computational behavior are unchanged. Candidate source and hidden/reactive state were not inspected to establish acceptance. The programmer's 71 assertions and constructor smoke are separate evidence.

R3 screenshots and AX captures identify dedicated tab 5 and the exact r3 origin/build. The candidate stayed frozen. Measured CSS viewport dimensions are recorded in `responsive-dimensions.json`. No reviewer source edits, analytical recalculation, uploads, downloads, external transfers, dependency changes, commits, pushes or deployments occurred.

## Stable finding closure

| ID | Final status | Acceptance evidence |
|---|---|---|
| M9-UX-R01 | Closed | R2 shows both Ungrouped metric instances warning about all retained days for S001, and different participants for the three-participant dataset. Singular grammar is correct. Return and dataset switching preserve choices and applicable wording. R2 evidence 06/06b, 07/07b, 08, 09. Wording unchanged in r3. |
| M9-UX-R02 | Closed | R2 names the Apply metric instance choices button without an incorrect direction. One/two pending edits and return navigation retain clear draft versus applied feedback. At 320, the message/action wrap readably; one Apply changes only the edited instance. R2 evidence 03–05, 10/10b, 11/11b. Wording unchanged in r3. |
| M9-UX-R03 | Closed in r3 | Unit and assignment tables now preserve readable Group/Participant headings and identifiers, whole numeric tokens, and compact rows. Necessary horizontal overflow stays inside the table. The near-character-width first-column regression seen in r2 is absent in r3. R3 width320/390/768 unit/assignment left/right captures and width1024/1366/2200 samples. |

R2 was not chosen as the revised handoff candidate because its first-column compression left R03 unresolved. The new r3 evidence supports closure without changing the finding ID or expanding scope. There are no open or owner-deferred acceptance defects in this review.

## Final proportional layout results

| Measured CSS viewport | Tier | Observed result |
|---|---|---|
| 320x768 | Severe-failure inspection | Group/Participant labels and identifiers readable; numeric tokens intact; compact rows; ordinary internal horizontal scrolling reaches other columns. Main actions/status remain reachable. |
| 390x768 | Severe-failure inspection | Unit and assignment tables remain readable with table-contained scrolling. No character-by-character first column or excessive row height. |
| 768x768 | Severe-failure inspection | The original split numeric token is resolved. Editor and preview remain separate, with readable tables and internal overflow. |
| 1024x768 | Usable desktop | Normal sidebar and controls remain usable. Compact tables can be scrolled internally where needed. |
| 1366x768 | Laptop | Apply/status, selectors and preview remain in reach. Unit and assignment headings/values are readable. |
| 2200x1000 | Wide monitor | Workspace expands usefully; tables and columns remain legible with no cramped central strip. |

The table evidence was independently inspected at every listed width. The files named `width390-top` and `width390-actions` show a retained lower scroll position, so they are not treated as fresh evidence of the editor's top or action area. The 390 table evidence is valid; unchanged control-flow coverage remains protected from r1. No further capture was needed for this table-only correction.

The operator reset the viewport override at completion. Evidence `03-viewport-restored` shows the default light presentation and settled Applied choices state. No environment interruption occurred during this proportional r3 pass.

## Protected journey result and limits

The r1 pass established first-time clarity, entry from Prepare, linked daily defaults, plot-only edits after unlinking, automatic preview updates, draft versus Apply feedback, a second edit beside the preview at laptop size, downstream applied context, return without draft loss, both relink directions and Cancel, Reset/Restore/Undo, per-dataset retention, explicit per-instance Ungrouped, keyboard basics, light/dark samples and responsive coverage. The owner-facing vision brief and remaining slice map matched the visible concept and its deferred boundaries. Those unchanged results remain protected rather than being represented as newly repeated in r3.

This accepts an interaction direction, not production computational correctness or full integration. Visualize and Metrics remain applied-context sketches. The authorized real dataset is gap-free with no MEDI missingness; advanced sparse, missing, DST, solar, window, bin and state cases are labelled proposed sketches. Displayed counts and durations were read as UI context, not independently audited scientific results.

The r1 limitations still apply: select-control no-match text search was unverified, no full screen-reader audit was performed, and immediate Apply input during a fading relink backdrop was not established as a successful action. Settled Apply/Undo and the tested keyboard flow passed. The prior disconnected session and misrouted captures were documented and excluded; they are not new r3 failures. Transient success notices can briefly overlay content during rapid actions but were dismissible and did not block the accepted flows.

## Owner handoff

Use a fresh owner session at the exact r3 origin. A short direction check is Prepare → Continue to Group → unlink plots and metrics → choose Participant for plots → inspect the plot preview → Apply → view plot and metric context → return and make a second edit. The plot context should change while daily metric context remains unchanged. An explicit Ungrouped metric instance provides a second comparison.

Stop at owner direction. Do not interpret this acceptance as authorization to start Slice 2, integrate production engines, commit, push or deploy.

Supporting reports: [accepted r1 journey report](/private/tmp/llw-m9-review-r1/review-report.md) and [r2 proportional report](/private/tmp/llw-m9-review-r2/review-report.md). The current evidence directory contains the r3 review contract, measured dimensions, exact-build entry/baseline/restoration captures and width-specific JPEG/AX pairs.
