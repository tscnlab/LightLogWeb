# Slice 6 owner feedback revision, 1 December 2026

Candidate: `m9-s6-feedback-r13-75585158e4f9`, frozen at
`/private/tmp/llw-m9-s6-feedback-r13-pwep7gm1/source`, port 7532.
The 190-file source-index SHA256 is
`75585158e4f9235a8c3450de0b411bf569172f0c7762cbd065c07c4e7c2c5b3d`.

## Requested behavior

- Removed the divider beneath preview pills, with spacing above Comparison and day.
- Moved the Before/After strip above the two Source/After summary cards.
- Kept the valid preview shell mounted while changing participant, date or comparison.
  Apply remains disabled during work; a local notice identifies the retained old
  plot. Recipe totals use a separate snapshot. Cancel/progress above the plot no
  longer moves the whole panel during these lightweight updates.
- Cached selector catalogues avoid sending redundant selected values. A new user
  choice is distinct from an acknowledgement of a server-normalized day. The
  latest participant selection wins, including during an earlier update.
- Added source/prepared variable counts, per-step counts, and a whole-recipe
  original-to-final count with added/removed names. Datetime, dawn and dusk count
  as variables; generated execution keys do not. Preview sample uses the same
  explicit user-column set, closing the adjacent R17 cleanup.
- Metadata names default to the selected raw field name. Explicit name ownership
  preserves custom and restored names, including a name equal to another field's
  suggestion. Native blur updates avoid delayed text acknowledgement races.
- Preloaded the existing offline Milestone 7 IZTECH metadata excerpt: 192 original
  rows, five participants/six recording identities, age/sex/device/location fields.
  Its original package revision, attribution and values are retained. The source
  excerpt has 32 finite MEDI readings; the informative-day preview selects them.

## Verification

R 4.6.1 and the existing renv library; Shiny 1.15.0, LightLogR 0.10.3,
glcdp 1.1.0. No new dependency or bespoke browser script.

`pkgload::load_all(); testthat::test_dir("tests/testthat",
filter="preparation-review-feedback|prepare-module", stop_on_failure=TRUE)`:
273 assertions passed, no failures or warnings, one unavailable worker-socket
skip. Independent real-worker queue/rejection probes and the live worker app
cover the relevant asynchronous path. Earlier focused column and flow runs
passed 61 and 65 assertions respectively. Broader package gates remain at the
owner-accepted integration checkpoint.

Final browser evidence is `feedback-r13-browser/01` through `25`, with explicit
actual URL/title/tab/viewport metadata for each capture. It covers:

- Rapid S001→S002→S003 and Jan11 update: metrics, controls, tabs and prior plot
  remain visible; pending Apply is disabled; final selected S003/Jan11 agrees
  with the plot and strip. Absolute positions above the plot remain constant;
  Playwright's option targeting scrolls the viewport.
- Raw field defaults; rapid custom-name edits; equal-valued custom names;
  Original-source layer; duplicate-name error and correction; Save and reopening;
  dataset return; keyboard Save and Apply at actual CSS 320×800.
- Three-operation synthetic chain: 7→4→8→9 variables, 96 rows retained,
  five added/three removed names, explicit Whole recipe scope in Only step2 view.
- Preview sample excludes execution keys. Capture24 and its full-page companion
  show both Split charts after rendering settles, with matching participant/day
  membership. Captures05 and23 are transitional and do not establish that result.
- Capture25 records the untouched owner entry on tab27, with the stored IZTECH
  metadata example, 192 rows, seven variables and six groups.
- Zero browser console errors; five existing datepicker locale deprecation warnings.

The mixed R10/R12 capture failure is documented in
`feedback-evidence-correction.md`; those images are not acceptance evidence.
R19 (name ownership) and R20 (rapid selector acknowledgement) were fixed and
retested. The independent reviewer accepted R13 for owner review with no blocking
findings; see `feedback-r13-report.md`. R18 (Only-step
color copy) remains deferred integration polish. Slice 6 remains open for owner
review; no production integration or milestone closure is claimed.
