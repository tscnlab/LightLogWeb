# Coverage consolidation revision, programmer verification

Date: 2026-11-25. Current candidate: m9-s3-r4-93745a022d2d.
Frozen source: /private/tmp/llw-m9-s3-r4-2_7503qx/source.
162-file index SHA256:
93745a022d2dba58752dbc1041ab06acdd208c5c7d28deed37238e2641363e5e.

The owner requested retirement of Group coverage, advanced manual interval in
Coverage with Automatic default, and deferred measurement-operation planning.
All executable calculations use R. No dependency changes or bespoke JS.

R3's full related grouping/Prepare/session-model gate ran from the working tree
with the same 162 indexed file contents as its frozen candidate. Command:
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/grouping-prepare/verify.R

Result: 2,743 assertions, zero failures/errors/skips. Three expected worker
cancellation warnings. Fixture previews and constructor passed. Exact R/package
versions, fixture checksum and per-file totals are in r3-verification.log.

R4 changes only two files relative to R3: R/preparation-ui.R narrows the help
statement to single observations; dev/milestone-9-prepare-grouping.md records the
inherited Automatic duplicate-only timestamp exception. The computational,
reactive, fixture and test files are identical. This comparison is recorded in
r4-change-from-r3.json. R4's frozen flow tests pass 54 assertions with no failures,
errors or skips; its app constructor passes. See r4-verification.log. The full
suite was not repeated for this text-only revision. Full R CMD check was not run.

Programmer source audit confirms all 162 frozen and workspace files match the
R4 index. Independent review performs its own identity check.

Reviewer-directed browser evidence:
- R3 01–20: Automatic default, manual60 percentage parity, invalid zero recovery,
  saved/applied round trips, duration threshold manual30 vs Automatic,
  downstream Apply isolation, recipe Undo and 320/390 requested-width samples.
- R4 01–09: retired operation absent, Gaps60 seconds with complete-day bounds,
  daily94% observed Coverage, 93.75% report, empty-Apply block and Undo recovery,
  revised help. Actual R4 desktop CSS dimensions1422×800 are in capture metadata.
- R3 desktop image dimensions were1406×791; CSS geometry was not recorded then.
  Narrow widths are requested320/390 CSS pixels, not independently measured.
- R4 10/11 add a measured CSS320×900 check of the Advanced Manual field and
  keyboard access to Save. The viewport request was calibrated because browser
  zoom affected the effective CSS width; capture metadata records actual geometry.
- Browser console has no captured errors; existing datepicker locale deprecation
  warnings remain. No live-data calls or transfers were required.

A summary-element role lookup timed out before retrying with its visible text.
At a narrow width the open sidebar initially hid the workspace; closing it
restored the normal editor. These were operator navigation issues, not app
acceptance failures. An immediate Edit after recipe Undo was checked again only
after the refreshed preview settled. Evidence records the settled states.

Protected prior builds and owner drafts are untouched. Independent reviewer
acceptance is recorded in r4-report.md. A fresh owner entry is open at
http://127.0.0.1:7502/?session=owner-s3-r4-coverage-20261125. Captures
14-owner-editor and 15-owner-identity show the exact R4 build, three saved but
unapplied steps, 1,380 preview rows and 1,440 applied rows. Coverage is open with
Advanced set to Automatic; no settings were changed for handoff.

Two attempted owner captures used a stale review-tab binding. They are preserved
under r4-browser/capture-mismatch with an explanatory note and are excluded as
owner-entry evidence. Captures 14/15 use an explicit owner-tab argument.

Owner Slice 3 acceptance remains pending. The queued measurement operations begin
only after Milestone 9 formal completion. The final owner-entry and status-document
identity check passed, as recorded in r4-owner-entry-status-addendum.md.
