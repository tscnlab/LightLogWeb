# Milestone 9 final integration review

Date: 2026-12-01. Independent reviewer: `/root/m9_vision_review`.

**Accepted for Milestone 9 implementation and integration closure.** No blocking implementation finding remains. The owner has authorized closure, commit and push. Final documentation, staged-index and delivery-result checks are recorded in a separate delivery addendum; this acceptance does not claim that a commit or push has already happened.

The reviewed final source is `m9-final-r7-7ebb4ad619f9`, `/private/tmp/llw-m9-final-r7-b8suufxy/source`. Index SHA256: `7ebb4ad619f9b7ca890274a9631ef67b1a5b357920d747a3e3115311606ffebb`. The independent audit verifies all 182 indexed files with zero mismatches. R7 differs from browser-reviewed R5 only in two corrected test contracts. Application runtime files are byte-identical. R5's visible identity was `m9-final-r5-12de90fd6c4e` at port 7538; its index and source audit are retained.

## Accepted integration

The offline preload harness runs the actual `lightlogweb_app()`, session store, navigation and modules. Group now reads the selected dataset's applied main grouping and separately applied plot default. Fresh records receive Participant + Local date for main grouping and Participant for plotting. Existing recipes, drafts, explicit pooling and legacy source grouping retain their meaning. A legacy record without a semantic definition receives clear readiness guidance and can recover through an explicit grouping step.

The Group → Prepare link reaches the relevant editor and preserves a dirty second edit. Main grouping follows Save → preview → Apply. The plot default has one Apply and does not change the prepared payload, recipe/history, dataset revision or main metric reference. A newer plot choice survives an older Prepare preview commit and Undo. Dashboard reflects the same applied main definition. The source binding includes effective grouping metadata, so stale plot commits are rejected.

Choose variables, Add photoperiod and Add metadata work within the actual Prepare lifecycle. The integrated stored public IZTECH journey retains 192 observations, reduces seven source variables to five required variables, adds four photoperiod outputs and one metadata output, then applies ten prepared variables. Source data and source metadata remain unchanged. The Dashboard shows the three committed operations; Variable history identifies each generated output's creator and photoperiod's hours unit. Selecting a different metadata field updates the proposed output name according to the owner's final naming rule.

These are Milestone 9 grouping and preparation capabilities. Visualization, summary and exposure-metric engines remain Milestones 10–12. The inherited-versus-ungrouped metric resolver is verified as a contract, not described as an implemented metric workbench.

## Findings disposition

| ID | Result |
|---|---|
| M9-FINAL-R01 | Closed. Conservative initialization preserves legacy settings, saved drafts and raw groups. Exact R cases and visible legacy readiness/recovery pass. |
| M9-FINAL-R02 | Closed. The parent navigation session is explicit. Both clean and dirty Group → Prepare journeys pass. |
| M9-FINAL-R03 | Closed. Plot Apply checks the full content binding, including effective grouping context. Valid plot-only commits and Prepare/Undo preference retention pass. |
| M9-FINAL-R04 | Closed. The first step displays its explicit initial grouping; legacy incoming grouping remains unspecified until an explicit operation. |
| M9-S6-UX-R18 | Closed. Only-step visible text, footer and image description follow Show groups. On uses group-color wording; Off retains the teal description. |
| M9-FINAL-R05 | Nonblocking cosmetic follow-up. Group-count badges are visually subdued in dark mode. Surrounding definitions and summaries remain usable. This is a visual observation, not a measured contrast-compliance audit. |

No additional runtime defect was found in the bounded final review. Prior accepted key/temporal/factor/unit and detailed editor matrices remain protected where unchanged. Earlier prototype statuses are historical, including the superseded R19 across-field naming rule.

## Independent R and verification evidence

The reviewer independently ran 27 exact-R5 boundary checks and 10 simulated sessions of the actual application. These cover defaults, pooling, legacy execution/readiness, raw payload preservation, settings round trip, stale prepared/effective-context rejection, plot-only state isolation, current plot retention during Prepare Apply/Undo, initial prefix context, group-color captions, two-dataset retention, fresh-session isolation and no-dataset readiness. They carry to R7 because runtime code is identical.

The R5 full package run reports 8,739 passes, two failures, five test warnings and three absent optional-fixture skips. It is not labelled a clean package pass. One failure was an obsolete Dashboard expectation: an uninitialized legacy record is now correctly classified as `legacy`. R6 corrected that expectation. The other failure also reproduced independently on baseline `a13bce7`. Diagnostics showed a terminal contract-validation error, not slow startup: the retry test returned a precomputed preview-review result for a canonical full-import invocation. The worker released normally. A temporary corrected fixture passed all 34 assertions with the original 2-second startup and 6-second wait limits; R7 contains the same narrow fixture/expectation correction. See `glc-retry-isolation.md` and the raw logs.

The programmer's exact-R7 corrected Dashboard file passes all 40 tests with no failures, warnings or skips; the isolated retry passes 34 assertions with its original timing limits. The rebuilt package passes `R CMD check --no-tests --no-manual --no-build-vignettes` with Status: OK and zero errors, warnings or notes. This is a package check without tests, combined with the full R5 test run and the exact-R7 corrections. It is not represented as a second full-suite run.

To classify the original warning count, the reviewer independently replayed the three known warning-producing cases on exact R7. All 35 assertions pass, with no errors or skips. They reproduce five expected warnings: one deliberately failed ExtendedTask, one deliberately malformed import, and three canceled-worker warnings during the real Prepare cancel/drain/retry path. The original full-run reporter did not enumerate its warning messages; the narrow replay supplies direct evidence for these known warning sources. Its setup also evaluates one four-assertion test wrapper from the source file; those extra successes are not included in the 35-assertion total. The three full-suite skips concern the absent optional development snapshot and provided/synthetic ActLumus fixtures. No worker case is silently skipped in the final targeted verification.

Checks used the existing project R library, R 4.6.1, Shiny 1.15.0, dplyr 1.2.1, LightLogR 0.10.3, mirai 2.7.2, promises 1.5.0 and testthat 3.3.2. No dependency was installed or changed for review. Analytical and numerical checks used R. Source-index and artifact-inventory checks are infrastructure checks.

## Browser evidence and limits

The reviewer's CUA inventory was empty. Browser journeys were directed by the independent reviewer and operated by the programmer in dedicated sessions; raw screenshots and visible AX were independently inspected. Source/R evidence is reported separately. No hidden or reactive state was used as a substitute for the visible journeys.

R4 captures 01–10 and 13–16 cover the real 27,360-row dataset's main grouping 19 → 13 after Apply, Dashboard consistency, a retained dirty pooled edit, one plot Apply and dataset return, and explicit legacy recovery retaining the old calibration and 96 rows. The final fixes leave those navigation/state paths unchanged. R4 capture 11 is transitional; capture 13 supplies the settled plot result. R4 capture 14's screenshot is scrolled below the legacy guard; R5 capture 16 supplies the visible guard.

R5 captures 01–23 cover the three-operation integration, variable counts, metadata return and creator history, an explicit Local-hour preview of 25 groups on a 1,500-row fall-back day, main/plot context, native keyboard plot selection and Prepare navigation, and Only-step On/Off wording. The measured new-route containment sample uses CSS widths 320, 390, 768, 1024, 1200, 1440 and 1920, plus a 1422×800 desktop light/dark sample. Capture 13's initial 320/390/768 views contain the expanded dataset drawer and are excluded as main-content layout evidence; capture 21 supplies those closed-drawer views. The build notification overlays portions of some screenshots, so no obscured text is treated as visually checked.

The populated date-switch sample reaches the requested 2024-12-25 view with both plot and membership-strip images loaded and settled by 1.833 seconds. This is one warm upper bound including polling, not an exact first-settle time or latency distribution. The full-page screenshot verifies both date labels. Prior cached-versus-fresh R performance evidence remains unchanged.

No browser console errors were reported. Five bundled bootstrap-datepicker locale deprecation messages remain. Occasional operator locator deadlines were resolved by observing the current visible state; they are not classified as app failures. Main-key reordering remains pointer-only by the owner's explicit direction. Keyboard deletion and recipe arrows retain their accepted scope. Small-width inspection establishes containment and control reachability, not a full mobile accessibility audit.

## Closure and delivery

The owner accepted Slice 6 and explicitly authorized milestone closure, stopping its instances, commit and push. The cleanup record lists 15 identified M9 servers. An independent `lsof` check confirms no R TCP listeners remain. The operator closed the application tabs and reset the viewport. One unmarked failed-load tab used a generated data URL that CUA could not bind for explicit closure; it was left for automatic temporary-tab cleanup and has no running app server.

The staged-content preflight contains only the agreed M9 source/tests/docs/evidence paths. The unrelated `manifest.json`, `renv.lock`, `Rplots.pdf`, `man/man.Rproj` and `dev/brand/candidates/` are excluded. The final restaged index, current closeout documentation and commit/push result remain to be checked in the delivery addendum. No deployment or start of the next milestone is implied.
