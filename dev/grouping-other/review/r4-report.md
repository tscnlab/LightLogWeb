# Milestone 9 Slice 5 independent acceptance review

2026-11-26. Reviewer: `/root/m9_vision_review`, using the authorized `review-shiny-ux` skill.

**Accepted for owner final check: `m9-s5-r4-e2a7d9cf8822`. No blocking Slice 5 finding remains.** M9-S5-R05 is a required, nonblocking Slice 6 integration follow-up. Owner acceptance of Slice 5 is still pending; Slice 6 has not started.

## Exact candidate and evidence boundary

Frozen source: `/private/tmp/llw-m9-s5-r4-ph173q2b/source`. Index SHA256: `e2a7d9cf88223892762b5252f8fed0d27b9b3b5ef749e647f7c7c8d2afabf659`. All177 indexed files independently match. Current origin: `http://127.0.0.1:7512/`.

The reviewer independently inspected the contract, relevant R code, source indices, supplied browser artifacts, and meaningful synthetic R counterexamples. No implementation files were edited. Browser acceptance was **reviewer-directed and operator-assisted**: the programmer used a dedicated review tab and ordinary controls, supplied unedited PNG screenshots/full AX and visible DOM/action and geometry records, and the reviewer judged the evidence. This is not a claim of direct reviewer browser control.

The complete bounded journey ran on frozen R2, `m9-s5-r2-02668ab5b9c2`, port 7510. Independent file comparison establishes that R4 changes only the unit-candidate qualification helper in `R/grouping-other.R`, its tests, README checks, and the explicit Slice 6 follow-up document. There are no UI, CSS, reactive-control, fixture, or plot-state changes. Those R2 browser passes therefore carry forward; the changed scientific guard was reprobed on exact R4. The fresh R4 owner entry also matches the accepted build and loaded defaults.

## Findings and disposition

| ID | Disposition | Review conclusion |
|---|---|---|
| M9-S5-R01 | Closed | Source fallback requires an unambiguous source. Missing provenance remains explicit. Recording uses source/participant/file-group identity, with file.name fallback only when the file-group column is absent. Reused IDs and unknown components remain visible; the warning does not imply unknown buckets are known recordings. |
| M9-S5-R02 | Closed | Finite bin boundaries, missing and infinity groups, lossless cut settings, visible units, invalid-cut recovery, and unchanged row retention are supported. JSON and untouched editor round trips preserve close adjacent and extreme finite cuts. The reproduced precision problem was the installed base decimal reader; the strict jsonlite numeric-token parser resolves it. |
| M9-S5-R03 | Closed in R4 | Values, variable availability and units follow the recipe position. A known-source filter resolves units; disabling or moving it after bins rejects conflicting units. Derived units propagate. Missing or unmatched row sources cannot discard conflicting candidates. The absent-row-source exception requires a single known, nonblank metadata identity; NA, empty and whitespace IDs are rejected as proof. Producer loss gives a named error and preserves applied state; valid main changes can expose a stale copied plot rule, with explicit recovery. |
| M9-S5-R04 | Closed | Category literals, blanks, missing values and observed state tuples remain distinct. Overlap, no-active and unknown flags do not duplicate observations. Empty flag selection is rejected and keyboard recovery works. Configured empty sources remain read-only with zero groups and disabled Apply. |
| M9-S5-R05 | Nonblocking; required Slice 6 follow-up | Preview unit labels must describe the actual source/preview subset and recipe stage consistently with key settings and summaries. The keep-a fixture shows resolved lx in the key section while the adjacent preview uses an unspecified or whole-record mixed-unit label. No incorrect bin unit or row calculation was found. This requirement is recorded in `dev/milestone-9-integration-ux.md`. |

## User-visible acceptance

The real offline IZTECH example retains 27,360 rows. One saved numeric-cut edit changes its preview from 12 to 9 groups while Group and Metrics retain the prior applied definition with 19 groups; one Apply publishes 9. Descending cuts are rejected locally, correction remains editable, and a second Save does not implicitly Apply (01–08).

The numeric boundary fixture retains 13 rows and initially 8 observed groups, including missing and both infinities. After a deliberate main-cut change, the main definition has 6 groups while the copied plot keeps its original 8 groups and complete cuts. Deselection/reselection and a dataset return preserve the copy; explicit Custom reentry seeds the new main definition as a pending plot draft (09–17,41). Plot preferences retain one Apply and no Restore/Undo controls.

Category/state tables visibly distinguish quoted literal labels from missing categories, no-active combinations, overlapping flags, and unknown flags. Keyboard clearing all state selections produces a named error; restoring flags and saving recovers (18–20,38–40). Source/recording labels and the configured empty boundary are clear (25–26).

Disabling the derived-variable producer invalidates the preview, disables main Apply, and leaves previously applied main/plot state intact. Undo restores the valid recipe (21–24). After a valid main recipe is applied without that variable, Group retains its main summary and names the unavailable copied plot variable. Selecting Participant-only and applying once restores the plot default (42–43).

The source-unit fixture displays lx after keeping source a. Disabling that filter produces a conflict and blocks Apply; Undo restores the valid two-row preview, and one Apply commits it (27–30). This visible path is complemented by exact R4 R tests of unknown provenance that cannot be created through this offline fixture picker.

## Responsive, keyboard and evidence qualifications

The initial functional captures are actual CSS 1518×853. Calibrated samples cover 1366×768, 1024×768, 2200×768, and 320×768. New options, validation, Save and plot controls remain usable. At 320, keyboard editing/Return saving works and the state table remains in a contained keyboard-scrollable region without document widening. Long tuple text wraps. This is a severe-failure check and proportional layout review, not final mobile typography approval. The viewport override was reset. No theme-toggle or dark-mode claim is made.

Capture 12 records a focus-transition locator mismatch before Save/Apply. Capture 37a preserves a radio check during Group rerender that did not change selection. The subsequent observed-state path works; these first attempts are not counted as settled-path passes, and their cause is not asserted. Captures 10 and 18 show summaries; table-label visual evidence comes from 38 and 41. Console records contain the five inherited datepicker deprecation warnings and no errors. No upload, download or live transfer was needed or exercised.

The main-key reorder remains pointer-operated under the owner's existing direction. Gear/info pictograms, automatic Show groups preview, shared option scope, and final integration presentation remain the required Slice 6 work already recorded. General plotting/metric engines and later measurement operations remain outside this acceptance.

## Verification and retained artifacts

Independent exact R4 R probes pass all 13 bounded unit cases, including known/unknown source and file identities, filter order, derived prefix/final units, and unchanged original record. Earlier R2 probes cover exact cuts, JSON/editor round trips, category collisions, tri-state combinations, empty configured sources and provenance ambiguity. R4's narrow diff permits those results to carry forward.

R4 programmer evidence separately reports 80 assertions, zero failures/errors/skips, all 8 fixture previews and the app constructor. The exact R2 affected gate reports 908 assertions; the earlier full related gate reports 2,952. These are separate gates, not additive test totals or substitutes for browser acceptance.

Independent analytical commands use R 4.6.1 with the existing project library, LightLogR 0.10.3, dplyr 1.2.1, jsonlite 2.0.0 and lubridate 1.9.5. Reproduction command:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/grouping-other/review/r4-independent-unit-probes.R
```

Durable records beside this report: `r4-independent-source-audit.json`, `r4-independent-unit-probes.R`, `r4-independent-unit-probes-output.txt`, `r4-evidence-inventory.json`, the `r2-browser/` capture sets, and `r4-browser/owner-entry.*`. The inventory records hashes, actual dimensions, identities, actions and transition qualifications. Earlier source findings/probes remain preserved as historical evidence.

Fresh owner URL: `http://127.0.0.1:7512/?session=owner-s5-r4-other-20261126`. The reviewer inspected the supplied entry screenshot/AX/metadata: exact R4 identity, 27,360 source/currently prepared rows, a 12-group saved preview, cuts 10, 100, 250, enabled Apply, and no settings/Save/Apply changes during entry preparation. The existing step was opened using Edit only. Final handoff/status-document coherence passes as recorded in `owner-entry-addendum.md`.
