# Slice 6 metadata field naming, 1 December 2026

Candidate `m9-s6-metadata-r16-71e54fb051a2`, port 7535, is frozen under
`/private/tmp/llw-m9-s6-metadata-r16-qx0d8i_4/source`. The 190-file index SHA256 is
`71e54fb051a26e44f7b68d4e376500b1e9e6c817786ef3e1cbda6351ed402ba3`.

## Change

Add metadata now follows deliberate field changes with a fresh raw output name.
Saving Country then choosing Participant Sex sets `participant_sex`, removing
the stale `country` name from the reported flow. A custom name is preserved for
the same field during layer changes, clear/reselect and saved-step restoration.
Choosing a different field replaces it, as requested by the owner. This corrects
the previous R19 contract; historical review records remain unchanged.

The module tracks the last valid field identity. Form restoration updates that
identity before its browser acknowledgement, so reopening a saved custom name
does not trigger an unintended rename. The old name-ownership observer is removed.

The Apply smoke check discovered R21: committed variable counts stayed stale in
the dataset header. Apply now refreshes `prepared_columns` from the saved
comparison's retained and added user columns, alongside its existing row update.
The code adds no extra data decoding and no dependency or browser JavaScript.

## Verification

The focused feedback file passes 40 assertions, with zero failures, warnings or
skips. Command, with the project's existing renv library in `R_LIBS_USER`:

```sh
Rscript --vanilla -e 'pkgload::load_all(quiet=TRUE); testthat::test_dir("tests/testthat", filter="preparation-review-feedback", stop_on_failure=TRUE)'
```

R 4.6.1, Shiny 1.15.0, LightLogR 0.10.3, dplyr 1.2.1 and glcdp 1.1.0.
The log is `metadata-r16-focused-tests.log`. Before the naming fix, the revised
contract produced three failures (`metadata-r15-before.log`); R15 then passed
35 assertions. R16 adds Apply/Undo header-count checks. One intermediate R16
test failure concerned HTML whitespace in an assertion, corrected before the
final passing run. No further runtime change followed that correction.

Naming browser evidence from R15 remains valid because the naming implementation
is byte-identical in R16. It covers saved Country to Participant Sex, custom name
and layer handling, same-field reselection, saved custom restoration, replacement
on a new field, successive changes, collision feedback and recovery. Its final
Apply capture exposed R21 and is explicitly not evidence of a correct header.

R16 browser evidence is in `metadata-r16-browser/`:

- 01 repeats the owner's saved Country to Participant Sex flow and shows
  `participant_sex` in the output field.
- 02 shows 7 source variables, 7 committed prepared variables and a 7→9 preview.
- 03 shows Apply publishing 9 prepared variables, with source unchanged at 7.
- 04 disables Country: preview becomes 8 while the committed header remains 9.
- 05 applies that decrease: prepared becomes 8, source remains 7.
- 06 switches to another dataset and back, retaining 8 committed variables and
  the disabled Country step. The original source remains at 7.

Every capture uses explicit tab and directory arguments. JSON records identify
tab 31, port 7535 and the exact R16 title. Full-page captures supplement 02/03.
The browser used its current viewport; no new responsive claim is made here.
Console output has no errors and the existing datepicker deprecation warnings.
An async selector refresh required a search retry; one CUA click failed after
a full-page capture. Fresh DOM checks confirmed unchanged state before retrying.
Both flows then succeeded through native controls.

The independent review combines separate source/R checks with reviewer-directed
operator-assisted browser evidence, recorded in `metadata-r16-report.md`.
Broader package and integration gates remain deferred until prototype acceptance.
R14 and older owner sessions remain intact, and Slice 6 remains open.

Independent review accepted R16 with R21 closed and no blocking findings.
Capture 06b records the settled dataset return. Capture 07 is the untouched
owner entry on tab 32, preloaded with 192 rows, seven variables and six groups.
The exact owner URL and launch identity are in `../handoff.json`.
