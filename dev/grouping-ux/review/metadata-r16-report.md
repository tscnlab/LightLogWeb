# Independent review: metadata naming and applied counts R16

Date: 2026-12-01. Reviewer: `/root/m9_vision_review`.

**Accepted for the owner's final check of this bounded prototype correction. M9-S6-UX-R21 is closed; no blocking findings remain.** Slice 6 stays open, and R18 remains the existing nonblocking Only-step color wording follow-up.

The accepted build is `m9-s6-metadata-r16-71e54fb051a2`, port 7535, frozen under `/private/tmp/llw-m9-s6-metadata-r16-qx0d8i_4/source`. Its 190-file index SHA256 is `71e54fb051a26e44f7b68d4e376500b1e9e6c817786ef3e1cbda6351ed402ba3`. Independent initial and final audits found zero mismatches. The sole runtime difference from R15 refreshes `prepared_columns` after a successful Apply, alongside the existing prepared-row refresh. Naming code is unchanged. The other changes are a focused test and the README's explicit revised naming contract. See `metadata-r16-source-audit.json` and `metadata-r16-independent/`.

The owner's revised naming rule passes: selecting a different valid field replaces the output name with its raw field name, including a previous custom name. Layer changes, clearing/reselecting the same stable field and reopening a saved step preserve its name. This explicitly supersedes the older R19 across-field preservation assumption. The complete R15 native naming/validation pass and its 14 independent behavioral checks carry forward. R16 capture 01 repeats the reported Country → Participant Sex flow and shows `participant_sex` before saving.

R21 was the R15 contradiction between an Applied nine-variable recipe and a prepared header still showing seven. R16's browser sequence now agrees:

| State | Prepared header | Evidence |
|---|---:|---|
| Two metadata steps saved, before Apply | 7 | Capture 02: preview proposes 7 → 9; source remains 7. |
| Apply both metadata steps | 9 | Capture 03: Applied status and prepared header agree. |
| Disable Country, before the next Apply | 9 | Capture 04: preview proposes 7 → 8 while the committed header remains 9. |
| Apply the disabled Country step | 8 | Capture 05: Applied recipe and prepared count agree. |
| Switch datasets and return | 8 | Capture 06b: the settled page shows source count 7, prepared count 8, the 7 → 8 recipe result and Applied status. Capture 06 is retained as the earlier refreshing state. |

All browser states retain 192 observations. Captures 02 and 03 include unedited full-page images showing the header and recipe result together. The original source count stays seven throughout.

An independent exact-R16 module probe passes 12 checks: preview leaves the applied header unchanged; Apply increases and decreases it; the committed columns agree; original rows and timestamps are retained; dataset return restores the count; Undo restores the previous count; and the original source payload/header remain unchanged. The probe stages recipes at the module boundary and tests Apply, so it is supporting state evidence, separate from the native browser journey. It used R 4.6.1, Shiny 1.15.0, dplyr 1.2.1, LightLogR 0.10.3 and jsonlite 2.0.0 from the existing project library. Script and log are in `metadata-r16-independent/`.

The programmer's exact-candidate focused gate independently reports 40 passing assertions, zero failures, warnings or skips, in `metadata-r16-focused-tests.log`. No broad suite or viewport matrix was repeated for this two-line runtime correction. Unaffected R14 layout and earlier accepted functional evidence remain protected.

Browser review is independent, reviewer-directed and operator-assisted because the reviewer has no available browser surface. The programmer operated dedicated tab 31; the reviewer inspected raw screenshots, visible trees and explicit action/build/URL records in `metadata-r16-browser/01` through `06b`, at actual CSS 1334×1200. A selector retry after asynchronous clear/rerender and one CUA node-location error were handled by observing the unchanged UI before retrying the intended action. No duplicate Apply or app failure is claimed. Console output has no errors and the same five existing datepicker deprecation warnings. No implementation was edited by the reviewer; the R14 owner session remains protected.

The fresh owner entry passed: capture 07 shows this exact R16 build on tab 32 at `http://127.0.0.1:7535/?session=owner-s6-metadata-r16-20261201`, actual CSS 1422×800. The untouched stored IZTECH metadata example has 192 source/prepared rows, seven variables and one enabled Participant → Local date step with a ready six-group saved preview. Apply is available; no settings, Save or Apply action was made in that entry. The final handoff/status consistency check also passed; see `metadata-r16-owner-entry-addendum.md`. Handoff is accepted for the owner's final prototype check. This acceptance does not close Slice 6 or its production integration gates.
