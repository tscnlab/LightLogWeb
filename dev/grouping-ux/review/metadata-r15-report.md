# Independent review: metadata naming R15

Date: 2026-12-01. Reviewer: `/root/m9_vision_review`.

**The revised naming behavior passes. Final owner handoff is held for M9-S6-UX-R21, an adjacent stale prepared-variable count after Apply.** This is an application summary defect, not an environment blocker.

Exact candidate: `m9-s6-metadata-r15-151e7deeffbf`, port 7534, source `/private/tmp/llw-m9-s6-metadata-r15-sr250ozs/source`. Index SHA256: `151e7deeffbf4ab495e2cc817d61e38bd71819ad164b9a49677021487a25e576`. The independent audit verified all 190 files with zero mismatches. Compared with R14, only `R/m_prepare.R` changes runtime behavior; the other changes are the focused test and documentation snapshots.

The owner has superseded the previous R19 assumption about preserving custom names across field changes. The accepted new behavior is: selecting a different valid field suggests that field's raw name, including when the existing name is custom. Layer changes, clearing and reselecting the same stable field, and programmatic restoration of a saved step retain its name.

The exact-source independent R probe passes 14 behavioral checks covering that rule, successive field changes, invalid selections, intentionally empty names, and restored custom/raw names followed by a deliberate different-field selection. R 4.6.1, Shiny 1.15.0, dplyr 1.2.1, LightLogR 0.10.3 and jsonlite 2.0.0 were used from the existing project library. Scripts, logs, audit and diff are preserved in `metadata-r15-independent/`. An initial probe assertion read a copied testServer scalar instead of the live closure value; that harness assertion failed. The diagnostic rerun confirmed the closure value and all observable naming checks passed. Both attempts remain recorded.

The reviewer-directed, operator-assisted browser evidence is `metadata-r15-browser/01` through `10`, explicit tab 30 at the exact R15 origin and CSS 1422×800. The reviewer assessed the unedited screenshots, visible trees and action/state records; no direct reviewer browser surface was available.

- Captures 01–02 reproduce the owner's flow: save Country, then Define next step and select Participants/Sex. The name changes from `country` to `participant_sex` before saving.
- Captures 03–04 retain custom `sex_for_review` through a layer change and clearing/reselecting the same field.
- Capture 05 reopens the saved custom-name step unchanged. Capture 06 deliberately changes its field to Participants/Age and suggests `participant_age`.
- Capture 07 follows successive Age → Datasets/Sex → Participants/Age selections, with the final field and name agreeing.
- Captures 08–09 show a local collision error for the existing `country` variable and recovery when another valid field replaces the name. The invalid edit does not overwrite the saved recipe.
- Capture 10 shows the successfully applied recipe with two added columns and the Applied status. It also exposes R21 below.

| Finding | Evidence and consequence | Required correction |
|---|---|---|
| **M9-S6-UX-R21: prepared-variable header stays stale after Apply** | Capture 10 shows `192 prepared rows · 7 variables` while the applied recipe reports `Variables: 7 → 9` and all saved steps are marked Applied. The two summaries disagree about the current prepared dataset. | Refresh the prepared header from the committed payload/context. Keep the original-source count fixed and preserve the Save-versus-Apply boundary. Verify both increasing and decreasing applied column counts and ordinary dataset return. |

The programmer's focused gate is separate evidence: 35 passing assertions with zero failures, warnings or skips. The browser console has no errors and the same five existing datepicker deprecation warnings. No implementation was edited by the reviewer. Prior R14 layout and unaffected R13 behavior checks remain protected. R18 remains the existing nonblocking Only-step color wording follow-up, and Slice 6 stays open.

R15 is retained as accepted naming evidence plus the R21 reproduction. The next exact candidate needs only the bounded R21 correction, source audit and adjacent state checks before final disposition.
