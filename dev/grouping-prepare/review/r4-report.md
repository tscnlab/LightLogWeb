# Milestone 9 Slice 3: Coverage revision acceptance

2026-11-25. Independent reviewer: `/root/m9_vision_review`.

**Accepted for the owner's final check:** `m9-s3-r4-93745a022d2d`, at `http://127.0.0.1:7502/`. No blocking findings remain in this bounded revision. Owner acceptance of Slice 3 is pending.

Frozen source: `/private/tmp/llw-m9-s3-r4-2_7503qx/source`. All 162 files match index SHA256 `93745a022d2dba58752dbc1041ab06acdd208c5c7d28deed37238e2641363e5e`. The independent audit confirms that R4 differs from computational revision R3 only in two help strings in `R/preparation-ui.R` and the corresponding contract clarification. R3's independent R and browser evidence therefore carries forward for unchanged behavior.

## Scope and result

The owner's requested direction is implemented: the separate Group coverage operation and original-calendar-window engine are removed. Existing Coverage remains under filters, with Automatic as the default and an Advanced manual interval. Automatic retains the public LightLogR behavior and existing versions 1–3. Manual uses version 4, an explicit interval, non-NA/NA row counts, and the selected daily or whole-group basis. Returned observations preserve their original timestamps and values. Retired development recipes receive a clear replacement message without silent conversion.

This supersedes the removed engine's fixed-original-denominator guarantee. Gaps makes missing timestamps explicit while its inserted NA rows remain; Coverage alone cannot recover wholly removed dates or groups. The replacement example and help state that distinction.

## Findings

| Finding | Disposition |
| --- | --- |
| M9-S3-R01, order/prefix invariance | Protected by the retained ordered Group contract and related tests. |
| M9-S3-R02/R03, former window engine | Historical fixes belong to the retired engine. They are not claims about current Automatic Coverage. |
| M9-S3-R04, stale synthetic banner | Closed visibly. The banner now says “starting recipe” and “initial preview,” and directs edited recipes to the current preview. |
| M9-S3-R05, manual singleton false coverage | Closed by independent R probes. Manual removes single observations and duplicate-only one-timestamp groups as unevaluable across all four bases and all threshold types. |
| M9-S3-R06, overbroad Automatic singleton wording | Closed by R4 source/text review and opened visible help. The wording now refers to one observation; the contract records the inherited duplicate-only exception. |

Residual inherited limitation: Automatic including-gaps Coverage can raise a LightLogR grid-generation error for groups consisting only of duplicate timestamps. R4 intentionally preserves Automatic semantics. Manual instead marks these groups unevaluable. The R diagnostic is retained; a browser reproduction of this exceptional input is not claimed.

## Independent R review and programmer verification

The reviewer ran synthetic probes against exact R3, using R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, lubridate 1.9.5 and pkgload 1.5.3. The computational files are unchanged in R4. The probes establish:

- R05 rejection under permissive percentage, minimum-available and maximum-missing thresholds, including duplicate-only input.
- Automatic retained-row parity with direct public calls for versions 1–3, including legacy identity grouping.
- With a 30-minute available-duration threshold, the synthetic fixture retains 1,380 rows with Automatic or a manual 60-second interval, and 1,320 with a manual 30-second interval. Retained timestamps remain exact.
- Explicit Gaps followed by daily Coverage at 94% on the whole observed group yields 1,440 assessed rows, 93.75% availability and zero retained rows.
- A tiny manual interval is rejected before expansion. Stored retired steps receive the explicit retirement message; manual settings serialize as version 4; old window helpers are absent.

Scripts and output are in `/private/tmp/llw-m9-s3-r3-review/independent-probes.R` and `independent-probes-output.txt`. Inputs are declared synthetic data, not imported research measurements. Command:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla /private/tmp/llw-m9-s3-r3-review/independent-probes.R
```

Separate programmer evidence: R3 full related verification passed 2,743 assertions with no failures/errors/skips. The final programmer ledger identifies execution from a working tree whose 162 indexed file contents matched frozen R3. R4's targeted frozen Prepare-flow check passed 54 assertions with zero failures/errors/skips, and the programmer reported constructor success. The 54 are not added to 2,743 as unique tests. Logs: `/private/tmp/llw-s3-r3-verification.log` and `/private/tmp/llw-s3-r4-check.log`. No independent full-suite rerun or full R CMD check is claimed.

## Browser evidence

This was **reviewer-directed, operator-assisted review**. The programmer operated dedicated tabs, and the reviewer independently inspected unedited JPEGs, visible AX, action metadata and relevant rendered DOM. No hidden state or source inspection replaced visible acceptance. No owner draft was changed and no transfer was needed.

R3 captures 01–20 show Automatic default, manual editing, zero-interval validation and recovery, saved-setting round-trip, the duration effect and downstream Apply boundary. The manual 60-second choice was applied first, giving a 1,380-row baseline. A saved 30-second interval with a 30-minute threshold previews 1,320 while Group/Metrics stay at 1,380; Apply then publishes 1,320 to both. Returning to Automatic previews 1,380 without changing the 1,320 applied record. Recipe Undo restores the manual 30-second interval, confirmed in settled captures 18/19. Capture 17 alone is not the settled proof. The report visibly shows interval, available/missing hours and the 10:00/11:00 decisions.

R4 captures 01–09 show the catalogue with one Group observations operation and Coverage under filters, revised help, and the explicit Gaps flow. Gaps at 60 seconds with complete-day bounds adds 60 missing rows after regrouping, producing a 1,440-row preview. A following 94% Coverage step on Whole observed group reports 22.5 available hours, 1.5 missing hours, a 60-second interval and 93.75%, Remove. Zero-row Apply is disabled with recovery guidance. Undo removes that new Coverage step and restores the four-step Gaps preview with enabled Apply. No Apply was performed in this sequence.

R4 captures 10/11 prove the new Advanced field, help, unsaved status and Save reachability at **measured 320×900 CSS pixels**, including visible keyboard focus after Tab. R4 desktop evidence measures 1422×800. The earlier R3 narrow frames used requested 320/390 widths without recorded CSS measurements; `viewport-note.json` states that limit. They are supplemental, not exact-width passes. Viewport overrides were reset. The previous accepted layout and grouping/plot journeys remain protected; no full matrix, screen-reader audit or dark-theme pass was repeated.

R4 console evidence contains the five known datepicker locale deprecation warnings and no errors. A selector retry on the Recipe actions disclosure and closing a retained narrow sidebar were operator corrections, not application defects or accepted hidden-content frames.

## Handoff boundary

The next gate is **owner acceptance of Slice 3**, with a fresh owner entry on this exact frozen build. Visualize and Metrics remain grouping-context consumers in this development composition. Production-shell integration remains Slice 6; Slice 4 is not authorized by this verdict.

The project plan correctly queues variable keep/drop with required-column protection, metadata-sourced photoperiod coordinates, and M7-based metadata attachment after Milestone 9 formal completion. They are not implemented in this revision.

Review source audits and metadata inventory are in this directory. Raw browser evidence remains under each R3/R4 candidate's `browser/` directory. The independent reviewer changed only review artifacts.

## Final owner-entry and status-document check

**Handoff accepted, 2026-11-25.** The exact R4 candidate remains accepted for the owner's final Slice 3 check. The fresh owner entry is `http://127.0.0.1:7502/?session=owner-s3-r4-coverage-20261125`.

The reviewer inspected the unedited JPEGs, visible AX and metadata for `14-owner-editor` and `15-owner-identity`. They show the expected build, three saved and enabled steps, a 1,380-row preview, 1,440 currently prepared/applied rows, an enabled Apply button, and Coverage set to Automatic under Advanced. The saved example remains unapplied. The measured desktop viewport is 1422×800 CSS pixels. The operator reports no settings changed for handoff; the captures agree with the initial recipe state.

Attempted captures 12/13 used a stale review-tab binding. They are preserved in `browser/capture-mismatch/`, explicitly excluded as owner-entry evidence, and replaced by the valid explicit-target captures 14/15. This is an evidence collection error, not an app finding.

The current `dev/grouping-prepare/handoff.json`, README, programmer verification pointer and R4 ledger, and Milestone 9 section of `project-plan.md` are coherent. They identify R4/7502 and its 162-file source index, distinguish the R3 computational gate from R4's text-only check, preserve the inherited Automatic duplicate-only limitation, and keep owner acceptance pending. The README's working-development launch example is distinct from the frozen owner launch recorded in handoff.json. The old R2 engine and tests are clearly historical. The three measurement operations remain queued after Milestone 9 formal completion.

No further acceptance evidence or runtime changes are needed for this handoff. The two pending owner-entry/document review fields in handoff.json may now be recorded as passed. This verdict does not close Slice 3 on the owner's behalf or start a later slice.
