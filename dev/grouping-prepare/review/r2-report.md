# Milestone 9 Slice 3, independent review of R2

Date: 2026-11-24. Reviewer: `/root/m9_vision_review`.

**Accepted for the owner's final check of Slice 3.** No blocking findings remain within the agreed scope. M9-S3-R04 remains a nonblocking development-copy improvement. Owner acceptance is pending; this is not closure of Slice 3 or authorization for Slice 4.

Candidate: `m9-s3-r2-8f2e41f80549`, `http://127.0.0.1:7500/`, frozen source `/private/tmp/llw-m9-s3-r2-1jmqq_ul/source`. The 161-file index SHA256 is `8f2e41f8054977c05d522cbccfb060def03ae1bb8340bd0ea179080bbd07c213`. Independent initial and final comparisons found zero mismatches. R1 was paused for the form-default integration correction and was never accepted.

## Evidence and authority

This is **reviewer-directed, operator-assisted browser review**. The reviewer had no directly available browser surface. The programmer operated dedicated review tabs 29 and 30 according to the reviewer's directions and supplied unedited JPEGs, visible AX/DOM snapshots and action/actual-viewport metadata. The reviewer inspected those files independently. Implementation state was not used to substitute for visible behavior.

Separately authorized read-only design review used R counterexamples and source inspection. No app source, fixture or policy configuration was changed by the reviewer. Browser actions used the existing offline examples; no upload, download, live service or external data transfer was required. Prior owner sessions were protected.

Exact frozen programmer verification reports **2,685 assertions, zero failures/errors/skips**, constructor checks and fixture/payload checks. Three expected worker-cancellation warnings occurred in cancellation tests. This is programmer test evidence, not a reviewer-run full suite. The review's independent R checks are separately recorded in `/private/tmp/llw-m9-s3-design-review/`; the six relevant source files match the frozen candidate. Full R CMD check was not run.

## Findings

| ID | Disposition | Evidence and practical effect |
| --- | --- | --- |
| M9-S3-R01 | Closed by independent R recheck and retained frozen code/tests | Later grouping no longer changes preceding recipe behavior. Initial semantic grouping is explicit; unsupported legacy coverage requires a preceding enabled Group operation. |
| M9-S3-R02 | Closed by independent R recheck and retained frozen code/tests | Skipped and repeated midnight boundaries work for the verified whole-hour cases. The R timezone database is 2026f; the repeated-midnight regression uses historical Havana 2025-11-02. |
| M9-S3-R03 | Closed at policy/R diagnostic level | Gap-added dates outside original support are rejected with an ordering remedy rather than silently enlarging the denominator. No browser replay of every unsupported timezone/gap fixture is claimed. |
| M9-S3-R04 | Nonblocking improvement, development-only | The static synthetic banner describes the starting 1,380-row recipe as though it were still the current prediction after edits. Label it “Starting example recipe” or “initial preview.” The actual edited result, status and disabled Apply are correct. |

The detailed design findings, original reproductions, correction checks, versions and commands are in the design report. R01–R03 are scientific/code findings, not falsely labelled browser-closed issues. The R2 created-measurement form-default correction has separate visible evidence below.

R04 reproduction: on the synthetic example at 1366×768, add daily coverage at 94% after the original three steps, save, and return to the page header. The banner still predicts 1,380 rows while the edited preview correctly contains zero. This can confuse a reader about which recipe the seed guidance describes. Change only the banner's framing to the starting example, then compare the untouched initial recipe and an edited recipe. No computational change or revision is required for this review gate.

## Visible journeys

- **Real repeat use, 01–12 and 24–26:** IZTECH three complete recordings start at 27,360 rows, 19 main groups and 3 Participant plot groups. Add Weekday/weekend, drag the keys to Participant → Weekday/weekend → Local date, Save and inspect the 3 → 6 → 19 decomposition. Group and Metrics stay on applied Participant → Local date until one Apply. Removing Participant and saving produces 13 day-type/date groups without applying. A new Group form starts from these current saved keys. An unsaved keyboard deletion, separate pooled plot draft and saved recipe survive dataset switching. On return with unsaved edits, the preview is hidden and Apply disabled; capture 24 proves recipe/form retention, not a visible 13-count. Group 25 remains at 19 applied groups and Visualize 26 at 3 applied Participant groups.
- **Ordered execution, 13–18:** hourly 25% fails, exactly 50% passes; 23 of 24 groups pass. Dragging regroup before coverage yields 1,440 rows. Selecting the step with Space and using Enter on Later restores hour → coverage → day and 1,380 rows. One Apply updates Group and Metrics to 1,380. This is actual Prepare execution.
- **Fixed denominator and recovery, 19–23 and 27–30:** a later daily 94% coverage step reports 93.75% against the fixed 24-hour support and produces zero rows. The previous 1,380-row applied result remains. Existing Prepare policy blocks zero-row Apply and names Edit/Disable/Remove recovery. Recipe-edit Undo recovers the prior saved edit; it does not undo the applied record. A fresh native first Add saves 94% on one click without manual Tab or another Save.
- **Empty source, 31–38:** Group and Metrics explicitly show zero observed groups. Prepare asks for a dataset containing observations. At 320px, the sidebar can be closed, Follow main selected with Space, the single plot Apply activated with Enter, and the Prepare link activated with Enter. Plot Undo/Restore remain absent.
- **Created output and validation, 39–49:** Calibrate measurement creates `MEDI_review = MEDI × 2 + 0` on S001 through one Save. The next Group coverage form selects the new output and defaults to 50% and 60 seconds. At 320px, Tab/Shift+Tab reaches the new fields. A settled zero interval is rejected with “greater than zero and at most 3600 seconds.” Native correction to 60 and Return on Save yields 7 of 7 passing groups and a 10,080-row preview using `MEDI_review`. These review recipes were saved, not applied to the original fixture.
- **Populated layouts and results, 50–62:** the key editor, trash buttons, inline Add and save actions remain reachable at 390 and 320px; 61 supplies the actual 320px key-control view. Ordinary horizontal navigation exposes the 10:00/11:00 labels and corresponding 25% Remove / 50% Keep results at 320px. The 1600px expanded report shows these rows together and the later daily result: 24 intended participant-hours, 22.5 available, 93.75%, Remove. Viewport overrides were reset in 62.

The agreed proportional matrix used actual 1366×768 laptop work, 320×800 and 390×800 severe-failure samples of the new controls, and a 1600×1000 desktop table sample. Initial/default frames also measure 1422×800. No fresh 768/1024/1200/1440/2200 pass is claimed. The accepted M8 shell and unchanged Slice 2 plot lifecycle remain protected. Narrow layouts require scrolling and occasionally wrap a short table result, but essential controls, feedback and table content are reachable. Main-key reorder remains pointer-only by the owner's explicit direction; keyboard trash and recipe Earlier/Later are supported. No screen-reader or dark-theme pass is claimed.

## Evidence limits

Two fast automation paths delivered numeric changes late. In 19, automated fill/click saved the prior 50 and left 94 unsaved. In 44, fill/Tab/Enter saved prior 60 and left 0 unsaved. Their raw evidence remains; the programmer-verification ledger explicitly corrects 44's optimistic initial metadata. Native first Add 27–30 and settled invalid-edit/recovery 45–48 pass. The unsuccessful tool sequences are not accepted journeys, and their exact cause is not proven to be an app defect. No source workaround or browser-injected values were used.

Capture 03 also includes a rapid tile activation during Add-form initialization that had no effect; an observed settled chooser activation later worked. The initial attempt is not a pass or evidence of a crash. Capture 34 has the mobile sidebar overlay open, so it is not main-content layout evidence. JPEG 13 does not show the hourly rows even though its expanded AX does; 57–60 supply the visible table evidence. Capture 52 shows lower help/actions; 61 supplies the missing key-control view.

Browser console evidence includes five bootstrap-datepicker locale deprecation warnings and zero errors. The source remained unchanged throughout the pass. Accepted visible outputs do not establish a general intended-window engine: the coverage policy is whole original participant-calendar dates, a declared forward sample interval clipped at hour boundaries, overlap union per participant, and participant-time when pooled. Unknown identities/timestamps, fractional-hour clock-change dates and unsupported aggregation/retiming/gap expansion remain explicit limits.

## Next gate

The next gate is **owner acceptance of Slice 3**. The exact frozen app remained loaded and responsive through the final captured review state. Visualize and Metrics here show applied grouping context, not completed analysis engines. Full production-shell integration remains Slice 6. This review does not authorize Slice 4, commit/push, deployment, live transfer or production integration.

Raw evidence: `/private/tmp/llw-m9-s3-r2-1jmqq_ul/browser/`. Independent audit: `independent-source-audit.json`. Working inspection notes: `review-notes.md`.

## Final handoff identity and documentation check

Capture 63 was inspected as JPEG, visible AX and metadata. The fresh owner session at `http://127.0.0.1:7500/?session=owner-s3-r2` displays exact build `m9-s3-r2-8f2e41f80549`, three saved/enabled steps, a ready 1,380-row preview and 1,440 currently applied rows. Apply is enabled. This is a clearly labelled synthetic example, saved but unapplied, at normal 1422×800. No recipe or plot mutation was made in the owner session. The console has the same five locale deprecation warnings and no errors. The entry identity check passes.

The current `project-plan.md` Milestone 9 block, `dev/grouping-prepare/README.md`, `dev/grouping-prepare/handoff.json` and the programmer-verification ledger are coherent with this disposition: implemented and independently accepted for owner final check; owner acceptance pending; R04 remains nonblocking; zero-row Apply stays blocked; full production integration and later analysis engines remain deferred. The handoff's `owner_entry.independent_identity_check` may now be marked passed using this addendum. No further review blocker remains.

Suggested owner route: inspect the prefilled recipe and its hourly coverage report, change the coverage or recipe order, then Apply when ready to see the resulting grouping in Group and Metrics. The offline selector also provides the authorized complete IZTECH recordings.
