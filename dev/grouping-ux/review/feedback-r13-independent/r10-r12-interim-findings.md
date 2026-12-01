# Feedback checkpoint R10–R12: interim independent review

Date: 2026-12-01. Reviewer: `/root/m9_vision_review`.

R10, R11 and R12 each match their exact 190-file source index. Source review and R checks are independent of the operator-assisted browser evidence. Acceptance remains pending the corrected frozen candidate and correctly routed visible evidence.

## M9-S6-UX-R19: custom metadata output names lose ownership

R10/R11 infer ownership by comparing the current text with the last suggested name. Choose Sex, type custom `cohort`, choose Cohort, then choose Sex again: the module sends `participant_sex` and replaces the custom name. A restored saved name equal to the old raw field name is likewise treated as automatic on a later field change. The operator reproduced the equal-name path on the stored fixture using `participant_age`.

R11 separately fixes the clear-selector/text-debounce race with a nonempty-field guard and native blur updates. R12 adds explicit automatic/custom ownership and pending-update acknowledgement. The original independent R probes pass on exact R12 for both custom and saved-name cases. Visible R12 confirmation must be recollected because of the capture routing issue below.

## M9-S6-UX-R20: rapid participant change loses the final selection

The explicitly targeted R12 browser probe records S001 → S002 → an attempted S003 selection, but every settled sample remains S002/2025-01-07. The shell and truthful previous-plot notice stay visible, and Apply is disabled while work runs. The latest choice is nevertheless lost. The programmer identified unconditional control publication and acknowledgement handling as the likely cause and is preparing R13.

Independent exact-R12 tests with a real local worker pass A → B → A and A → B → C at the server queue level, preserve the impact snapshot, and reject a view completion after an unsaved recipe edit. These tests do not simulate the browser acknowledgement race and therefore do not close R20. The local worker initially hit the sandbox socket restriction; the authorized retry passed with two expected cancellation warnings.

## Protected passes and evidence limits

R10 independent checks confirm visible column counts 7 → 4 → 8 → 9 for Drop unnecessary → Add photoperiod → Add metadata, retaining all 96 rows. Datetime, dawn and dusk are included. Immutable source and metadata are preserved, and a real user column named `.llw_group_user_note` is retained. The stored IZTECH fixture has 192 observations, 32 finite MEDI values and 41 available metadata fields; participant metadata maps to the original recording rows without changing timestamps. These computational paths remain unchanged in R12.

The recorder retained the old R10 tab/path while R12 actions ran. New R12-labelled files appeared in `feedback-r10-browser`, several earlier paths were overwritten, and many screenshots have the identical old R10 Sex-screen hash. These screenshots are excluded from acceptance evidence. The programmer acknowledged this collection failure and will recollect using explicit tab and destination arguments. The correctly targeted R12 rapid-participant JSON remains useful for R20. No app defect is inferred from misrouted captures or a zero-height `display: contents` wrapper.

Raw independent scripts, outputs, index audit, diff and capture observation are in this directory and the adjacent R10/R11 review directories. Runtime: R 4.6.1, Shiny 1.15.0, dplyr 1.2.1, LightLogR 0.10.3, jsonlite 2.0.0, using the existing project library. No implementation was edited.
