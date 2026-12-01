# Milestone 9 Slice 1 r4 independent UX review

**Decision: revise the action feedback before the refreshed owner handoff.** The revised grouping direction and tested journeys are coherent. M9-UX-R04 is a small feedback defect; a frozen r4b correction is awaiting a proportional visible retest. M9-UX-R05 is a nonblocking focus-continuity improvement. No other blocking defect was established.

Build: `m9-s1-r4-59829f187a54`  
Origin: http://127.0.0.1:7485/  
Supplied source-index SHA256: `59829f187a545133a7fde513e91e49307203c2cfcb6005b5d628041e95c9b0ac`  
Date: 2026-11-23.

## Scope and method

The owner changed the concept: main grouping belongs in Prepare and supplies metric units; Group summarizes it and owns a plot display default. The defaults are participant plus local date for metrics and participant for plots. The former linked/relink design is superseded and was not used as regression truth.

This was reviewer-directed, operator-assisted review on a fresh dedicated tab 6. Direct browser access remained unavailable to the reviewer agent. The coordinator followed the specified ordinary mouse/keyboard journeys and saved unedited screenshots, full visible AX and measured viewport metadata with an explicit target. The independent reviewer inspected these records. No candidate source, reactive internals, hidden state or injected values established acceptance.

The candidate stayed frozen. The exact snapshot passed 249 programmer assertions plus constructor smoke, reported separately from UX evidence. Reported runtime versions are unchanged: R 4.6.1, Shiny 1.14.0, bslib 0.11.0 and dplyr 1.2.1. The local server remained healthy. There were no source edits by the reviewer, new transfers, dependency installations, production integration, commits, pushes or deployments.

## Meaningful visible passes

**Model and entry.** The Group summary plainly says metrics use the main grouping from Prepare and plot defaults arrange observations for display. Its edit link lands directly in the final grouping step. The main and plot cards distinguish their purposes and defaults. Marginal key counts, cumulative observed combinations and per-participant recorded days explain why distinct calendar dates are different from participant-days. The interface explicitly rejects multiplying marginal counts as though every combination existed. Evidence A01–A03.

**Hierarchy and repeat use.** Adding weekday/weekend, moving it before local date, applying once, returning and removing date as a second edit all work through ordinary controls. The ordered list, preview and hierarchy counts agree. The text explains daily units within day type versus pooled day-type observations and a future explicitly weighted summary. Browsing Group and Metrics before Apply keeps the old applied definition with an unapplied-draft warning; returning preserves the draft. Evidence B02–B07.

**Separate action ownership.** Applying Follow main grouping as the plot default does not commit the unfinished Prepare draft. Visualize and Metrics show applied main context and warn that Prepare has an unapplied draft. Returning still shows that draft. Reordering the same keys and applying changes nesting while preserving the displayed M1 membership reference. Evidence C01–C03 and C07.

**Plot choices and retention.** Custom display keys including named weekday and calendar week update their preview and describe combining and splitting. Pooled display is explicit about pooling participants and dates while leaving metrics separate. Restore and a valid plot Undo recover the saved rule. Switching to S001 and back retains the original plot draft and applied main context; the single-participant sidebar uses singular grammar. Evidence C08, C10–C11d. A no-history Undo lacks local feedback, as reported below.

**Synthetic preparation sequence.** The expanded recipe is visibly isolated from IZTECH and states its input grouping, one-minute rows, missing readings and intended-duration denominator. Its step table distinguishes grouping from filtering. The 50% illustration retains the stated boundary case; moving filtering after daily regrouping shows a different retained-row result. At 100% in that order, the display clearly reports zero survivors and says regrouping cannot recover them. Restore returns the hourly example, and the real Group context remains unchanged. Evidence C12–C16. These are visible recorded examples evaluated against the supplied expectations, not an independent scientific recalculation or acceptance of a production recipe engine.

**Keyboard.** Tab reaches a dynamic move control with a visible outline; one Space changes the hierarchy. One further Tab reaches a nearby move control within the hierarchy. Activation and local recovery work, but focus itself is lost during re-render. Evidence C04–C06 supports the limited result and R05. No full assistive-technology audit or preserved-focus pass is claimed.

## Coherent findings batch

### M9-UX-R04: Make action feedback truthful and visible where the action occurs

State: open acceptance defect, small correction requested.  
Scope: action semantics intended to inform the production flow, expressed in the development shell.  
Journey/input: real three-participant dataset, populated Prepare and Group, mouse and keyboard, measured desktop sizes including 1265x711.

Reproduction paths:

1. In the default Prepare hierarchy, click Add key while Local date is already present. The hierarchy correctly remains unchanged, but the message says a key was added. Evidence B01.
2. Apply a hierarchy, then remove Local date as the second edit. The preview correctly says Unapplied, but the action text still says Main grouping applied. Reordering after Restore similarly leaves the old restored-action text. Evidence B07 and C05.
3. Apply a plot rule, Undo it, then press Undo plot apply again with no history. There is no visible local response on Group. Evidence C08–C09.

Expected outcome: identify a duplicate as already included or otherwise no change; acknowledge remove/reorder actions accurately; distinguish historical last-action text from current draft status; and show the result of an enabled plot action, including no-history Undo, beside its controls. Preserve the clear draft/applied warnings already present.

Impact: the user cannot tell whether a redundant action was ignored, whether the latest edit is saved, or whether Undo took effect without inspecting other regions. No state loss or unintended commit was observed.

Regression surface: duplicate Add; remove/reorder after Apply or Restore; separate main and plot actions; no-change Apply/Undo; Restore/Daily default; return and dataset context; narrow status placement. The programmer's proposed visible Last action label plus accurate messages is a proportionate correction.

### M9-UX-R05: Preserve focus through hierarchy reordering

State: open improvement, nonblocking for this vision gate.  
Scope: focus continuity for future production controls; no dependency or bespoke interaction framework is demanded in Slice 1.  
Journey/input: Participant → Weekday/weekend → Local date, keyboard, measured 1265x711.

Steps: Tab to Move Weekday/weekend later, press Space once, then Tab once. Before activation the button has a visible focus outline. The hierarchy moves correctly; after re-render the outline disappears and visible AX reports the web area as focused. The next Tab reaches Move Local date later in the same hierarchy. Evidence C04–C06.

Expected improvement: keep focus on a logical control associated with the moved key, with an evident outline, so consecutive keyboard edits do not require reacquiring the action. The current recovery remains local and no keyboard control was inaccessible or trapped. This is not an input-driver failure and not a full keyboard acceptance failure.

Regression surface for later work: move earlier/later, repeated moves, removal of the focused key, recipe reorder controls, and focus after dynamic list updates. The programmer recorded this for later implementation. It remains an improvement, not falsely marked closed or owner-deferred.

## Responsive and theme observations

The final D series measured widths 320, 390, 767, 1024, 1365 and 2200, each at height 800. The 767/1365 measurements are one CSS pixel below the requested widths. Earlier populated journeys include 1265x711, which is shorter than the requested laptop height, and entry captures measured 1422x800. File labels are not treated as dimensions; their JSON metadata is authoritative for this report.

The inspected Group/Prepare/recipe surfaces remain legible and usable at the desktop sizes. Narrow layouts stack content, preserve key and recipe labels, expose recipe move/restore controls and results, and contain wide tables in internal scrollers. The wide workspace expands usefully. The dark Group sample is readable. No severe visible collision, page overflow hiding an action, misleading responsive content or crash was established.

At 320, a sidebar retained from desktop initially overlaid the main page. The operator observed the state, used the visible sidebar toggle to close it, and then followed the Prepare link normally. `D320-group-sidebar-closed` is the content-layout evidence; the initial overlay capture is retained as transition context. This was recoverable by the normal control.

The D series does not establish an exact 1366x768 or 2200x1000 sample, and its narrow Prepare captures mainly show the upper editor. The targeted r4b feedback pass will also capture the main and plot action/status areas at 320, the normal open-sidebar desktop state, and the original laptop/wide heights. Full matrix repetition is unnecessary for a message-only revision. Light mode and the viewport override were restored by the operator after r4 testing.

## Public documentation and remaining boundary

After observing the initial UI, the reviewer read only the frozen owner-facing `dev/milestone-9-vision.md` and `dev/grouping-vision/README.md`. They are coherent with the revised ownership, defaults, hierarchy semantics, recipe illustration and deferred production work. The map has six total slices, with Slice 1 current and five later slices. It places the minimal hourly coverage workflow before generalized temporal policies and full integration, and does not claim that the chart, metric or production recipe engines already work.

The real-data fixture is the authorized offline IZTECH subset, with S001 as the second context. Its missingness limitations remain disclosed; the synthetic case is explicitly separate. Research counts, durations and coverage were read as UI evidence without independent analytical auditing. New external data, live transfers and production behavior remain outside scope.

R01–R03 retain their historical closure for r3; no recurrence was established on the exercised r4 surfaces. Acceptance of the retired linked design was not transferred to the new model. The changed r4 journeys above supply the relevant new evidence.

## Next gate

A newly frozen feedback-only r4b is undergoing a proportional retest of R04 and adjacent presentation. Preserve the completed r4 model, state, recipe, keyboard-activation and responsive evidence. Once R04 is visibly corrected and the remaining action-area samples are complete, the next gate is owner direction only. R05 can remain a clearly reported improvement. Do not start Slice 2, production integration, commit, push or deployment on this review's authority.

Supporting material: review-contract.md, review-plan.md, observations.md and the A/B/C/D JPEG, visible AX and geometry metadata in this directory.
