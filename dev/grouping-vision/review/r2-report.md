# Milestone 9 Slice 1 r2 proportional UX review

**Disposition: correction requested for M9-UX-R03.** R01 and R02 are closed by visible evidence. R2 is not selected as the revised owner-handoff candidate because its table correction introduces a narrow-layout regression. The accepted r1 owner-direction finding remains protected; this does not reopen the concept or authorize Slice 2.

**Build:** `m9-s1-r2-119b45986615` at http://127.0.0.1:7482/  
**Supplied source-index SHA256:** `119b459866151198e0f31f9841fbf14dc30262f4ac9126bd6589094a38d8a4b6`  
**Date:** 2026-11-18. Candidate remained frozen during the pass.

## Method and scope

This continued the reviewer-directed, operator-assisted method described in the r1 report. The independent reviewer inspected unedited screenshots and visible AX state from a fresh dedicated reviewer tab4. The operator used ordinary browser actions. Every inspected AX capture identifies the r2 origin and build. No source, hidden state or reactive internals established acceptance, and the reviewer made no candidate edits.

This was a proportional pass over the three supplied copy/table changes and their adjacent surfaces. The accepted r1 state-flow, repeated-edit, relink/recovery, keyboard, theme, proposal/provenance and design-document results are protected. Programmer assertions and constructor smoke remain separate evidence. Displayed research data were read as interface context, not recalculated or scientifically audited.

## Finding disposition

| Stable ID | Status | Visible result and evidence |
|---|---|---|
| M9-UX-R01 | Closed in r2 | Both Ungrouped instances warn about pooling retained days for S001 and different participants for the three-participant dataset. Singular sidebar grammar is correct. Return and dataset switching retain the applicable choices and wording. Evidence 06/06b, 07/07b, 08, 09. |
| M9-UX-R02 | Closed in r2 | One/two pending instance edits name the Apply metric instance choices button without an incorrect direction. Pending state survives return. The longer guidance and button wrap clearly at 320, and one Apply commits the changed instance while preserving the other. Evidence 03–05, 10/10b, 11/11b. |
| M9-UX-R03 | Open: incomplete correction with regression | Numeric tokens remain intact, but the first Group/Participant column becomes almost one character wide at 320. Headers and identifiers become unreadable, producing extremely tall rows and large blank areas in the table. Evidence 14/14b and 15/15b. |

## R03 reproduction and requested correction

At measured 320x768, open Group on the three-participant daily grouping, scroll to the metric-unit table, and open Example observation assignments. Scroll inside the table to inspect its rightmost columns. The Group header and identifiers split almost character by character; the assignment Participant column behaves similarly. At the right edge, intact values are separated from their headings by the excessively tall rows caused by first-column wrapping.

Preserve a readable minimum width for the first column, sensible text wrapping and complete numeric tokens. Keep any necessary horizontal overflow inside the table. This is the existing R03 responsive concern, so it retains its stable ID rather than becoming a new finding. It is a visible application-layout issue, not an environment interruption.

Group controls, recovery actions and feedback remain reachable at 320. The issue concerns table readability; no state-transition or data-computation defect was established. The original small-screen tier and vision-only scope remain unchanged.

## Next bounded pass

The operator stopped the remaining r2 responsive matrix once the regression was visible. A new frozen r3 should retest only the corrected unit/assignment tables at 320/390/768 and sample 1024x768, 1366x768 and 2200x1000. Preserve the already completed R01/R02 and unchanged r1 passes. No full-journey repetition, new engine, production integration or scientific validation is requested.

The next acceptance gate remains owner direction only. Slice 2, production implementation, commits, pushes and deployment remain outside scope.

Supporting evidence: review-contract.md, observations.md and numbered JPEG/AX captures 01–15b in this directory. Prior accepted pass and carried limitations: `/private/tmp/llw-m9-review-r1/review-report.md`.
