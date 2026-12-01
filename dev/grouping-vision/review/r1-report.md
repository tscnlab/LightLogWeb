# Milestone 9 Slice 1 UX review

**Decision: accepted for owner direction.** No blocking defect was established within the vision-prototype boundary. This accepts the proposed interaction direction for the owner's final check. It does not authorize Slice 2 or production implementation.

**Build:** `m9-s1-r1-9f5aca806502` at http://127.0.0.1:7481/  
**Supplied source-index SHA256:** `9f5aca8065027045ffaa05a32f5287987d0ba24d54a3d6b533048139ed570876`  
**Review date:** 2026-11-18. Candidate stayed frozen during the pass.

## Method and evidence boundary

This was a reviewer-directed, operator-assisted visual review. The independent reviewer could not bind an in-app browser in its agent environment. The coordinator operated separate reviewer-only tabs using ordinary mouse/keyboard actions; the reviewer directed the journeys and independently inspected the saved unedited screenshots and visible accessibility state. No owner or prior-milestone session was used.

The source, reactive internals, and hidden application state were not inspected to establish acceptance. Read-only geometry calibrated viewport sizes; diagnostics after a visible disconnection addressed environment health only. The programmer's 71 assertions and constructor smoke test are separate evidence, not journey acceptance.

The authorized local IZTECH three-participant subset and S001-only subset supplied the primary and isolation journeys. Displayed counts, durations, coverage, and proposed boundary examples were read as UI evidence. They were not independently recalculated or scientifically audited. There were no uploads, downloads, external transfers, source edits, dependency changes, commits, pushes, or deployments.

## Meaningful passes

The prototype answers the main question clearly: a group is the set of observations described by the chosen unit; linkage says whether changing it affects plots and metrics together. The Prepare entry states readiness and provides a clear Continue to Group action. Daily linked defaults define one participant on one local day.

The populated repeat-use journey passed. Unlinking exposes a separate plot selector. A plot-only edit updates its preview after one selection and describes its effect before Apply. Visiting Visualize with an unapplied draft retains the prior applied context with a prominent warning. Return to Group preserves the draft. Applying changes the plot context and reference while the metric context remains unchanged. A second edit is still beside its preview at laptop size. See evidence10–16.

Both relink directions, Cancel, Reset to daily, Restore applied choices, and Undo were exercised. The dialog names both definitions and changes only the draft. Cancel preserves it. Reset creates a daily draft; Restore discards that draft and returns to the committed choices. A settled Apply followed by Undo restores the prior independent definitions. See17–18 and30–35.

Each illustrative metric instance can explicitly choose Ungrouped: all prepared rows. Pending choices are labelled and survive navigation. One Apply commits two edited instance choices. An inherited instance follows later metric grouping changes while an ungrouped instance retains its pooled context. Dataset switching preserves each dataset's group draft, instance draft, and applied context separately. See37–50.

Keyboard replay covered Tab/Shift+Tab, Space linkage activation, dialog arrow choice and keyboard Cancel, arrow/Enter selector choice, Enter Apply, radio-arrow inspection, and keyboard disclosure opening/closing. Focus is visible in the sampled core flow. Light and dark samples are readable. See73–86 and99–102; exact paths are in keyboard-log.txt.

All advanced choices are clearly proposed sketches, not working engines. Their text addresses the relevant future boundary policies, retained rows, missing inputs and data limits. Visualize and Metrics explicitly describe context sketches and do not claim calculated charts or metric values. No omitted policy blocks the current vision decision; the sketches still require implementation-specific decisions and evidence in their later slices. See51–52 and103–109.

## Viewport results

| Measured CSS viewport | Tier | Result |
|---|---|---|
| 320x768 | Severe-failure inspection | Navigation/sidebar, Group and Metrics actions, status and previews reachable by scrolling |
| 390x768 | Severe-failure inspection | Core controls, feedback and preview reachable; dense table wrapping |
| 768x768 | Severe-failure inspection | Usable editor/preview; numeric table wrapping noted below |
| 1024x768 | Usable desktop | Controls, feedback, cards, table and return/context paths usable |
| 1200x768 | Usable desktop | Usable editor and adjacent preview cards |
| 1366x768 | Laptop repeat-use | Decision, Apply/status and preview stay in reach during repeated edits |
| 1440x900 | Usable desktop | Usable editor, preview and table |
| 2200x1000 | Wide monitor | Useful workspace expands; no cramped central strip |

Evidence87–98, width*-top/lower, and110–113 support the matrix. responsive-dimensions.json records measured sizes. Evidence01–03 used an initially miscalibrated larger viewport and are not laptop-size proof; evidence04 is the corrected laptop capture. The viewport override and light theme were restored in114.

## Coherent findings batch

### M9-UX-R01: Make the Ungrouped warning match the active dataset

**State:** improvement. **Scope:** wording in the intended production flow; nonblocking for owner direction.  
**Journey/viewport:** S001-only dataset, Metrics, 1366x768, mouse.  
**Steps:** switch to S001 only; apply daily grouping; set Mean MEDI to Ungrouped; apply instance choices.  
**Observed:** the sidebar says one participant, but the card says “This also pools different participants.” The same sidebar uses “1 participants.” See48-s001-instance.jpg.  
**Expected/change request:** retain the explicit one-pooled-unit explanation; make the participant-pooling warning conditional on the active dataset and use singular grammar for one participant.  
**Impact:** the generic warning overstates what this single-participant choice does. The pooled definition and committed state remain clear.  
**Regression surface:** both metric instances, one versus multiple participants, switching datasets and retained ungrouped choices.

### M9-UX-R02: Point the pending-instance message to its actual Apply action

**State:** improvement. **Scope:** development prototype copy intended to inform production.  
**Journey/viewport:** Metrics instance draft, laptop, mouse.  
**Steps:** change one instance's grouping without applying.  
**Observed:** “Apply these choices below to use them” appears below the Apply metric instance choices button. See37-instance-draft.jpg and38-instance-return.jpg.  
**Expected/change request:** name the Apply metric instance choices action without the incorrect directional word, or align the message and action.  
**Impact:** small avoidable search effort; draft versus applied state is otherwise explicit.  
**Regression surface:** one/two pending instance edits, return navigation, narrow stacked layout.

### M9-UX-R03: Keep numeric values intact in narrow unit tables

**State:** improvement. **Scope:** responsive polish; nonblocking under the agreed small-screen tier.  
**Journey/viewport:** populated Group, daily metric units, 768x768, ordinary scroll.  
**Steps:** inspect daily metric units and scroll to the table.  
**Observed:** row count “1,440” breaks into “1,44” and “0”; short column headings split within words. See width768-lower.jpg. Similar header wrapping appears at390.  
**Expected/change request:** preserve complete numeric tokens and readable headings. If necessary, keep overflow within the table rather than the page.  
**Impact:** slower scanning and potential misreading at narrow widths; essential controls/status remain reachable.  
**Regression surface:** 320/390/768 tables and assignment examples, 1024 desktop, laptop and wide layouts. A small contained layout correction is appropriate if a polish revision is made.

There are no open acceptance defects and no owner-deferred acceptance defects. The three improvement IDs remain open recommendations; they are not represented as fixed in r1. Transient stacked success notices can also obscure card text during rapid actions, but are dismissible and did not block the tested flows; this is optional development-shell polish.

## Interruptions and residual limits

- Direct reviewer browser binding was unavailable. Operator assistance is disclosed above.
- One review session disconnected before Space activation. The unchanged server remained running. A fresh reviewer session completed the keyboard and responsive checks. This was not attributed to an application crash.
- Files60–71 were incorrectly captured from the old disconnected tab because the operator's recorder retained its old target. They are explicitly invalidated, retained for provenance, and excluded from acceptance. Corrected target3 captures72 onward replace them.
- Two immediate Apply clicks during the relink dialog's fading backdrop did not apply; the screen truthfully remained Unapplied. A separately observed settled-screen Apply worked, and Undo restored the prior choices. This is retained as an input-timing limitation, not an Undo defect or a first-click pass during the fade.
- No-match text search in the select control is unverified: native typing and documented sequential typing both produced no query. Arrow/Enter selection works. No screen-reader audit or production chart/metric computation was performed.
- The real source is gap-free with no MEDI NAs. Sparse, missing, DST, solar, state and bin policies are explained sketches. They have not been computationally accepted.

## Owner route and next gate

Open the exact build in a fresh owner session: Prepare → Continue to Group → uncheck shared grouping → choose Participant for plots → inspect Plot groups → Apply → view plot context and metric context → Return to Group and make a second edit. The visible plot context should change while daily metric context stays unchanged. The metric-instance Ungrouped choice is a useful second comparison.

The next gate is the owner's direction check only. Slice 2 remains paused. If any copy or layout improvement is implemented before handoff, provide a newly frozen build ID/URL/hash and addressed IDs for a focused independent regression pass. Acceptance of r1 does not automatically cover changed r2 artifacts.

Supporting files: review-contract.md, observations.md, keyboard-log.txt, capture-routing-note.txt, responsive-dimensions.json, and the numbered JPEG/AX evidence in this directory.

## Owner-facing brief and slice-map coherence

After the visual pass, the reviewer read only the frozen owner-facing design document at `/private/tmp/llw-m9-s1-r1-1f6glbz0/source/dev/milestone-9-vision.md`. Prototype code and analytical generators were not inspected. The document is coherent with the visible concept and the accepted scope.

Its main question, daily linked default, separate plot editor, deliberate relink choice, draft/Apply distinction, recovery routes, retained per-dataset state, and explicit per-instance Ungrouped meaning match the tested journeys. Its working/provisional distinction is accurate for this review: recorded real-data previews and context references are working; production engines and full app integration remain unproved. The real-data limitations match the visible provenance disclosure.

The remaining slice map sequences daily/separate-destination implementation, temporal units, conditions/preview evidence, then app integration and references. It carries the relevant dependencies and later acceptance cases, including missing IDs, mixed zones, retained unknown/outside-window rows, sparse/gapped inputs, stale results, producer removal/Undo, and full-shell review. It reserves the relink default, window boundaries/date anchor, and mixed-zone basis for owner direction. Those are explicit future decisions, not hidden promises of current behavior. No additional blocking document inconsistency was found.

The document supports the owner-direction handoff; it is not evidence that any deferred engine or production integration already works.
