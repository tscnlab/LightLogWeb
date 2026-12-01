# Milestone 9 Slice 1: final independent UX review

**Accepted for owner direction: `m9-s1-r4b-8dd5d9c92cce`.** No acceptance defect remains open in the reviewed vision scope. M9-UX-R04 is closed by the proportional visible retest. M9-UX-R05 remains a nonblocking keyboard-focus improvement. This gate ends at owner review; it does not authorize Slice 2 or production implementation.

Date: 2026-11-23.  
Candidate: [frozen r4b prototype](http://127.0.0.1:7486/?session=independent-r4b).  
Supplied source snapshot: `/private/tmp/llw-m9-s1-r4b-kyo0kxgn/source`.  
Supplied source-index SHA256: `8dd5d9c92cce88e6d4bd6670cb9910d7c43d4c183d804aacf193088f8f0720db`.

## Scope and evidence

The accepted direction is that Prepare owns the main grouping used by metrics. Group summarizes that definition and owns a plot display default. Main grouping starts as participant plus local date; plots start as participant only. Grouping keys may be nested, including local date within weekday/weekend. A separate synthetic recipe explains hourly grouping, an inclusive intended-hour coverage filter, and regrouping to days. Neither plot grouping nor the synthetic illustration changes the real prepared observations.

This was **reviewer-directed, operator-assisted** review. The independent reviewer agent had no browser surface. The coordinator followed specified ordinary mouse and keyboard actions on fresh dedicated reviewer tabs and supplied unedited screenshots, full visible AX and measured CSS geometry. The reviewer independently inspected that evidence. Tab 6 supplied the r4 substantive pass and tab 7 supplied the r4b regression pass. Each r4b record identifies its explicit target, origin and visible build. No source, reactive internals, hidden state or injected values established UX acceptance.

The [r4 review report](/private/tmp/llw-m9-review-r4/review-report.md) records the substantive changed-flow review and remains supporting evidence. The supplied r4b change contract is limited to action messages and visible Last action feedback, with no CSS, computation, hierarchy or grouping-rule changes. Accordingly, the r4 model, state, recipe, keyboard-activation, responsive and theme evidence is preserved, with the targeted regression evidence below. The superseded r1–r3 linked/relink model was not used as acceptance truth for the revised direction.

Exact frozen programmer checks passed 249 assertions plus constructor smoke, recorded separately in [programmer-checks.txt](/private/tmp/llw-m9-review-r4b/programmer-checks.txt). They are not journey acceptance. Reported runtime versions remain R 4.6.1, Shiny 1.14.0, bslib 0.11.0 and dplyr 1.2.1. The operator reported a healthy server and empty error/warning console log at completion. No candidate edits were made during either frozen pass. No transfers, dependency installations, production integrations, commits, pushes or deployments formed part of this review.

## Accepted visible journeys

- **First use and navigation:** Group explains main metric units versus plot display arrangement. Its edit link lands at the grouping step in Prepare. Distinct calendar dates, observed participant-days, marginal key counts and cumulative combinations are distinguished. The interface does not imply that marginal counts should be multiplied. Evidence: r4 A01–A03.
- **Repeat editing:** Add weekday/weekend, move it before local date, apply, return and remove date as a second edit. The hierarchy and preview remain coherent. Group and Metrics retain the applied definition before Apply and warn about the pending Prepare draft. Return preserves that draft. Reordering identical keys changes nesting while preserving the displayed membership reference. Evidence: r4 B02–B07 and C03–C07.
- **Separate main and plot actions:** Follow main uses the saved main definition. Applying or undoing a plot default leaves an unfinished main draft pending. Downstream context agrees with the applied definitions. Custom display keys and pooled display explain their effect, and a valid Undo restores the prior plot choice. Evidence: r4 C01–C03 and C08–C11; r4b E05a–E05c.
- **Dataset retention and recovery:** Switching to S001 provides its own context; returning restores the original context and draft. Restore applied and Daily default are explicit draft operations. The r4b pass directly verifies retention of a pending main draft through the switch as well as restore/reset/restore. Evidence: r4 C11b–C11d; r4b E05d–E06c.
- **Synthetic recipe:** The demonstration states that it is isolated from IZTECH. The steps distinguish grouping from filtering, expose intended-duration coverage and missing readings, show the inclusive 50% boundary, and explain the changed outcome when filtering follows regrouping. A 100% example clearly reports no survivors; Restore returns the hourly example. Real grouping context remains unchanged. Evidence: r4 C12–C16. These are visible examples assessed against the supplied expectations, not an independent scientific recalculation or production-engine validation.
- **Keyboard and theme:** Tab reaches a move button, Space activates it, and the next Tab remains within the hierarchy. Focus continuity is limited as described in R05. The dark Group sample is readable; the operator restored light mode and cleared viewport overrides. Evidence: r4 C04–C06 and D2200-dark-group.

## Findings and disposition

### M9-UX-R04: truthful, local action feedback

**Closed in r4b.** The earlier duplicate Add message falsely reported an addition; remove/reorder could leave stale applied/restored wording; and no-history plot Undo had no local response.

The proportional pass visibly establishes:

- Duplicate Add says the key is already included and the draft hierarchy is unchanged. E02.
- Reordering acknowledges a draft nesting change and says membership is unchanged. E03.
- Removing a key after Apply acknowledges the draft edit, while the current unapplied warning and changed preview remain clear. E04.
- Plot Apply reports its limited effect; valid Undo restores the plot choice; another Undo reports that there is nothing to undo. The pending main draft remains intact. E01 and E05a–E05c.
- Restore and Daily default produce accurate messages, with Apply still required for the default draft. E06a–E06c.
- A visible Last action label distinguishes historical action feedback from current draft status. It remains readable beside the main and plot actions at narrow and desktop sizes. E06d and E07a–E07d.

This closes the small acceptance defect without changing the state model. No new acceptance defect was established in adjacent tested surfaces.

### M9-UX-R05: preserve focus through hierarchy reordering

**Open improvement, nonblocking for owner direction.** On r4, Space correctly activates a focused move button, but re-render removes the visible focus outline and visible AX reports the web area as focused. The next Tab reaches a nearby move control within the same hierarchy. Evidence: r4 C04–C06.

Future production controls should retain focus on a logical action associated with the moved key. Activation and local recovery worked; no keyboard trap or unreachable control was established. r4b does not claim to fix this behavior. It remains an improvement, not an owner-approved deferral or a closed finding. Later regression should cover repeated moves, removal of a focused key, and recipe reorder controls.

Historical R01–R03 retain their r3 dispositions. No recurrence was established on the exercised new-model surfaces. Acceptance of the old linked model is superseded.

## Responsive coverage

Measured CSS geometry, rather than requested dimensions or filename labels, defines this evidence.

| Evidence | Measured coverage | Result and limit |
| --- | --- | --- |
| r4 populated journeys | Including 1265×711 and 1215×682 | Desktop editing and return exercised at short heights; not labelled exact laptop dimensions. |
| r4 D series | Widths 320, 390, 767, 1024, 1365 and 2200; height 800 | Group, Prepare and recipe inspected. Narrow content stacks; wide tables use internal scrolling. One-pixel rounded samples are recorded honestly. |
| r4b E01–E06c | 1639×922 | Feedback and adjacent state transitions. |
| r4b E06d | 1366×768 | Exact laptop action-area sample, including recovery controls, status, return and preview. |
| r4b E07a–E07b | 320×800 | Main and plot action/status areas reachable and readable. |
| r4b E07c | 1024×800 | Main actions readable with the normal dataset sidebar open. |
| r4b E07d | 2200×1000 | Exact wide sample with sidebar open; overview, plot actions and group summaries remain coherent. |

No severe clipping, collision or inaccessible essential action was established in these samples. At 320 in r4, a sidebar retained from desktop initially covered the content; the visible toggle closed it and the Prepare link then worked. That recoverable transition is preserved in the evidence. The final r4b captures fill the earlier laptop/wide-height and lower narrow-action-area gaps. This compact revision pass does not claim a fresh test at every width used for the retired r1–r3 design.

## Documentation, limits and handoff

The frozen owner-facing r4 vision brief and prototype README are coherent with the visible concept. They describe six total slices: current Slice 1 and five later slices. The staged map places a minimal hourly coverage workflow before generalized temporal policies and full production integration. They do not claim functioning chart, metric or production recipe engines.

The real context uses the authorized offline IZTECH recordings and S001 subset, with fixture limitations disclosed. Main and plot context, finite recorded previews and the isolated synthetic recipe are sufficient for this direction gate. The review does not establish general computational correctness, broad temporal-policy coverage, drag-and-drop behavior, production integration, live calculated plots or metrics, or a full accessibility audit. Research values were read as UI evidence and were not independently recalculated.

For the owner walkthrough: start on Group, inspect the key-count explanation, follow Edit grouping step in Prepare, add weekday/weekend above local date, Apply, return to Group and try a plot override. Then open the isolated preparation recipe, inspect the 50% boundary and move its filter to see the stated order effect.

**Owner direction is ready for review. Stop at this gate.** Slice 2 and all production implementation remain outside this acceptance. The frozen candidate should remain available for the owner; reviewer-only tabs may be closed after cleanup. The operator reports light mode and viewport reset completed.

Evidence: E-series JPEG, visible AX and geometry files in this directory; [review contract](/private/tmp/llw-m9-review-r4b/review-contract.md); [substantive r4 findings and evidence index](/private/tmp/llw-m9-review-r4/review-report.md).
