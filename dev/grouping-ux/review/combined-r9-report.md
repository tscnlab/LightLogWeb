# Independent acceptance: combined Slice 6 prototype R9

**Accepted for owner final check of this combined prototype checkpoint. No blocking findings remain.** This accepts the three Prepare column operations, grouping-visible preview refinements and the participant/day cache correction within the reviewed scope. Slice 6 production integration and its final acceptance remain pending. R17 and R18 below remain explicit, nonblocking integration follow-ups.

Date: 2026-12-01. Exact accepted build: `m9-s6-combined-r9-aefd7e1294a5`, running at `http://127.0.0.1:7527/`, frozen source `/private/tmp/llw-m9-s6-combined-r9-9e8udnnq/source`.

The independent source audit verifies all 189 indexed files with zero mismatches. Index SHA256: `aefd7e1294a59b7eebd0a3bc7c392dd34c4be7bb673dae4c80b2cdd4b2cf4c33`. R9 differs from R8 only in the scope-bound group-highlight module logic, its regression and README. R8's four-file change from R7 contains the metadata search and factor corrections. The audits support proportional carry-forward of the unaffected R7/R8 evidence.

## Visible journeys

The normal column-operation journey used the 96-row, two-recording synthetic fixture. Choose variables dropped temperature and explained the protected identity, datetime and focus columns. Add photoperiod resolved metadata locations for both recording identities and produced the four derived fields. Add metadata retained its field, source/effective layer and output name through Save, Apply and reopening. The combined three-step recipe was applied once. Group and Metrics retained the expected 96-row, two-group context, because these operations changed columns rather than group membership. The visible applied badges and reopened saved form establish that lifecycle; the unchanged group counts do not claim new metric calculations.

The grouping preview showed one Before and one After row. Only step 2 changed the inspected context from three category groups to five category/hour groups; Whole recipe restored the one-to-five comparison. The exact inspectors identified the missing Before group and the repeated asleep After group. Settled split images and the two-row strip were inspected. Dense grouping used bounded five-minute density shading, and keyboard search selected G100 beyond the first 50 choices with its exact six observations. The Show groups Off preference survived a dataset round trip.

On final R9, a previously selected G1 did not carry into another dataset's G1. The settled search was empty, then direct keyboard typing and selection of G100 worked. This closes the newly observed context-targeting defect.

At measured CSS 320×800, the native keyboard Save of an existing output name produced a local collision message while the applied Cohort recipe remained intact. Correcting the output to `cohort_review`, then keyboard Save and a single keyboard Apply, reached a ready 96-row preview and Applied state. The visible tree includes the renamed preview column. Screenshots show the focused Save/error surface, contained sample-table scrolling area, Show groups spacing and narrow plot controls. The final narrow strip screenshot is scrolled past its Before row; both rows were visually established in the desktop captures. No claim is made that every narrow row is simultaneously visible in that screenshot.

## Findings and closure

| ID | Disposition |
|---|---|
| M9-S6-UX-R07 | Closed. Direct native group search reaches G100; final R9 also prevents an unrelated inherited selection from obstructing the new dataset's initial search. |
| M9-S6-UX-R08 | Closed for this checkpoint. The repeated full-dataset worker work is replaced by a bounded reusable comparison. Exact view equality and backend timings pass; the live date switch settles. |
| M9-S6-UX-R09 | Closed. Empty and wholly unmatched metadata attachment retain typed values and row counts. |
| M9-S6-UX-R10 | Closed. A permitted `.identity` output cannot collide with the generated internal join key. |
| M9-S6-UX-R11 | Closed. Explicit semantic Set releases the former raw grouping column from unnecessary protection. |
| M9-S6-UX-R12 | Closed. Missing or unresolved source identities cannot select a nested metadata leaf by a reused recording identifier. |
| M9-S6-UX-R13 | Closed. Metadata search starts empty, indexes full field/source/value text and offers a visible clear control for another search. Native search, Save and retained selection passed on R8 and carry unchanged to R9. |
| M9-S6-UX-R14 | Closed. Generated names containing spaces retain their types and work as later measurement inputs. |
| M9-S6-UX-R15 | Closed. Effective overrides extend factor levels instead of becoming NA. Original source values and unused factor levels remain intact. |
| M9-S6-UX-R16 | Closed. Before/After highlights are bound to dataset and membership/label context, including before client acknowledgement. Final R9's dataset-switch journey confirms the reset. |

The earlier R01–R06 fixes and accepted editor/sidebar interactions remain protected. Their broader historical evidence is not relabelled as a new complete UI matrix.

Two nonblocking follow-ups remain for the integration pass:

- **M9-S6-UX-R17:** Preview sample may expose `.llw_group_*` execution columns, including a numeric internal day code. Hide those implementation fields consistently with the user-facing variable catalog. R7 capture04 demonstrates this beside the retained-variable count.
- **M9-S6-UX-R18:** Only-step copy still says `Teal: after this step` when Show groups uses several colors. Make that sentence follow the display mode. R7 capture18b demonstrates the stale wording. The actual grouping and displayed data are correct.

Neither follow-up requires another freeze for this prototype handover. They must remain visible in the handoff and subsequent Slice 6 acceptance criteria.

## Independent computation and performance evidence

Read-only R probes reproduced the source defects and rechecked the corrections on frozen R7/R8. They cover empty/unmatched joins, internal-key collision, obsolete grouping protection, nested-source ambiguity, source/effective overlay divergence, full search indexing, names containing spaces and factor-level retention. The effective/source probe preserved immutable source metadata. Both dates around the existing historical midnight transition also built the new strip successfully. The corrected logic remains unchanged in R9.

The same serialized offline IZTECH record used in the original R6 investigation was used for the cache remeasurement: 27,360 rows, three participants and one saved Participant plus 06:00 Recording day step. Five warm runs on exact R7 measured a median **1.957 seconds fresh versus 0.125 seconds cached**, with a 21.57 MiB cache. Cached and fresh full views were identical for all three participant selections and another day. Focus, comparison, recipe and metadata changes invalidated the cache and still matched fresh computation. The worker/cache files are unchanged in accepted R9.

These are synchronous R-worker timings, excluding transport and browser rendering. The operator's valid live date observation was 1.065 seconds through both plot/strip updates, including controller polling. The participant timing attempts had unsuitable completion predicates and are excluded from latency claims; the later selected S003/day and ready context were inspected separately.

Runtime recorded by the independent probes: R 4.6.1, Shiny 1.15.0, ggplot2 4.0.3, dplyr 1.2.1, lubridate 1.9.5, LightLogR 0.10.3, jsonlite 2.0.0 and glcdp 1.1.0. The project's existing R library was used. No implementation or research data were edited by the reviewer.

Programmer tests are separate supporting evidence: the columns/integration/owner/module regression gate, the subsequent authorized real-worker rerun, R8's 61 column assertions and R9's 87 group-preview assertions. The socket-skipped worker run is not presented as a worker pass; the later targeted rerun supplies that evidence. These tests do not substitute for the visible journeys.

## Review method and limits

The review is **independent, reviewer-directed and operator-assisted**. Direct reviewer CUA was retried and exposed no browsers; IAB creation returned `Browser is not available: iab`. The reviewer specified the actions and assessed unedited screenshots and visible trees. The programmer operated a dedicated review tab and supplied explicit URL/build/action/geometry ledgers. Temporary review tabs were not owner deliverables. Protected owner sessions were not used.

R7 and R8 desktop samples measured CSS 1422×800. R9's recovery sample measured 320×800. The prior editor/sidebar evidence supports unchanged surfaces; this bounded revision did not repeat the whole width/theme matrix. The R7 immediate split transition, early participant polling and historical search failure remain preserved and are not counted as successful settled captures. No uploads, downloads, external/live-data transfers or production integration were needed for this review.

Primary records are `combined-r7-browser/`, `combined-r8-browser/`, `combined-r9-browser/` and their ledgers; `combined-r7-independent/` and `combined-r8-independent/` contain the R probes and raw outputs. The independent index audits, `combined-r7-source-review.md`, `combined-r8-recheck.md` and `combined-r9-evidence-inventory.json` preserve the evidence chain.

The fresh, untouched owner entry and handoff/status coherence check passed on 2026-12-01. See `combined-r9-owner-entry-addendum.md`. Handoff is accepted for the owner's prototype review; owner approval of the direction remains separate from final Slice 6 integration acceptance.
