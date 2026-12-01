# Independent review: Slice 6 recipe-card layout R14

Date: 2026-12-01. Reviewer: `/root/m9_vision_review`.

**Accepted for the owner's final check of this bounded prototype refinement. No new blocking findings.** The accepted build is `m9-s6-sidebar-r14-92dbe40ac94d` at port 7533, frozen under `/private/tmp/llw-m9-s6-sidebar-r14-v__30p6d/source`. Its 190-file index SHA256 is `92dbe40ac94dd2dcd8c9a1b0041e93dbec2353c72c4a90b7c6651ea054251c3b`.

The independent source audit found zero mismatches. Compared with accepted R13, the sole runtime change is scoped CSS in `inst/app/www/css/grouping.css`; the other two changes are documentation snapshots. Control markup, native order, event handlers, recipe identity, computation and data are unchanged. See `sidebar-r14-source-audit.json` and `sidebar-r14-source.diff`.

The implementation pairs selected-card actions when the recipe container is at least 28rem wide. This is a width-based proxy for the owner's concern about an action strip dominating a short card. It does not measure a 50% content-height ratio. The observed layout resolves the reported wasted height; this practical breakpoint is the design submitted for owner review.

| Check | Observed result and evidence |
|---|---|
| Wide short and longer content | At CSS 885×1200, cards are about 530.8px wide. Both the short recording-day title and the wrapped multi-key title fit beside three rows of paired controls. The short card is about 118.2px high. Captures 01 and 04, with geometry records. |
| Selected and unselected cards | In the two-step recipe, only the selected card has paired gear/arrows/trash/enabled controls. The unselected card retains category and enabled controls in a compact column. Capture 05 and its geometry. |
| Native keyboard and enabled state | Tab from gear follows the native action order and skips disabled boundary arrows; it reaches Remove and then the enabled checkbox. Space visibly disables the step and updates the enabled count. With two steps, Tab reaches Earlier, skips disabled Later, then reaches Remove and enabled. Captures 02–03 and record 08. |
| Drag and adjacent move action | Dragging the selected Local hour category icon moves that step above the other step while retaining its selected identity. Move later restores its position and the boundary arrow state. Captures 06–07. |
| Narrow and desktop rail | At actual CSS 320×800, approximately 203.1px cards keep a single action column, with all controls and text contained. Document scroll width is 303px. At CSS 1422×800, the approximately 206.9px desktop rail also remains one column. Captures 09–10 and geometry records. |

Browser evidence is independent, reviewer-directed and operator-assisted. The programmer operated a dedicated review tab because the reviewer has no available browser surface; the reviewer inspected the unedited screenshots, visible trees, action records and measured geometry. Every action capture identifies tab 28, port 7533 and this exact build. Evidence is in `sidebar-r14-browser/`. The console has no errors and the same five existing datepicker deprecation warnings. The viewport was reset afterward; existing R9 and R13 owner sessions were preserved.

No analytical or broad regression suite was repeated for this CSS-only change. The accepted R13 functional, metadata-name, latest-view, data and preview checks carry forward. This review adds no claim about literal height-ratio detection, further browser engines, full production integration or Slice 6 closure. M9-S6-UX-R18 remains the existing nonblocking Only-step color wording follow-up.

The fresh owner entry and bounded handoff/status consistency check passed on 2026-12-01. Capture 11 shows this exact R14 build with the stored IZTECH metadata example, 192 source/prepared rows, seven variables and a ready six-group saved preview. No settings, Save or Apply action was made in that entry. See `sidebar-r14-owner-entry-addendum.md`. Handoff is accepted for the owner's final prototype check; Slice 6 remains open.
