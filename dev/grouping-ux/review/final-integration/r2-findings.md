# Final integration review: R2 findings

Candidate: `m9-final-r2-5402db9a9314`, http://127.0.0.1:7536. The independent index audit found 182 files and zero mismatches; index SHA256 `5402db9a9314be574442ce90f8521004c45d27564e631f5b434784291adc380c`.

This is the actual production app with an offline preload harness. Source/R checks are separate from user-visible acceptance. The reviewer's browser inventory was empty, so browser evidence is reviewer-directed and programmer-operated in a separate review session.

## M9-FINAL-R01: legacy grouping is represented as a new semantic default

**Status: open; acceptance defect.** Independent R counterexample: a revision-1 record with an unchanged recipe and participant-grouped source runs as two Id groups, with no semantic grouping definition. `grouping_applied_spec()` invents Participant + local date and Group computes eight groups. Dashboard instead says the prepared rows are ungrouped. These are inconsistent claims about the existing recipe.

Preserve the recipe and source grouping. When no explicit initial semantic specification or enabled Group operation exists, show a clear legacy/source-grouping readiness state and a Prepare recovery action. Do not publish invented semantic counts or silently reinterpret prior operations. An explicit Group operation establishes the new contract. Keep pristine-record defaults and explicit empty-key pooling unchanged.

Evidence: `/private/tmp/llw-m9-final-review/r2-legacy-probe.R` and `.log`. This is a source/R finding, not a claimed browser reproduction.

## M9-FINAL-R02: Group's Prepare link does not navigate

**Status: open; acceptance defect.** At actual CSS 1422 × 800, the stored IZTECH fixture renders Group's default summary. Clicking **Edit grouping step in Prepare** leaves Group selected and the same page visible. The control receives focus, but the promised entry path does not complete.

Make the action navigate to Prepare and open the relevant grouping step, preserving an existing unsaved form. Retest a clean entry and a second dirty return. Diagnostic lead supplied by the programmer: the callback called `nav_select` inside a child observer without the parent session.

Visible evidence: `browser-r2/02-group-default.*` and `03-prepare-link-result.*`. The reviewer inspected the complete AX and unedited JPEG.

R2 is not accepted. The next frozen revision must close these two findings. Earlier accepted grouping semantics, plotting settings, metadata operations and editor checks remain protected unless changed by the correction.
