# Final integration review: R3/R4 source follow-up

R3 runtime index: `b49c73b34deb45faa820bb5afad28b4404499bc27f6eaa4ba172f8e3dd5dc89b`, 182 files, zero independent mismatches. R4 changes only the offline fixture harness. These are independent R/source checks; browser acceptance remains separate.

Seventeen boundary checks passed: fresh defaults, explicit pooling, immutable payloads, the revision-1 legacy guard, unchanged legacy execution, plot-only recipe/history/revision preservation, saved-draft retention, stable metric references, preservation of a newer plot preference by an older Prepare preview and by Undo, rejection of stale prepared data, and settings JSON round trip.

## M9-FINAL-R01: adjacent legacy cases remain open

The applied revision-1 case is corrected. Two adjacent cases still need the same conservative boundary:

- A revision-zero legacy source-grouped record with a saved preparation draft correctly avoids initialization, but Dashboard says it is ungrouped. Group uses the legacy readiness state. Absence of a committed recipe/revision must not erase the existing source-grouping uncertainty.
- An otherwise pristine record with explicit legacy `analysis_settings$active_grouping` or `$grouping` currently acquires the new daily default. Dashboard changes from its explicit participant setting to Participant + local date without an explicit Group operation. These recognized legacy settings should prevent automatic semantic initialization.

## M9-FINAL-R03: the plot store does not check the full content binding

**Open; core state-contract defect.** `grouping_source()` includes effective grouping metadata in `binding$grouping_context`. The new store method compares dataset, raw checksum, prepared checksum and recipe but omits that context. An old binding is therefore accepted after the effective unit metadata has changed, even though its content-bound grouping reference is different. Check the consequential context before storing a plot preference, with a clear re-review message. Preserve successful plot-only commits and Prepare/Undo preference retention.

This is an independently reproduced R contract finding; no browser timing failure is claimed.

## M9-S6-UX-R18: visible note corrected, copied caption remains stale

R4 replaces the Only-step sentence in `view$transformation_note`. The sentence already copied into `view$caption` still says “Teal: after this step” when Show groups is on. The plot alt description includes that caption. Transform both fields consistently and cover the derived-variable “Grey: source · Teal: target” form. The Off mode must retain its correct single-color description.

Evidence: `r3-boundary-probe.R/.log`, `r3-legacy-settings-probe.R/.log`, and `r4-caption-probe.R/.log`. No implementation files were edited by the reviewer.

## M9-FINAL-R04: the first-step incoming-group description omits the explicit initial definition

**Open; visible description defect.** R4 browser `02-prepare-link` and `03-saved-preview13` say “Source grouping is retained until a Group observations step is saved” on a fresh production record whose initial semantic definition already executes Participant + local date. The independent R probe confirms that the executor has that definition while `preparation_recipe_context()` for the empty prefix exposes `grouping = NULL`.

Expose the explicit initial definition in the incoming prefix context so grouping-aware descriptions match execution before the first Group step. Retain NULL and the legacy explanation where no semantic definition exists. Check the first editor, a later editor, explicit pooling and the legacy case. This finding does not allege wrong group computation.

Evidence: `r4-prefix-probe.R/.log` and `browser-r4/02-prepare-link.*`, `03-saved-preview13.*`.

The R4 clean navigation path now passes M9-FINAL-R02's first-use reproduction. Visible Group and Dashboard retain Participant + local date before main Apply, then both report Local date afterward; Group counts change from19 to13 while27,360rows are retained. The dirty-return leg remains under review.
