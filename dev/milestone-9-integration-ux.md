# Milestone 9 Slice 6: grouping controls and preview clarity

Closed, 2026-12-01: the owner accepted the final Slice 6 prototype and authorized
milestone closeout, shutdown, commit and push. Final production candidate
`m9-final-r7-7ebb4ad619f9` integrates the accepted modules and closes the remaining
Only-step color wording. All milestone servers are stopped. Exact verification
scope and independent review are in `grouping-ux/review/final-integration/`.
The checkpoint narratives below are historical.

Owner feedback, 2026-11-26, after reviewing Slice 4 build
`m9-s4-r5-62443de9ecef`: functionality works, but adding keys reveals options
whose ownership is unclear. The owner requested settings and information beside
each key, pictogram explanations, and a preview that makes grouping changes
visible without an expanding legend. They explicitly permitted deferral to the
appropriate slice.

These are required Slice 6 integration acceptance criteria. They are not
implemented in the accepted Slice 4 showcase. The grouping display described
here belongs to Prepare's preview, before Milestone 9 closes. General plot and
metric engines retain their separate milestones. The owner subsequently
authorized Slice 5 on 2026-11-26. On 2026-11-30 the owner accepted Slice 5 with a Recording cleanup and authorized Slice 6. The owner emphasized that its user journey must connect the existing functionality through intuitive, targeted options and a visually pleasing layout. The first editor/help prototype is now active; the preview remains the next checkpoint.

## Key controls and option ownership

Each grouping-key row retains the existing grip and trash button. Add a gear
beside the trash button for configurable keys, and an information button for
every key. Settings open an explicitly named editor attached to that key. A
parameter-free key should not open an empty settings dialog.

Keep a short summary on the row, such as “Recording day · starts 06:00” or
“Time interval · 30 minutes”, so the important settings remain visible when the
editor is closed. Adding a key must not produce an unrelated block of options
elsewhere in the form. New required settings should be evident at that key.

Options that are shared by the whole grouping, including its calendar timezone,
must be identified as shared. Both solar keys currently share the same location
and depression settings. Their editors should refer to that common configuration
and identify which keys a change affects. Do not silently turn shared parameters
into independent per-key values as part of this presentation change.

Opening or closing settings is not Save or Apply. Edits remain in the existing
Prepare draft, Save updates its preview, and Apply publishes that saved recipe.
Validation identifies the relevant key and setting; it cannot be hidden inside
a closed editor with no visible indication.

## Information and pictograms

The information button explains what that key keeps separate, what it combines,
and the meaning of its consequential settings and boundaries. Include a small
pictogram alongside plain language, for example a time strip split into hourly
blocks, a day boundary shifted to 06:00, or a night spanning midnight. Make
start-inclusive/end-exclusive boundaries and retained Outside/Unknown groups
clear where relevant.

Use a consistent, simple diagram style. Pictograms supplement readable text
and have accessible descriptions. Gear, information and delete controls have
distinct accessible names, visible keyboard focus, and reliable focus return.
No result or grouping meaning depends on recognizing an icon or a colour alone.

## Grouping in the Prepare preview

Add a clearly named “Show groups” option. Turn it on when the user changes the
grouping definition, including adding/removing keys, changing settings, or
changing recipe steps that affect the evaluated grouping. A user can turn it
off again; unrelated edits must not continually override that choice.

The display must use group membership from the data and recipe represented by
the preview, and clearly identify that stage. Unsaved edits may enable the
option immediately, but the existing saved preview must remain labelled as
pending an update until Save produces a valid result. Display changes never
silently save or apply the recipe, change plot defaults, or alter observations.
Key reordering that changes nesting without changing membership must not invent
new group boundaries.

The preview must make a before/after grouping comparison understandable even
when measurement values and row counts are identical. Label the compared
grouping definitions and keep the shown observation/time extent aligned. In a
multi-step recipe, distinguish the selected step's grouping from the final
recipe grouping; never imply that an intermediate grouping is the final result.
The precise comparison layout will be settled in the Slice 6 prototype.

For a few groups, use a small clear palette with labels or boundary markers.
For many groups, keep legend and detail space bounded. Prototype boundary
markers and alternating bands for adjacent time segments, plus a group-focus
control that highlights all observations belonging to one group, including
disconnected segments. Bands or reused colours are adjacency cues, not unique
group identifiers. Exact group identity must remain available through labels
and a keyboard-accessible detail/selection path.

Use observation markers or an aligned membership strip when groups interleave
or overlap in time; a full-width time band must not claim that different
participants at the same instant belong to one group. At overview scale show
group density or a clearly labelled summary and let the user narrow the range.
Do not promise hundreds of individually distinguishable colours or draw false
boundaries after sampling. Group counts derive from the full evaluated data;
any sampled display identifies its scope.

Align the preview plot's unit labels with the source or preview subset and
recipe stage actually represented. Slice 5 review finding M9-S5-R05 showed a
resolved numeric-bin unit of `lx` alongside a plot label of “unit not specified”
or “varies by retained source” after source filtering. The bin calculation uses
the resolved unit context correctly; the plot labels need the same stage-aware
context during Slice 6 integration. Keep source and transformed-preview units
explicit when they differ.

## Implementation order and acceptance

1. Slice 5 adds the remaining key semantics using a common key descriptor for
   its label, options, option scope, summary and help content. It should not
   add further disconnected global option panels. The gear/help layout itself
   remains required Slice 6 work.
2. Start Slice 6 with a focused editor/help prototype covering a parameter-free
   key, multiple temporal keys, shared solar options and a Slice 5 key. Review
   the visual direction before broad integration checks.
3. Add the grouping preview, then integrate the accepted controls into the app.
   Retain the existing recipe and separate plot-default Apply boundaries.
4. Independently review each owner handoff. Final Slice 6 acceptance includes
   clear option ownership, keyboard and narrow-layout use, validation/recovery,
   draft/saved/applied distinctions, dataset return, and grouping-only changes
   with unchanged measurement values.
5. Check previews with one/few/many groups, repeated and interleaved categories,
   multiple participants, overnight windows, repeated DST hours, Unknown values,
   empty results and multiple regrouping steps. Use R to verify displayed
   membership/counts against the evaluated recipe. Legends and controls must
   remain usable as group counts grow.

Use existing Shiny/bslib components and the established sortable solution.
Choose the smallest plotting change that supports the accepted design. This
record does not authorize a new dependency or bespoke browser JavaScript.


## First editor/help checkpoint, 2026-11-30

Frozen `m9-s6-editor-r2-84638317f5f9` is independently accepted for owner design
direction, with no open checkpoint blockers. `dev/grouping-ux/handoff.json`
records the exact source and restart command; `review/r2-report.md` there records
the review. Key-local persistent settings dialogs reuse the existing Prepare
inputs. The installed Bootstrap data API handles focus and dismissal; bslib
supplies illustrated help popovers. No dependency or bespoke JavaScript added.

The owner reviews the connected editor journey before the grouping-preview
checkpoint. This acceptance is not final Slice 6 acceptance. Show groups,
M9-S5-R05 and production integration retain the requirements above.


## Grouping journey checkpoint, 2026-12-01

The owner requested Remove / Set / Add segments, a folded summary except after
grouping edits, visible grouping changes in both plot layouts and a simple
hierarchy graphic. They also requested action strips on each recipe step,
including draggable category icons, gears, arrows, trash and enabled checkboxes.
The separate selected-step toolbar and visible radio dots are removed.

The new prototype implements these requests with exact before/after membership,
a compact density fallback, searchable identities and stage-specific unit labels.
Independent review precedes the owner handoff. Final production integration and
full package gates follow acceptance of this checkpoint's visual direction.

During this checkpoint the owner refined the recipe strip: only a selected step
shows its gear, arrows and trash control. Every step retains an enabled checkbox
and its draggable category icon. The separate recipe grip is removed. Grouping-key
grips remain unchanged. The provisional R6 handoff isolates this sidebar direction;
broader grouping-preview acceptance, settled publication checks and production
integration remain pending. The exact candidate and independent disposition are
recorded in `grouping-ux/handoff.json`.


## Expanded checkpoint R9, 2026-12-01

The owner brought Choose variables, Add photoperiod and Add metadata into the
current Slice6 checkpoint. These operations are now available in the existing
Prepare workflow. The comparison strip uses Before/After rows, and participant
and date views reuse a bounded saved comparison. Independent review accepted
`m9-s6-combined-r9-aefd7e1294a5` for the owner check with no blocking findings.
The exact source, restart command and fresh URL are in `grouping-ux/handoff.json`.

The review used independent R/source checks and reviewer-directed browser
evidence collected by the programmer because the reviewer lacked browser
access. The report is `grouping-ux/review/combined-r9-report.md`. R17 (internal
group columns in Preview sample) and R18 (Only-step color wording) remain
nonblocking integration polish. This acceptance does not close Slice6 or
replace the owner's final check of the expanded journey.


## Preview and metadata refinement R13, 2026-12-01

The six owner comments on R9 are implemented in
`m9-s6-feedback-r13-75585158e4f9`, frozen on port 7532. The preview pills have no
bottom divider, and the Before/After strip precedes its Source/After cards.
Participant/day changes retain the controls, whole-recipe totals and previous
plot during the update. The latest selection wins even during another update.

Source/prepared and per-step variable counts now complement row summaries. The
whole-recipe impact includes added and removed variable names. Metadata output
names start with the selected raw field name and preserve custom or saved names.
The initial example is the existing Milestone 7 IZTECH metadata excerpt, with
matched participant, device and location fields.

Independent review accepted R13 for owner final check with no blocking findings.
The report and source audit are in `grouping-ux/review/feedback-r13-report.md`
and `feedback-r13-source-audit.json`; `grouping-ux/handoff.json` records the exact
restart command and fresh owner entry. The review combines independent R/source
checks with reviewer-directed operator-assisted browser evidence. R17, R19 and
R20 are closed. R18 remains nonblocking integration wording work. The previous
R9 owner session remains intact, and Slice 6 remains open pending owner approval,
production integration and final gates.


## Compact step actions R14, 2026-12-01

The owner noted that a vertical action strip made short, wide recipe cards too
tall. Frozen `m9-s6-sidebar-r14-92dbe40ac94d` on port 7533 changes only scoped CSS:
selected cards use two action columns when the recipe container is at least
28rem wide. Category/gear, earlier/later and trash/enabled form three rows.
Narrow rails remain one column; unselected cards keep category and enabled state.
The width threshold is a responsive proxy, not a measured 50% height condition.

Independent review accepted the refinement with no new blockers after short and
wrapped cards, selected/unselected state, native keyboard/Space, icon dragging,
arrow recovery and narrow/desktop layouts. R13's behavior checks carry forward.
The report is `grouping-ux/review/sidebar-r14-report.md`. The fresh owner entry
and launch identity are in `grouping-ux/handoff.json`. R18 remains nonblocking,
and Slice 6 stays open. Prior owner sessions are preserved.

## Metadata field naming R16, 2026-12-01

The owner corrected the naming contract: choosing a different metadata field
must also change the new variable name. Frozen `m9-s6-metadata-r16-71e54fb051a2`
on port 7535 resets the name to the selected raw field, including after saving
another metadata step. Saved custom names remain intact on reopen, layer changes
and clearing/reselecting the same field. This replaces the earlier R19 requirement
to preserve a name across different field selections.

The Apply smoke check exposed R21, a stale prepared-variable count in the dataset
header. Apply now refreshes that count from the committed comparison. Preview
edits retain the committed count until Apply; the original source count is fixed.
The focused module/feedback gate passes 40 assertions. Native checks cover the
reported country-to-participant_sex flow, increases and decreases on Apply, and
dataset return. The independent report is `grouping-ux/review/metadata-r16-report.md`.
The exact frozen build and fresh owner entry are in `grouping-ux/handoff.json`.
R14's owner session remains intact. R18 remains a nonblocking integration follow-up;
Slice 6 is still open pending owner acceptance and final integration gates.
