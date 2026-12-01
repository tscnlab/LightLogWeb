# Milestone 9 Slice 4: contract review

2026-11-25. Independent reviewer: `/root/m9_vision_review`.

Scope: read-only design review of `dev/milestone-9-temporal-grouping.md`, against the accepted six-slice map and protected Slice 2/3 contracts. No implementation or runtime acceptance was performed. Slice 3 R4 and its owner session remain protected. This review does not authorize a later slice.

The proposed scope is coherent: one explicit calendar, elapsed-minute intervals, explicit clock anchors, retained inside/outside window rows, one explicit solar location, physical solar periods, and the existing Prepare/plot Apply boundaries. The two initial policy gaps were resolved in the contract revision reviewed on 2026-11-25. No blocking design concern remains.

## Initial design findings, now closed by contract revision

**M9-S4-R01: midnight resolution is unspecified for Time interval.**

Time interval anchors at each local midnight and clips at the next midnight, but the rejection policy for ambiguous/nonexistent boundaries currently names only Recording day and Clock window. Specify the policy for both required midnight boundaries. Either a defined civil-day boundary resolution or an explicit, actionable rejection can be reviewed; silent library defaults cannot establish the intended policy. Preserve the legacy Local hour definition separately. Include a midnight-transition fixture in addition to ordinary 23/25-hour and fractional-shift fixtures. This is a contract gap, not an observed app defect.

**M9-S4-R02: consecutive identity and Unknown-span numbering are incomplete.**

Specify the actual participant/recording identity fields and precedence, including combined recordings from the same participant and source qualification where needed. Then state how Unknown polar/no-transition dates are keyed and how numbering behaves when valid solar periods resume. A physical-period count cannot silently invent two transitions per Unknown date. The policy must distinguish unavailable periods from missing observations of known periods and must not merge separate recordings or unknown dates into a purported physical period. An explicit unavailable/restart policy is acceptable if visible and serialized. This is a contract gap, not an observed app defect.

## Clarifications to include while implementing

- Define the date assigned to the outside segment of a recurring Clock window. A canonical occurrence such as inside `[start_d, end_d)` followed by outside `[end_d, start_(d+1))` is unambiguous, including rows before the first observed start. Any chosen alternative should be stated. Validate boundaries needed for the assigned occurrence, including adjacent dates.
- State whether custom plot temporal settings are copied when entering custom mode or remain linked to later main settings. The protected single-Apply contract requires explicit treatment: a saved main edit must not accidentally publish unapplied plot choices. Store the effective settings and dependencies in each applied reference, and retain per-dataset drafts.
- Evaluate solar boundaries on enough adjacent dates to define the actual night containing a timestamp. Do not assume that a common analysis calendar and an arbitrary explicit location always place both events within the row's civil date. Handle incomplete or unordered returned boundaries as unavailable rather than inferring a state. Test exact dawn/dusk equality and a location whose solar night crosses the chosen calendar boundary.
- Explain in visible controls that 1,440 elapsed minutes is not a calendar-day key: clipping and a longer civil day can produce a residual interval. Recording day remains the calendar-anchor choice.

The public [LightLogR photoperiod reference](https://tscnlab.github.io/LightLogR/reference/photoperiod.html) confirms a single latitude/longitude pair, an explicit timezone, and positive solar depression below the horizon. The online page currently identifies version 0.10.6; it is design guidance, not proof of the installed 0.10.3 behavior. The frozen review must retain exact installed-version public-call evidence.

## Re-review disposition, 2026-11-25

**M9-S4-R01: closed at the design level.** Time interval now explicitly rejects ambiguous or nonexistent midnight boundaries, including the next midnight, with guidance to choose another analysis calendar. The existing Local hour key is explicitly preserved. Frozen R checks and visible recovery still need to prove this policy.

**M9-S4-R02: closed at the design level.** The contract now specifies Id plus the available source-dataset and file-group identity, falling back from file-group to file.name. Required identity values must be known. Unknown solar dates have dated, identity-qualified keys and no ordinal; numbering restarts after an Unknown span. Adjacent and intervening calendar days are assessed, so missing observations cannot hide such a span. Defined but unobserved periods continue to leave ordinal gaps. The ten-year span bound makes the intended evaluation domain explicit.

The outside-window date assignment is now explicit. Custom plot mode copies applied main settings and retains them through later main changes, while Follow main tracks the applied main settings. These choices preserve the single plot Apply boundary. The remaining solar-boundary and interval-explanation notes above are implementation acceptance checks, not unresolved design decisions. In particular, restarted numbering should visibly retain its dated context and recording identity rather than exposing an ambiguous bare ordinal.

**Design review complete.** No implementation or browser acceptance is claimed. No numerical results were calculated and no source files were changed. Await a frozen candidate, its exact identity and separate R/browser evidence before runtime review.
