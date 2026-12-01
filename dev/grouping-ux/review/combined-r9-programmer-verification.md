# Combined Slice 6 candidate R9

Candidate: `m9-s6-combined-r9-aefd7e1294a5`, 189 indexed files, port 7527.
Source: `/private/tmp/llw-m9-s6-combined-r9-9e8udnnq/source`.
The source index SHA256 is
`aefd7e1294a59b7eebd0a3bc7c392dd34c4be7bb673dae4c80b2cdd4b2cf4c33`.

The user brought Choose variables, Add photoperiod and Add metadata into the
current checkpoint. They use the existing saved-recipe and Apply boundaries.
The preview worker now retains one bounded comparison snapshot per session;
day and participant changes slice it rather than reconstruct all memberships.
Show groups spacing and the two-row comparison strip are also included.

## Focused verification

- 61 column-operation assertions passed, including original/effective metadata,
  factor overrides and unused levels, qualified identities, protected columns,
  photoperiod output protection, and the three-step module lifecycle.
- 87 group-preview assertions passed, including overlapping membership, dense
  groups, comparison scope, and selection invalidation before browser messages
  acknowledge a different dataset or grouping definition.
- The adjacent Prepare integration, owner-review and module regression passed.
  A context-refresh race discovered during that run was fixed and rechecked.
- The 12 previously socket-skipped real-worker tests were run with authorized
  local sockets. All passed. Three cancellation warnings are expected from
  the cancellation test. No external service was involved.
- `git diff --check` passed. Full package checks remain for final integration.

Commands use the existing renv library and `Rscript --vanilla`, with
`pkgload::load_all()` and the focused `testthat::test_dir()` files. R 4.6.1,
Shiny 1.15.0, LightLogR 0.10.3, glcdp 1.1.0, dplyr 1.2.1 and ggplot2 4.0.3.
Raw logs are the adjacent `combined-r9-*-tests.log` files.

## Performance and browser evidence

The independent five-run R7 comparison, carried through unchanged worker code
to R9, measured medians of 1.957 seconds fresh and 0.125 seconds cached, with
identical full results for all three participants and another day. Its cached
snapshot was 21.57 MiB. These are worker timings, not browser timings.

The R7 live S002 date switch to 2025-01-12 changed both rendered image outputs
in 1.065 seconds, including CUA and DOM observation overhead. Participant timing
attempts were inconclusive because the identical-day strip can remain unchanged;
they are not used as latency claims. Participant correctness was independently
checked in R, and the selected browser state was recorded.

Raw browser evidence and action/geometry ledgers are in combined-r7-browser,
combined-r8-browser and combined-r9-browser. The independent reviewer directed
the journeys and judged the captures; the programmer operated CUA because the
reviewer had no browser connection. This is operator-assisted review, not a
claim of direct reviewer browser use.

R9 confirms the old G1 highlight clears on dataset change, native keyboard
search reaches G100, and a 320×800 CSS layout supports local name-collision
validation, keyboard recovery, Save and Apply. The rendered output retains 96
rows and the corrected cohort_review column. Show groups and the two-row strip
were also captured at that width. The viewport was restored afterward.

The pre-review R7 metadata search and factor issues were fixed in R8. R9 adds
the highlight scope correction. Unaffected earlier evidence is carried rather
than repeating the complete matrix after each small correction.

## Remaining scope

The independent final report determines checkpoint acceptance. Owner direction,
production integration and final Slice 6 closure remain pending. R17 (internal
group columns in Preview sample) and R18 (Only-step teal wording when groups
are colored) are retained as nonblocking integration polish. Older owner
showcase sessions have been preserved.
