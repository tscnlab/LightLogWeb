# Milestone 9 Slice 3: independent design and R review

Date: 2026-11-24. Reviewer: `/root/m9_vision_review`.

**Bounded design recheck passes.** Three issues were raised and corrected during this pass. Their R reproductions now pass or reject the unsupported case with the intended explanation. This is a read-only review of the working design, not frozen-build or browser acceptance. No app source was changed by the reviewer.

## Scope and policy

The review covered `dev/milestone-9-prepare-grouping.md`, `R/preparation-grouping.R`, integration in `R/preparation.R`, and the directly related grouping/context/time helpers and new regression cases. Scientific checks used R and synthetic inputs defined in the temporary scripts. No real measurements were changed or transferred.

The stated duration policy is coherent within its boundary: intended support comes from whole original participant-calendar dates; finite readings contribute their declared forward interval clipped to the hour; overlaps are unioned per person; pooling sums participant-time; earlier exclusions do not shrink intended support. The policy does not claim observed-span duration, automatic epoch inference or a general intended-window engine. Unknown identities/timestamps, fractional-hour clock-change dates, prior aggregation/retiming and added dates outside original support have explicit limits. These limits must remain visible in the frozen flow.

## Findings and disposition

### M9-S3-R01: later steps changed earlier grouping and retained rows

Importance: blocking order correctness before freeze. Initially, the executor searched the entire recipe for any grouping/coverage operation and materialized Participant plus Local date before step 1. With one participant across two dates and an earlier first-hour filter scoped to current groups, the prefix retained source row 1; appending a later Group by Participant retained rows 1 and 3; disabling the later step returned row 1.

The correction makes initial grouping an explicit record/context setting and executes later changes only at their position. Independent recheck now retains row 1 in all three legacy cases, and rows 1 and 3 in all three explicit daily-initial cases.

An adjacent legacy path initially still let Group coverage silently reset existing Participant groups to daily groups. A 25-hour source over two dates then retained only 24 rows instead of all 25 passing the participant-level 50% threshold. The final guard now requires an explicit initial semantic grouping or an earlier enabled Group operation. Independent checks confirm the unsupported legacy path and disabled Group path reject clearly; explicit Set Participant then coverage retains all 25 rows against 172,800 intended seconds and 90,000 observed seconds.

**Status: resolved in the bounded R recheck.** Protect prefix invariance, enabled/disabled order and the legacy guard in the frozen suite.

### M9-S3-R02: valid midnight DST changes failed during date parsing

Importance: correctness/availability defect within promised whole-hour support. Fully observed 23-hour dates in Santiago (2026-09-06), São Paulo (2018-11-04) and Havana (2026-03-08) initially failed with a raw date-parsing error. Berlin's ordinary spring case passed.

The corrected boundary construction handles skipped midnight and chooses the first repeated midnight. Independent UTC-grid references now agree with reported support for all three spring cases and Berlin spring/fall. Genuine Havana repeated midnights on 2024-11-03 and 2025-11-02 each yield 1,500 calendar minutes, 90,000 intended and observed seconds, and 25 passing groups with distinct `00:00 -0400` and `00:00 -0500` keys.

The project's R Olson database is 2026f. Havana 2026-11-01 is a 24-hour case in this environment, so it was unsuitable as a repeated-midnight regression. The programmer changed that regression to the independently verified 2025 date.

**Status: resolved in the bounded R recheck.** Fractional-hour support remains explicitly outside this adapter.

### M9-S3-R03: gap-added dates produced the wrong ordering explanation

Importance: bounded policy/diagnostic defect. Set Participant → Gaps at 60 seconds → Group coverage, with original rows on January 1 and 3 only, creates implicit rows on January 2. Coverage rejects those rows because that date has no original intended support, but the initial message blamed aggregation or retimed instants.

The contract now explicitly rejects this expansion without enlarging the denominator. The rechecked error names possible rows added by Gaps and advises moving coverage before Gaps, aggregation or timestamp reinterpretation. It states that new dates do not extend the denominator.

**Status: R-level policy and diagnostic resolved.** Visible validation/recovery remains part of the frozen browser pass; no hidden error object is treated as a UX pass.

## Evidence and reproducibility

All artifacts are in `/private/tmp/llw-m9-s3-design-review`:

- `initial-audit.R`, `initial-audit-output.txt`, `initial-provenance.rds`: original counterexamples.
- `first-recheck.R`, `recheck-output.txt`, `recheck-provenance.rds`: first corrections and the remaining legacy case.
- `audit.R`, `final-recheck-output.txt`, `final-recheck-provenance.rds`: final bounded recheck.
- `repeated-midnight.R`, `repeated-midnight-output.txt`: independent midnight-fold reference.

Command, from the project root:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla /private/tmp/llw-m9-s3-design-review/audit.R
```

Environment: R 4.6.1, dplyr 1.2.1, lubridate 1.9.5, LightLogR 0.10.3, pkgload 1.5.3 and digest 0.6.39. Each run records source hashes; the relevant files were unchanged during each completed run. The working design changed between runs. The logs do not assert an immutable release candidate. No full suite or browser journey was run by this review.

## Next gate

Await the identified frozen Slice 3 candidate and exact programmer checks. The browser review will cover actual Prepare Save/preview/Apply/Undo, the hourly inclusive-50% example, reordering and repeated coverage without denominator reset, current-group form defaults, set/add/remove and optional keys, downstream applied context, dataset/draft retention, keyboard basics and proportional responsive/error recovery. The reported Edit → Add key-list fix has not yet been independently reviewed.

Slice 3 implementation is owner-authorized. This design verdict does not accept its runtime or authorize Slice 4 or production integration.
