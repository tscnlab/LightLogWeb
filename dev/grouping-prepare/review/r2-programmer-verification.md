# Slice 3 programmer verification

Candidate: `m9-s3-r2-8f2e41f80549`, frozen at
`/private/tmp/llw-m9-s3-r2-1jmqq_ul/source`, 2026-11-24.
The source index covers 161 files and has SHA256
`8f2e41f8054977c05d522cbccfb060def03ae1bb8340bd0ea179080bbd07c213`.
The working implementation matches every indexed file. `git diff --check` passes.

## R checks

Run from the frozen source:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/grouping-prepare/verify.R
```

The grouping, preparation, Prepare module/flow and session-model suites report
2,685 assertions, zero failed assertions, zero errors and zero skips. The
worker-cancellation test emits three expected operation-cancelled warnings.
The constructor smoke check and four fixture evaluations also pass. The complete
output and environment versions are in `r2-verification.log`.

R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, lubridate 1.9.5, Shiny 1.14.0,
bslib 0.11.0, sortable 0.6.0 and testthat 3.3.2 were used. Scientific calculations
and counterexamples were evaluated in R. The fixture input is
`dev/fixtures/melidos-iztech-light-glasses-1minute.rds`, SHA256
`939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`.
No dependencies or lockfiles were changed. Full R CMD check was not run.

## Review method and evidence limits

An independent reviewer selected browser journeys and inspected operator-produced
screenshots, accessibility and DOM snapshots, action ledgers and console output.
This is operator-assisted review, not a claim that a second browser process
independently performed the interactions. The reviewer separately audited source
integrity and ran R counterexamples. The final verdict is recorded in the
independent report, not this programmer note.

Raw browser evidence is under `/private/tmp/llw-m9-s3-r2-1jmqq_ul/browser`.
Captures record actual viewport dimensions. The main laptop pass uses CSS
1366 by 768. Initial dependency output included five bootstrap-datepicker locale
alias deprecation warnings and no browser errors.

One rapid automated `.fill()` followed by a Playwright click saved the prior
numeric value while the new value remained an unsaved form edit (capture 19).
The artifact is retained. Native typing and a native click on the first Add
successfully saved 94% in a fresh session, with the numeric field still focused
and no manual Tab or extra Save (27–30). No source workaround was added for the
automation sequence. Other transient selector waits timed out despite their
own diagnostics showing a visible match; settled captures were obtained without
repeating Save or Apply.

On a dataset return with unsaved form edits, Prepare hides its preview and keeps
Apply unavailable. Capture 24 proves retention of the saved recipe keys and
unsaved form; it does not display a 13-group preview. That count was verified in
09–10 before the unsaved deletion. Group and Visualize show only their applied
state, as verified in 25–26.

A zero-row preview cannot be applied under the existing Prepare policy. Capture
22 records that disabled control and explanatory message; 23 records ordinary
Undo recipe-edit recovery. The applied nonempty record remains unchanged.

Two later ledger corrections preserve the distinction between attempted and
observed actions. Capture 44's initial metadata predicted 'no stepadded' for a
zero-interval Add attempt. The settled DOM instead showed that the prior valid
60-second step was added, with zero still an unsaved form edit. Capture 45 then
used a native Save on that settled invalid edit and displayed 'Declare a sampling
interval greater than zero and at most 3600 seconds.' No invalid interval was
committed. Captures 46–48 show native correction to 60 and keyboard Save of the
existing step, followed by a settled 7-of-7 passing-group preview with 10,080 rows.
This is validation and recovery of an existing step, not a successful first
invalid-Add test. The same automated input-delivery limitation seen in 19 applies.

The adjacent measurement check created `MEDI_review = MEDI * 2 + 0` on the S001
fixture. Group coverage selected `MEDI_review` by default and evaluated 50%
coverage using 60-second intervals. The created variable and coverage were only
saved for review, not applied to the original fixture.
