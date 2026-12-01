# Slice 5 R3 source closeout

2026-11-26. **Revision still required for the existing M9-S5-R03 guard.**

`m9-s5-r3-3d0f94115853` matches all177 indexed files. Its index SHA256 is `3d0f94115853c35f5f01fbdf6dbc10f52d43a49c7893721d67f3d8f8809f4cc9`. Only the qualified-file guard, its regression test, README owner checks, and the recorded Slice6 R05 follow-up differ from R2. See `source-audit.json`.

The ten independent unit probe cases in `unit-probes.R` pass on this exact source. They include the original explicit missing row-source counterexample, known source/file filtering, unresolved and unmatched identities, ordering rejection, derived prefix/final units, unchanged input record, and the legitimate absent-row-source/single-known-metadata-source exception.

A final direct check of that new exception remains unsafe. A supported metadata namespace with two file inventories (`f1` in lx and `f2` in W/m2), both having `source_dataset_id = NA`, passes the condition `length(unique(candidates$source_dataset_id)) == 1`. With no row-source column, retaining only f1 then excludes f2 and reports lx without conflict. The same record's source fallback is correctly NULL. Missing metadata identity is not proof of a known single source.

Reproduction and full output: `missing-metadata-id-probe.R` and `missing-metadata-id-probe-output.txt`. All inputs are declared synthetic, evaluated in R4.6.1 with the existing project library and `Rscript --vanilla`.

Require the single namespace and dataset identities used by the exception to be known, nonblank values. Preserve the legitimate one-known-source file-level unit resolution. This is the same R03 boundary, not an additional feature or a request for broader browser testing.

The completed R2 browser review has no blocking UX finding. Its unchanged-flow evidence can carry forward after the helper-only correction and exact source recheck. R05 remains explicitly assigned to Slice6 integration; the README fixture shorthand should use the exact dropdown label in the final owner checks.
