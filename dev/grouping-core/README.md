# Core grouping showcase

Milestone 9 Slice 2 implements computed grouping and a retained standalone module
showcase. The contract and slice boundaries are in
`../milestone-9-core-grouping.md`. Slice 1's accepted vision remains unchanged.

Launch from the repository root with the existing project R library:

```sh
RENV_CONFIG_SANDBOX_ENABLED=FALSE Rscript dev/milestone-9-core-grouping-app.R 7492 m9-s2-working
```

Run R verification with:

```sh
Rscript --vanilla dev/grouping-core/verify.R
```

Use the renv library through `R_LIBS_USER` when running `--vanilla` outside an
activated project. No package installation or lockfile change is required.

The showcase uses complete offline IZTECH recordings, an empty prepared subset
and a labelled synthetic boundary fixture. It derives results from the actual
prepared rows on demand. No Slice 1 recorded-preview bundle is loaded.

Slice 2 is accepted and closed, with the owner's Apply correction completed
on 2026-11-24. Final build: `m9-s2-r5-09964fa354db`, 153-file source index SHA256
`09964fa354dbdf17f5bd47fc582c6707a2c560267db62f8520957bf99c2f0170`.
Frozen source: `/private/tmp/llw-m9-s2-r5-4q44aa90/source`.
[Open the corrected showcase](http://127.0.0.1:7497/?session=owner-corrected-s2-r5).
Plot choices update a preview and take effect only through one Apply button.
There are no plot Undo or Restore controls. Prepare retains the corrected Apply
spacing. Independent review accepted the exact R5 build and adjacent state
transitions, with no new acceptance finding. All 132 focused R5 assertions pass;
the 298 related checks passed on R4 and were not repeated for this correction.
The report, source audit and verification log are in `review/`; `handoff.json`
records the runnable candidate. R4's immediate-apply interpretation is superseded;
its source and owner session remain unchanged. The owner authorized Slice 3.

The main application is not wired to this module yet. Ordered grouping and
coverage filtering are Slice 3; full app integration is Slice 6. Main-key
reordering uses pointer grips; all deletion buttons have explicit accessible
names and native keyboard activation. This retains the accepted Slice 1
direction and does not establish complete keyboard reordering support.
