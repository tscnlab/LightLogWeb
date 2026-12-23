# Milestone 12.5 · Workflow and stability

The normal LightLogWeb() launcher on dev includes the workflow accepted on
20 December 2026 in build `m125-s10-348ceadda7ff`. It brings measurement links,
coverage inspection, annotations, splitting, the Prepare flow and session status
into the app. Existing datasets retain their saved settings.

GLC uses the reviewed glcdp 1.3.0 release at
`5f8c9b4ee34b65cfc6a63f68ee6ff114390bbc9d`. Inspection allows searchable
metadata packages. Measurement imports require schema 4.0.0 or later and use
the public projection helper. The package source, lock and manifest agree.

## Verification on 23 December 2026

R 4.6.1, LightLogR 0.10.3, glcdp 1.3.0, dplyr 1.2.1 and Shiny 1.15.0.

- Built and installed the package, then ran `R CMD check --no-manual`.
  Status OK with 10,264 test expectations passed, two warnings and 22 skips.
- Reran the ten suites below with local fixtures and loopback workers.
  All 2,130 expectations passed with no skips. The four warnings came from
  intentional task failure and cancellation tests.
- Strict rsconnect resolution matched 177 package versions and the manifest
  matched 532 file checksums. Existing local development inputs remain local.

Run the additional suites from the checkout with the synthetic ActLumus,
4789 and IZTECH fixtures available.

```r
testthat::test_local(filter = paste0(
  "^(example-library|raw-import-quality|glc-preview|long-task|",
  "raw-import-contract|preparation-derived|preparation-values|",
  "preparation-variability|prepare-module|prepare-performance)$"
))
```
