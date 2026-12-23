# Milestone 13 · Projects and exports

The normal `LightLogWeb()` launcher on `dev` includes the ten accepted
slices through `m13-s10-1421008f323c`. **Save & export** works with the
selected dataset, applied recipe and last calculated metric settings.
Renaming a download also sets the names of the exported R objects.
The session dataset keeps its name.

## What travels with an analysis

- **Project** saves readings, applied steps, metadata and settings in a
  `.llwproj` file. Review the file, open it as a new copy and recalculate
  the metrics. The file is unencrypted and limited to 128 MiB.
- **R & Quarto** exports either or both editable sources. Extract the ZIP
  and use that directory for `source("analysis.R")` or
  `quarto render analysis.qmd`. For uploaded loggers, put the originals in
  `raw/` using the filenames listed there. For registry imports, choose
  between including the selected files and fetching them with glcdp from
  the saved revision. The original GLC metadata and LightLogWeb edits stay
  separate.
- **Report** renders selected sections in HTML, Word or PDF when the
  required tools are available. Rendering runs in a separate process.
- **Data & plots** offers prepared data, metrics, summaries, metadata and
  a choice of plots, including a day profile for a participant and date.

New imports start grouped by participant. Choose additional grouping
variables explicitly in Prepare. Daily operations and daily metrics use
local dates for their own calculations. Gaps can span files and midnight
when the active groups allow it. Added timestamps retain the active group
values and leave measurements missing.

## Verification on 23 December 2026

Tested with R 4.6.1, LightLogR 0.10.3, glcdp 1.3.0, dplyr 1.2.1,
Shiny 1.15.0 and Quarto 1.9.37. The glcdp release remains pinned to
`5f8c9b4ee34b65cfc6a63f68ee6ff114390bbc9d`.

- Built the package with `R CMD build` and ran `R CMD check --no-manual`.
  The check finished with status OK. The tests reported 10,328 passes,
  zero failures, two warnings and 22 skips for local fixtures and worker
  sockets. The SHA-256 of the tested source archive was
  `4df9d0c097bf95c077338300106a38bb00e4496341abe1cca4fa884311294090`.
- Independent review in Chrome 159.0.8154.113 and then macOS WebKit
  22625.1.29.11.28 at 1207 × 1089 confirmed the filled **Add step and
  preview** action, editing a step, selecting a participant and date from
  the coverage plot, and returning keyboard focus after closing the dialog.
  The coverage indicator turned green when all 181 days met the 80% rule,
  even with 23 missing values. Raising the rule to 100% left 178 qualifying days.
- Reopened eight projects and recalculated the saved metrics. A truncated
  project was rejected. Checked both GLC file choices with cached copies
  of the six selected MeLiDos files and the 36 selected UK files.
- Ran R and Quarto separately against Shiny results for nine metric cases
  and twelve Summary and Visualize cases. Inputs included the LightLogR
  sample at 10 and 30 seconds, reordered and resampled inputs, a logger
  pair and the cohort grouped by study site and participant. Changing
  the threshold from 250 to 300 lx reproduced all 36 results and settings
  at both levels.
- Compared 69,120 prepared rows in CSV and RDS and 36 metric rows in CSV
  and XLSX. Checked metadata exports, HTML, Word and PDF report contents,
  and PNG, JPEG, PDF and SVG plots.
- Launched `app.R` from a clean copy of the staged files, using the locked
  library and no trial directories. Saved and reopened the LightLogR
  sample and ran both exported sources from a path containing spaces.
  The R output preserved timestamps, MEDI and participant grouping.
  Quarto produced a self-contained HTML file.
- Strict rsconnect resolution matched all 179 locked packages. The
  manifest covers 560 files, including the 28 additional runtime files.

Run the focused checks from the checkout with
`testthat::test_local(filter = "^(export|coverage-badge|visualize)$")`.
The visualization test checks that area and line plots join adjacent
readings at the expected interval and leave isolated readings as dots.
The ten [fixture and worker suites](milestone-12.5.md) passed 2,130
expectations with no skips. Four warnings came from deliberate failure
and cancellation cases. These suites overlap the package check.
