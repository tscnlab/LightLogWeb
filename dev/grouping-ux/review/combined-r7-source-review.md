# Combined R7: independent source and R review

Status: acceptance is blocked by M9-S6-UX-R13 search behavior and M9-S6-UX-R15 factor metadata overrides. The other bounded source/R checks pass. This is a prototype checkpoint, with production integration still pending.

Exact candidate: `m9-s6-combined-r7-7650abe0e367`, frozen at `/private/tmp/llw-m9-s6-combined-r7-vbiif82a/source`, port 7525. Independent verification found 189 indexed files and zero mismatches. The index SHA256 is `7650abe0e3675d2bc97f1bf02219f7e7e7ba4c2e72cc04269fe092610db6907c`; see `combined-r7-independent-source-audit.json`.

## Column-operation findings

M9-S6-UX-R09 through R14 were independently reproduced before correction. All six source/R corrections pass on this exact frozen candidate:

- Empty and wholly unmatched metadata attachment retain typed values and row count.
- The `.identity` output name no longer collides with an internal join key.
- A semantic Set releases protection of the former raw grouping column.
- Missing or unresolved source identities cannot select a nested metadata leaf by a reused recording identifier. The expected ambiguity error in the probe log is a successful rejection.
- Full metadata search text remains separate from the bounded visible label. Native server-side Selectize accepts both the structured catalog and an empty catalog. Actual typing/search is still a browser check.
- A generated numeric name containing spaces appears in the prefix catalog and can feed a later Calibrate step. A photoperiod prefix containing spaces retains its generated state schema.

An independent effective/source probe used the existing M7 overlay API in memory. P1's original sex remained `female`, while the effective attached value became `intersex`; P2 remained `male`. Immutable source metadata was unchanged. This establishes actual layer divergence, which the unedited browser fixture cannot show because it has no override.

Both sides of the existing historical midnight transition fixture also built the new membership strip successfully with valid Local hour observations. No additional boundary engine was introduced or requested.

## Cache correctness and performance

Independent comparisons found identical cached and fresh results for participant changes. Focus, comparison, recipe and metadata changes invalidated the cache and also produced results identical to fresh computation. The source review retained the existing stale-result rejection and session-local ownership.

The exact frozen backend was remeasured on the same serialized offline IZTECH input used for the R6 investigation: 27,360 rows, three participants, one saved Participant plus 06:00 Recording day step. Five warm runs used the existing R library, with garbage collection outside each timed interval and no concurrent regression R workload during the measured intervals.

| Synchronous worker path | Median | Range |
|---|---:|---:|
| Fresh comparison | 1.957 s | 1.955–1.959 s |
| Cached comparison | 0.125 s | 0.125–0.128 s |

The cache occupied 22,618,472 bytes, or 21.57 MiB. Cached and fresh full views were identical for all three participant selections and for a different day. These figures measure the R worker; queueing, browser transport and rendering are outside the timing. A settled live participant/day change remains required before closing M9-S6-UX-R08 for the visible journey.

## Evidence boundary

The scripts and raw outputs are in `combined-r7-independent/`. Runtime: R 4.6.1, Shiny 1.15.0, ggplot2 4.0.3, dplyr 1.2.1, lubridate 1.9.5, LightLogR 0.10.3, jsonlite 2.0.0 and glcdp 1.1.0. Commands use the existing project library through `R_LIBS_USER` and `Rscript --vanilla`. Analytical checks were run in R. The reviewer edited only temporary probe files and review records.

Direct reviewer browser control was retried for this candidate. `cua.getState()` returned no apps or browsers, and opening an IAB tab returned `Browser is not available: iab`. Browser acceptance therefore uses the established reviewer-directed, operator-assisted method: the independent reviewer specifies journeys, the programmer supplies unedited visible evidence from a dedicated tab, and the reviewer judges the result. Source/probe results and programmer tests do not substitute for those visible journeys.

## Browser finding update

R13 remains open on R7. In `combined-r7-browser/06-search-reset.jpg` and its full visible tree, attempted field search leaves an empty active query and all options visible. The operator recorded both a filled query and sequential typing resetting immediately. The selected Sex item remains in the single-select control. The underlying full search index is correct, but ordinary search is not usable in this state. The browser cause is still under investigation; a native-control or reactive-update diagnosis is not established by the screenshot alone.

The unaffected early journey is evidenced: temperature is selected for dropping, required-column reasons are visible, and one saved photoperiod step shows two matched location identities and 96 retained rows with generated outputs. This does not close the remaining search, combined Apply, recovery or group-preview journeys.

## R15: a valid effective override becomes missing for factor metadata

An adjacent typed-metadata probe on exact R7 changes the source `participant_sex` column to a factor with levels `female` and `male`, then uses the existing M7 API to apply a valid P1 override to `intersex`. The new adapter assigns that value directly into the source factor. R warns `invalid factor level, NA generated`; the Effective attachment then returns NA for P1 instead of `intersex`. The Original source layer retains `female`.

This is a blocking value-integrity issue in `preparation_metadata_context()`, not a browser or join-count failure. The correction must retain the effective override, the source layer and the source factor's unused levels. Extending the effective factor's levels preserves the intended Categories behavior better than silently changing the column to character. Evidence: `combined-r7-independent/factor-overlay.R` and `factor-overlay-output.txt`. No fixture or implementation file was modified by the reviewer.
