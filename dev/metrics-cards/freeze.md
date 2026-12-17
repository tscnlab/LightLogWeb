# Milestone 12 · Slice 1 card alternative

**Johannes chose this layout after independent review on 10 December 2026.** These notes describe the earlier card trial on port 7636. See [Slice 2](slice-2.md) for the current build and server log. The footer identifies `m12-cards-5af746ea2e20`. All 128 runtime inputs matched the snapshot at `/private/tmp/m12-cards-5af746ea2e20`. The shared checkout is `dev` at `fc05fb4df333ef46375057cb028217c6801490b5`. The two prototype directories are local additions. The previous [vision](../metrics-vision/freeze.md) and the accepted Summary implementation are unchanged.

The independent reviewer is `01a24fa6-8e86-7933-b4cc-cd0b201a762a` on the local host. The [review contract](../metrics-vision/review-contract.md) applies. The [design brief](README.md) covers the framework, scientific choices and owner decisions.

## Changes after independent review

The [independent review and retest](review.md) found two issues on `m12-cards-e09dfed625f2` and closed both on the revised build. No open findings remain. The scientific code, data and defaults are unchanged. Johannes can still decide on the initial selection, category layout, shared choices and the proposed median of minute ratios. He approved the move to Slice 2.

- **M12-UX-R05.** Stacked screens show completion and **View results** immediately below Calculate. After a draft edit, the shortcut says **View previous results**. On a 390 × 844 phone with three cards, and a 320 × 700 phone with seven, the programmer reached the shortcut in one Tab after Calculate. Enter focused Results, then Tab and Enter on **Back to cards** returned to Selected metrics.
- **M12-UX-R06.** The Level card asks for **Total time (h)** and the saved result states **Highest level for 13 h total**. Changing the draft to 6 h kept the previous 13 h heading until Calculate. The 24 h result explained 0 lx on full days and the partial days lacked the requested time.

The revised build passed the R checks again. Three cards took 0.247 s initially and 0.167 s on repeat. Eight configurations took 0.540 s. In the in-app browser, the 390 px route reported 0.25 and 0.16 s, about 0.45 and 0.35 s to visible completion. Seven cards took 0.53 s of calculation at 320 px. The 1365 × 768 comparison kept its side-by-side layout. No browser errors appeared.

## Working route

1. In Metrics, click **Calculate**. Compare the two thresholds, their bars and the 13 h target on a full day. Filter to IZTECH_S002 and check the half-days. Set the target to 6 h and check the previous answers stay labelled 13 h until **Calculate**.
2. Add another **Time above level**. In its **Settings**, choose photopic illuminance and give it a distinct name. Keep the shared measurement on melanopic EDI. Try **First or last time**, change which end to show and remove one card. Test a pooled card with all four people, then apply S002 only in **Prepare**. Check the per-card grouping and try the shared grouping. In Dashboard, apply 80% and recalculate.
3. At the original daily grouping add **Melanopic DER**. Clear one role, calculate and check the other cards. Restore that role, inspect S002 and open **One-minute MDER values**, the R examples and tidy details. Try the empty preparation, recover and repeat the calculation. The independent review also covers keyboard use, smaller screens and both themes.

**Limits.** The six cards in this alternative are live. They use the local excerpts only. The auxiliary channel is genuinely empty. The MDER sample has one suitable column per role. Its pre-aligned channels are the only paired case. No alignment of devices, fitted models or other spectral work is included. The context screens show a limited Prepare, Group and Dashboard route. Visualize and Summary are labelled previews. This example has no project persistence, report, acquisition, integration or deployment.

## Reproduce the checks

The source is [Didikoglu et al. (2025), IZTECH v1.0.1](https://doi.org/10.5281/zenodo.16568109), CC BY 4.0, [local fixture record](../fixtures/README.md#iztech-light-glasses-snapshot). The SHA-256 of `dev/fixtures/melidos-iztech-light-glasses-1minute.rds` is `939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8`. MEDI and LIGHT are in lx per the pinned M10 channel metadata. Each excerpt starts at the first local noon and ends 48 hours later, end exclusive. S001 starts 24 December 2024, S002 and S003 on 7 January 2025, S004 on 22 January 2025. The local zone is Europe/Istanbul. The two half-days per person result from those cuts. The 50% demonstration minimum admits them. The usual 80% excludes them.

```sh
Rscript --vanilla dev/metrics-cards/verify.R
Rscript --vanilla dev/metrics-cards/freeze.R
```

The verification ran in R 4.6.1, LightLogR 0.10.3, shiny 1.15.0, bslib 0.11.0, dplyr 1.2.1 and lubridate 1.9.5. The separate R path selected the four excerpts by clock and checked every minute, then compared daily and participant results at 50% and 80% with stand-alone calls for both measurements. Both timing choices were checked. There were no unexpected conditions. The actual displayed snippets ran successfully. Separate in-memory tests cover missing inputs, zero denominators, units, masks, gaps, duplicate times, warning and error isolation, add/remove, repeat calculations, overrides, backtracking and recovery.

| S002 on 8 January 2025 | Direct R result or check |
| --- | --- |
| Melanopic EDI at or above 250 and 1,000 lx | 44 min and 32 min. Photopic illuminance at or above 250 lx gives 158 min. |
| Level for a total of 13 h | 6.838333… lx. Both half-days lack 13 h. |
| First and last at or above 250 lx | 11:13 and 17:39 local time |
| Crossings and dose | 16 crossings at 250 lx and about 2,772.782 lx·h |
| Median of minute MDER values | 0.6512758… from 931 ratios including three zero ratios. The other 509 minutes have zero photopic illuminance. |
| Coverage over all 4 recordings | All 11,520 rows have paired observations. There are 4,415 zero photopic readings. Only 7,105 ratios are defined. |

For `m12-cards-e09dfed625f2` the R run took 0.283 s for three cards initially, 0.199 s after changing the target to 6 h and 0.621 s for eight configurations. In an in-app browser session the first two calculations reported 0.25 and 0.18 s. Click to visible completion was about 0.49 and 0.40 s, excluding app startup. Reassigning the MDER role and calculating took 0.31 s in the app. The populated layout fit 1365 × 768 and 320 × 700 CSS pixels in the programmer's checks. No browser error appeared.

## Restart and cleanup

The commands above describe the Slice 1 checkout. The working scripts now refer to Slice 2. For the original snapshot use the commands below on a free port. Temporary directories can expire.

```sh
cd /private/tmp/m12-cards-5af746ea2e20
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/metrics-cards/app.R 7636
```

| Launch on 10 December | PID | Port | Purpose and status |
| --- | --- | --- | --- |
| `m12-cards-335a3bea6af9` | 78379 | 7634 | Development, card additions and overrides. Stopped, PID and port released. Restart from the checkout with `Rscript --vanilla dev/metrics-cards/app.R 7634` for current development files. |
| `m12-cards-e09dfed625f2` | 78871 | 7635 | First review. Stopped after reviewer release. PID and listener gone. To restart use its snapshot directory and 7635 in the frozen command. |
| `m12-cards-5af746ea2e20` | 79946 | 7636 | Passed independent retest. Verified listener, command and working directory. Stopped at the Slice 2 handoff after the owner trial. Tab closed, PID and listener released. |

No dedicated workers were started. The reviewer closed the test tab and reset the viewport. The [previous vision](../metrics-vision/freeze.md#restart-and-cleanup) on 7633 still had an active owner connection at that handover. [Slice 2](slice-2.md#launch-and-cleanup) tracks the subsequent retirements.
