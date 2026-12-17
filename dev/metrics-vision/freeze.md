# Milestone 12 · Slice 1 review handoff

**Passed independent review on 10 December 2026. Awaiting Johannes's decision on the vision.** [Open the local Metrics vision](http://127.0.0.1:7633/). The footer must show `m12-vision-69789affbdb8`. The review copy at `/private/tmp/m12-vision-69789affbdb8` matched all 125 runtime inputs, including the offline RDS. The shared checkout was on `dev` at `fc05fb4df333ef46375057cb028217c6801490b5`. The showcase files are local additions. The accepted Summary build stays separate.

## Second review, 10 December

The [independent reviewer](review.md) requested four corrections to `m12-vision-d041e21db375` and closed all four on `m12-vision-69789affbdb8`. The local review task is `01a24fa6-8e86-7933-b4cc-cd0b201a762a`. The new snapshot keeps all data, settings and numerical calls unchanged. The reviewer closed the review tab and reset the viewport. Only port 7633 remains in use for the owner trial.

| Finding | Revision and repeatable check |
| --- | --- |
| M12-UX-R01 | Set Target to 24 h, then try it alone and beside Level A at 0 lx. Each 0 lx value explains that no positive level reached the full target time. The bar note explicitly describes 0 min. Insufficient time remains a separate result. |
| M12-UX-R02 | Type 0 hours and Tab out, duplicate the labels, clear both questions, or apply the empty preparation. The results banner now repeats the specific correction and identifies the last calculation. Correcting the draft restores the normal update path. |
| M12-UX-R03 | Open help by keyboard at 320 × 700 and try Tab, Shift+Tab, Page Down and Escape. The Group workflow's Bootstrap dialog now contains focus. The text scrolls between a fixed header and a return button. Escape returns to the opener. |
| M12-UX-R04 | Apply S002 and Participant, pool B alone, then calculate at 50%. Compare 70 min with 48 min, with and without the target. All minute bars now share one numerical scale and an equal track width across sections. Filtering leaves that scale intact. Try 80% and daily groups as well. |

The R checks passed again, including 12 h and 24 h target boundaries, 0/49/50/51/80/100% coverage, zero-value explanations and validation. Initial and repeated R calculations took 0.304 s and 0.162 s. A fresh Chrome session reported 0.34 s then 0.17 s for 13 h then 6 h, about 0.63 s and 0.39 s from click to visible status. At 1366 × 768, both tracks measured 184.3 px with fills of 184.3 and 126.4 px. At 320 × 844 without the target the tracks were 122.2 px with fills of 122.2 and 83.8 px. The programmer checked invalid and restored drafts, the 24 h labels and phone focus in both directions including Escape. No console error appeared.

## Review route

1. Open **Metrics** and **Calculate**. Read S002 on 8 January 2025 across the row. Compare S001 on 25 December with the eight partial dates. Filter the results to S002, examine the half-days and open **R calculation for one group** and **Tidy results and calculation details**.
2. Change the target to 6 h. Leave the field and check that the old result still says 13 h. Calculate again. Try a duplicate name under **Labels and grouping**, correct it, then pool just B. Apply S002 alone in **Prepare** and recalculate. Try grouping by participant and distinguish the full recording from a calendar day.
3. Return to all people and daily groups, with all three settings following applied groups. In **Dashboard**, change 50% to 80% and apply. Compare the partial dates before and after Calculate. Try photopic illuminance, the missing auxiliary channel and **Prepare → Empty example**, then restore the four recordings. Check both monitor heights, narrow widths, help, keyboard return, light and dark mode per the [review contract](review-contract.md).

**Working now.** The two LightLogR functions run on explicit Calculate. A and B have their own names, lux settings and grouping. C asks for a level over a total duration. The shell uses committed preparation, applied analysis groups, the Dashboard minimum and one-recording pooling. Filtering the last table only changes its display. The table keeps previous settings and reports limitations by cell. The date range and coverage minimum are deliberate choices for the vision.

**Boundaries.** Only the fixture and these cases run. Summary and Visualize are labelled context previews. There is no live acquisition, general import, cross-screen profile link, unrestricted grouping, saved project, report, export or production integration. More questions are labelled as planned. Actual package failure and warning handling are covered by isolated R tests. No broken recording was manufactured for the main route. There are no background workers for this small synchronous example.

## Data and checks

[Didikoglu et al. (2025), IZTECH v1.0.1](https://doi.org/10.5281/zenodo.16568109), CC BY 4.0, [pinned source](../fixtures/README.md#iztech-light-glasses-snapshot). Four 48-hour excerpts from each person's first local noon, Europe/Istanbul. S001 starts on 24 December 2024, S002 and S003 on 7 January 2025, S004 on 22 January 2025. Each has a full day between two deliberately truncated dates. Both measured channels have 11,520 one-minute observations. The auxiliary channel has none.

`Rscript --vanilla dev/metrics-vision/verify.R` passed with R 4.6.1 and LightLogR 0.10.3. At 50%, S002 on 8 January has 44 min at ≥250 lx, 32 min at ≥1,000 lx and 6.838333… lx for 13 h. The two half-days have 22/16 and 4/0 min. Neither supports 13 h. At 80% both are excluded. Both measured channels matched separate direct calls, including participant totals, with no unexpected warnings or messages. Empty and invalid requests, missing or masked readings, a gap, duplicate times, warning and error isolation, backtracking and repeated Calculate passed.

On the previous review build, the first R calculation took 0.291 s and the 6 h repeat took 0.157 s. A fresh Chrome session showed 0.32 s and 0.16 s of calculation and took approximately 0.50 s and 0.40 s from clicking to visible completion. All timing samples exclude app startup. In Chrome, typing then immediately applying 80% or calculating 6 h used the new value. Empty preparation and recovery returned to revision 3. The populated page fit widths from 320 to 1600 px without horizontal page overflow. At 320 px the results jump focused the heading. No console errors appeared.

## Restart and cleanup

Run the first command at the project root. It only recreates this snapshot when the printed ID matches. Otherwise use the existing frozen directory directly. Check that the intended port is free before starting it. No package restore or data download is needed.

```sh
Rscript --vanilla dev/metrics-vision/freeze.R
cd /private/tmp/m12-vision-69789affbdb8
env R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/metrics-vision/app.R 7633
```

| 10 Dec 2026 | Build | PID | Port | Purpose and status |
| --- | --- | --- | --- | --- |
| Development | `m12-vision-b8d6bccf1c99` | 72977 | 7630 | Local bind denied, exited before listening |
| Development | `m12-vision-b8d6bccf1c99` | 73030 | 7630 | First comparison and grouping checks, stopped and release verified |
| First freeze | `m12-vision-e64c0080467e` | 73730 | 7631 | Preflight found a rapid edit could retain the prior number. Stopped and release verified |
| First review | `m12-vision-d041e21db375` | 73984 | 7632 | Reviewer released the tab. Stopped and release verified |
| Second review | `m12-vision-69789affbdb8` | 75785 | 7633 | Passed retest. Kept for the owner trial. Command, working directory and listener verified |

The first review revision introduced Shiny's native blur and Enter updates for names, numeric settings and coverage, plus a size rule for the participant selector. Development used `Rscript --vanilla dev/metrics-vision/app.R 7630` at the project root. Historical snapshots use the frozen command with the directory and port in their row. Temporary copies may expire. The programmer verifies the working directory, listener and active clients before ending a superseded instance, interrupts its own terminal and checks PID and port release. No dedicated worker processes were launched.
