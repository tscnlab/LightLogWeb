# R6 participant/day switching: independent performance review

**M9-S6-UX-R08: the day-view worker repeats whole-dataset recipe and grouping work.** This explains a measurable backend slowdown on the owner's IZTECH example. Drawing is a much smaller part of the measured path. No implementation was changed.

The exact R6 build is `m9-s6-preview-r6-138b5120235c`, frozen at `/private/tmp/llw-m9-s6-preview-r6-vbnc9d2b/source`. The comparison build is the accepted editor checkpoint `m9-s6-editor-r2-84638317f5f9`, frozen at `/private/tmp/llw-m9-s6-editor-r2-0jih0t2d/source`. Both source inventories were independently verified unchanged: 185 and 183 files respectively.

The same serialized offline IZTECH record was used in both processes: 27,360 rows, three participants, one saved grouping step defining Participant plus Recording day starting at 06:00. Source grouping has 19 groups; the saved recipe has 22. Timings use five warm runs per case in separate sequential R processes, with garbage collection outside each timed interval.

| Work measured | R6 median | Prior editor median |
|---|---:|---:|
| Complete synchronous `view` worker | 1.942 s | 1.055 s |
| Dataset-record validation | 0.037 s | 0.036 s |
| Reconstruct preparation context | 0.264 s | 0.264 s |
| Re-evaluate the saved recipe | 0.678 s | 0.678 s |
| Build view with an already evaluated recipe supplied | 0.932 s | 0.068 s |
| Ordinary participant/day slice | 0.067 s | 0.067 s |

The full R6 worker ranged from 1.887 to 2.100 seconds; the prior worker ranged from 1.049 to 1.293 seconds. The median increase is 0.887 seconds, or 1.84 times the prior duration. These comparisons were calculated in R.

The new membership work is the main increment:

| R6 component | Median |
|---|---:|
| Rebuild full Before membership | 0.238 s |
| Rebuild full After membership | 0.555 s |
| Hash full membership signature | 0.008 s |
| Slice an already constructed pair of stages to the participant/day | 0.025 s |
| Render the measurement plot to PNG | 0.061 s |
| Render the membership strip to PNG | 0.054 s |

The two full membership rebuilds total 0.793 seconds. The PNG renders total 0.115 seconds. Those sums are component diagnostics, not a reconstruction of browser latency. The R profile confirms that recipe/grouping execution and repeated civil-time parsing dominate; `strptime` is the largest self-time entry. Profile totals are nested and should not be added as independent percentages.

## Why it happens

Changing participant or day queues the `view` action. `preparation_task_worker()` validates the record, unpacks the source and reconstructs context, then calls `preparation_recipe_view()` without its optional evaluated result. That function executes the recipe again. The new `preparation_group_view()` then evaluates full Before and After membership for all rows, builds labels/run identities and hashes the result before selecting the requested participant-day.

This work occurs even when Show groups is off; that checkbox controls the presentation after the worker has built membership. Changing only the participant/day does not change the underlying saved recipe or its full-stage group assignments.

## Targeted recommendation

Retain an evaluated comparison-stage snapshot and its full membership/labels while the dataset, recipe and effective context are unchanged. Participant/day changes should slice that snapshot and rebuild the small plot view. A comparison change can select or create the appropriate Source/Through/Only-step snapshot. Preserve the existing stale-result rejection and memory-budget behavior.

Cache invalidation must cover source/prepared content and revision, enabled recipe order and parameters, grouping definitions, focus/variable context, effective metadata and unit/coordinate revisions, and time semantics. An explicit pooled grouping and Only-step prefix are significant inputs. An old cached result must never overwrite a newer Save, dataset switch or metadata change.

The independent diagnostic reused precomputed Before/After stages and verified that their day slices were identical to the existing path for all three participant selections. The base day slice plus cached membership slices totaled 0.092 seconds. This demonstrates avoidable work; it is not an implemented cache or a promise of 92 ms browser response.

After a fix, remeasure the same exact case and observe one ordinary participant change and day change in the populated app through settled plot/strip/labels. Retain the selected Comparison and Show groups preference, and verify invalidation once after a grouping edit and a source switch. A broad repeat of the full UX matrix is unnecessary for that performance correction.

## Evidence and limits

This is a read-only R investigation prompted by the owner's visible slowdown report. It measures the synchronous worker and R drawing separately. It excludes process startup/dispatch, queueing, browser transport, image decoding and DOM rendering, so it does not claim an end-to-end click time. The machine was not isolated from normal application work.

The scripts and raw outputs are in `preview-r6-performance/`; the input record remains in `/private/tmp/llw-m9-s6-r6-performance-review/input.rds`. Inputs came from the frozen source's existing offline fixture builder. The command was:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla /private/tmp/llw-m9-s6-r6-performance-review/profile.R /private/tmp/llw-m9-s6-preview-r6-vbnc9d2b/source r6
```

The prior build used the same command with its source path and `prior_editor` label. Runtime: R 4.6.1, Shiny 1.15.0, ggplot2 4.0.3, dplyr 1.2.1, lubridate 1.9.5, LightLogR 0.10.3 and jsonlite 2.0.0. This investigation changes neither the provisional R6 sidebar acceptance nor the still-open combined review gate.
