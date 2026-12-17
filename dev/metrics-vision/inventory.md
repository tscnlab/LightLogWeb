# What can a single light measurement tell us?

[Milestone 12](../../project-plan.md#milestone-12--single-measurement-variable-metric-engine) names 15 public functions. All 15 are present in the installed and locked **LightLogR 0.10.3**. The first table accounts for each once. The scope column describes a proposed slice, not a claim that a later computation has been implemented. The checks combine package requirements with conservative workbench choices. Passing daily coverage alone cannot establish eligibility.

## The 15 roadmap functions

| Question | Public function | Output and important checks | Scope |
| --- | --- | --- | --- |
| How long at this level? | `duration_above_threshold` | Total time, one value per setting. Confirm units and epoch. Here each observed minute counts once, including equality. Below and range settings can follow. | 1 now, more options in 2 |
| What level lasted at least this long in total? | `threshold_for_duration` | One level. Needs enough observed epochs. The minutes need not be consecutive. Use a whole number of epochs to avoid the package's rounding down. | 1 now |
| How much light accumulated? | `dose` | One amount in measurement units × hours, e.g. lx·h. Check epoch, gaps, missing readings and any resampling before interpreting totals. | 2 |
| How often did the signal cross a level? | `frequency_crossing_threshold` | One count for a single threshold in this version. Preserve order and adjacency. Use separate instances for different thresholds. | 2 |
| How different are successive readings? | `disparity_index` | One index based on successive log ratios with an offset. Only compare like units and sampling intervals. Require valid adjacent observations. | 2 |
| What was the longest uninterrupted spell? | `period_above_threshold` | One duration, distinct from total time and from a list of events. Confirm continuity, gap treatment, clock boundaries and any wrapping. | 3 |
| When did exposure meet a threshold? | `timing_above_threshold` | First, mean and last qualifying times. Identify the time base and any midnight crossing. No qualifying sample gives no meaningful clock time. | 3 |
| When was the brightest or darkest window? | `bright_dark_period` | Mean plus onset, midpoint and offset for a continuous interval. Require regular, gap-free sampling and a window shorter than the available span. Show looping explicitly. | 3 |
| When was half the exposure reached? | `midpointCE` | Cumulative midpoint time. Require a valid complete window, positive total and consistent cadence. Avoid treating unknown exposure as zero. | 3 |
| Where is exposure centred in time? | `centroidLE` | Light-weighted time, optionally binned. Require a defined time origin, suitable binning and positive total weight. This differs from the cumulative midpoint. | 3 |
| How similar are daily patterns? | `interdaily_stability` | One index from hourly means over multiple days. Check day boundaries, repeated cycles, missing hours and nonzero variance. Keep package warnings with the group. | 3 |
| How fragmented is the pattern? | `intradaily_variability` | One index from consecutive hourly means. Check sequential hours, missing bins and variation. Do not join across excluded periods. | 3 |
| How do bright and dark periods compare? | `barroso_lighting_metrics` | Seven related values. Bright and dark thresholds for 6 and 8 h, two trimmed means, two longest clusters and circadian variation. Check complete timing and usable durations. Preserve the seven meanings and units. | 3 |
| How many pulses occurred and what were they like? | `pulses_above_threshold` | Count, mean level, mean and total duration, mean onset, midpoint and offset. Optional `pulse_indices` refer to samples. Show the interruption settings and retain the group clock. | 4 |
| How does smoothed exposure change? | `exponential_moving_average` | One value per timestamp. Show decay half-life, regularity and initialization. Version 0.10.3 warns and replaces missing readings with zero. Block an incomplete series by default. | 4 |

## Additional candidates and boundaries

| Question or family | Decision and reason |
| --- | --- |
| How much time was observed or missing? | **2, supporting result.** `durations` can return duration, missing time, total and dominant interval by group. Show the intended calendar window separately. Sample-row duration alone cannot recover missing dates or the ends of a recording. |
| When did qualifying episodes actually start and end? | **4, distinct interval result.** `extract_clusters` supports a condition, duration limits and interruptions. Require continuity and show the package's half-epoch boundary shifts. Preserve empty groups. `add_clusters` labels rows and `extract_metric` attaches user-selected summaries to extracts. These helpers do not add independent outcomes or guarantee the same pulse definition. |
| What is the mean daily result by weekday or weekend? | **3, optional summary of outputs.** `mean_daily_metric` wraps a metric with daily aggregation. `mean_daily` is the aggregation helper. Require the correct day definition, weighting, contributing counts and clock treatment. Do not count the original metric twice or duplicate Summary's comparisons. |
| What are typical metrics? | **3, preset.** `summary_metrics` combines existing functions at two levels. Details below. |
| What is a group's distribution? | **Outside this engine.** `summarize_numeric` and `summarise_numeric` are identical aliases. `summary_overview` and `summary_table` serve the existing Overview and Summary workflow. Ordinary descriptive statistics belong there. |
| Is exposure within a day, evening or night recommendation? | **Outside this slice and single-measurement catalogue.** `Brown_check` requires a defensible state for each observation, absent in these excerpts. `Brown_rec` supplies reference levels. `Brown_cut` bins readings. `Brown2reference`, `sleep_int2Brown` and `data2reference` prepare reference information. An illuminance threshold alone cannot establish a person's sleep schedule. |
| Which states, gaps or daylight periods were present? | **Prepare, Group and data quality.** `number_states`, `add_states`, `extract_states`, `interval2state` and `sc2interval` describe supplied states. `extract_gaps`, `gap_table`, `gap_finder`, `has_gaps`, `has_irregulars`, `count_difftime`, `dominant_epoch`, `remove_partial_data` and DST utilities support eligibility. `photoperiod`, its add/extract helpers and `solar_noon` need location and date. These describe context rather than measured exposure. |
| What are the modelled responses or spectral quantities? | **Milestone 16.** `nvRC` needs aligned MEDI and illuminance. Its `nvRC_circadianBias`, `nvRC_circadianDisturbance` and `nvRC_relativeAmplitudeError` depend on model outputs and reference assumptions. `nvRD` also uses both channels and `nvRD_cumulative_response` needs that response. `spectral_integration` requires spectra. `spectral_reconstruction` needs sensor channels and calibration. No proxy from a single lux column. |
| What about the other exports? | **Infrastructure.** Import, joins, sampling, device and version lookup, transforms, normalization, date and time conversion, filtering, aggregation, gap handling and plotting prepare or present data. For example, `normalize_counts` needs sensor outputs, `aggregate_Date` builds a profile and `log_zero_inflated` changes scale. They do not define further stand-alone exposure metrics. |

## What the typical preset actually returns

With the full local S002 and S003 records, `summary_metrics(..., programmatic.use = TRUE)` produced 15 rows with `name`, `type`, `mean`, `SD`, `min`, `max` and `plot`. Fifteen **fields** here come from seven functions. They do not correspond one-to-one with the 15 roadmap functions.

| Level | Fields | Underlying public calls |
| --- | --- | --- |
| Participant-day | Dose, time ≥250 lx, ≥1,000 lx, ≤1 lx, and 1 to under 10 lx | `dose`, four configurations of `duration_above_threshold` |
| Participant-day | Longest spell ≥250 lx, first, last and mean timing ≥250 lx | `period_above_threshold` and `timing_above_threshold` |
| Participant-day | Brightest 10 h mean and midpoint, darkest 5 h mean and midpoint | `bright_dark_period` twice, using `log_zero_inflated`, reversing the transform for the means with `exp_zero_inflated`, and looping the 5 h window |
| Participant | Interdaily stability and intradaily variability | `interdaily_stability` and `intradaily_variability` on eligible dates |

The package default allows 20% missing per participant-day and handles gaps. Its two low-light settings both include exactly 1 lx. They are separate comparisons, not disjoint bins. The package summarizes across the relevant units, while the proposed preset should retain individual results and show the aggregation level. Test each preset configuration and the aggregate against the matching version. Label deviations from package defaults, including any explicit coverage override. The showcase's 50% example is not that preset.

## Recheck in the project library

Run `Rscript --vanilla dev/metrics-vision/audit.R` from the repository root. It maps all 101 exported names to installed Rd topics, runs the two public threshold examples, checks boundaries and pulse fields, and asserts the preset field names on the pinned RDS. For the original documentation, use `help("summary_metrics", package = "LightLogR")`, which shares the `summary_table` topic, or replace the function name with any entry above. All calculations in the showcase use public functions. No package update was needed. The audit establishes scope and API availability. Only the Slice 1 functions have full numerical and interaction checks here.
