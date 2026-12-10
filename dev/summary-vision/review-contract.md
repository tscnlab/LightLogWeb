# Milestone 11 · Summary review contract

## Four slices and owner decisions

On 10 December 2026 Johannes made the final styling and workflow review a separate, mandatory slice. Slice 1 established the vision. **Slices 2 and 3 remain the feature review**, including outstanding histogram feedback. The [existing findings and verdicts](../summary-integration/review.md) apply to their recorded builds. **Slice 4 waits for Johannes to accept the features and authorize the final pass.** Each subsequent build notice and regression plan should name the slice, the changes under review and the decision due next.

## Slice 4 · Final styling and workflow

After authorization, use the accepted feature build as the baseline and the same real local recordings on the frozen final candidate. Begin with two walkthroughs before working through individual regressions.

1. **First visit.** From the integrated app, explain whose data are included, what each value and unit means, how the groups relate and whether the table and plot agree. Find a day, open it in Visualize and return. Compare the controls, wording and layout with Dashboard, Group, Prepare and Visualize.
2. **Repeat use.** Change people and measurements, compare adjacent dates and inspect an exclusion. Try a large, nested group and return to the overview. Record where users must scroll back to a control, reopen details or reconstruct their selection.

Compare ordinary and expanded desktop views before and after at the same realistic monitor widths and heights. Record both dimensions, what fits together and where results, controls or context slip out of view. Inspect grouping, inline details, dialogs, popovers and collapsible sections in use. Check keyboard focus after opening, closing and returning from Visualize, then repeat the main journeys at the established narrow widths.

Verify every accepted capability against the feature baseline, including filters, applied grouping, paging, weights, plots and bins, date links, coverage changes, measured zero, exclusions, warnings and recovery. Revisit the recorded keyboard timing observations. Check that displayed results and safeguards survive the redesign. The programmer verifies numerical parity with LightLogR.

Record the comparison, regressions and limits on the exact frozen build. The independent reviewer returns defects for revision or hands the final candidate to Johannes. **Milestone 11 closes only with his acceptance of Slice 4.**

## Slice 1 · Summary vision

The decision for Slice 1 is whether Johannes can understand and try a real prepared-data summary. The independent reviewer can return a build for revision or hand it to Johannes. He decides whether to approve the direction and start another slice.

| Journey | What to look for on screen |
| --- | --- |
| Open Summary for the first time | Identify the source and preparation revision, included participants, measurement and unit, period, and what one row and one plot mark represent. Find the next action without the handoff explaining the interface. |
| Change the selection and come back | Change a participant, grouping or period, inspect a result, and retrace the same route. Compare labels, units, plotted groups, table rows and selection after each step. Look for an update on the first action and for controls that move or lose focus. |
| Inspect incomplete coverage | Find a real missing or excluded period and a measured zero. Read the visible difference between zero and an unavailable result, the reason and the readings used. Check that a warning stays with the affected result, healthy groups remain readable and ordinary controls restore the earlier view. |
| Use the keyboard and change screen width | Exercise forward and reverse Tab, selection, activation and the return trip. Inspect the table and plot together at 320, 390, 768, 1024, 1200 and 1440 CSS pixels. Check focus, readable labels, access to the last column, and whether a wrapped or off-screen control hides the next action. |

Review begins with the programmer’s frozen build ID, URL, revision or fingerprint, local execution profile, and documented subset of at least four real participants. The handoff should identify a route to incomplete coverage, the intended layout, any demonstration-only cases, deferred work and the changes to retest on each revision. Review reports will identify the build, steps, visible result, expected outcome and any environment limits.

The reviewer uses the running local showcase. The programmer owns numerical parity with LightLogR. Live GLC, production integration, deployment, additional metrics and Milestone 12 are outside this review.

## Six-person revision · 8 December 2026

The revised vision opens on all dates for six people. Follow Overall through a sex group and participant to the daily values. Change the weighting, focus and measurement on an open branch. Check which means change, what each histogram counts, and whether group panels share readable axes. Apply UTC, compare an excluded day with a recorded zero, and return through both supported grouping choices. Repeat the main controls by keyboard and at the established screen widths. Plot-point links into Visualizer and the Dashboard’s missing-data setting are deferred to integration. The verdict applies to the exact frozen candidate and goes to Johannes for design feedback.
