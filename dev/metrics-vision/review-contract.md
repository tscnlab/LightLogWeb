# Milestone 12 · Metric workbench review

**Decision for Johannes.** Can someone who knows their exposure question, but no LightLogR function names, choose a metric, calculate it, and explain one person’s result for one period? Can an experienced analyst find the metric and its settings through the same workbench?

## Six slices and owner decisions

1. **Runnable vision.** Try a real comparison and decide whether the journey makes sense.
2. **Single values.** Find and compare more metrics, including repeated configurations.
3. **Timing and eligibility.** Understand when a metric can be calculated and what limits a result.
4. **Episodes and time series.** Read intervals and changing values in a suitable view.
5. **Integration.** Follow the active dataset through the app and return to the same calculation.
6. **Final styling and workflow.** Once Johannes is satisfied with all features and integration, independently review the whole experience again before final owner acceptance.

## Slice 1 · Visible journeys

Use the [accepted Summary workflow](../summary-integration/README.md) as a reference. Summary already provides weighted group tables and three distribution views. Metrics adds configurable questions. Look for the committed preparation, applied analysis groups, local time zone and Dashboard coverage rule. Identify any grouping specific to this calculation. Trace weighting and denominators wherever a comparison combines results.

| Journey | What to look for in the running workbench |
| --- | --- |
| First calculation | Start at the advertised entry with the supplied real local recordings. Choose a metric from a plain-language question and use the ordinary settings. Before opening any technical details, read back the measurement, person, period, metric, value, unit and consequential settings. Identify another result that can fairly be compared and explain why. |
| Two settings of one metric | Run the same metric at a second threshold or setting. Identify both configurations by their visible labels. Follow one person and period through both results. Find the settings again from the results. Check the last calculation keeps its original meaning through an edit and that Calculate gives prompt feedback on both runs. |
| Limited observations | Find a calculated zero and a genuinely limited period. Distinguish a Dashboard exclusion from a day that passes coverage but lacks observations for this metric. Look for any qualification, empty group or calculation failure beside its result, with a specific reason and working recovery. Keep successful groups readable. Record which cases the build actually exposes. |
| Return and recovery | Change a setting, leave and return. Check the draft, last calculation and selected result agree about what each represents. Correct an invalid edit and calculate again. Switch measurement or person and inspect a second date on the first attempt. Where a Visualize link exists, check the recording and date, return focus and next Tab. Keep repeated controls [near the results](../workbench-final/review.md). |

Use documented offline recordings, preferably the four-person IZTECH sample. The short TUM and UCR extracts illustrate exclusions only. Multi-site comparisons require prior R verification of contributing measured days at both sites under the active coverage rule. The programmer verifies provenance and numerical parity in R. The independent review records what users can see, including any limits on the evidence.

Test mouse and keyboard use at 320, 390, 768, 1024, 1200 and 1440 CSS pixels and both monitor sizes below. Check closed labels and units, warning placement, visible forward and reverse focus, activation, Escape and recovery after dynamic changes. Sample light and dark modes where available.

## Slice 6 · Mandatory final comparison

Revisit the vision from the normal app entry. Compare the accepted integrated build and the frozen revision on identical ordinary and demanding journeys at 1366 × 768 and 1600 × 1000 at normal zoom. Repeat with populated results and expanded controls. Record what fits, where users must scroll or retrace steps and how they reach relocated features. Compare hierarchy, language, alignment, overlays and disclosure with Dashboard, Summary and Visualize. Recheck every accepted capability, displayed result, safeguard, selection, keyboard path and narrow-screen recovery. [Workflow requirements](../../project-plan.md#29-final-slice-styling-and-workflow)

## Freeze, review and release

Begin each pass with the programmer’s frozen build ID, local URL, revision if available, data provenance, working paths, labelled previews, known limits and changed areas. Log design decisions separately from reproducible defects with stable IDs such as `M12-UX-R01`. Retest revisions, including visual changes, before giving Johannes the exact build, a short route and observed limits. He decides when the next slice begins.

Close review-only tabs and notify the programmer of the released build and port after each pass. The programmer logs launch, build, PID, port, purpose and restart command, verifies ownership, stops idle or superseded instances and dedicated workers, and checks port release at handovers, pauses and closeout. Protect active review, owner and agreed comparison sessions. [Server responsibilities](../../project-plan.md#26-interaction-and-delivery)
