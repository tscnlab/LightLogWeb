# Milestone 10 Slice 1 independent review

**Accepted for Johannes’s hands-on feedback on 1 December 2026.** The footer identified frozen build `m10-s1-3edf433ee1dc` at <http://127.0.0.1:7540>. The in-app browser connected on retry. A separate fresh tab rendered the four default profiles at handoff.

## Visible walkthrough

- On day 1, S001 stayed near the baseline while S002 and S003 showed similar midday peaks. S004 showed a later peak. Each panel identified its participant and actual date. The shared horizontal axis gave Europe/Istanbul local time and the vertical axis gave melanopic EDI in lx.
- For S004 the coverage legend showed 300 positive minutes below 1 lx, 2,772 measured zeros, zero missing MEDI minutes and 2,880 minutes outside the file. The 21 and 27 January rows were grey. Switching to the auxiliary channel changed the legend to 7,200 missing minutes and kept the same outside-file count. These are readings from the app. A partially missing channel was outside the supplied example.
- Changed day and scale, removed and restored a participant, switched views, visited Prepare and Group and returned. The controls and settled results agreed. Emptying the participant list produced a recovery instruction. Space restored a participant. Repeated selections settled without a refresh or second click. No independent timing benchmark was run.
- Prepare and Group explained the fixed measurement and grouping basis. The return preserved the coverage participant and channel, and the daily day and scale. The planned views disclosure identified the future plot families.
- Exercised forward and reverse Tab between the last participant and the day selector, Space on a checkbox, Enter on disclosures, and Enter on collapsed navigation at 320 CSS pixels. Sampled daily layout at 320, 390, 768, 1024, 1200 and 1440 CSS pixels and coverage at 320 and desktop. Phone controls and the wrapped coverage legend remained reachable. Keyboard sampling covered these paths only.
- The four-slice map gives a distinct outcome and gate for the vision, the applied Prepare/Group handoff, additional plot families and integrated performance and layout. Owner feedback is the next decision.

## M10-UX-R01 · Daily plot labels crowd at the axis boundaries

Nonblocking improvement for the vision. With all four participants on day 1 and pseudo-log selected, inspect the bottom of the vertical axes. The 0 and 1 lx labels sit very close together. At 1440 pixels, let the plot settle into two columns and inspect the centre of the bottom time axis. The first panel’s 24 and the second panel’s 00 run together. Give adjacent labels enough separation to read individually. Recheck both the narrow single-column and wide two-column daily layouts. The coverage legend remained readable for distinguishing zero, low and missing values.
