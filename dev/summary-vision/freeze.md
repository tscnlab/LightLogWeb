# Summary vision review candidate

**Johannes accepted the Slice 1 vision in principle on 8 December 2026**, build `m11-vision-6f060a092d86`. [Open the reviewed local showcase](http://127.0.0.1:7594/).

The independent **Milestone 11: Reviewer** chat (GPT-6.2 Astra Max) accepted this exact fingerprint after the visible retest. M11-UX-R03 is closed. Johannes asked for closer visual alignment with the other modules. The slice map records the Dashboard and Visualizer patterns to use during integration. [Independent verdict](review.md) · [Slice map](README.md#slice-map)

This is Milestone 11, Slice 1, revised after Johannes’s browser review of [the 7 December candidate](http://127.0.0.1:7592/). The running server reads the frozen copy at `/private/tmp/m11-vision-6f060a092d86`. Its identifier covers 124 inputs, including the public-table adapter, recorded leaf results, local study data, group labels, app, lockfile and UI assets. Check the footer for the identifier. R 4.6.1 and LightLogR 0.10.3 run locally.

The previous six-person candidate, `m11-vision-a9f6cb09b60e`, was returned for **M11-UX-R03**. On a phone, select **S002** and open its daily values. The captions and browser descriptions of both histogram modes now identify **Participant S002**. Select **S003**, repeat, and return to all six people and the dot plot. Group panels keep their sex labels and use the same bin edges. [Independent finding](review.md).

The default uses all recorded dates, 36 participant-days across six people. The four original participants plus S006 and S007 give four Female and two Male in the retained IZTECH study metadata. Follow Overall, sex, participant, then the person’s own daily values and coverage. Fold a group, open a participant and change the focus or weight. Compare equal immediate-group weighting (default) with equal included participant-day weighting and the histogram of actual daily values, with shared bins for each group. Check the alternative participant-only grouping, a return to the original selection, keyboard and phone layout. Under **Review preparation**, choose **UTC** and Apply to expose six genuine partial days that miss the coverage rule. Expand S001 for an excluded 3-hour day and a recorded 0-minute day. Returning to Europe/Istanbul restores the full recordings. The remaining two integration notes are plot-point navigation to the Visualizer and the Dashboard’s missing-data policy.

To run this exact copy again on this Mac:

```sh
cd /private/tmp/m11-vision-6f060a092d86
export R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23
Rscript --vanilla dev/summary-vision/app.R 7594
```

[Independent review record](review.md). [Vision, data credit and slice map](README.md).
