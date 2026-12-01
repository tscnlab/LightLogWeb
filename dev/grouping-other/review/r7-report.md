# Milestone 9 Slice 5 Recording cleanup: independent closure review

2026-11-30. Reviewer: `/root/m9_vision_review`, using the authorized `review-shiny-ux` skill.

**Accepted: `m9-s5-r7-8d19612af781`. The owner's conditional Slice 5 cleanup is satisfied. No new blocking finding remains.** Slice 5 may close under the owner's stated acceptance. The owner has separately authorized Slice 6; its editor/help checkpoint remains subject to its own frozen review.

The exact source is `/private/tmp/llw-m9-s5-r7-vt9yljmh/source`, port 7515. All 178 files match index SHA256 `8d19612af781c034d07b606b21a998917130a933027f02e9119ad6daab95c6c5`. Independent comparison confirms the seven files listed in `r7-candidate.json`. The cleanup separates new selectable keys from the saved-key registry and changes the identifier example to Source dataset plus Categories. Existing Recording evaluation, canonical partitioning and settings serialization remain available. The R6 owner session at 7514 is protected.

Fresh Prepare choices and fresh custom display choices omit Recording. A saved Recording key remains labelled **Recording (saved)** and can still be removed. It is not silently converted to a Categories column: the original qualified source/participant/file identity rules remain intact, including the missing-file and whole-column filename-fallback distinction. New grouping uses the joint identifier columns selected by the user.

Six independent R cases pass on exact R7:

- Fresh choices omit Recording while saved labels and removal controls remain available.
- Reused source, participant and file identifiers retain the expected seven-group partition in a separately declared eight-row synthetic example. Missing components stay explicit; filename fallback occurs only when the file-group column is absent.
- Legacy relative recipe replay, removal and JSON preserve the original Recording key and all original rows.
- A legacy custom plot copy survives main changes, deselection/reselection and changed-source binding followed by return.
- The actual Prepare module loads a legacy step, saves it unchanged, applies it, then permits removal in a new saved preview while the applied recipe remains unchanged until Apply.
- The Group module renders a loaded legacy Recording option and can apply its copy; a fresh custom template does not offer it.

These are independent R/module checks, not browser claims. Scripts and output are `r7-independent-recording-probes.R` and `r7-independent-recording-probes-output.txt`. They use R 4.6.1, LightLogR 0.10.3, dplyr 1.2.1, Shiny 1.15.0 and jsonlite 2.0.0 from the existing project library. Reproduce with:

```sh
R_LIBS_USER=/Users/zauner/Library/Caches/org.R-project.R/R/renv/library/LightLogWeb-8aa9d61f/macos/R-4.6/aarch64-apple-darwin23 Rscript --vanilla dev/grouping-other/review/r7-independent-recording-probes.R
```

Direct reviewer browser inventory again returned no available apps or browsers. The bounded UI review therefore used the established reviewer-directed, operator-assisted method. `r7-browser/01-editor.txt` through `05-return.txt`, and the unedited `05-return.png`, show exact R7 identity, the fresh dropdown without Recording, and **Synthetic · recording identifier columns** using Source dataset plus Categories with Id and file_group_id. An unchanged Save and one main Apply produce 6 groups over all 8 rows. A custom plot copy also has 6 groups after its single Apply. Switching datasets and returning retains both applied definitions, with plot Apply disabled. The final screenshot visibly agrees with those states. The operator reports no browser errors and only the inherited datepicker warnings.

No new responsive matrix was required for this option removal. R6's unaffected layout, Categories, empty-group and scientific passes carry forward. The separate programmer gate reports 87 focused assertions and the changed example's 6 groups/8 rows; this count is not added to prior gates. Legacy Recording is not exposed as a fixture in this freeze, so its edit/copy preservation is supported by the independent R/module cases rather than a fabricated browser journey.

M9-S5-R01–R04 and R06–R08 retain their prior closed dispositions. M9-S5-R05 remains the agreed required Slice 6 unit-label follow-up. Key-local settings/help, pictograms, automatic Show groups preview and production integration retain their Slice 6 gates. No implementation edits, data transfers, dependency changes or broader analytical rerun were performed by the reviewer.

The source audit and browser inventory are saved as `r7-independent-source-audit.json` and `r7-evidence-inventory.json`. This report closes the bounded cleanup review; it does not imply acceptance of the separately developing Slice 6 prototype.
