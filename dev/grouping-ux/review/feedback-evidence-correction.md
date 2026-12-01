# Evidence collection correction

R10/R12 browser capture helpers retained an earlier tab/directory binding. Mixed screenshots and snapshots written under feedback-r10-browser after initial captures are not usable for R12 visual acceptance, and the original R10 paths were overwritten. They are retained solely as a collection-error record. R12's rapid-participant-probe.json was read directly from the correct R12 tab and supports the lost-selection finding R20.

Final R13 collection uses an explicit tab and destination argument and writes the actual URL, title, tab ID and viewport beside each screenshot and DOM snapshot. Acceptance must use those fresh R13 artifacts and independent exact-source checks.
