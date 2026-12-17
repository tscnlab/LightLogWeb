# Milestone 12 · Slice 5 independent integration review

## 15 December 2026 · Review held before owner handover

**Neither build is accepted for owner handover.** Repeated use stalled on 7673. The programmer independently reproduced a stall on 7674 and requested a stop. See R23 below. The next decision requires a frozen replacement.

I reviewed the running app in fresh, visible in-app browser sessions at **1422 × 800 CSS pixels** under the [review agreement](../metrics-vision/review-contract.md). The footers matched the requested builds and LightLogR 0.10.3. The programmer supplied the freezes on dev `fc05fb4` plus local integration work and the [pinned offline IZTECH examples](README.md#scope-and-inputs) from Didikoglu et al. (2025), v1.0.1, CC BY 4.0. Values below are screen readings. R parity remains with the programmer.

### 7673 · `m12-integrated-8d717bc81b00` · Superseded

- **First result.** On the six-day example, Metrics identified prepared revision 1, Participant, Europe/Istanbul and the 80% Dashboard minimum. Calculate showed busy feedback and **1.21 s · 3 calculated · 0 reused**. Results identified melanopic EDI, local dates, both thresholds and the 13 h total. The equal-person means were **149.5 min, 41 min and 16.7 lx** over 60 days. S002 on 8 January showed **44 min, 32 min and 6.84 lx**. On 10 January, the 0 lx result explained that no positive level was reached for 13 h.
- **Table return.** Space expanded S002. Tab and Enter opened 8 January and then 9 January in Visualize. The first opening each time showed the corresponding day for IZTECH_S002_h. Back to Metrics restored the expanded row and saved calculation. Once the return settled, focus was on 9 January and Tab reached 10 January. A photopic draft kept the previous table labelled melanopic with a change notice. After Calculate, 27 February opened IZTECH_S007_h with photopic illuminance. Both people stayed open on return, with focus on 27 February and Tab reaching 28 February.
- **Timeline return.** In a fresh session I chose **Episodes and smoothed light**, replaced the cards and calculated. Space on M6’s continuation checkbox changed the draft to **EMA 90 min ⇥**. The saved result still described the midnight reset. Calculate reported **0.81 s · 1 calculated · 2 reused**. On 8 January at 11:00, S002 showed **5 pulses, 6 episodes and 1,440 readings** with the continuation explanation. Visualize opened the correct recording and date. Back restored the hour, second calculation and day link. Tab reached M4.
- **Dataset change.** Shortened days opened separate default cards and a fresh results prompt with Weekday/weekend + Participant. A direct run in another fresh session showed **149.1 min over 57/60 days, 3 partial included**, and **160 min over 39/40 weekdays, 2 partial included** for TAT250. Further interaction was interrupted.

### M12-UX-R23 · Open · Blocking sustained use of the integrated app

1. On 7673, follow the two date visits, photopic change and second participant above. Switch back to melanopic EDI, replace the cards with the episode preset, calculate and follow **Open timeline** for M6.
2. In a separate session, use the episode preset directly, return from Visualize to Timeline, switch to Shortened days and calculate. In another fresh session, go directly to Shortened days, calculate and try expanding Weekday.
3. Browser controls became progressively slower and then timed out, including attempts to read the current view or close the tab. I could no longer verify the next action. The direct shortened route also stalled without a visit to Visualize. No visible calculation error established a numerical failure.

**Required outcome.** Keep an ordinary working session responsive across repeated calculations, visits to other workspaces and dataset changes. Retest both the longer journey and direct grouped route on the replacement. Check that the selected row, date, feedback and completed results still agree on the first action after returning. The programmer reported continuous GLC retries with no imports during a separate Chrome reproduction. I did not inspect timers or server internals.

### 7674 · `m12-integrated-006e5fb49319` · Stopped at the programmer’s request

I verified the new footer and initial six-day context, selected the episode preset, started Calculate and activated the Participant link while busy. Review stopped before I could confirm completion from Group. **No pass claimed** for that change, the new weighting explanation, Dashboard coverage wording or dose help.

On the next freeze, also check applied versus draft coverage, disabled stale day links and recovery, weekday and weekend drill-down, the UTC example and return to each dataset’s saved workspace. The responsive checks remain pending. The separate final styling and workflow review follows owner approval of integration.

**Review sessions released.** I closed the four review-only tabs on 7673 and the one on 7674 and verified none remained. No viewport override was applied. The owner’s 7671 session was untouched. The programmer retains server and worker control.

## 15 December 2026 · 7675 · `m12-integrated-8ce9a8ffa317`

**Blocked before handover by M12-UX-R24.** Both fresh sessions showed the expected footer and LightLogR 0.10.3 at 1422 × 800. The same three local examples were available. The checks below describe the visible interface.

### M12-UX-R24 · Open · Recalculating after replacing a saved table can leave the session unusable

1. Calculate the starter cards on the six-day example. Expand S002. Visit 8 and 9 January in Visualize, returning to Metrics each time. Change the shared measurement to photopic illuminance and calculate. Expand S007, visit 27 February and return.
2. Choose **Episodes and smoothed light**, replace the cards and restore melanopic EDI. Open M6 Settings, leave daily reset selected and calculate. In Table, follow **Open timeline** for M6. Select S002 on 8 January and the 11:00 hour.
3. Use Space on **Continue across days** for M6. The draft correctly says **EMA 90 min ⇥**. Calculate. The page dimmed, the button remained disabled on **Calculating…** and the old result still said M6 restarted at midnight. This persisted while a second session completed two calculations. No recovery action was visible in the affected session. The browser could still read and close the tab.

**Retest outcome needed.** The same session must finish the calculation, show continuation on the selected date and hour, reuse the unchanged event cards and allow another trip to Visualize and back. Check a second edit and return after replacing a populated preset. The programmer confirmed a server error on this route. I stopped reproducing it at their request.

### Other observations

- **M12-UX-R23 · Earlier browser stall no longer observed.** The repeated table visits targeted the correct recording and measurement. Return focus and adjacent Tab worked on all three dates. The longer route reached the M6 Timeline. In the other session the controls remained usable across all three datasets, including the grouped disclosures and the return to each saved view. Both tabs closed immediately on request. The failure in R24 still blocks the longer route.
- **Background completion.** In a fresh workspace I chose the episode preset before the first calculation, started it and followed **Participant** while busy. Group showed Participant, 10 groups, 86,400 retained rows and 60 participant-days. I made no edits. Returning via Metrics showed **Calculation 1 · 8.46 s · 3 calculated** without another click. Changing continuation on the same S002 hour then gave **0.82 s · 1 calculated · 2 reused**. The saved M6 name included ⇥. The day showed 1,440 readings, 5 pulses and 6 episodes.
- **Shortened days.** A separate default workspace opened with Weekday/weekend + Participant at 80%. Overall showed 57/60 days, Weekday 39/40 and Weekend 18/20. The help distinguished one contribution per person within each group from one per eligible daily result. With both S002 rows open, changing weight moved overall TAT250 from 149.1 to 153.5 min. Complete days only gave 158.9 min over 54/60 without a new calculation. The excluded 7 January and the omitted 18 min on 12 January stayed visible.
- **UTC and coverage.** The four-person example opened on photopic illuminance, Participant + Local date and a 50% minimum. Dashboard named Summary and Metrics and explained that some metrics need a complete day. Drafting 80% kept the 50% calculation current. After Apply, the header showed 80%, the saved table retained 50% with a change notice and its date links were absent. Recalculation restored the links and changed S002’s 15 h on 7 January from observed only to excluded. Returning to Shortened days retained both folds, weighting and the checkbox. Returning to the full example restored the saved M6 continuation, day and hour.

**Released 7675.** I closed both review tabs and verified their absence. No viewport override or server changes. The owner’s 7671 session was untouched. Dose help, responsive integration and the complete R24 recovery remain for the replacement freeze. Slice 6 is a separate owner decision.

## 15 December 2026 · 7677 · `m12-integrated-2077b32d9da4`

**Revision requested before owner handover. R24 closed. R25 blocks keyboard return in a populated session.** The app remained responsive throughout both fresh sessions, including after six calculations and repeated changes of dataset. I saw no recurrence of R23. Both footers matched the requested freeze and LightLogR 0.10.3. I used the same local IZTECH examples.

### M12-UX-R24 · Closed by visible retest

I repeated steps 1–3 above at **1422 × 800**. Back to Metrics restored focus on 8 and 9 January for S002 and on 27 February for S007. Replacing the cards retained photopic illuminance until I changed it back to melanopic EDI. Calculate → Table → Open timeline for M6 → S002 → 8 January → 11:00 worked. Enabling continuation gave **Calculation 4 · 0.78 s · 1 calculated · 2 reused**. M6 showed **EMA 90 min ⇥**, 1,440 daily readings and the explanation that smoothing continues through midnight. The same day showed 5 pulses and 6 episodes. Visualize and back restored the hour, day link and calculation. Tab reached M4.

I named M6 “After dusk”, changed its half-life to 30 min and cleared the name. The draft returned to **EMA 30 min ⇥** while the saved result still showed 90 min. Calculate gave **0.68 s · 1 calculated · 2 reused**. M6 alone showed 8,640 readings over 7–12 January. Returning to Selected hour restored 8 January at 11:00. At **320 × 700**, View results focused Results and Tab reached Back to cards. A second Visualize trip returned to the day link. Tab, Shift+Tab and Enter on the M4 heading led back to the pulse card.

### M12-UX-R25 · Open · Medium · Back to Metrics loses the date after repeated use across datasets

**Reproduction in the same session as the R24 retest.**

1. After the 30 min edit above, restore Overview. From History add **Light dose** as M7. Calculate, open Table, select Scatterplot, set Y to Light dose and show the regression line.
2. Switch to **Shortened days**, Calculate, expand Weekday and Weekend and open S002 in both. Choose **Equal per daily result** and **Use complete days only for means**. At **390 × 844**, use Enter on 12 January, then **Back to Metrics**. The expanded groups, open dates and 158.9 min overall mean were preserved. After the page settled focus was on the document. Tab went to **How it works** at the top.
3. Switch to **4 people × 48 h (UTC)** at **1366 × 768**, Calculate and open S002. Press Tab twice from the expanded participant button to reach 8 January. Enter opened the correct UTC photopic profile. Use Back to Metrics. The 8 January link was still in the open table, below the viewport. The page was at the top. Tab reached How it works instead of 9 January. The same loss occurred twice on 8 January and after clicking 9 January and Back with the pointer.
4. Return to the first dataset. Its scatterplot, Y selection and regression line survived. Table → Open timeline for M6 → 8 January → Visualize → Back restored the 11:00 hour and calculation 6. Here too, Tab went to How it works.

**Comparison.** In a second session, a direct UTC visit, a subsequent visit to Shortened days, and another UTC visit after saving a dose scatterplot on the full sample all returned to the date. Tab advanced to the next date at both desktop widths. The exact trigger within the longer sequence remains unverified.

**Requested outcome.** Restore visible focus to the initiating date or Timeline link once the active dataset and saved result have finished rendering. Keep the existing filters, folds and calculation. Otherwise a keyboard user must navigate the entire workspace again for every adjacent date. Repeat the longer sequence, including both widths and both return paths.

### Scope and release

I sampled **320 × 700, 390 × 844, 768 × 1024, 1024 × 768, 1200 × 820, 1366 × 768, 1422 × 800, 1440 × 900 and 1600 × 1000** CSS pixels across the two themes. The revised dose help described observed lux-hours and consecutive minutes. Adding it gave **1 calculated · 3 reused**. The pulse and dose plot showed 60 of 60 pairs. On the shortened sample, the 7 January exclusion and the 12 January result left out of means remained distinct on the phone.

I carried forward the unchanged Dashboard and Group checks from 7675. These were visible checks. The programmer owns R parity and GLC worker tests. No live imports, exports or project reloads were exercised. R10 and R11 remain nonblocking for the separate styling and workflow pass.

**Released 7677.** I reset the viewport override, restored light mode, closed both of my tabs and verified their closure. No action on the owner’s 7671 tab or on any server.

## 15 December 2026 · 7678 · `m12-integrated-8f7a7ceb5573`

**Accepted for Johannes to try Slice 5.** The footer matched the requested freeze and LightLogR 0.10.3. I repeated the long R25 sequence in one fresh, visible session with the same three offline examples. R23 and R24 did not recur. I carried forward the unchanged Dashboard and Group checks. Numerical parity and worker tests remain with the programmer.

### M12-UX-R25 · Closed by visible retest

- **Six full days, 1422 × 800.** Back to Metrics restored S002’s 8 and 9 January links and S007’s 27 February link after the change to photopic illuminance. Tab advanced to the next date. After replacing the preset and restoring melanopic EDI, both M6 edits gave **1 calculated · 2 reused**. Adding Light dose gave **1 calculated · 3 reused**. I saved the pulse and dose scatterplot with the regression line on.
- **Shortened days, 390 × 844.** Both groups and S002’s dates stayed open. The complete-day setting, daily weighting and **158.9 min over 54/60** remained. Back restored visible focus to 12 January. Shift+Tab reached 11 January. Returning from 11 January and pressing Tab reached 12 January, then the S003 disclosure.
- **UTC, 1366 × 768.** Both keyboard visits to 8 January opened the correct photopic profile. Each return focused the visible 8 January link and Tab reached 9 January. Clicking 9 January and Back restored 9 January. Tab reached S003 and Shift+Tab went back to 9 January.
- **Original dataset.** Calculation 6, Light dose on Y, the regression line and 60/60 pairs survived. Table → Open timeline for M6 restored S002, 8 January at 11:00 and **EMA 30 min ⇥**. Returning from Visualize focused the day link. Tab reached M4 and Shift+Tab returned to the day link. This also worked at **320 × 700** with Tab and Enter throughout and **390 × 844** by pointer.

**Test limit.** At 320 × 700, twice activating Back directly through the browser tool while it was offscreen left the correct link focused below the viewport. I could not reproduce this by tabbing to Back and pressing Enter or by clicking it in view. Those paths showed the focused link at the top edge.

### M12-UX-R26 · Open · Low · Visualize can open below the requested day profile on phones

From the populated Timeline above, open **8 January in Visualize** with Enter at 320 × 700 or by pointer at 390 × 844. On arrival I saw the lower part of the interval comparison and the footer. The correct person, date heading, chart and Back to Metrics were all above the viewport. Scrolling up or navigating by keyboard recovered the view. For the final workflow pass, bring the requested day heading and plot into view on arrival, with a clear route back. Preserve the working return focus.

**Released 7678.** I restored light mode, reset the viewport, closed my only review tab and verified its closure. The owner’s 7671 session and all servers were untouched. R10, R11 and R26 remain nonblocking for the mandatory styling and workflow review after Johannes accepts integration.

## 15 December 2026 · 7679 · `m12-integrated-c9a6b0e99e1e`

**Accepted for Johannes to try. No new blocker.** The footer matched the requested Slice 5 revision and LightLogR 0.10.3. I checked the selected cards on the six-day IZTECH example and carried forward the unchanged integration checks from 7678.

- **Starter.** At 1356 × 768 each card was about 100 CSS pixels high before and after Calculate. M2’s threshold stayed 112 × 38 and Remove stayed 32 × 32. The 250 and 1,000 lx thresholds and 13 h total remained easy to distinguish. Space selected M2. Tab reached its input, Remove and Settings separately. Enter opened Settings.
- **Two limits and a longer name.** M2 showed From 250 lx, Under 1,000 lx and which endpoint counted. An overlong name produced the 32-character instruction. I shortened it to “Melanopic EDI 250 to <1,000 lx”. The card showed the new name while the saved table kept TAT1000 and a change notice until Calculate.
- **Focus and recovery.** Selecting M2, M1 and M3 showed that order in the table and “3 selected” on M4. Removing M3 from focus enabled M4 by keyboard at 320 × 700. Changing M4 to mean time at or below 250 lx using photopic illuminance and calculating left M2 and M1 together. M4 explained “Different input”. Overview let me focus M4 alone. Both M2 fields, Remove and Settings remained reachable. Removing M4 at 390 × 844 while focused on M2 kept the previous result labelled. Calculate reused all three remaining cards and kept M2 focused.

I sampled both themes and widths of 320, 390, 768, 1024, 1174, 1200, 1356, 1366, 1440 and 1600 CSS pixels. Longer titles and status labels wrapped without covering inputs. The narrowest cards stacked the fields with their units and kept the full name readable without horizontal scrolling.

**Released 7679.** I restored light mode, reset the viewport and verified my only review tab closed. The owner’s 7678 session and both servers were untouched. This was a layout check. App-wide measurement synchronization remains deferred. R10, R11 and R26 remain for the separate final workflow pass.

## 15 December 2026 · 7680 · `m12-integrated-88e0086089be`

**Accepted for Johannes to try. R26 closed. No new blocker.** I verified the footer and LightLogR 0.10.3 in a fresh session. I used the shortened and complete six-day IZTECH examples. This pass covers navigation and spacing. Values below are screen readings.

- **Shortened days.** At 1366 × 768 the gaps from Overall to Weekday and Weekday to Weekend were both about 17 CSS pixels. They matched again after reopening Overall and at 390 × 844. One rapid double activation left Overall folded. Space reopened it. I could not reproduce a persistent failure.
- **Distribution.** Selecting S002’s partial-day triangle showed Weekend, 12 January and 18 min. Tab reached **Open day in Visualize**. Enter opened the correct melanopic day and focused **Back to Metrics**. Enter returned to the same selection and link. Tab reached Values and omissions. The S011 dot marked ×2 gave separate links for 15 and 16 April, each 465 min. I followed both dates. Back restored the link I used and both observations.
- **Scatterplot.** With M2 on photopic illuminance and M1 on melanopic EDI, one pointer hit showed S002 on 12 January and S013 on 24 April. Each date had two named links. I opened both measurements for S002 and the photopic profile for S013 at 320 × 700. Each matched the person, date and measurement. Back restored the chosen link, both hits, axes and calculation 2. Hiding partial days cleared the old links and showed 54 of 60 pairs.

### M12-UX-R26 · Closed by visible retest

On the complete example I used **Episodes and smoothed light**, M6 at 30 min continuing across days, S002 on 8 January and the 11:00 hour. Enter at 320 × 700 and a pointer click at 390 × 844 opened Visualize with **Back to Metrics** focused about 20 px below the top. The date heading and plot were in view. Back restored the Timeline link, same day and hour, 5 pulses and 6 episodes. Tab reached M4.

### M12-UX-R27 · Low · Opening a day directly from Scatterplot starts with a pointer

With no point selected, Tab went from **Show regression line** to **Values and omissions**. The expanded values were readable by keyboard but offered no day links. After a pointer hit, the links worked with Tab, Shift+Tab and Enter. A keyboard-only route worked through **Table → photopic Overall → Weekend → S002 → 12 January**. Back restored the open rows and date. For the final workflow pass, offer the day action from a keyboard-reachable chart value, including a measurement choice for mixed axes.

**Released 7680.** I reset the viewport, closed my only review tab and verified its closure. The owner’s 7678 tabs and all servers were untouched. R10, R11 and R27 remain nonblocking for the separate final workflow review.

## 16 December 2026 · 7681 · `m12-integrated-d715dcc87f7c`

**Hold for independent interaction checks.** The review browser reported “Browser is not available: iab” before a tab opened. The browser list remained empty after a controller reset and a fresh lookup for [7681](http://127.0.0.1:7681/). This is an environment interruption. I found no application defect in the available images.

**J03–J05, visual evidence only.** I inspected five saved `metrics-order-*.png` captures in `/private/tmp/metric-hierarchy-e598671e3382`. The overview footer shows the requested build and LightLogR 0.10.3. On **IZTECH · Shortened days** at 1445 × 1200, the solid Overall heading, shaded groups, bold person rows and indented date links distinguish all four levels. Both light and dark captures of descending **Level 13 h** show Weekend (22.1 lx) above Weekday (14.1 lx), with S012 first and 27 April (132 lx) above 26 April (77.2 lx). In the original order Weekday is first and S012 remains expanded with 26 April first. The 390 px capture shows the active TAT250 arrow, 158.9 min, 54/60 days and three partial days omitted. The units, values and counts fit the stacked rows.

**Still to exercise.** Run the sort cycle by keyboard and pointer, check the weighting change and return from a sorted date. Inspect Single hit and the missing reading across the six intervals (J08), reversible exclusion and Prepare for the two kinds of gap (J09), signed temperature, activity zeros and incompatible light inputs (J11). The programmer’s numerical checks remain separate.

**Released 7681 to the programmer.** No review tab opened or viewport changed. The owner’s 7680 session and all servers were untouched.

## 16 December 2026 · 7682 · `m12-integrated-fd1463e37ba7`

**Blocked for owner handover by M12-UX-R28.** I verified the build and LightLogR 0.10.3 in the rendered footer of [7682](http://127.0.0.1:7682/). With the in-app browser unavailable I ran independent headless tests using the project’s R workflow. I inspected screenshots and rendered labels from fresh sessions. R 4.6.1, Shiny 1.15.0, Chromote 0.5.1. The programmer owns numerical parity.

### M12-UX-R28 · High · A previous dataset can take over after a rapid change

At 1366 × 768 start on IZTECH, focus **Session dataset** and type the prefix of **Simulated · Gap check** quickly. The first matching choice is **Simulated · 1 s**. Stop when **Gap check** appears. In a run with no further input I saw **Gap check** alongside the previous Europe/Istanbul and 1 min context, then **1 s** beside 5 min, then **1 s** beside 1 s, then **Gap check** beside 5 min. In another run I saw the warning for B, used the exclusion route and reached results for **1 s** and A alone. Those results were labelled 1 s. The problem is losing the intended selection while acting on it. The programmer also reproduced repeated switches with two choices 160 ms apart.

Keep the last choice stable, make any pending transition apparent and keep the controls, exclusions, preparation and results bound to that choice. Retest both directions, including a saved calculation, a switch to an irregular dataset, exclusion, Undo and a trip through Prepare. Check that the selected source remains consistent across tabs.

### Evidence to retain

- **J03–J04.** At 1445 × 1200 I opened Weekend and S002 on Shortened days. A click on TAT250 and two Enter presses cycled through Highest first, Lowest first and Original order. The focus ring stayed on the button. The first group changed from Weekday to Weekend and back. Within Weekend the first participant changed from S010 to S005 to S002. S002 stayed open. In ascending order the partial 12 January (18 min, 20 h observed) preceded 11 January (101 min). Original restored date order. The tint, indentation and underlined dates distinguish the levels. At 1366 × 768 M3 highest put Weekend first. At 390 × 844 M3 lowest put Weekday first, with the selected arrow visible.
- **J09, partial evidence.** The 5 min UTC warning named B, 3 January 2025 at 00:45:00 and offered Prepare or exclusion. It wrapped at 390 × 844. After exclusion I saw **1 excluded from Metrics · 2 remaining**, the local scope and **Undo exclusion**. Repeat the rest of the gap journey, Spacing issues, temperature, activity and interval checks on the revision. I did not count the programmer’s separate passes or interrupted test steps as independent passes.
- **Local evidence.** The temporary R harness and captures are in `/private/tmp/m12-ux-intervals/`. See `ux-7682-fbed353bd853/J03-*` for sorting and `ux-7682-ffa03c6fef5f/Jrapid-*` and `J09-stop.png` for the switch and exclusion.

**Released 7682 to the programmer.** My headless test runs have ended. Their cleanup resets the temporary viewport and closes each review session. I left 7680 and all Shiny processes untouched.

## 16 December 2026 · 7683 · `m12-integrated-9c36c9901e00`

**Superseded during review.** I verified the footer in fresh headless sessions and retained these observations for the one-file picker revision. This entry is evidence for the next verdict. The [examples and references](README.md#try-the-new-cases) distinguish the offline IZTECH recordings from the simulated cases. All numbers below are UI readings.

- **R28, keyboard.** At 1366 × 768 I calculated the original six-day sample and used the native selector’s type-ahead to reach Gap check. It stayed on the five-minute UTC example for 24 seconds. Returning to IZTECH restored Calculation 1, 10 people, 60 days and Europe/Istanbul. The one-second example and a further change to Gap check also settled on their own settings.
- **J09 and J10.** The warning on desktop and at 390 × 844 identified B and the absent 00:45 timestamp on 3 January 2025 UTC. Excluding B left A and C, two people and four dates. C’s retained timestamp with a missing reading gave **23 h 55 min · 99.7% · Observed only** on the 3rd. Undo restored the warning. Open Prepare reached Gap check with 1,727 source rows. In Spacing issues the change from 5 to 15 min, duplicate and uneven spacing after 00:40 were distinct. Exclusion named all three beside the saved calculation, kept A’s results and could be undone.
- **J11.** On Gap check after exclusion I changed the shared input from melanopic EDI to Temperature. The notice explained that thresholds keep their numbers. Saved results still showed lux until Calculate. For C on 3 January the table showed **1,050 min ≥ −1.5 °C** and **90 min from −1.5 to under 0 °C**. Editing only M1 to −0.5 °C preserved C’s open dates and reported one calculated, two reused. Activity showed **525 min ≥ 50 counts** and **660 min ≤ 0 counts**, legible at both widths. The date opened Activity for C in Visualize. The first hour showed 0 counts with 11 of 12 readings observed. Back restored the expanded row and focused the same date.
- **J08c–f.** With Single hit ≥ 1 and the unit explicitly unspecified, A’s 3 January durations and first times were 1 min at 06:01, 5 min at 06:05, 15 min at 06:15 and 60 min at 07:00. On 4 January the duration was zero, First time explained **No match** and Recorded time showed 1,439, 1,435, 1,425 and 1,380 min respectively. Editing one threshold in the five-minute case calculated one card and reused four.

### M12-UX-R29 · Low · Clarify which zero the duration caption describes

On C’s Activity table the 13 h level was **0 counts** next to 660 qualifying minutes. The caption under the mixed table says “Zero means no observed reading met the condition”. It describes the minute bars, but readers can apply it to the valid zero level. For the final wording pass, say **0 min** in the duration explanation. Keep the condition, counts and missing-time qualifications unchanged.

**Released 7683.** I ended both isolated runs, leaving all server and owner sessions to the programmer. Captures are under `/private/tmp/m12-ux-intervals/ux-7683-1100380e9987` and `ux-7683-116a67a120998`. I carried the second-based checks and the Prepare step beyond opening the editor to the replacement.

## 16 December 2026 · 7684 · `m12-integrated-a940a72bf6f2`

**Accepted for Johannes to try. M12-UX-R28 closed.** I verified the exact footer in new sessions at [7684](http://127.0.0.1:7684/). I used the requested R/Chromote fallback because the in-app browser remained disconnected. I read the rendered controls, screenshots and visible results. Evidence for the unchanged calculation paths carries forward from 7683. The programmer’s reference checks in R are separate.

- **R28.** From a saved six-day IZTECH calculation I paired two choices about 160 ms apart. **1 s → Gap check** stayed on B’s 00:45 warning for 24 seconds. **Gap check → 1 s** and **Gap check → IZTECH** each held the final choice. All three showed **Opening dataset…** with the old actions and results hidden. The original Calculation 1 returned with 10 people, 60 dates and 149.5 min, 41 min and 16.7 lx. Choosing Gap check in Visualize carried it to Summary. Choosing IZTECH in Summary brought back the same Metrics calculation.
- **J09.** A fresh keyboard prefix on the Metrics picker reached Gap check. I followed **Open Prepare → Add step → Time & sampling → Gaps** and used the dominant interval within each recording. Preview showed one added row. Metrics still flagged B until Apply. The applied dataset had 1,728 rows from 1,727 source rows. Revision 1 included A, B and C, with B’s 3 January marked **23 h 55 min · 99.7% · Observed only**. The filled timestamp earned no observed time.
- **J08a–b and J11d.** The 1 s and 10 s examples showed one qualifying interval at **06:00:01** and **06:00:10** on 3 January. On 4 January the display distinguished zero qualifying minutes, **No match** and observed durations of 23 h 59 min 59 s and 23 h 59 min 50 s. Adding Barroso circadian variation to Activity explained the lux requirement at M4 and beside **No value**. The other results remained readable, including 525 min, 0 min and 0 counts.
- **J03–J05.** I repeated the sort cycle by pointer and Enter at 1445 × 1200, switched columns at 1366 × 768 and reversed M3 at 390 × 844. Under M1 lowest first, changing the weight to daily results and then limiting means to complete days changed 149.1 to 153.5 to 158.9 min, with 54/60 contributing at the end. S002’s 12 January still showed 18 min and **Left out of means**. Visualize focused **Back to Metrics**. Returning restored focus to that date with the sort, open branch, weighting and Calculation 1 intact.

**Boundary and release.** I used fresh headless Chrome sessions with R 4.6.1 and Chromote 0.5.1. The timed test selected existing menu options in the project’s test harness. A separate keyboard test used the native picker. I did not force a failed dataset load to exercise its recovery handler. Local evidence is under `/private/tmp/m12-ux-intervals/` in `ux-7684-11d7e122ce28e`, `ux-7684-11f007403bdc` and `ux-7684-1211a6e6ed85a`. R10, R11, R27 and R29 remain nonblocking for the final workflow pass. **Released 7684 to the programmer.** All review runs ended, reset their viewports and closed their own sessions. I left the owner’s session and all Shiny processes untouched. Johannes decides when Slice 6 begins.

## 16 December 2026 · 7687 · `m12-integrated-6c03ed9846d6`

**Blocked for owner handover by M12-UX-R30, R31 and R32.** I verified the exact build and LightLogR 0.10.3 in the rendered footer of [7687](http://127.0.0.1:7687/). These are visible results on the local IZTECH examples and labelled simulations. The programmer checks numerical parity and benchmarks separately.

### M12-UX-R30 · High · A custom ratio is presented as melanopic DER

On **Simulated · Mixed intervals**, add **Spectrum → Melanopic DER**, choose Temperature over Activity, calculate, then swap the two inputs and calculate again. At 390 × 844 the numerator still says **Melanopic EDI** above Activity (counts) and the denominator **Photopic illuminance** above Temperature (°C). The saved table says **Melanopic DER · ACTIVITY / TEMP**. The numerator and denominator codes follow the saved calculation, but the scientific label contradicts them. The workbench also offers **MDER by reading** for this pair.

Keep both selectors open to arbitrary numeric channels. Label their roles plainly. When using other inputs, identify the result as a custom ratio and show the actual numerator, denominator and units with the saved result and detail. Preserve the standard melanopic label for the corresponding pair. Retest a swap, a return to the standard pair and a pending edit. The distinction must survive a custom name.

### M12-UX-R31 · High · The inspected hour keeps changing after keyboard selection

On **Simulated · 1 s**, choose Single hit, set M1 to ≥ 1 and calculate. Expand A and open **3 January 2025** in Visualize. Starting at 00:00 in **Inspect interval**, type `06` quickly in the focused native selector, then leave it alone. At 1366 × 768 I saw 06:00–07:00 selected. The selector and **Inside this interval** repeatedly switched between 01:00 and 06:00 during a ten-second observation with no more input. The displayed mean switched between 0 and 0.0002778. The oscillation continued through **All readings**, **Cell means** and a change to 4 January, where the observed count changed between 3,600 and 3,599.

Keep the final hour choice stable across redraws. Repeat the fast prefix and a slower selection, then switch detail and day. The selector, highlighted interval, mean and observed count should agree and remain steady without another hour choice. The hour already switched in Automatic before the first change of detail.

### M12-UX-R32 · High · The fixed column can hide leading digits on a phone

In **Shortened days** calculate, check **One table without summaries** and sort TAT1000 highest first. At 320 × 700 scroll the table all the way right. S012 on 25 April has **25.3 lx** on desktop. Only **5.3 lx** is readable beside the fixed Person and period column on the phone. For M2 the remaining space can show just **min**. At 390 × 844 the complete 224 min value and its heading require different scroll positions. This risks reading a plausible wrong value.

Give the metric at least enough space for its whole value and unit, even if the person column has to wrap or scroll on the narrowest screens. Recheck the first and last columns, the active sort, exclusions and returning from a date.

### Evidence to retain on 7687

- **Sort, bars and R29.** At 1445 × 1200 I opened Weekend and S002 and sorted TAT250 high first. In the flat table, click and Enter on TAT1000 cycled from S012 on 25 April at 224 min through S006 on 21 February at 0 min to the original order starting with S002’s excluded 7 January. The 224 min bar filled its track beside a shorter TAT250 bar for 311 min. Weekdays and weekends sorted together. At 1366 × 768 the 25 April link opened the matching person and date in Visualize. Back restored focus to the date and M2 highest first. Turning summaries back on restored the separate M1 sort and S002’s expanded weekend. **R29 closed.** The caption now assigns the zero explanation to **0 min** for time by level.
- **Intervals, inputs and warnings.** On Mixed intervals, Single hit ≥ 1 showed A 45 s, B 1.5 min and C 30 min on 3 January. On 4 January all showed 0 min with separate observed time. Switching to Temperature kept the prior results, warned about retained thresholds and cleared the warning on Calculate. The Temperature pulse at ≥ 10 °C showed 360 min for A on the 3rd, with 45 s sampling in Timeline. Changing to −1.5 °C ran one card and reused three. Spacing issues distinguished changed, duplicate and uneven timestamps. Gap check identified B at 00:45 UTC with Prepare and exclusion available.
- **Ratio mechanics.** Swapping inputs retained the old pair until Calculate, then reused the other three cards. The open detail for A showed Temperature and Activity at 00:00:00 and 00:00:45, both explicitly undefined for zero denominators. For B with Activity over Single hit the 3rd had one defined ratio, the 4th explained why none was available. See R30 for the label.
- **Repeated edits and isolation.** I used the shelf, opened and escaped the lower picker, reopened it and added a second threshold. Calculation 2 ran two and reused three. I left M4 Settings open with a custom name and M5 edited from 650 to 675, added M6 and switched to Mixed intervals. After independent additions there, IZTECH restored the draft, saved 650 result, open Settings and S002 dates with M2 highest first. Removing M4 kept M5 and M6. The next addition was M7. Calculation 3 ran three and reused three. Returning to Mixed intervals restored its Activity calculation and flat M1 sort.
- **Day profile.** Automatic explained the 65,000-slot rule. All readings revealed the spike at 06:00, Cell means showed an averaged point, and Back to Metrics returned to the original date and Calculation 1. R31 prevents relying on the selected hour. I did not test a step that does not divide the day or independently time card insertion.

**Evidence and release.** Fresh R 4.6.1 and Chromote 0.5.1 sessions used Shiny 1.15.0. Under `/private/tmp/m12-ux-intervals/`, see `ux-7687-1657b33c16b27/Jratio-07-narrow.png` for R30, `ux-7687-175c65a4af3e6/hours.log` for R31, and `ux-7687-16d7a55b27e17/Jnarrow-03-edge320.png` and `ux-7687-175c65a4af3e6/J20-04-desc.png` for R32. I repeated timed-out steps in fresh sessions. **Released 7687 to the programmer.** All review runs ended, reset their viewports and closed their own sessions. I left 7684 and all Shiny processes untouched. R10, R11 and R27 remain for the later workflow pass.

## 16 December 2026 · 7688 · `m12-integrated-c4d062182fb6`

**Superseded for the final width check.** I verified the [7688](http://127.0.0.1:7688/) footer in fresh sessions. The following evidence carries forward to the programmer’s one-file CSS revision on 7689.

- **R30 closed.** Mixed intervals → Spectrum → Melanopic DER now offers **Numerator** and **Denominator**. Temperature over Activity showed **Median ratio** with **Temperature (°C) / Activity (counts)**. Ratios by reading named the channels, units and zero denominators. A pending swap kept the saved pair until Calculate. Afterward the order reversed and one card ran, three were reused. Returning to the two standard lux channels restored MDER. A separate run with the name **Pair test** retained the selected units and order after both changes.
- **R31 closed.** On Simulated · 1 s, Single hit ≥ 1 → A → 3 January, typing `06` quickly kept 06:00–07:00 steady for ten seconds. Automatic, All readings and Cell means retained that hour. The interval showed 3,600 readings and mean 0.0002778 on the 3rd, then 3,599 and zero on the 4th. Typing `13` and then `06` returned to those 3,599 readings with no further oscillation. Back to Metrics focused 3 January.
- **Alignment passed.** On Simulated · 1 min I used Prepare → Add step → Time & sampling → Aggregate, 5 minutes, Mean and available readings. Floor, Nearest and Ceiling each previewed, applied and reopened as the same single step with the latest alignment. The displayed prepared counts were 576, 577 and 577. Help explains exact clock marks, halfway readings and a possible move to the next date. Ceiling and the explanation fit at 390 × 844. Back in Metrics the context and calculation both showed 5 min.
- **Explicit gaps passed.** On Spacing issues, applying five-minute Floor aggregation left 2,111 bins and two sampling warnings, including a missing 00:45 timestamp. Prepare explained why empty bins were skipped. Adding Gaps → Choose an interval → **300 seconds** after Aggregate previewed and applied 191 gap rows, with no shifted timestamps or removed rows. Metrics revision 2 gave three calculated cards for four people, six complete days, one included partial and one below 80%. The default dominant interval also worked in a separate run.

**Released 7688.** The checks used rendered text, controls and screenshots in isolated R 4.6.1 and Chromote 0.5.1 sessions. The first runner reported a temporary script parsing error after recording all three completed journeys and closing those sessions. I repeated the ratio journey with a custom name and verified the explicit gap setting in a separate completed run. Saved captures under `/private/tmp/m12-ux-intervals/` include `ux-7688-3e15f024205/hours.log`, `ux-7688-a7d2a12df7c/Jalign-*`, `ux-7688-17b231e27111/JratioFocus-*` and `ux-7688-1ac8f1863ff/Jspace-*`. Values are screen readings. The programmer owns numerical checks.

## 16 December 2026 · 7689 · `m12-integrated-da485eb73be7`

**Blocked for owner handover by M12-UX-R33. R30–R32 are closed.** I verified the [7689](http://127.0.0.1:7689/) footer and checked the Shortened days table at 320, 390, 768, 1024, 1200, 1366 and 1440 CSS pixels. I carried forward the unchanged 7688 journeys above.

**R32 closed.** With classic scrollbars at 320 × 700 and 390 × 844, moving across the flat table now shows each whole heading, number and unit. For S012 on 25 April I could read 311 min, 224 min and **25.3 lx**. The first row in original order explained the exclusion below 80%. On the narrowest screen participant IDs wrap and only one metric fits at a time.

### M12-UX-R33 · High · Back to Metrics hides the focused date behind the sticky table heading

1. On **Shortened days**, Calculate, select **One table without summaries** and sort **TAT1000** highest first.
2. From the sort button, Tab through M3’s link and sort control to S012 **25 April 2025**. The outlined link is visible. Enter opens the correct day in Visualize.
3. Press Enter on **Back to Metrics**. Focus returns to 25 April but the sticky heading completely covers the link and its row. The first readable date is **23 April**. Tab exposes 23 April. Shift+Tab hides focus on 25 April again.

I reproduced this at **320 × 700, 390 × 844 and 1366 × 768** on 7689. After the view settled, the 25 April link occupied the top 45 px on the narrowest screen and the top 22 px at the other widths, underneath **Person and period**. Pointer return also hid the first date. The user can lose their place or read the adjacent day’s result.

Keep the focused row in the visible area below the sticky heading on return and reverse Tab. Preserve the active sort and the date. Retest the first and a later date, including the scrollable phone table. Evidence is in `ux-7689-16171114158c/Jnarrow-*` and `ux-7689-195d7422d461/Jfollow-*` under the same temporary directory. Compare arrival, return, Tab and Shift+Tab.

**Released 7689 to the programmer.** All review runs on both builds have ended. I reset the temporary viewports and closed only my review sessions. All Shiny processes and the owner’s session were left untouched.

## 16 December 2026 · 7690 · `m12-integrated-be2e2877a992`

**Accepted for Johannes to try. R33 closed.** I verified the exact [7690](http://127.0.0.1:7690/) footer in fresh review sessions. This retest covers the flat table and Visualize return. I carried forward the unchanged R30–R32 and Prepare checks above.

- **Route.** On Shortened days, Calculate → One table without summaries → TAT1000 highest first. At 320 × 700, 390 × 844 and 1366 × 768 I tabbed to the first result, S012 on 25 April, and the sixth, S005 on 24 January. Enter opened the matching person and date in Visualize each time. Enter on **Back to Metrics** brought the original link visibly into focus on all six returns. Calculation 1 and **M2 · Highest first** persisted.
- **Keyboard and values.** From 25 April, Tab reached 23 April and Shift+Tab restored 25 April. From 24 January I moved both ways to 22 April and 4 March in the sorted list, then back. All three widths kept the focused dates visible. Desktop showed 311 min, 224 min and 25.3 lx for the first row and 202 min, 104 min and 15.7 lx for the sixth. I could read the full level values in the narrow table. At 320 px the returned date sits at the top edge and the participant and value can be just above the viewport. Bring the whole row into view where space permits in the final workflow pass.

### M12-UX-R34 · Medium · Reverse navigation to the sort controls on phones

At 320 and 390 px, with the table panned to M3, keep pressing Shift+Tab from the first date through the M3 sort and card link to the TAT1000 sort. The fixed **Person and period** column covers that focused button. The sort status stays visible. Desktop exposed the focused button. This is separate from the corrected date return and does not block this trial. In the final workflow pass, scroll focused headings clear of the fixed column on both forward and reverse navigation. Keep the date, person and active order available.

**Evidence and release.** Local captures under `/private/tmp/m12-ux-intervals/` are in `ux-7690-20af303b62f4` for 320 px and `ux-7690-243718f81112` for 390 px and desktop. Compare `Jfollow-03-return*`, `08-later-back*`, `12-later-prior*` and `13-header*`. I started the second session fresh after the first runner encountered the covered sort button while changing width. **Released 7690 to the programmer.** Both sessions closed and their viewport overrides were cleared. I left all servers and owner sessions untouched. This verdict covers the Slice 5 trial only.

## 16 December 2026 · 7692 · `m12-integrated-d1c09fbc6448`

**Accepted for Johannes to try. R34 closed and R33 remains closed.** I verified the [7692](http://127.0.0.1:7692/) footer and repeated the Shortened days flat-table journey in a fresh headless Chrome session at **320 × 700** and **390 × 844**. Earlier evidence carries forward for the unchanged paths.

- From the dates I used Shift+Tab through the M3 controls to **TAT1000**. At both widths the active button, downward arrow and focus outline came fully into view beside the fixed column. Continuing to TAT250 and then tabbing forward to TAT1000 worked. At 320 px on the reverse pass the right edge grazed the last letter of the minute unit. All digits were readable and forward Tab exposed the full unit.
- The first and sixth rows opened the matching days in Visualize. On all four returns, the participant, focused date and a labelled result were visible together. The phone table brought **TAT250** into view, showing **S012 · 25 April · 311 min** and **S005 · 24 January · 202 min**. Calculation 1 and **M2 · Highest first** stayed active. Returning to TAT1000 showed **224 min** for the first row. Both directions between adjacent dates kept focus visible.

**Released 7692 to the programmer.** The review session closed and its viewport override was cleared. I left servers and owner sessions untouched. Captures are under `/private/tmp/m12-ux-intervals/ux-7692-2add7e8b6eb1/`, including `Jfollow-03-return*`, `Jfollow-08-later-back*`, `Jfollow-13-header*` and `Jfollow-15-second*`. This is the Slice 5 trial verdict. The separate final styling and workflow review remains owner-gated.

## 16 December 2026 · 7693 · `m12-integrated-128dd210a060`

**Accepted for Johannes to try.** I verified the [7693](http://127.0.0.1:7693/) footer and LightLogR 0.10.3. The new controls, grouped charts and built-in example worked. R35 and R36 are nonblocking for this trial.

- **Day profile.** From the six-day IZTECH table, S011 → 16 April 2025 opened the matching recording. At 1564 × 950 the two joined sets of buttons for **Show as** and **Compare with**, both **Overlays** and the help button fit on one row with the date and detail. I tried Points, Line, Boxplots, all selected recordings, no comparison and other dates. Arrow keys switched options, Tab moved between groups and Space toggled Photoperiod. This sample lacks prepared solar and state data. The notices explained the respective location and state-column requirements. I tested those notices and recovery, not populated overlays. The controls wrapped in intact groups at narrower widths, including 1060, 768, 390 and 320 px. At 320 px the recording selector shortened the text, with the full selection available below it. Back restored the 16 April link.
- **Grouped charts.** On Shortened days, TAT250 × TAT1000 distinguished weekday and weekend by colour and complete and partial days by shape. I also selected Participant, Day of week and Local date. Many dates have similar colours, so the point details are useful for exact identification. The legend and the single regression for **All pairs** remained separate. Complete days only changed 57 of 60 pairs to 54, with three hidden and three unavailable. The displayed Pearson r changed from 0.425 to 0.413. Distribution dots and stacked histograms followed the colour choice. The participant key scrolled at 320 px.
- **Selection and return.** The 22 April weekday point for S013 opened the matching Visualize day. Back restored the point, grouping and focused link. With the participant filter set to S002 I selected the 12 January weekend triangle, **18 min · 1 min · Partial**. Back at 390 × 844 restored the triangle, regression, link and five pairs. Limiting to complete days cleared that selection and its link, updated the line and showed four pairs, one hidden and one unavailable.
- **Built-in example.** Session datasets → LightLogR test data (small) → Load selected example → Dashboard → Metrics. The selected `sample.data.environment` showed Europe/Berlin, 10 s and 30 s. The three starter cards produced six complete dates per recording and the scatterplot showed 12 of 12 pairs. On 29 August 2023, Environment showed 804 min, 767.5 min and 633 lx. Participant showed 96.8333 min, 43 min and 5.57 lx. Their 00:00–01:00 profiles showed 120 of 120 and 360 of 360 readings respectively. Both returned to the selected date. These are visible UI readings. The programmer’s daily, pooled and generated-code checks remain separate.

### M12-UX-R35 · Medium · Describe the sample’s two IDs accurately

The built-in example’s Overall row says **2 people · 12 days** and explains person weighting, but its two rows are **Environment** and **Participant**. For this example, describe the two recordings and how they contribute so a reader can distinguish the combined mean from personal exposure. Retain the current calculations and the separate ID filters.

### M12-UX-R36 · Low · Day profile hover help can obscure Back to Metrics

At 1564 px, click **Points**, leave the pointer there, then use an arrow key and Tab to move to **Compare with**. The Points hint remains over **Back to Metrics** at the far left. Escape did not dismiss it, moving the pointer did. Keep the hint near its own control and clear it on Escape or when keyboard focus moves. The return link works after the hint clears.

**Evidence and release.** Fresh R 4.6.1 and Chromote 0.5.1 sessions used the local fixtures only. I repeated the chart and example routes after the first runner waited for a hidden table and tried Metrics before the example finished opening. The completed checks and screenshots are under `/private/tmp/m12-ux-intervals/` in `ux-7693-462daa90e23/Jday-*`, `ux-7693-4ab12e35cd8/Jcharts-*`, `ux-7693-4ab12e35cd8/Jload-*` and `ux-7693-4cfd76c1f5ac/Jselect-*`. Point selection used a pointer. R27 remains open for keyboard selection. **Released 7693 to the programmer.** All review sessions closed and their viewport overrides were cleared. I left servers and owner sessions untouched.

## 16 December 2026 · 7694 · `m12-integrated-8b1e7e173985`

**Accepted for Johannes to try. No new blocker.** I verified the exact [7694](http://127.0.0.1:7694/) footer and used a fresh 1366 × 768 session. From Session datasets I loaded **LightLogR test data (small)**, opened Metrics, replaced the starter cards with **Timing and rhythms · 5** and calculated. The context showed `sample.data.environment`, Europe/Berlin, 10 s and 30 s, with the 80% minimum.

- Both Environment and Participant showed **24 h of 24 h** for every date from 29 August through 3 September 2023. Half-dose time, light-weighted time and M10 were populated on all 12 dates. On the 29th I read 13:54:38, 13:54:42 and 14,400 lx for Environment, and 16:52:54, 15:32:39 and 212 lx for Participant.
- Separate recording rows showed **144 h of 144 h** and **6/6** for each. The displayed IS and IV were 0.813 and 0.174 for Environment, 0.322 and 0.518 for Participant. Filtering to each ID exposed the matching complete details at 30 s and 10 s respectively. The flat table explained why daily and recording-level columns have dashes on different rows.
- Returning to the grouped table and pressing Calculate without edits kept the open dates and showed **Calculation 1 · No changes · All 5 reused**. My runner waited for a new calculation number and timed out. The final screen confirmed the intended reuse.

**Released 7694 to the programmer.** The session closed and its viewport override was cleared. I left servers and owner sessions untouched. Evidence is under `/private/tmp/m12-ux-intervals/ux-7694-51023f267601/`, including `Jload-11-all.txt`, `Jload-15-detail-*` and `Jload-stop.png`. I checked visible eligibility and results. The exact starting offsets, numerical parity and generated episode code are the programmer’s R checks. R35 and R36 carry forward.

## 16 December 2026 · 7695 · `m12-integrated-8eac230b2956`

**Blocked for owner handover on R37.** I verified the [7695](http://127.0.0.1:7695/) footer. In a fresh session I loaded **LightLogR test data (small)** from Session datasets and chose Metrics → Choose preset → Timing and rhythms · 5 → Replace cards → Calculate.

### M12-UX-R37 · Blocking · Up to date still looks and behaves like an enabled control

At 1366 × 768 the label changed to **✓ Up to date** after all five cards finished. The button stayed teal, including away from hover after opening dates and filtering to Environment and Participant. The browser reported that `metrics-w2-calculate` did not match `:disabled` and had no `aria-disabled` value. A pointer click left calculation 1 intact. I saw the same enabled state after restoring M6, after calculating 8 h and at 390 × 844 after editing 8 → 10 → 8 h. Only the icon and label distinguished the two button states on the phone.

Grey out and disable the button when the saved settings match. Keep that state through filtering and restoration. Re-enable Calculate on a valid change. Retest both the initial dataset and this sidebar-loaded example.

- **Draft and recovery.** Editing M6 from 10 to 8 h offered Calculate and identified the saved M10 results as previous. Restoring 10 h recovered the current label without a new run. Entering 0 h showed the 1–23 h requirement and kept calculation 1 visible. Correcting to 8 h and calculating showed **M8 mean** and **Calculation 2 · 1 calculated · 4 reused**.
- **R examples.** The text explained that row numbers follow the original order of the prepared data. Daily and recording examples showed 30 s for Environment and 10 s for Participant. I inspected the visible examples. The programmer owns numerical and generated-code verification. R35 and R36 carry forward.

**Released 7695 to the programmer.** The review session closed and its viewport override was cleared. Servers and owner sessions were untouched. Evidence is under `/private/tmp/m12-ux-intervals/ux-7695-687262ef730c/`, including `button.log`, `Jload-12-filter-Environment.png`, `Jload-13-code-*.txt`, `Jload-17-reason.txt` and screenshots 19–22.

## 16 December 2026 · 7696 · `m12-integrated-b52417a16271`

**Accepted for Johannes to try. R37 closed.** I verified the exact [7696](http://127.0.0.1:7696/) footer. At 1366 × 768 both the initial IZTECH calculation and **LightLogR test data (small) → Metrics → Timing and rhythms · 5** showed a grey **✓ Up to date** button. The browser reported the native disabled state on both. Opening dates, filtering to Environment and returning to all participants preserved it.

- **Activation and keyboard.** I pressed Calculate twice in quick succession on the preset. The button was already disabled and read **Calculating…** at the second press. I saw one completed run, **Calculation 1 · 5 calculated · 0 reused**. Shift+Tab from Shared measurement reached Calculate before the run and after editing M6 to 8 h. With current results, including after reverting to 10 h, reverse and forward Tab skipped the disabled control.
- **Recovery.** In the first session, after reverting to 10 h, the field showed 0 and then 8 while the card still read M10 and the button remained disabled when the runner tried to continue. I repeated the sequence in a fresh session, waiting for the visible feedback at each edit. The delay did not recur. At 0 h a disabled **Calculate** and a 1–23 h warning appeared alongside the saved run. Correcting to 8 h enabled the teal button. **Calculation 2 · 1 calculated · 4 reused** showed M8 and the grey current state. At 390 × 844, 8 → 10 → 8 h switched the button and the **View results** / **View previous results** link together.

**Released 7696 to the programmer.** Both review sessions closed and their viewport overrides were cleared. I left servers and owner sessions untouched. Evidence is under `/private/tmp/m12-ux-intervals/` in `ux-7696-6ef59604c7b` and `ux-7696-71525cd45b7f`, including both `button.log` files and the second session’s screenshots 17–22. This check covers the visible run count and controls. The 7695 R example evidence and the existing nonblocking R35 and R36 carry forward.

## 16 December 2026 · Slice 6 · 7697 · `m12-integrated-340994588cd7`

**Blocked for owner handover on R38.** I verified the Slice 6 footer on [7697](http://127.0.0.1:7697/) and used fresh sessions. The compact library and the fixed Calculate bar improve the workflow. Keep this direction and make the validation feedback travel with the edit.

### M12-UX-R38 · Blocking · The disabled Calculate button loses its explanation during a long edit

On the ten-person IZTECH example, choose **Typical metrics · 15**, replace the cards and calculate. Open Settings on **M16 · Darkest window · midpoint** near the bottom. Change Window from 5 to 0 h and Tab out. At 1366 × 768, 1600 × 1000, 390 × 844 and 320 × 690 the fixed bar shows a grey **Calculate**, **Last calculation** and **View previous results**. The card says L0. The two messages explaining the 1–23 h limit sit off-screen at the start of the cards and results. The old L5 result remains correctly labelled. A user has to leave the field to find out why calculation is unavailable.

Show a short correction beside the offending field or with the visible action, identifying the card and the valid range. Keep focus visible when the message appears. Check 5 → 0 → 5 and 5 → 0 → 4, including keyboard navigation on the phone and access to the saved run. Compare `Bottom-invalid-{1366,1600,390,320}.png` with `Bottom-top-invalid.png` under `/private/tmp/m12-ux-intervals/ux-7697-8d614d76da1/`.

### Before and after the workflow changes

I compared the same routes at normal zoom against the supplied 7696 captures in `/private/tmp/metrics-flow-7696` and `/private/tmp/flow-7696.log`. Only 7697 was open for testing. The compact library replaces the permanent shelf with six category shortcuts. **Add a metric** above or below the cards opens the full list. **Choose preset** remains beside the shortcuts. The source, applied preparation, groups and time zone sit in the same place as in Summary. The Dashboard minimum is linked. The first table shows the measurement, grouping, thresholds, units and period before any R details.

| Viewport | Accepted 7696 | Candidate 7697 |
| --- | --- | --- |
| 1366 × 768 | With results, the third card extended below the screen. Overall just fit. | All three cards, Overall and the first person fit. S002 starts at y = 716 instead of 799. |
| 1600 × 1000 | Overall began at y = 692. Four full person rows fit. | Overall begins at y = 611. Five full rows and most of the sixth fit. |
| 390 × 844 and 320 × 690 | Calculate began at y = 759 and 825. The smaller screen needed a scroll to start. | Calculate begins at y = 515 and 513. It stays accessible during long edits. View results skips the remaining cards. |
| M16 expanded on all four | Calculate scrolled away. At 1366 × 768 the results were entirely above the edit. | Calculate stays at the top. On both monitors the saved midpoint and settings are visible alongside the edit. Narrow screens retain separate cards and results. |

- **Original question.** Summary and Metrics both showed 149.5 min overall and 52.8 min for S002 at ≥250 lx. On 8 January 2025 the measured 24 h gave 44 min at ≥250 lx, 32 min at ≥1,000 lx and 6.84 lx for 13 h total. On 10 January, 0 lx came with the explanation that no positive level was reached for 13 h. Changing M2 to 750 lx refreshed one card and reused two. Overall changed from 41 to 54.5 min for M2. At both monitor heights Enter opened S002 on 7 January in Visualize. Back restored the date, expanded person and 750 lx. Tab and Shift+Tab moved between 7 and 8 January.
- **Long comparison.** Typical retained the previous results until Calculate. With 15 cards, the 5 h midpoint stayed labelled 03:25 during the 4 h edit. Calculate gave 02:57 with one calculated and 14 reused. Focusing M16 then M15 and following the column link brought M16 back below the fixed bar. In the invalid-value exercise, 5 h restored **Up to date** and 4 h enabled Calculate. After refreshing at 320 px, Tab reached **View results**, Enter moved to Results and Tab reached **Back to cards**. I found no covered controls while tabbing through the expanded settings in either direction.
- **Shortened recordings.** At 80%, complete-only means switched 149.1 to 149.7 min. In Scatterplot, 57 pairs became 54 with three partial days hidden and three unavailable. The partial selection cleared. S002 alone showed four complete, one partial and one unavailable. At 320 px the flat table sorted by TAT1000, showed S012 on 25 April at 224 min and returned from Visualize to this date with the order intact. Shift+Tab through M3 reached the visible M2 sort. At 390 px Tab moved forward through the headings and dates.
- **Timeline in dark mode.** Table → Open timeline → S002 → 8 January → Selected hour → 11:00 kept the daily counts of five pulses and six uninterrupted episodes separate from the hour. The busy state retained the previous calculation. Enabling continuation added ⇥ to the draft, then updated M6 with two cards reused. The selected hour survived the calculation and a 390 px Visualize visit. Tab reached M4. Focus on the series and the link from Table both worked.

### Earlier findings and remaining limits

- **R10 and R11 closed.** At 390 px Enter immediately followed by Tab reached the appended threshold for M4 and again for M6. Escape restored the opener. Keyboard activation of Spectrum reached Melanopic DER and Escape restored Spectrum. At both phone widths **Ratios by reading** now puts local time beside the entire ratio, including 00:00 and 0.861861 for S002 on 7 January. The two source readings still need horizontal scrolling.
- **R27 closed for the keyboard route.** Using type-ahead in **Inspect point** on the shortened sample, I selected S002 on 12 January. Tab reached named links for melanopic EDI and photopic illuminance. I opened the photopic profile on desktop and the melanopic profile at 390 px. Both returned to the chosen link with the selection intact. Distribution also offered a date link. This headless driver did not advance either the native Inspect point or the ordinary recording filter with ArrowDown alone. The verified keyboard path used typing, Tab and Enter.
- **R35 and R36 closed.** The LightLogR example explicitly describes two recordings, weighting per recording and how to see personal exposure alone. Both IDs had six usable days in Timing and rhythms. On 29 August the flat table showed Participant’s full **96.8333 min** at 320 px. At 1564 × 950 Points help stayed near its control, Escape dismissed it, and arrow then Tab moved the hint to Compare with without covering Back to Metrics.
- **R39 · Low · Return focus touches the viewport edge.** On the first date return at both monitor sizes and the 390 px Timeline return, the focused link began at y = 0. The label remained readable, but the top of the focus outline was clipped. Leave a small margin around the restored link and retain the person and date context where possible. The chart and flat table returns had room for the outline.

**Evidence and release.** I used fresh R 4.6.1 and Chromote 0.5.1 sessions, Shiny 1.15.0 and LightLogR 0.10.3. I also sampled the populated workbench at 768, 1024, 1200 and 1440 px. I inspected the visible results and state changes. Direct numerical parity remains the programmer’s R check. The comparison used only local recordings. I repeated checks after early runner assumptions about inline shortcuts, loading, native selectors and duplicate dates. The sample runner stopped after both IDs when it requested the former “All participants” caption. I verified the new “All recordings” wording and tested invalid edits separately on the long preset.

Screenshots, rendered text and focus logs are under `/private/tmp/m12-ux-intervals/`. See Flow `ux-7697-80346545a890`, Bottom `ux-7697-8d614d76da1`, Ratio `ux-7697-840552c081a0`, ChartKeys `ux-7697-84d523009fe3`, Recover `ux-7697-8a02b65a2bf`, Sample `ux-7697-85ef75f29605`, Time `ux-7697-8e607d6e7b35`.

**Released 7697 to the programmer.** All review sessions closed and their viewport overrides were cleared. I left servers and owner sessions untouched. Retest R38 on an identified revision before owner handover.

## 16 December 2026 · Slice 6 retest · 7699 · `m12-integrated-3ff6730078d8`

**Accepted for Johannes to try. R38 and R39 closed.** I verified the exact [7699](http://127.0.0.1:7699/) footer and LightLogR 0.10.3. I repeated the changed paths on the local ten-person IZTECH example. The comparison with the accepted baseline and unchanged journeys from 7697 carry forward. No remaining blocker for the owner trial.

- **R38.** Before the first calculation, M16 at 0 h showed the 1–23 h correction beside disabled Calculate on the laptop and at 320 px. Correcting to 5 h enabled the first run. With a saved run at 1366 × 768, 1600 × 1000, 390 × 844 and 320 × 690, 5 → 0 → 5 h showed the same correction, kept **View previous results** accessible, then restored **Up to date** on calculation 1. Tab and Shift+Tab kept the focused controls clear of the expanded bar. At 0 h I opened the saved 5 h result by pointer and keyboard. It still showed 03:25 and explained which settings it used. Changing to 4 h enabled Calculate. Calculation 2 showed 02:57, one calculated and 14 reused.
- **Phone navigation.** After **View previous results** at both phone widths and **View results** after refreshing at 320 px, Tab reached **Back to cards**. Enter revealed the shared measurement, grouping and entire first card. Keyboard focus returned to the selected metrics section. Tab moved through the results link and shared choices to the first card.
- **R39.** After Visualize, the focused S002 date link for 7 January started about 128 px below the top at all four sizes. Tab reached 8 January and Shift+Tab returned. The dark Timeline returned to 8 January, 11:00–12:00 at 390 and 1366 px, with the same margin, five pulses and six episodes. The full outline is visible. Its bottom edge sits close to the metadata below it. Moving focus to M4 and back worked.
- **Flat table.** At 390 and 320 px, Tab and Shift+Tab exposed the whole M2 heading, TAT1000 sort and ≥1,000 lx threshold. At 390 px Enter sorted highest first. Opening S012 on 25 April and returning preserved the selected date and order. Moving back to TAT1000 showed the full 224 min and the descending arrow.

**Evidence and release.** Fresh R/Chromote sessions used only 7699. Two initial checks timed out together and a further runner closed Overall while the dates were appearing. I repeated the checks sequentially, allowing the open rows to settle. The completed checks passed. Long interruptions in the capture timestamps make the displayed elapsed times unsuitable for assessing speed. See `/private/tmp/m12-ux-intervals/` under `ux-7699-950e595a2185` for pre-run correction, `ux-7699-972574e4ba3c` for saved results and recovery, and `ux-7699-9f0d1f4f1b6` for returns and sorting, including screenshots and focus logs. **Released 7699 to the programmer.** All review sessions closed and their viewport overrides were cleared. I left servers and owner sessions untouched.

## 17 December 2026 · Slice 6 retest · 7701 · `m12-integrated-0f90503d81b0`

**Accepted for Johannes to try.** I verified the [7701](http://127.0.0.1:7701/) footer, chose **Typical metrics · 15** on the ten-person, six-day IZTECH example and calculated all 15 cards. No new blocker. Unchanged paths carry forward from 7699.

- **M12 layout and Focus.** At 1358 × 1089 and 1366 × 768 the closed card matched M11 and M13 at 100 px high. **From (lx)** and **Under (lx)** stayed side by side at 390 × 844 and 320 × 690 without page overflow. Pointer selection isolated M12. An early phone capture still showed the previous selection after Enter. In a fresh 390 px session I used Shift+Tab from the lower bound to **Focus** and let each change settle. Both Enter and Space selected M12 and restored the overview on the next press. The button stayed visible.
- **Bounds and recovery.** Settings explained that Between includes the lower bound and excludes the upper. The saved Overall showed ≥1 to <10 lx and 149.8 min during the edit. Switching to At or above and back preserved 2 and 8. Calculate showed 102.5 min for ≥2 to <8 lx. On the phone, 9 to <8 disabled Calculate with the correction beside it and kept **View previous results** available. Tab and Shift+Tab reached both bounds. Correcting to ≥3 to <15 lx gave 159.3 min in the focused result.
- **Independent dark windows.** Both cards started at 10 h with wrap enabled. Overall showed **L10 log mean ↻** at 0.631 lx and **L10 log midpoint ↻** at 03:34. Editing M14 to 8 h gave **L8 log mean ↻** at 0.336 lx and preserved M16. Editing M16 to 6 h on the phone gave **L6 log midpoint ↻** at 03:43 and preserved M14. Draft names followed each edit while saved values waited for Calculate. Each of the four revised runs reported one calculated and 14 reused. The preset offered ordinary card edits with no separate 5 h option.

**Evidence and release.** These are visible UI readings. Direct numerical parity remains the programmer’s R check. Screenshots, rendered text and logs are under `/private/tmp/m12-ux-intervals/ux-7701-50302998611e` and `ux-7701-55b52cae7edf` for the keyboard repeat. **Released 7701 to the programmer.** Both R/Chromote sessions closed and cleared their viewport overrides. Servers and the owner session on 7699 stayed untouched.

## 17 December 2026 · Slice 6 retest · 7703 · `m12-integrated-31e13544db10`

**Accepted on the reviewed paths.** I verified the [7703](http://127.0.0.1:7703/) footer and used the local ten-person IZTECH example. The additional duplicate-name check belongs to 7704. Unchanged paths carry forward from 7701.

- **Timeline.** At 1366 × 768 I chose **Episodes and smoothed light**, calculated and opened Episode boundaries, Readings and R for S002 on 8 January. All three stayed open through day, event zoom, 11:00 → 12:00 → 11:00 and 9 January. The R examples followed the day. Boundaries kept their **Whole period** label. Readings started at 00:00 for the day, 11:03 for the 8 January event window and the selected hour for hourly views. The picker and arrows were all 40 px high and appeared only for **Selected hour**.
- **Phone.** During a concurrent session startup, one capture showed the previous hour after changing views. I repeated the route separately at 390 × 844 and waited for the displayed readings. The dropdown changed 11:00 to 14:00, the arrows moved to 13:00 and back, and 9 January kept 14:00. Closing Episode boundaries left it closed while Readings and R stayed open. Zoom started at 11:47 for that day and switching back restored 00:00.
- **Card numbers and links.** At 1358 × 1089, removing M1 kept TAT1000 focused as M1. Its result link returned to the 1,000 lx card. Adding a third card at 500 lx calculated one and reused two. The focused M3 link reached the new card by keyboard. Removing the middle card left its saved **P2** result alongside M1 and M2 on desktop and phone until Calculate reused both survivors. Replacing with Typical showed M1 through M15 and the previous P1 and P2. After calculating, deleting the first card and calculating again, M1 through M14 remained with all 14 reused.
- **Charts.** Inspect point and pointer clicks put a larger black ring around the selected dot in Distribution and Scatterplot. Clicking adjacent scatter points exposed separate S013 and S012 day links. Selecting the S011 ×2 dot at 465 min exposed both 15 and 16 April with separate links. The two dates and ring were also legible at 390 px.

**Released 7703 to the programmer.** All four review sessions closed and cleared their viewport overrides. See `/private/tmp/m12-ux-intervals/` under `ux-7703-62faf792b2a`, `ux-7703-67351dec3b2d`, `ux-7703-64f0697b54c3` and `ux-7703-6942256e24cb` for the desktop Timeline, phone repeat, numbering and chart checks respectively. This was an interface review. Numerical parity remains the programmer’s R check.

## 17 December 2026 · Slice 6 retest · 7704 · `m12-integrated-5e94d4263e6c`

**Accepted for Johannes to try.** I verified the exact [7704](http://127.0.0.1:7704/) footer in a fresh IZTECH session. The unchanged Timeline, navigation and chart checks carry forward from 7703. No new blocker.

At 1358 × 1089 I added a second TAT250, calculated four cards, focused **TAT250 (M4)** and removed M2. The duplicate became **TAT250 (M3)** on the card, in the focused result and in the scatterplot choices. Enter on the M3 result link returned to that same duplicate. The overview and chart kept the removed TAT1000 as **P2** until Calculate reused all three remaining cards. Removing the original TAT250 left P1 and TAT250 (M2) distinguishable in the previous results. After Calculate the two survivors were reused. M2 read **TAT250** with no suffix and showed 149.5 min on desktop and at 390 × 844.

**Released 7704 to the programmer.** The review session closed and cleared its viewport override. I checked visible identity, links and reuse. Internal settings storage remains the programmer’s check. Evidence is under `/private/tmp/m12-ux-intervals/ux-7704-6b307678343a`. Servers and the owner sessions on 7699 and 7701 stayed untouched.

## 17 December 2026 · Slice 6 final chart review · 7705 · `m12-integrated-17e8981112e7`

**Accepted for Milestone 12 closeout.** I verified the exact [7705](http://127.0.0.1:7705/) footer. The clipped ×4 label is fixed. Unchanged paths carry forward from 7704.

- On the ten-person IZTECH example I replaced the cards with **Episodes and smoothed light**, calculated and chose **Distribution → Pulses ≥250 → Dots by person → Coverage**. The first-row S002 ×4 was fully visible above the black selection ring at 1366 × 768, 1600 × 1000, 390 × 844 and 320 × 690.
- At 1366 and 390 px, clicking the S003 ×2 point gave links for 7 and 10 January. Clicking S002 at four pulses gave separate links for 7, 10, 11 and 12 January. On the phone, Enter on the third link opened S002 on 11 January in Visualize. Back to Metrics restored all four links, the selection and focus on 11 January. The desktop round trip from Inspect point restored 7 January.
- Switching between Scatterplot, Histogram and dots worked on desktop and phone. The histogram showed participant-days and pulses with readable axes.

**M12-UX-R40 · Low, nonblocking.** In the same preset’s Pulses versus Episodes scatterplot, some repeat counts at two to four pulses overlap dots or each other at 1366 and 390 px. The two adjacent S012 ×2 labels in Distribution also touch at 320 px. Consider staggering crowded labels or showing the repeat count with the selected point when labels cannot fit. See `Counts-wide-scatter.png`, `Counts-scatter.png` and `Rings-tiny.png`.

**Released 7705 to the programmer.** The first phone capture caught an unfinished redraw. I repeated the clicks after the chart settled in a second fresh session. Both R/Chromote sessions closed and cleared their viewport overrides. Screenshots, links and focus logs are under `/private/tmp/m12-ux-intervals/ux-7705-74e23e9c2957` and `ux-7705-774c5a52e8a0`. I reviewed the rendered interface. No server or Git actions taken.

## 17 December 2026 · Slice 6 portability retest · 7706 · `m12-integrated-d8a0ea7e2fc8`

**Accepted for Milestone 12 closeout.** I verified the exact [7706](http://127.0.0.1:7706/) footer and calculated **Episodes and smoothed light** on the local IZTECH example. No new blocker. Unchanged checks and the low-priority R40 carry forward from 7705.

- At 1366 × 768, S002 on 8 January showed five pulses covering 47 minutes and six uninterrupted episodes covering 42 minutes. All six intervals were visible under Episode boundaries. The ≥250 lx threshold and ≤8 min allowance for pulse interruptions were legible.
- With equal weight per person, Overall showed 7.4 pulses and 11.6 episodes across ten people and 60 days. Opening S002 showed daily means of 4 pulses and 4.8 episodes over six days. The 8 January row agreed with Timeline.
- The S002 ×4 label cleared the selection ring at 1366 × 768 and 390 × 844. Selecting the four-pulse dot showed links for 7, 10, 11 and 12 January. After switching to Table and back, I selected the dot again. Enter on 10 January opened that date for S002 in Visualize. Back to Metrics restored all four links and keyboard focus on 10 January.

**Released 7706 to the programmer.** The fresh R/Chromote session closed and cleared its viewport override. Screenshots, labels and focus logs are under `/private/tmp/m12-ux-intervals/ux-7706-7f04705a2ef5`. These are interface observations. Numerical and package checks remain with the programmer. No server or Git actions taken.

## 17 December 2026 · Slice 6 addendum · `m12-integrated-62cbbd7c075a`

**Accepted for Milestone 12 closeout.** I independently compared both frozen copies under `/private/tmp` using R 4.6.1. All 139 paths matched the accepted `m12-integrated-d8a0ea7e2fc8` build. Of these, 138 files were byte-identical. Only `R/metrics-intervals.R` changed, from 5,148 to 5,147 bytes. The extra final line feed was removed, leaving one newline after the closing brace. Both files produced identical expressions with `parse(keep.source = FALSE)`. The 7706 review and nonblocking R40 carry forward. No browser, server or Git actions taken.
