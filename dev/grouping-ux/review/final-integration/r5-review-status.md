# Final integration review status

Candidate `m9-final-r5-12de90fd6c4e` at http://127.0.0.1:7538. Source `/private/tmp/llw-m9-final-r5-9m8e6olf/source`, index SHA256 `12de90fd6c4e43b039926d25260da4891c36da3a78b4b34ab716e63fc75fdc3a`. Independent hash audit:182 files, zero mismatches.

This is an interim status, not final release acceptance. The production integration source and browser findings below are closed. The exact package result, isolated GLC retry failure classification, performance sample and delivery records remain under review.

Independent R checks on the exact candidate:27 core boundary checks plus10 actual-app simulated-session checks passed. They verify conservative defaults and legacy readiness, explicit pooling, plot-only state isolation, current display preference preservation across Prepare Apply/Undo, full content-bound stale rejection, initial prefix context, settings round trip, group-color caption consistency, two-dataset retention, fresh-session isolation and no-dataset state. R4 browser navigation and applied-state evidence carries forward where runtime code is unchanged.

Finding state:

- M9-FINAL-R01: closed. Exact R5 source/R cases pass; R4 explicit legacy recovery and R5 capture16 top-of-page readiness are visible.
- M9-FINAL-R02: clean and dirty Group → Prepare journeys pass in R4 and navigation code is unchanged in R5.
- M9-FINAL-R03: stale effective metadata binding now rejected; valid plot-only/Prepare/Undo paths pass.
- M9-FINAL-R04: closed. Explicit initial semantic definition now enters prefix context; R5 captures01/22 expose Participant → Local date on the first step.
- M9-S6-UX-R18: closed. Both caption and note follow group coloring in R checks, and R5 captures17/18 show consistent Only-step On/Off captions and image descriptions.

R5 browser captures01–22 complete the bounded production journey, three added operations, Dashboard and metadata/history return, temporal preview, keyboard navigation, light/dark and route-containment samples. Captures13 at320/390/768 show the expanded dataset sidebar and are excluded as main-content layout evidence; capture21 at those widths supplies the closed-sidebar view. The final matrix uses measured CSS widths320/390/768/1024/1200/1440/1920. Historical fine-grained Slice6 matrices carry forward where unchanged. The dark-mode count badges are visibly subdued; this is a nonblocking cosmetic follow-up, not a measured contrast-compliance finding.

The R5 full package test run reports8739 passes,2 failures,5 warnings and3 absent optional-fixture skips. One failure is the old Dashboard expectation of “empty” for an uninitialized legacy record, which conflicts with the reviewed readiness contract. The other is an unchanged GLC retry lifecycle timeout, also seen in the earlier R3 run. These logs are retained; neither run is claimed as a clean package pass. An isolated exact-source retry check is being prepared before disposition.

Direct reviewer CUA inventory is empty. Browser work is reviewer-directed and programmer-operated in dedicated review tabs. Source and simulated-session evidence is independently executed by the reviewer and is not substituted for visible acceptance.

R4 capture11 is transitional, not a settled plot-Apply pass;13 proves the applied pooled preference after return. Capture14 contains the correct legacy readiness AX but the JPEG is scrolled below the content. Captures15/16 show the explicit pooled recovery. No duplicate Apply is inferred or requested.
