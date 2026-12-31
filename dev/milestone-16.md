# Milestone 16 · Matching, recording overview, typical days and light responses

The normal `LightLogWeb()` launcher includes ten approved slices, 1–7
and 9–11. Slice 8, spectral integration and reconstruction, remains
deferred. The app opens with Import. Visualize opens on Exposure map.
The review recordings and saved demonstration projects stay outside
the app.

## Add columns to a recording

In **Prepare → Add step → Add matching columns**, choose the source first.

- **CSV or Excel table** accepts CSV, XLS and XLSX files up to 1 MiB.
  Select the sheet for a workbook. Check the header, identifier columns
  and preview before mapping keys. Store IDs such as `001` as text. The
  table can contain 2–40 columns and 1–12,000 data rows, up to 120,000
  data cells. The decimal mark applies to all columns read as numbers.
- **Another file group** uses a GLC package inspected in this session at
  the recording's exact revision. Check the participant, group and fields
  before choosing **Read selected group**. For a daily match, you can
  keep just `daytype2` and derive the local date from `wake`. The app uses
  the wake timestamp to obtain the date and keeps the selected fields,
  recording key and derived date. The shortcut accepts small tables up
  to 1 MiB. For fixed-interval sensor streams use a CSV or Excel table.

Choose how the rows should match.

| Method | When to use it | What to check |
| --- | --- | --- |
| Join by keys | Add a site by participant or a diary value by participant and date. | The source needs a unique row for each combination of mapped keys. |
| Attach states | Label a sleep window or a period when a device was off. | The start is included and the end excluded. Uncovered times stay unknown. |
| Align measurements | Match another sensor by exact, nearest, previous or next timestamp. | Check both clock settings, the tolerance, ties and reuse. |

For a change log, the app groups the source by the mapped keys and uses
`LightLogR::sc2interval()` to construct intervals. Each change sequence
needs a closing marker. Explicit intervals go straight to the interval
checks. Both routes use `LightLogR::add_states()` within the mapped groups.
A state can label an existing gap row. It creates no observation and
leaves the missing light value unchanged.

A tie means one recording time lies equally close to two source times.
**Earlier reading** and **Later reading** decide which source time to use.
Reuse means two recording times would take the same source reading.
Reduce the tolerance or explicitly allow reuse. When reuse is on, count
filled recording slots separately from independent source readings.

Review the matched and unmatched counts before **Apply**. The recording
keeps its rows. Later steps can filter on the added columns. If a move
would put a filter before the step that supplies its input, Prepare keeps
the current order and explains the dependency. When a compatible original
input is available, changing to that input requires confirmation.

## Compare recording spans and inspect gaps

Choose **Visualize → Overview**. Each line connects the first and last
prepared timestamps of one recording. The circle marks its start and
the square its end. **Calendar dates** shows when recordings overlap.
Use **From start** to align their starts and compare elapsed durations.
**Display groups** selects which recordings appear. Each page shows up
to 15 recordings.

Orange marks show explicit gap rows and, on regular clocks, absent
scheduled timestamps within the recording. Short gaps appear as ticks.
With irregular timing the view marks only known gap rows. Changing
**Measurement** updates the counts. A missing measurement at a recorded
timestamp leaves the recording line intact.

Select a time on a line or use **Participant** and **Local date**.
Purple marks the selected local date on either axis. **Select gap start**
jumps to the beginning of a gap. **Next gap** cycles through multiple
gaps. **Open day profile** and **Check coverage** follow the same
recording and date.

## Read a typical day

Choose **Visualize → Typical day** and select a participant, a grouping
level and member under **By group**, or **Everyone**. The view uses the
selected people, dates, measurement and day coverage. Each local clock
interval starts with one median per recording and date. Parallel
recordings are combined by their median within each participant-day.

- **Equal per participant-day** is the group default. Each eligible
  participant-day with a value at that time contributes once.
- **Equal per person** first takes each person's median across eligible
  dates at that time. Each person with data then contributes once.

The line defaults to the median. Minimum, mean and maximum use the same
contributions. Central percentage bands use equal tails. Standard
deviation bands are centred on the mean and use the sample standard
deviation. Both describe spread. With fewer than three contributions the
bands have a gap. With one or two the line continues. A measured zero
counts, while an empty interval has no point.

The colour strip shows contributing dates or participant-days, including
when the line weights people equally. For example, two people can supply
13 participant-days and still give only two values for the bands. Select a
time on the strip or curve to inspect its contributors and open a date in
Day profile or Timeline. **Inspect interval → Whole day** removes the
marker and summarises the eligible daily medians with the chosen weighting.

## Calculate daily responses

In **Metrics → Response**, supply melanopic EDI and photopic illuminance
in lux. For nvRC, enter the habitual sleep onset in local time. That
assumption applies to everyone on the card. Comparisons also require a
complete reference date. A daily result requires a regular 24-hour day
with every scheduled pair present and non-negative. Reused source
readings are ineligible. The ordinary coverage threshold is separate.

**Continue across days** is on by default for new response cards. An
uninterrupted part of a previous day can supply history even if that date
has no daily result. A gap or a change in participant, recording, applied
group, clock offset or sampling interval breaks the history. Grouping by
date also separates days. Clear the setting to restart at local midnight.
The daily integral or peak uses only the displayed date. Open either
input in Visualize to inspect that day and use **Back to Metrics** to
return to the response.

## Save and reproduce the analysis

Review the stored fields before sharing a project or analysis. A file
match retains the parsed sheet, including unselected columns. A GLC
match retains the selected data and provenance. Disabled steps can still
contain source data. Projects preserve the last regular Visualize chart.
Temporary visits from Metrics or Summary leave that chart in place.
**R & Quarto** exports the last view inspected in Visualize.

For Overview, replay restores the display groups, recording, date
and time axis. The selected recording determines the page. Figure
exports include the page range and key. The editable analysis also
includes the start, end and counts for each recording on that page.

## Integration checks

The project lock and application manifest include `readxl` 1.5.0,
`cellranger` 1.1.0 and `rematch` 2.0.0. Verification used R 4.6.1,
LightLogR 0.10.3, glcdp 1.3.0 and Shiny 1.15.0. The package check used
`R CMD check --no-manual`. Tests requiring local worker sockets or
development fixtures ran separately. The source archive checked after
Slice 11 had SHA-256
`1052229cf7b32275621b340d80787301f0dabc9a06d06cabc4cf1ac6ec55e0ef`.

| Project | Prepared rows | Checks |
| --- | ---: | --- |
| Paired sensors | 11,520 | One-minute alignment, states, diary and response curves |
| Four people | 214,592 | CSV and Excel matches, filter and saved bands |
| Thirty people | 298,368 | 298,248 one-minute bins plus 120 gap rows, site profiles and weights |

The project checks reopened each recording, replayed its recipe and
compared the exported R and Quarto results with the app. HTML reports
were rendered separately. The GLC integration check used a verified
local package at a fixed revision. Live registry access and deployment
were outside this verification. Headless Chrome and WebKit covered the
normal file chooser, switching sources, applying matches, inspecting
the whole day and returning to the applied step.

For Slice 11, the Overview checks compared recording spans, gap
boundaries and counts with the prepared rows in R. On 29 October 2023
in Berlin, two recordings each had 60 explicit one-minute gap rows.
The gap ran from 02:00 +0200 to 02:00 +0100. Showing both UTC offsets
distinguishes the two occurrences of 02:00. The checks also covered
project replay, PNG, SVG and PDF figures, exported R, a rendered Quarto
analysis and the HTML report.
