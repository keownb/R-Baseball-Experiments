# Notes back on AUDIT_REPORT.md

December 4, 2026. Every claim was checked against the code and against the data behind the live
build before anything was changed. "Fixed" means shipped in build 202612041042 (commit cdad9d9).

## Confirmed and fixed

| Claim | What the check showed | Fix |
|---|---|---|
| Supplemented All-Stars lose `teamID` | True. The MLB Stats API recipient carries a team; for 2025 it matches Lahman's club for all 81 selections. | Rows carry the club; a cache without it is rebuilt; new data check. No chart was affected yet: the three traded 2026 All-Stars (Rutschman, Arraez, Griffin) each rank on one club only. |
| FanGraphs duplicate check can never fail | True. | Rewritten (one row per player, season and club on every franchise; no row repeated). See "What the report missed" for what this led to. |
| Schedule scaling for a post-Lahman season | True, latent. Summed games started per club reproduces Lahman's schedule in 122 of 125 seasons. | Post-Lahman seasons use it. 2026 comes out at 162, so nothing changed. |
| No FanGraphs freshness check | True. | Latest season must match Baseball-Reference's plate appearances and starts within 1% per club (failure after the season, warning during it); every file must hold the rows FanGraphs reported; `build.json` records when the season's files were last committed (file times are useless here: they are checkout times). |
| Swapped `sprintf()` arguments | True. | Fixed. |
| Live verification skips FanGraphs | True. | Per source: two fixed charts plus three random ones, plus all five pages, retried for two minutes. |
| Brittle font regex | True. | Font-agnostic. |
| Zoomed click-to-navigate | True, and worse than described: at any zoom other than 1x, 0 of 30 teams resolve correctly. | `getBoundingClientRect()`, as suggested. 90 of 90 test points correct at 1x to 5x. |
| `team_breakdown.html` in the grid click | True but harmless: Cloudflare's redirect keeps the query string. | Extensionless anyway. |
| Two-way players in the DH pool | True. DH pool SD drops from 2.68 to 1.76 in 2021 and 2.45 to 1.74 in 2022 once Ohtani's pitching WAR is out. | Position-player pools use batting-feed WAR; pitcher pools unchanged. |
| About: two-way sentence, postseason sentence | True. | Rewritten. |
| About: SP/RP "for that franchise", DH "more DH than fielding games" | True. | The sentences now say what the code does (career-wide on the grid; more than a third of games at DH). Whether the code should change instead is with Brice. |
| Changelog: 1901-02 Orioles, "text is selectable" | True (both sentences were mine). | Corrected. |
| Dead CSS, stale `onerror` text, unused constants, stale comment | True. `select:disabled` was unused in both pages, not one. | Removed / fixed. |
| Clipboard | True, but `.catch()` alone would not help: on plain http `navigator.clipboard` is undefined, so the call throws before there is a promise. | Guard plus fallback prompt. |

## Confirmed, left for Brice to decide

- DH threshold: the arithmetic is right (one third, not one half). Matching the code to the words would
  move 50 top-5 entries out of their panel and 38 in, including Frank Thomas to first base by 12 games
  (959 DH, 971 in the field with the White Sox). That is a choice, not a typo fix.
- Grid lines across absences: 408 player-club lines across the 66 views, 38 in the default view.
- SP/RP career-wide on the grid: 35 of the 300 top-5 entries in the 1901 SP and RP views would change.
- Career-wide fielding position: 54 of 904 top-5 entries in the 1901 position views would change.
- First season has no width: 261 of 1,622 top-player stints open with a season at +1 sigma or better.
- Trade years: 428 top-player seasons are split between clubs; 35 would change by a full sigma.
- Zoom reset on toggles, self-hosting panzoom, the og:image, the unused CSVs, tests, client-side rendering.

## Wrong or overstated

- John Smoltz is SP on both pages (466 starts in 708 games with Atlanta). Dennis Eckersley is the
  reverse of what is written: RP on the grid for every club (361 starts in 1,071 career games), SP on
  the Boston, Cleveland and Cubs breakdowns. Wade Davis is RP on the grid and SP on the Rays
  breakdown, but ranks on neither.
- "Shohei Ohtani is labeled (P) on a Position Players chart": no pitcher is in any Position Players
  top five (0 of 900 rows, both sources). Ohtani ranks 11th among Angels and Dodgers hitters in the
  1998 view. He is labelled (P) on the Angels' All Players charts for 1993 and 1998, where 19.6 of his
  34.6 WAR is batting; that is the real labelling question.
- Pure DHs "silently dropped": 15 players in history with no fielding record anywhere, -1.5 WAR
  combined, one of them with two seasons for a club (Herb Washington). "(NA)" appears on no chart.
  The build already stops if such a player has 0.5 WAR in the newest season or 3 in a career. Giving
  them a position was tried and backed out: its only visible effect was to remove Joey Meyer's
  gap-year line from the Brewers' DH panel, because a two-game player "beat" him in 1989.
- The `<!-- WRITEUP -->` comment is a deliberate placeholder.
- Era carry-over and "series won only" are rules Brice chose on November 1; the report treats them
  fairly, but they are not open.
- `perl -pi` dirtying tracked HTML on every build: true, and it is the record of what is live. Cloudflare
  already serves the charts with `max-age=0, must-revalidate`, so the `?v=` stamp is belt and braces.

## What the report missed

- **St. Louis Maroons on the Cardinals' FanGraphs charts.** FanGraphs files both St. Louis clubs of
  1884-86 under `STL`. FanGraphs plate appearances for the Cardinals were 2.07x, 1.93x and 1.82x
  Baseball-Reference's in those seasons, and Fred Dunlap and Orator Shafer were highlighted on the
  live chart. Fixed, with a plate-appearance agreement check over all 2,894 franchise-seasons.
- **The 3-year rolling mean mixes the 60-game 2020 season with full seasons.** 2020's outfield mean is
  0.62 WAR; the smoothed value used is 1.32. Only 24% of qualified 2020 players come out above
  average (49% against the season's own mean), and 2019 and 2021 are flattered. Same in 1981 and
  1994, smaller. Not changed yet.
- **75 "best in gap years" lines have no label** on every linear-scale chart of 19 team/source
  combinations (ggrepel `max.overlaps = 5`; 73 before today, the Cardinals fix crowded out two
  more). Not changed yet.
- **Pitchers' batting WAR is on the team pages' SP/RP panels but not in the grid's pitcher views.**
  Walter Johnson is 168.4 on one and 155.4 on the other; Bob Lemon is a top-5 Cleveland starter on
  one page only. 18 of 300 top-5 entries differ.
- **The line-width scale stretches to each chart's own maximum.** 22 of the 60 team charts have no
  +4 sigma season, so their widest line means something less than it does elsewhere.
- Both pages download the default chart (the `<img src>` in the markup) before the requested one.

## Later on December 4: what Brice decided, and what changed

Shipped the same afternoon:

- **Fielding position per club** (report 2.1), on both pages. The position played most for that
  franchise; the career position only when a player never took the field for the club. On the team
  pages 51 of 1,311 highlighted players changed panel or were displaced by someone who did
  (Baseball-Reference; 48 of 1,307 on FanGraphs), and about one in nine "best in gap years" lines
  changed with them.
- **Starter or reliever per club on the grid, and pitchers' own batting WAR counted there**
  (report 2.1, and the pitcher-hitting gap listed under "what the report missed"). Brice chose to include the hitting on both pages. The
  two pages now take every classification from the same four functions; for the 22 franchises
  founded since 1901 the grid's starter and reliever top fives equal the team pages' entry for
  entry (110 of 110, totals included; 17 to 38 of 110 totals matched before).
- **Grid lines across absences** (report 1.4): line broken per stint, a dotted flat connector over
  the missing seasons, the return season drawn as its own rise. 414 player-club pairs across the
  66 views.
- **Shortened seasons in the rolling mean** (missed by the report): a neighbouring season's mean is
  scaled to the season's own length before averaging, when the two schedules differ by more than
  3%. 323 of 1,267 position-seasons moved (2019-21, 1980-82, 1993-96, 1917-20, 1971-73, 1960-61,
  1903-04, and the 19th century); every other one is bit-identical.
- **DH threshold** (report 1.1): charts unchanged, the text now states the one-third rule.

Your centring for the season intervals (each season on `[t - 0.5, t + 0.5]`) is the version now
mocked up for Brice. One departure: a season's award markers and its postseason line stay on the
tick `t` rather than `t + 0.5`, because a vertical line at 1995.5 reads as either year, and the
tick is the one place that is unambiguously that season. Your two checks hold in the mock: the left
limit is the first season minus a half, and a returning stint starts from the player's running
total with the franchise (cumulative WAR is kept per player and position, not per stint).

Still open with Brice: how to label the gap-year lines (upright names, a switch for them, or moving
the drawing to the client), the season intervals themselves, and the smaller items in 8 and 9.

## December 4, evening: both open designs decided and built

Brice said yes to both: your centring for the seasons, and upright names on the gap-year lines with
a switch for them (built by letting the page switch layers of one SVG, not by more files).

- **Seasons centred on their year** (your `[t - 0.5, t + 0.5]`), on both chart families. Award
  markers and postseason lines stay on the tick. One-season stays of top players are rises, not
  dots. Both of your checks hold in the build (left limit is the first season minus a half; a
  returning stint starts from the running total). Things that fell out of drawing every season:
  - grey lines on the team pages now pass through every season. They used to skip the seasons
    flagged "best in gap years" and cut straight across them (Matt Cain's grey line on the Giants'
    page ran up to 12 WAR below his total), and a one-season stay drew nothing;
  - every stint's first season now has a z-score width. Larry Hisle's 1978 becomes the widest
    season on the Brewers' chart, which rescales that chart (the width scale is per chart; that is
    still the open "common width scale" item);
  - seasons with no pool (a club DH's seasons before 1973) borrow the nearest pool instead of
    being dropped from the z-score charts (Cooper 1972, Blomberg 1972).
- **Shipped together, not one after the other.** A fresh-eyes review of the centred build alone
  found it made the old flat gap-year labels worse: they sit at the end of a gap line, which is now
  exactly where the next top-five line starts (labels on a top-five line 291 -> 426 on the
  Baseball-Reference linear charts, hidden award markers 145 -> 190). The upright names remove
  those labels, so the two changes went out as one build.
- **Names.** One upright name per run, just above the middle of its own line. When a top
  player's label is in the way a name moves along its run (seasons and half-seasons, nearest the
  middle first, seasons with a postseason line last); with no clear spot above the line (a label,
  or the top of the axis on the log scale) it goes just below the line; and as a last resort it
  starts above the label (401 of 6,336 names on the linear charts, 6 on the log charts; below the
  line: 14 and 47). The top players' labels are not moved for a name's sake. ggrepel only decides where they go at
  draw time, so each team chart is drawn twice: once to see where the labels landed, once with the
  names moved off them. I first tried the opposite (feeding ggrepel points along each name so the
  labels would give way): it pushed labels onto lines, and with thousands of points ggrepel's
  half-second time limit made the output depend on machine load.
- **Layers.** One SVG per chart with awards, postseason and names each in `<g class='lyr-...'>`
  groups, hidden with CSS. The groups come from marker points drawn before and after each layer
  and replaced with tags after svglite writes the file; a layered file with its tags removed is
  byte-identical to the plain render (checked for all 372). 1,488 chart files became 372.
- Also fixed on the way: the legend row ran off the right edge on z-score charts with both
  overlays on; `--no-refresh` builds silently re-downloaded feeds once the cache was 12 hours old;
  and on the grid page a drag ended as a click (the page summed `e.detail.dx/dy` from Panzoom's
  change events to tell the two apart, and those events carry no such fields, so releasing the
  mouse after a pan opened whichever team was under the pointer). The page now measures how far
  the pointer travelled between press and release.
- **Speed of the inline charts**, measured in headless Chrome 158 (GPU raster, 1440x900 at 2x)
  with the same wheel and mouse sequence sent to the old `<img>` page and the new one, on five
  charts: every frame drawn on both (60 a second, none dropped on the new page), a chart switch
  drawn about 40 ms after the request on both, a toggle about 30 ms with nothing loaded. The
  inline chart costs more main-thread time per frame (about 5 to 8 ms instead of 2 to 6, of a
  16 ms budget). Not measured: Safari, Firefox, phones.

Found and not fixed (Brice's call): Lahman's All-Star table misses selections (Zack Greinke has
2009, 2014, 2015 and 2017 but not 2018 or 2019), so some All-Star dots are missing from the charts.

## 2026-12-05: the QA has been rebuilt and is ready for your audit

The checks that decide whether a rebuilt site may be deployed were rebuilt against a written
standard, after your reading of its first draft. They are not in this repository but in the
folder beside it. Start at `/Users/keownb/baseball/qa/FOR_NEON.md`: the one command, the map
from each criterion to its code and its self-test cases, what I most want attacked, what is
missing or untried, and a table of what became of each of your points.

Nothing has been deployed since build 202612042320 (commit 0cfd56e) and nothing in this
repository has changed since. The label fix is on hold: your suggestions for the cause (obstacles
for ggrepel, a smaller label footprint) are being compared with the mover on the same twelve
charts, by rules written down beforehand in `/Users/keownb/baseball/bakeoff/PROTOCOL.md`.

## 2026-12-05, evening: the repairs are live (build 202612052123, commit b8d86c7)

Published at 21:26 on Brice's go-ahead and, as you advised, without waiting for the revision of
the review: the repairs that move no label. The legend follows the switches; one-season stays are
no longer grey rises on the team pages; the old per-overlay chart addresses redirect
(`docs/_redirects`, 1,116 rules); a page opened from disk shows its chart; Panzoom 4.5.1 is served
from `docs/vendor/`; a flat line is "replacement-level play"; the team page has its own link
preview. The changelog entry of December 5 says the same to readers.

How it was checked
- **Before.** The graded build (`/Users/keownb/baseball/fix-build-2026-12-05/candidate1/`, QA run
  `qa/runs/candidate1b`) passed every mechanical criterion: A1 to A4, B1, B2, all of C (no label
  and no name moved on 372 charts), D1 372 of 372, D2 24 of 24, E1 to E8, G1 to G5. The blind
  review failed on its own whole-chart control (`qa/DEFECTS_FOUND.md`, 37 to 42), a fault of the
  review, so that run's verdict stays FAIL on paper. The page checks were repeated at phone size
  with touch in Chromium (`evidence/PHONE_CHECK.md`).
- **What was published** is a fresh `./build.sh --no-refresh` in the repository with the graded
  patch applied, then `./build.sh --from-stage --deploy`. No data refresh, so that what went out
  is what was graded (the cached feeds are from 13:28 the same day; the data cache's 321 files
  have the same hashes before and after). Against the graded build: all 372 chart files, the 132
  data files, the four pictures, the five other pages and the library file are byte-identical; the
  two chart pages differ in the build stamp only; the build records differ in times and in
  `fg_feed_date`, which a tree outside git takes from file times and the repository from the
  files' last commit (the published value is the one the site had before). The machine was busy
  with other renders during this build (load average over 100): ggrepel's half-second limit did
  not change one label.
- **After.** build.sh's own live check (build.json, five pages, the library, ten charts, one old
  address). Beyond it: 60 old chart addresses drawn at random all answer 301 to their chart, 40
  charts drawn at random are byte-identical on the live site, and the QA's page test
  (`qa/checks/pagetest.js`) run against the live address passes 91 of 91 checks; run the same way
  just before the deploy it passed 41 and failed the 50 that the repairs are for (E1 16, E3 2,
  E5 32).
- **Not checked:** Safari, Firefox, a real phone.

For the label work: the site's files as they were before this deploy are kept read-only in
`/Users/keownb/baseball/baselines/live_202612042320/` (the options of the label test were built on
that code and are measured against it); the files as published now are in
`/Users/keownb/baseball/baselines/live_202612052123/`.

## 2026-12-06: the label fix, two data corrections and two phone fixes are live (build 202612060832, commits 004d6e4 and 32191f4)

Brice's instruction of this morning: "I want to do all the fixes and then one deploy." So this is
ONE build and one deploy holding everything that was open and approved.

1. **The label fix** (commit 004d6e4): the routine that moves a top player's label off the things
   it hides (`label_repair.R` and its calls). The boxes are as they were; the slimmer boxes of
   the label test are not in it. It is option O1 of the label test
   (`/Users/keownb/baseball/bakeoff/RESULTS.md`) with one fix made afterwards, "O1j"
   (`bakeoff/notes/O1j.md`): a moved label's connector is tested over its whole length, so that it
   cannot newly touch another player's line in its last 4 pt (the two Toronto charts, 'Danny
   Jansen', which section C caught on the whole-site build of O1).
2. **Eight All-Star selections added, two put on the right club** (`allstar_corrections.csv`,
   applied in `supplemental_data.R` where AllstarFull is loaded): the 8 rows MLB's list has and
   Lahman lacks (`/Users/keownb/baseball/allstar-gaps/REPORT.md`), and Walker 1947 and Seaver 1977
   on the club they had been traded to before the game. Nothing is removed (1945 stays).
3. **Season-length weights in the three-year average of the positional mean**
   (`franchise_war_functions.R`, step 6): each season counts by its number of games. 323 of
   1,404 positional means per source change, all next to a season of another length; the rest
   are bit-identical. The largest change around 2020 is 0.15 WAR (DH 2019).
4. **Two phone fixes in the chart pages**: the chart no longer loads pushed down inside its frame
   (Panzoom's reset with `contain: 'outside'` at a start scale above 1), and the hint above the
   chart speaks of dragging and pinching on a touch screen. Left alone: a finger on the chart
   still moves the chart, not the page (`touch-action: none`), which is a design choice.

Your pair "tighter boxes plus obstacles" was run once (O13 and O13b in RESULTS.md): the lowest
hard totals of all options on the twelve charts (65 and 67 against 132 live), but more lettering
hidden than live (24 and 27 labels against 18) and 32 and 38 labels worse on a hard measure,
because every label is laid out again. The protocol's rule (nothing may get worse on a hard
measure) puts it out. The tighter box stays a question of look for Brice; it is not in this build.

What the label fix does, whole site (372 charts), against the site as it was (build 202612052123)

| | before | with the label fix |
|---|---|---|
| MVP and Cy Young markers with a label over part of them | 707 of 6,513 | 462 |
| All-Star dots under a label | 5,859 of 71,426 | 4,912 |
| labels with part of their lettering hidden | 154 of 32,694 | 113 |
| gap-year names not beside their own line | 824 of 25,344 | 119 |
| gap-year names crossed by a connector | 38 | 0 |

1,450 labels and 766 names moved, in 279 charts. A label with no clean place stays where it is
(Brice's decision 2 of December 5), which is why 462 markers are still partly covered.

How it was checked, in two steps
- **Step 1, the label fix alone** against the live site: candidate
  `/Users/keownb/baseball/fix-build-2026-12-05/candidate2/` (one patch against b8d86c7; the site
  built from it in `tree/docs`), QA run `candidate2/qa_used/runs/candidate2` with the revised QA
  as it stood at 22:09 on December 5 (`qa_next` after its second job; self-test 251 of 251) and
  the declaration `declared/label_move_2026-12.json`, written before the candidate was built:
  A1 to A4, B1, B2, all of C label by label (0 elements worse on any measure, hard or soft; no
  accepted trade-off was needed), D1 372 of 372, D2 24 of 24, E1 to E8, G1 to G5 PASS. C look:
  88 labels now stand 18 to 26 pt from the end of their line on a connector. Built again in the
  repository, every chart was byte for byte the candidate's.
- **Step 2, the two data corrections and the phone fixes** on top, against step 1's files
  (`candidate2/tree/docs`): prepared in `/Users/keownb/baseball/fix-build-2026-12-06/`
  (`data_fixes/` and `phone_fixes/`, each with its patch, notes and evidence). The QA's
  quick stages (files, labels, pages) on that build, run
  `candidate2/qa_used/runs/batch_2026-12-06` with the declaration
  `declared/data_fixes_2026-12.json`: A1, A2 (372 charts, 168 byte for byte the label build's; 9
  other files differ, all declared), A4, C zero, C budget, E1 to E8, G1 to G5 PASS, H 0 problems.
  A3 FAIL by the format (see the gap below), so that run's verdict reads FAIL. B1, B2 and C1 to C8
  SKIP: with the data declared changed the QA does not compare element by element. So the 204
  changed charts were compared element by element with the QA's own reader
  (`fix-build-2026-12-06/label_diff.json`): 113 All-Star dots added and 26 removed, in 98 charts;
  every label and name stands where it stood except 'Maicer Izturis' on 3b_1993 (both sources),
  which stepped 4.5 pt off Figgins's new dot (`figgins_label.png`); no label or name is worse on
  any other measure. 14 of the 113 new dots stand partly under a label that stood there before
  and did not move (three of them in `new_dots_under_labels.png`); on the whole site 4,926 of
  71,513 dots are now under a label, against 4,912 of 71,426. The second render (section D) was
  not run for this step.
  The changelog's entry had two sentences wrong (it said Waitkus is on no chart; he is drawn on
  the Phillies' breakdown as a best-in-gap-years line, which carries no award markers, and so is
  Seaver on the Reds'); both were corrected after the QA run and before the deploy.
- **The verdict of both runs is not PASS**: the review by eye (section F) was not run on either.
  Brice was told so before he chose to publish. By eye there is only what the building session
  looked at: for the label fix six places (`candidate2/pictures/before_after.png`, the two longest
  moves and one more) and the two default charts whole; for step 2 the pictures in
  `fix-build-2026-12-06/` (`batch_before_after.png`, `figgins_label.png`).
- **After the deploy**: build.sh's own live check (build.json, 16 files, one old address).
  Beyond it: all 519 files the site serves fetched and compared byte for byte with `docs`
  (`fix-build-2026-12-06/live_compare_all.txt`; the other 11 are the nine old files
  `.assetsignore` keeps out, that file and `_redirects`); the QA's page test against the live
  address, 91 of 91 checks (`live_pagetest.txt`); at phone size (headless Chrome told to be a
  390 x 844 phone, the probe the fix was tested with, pointed at the live address:
  `live_phone/live_phone.json`) both pages have the chart's corner on the frame's corner as
  loaded, after another chart is chosen and after Reset Zoom, a finger drag to the left pans the
  chart, and the hint is the touch one. After a change of window size the chart is still off by
  8 to 12 px until the next reset, as before (no handler for it). The published files are the ones the QA run read, except the build stamp
  (build.json and the two chart pages) and the changelog's two corrected sentences
  (`published_vs_checked.txt`).
- **Not checked**: the blind review; Safari, Firefox, a real phone (the phone fixes were measured
  in headless Chrome told to be a phone).

A gap of the QA this showed (for `qa/DEFECTS_FOUND.md`): a declaration cannot say "the data
changed" when no published data CSV differs (the All-Star table and the positional means are not
in `docs/data*`), so A3 fails by construction for a change like step 2; and added dots or changed
line widths can only be declared as the broad kind OTHER.

The files as published now are kept, read-only, in
`/Users/keownb/baseball/baselines/live_202612060832/`; the site as it was before is
`baselines/live_202612052123/`.

## 2026-12-06, afternoon: no "(P)" on the pitchers charts is live (build 202612061304, commit aeeae5f); build.sh keeps a stage's stamp (commit 171143d)

Brice's decision of this morning: "Yeah obviously drop it on the pitcher charts." One build, one
deploy, made by a new session (the old thread handed over at 11:43).

1. **The tag** (`franchise_war_functions.R`): " (position)" is appended to a label only where the
   chart's labelled players have more than one position. So the 12 pitchers charts
   (`plots*/pitchers_*.svg`) lose " (P)", the all-players and batters charts keep their tags, and
   the single-position charts never had one.
2. **A last resort for a covered name, on the pitchers view only** (`label_repair.R`;
   `LAST_RESORT_VIEWS` in `pipeline_jobs.R`). ggrepel lays the shorter labels out afresh. The
   first build of the change (202612061100, never published) left three names newly behind
   another label: 'Frank Tanana' (14.4 pt) and 'Rube Waddell' (16.9 pt) on `plots/pitchers_1901`,
   'Bronson Arroyo' (1.7 pt) on `plots/pitchers_1993`. Traced: it is ggrepel's own deadlock (the
   same for seeds 1 to 8), and the mover takes a clean place or none. Of the 2,882 places it
   tried for the Tanana pair, 2,740 were too far from the label's own line, and the rest failed on
   a line newly touched, on standing in the open away from its point, or on a link past an
   All-Star dot or across a line; the near places had gone before that (dot clearance, another
   label, another line's end).
   The rule: where one label covers more than 0.5 pt of another's lettering (your
   HIDDEN_TOLERANCE) and neither has a clean place, the two are asked again for a place by the
   end of the label's own line (6 pt from its point at most, or as far as ggrepel drew it) where
   it MAY lie on a player line or an All-Star dot. Everything else holds: other labels, MVP and Cy
   Young markers, gap-year names and lines, other players' line ends, every connector rule. A
   place costs its distance, plus the points of line newly under the label, plus 10 for each
   All-Star dot newly under it; the label with the cheaper place moves. Two earlier versions
   that let the label go further were dropped after pictures: they gave the far-off label on a
   long connector that Brice turned down on December 5.
   It moved 4 labels: 'Mark Langston' (LAA) and 'Rube Waddell' (OAK) on `plots/pitchers_1901`,
   'Luis Castillo' (CIN) on `plots/pitchers_1993`, 'Matt Cain' (SFG) on `plots_fg/pitchers_1969`.
   Scope: the other 120 grid charts and the 240 team charts do not have the rule. Measured on
   those 120 from saved first-pass layouts, NOT built (`fix-build-2026-12-06b/probe/`, `sim.R`,
   `summ.R`, `sim_v3_all.rds`): it would free 69 of the 86 names another label hides by 3 pt or
   more, by moving 81 labels on 57 charts; All-Star dots under a label 4,180 -> 4,211; no MVP or
   Cy Young marker newly covered. Whether they get it is Brice's to say.

The 12 charts against the site as it was (build 202612060832), counted by `tools/proof.py` with
the QA's reader and measures frozen at `fix-build-2026-12-06b/qa_used` (`proof_build3.txt`):

| | before | now |
|---|---|---|
| MVP and Cy Young markers under a label | 78 | 63 |
| labels with lettering hidden by another label | 12 | 1 |
| labels cut off by the panel or below zero | 1 | 1 |
| All-Star dots under a label | 483 | 404 |
| labels with more than 2 pt of player line under them | 582 | 540 |
| connector crossings | 49 | 26 |
| connectors through another label, marker or name | 134 | 75 |

Whole site (`checks/budgets.py` on the published copy, `budgets_lowered.txt`): MVP and Cy Young
markers under a label 462 -> 447 of 6,513, All-Star dots 4,926 -> 4,847 of 71,513, labels with
lettering hidden 113 -> 102 of 32,694. No class went up.

6 labels are worse on a hard item, each a Cy Young marker newly under a label where ggrepel put
it: 'Drew Rasmussen', 'Curt Schilling', 'Zack Greinke', 'Jordan Zimmermann' (two markers) on
`plots/pitchers_1901`, 'Blake Snell' on `plots/pitchers_1998`, 'Mitch Keller' on
`plots_fg/pitchers_1993`. Brice on that, December 6: "I don't super care about the award
markers so I'm fine with that change." No name is newly hidden. The one name still partly hidden
on the 12 charts is 'Mark Gubicza' (KCR, `plots/pitchers_1901`): 2.7 pt, 17.7 pt before.

How it was checked
- **Not through the QA's gates.** As you advised on December 6 (question 1), a change of what
  labels say stays outside the declaration format; the 12 charts were compared directly, labels
  paired by panel and player. No grading run was made.
- **Files**: the built site against `baselines/live_202612060832`, 530 files each
  (`files_build3.txt`): 510 byte-identical (all 360 other charts, every CSV), the two chart pages
  differ in the stamp only, 18 differ: the 12 charts, `build.json`, the 4 manifests, the
  changelog.
- **The 12 charts** (`proof.py`): 0 problems; in every panel the player lines, markers and other
  drawn things are the baseline's, and each label's text is the baseline's without " (P)".
- **The rule alone**: against the 12 charts of the build without it (`build1_pitchers/`), the
  4 labels named above are the only ones that stand elsewhere (`moves_build3.txt`).
- **By eye**, the building session only: the four panels where the rule moved a label, before
  and after (`pictures3/final_*.png`, `report_LAA.png`, `report_OAK.png`).
- **The build** (202612061243, log `build3.log`): data checks 52 and 57 ok, output checks 68 ok,
  no warning, no failure. Another project's job had the machine at a load of 80 to 180 during
  it; the 360 charts that should not change came out byte-identical all the same.
- **After the deploy**: build.sh's live check; all 519 files the site serves fetched and
  byte-identical (`live_compare_all.txt`; the other 11 are the nine old files `.assetsignore`
  keeps out, that file and `_redirects`); the QA's page test against the live address, 91 of 91
  (`live_pagetest.txt`); the pitchers view opened in a browser: 308 text elements, none ending in
  "(P)".
- **Not checked**: the review by eye (section F); Safari, Firefox, a real phone.

A number corrected: the changelog draft said 1,636 of the 1,800 labels "stand somewhere else"
(the figure your reply of December 6 quotes). It could not be reproduced. By the centre of the
label's box 1,402 moved, 1,090 of them by 10 pt or less and 51 by more than 25; by the box's left
edge or height it is 1,777, which mostly counts the box getting narrower. The changelog now gives
the first, and was corrected before the deploy.

3. **build.sh keeps a stage's stamp** (commit 171143d): your optional idea in question 2, approved
   by Brice at about 13:05. A build writes its stamp to `build/stage/BUILD_STAMP`;
   `--from-stage [--deploy]` installs and deploys the stage under that stamp and keeps the build
   record `docs/` already has of it, so what is published is byte for byte what was built. A stage
   without a stamp gets a new one, as before. Tested without a deploy, both ways
   (`stamp_test1.log`, `stamp_test2.log`); a whole build with it has not been run. NOTE: the
   deploy above was made BEFORE this change, so build 202612061304 is the stage of build
   202612061243 re-stamped, and A1 would still fail on its published copy against `build3.log`.

`qa/budgets.json` was lowered from the published copy (10 classes; the file as it was is
`fix-build-2026-12-06b/budgets_before_202612061304.json`).

Everything named here without a folder is in `/Users/keownb/baseball/fix-build-2026-12-06b/`.
The files as published now are kept, read-only, in
`/Users/keownb/baseball/baselines/live_202612061304/`; the site as it was before is
`baselines/live_202612060832/`.

## 2026-12-06, evening: Names checkbox and the last-resort rule on every grid view are live (build 202612061528, commit bc8110c)

- **Site.** (1) The top players' labels and connectors are a switchable layer (`lyr-labels`, mark colour `#FE01D`), with a checkbox on both pages (on by default, `labels=0` in a link). (2) `LAST_RESORT_VIEWS` is every grid view. 81 labels on 57 charts moved; names partly hidden 102 -> 23; All-Star dots under a label 4847 -> 4878; labels on a line 7459 -> 7481; MVP/Cy Young under a label 447 -> 447. The owner accepted the trade ("Yeah that seems fine") and, after the review, said "Yeah this is an improvement ship it".
- **QA run** `qa/runs/labels_layer_2026-12-06` (evidence `fix-build-2026-12-06d/`): every mechanical criterion PASS. First review by eye ever run (5 Sonnet reviewers, all trusted): F4 FAIL (5 `worse`), F6 FAIL (most moved labels `mixed`), F5 second look not run. Published over that FAIL by the owner's decision. The `worse` cases are the accepted trade seen from the moved label only: the gain is on the neighbour whose name was hidden.
- **QA code changed the same day** (by the builder, so please review): `checks/plain_render.R` passes the job's `lr` switch (D1 failed on 60 charts without it); `checks/outcomes.py` lets an owner's raise in `budgets.json` take effect (a `raised` line whose `to` is the count in the file; before, min(file, baseline) made a raise dead), with 3 self-test cases and a paragraph in STANDARD.md; `checks/filediff.py` knows `layer_tag`. `accepted_tradeoffs.json` holds 172 entries and `budgets.json` three raised classes, each quoting the owner.
- **Holes found.** A review case for a last-resort move should make the freed neighbour a subject too. The page test (E) does not cover the new checkbox. The standard has no way for the owner to accept a `mixed`/`worse` review verdict that is a declared trade.
- **Later, not started:** hover over any player's line to show the name; the owner wants wide hit targets; phones are not a concern.

## 2026-12-06, late evening: three QA gaps of the first review by eye closed (QA code only; nothing on the site changed)

All by the builder with the owner's go-ahead ("you can fix the qa stuff here since you have the context"); self-test 396 of 396. Please review.
- **Page test covers the Names checkbox** (`checks/pagetest.js`): E5 44 checks (was 36), E7 24 (was 16), E2 and E3 include the new switch; the site before the checkbox fails them.
- **A review case names the neighbours a move changed** (`review/choose.py` `also_to_look_at`, `review/pictures.py`, briefs): "label 'Hector Neris' - also look at: label 'Jonathan Papelbon'"; the answer is about all named things together. Weakness: in the demo 60 of 83 real cases carry it and 1 of 6 planted controls, so a named neighbour hints that a case is real.
- **Owner's digest and verdict on a declared trade** (`review/collect.py`): when F4, F5 or F6 is not PASS the review stage writes `held/<run>/OWNER_DIGEST.md` (tallies, every `worse`, up to 6 `mixed` and 3 `better` by a fixed rule, each with its picture). The owner can then accept, in `owner_verdicts.json`, `{"trade": {"faults", "approved", "digest_sha256", "comment"}}`: `worse`/`mixed` cases whose new fault words are all listed, whose section C rows the owner already accepted, never a hard fault word. The owner's words for this: "can they provide back a summary with key examples?". No such entry exists for any run yet.
