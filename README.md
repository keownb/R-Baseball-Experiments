# R-Baseball-Experiments

Cumulative WAR by franchise, rendered as static SVG charts and served from
`docs/` by Cloudflare Workers static assets at https://baseball.bricekeown.net
(the old GitHub Pages URL redirects there).

## How the site works

Two interactive pages show pre-rendered SVGs, chosen by filename:

- `docs/plots/{pos}_{era}.svg` — the 30-team grid explorer
  (`war_explorer.html`); `pos` is `all`, `batters`, `pitchers`, `c`, `1b`, `2b`, `ss`,
  `3b`, `of`, `sp`, `rp`; `era` is 1901, 1961, 1969, 1977, 1993 or 1998
- `docs/team_breakdowns/{TEAM}_{linear|log}_{const|zscore}.svg`
  — one team, nine position panels (`team_breakdown.html`)
- `docs/data/{pos}_{era}.csv` — the top-5 table behind each grid view
- `plots/all_1901.png`, `team_breakdowns/SEA_linear_const.png` — landing-page cards / `og:image`
- the same four with an `_fg` suffix for the FanGraphs WAR variants

`pipeline_jobs.R` is the single definition of that file set. The plot
directories are not versioned (they added ~1 GB of git history per
regeneration); they are rebuilt locally and deployed.

### Switchable layers

Each SVG holds every overlay. The award markers, the postseason lines, the top
players' labels with their connectors and, on the team breakdowns, the names of
the gap-year lines are each drawn inside a group of their own, one per panel:
`<g class='lyr-awards'>`, `<g class='lyr-postseason'>`, `<g class='lyr-labels'>`,
`<g class='lyr-names'>`. The pages fetch the SVG,
place it in the page itself (not in an `<img>`) and show or hide those groups
with CSS when a checkbox changes, so switching an overlay loads nothing and
keeps the zoom. Until December 2026 every overlay combination was a file of its
own (`_awards`, `_postseason`, `_all`), four times as many files.

ggplot cannot name what svglite writes, so a chart built for the site brackets
each of those layers with two marks (a pin-prick point in a reserved colour),
and `save_plot()` turns each pair of marks into the group's tags; see
SWITCHABLE LAYERS in `franchise_war_functions.R`. The marks change nothing else
in the file, and the output check counts what each group holds against what the
plot drew.

The legends follow their layers. Each legend in the row above the panels is a
group as well (`<g class='lgd lgd-awards' data-x data-w>`, likewise
`lgd-postseason` and `lgd-width`), carrying its left edge and the distance to
the next legend. A page that switches an overlay off hides its legend and moves
the legends to its right left by that distance, which is where ggplot draws
them when that legend is absent.

A team chart's legend has two rows. The first is the line legend, a group of
its own (`<g class='lgd lgd-lines' data-x data-w='0.00' data-row='1'>`): "Top 5
(Team WAR)", "Best in Gap Years (2+ yr)" and "Other players (2+ years or 2+ WAR
in one year)". It is always shown. The other legends stand in the row below and
close up among themselves only. The two rows together are as high as the single
row and its margin were, so nothing below the legend moved.

Who is drawn on a team chart outside the top five: every stay of two or more
seasons in a row; a one-season return of a player who has another stay with the
club at that position (grey, or in the gap-years colour when that season is a
best-in-gap season and the player has a gap-years run of 2+ there; nothing
joins the stays); and a player's only season there when it was worth 2 WAR or
more (`LONE_SEASON_MIN_WAR`).

A page that cannot fetch its chart (one opened straight from disk, for
instance) shows the same file as a picture instead, with every overlay on and
the overlay checkboxes greyed.

The addresses of the old per-overlay files answer with a redirect to the chart
that replaced them (`docs/_redirects`, read by Cloudflare at deploy; the lines
come from `old_chart_redirects()` in `pipeline_jobs.R`).

The zoom library (Panzoom 4.5.1, MIT licence) is served by the site itself from
`docs/vendor/`, not from a CDN, so the chart pages run no script from another
host. `SITE_LIBRARIES` in `pipeline_jobs.R` names the file and its checksum.

### Labels and names

ggrepel places the top players' labels, and it knows only the labels and the
points they belong to. So every chart for the site is drawn twice
(`label_repair.R`). The first drawing goes to a scratch file and shows where
ggrepel put each label. Then labels are moved, in this order: those that
cover an MVP or Cy Young marker, those that overlap another label, those that
cover an All-Star dot.

- A label moves only to a clean place, the nearest one: inside the panel,
  above the zero line, with a point and a half of white between it and every
  marker, and clear of every other label, gap-year name and connector.
- Most moves are a short step (15 points or less, about a label's height),
  which leaves the label by the end of its own line.
- Only a label on an MVP or Cy Young marker, a label that hides another
  label's lettering, or (on the team breakdowns) a label in a name's way may
  go further, and then the rule is strict, because a label far from its line
  reads as somebody else's. It covers no line. Its connector is at most 25
  points long, crosses no line and no other connector, and keeps a point and
  a half of white from every line, marker and name and 4 points from every
  other label. A label that moves later must leave that connector the same
  room.
- A label with no clean place stays where it is, on its marker. In a crowded
  panel the only free room is far from the label's own line, and a label over
  there on a long connector is harder to read than a covered marker. The
  build reports how many markers are still under a label
  (`pipeline_checks.R`).
- One exception, on the grid (`LAST_RESORT_VIEWS` in `pipeline_jobs.R`;
  the team breakdowns do not have it): where a label covers part of another
  label's name and neither has a clean place, one of the two moves all the
  same, to the place by the end of its own line (within 6 points of it)
  where it newly covers least. It may then lie on a player line or an
  All-Star dot, as about one in four of ggrepel's own labels does; it still
  keeps clear of every other label, every MVP and Cy Young marker and the
  end of every other player's line. A name that cannot be read is worse
  than a label on a line.
- On the team breakdowns, a label that leaves a gap-year name no room beside
  its own line is moved by the same rule (a label has a connector to show
  whose it is, a name has only its place), and a name is moved off a label's
  connector. A name is never put under a label: where the label has no clean
  place to go, the name stands above it.

The chart is built again with every label's place given, so nothing is laid
out a second time: what is drawn is ggrepel's own label, box and connector at
the place it had in the first drawing, or at its new one.

## Updating the site

```bash
./build.sh            # refresh data, validate, render both WAR sources, validate outputs, install into docs/
./build.sh --deploy   # ...and `npx wrangler deploy`, then verify the live site matches docs/
./build.sh --from-stage --deploy   # check and deploy what the last build rendered (build/stage), under that build's stamp
```

`build.sh` runs these steps and stops at the first failure:

1. **Refresh** — re-download the Baseball-Reference WAR feeds and rebuild the MLB
   Stats API supplement for seasons the installed Lahman package lacks.
2. **Validate data** (`pipeline_checks.R data`) — the feeds reach the current
   season, all 30 franchises are present, every post-1900 team code maps to a
   franchise, the reference tables cover the latest season, batters have
   positions, the latest postseason is complete once the World Series is over,
   MVP/Cy Young rows exist once awards season has passed (a warning before then),
   every All-Star row names its club. For FanGraphs: every file holds the rows
   FanGraphs reported, no row is repeated, and every franchise-season's plate
   appearances agree with Baseball-Reference's within 6% (a second club filed
   under the same FanGraphs code doubles them); the latest season must be as
   complete as Baseball-Reference's once the season is over.
3. **Render** (`render.R`) into `build/stage/`, in parallel. Workers source the
   library first and receive the parent's data second, then prove they hold the
   same seasons as the parent. Every job is wrapped so one failure cannot leave a
   half-written directory; a manifest records what was rendered from which data.
4. **Validate outputs** (`pipeline_checks.R outputs`) — every expected file
   exists and is complete, no stale files, manifests agree with the data,
   captions credit the right WAR source, both overlay legends are present and
   each is a group that carries the distance to the next, each
   switchable layer is in the file once per panel, holds as many elements as the
   plot drew and only that layer's kinds of element, the award markers found
   in each finished file are the ones the plot drew (those still under a label
   are counted and reported), no gap-year name is cut off by its panel (one
   left on a label or crossed by a connector is a warning; the ones a label
   keeps from their line are counted), the old chart
   addresses redirect, the chart pages load the site's own copy of the zoom
   library and no script from another host, the latest
   World Series winner has its line drawn in the rendered SVGs (the image itself
   is parsed), the CSVs have 30 franchises × 5 players, and every filename the
   HTML pages can construct exists.
5. **Install** — swap the staged directories into `docs/`.
6. **Stamp** — bump the `?v=` cache-buster in both pages and write `docs/build.json`.
   The stage keeps its build's stamp (`build/stage/BUILD_STAMP`): installed or deployed
   again with `--from-stage` it goes out under that stamp with the build record it has,
   so what is published is byte for byte what was built and checked.
7. **Deploy** (with `--deploy`) and confirm the live `build.json`, the pages, the
   zoom library and, for each source built, two fixed charts plus three random
   ones match what is on disk, and that an old chart address redirects (retried
   for two minutes, since the edge can lag a deploy).

Renders are deterministic (ggrepel's layout is seeded, and the repair of its
labels uses no random numbers), so unchanged data gives byte-identical files.

### After the season

| When | What | Command |
|---|---|---|
| Regular season over | Final WAR, positions | `./build.sh --deploy` |
| World Series over | Postseason lines | `./build.sh --deploy` |
| Late November | MVP / Cy Young markers | `./build.sh --deploy` (data check fails after Nov 30 until they are present) |
| New Lahman release | Supplement no longer needed for that season | `install.packages("Lahman")`, then `./build.sh --deploy` |

The supplement cache for a season that can still change expires after 12 hours;
closed seasons are cached permanently in `data_cache/supp_*_{year}.csv`
(committed, so builds are reproducible).

## Data sources

- WAR: Baseball-Reference daily WAR feeds (`war_daily_bat.txt`, `war_daily_pitch.txt`),
  cached in `data_cache/` for 12 hours.
- FanGraphs WAR: leaderboard JSON pulled through a browser session into
  `data_cache/fg/` (see `fangraphs_data.R`; the endpoint is behind bot protection).
  Nothing refreshes these files automatically: `docs/build.json` records when the
  latest season's files were last committed (`fg_feed_date`; their modification
  time if they have changed since), and the data check fails after the season if
  that pull is short of Baseball-Reference's totals.
- Positions, awards, All-Stars, postseason: the `Lahman` R package, with Lahman
  player ids rewritten to Baseball-Reference ids (they differ for ~500 players).
  `allstar_corrections.csv` adds the 8 All-Star selections Lahman lacks and corrects
  the club of 2 traded All-Stars, from MLB's own list (each row names its source).
- Seasons newer than the installed Lahman release: MLB Stats API via
  `supplemental_data.R` (per-team fielding and games splits, awards, postseason series).

## Requirements

R 4.x for your CPU architecture (Apple Silicon: `brew install r` or the arm64
CRAN build) and:

```r
install.packages(c("dplyr","tidyr","readr","ggplot2","ggrepel","ggh4x",
                   "Lahman","jsonlite","curl","svglite"))
# optional, shrinks the two preview PNGs: brew install pngquant
```

`npx wrangler` (logged in) for deploys.

## Files

| File | Purpose |
|---|---|
| `build.sh` | The one entry point: refresh → validate → render → validate → install → stamp → deploy |
| `pipeline_jobs.R` | Definition of every output file (eras, positions, teams) and of the layers each chart carries |
| `pipeline_checks.R` | Hard data checks before rendering and output checks after |
| `render.R` | Parallel renderer with worker verification and a manifest |
| `render_job.R` | How one job is drawn and saved (`render_one_job()`): the one place that knows which function, arguments and size; `render.R` and the QA's plain render both call it |
| `franchise_war_functions.R` | Data loading, franchise mapping, per-club positions (shared by both pages), grid plot, z-score pools, awards, postseason |
| `team_position_breakdown.R` | Single-team, per-position plot function, and the settling of its labels and gap-year names |
| `label_repair.R` | Where the top players' labels go: reads a drawn chart, moves a label off an award marker, draws labels at given places |
| `supplemental_data.R` | MLB Stats API fill-in for post-Lahman seasons; Lahman → BR id reconciliation |
| `fangraphs_data.R` | FanGraphs WAR loader |
| `wrangler.jsonc` | Cloudflare deploy config (assets = `docs/`, custom domain); `docs/.assetsignore` lists legacy files kept out of the deploy |
| `docs/_redirects` | Redirects from the old per-overlay chart addresses, written by `write_old_chart_redirects()` in `pipeline_jobs.R` |
| `docs/vendor/` | The zoom library the chart pages load (Panzoom 4.5.1), served by the site itself |
| `generate_all_plots.R`, `generate_team_breakdowns.R` | Thin wrappers around `render.R` |
| `franchise_war_analysis.R` | Interactive scratch script for previewing one plot |
| `experiment_density.R`, `*.Rmd` | Earlier experiments; not part of the pipeline |

Plots are vector (SVG). `save_plot()` picks the device by extension, so a `.pdf`
filename gives a print/plotter-ready PDF with embedded fonts.
