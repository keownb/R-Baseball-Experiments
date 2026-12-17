# R-Baseball-Experiments

Cumulative WAR by franchise, rendered as static SVG charts and shown at
https://baseball.bricekeown.net (the old GitHub Pages URL redirects there).
The pages are an Astro app in `site/`, deployed to Cloudflare Workers by GitHub
Actions on every merge to `master`. The charts are kept in a Cloudflare R2
bucket (`baseball-charts`) and answered at their addresses by the site's Worker.

## How the site works

Two interactive pages show pre-rendered SVGs, chosen by filename:

- `plots/{pos}_{era}.svg` — the 30-team grid explorer
  (`/war_explorer`); `pos` is `all`, `batters`, `pitchers`, `c`, `1b`, `2b`, `ss`,
  `3b`, `of`, `sp`, `rp`; `era` is 1876, 1901, 1961, 1969, 1977, 1993 or 1998
- `team_breakdowns/{TEAM}_{linear|log}_{const|zscore}.svg`
  — one team, nine position panels (`/team_breakdown`)
- `team_breakdowns/{TEAM}_{linear|log}_{const|zscore}_current.svg` — the same for the six
  clubs that moved, counting only the seasons in their current city (see "The current club
  only" below)
- `data/{pos}_{era}.csv` — the top-5 table behind each grid view
- `plots/all_1901.png`, `team_breakdowns/SEA_linear_const.png` — landing-page cards / `og:image`
- the same four with an `_fg` suffix for the FanGraphs WAR variants

`pipeline_jobs.R` is the single definition of that file set. The charts are not
versioned (they added ~1 GB of git history per regeneration): a build renders
them into `build/stage/` locally, and `./build.sh --deploy` uploads the
ones that changed to the bucket.

### Where things live

| What | Where | How it goes live |
|---|---|---|
| The five pages, their scripts (`chart_viewer.js` is the viewer both chart pages share) and styles | `site/src/pages/`, `site/src/scripts/`, `site/src/styles/`, `site/src/layouts/` | GitHub Actions, on merge to `master` |
| The About page's text; each chart page's intro and "About this view" | `site/src/content/pages/*.md` | the same |
| The blog (`/blog`, `/blog/<name>/`, `/blog/rss.xml`) | `site/src/content/blog/<year>/<name>.md` | the same |
| Data tables, the build record, the zoom library | `site/public/` (`data/`, `data_fg/`, `build.json`, `vendor/`) | the same |
| The charts and the four PNG previews | R2 bucket `baseball-charts` (`plots/`, `plots_fg/`, `team_breakdowns/`, `team_breakdowns_fg/`) | `./build.sh --deploy`, run locally |

`site/src/worker.ts` is the whole server side: an old per-overlay chart address is
redirected, an address under one of the four
chart folders is read from the bucket and answered with `ETag`, `304` and
`Cache-Control`; every other address is a file of the built site (`site/dist/`).

A pull request from a branch of this repository is deployed to the staging
Worker (`baseball-staging`), and the workflow comments its address on the pull
request. A pull request from a fork is never deployed. Staging reads the same
bucket as production.

### Texts and the blog

The texts are Markdown files and can be edited on GitHub; merging the pull
request deploys them. A chart page's file has its intro paragraph as `intro:` in
the block at the top and the "About this view" text under it. A blog entry is a
new file `site/src/content/blog/<year>/<name>.md` (or `<name>/index.md` with its
pictures beside it; lowercase letters, digits, `-` and `_` in the name) that
starts with

```
---
title: The entry's title
date: 2026-12-08
---
```

It appears at `/blog/<name>/` and, newest first, on `/blog` and in the feed.
`summary:` is optional; an entry with `draft: true` is not published.
An entry with `crosspost: true` is also published on bricekeown.net (`/writing/<name>/`);
`tags:` are that site's tags for it (`baseball` when none are given).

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
that replaced them: one pattern in `site/src/worker.ts` sends `{name}_awards.svg`,
`{name}_postseason.svg` and `{name}_all.svg` under the four chart folders to `{name}.svg`.

The zoom library (Panzoom 4.5.1, MIT licence) is served by the site itself from
`site/public/vendor/`, not from a CDN, so the chart pages run no script from another
host. `SITE_LIBRARIES` in `pipeline_jobs.R` names the file and its checksum.

### The current club only

Six franchises moved to the city they play in now. `CURRENT_CLUB_SINCE` in `pipeline_jobs.R`
names them with their first season there: BAL 1954, LAD 1958, SFG 1958, MIN 1961, ATL 1966
(the Milwaukee years 1953-65 are before the move too), WSN 2005. The owner chose these six;
the Athletics, Rangers, Brewers, Yankees and Angels are deliberately not among them.

Each of the six has, beside its four team charts, the same four with `_current` in the name
(4 variants x 2 WAR sources x 6 clubs = 48 charts), and the team page shows them when its
"<City> era only" switch is on (`current=1` in the address; the switch is shown for these
clubs only, off by default; its words are in one place, `currentEra` and the two lines
under it in `site/src/scripts/team_breakdown.js`).

Such a chart is drawn by the same function with `since = <year>`
(`generate_team_position_plot()`; `render_one_job()` passes the job's `since`). The
franchise's seasons before that year are removed before anything is computed: its WAR rows,
its fielding, pitching and appearances rows (so a player's position, starter or reliever,
and DH status come from his games for the club since the move; his career position, the
fallback, is counted without the removed seasons too), and its postseason series. Cumulative
WAR therefore starts at zero in that year, the top five and the gap-year players are picked
over the seasons left, and the x axis and the subtitle's years start there. The z-scores of
the line widths are league-wide and are not affected. The chart's title is the club's as on
its other charts. With `since = NULL`, the default, none of this runs: every other chart is
drawn exactly as before the argument existed.

The player index (`player_index.R`) and the "On other charts" links do not know these
charts: they lead to a club's page as it opens, on its whole history. The output check holds
the page's table of clubs and years to `CURRENT_CLUB_SINCE`, every `_current` chart to its
start year in the subtitle, and every name the page can ask for to a rendered file.

### Panel titles on the grid

A grid panel is titled with the club's nickname (`TEAM_NICKNAMES` in
`franchise_war_functions.R`), and the first panel of each row carries a small
grey tag with the row's division on the title's line (`DIVISION_TAGS`; the
rows are the divisions as long as all 30 clubs are drawn, and a chart with a
club missing gets no tags). Only the printed title is the nickname: the facet
variable, the chart's table of players (`"panels":["HOU",...]`), the data
tables and the pages' links keep the three-letter code, and the page finds
the club under a click by the panel's place in the grid, not by its title.
The output check holds every grid chart to the 30 nicknames and six tags.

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
- The grid's 1876 era is laid out five times, ggrepel starting the labels 3
  (as on every other chart), 6, 10, 15 and 20 WAR above the ends of their
  lines, each time with the moves above, and every panel keeps the layout
  that costs it least (`panel_layout_cost()` in `label_repair.R`; the first
  where two cost the same). On an x axis of 150 years the clubs of the
  expansion years have their whole history in the right fifth of their
  panel, with the room above it empty. The cost makes long connectors and
  connectors through other labels dear, so a higher layout wins only where
  it uncovers markers and lines without them. No other era is touched.
- The 48 team charts of the current club only (`_current`) are laid out
  several times too, by the same cost with the team charts' own weights
  (`generate_team_position_plot_best_layout()` and `TEAM_LAYOUT_COST` in
  `team_position_breakdown.R`): on the linear scale the labels start 2 (as
  on every other team chart), 3, 4, 5.5, 7 and 12 WAR above the ends of
  their lines, on the log scale 0.6, 0.45 and 0.3 axis units instead of 2,
  and every panel keeps the cheapest. With the seasons before the move cut,
  a position's five labelled players are contemporaries about twice as
  often and a season is two to six times as wide, so a label that starts
  where the other team charts start it lies along the others' lines or
  hangs on a connector through them. The log axis of these charts ends 0.6
  axis units above the highest labelled line instead of 2, which gives the
  lines the height the labels no longer need. No other team chart is
  touched.

The chart is built again with every label's place given, so nothing is laid
out a second time: what is drawn is ggrepel's own label, box and connector at
the place it had in the first drawing, or at its new one.

## Updating the site

```bash
./build.sh                 # refresh data, validate, render both WAR sources, validate outputs, build the pages, assemble build/served
./build.sh --deploy        # ...and upload the charts that changed to the R2 bucket, then verify every chart there
./build.sh --from-stage [--deploy]   # check (and deploy) what the last build rendered (build/stage), under that build's stamp
./build.sh --check-live    # build nothing: compare the live site with build/served
```

A chart build changes two things. The charts are in the bucket and are live as
soon as `--deploy` has uploaded them. A few tracked files (`site/public/data/`,
`site/public/data_fg/`, `site/public/build.json`) go live like any change of
the pages: commit them, merge to `master`, and GitHub Actions deploys.
`./build.sh --check-live` then confirms that the live site is the build on disk.
A change of the pages or the texts alone needs no build: merge it.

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
4. **Build the pages** (`npm run build` in `site/`, into `site/dist/`), so that
   the next step reads the pages as they will be served.
5. **Validate outputs** (`pipeline_checks.R outputs`) — every expected file
   exists and is complete, no stale files, manifests agree with the data,
   captions credit the right WAR source, both overlay legends are present and
   each is a group that carries the distance to the next, each
   switchable layer is in the file once per panel, holds as many elements as the
   plot drew and only that layer's kinds of element, the award markers found
   in each finished file are the ones the plot drew (those still under a label
   are counted and reported), no gap-year name is cut off by its panel (one
   left on a label or crossed by a connector is a warning; the ones a label
   keeps from their line are counted), the chart pages load the site's own copy of the zoom
   library and no script from another host, the latest
   World Series winner has its line drawn in the rendered SVGs (the image itself
   is parsed), the CSVs have 30 franchises × 5 players, and every filename the
   built pages can construct exists.
6. **Install the data tables** — copy the staged tables into `site/public/data/`
   and `site/public/data_fg/` (tracked; they go live with the pages).
7. **Stamp** — write `site/public/build.json`; the pages take their `?v=`
   cache-buster from it when they are built.
   The stage keeps its build's stamp (`build/stage/BUILD_STAMP`): installed or deployed
   again with `--from-stage` it goes out under that stamp with the build record it has,
   so what is published is byte for byte what was built and checked.
8. **Build the pages again**, now with this build's stamp and tables, and assemble
   `build/served/`: `site/dist/` plus the five chart folders and the render
   manifests, byte for byte the site as it is served, so it can be verified before deploy.
9. **Deploy the charts** (with `--deploy`) — every chart on disk is compared with
   what the site serves (a chart's `ETag` is the MD5 of its file), the changed and
   the new ones are uploaded to the bucket, and what no chart is called any more
   is removed from it. Then the script confirms that every chart is served as it
   is on disk, that sampled charts match byte for byte and that an old chart
   address redirects (retried for about two minutes, since the edge can lag). The
   pages are not deployed from here.

**The Bottom 5 charts** (the `bottom5` page, `bottom5_charts/`: 36 SVG and the landing
card's PNG) are a chart family of their own inside these steps, as a WAR source is. Step 3
calls `bottom5/render_bottom5.R`, step 5 `bottom5/check_bottom5.R` and then holds the built
`bottom5.html` against the rendered files, and steps 8 and 9 treat `bottom5_charts/` as
they treat the other four chart folders. `./build.sh --b5-only` builds this family alone
(about two minutes and the pages): it never refreshes the feeds (their age is a warning,
as with `--no-refresh`) and leaves the WAR charts as they are in `build/served/`;
`--br-only` and `--fg-only` leave the Bottom 5 charts as they are. `bottom5/build.sh`
runs the renderer and its check alone, into `build/bottom5/`, for work on the chart itself.

Renders are deterministic (ggrepel's layout is seeded, and the repair of its
labels uses no random numbers), so unchanged data gives byte-identical files.

### After the season

| When | What | Command |
|---|---|---|
| Regular season over | Final WAR, positions | `./build.sh --deploy` |
| World Series over | Postseason lines | `./build.sh --deploy` |
| Late November | MVP / Cy Young markers | `./build.sh --deploy` (data check fails after Nov 30 until they are present) |
| New Lahman release | Supplement no longer needed for that season | `install.packages("Lahman")`, then `./build.sh --deploy` |

Each of these changes charts (live once `--deploy` has uploaded them) and tracked
files under `site/public/` (live once their commit is merged to `master`).

The supplement cache for a season that can still change expires after 12 hours;
closed seasons are cached permanently in `data_cache/supp_*_{year}.csv`
(committed, so builds are reproducible).

## Data sources

- WAR: Baseball-Reference daily WAR feeds (`war_daily_bat.txt`, `war_daily_pitch.txt`),
  cached in `data_cache/` for 12 hours.
- FanGraphs WAR: leaderboard JSON pulled through a browser session into
  `data_cache/fg/` (see `fangraphs_data.R`; the endpoint is behind bot protection).
  Nothing refreshes these files automatically: `site/public/build.json` records when the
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

Node 22.12 or newer and `npm ci` in `site/` for the pages (Astro) and for
wrangler; wrangler logged in locally for the chart uploads.

## Files

| File | Purpose |
|---|---|
| `build.sh` | The one entry point: refresh → validate → render → build pages → validate → install tables → stamp → assemble → deploy charts |
| `pipeline_jobs.R` | Definition of every output file (eras, positions, teams) and of the layers each chart carries |
| `pipeline_checks.R` | Hard data checks before rendering and output checks after |
| `render.R` | Parallel renderer with worker verification and a manifest |
| `render_job.R` | How one job is drawn and saved (`render_one_job()`): the one place that knows which function, arguments and size; `render.R` calls it for every job |
| `franchise_war_functions.R` | Data loading, franchise mapping, per-club positions (shared by both pages), grid plot, z-score pools, awards, postseason |
| `team_position_breakdown.R` | Single-team, per-position plot function, and the settling of its labels and gap-year names |
| `label_repair.R` | Where the top players' labels go: reads a drawn chart, moves a label off an award marker, draws labels at given places |
| `tag_svg.R` | Turns the marks a chart is drawn with into its SVG groups: the switchable layers, the legends, and each player's line tagged for the pages' hover and search |
| `player_index.R` | Writes `players.json`, the list of players behind the pages' search box |
| `supplemental_data.R` | MLB Stats API fill-in for post-Lahman seasons; Lahman → BR id reconciliation |
| `fangraphs_data.R` | FanGraphs WAR loader |
| `site/` | The Astro app: pages, texts, blog, the Worker (`src/worker.ts`) and `wrangler.jsonc` (Worker `baseball` with the custom domain, staging Worker `baseball-staging`, bucket binding `CHARTS`) |
| `.github/workflows/deploy.yml` | Builds `site/` and deploys it: a pull request to staging, `master` to production |
| `site/public/vendor/` | The zoom library the chart pages load (Panzoom 4.5.1), served by the site itself |
| `generate_all_plots.R`, `generate_team_breakdowns.R` | Thin wrappers around `render.R` |
| `archive/` | The original 2020 notebooks and early charts that started the project; not part of the pipeline |
| `LICENSE` | MIT, for the code; the statistics belong to their sources |

Plots are vector (SVG). `save_plot()` picks the device by extension, so a `.pdf`
filename gives a print/plotter-ready PDF with embedded fonts.
