# R-Baseball-Experiments — Project Audit Report

**Audit Date:** December 4, 2026  
**Scope:** Full review of R analytics & data pipeline (`franchise_war_functions.R`, `team_position_breakdown.R`, `supplemental_data.R`, `fangraphs_data.R`, `pipeline_jobs.R`, `pipeline_checks.R`, `render.R`, `build.sh`, `wrangler.jsonc`) and static frontend (`docs/index.html`, `docs/war_explorer.html`, `docs/team_breakdown.html`, `docs/about.html`, `docs/changelog.html`, `docs/build.json`, `docs/.assetsignore`).

## Executive Summary

The project is well-engineered for an AI-assisted R pipeline: year-aware franchise mapping via `Lahman::Teams`, Lahman-to-Baseball-Reference ID reconciliation, deterministic `ggrepel` seeding, staged builds, worker-state verification, and end-to-end SVG parsing in `pipeline_checks.R` are all solid foundations.

The main issues fall into four areas:
1. **Silent data & logic bugs** affecting DHs, two-way players, traded All-Stars in post-Lahman years, multi-stint lines on the grid view, and FanGraphs duplicate/freshness checks.
2. **Methodological inconsistencies** between the 30-team grid explorer and the single-team breakdown view (career-wide vs. per-franchise position rules, pitcher batting WAR leakage, and first-season fencepost omission).
3. **Frontend & documentation drift** including broken zoomed click-to-navigate math, zoom resets on every toggle, 132 generated-but-unused CSV files, and several contradictions between `about.html`/`changelog.html` and the actual code.
4. **Architecture & product opportunities** to move beyond static SVGs or leverage the already-aligned bWAR/fWAR datasets for richer comparisons.

## 1. Bugs & Code Defects

### Backend & Data Pipeline (High Impact)

- **DH threshold is 33.3%, not 50% (`team_position_breakdown.R`)**: The comment in `generate_team_position_plot()` states a player is classified as DH *"only if they played more DH than field games specifically for this team,"* but the filter is `filter(dh_games > field_games * 0.5)`. Because `field_games` (`G_defense`) excludes DH games, this triggers whenever DH games exceed **one-third** of total games (`dh_games / (dh_games + field_games) > 1/3`), pulling regular 1B/OF/C players who DH'd ~35–45% of the time out of their true position panels.
- **Pure DHs are dropped before DH classification (`team_position_breakdown.R`, `franchise_war_functions.R`)**: `primary_pos` is computed solely from `Fielding` (which excludes DH; `build_supp_fielding()` also strips `POS != "DH"`). Any player with zero defensive games gets `primary_pos = NA`. In `team_position_breakdown.R`, `filter(franchise == team_code, !is.na(WAR), !is.na(primary_pos))` runs **before** the DH `case_when()`, silently dropping pure DHs completely. On the grid explorer, they render with `"(NA)"` in their label.
- **Supplemented All-Stars lose `teamID`, breaking traded-player filtering (`supplemental_data.R`)**: `build_supp_allstar()` returns only `playerID` and `yearID`, omitting `teamID`. When bound to `Lahman::AllstarFull`, `award_franchise` becomes `NA`. Because both plotting functions filter with `is.na(award_franchise) | award_franchise == franchise`, any All-Star traded mid-season in a post-Lahman year gets an All-Star dot plotted on **both** franchises' lines—reintroducing the exact bug the filter was written to prevent.
- **Grid explorer draws lines across multi-year absences (`franchise_war_functions.R`)**: `team_position_breakdown.R` detects `year_gap > 1` and splits lines by `stint_id` so returning players (e.g., Ken Griffey Jr. on SEA, Rickey Henderson on OAK, Albert Pujols on STL) don't have lines bridging years played elsewhere. `generate_franchise_war_plot()` groups only by `player_ID`, so the 30-team grid draws solid bridge lines across multi-year absences.
- **FanGraphs duplicate check can never fail (`fangraphs_data.R`, `pipeline_checks.R`)**: `load_fg_war_data()` synthesizes `stint_ID = row_number()` within `(player_ID, year_ID, team_ID)`. Downstream, `pipeline_checks.R` checks duplicates on `count(player_ID, year_ID, team_ID, stint_ID) %>% filter(n > 1)`, which is mathematically guaranteed to return `0` for FanGraphs even if a JSON file contains duplicate rows.

### Backend & Build Pipeline (Medium / Operational)

- **Schedule scaling breaks mid-season or in a shortened post-Lahman year (`franchise_war_functions.R`)**: In `compute_position_year_stats()`, `schedule` pulls from `Lahman::Teams` directly and falls back to `coalesce(sched_G, 162)`. If `./build.sh` is run mid-season (e.g., May/June) or during a shortened post-Lahman season, full-season thresholds (60 G / 15 GS / 30 RP) will produce empty pools, and `tidyr::fill(..., .direction = "downup")` will silently borrow the prior full season's mean/SD—crushing active players' z-score widths to `0`.
- **FanGraphs data has no refresh or freshness check (`build.sh`, `pipeline_checks.R`)**: `./build.sh` refreshes Baseball-Reference feeds and the MLB Stats API supplement, but `data_cache/fg/*.json` is never refreshed or checked for staleness. `docs/build.json` also logs only `m[[1]]` (BR's timestamps), hiding FG staleness.
- **Swapped `sprintf()` arguments (`pipeline_checks.R`)**: In `validate_war_data()`, `sprintf("%d batters with no primary position in %d (|WAR| >= 0.5): %s", max_year, nrow(no_pos), ...)` reverses `max_year` and `nrow(no_pos)`, producing garbled failure messages.
- **Live-site verification skips FanGraphs (`build.sh`)**: Step 7 hardcodes BR asset paths (`plots/all_1901_postseason.svg`, `team_breakdowns/MIL_linear_const_postseason.svg`), so `./build.sh --fg-only --deploy` never verifies a deployed FanGraphs file.
- **Brittle SVG regex check (`pipeline_checks.R`)**: The 30-facet check matches the literal string `font-family: "Arial";`. Any R, `svglite`, or macOS font-config change that alters that attribute will fail the build even when the SVGs are valid.

### Frontend (`docs/`)

- **Click-to-navigate on the 30-team grid breaks when zoomed (`docs/war_explorer.html`, `getGridTeam()`)**: `getGridTeam()` manually computes image coordinates as `imgLeft = wrapperRect.left + pan.x` and `imgDisplayW = plotImage.offsetWidth * scale`. Because `@panzoom/panzoom` scales around `transform-origin: 50% 50%`, `pan.x`/`pan.y` do not equal the top-left offset once `scale !== 1`, causing hover tooltips and clicks to drift off-target when zoomed. Replacing that math with `const rect = plotImage.getBoundingClientRect()` and `(e.clientX - rect.left) / rect.width` fixes it at all zoom levels.
- **Zoom/pan resets on every toggle (`docs/war_explorer.html`, `docs/team_breakdown.html`)**: Both pages attach `plotImage.onload = resetZoom` inside `updatePlot()`. Zooming into a team or position and toggling **bWAR → fWAR**, **Awards**, **Postseason**, **Linear/Log**, or **Z-Score** snaps the viewport all the way back out. Preserving pan/zoom on overlay, source, scale, and width changes (resetting only on team change or Reset Zoom) would make comparisons far smoother.
- **Unprotected `unpkg.com` dependency (`docs/war_explorer.html`, `docs/team_breakdown.html`)**: Both pages load `@panzoom/panzoom@4.5.1` from `unpkg.com` without Subresource Integrity (`integrity=...`) or a local fallback. Because `Panzoom(...)` runs synchronously before `updatePlot()`, any `unpkg.com` outage throws `Panzoom is not defined` and prevents the entire page from initializing. Self-hosting `panzoom.min.js` (~10 KB) in `docs/` removes this single point of failure.
- **Extension mismatch on grid click (`docs/war_explorer.html`)**: Nav links use extensionless Cloudflare pretty URLs (`team_breakdown`, `war_explorer`, `about`), except the grid click handler, which navigates to `team_breakdown.html?...`.
- **Minor frontend polish**:
  - `team_breakdown.html`'s `og:image` points to `plots/all_1901.png` instead of `team_breakdowns/SEA_linear_const.png`.
  - Unused `.overlay-legend` / `.legend-*` CSS rules remain in both interactive pages (plus `select:disabled` in `war_explorer.html`).
  - `war_explorer.html`'s image `onerror` text still references `generate_all_plots.R`.
  - `navigator.clipboard.writeText()` lacks a `.catch()` fallback on non-HTTPS local previews.

## 2. Methodology & Baseball Analytics Critique

### Career-Wide vs. Per-Franchise Position Assignment
- `primary_pos` (C, 1B, 2B, SS, 3B, OF) is computed **career-wide** across all teams, while `DH` and `SP/RP` are computed **per franchise** on the team breakdown page—and `SP/RP` is computed **career-wide** on the grid explorer.
- Consequence 1: The same pitcher (e.g., John Smoltz, Dennis Eckersley, Wade Davis) can appear as an `SP` on the grid explorer and an `RP` on the team breakdown.
- Consequence 2: Players who changed positions between franchises have their stint attributed to the wrong position (e.g., Alex Rodriguez's Yankees years at 3B appear on the NYY **SS** panel; Miguel Cabrera's Marlins years at 3B/OF appear on the MIA **1B** panel). Career DHs like Edgar Martinez and David Ortiz appear under 3B/1B on the grid explorer (which has no DH view) but move to DH on the team breakdown.

### Pitcher Batting WAR & Two-Way Players
- **Pitchers' batting WAR leaks into "Position Players" (`franchise_war_functions.R`, `pipeline_jobs.R`)**: The `batters` grid view uses `WAR_bat` with `position_filter = NULL`, which does not exclude `primary_pos == "P"`. Pitchers' batting WAR is mixed into "Position Players," and Shohei Ohtani is labeled `(P)` on a Position Players chart.
- **Two-way players distort the DH z-score pool (`franchise_war_functions.R`)**: `compute_position_year_stats()` sums batting and pitching WAR (`all_war`) into a player's single most-played position for that year. In Shohei Ohtani's two-way seasons, his combined ~9–10 WAR inflates the DH league mean and SD, even though `team_position_breakdown.R` plots only his *batting* WAR on the DH panel and compares it against that inflated pool.

### First-Season WAR & Season-Interval Representation
- **Current issue**: Lines begin at `(year_1, WAR_1)` rather than starting from `0`. Because `top_segments` uses `lead(war_zscore_clamped)`, $N$ seasons produce only $N - 1$ segments—a historic rookie season (e.g., Ichiro 2001, Fred Lynn 1975) has no rising slope segment and its z-score dominance width is discarded.
- **Recommended fix (Season Intervals)**: Treat each season `t` as an interval from Opening Day (`t`) to end-of-season (`t + 1`), drawing a segment from `(t, cumWAR_before_t)` to `(t + 1, cumWAR_after_t)` with width = `year t`'s z-score.
  - A player's line starts at `0` on Opening Day of their actual debut year (`2001.0`), avoiding any misleading point in `year_1 - 1`.
  - Every season—including rookie seasons—gets a true slope segment and z-score width.
  - One-season return stints (e.g., Albert Pujols 2022) become real sloped segments across that season rather than isolated dots.

### Z-Score & Era-Window Trade-Offs
- **Traded players' partial-season WAR**: `compute_position_year_stats()` sums traded players across clubs for the league baseline, but `team_position_breakdown.R` computes `(WAR - mean_WAR) / sd_WAR` using only the player's WAR with *that one franchise* in the trade year, artificially suppressing line width during trade years.
- **Z-score clamping & skewness**: Clamping z-scores to `[0, 4]` makes a `-2σ` collapse visually identical to a `0σ` average season. Because WAR among qualified regulars is right-skewed, outlier seasons pull the mean/SD up; robust z-scores (median/IQR) or percentile ranks would behave more evenly across eras.
- **Era-window carry-over (design trade-off)**: Carrying pre-era cumulative WAR across `start_year` (e.g., Mantle entering 1961 at ~70 WAR) preserves true career continuity, which is a defensible editorial choice. However, it keeps original franchises' lines stretching to 110–140 WAR in the 1961 view—compressing expansion clubs on the shared y-axis despite the "equal footing" framing—and lets a #4 in-era player visually tower over the #1 in-era player. Adding a brief subtitle note (*"Ranked by 1961+ WAR; lines show full franchise cumulative WAR"*) clarifies the behavior.
- **Shared y-axis compression**: On the 30-team grid, all facets share `0` to `max(cumWAR) * 1.1`. Expansion clubs (TBR, MIA, ARI, COL, WSN) are compressed into the bottom quarter of their panels.
- **Postseason overlay semantics**: Only series *won* (plus pre-1969 pennants) draw vertical lines; losing a Wild Card or Division Series draws nothing, which can read as missing data unless clearly labeled as "series won."

## 3. Documentation vs. Implementation Contradictions

- **`docs/about.html`**:
  - Claims *"Two-way players like Ohtani are assigned one position — there is no special handling to capture contributions at multiple positions."* Outdated: `team_position_breakdown.R` and the Oct 30 changelog now split Ohtani's batting WAR (DH) and pitching WAR (SP).
  - Claims *"Postseason overlays add vertical lines at each year the franchise appeared in the playoffs."* Actual code only marks seasons with at least one postseason series *won* (or a pre-1969 pennant).
  - Claims *"Pitchers are classified as SP or RP based on whether games started exceed 50% of total games for that franchise."* Only true on `team_breakdown.html`; `war_explorer.html` classifies SP/RP career-wide.
  - Claims DH requires *"more DH than fielding games"* (>50%), while code uses `dh_games > field_games * 0.5` (>33.3%).
- **`docs/changelog.html`**:
  - Oct 30 entry states *"the 1901–02 Baltimore Orioles also follow Lahman's and Baseball-Reference's lineage into the Yankees,"* contradicting `.defunct_as_na()` in `franchise_war_functions.R`, which explicitly excludes 1901–02 `BLA` from NYY.
  - Oct 29 entry claims *"text is selectable"* after switching to SVG, but both pages embed SVGs via `<img src="...">`, which disables browser text selection.
  - Contains leftover placeholder comment `<!-- WRITEUP: Brice's own notes go here -->`.

## 4. Product, UX & Architecture Improvements

- **Wire up or remove the 132 unused CSVs**: `render.R` builds 132 full `ggplot2` objects solely to extract `attr(p, "top_players")` and write `docs/data{_fg}/*.csv`, `pipeline_checks.R` validates them, and Cloudflare deploys them—yet no page loads them. Either render a collapsible Top-5 table below the grid explorer (also helpful on smaller screens) or stop generating them.
- **Decouple data preparation from plotting (`franchise_war_functions.R`, `render.R`)**: Splitting `compute_franchise_war_data()` from `generate_franchise_war_plot()` eliminates redundant plot construction and enables direct unit testing of the math.
- **Consider client-side interactive rendering (or a hybrid)**: Pre-rendering ~1,010 static SVGs produces crisp vector output, but leaves users without hover tooltips (year, seasonal WAR, cumulative WAR, age), player search, or click-to-highlight. Exporting compact JSON per team/position and rendering with Observable Plot, D3, or ECharts would cut deploy size dramatically while making the site genuinely exploratory.
- **Add a `DH` filter to the grid explorer & unify classification rules**: Align `SP/RP`, `DH`, and fielding positions across both views—ideally per franchise or per season rather than career-wide.
- **Add a `testthat` unit test suite**: Cover synthetic edge cases (pure DH, two-way player, mid-season traded All-Star, returning multi-stint player, 60-game shortened season) that live-data integration checks miss.
- **Repo & build hygiene**:
  - Remove unused constants (`ERAS`, `POSITIONS`, `PLAYER_TYPES` in `franchise_war_functions.R`) and contradictory comments (`team_position_breakdown.R` lines 156 vs. 233).
  - Avoid mutating tracked HTML files in-place during local builds (`perl -pi -e` in `build.sh` Step 6 creates dirty git diffs on every run).
  - Archive or remove legacy root/docs files (`index_old.html`, `indexHoF.html`, old PNGs, `experiment_density.R`).

## 5. High-Value Questions to Ask of This Project

Because both Baseball-Reference and FanGraphs WAR are already aligned on the same `player_ID` and franchise lineage, the dataset is positioned to explore several compelling follow-up questions:

1. **Where do bWAR and fWAR disagree most by franchise and position?** A diff view would surface catcher framing, FIP vs. RA9 pitching legacies (e.g., Nolan Ryan, Greg Maddux, Aaron Nola), and defensive metric splits.
2. **How top-heavy is each franchise's history?** Measuring the Top-5 share (or Gini concentration) of total franchise WAR contrasts star-concentrated clubs (Mariners, Angels) against deep organizations (Cardinals, Dodgers).
3. **Should WAR follow the position played *each season*?** Splitting cumulative WAR by actual seasonal position for multi-position icons (Ernie Banks, Craig Biggio, Robin Yount, Pete Rose, Mookie Betts, Alex Rodriguez) would tell a truer story of how a franchise filled each spot over time.
4. **How do franchises compare on peak or age-adjusted curves?** Plotting cumulative WAR by **player age** or **7-year peak WAR** separates peak dominance from 20-year longevity; normalizing by franchise age puts 1901 and 1998 clubs on true equal footing.
5. **Homegrown vs. acquired legends**: Joining draft/signing or first-franchise data would reveal which franchises built their Mount Rushmore internally versus through trades and free agency.
6. **Do championships align with top-5 peaks?** Quantifying how often World Series titles occur during steep slopes (high z-score thickness) of top-5 icons versus balanced "gap year" rosters turns the postseason overlay into a testable thesis.
