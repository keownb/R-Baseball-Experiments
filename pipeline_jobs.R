# pipeline_jobs.R
# Single source of truth for WHAT the site needs rendered. The renderer
# (render.R) executes these jobs; the validator (pipeline_checks.R) checks that
# every one of them exists on disk and matches the data. The HTML pages build
# the same filenames from their controls, and validate_html_contract() checks
# that those filenames are a subset of what is rendered.
#
# Filename contracts (see README):
#   plots{_fg}/{pos}_{era}[_zscore].svg
#   data{_fg}/{pos}_{era}.csv
#   team_breakdowns{_fg}/{TEAM}_{linear|log}_{const|zscore}.svg
#   plots{_fg}/all_1901.png, team_breakdowns{_fg}/SEA_linear_const.png  (landing cards)
# Each SVG holds every overlay as a switchable layer (award markers, postseason
# lines and, on the team breakdowns, the gap-year names): the pages show and hide
# them with CSS. Until December 2026 each overlay combination was a file of its
# own ({name}_awards.svg, _postseason.svg, _all.svg), four times as many files.

# 1876 is the first season any of the 30 franchises has under franchise_map() (ATL and CHC;
# CIN, PIT and STL 1882, PHI and SFG 1883, LAD 1884). 1901 stays the pages' default era.
PIPELINE_ERAS <- c(1876, 1901, 1961, 1969, 1977, 1993, 1998)
# The eras that had charts while every overlay combination was a file of its own: only their
# charts have old addresses to redirect (old_chart_redirects() below).
ERAS_WITH_OLD_ADDRESSES <- c(1901, 1961, 1969, 1977, 1993, 1998)

GRID_POSITIONS <- list(
  all      = list(source = "combined", filter = NULL, label = "All Players"),
  batters  = list(source = "batting",  filter = NULL, label = "Position Players"),
  pitchers = list(source = "pitching", filter = NULL, label = "Pitchers"),
  C  = list(source = "batting",  filter = "C",  label = "Position Players"),
  `1B` = list(source = "batting", filter = "1B", label = "Position Players"),
  `2B` = list(source = "batting", filter = "2B", label = "Position Players"),
  SS = list(source = "batting",  filter = "SS", label = "Position Players"),
  `3B` = list(source = "batting", filter = "3B", label = "Position Players"),
  OF = list(source = "batting",  filter = "OF", label = "Position Players"),
  SP = list(source = "pitching", filter = "SP", label = "Pitchers"),
  RP = list(source = "pitching", filter = "RP", label = "Pitchers")
)

# Positions that can get a z-score (variable line width) grid variant. The
# explorer page dropped its line-width control in March 2026 (commit d6b5d58),
# so these 192 files per source are not rendered unless GRID_ZSCORE is TRUE.
Z_POSITIONS <- c("C", "1B", "2B", "SS", "3B", "OF", "SP", "RP")
GRID_ZSCORE <- FALSE

# The grid views on which a label that clips another label's name and has no clean place
# to go may, as a last resort, move onto a player line or an All-Star dot by the end of
# its own line (find_label_spot() in label_repair.R). Every view, since December 2026:
# the rule was made for the pitchers view, whose labels had lost their " (P)" and left
# three names clipped that had been whole, and the site's owner then chose it for the
# other views too. The team breakdowns do not have it (no label hides another's name
# there).
LAST_RESORT_VIEWS <- names(GRID_POSITIONS)

# The layers a page can switch in a chart of each kind (see SWITCHABLE LAYERS in
# franchise_war_functions.R); the validator checks every SVG has them.
CHART_LAYERS <- list(grid = c("awards", "postseason", "labels"), breakdown = c("awards", "postseason", "names", "labels"))

TEAMS <- c(
  BAL = "Baltimore Orioles", BOS = "Boston Red Sox", NYY = "New York Yankees",
  TBR = "Tampa Bay Rays", TOR = "Toronto Blue Jays", CHW = "Chicago White Sox",
  CLE = "Cleveland Guardians", DET = "Detroit Tigers", KCR = "Kansas City Royals",
  MIN = "Minnesota Twins", HOU = "Houston Astros", LAA = "Los Angeles Angels",
  OAK = "Oakland Athletics", SEA = "Seattle Mariners", TEX = "Texas Rangers",
  ATL = "Atlanta Braves", MIA = "Miami Marlins", NYM = "New York Mets",
  PHI = "Philadelphia Phillies", WSN = "Washington Nationals", CHC = "Chicago Cubs",
  CIN = "Cincinnati Reds", MIL = "Milwaukee Brewers", PIT = "Pittsburgh Pirates",
  STL = "St. Louis Cardinals", ARI = "Arizona Diamondbacks", COL = "Colorado Rockies",
  LAD = "Los Angeles Dodgers", SDP = "San Diego Padres", SFG = "San Francisco Giants"
)

WAR_SOURCES <- c("br", "fg")

source_suffix <- function(src) if (identical(src, "fg")) "_fg" else ""

# Output directories for one WAR source under the folder a build renders into (build/stage).
# Every caller passes `root`; the default is that folder, never one that git tracks.
output_dirs <- function(src, root = "build/stage") {
  sfx <- source_suffix(src)
  list(plots      = file.path(root, paste0("plots", sfx)),
       data       = file.path(root, paste0("data", sfx)),
       breakdowns = file.path(root, paste0("team_breakdowns", sfx)))
}

grid_jobs <- function(src, root = "build/stage", ext = "svg") {
  dirs <- output_dirs(src, root)
  jobs <- list()
  for (era in PIPELINE_ERAS) {
    for (pos_name in names(GRID_POSITIONS)) {
      pc <- GRID_POSITIONS[[pos_name]]
      bn <- sprintf("%s_%d", tolower(pos_name), era)
      widths <- list(list(n = "", vw = FALSE))
      if (GRID_ZSCORE && !is.null(pc$filter) && pc$filter %in% Z_POSITIONS) widths[[2]] <- list(n = "_zscore", vw = TRUE)
      for (wm in widths) {
        jobs[[length(jobs) + 1]] <- list(
          kind = "grid", id = sprintf("%s%s", bn, wm$n),
          fname = file.path(dirs$plots, sprintf("%s%s.%s", bn, wm$n, ext)),
          sn = pc$source, tl = pc$label, era = era, pf = pc$filter,
          vw = wm$vw, sa = TRUE, sp = TRUE, lm = TRUE, lr = pos_name %in% LAST_RESORT_VIEWS)
      }
      jobs[[length(jobs) + 1]] <- list(
        kind = "grid_csv", id = paste0(bn, ".csv"),
        fname = file.path(dirs$data, paste0(bn, ".csv")),
        sn = pc$source, tl = pc$label, era = era, pf = pc$filter)
    }
  }
  # Raster copy of the default view (overlays off) for the landing-page card and og:image
  jobs[[length(jobs) + 1]] <- list(
    kind = "grid", id = "all_1901.png", fname = file.path(dirs$plots, "all_1901.png"),
    sn = "combined", tl = "All Players", era = 1901, pf = NULL,
    vw = FALSE, sa = FALSE, sp = FALSE, lm = FALSE)
  jobs
}

breakdown_jobs <- function(src, root = "build/stage", ext = "svg") {
  dirs <- output_dirs(src, root)
  jobs <- list()
  for (tc in names(TEAMS)) for (sc in c("linear", "log")) for (wn in c("const", "zscore")) {
    jobs[[length(jobs) + 1]] <- list(
      kind = "breakdown", id = sprintf("%s_%s_%s", tc, sc, wn),
      fname = file.path(dirs$breakdowns, sprintf("%s_%s_%s.%s", tc, sc, wn, ext)),
      tc = tc, tn = unname(TEAMS[[tc]]), il = (sc == "log"), iz = (wn == "zscore"),
      sa = TRUE, sp = TRUE, lm = TRUE)
  }
  jobs[[length(jobs) + 1]] <- list(
    kind = "breakdown", id = "SEA_linear_const.png",
    fname = file.path(dirs$breakdowns, "SEA_linear_const.png"),
    tc = "SEA", tn = unname(TEAMS[["SEA"]]), il = FALSE, iz = FALSE, sa = FALSE, sp = FALSE, lm = FALSE)
  jobs
}

all_jobs <- function(kind = c("grid", "breakdowns"), src, root = "build/stage", ext = "svg") {
  kind <- match.arg(kind)
  if (kind == "grid") grid_jobs(src, root, ext) else breakdown_jobs(src, root, ext)
}

# Every file the site expects for one source (plots, CSVs, breakdowns, cards)
expected_files <- function(src, root = "build/stage", ext = "svg") {
  vapply(c(grid_jobs(src, root, ext), breakdown_jobs(src, root, ext)),
         function(j) j$fname, character(1))
}

# Until December 2026 every overlay combination of a chart was a file of its own:
# {name}_awards.svg, {name}_postseason.svg and {name}_all.svg beside {name}.svg. Those
# addresses answer with a redirect to the one file that now holds every overlay, so a
# link or an embedded image from before still shows the chart. Cloudflare reads the
# rules from _redirects when the site is deployed (it does not serve the file itself).
# The file is kept in site/public/, from where the pages' build copies it into
# site/dist/; the output check compares the built copy with these lines.
OLD_OVERLAY_SUFFIXES <- c("_awards", "_postseason", "_all")
old_chart_redirects <- function(sources = WAR_SOURCES) {
  lines <- character(0)
  for (src in sources) for (j in c(grid_jobs(src, ""), breakdown_jobs(src, ""))) {
    if (!grepl("\\.svg$", j$fname)) next
    if (!is.null(j$era) && !(j$era %in% ERAS_WITH_OLD_ADDRESSES)) next
    lines <- c(lines, sprintf("%s%s.svg %s 301", sub("\\.svg$", "", j$fname), OLD_OVERLAY_SUFFIXES, j$fname))
  }
  c("# Old chart addresses (one file per overlay combination, until December 2026) -> the chart",
    "# that now holds every overlay. Written by write_old_chart_redirects() in pipeline_jobs.R.",
    lines)
}
write_old_chart_redirects <- function(root = "site/public") writeLines(old_chart_redirects(), file.path(root, "_redirects"))

# Files the pages load that no render writes: they are kept in site/public/ and deployed
# with the pages. The zoom library (Panzoom 4.5.1, MIT licence) came from a CDN until December 2026;
# the site now serves its own copy, so the chart pages run no script from another host.
# Path under site/public/ = md5 of the file as published (@panzoom/panzoom 4.5.1,
# dist/panzoom.min.js, 10025 bytes); the output check compares it.
SITE_LIBRARIES <- c("vendor/panzoom-4.5.1.min.js" = "5773530d60f9e70e51f41ae108cb78a5")

# Path of the per-run manifest written by render.R and read by the validator
manifest_path <- function(kind, src, root = "build/stage") {
  file.path(root, "build", sprintf("manifest_%s_%s.json", kind, src))
}
