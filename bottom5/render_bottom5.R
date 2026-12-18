# render_bottom5.R — the WAA view (Top 5 greyed, Bottom 5 in rust) for every club.
#   (from the repo's root)  Rscript bottom5/render_bottom5.R build/bottom5 [--charts DIR] [--only REGEX] [--cores N]
# --charts: the folder the charts are written into (default: <the folder given>/charts). The site's
#   build.sh gives build/stage/bottom5 and --charts build/stage/bottom5_charts, the folder as served.
# Its own build, beside the site's (bottom5/build.sh; the site's build.sh never calls it): it
# sources the site's plotting functions as they are (cached feeds, never a refresh) and writes
# only under the folder it is given.
# One SVG per club (charts/{TEAM}.svg), pseudo-log, with switchable layers: postseason lines,
# last-place lines (lyr-lastplace), award markers, the Top 5's names (lyr-labels), the Bottom
# 5's names (lyr-bottom), and the site's player tags (tag_svg.R) for the pages' hover names,
# links and Find a player. Six clubs that moved get a second chart of the current club only
# ({TEAM}_current.svg). charts/SEA.png: the landing page's card (last-place lines on, no
# other overlay, no marks or tags).
Sys.setenv(WAR_KEEP_CACHED_FEEDS = "1")
args <- commandArgs(TRUE)
OUT <- normalizePath(args[1], mustWork = FALSE)
opt <- function(flag, default) { i <- match(flag, args); if (is.na(i) || i == length(args)) default else args[i + 1] }
ONLY <- opt("--only", NULL); N_CORES <- as.integer(opt("--cores", 6))
CHARTS <- normalizePath(opt("--charts", file.path(OUT, "charts")), mustWork = FALSE)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); dir.create(CHARTS, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages({ source("franchise_war_functions.R"); source("team_position_breakdown.R"); source("pipeline_jobs.R") })
WAR_SOURCE <- "br"
wd <- suppressWarnings(suppressMessages(load_war_data(source = "br")))
num <- function(x) suppressWarnings(as.numeric(x))
# WAA goes in as the chart's WAR column. Pitchers: BR's WAR = WAA + WAA_adj (leverage) + WAR_rep,
# so their WAA here is WAA + WAA_adj.
WAR_bat <- wd$batting %>% mutate(WAR = num(WAA))
WAR_pitch <- wd$pitching %>% mutate(WAR = num(WAA) + coalesce(num(WAA_adj), 0))
award_data <- load_award_data()

# LAST PLACE (the owner, 2026-12-16: "a last place in division / worst in league / worst in baseball
# overlay"): the mirror of the postseason lines. One line per season the club finished last, styled
# by the widest field it was last in (ties count). Lahman's Teams table, so through its last season.
LAST_LEVELS <- c("Worst record in baseball", "Worst record in league", "Last in division")
LAST_LINETYPES <- c("solid", "dashed", "dotted")
# What the chart's legend calls the three (the site's charts). They are a legend of their own,
# "Last Place", made the way the Postseason legend is made: in the legend's second row (before
# Postseason, as the page's switches stand), each key drawn by its own layer exactly as that layer
# draws its lines (same colour, opacity, width and line type: no override), and a group of its own
# in the file (lgd-lastplace) that the page hides with the Last Place switch. All three are in
# every chart's legend, whether or not the club has a season of each.
LAST_LABELS <- c("Last in baseball", "Last in league", "Last in division")   # by level; the legend lists them the other way round (the owner, 2026-12-17: division, league, baseball from left to right)
LAST_TITLE <- "Last Place"
# Seasons Lahman does not have yet come from standings_<year>.csv beside this script (2026: MLB
# Stats API standings, fetched once on 2026-12-16 with the owner's OK; never fetched by a build).
HERE <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
standings <- ref_table("Teams") %>% filter(lgID %in% c("NL", "AL", "AA", "UA", "PL", "FL"), yearID >= 1876) %>%
  transmute(yearID, lgID = as.character(lgID), divID = as.character(divID), franchise = lahman_franchise(teamID, yearID), W, L)
for (f in list.files(HERE, "^standings_[0-9]{4}\\.csv$", full.names = TRUE)) {
  extra <- read.csv(f, stringsAsFactors = FALSE) %>% mutate(divID = as.character(divID))
  if (!any(standings$yearID %in% extra$yearID)) standings <- bind_rows(standings, extra)
}
last_place <- standings %>%
  mutate(pct = W / (W + L), has_div = !is.na(divID) & divID != "") %>%
  group_by(yearID) %>% mutate(w_mlb = pct == min(pct)) %>%
  group_by(yearID, lgID) %>% mutate(w_lg = pct == min(pct)) %>%
  group_by(yearID, lgID, divID) %>% mutate(w_div = has_div & pct == min(pct)) %>% ungroup() %>%
  mutate(level = case_when(w_mlb ~ 1L, w_lg ~ 2L, w_div ~ 3L)) %>%
  filter(!is.na(level), !is.na(franchise)) %>% select(franchise, yearID, level)
LAST_THROUGH <- max(standings$yearID)

RUST <- "#A63D2F"; TOP_GREY <- "gray30"; BOTTOM_N <- 5
TOP_LBL <- "Top 5 (Team WAA)"; BOT_KEY <- "Bottom 5 (Team WAA)"

bottom5_chart <- function(job) {
  tc <- job$tc; tn <- unname(TEAMS[[tc]])
  site <- !isTRUE(job$png)      # the site's chart: every overlay, layer marks, player tags. The card's PNG: none of them
  p <- suppressMessages((if (site) generate_team_position_plot_settled else generate_team_position_plot)(WAR_bat, WAR_pitch, team_code = tc, team_name = tn,
    show_postseason = site, log_scale = TRUE, show_awards = site, award_data = if (site) award_data else NULL,
    layer_marks = site, since = job$since))
  n_pos <- attr(p, "n_positions"); meta <- attr(p, "meta"); seasons <- attr(p, "hover_seasons")
  # no gap-year lines, dashes or names (the owner, 2026-12-16): those players stay grey lines
  gap_layer <- function(l) {
    x <- l$data; mark <- as.character(l$aes_params$colour %||% "")
    startsWith(mark, SWITCHABLE_LAYERS[["names"]]) ||
      (is.data.frame(x) && (("ghost_run_id" %in% names(x) && !"is_top" %in% names(x)) || "name_x" %in% names(x) ||
        ("px" %in% names(x) && "ghost_run_id" %in% names(x) && all(x$is_best_ghost)) || ("away_from" %in% names(x) && !any(x$is_top))))
  }
  p$layers <- p$layers[!vapply(p$layers, gap_layer, TRUE)]
  names(p$layers) <- paste0("site_layer_", seq_along(p$layers))   # ggplot wants unique layer names
  # Bottom 5: the lowest total with the club at the position, no minimum of seasons or playing
  # time; only the chart's own Top 5 are kept out. A tie for the last place shows every tied player.
  tot <- p$data %>% group_by(position, player_ID, name_common) %>%
    summarise(total = sum(WAR), seasons = n_distinct(year_ID), first = min(year_ID), last = max(year_ID), is_top = any(is_top), .groups = "drop")
  bottom <- tot %>% filter(!is_top) %>% group_by(position) %>% slice_min(total, n = BOTTOM_N, with_ties = TRUE) %>% ungroup()
  d <- p$data %>% semi_join(bottom, by = c("position", "player_ID"))
  away <- d %>% filter(year_gap > 1) %>%
    mutate(x0 = year_ID - year_gap + SEASON_HALF, x1 = year_ID - SEASON_HALF, y0 = cumWAR - WAR) %>% filter(x0 < x1)
  lab <- d %>% group_by(position, player_ID) %>% filter(year_ID == max(year_ID)) %>% ungroup() %>%
    mutate(lx = year_ID + SEASON_HALF, ly = cumWAR)
  aw <- d %>% inner_join(award_data, by = c("player_ID" = "playerID", "year_ID" = "yearID"), relationship = "many-to-many") %>%
    filter(award %in% c("MVP", "CYA", "AS"), is.na(award_franchise) | award_franchise == tc) %>%
    mutate(award = factor(award, levels = c("MVP", "CYA", "AS")), cumWAR = season_mid_y(cumWAR - WAR, cumWAR, TRUE))
  lp <- last_place %>% filter(franchise == tc, is.null(job$since) | yearID >= (job$since %||% 0)) %>% mutate(lt = LAST_LINETYPES[level])
  p <- p +
    # the site's chart: one layer per level, with the level as its opacity (0.5 for every level, the
    # scale below), which gives the three their own legend; colour, width and line type are the
    # layer's own, so a key is drawn as its lines are. Only the levels the club has a season of get
    # a key, as the Postseason legend lists only what the club has (the owner, 2026-12-17). The card: no keys
    (if (site) switchable("names", TRUE, lapply(sort(unique(lp$level)), function(k) {
      geom_vline(data = lp[lp$level == k, "yearID"], aes(xintercept = yearID, alpha = !!LAST_LABELS[[k]]), linetype = LAST_LINETYPES[k], colour = RUST, linewidth = 0.4,
                 key_glyph = "path") }))
     else lapply(sort(unique(lp$level)), function(k) geom_vline(data = lp[lp$level == k, ], aes(xintercept = yearID), linetype = LAST_LINETYPES[k], colour = RUST, alpha = 0.5, linewidth = 0.4))) +
    geom_hline(yintercept = 0, colour = "gray55", linewidth = 0.3) +
    geom_line(data = season_path(d, "stint_id", "cumWAR"), aes(x = px, y = py, group = stint_id, color = !!BOT_KEY), linewidth = 1) +
    (if (nrow(away) > 0) geom_segment(data = away, aes(x = x0, xend = x1, y = y0, yend = y0), colour = RUST, linewidth = 0.5, linetype = "22", alpha = 0.45)) +
    (if (site && nrow(aw) > 0) switchable("awards", TRUE, geom_point(data = aw, aes(shape = award, size = award, fill = award), color = "black", stroke = 0.5, show.legend = FALSE))) +
    switchable("names", site, ggrepel::geom_label_repel(data = lab, aes(x = lx, y = ly, label = name_common), colour = RUST, size = 2.5,
      fill = alpha("white", 0.92), label.size = 0.3, label.r = unit(0, "pt"), label.padding = unit(0.15, "lines"),
      segment.size = 0.3, segment.alpha = 0.6, min.segment.length = 0, max.overlaps = Inf, max.time = 3,
      nudge_y = -0.7, box.padding = 0.25, seed = 42, show.legend = FALSE)) +
    suppressMessages(scale_color_manual(name = NULL, breaks = c(TOP_KEY, BOT_KEY, OTHER_KEY),
      labels = c(TOP_LBL, BOT_KEY, sub("WAR", "WAA", OTHER_KEY)),
      values = setNames(c(TOP_GREY, RUST, "gray75"), c(TOP_KEY, BOT_KEY, OTHER_KEY)))) +
    guides(color = guide_legend(order = 1, override.aes = list(linewidth = c(1.2, 1, 0.3)))) +
    # the Last Place legend: first in the second row, then Postseason and Awards as on a team chart
    (if (site) list(scale_alpha_manual(name = LAST_TITLE, breaks = rev(LAST_LABELS), values = setNames(rep(0.5, 3), LAST_LABELS)),
      guides(alpha = guide_legend(order = 2), linetype = guide_legend(order = 3),
             shape = guide_legend(order = 4, theme = theme(legend.key.width = unit(0.6, "cm"))),
             size = guide_legend(order = 4, theme = theme(legend.key.width = unit(0.6, "cm"))),
             fill = guide_legend(order = 4, theme = theme(legend.key.width = unit(0.6, "cm")))))) +
    labs(title = sprintf("%s — Cumulative WAA by Position%s", tn, if (is.null(job$since)) "" else sprintf(" (since %d)", job$since)),
         subtitle = "Top 5 (grey) and Bottom 5 per position | Bottom 5: lowest cumulative WAA with the club, no playing-time minimum | 0 = average player",
         y = "Cumulative WAA", caption = "Source: Baseball-Reference WAA + Lahman")
  for (i in seq_along(p$layers)) if (inherits(p$layers[[i]]$geom, "GeomLabelPlaced"))
    for (nm in intersect(names(p$layers[[i]]$aes_params), c("colour", "color"))) p$layers[[i]]$aes_params[[nm]] <- TOP_GREY
  p <- suppressMessages(p + scale_y_continuous(trans = "pseudo_log", breaks = c(-50, -20, -10, -5, -2, 0, 2, 5, 10, 20, 50, 100)))
  f <- file.path(CHARTS, paste0(job$id, if (site) ".svg" else ".png"))
  if (!site) { save_plot(f, p, 20, 3 * n_pos + 2, 150); return(list(id = paste0(job$id, ".png"), png = TRUE)) }
  # the site's player tags (tag_svg.R): the Bottom 5's lines, dashes and names are tagged as the
  # Top 5's are; the tooltip's total is the chart's own column, so it is WAA
  # the line legend becomes a group as on the team charts (the pages' pinned legend copies it):
  # save_plot() knows it by its first label, which is this chart's own here (this process only)
  assign("LINE_LEGEND_FIRST_LABEL", TOP_LBL, envir = globalenv())
  # ...and the Last Place legend a group as the Postseason and Awards legends are (lgd-lastplace,
  # with its place and the distance to the next legend): save_plot() knows a legend by its title
  assign("LEGEND_GROUPS", replace(LEGEND_GROUPS, "lastplace", paste0("^", LAST_TITLE, "$")), envir = globalenv())
  tagged <- attr(save_plot(f, p, 20, 3 * n_pos + 2, player_tags = list(src = "br", chart = paste0("bottom5_charts/", job$id),
    panel_col = "position", seasons = seasons, fg_ids = NULL)), "player_tags")
  x <- readLines(f, warn = FALSE)
  # in every panel the first "names" group is the last-place lines, the second the Bottom 5's names
  g <- which(x == "<g class='lyr-names'>"); if (length(g) != 2 * n_pos) stop("layer groups of ", job$id)
  x[g] <- rep(c("<g class='lyr-lastplace'>", "<g class='lyr-bottom'>"), n_pos)
  writeLines(x, f)
  players <- bind_rows(tot %>% filter(is_top) %>% mutate(kind = "top"), bottom %>% mutate(kind = "bottom")) %>%
    transmute(chart = job$id, team = tc, position = as.character(position), kind, player_ID, name = name_common,
              seasons, first, last, WAA = round(total, 2)) %>% arrange(position, kind, WAA)
  list(id = job$id, team = tc, since = job$since, n_positions = n_pos, players = players, bottom_ids = as.list(unique(bottom$player_ID)),   # the Bottom 5 players, for the site's player index
       postseason = meta$postseason_years, last_place = as.list(setNames(lp$level, lp$yearID)), last_place_through = LAST_THROUGH, n_awards_top = meta$layers$awards, n_awards_bottom = nrow(aw),
       n_top_labels = meta$layers$labels, n_bottom_labels = nrow(lab),
       tag_entities = tagged$entities, tag_texts = tagged$texts_tagged, tag_ids_missing = tagged$ids_missing, tag_ids_malformed = tagged$ids_malformed,
       tag_war_unexplained = tagged$war_unexplained, tag_label_rows_not_drawn = tagged$label_rows_not_drawn)
}

jobs <- c(lapply(names(TEAMS), function(tc) list(id = tc, tc = tc, since = NULL)),
          lapply(names(CURRENT_CLUB_SINCE), function(tc) list(id = paste0(tc, "_current"), tc = tc, since = unname(CURRENT_CLUB_SINCE[[tc]]))))
jobs <- c(jobs, list(list(id = "SEA", tc = "SEA", since = NULL, png = TRUE)))
if (!is.null(ONLY)) jobs <- Filter(function(j) grepl(ONLY, j$id), jobs)
message(length(jobs), " charts, ", N_CORES, " cores")
cl <- parallel::makeCluster(min(N_CORES, length(jobs)))
invisible(parallel::clusterEvalQ(cl, suppressPackageStartupMessages({ Sys.setenv(WAR_KEEP_CACHED_FEEDS = "1")
  source("franchise_war_functions.R"); source("team_position_breakdown.R"); source("pipeline_jobs.R") })))
parallel::clusterExport(cl, c("WAR_bat", "WAR_pitch", "award_data", "REF_TABLES", "WAR_SOURCE", "OUT", "CHARTS", "RUST", "TOP_GREY", "BOTTOM_N", "TOP_LBL", "BOT_KEY", "bottom5_chart", "last_place", "LAST_LEVELS", "LAST_LINETYPES", "LAST_LABELS", "LAST_TITLE", "LAST_THROUGH"))
t0 <- Sys.time()
res <- parallel::parLapplyLB(cl, jobs, function(j) tryCatch(bottom5_chart(j), error = function(e) list(id = j$id, error = conditionMessage(e))))
parallel::stopCluster(cl)
bad <- Filter(function(r) !is.null(r$error), res)
for (b in bad) message("FAILED ", b$id, ": ", b$error)
ok <- Filter(function(r) is.null(r$error) && !isTRUE(r$png), res)
if (is.null(ONLY)) {
  write.csv(bind_rows(lapply(ok, `[[`, "players")), file.path(OUT, "players.csv"), row.names = FALSE)
  jsonlite::write_json(lapply(ok, function(r) r[setdiff(names(r), "players")]), file.path(OUT, "manifest.json"), auto_unbox = TRUE, pretty = TRUE, null = "null")
}
message(sprintf("%d charts in %.0f s, %d failed", length(ok), as.numeric(difftime(Sys.time(), t0, units = "secs")), length(bad)))
if (length(bad) > 0) quit(status = 1)
