# The site's player index: which charts each player has a line on, for the "Find a player"
# box's "On other charts" rows (site/src/scripts/other_charts.js).
#
#   Rscript player_index.R STAGE SOURCE OUT [SERVED]
#
# STAGE is the rendered tree (build/stage), SOURCE br or fg, OUT the file to write
# (site/public/data/players.json or data_fg/players.json). SERVED (build/served) is where a
# chart folder is read from when this build did not render it: the index needs the charts of
# every family, and a build of one family (--br-only, --b5-only) has only its own in the stage. The index is read from the charts
# themselves, from the player table every chart carries (its `chart-entities` block, written by
# tag_svg.R), so it cannot say a player is on a chart he is not on.
#
#  - Team pages: the four variants of a club's chart (linear/log, constant/z-score) hold the same
#    players, so the club's linear constant-width chart is read, and the club is what is kept.
#    A club's "current club only" charts (*_current.svg) are not read: they hold a part of the
#    same players, and the links of the index go to the club's page as it opens.
#  - Grid charts: every view ({pos}_{era}.svg) is read, and the views a player is on are kept.
#
#  - Bottom 5 charts (Baseball-Reference only; the FanGraphs index has none, its ids are
#    FanGraphs' own): the 30 clubs' charts of the whole history (bottom5_charts/{TEAM}.svg) are
#    read, and the clubs on whose chart a player has a line are kept. A player who is on a
#    Bottom 5 chart alone (a one-season stay among a position's Bottom 5) is in the index too.
#
# Output: {"v":2,"src":..,"p":[[id, name, war, clubs, views, b5], ...]}, players by WAR, most first.
# b5: his clubs on the Bottom 5 charts, in the order of `clubs` (then the others, lowest WAA
# first), space-separated; the number 1 where they are the same as `clubs`; left out on FanGraphs.
# A seventh field, only for a player who is one of a position's Bottom 5 somewhere: those clubs
# (the pages link to a Bottom 5 chart from the WAR pages only for these).
# war: his WAR with his best club (summed over his positions there); clubs: his clubs on the
# team pages, most WAR first, space-separated; views: one grid position and the eras he is on
# it, "of 1876 1901 1961" ("" if none). A build that reads fewer charts than it should, or a chart without a player table,
# stops here.
suppressPackageStartupMessages(library(jsonlite))
args <- commandArgs(TRUE)
if (!length(args) %in% 3:4) stop("usage: Rscript player_index.R STAGE SOURCE OUT [SERVED]")
stage <- args[1]; src <- args[2]; out <- args[3]; served <- if (length(args) == 4) args[4] else NA
# a chart folder: the stage's if this build rendered it, else the one in build/served
folder <- function(name) {
  if (dir.exists(file.path(stage, name))) return(file.path(stage, name))
  if (!is.na(served) && dir.exists(file.path(served, name))) return(file.path(served, name))
  stop("no ", name, " in ", stage, if (!is.na(served)) paste(" or", served), ": the index needs every chart family (build everything once)")
}
sfx <- if (src == "fg") "_fg" else ""

entities <- function(f) {
  s <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  m <- regmatches(s, regexec("class='chart-entities'><!\\[CDATA\\[(.*?)\\]\\]>", s))[[1]]
  if (length(m) < 2) stop(f, ": no player table (chart-entities)")
  d <- fromJSON(m[2], simplifyVector = FALSE)
  rows <- lapply(d$e, function(r) setNames(r, unlist(d$fields)))
  data.frame(id = vapply(rows, function(r) r$id, ""), name = vapply(rows, function(r) r$name, ""),
             war = vapply(rows, function(r) as.numeric(r$war), 0), stringsAsFactors = FALSE)
}

team_files <- Sys.glob(file.path(folder(paste0("team_breakdowns", sfx)), "*_linear_const.svg"))
grid_files <- Sys.glob(file.path(folder(paste0("plots", sfx)), "*.svg"))
b5_files <- if (src == "br") grep("_current\\.svg$", Sys.glob(file.path(folder("bottom5_charts"), "*.svg")), value = TRUE, invert = TRUE) else character(0)
if (src == "br" && length(b5_files) != 30) stop("expected 30 Bottom 5 charts, found ", length(b5_files))
if (length(team_files) != 30) stop("expected 30 team charts, found ", length(team_files))
if (length(grid_files) != 77) stop("expected 77 grid charts, found ", length(grid_files))

team <- do.call(rbind, lapply(team_files, function(f) {
  e <- entities(f)
  if (nrow(e) == 0) stop(f, ": empty player table")
  e$club <- sub("_.*", "", basename(f)); e
}))
grid <- do.call(rbind, lapply(grid_files, function(f) {
  e <- entities(f); e$view <- sub("\\.svg$", "", basename(f)); e
}))

# WAR per player and club: summed over his positions on the club's chart
club_war <- aggregate(war ~ id + club, data = team, FUN = sum)
club_war <- club_war[order(club_war$id, -club_war$war, club_war$club), ]
# The Bottom 5 charts: WAA per player and club, summed over his positions there
b5 <- if (length(b5_files)) do.call(rbind, lapply(b5_files, function(f) { e <- entities(f); e$club <- sub("\\.svg$", "", basename(f)); e })) else
  data.frame(id = character(0), name = character(0), war = numeric(0), club = character(0))
b5_waa <- if (nrow(b5)) aggregate(war ~ id + club, data = b5, FUN = sum) else b5[, c("id", "club", "war")]
b5_clubs <- lapply(split(b5_waa, b5_waa$id), function(d) setNames(d$war, d$club))
# Where he is one of a position's Bottom 5 (not a greyed Top 5 line): from the build record of
# the Bottom 5 charts (the stage's if this build rendered them, else the served one)
bottom_clubs <- list()
if (src == "br") {
  mf <- file.path(c(stage, served), "build", "manifest_bottom5.json"); mf <- mf[file.exists(mf)]
  if (!length(mf)) stop("no build/manifest_bottom5.json in ", stage, " or ", served)
  for (j in fromJSON(mf[1], simplifyVector = FALSE)) if (is.null(j$since)) for (id in unlist(j$bottom_ids))
    bottom_clubs[[id]] <- union(bottom_clubs[[id]], j$team)
  if (!length(bottom_clubs)) stop(mf[1], ": no Bottom 5 players")
}
names_of <- rbind(team[, c("id", "name")], grid[, c("id", "name")], b5[, c("id", "name")])
names_of <- names_of[!duplicated(names_of$id), ]

ids <- names_of$id
clubs <- split(club_war$club, club_war$id)
best <- tapply(club_war$war, club_war$id, max)
# One grid position per player (the page links to one grid view at most): his own position
# (c ... rp) if he is on one, else batters or pitchers, else all; of equals, the one with more
# eras. Kept as "pos era era ...", the page picks the era.
grid$pos <- sub("_.*", "", grid$view); grid$era <- sub(".*_", "", grid$view)
pos_rank <- function(p) ifelse(p == "all", 3L, ifelse(p %in% c("batters", "pitchers"), 2L, 1L))
views <- tapply(seq_len(nrow(grid)), grid$id, function(ii) {
  g <- grid[ii, ]
  n <- table(g$pos)
  ps <- names(n); ps <- ps[order(pos_rank(ps), -as.integer(n[ps]), ps)]
  paste(c(ps[1], sort(unique(g$era[g$pos == ps[1]]))), collapse = " ")
})
grid_best <- tapply(grid$war, grid$id, max)

rows <- lapply(seq_along(ids), function(i) {
  id <- ids[i]
  on_b5 <- b5_clubs[[id]]
  if (!is.null(on_b5)) {     # in the order of his clubs, then the others, lowest WAA first
    mine <- intersect(clubs[[id]], names(on_b5)); rest <- on_b5[setdiff(names(on_b5), mine)]
    on_b5 <- c(mine, names(rest)[order(rest, names(rest))])
  }
  # a player of the Bottom 5 charts alone has no WAR here: his WAA with the club he has most with
  w <- if (!is.na(best[id])) best[[id]] else if (!is.na(grid_best[id])) grid_best[[id]] else max(b5_clubs[[id]])
  c(list(id, names_of$name[i], round(w, 1),
         if (is.null(clubs[[id]])) "" else paste(clubs[[id]], collapse = " "),
         if (is.na(views[id])) "" else views[[id]]),
    if (src == "br") c(list(if (is.null(on_b5)) "" else if (identical(on_b5, clubs[[id]])) 1L else paste(on_b5, collapse = " ")),
                       if (!is.null(bottom_clubs[[id]])) list(paste(intersect(on_b5, bottom_clubs[[id]]), collapse = " "))))
})
rows <- rows[order(-vapply(rows, function(r) r[[3]], 0), vapply(rows, function(r) r[[2]], ""))]
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
writeLines(toJSON(list(v = 2L, src = src, p = rows), auto_unbox = TRUE, digits = NA), out, useBytes = TRUE)
message(sprintf("player index (%s): %d players, %d on the grid, %d on a Bottom 5 chart (%d on those alone), from %d team, %d grid and %d Bottom 5 charts -> %s",
                src, length(rows), length(unique(grid$id)), length(b5_clubs), length(setdiff(names(b5_clubs), c(team$id, grid$id))),
                length(team_files), length(grid_files), length(b5_files), out))
