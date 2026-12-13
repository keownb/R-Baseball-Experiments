# The site's player index: which charts each player has a line on, for the "Find a player"
# box's "On other charts" rows (site/src/scripts/other_charts.js).
#
#   Rscript player_index.R STAGE SOURCE OUT
#
# STAGE is the rendered tree (build/stage), SOURCE br or fg, OUT the file to write
# (site/public/data/players.json or data_fg/players.json). The index is read from the charts
# themselves, from the player table every chart carries (its `chart-entities` block, written by
# tag_svg.R), so it cannot say a player is on a chart he is not on.
#
#  - Team pages: the four variants of a club's chart (linear/log, constant/z-score) hold the same
#    players, so the club's linear constant-width chart is read, and the club is what is kept.
#    A club's "current club only" charts (*_current.svg) are not read: they hold a part of the
#    same players, and the links of the index go to the club's page as it opens.
#  - Grid charts: every view ({pos}_{era}.svg) is read, and the views a player is on are kept.
#
# Output: {"v":1,"src":..,"p":[[id, name, war, clubs, views], ...]}, players by WAR, most first.
# war: his WAR with his best club (summed over his positions there); clubs: his clubs on the
# team pages, most WAR first, space-separated; views: one grid position and the eras he is on
# it, "of 1876 1901 1961" ("" if none). A build that reads fewer charts than it should, or a chart without a player table,
# stops here.
suppressPackageStartupMessages(library(jsonlite))
args <- commandArgs(TRUE)
if (length(args) != 3) stop("usage: Rscript player_index.R STAGE SOURCE OUT")
stage <- args[1]; src <- args[2]; out <- args[3]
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

team_files <- Sys.glob(file.path(stage, paste0("team_breakdowns", sfx), "*_linear_const.svg"))
grid_files <- Sys.glob(file.path(stage, paste0("plots", sfx), "*.svg"))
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
names_of <- rbind(team[, c("id", "name")], grid[, c("id", "name")])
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
  w <- if (!is.na(best[id])) best[[id]] else grid_best[[id]]
  list(id, names_of$name[i], round(w, 1),
       if (is.null(clubs[[id]])) "" else paste(clubs[[id]], collapse = " "),
       if (is.na(views[id])) "" else views[[id]])
})
rows <- rows[order(-vapply(rows, function(r) r[[3]], 0), vapply(rows, function(r) r[[2]], ""))]
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
writeLines(toJSON(list(v = 1L, src = src, p = rows), auto_unbox = TRUE, digits = NA), out, useBytes = TRUE)
message(sprintf("player index (%s): %d players, %d on the grid, from %d team and %d grid charts -> %s",
                src, length(rows), length(unique(grid$id)), length(team_files), length(grid_files), out))
