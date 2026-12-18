# check_bottom5.R — this build's own checks (nothing of the site's QA is used or touched).
#   (from the repo's root)  Rscript bottom5/check_bottom5.R build/bottom5
# 1 files: every chart of the manifest is there, with its layers and legends, no marks left
# 2 layers: label and postseason-line counts in each file equal what the render recorded
# 3 picks: Bottom 5 per position is 5 players (fewer only if the position has fewer), none of
#   them a Top 5 player, each one named in the file's Bottom 5 layer
# 5 tags: every Top 5 and Bottom 5 player has tagged lines and a tagged name in his panel, the
#   table's total is his WAA, every id is well formed
# 4 picks again, worked out a second way straight from the BR feeds (30 whole-history charts)
Sys.setenv(WAR_KEEP_CACHED_FEEDS = "1")
OUT <- commandArgs(TRUE)[1]
# --charts DIR: where the charts are (default: OUT/charts), as for render_bottom5.R
CHARTS <- { a <- commandArgs(TRUE); i <- match("--charts", a); if (is.na(i)) file.path(OUT, "charts") else a[i + 1] }
suppressPackageStartupMessages({ source("franchise_war_functions.R"); source("team_position_breakdown.R"); source("pipeline_jobs.R") })
fails <- character(0); notes <- character(0); n <- 0
note <- function(cond, msg) if (!isTRUE(cond)) notes <<- c(notes, msg)
ok <- function(cond, msg) { n <<- n + 1; if (!isTRUE(cond)) fails <<- c(fails, msg) }
man <- jsonlite::read_json(file.path(OUT, "manifest.json")); pl <- read.csv(file.path(OUT, "players.csv"), stringsAsFactors = FALSE)
want <- c(names(TEAMS), paste0(names(CURRENT_CLUB_SINCE), "_current"))
ids <- vapply(man, `[[`, "", "id")
ok(setequal(ids, want), paste("charts in the manifest:", length(ids), "of", length(want)))
unesc <- function(s) gsub("&apos;|&#39;", "'", gsub("&amp;", "&", s))
for (m in man) {
  f <- file.path(CHARTS, paste0(m$id, ".svg")); if (!file.exists(f)) { ok(FALSE, paste(m$id, "no file")); next }
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  ok(grepl("</svg>", x[length(x)], fixed = TRUE), paste(m$id, "file not closed"))
  ok(!any(grepl("#FE01", x, fixed = TRUE)), paste(m$id, "layer marks left"))
  ok(sum(grepl("class='lgd lgd-", x, fixed = TRUE)) == 4, paste(m$id, "legends"))
  # the line legend: the three kinds of line and nothing else (every chart)
  lg <- which(startsWith(x, "<g class='lgd lgd-lines'"))
  ok(length(lg) == 1 && all(startsWith(x[lg + 1:3], "<line ")) && all(startsWith(x[lg + 4:6], "<text ")) && x[lg + 7] == "</g>",
     paste(m$id, "line legend: three keys"))
  # the Last Place legend (every chart): a legend of its own as the Postseason legend is, with its
  # title, the three line styles and their three labels; first in its row (left of Postseason);
  # each key drawn as the chart's last-place lines are (rust, the lines' own width and opacity)
  ll <- which(startsWith(x, "<g class='lgd lgd-lastplace' data-x='")); lps <- which(startsWith(x, "<g class='lgd lgd-postseason' data-x='"))
  lgd_x <- function(i) as.numeric(sub("^<g class='lgd lgd-[a-z]+' data-x='([-0-9.]+)'.*$", "\\1", x[i]))
  lgd_w <- function(i) as.numeric(sub("^.* data-w='([-0-9.]+)'.*$", "\\1", x[i]))
  style_of <- function(l, what) sub(sprintf("^.*[' ]%s: ([^;]+);.*$", what), "\\1", l)
  drawn <- grep("^<line ", x[which(x == "<g class='lyr-lastplace'>") + 1], value = TRUE)     # a last-place line of the chart, if it has one
  # the keys: only the levels the club has a season of, from left to right division, league, baseball
  has <- rev(sort(unique(as.integer(unlist(m$last_place))))); k <- length(has)
  want_lab <- c("Last in baseball", "Last in league", "Last in division")[has]
  if (k == 0) ok(length(ll) == 0, paste(m$id, "no last-place season: no Last Place legend")) else
  ok(length(ll) == 1 && length(lps) == 1 && !grepl("data-row", x[ll], fixed = TRUE) &&
       sub("^<text [^>]*>([^<]*)</text>$", "\\1", x[ll + 1]) == "Last Place" &&
       all(startsWith(x[ll + 1 + seq_len(k)], "<line ")) && x[ll + 2 + 2 * k] == "</g>" &&
       identical(sub("^<text [^>]*>([^<]*)</text>$", "\\1", x[ll + 1 + k + seq_len(k)]), want_lab) &&
       identical(grepl("stroke-dasharray", x[ll + 1 + seq_len(k)]), has != 1L) && all(grepl("stroke: #A63D2F;", x[ll + 1 + seq_len(k)], fixed = TRUE)) &&
       all(style_of(x[ll + 1 + seq_len(k)], "stroke-width") == "0.85") && all(style_of(x[ll + 1 + seq_len(k)], "stroke-opacity") == "0.50") &&
       lgd_x(ll) < lgd_x(lps) && lgd_w(ll) > 0 && abs(lgd_x(ll) + lgd_w(ll) - lgd_x(lps)) < 0.011,
     paste(m$id, "Last Place legend: its title, a key for each level the club has (division, league, baseball) in the lines' own drawing, left of Postseason"))
  ok(length(drawn) == 0 || (all(style_of(drawn, "stroke-width") == "0.85") && all(style_of(drawn, "stroke-opacity") == "0.50") && all(grepl("stroke: #A63D2F;", drawn, fixed = TRUE))),
     paste(m$id, "last-place lines are not drawn as their keys are"))
  # each layer's lines: from its opening tag to the next </g>
  inside <- function(cls) { o <- which(x == sprintf("<g class='lyr-%s'>", cls)); cl <- which(x == "</g>")
    unlist(lapply(o, function(i) x[seq(i + 1, min(cl[cl > i]) - 1)[seq_len(min(cl[cl > i]) - 1 - i)]])) }
  for (cls in c("postseason", "labels", "bottom", "lastplace")) ok(sum(x == sprintf("<g class='lyr-%s'>", cls)) == m$n_positions, paste(m$id, cls, "groups"))
  texts <- function(cls) { t <- grep("^<text ", inside(cls), value = TRUE); unesc(sub("^<text [^>]*>([^<]*)</text>$", "\\1", t)) }
  ok(length(texts("labels")) == m$n_top_labels, paste(m$id, "top labels", length(texts("labels")), "vs", m$n_top_labels))
  bt <- texts("bottom")
  ok(length(bt) == m$n_bottom_labels, paste(m$id, "bottom labels", length(bt), "vs", m$n_bottom_labels))
  ps <- inside("postseason")
  ok(sum(grepl("^<line ", ps)) == length(m$postseason) * m$n_positions, paste(m$id, "postseason lines"))
  ok(sum(grepl("^<line ", inside("lastplace"))) == length(m$last_place) * m$n_positions, paste(m$id, "last-place lines"))
  aw <- inside("awards")
  ok(sum(grepl("^<(circle|polygon|path) ", aw)) == m$n_awards_top + m$n_awards_bottom, paste(m$id, "award markers", sum(grepl("^<(circle|polygon|path) ", aw)), "vs", m$n_awards_top + m$n_awards_bottom))
  p <- pl[pl$chart == m$id, ]
  ok(length(unique(p$position)) == m$n_positions, paste(m$id, "positions in players.csv"))
  for (pos in unique(p$position)) {
    b <- p[p$position == pos & p$kind == "bottom", ]; t <- p[p$position == pos & p$kind == "top", ]
    # thin positions (a National League club's DH): told, not failed; that is the rule, not a fault of the build
    note(nrow(b) >= 5, paste(m$id, pos, "Bottom 5 has only", nrow(b), "(no more players at the position)"))
    ok(!any(b$player_ID %in% t$player_ID), paste(m$id, pos, "a player is top and bottom"))
    note(nrow(t) == 0 || max(b$WAA) <= min(t$WAA), paste(m$id, pos, "a Bottom 5 player has more WAA than a Top 5 player (Top 5 needs 2+ seasons)"))
  }
  # ---- the player tags (tag_svg.R) ----
  ok(m$tag_ids_missing == 0 && m$tag_ids_malformed == 0 && m$tag_war_unexplained == 0 && m$tag_label_rows_not_drawn == 0,
     paste(m$id, "tagging: ids missing", m$tag_ids_missing, "malformed", m$tag_ids_malformed, "totals unexplained", m$tag_war_unexplained, "labels not drawn", m$tag_label_rows_not_drawn))
  tl <- grep("^<script type='application/json' class='chart-entities'>", x, value = TRUE)
  ok(length(tl) == 1, paste(m$id, "players' table"))
  if (length(tl) == 1) {
    J <- jsonlite::fromJSON(sub("]]></script>$", "", sub("^[^\\[]*\\[CDATA\\[", "", tl)), simplifyVector = FALSE)
    E <- data.frame(row = seq_along(J$e) - 1L, id = vapply(J$e, function(r) r[[1]], ""), panel = unlist(J$panels)[vapply(J$e, function(r) r[[3]], 1L) + 1L],
                    war = vapply(J$e, function(r) as.numeric(r[[5]]), 1))
    rows_of <- function(re) as.integer(sub(".* data-e='([0-9]+)'.*", "\\1", grep(re, x, value = TRUE)))
    line_rows <- unique(rows_of("^<(polyline|line) data-e='")); name_rows <- unique(rows_of("^<text data-e='"))
    hp <- merge(p, E, by.x = c("player_ID", "position"), by.y = c("id", "panel"), all.x = TRUE)
    ok(!anyNA(hp$row), paste(m$id, "players not in the table:", paste(hp$name[is.na(hp$row)], collapse = ", ")))
    hp <- hp[!is.na(hp$row), ]
    ok(all(hp$row %in% line_rows), paste(m$id, "no tagged line:", paste(hp$name[!hp$row %in% line_rows], collapse = ", ")))
    ok(all(hp$row %in% name_rows), paste(m$id, "no tagged name:", paste(hp$name[!hp$row %in% name_rows], collapse = ", ")))
    ok(all(abs(hp$war - hp$WAA) <= 0.051), paste(m$id, "the table's total is not the WAA of:", paste(hp$name[abs(hp$war - hp$WAA) > 0.051], collapse = ", ")))
  }
  b <- p[p$kind == "bottom", ]
  ok(all(b$name %in% bt) && length(bt) == nrow(b), paste(m$id, "bottom names not all in the file:", paste(setdiff(b$name, bt), collapse = ", ")))
}
# ---- the picks a second way: totals straight from the feeds, filed by the site's rules ----
wd <- suppressWarnings(suppressMessages(load_war_data(source = "br"))); num <- function(v) suppressWarnings(as.numeric(v))
rows <- bind_rows(wd$batting %>% transmute(year_ID, player_ID, team_ID, WAA = num(WAA), primary_pos, player_type),
                  wd$pitching %>% transmute(year_ID, player_ID, team_ID, WAA = num(WAA) + coalesce(num(WAA_adj), 0), primary_pos, player_type)) %>%
  filter(!is.na(WAA), !is.na(primary_pos)) %>% mutate(team = franchise_map(team_ID, year_ID))
dh_all <- club_dh_players(); role_all <- club_pitcher_roles()
for (tc in names(TEAMS)) {
  dh <- dh_all %>% filter(franchise == tc) %>% select(playerID, is_primary_dh); role <- role_all %>% filter(franchise == tc) %>% select(playerID, pitcher_role)
  L <- rows %>% filter(team == tc) %>% left_join(dh, by = c("player_ID" = "playerID")) %>% left_join(role, by = c("player_ID" = "playerID")) %>%
    mutate(position = case_when(player_type == "batter" & !is.na(is_primary_dh) ~ "DH", primary_pos %in% c("LF", "CF", "RF") ~ "OF",
                                primary_pos == "P" & pitcher_role == "RP" ~ "RP", primary_pos == "P" ~ "SP", TRUE ~ primary_pos)) %>%
    group_by(position, player_ID) %>% summarise(seasons = n_distinct(year_ID), WAA = sum(WAA), .groups = "drop") %>%
    group_by(position) %>% mutate(top = seasons >= 2 & rank(-ifelse(seasons >= 2, WAA, -Inf), ties.method = "min") <= 5) %>%
    filter(!top) %>% slice_min(WAA, n = 5, with_ties = TRUE) %>% ungroup()
  b <- pl[pl$chart == tc & pl$kind == "bottom", ]
  for (pos in unique(b$position)) {
    mine <- sort(L$player_ID[L$position == pos]); theirs <- sort(b$player_ID[b$position == pos])
    ok(identical(mine, theirs), sprintf("%s %s: the chart's Bottom 5 (%s) is not the feeds' (%s)", tc, pos, paste(theirs, collapse = " "), paste(mine, collapse = " ")))
  }
}
if (length(notes)) cat(paste0("NOTE ", notes, "\n"), sep = "")
ok(file.exists(file.path(CHARTS, "SEA.png")), "the landing card's picture charts/SEA.png")
# nothing else in the folder: it is uploaded and served as it is
stale <- setdiff(list.files(CHARTS), c(paste0(want, ".svg"), "SEA.png"))
ok(length(stale) == 0, paste("files in the chart folder that are no chart of this build:", paste(head(stale, 5), collapse = ", ")))
cat(sprintf("%d checks, %d failed\n", n, length(fails))); if (length(fails)) { cat(paste0("FAIL ", fails, "\n"), sep = ""); quit(status = 1) }
cat("BOTTOM5 CHECKS PASS\n")
