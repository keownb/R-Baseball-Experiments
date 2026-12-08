# tag_svg.R
# Player tags for the hover names and player links on the chart pages.
#
# The pages show, for any player line under the pointer (a top player's line, his dotted
# years away, a season segment of a z-score chart, a gap-year run, a faint grey roster
# line), that player's name, his years with the club and his total WAR there, and a click
# on the line, on his label or gap-year name, or on the name in the tooltip opens his page
# at Baseball-Reference (bWAR charts) or FanGraphs (fWAR charts) in a new tab. For that the
# page has to know whose line each drawn element is. ggplot cannot name what svglite writes,
# so the chart file names it after the fact:
#
#   - every drawn element of a player (the line elements of the player-line layers, and the
#     box and text of each label and gap-year name) gets ` data-e='N'` as its first
#     attribute: N is a row of the chart's table of players (counted from 0);
#   - an element that lies exactly on another player's element in the same panel also gets
#     ` data-d='K'` right after it: K is a row of the table's `dups`, the players sharing it;
#   - one line just before the closing </svg> holds the table:
#       <script type='application/json' class='chart-entities'><![CDATA[{...}]]></script>
#     {"v":1, "src":"br"|"fg", "chart":"<folder>/<name>", "panels":[...],
#      "fields":["id","name","panel","years","war"], "e":[[id,name,panel,years,war],...],
#      "dups":[[i,j,...],...]}
#     id is the Baseball-Reference id (bWAR) or the FanGraphs playerid (fWAR); a row is a
#     player in a panel (a player and a club on the grid, a player and a position on a
#     team chart); years and WAR are his whole time with the club, as his line's total is
#     (on a team chart that includes the one-season stays the chart does not draw).
#   This is format v1, as handed to the QA on 2026-12-06 (qa/checks/tagging.py). Taking the
#   tags and the table line out gives back, byte for byte, the file without them; the
#   tagger checks that on every file it writes.
#
# HOW AN ELEMENT IS MATCHED TO ITS PLAYER: by its coordinates, never by its place in the
# file (svglite's order matched the data's group order in only 30 of 60 panel-layers of
# 1b_1961). Every player-line layer (GeomLine, and GeomSegment with a mapped xend: the
# z-score season segments and the dotted years away) is bracketed in the drawing with
# pin-prick marks in reserved colours #FE02k0 / #FE02k1 (k = the layer's number among
# them), the same trick as the switchable layers' #FE01A-D marks (SWITCHABLE LAYERS in
# franchise_war_functions.R), so the elements of layer k in each panel are the lines
# between its two marks. The layer's data, converted to the panel's SVG coordinates
# (ggplot_build()'s x/y ranges, the y scale's transformation, the panel's clip rectangle,
# which svglite writes into the clip-path id), must then give each element exactly one
# data group: the same number of points, each within 0.011 (svglite writes 2 decimals).
# Several candidates are settled by stroke colour and width, then by elimination, then by
# the exact written coordinates, then by a clearly nearest fit; groups that are identical
# are assigned in order and the element is marked as shared (data-d). Anything else stops
# the job. Labels and gap-year names are matched by panel, layer and exact text (two players
# of one name in one panel: by the nearest place). The marks never reach the site.
#
# Only the site's charts are tagged (save_plot(..., player_tags = ...), from render_job.R
# when a chart is drawn with layer marks). render_one_job(job, player_tags = FALSE) draws
# the same chart untagged.

TAG_MARK_COLOUR <- "#FE02"           # + layer number (1-9) + 0 (start) / 1 (end)
TAG_MARK_RE <- "^<circle [^>]*stroke: #FE02([0-9])([01]); fill: #FE02[0-9][01];' />$"
TAG_MM_TO_SVG <- 72.27 / 25.4 * 0.75  # ggplot linewidth (mm) -> svglite stroke-width
TAG_TOL <- 0.011                      # svglite writes coordinates with 2 decimals
PLAYER_TAG_RE <- " data-e='[0-9]+'( data-d='[0-9]+')?"
ENTITY_TABLE_START <- "<script type='application/json' class='chart-entities'><![CDATA["
PLAYER_ADDRESS <- c(br = "https://www.baseball-reference.com/players/%s/%s.shtml",
                    fg = "https://www.fangraphs.com/statss.aspx?playerid=%s")
# what an id must look like for its address to be well formed (the QA's rule, B3)
PLAYER_ID_RE <- c(br = "^[a-z'._-]{2,7}[0-9]{2}$", fg = "^[0-9]+$")

# A layer that draws player lines: a line, or a segment whose end is mapped (a z-score
# season or a dotted stretch away; not an annotation)
is_player_line_layer <- function(l) {
  inherits(l$geom, "GeomLine") || (inherits(l$geom, "GeomSegment") && !is.null(l$mapping$xend))
}

# The plot with its player-line layers bracketed by the #FE02 marks
with_player_line_marks <- function(p) {
  k_of <- cumsum(vapply(p$layers, is_player_line_layer, logical(1)))
  if (max(c(0, k_of)) > 9) stop("more than 9 player-line layers: the marks have one digit for the layer")
  mark <- function(k, edge) annotate("point", x = -Inf, y = -Inf, size = 0.01, colour = sprintf("%s%d%d", TAG_MARK_COLOUR, k, edge))
  layers <- list()
  for (i in seq_along(p$layers)) {
    layers <- c(layers, if (is_player_line_layer(p$layers[[i]])) c(list(mark(k_of[i], 0)), p$layers[i], list(mark(k_of[i], 1))) else p$layers[i])
  }
  p$layers <- layers
  p
}

# The lines of a chart file without player tags and without the players' table: what the
# same chart is without hover names (readers of the file that know nothing of the tags,
# like count_chart_problems() in label_repair.R, read it through this)
svg_without_player_tags <- function(x) {
  x <- x[!startsWith(x, ENTITY_TABLE_START)]
  sub(paste0("^(<[a-z]+)", PLAYER_TAG_RE, " "), "\\1 ", x, useBytes = TRUE)
}

# Every player's FanGraphs playerid, from the FanGraphs data (fangraphs_data.R keeps it as
# fg_id); the one most of his rows carry if there were ever two
player_fg_ids <- function(war_bat, war_pitch) {
  bind_rows(war_bat %>% select(player_ID, fg_id), war_pitch %>% select(player_ID, fg_id)) %>%
    filter(!is.na(fg_id), fg_id != "") %>%
    count(player_ID, fg_id) %>%
    group_by(player_ID) %>%
    summarise(fg_id = as.character(fg_id[which.max(n)]), .groups = "drop")
}

# Years as the tooltip writes them: runs of consecutive seasons, "1986–1991, 2001"
years_text <- function(y) {
  y <- sort(unique(y)); br <- c(0, which(diff(y) > 1), length(y))
  paste(vapply(seq_len(length(br) - 1), function(i) {
    a <- y[br[i] + 1]; z <- y[br[i + 1]]
    if (a == z) as.character(a) else paste0(a, "–", z)
  }, ""), collapse = ", ")
}

.hexcol <- function(v) {
  out <- rep(NA_character_, length(v)); ok <- !is.na(v)
  if (any(ok)) out[ok] <- toupper(grDevices::rgb(t(grDevices::col2rgb(v[ok])), maxColorValue = 255))
  out
}
.nums <- function(s) as.numeric(strsplit(trimws(s), "[ ,]+")[[1]])
.unescape <- function(s) {
  s <- gsub("&lt;", "<", s, fixed = TRUE); s <- gsub("&gt;", ">", s, fixed = TRUE)
  s <- gsub("&quot;", "\"", s, fixed = TRUE); s <- gsub("&#39;", "'", s, fixed = TRUE); gsub("&amp;", "&", s, fixed = TRUE)
}
.line_ends <- function(s) as.numeric(regmatches(s, regexec("x1='([-0-9.]+)' y1='([-0-9.]+)' x2='([-0-9.]+)' y2='([-0-9.]+)'", s))[[1]][2:5])
.polyline_points <- function(s) sub("^<polyline points='([^']*)'.*$", "\\1", s)

# Tag a chart file. `file` was drawn from with_player_line_marks(p) and has been through
# wrap_svg_layers(); it is rewritten tagged, with the marks taken out. `p` is the chart
# WITHOUT the line marks (its layer numbers are the ones the marks count).
# tags: list(src = "br"|"fg", chart = "<folder>/<name>", panel_col = "franchise"|"position",
#            seasons = player_ID, panel, year_ID, WAR, name: the chart's own seasons per
#                      player and panel (attr(p, "hover_seasons")),
#            fg_ids = player_ID, fg_id (fWAR charts; player_fg_ids()))
# Stops on anything it cannot match. Returns (invisibly) the facts of the tagging.
tag_player_lines <- function(file, p, tags) {
  chart_id <- tags$chart; src <- tags$src; fcol <- tags$panel_col
  if (!src %in% names(PLAYER_ADDRESS)) stop("player tags: unknown WAR source ", src)
  raw_marked <- readChar(file, file.info(file)$size, useBytes = TRUE)
  x <- strsplit(raw_marked, "\n", fixed = TRUE, useBytes = TRUE)[[1]]
  Encoding(x) <- "UTF-8"
  if (any(grepl(PLAYER_TAG_RE, x, useBytes = TRUE))) stop(chart_id, ": the file is tagged already")
  is_mark <- grepl(TAG_MARK_RE, x)
  if (sum(grepl(TAG_MARK_COLOUR, x, fixed = TRUE)) != sum(is_mark)) stop(chart_id, ": player-line marks in an unexpected form")
  tag_layers <- which(vapply(p$layers, is_player_line_layer, logical(1)))
  n <- length(x)

  # ---- the file's structure: the panel (clip group) and switchable layer of every line ----
  clip_of <- rep(NA_character_, n); lyr_of <- rep(NA_character_, n)
  stack <- character(0)
  for (j in seq_len(n)) {
    s <- x[j]
    if (startsWith(s, "<g")) stack <- c(stack, s) else if (s == "</g>") stack <- head(stack, -1)
    cl <- rev(stack[startsWith(stack, "<g clip-path=")])[1]
    if (!is.na(cl)) clip_of[j] <- sub("^<g clip-path='url\\(#([^)]+)\\)'>$", "\\1", cl)
    ly <- rev(stack[startsWith(stack, "<g class='lyr-")])[1]
    if (!is.na(ly)) lyr_of[j] <- sub("^<g class='lyr-([a-z]+)'>$", "\\1", ly)
  }
  # svglite's clip-path id is "cp" + base64 of "x0|x1|y0|y1"
  clip_rect <- function(id) as.numeric(strsplit(rawToChar(jsonlite::base64_dec(sub("^cp", "", id))), "|", fixed = TRUE)[[1]])

  b <- ggplot_build(p)
  lay <- b$layout$layout
  facet_col <- setdiff(names(lay), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "AXIS_X", "AXIS_Y"))[1]
  mark_k <- suppressWarnings(as.integer(sub(TAG_MARK_RE, "\\1", x)))
  mark_e <- suppressWarnings(as.integer(sub(TAG_MARK_RE, "\\2", x)))
  starts <- which(is_mark & mark_e == 0)
  # the panel of a clip group: by its place in the grid of panels (column, row), not by file order
  pclips <- unique(clip_of[starts])
  if (length(pclips) != nrow(lay)) stop(sprintf("%s: %d panels in the file, %d in the layout", chart_id, length(pclips), nrow(lay)))
  R <- t(vapply(pclips, clip_rect, numeric(4)))
  colr <- match(round(R[, 1], 1), sort(unique(round(R[, 1], 1)))); rowr <- match(round(R[, 3], 1), sort(unique(round(R[, 3], 1))))
  panel_of_clip <- setNames(vapply(seq_along(pclips), function(i) {
    w <- which(lay$ROW == rowr[i] & lay$COL == colr[i])
    if (length(w) != 1) stop(chart_id, ": no layout panel at row ", rowr[i], " col ", colr[i])
    as.integer(lay$PANEL[w])
  }, 1L), pclips)
  facet_of_panel <- as.character(lay[[facet_col]])[order(as.integer(lay$PANEL))]

  # data -> svg coordinates in a panel (clip rectangle r)
  to_svg <- function(px, py, PANEL, r) {
    pp <- b$layout$panel_params[[PANEL]]
    tx <- b$layout$panel_scales_x[[lay$SCALE_X[lay$PANEL == PANEL]]]$get_transformation()$transform
    ty <- b$layout$panel_scales_y[[lay$SCALE_Y[lay$PANEL == PANEL]]]$get_transformation()$transform
    cbind(r[1] + (tx(px) - pp$x.range[1]) / diff(pp$x.range) * (r[2] - r[1]),
          r[4] - (ty(py) - pp$y.range[1]) / diff(pp$y.range) * (r[4] - r[3]))
  }
  scale_map <- function(aes_name, v) {
    sc <- b$plot$scales$get_scales(aes_name); if (is.null(sc)) return(rep(NA, length(v)))
    tryCatch(sc$map(sc$transform(v)), error = function(e) rep(NA, length(v)))
  }
  style_of <- function(s) list(col = toupper(sub(".*stroke: (#[0-9A-Fa-f]{6}).*", "\\1", s)),
                               w = as.numeric(sub(".*stroke-width: ([0-9.]+);.*", "\\1", s)))

  # ---- every drawn line element to its data group, by coordinates ----------------------
  ent <- new.env(); ent_keys <- character(0)
  ent_index <- function(pid, panel) {
    key <- paste(pid, panel, sep = "|")
    if (is.null(ent[[key]])) { assign(key, length(ent_keys), envir = ent); ent_keys <<- c(ent_keys, key) }
    ent[[key]]
  }
  tag <- rep(NA_integer_, n); el_layer <- rep(NA_character_, n)
  ends <- list(); n_line_elements <- 0L; ties <- 0L; ties_data_differ <- 0L; nearest_fit <- 0L
  for (s in starts) {
    k <- mark_k[s]; e_line <- which(is_mark & mark_k == k & mark_e == 1 & seq_len(n) > s)[1]
    if (is.na(e_line)) stop(chart_id, ": a player-line mark is not closed")
    els <- if (e_line > s + 1) (s + 1):(e_line - 1) else integer(0)
    clip <- clip_of[s]; PANEL <- panel_of_clip[[clip]]; r <- clip_rect(clip); fv <- facet_of_panel[PANEL]
    L <- p$layers[[tag_layers[k]]]
    d <- L$data; if (is.function(d) || inherits(d, "waiver") || length(d) == 0) d <- p$data
    d <- as.data.frame(d[as.character(d[[fcol]]) == fv, , drop = FALSE])
    ev <- function(a) rlang::eval_tidy(L$mapping[[a]], d)
    lname <- if (inherits(L$geom, "GeomSegment")) { if (!is.null(L$aes_params$linetype)) "away" else "zscore_segments" } else
      if (is.null(L$mapping$colour) || is.character(L$mapping$colour) || (rlang::is_quosure(L$mapping$colour) && is.character(rlang::quo_get_expr(L$mapping$colour)))) "grey" else if (identical(rlang::as_label(L$mapping$group), "ghost_run_id")) "ghost" else "lines"
    exp_col <- if (!is.null(L$mapping$colour)) rep_len(.hexcol(scale_map("colour", ev("colour"))), nrow(d)) else rep(.hexcol(L$aes_params$colour %||% NA), nrow(d))
    exp_w <- if (!is.null(L$mapping$linewidth)) as.numeric(scale_map("linewidth", ev("linewidth"))) * TAG_MM_TO_SVG else rep((L$aes_params$linewidth %||% NA) * TAG_MM_TO_SVG, nrow(d))
    # candidates: one per group (lines) or per row (segments), with their svg geometry and style
    if (inherits(L$geom, "GeomLine")) {
      gv <- as.character(ev("group")); xv <- ev("x"); yv <- ev("y")
      idx <- split(seq_len(nrow(d)), gv)
      cand <- lapply(idx, function(ii) {
        ii <- ii[order(xv[ii], method = "radix")]
        list(m = to_svg(xv[ii], yv[ii], PANEL, r), row = ii[1], col = exp_col[ii[1]], w = exp_w[ii[1]],
             end_x = xv[ii[length(ii)]], end_y = yv[ii[length(ii)]])
      })
    } else {
      a <- to_svg(ev("x"), ev("y"), PANEL, r); z <- to_svg(ev("xend"), ev("yend"), PANEL, r); xe <- ev("xend"); ye <- ev("yend")
      cand <- lapply(seq_len(nrow(d)), function(i) list(m = rbind(a[i, ], z[i, ]), row = i, col = exp_col[i], w = exp_w[i], end_x = xe[i], end_y = ye[i]))
    }
    used <- logical(length(cand)); nr <- vapply(cand, function(cc) nrow(cc$m), 1L)
    # pass 1: each element's candidates (within TAG_TOL; several: those of its stroke colour and width)
    H <- list(); PTS <- list(); EL <- integer(0)
    for (j in els) {
      if (startsWith(x[j], "<polyline ")) pts <- matrix(.nums(.polyline_points(x[j])), ncol = 2, byrow = TRUE)
      else if (startsWith(x[j], "<line ")) pts <- matrix(.line_ends(x[j]), ncol = 2, byrow = TRUE)
      else stop(sprintf("%s: layer %s panel %s: line %d is neither a polyline nor a line", chart_id, lname, fv, j))
      n_line_elements <- n_line_elements + 1L
      hit <- which(nr == nrow(pts)); hit <- hit[vapply(hit, function(h) max(abs(cand[[h]]$m - pts)) < TAG_TOL, logical(1))]
      if (length(hit) == 0) stop(sprintf("%s: layer %s panel %s: the element on line %d matches no data", chart_id, lname, fv, j))
      if (length(hit) > 1) {
        st <- style_of(x[j])
        h2 <- hit[vapply(hit, function(h) (is.na(cand[[h]]$col) || cand[[h]]$col == st$col) && (is.na(cand[[h]]$w) || abs(cand[[h]]$w - st$w) < TAG_TOL), logical(1))]
        if (length(h2) >= 1) hit <- h2
      }
      EL <- c(EL, j); H[[length(EL)]] <- hit; PTS[[length(EL)]] <- pts
    }
    done <- logical(length(EL))
    assign_el <- function(q, h) {
      if (used[h]) stop(sprintf("%s: layer %s panel %s: a data group matched twice", chart_id, lname, fv))
      used[h] <<- TRUE; done[q] <<- TRUE; j <- EL[q]
      cc <- cand[[h]]; tag[j] <<- ent_index(d$player_ID[cc$row], fv); el_layer[j] <<- lname
      ends[[length(ends) + 1]] <<- list(e = tag[j], x = cc$end_x, y = cc$end_y, away = lname == "away")
    }
    repeat {
      # pass 2: an element left with a single free candidate takes it (repeated: one
      # assignment can settle another)
      repeat {
        prog <- FALSE
        for (q in which(!done)) {
          h <- H[[q]][!used[H[[q]]]]
          if (length(h) == 0) stop(sprintf("%s: layer %s panel %s: line %d: its data groups are all taken", chart_id, lname, fv, EL[q]))
          if (length(h) == 1) { assign_el(q, h); prog <- TRUE }
        }
        if (!prog) break
      }
      if (all(done)) break
      # pass 3: the first element still in doubt, by these rules in turn
      q <- which(!done)[1]; j <- EL[q]; pts <- PTS[[q]]; hit <- H[[q]][!used[H[[q]]]]
      ex <- hit[vapply(hit, function(h) max(abs(round(cand[[h]]$m, 2) - pts)) < 1e-9, logical(1))]   # what svglite would write, exactly
      if (length(ex) >= 1) hit <- ex
      if (length(hit) > 1) {
        # data not identical: the nearest fit, if it is clearly the nearest (by the total
        # deviation, not the largest: an offset shared by all in one coordinate must not hide the difference)
        dev <- vapply(hit, function(h) sum(abs(cand[[h]]$m - pts)), 1)
        m0 <- cand[[hit[which.min(dev)]]]$m
        if (!all(vapply(hit, function(h) max(abs(cand[[h]]$m - m0)) < 1e-6, logical(1))) && sum(dev < min(dev) + 1e-4) == 1) {
          hit <- hit[which.min(dev)]; nearest_fit <- nearest_fit + 1L
        }
      }
      if (length(hit) > 1) {
        # still several: identical geometry (in the data, or as written) is assigned in order,
        # and marked as shared below; anything else is a doubt this code cannot settle
        m0 <- cand[[hit[1]]]$m
        same <- all(vapply(hit[-1], function(h) max(abs(cand[[h]]$m - m0)) < 1e-6, logical(1)))
        same_written <- all(vapply(hit[-1], function(h) max(abs(round(cand[[h]]$m, 2) - round(m0, 2))) < 1e-9, logical(1)))
        if (!same && same_written) ties_data_differ <- ties_data_differ + 1L
        if (!same && !same_written) stop(sprintf("%s: layer %s panel %s: line %d matches %d different data groups: %s", chart_id, lname, fv, j, length(hit),
          paste(vapply(hit, function(h) d$player_ID[cand[[h]]$row], ""), collapse = ", ")))
        hit <- hit[1]; ties <- ties + 1L
      }
      assign_el(q, hit)
    }
    if (!all(used)) stop(sprintf("%s: layer %s panel %s: %d data groups not drawn", chart_id, lname, fv, sum(!used)))
  }

  # ---- labels and gap-year names: by panel, layer and text (same name: nearest place) ----
  lab <- list(); cur <- NA_character_
  for (L in p$layers) {
    colp <- as.character(L$aes_params$colour %||% "")
    if (inherits(L$geom, "GeomPoint") && grepl("^#FE01[A-D][01]$", colp)) {
      nm <- names(SWITCHABLE_LAYERS)[match(substr(colp, 1, 6), SWITCHABLE_LAYERS)]
      cur <- if (endsWith(colp, "0")) nm else NA_character_; next
    }
    if (is.na(cur) || !cur %in% c("labels", "names") || is.null(L$mapping$label)) next
    d <- as.data.frame(L$data)
    pid <- if (!is.null(d$player_ID)) d$player_ID else sub("_[^_]+_[0-9]+$", "", d$stint_id)
    txt <- as.character(rlang::eval_tidy(L$mapping$label, d))
    pan <- as.character(d[[fcol]])
    PANELS <- match(pan, facet_of_panel)
    pos <- matrix(NA_real_, nrow(d), 2)
    for (i in seq_len(nrow(d))) {
      r <- clip_rect(names(panel_of_clip)[panel_of_clip == PANELS[i]])
      if (!is.null(d$fx) && !is.na(d$fx[i])) pos[i, ] <- c(r[1] + d$fx[i] * (r[2] - r[1]), r[4] - d$fy[i] * (r[4] - r[3]))
      else pos[i, ] <- to_svg(rlang::eval_tidy(L$mapping$x, d[i, , drop = FALSE]), rlang::eval_tidy(L$mapping$y, d[i, , drop = FALSE]), PANELS[i], r)
    }
    lab[[length(lab) + 1]] <- data.frame(layer = cur, panel = pan, player_ID = pid, text = txt, px = pos[, 1], py = pos[, 2], stringsAsFactors = FALSE)
  }
  lab <- if (length(lab)) do.call(rbind, lab) else data.frame(layer = character(0), panel = character(0), player_ID = character(0), text = character(0), px = numeric(0), py = numeric(0))
  lab$used <- FALSE
  n_text <- 0L; unmatched_text <- character(0); same_name_resolved <- 0L; boxes <- 0L
  text_lines <- which(!is.na(lyr_of) & lyr_of %in% c("labels", "names") & startsWith(x, "<text "))
  for (j in text_lines) {
    txt <- .unescape(sub("^<text [^>]*>(.*)</text>$", "\\1", x[j]))
    if (is.na(clip_of[j])) { unmatched_text <- c(unmatched_text, txt); next }
    fv <- facet_of_panel[panel_of_clip[[clip_of[j]]]]
    w <- which(lab$panel == fv & lab$text == txt & lab$layer == lyr_of[j])
    if (length(w) == 0) { unmatched_text <- c(unmatched_text, paste0(fv, ":", txt)); next }
    if (length(unique(lab$player_ID[w])) > 1) {
      tx <- if (grepl("transform='translate\\(", x[j])) as.numeric(regmatches(x[j], regexec("translate\\(([-0-9.]+),([-0-9.]+)\\)", x[j]))[[1]][2:3]) else
        as.numeric(regmatches(x[j], regexec(" x='([-0-9.]+)' y='([-0-9.]+)'", x[j]))[[1]][2:3])
      w2 <- w[!lab$used[w]]; if (length(w2)) w <- w2
      w <- w[which.min((lab$px[w] - tx[1])^2 + (lab$py[w] - tx[2])^2)]
      same_name_resolved <- same_name_resolved + 1L
    }
    w <- w[1]; lab$used[w] <- TRUE
    tag[j] <- ent_index(lab$player_ID[w], fv); n_text <- n_text + 1L; el_layer[j] <- lyr_of[j]
    # the box svglite draws just before the text
    if (j > 1 && grepl("^<(polygon|path|rect) ", x[j - 1]) && identical(lyr_of[j - 1], lyr_of[j])) { tag[j - 1] <- tag[j]; boxes <- boxes + 1L }
  }
  if (length(unmatched_text)) stop(sprintf("%s: %d labels or names match no player, e.g. %s", chart_id, length(unmatched_text), paste(head(unmatched_text, 3), collapse = "; ")))
  label_rows_not_drawn <- sum(!duplicated(lab[, c("layer", "panel", "player_ID", "text")]) & !lab$used)

  # ---- identical geometry: line elements of different players exactly on top of each other ----
  geo_key <- rep(NA_character_, n)
  for (j in which(!is.na(tag) & (startsWith(x, "<polyline ") | startsWith(x, "<line ")))) {
    g <- if (startsWith(x[j], "<polyline ")) trimws(.polyline_points(x[j])) else
      paste(regmatches(x[j], regexec("x1='([-0-9.]+)' y1='([-0-9.]+)' x2='([-0-9.]+)' y2='([-0-9.]+)'", x[j]))[[1]][2:5], collapse = ",")
    geo_key[j] <- paste(clip_of[j], g)
  }
  dupd <- rep(NA_integer_, n); dups <- list(); dup_sets <- character(0)
  for (g in split(which(!is.na(geo_key)), geo_key[!is.na(geo_key)])) {
    es <- sort(unique(tag[g])); if (length(es) < 2) next
    sk <- paste(es, collapse = ",")
    gi <- match(sk, dup_sets); if (is.na(gi)) { dup_sets <- c(dup_sets, sk); dups[[length(dups) + 1]] <- es; gi <- length(dup_sets) }
    dupd[g] <- gi - 1L
  }

  # ---- the table: ids, names, years and WAR from the chart's own seasons ----------------
  E <- data.frame(i = seq_along(ent_keys) - 1L, player_ID = sub("\\|.*$", "", ent_keys), panel = sub("^.*\\|", "", ent_keys), stringsAsFactors = FALSE)
  info <- tags$seasons %>% group_by(player_ID, panel) %>%
    summarise(name = last(name), years = years_text(year_ID), war = round(sum(WAR), 1), .groups = "drop")
  E <- E %>% left_join(info, by = c("player_ID", "panel"))
  if (anyNA(E$name)) stop(chart_id, ": no seasons for ", sum(is.na(E$name)), " players")
  # The tooltip's WAR against the end of the player's drawn line (its rightmost end; the dotted
  # years away aside). They differ only where everything after the line's end is one-season
  # stays, which the team charts do not draw (GREY_ONE_SEASON_STAYS): the tooltip gives his
  # whole time with the club. Any other difference is counted as unexplained.
  EN <- if (length(ends)) do.call(rbind, lapply(ends, as.data.frame)) %>% filter(!away) %>% group_by(e) %>% slice_max(x, n = 1, with_ties = FALSE) %>% ungroup() else
    data.frame(e = integer(0), x = numeric(0), y = numeric(0))
  war <- E %>% left_join(EN %>% transmute(i = e, line_end = y, end_x = x), by = "i") %>%
    mutate(no_line = is.na(line_end), pass = !no_line & abs(war - line_end) <= 0.051)
  aft <- tags$seasons %>% inner_join(war %>% select(player_ID, panel, end_x), by = c("player_ID", "panel")) %>%
    group_by(player_ID, panel) %>% mutate(iso = !(year_ID - 1) %in% year_ID & !(year_ID + 1) %in% year_ID) %>%
    filter(year_ID - SEASON_HALF > end_x - 1e-6) %>%
    summarise(after_n = n(), after_war = sum(WAR), after_all_one_season = all(iso), .groups = "drop")
  war <- war %>% left_join(aft, by = c("player_ID", "panel")) %>%
    mutate(after_n = coalesce(after_n, 0L), after_war = coalesce(after_war, 0),
           explained = !pass & !no_line & after_n > 0 & after_all_one_season %in% TRUE & abs(war - round(line_end + after_war, 1)) <= 0.051)
  ids <- if (src == "br") E$player_ID else tags$fg_ids$fg_id[match(E$player_ID, tags$fg_ids$player_ID)]
  panels <- unique(E$panel)
  rows <- lapply(seq_len(nrow(E)), function(i) list(ids[i], E$name[i], match(E$panel[i], panels) - 1L, E$years[i], E$war[i]))
  entity_table <- list(v = 1L, src = src, chart = chart_id, panels = panels,
                       fields = c("id", "name", "panel", "years", "war"), e = rows, dups = lapply(dups, as.integer))
  json <- as.character(jsonlite::toJSON(entity_table, auto_unbox = TRUE, na = "null", digits = NA))
  if (grepl("]]>", json, fixed = TRUE)) stop(chart_id, ": the players' table holds ]]>")

  # ---- write: the tags, the table before </svg>, the marks taken out ---------------------
  y <- x
  for (j in which(!is.na(tag))) y[j] <- sub("^<(polyline|line|text|polygon|path|rect) ",
    if (is.na(dupd[j])) sprintf("<\\1 data-e='%d' ", tag[j]) else sprintf("<\\1 data-e='%d' data-d='%d' ", tag[j], dupd[j]), y[j])
  y <- y[!is_mark]
  close_at <- max(which(y == "</svg>"))
  script <- paste0(ENTITY_TABLE_START, json, "]]></script>")
  y <- append(y, script, after = close_at - 1L)
  eol <- if (endsWith(raw_marked, "\n")) "\n" else ""
  out <- enc2utf8(paste0(paste(y, collapse = "\n"), eol))
  # the tags and the table taken out must give the chart without them, byte for byte
  untagged <- enc2utf8(paste0(paste(x[!is_mark], collapse = "\n"), eol))
  back <- enc2utf8(paste0(paste(svg_without_player_tags(strsplit(out, "\n", fixed = TRUE, useBytes = TRUE)[[1]]), collapse = "\n"), eol))
  if (!identical(charToRaw(back), charToRaw(untagged))) stop(chart_id, ": the tagged file, its tags taken out, is not the untagged chart")
  writeBin(charToRaw(out), file)

  invisible(list(
    entities = nrow(E), line_elements = n_line_elements, tagged_line_elements = sum(!is.na(el_layer) & !el_layer %in% c("labels", "names")),
    texts_tagged = n_text, boxes_tagged = boxes, label_rows_not_drawn = label_rows_not_drawn, same_name_resolved = same_name_resolved,
    identical_geometry_ties = ties, ties_written_identical_data_differ = ties_data_differ, resolved_by_nearest_fit = nearest_fit,
    dup_groups = length(dups), ids_missing = sum(is.na(ids) | ids == ""),
    ids_malformed = sum(!is.na(ids) & !grepl(PLAYER_ID_RE[[src]], ids)),
    war_checked = sum(!war$no_line), war_one_season_stays = sum(war$explained), war_unexplained = sum(!war$pass & !war$no_line & !war$explained),
    table_bytes = nchar(json, type = "bytes")))
}
