# label_repair.R
# Where the top players' labels go, on both chart families.
#
# ggrepel places the labels. It knows the labels and the points they belong to and
# moves the labels off one another as far as it can; it knows nothing else that is on
# the chart. So a label could land on an award marker, on another label where a panel
# is crowded, and on the team pages on the only place where a gap-year name could
# stand by its line. (How many, before and after: README.md, "Labels and names".)
#
# So a chart is drawn once to a scratch file to see where ggrepel put the labels
# (their exact places are recorded as they are drawn). A label that covers an award
# marker, or part of another label, or that leaves a gap-year name no room beside its
# line, is then moved to the nearest clean place, if it has one: a place where it
# hides no marker, label, name or line and where nobody could doubt whose label it is
# (find_label_spot() has the rules, which are stricter the further the label goes). A
# label with no such place stays where it is. (One exception, on the 30-team grid:
# where it hides part of another label's name, one of the two moves all the
# same, to the place by the end of its own line where it newly covers least, though
# it lie on a line or an All-Star dot there: "as a last resort" in find_label_spot().)
# Every other label stays exactly where ggrepel put it. The chart is then built again
# with every label's place given, so nothing is laid out a second time: what is drawn
# is ggrepel's own label, box and connector, at the recorded place or the new one.

# =============================================================================
# THE GEOM: ggrepel's labels, recorded as drawn, or drawn at given places
# =============================================================================
LABEL_PLACES <- new.env()          # key -> where each panel's labels were drawn
# a key no other chart of this R session has used
new_label_key <- function() {
  n <- get0(".count", envir = LABEL_PLACES, inherits = FALSE, ifnotfound = 0L) + 1L
  assign(".count", n, envir = LABEL_PLACES)
  sprintf("chart%d", n)
}

# geom_label_repel with two additions:
#  - aes(fx, fy): the centre of each label's box, in its panel's own 0-1 units (the
#    labels here are centred on their place: hjust = vjust = 0.5, ggrepel's default).
#    A panel whose labels all have one is not laid out: each label is drawn there.
#  - record = "key": note where each label's box is drawn, under that key
GeomLabelPlaced <- ggplot2::ggproto(
  "GeomLabelPlaced", ggrepel::GeomLabelRepel,
  optional_aes = c("fx", "fy"),
  draw_panel = function(self, data, panel_scales, coord, parse = FALSE, na.rm = FALSE,
                        box.padding = 0.25, label.padding = 0.25, point.padding = 1e-06,
                        label.r = 0.15, label.size = 0.25, min.segment.length = 0.5,
                        arrow = NULL, force = 1, force_pull = 1, max.time = 0.5,
                        max.iter = 10000, max.overlaps = 10, nudge_x = 0, nudge_y = 0,
                        xlim = c(NA, NA), ylim = c(NA, NA), direction = "both", seed = NA,
                        verbose = FALSE, record = NULL) {
    g <- ggplot2::ggproto_parent(ggrepel::GeomLabelRepel, self)$draw_panel(
      data, panel_scales, coord, parse = parse, na.rm = na.rm,
      box.padding = box.padding, label.padding = label.padding, point.padding = point.padding,
      label.r = label.r, label.size = label.size, min.segment.length = min.segment.length,
      arrow = arrow, force = force, force_pull = force_pull, max.time = max.time,
      max.iter = max.iter, max.overlaps = max.overlaps, nudge_x = nudge_x, nudge_y = nudge_y,
      xlim = xlim, ylim = ylim, direction = direction, seed = seed, verbose = verbose)
    if (is.null(g) || is.null(g$data)) return(g)
    if (!is.null(g$data$fx) && any(!is.na(g$data$fx))) {
      if (anyNA(g$data$fx) || anyNA(g$data$fy)) stop("GeomLabelPlaced: a panel has a place for some of its labels and not for others")
      # ggrepel starts each box at its point plus the nudge and, with no force and no
      # iterations, leaves it there
      g$data$nudge_x <- g$data$fx - g$data$x
      g$data$nudge_y <- g$data$fy - g$data$y
      g$force <- 0; g$max.iter <- 0; g$max.overlaps <- Inf
    }
    if (!is.null(record)) {
      g$record <- record
      class(g) <- c("labelrepeltree_recorded", class(g))
    }
    g
  }
)

# Called by grid when the labels are drawn: ggrepel lays them out (or not, see
# above), and the centre of each box is noted in its panel's 0-1 units.
makeContent.labelrepeltree_recorded <- function(x) {
  out <- NextMethod()
  kids <- out$children
  rects <- kids[grepl("^rectrepelgrob", names(kids))]
  places <- data.frame(
    panel = rep(as.integer(as.character(x$data$PANEL[1])), length(rects)),
    i = as.integer(sub("^rectrepelgrob", "", names(rects))),
    fx = vapply(rects, function(r) grid::convertX(r$x, "native", valueOnly = TRUE), numeric(1)),
    fy = vapply(rects, function(r) grid::convertY(r$y, "native", valueOnly = TRUE), numeric(1)))
  # the point each label belongs to. ggrepel puts the rows with a label first, in
  # their own order, and numbers the labels along that list
  with_label <- which(!is.na(x$lab) & nzchar(as.character(x$lab)))
  places$ax <- x$data$x[with_label][places$i]; places$ay <- x$data$y[with_label][places$i]
  assign(paste0(x$record, "#", as.integer(as.character(x$data$PANEL[1]))), places, envir = LABEL_PLACES)
  out
}

geom_label_placed <- function(mapping = NULL, data = NULL, ..., nudge_x = 0, nudge_y = 0, record = NULL,
                              box.padding = 0.25, label.padding = 0.25, point.padding = 1e-06,
                              label.r = 0.15, label.size = 0.25, min.segment.length = 0.5,
                              force = 1, force_pull = 1, max.time = 0.5, max.iter = 10000,
                              max.overlaps = 10, seed = NA, show.legend = NA, inherit.aes = TRUE) {
  to_unit <- function(x) if (grid::is.unit(x)) x else grid::unit(x, "lines")
  ggplot2::layer(
    data = data, mapping = mapping, stat = "identity", geom = GeomLabelPlaced,
    position = ggrepel::position_nudge_repel(nudge_x, nudge_y), show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(parse = FALSE, box.padding = to_unit(box.padding), label.padding = to_unit(label.padding),
                  point.padding = to_unit(point.padding), label.r = to_unit(label.r), label.size = label.size,
                  min.segment.length = to_unit(min.segment.length), arrow = NULL, na.rm = FALSE,
                  force = force, force_pull = force_pull, max.time = max.time, max.iter = max.iter,
                  max.overlaps = max.overlaps, nudge_x = nudge_x, nudge_y = nudge_y,
                  xlim = c(NA, NA), ylim = c(NA, NA), direction = "both", seed = seed, verbose = FALSE,
                  record = record, ...))
}

# =============================================================================
# READING A DRAWN CHART
# =============================================================================
# svglite writes one element per line, panel by panel. Rectangles here are
# c(left, top, right, bottom) in points, y downward, as in the file.

# The panels of a drawn chart: their rectangles and the lines of the file inside each
.svg_panels <- function(svg, height_pt) {
  txt <- paste(svg, collapse = "\n")
  cm <- regmatches(txt, gregexpr("<clipPath id='[^']+'>\\s*<rect x='[-0-9.]+' y='[-0-9.]+' width='[0-9.]+' height='[0-9.]+' />", txt))[[1]]
  clip <- data.frame(id = sub("<clipPath id='([^']+)'.*", "\\1", cm),
                     x = as.numeric(sub(".*<rect x='([-0-9.]+)'.*", "\\1", cm)), y = as.numeric(sub(".* y='([-0-9.]+)'.*", "\\1", cm)),
                     w = as.numeric(sub(".* width='([0-9.]+)'.*", "\\1", cm)), h = as.numeric(sub(".* height='([0-9.]+)'.*", "\\1", cm)))
  clip <- clip[clip$h > 100 & clip$h < 0.5 * height_pt & clip$w > 200, ]
  clip <- clip[!duplicated(clip$id), ]
  open_at <- grep("^<g clip-path='url\\(#", svg)
  ids <- sub("^<g clip-path='url\\(#([^)]+)\\)'>.*", "\\1", svg[open_at])
  clip$body <- lapply(clip$id, function(id) {
    start <- open_at[match(id, ids)]
    # the panel's group ends at the first </g> that is not the end of a layer group inside it
    depth <- 0; end <- NA
    for (k in (start + 1):length(svg)) {
      if (startsWith(svg[k], "<g class='lyr-")) depth <- depth + 1
      else if (svg[k] == "</g>") { if (depth == 0) { end <- k; break }; depth <- depth - 1 }
    }
    svg[start:end]
  })
  clip
}

.points_bbox <- function(line) {
  v <- as.numeric(strsplit(gsub(",", " ", sub(".*points='([^']*)'.*", "\\1", line)), " +")[[1]])
  xs <- v[c(TRUE, FALSE)]; ys <- v[c(FALSE, TRUE)]
  c(min(xs), min(ys), max(xs), max(ys))
}
.as_boxes <- function(lines) if (length(lines) == 0) matrix(numeric(0), ncol = 4) else t(vapply(lines, .points_bbox, numeric(4), USE.NAMES = FALSE))
.attr_num <- function(lines, name) as.numeric(sub(sprintf(".* %s='([-0-9.]+)'.*", name), "\\1", lines))
# the width a line is drawn at, in points (svglite leaves it out when it is its default, 1.07)
.stroke_width <- function(lines) ifelse(grepl("stroke-width: ", lines, fixed = TRUE), suppressWarnings(as.numeric(sub(".*stroke-width: ([0-9.]+);.*", "\\1", lines))), 1.07)

# What is drawn in one panel: the top players' label boxes (with their text, in the
# order drawn), the gap-year names' boxes, the award markers (their boxes, which of
# them are MVP or Cy Young markers, and their shapes), the coloured player lines as
# segments (x1, y1, x2, y2), those of them that are gap-year runs, and the labels'
# connectors.
.svg_panel_marks <- function(body) {
  is_poly <- grepl("^<polygon ", body)
  white <- is_poly & grepl("fill: #FFFFFF; fill-opacity: 0\\.(85|90);", body)
  label_at <- which(white & c(grepl("^<text x=", body[-1]), FALSE))
  name_text <- which(grepl("^<text transform='translate\\(", body) & grepl("rotate(-90)", body, fixed = TRUE))
  gold <- body[is_poly & grepl("fill: #FFD700;", body, fixed = TRUE)]
  dots <- body[grepl("^<circle ", body) & grepl("fill: #CCCCCC;", body, fixed = TRUE)]
  shapes <- lapply(gold, function(ln) {
    v <- as.numeric(strsplit(gsub(",", " ", sub(".*points='([^']*)'.*", "\\1", ln)), " +")[[1]])
    list(kind = "polygon", x = v[c(TRUE, FALSE)], y = v[c(FALSE, TRUE)])
  })
  dot_boxes <- matrix(numeric(0), ncol = 4)
  if (length(dots) > 0) {
    cx <- .attr_num(dots, "cx"); cy <- .attr_num(dots, "cy"); r <- .attr_num(dots, "r")
    dot_boxes <- cbind(cx - r, cy - r, cx + r, cy + r)
    shapes <- c(shapes, lapply(seq_along(cx), function(i) list(kind = "dot", cx = cx[i], cy = cy[i], r = r[i])))
  }
  # player lines: solid, opaque, and not the grey of the grid lines or of the other players.
  # (A black line carries no stroke colour in the file, black being svglite's default: the
  # gap-year lines of the Orioles and the Reds are black.)
  plain <- !grepl("stroke-opacity|stroke-dasharray", body) & !grepl("stroke: (#EBEBEB|#BFBFBF|#444444|none);", body)
  # ... with the width each is drawn at as a fifth column
  as_segments <- function(lines) {
    segs <- lapply(lines, function(ln) {
      v <- as.numeric(strsplit(gsub(",", " ", sub(".*points='([^']*)'.*", "\\1", ln)), " +")[[1]])
      xs <- v[c(TRUE, FALSE)]; ys <- v[c(FALSE, TRUE)]; n <- length(xs)
      if (n >= 2) cbind(xs[-n], ys[-n], xs[-1], ys[-1], .stroke_width(ln)) else NULL
    })
    segs <- segs[!vapply(segs, is.null, logical(1))]
    if (length(segs) == 0) matrix(numeric(0), ncol = 5) else do.call(rbind, segs)
  }
  poly <- plain & grepl("^<polyline ", body)
  # a gap-year run on a team page is the thinner polyline (0.7 mm; a top-five line is 1.2 mm, or one <line> per season)
  gap <- poly & grepl("stroke-width: 1.49;", body, fixed = TRUE)
  ln <- body[plain & grepl("^<line ", body)]
  seasons <- if (length(ln) == 0) matrix(numeric(0), ncol = 5) else cbind(.attr_num(ln, "x1"), .attr_num(ln, "y1"), .attr_num(ln, "x2"), .attr_num(ln, "y2"), .stroke_width(ln))
  all_segs <- rbind(as_segments(body[poly]), seasons)
  conn <- body[grepl("^<line ", body) & grepl("stroke-opacity: 0.50;'", body, fixed = TRUE) & !grepl("stroke-dasharray", body)]
  # the dotted stretch of a player line (the years he was away, on the grid): dashed, opaque and
  # coloured. The postseason lines are dashed too, but translucent.
  dl <- body[grepl("^<line ", body) & grepl("stroke-dasharray", body, fixed = TRUE) & !grepl("stroke-opacity", body, fixed = TRUE) &
             !grepl("stroke: (#EBEBEB|#BFBFBF|#444444|none);", body)]
  # where each label's lettering is: from the text's anchor and the length svglite wrote for
  # it, and from the baseline up by the height of a small letter (0.519 of the font size in
  # Arial). That band is what a name is read by: with the tops of the tall letters shaved
  # off it still reads, with the body of the small ones covered it does not.
  txt <- body[label_at + 1]
  letters_at <- matrix(numeric(0), ncol = 4)
  if (length(txt) > 0) {
    tx <- .attr_num(txt, "x"); ty <- .attr_num(txt, "y")
    fs <- as.numeric(sub(".*font-size: ([0-9.]+)px;.*", "\\1", txt)); len <- as.numeric(sub(".*textLength='([0-9.]+)px'.*", "\\1", txt))
    anchor <- ifelse(grepl("text-anchor='", txt, fixed = TRUE), sub(".*text-anchor='([a-z]+)'.*", "\\1", txt), "start")
    x0 <- ifelse(anchor == "middle", tx - len / 2, ifelse(anchor == "end", tx - len, tx))
    letters_at <- cbind(x0, ty - 0.519 * fs, x0 + len, ty)
  }
  list(labels = .as_boxes(body[label_at]),
       label_text = gsub("<[^>]*>", "", body[label_at + 1]),
       label_letters = letters_at,
       names = .as_boxes(body[name_text - 1]),               # a name's box is the polygon before its text
       markers = rbind(.as_boxes(gold), dot_boxes),
       marker_gold = c(rep(TRUE, length(gold)), rep(FALSE, length(dots))),
       marker_shape = shapes,
       lines = all_segs[, 1:4, drop = FALSE], line_w = all_segs[, 5],
       gap_lines = as_segments(body[gap])[, 1:4, drop = FALSE],
       dotted = if (length(dl) == 0) matrix(numeric(0), ncol = 4) else cbind(.attr_num(dl, "x1"), .attr_num(dl, "y1"), .attr_num(dl, "x2"), .attr_num(dl, "y2")),
       dotted_w = .stroke_width(dl), connector_w = .stroke_width(conn),
       connectors = if (length(conn) == 0) matrix(numeric(0), ncol = 4) else
         cbind(.attr_num(conn, "x1"), .attr_num(conn, "y1"), .attr_num(conn, "x2"), .attr_num(conn, "y2")))
}

# =============================================================================
# GEOMETRY
# =============================================================================
.no_boxes <- matrix(numeric(0), ncol = 4)
# Does box b come within `gap` points of any of the boxes R?  (b a vector, R a matrix)
.box_hits <- function(b, R, gap = 0) {
  nrow(R) > 0 && any(b[1] < R[, 3] + gap & R[, 1] < b[3] + gap & b[2] < R[, 4] + gap & R[, 2] < b[4] + gap)
}
# The same for many boxes at once: for each row of C, does it come within `gap` of any row of R
.boxes_hit <- function(C, R, gap = 0) {
  hit <- rep(FALSE, nrow(C))
  for (j in seq_len(nrow(R))) {
    hit <- hit | (C[, 1] < R[j, 3] + gap & R[j, 1] < C[, 3] + gap & C[, 2] < R[j, 4] + gap & R[j, 2] < C[, 4] + gap)
  }
  hit
}
# For each of the segments S (x1, y1, x2, y2): how many points of it lie inside box b (Liang-Barsky).
# grow: the box grown by that much on every side, one number or one for each segment
.lengths_inside <- function(b, S, grow = 0) {
  if (nrow(S) == 0) return(numeric(0))
  dx <- S[, 3] - S[, 1]; dy <- S[, 4] - S[, 2]
  t0 <- rep(0, nrow(S)); t1 <- rep(1, nrow(S)); out <- rep(FALSE, nrow(S))
  clip <- function(p, q) {
    par <- p == 0
    out <<- out | (par & q < 0)
    t <- ifelse(par, 0, q / p)
    t0 <<- ifelse(!par & p < 0, pmax(t0, t), t0)
    t1 <<- ifelse(!par & p > 0, pmin(t1, t), t1)
  }
  clip(-dx, S[, 1] - (b[1] - grow)); clip(dx, (b[3] + grow) - S[, 1]); clip(-dy, S[, 2] - (b[2] - grow)); clip(dy, (b[4] + grow) - S[, 2])
  ifelse(out | t1 <= t0, 0, (t1 - t0) * sqrt(dx^2 + dy^2))
}
.line_inside <- function(b, S) sum(.lengths_inside(b, S))
# How many of the boxes R the segment `conn` (a 1 x 4 matrix) passes through, with more than
# `inside` points of it inside the box grown by `gap` points
.connector_crosses <- function(conn, R, gap = 0, inside = 1) {
  if (is.null(conn) || nrow(R) == 0) return(0L)
  if (gap != 0) R <- cbind(R[, 1] - gap, R[, 2] - gap, R[, 3] + gap, R[, 4] + gap)
  x <- conn[1, 1]; y <- conn[1, 2]; dx <- conn[1, 3] - x; dy <- conn[1, 4] - y
  t0 <- rep(0, nrow(R)); t1 <- rep(1, nrow(R)); out <- rep(FALSE, nrow(R))
  for (pq in list(list(-dx, x - R[, 1]), list(dx, R[, 3] - x), list(-dy, y - R[, 2]), list(dy, R[, 4] - y))) {
    p <- pq[[1]]; q <- pq[[2]]
    if (p == 0) { out <- out | q < 0; next }
    t <- q / p
    if (p < 0) t0 <- pmax(t0, t) else t1 <- pmin(t1, t)
  }
  sum(!out & t1 > t0 & (t1 - t0) * sqrt(dx^2 + dy^2) > inside)
}
# How many of the segments S the segment `conn` crosses
.segments_crossed <- function(conn, S) {
  if (is.null(conn) || nrow(S) == 0) return(0L)
  ax <- conn[1, 1]; ay <- conn[1, 2]; bx <- conn[1, 3]; by <- conn[1, 4]
  side <- function(px, py, qx, qy, rx, ry) (qx - px) * (ry - py) - (qy - py) * (rx - px)
  d1 <- side(S[, 1], S[, 2], S[, 3], S[, 4], ax, ay); d2 <- side(S[, 1], S[, 2], S[, 3], S[, 4], bx, by)
  d3 <- side(ax, ay, bx, by, S[, 1], S[, 2]); d4 <- side(ax, ay, bx, by, S[, 3], S[, 4])
  sum(d1 * d2 < 0 & d3 * d4 < 0)
}
# How near the segment `lk` (a 1 x 4 matrix) comes to each of the segments S, in points (0 where they cross)
.segment_gaps <- function(lk, S) {
  if (nrow(S) == 0) return(numeric(0))
  to_segment <- function(px, py, x1, y1, x2, y2) {
    dx <- x2 - x1; dy <- y2 - y1; len2 <- dx^2 + dy^2
    # (not ifelse(len2 == 0, ...): with one segment and many points len2 is a single number,
    # and ifelse() would then return a single t for all the points)
    t <- pmin(1, pmax(0, ((px - x1) * dx + (py - y1) * dy) / pmax(len2, 1e-12)))
    sqrt((px - (x1 + t * dx))^2 + (py - (y1 + t * dy))^2)
  }
  ax <- lk[1, 1]; ay <- lk[1, 2]; bx <- lk[1, 3]; by <- lk[1, 4]
  d <- pmin(to_segment(ax, ay, S[, 1], S[, 2], S[, 3], S[, 4]), to_segment(bx, by, S[, 1], S[, 2], S[, 3], S[, 4]),
            to_segment(S[, 1], S[, 2], ax, ay, bx, by), to_segment(S[, 3], S[, 4], ax, ay, bx, by))
  side <- function(px, py, qx, qy, rx, ry) (qx - px) * (ry - py) - (qy - py) * (rx - px)
  crosses <- side(S[, 1], S[, 2], S[, 3], S[, 4], ax, ay) * side(S[, 1], S[, 2], S[, 3], S[, 4], bx, by) < 0 &
             side(ax, ay, bx, by, S[, 1], S[, 2]) * side(ax, ay, bx, by, S[, 3], S[, 4]) < 0
  ifelse(crosses, 0, d)
}
# The two ends of each of the segments S as written in the file (to a hundredth of a point),
# the earlier one first: time runs from left to right in every panel
.segment_ends <- function(S) {
  a <- sprintf("%.2f,%.2f", S[, 1], S[, 2]); b <- sprintf("%.2f,%.2f", S[, 3], S[, 4])
  first <- round(S[, 1], 2) <= round(S[, 3], 2)
  cbind(ifelse(first, a, b), ifelse(first, b, a))
}
# The whole player lines that the segments `seed` of S (TRUE or FALSE for each) are part of. A
# line is followed in the direction of time, from a segment to the one that starts where it
# ends: two players whose lines start at the same point stay two lines.
.whole_lines <- function(S, seed) {
  e <- .segment_ends(S)
  repeat {
    more <- !seed & (e[, 2] %in% e[seed, 1] | e[, 1] %in% e[seed, 2])
    if (!any(more)) return(seed)
    seed <- seed | more
  }
}
# How many places the segments S make: segments joined end to end are one place
.places <- function(S) {
  n <- nrow(S)
  if (n < 2) return(n)
  e <- .segment_ends(S); g <- seq_len(n)
  for (i in seq_len(n - 1)) for (j in (i + 1):n) {
    if (g[i] != g[j] && any(e[i, ] %in% e[j, ])) g[g == max(g[i], g[j])] <- min(g[i], g[j])
  }
  length(unique(g))
}
# From point a to the nearest part of box b, in points (0 if the point is under the box)
.gap_to_point <- function(a, b) sqrt(max(b[1] - a[1], 0, a[1] - b[3])^2 + max(b[2] - a[2], 0, a[2] - b[4])^2)

# Is any part of an award marker under box b? Its outline counts: that is drawn half a
# stroke (0.36 points) outside the shape. A hair's breadth (0.05) does not.
.marker_under <- function(b, shape) {
  g <- 0.36 - 0.05
  if (shape$kind == "dot") {
    dx <- max(b[1] - shape$cx, 0, shape$cx - b[3]); dy <- max(b[2] - shape$cy, 0, shape$cy - b[4])
    return(sqrt(dx^2 + dy^2) < shape$r + g)
  }
  # a diamond or a triangle against the box: apart if an edge of either separates them
  bx <- c(b[1] - g, b[3] + g, b[3] + g, b[1] - g); by <- c(b[2] - g, b[2] - g, b[4] + g, b[4] + g)
  if (max(shape$x) <= min(bx) || min(shape$x) >= max(bx) || max(shape$y) <= min(by) || min(shape$y) >= max(by)) return(FALSE)
  n <- length(shape$x)
  for (k in seq_len(n)) {
    k2 <- k %% n + 1
    nx <- shape$y[k2] - shape$y[k]; ny <- shape$x[k] - shape$x[k2]
    on_shape <- nx * shape$x + ny * shape$y; on_box <- nx * bx + ny * by
    if (max(on_shape) <= min(on_box) || max(on_box) <= min(on_shape)) return(FALSE)
  }
  TRUE
}
# For each label box of L: does it cover an MVP or Cy Young marker ("gold"), does it cover an All-Star dot ("dot")
.labels_on_markers <- function(L, marks) {
  out <- data.frame(gold = rep(FALSE, nrow(L)), dot = rep(FALSE, nrow(L)))
  M <- marks$markers
  if (nrow(L) == 0 || nrow(M) == 0) return(out)
  for (i in seq_len(nrow(L))) {
    b <- L[i, ]
    near <- which(b[1] < M[, 3] + 0.5 & M[, 1] < b[3] + 0.5 & b[2] < M[, 4] + 0.5 & M[, 2] < b[4] + 0.5)
    for (j in near) if (.marker_under(b, marks$marker_shape[[j]])) {
      if (marks$marker_gold[j]) out$gold[i] <- TRUE else out$dot[i] <- TRUE
    }
  }
  out
}

# The pairs of label boxes of L that overlap each other, by more than half a point each
# way: a matrix with one row per pair, the row numbers of the two labels (the lower one
# first: a label is drawn over the ones before it) and whether the upper one hides part
# of the lower one's name. It does if it covers the lettering (the boxes `letters`, one
# per label: .svg_panel_marks()) over three points of its width or more, about one
# letter, and a quarter of its height or more; two boxes can overlap by their margins
# with both names plain to read. "clips": it covers more than LETTER_CLIP_PT of the
# lettering's width (and that quarter of its height): part of a letter is gone, which is
# what the site's QA counts as lettering hidden.
.label_overlaps <- function(L, letters) {
  out <- matrix(integer(0), ncol = 4, dimnames = list(NULL, c("lower", "upper", "hides", "clips")))
  n <- nrow(L)
  if (n < 2) return(out)
  for (i in seq_len(n - 1)) for (j in (i + 1):n) {
    if (min(L[i, 3], L[j, 3]) - max(L[i, 1], L[j, 1]) > 0.5 && min(L[i, 4], L[j, 4]) - max(L[i, 2], L[j, 2]) > 0.5) {
      w <- min(letters[i, 3], L[j, 3]) - max(letters[i, 1], L[j, 1]); h <- min(letters[i, 4], L[j, 4]) - max(letters[i, 2], L[j, 2])
      tall <- h >= 0.25 * (letters[i, 4] - letters[i, 2])
      out <- rbind(out, c(i, j, as.integer(w >= 3 && tall), as.integer(w > LETTER_CLIP_PT && tall)))
    }
  }
  out
}

# -----------------------------------------------------------------------------
# The connector ggrepel draws
# -----------------------------------------------------------------------------
# ggrepel 0.9.8 (makeLabelRepelGrobs) joins a label to its point with a straight line
# from the place on the box it picks (select_line_connection) to the edge of the
# point's own little circle, and leaves the line out when it is short. "Short" is
# min.segment.length measured in the panel's 0-1 units along the line's direction,
# so on a panel eight times as wide as it is tall a label up to about 28 points to
# the side of its point gets no connector. .connector() applies the same rule, in the
# same units, and returns the line in points (from the box to the point), or NULL.
# read_drawn_labels() checks it against every connector ggrepel actually drew.
#   seg: list(min_len, point_size, point_r) in points: the layer's min.segment.length,
#        and the radius of the point's circle without and with point.padding
.ggrepel_connection <- utils::getFromNamespace("select_line_connection", "ggrepel")
.LINE_PT <- 14.4                                                   # one "line" of 12-point text, ggrepel's unit
.POINT_PT <- ggplot2::.pt / ggplot2::.stroke / 20 * 72 / 2.54      # the radius ggrepel gives a point of size 1
connector_rule <- function(min.segment.length, point.padding) {
  list(min_len = min.segment.length * .LINE_PT, point_size = .POINT_PT, point_r = .POINT_PT + point.padding * .LINE_PT)
}
# .connector_line() is the line and by how many points it clears "short" (negative: not
# drawn); .connector() is the line if ggrepel draws it (by: if it clears "short" by more
# than that; the rule is good to a few hundredths of a point, see LINK_SURE_PT).
.connector_line <- function(a, b, cl, seg) {
  dim <- c(cl$w, cl$h)
  p <- c((a[1] - cl$x) / cl$w, 1 - (a[2] - cl$y) / cl$h)                               # the point, in 0-1 units
  bb <- c((b[1] - cl$x) / cl$w, 1 - (b[4] - cl$y) / cl$h, (b[3] - cl$x) / cl$w, 1 - (b[2] - cl$y) / cl$h)
  if (p[1] >= bb[1] && p[1] <= bb[3] && p[2] >= bb[2] && p[2] <= bb[4]) return(NULL)   # the point is under the box
  int <- .ggrepel_connection(p, bb)                                                    # where the line leaves the box
  v <- (int - p) * dim; len <- sqrt(sum(v^2))                                          # point to box, in points
  if (len <= seg$point_r) return(NULL)                                                 # the box touches the point's circle
  q <- p + v / len * seg$point_r / dim                                                 # where the line meets that circle
  dx <- abs(int[1] - p[1]); dy <- abs(int[2] - p[2]); d <- sqrt(dx^2 + dy^2)
  shortest <- sqrt((seg$min_len / cl$w * dx / d)^2 + (seg$min_len / cl$h * dy / d)^2)  # min.segment.length along this line, 0-1 units
  list(line = matrix(c(cl$x + int[1] * cl$w, cl$y + (1 - int[2]) * cl$h, cl$x + q[1] * cl$w, cl$y + (1 - q[2]) * cl$h), nrow = 1),
       clears = (len - seg$point_r) - shortest * len / d)                              # ggrepel draws it if this is above zero
}
.connector <- function(a, b, cl, seg, by = 0) {
  cn <- .connector_line(a, b, cl, seg)
  if (is.null(cn) || cn$clears <= by) NULL else cn$line
}
# The connectors of every label of a panel (a list, NULL where ggrepel draws none)
.connectors_of <- function(L, anchors, cl, seg) lapply(seq_len(nrow(L)), function(j) .connector(anchors[j, ], L[j, ], cl, seg))
.bind_connectors <- function(conn) {
  have <- conn[!vapply(conn, is.null, logical(1))]
  if (length(have) == 0) .no_boxes else do.call(rbind, have)
}

# =============================================================================
# A PLACE FOR A LABEL THAT HAS TO MOVE
# =============================================================================
MARKER_CLEAR_PT <- 2.13     # a label that moves keeps this far from a marker's shape: a point and a half of white between the two outlines
LABEL_CLEAR_PT <- 2         # ... and this far from another label
NAME_CLEAR_PT <- 2.5        # ... and from a gap-year name
LABEL_REACH_PT <- 90        # how far a label may go: off an MVP or Cy Young marker, or to uncover a name
SHORT_REACH_PT <- 15        # ... off an All-Star dot, or when two labels overlap by their margins only
LINK_CLEAR_PT <- 1.5        # the white the connector of a label that goes further than that keeps between itself and a line, a connector, a marker or a name
LINK_ARRIVAL_PT <- 4        # ... but for this last stretch, where it arrives at the end of its own line
LINK_AIR_PT <- 4            # ... and the white it keeps between itself and another label
LINK_MAX_PT <- 25           # ... and the longest it may be: further from its own line than this, a label no longer reads as that line's
MARKER_EDGE_PT <- 0.36      # how far a marker's outline is drawn outside its shape (half its stroke)
LABEL_EDGE_PT <- 0.27       # ... and a label's border outside its box
LINE_WHITE_PT <- 0.5        # a line "touches" a label when its stroke is under the label or has less white than this between them
NEW_TOUCH_PT <- 0.5         # ... and a label that moves may touch no more of any line than it did, give or take this much of its length
LINK_TOUCH_PT <- 0.05       # a connector "touches" a line or another connector when the two strokes overlap by more than this (TOUCH_TOLERANCE of the site's QA, qa/checks/outcomes.py)
OWN_LINE_END_PT <- 0.6      # ... and a line is the label's own when it has an end this near the label's point (the QA's OWN_LINE_END)
LINK_SURE_PT <- 0.05        # .connector() gives ggrepel's connector to a few hundredths of a point: what turns on a hair is decided to the strict side by this much
LETTER_CLIP_PT <- 0.5       # a label clips another's name when it covers more of the lettering's width than this (the QA's HIDDEN_TOLERANCE)
LAST_RESORT_GAP_PT <- 6     # as a last resort, how far from its own point a label may come to stand (half a label's height), if ggrepel did not draw it further off
LAST_RESORT_DOT_PT <- 10    # ... and what an All-Star dot newly under it costs, in points of distance (a point of line newly under it costs one)

# The nearest clean place for the label whose box is b, or NULL if it has none
# within reach. A label is only ever moved to a clean place; with none, it stays
# where ggrepel put it.
#   around: what else is in its panel
#     cl          the panel's rectangle; zero_y: where its zero line is
#     anchor      the point the label belongs to; seg: the connector rule (connector_rule())
#     drawn       the label's box as ggrepel drew it, if it has moved since (default: b)
#     markers     the award markers' boxes
#     labels      the other labels' boxes; anchors: their points; connectors: their connectors
#     names       where the gap-year names stand or belong (settle_team_chart()); none on the grid
#     lines       the player lines as segments; gap_lines: those of them that are gap-year runs;
#                 dotted: the dotted stretches of the player lines
#     line_w, dotted_w, link_w   the widths those lines, and the labels' connectors, are drawn at
#     far_links   the connectors of the other labels that have already gone further than a short step
# A move has to be a plain gain: something is uncovered, and nothing is touched that was
# not touched before. So a clean place is one where the label
#   - is inside the panel and above the zero line;
#   - is clear of every marker, every other label and every gap-year name;
#   - does not sit on the end of another player's line, or on another label's connector;
#   - touches no player line, solid or dotted, that it did not touch where ggrepel drew
#     it, and no more of one that it did (a line touches a label when its stroke, at the
#     width it is drawn, lies under the label's box or has less than LINE_WHITE_PT of
#     white between them). Every independent review found the same thing about the
#     labels that had taken a short step off an All-Star dot: where the label had come
#     to rest against the next line, or over a dotted stretch, the chart had gained a
#     dot and lost as much;
#   - is either right beside its own point, or joined to it by a connector that ggrepel
#     will draw (a label a little way off with no connector looks like it belongs to
#     whatever is nearest), and in that case stands in the open, four points clear of
#     every player line, so that it cannot be taken for the label of the line beside it;
#   - is joined to its point (by its connector, or where ggrepel draws none by the short
#     straight way from the point to the box) without crossing a player line, solid or
#     dotted, or another label's connector, and with LINK_CLEAR_PT of white between it and
#     every one of them, measured between the edges of the strokes as drawn (but for the
#     last few points, where it arrives at the end of its own line); with the same white
#     between it and every marker (but for one at its own point) and every gap-year name;
#     and LINK_AIR_PT of white between it and every other label. A connector no longer
#     than LINK_MAX_PT, or than the one ggrepel drew if that was longer;
#   - has a connector, if ggrepel will draw one, that over its whole length, the last few
#     points included, touches no player line but the label's own, unless the label's
#     connector already touched or crossed that line where ggrepel drew the label, and no
#     other label's connector, unless the label's connector touches or crosses it where the
#     label stands now (the other connectors may have moved since the first drawing); and
#     that touches lines in no more places than the first connector did. "Touches", "own"
#     and "places" are the QA's count of connectors (qa/checks/outcomes.py,
#     connector_meets): the two strokes, at the widths drawn, overlap by more than
#     LINK_TOUCH_PT; the label's own line has an end within OWN_LINE_END_PT of its point
#     and is followed along in the direction of time; segments joined end to end are one
#     place. Whatever of this turns on a hair is decided to the strict side by
#     LINK_SURE_PT, and so is whether ggrepel draws the connector at all.
# A short step (SHORT_REACH_PT or less from where ggrepel drew it) leaves the label by its
# own line, and that is all that is asked of it, with one thing more on the team pages: it
# covers no gap-year line.
# Further off, the label and its connector are all there is to say whose label it is, and
# a far label reads as somebody else's when it ends a long way from its own line however
# clean its connector (of the far moves reviewers called worse than the live chart, the
# connectors were three times as long as those of the moves they called better, and
# passed a quarter as far from the nearest other label). So a label that goes further
# (strict = TRUE) must also
#   - end near its own line: its connector no longer than LINK_MAX_PT, whatever ggrepel drew;
#   - cover no player line at all, its own included (nor lie against one: no more than a
#     point of any line within a point of its box).
# The white round a far label's connector is a promise to it, and a label that moves
# after it must keep it too, whatever its own step: its box stays LINK_AIR_PT clear of
# the far label's connector (around$far_links), and its own connector neither crosses
# that connector nor comes nearer to it than LINK_CLEAR_PT.
# Among the clean places, one costs the distance from where the label is now, plus the
# points by which it takes the label further from its own point. The cheapest wins (the
# nearer of two equals).
# As a last resort (last_resort = TRUE; repair_panel_labels() asks for it, on the charts
# that allow it, for two labels one of which hides part of the other's name, when
# neither has a clean place): a name that cannot be read is worse than a label on a
# line, which is where ggrepel itself leaves about one label in four. So the label may
# then take a place where it lies on a player line or an All-Star dot that it did not
# touch before (around$marker_gold says which markers are MVP and Cy Young markers,
# around$marker_shape gives their shapes). Nothing else is given up: it stays in the
# panel and above zero, clear of every other label, every gap-year name and gap-year
# line, every MVP and Cy Young marker and the end of every other player's line, and its
# connector keeps every rule above. And it stays by the end of its own line, no further
# from its point than LAST_RESORT_GAP_PT (or than ggrepel drew it): the far places, on a
# longer connector across the other lines, free one name and leave a label that reads
# as somebody else's. Such a place costs, on top of the distance, the points of line
# newly under the label and LAST_RESORT_DOT_PT for each All-Star dot newly under it, so
# the label goes where it covers least.
# Returns c(dx, dy) in points, with what the place costs as attribute "cost", or NULL.
find_label_spot <- function(b, around, reach = LABEL_REACH_PT, step = 1.5, strict = TRUE, last_resort = FALSE) {
  cl <- around$cl; seg <- around$seg; anchor <- around$anchor
  g <- seq(-reach, reach, by = step)
  off <- expand.grid(dx = g, dy = g)
  off$d <- sqrt(off$dx^2 + off$dy^2)
  off <- off[off$d <= reach & off$d > 0, ]
  off <- off[order(off$d, off$dy, off$dx), ]
  C <- cbind(b[1] + off$dx, b[2] + off$dy, b[3] + off$dx, b[4] + off$dy)
  ok <- C[, 1] >= cl$x + 1 & C[, 3] <= cl$x + cl$w - 1 & C[, 2] >= cl$y + 1 & C[, 4] <= around$zero_y
  # the markers it keeps clear of: all of them, or as a last resort the MVP and Cy Young markers only
  M <- around$markers
  gold <- if (last_resort && length(around$marker_gold) == nrow(M)) around$marker_gold else rep(TRUE, nrow(M))
  for (h in list(list(M[gold, , drop = FALSE], MARKER_CLEAR_PT), list(around$labels, LABEL_CLEAR_PT), list(around$names, NAME_CLEAR_PT))) {
    if (nrow(h[[1]]) > 0) ok[ok] <- !.boxes_hit(C[ok, , drop = FALSE], h[[1]], h[[2]])
  }
  # not on the end of another player's line (3 points clear of its point)
  for (j in seq_len(nrow(around$anchors))) {
    ok <- ok & !(C[, 1] - 3 < around$anchors[j, 1] & around$anchors[j, 1] < C[, 3] + 3 & C[, 2] - 3 < around$anchors[j, 2] & around$anchors[j, 2] < C[, 4] + 3)
  }
  was_away <- .gap_to_point(anchor, b)
  # every player line, solid or dotted; what the label's link to its point must keep clear
  # of; and the markers other than one at its own point
  dotted <- if (is.null(around$dotted)) .no_boxes else around$dotted
  all_lines <- rbind(around$lines, dotted)
  keep_off <- rbind(all_lines, around$connectors)
  # half the width each of those is drawn at (where the caller does not say: the widest any is drawn), and of the link itself
  half_of <- function(w, n, if_unknown) if (is.null(w) || length(w) != n) rep(if_unknown / 2, n) else w / 2
  link_half <- (if (length(around$link_w) == 1 && is.finite(around$link_w)) around$link_w else 0.64) / 2
  line_half <- c(half_of(around$line_w, nrow(around$lines), 2.56), half_of(around$dotted_w, nrow(dotted), 0.96))
  keep_off_half <- c(line_half, rep(link_half, nrow(around$connectors)))
  # what the label touched where ggrepel drew it: of each line, the length whose stroke is under the box or against it
  drawn <- if (is.null(around$drawn)) b else around$drawn
  touch_reach <- line_half + LABEL_EDGE_PT + LINE_WHITE_PT
  touched <- .lengths_inside(drawn, all_lines, touch_reach)
  # ... and how long its link was there
  link_to <- function(bx, cn) {                # the link of a label at bx (its connector cn, or the short straight way), and its length from the box to the point
    lk <- cn; away <- .gap_to_point(anchor, bx)
    if (is.null(lk) && away > 0) lk <- matrix(c(min(max(anchor[1], bx[1]), bx[3]), min(max(anchor[2], bx[2]), bx[4]), anchor), nrow = 1)
    list(lk = lk, to_point = if (is.null(lk)) 0 else sqrt((anchor[1] - lk[1, 1])^2 + (anchor[2] - lk[1, 2])^2))
  }
  link_drawn <- link_to(drawn, .connector(anchor, drawn, cl, seg))$to_point - seg$point_r
  far_links <- if (is.null(around$far_links)) .no_boxes else around$far_links
  other_markers <- M[gold & !(M[, 1] - 1 <= anchor[1] & anchor[1] <= M[, 3] + 1 & M[, 2] - 1 <= anchor[2] & anchor[2] <= M[, 4] + 1), , drop = FALSE]
  # as a last resort: the All-Star dots under a box, and how many were under the label where ggrepel drew it
  dots_under <- function(bx) sum(vapply(which(!gold), function(j) .marker_under(bx, around$marker_shape[[j]]), logical(1)))
  dots_drawn <- if (last_resort) dots_under(drawn) else 0
  gap_drawn <- .gap_to_point(anchor, drawn)
  # what the label's connector may touch: its own line; the other players' lines that its
  # connector touched where ggrepel drew the label (met_lines: where, may_touch: those lines
  # whole); and the other labels' connectors that its connector touches where it stands now
  end_near <- function(k) sqrt((all_lines[, k] - anchor[1])^2 + (all_lines[, k + 1] - anchor[2])^2) < OWN_LINE_END_PT - LINK_SURE_PT
  not_own <- !.whole_lines(all_lines, end_near(1) | end_near(3))
  met <- function(cn, S, half) if (is.null(cn)) rep(FALSE, nrow(S)) else .segment_gaps(cn, S) < half + link_half - LINK_TOUCH_PT - LINK_SURE_PT
  met_lines <- not_own & met(.connector(anchor, drawn, cl, seg, LINK_SURE_PT), all_lines, line_half)
  may_touch <- .whole_lines(all_lines, met_lines); places_met <- .places(all_lines[met_lines, , drop = FALSE])
  met_links <- met(.connector(anchor, b, cl, seg, LINK_SURE_PT), around$connectors, link_half)
  best <- NA_integer_; best_cost <- Inf
  for (i in which(ok)) {                       # nearest first; no place further off than the best cost can beat it
    if (off$d[i] >= best_cost) break
    bx <- C[i, ]
    cn <- .connector(anchor, bx, cl, seg)
    away <- .gap_to_point(anchor, bx)
    if (is.null(cn) && away > seg$min_len) next                    # off to one side, and ggrepel would draw no connector
    if (last_resort && away > max(LAST_RESORT_GAP_PT, gap_drawn)) next   # as a last resort: by the end of its own line only
    if (any(.lengths_inside(bx, around$connectors) > 1)) next
    if (nrow(far_links) > 0) {                                     # the white promised to a label that went far
      if (any(.lengths_inside(bx + c(-1, -1, 1, 1) * (LINK_AIR_PT + link_half + LABEL_EDGE_PT), far_links) > 0)) next
      if (!is.null(cn) && (.segments_crossed(cn, far_links) > 0 || any(.segment_gaps(cn, far_links) < LINK_CLEAR_PT + 2 * link_half))) next
    }
    on_lines <- .lengths_inside(bx, all_lines, touch_reach)        # of each line, the length under the box or against it
    far <- strict && sqrt((bx[1] - drawn[1])^2 + (bx[2] - drawn[2])^2) > SHORT_REACH_PT    # further than a short step from where it was drawn
    if (last_resort) {
      if (.line_inside(bx, around$gap_lines) > 1) next             # on a gap-year line
    } else {
      if (any(on_lines > touched + NEW_TOUCH_PT)) next             # on or against a line it was not on
      if (far) {
        if (.line_inside(bx + c(-1, -1, 1, 1), all_lines) > 1) next  # on a line, or against one
      } else {
        if (.line_inside(bx, around$gap_lines) > 1) next             # on a gap-year line
      }
      if (away > seg$min_len && .line_inside(bx + c(-4, -4, 4, 4), all_lines) > 0) next   # away from its point: in the open only
    }
    # the link: the connector, or the short straight way from the point to the box
    link <- link_to(bx, cn); lk <- link$lk
    if (!is.null(lk)) {
      to_point <- link$to_point                                                     # from the box end of the link to the point
      if (to_point - seg$point_r > (if (far) LINK_MAX_PT else max(LINK_MAX_PT, link_drawn))) next   # too far from its own line
      if (.connector_crosses(lk, around$labels, LINK_AIR_PT + link_half + LABEL_EDGE_PT, 0) > 0 ||
          .connector_crosses(lk, around$names, LINK_CLEAR_PT + link_half, 0) > 0 ||
          .connector_crosses(lk, other_markers, LINK_CLEAR_PT + link_half + MARKER_EDGE_PT, 0) > 0) next
      if (.segments_crossed(lk, keep_off) > 0) next
      if (to_point > LINK_ARRIVAL_PT) {
        k <- (to_point - LINK_ARRIVAL_PT) / to_point                                # the link, short of its arrival
        approach <- matrix(c(lk[1, 1], lk[1, 2], lk[1, 1] + k * (anchor[1] - lk[1, 1]), lk[1, 2] + k * (anchor[2] - lk[1, 2])), nrow = 1)
        if (any(.segment_gaps(approach, keep_off) < LINK_CLEAR_PT + link_half + keep_off_half)) next
      }
    }
    # the connector as ggrepel will draw it (or is within a hair of drawing it), over its whole
    # length and so where it arrives too: it touches nothing that it may not touch (see above),
    # comes no nearer than a hair to crossing what it may touch, and touches lines in no more places
    will <- .connector(anchor, bx, cl, seg, -LINK_SURE_PT)
    if (!is.null(will)) {
      gap <- .segment_gaps(will, all_lines)
      on <- not_own & gap < line_half + link_half - LINK_TOUCH_PT + LINK_SURE_PT
      if (any(on & (!may_touch | gap < LINK_SURE_PT))) next
      if (any(on) && .places(all_lines[on, , drop = FALSE]) > places_met) next
      gap <- .segment_gaps(will, around$connectors)
      if (any(gap < 2 * link_half - LINK_TOUCH_PT + LINK_SURE_PT & (!met_links | gap < LINK_SURE_PT))) next
    }
    cost <- off$d[i] + max(0, away - was_away)
    # as a last resort: plus what it newly covers
    if (last_resort) cost <- cost + sum(pmax(0, on_lines - touched)) + LAST_RESORT_DOT_PT * max(0, dots_under(bx) - dots_drawn)
    if (cost < best_cost) { best_cost <- cost; best <- i }
  }
  if (is.na(best)) NULL else structure(c(dx = off$dx[best], dy = off$dy[best]), cost = best_cost)
}

# =============================================================================
# REPAIRING THE LABELS OF ONE DRAWN PANEL
# =============================================================================
# Move the labels that hide something, where they have a clean place to go
# (find_label_spot()), in this order:
#   1. a label that covers an MVP or Cy Young marker: anywhere within reach;
#   2. two labels that overlap each other: the one of the two with the cheaper clean
#      place moves, anywhere within reach if one hides part of the other's name, a
#      short step only (SHORT_REACH_PT) if they overlap by their margins. If neither has
#      a clean place and one clips the other's name (part of a letter or more is
#      covered), then on a chart that allows it (last_resort = TRUE: see
#      LAST_RESORT_VIEWS in pipeline_jobs.R) they are asked again as a last resort
#      (find_label_spot()): the one with the cheaper place by the end of its own line
#      moves there, on a line or an All-Star dot if it must;
#   3. a label that covers an All-Star dot: a short step only.
# Otherwise a label with no clean place stays where ggrepel put it: in a crowded panel
# the only free room is far from the label's own line, and a label over there, on a long
# connector across the other lines, is harder to read than a marker that is covered.
# L: label boxes, as drawn (marks$labels); anchors: the point each label belongs to
# (points); cl: the panel's rectangle; conn: each label's connector as drawn (a list,
# NULL for none); names: boxes the labels must keep off for the gap-year names' sake.
# Returns the boxes and connectors after the moves, which rows moved, which of them
# went further than a short step (their connectors are owed the far label's white by
# whatever moves later), and which were placed as a last resort.
repair_panel_labels <- function(L, anchors, marks, cl, seg, zero_y, conn, names = .no_boxes, last_resort = FALSE) {
  moved <- rep(FALSE, nrow(L)); far <- rep(FALSE, nrow(L))     # far: further than a short step from where it was drawn
  last <- rep(FALSE, nrow(L))                                  # placed as a last resort
  drawn <- L
  spot <- function(i, reach, resort = FALSE) {
    around <- list(cl = cl, zero_y = zero_y, anchor = anchors[i, ], seg = seg, drawn = drawn[i, ], markers = marks$markers,
                   marker_gold = marks$marker_gold, marker_shape = marks$marker_shape,
                   labels = L[-i, , drop = FALSE], anchors = anchors[-i, , drop = FALSE], connectors = .bind_connectors(conn[-i]),
                   names = names, lines = marks$lines, gap_lines = marks$gap_lines, dotted = marks$dotted,
                   line_w = marks$line_w, dotted_w = marks$dotted_w, link_w = .link_width(marks),
                   far_links = .bind_connectors(conn[setdiff(which(far), i)]))
    find_label_spot(L[i, ], around, reach = reach, last_resort = resort)
  }
  move <- function(i, d) {
    L[i, ] <<- L[i, ] + c(d[["dx"]], d[["dy"]], d[["dx"]], d[["dy"]]); moved[i] <<- TRUE
    conn[i] <<- list(.connector(anchors[i, ], L[i, ], cl, seg))
    far[i] <<- sqrt(sum((L[i, 1:2] - drawn[i, 1:2])^2)) > SHORT_REACH_PT
  }
  on <- .labels_on_markers(L, marks)
  for (i in which(on$gold)) {
    d <- spot(i, LABEL_REACH_PT)
    if (!is.null(d)) move(i, d)
  }
  stuck <- character(0)                                   # pairs neither label of which has a clean place
  repeat {
    pairs <- .label_overlaps(L, marks$label_letters + (L - drawn))   # a label's lettering moves with its box
    pairs <- pairs[!(paste(pairs[, 1], pairs[, 2]) %in% stuck), , drop = FALSE]
    if (nrow(pairs) == 0) break
    pairs <- pairs[order(-pairs[, "hides"]), , drop = FALSE]         # a hidden name first
    i <- pairs[1, 1]; j <- pairs[1, 2]
    reach <- if (pairs[1, "hides"] == 1) LABEL_REACH_PT else SHORT_REACH_PT
    di <- spot(i, reach); dj <- spot(j, reach)
    resort <- last_resort && is.null(di) && is.null(dj) && pairs[1, "clips"] == 1
    if (resort) { di <- spot(i, reach, resort = TRUE); dj <- spot(j, reach, resort = TRUE) }
    if (is.null(di) && is.null(dj)) { stuck <- c(stuck, paste(i, j)); next }
    if (is.null(dj) || (!is.null(di) && attr(di, "cost") <= attr(dj, "cost"))) { move(i, di); last[i] <- resort } else { move(j, dj); last[j] <- resort }
  }
  for (i in which(on$dot & !on$gold & !moved)) {
    d <- spot(i, SHORT_REACH_PT)
    if (!is.null(d)) move(i, d)
  }
  list(labels = L, moved = moved, connectors = conn, far = far, last_resort = last)
}
# The width the labels' connectors are drawn at in this panel (ggrepel draws them all alike), if it has any
.link_width <- function(marks) if (length(marks$connector_w) > 0) stats::median(marks$connector_w) else NA_real_
# What is still under a label in a panel: MVP and Cy Young markers, and All-Star dots
.markers_under <- function(L, marks) {
  out <- c(gold = 0L, dots = 0L)
  M <- marks$markers
  if (nrow(L) == 0 || nrow(M) == 0) return(out)
  for (j in seq_len(nrow(M))) {
    near <- which(L[, 1] < M[j, 3] + 0.5 & M[j, 1] < L[, 3] + 0.5 & L[, 2] < M[j, 4] + 0.5 & M[j, 2] < L[, 4] + 0.5)
    if (any(vapply(near, function(i) .marker_under(L[i, ], marks$marker_shape[[j]]), logical(1)))) {
      k <- if (marks$marker_gold[j]) "gold" else "dots"; out[k] <- out[k] + 1L
    }
  }
  out
}

# =============================================================================
# WHAT A PANEL'S LAYOUT COSTS
# =============================================================================
# For choosing between two layouts of the same panel (generate_franchise_war_plot_settled()
# in franchise_war_functions.R): what the labels of a panel hide or run through where they
# stand, counted the way the site's QA counts it (qa/checks/outcomes.py), each weighted
# by how much it harms the chart. The weights make a longer connector dear: a layout wins
# by uncovering markers and lines only where it does not pay for that with connectors
# through other labels or labels far from their lines.
#   gold, dot           MVP and Cy Young markers, All-Star dots with a label over them
#   hidden              labels with part of their name under another label
#   on_line             labels with a player line under or against them
#   link_meets          places where a connector touches or crosses another player's line or another connector
#   link_through_label  connectors through another label; link_through_marker: through a marker that is not their own
#   below_zero          labels reaching below the zero line
#   long_link           connectors longer than LONG_LINK_PT
LAYOUT_COST <- c(gold = 3, dot = 1, hidden = 5, on_line = 0.5, link_meets = 2, link_through_label = 4,
                 link_through_marker = 2, below_zero = 1, long_link = 3)
LONG_LINK_PT <- 25
# L: the label boxes where they stand; anchors: their points; marks: what is drawn in the
# panel, its labels as first drawn (.svg_panel_marks()); conn: each label's connector (NULL for none)
# weights: LAYOUT_COST, or a chart family's own (TEAM_LAYOUT_COST in team_position_breakdown.R)
panel_layout_cost <- function(L, anchors, marks, zero_y, conn, weights = LAYOUT_COST) {
  n <- c(gold = 0, dot = 0, hidden = 0, on_line = 0, link_meets = 0, link_through_label = 0, link_through_marker = 0, below_zero = 0, long_link = 0)
  under <- .markers_under(L, marks)
  n["gold"] <- under[["gold"]]; n["dot"] <- under[["dots"]]
  n["hidden"] <- sum(.label_overlaps(L, marks$label_letters + (L - marks$labels))[, "clips"])
  n["below_zero"] <- sum(L[, 4] > zero_y + 0.5)
  all_lines <- rbind(marks$lines, marks$dotted)
  line_half <- c(marks$line_w, marks$dotted_w) / 2
  link_half <- (if (is.finite(.link_width(marks))) .link_width(marks) else 0.64) / 2
  M <- marks$markers
  for (i in seq_len(nrow(L))) {
    if (any(.lengths_inside(L[i, ], all_lines, line_half + LABEL_EDGE_PT + LINE_WHITE_PT) > 0.5)) n["on_line"] <- n["on_line"] + 1
    cn <- conn[[i]]
    if (is.null(cn)) next
    a <- anchors[i, ]
    if (nrow(all_lines) > 0) {
      end_near <- function(k) sqrt((all_lines[, k] - a[1])^2 + (all_lines[, k + 1] - a[2])^2) < OWN_LINE_END_PT
      met <- !.whole_lines(all_lines, end_near(1) | end_near(3)) & .segment_gaps(cn, all_lines) < line_half + link_half - LINK_TOUCH_PT
      n["link_meets"] <- n["link_meets"] + .places(all_lines[met, , drop = FALSE])
    }
    n["link_meets"] <- n["link_meets"] + sum(.segment_gaps(cn, .bind_connectors(conn[-i])) < 2 * link_half - LINK_TOUCH_PT)
    n["link_through_label"] <- n["link_through_label"] + .connector_crosses(cn, L[-i, , drop = FALSE])
    not_own <- !(M[, 1] - 1 <= a[1] & a[1] <= M[, 3] + 1 & M[, 2] - 1 <= a[2] & a[2] <= M[, 4] + 1)
    n["link_through_marker"] <- n["link_through_marker"] + .connector_crosses(cn, M[not_own, , drop = FALSE])
    if (sqrt((cn[1, 3] - cn[1, 1])^2 + (cn[1, 4] - cn[1, 2])^2) > LONG_LINK_PT) n["long_link"] <- n["long_link"] + 1
  }
  sum(n * weights[names(n)])
}

# =============================================================================
# A DRAWN CHART'S LABELS, PANEL BY PANEL
# =============================================================================
# Draw chart p (built with label_record = key) to a scratch file and return, for each
# panel: its rectangle and zero line, what is drawn in it (.svg_panel_marks()), and
# its labels as ggrepel placed them (rows of attr(p, "label_rows"), in the order
# drawn, with the box centre fx, fy and the label's point ax, ay in the panel's 0-1
# units, and the point in points as px, py).
# Three things are checked against the file, and the function stops if one fails:
# every label is there, with the same text, its recorded centre the centre of the box
# that was written; the award markers found are as many as the chart drew; and the
# connectors ggrepel drew are the ones .connector() expects. Each panel's connectors
# come back as a list, one entry per label (NULL where it has none).
read_drawn_labels <- function(p, key, width, height, seg) {
  rows <- attr(p, "label_rows")
  tmp <- tempfile(fileext = ".svg"); on.exit(unlink(tmp), add = TRUE)
  suppressMessages(ggsave(tmp, plot = p, width = width, height = height, device = svglite::svglite))
  svg <- readLines(tmp, warn = FALSE, encoding = "UTF-8")
  built <- ggplot_build(p)
  lab_layer <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomLabelPlaced"), logical(1)))
  if (length(lab_layer) != 1) stop("read_drawn_labels: expected one label layer, found ", length(lab_layer))
  d <- built$data[[lab_layer]]
  if (nrow(d) != nrow(rows)) stop("read_drawn_labels: ", nrow(d), " labels in the chart, ", nrow(rows), " label rows")
  # the chart's label rows are the layer's rows, in the same order
  if (!identical(as.character(d$label), as.character(rows$label))) stop("read_drawn_labels: the label rows are not in the order of the chart's label layer")
  rows$panel <- as.integer(as.character(d$PANEL))
  rows$i <- ave(seq_len(nrow(rows)), rows$panel, FUN = seq_along)
  clip <- .svg_panels(svg, height * 72)
  n_panels <- nrow(built$layout$layout)
  if (nrow(clip) != n_panels) stop("read_drawn_labels: found ", nrow(clip), " panels in the drawing, expected ", n_panels)
  out <- vector("list", n_panels); n_markers <- 0L
  for (k in seq_len(n_panels)) {
    marks <- .svg_panel_marks(clip$body[[k]])
    n_markers <- n_markers + nrow(marks$markers)
    cl <- clip[k, c("x", "y", "w", "h")]
    yr <- built$layout$panel_params[[k]]$y.range
    zero_y <- cl$y + cl$h - (0 - yr[1]) / diff(yr) * cl$h        # zero is zero on the linear and on the pseudo-log axis
    here <- rows[rows$panel == k, , drop = FALSE]
    rec <- get0(paste0(key, "#", k), envir = LABEL_PLACES, inherits = FALSE)
    if (nrow(here) == 0) { out[[k]] <- list(clip = cl, zero_y = zero_y, marks = marks, rows = here, connectors = list()); next }
    if (is.null(rec) || nrow(rec) != nrow(here) || nrow(marks$labels) != nrow(here)) {
      stop(sprintf("read_drawn_labels: panel %d has %d label rows, but %d labels were recorded and %d drawn", k, nrow(here),
                   if (is.null(rec)) 0L else nrow(rec), nrow(marks$labels)))
    }
    rec <- rec[order(rec$i), ]
    if (!identical(rec$i, here$i) || !identical(marks$label_text, .xml_escape(here$label))) {
      stop("read_drawn_labels: the labels drawn in panel ", k, " are not the chart's labels for it, in order")
    }
    here$fx <- rec$fx; here$fy <- rec$fy; here$ax <- rec$ax; here$ay <- rec$ay
    here$px <- cl$x + here$ax * cl$w; here$py <- cl$y + (1 - here$ay) * cl$h
    cx <- cl$x + here$fx * cl$w; cy <- cl$y + (1 - here$fy) * cl$h
    off <- max(abs(cx - (marks$labels[, 1] + marks$labels[, 3]) / 2), abs(cy - (marks$labels[, 2] + marks$labels[, 4]) / 2))
    if (off > 0.02) stop(sprintf("read_drawn_labels: a label of panel %d was recorded %.2f points from where it was drawn", k, off))
    # The connectors in the file, each given to its label: it starts on that label's box
    # and ends on the little circle round that label's point. Then .connector()'s rule is
    # checked against them: a label has a connector exactly when the rule says so, and
    # where the rule can be compared it gives the same line. (Not compared: a line within
    # a twentieth of a point of "short", and a label whose point is level with an edge of
    # its box to the hundredth of a point the file is written in, where ggrepel's choice
    # of the side to leave the box from turns on digits the file does not hold.)
    have <- marks$connectors; n <- nrow(here)
    conn <- vector("list", n)
    for (h in seq_len(nrow(have))) {
      ends_at <- abs(sqrt((have[h, 3] - here$px)^2 + (have[h, 4] - here$py)^2) - seg$point_r) < 0.1
      starts_on <- vapply(seq_len(n), function(j) {
        bx <- marks$labels[j, ]; x <- have[h, 1]; y <- have[h, 2]
        x >= bx[1] - 0.1 && x <= bx[3] + 0.1 && y >= bx[2] - 0.1 && y <= bx[4] + 0.1 &&
          min(abs(x - bx[1]), abs(x - bx[3]), abs(y - bx[2]), abs(y - bx[4])) < 0.1
      }, logical(1))
      j <- which(ends_at & starts_on)
      if (length(j) != 1 || !is.null(conn[[j]])) stop(sprintf("read_drawn_labels: a connector in panel %d belongs to %d labels (expected one each)", k, length(j)))
      conn[j] <- list(have[h, , drop = FALSE])
    }
    for (j in seq_len(n)) {
      bx <- marks$labels[j, ]; pt <- c(here$px[j], here$py[j])
      if (min(abs(pt[1] - bx[c(1, 3)]), abs(pt[2] - bx[c(2, 4)])) < 0.02) next
      rule <- .connector_line(pt, bx, cl, seg)
      clears <- if (is.null(rule)) -Inf else rule$clears
      wrong <- if (is.null(conn[[j]])) clears > 0.05 else clears < -0.05 || max(abs(conn[[j]] - rule$line)) > 0.06
      if (wrong) stop(sprintf("read_drawn_labels: the connector of '%s' in panel %d is not what label_repair.R expects (has ggrepel changed how it draws them?)", here$label[j], k))
    }
    out[[k]] <- list(clip = cl, zero_y = zero_y, marks = marks, rows = here, connectors = conn)
  }
  drew <- attr(p, "meta")$layers$awards
  if (!is.null(drew) && n_markers != drew) stop("read_drawn_labels: found ", n_markers, " award markers in the drawing, the chart drew ", drew)
  rm(list = grep(paste0("^", key, "#"), ls(LABEL_PLACES), value = TRUE, fixed = FALSE), envir = LABEL_PLACES)
  attr(out, "built") <- built
  out
}
.xml_escape <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)

# The 30-team grid: move the labels that cover a marker or each other (repair_panel_labels();
# last_resort: whether a label that clips another's name may move onto a line to free it).
# Returns one row per label: the id columns, fx, fy (where to draw it) and whether it
# moved; NULL if the chart has no labels.
# with_cost: also what each panel's layout costs after the moves (panel_layout_cost()), as
# the column layout_cost, the same on every row of a panel.
settle_labels <- function(p, key, width, height, id_cols, seg, last_resort = FALSE, with_cost = FALSE) {
  panels <- read_drawn_labels(p, key, width, height, seg)
  out <- list()
  for (pn in panels) {
    here <- pn$rows
    if (nrow(here) == 0) next
    cl <- pn$clip
    res <- repair_panel_labels(pn$marks$labels, cbind(here$px, here$py), pn$marks, cl, seg, pn$zero_y, pn$connectors, last_resort = last_resort)
    dx <- (res$labels[, 1] - pn$marks$labels[, 1]); dy <- (res$labels[, 2] - pn$marks$labels[, 2])
    here$fx <- here$fx + dx / cl$w; here$fy <- here$fy - dy / cl$h
    here$moved <- res$moved; here$moved_pt <- sqrt(dx^2 + dy^2)
    if (with_cost) here$layout_cost <- panel_layout_cost(res$labels, cbind(here$px, here$py), pn$marks, pn$zero_y, res$connectors)
    out[[length(out) + 1]] <- here[, c(id_cols, "fx", "fy", "moved", "moved_pt", if (with_cost) "layout_cost")]
  }
  if (length(out) == 0) NULL else do.call(rbind, out)
}

# After the final drawing, counted in the file itself: the MVP and Cy Young markers
# and the All-Star dots that have a label over any part of them, the pairs of labels
# that overlap each other and those of them where one hides part of the other's name,
# the labels that lie on a gap-year line, the gap-year names with a label or a label's
# connector on them, and the names cut by the edge of their panel. render.R records these in the
# manifest; the output check reports them and refuses a build with a name cut off.
count_chart_problems <- function(svg_file, height_pt) {
  # (read as the chart is without the hover names' player tags: tag_svg.R)
  svg <- svg_without_player_tags(readLines(svg_file, warn = FALSE, encoding = "UTF-8"))
  clip <- .svg_panels(svg, height_pt)
  out <- c(markers = 0L, gold_under_labels = 0L, dots_under_labels = 0L, labels_on_labels = 0L, labels_hidden = 0L, labels_on_gap_lines = 0L,
           names_on_labels = 0L, names_on_connectors = 0L, names_cut = 0L)
  for (k in seq_len(nrow(clip))) {
    m <- .svg_panel_marks(clip$body[[k]]); L <- m$labels; N <- m$names
    under <- .markers_under(L, m)
    out["markers"] <- out["markers"] + nrow(m$markers)
    out["gold_under_labels"] <- out["gold_under_labels"] + under[["gold"]]; out["dots_under_labels"] <- out["dots_under_labels"] + under[["dots"]]
    pairs <- .label_overlaps(L, m$label_letters)
    out["labels_on_labels"] <- out["labels_on_labels"] + nrow(pairs); out["labels_hidden"] <- out["labels_hidden"] + sum(pairs[, "hides"])
    out["labels_on_gap_lines"] <- out["labels_on_gap_lines"] + sum(vapply(seq_len(nrow(L)), function(i) .line_inside(L[i, ], m$gap_lines) > 1, logical(1)))
    for (i in seq_len(nrow(N))) {
      b <- N[i, ]
      if (.box_hits(b, L, -0.3)) out["names_on_labels"] <- out["names_on_labels"] + 1L
      else if (.line_inside(b, m$connectors) > 1) out["names_on_connectors"] <- out["names_on_connectors"] + 1L
      if (b[2] < clip$y[k] || b[4] > clip$y[k] + clip$h[k] || b[1] < clip$x[k] || b[3] > clip$x[k] + clip$w[k]) out["names_cut"] <- out["names_cut"] + 1L
    }
  }
  as.list(out)
}
