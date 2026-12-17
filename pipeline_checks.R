# pipeline_checks.R
# Hard checks for the two places the pipeline can silently go wrong:
#   validate_war_data()  — the loaded data is complete and current BEFORE rendering
#   validate_outputs()   — the rendered files are complete and reflect that data AFTER rendering
#
# CLI:
#   Rscript pipeline_checks.R data br|fg [--require-fresh]
#   Rscript pipeline_checks.R outputs [ROOT] [--sources br,fg] [--bottom5]
# Exit status is non-zero when any check fails. Warnings never fail the run.
#
# Every check is a plain, inspectable rule; when a rule has to know about the
# calendar (postseason over? awards announced?) the dates are explicit below.

if (!exists("franchise_map")) suppressPackageStartupMessages(source("franchise_war_functions.R"))
if (!exists("grid_jobs")) source("pipeline_jobs.R")
# the site's width scale (Z_WIDTH_*), which the output checks hold the z-score team charts to
if (!exists("Z_WIDTH_LIMITS")) suppressPackageStartupMessages(source("team_position_breakdown.R"))

# ---- Calendar rules -----------------------------------------------------------
# A season's data is "final" once the World Series is over; MVP / Cy Young are
# announced in the second half of November. These are deliberately generous.
SEASON_START_MD  <- "-04-01"   # BR feed carries the new season from Opening Day
POSTSEASON_END_MD <- "-11-08"  # World Series has always ended by then
AWARDS_DONE_MD   <- "-11-30"
ALLSTAR_DONE_MD  <- "-07-25"

# ---- Check collector -----------------------------------------------------------
new_report <- function() structure(list(fail = character(0), warn = character(0), ok = character(0)), class = "check_report")
.add <- function(rep, kind, msg) { rep[[kind]] <- c(rep[[kind]], msg); rep }
check <- function(rep, cond, msg, warn_only = FALSE) {
  if (isTRUE(cond)) .add(rep, "ok", msg) else .add(rep, if (warn_only) "warn" else "fail", msg)
}
print_report <- function(rep, title) {
  cat(sprintf("\n== %s: %d ok, %d warnings, %d FAILURES ==\n", title, length(rep$ok), length(rep$warn), length(rep$fail)))
  for (m in rep$warn) cat("  WARN  ", m, "\n")
  for (m in rep$fail) cat("  FAIL  ", m, "\n")
  invisible(rep)
}
finish_report <- function(rep, title, stop_on_failure = TRUE) {
  print_report(rep, title)
  if (length(rep$fail) > 0 && stop_on_failure) stop(sprintf("%s: %d check(s) failed", title, length(rep$fail)), call. = FALSE)
  invisible(length(rep$fail) == 0)
}

# Season the BR feed should currently contain
expected_current_season <- function(today = Sys.Date()) {
  y <- as.integer(format(today, "%Y"))
  if (today >= as.Date(paste0(y, SEASON_START_MD))) y else y - 1L
}
after <- function(year, md, today = Sys.Date()) today > as.Date(paste0(year, md))

# ---- Data checks ----------------------------------------------------------------
validate_war_data <- function(war_data, src = WAR_SOURCE, stop_on_failure = TRUE,
                              today = Sys.Date(), require_fresh = FALSE, max_age_hours = 24) {
  rep <- new_report()
  bat <- war_data$batting; pit <- war_data$pitching
  max_year <- max(bat$year_ID, na.rm = TRUE)
  cur <- expected_current_season(today)

  # Coverage of the season we expect
  rep <- check(rep, max_year == max(pit$year_ID, na.rm = TRUE),
               sprintf("batting and pitching feeds end in the same season (%d)", max_year))
  rep <- check(rep, max_year >= cur, sprintf("data reaches the current season (have %d, expect %d)", max_year, cur))
  rep <- check(rep, min(bat$year_ID) <= 1901, "data starts by 1901")

  # Freshness of the BR feeds (only enforced when the build asked for it)
  for (w in c("bat", "pitch")) {
    p <- file.path(SUPP_DIR, sprintf("br_war_daily_%s.txt", w))
    age <- as.numeric(difftime(Sys.time(), file.mtime(p), units = "hours"))
    rep <- check(rep, file.exists(p) && age <= max_age_hours,
                 sprintf("BR %s feed downloaded within %dh (age %.1fh)", w, max_age_hours, age), warn_only = !require_fresh)
  }

  # Franchise mapping: every AL/NL team-season from 1901 on belongs to one of the
  # 30 franchises (Federal League and Negro League clubs are not AL/NL)
  lg_col <- if ("lg_ID" %in% names(bat)) "lg_ID" else NULL
  fr <- bind_rows(bat %>% select(year_ID, team_ID, WAR, any_of("lg_ID")), pit %>% select(year_ID, team_ID, WAR, any_of("lg_ID"))) %>%
    filter(year_ID >= 1901) %>%
    mutate(franchise = franchise_map(team_ID, year_ID))
  if (!is.null(lg_col)) {
    # The 1901-02 Baltimore Orioles (BLA) are a defunct AL club that maps to no
    # modern franchise on purpose (see .defunct_as_na in franchise_war_functions.R).
    unmapped <- fr %>% filter(is.na(franchise), lg_ID %in% c("AL", "NL"), !(team_ID == "BLA" & year_ID %in% 1901:1902)) %>%
      count(team_ID, year_ID, name = "rows")
    rep <- check(rep, nrow(unmapped) == 0, sprintf("every 1901+ AL/NL team-season maps to a franchise (unmapped: %s)",
                 if (nrow(unmapped)) paste(head(sprintf("%s %d", unmapped$team_ID, unmapped$year_ID), 8), collapse = ",") else "none"))
  }
  # Nothing may be attributed to a franchise before it existed (per Lahman::Teams)
  first_year <- Lahman::Teams %>% mutate(franchise = .franchid_code(franchID)) %>% filter(franchise %in% names(primary_colors)) %>%
    group_by(franchise) %>% summarise(first = min(yearID), .groups = "drop")
  early <- fr %>% filter(!is.na(franchise)) %>% group_by(franchise) %>% summarise(have = min(year_ID), .groups = "drop") %>%
    inner_join(first_year, by = "franchise") %>% filter(have < first)
  rep <- check(rep, nrow(early) == 0, sprintf("no WAR attributed to a franchise before its first Lahman season (%s)",
               if (nrow(early)) paste(sprintf("%s %d<%d", early$franchise, early$have, early$first), collapse = ",") else "none"))
  n_fr <- fr %>% filter(year_ID == max_year, !is.na(franchise)) %>% distinct(franchise) %>% nrow()
  rep <- check(rep, n_fr == 30, sprintf("30 franchises have %d WAR rows (have %d)", max_year, n_fr))
  for (code in names(primary_colors)) {
    yrs <- fr %>% filter(franchise == code) %>% summarise(n = n_distinct(year_ID)) %>% pull(n)
    rep <- check(rep, yrs >= 28, sprintf("franchise %s has %d seasons of data", code, yrs))
  }

  # Reference tables cover the latest season
  for (tbl in c("Appearances", "Fielding", "Pitching")) {
    tmax <- max(ref_table(tbl)$yearID, na.rm = TRUE)
    rep <- check(rep, tmax == max_year, sprintf("%s table reaches %d (has %d)", tbl, max_year, tmax))
  }

  # Positions: every batter with meaningful WAR in the latest season has a primary position
  no_pos <- bat %>% filter(year_ID == max_year, is.na(primary_pos), !is.na(WAR)) %>%
    group_by(player_ID, name_common) %>% summarise(WAR = sum(WAR), .groups = "drop") %>% filter(abs(WAR) >= 0.5)
  rep <- check(rep, nrow(no_pos) == 0,
               sprintf("%d batters with no primary position in %d (|WAR| >= 0.5): %s", nrow(no_pos), max_year,
                       paste(head(no_pos$name_common, 5), collapse = ", ")))
  # ...and across history: a position player with a real career has a position
  no_pos_all <- bat %>% filter(year_ID >= 1901, is.na(primary_pos), !is.na(WAR)) %>%
    group_by(player_ID, name_common) %>% summarise(WAR = sum(WAR), .groups = "drop") %>% filter(WAR >= 3)
  rep <- check(rep, nrow(no_pos_all) == 0,
               sprintf("%d batters with >= 3 career WAR lack a primary position (ids not joining Lahman?): %s",
                       nrow(no_pos_all), paste(head(no_pos_all$name_common, 5), collapse = ", ")))
  # Pitcher roles: every latest-season pitcher appears in the Pitching table that season
  pit_ids <- pit %>% filter(year_ID == max_year, !is.na(WAR)) %>% distinct(player_ID) %>% pull()
  ref_pit <- ref_table("Pitching") %>% filter(yearID == max_year) %>% distinct(playerID) %>% pull()
  miss_p <- setdiff(pit_ids, ref_pit)
  rep <- check(rep, length(miss_p) == 0, sprintf("%d pitchers of %d missing from the Pitching table (G/GS roles)", length(miss_p), max_year))

  # Postseason for the latest season
  sp <- ref_table("SeriesPost") %>% filter(yearID == max_year)
  if (after(max_year, POSTSEASON_END_MD, today) || any(sp$round == "WS")) {
    rep <- check(rep, sum(sp$round == "WS") == 1, sprintf("%d World Series result present", max_year))
    if (max_year >= 2022) rep <- check(rep, nrow(sp) == 11, sprintf("%d postseason has all 11 series (has %d)", max_year, nrow(sp)))
    ps_codes <- unique(c(sp$teamIDwinner, sp$teamIDloser))
    ps_fr <- lahman_franchise(ps_codes, rep(max_year, length(ps_codes)))
    rep <- check(rep, all(!is.na(ps_fr)), sprintf("%d postseason team codes all map to franchises (%s)", max_year,
                 paste(ps_codes[is.na(ps_fr)], collapse = ",")))
  } else if (after(max_year, "-10-01", today)) {
    rep <- .add(rep, "warn", sprintf("%d postseason may still be in progress (%d series so far); rerun after the World Series", max_year, nrow(sp)))
  }

  # Awards for the latest season
  aw <- ref_table("AwardsPlayers") %>% filter(yearID == max_year, awardID %in% c("Most Valuable Player", "Cy Young Award"))
  rep <- check(rep, nrow(aw) >= 4, sprintf("%d MVP + Cy Young awards present (%d rows)", max_year, nrow(aw)),
               warn_only = !after(max_year, AWARDS_DONE_MD, today))
  as_rows <- ref_table("AllstarFull") %>% filter(yearID == max_year)
  as_n <- nrow(as_rows)
  rep <- check(rep, as_n >= 50, sprintf("%d All-Star selections present (%d)", max_year, as_n),
               warn_only = !after(max_year, ALLSTAR_DONE_MD, today))
  # An All-Star row without its club would put the marker on every club the player
  # appeared for that season (the plots keep it on the club he represented)
  as_noclub <- if (as_n > 0) sum(is.na(lahman_franchise(as_rows$teamID, as_rows$yearID))) else 0L
  rep <- check(rep, as_noclub == 0, sprintf("every %d All-Star row names the club represented (%d without)", max_year, as_noclub))
  # The corrections of allstar_corrections.csv reached the table the charts read: each
  # added selection is there exactly once, each corrected player sits on the corrected
  # club only (both on the franchise of the file's team code)
  as_fix <- read_allstar_corrections()
  as_all <- ref_table("AllstarFull")
  fix_ok <- vapply(seq_len(nrow(as_fix)), function(i) {
    r <- as_all[as_all$playerID == as_fix$playerID[i] & as_all$yearID == as_fix$yearID[i], , drop = FALSE]
    nrow(r) == 1 && identical(lahman_franchise(r$teamID, r$yearID), lahman_franchise(as_fix$teamID[i], as_fix$yearID[i]))
  }, logical(1))
  rep <- check(rep, all(fix_ok), sprintf("All-Star corrections applied: %d of %d added selections present once, %d of %d clubs corrected (wrong: %s)",
               sum(fix_ok[as_fix$change == "add"]), sum(as_fix$change == "add"),
               sum(fix_ok[as_fix$change == "club"]), sum(as_fix$change == "club"),
               if (all(fix_ok)) "none" else paste(as_fix$name[!fix_ok], as_fix$yearID[!fix_ok], collapse = ", ")))

  # Duplicate rows in the feeds would double-count WAR. Baseball-Reference numbers a
  # player's stints, so a repeated stint is a duplicate. FanGraphs has no stints (the
  # loader numbers the rows itself, so the same test could never fail there): the test
  # is one row per player, season and club on every franchise, and no row repeated
  # outright anywhere.
  if (identical(src, "fg")) {
    per_club <- function(d) d %>% filter(!is.na(franchise_map(team_ID, year_ID))) %>% count(player_ID, year_ID, team_ID) %>% filter(n > 1) %>% nrow()
    repeated <- function(d) sum(duplicated(d %>% select(fg_id, year_ID, fg_team, WAR, G, any_of(c("PA", "GS")))))
    dup_b <- per_club(bat) + repeated(bat); dup_p <- per_club(pit) + repeated(pit)
    rep <- check(rep, dup_b == 0 && dup_p == 0,
                 sprintf("one FanGraphs row per player, season and club on every franchise, none repeated (%d bat, %d pitch)", dup_b, dup_p))
  } else {
    dup_b <- bat %>% count(player_ID, year_ID, team_ID, stint_ID) %>% filter(n > 1) %>% nrow()
    dup_p <- pit %>% count(player_ID, year_ID, team_ID, stint_ID) %>% filter(n > 1) %>% nrow()
    rep <- check(rep, dup_b == 0 && dup_p == 0, sprintf("no duplicate player-season-stint rows (%d bat, %d pitch)", dup_b, dup_p))
  }

  # FanGraphs-specific: season totals are normalized to ~1000 WAR league-wide
  if (identical(src, "fg")) {
    # A season still being played is short of every full-season total, and the two sources
    # are rarely pulled on the same day: it is left to the completeness check below, which
    # only warns until the season is over.
    in_progress <- if (after(max_year, POSTSEASON_END_MD, today)) integer(0) else max_year
    tot <- bind_rows(bat %>% select(year_ID, WAR), pit %>% select(year_ID, WAR)) %>%
      filter(year_ID >= 1998, year_ID <= max_year, !(year_ID %in% c(2020, in_progress))) %>%  # 2020: 60 games
      group_by(year_ID) %>% summarise(WAR = sum(WAR, na.rm = TRUE), .groups = "drop")
    off <- tot %>% filter(WAR < 900 | WAR > 1100)
    rep <- check(rep, nrow(off) == 0, sprintf("FanGraphs season totals within 900-1100 WAR for 1998+ (off: %s)",
                 if (nrow(off)) paste(sprintf("%d=%.0f", off$year_ID, off$WAR), collapse = " ") else "none"))
    # Both sources must agree on which franchise-seasons exist (every season, not only 1901+)
    br_bat <- readr::read_csv(br_feed_path("bat"), show_col_types = FALSE, col_select = c(year_ID, team_ID, PA))
    br_pit <- readr::read_csv(br_feed_path("pitch"), show_col_types = FALSE, col_select = c(year_ID, team_ID, GS))
    on_franchise <- function(d) d %>% mutate(franchise = franchise_map(team_ID, year_ID)) %>% filter(!is.na(franchise))
    br <- bind_rows(br_bat %>% select(year_ID, team_ID), br_pit %>% select(year_ID, team_ID)) %>% on_franchise() %>% distinct(franchise, year_ID)
    fgy <- bind_rows(bat %>% select(year_ID, team_ID), pit %>% select(year_ID, team_ID)) %>% on_franchise() %>% distinct(franchise, year_ID)
    only_br <- anti_join(br, fgy, by = c("franchise", "year_ID")); only_fg <- anti_join(fgy, br, by = c("franchise", "year_ID"))
    rep <- check(rep, nrow(only_br) == 0 && nrow(only_fg) == 0,
                 sprintf("FanGraphs and Baseball-Reference agree on the %d franchise-seasons (BR-only %d, FG-only %d: %s)", nrow(br), nrow(only_br), nrow(only_fg),
                         paste(head(c(sprintf("%s %d", only_br$franchise, only_br$year_ID), sprintf("%s %d", only_fg$franchise, only_fg$year_ID)), 6), collapse = ",")))
    # ...and on how much baseball each franchise-season holds. Plate appearances within 6%
    # (the sources count a few 1890s seasons differently, by up to 4.5%): a second club filed
    # under the same FanGraphs code doubles the total, which is how the 1884-86 St. Louis
    # Maroons were found inside the Cardinals' FanGraphs charts.
    num <- function(x) suppressWarnings(as.numeric(x))
    pa <- inner_join(
      br_bat %>% on_franchise() %>% group_by(franchise, year_ID) %>% summarise(br = sum(num(PA), na.rm = TRUE), .groups = "drop"),
      bat %>% on_franchise() %>% group_by(franchise, year_ID) %>% summarise(fg = sum(num(PA), na.rm = TRUE), .groups = "drop"),
      by = c("franchise", "year_ID")) %>% mutate(ratio = fg / br)
    off_pa <- pa %>% filter(!(year_ID %in% in_progress), is.na(ratio) | abs(ratio - 1) > 0.06)
    rep <- check(rep, nrow(pa) == nrow(br) && nrow(off_pa) == 0,
                 sprintf("FanGraphs and Baseball-Reference plate appearances agree within 6%% for all %d franchise-seasons (off %d: %s)", nrow(pa), nrow(off_pa),
                         paste(head(sprintf("%s %d x%.2f", off_pa$franchise, off_pa$year_ID, off_pa$ratio), 6), collapse = ", ")))
    # The FanGraphs files are pulled by hand (browser session), so nothing refreshes them.
    # A pull made before the season ended shows up as fewer plate appearances or starts than
    # Baseball-Reference has for the latest season: a failure once the season is over, a
    # warning while it is being played (the two pulls are rarely from the same day).
    gs <- inner_join(
      br_pit %>% on_franchise() %>% filter(year_ID == max_year) %>% group_by(franchise) %>% summarise(br = sum(num(GS), na.rm = TRUE), .groups = "drop"),
      pit %>% on_franchise() %>% filter(year_ID == max_year) %>% group_by(franchise) %>% summarise(fg = sum(num(GS), na.rm = TRUE), .groups = "drop"),
      by = "franchise") %>% mutate(ratio = fg / br)
    behind <- bind_rows(pa %>% filter(year_ID == max_year) %>% select(franchise, ratio), gs %>% select(franchise, ratio)) %>%
      filter(is.na(ratio) | abs(ratio - 1) > 0.01)
    rep <- check(rep, nrow(gs) == 30 && nrow(behind) == 0,
                 sprintf("FanGraphs %d is as complete as Baseball-Reference: plate appearances and starts within 1%% for every club (%d off: %s)",
                         max_year, nrow(behind), paste(head(sprintf("%s x%.3f", behind$franchise, behind$ratio), 6), collapse = ", ")),
                 warn_only = !after(max_year, POSTSEASON_END_MD, today))
    files <- list.files(FG_DIR, pattern = "^(bat|pit)_\\d{4}\\.json$")
    yrs <- 1901:max_year
    missing <- c(setdiff(sprintf("bat_%d.json", yrs), files), setdiff(sprintf("pit_%d.json", yrs), files))
    rep <- check(rep, length(missing) == 0, sprintf("FanGraphs files present for every season 1901-%d (missing %d)", max_year, length(missing)))
    # Each file holds as many rows as FanGraphs said the season has (a paged pull cut short does not)
    fc <- war_data$fg_files
    if (!is.null(fc)) {
      short <- fc %>% filter(is.na(total) | rows != total)
      rep <- check(rep, nrow(short) == 0, sprintf("all %d FanGraphs files hold every row FanGraphs reported (%d short: %s)", nrow(fc), nrow(short),
                   paste(head(basename(short$file), 5), collapse = ", ")))
    }
  }

  finish_report(rep, sprintf("data checks (%s)", src), stop_on_failure)
}

# ---- SVG inspection ---------------------------------------------------------------
# svglite writes axis tick labels as <text text-anchor='middle' x= y=>YEAR</text>
# and geom_vline as <line x1=X y1 x2=X y2>. From two tick labels in a panel
# column we recover the year->x mapping and can ask whether a vertical line was
# drawn at a given year. This is an end-to-end check of the rendered image.
svg_text_nodes <- function(svg) {
  m <- gregexpr("<text[^>]*>[^<]*</text>", svg)[[1]]
  nodes <- regmatches(svg, list(m))[[1]]
  tibble::tibble(
    x = as.numeric(sub(".*\\bx='([-0-9.]+)'.*", "\\1", nodes)),
    y = as.numeric(sub(".*\\by='([-0-9.]+)'.*", "\\1", nodes)),
    anchor = ifelse(grepl("text-anchor='middle'", nodes), "middle", ifelse(grepl("text-anchor='end'", nodes), "end", "start")),
    text = sub(".*>([^<]*)</text>$", "\\1", nodes))
}
svg_vlines <- function(svg) {
  m <- gregexpr("<line [^>]*/>", svg)[[1]]
  nodes <- regmatches(svg, list(m))[[1]]
  d <- tibble::tibble(
    x1 = as.numeric(sub(".*x1='([-0-9.]+)'.*", "\\1", nodes)), y1 = as.numeric(sub(".*y1='([-0-9.]+)'.*", "\\1", nodes)),
    x2 = as.numeric(sub(".*x2='([-0-9.]+)'.*", "\\1", nodes)), y2 = as.numeric(sub(".*y2='([-0-9.]+)'.*", "\\1", nodes)),
    dashed = grepl("stroke-dasharray", nodes))
  d %>% filter(abs(x1 - x2) < 0.01, abs(y2 - y1) > 20)
}
# Year ticks grouped into panel columns: for each tick-row y, the k-th smallest x
# of the min-year label and of the max-year label belong to the same column.
svg_year_axes <- function(ticks) {
  yrs <- ticks %>% filter(anchor == "middle", grepl("^[12][0-9]{3}$", text)) %>% mutate(year = as.integer(text))
  if (nrow(yrs) == 0) return(NULL)
  out <- list()
  for (yy in unique(round(yrs$y, 1))) {
    row <- yrs %>% filter(abs(y - yy) < 0.5)
    lo <- row %>% filter(year == min(year)) %>% arrange(x); hi <- row %>% filter(year == max(year)) %>% arrange(x)
    if (nrow(lo) != nrow(hi) || min(row$year) == max(row$year)) next
    for (k in seq_len(nrow(lo))) {
      b <- (hi$x[k] - lo$x[k]) / (hi$year[k] - lo$year[k])
      out[[length(out) + 1]] <- tibble::tibble(tick_y = yy, col = k, x0 = lo$x[k], y0 = lo$year[k], px_per_year = b,
                                               col_xmin = lo$x[k] - 5 * b, col_xmax = hi$x[k] + 40 * b)
    }
  }
  bind_rows(out)
}
# Vertical lines at `year` inside the panel whose strip label is `strip` (or any panel if NULL)
svg_vlines_at_year <- function(svg, year, strip = NULL, tol_px = 1.5) {
  ticks <- svg_text_nodes(svg); axes <- svg_year_axes(ticks); vl <- svg_vlines(svg)
  if (is.null(axes) || nrow(axes) == 0) stop("no year axis ticks found in SVG")
  if (!is.null(strip)) {
    s <- ticks %>% filter(text == strip, anchor == "middle") %>% arrange(desc(y)) %>% slice(1)   # strip label of that facet
    if (nrow(s) == 0) stop("facet strip '", strip, "' not found in SVG")
    ax <- axes %>% filter(tick_y > s$y, col_xmin <= s$x, col_xmax >= s$x) %>% arrange(tick_y) %>% slice(1)
    if (nrow(ax) == 0) stop("no axis found under strip '", strip, "'")
    xt <- ax$x0 + (year - ax$y0) * ax$px_per_year
    vl %>% filter(abs(x1 - xt) <= tol_px, pmin(y1, y2) >= s$y - 5, pmax(y1, y2) <= ax$tick_y)
  } else {
    hits <- lapply(seq_len(nrow(axes)), function(i) {
      xt <- axes$x0[i] + (year - axes$y0[i]) * axes$px_per_year[i]
      vl %>% filter(abs(x1 - xt) <= tol_px, pmax(y1, y2) <= axes$tick_y[i] + 1)
    })
    bind_rows(hits) %>% distinct()
  }
}
svg_caption <- function(svg) { t <- svg_text_nodes(svg); t$text[grepl("^Source: ", t$text)] }

# The hover names' player tags of one chart file (format v1: tag_svg.R), checked from the file
# alone. Returns the problems found (none: character(0)).
#   - the players' table: exactly one, on the line before the closing </svg>, valid JSON, v 1,
#     the chart's own WAR source and name, the five fields, every row with a name, a panel
#     of the table and an id of the form its address needs (PLAYER_ID_RE);
#   - every line element drawn in a panel outside the switchable layers (the player lines:
#     everything there but the panel's grid lines) carries a tag, and so does every text of
#     the labels and names layers; nothing else does (a marker, a connector, a legend key);
#   - every tag is a row of the table, every data-d a row of its `dups`, in the format's form.
# chart: "<folder>/<name>" (the name without .svg), as the page asks for it.
check_player_tags <- function(svg, chart) {
  x <- strsplit(svg, "\n", fixed = TRUE)[[1]]
  problems <- character(0)
  src <- if (grepl("_fg/", chart, fixed = TRUE)) "fg" else "br"
  at <- which(startsWith(x, ENTITY_TABLE_START))
  last <- max(which(x == "</svg>"))
  if (length(at) != 1 || at != last - 1) return(sprintf("%d players' tables, not one just before </svg>", length(at)))
  json <- sub("\\]\\]></script>$", "", substring(x[at], nchar(ENTITY_TABLE_START) + 1))
  J <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(J)) return("the players' table is not valid JSON")
  if (!identical(J$v, 1L)) problems <- c(problems, "table version is not 1")
  if (!identical(J$src, src)) problems <- c(problems, sprintf("table source %s on a %s chart", J$src %||% "none", src))
  if (!identical(J$chart, chart)) problems <- c(problems, sprintf("table names chart %s", J$chart %||% "none"))
  if (!identical(unlist(J$fields), c("id", "name", "panel", "years", "war"))) problems <- c(problems, "table fields")
  rows <- J$e; n_e <- length(rows); n_d <- length(J$dups)
  ids <- vapply(rows, function(r) if (is.null(r[[1]])) NA_character_ else as.character(r[[1]]), "")
  bad_id <- sum(is.na(ids) | !grepl(PLAYER_ID_RE[[src]], ids))
  if (bad_id) problems <- c(problems, sprintf("%d ids not of the %s form (e.g. %s)", bad_id, src, ids[is.na(ids) | !grepl(PLAYER_ID_RE[[src]], ids)][1]))
  bad_row <- sum(vapply(rows, function(r) length(r) != 5 || !nzchar(r[[2]] %||% "") || !is.numeric(r[[3]]) || r[[3]] < 0 ||
                          r[[3]] >= length(J$panels) || !nzchar(r[[4]] %||% "") || !is.numeric(r[[5]]), logical(1)))
  if (bad_row) problems <- c(problems, sprintf("%d table rows malformed", bad_row))
  bad_dup <- sum(vapply(J$dups, function(d) length(d) < 2 || any(unlist(d) < 0 | unlist(d) >= n_e), logical(1)))
  if (bad_dup) problems <- c(problems, sprintf("%d dups rows malformed", bad_dup))
  # which clip groups are panels: the panel-sized clip rectangles (as for n_panels above)
  cm <- regmatches(svg, gregexpr("<clipPath id='[^']+'>\\s*<rect x='[-0-9.]+' y='[-0-9.]+' width='[0-9.]+' height='[0-9.]+' />", svg))[[1]]
  ch <- as.numeric(sub(".* height='([0-9.]+)'.*", "\\1", cm)); cw <- as.numeric(sub(".* width='([0-9.]+)'.*", "\\1", cm))
  panel_clips <- sub("^<clipPath id='([^']+)'>.*$", "\\1", cm)[ch > 100 & ch < 400 & cw > 100]
  in_panel <- FALSE; in_layer <- NA_character_; depth <- 0L; panel_depth <- NA_integer_; layer_depth <- NA_integer_
  untagged <- 0L; stray <- 0L; out_of_range <- 0L; malformed <- 0L; tagged <- 0L
  for (s in x[-at]) {
    if (startsWith(s, "<g")) {
      depth <- depth + 1L
      cp <- regmatches(s, regexec("^<g clip-path='url\\(#([^)]+)\\)'>$", s))[[1]]
      if (length(cp) == 2 && cp[2] %in% panel_clips) { in_panel <- TRUE; panel_depth <- depth }
      ly <- regmatches(s, regexec("^<g class='lyr-([a-z]+)'>$", s))[[1]]
      if (length(ly) == 2) { in_layer <- ly[2]; layer_depth <- depth }
      next
    }
    if (s == "</g>") {
      if (!is.na(layer_depth) && depth == layer_depth) { in_layer <- NA_character_; layer_depth <- NA_integer_ }
      if (!is.na(panel_depth) && depth == panel_depth) { in_panel <- FALSE; panel_depth <- NA_integer_ }
      depth <- depth - 1L; next
    }
    has_tag <- grepl("data-[ed]=", s, fixed = FALSE)
    tag <- regmatches(s, regexec(paste0("^<[a-z]+", PLAYER_TAG_RE, " "), s))[[1]]
    if (has_tag && length(tag) == 0) { malformed <- malformed + 1L; next }
    is_line <- grepl("^<(polyline|line)[ >]", s)
    must <- in_panel && ((is.na(in_layer) && is_line && !grepl("stroke: #EBEBEB;", s, fixed = TRUE)) ||
                         (!is.na(in_layer) && in_layer %in% c("labels", "names") && startsWith(s, "<text")))
    may <- must || (in_panel && !is.na(in_layer) && in_layer %in% c("labels", "names") && grepl("^<(polygon|path|rect)[ >]", s))
    if (must && !has_tag) untagged <- untagged + 1L
    if (has_tag && !may) stray <- stray + 1L
    if (has_tag) {
      tagged <- tagged + 1L
      e <- as.integer(sub(".* data-e='([0-9]+)'.*", "\\1", s))
      d <- if (grepl(" data-d='", s, fixed = TRUE)) as.integer(sub(".* data-d='([0-9]+)'.*", "\\1", s)) else NA_integer_
      if (e >= n_e || (!is.na(d) && (d >= n_d || !e %in% unlist(J$dups[[d + 1L]])))) out_of_range <- out_of_range + 1L
    }
  }
  if (untagged) problems <- c(problems, sprintf("%d player lines, labels or names untagged", untagged))
  if (stray) problems <- c(problems, sprintf("%d tags on elements that are not a player's", stray))
  if (malformed) problems <- c(problems, sprintf("%d tags not in the format's form", malformed))
  if (out_of_range) problems <- c(problems, sprintf("%d tags that are no row of the table", out_of_range))
  if (tagged == 0) problems <- c(problems, "no element tagged")
  problems
}

# ---- Output checks -----------------------------------------------------------------
# `root` is the folder holding plots*/, data*/, team_breakdowns*/ and build/ (build.sh's stage).
# `html_dir` is the built site (site/dist after `npm run build` in site/): the pages
# and the zoom library are read there. Needs the data loaded (for the facts the images must
# reflect); loads it if not.
# `sources`: the WAR sources this build rendered (none: a build of the Bottom 5 charts alone).
# `bottom5`: TRUE if it rendered the Bottom 5 charts (root/bottom5_charts; their own check is
# bottom5/check_bottom5.R, here only their page is held against them).
validate_outputs <- function(root = "build/stage", sources = WAR_SOURCES, stop_on_failure = TRUE, today = Sys.Date(),
                             html_dir = "site/dist", bottom5 = FALSE) {
  rep <- new_report()
  if (is.null(REF_TABLES)) invisible(load_war_data(source = "br"))
  max_year <- max(ref_table("Appearances")$yearID)

  # Facts the postseason plots must show for the latest season, computed directly
  # from the SeriesPost table (not through get_postseason_data()).
  sp <- ref_table("SeriesPost") %>% filter(yearID == max_year) %>%
    mutate(fr_w = lahman_franchise(teamIDwinner, yearID), fr_l = lahman_franchise(teamIDloser, yearID))
  ws_winner <- sp %>% filter(round == "WS") %>% pull(fr_w)
  series_winners <- unique(na.omit(sp$fr_w))
  ps_teams <- unique(na.omit(c(sp$fr_w, sp$fr_l)))
  postseason_final <- after(max_year, POSTSEASON_END_MD, today) || length(ws_winner) == 1

  for (src in sources) {
    label <- if (src == "fg") "FanGraphs" else "Baseball Reference"
    dirs <- output_dirs(src, root)
    exp <- expected_files(src, root, PLOT_EXT)

    # 1. Every expected file exists with a sane size; no unexpected files
    missing <- exp[!file.exists(exp)]
    rep <- check(rep, length(missing) == 0, sprintf("[%s] all %d expected files exist (missing %d: %s)", src, length(exp),
                 length(missing), paste(head(basename(missing), 5), collapse = ", ")))
    present <- exp[file.exists(exp)]
    sizes <- file.info(present)$size
    small <- present[(grepl("\\.svg$", present) & sizes < 20000) | (grepl("\\.png$", present) & sizes < 10000) | (grepl("\\.csv$", present) & sizes < 500)]
    rep <- check(rep, length(small) == 0, sprintf("[%s] no suspiciously small outputs (%d)", src, length(small)))
    on_disk <- unlist(lapply(unlist(dirs), list.files, full.names = TRUE))
    orphans <- setdiff(normalizePath(on_disk, mustWork = FALSE), normalizePath(exp, mustWork = FALSE))
    rep <- check(rep, length(orphans) == 0, sprintf("[%s] no stale files in output dirs (%d: %s)", src, length(orphans),
                 paste(head(basename(orphans), 5), collapse = ", ")))

    # 2. Manifests: both runs completed, from the same data season, no failed jobs
    for (kind in c("grid", "breakdowns")) {
      mp <- manifest_path(kind, src, root)
      if (!file.exists(mp)) { rep <- .add(rep, "fail", sprintf("[%s] manifest missing: %s", src, mp)); next }
      m <- jsonlite::fromJSON(mp, simplifyVector = FALSE)
      rep <- check(rep, identical(m$source, src) && m$n_failed == 0, sprintf("[%s/%s] manifest: source %s, %d failed jobs", src, kind, m$source, m$n_failed))
      rep <- check(rep, m$data_max_year == max_year, sprintf("[%s/%s] rendered from %d data (now %d)", src, kind, m$data_max_year, max_year))
      rep <- check(rep, all(unlist(m$ref_max_years[c("Appearances", "Fielding", "Pitching")]) == max_year),
                   sprintf("[%s/%s] workers held reference tables through %d", src, kind, max_year))
      caps <- unique(unlist(lapply(m$plots, function(p) p$caption)))
      rep <- check(rep, length(caps) >= 1 && all(grepl(label, caps, fixed = TRUE)), sprintf("[%s/%s] plot captions credit %s", src, kind, label))
      if (postseason_final) {
        # every chart SVG carries the postseason layer. grid: it spans all clubs; breakdowns: only
        # the clubs that won a series that October have a line for it (a club that lost its first
        # series draws no line under the postseason rule)
        ps_plots <- Filter(function(p) isTRUE(p$ok) && !grepl("\\.(png|csv)$", p$id) &&
                             (kind == "grid" || sub("_.*", "", p$id) %in% series_winners), m$plots)
        n_ok <- sum(vapply(ps_plots, function(p) !is.null(p$postseason_max_year) && p$postseason_max_year == max_year, logical(1)))
        rep <- check(rep, length(ps_plots) > 0 && n_ok == length(ps_plots),
                     sprintf("[%s/%s] %d of %d postseason overlays include %d (per manifest)", src, kind, n_ok, length(ps_plots), max_year))
      }
      # the hover names: every chart of the site tagged, its ids complete, and every tooltip
      # total the end of the player's drawn line, or explained by the one-season stays the
      # team charts do not draw (tag_svg.R)
      charts <- Filter(function(p) isTRUE(p$ok) && grepl("\\.svg$", p$file), m$plots)
      untagged_charts <- vapply(Filter(function(p) is.null(p$tag_entities), charts), function(p) p$id, "")
      rep <- check(rep, isTRUE(m$player_tags) && length(untagged_charts) == 0,
                   sprintf("[%s/%s] every chart carries the hover names' player tags (%d untagged: %s)", src, kind, length(untagged_charts), paste(head(untagged_charts, 5), collapse = ", ")))
      tag_n <- function(field) sum(vapply(charts, function(p) as.numeric(p[[field]] %||% 0), 0))
      rep <- check(rep, tag_n("tag_ids_missing") == 0 && tag_n("tag_ids_malformed") == 0,
                   sprintf("[%s/%s] every tagged player has a well-formed %s id (%d missing, %d malformed)", src, kind, label, tag_n("tag_ids_missing"), tag_n("tag_ids_malformed")))
      rep <- check(rep, tag_n("tag_war_unexplained") == 0,
                   sprintf("[%s/%s] every tooltip's total WAR is the end of the player's drawn line, or that plus one-season stays not drawn (%d of %d differ for no known reason; %d one-season stays)",
                           src, kind, tag_n("tag_war_unexplained"), tag_n("tag_war_checked"), tag_n("tag_war_one_season_stays")))
      ids <- vapply(m$plots, function(p) p$id, character(1))
      exp_ids <- vapply(all_jobs(kind, src, root, PLOT_EXT), function(j) j$id, character(1))
      rep <- check(rep, setequal(ids, exp_ids), sprintf("[%s/%s] manifest lists exactly the expected %d jobs", src, kind, length(exp_ids)))
    }

    # 3. Every rendered SVG: complete file, right caption, both overlay legends, and the
    #    switchable layers the pages show and hide (see SWITCHABLE LAYERS), each holding
    #    exactly as many elements as the plot drew in it (per the manifest)
    svgs <- present[grepl("\\.svg$", present)]
    # (the manifest names each file under the root it was rendered into, build/stage; the
    # same file is looked up here under whichever root is being checked, by folder/name)
    in_root <- function(f) file.path(basename(dirname(f)), basename(f))
    layers_of <- list(); name_problems <- list(); label_problems <- list()
    for (kind in c("grid", "breakdowns")) {
      mp <- manifest_path(kind, src, root)
      if (file.exists(mp)) for (p in jsonlite::fromJSON(mp, simplifyVector = FALSE)$plots) {
        if (!is.null(p$layers)) layers_of[[in_root(p$file)]] <- p$layers
        if (!is.null(p$gold_under_labels)) label_problems[[paste(kind, p$id)]] <- c(gold = p$gold_under_labels, dots = p$dots_under_labels,
          found = p$markers_found, drew = p$layers$awards %||% NA, moved = p$labels_moved %||% 0L, on_gap = p$labels_on_gap_lines %||% 0L,
          on_labels = p$labels_on_labels %||% NA, hidden = p$labels_hidden %||% NA)
        if (kind == "breakdowns" && !is.null(p$names_cut)) name_problems[[p$id]] <- c(cut = p$names_cut, on_labels = p$names_on_labels,
          on_connectors = p$names_on_connectors %||% 0L, off_line = p$names_off_line %||% 0L)
      }
    }
    # what a layer's groups count (the number the manifest holds) and what they may contain at all
    # (the postseason layer also holds the one title asterisk, asterisk_layer(): a text that is
    # exactly "*"; it is not counted, the count is of the lines)
    layer_elements <- c(awards = "<circle |<polygon ", postseason = "<line ", names = "<text ", labels = "<text ")
    layer_allowed  <- c(awards = "^<(circle|polygon) ", postseason = "^<line |^<text [^>]*>\\*</text>$", names = "^<(polygon|text) ", labels = "^<(line|polygon|text) ")
    scan_one <- function(f) {
      svg <- readChar(f, file.info(f)$size, useBytes = TRUE)
      problems <- character(0)
      if (!grepl("</svg>\\s*$", svg)) problems <- c(problems, "truncated")
      # every group that opens is closed again, in order (a lost </g> would leave the file unreadable)
      g_tags <- regmatches(svg, gregexpr("<g[ >]|</g>", svg))[[1]]
      depth <- cumsum(ifelse(g_tags == "</g>", -1L, 1L))
      if (length(depth) == 0 || any(depth < 0) || depth[length(depth)] != 0) problems <- c(problems, "unbalanced groups")
      # panels: the clip rectangles that are panel-sized (not the page, not a strip)
      cm <- regmatches(svg, gregexpr("<clipPath id='[^']+'>\\s*<rect x='[-0-9.]+' y='[-0-9.]+' width='[0-9.]+' height='[0-9.]+' />", svg))[[1]]
      ch <- as.numeric(sub(".* height='([0-9.]+)'.*", "\\1", cm)); cw <- as.numeric(sub(".* width='([0-9.]+)'.*", "\\1", cm))
      n_panels <- length(unique(cm[ch > 100 & ch < 400 & cw > 100]))
      if (!grepl(paste0(">Source: ", label, " WAR"), svg, fixed = TRUE)) problems <- c(problems, "caption")
      if (!grepl(">Postseason<", svg, fixed = TRUE)) problems <- c(problems, "no postseason legend")
      if (!grepl(">Awards<", svg, fixed = TRUE)) problems <- c(problems, "no awards legend")
      # each legend is a group of its own, so that a page can hide it with its layer and close
      # the gap: once each, the title inside it, and the distance to the next legend to its right
      for (lg in c("awards", "postseason")) {
        tag <- regmatches(svg, gregexpr(sprintf("<g class='lgd lgd-%s' data-x='[0-9.]+' data-w='[0-9.]+'>\n<text [^>]*>%s</text>", lg, c(awards = "Awards", postseason = "Postseason")[[lg]]), svg))[[1]]
        if (length(tag) != 1) problems <- c(problems, sprintf("%d %s legend groups", length(tag), lg))
      }
      # a team chart's legend has two rows: the line legend is a group of its own in row 1, with
      # its three keys in this order; the other legends (no data-row) stand in the row below
      if (grepl("team_breakdowns", f, fixed = TRUE)) {
        line_legend <- regmatches(svg, regexpr("<g class='lgd lgd-lines' data-x='[0-9.]+' data-w='0.00' data-row='1'>\n(<line [^>]*/>\n){3}(<text [^>]*>[^<]*</text>\n){3}</g>", svg))
        if (length(line_legend) != 1 || lengths(regmatches(svg, gregexpr("lgd-lines", svg, fixed = TRUE))) != 1) {
          problems <- c(problems, "no line legend group (lgd-lines) with three keys, or more than one")
        } else if (!identical(sub("<text [^>]*>([^<]*)</text>", "\\1", regmatches(line_legend, gregexpr("<text [^>]*>[^<]*</text>", line_legend))[[1]]),
                              c("Top 5 (Team WAR)", "Best in Gap Years (2+ yr)", "Other players (2+ years or 2+ WAR in one year)"))) {
          problems <- c(problems, "line legend keys are not Top 5, Best in Gap Years, Other players in this order")
        }
      } else if (grepl("lgd-lines", svg, fixed = TRUE)) problems <- c(problems, "a grid chart has a line legend group")
      lg_x <- as.numeric(sub(".*data-x='([0-9.]+)'.*", "\\1", regmatches(svg, gregexpr("<g class='lgd lgd-[a-z]+' data-x='[0-9.]+' data-w='[0-9.]+'>", svg))[[1]]))
      lg_w <- as.numeric(sub(".*data-w='([0-9.]+)'.*", "\\1", regmatches(svg, gregexpr("<g class='lgd lgd-[a-z]+' data-x='[0-9.]+' data-w='[0-9.]+'>", svg))[[1]]))
      if (length(lg_x) >= 2) {
        o <- order(lg_x); gaps <- diff(lg_x[o])
        if (any(abs(lg_w[o][-length(o)] - gaps) > 0.011) || lg_w[o][length(o)] != 0) problems <- c(problems, "legend groups do not carry the distance to the next legend")
      }
      # a z-score team chart's widths are on the site's one scale (team_position_breakdown.R,
      # THE WIDTH SCALE OF THE Z-SCORE CHARTS): its width legend holds the same five keys on
      # every chart, each as wide as the scale makes that z. A chart drawn on a scale of its
      # own (as every chart was until December 7, 2026) shows other widths, or fewer keys.
      if (grepl("^team_breakdowns", basename(dirname(f))) && grepl("_zscore(_current)?\\.svg$", f)) {
        wl <- regmatches(svg, regexpr("<g class='lgd lgd-width'[^>]*>\n<text [^>]*>[^<]*</text>\n(<line [^>]*/>\n)+(<text [^>]*>[^<]*</text>\n)+</g>", svg))
        if (!exists("Z_WIDTH_LIMITS")) problems <- c(problems, "the site's width scale is not loaded (team_position_breakdown.R)")
        else if (length(wl) != 1) problems <- c(problems, "no width legend group (lgd-width), or more than one")
        else {
          key_w <- as.numeric(sub(".*stroke-width: ([0-9.]+);.*", "\\1", regmatches(wl, gregexpr("<line [^>]*/>", wl))[[1]]))
          key_l <- sub("<text [^>]*>([^<]*)</text>", "\\1", regmatches(wl, gregexpr("<text [^>]*>[^<]*</text>", wl))[[1]])[-1]
          want_w <- (Z_WIDTH_RANGE[1] + (Z_WIDTH_BREAKS - Z_WIDTH_LIMITS[1]) / diff(Z_WIDTH_LIMITS) * diff(Z_WIDTH_RANGE)) * 72.27 / 25.4 * 0.75
          if (!identical(key_l, Z_WIDTH_LABELS) || length(key_w) != length(want_w) || any(abs(key_w - want_w) > 0.006))
            problems <- c(problems, sprintf("width legend is not the site's one scale (keys %s at %s)", paste(key_l, collapse = " "), paste(key_w, collapse = " ")))
          # and no top player's season is drawn wider or thinner than the scale's two ends
          seg_w <- as.numeric(sub(".*stroke-width: ([0-9.]+); stroke: #.*", "\\1", regmatches(svg, gregexpr("<line [^>]*style='stroke-width: [0-9.]+; stroke: #[0-9A-Fa-f]{6};' />", svg))[[1]]))
          if (length(seg_w) == 0 || any(seg_w < min(want_w) - 0.006 | seg_w > max(want_w) + 0.006)) problems <- c(problems, "a season is drawn outside the site's width scale, or no season is found")
        }
      }
      # a "current club only" chart starts with the club's first season in its city: the
      # subtitle names that season, and no other team chart of the club does
      if (grepl("^team_breakdowns", basename(dirname(f)))) {
        tc <- sub("_.*", "", basename(f)); current <- grepl("_current\\.svg$", f)
        if (current && !tc %in% names(CURRENT_CLUB_SINCE)) problems <- c(problems, "a current-club chart of a club that has none")
        else if (tc %in% names(CURRENT_CLUB_SINCE) && current != grepl(sprintf("(%d-Present)", CURRENT_CLUB_SINCE[[tc]]), svg, fixed = TRUE))
          problems <- c(problems, sprintf("%s (%d-Present) in the subtitle", if (current) "a current-club chart without" else "a whole-history chart with", CURRENT_CLUB_SINCE[[tc]]))
      }
      if (grepl("#FE01[A-D][01]", svg)) problems <- c(problems, "layer marks left in the file")
      if (grepl("#FE02[0-9][01]", svg)) problems <- c(problems, "player-line marks left in the file")
      # the hover names' player tags (tag_svg.R): every player line, label and name tagged,
      # every tag resolving, the players' table well formed with well-formed ids
      tag_problems <- check_player_tags(svg, sub("\\.svg$", "", in_root(f)))
      if (length(tag_problems)) problems <- c(problems, paste("player tags:", paste(tag_problems, collapse = "; ")))
      drew <- layers_of[[in_root(f)]]
      for (ly in CHART_LAYERS[[if (grepl("^plots", basename(dirname(f)))) "grid" else "breakdown"]]) {
        blocks <- regmatches(svg, gregexpr(sprintf("(?s)<g class='lyr-%s'>.*?</g>", ly), svg, perl = TRUE))[[1]]
        n <- sum(lengths(regmatches(blocks, gregexpr(layer_elements[[ly]], blocks))))
        # everything inside the groups, line by line, must be a kind of element that layer draws:
        # a group that had swallowed part of another layer would take it along when switched off
        inner <- unlist(strsplit(blocks, "\n", fixed = TRUE)); inner <- inner[!grepl("^<g class='lyr-|^</g>$", inner) & nzchar(inner)]
        if (length(blocks) == 0) problems <- c(problems, sprintf("no %s layer", ly))
        else if (length(blocks) != n_panels) problems <- c(problems, sprintf("%d %s groups for %d panels", length(blocks), ly, n_panels))
        else if (any(!grepl(layer_allowed[[ly]], inner))) problems <- c(problems, sprintf("%s layer holds something else: %s", ly, substr(inner[!grepl(layer_allowed[[ly]], inner)][1], 1, 40)))
        else if (is.null(drew[[ly]])) problems <- c(problems, sprintf("no %s count in the manifest", ly))
        else if (n != drew[[ly]]) problems <- c(problems, sprintf("%s layer holds %d elements, the plot drew %d", ly, n, drew[[ly]]))
      }
      if (grepl("^plots", basename(dirname(f)))) {
        # facet strips: bold, 14 px, team-coloured, the club's nickname (whatever font the device
        # used): each of the 30 once; and the six division tags, each once
        strips <- regmatches(svg, gregexpr("font-size: 14\\.00px; font-weight: bold;fill: #[0-9A-Fa-f]{6}; font-family: [^;']+;' textLength='[0-9.]+px' lengthAdjust='spacingAndGlyphs'>[^<]*</text>", svg, perl = TRUE))[[1]]
        if (!identical(sort(sub(".*>([^<]*)</text>$", "\\1", strips)), sort(unname(TEAM_NICKNAMES)))) problems <- c(problems, "not 30 facets")
        tags <- regmatches(svg, gregexpr(sprintf("font-size: %.2fpx; font-weight: bold;fill: %s; font-family: [^;']+;' textLength='[0-9.]+px' lengthAdjust='spacingAndGlyphs'>[^<]*</text>", DIVISION_TAG_SIZE, DIVISION_TAG_COLOUR), svg, perl = TRUE))[[1]]
        if (!identical(sort(sub(".*>([^<]*)</text>$", "\\1", tags)), sort(unique(unname(DIVISION_TAGS))))) problems <- c(problems, "not the six division tags")
      }
      if (length(problems)) sprintf("%s (%s)", basename(f), paste(problems, collapse = ", ")) else NULL
    }
    bad <- unlist(parallel::mclapply(svgs, scan_one, mc.cores = max(1, parallel::detectCores() - 2)))
    rep <- check(rep, length(bad) == 0, sprintf("[%s] %d SVGs complete and balanced, with %s captions, both legends, their switchable layers and every player line, label and name tagged for the hover names (%d bad: %s)",
                 src, length(svgs), label, length(bad), paste(head(bad, 4), collapse = "; ")))
    # labels, as counted in every finished chart by render.R (count_chart_problems()). The
    # count is only worth something if the markers it looked at are the chart's markers, so
    # that is checked. The award markers still under a label are then reported: a label is
    # moved off a marker only where it has a clean place to go (label_repair.R).
    if (length(label_problems) > 0) {
      lp <- do.call(rbind, label_problems)
      blind <- rownames(lp)[is.na(lp[, "drew"]) | lp[, "found"] != lp[, "drew"]]
      rep <- check(rep, length(blind) == 0, sprintf("[%s] the award markers found in each of %d finished charts are as many as the chart drew (%d charts differ: %s)",
                   src, nrow(lp), length(blind), paste(head(blind, 5), collapse = ", ")))
      rep <- .add(rep, "ok", sprintf("[%s] %d labels were moved; of %d award markers, %d MVP or Cy Young markers and %d All-Star dots are still under a label",
                                     src, sum(lp[, "moved"]), sum(lp[, "found"]), sum(lp[, "gold"]), sum(lp[, "dots"])))
      # labels that overlap each other: counted (one of each pair is moved where it has a clean place to go)
      rep <- check(rep, !anyNA(lp[, c("on_labels", "hidden")]), sprintf("[%s] the manifest counts the labels that overlap each other", src))
      rep <- .add(rep, "ok", sprintf("[%s] %d pairs of labels still overlap each other, on %d charts; in %d of them part of a name is hidden", src,
                                     sum(lp[, "on_labels"], na.rm = TRUE), sum(lp[, "on_labels"] > 0, na.rm = TRUE), sum(lp[, "hidden"], na.rm = TRUE)))
      # labels lying on a gap-year line (team breakdowns): counted. A label that moves never ends up on one;
      # the ones counted here are where ggrepel put them, on a line it knows nothing about.
      rep <- .add(rep, "ok", sprintf("[%s] %d labels lie on a gap-year line, on %d charts", src, sum(lp[, "on_gap"]), sum(lp[, "on_gap"] > 0)))
    } else rep <- .add(rep, "fail", sprintf("[%s] the manifest holds no marker-under-label counts", src))
    # gap-year names, as counted in the finished team charts by render.R: none may be cut off by
    # its panel; one that still touches a label or that a connector crosses is a warning; the
    # ones that do not stand beside their own line are counted
    if (length(name_problems) > 0) {
      np <- do.call(rbind, name_problems)
      cut <- rownames(np)[np[, "cut"] > 0]; on <- rownames(np)[np[, "on_labels"] > 0]
      rep <- check(rep, length(cut) == 0, sprintf("[%s] no gap-year name is cut off by its panel (%d charts: %s)", src, length(cut), paste(head(cut, 5), collapse = ", ")))
      rep <- check(rep, length(on) == 0, sprintf("[%s] no gap-year name touches a top player's label (%d names on %d charts: %s)", src,
                   sum(np[, "on_labels"]), length(on), paste(head(on, 6), collapse = ", ")), warn_only = TRUE)
      conn <- rownames(np)[np[, "on_connectors"] > 0]; off <- rownames(np)[np[, "off_line"] > 0]
      rep <- check(rep, length(conn) == 0, sprintf("[%s] no gap-year name is crossed by a label's connector (%d names on %d charts: %s)", src,
                   sum(np[, "on_connectors"]), length(conn), paste(head(conn, 6), collapse = ", ")), warn_only = TRUE)
      # a name that starts above a label, away from its line, because that label had no clean place to go: counted, not refused
      rep <- .add(rep, "ok", sprintf("[%s] %d gap-year names on %d charts do not stand beside their own line (a label is in the way and has no clean place to move to)",
                                     src, sum(np[, "off_line"]), length(off)))
    } else rep <- .add(rep, "fail", sprintf("[%s] the manifest holds no gap-year name counts", src))
    if (postseason_final && length(ws_winner) == 1) {
      # World Series winner: solid vertical line at max_year in its breakdown and in the all_1901 grid facet
      f <- file.path(dirs$breakdowns, sprintf("%s_linear_const.%s", ws_winner, PLOT_EXT))
      if (file.exists(f)) {
        svg <- readChar(f, file.info(f)$size, useBytes = TRUE)
        hits <- tryCatch(svg_vlines_at_year(svg, max_year), error = function(e) { rep <<- .add(rep, "fail", paste("svg parse:", conditionMessage(e))); NULL })
        rep <- check(rep, !is.null(hits) && nrow(hits) >= 1 && any(!hits$dashed),
                     sprintf("[%s] %s breakdown shows a solid %d World Series line (%d vlines found)", src, ws_winner, max_year, if (is.null(hits)) 0 else nrow(hits)))
        ws_key <- POSTSEASON_LABELS[["World Series"]]   # the legend's words for it (since December 2026 "WS Champs")
        rep <- check(rep, grepl(ws_key, svg, fixed = TRUE), sprintf("[%s] %s breakdown legend lists %s", src, ws_winner, ws_key))
      }
      g <- file.path(dirs$plots, sprintf("all_1901.%s", PLOT_EXT))
      if (file.exists(g)) {
        svg <- readChar(g, file.info(g)$size, useBytes = TRUE)
        hits <- tryCatch(svg_vlines_at_year(svg, max_year, strip = TEAM_NICKNAMES[[ws_winner]]), error = function(e) { rep <<- .add(rep, "fail", paste("svg parse:", conditionMessage(e))); NULL })
        rep <- check(rep, !is.null(hits) && nrow(hits) >= 1 && any(!hits$dashed),
                     sprintf("[%s] all_1901 facet %s shows a solid %d line", src, ws_winner, max_year))
        # every franchise that won a series this postseason has a line in its facet
        miss <- character(0)
        for (fc in series_winners) {
          h <- tryCatch(svg_vlines_at_year(svg, max_year, strip = TEAM_NICKNAMES[[fc]]), error = function(e) NULL)
          if (is.null(h) || nrow(h) == 0) miss <- c(miss, fc)
        }
        rep <- check(rep, length(miss) == 0, sprintf("[%s] all_1901 marks %d for every series winner (missing: %s)", src, max_year,
                     if (length(miss)) paste(miss, collapse = ",") else "none"))
      }
    }

    # 4. CSVs: 30 franchises, 5 (or more on ties) players each, no NA totals
    for (csv in exp[grepl("\\.csv$", exp)]) {
      if (!file.exists(csv)) next
      d <- suppressMessages(readr::read_csv(csv, show_col_types = FALSE))
      n_fr <- length(unique(d$franchise))
      ok <- n_fr == 30 && all(!is.na(d$total_WAR)) && all(table(d$franchise) >= 5)
      if (!ok) rep <- .add(rep, "fail", sprintf("[%s] %s: %d franchises, min %d players, %d NA", src, basename(csv), n_fr, min(table(d$franchise)), sum(is.na(d$total_WAR))))
    }
    rep <- .add(rep, "ok", sprintf("[%s] CSV tables checked", src))
  }

  # 5. HTML contract: every filename the pages can build is rendered
  rep <- validate_html_contract(root, rep, html_dir, sources, bottom5)
  finish_report(rep, "output checks", stop_on_failure)
}

# The pages construct filenames from their <select> values; make sure each one exists.
# The pages are read as built (Astro writes them into site/dist), not from their sources.
# Files are looked for only of what this build rendered (`sources`, `bottom5`): the charts of
# another family are not in the stage. What the pages themselves say is checked on every build.
validate_html_contract <- function(root = "build/stage", rep = new_report(), html_dir = "site/dist",
                                   sources = WAR_SOURCES, bottom5 = FALSE) {
  opt_values <- function(html, select_id) {
    block <- regmatches(html, regexpr(sprintf("(?s)<select id=\"%s\">.*?</select>", select_id), html, perl = TRUE))
    if (length(block) == 0) stop("no <select id=\"", select_id, "\"> in page")
    m <- gregexpr("<option value=\"([^\"]*)\"", block, perl = TRUE)
    sub("<option value=\"([^\"]*)\"", "\\1", regmatches(block, m)[[1]])
  }
  ex <- readChar(file.path(html_dir, "war_explorer.html"), 1e7, useBytes = TRUE)
  tb <- readChar(file.path(html_dir, "team_breakdown.html"), 1e7, useBytes = TRUE)
  want <- character(0)
  rendered <- function(v) intersect(v, sources)
  for (src in rendered(opt_values(ex, "war-source"))) for (pos in opt_values(ex, "position")) for (era in opt_values(ex, "era"))
    want <- c(want, file.path(output_dirs(src, root)$plots, sprintf("%s_%s.%s", pos, era, PLOT_EXT)))
  for (src in rendered(opt_values(tb, "war-source"))) for (tm in opt_values(tb, "team")) for (sc in opt_values(tb, "scale")) for (w in opt_values(tb, "line-width"))
    want <- c(want, file.path(output_dirs(src, root)$breakdowns, sprintf("%s_%s_%s.%s", tm, sc, w, PLOT_EXT)))
  # the team page's "<City> era only" switch: its table of clubs and first seasons is the
  # pipeline's (CURRENT_CLUB_SINCE), and the charts it asks for are rendered
  era <- regmatches(tb, gregexpr("[A-Z]{3}: \\{ city: '[^']+', since: [0-9]{4} \\}", tb))[[1]]
  page_since <- setNames(as.numeric(sub(".*since: ([0-9]{4}).*", "\\1", era)), substr(era, 1, 3))
  rep <- check(rep, length(era) == length(CURRENT_CLUB_SINCE) && identical(page_since[names(CURRENT_CLUB_SINCE)], CURRENT_CLUB_SINCE),
               sprintf("team_breakdown.html's current-club switch names the pipeline's %d clubs and first seasons (page: %s)", length(CURRENT_CLUB_SINCE),
                       paste(sprintf("%s %d", names(page_since), page_since), collapse = ", ")))
  for (src in rendered(opt_values(tb, "war-source"))) for (tm in names(page_since)) for (sc in opt_values(tb, "scale")) for (w in opt_values(tb, "line-width"))
    want <- c(want, file.path(output_dirs(src, root)$breakdowns, sprintf("%s_%s_%s_current.%s", tm, sc, w, PLOT_EXT)))
  missing <- want[!file.exists(want)]
  # (both sources: 442 files; one of them: 221; none, a build of the Bottom 5 charts alone: nothing to look for)
  if (length(sources) > 0) rep <- check(rep, length(want) > 150 * length(sources) && length(missing) == 0,
        sprintf("HTML controls reference %d files, all rendered (missing %d: %s)", length(want), length(missing), paste(head(basename(missing), 5), collapse = ", ")))
  # ---- the Bottom 5 page (bottom5.html; its charts are bottom5/render_bottom5.R's) ----
  b5 <- readChar(file.path(html_dir, "bottom5.html"), 1e7, useBytes = TRUE)
  era5 <- regmatches(b5, gregexpr("[A-Z]{3}: \\{ city: '[^']+', since: [0-9]{4} \\}", b5))[[1]]
  since5 <- setNames(as.numeric(sub(".*since: ([0-9]{4}).*", "\\1", era5)), substr(era5, 1, 3))
  rep <- check(rep, length(era5) == length(CURRENT_CLUB_SINCE) && identical(since5[names(CURRENT_CLUB_SINCE)], CURRENT_CLUB_SINCE),
               sprintf("bottom5.html's current-club switch names the pipeline's %d clubs and first seasons (page: %s)", length(CURRENT_CLUB_SINCE),
                       paste(sprintf("%s %d", names(since5), since5), collapse = ", ")))
  rep <- check(rep, setequal(opt_values(b5, "team"), names(TEAMS)), "bottom5.html's team menu is the pipeline's 30 clubs")
  if (bottom5) {
    # the charts the page can ask for are exactly the charts rendered
    want5 <- c(paste0(opt_values(b5, "team"), ".", PLOT_EXT), paste0(names(since5), "_current.", PLOT_EXT))
    have5 <- list.files(file.path(root, "bottom5_charts"), pattern = paste0("\\.", PLOT_EXT, "$"))
    rep <- check(rep, length(want5) == 36 && setequal(want5, have5),
                 sprintf("bottom5.html's controls reference %d charts, exactly the %d rendered in bottom5_charts/ (missing: %s; not asked for: %s)", length(want5), length(have5),
                         paste(head(setdiff(want5, have5), 5), collapse = ", "), paste(head(setdiff(have5, want5), 5), collapse = ", ")))
    rep <- check(rep, file.exists(file.path(root, "bottom5_charts", "SEA.png")), "the landing card's picture bottom5_charts/SEA.png is rendered")
  }
  # ...and the pages themselves: they build the file names the renderer writes, and have a
  # CSS rule for every layer their charts carry (a misspelt class would switch nothing)
  page_ok <- function(html, template, layers) {
    grepl(template, html, fixed = TRUE) &&
      all(vapply(layers, function(ly) grepl(sprintf(".hide-%s .lyr-%s", ly, ly), html, fixed = TRUE) &&
                                       grepl(sprintf("'hide-%s'", ly), html, fixed = TRUE), logical(1))) &&
      # ...and hides the legend of each overlay it can switch off, and closes the gap
      all(vapply(intersect(layers, c("awards", "postseason")), function(ly) grepl(sprintf(".hide-%s .lgd-%s", ly, ly), html, fixed = TRUE) &&
                                       grepl(sprintf("'lgd-%s'", ly), html, fixed = TRUE), logical(1))) &&
      grepl("function layoutLegends()", html, fixed = TRUE) &&
      !grepl("_awards|_postseason'|_all'", html)
  }
  # the zoom library is the site's own file: it is there, it is the file pipeline_jobs.R
  # names by its md5, both chart pages load it, and neither loads a script from another host
  for (lib in names(SITE_LIBRARIES)) {
    lib_file <- file.path(html_dir, lib)
    rep <- check(rep, file.exists(lib_file) && identical(unname(tools::md5sum(lib_file)), SITE_LIBRARIES[[lib]]),
                 sprintf("%s is the library file pipeline_jobs.R names (md5 %s)", lib_file, SITE_LIBRARIES[[lib]]))
    rep <- check(rep, all(vapply(list(ex, tb), function(html) grepl(sprintf("<script src=\"%s\"></script>", lib), html, fixed = TRUE), logical(1))),
                 sprintf("both chart pages load %s", lib))
  }
  rep <- check(rep, !any(vapply(list(ex, tb), function(html) grepl("<script[^>]+src=\"(https?:)?//", html), logical(1))),
               "neither chart page loads a script from another host")
  rep <- check(rep, all(vapply(names(SITE_LIBRARIES), function(lib) grepl(sprintf("<script src=\"%s\"></script>", lib), b5, fixed = TRUE), logical(1))) &&
                 !grepl("<script[^>]+src=\"(https?:)?//", b5), "bottom5.html loads the site's zoom library and no script from another host")
  # the team page's link preview shows a team breakdown, not the 30-team grid
  rep <- check(rep, grepl("<meta property=\"og:image\" content=\"https://baseball.bricekeown.net/team_breakdowns/SEA_linear_const.png\">", tb, fixed = TRUE),
               "team_breakdown.html's link preview (og:image) is the team-breakdown picture")
  rep <- check(rep, page_ok(ex, "${position}_${era}.svg", CHART_LAYERS$grid), "war_explorer.html asks for {pos}_{era}.svg and switches every grid layer")
  rep <- check(rep, page_ok(tb, "${team}_${scale}_${width}.svg", CHART_LAYERS$breakdown), "team_breakdown.html asks for {TEAM}_{scale}_{width}.svg and switches every breakdown layer")
  rep <- check(rep, grepl("${team}_${scale}_${width}_current.svg", tb, fixed = TRUE), "team_breakdown.html asks for {TEAM}_{scale}_{width}_current.svg with its current-club switch on")
  # the Bottom 5 charts' layers: the team charts' without the gap-year names, and two of their own
  check(rep, page_ok(b5, "bottom5_charts/${team}${current ? '_current' : ''}.svg", c("awards", "postseason", "labels", "lastplace", "bottom")),
        "bottom5.html asks for bottom5_charts/{TEAM}.svg and {TEAM}_current.svg and switches every layer of a Bottom 5 chart")
}

# ---- CLI ----------------------------------------------------------------------------
if (sys.nframe() == 0 && !interactive()) {
  a <- commandArgs(trailingOnly = TRUE)
  if (length(a) == 0) stop("usage: Rscript pipeline_checks.R data br|fg [--require-fresh] | outputs [ROOT] [--sources br,fg] [--bottom5] [--html-dir DIR]")
  if (a[1] == "data") {
    src <- if (length(a) >= 2 && !startsWith(a[2], "--")) a[2] else "br"
    d <- load_war_data(source = src)
    validate_war_data(d, src, require_fresh = "--require-fresh" %in% a)
  } else if (a[1] == "outputs") {
    root <- if (length(a) >= 2 && !startsWith(a[2], "--")) a[2] else "build/stage"
    i <- match("--sources", a); srcs <- if (!is.na(i)) strsplit(a[i + 1], ",")[[1]] else WAR_SOURCES
    h <- match("--html-dir", a); html_dir <- if (!is.na(h)) a[h + 1] else "site/dist"
    validate_outputs(root, srcs, html_dir = html_dir, bottom5 = "--bottom5" %in% a)
  } else stop("unknown command: ", a[1])
}
