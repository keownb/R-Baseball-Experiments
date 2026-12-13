# franchise_war_functions.R
# Core functions and data for WAR visualizations

# =============================================================================
# PACKAGES
# =============================================================================

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(ggrepel)
library(ggh4x)
library(Lahman)

source("supplemental_data.R")
source("fangraphs_data.R")
source("label_repair.R")     # where the top players' labels go (needs ggrepel)
source("tag_svg.R")          # player tags for the pages' hover names and links

# =============================================================================
# FRANCHISE MAPPING - every team code and season to one of the current 30
# =============================================================================
#
# Exact for every season Lahman covers: Lahman::Teams carries each club's
# Baseball-Reference code (teamIDBR) and franchise, so a (code, year) lookup
# follows the real lineage and keeps the 19th-century, Federal League and
# Negro League clubs that reused a modern code (BOS 1871-75, BAL 1914-15,
# CLE 1879-99, ...) out of the modern franchises. Seasons newer than the
# installed Lahman release fall back to the static table of current codes.

.lahman_franchid_to_code <- c(ANA = "LAA", FLA = "MIA", TBD = "TBR")
.franchid_code <- function(franch) {
  franch <- as.character(franch)
  unname(ifelse(franch %in% names(.lahman_franchid_to_code), .lahman_franchid_to_code[franch], franch))
}
LAHMAN_MAX_YEAR <- max(Lahman::Teams$yearID)
.br_team_lookup <- local({
  t <- Lahman::Teams
  setNames(.franchid_code(t$franchID), paste(as.character(t$teamIDBR), t$yearID))
})
.lahman_team_lookup <- local({
  t <- Lahman::Teams
  setNames(.franchid_code(t$franchID), paste(as.character(t$teamID), t$yearID))
})

# Current Baseball-Reference codes (used only for seasons Lahman lacks)
franchise_map_current <- function(team_id) {
  case_when(
    team_id %in% c("LAA", "ANA")  ~ "LAA",
    team_id %in% c("OAK", "ATH")  ~ "OAK",
    team_id %in% c("TBR", "TBD")  ~ "TBR",
    team_id %in% c("MIA", "FLA")  ~ "MIA",
    team_id %in% c("SEA", "HOU", "TEX", "CHW", "CLE", "DET", "KCR", "MIN", "BAL", "BOS",
                   "NYY", "TOR", "ARI", "COL", "LAD", "SDP", "SFG", "CHC", "CIN", "MIL",
                   "PIT", "STL", "ATL", "NYM", "PHI", "WSN") ~ team_id,
    TRUE ~ NA_character_
  )
}

# Lahman folds the 1901-02 Baltimore Orioles (BLA) into the Yankees; Baseball-Reference
# removed them from the Yankees' history in 2014 and MLB counts the franchise from
# 1903. The charts follow Baseball-Reference, so those two seasons map to no franchise.
.defunct_as_na <- function(code, team_id, year_id) {
  ifelse(team_id == "BLA" & !is.na(year_id) & year_id %in% 1901:1902, NA_character_, code)
}

# Baseball-Reference (and FanGraphs-translated) team code + season -> franchise
franchise_map <- function(team_id, year_id) {
  team_id <- as.character(team_id)
  code <- .defunct_as_na(unname(.br_team_lookup[paste(team_id, year_id)]), team_id, year_id)
  recent <- is.na(code) & !is.na(year_id) & year_id > LAHMAN_MAX_YEAR
  if (any(recent)) code[recent] <- franchise_map_current(team_id[recent])
  ifelse(code %in% names(primary_colors), code, NA_character_)
}

# Lahman team code + season -> franchise. Supplement rows (see
# supplemental_data.R) already carry franchise codes and pass through.
lahman_franchise <- function(team_id, year_id) {
  team_id <- as.character(team_id)
  code <- .defunct_as_na(unname(.lahman_team_lookup[paste(team_id, year_id)]), team_id, year_id)
  code <- ifelse(is.na(code) & team_id %in% names(primary_colors), team_id, code)
  ifelse(code %in% names(primary_colors), code, NA_character_)
}

# Reference tables (Lahman + post-Lahman supplements). Populated by
# load_war_data(); falls back to the bare Lahman package until then.
if (!exists("REF_TABLES", inherits = FALSE)) REF_TABLES <- NULL
ref_table <- function(name) {
  if (!is.null(REF_TABLES[[name]])) REF_TABLES[[name]] else getExportedValue("Lahman", name)
}

# =============================================================================
# TEAM COLORS
# =============================================================================

team_colors <- tribble(
  ~franchise, ~primary, ~secondary,
  # AL West
  "LAA", "#BA0021", "#003263",
  "HOU", "#EB6E1F", "#002D62",
  "OAK", "#003831", "#EFB21E",
  "SEA", "#005C5C", "#8A8D8F",
  "TEX", "#003278", "#C0111F",
  # AL Central
  "CHW", "#27251F", "#888888",
  "CLE", "#E50022", "#00385D",
  "DET", "#FA4616", "#0C2340",
  "KCR", "#004687", "#BD9B60",
  "MIN", "#D31145", "#002B5C",
  # AL East
  "BAL", "#DF4601", "#000000",
  "BOS", "#BD3039", "#0D2B56",
  "NYY", "#003087", "#888888",
  "TBR", "#1A8CFF", "#092C5C",
  "TOR", "#134A8E", "#629DD1",
  # NL West
  "ARI", "#A71930", "#C49B6A",
  "COL", "#6B5B95", "#9B8BB4",
  "LAD", "#005A9C", "#7A8B8B",
  "SDP", "#FFC425", "#2F241D",
  "SFG", "#FD5A1E", "#27251F",
  # NL Central
  "CHC", "#0E3386", "#CC3433",
  "CIN", "#C6011F", "#000000",
  "MIL", "#B6922E", "#12284B",
  "PIT", "#FDB827", "#27251F",
  "STL", "#C41E3A", "#0C2340",
  # NL East
  "ATL", "#CE1141", "#13274F",
  "MIA", "#00A3E0", "#EF3340",
  "NYM", "#FF5910", "#002D72",
  "PHI", "#E81828", "#002D72",
  "WSN", "#AB0003", "#14225A"
)

primary_colors <- setNames(team_colors$primary, team_colors$franchise)
secondary_colors <- setNames(team_colors$secondary, team_colors$franchise)

# =============================================================================
# DIVISION MAPPING
# =============================================================================

divisions <- tribble(
  ~franchise, ~league, ~division, ~div_order,
  # AL West
  "LAA", "AL", "West", 1,
  "HOU", "AL", "West", 1,
  "OAK", "AL", "West", 1,
  "SEA", "AL", "West", 1,
  "TEX", "AL", "West", 1,
  # AL Central
  "CHW", "AL", "Central", 2,
  "CLE", "AL", "Central", 2,
  "DET", "AL", "Central", 2,
  "KCR", "AL", "Central", 2,
  "MIN", "AL", "Central", 2,
  # AL East
  "BAL", "AL", "East", 3,
  "BOS", "AL", "East", 3,
  "NYY", "AL", "East", 3,
  "TBR", "AL", "East", 3,
  "TOR", "AL", "East", 3,
  # NL West
  "ARI", "NL", "West", 4,
  "COL", "NL", "West", 4,
  "LAD", "NL", "West", 4,
  "SDP", "NL", "West", 4,
  "SFG", "NL", "West", 4,
  # NL Central
  "CHC", "NL", "Central", 5,
  "CIN", "NL", "Central", 5,
  "MIL", "NL", "Central", 5,
  "PIT", "NL", "Central", 5,
  "STL", "NL", "Central", 5,
  # NL East
  "ATL", "NL", "East", 6,
  "MIA", "NL", "East", 6,
  "NYM", "NL", "East", 6,
  "PHI", "NL", "East", 6,
  "WSN", "NL", "East", 6
)

# Pre-build per-team colored strip text elements for facet labels
.strip_franchise_order <- divisions$franchise[order(divisions$div_order, divisions$franchise)]
.strip_text_elems <- lapply(primary_colors[.strip_franchise_order], function(col) {
  element_text(face = "bold", size = 14, colour = col)
})

# WHAT THE GRID PRINTS ABOVE A PANEL (since December 2026): the club's nickname, where the
# three-letter code stood until then, and on the first panel of each row a small grey tag
# with the row's division at the panel's left edge, on the title's own line. Only the
# printed title changed: the panels are still drawn by the code (the facet variable, the
# chart's table of players, the data tables, the pages' links all keep it), and whatever
# looks a panel up by its printed title asks for TEAM_NICKNAMES[[code]].
TEAM_NICKNAMES <- c(
  HOU = "Astros", LAA = "Angels", OAK = "Athletics", SEA = "Mariners", TEX = "Rangers",
  CHW = "White Sox", CLE = "Guardians", DET = "Tigers", KCR = "Royals", MIN = "Twins",
  BAL = "Orioles", BOS = "Red Sox", NYY = "Yankees", TBR = "Rays", TOR = "Blue Jays",
  ARI = "Diamondbacks", COL = "Rockies", LAD = "Dodgers", SDP = "Padres", SFG = "Giants",
  CHC = "Cubs", CIN = "Reds", MIL = "Brewers", PIT = "Pirates", STL = "Cardinals",
  ATL = "Braves", MIA = "Marlins", NYM = "Mets", PHI = "Phillies", WSN = "Nationals")
stopifnot(setequal(names(TEAM_NICKNAMES), .strip_franchise_order), !anyDuplicated(TEAM_NICKNAMES))
# "AL WEST", ... by club; the grid's rows are the divisions, five clubs each
DIVISION_TAGS <- setNames(toupper(paste(divisions$league, divisions$division)), divisions$franchise)
DIVISION_TAG_SIZE <- 9.5; DIVISION_TAG_COLOUR <- "#6B6B6B"
GRID_COLUMNS <- 5

# A panel title that also carries its row's division tag: a text element like any other
# (same grob, same height, so the panels stand where they stood), with one more text drawn
# at the strip's left edge on the title's baseline.
element_division_title <- S7::new_class("element_division_title", parent = ggplot2::element_text,
  properties = list(division = S7::class_character))
element_grob.element_division_title <- function(element, label = "", ...) {
  grob <- NextMethod()
  title <- grob$children[[1]]
  if (!inherits(grob, "titleGrob") || !inherits(title, "text")) stop("division tag: the panel title is not drawn as expected")
  tag <- grid::textGrob(element@division, x = grid::unit(0, "npc"), y = title$y - 0.5 * grid::unit(1, "grobheight", title),
    hjust = 0, vjust = 0, gp = grid::gpar(fontsize = DIVISION_TAG_SIZE, fontface = "bold", col = DIVISION_TAG_COLOUR,
                                          fontfamily = title$gp$fontfamily))
  grid::addGrob(grob, tag)
}
registerS3method("element_grob", "element_division_title", element_grob.element_division_title, envir = asNamespace("ggplot2"))

# The title elements of the panels a chart draws, in the grid's order. With all 30 clubs
# the rows are the six divisions and the first panel of each row gets the division's tag;
# a chart with a club missing has rows that are no divisions, so it gets no tags.
strip_title_elements <- function(franchises) {
  shown <- intersect(.strip_franchise_order, franchises)
  elems <- .strip_text_elems[shown]
  if (length(shown) == length(.strip_franchise_order)) {
    for (i in seq(1, length(shown), by = GRID_COLUMNS)) {
      row <- shown[i:(i + GRID_COLUMNS - 1)]
      if (length(unique(DIVISION_TAGS[row])) != 1) stop("grid rows are not the divisions: ", paste(row, collapse = " "))
      elems[[i]] <- element_division_title(face = "bold", size = 14, colour = primary_colors[[shown[i]]],
                                           division = DIVISION_TAGS[[shown[i]]])
    }
  }
  elems
}
# Postseason line types: the biggest series the club won that October. A club that
# lost its first series gets no line. Before 1969 the pennant was decided by the
# regular season, so a World Series loser from those years counts as a pennant winner,
# and so do both clubs of a World Series that ended level (1885, 1890).
POSTSEASON_LEVELS <- c("World Series", "Pennant/LCS", "Division Series", "Wild Card")
POSTSEASON_LINETYPES <- c("World Series" = "solid", "Pennant/LCS" = "dashed",
                          "Division Series" = "dotted", "Wild Card" = "dotdash")
# What the legend says: the furthest the club got, in words a reader needs no key for
# (until December 2026 the legend gave the level names above)
POSTSEASON_LABELS <- c("World Series" = "WS Champs", "Pennant/LCS" = "Won Pennant",
                       "Division Series" = "Won LDS", "Wild Card" = "Won Wild Card")
postseason_linetype_scale <- function() {
  scale_linetype_manual(name = "Postseason", values = POSTSEASON_LINETYPES, breaks = POSTSEASON_LEVELS,
                        labels = POSTSEASON_LABELS, drop = TRUE)
}
LABEL_SEED <- 1   # ggrepel seed: identical data -> identical files

# =============================================================================
# DATA LOADING FUNCTIONS
# =============================================================================

BR_FEEDS <- c(bat = "https://www.baseball-reference.com/data/war_daily_bat.txt",
              pitch = "https://www.baseball-reference.com/data/war_daily_pitch.txt")

# Download a Baseball-Reference feed into data_cache/ unless a copy newer than
# max_age_hours already exists. Avoids hammering BR (which rate-limits) when
# several scripts or worker processes need the same file.
# With WAR_KEEP_CACHED_FEEDS set (see keep_cached_data() in supplemental_data.R)
# the cached copy is kept whatever its age.
br_feed_path <- function(which, max_age_hours = 12, refresh = FALSE) {
  dir.create(SUPP_DIR, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(SUPP_DIR, sprintf("br_war_daily_%s.txt", which))
  if (keep_cached_data() && !refresh && file.exists(path)) max_age_hours <- Inf
  fresh <- file.exists(path) &&
    difftime(Sys.time(), file.mtime(path), units = "hours") < max_age_hours
  if (refresh || !fresh) {
    message(sprintf("  Downloading %s...", BR_FEEDS[[which]]))
    utils::download.file(BR_FEEDS[[which]], path, quiet = TRUE, mode = "wb",
                         headers = c("User-Agent" = "Mozilla/5.0 (R; franchise WAR plots)"))
  } else {
    message(sprintf("  Using cached %s (%s)", basename(path), format(file.mtime(path), "%Y-%m-%d %H:%M")))
  }
  path
}

# WAR source for the current run: "br" (Baseball-Reference, default) or "fg"
# (FanGraphs). Set by load_war_data(); used for output dirs and captions.
if (!exists("WAR_SOURCE", inherits = FALSE)) WAR_SOURCE <- "br"
war_source_label <- function() if (identical(WAR_SOURCE, "fg")) "FanGraphs" else "Baseball Reference"
war_source_suffix <- function() if (identical(WAR_SOURCE, "fg")) "_fg" else ""

# =============================================================================
# POSITIONS - decided per club, by one set of rules for both chart families
# =============================================================================
#
# A player is filed under the position he played most FOR THAT FRANCHISE: Alex
# Rodriguez is a shortstop on the Mariners' and Rangers' charts and a third baseman
# on the Yankees', Rod Carew a second baseman for the Twins and a first baseman for
# the Angels. The same goes for starter or reliever (Dennis Eckersley started for
# Boston, Cleveland and the Cubs and closed for Oakland) and for DH. The grid and
# the team breakdowns both take their answers from the tables below, so the two
# pages cannot disagree about where a player belongs.
FIELDING_POSITIONS <- c("P", "C", "1B", "2B", "3B", "SS", "OF", "LF", "CF", "RF")

# THE CURRENT CLUB ONLY (December 2026). Six franchises moved to the city they play in now
# (CURRENT_CLUB_SINCE in pipeline_jobs.R), and their team pages can show the club since the
# move alone. For such a chart the franchise's seasons before the move leave every table
# before anything is computed: the WAR rows, and the fielding, pitching and appearances rows
# that decide where a player is filed for the club (and his career position, the fallback),
# and the postseason series. `cut` is NULL (every season: every other chart, and the
# default of every function below, which then reads its table untouched) or
# list(team = <franchise>, since = <first season kept>).
club_cut <- function(team, since) if (is.null(since)) NULL else list(team = team, since = since)
drop_before_move <- function(d, cut) {
  if (is.null(cut)) return(d)
  fr <- lahman_franchise(d$teamID, d$yearID)
  d[!(!is.na(d$yearID) & d$yearID < cut$since & !is.na(fr) & fr == cut$team), ]
}

# Career position: the fielding position with the most career games. Used when a
# player never took the field for a club (a DH or pinch-hitter there).
# The Fielding table has no DH rows, so a player who never took the field anywhere
# has no position: he is left off the team breakdowns and would read "(NA)" on the
# grid. To date that is 15 players with a handful of games each (-1.5 WAR combined);
# validate_war_data() stops the build if one with real playing time ever appears.
primary_position_table <- function(cut = NULL) {
  drop_before_move(ref_table("Fielding"), cut) %>%
    filter(POS %in% FIELDING_POSITIONS) %>%
    group_by(playerID, POS) %>%
    summarise(games = sum(G), .groups = "drop") %>%
    group_by(playerID) %>%
    slice_max(order_by = games, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(playerID, primary_pos = POS)
}

# Position per club: the fielding position with the most games for that franchise.
# Equal games at two positions go to the career position if it is one of them.
club_position_table <- function(cut = NULL) {
  drop_before_move(ref_table("Fielding"), cut) %>%
    filter(POS %in% FIELDING_POSITIONS) %>%
    mutate(franchise = lahman_franchise(teamID, yearID)) %>%
    filter(!is.na(franchise)) %>%
    group_by(playerID, franchise, POS) %>%
    summarise(games = sum(G), .groups = "drop") %>%
    left_join(primary_position_table(cut), by = "playerID") %>%
    group_by(playerID, franchise) %>%
    arrange(desc(games), desc(POS == primary_pos), POS, .by_group = TRUE) %>%
    slice(1) %>%
    ungroup() %>%
    select(playerID, franchise, club_pos = POS)
}

# Starter or reliever per club: a starter if he started more than half his games
# for that franchise.
club_pitcher_roles <- function(cut = NULL) {
  drop_before_move(ref_table("Pitching"), cut) %>%
    mutate(franchise = lahman_franchise(teamID, yearID)) %>%
    filter(!is.na(franchise)) %>%
    group_by(playerID, franchise) %>%
    summarise(
      total_G = sum(G, na.rm = TRUE),
      total_GS = sum(GS, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(pitcher_role = if_else(total_GS > total_G * 0.5, "SP", "RP")) %>%
    select(playerID, franchise, pitcher_role)
}

# DH per club: his DH games for that franchise exceed half his games in the field
# for it, i.e. more than a third of his games there were at DH.
club_dh_players <- function(cut = NULL) {
  drop_before_move(ref_table("Appearances"), cut) %>%
    mutate(franchise = lahman_franchise(teamID, yearID)) %>%
    filter(!is.na(franchise)) %>%
    group_by(playerID, franchise) %>%
    summarise(
      dh_games = sum(G_dh, na.rm = TRUE),
      field_games = sum(G_defense, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(dh_games > field_games * 0.5) %>%
    transmute(playerID, franchise, is_primary_dh = TRUE)
}

# Give every batting row the position its player is filed under for that row's club
# (primary_pos), falling back on his career position (kept as career_pos).
add_positions <- function(war_batting, cut = NULL) {
  war_batting %>%
    left_join(primary_position_table(cut) %>% rename(career_pos = primary_pos),
              by = c("player_ID" = "playerID")) %>%
    mutate(pos_franchise = franchise_map(team_ID, year_ID)) %>%
    left_join(club_position_table(cut), by = c("player_ID" = "playerID", "pos_franchise" = "franchise")) %>%
    mutate(primary_pos = coalesce(club_pos, career_pos)) %>%
    select(-pos_franchise, -club_pos)
}

# Rows for the pitcher views of the grid: the pitching feed, plus the batting-feed
# rows of the players filed as pitchers for that club. A pitcher's own hitting counts
# toward his total (Walter Johnson's is worth 13 wins), exactly as on the SP and RP
# panels of the team breakdowns. A two-way player who is a DH for the club keeps his
# batting on the position-player side there, and so here (Shohei Ohtani).
pitcher_view_rows <- function(war_batting, war_pitching) {
  cols <- c("year_ID", "player_ID", "name_common", "team_ID", "WAR", "player_type", "primary_pos")
  own_hitting <- war_batting %>%
    filter(primary_pos == "P") %>%
    mutate(franchise = franchise_map(team_ID, year_ID)) %>%
    anti_join(club_dh_players(), by = c("player_ID" = "playerID", "franchise"))
  bind_rows(war_pitching %>% select(all_of(cols)), own_hitting %>% select(all_of(cols)))
}

load_war_data <- function(refresh = FALSE, source = c("br", "fg")) {
  source <- match.arg(source)
  WAR_SOURCE <<- source
  message("Loading Baseball-Reference WAR feeds...")

  # Load batting WAR
  WAR_bat <- read_csv(br_feed_path("bat", refresh = refresh), show_col_types = FALSE) %>%
    mutate(player_type = "batter", WAR = as.numeric(WAR))

  # Load pitching WAR
  WAR_pitch <- read_csv(br_feed_path("pitch", refresh = refresh), show_col_types = FALSE) %>%
    mutate(player_type = "pitcher", WAR = as.numeric(WAR), primary_pos = "P")

  # Lahman tables, extended with MLB Stats API data for seasons Lahman lacks.
  REF_TABLES <<- load_reference_tables(WAR_bat, WAR_pitch, refresh = refresh)

  WAR_bat <- add_positions(WAR_bat)

  message(sprintf("Data loaded: seasons %d-%d.", min(WAR_bat$year_ID), max(WAR_bat$year_ID)))

  if (source == "fg") return(load_fg_war_data(WAR_bat, WAR_pitch))
  list(batting = WAR_bat, pitching = WAR_pitch)
}

# =============================================================================
# SEASONS ON THE YEAR AXIS (shared by both chart families)
# =============================================================================
# A season is drawn as a rise across its own year, centred on the year's tick:
# from half a year before the tick to half a year after it, the way a bar chart
# centres the 2010 bar on 2010. A line therefore starts half a year before its
# first season's tick, at the WAR the player had before that season (zero for a
# debut), and ends half a year after its last season's tick. What belongs to a
# season as a whole (an award marker, a postseason line) sits on the tick, in the
# middle of that season's rise.
# Until December 2026 a season was a point on its tick and the line joined the
# points: a first season was not drawn as a rise at all, every later season's rise
# was drawn across the year BEFORE it, and a one-season stay was a dot.
SEASON_HALF <- 0.5

# The points of the line through a run of consecutive seasons: where its first
# season starts (px, py), then where each season ends. `group` names the column
# that identifies the run (one row per season in it), `cum` the column holding
# cumulative WAR at the end of each season.
season_path <- function(d, group, cum) {
  first_season <- d %>%
    group_by(.data[[group]]) %>%
    slice_min(year_ID, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(px = year_ID - SEASON_HALF, py = .data[[cum]] - WAR)
  bind_rows(first_season, d %>% mutate(px = year_ID + SEASON_HALF, py = .data[[cum]])) %>%
    arrange(.data[[group]], px)
}

# The y value halfway along a season's rise as it is drawn, i.e. where the rise
# crosses the season's tick. On the pseudo-log axis of the team breakdowns a rise
# is a straight line in the axis's own units (asinh(y / 2)), not in WAR.
season_mid_y <- function(y0, y1, log_scale = FALSE) {
  if (log_scale) 2 * sinh((asinh(y0 / 2) + asinh(y1 / 2)) / 2) else (y0 + y1) / 2
}

# =============================================================================
# SWITCHABLE LAYERS (shared by both chart families)
# =============================================================================
# The site serves one SVG per chart with every overlay drawn in it, and the pages
# switch the award markers, the postseason lines, the top players' labels (with
# their connectors) and (team breakdowns) the gap-year names on and off with CSS,
# without loading another file. For that, each of those layers has to be a group
# of its own in the file: <g class='lyr-awards'>, <g class='lyr-postseason'>,
# <g class='lyr-labels'>, <g class='lyr-names'>.
#
# ggplot cannot name what svglite writes. So a chart built with layer_marks = TRUE
# brackets each switchable layer with two marks: a pin-prick point in a reserved
# colour at the corner of every panel, drawn just before the layer and just after
# it. svglite writes one element per line, panel by panel, layer by layer, so in
# the file a layer's elements are exactly the lines between its two marks, and
# save_plot() turns each pair of marks into the group's opening and closing tags
# (wrap_svg_layers()). The marks themselves never reach the site.
# Nothing else in the file changes: with the marks' lines taken out, the file is
# byte for byte what ggplot writes without them. wrap_svg_layers() checks what it
# can see of that (pairs match, nothing is left over) and stops otherwise.
#
# What the Awards legend calls its keys. The codes (MVP, CYA, AS) stay the data's and the
# scales' own; a reader sees the words. The three scales of the legend (shape, size, fill)
# must carry the same labels, or ggplot draws three legends instead of one.
# MVP stays MVP: spelled out ("Most Valuable Player", 63 pt longer) the legend row of the
# z-score team charts, 1,440 pt wide, runs off the right edge (the +2σ to +4σ keys), and the
# grid charts say what the team charts say.
AWARD_LABELS <- c("MVP" = "MVP", "CYA" = "Cy Young", "AS" = "All Star")

# One title carries an asterisk: Houston's 2017 World Series. It is drawn in the postseason
# layer, beside the top of that season's line, so it comes and goes with the lines. It has
# no legend key. asterisk_rows(): the rows of a postseason table that get one (yearID,
# achievement; `club` is the franchise the table is of).
TITLE_ASTERISK <- list(franchise = "HOU", year = 2017, achievement = "World Series")
asterisk_rows <- function(postseason, club) {
  if (is.null(postseason) || nrow(postseason) == 0) return(postseason)
  postseason[club == TITLE_ASTERISK$franchise & postseason$yearID == TITLE_ASTERISK$year &
               as.character(postseason$achievement) == TITLE_ASTERISK$achievement, , drop = FALSE]
}
# The asterisk as a layer: at the panel's top, just right of the line. 9 pt, the lines' black,
# darker than the lines (0.3) so that a single character can be read.
asterisk_layer <- function(rows) {
  geom_text(data = rows, aes(x = yearID, y = Inf), label = "*", inherit.aes = FALSE,
            hjust = -0.25, vjust = 1.45, size = 9 / .pt, color = "black", alpha = 0.6)
}

# The legends follow their layers. Each legend in the row above the panels (Awards,
# Postseason, the line-width legend) becomes a group too: <g class='lgd lgd-awards'
# data-x=... data-w=...>, where data-x is the legend's left edge and data-w the
# distance to the next legend's. A page that switches a layer off hides its legend
# and moves the legends to its right left by its data-w, which is exactly where
# ggplot puts them when that legend is not drawn (the row is laid out from the left).
# Until this was added the legend listed Awards and Postseason whether or not they
# were switched on.
SWITCHABLE_LAYERS <- c(awards = "#FE01A", postseason = "#FE01B", names = "#FE01C", labels = "#FE01D")
LEGEND_GROUPS <- c(awards = "^Awards$", postseason = "^Postseason$", width = "^Positional Dominance")

# The line legend of a team chart (the kinds of line: the top five, the gap years, the
# other players) as a group: <g class='lgd lgd-lines' data-x=... data-w='0.00' data-row='1'>.
# It has no title; it is known by its first label (LINE_LEGEND_FIRST_LABEL), with as many
# keys (lines) directly before its labels. It stands alone in the legend's first row and is
# never switched off: data-row tells the page that the legends of the second row do not
# move it, and it moves none of them. A chart without that label (every grid chart) is
# left as it is.
LINE_LEGEND_FIRST_LABEL <- "Top 5 (Team WAR)"
wrap_svg_line_legend <- function(x, file = "") {
  label_re <- "^<text x='[-0-9.]+' y='[-0-9.]+' style='font-size: 8.80px;"
  first <- which(grepl(label_re, x) & endsWith(x, paste0(">", LINE_LEGEND_FIRST_LABEL, "</text>")))
  if (length(first) == 0) return(x)
  if (length(first) > 1) stop("the line legend appears twice in ", file)
  last <- first; while (last < length(x) && grepl(label_re, x[last + 1])) last <- last + 1L
  start <- first; while (start > 1 && grepl("^<line ", x[start - 1])) start <- start - 1L
  keys <- first - start; labels <- last - first + 1L
  if (keys == 0 || keys != labels) stop(sprintf("the line legend is not %d keys and as many labels in %s (%d keys)", labels, file, keys))
  left <- as.numeric(sub("^<line x1='([-0-9.]+)'.*$", "\\1", x[start]))
  c(x[seq_len(start - 1L)], sprintf("<g class='lgd lgd-lines' data-x='%.2f' data-w='0.00' data-row='1'>", left),
    x[start:last], "</g>", if (last < length(x)) x[(last + 1L):length(x)])
}

# The legends of a drawn chart as groups. x: the lines of the file. svglite writes a
# legend as its title, then its keys, then its labels, on consecutive lines.
wrap_svg_legends <- function(x, file = "") {
  x <- wrap_svg_line_legend(x, file)
  title_re <- "^<text x='([-0-9.]+)' y='[-0-9.]+' style='font-size: 11.00px; font-family: [^;']+;' textLength='[0-9.]+px' lengthAdjust='spacingAndGlyphs'>([^<]*)</text>$"
  at <- grep(title_re, x)
  text <- sub(title_re, "\\2", x[at])
  kind <- vapply(text, function(t) { k <- names(LEGEND_GROUPS)[vapply(LEGEND_GROUPS, function(re) grepl(re, t), logical(1))]; if (length(k) == 1) k else NA_character_ }, character(1))
  at <- at[!is.na(kind)]; kind <- kind[!is.na(kind)]
  if (anyDuplicated(kind)) stop("a legend appears twice in ", file)
  if (length(at) == 0) return(x)                # a chart drawn without overlays has none of these legends
  left <- as.numeric(sub(title_re, "\\1", x[at]))
  last <- integer(length(at))
  for (k in seq_along(at)) {
    j <- at[k] + 1; keys <- 0L; labels <- 0L
    while (j <= length(x) && grepl("^<(line|polyline|polygon|circle|rect|path) ", x[j])) { keys <- keys + 1L; j <- j + 1L }
    while (j <= length(x) && grepl("^<text x='[-0-9.]+' y='[-0-9.]+' style='font-size: 8.80px;", x[j])) { labels <- labels + 1L; j <- j + 1L }
    if (keys == 0 || labels != keys) stop(sprintf("the %s legend is not a title, %d keys and as many labels in %s", kind[k], keys, file))
    last[k] <- j - 1L
  }
  # the distance to the next legend to the right (nothing moves for the rightmost one)
  to_next <- vapply(seq_along(at), function(k) { r <- left[left > left[k]]; if (length(r) == 0) 0 else min(r) - left[k] }, numeric(1))
  open_tag <- sprintf("<g class='lgd lgd-%s' data-x='%.2f' data-w='%.2f'>", kind, left, to_next)
  out <- character(0); from <- 1L
  for (k in order(at)) {
    out <- c(out, x[seq_len(at[k] - from) + from - 1L], open_tag[k], x[at[k]:last[k]], "</g>")
    from <- last[k] + 1L
  }
  c(out, x[from:length(x)])
}

layer_mark <- function(name, edge = c("start", "end")) {
  annotate("point", x = -Inf, y = -Inf, size = 0.01,
           colour = paste0(SWITCHABLE_LAYERS[[name]], if (match.arg(edge) == "start") "0" else "1"))
}

# The layer(s) in `...`, between their marks when the chart is built for the site
switchable <- function(name, layer_marks, ...) {
  if (layer_marks) list(layer_mark(name, "start"), ..., layer_mark(name, "end")) else list(...)
}

# Replace each pair of marks in an SVG file with <g class='lyr-NAME'> ... </g>.
# Returns (invisibly) how many groups of each kind it made. A file without marks
# is left alone.
wrap_svg_layers <- function(file) {
  svg <- readChar(file, file.info(file)$size, useBytes = TRUE)
  x <- strsplit(svg, "\n", fixed = TRUE, useBytes = TRUE)[[1]]
  mark_re <- "^<circle [^>]*stroke: (#FE01[A-D])([01]); fill: #FE01[A-D][01];' />$"
  at <- grep(mark_re, x, useBytes = TRUE)
  if (length(at) == 0) {
    if (grepl("#FE01[A-D][01]", svg, useBytes = TRUE)) stop("layer marks in an unexpected form in ", file)
    return(invisible(integer(0)))
  }
  name <- names(SWITCHABLE_LAYERS)[match(sub(mark_re, "\\1", x[at], useBytes = TRUE), SWITCHABLE_LAYERS)]
  is_start <- sub(mark_re, "\\2", x[at], useBytes = TRUE) == "0"
  n <- length(at)
  # marks come in pairs: a start, then the end of the same layer, with nothing that
  # opens or closes another group in between (a layer never leaves its panel)
  ok <- n %% 2 == 0 && !anyNA(name) && all(is_start[seq(1, n, 2)]) && !any(is_start[seq(2, n, 2)]) &&
    all(name[seq(1, n, 2)] == name[seq(2, n, 2)])
  if (!ok) stop("unpaired layer marks in ", file)
  starts <- at[seq(1, n, 2)]; ends <- at[seq(2, n, 2)]
  for (k in seq_along(starts)) {
    inside <- x[seq(starts[k], ends[k])]
    if (any(grepl("^</?g[ >]|^</?defs", inside, useBytes = TRUE))) stop("a layer crosses a group boundary in ", file)
  }
  x[starts] <- sprintf("<g class='lyr-%s'>", name[seq(1, n, 2)])
  x[ends] <- "</g>"
  x <- wrap_svg_legends(x, file)
  out <- paste(x, collapse = "\n")
  if (endsWith(svg, "\n")) out <- paste0(out, "\n")
  if (grepl("#FE01[A-D][01]", out, useBytes = TRUE)) stop("layer marks left in ", file)
  writeBin(charToRaw(out), file)
  invisible(table(name[seq(1, n, 2)]))
}

# =============================================================================
# MAIN PLOTTING FUNCTION
# =============================================================================

generate_franchise_war_plot <- function(
    war_data,
    player_type_label,
    start_year = 1901,
    top_n = 5,
    position_filter = NULL,  # NULL = all, or "C", "1B", "2B", "SS", "3B", "OF", "SP", "RP"
    variable_width = FALSE,  # Z-score line width
    pos_year_stats = NULL,   # Required if variable_width = TRUE
    show_awards = FALSE,
    award_data = NULL,       # Required if show_awards = TRUE
    show_postseason = FALSE,
    layer_marks = FALSE,     # TRUE for the site's SVGs: see SWITCHABLE LAYERS
    label_record = NULL,     # note where the labels are drawn, under this key (label_repair.R)
    label_spots = NULL,      # where to draw each label instead of laying them out: see settle_labels() in label_repair.R
    label_nudge_y = GRID_LABEL_NUDGE   # where ggrepel starts each label: this much WAR above the end of its line
) {
  
  war_data <- war_data %>% mutate(franchise = franchise_map(team_ID, year_ID))

  # Position filter. Every rule is per club (see POSITIONS above): starter or
  # reliever by his games for that franchise, exactly as on the team breakdowns
  # (which also file a pitcher with no pitching record for the club as a starter).
  if (!is.null(position_filter) && position_filter %in% c("SP", "RP")) {
    war_data <- war_data %>%
      left_join(club_pitcher_roles(), by = c("player_ID" = "playerID", "franchise")) %>%
      filter(coalesce(pitcher_role, "SP") == position_filter)

    player_type_label <- paste0(player_type_label, " (", position_filter, ")")
  } else if (!is.null(position_filter)) {
    war_data <- war_data %>% filter(primary_pos == position_filter)
    player_type_label <- paste0(player_type_label, " (", position_filter, ")")
  }

  # The position shown beside a player's name (unfiltered views) and in the exported
  # table: per club, the one that carries most of his WAR there (his batting rows
  # carry his fielding position for the club, his pitching rows "P")
  player_positions <- war_data %>%
    filter(!is.na(WAR), !is.na(franchise)) %>%
    group_by(player_ID, franchise, primary_pos) %>%
    summarise(pos_WAR = sum(WAR, na.rm = TRUE), .groups = "drop") %>%
    group_by(player_ID, franchise) %>%
    slice_max(pos_WAR, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(player_ID, franchise, primary_pos)

  WAR_clean <- war_data %>%
    filter(!is.na(franchise), !is.na(WAR)) %>%
    group_by(player_ID, name_common, franchise, year_ID) %>%
    summarise(WAR = sum(WAR, na.rm = TRUE), .groups = "drop") %>%
    left_join(player_positions, by = c("player_ID", "franchise")) %>%
    left_join(divisions, by = "franchise") %>%
    mutate(division_full = paste(league, division))

  # Cumulative WAR runs over a player's whole time with the franchise. An era view
  # (start_year > 1901) shows the same lines from start_year on, so a player who
  # arrived earlier carries his previous WAR into the era; only the top-5 ranking
  # and the exported table are limited to the era's seasons.
  # A player who skipped one or more seasons with the club (another team, military
  # service) has returned: prev_year and prev_cumWAR say where his line stood when
  # he left, and each unbroken run of seasons is its own stint.
  WAR_cum <- WAR_clean %>%
    group_by(player_ID, franchise) %>%
    arrange(year_ID) %>%
    mutate(
      cumWAR_franchise = cumsum(WAR),
      totalWAR_franchise = sum(WAR),
      max_year = max(year_ID),
      prev_year = lag(year_ID),
      prev_cumWAR = lag(cumWAR_franchise),
      returned = !is.na(prev_year) & year_ID - prev_year > 1,
      stint_id = paste(player_ID, franchise, cumsum(returned))
    ) %>%
    ungroup()
  
  # Top top_n per franchise, ranked on the era's seasons; a tie for the last place
  # shows every tied player rather than dropping one of them.
  top_players <- WAR_cum %>%
    filter(year_ID >= start_year) %>%
    group_by(franchise, player_ID) %>%
    summarise(
      totalWAR = sum(WAR, na.rm = TRUE),
      years_played = n_distinct(year_ID),
      name = first(name_common),
      .groups = "drop"
    ) %>%
    filter(years_played >= 2) %>%
    group_by(franchise) %>%
    slice_max(order_by = totalWAR, n = top_n) %>%
    ungroup() %>%
    mutate(is_top = TRUE) %>%
    select(franchise, player_ID, is_top)
  
  WAR_cum <- WAR_cum %>%
    left_join(top_players, by = c("franchise", "player_ID")) %>%
    mutate(is_top = replace_na(is_top, FALSE))
  
  # A label says the player's position only where the labelled players of the chart
  # hold more than one (the all-players and batters charts); on the pitchers chart
  # every label would end in " (P)"
  plot_data <- WAR_cum %>%
    filter(year_ID >= start_year) %>%
    mutate(name_label = if (is.null(position_filter) && n_distinct(primary_pos[is_top]) > 1) {
      paste0(name_common, " (", primary_pos, ")")
    } else {
      name_common
    })
  
  # x-axis range and breaks follow the data: from the start of the first season
  # shown to a year past the end of the latest one, so end labels fit
  end_year <- max(plot_data$year_ID, na.rm = TRUE)
  x_min <- start_year - SEASON_HALF
  x_max <- end_year + SEASON_HALF + 1
  last_decade <- floor(end_year / 10) * 10
  if (start_year >= 1990) {
    x_breaks <- seq(2000, last_decade, 10)
  } else if (start_year >= 1960) {
    x_breaks <- seq(1980, last_decade, 20)
  } else if (start_year >= 1900) {
    x_breaks <- seq(1920, last_decade, 40)
  } else {
    x_breaks <- seq(1880, last_decade, 40)
  }
  
  # --- Z-score segments for variable width ---
  top_segments <- NULL
  if (variable_width && !is.null(pos_year_stats)) {
    zscore_pos <- if (!is.null(position_filter) && position_filter %in% 
                      c("C", "1B", "2B", "SS", "3B", "OF", "DH", "SP", "RP")) {
      position_filter
    } else {
      NULL  # Can't z-score mixed positions
    }
    
    if (!is.null(zscore_pos)) {
      pos_stats_filtered <- pos_year_stats %>% filter(position == zscore_pos)
      
      # One segment per season shown, across that season's own year (see SEASONS ON
      # THE YEAR AXIS) and as wide as its z-score. Every season has one: a season
      # without a width would be a hole in the line, so that is an error, not a skip.
      top_segments <- plot_data %>%
        filter(is_top) %>%
        left_join(pos_stats_filtered, by = c("year_ID")) %>%
        mutate(
          war_zscore = (WAR - mean_WAR) / sd_WAR,
          width_z = pmin(pmax(war_zscore, 0), 4)
        )
      if (anyNA(top_segments$width_z)) {
        stop("no z-score for ", sum(is.na(top_segments$width_z)), " season(s) of position ", zscore_pos,
             ", e.g. ", paste(head(unique(top_segments$year_ID[is.na(top_segments$width_z)]), 5), collapse = ", "))
      }
    }
  }

  # --- Build the plot ---
  top_plot_data <- filter(plot_data, is_top)

  # One line per unbroken run of seasons with the club (a stint), each season a
  # rise across its own year. An era view shows the seasons from start_year on, so
  # the line of a player who arrived earlier enters at the left edge, at the WAR he
  # had with the club before the era's first season.
  top_paths <- season_path(top_plot_data, "stint_id", "cumWAR_franchise")

  # Years away from the club. The line stops at the end of the last season before
  # the player left; a thin dotted line carries his total, flat, across the seasons
  # he was gone; and his line picks up again at the start of the season he came
  # back. (One straight line from the season he left to the season he returned, as
  # drawn before December 2026, spread the return season's WAR over the years he
  # was not there.) An era view shows only what falls inside it.
  away <- top_plot_data %>%
    filter(returned) %>%
    mutate(away_from = pmax(prev_year + SEASON_HALF, x_min),
           away_to = year_ID - SEASON_HALF) %>%
    filter(away_from < away_to)

  p <- ggplot(top_plot_data, aes(x = year_ID, y = cumWAR_franchise))

  if (!is.null(top_segments) && nrow(top_segments) > 0) {
    p <- p + geom_segment(
      data = top_segments,
      aes(x = year_ID - SEASON_HALF, xend = year_ID + SEASON_HALF,
          y = cumWAR_franchise - WAR, yend = cumWAR_franchise,
          linewidth = width_z, color = franchise),
      lineend = "round", linejoin = "round"
    ) +
    scale_linewidth_continuous(
      name = "Positional Dominance",
      range = c(0.3, 4),
      breaks = c(0, 1, 2, 3, 4),
      labels = c("Avg", "+1σ", "+2σ", "+3σ", "+4σ"),
      guide = guide_legend(override.aes = list(color = "gray30"))
    )
  } else {
    p <- p + geom_line(
      data = top_paths,
      aes(x = px, y = py, group = stint_id, color = franchise),
      linewidth = 1
    )
  }
  if (nrow(away) > 0) {
    p <- p + geom_segment(
      data = away,
      aes(x = away_from, xend = away_to, y = prev_cumWAR, yend = prev_cumWAR, color = franchise),
      linewidth = 0.45, linetype = "12"
    )
  }

  # Award markers (before labels so labels render on top)
  if (show_awards && !is.null(award_data)) {
    # All-Star rows carry the club the player represented; keep them on that
    # franchise's line only (a mid-season trade otherwise marks both clubs).
    # A marker sits on its season's tick, halfway up that season's rise.
    award_markers <- top_plot_data %>%
      filter(is_top) %>%
      inner_join(award_data, by = c("player_ID" = "playerID", "year_ID" = "yearID"),
                 relationship = "many-to-many") %>%
      filter(award %in% c("MVP", "CYA", "AS"),
             is.na(award_franchise) | award_franchise == franchise) %>%
      mutate(award = factor(award, levels = c("MVP", "CYA", "AS")),
             cumWAR_franchise = season_mid_y(cumWAR_franchise - WAR, cumWAR_franchise))

    if (nrow(award_markers) > 0) {
      p <- p + switchable("awards", layer_marks, geom_point(
        data = award_markers,
        aes(shape = award, size = award, fill = award),
        color = "black", stroke = 0.5
      )) +
      scale_shape_manual(name = "Awards", labels = AWARD_LABELS,
        values = c("MVP" = 23, "CYA" = 24, "AS" = 21)) +
      scale_size_manual(name = "Awards", labels = AWARD_LABELS,
        values = c("MVP" = 3, "CYA" = 3, "AS" = 1.2)) +
      scale_fill_manual(name = "Awards", labels = AWARD_LABELS,
        values = c("MVP" = "gold", "CYA" = "gold", "AS" = "gray80"))
    }
  }
  
  # Postseason vlines per franchise facet
  if (show_postseason) {
    all_postseason <- bind_rows(
      lapply(unique(WAR_clean$franchise), function(fc) {
        ps <- get_postseason_data(fc)
        if (nrow(ps) > 0) {
          ps %>%
            mutate(franchise = fc) %>%
            left_join(divisions, by = "franchise") %>%
            filter(yearID >= start_year)
        }
      })
    )
    
    if (nrow(all_postseason) > 0) {
      title_asterisks <- asterisk_rows(all_postseason, all_postseason$franchise)
      p <- p + switchable("postseason", layer_marks, geom_vline(
        data = all_postseason,
        aes(xintercept = yearID, linetype = achievement),
        alpha = 0.3, linewidth = 0.3,
        key_glyph = "path"     # horizontal key: dashed, dotted and dot-dash can be told apart
      ), if (nrow(title_asterisks) > 0) asterisk_layer(title_asterisks)) +
      postseason_linetype_scale()
    }
  }
  
  # Labels (after awards/postseason so labels render on top): one per player and
  # club, at the end of his last season there
  # ggrepel lays the labels out; a label it puts on an award marker is then moved off
  # it (generate_franchise_war_plot_settled(), label_repair.R), and the chart is built
  # again with every label's place given (label_spots). max.overlaps = Inf: ggrepel
  # leaves out a label that overlaps more than max.overlaps things, and a top player
  # without his label is worse than a crowded one (none was ever left out at the old
  # limit of 15, so this changes no chart). max.time = 5: the layout stops by itself
  # within a few hundredths of a second; ggrepel's half-second limit, on a loaded
  # machine, would have been the one thing here that depends on the clock.
  label_rows <- filter(top_plot_data, year_ID == max_year)
  label_aes <- aes(x = year_ID + SEASON_HALF, label = name_label, color = franchise)
  if (!is.null(label_spots)) {
    label_rows <- label_rows %>% left_join(label_spots %>% select(franchise, player_ID, fx, fy), by = c("franchise", "player_ID"))
    if (anyNA(label_rows$fx)) stop("label_spots has no place for ", sum(is.na(label_rows$fx)), " label(s)")
    label_aes <- aes(x = year_ID + SEASON_HALF, label = name_label, color = franchise, fx = fx, fy = fy)
  }
  p <- p + switchable("labels", layer_marks, geom_label_placed(
    data = label_rows, mapping = label_aes,
    size = 2.2, fill = alpha("white", 0.85), label.size = 0,
    segment.size = 0.3, segment.alpha = 0.5,
    max.overlaps = Inf, max.time = 5, nudge_y = label_nudge_y,
    box.padding = 0.15, point.padding = 0.1,
    min.segment.length = 0.2, seed = LABEL_SEED, record = label_record
  ))
  
  # Scales, facets, theme
  subtitle_parts <- paste0("Top ", top_n, " per franchise")
  if (!is.null(top_segments) && nrow(top_segments) > 0) {
    subtitle_parts <- paste0(subtitle_parts, " | Line width = positional dominance (σ)")
  }
  
  p <- p +
    scale_color_manual(values = primary_colors, guide = "none") +
    scale_x_continuous(breaks = x_breaks) +
    ggh4x::facet_wrap2(~ factor(franchise, levels = .strip_franchise_order), ncol = GRID_COLUMNS, axes = "x",
      labeller = as_labeller(TEAM_NICKNAMES),
      strip = ggh4x::strip_themed(text_x = strip_title_elements(unique(top_plot_data$franchise)))) +
    coord_cartesian(xlim = c(x_min, x_max), ylim = c(0, ceiling(max(top_plot_data$cumWAR_franchise, na.rm = TRUE) * 1.1 / 5) * 5)) +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.justification = "left",
      legend.box = "horizontal",
      legend.box.just = "left",
      legend.key.width = unit(1.6, "cm"),
      panel.spacing.x = unit(1.5, "lines"),
      panel.spacing.y = unit(1.2, "lines"),
      panel.border = element_rect(colour = "#444444", fill = NA, linewidth = 1),
      axis.text = element_text(size = 6),
      axis.text.x = element_text(angle = 0),
      panel.grid.minor = element_blank()
    ) +
    guides(
      shape = guide_legend(order = 1),
      size = guide_legend(order = 1),
      fill = guide_legend(order = 1),
      linetype = guide_legend(order = 2),
      linewidth = guide_legend(order = 3)
    ) +
    labs(
      title = paste0("Cumulative WAR by Franchise — ", player_type_label,
                     " (", start_year, "-Present)"),
      subtitle = subtitle_parts,
      x = "Year", y = "Cumulative WAR",
      caption = paste0("Source: ", war_source_label(), " WAR + Lahman")
    )
  
  # Attach data for CSV export
  top_summary <- WAR_cum %>%
    filter(is_top, year_ID >= start_year) %>%
    group_by(franchise, player_ID, name_common, primary_pos) %>%
    summarise(
      total_WAR = round(sum(WAR, na.rm = TRUE), 1),
      first_year = min(year_ID),
      last_year = max(year_ID),
      .groups = "drop"
    ) %>%
    arrange(franchise, desc(total_WAR))
  
  attr(p, "top_players") <- top_summary
  attr(p, "start_year") <- start_year
  attr(p, "label_rows") <- label_rows %>% transmute(franchise, player_ID, label = name_label)
  # every season of each top player with each club he is drawn for, over his whole time
  # there (as his line's total is): the years and WAR the page's tooltip gives for him
  # (tag_svg.R). From the rows and the position filter the chart itself was drawn from.
  attr(p, "hover_seasons") <- war_data %>%
    filter(!is.na(franchise), !is.na(WAR)) %>%
    semi_join(top_players, by = c("player_ID", "franchise")) %>%
    group_by(player_ID, panel = franchise, year_ID) %>%
    summarise(WAR = sum(WAR, na.rm = TRUE), name = first(name_common), .groups = "drop")
  attr(p, "meta") <- list(
    max_year = end_year, caption = paste0("Source: ", war_source_label(), " WAR + Lahman"),
    n_top = nrow(top_summary),
    postseason_years = if (show_postseason && exists("all_postseason") && nrow(all_postseason) > 0) sort(unique(all_postseason$yearID)) else NULL,
    postseason_max_year = if (show_postseason && exists("all_postseason") && nrow(all_postseason) > 0) max(all_postseason$yearID) else NULL,
    # how many elements each switchable layer draws (the validator counts them in the file)
    layers = list(
      awards = if (show_awards && exists("award_markers", inherits = FALSE)) nrow(award_markers) else 0L,
      postseason = if (show_postseason && exists("all_postseason", inherits = FALSE) && !is.null(all_postseason)) nrow(all_postseason) else 0L,
      labels = nrow(label_rows)))
  
  return(p)
}

# when ggrepel joins a grid label to its point (the label layer's min.segment.length and point.padding)
GRID_CONNECTORS <- connector_rule(min.segment.length = 0.2, point.padding = 0.1)

# The grid chart with its labels moved off the award markers (label_repair.R): what
# the site renders. Every label is drawn at the place ggrepel gave it in the first
# drawing, or at its new place if it had to move. last_resort: whether a label that
# clips another label's name may move onto a line to free it (LAST_RESORT_VIEWS in
# pipeline_jobs.R).
#
# An era that starts before CROWDED_ERA_BEFORE (the 1876 era) is laid out several times,
# ggrepel starting the labels higher above their lines each time (CROWDED_ERA_NUDGES; the
# first is the nudge of every other chart), and each panel keeps the layout that costs it
# least (panel_layout_cost() in label_repair.R; the first one where two cost the same). On
# an x axis of 150 years the clubs of the expansion years have their whole history in the
# right fifth of their panel, lines, markers and labels on top of one another, with the
# room above them empty: a higher start often lays such a panel out clean, at the price
# of longer connectors, which the cost counts. Every other era is laid out once, as before.
GRID_LABEL_NUDGE <- 3
CROWDED_ERA_BEFORE <- 1900
CROWDED_ERA_NUDGES <- c(GRID_LABEL_NUDGE, 6, 10, 15, 20)
generate_franchise_war_plot_settled <- function(..., width = 20, height = 24, last_resort = FALSE) {
  start_year <- list(...)$start_year
  nudges <- if (!is.null(start_year) && start_year < CROWDED_ERA_BEFORE) CROWDED_ERA_NUDGES else GRID_LABEL_NUDGE
  spots <- NULL
  for (nudge in nudges) {
    key <- new_label_key()
    p <- if (length(nudges) > 1) generate_franchise_war_plot(..., label_record = key, label_nudge_y = nudge) else generate_franchise_war_plot(..., label_record = key)
    s <- settle_labels(p, key, width, height, id_cols = c("franchise", "player_ID"), seg = GRID_CONNECTORS, last_resort = last_resort,
                       with_cost = length(nudges) > 1)
    if (is.null(s)) break
    if (is.null(spots)) { spots <- s; next }
    if (!identical(s[c("franchise", "player_ID")], spots[c("franchise", "player_ID")])) stop("generate_franchise_war_plot_settled: two layouts of one chart do not hold the same labels")
    better <- s$layout_cost < spots$layout_cost                      # a panel's rows all carry the panel's cost
    spots[better, ] <- s[better, ]
  }
  if (is.null(spots)) return(generate_franchise_war_plot(...))      # a chart without labels
  p2 <- generate_franchise_war_plot(..., label_spots = spots)
  attr(p2, "labels_moved") <- sum(spots$moved)
  attr(p2, "label_spots") <- spots
  p2
}

# =============================================================================
# HELPER: Save a plot (SVG by default; PDF or PNG by extension)
# =============================================================================

# The site serves SVG: ggplot output is vector-native, the files are smaller
# than compressed PNGs, and they stay crisp at any zoom. svglite pins each
# label's rendered width (textLength) to the width R measured, so label layout
# is identical regardless of the viewer's fonts.
#   .svg  svglite (web)
#   .pdf  cairo_pdf (print / plotter source; fonts embedded)
#   .png  Quartz device, plus pngquant when installed (social-preview images)
PLOT_EXT <- "svg"
HAVE_PNGQUANT <- nzchar(Sys.which("pngquant"))

# player_tags: NULL, or what tag_player_lines() (tag_svg.R) needs to tag the chart's player
#   lines, labels and names for the pages' hover names and links: only for a chart of the
#   site (built with layer_marks = TRUE), and only as SVG. The chart is then drawn with its
#   player-line layers between their own marks (#FE02k0/1), its switchable layers wrapped,
#   and then tagged, the marks taken out. Returns (invisibly) the file name, with the facts
#   of the tagging as its attribute "player_tags".
save_plot <- function(filename, plot, width, height, dpi = 150, player_tags = NULL) {
  ext <- tolower(tools::file_ext(filename))
  marked <- any(vapply(plot$layers, function(l) isTRUE(startsWith(as.character(l$aes_params$colour %||% ""), "#FE01")), logical(1)))
  if (marked && ext != "svg") stop("a chart built with layer_marks = TRUE can only be saved as SVG: ", filename)
  if (!is.null(player_tags) && !(marked && ext == "svg")) stop("player tags are written only into a chart of the site (an SVG built with layer_marks = TRUE): ", filename)
  tmp <- file.path(dirname(filename), paste0(".", basename(filename), ".", Sys.getpid(), ".tmp.", ext))
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  tagged <- NULL
  if (ext == "svg") {
    drawn <- if (is.null(player_tags)) plot else with_player_line_marks(plot)
    ggsave(tmp, plot = drawn, width = width, height = height, device = svglite::svglite)
    wrap_svg_layers(tmp)   # a chart built with layer_marks = TRUE: marks -> <g class='lyr-...'> groups
    if (!is.null(player_tags)) tagged <- tag_player_lines(tmp, plot, player_tags)
  } else if (ext == "pdf") {
    ggsave(tmp, plot = plot, width = width, height = height, device = grDevices::cairo_pdf)
  } else {
    ggsave(tmp, plot = plot, width = width, height = height, dpi = dpi, device = grDevices::png)
    if (HAVE_PNGQUANT) {
      system2("pngquant", c("--quality=80-95", "--speed", "1", "--force", "--skip-if-larger",
                            "--output", shQuote(tmp), shQuote(tmp)))
    }
  }
  if (!file.rename(tmp, filename)) stop("could not move ", tmp, " to ", filename)
  invisible(structure(filename, player_tags = tagged))
}
save_plot_png <- save_plot   # backwards-compatible name

# =============================================================================
# HELPER: Export top players data to CSV
# =============================================================================

export_plot_data <- function(plot, filename) {
  top_players <- attr(plot, "top_players")
  if (!is.null(top_players)) {
    write_csv(top_players, filename)
    message(sprintf("Exported: %s", filename))
  }
}

# =============================================================================
# AWARD DATA (loaded once, reused by all views)
# =============================================================================

load_award_data <- function() {
  awards_raw <- ref_table("AwardsPlayers") %>%
    filter(awardID %in% c("Most Valuable Player", "Cy Young Award")) %>%
    mutate(award = case_when(
      awardID == "Most Valuable Player" ~ "MVP",
      awardID == "Cy Young Award" ~ "CYA"
    )) %>%
    select(playerID, yearID, award)
  
  allstars <- ref_table("AllstarFull") %>%
    mutate(award_franchise = lahman_franchise(teamID, yearID)) %>%
    distinct(playerID, yearID, award_franchise) %>%
    mutate(award = "AS")
  
  bind_rows(awards_raw %>% mutate(award_franchise = NA_character_), allstars)
}

# =============================================================================
# LEAGUE-WIDE Z-SCORE STATS (loaded once, reused by all views)
# =============================================================================

compute_position_year_stats <- function(war_batting, war_pitching) {
  message("Computing league-wide position-year WAR distributions...")

  # --- Step 1: Year-specific position assignment from Appearances ---
  # Classify each player-year by the position where they played the most games
  # that season, rather than career-wide primary position. This ensures the
  # comparison pool reflects the actual positional landscape each year.
  # Games are summed across clubs first, so a player traded mid-season counts
  # as one full season at his position.
  pos_games <- ref_table("Appearances") %>%
    group_by(playerID, yearID) %>%
    summarise(
      C  = sum(G_c, na.rm = TRUE),
      `1B` = sum(G_1b, na.rm = TRUE),
      `2B` = sum(G_2b, na.rm = TRUE),
      SS = sum(G_ss, na.rm = TRUE),
      `3B` = sum(G_3b, na.rm = TRUE),
      OF = sum(G_lf + G_cf + G_rf, na.rm = TRUE),
      DH = sum(G_dh, na.rm = TRUE),
      P  = sum(G_p, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    pivot_longer(cols = c(C, `1B`, `2B`, SS, `3B`, OF, DH, P),
                 names_to = "position", values_to = "games") %>%
    filter(games > 0) %>%
    group_by(playerID, yearID) %>%
    slice_max(order_by = games, n = 1, with_ties = FALSE) %>%
    ungroup()

  # --- Step 2: SP/RP split for pitchers (year-specific) ---
  pitcher_yearly <- ref_table("Pitching") %>%
    group_by(playerID, yearID) %>%
    summarise(G = sum(G, na.rm = TRUE), GS = sum(GS, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(pitcher_role = if_else(GS > G * 0.5, "SP", "RP"))

  pos_games <- pos_games %>%
    left_join(pitcher_yearly %>% select(playerID, yearID, pitcher_role, GS),
              by = c("playerID", "yearID")) %>%
    mutate(position = case_when(
      position == "P" & pitcher_role == "RP" ~ "RP",
      position == "P" ~ "SP",
      TRUE ~ position
    ))

  # --- Step 3: Apply minimum-games thresholds (per 162-game schedule) ---
  # Field positions: 60 games (~37% of season) — captures regulars
  # DH: 30 games — lower bar since even full-time DHs get rested/platooned
  # SP: 15 GS — roughly one start every 10 days
  # RP: 30 games
  # Scaled to the season's schedule, so 1981, 1994-95 and the 60-game 2020
  # season keep sensible pools instead of emptying out. Lahman's team table gives
  # the schedule for the seasons it covers; for a newer season (possibly shortened,
  # or still being played) it is the most games any club has started a pitcher in,
  # which is that club's games played.
  schedule <- Lahman::Teams %>% group_by(yearID) %>% summarise(sched_G = max(G, na.rm = TRUE), .groups = "drop")
  played <- ref_table("Pitching") %>%
    group_by(yearID, teamID) %>% summarise(team_GS = sum(GS, na.rm = TRUE), .groups = "drop") %>%
    group_by(yearID) %>% summarise(played_G = max(team_GS), .groups = "drop")
  season_scale <- full_join(schedule, played, by = "yearID") %>%
    transmute(yearID, scale = coalesce(sched_G, played_G, 162) / 162)
  pos_games <- pos_games %>%
    left_join(season_scale, by = "yearID") %>%
    mutate(scale = coalesce(scale, 1))
  qualified <- pos_games %>%
    filter(
      (position %in% c("C", "1B", "2B", "SS", "3B", "OF") & games >= 60 * scale) |
      (position == "DH" & games >= 30 * scale) |
      (position == "SP" & !is.na(GS) & GS >= 15 * scale) |
      (position == "RP" & games >= 30 * scale)
    )

  # --- Step 4: Join WAR values ---
  # Each pool holds the WAR its panel plots. A position player's line is his WAR
  # from the batting feed (hitting, running, fielding), so a two-way player's
  # pitching WAR stays out of his batting position's pool: Ohtani's seasons would
  # otherwise add up to six wins of pitching to a DH pool of a dozen or two players.
  # A pitcher's line carries both feeds (his hitting counts toward his total), and
  # so does his pool.
  total_war <- bind_rows(
    war_batting  %>% select(year_ID, player_ID, WAR),
    war_pitching %>% select(year_ID, player_ID, WAR)
  ) %>%
    mutate(WAR = as.numeric(WAR)) %>%
    filter(!is.na(WAR)) %>%
    group_by(player_ID, year_ID) %>%
    summarise(total_WAR = sum(WAR, na.rm = TRUE), .groups = "drop")
  bat_war <- war_batting %>%
    mutate(WAR = as.numeric(WAR)) %>%
    filter(!is.na(WAR)) %>%
    group_by(player_ID, year_ID) %>%
    summarise(bat_WAR = sum(WAR), .groups = "drop")
  all_war <- left_join(total_war, bat_war, by = c("player_ID", "year_ID"))

  league_war <- qualified %>%
    inner_join(all_war,
               by = c("playerID" = "player_ID", "yearID" = "year_ID")) %>%
    mutate(WAR = if_else(position %in% c("SP", "RP"), total_WAR, bat_WAR)) %>%
    filter(!is.na(WAR))

  # --- Step 5: Compute raw position-year stats ---
  pos_year_raw <- league_war %>%
    group_by(position, yearID) %>%
    summarise(
      mean_WAR = mean(WAR, na.rm = TRUE),
      sd_WAR   = sd(WAR, na.rm = TRUE),
      n_players = n(),
      .groups = "drop"
    ) %>%
    mutate(sd_WAR = replace_na(sd_WAR, 0))

  # --- Step 6: 3-year centered rolling average on mean only ---
  # Smooths year-to-year noise in the positional mean, especially valuable for
  # thin pools (DH, early RP). SD is left unsmoothed because it should reflect
  # actual within-year dispersion (e.g., strike-shortened seasons genuinely have
  # different variance). Uses time-aware windowing: only averages adjacent
  # calendar years (not just adjacent rows), and uses proper partial windows at
  # boundaries instead of double-counting edge values.
  # For pools with fewer than 8 qualified players, SD is replaced with the floor
  # since the sample variance from tiny pools is unreliable.
  #
  # A season is averaged with its neighbours at its own length. WAR adds up with
  # games played, so the mean of a neighbouring season that was longer or shorter
  # (a strike, a war, the 60-game 2020 season, a change of schedule) is first
  # scaled to this season's number of games. Averaged as they stood, 2020 was held
  # to a mean that was two-thirds full seasons (1.32 WAR for outfielders against
  # 0.62 in 2020 itself), and 2019 and 2021 to one pulled down by 2020.
  # Each season then counts in the average in proportion to its length (its number
  # of games): the mean of a short season rests on fewer games and is noisier, and
  # a season still being played (a few weeks of games after Opening Day) would
  # otherwise count for a third of the average of the last full season and of its
  # own. Until December 2026 the two or three seasons counted equally, and 2020's
  # 60 games weighed as much in 2019's and 2021's average as a full season.
  # Two seasons count as the same length when the most games any club played are
  # within 3% of each other: under one schedule that number moves by a few games
  # from year to year (replayed ties, tie-breakers: 162 to 165 in full seasons
  # since 1961), while the smallest real shortening, the 1972 strike, is 3.8%.
  # Such a neighbour is scaled by 1 and weighs exactly what this season weighs, so
  # an average over seasons of one length is the plain average, to the last bit.
  MIN_POOL_SIZE <- 8
  SAME_LENGTH <- 0.03
  to_length <- function(from, to) { r <- to / from; if_else(abs(r - 1) > SAME_LENGTH, r, 1) }
  # a neighbour's weight relative to this season's: its length over this season's
  length_weight <- function(from, to) 1 / to_length(from, to)
  pos_year_stats <- pos_year_raw %>%
    left_join(season_scale, by = "yearID") %>%
    mutate(scale = coalesce(scale, 1)) %>%
    group_by(position) %>%
    arrange(yearID) %>%
    mutate(
      prev_year = lag(yearID),
      next_year = lead(yearID),
      prev_mean = lag(mean_WAR) * to_length(lag(scale), scale),
      next_mean = lead(mean_WAR) * to_length(lead(scale), scale),
      prev_w = length_weight(lag(scale), scale),
      next_w = length_weight(lead(scale), scale),
      # Only include neighbors if they are exactly 1 year away
      has_prev = !is.na(prev_year) & (yearID - prev_year == 1),
      has_next = !is.na(next_year) & (next_year - yearID == 1),
      mean_WAR = case_when(
        has_prev & has_next ~ (prev_w * prev_mean + mean_WAR + next_w * next_mean) / (prev_w + 1 + next_w),
        has_prev            ~ (prev_w * prev_mean + mean_WAR) / (prev_w + 1),
        has_next            ~ (mean_WAR + next_w * next_mean) / (1 + next_w),
        TRUE                ~ mean_WAR
      ),
      # Use SD floor for tiny pools where sample variance is unreliable
      sd_WAR = if_else(n_players < MIN_POOL_SIZE, NA_real_, sd_WAR)
    ) %>%
    select(-prev_year, -next_year, -prev_mean, -next_mean, -prev_w, -next_w, -has_prev, -has_next) %>%
    ungroup() %>%
    mutate(sd_WAR = pmax(coalesce(sd_WAR, 0), 0.5), donor_scale = scale) %>%
    select(-scale) %>%
    rename(year_ID = yearID)

  # Every position gets a row for every season in the data (a season with no
  # qualified pool borrows the nearest season's stats, its mean scaled to the
  # borrowing season's length) so no line segment is ever dropped for want of a
  # comparison pool. That includes the seasons before a position's first pool: a
  # club's designated hitter is filed on its DH panel for all his seasons there,
  # also those before 1973, when he played the field (Ron Blomberg's 1969-72 as a
  # Yankee are measured against the designated hitters of 1973). Until December
  # 2026 the rows stopped at each position's own first pool, and those seasons'
  # segments were silently left out of the z-score charts.
  all_seasons <- seq(min(pos_year_stats$year_ID), max(pos_year_stats$year_ID))
  pos_year_stats <- pos_year_stats %>%
    group_by(position) %>%
    tidyr::complete(year_ID = all_seasons) %>%
    arrange(year_ID, .by_group = TRUE) %>%
    tidyr::fill(mean_WAR, sd_WAR, n_players, donor_scale, .direction = "downup") %>%
    ungroup() %>%
    left_join(season_scale, by = c("year_ID" = "yearID")) %>%
    mutate(mean_WAR = mean_WAR * to_length(donor_scale, coalesce(scale, 1))) %>%
    select(-donor_scale, -scale)

  message(sprintf("  %d position-years computed (3-yr rolling mean, qualified pools)",
                  nrow(pos_year_stats)))
  pos_year_stats
}

# =============================================================================
# POSTSEASON DATA HELPER
# =============================================================================

# since: NULL, or the first season kept (THE CURRENT CLUB ONLY, above)
get_postseason_data <- function(team_code, since = NULL) {
  sp <- ref_table("SeriesPost") %>%
    mutate(type = case_when(
      round == "WS" ~ "World Series",
      round %in% c("ALCS", "NLCS", "CS") ~ "Pennant/LCS",
      grepl("DS|DIV", round) ~ "Division Series",
      grepl("WC", round) ~ "Wild Card",
      TRUE ~ NA_character_          # Negro League rounds in Lahman: no modern franchise
    )) %>%
    filter(!is.na(type)) %>%
    # Lahman names a "winner" for the 1885 (Chicago-St. Louis) and 1890 (Brooklyn-
    # Louisville) World Series, but both ended 3-3-1: nobody won them.
    mutate(tied = !is.na(wins) & !is.na(losses) & wins == losses)
  best <- bind_rows(
    # every series the club won
    sp %>% filter(!tied) %>% transmute(yearID, team = teamIDwinner, achievement = type),
    # a pennant won without a series: the World Series loser before the LCS era (1969)
    sp %>% filter(type == "World Series", yearID < 1969) %>%
      transmute(yearID, team = teamIDloser, achievement = "Pennant/LCS"),
    # ...and the other club of a tied World Series
    sp %>% filter(tied, type == "World Series") %>%
      transmute(yearID, team = teamIDwinner, achievement = "Pennant/LCS")
  ) %>%
    mutate(franchise = lahman_franchise(team, yearID)) %>%
    filter(!is.na(franchise), franchise == team_code) %>%
    mutate(achievement = factor(achievement, levels = POSTSEASON_LEVELS)) %>%
    group_by(yearID) %>%
    slice_min(achievement, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(yearID, achievement)
  if (is.null(since)) best else best[best$yearID >= since, ]
}
