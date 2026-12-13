# team_position_breakdown.R
# Deep dive into one team's history by position
# Shows all players as ghost lines, top 5 per position highlighted

# Function library only: callers load data with load_war_data() (see the usage
# example at the bottom). Previously this file downloaded the WAR feeds every
# time it was sourced, including once per worker process.

source("franchise_war_functions.R")

# =============================================================================
# TEAM POSITION BREAKDOWN FUNCTION
# =============================================================================

GREY_ONE_SEASON_STAYS <- FALSE     # TRUE draws the single-season stays of players outside the top five too
LONE_SEASON_MIN_WAR <- 2             # a player's only season with the club at a position is drawn (grey) from this much WAR
# THE WIDTH SCALE OF THE Z-SCORE CHARTS: one for the whole site (since December 7, 2026).
# A season's width says how far its WAR stood above the average of its position that
# year, in standard deviations (z), and a season at a given z is as wide on every club's
# chart, in both WAR sources and on both y scales. Until then the scale had no limits of
# its own, so every chart stretched from its own lowest to its own highest season: the
# widest season of a chart was 5 mm wide whether it stood at +3.3 or at +4 (20 of the 60
# club-and-source charts had no season at +4).
#   Z_WIDTH_LIMITS: the z drawn thinnest and the z drawn widest. A season below the
#     average (34% of the 23,189 top-player seasons of December 2026) is drawn as an
#     average one, and one above +4 (136 of them, 0.6%; the 99th percentile is +3.65) as
#     +4. The cap is deliberate: the few seasons beyond it, up to +9.8, are mostly
#     starters' seasons of a pitcher filed under relief with his club (Wilbur Wood 1971),
#     and a scale that reached them would flatten every other season on the site.
#   Z_WIDTH_RANGE: the widths, in mm, of those two ends (as they were before).
# generate_team_position_plot() stops if a season would fall outside the limits (ggplot
# drops such a segment without a word), and pipeline_checks.R checks that every z-score
# team chart carries the same five width keys.
Z_WIDTH_LIMITS <- c(0, 4)
Z_WIDTH_RANGE <- c(0.3, 5)
Z_WIDTH_BREAKS <- c(0, 1, 2, 3, 4)
Z_WIDTH_LABELS <- c("Avg", "+1σ", "+2σ", "+3σ", "+4σ")
# The three keys of the line legend, in its order (the first row of the legend)
TOP_KEY <- "Top 5 (Team WAR)"
GAP_KEY <- "Best in Gap Years (2+ yr)"
OTHER_KEY <- "Other players (2+ years or 2+ WAR in one year)"

generate_team_position_plot <- function(
    war_batting,
    war_pitching, 
    team_code,
    team_name = NULL,
    top_n = 5,
    include_dh = TRUE,
    log_scale = FALSE,
    show_postseason = FALSE,
    variable_width = FALSE,
    pos_year_stats = NULL,
    show_awards = FALSE,
    award_data = NULL,
    layer_marks = FALSE,     # TRUE for the site's SVGs: see SWITCHABLE LAYERS in franchise_war_functions.R
    name_spots = NULL,       # where to write the gap-year names instead of the default spots: see settle_team_chart()
    label_record = NULL,     # note where the labels are drawn, under this key (label_repair.R)
    label_spots = NULL,      # where to draw each top player's label instead of laying them out: see settle_team_chart()
    since = NULL,            # the current club only: the first season counted (THE CURRENT CLUB ONLY in franchise_war_functions.R); NULL: every season
    label_nudge = NULL,      # where ggrepel starts each label, in axis units above the end of its line; NULL: TOP_NUDGE
    label_room = NULL        # the axis units the y axis keeps above the highest of those ends, whatever label_nudge is; NULL: the axis
                             # reaches as far as the labels start (TOP_NUDGE above). See SEVERAL LAYOUTS OF A TEAM CHART below
) {
  
  # Get team name if not provided
  if (is.null(team_name)) {
    team_name <- team_code
  }
  
  # Where each player is filed is decided per franchise, by the rules both chart
  # families share (POSITIONS in franchise_war_functions.R): a batting row already
  # carries the position its player played most for this club (primary_pos); DH
  # and starter or reliever come from the same per-club tables the grid uses.
  # A player is a DH for this franchise if his DH games for it exceed half his
  # games in the field for it, i.e. more than a third of his games there were at
  # DH. (The comment here and the About page used to say "more DH than field
  # games", which is not what the rule does.)
  # The current club only: the franchise's seasons before `since` are left out of the WAR
  # rows and of the tables that file a player (cut), and its batters are filed again on the
  # seasons left. With since = NULL nothing here runs and every table is read whole.
  cut <- club_cut(team_code, since)
  if (!is.null(cut)) {
    kept <- function(d) d[which(franchise_map(d$team_ID, d$year_ID) == team_code & d$year_ID >= since), ]
    war_batting <- add_positions(kept(war_batting) %>% select(-any_of(c("primary_pos", "career_pos"))), cut)
    war_pitching <- kept(war_pitching)
  }
  dh_players <- club_dh_players(cut) %>%
    filter(franchise == team_code) %>%
    select(playerID, is_primary_dh)

  # Starter or reliever by his games for this franchise
  pitcher_type <- club_pitcher_roles(cut) %>%
    filter(franchise == team_code) %>%
    select(playerID, pitcher_role)

  # Combine batting and pitching data
  common_cols <- c("year_ID", "player_ID", "name_common", "team_ID", "WAR", "primary_pos", "player_type")
  
  war_all <- bind_rows(
    war_batting %>% select(all_of(common_cols)),
    war_pitching %>% select(all_of(common_cols))
  )
  
  # Filter to this franchise and clean
  team_data <- war_all %>%
    mutate(franchise = franchise_map(team_ID, year_ID)) %>%
    filter(franchise == team_code, !is.na(WAR), !is.na(primary_pos)) %>%
    # Join DH info
    left_join(dh_players, by = c("player_ID" = "playerID")) %>%
    # Join pitcher type (SP/RP)
    left_join(pitcher_type, by = c("player_ID" = "playerID")) %>%
    # Consolidate OF positions and assign DH, split P into SP/RP. The DH rule
    # applies to a player's batting only: a two-way player's pitching WAR
    # belongs on the SP/RP panel, not the DH panel.
    mutate(position = case_when(
      include_dh & player_type == "batter" & !is.na(is_primary_dh) ~ "DH",
      primary_pos %in% c("LF", "CF", "RF") ~ "OF",
      primary_pos == "P" & pitcher_role == "RP" ~ "RP",
      primary_pos == "P" ~ "SP",
      TRUE ~ primary_pos
    )) %>%
    # Keep standard positions
    filter(position %in% c("C", "1B", "2B", "SS", "3B", "OF", "DH", "SP", "RP"))
  
  # The team's first and latest seasons (the x axis runs from the start of the first
  # to a year past the end of the latest, so end labels fit)
  start_year <- min(team_data$year_ID)
  end_year <- max(team_data$year_ID)
  
  # Aggregate by player-position-year (handles multiple stints)
  team_agg <- team_data %>%
    group_by(player_ID, name_common, position, year_ID) %>%
    summarise(WAR = sum(WAR, na.rm = TRUE), .groups = "drop")
  
  # Calculate cumulative WAR by player-position
  # Also identify "stints" - continuous runs of years with the team
  team_cum <- team_agg %>%
    group_by(player_ID, position) %>%
    arrange(year_ID) %>%
    mutate(
      cumWAR = cumsum(WAR),
      max_year = max(year_ID),
      total_WAR = sum(WAR),
      # Detect gaps: if year jumps by more than 1, start a new stint
      year_gap = year_ID - lag(year_ID, default = first(year_ID)),
      stint = cumsum(year_gap > 1)
    ) %>%
    ungroup() %>%
    # Create unique stint ID for grouping lines
    mutate(stint_id = paste(player_ID, position, stint, sep = "_"))
  
  # Identify top N players per position
  top_players <- team_cum %>%
    group_by(position, player_ID) %>%
    summarise(
      total_WAR = sum(WAR, na.rm = TRUE),
      years_played = n_distinct(year_ID),
      .groups = "drop"
    ) %>%
    filter(years_played >= 2) %>%
    group_by(position) %>%
    slice_max(order_by = total_WAR, n = top_n) %>%   # a tie for the last place shows every tied player
    ungroup() %>%
    mutate(is_top = TRUE) %>%
    select(position, player_ID, is_top)
  
  team_cum <- team_cum %>%
    left_join(top_players, by = c("position", "player_ID")) %>%
    mutate(is_top = replace_na(is_top, FALSE))
  
  # For years where no top-5 player is active, identify the "best ghost"
  # First: find which years have at least one top player active per position
  years_with_top <- team_cum %>%
    filter(is_top) %>%
    distinct(position, year_ID)
  
  # Find the best non-top player in years WITHOUT a top player
  best_ghosts <- team_cum %>%
    filter(!is_top) %>%
    anti_join(years_with_top, by = c("position", "year_ID")) %>%
    group_by(position, year_ID) %>%
    slice_max(order_by = cumWAR, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(is_best_ghost = TRUE) %>%
    select(position, year_ID, player_ID, is_best_ghost)
  
  team_cum <- team_cum %>%
    left_join(best_ghosts, by = c("position", "year_ID", "player_ID")) %>%
    mutate(is_best_ghost = replace_na(is_best_ghost, FALSE))
  
  # A "best ghost" line covers only consecutive seasons in which the player was
  # the best non-top player; a single such season is not highlighted (it is part
  # of his grey line if his stay was two seasons or more, and not drawn if it was
  # the only one).
  ghost_runs <- team_cum %>%
    filter(is_best_ghost) %>%
    group_by(position, player_ID) %>%
    arrange(year_ID, .by_group = TRUE) %>%
    mutate(ghost_run = cumsum(c(1, diff(year_ID)) > 1),
           ghost_run_id = paste(player_ID, position, ghost_run, sep = "_")) %>%
    group_by(ghost_run_id) %>%
    mutate(ghost_run_len = n()) %>%
    ungroup() %>%
    select(position, player_ID, year_ID, ghost_run_id, ghost_run_len)
  team_cum <- team_cum %>% left_join(ghost_runs, by = c("position", "player_ID", "year_ID"))
  
  # Order positions — filter first, set factor AFTER z-score join
  position_order <- c("C", "1B", "2B", "SS", "3B", "OF", "DH", "SP", "RP")
  positions_with_data <- intersect(position_order, unique(team_cum$position))
  team_cum <- team_cum %>%
    filter(position %in% positions_with_data)
  
  team_color <- primary_colors[[team_code]]
  if (is.null(team_color)) team_color <- "#333333"
  ghost_highlight_color <- secondary_colors[[team_code]]
  if (is.null(ghost_highlight_color)) ghost_highlight_color <- "#C4CED4"
  
  # Player category
  team_cum <- team_cum %>%
    mutate(player_category = case_when(
      is_top ~ TOP_KEY,
      is_best_ghost ~ GAP_KEY,
      TRUE ~ "Other Players"
    ))
  
  # --- Z-score width for top players ---
  top_segments <- NULL
  if (variable_width && !is.null(pos_year_stats)) {
    team_cum <- team_cum %>%
      left_join(pos_year_stats, by = c("position", "year_ID")) %>%
      mutate(
        war_zscore = (WAR - mean_WAR) / sd_WAR,
        war_zscore_clamped = pmin(pmax(war_zscore, Z_WIDTH_LIMITS[1]), Z_WIDTH_LIMITS[2])
      )
    
    # One segment per season of a top player, across that season's own year (see
    # SEASONS ON THE YEAR AXIS in franchise_war_functions.R) and as wide as its
    # z-score. Every season has one: a season without a width would be a hole in
    # the line, so that is an error, not a skip.
    top_segments <- team_cum %>%
      filter(is_top) %>%
      mutate(width_z = war_zscore_clamped)
    if (anyNA(top_segments$width_z)) {
      missing <- top_segments %>% filter(is.na(width_z)) %>% distinct(position, year_ID)
      stop("no z-score for ", nrow(missing), " position-season(s) on the ", team_code, " breakdown, e.g. ",
           paste(head(paste(missing$position, missing$year_ID), 5), collapse = ", "))
    }
    # the scale is the site's, with fixed limits: a width outside them would be dropped
    # from the chart without a word
    if (any(top_segments$width_z < Z_WIDTH_LIMITS[1] | top_segments$width_z > Z_WIDTH_LIMITS[2]))
      stop("a season's width lies outside the site's width scale on the ", team_code, " breakdown")
    top_segments <- top_segments %>%
      mutate(position = factor(position, levels = positions_with_data))
  }
  
  # Set position factor levels AFTER z-score join
  team_cum <- team_cum %>%
    mutate(position = factor(position, levels = positions_with_data))
  
  # --- Award markers ---
  award_markers <- NULL
  if (show_awards && !is.null(award_data)) {
    award_markers <- team_cum %>%
      filter(is_top) %>%
      inner_join(award_data, by = c("player_ID" = "playerID", "year_ID" = "yearID"),
                 relationship = "many-to-many") %>%
      filter(award %in% c("MVP", "CYA", "AS"),
             is.na(award_franchise) | award_franchise == team_code) %>%
      # a marker sits on its season's tick, halfway up that season's rise
      mutate(
        award = factor(award, levels = c("MVP", "CYA", "AS")),
        position = factor(position, levels = positions_with_data),
        cumWAR = season_mid_y(cumWAR - WAR, cumWAR, log_scale)
      )
  }
  
  # --- Postseason data (using shared helper) ---
  postseason_data <- NULL
  if (show_postseason) {
    postseason_data <- get_postseason_data(team_code, since)
  }
  
  # Create the plot. Every line is drawn season by season, each season a rise
  # across its own year (season_path(); see SEASONS ON THE YEAR AXIS in
  # franchise_war_functions.R).
  # Players outside the top five: one thin grey line per stay (an unbroken run of
  # seasons), through every season of it. A stretch in which the player was the
  # best in gap years is drawn over it in colour below. (Until December 2026 the
  # grey line left those seasons out and cut straight across them.)
  # A stay of ONE season is drawn in two cases (since December 7, 2026):
  #  - the player has another stay with the club at this position (a return, or
  #    two separate seasons): it is part of his line there, in the same style as
  #    the rest of it, and nothing joins the stays (the page's hover does);
  #  - it is his only season here and was worth LONE_SEASON_MIN_WAR or more.
  # The other one-season stays are not drawn: there are 400 to 1,200 of them per
  # club, and as rises along the zero line they did nothing but thicken it (all of
  # them were drawn for one day, in the build of December 4, 2026; from then until
  # December 7 none was, which left a return like Gerrit Cole's 2026 off the
  # Yankees' page). The y axis reaches as far as the lowest and highest of every
  # season, drawn or not (expand_limits), so that this rule moves nothing else.
  team_cum <- team_cum %>%
    group_by(stint_id) %>% mutate(stint_len = n()) %>%
    group_by(player_ID, position) %>% mutate(n_stints = n_distinct(stint_id),
                                             has_gap_run = any(is_best_ghost & ghost_run_len >= 2, na.rm = TRUE)) %>%
    ungroup() %>%
    # a one-season stay of a player with another stay here; where he was the best in a
    # gap year in it and has a gap-year run of two seasons or more here, it is drawn
    # like that run (the "same style as the rest of his line")
    mutate(one_season_return = !is_top & stint_len == 1 & n_stints > 1,
           gap_return = one_season_return & is_best_ghost & has_gap_run)
  grey_stints <- team_cum %>% filter(!is_top) %>%
    filter(stint_len >= 2 | GREY_ONE_SEASON_STAYS | one_season_return | WAR >= LONE_SEASON_MIN_WAR)
  p <- ggplot(team_cum, aes(x = year_ID, y = cumWAR)) +
    geom_line(
      data = season_path(grey_stints, "stint_id", "cumWAR"),
      # the colour is the legend's third key (gray75 in the scale below), so the legend
      # draws that key as these lines are drawn: this width, at half strength
      aes(x = px, y = py, group = stint_id, color = !!OTHER_KEY),
      linewidth = 0.3, alpha = 0.5
    ) +
    expand_limits(y = range(c(team_cum$cumWAR, team_cum$cumWAR - team_cum$WAR)))
  
  # Postseason vertical lines
  if (show_postseason && !is.null(postseason_data) && nrow(postseason_data) > 0) {
    # the title with an asterisk (franchise_war_functions.R): once on the page, in the top panel
    title_asterisks <- asterisk_rows(postseason_data, team_code) %>%
      mutate(position = factor(positions_with_data[1], levels = positions_with_data))
    p <- p + switchable("postseason", layer_marks, geom_vline(
      data = postseason_data,
      aes(xintercept = yearID, linetype = achievement),
      alpha = 0.35, linewidth = 0.4,
      key_glyph = "path"     # horizontal key: dashed, dotted and dot-dash can be told apart
    ), if (nrow(title_asterisks) > 0) asterisk_layer(title_asterisks)) +
    postseason_linetype_scale()
  }
  
  # Best ghost lines: only runs of 2+ consecutive seasons, as the legend says.
  # A single-season best is not highlighted (see ghost_runs above), except a
  # one-season return of a player who has such a run here (gap_return above): it
  # is drawn like the run and, being one season, gets no name of its own.
  # Each line layer draws the key of its own kind of line in the colour legend, as it
  # draws the line (ggplot's default: a layer shows in the legends of what it maps, for
  # the values it holds). Until December 7, 2026 they were forced into every key of the
  # colour legend (show.legend = TRUE for colour), so each key was two lines, one on the other.
  p <- p + geom_line(
    data = season_path(filter(team_cum, is_best_ghost, ghost_run_len >= 2 | gap_return), "ghost_run_id", "cumWAR"),
    aes(x = px, y = py, group = ghost_run_id, color = player_category),
    linewidth = 0.7
  )

  # A gap-year player's years away between two of his gap-year runs,
  # joined like a top player's (light dashes at his total, since 2026-12-09); his runs get one name
  gap_away <- team_cum %>%
    filter(!is_top) %>%
    group_by(position, player_ID) %>%
    # a season drawn in the gap-year style: part of a run of 2+, or a one-season return drawn like one (gap_return)
    mutate(drawn_gap = is_best_ghost & (ghost_run_len >= 2 | gap_return),
           gb = vapply(year_ID, function(y) any(drawn_gap & year_ID < y, na.rm = TRUE), TRUE),
           ga = vapply(year_ID, function(y) any(drawn_gap & year_ID >= y, na.rm = TRUE), TRUE)) %>%
    ungroup() %>%
    filter(year_gap > 1, gb, ga) %>%
    mutate(away_from = year_ID - year_gap + SEASON_HALF, away_to = year_ID - SEASON_HALF, away_y = cumWAR - WAR) %>%
    filter(away_from < away_to)
  if (nrow(gap_away) > 0) {
    p <- p + geom_segment(
      data = gap_away,
      aes(x = away_from, xend = away_to, y = away_y, yend = away_y, color = !!GAP_KEY),
      linewidth = 0.4, linetype = "22", alpha = 0.45, show.legend = FALSE
    )
  }

  # Top players: z-score segments or constant lines
  if (!is.null(top_segments) && nrow(top_segments) > 0) {
    p <- p + geom_segment(
      data = top_segments,
      aes(x = year_ID - SEASON_HALF, xend = year_ID + SEASON_HALF, y = cumWAR - WAR, yend = cumWAR,
          linewidth = width_z, color = player_category),
      lineend = "round", linejoin = "round"
    ) +
    scale_linewidth_continuous(
      name = "Positional Dominance (σ)",        # was "(σ above mean)": see the legend note at guides() below
      # one scale for every chart of the site: see THE WIDTH SCALE OF THE Z-SCORE CHARTS
      limits = Z_WIDTH_LIMITS,
      range = Z_WIDTH_RANGE,
      breaks = Z_WIDTH_BREAKS,
      labels = Z_WIDTH_LABELS
    )
  } else {
    # A one-season stint (a one-year return, a season before or after military
    # service, the 2020 opt-outs) is a line like any other: that season's rise.
    # (It was a dot from November to December 2026, when a season was a point.)
    p <- p + geom_line(
      data = season_path(filter(team_cum, is_top), "stint_id", "cumWAR"),
      aes(x = px, y = py, group = stint_id, color = player_category),
      linewidth = 1.2
    )
  }

  # Years away from the club, top players only: a light dashed line carries his total,
  # flat, from the end of the season he left to the start of the season he came back,
  # so his stays read as one line with one label (EXPERIMENT 2026-12-09: until then
  # nothing joined the stays and each stay had a label of its own).
  top_away <- team_cum %>%
    filter(is_top, year_gap > 1) %>%
    mutate(away_from = year_ID - year_gap + SEASON_HALF, away_to = year_ID - SEASON_HALF,
           away_y = cumWAR - WAR) %>%
    filter(away_from < away_to)
  if (nrow(top_away) > 0) {
    p <- p + geom_segment(
      data = top_away,
      aes(x = away_from, xend = away_to, y = away_y, yend = away_y, color = player_category),
      linewidth = 0.5, linetype = "22", alpha = 0.45, show.legend = FALSE
    )
  }

  # Award markers
  if (!is.null(award_markers) && nrow(award_markers) > 0) {
    p <- p + switchable("awards", layer_marks, geom_point(
      data = award_markers,
      aes(shape = award, size = award, fill = award),
      color = "black", stroke = 0.5
    )) +
    scale_shape_manual(name = "Awards", labels = AWARD_LABELS,
      values = c("MVP" = 23, "CYA" = 24, "AS" = 21)) +
    scale_size_manual(name = "Awards", labels = AWARD_LABELS,
      values = c("MVP" = 4, "CYA" = 4, "AS" = 1.5)) +
    scale_fill_manual(name = "Awards", labels = AWARD_LABELS,
      values = c("MVP" = "gold", "CYA" = "gold", "AS" = "gray80"))
  }
  
  # --- Labels: the top players' (ggrepel) and the names of the gap-year runs ---
  y_tr  <- if (log_scale) function(y) asinh(y / 2) else identity   # WAR -> the y axis's own units
  y_inv <- if (log_scale) function(t) 2 * sinh(t) else identity
  # One label per top player, at the end of his last season here (his stays are
  # joined by the dashed line above). ggrepel places it: nudged up by TOP_NUDGE axis
  # units, then moved off whatever it hits.
  TOP_NUDGE <- 2
  top_labels <- team_cum %>%
    filter(is_top) %>%
    group_by(position, player_ID) %>%
    filter(year_ID == max(year_ID)) %>%
    ungroup() %>%
    mutate(lx = year_ID + SEASON_HALF, ly = cumWAR)
  # Rough sizes, to reason about where text will land before anything is drawn: a
  # panel is about 176 points tall and 1400 wide, and both axes get ggplot's usual
  # 5% of room at each end. The y axis reaches from the lowest point drawn to the
  # highest, and the nudged label positions count as points (on the log scale two
  # axis units are a good part of the panel's height).
  drawn_y <- c(team_cum$cumWAR, team_cum$cumWAR - team_cum$WAR)     # every season of every player (see expand_limits above)
  axis_lo <- min(y_tr(drawn_y), na.rm = TRUE)
  # label_room: the axis reaches that far above the highest label point and no further, and a
  # label starts label_nudge above its point but never above that (so the start of a label
  # never stretches the axis, and two layouts of the chart have the same axis)
  top_room <- if (is.null(label_room)) TOP_NUDGE else label_room
  label_top <- if (nrow(top_labels) == 0) NA_real_ else max(y_tr(top_labels$ly)) + top_room
  start_nudge <- if (is.null(label_nudge) && is.null(label_room)) TOP_NUDGE else
    pmax(0, pmin(if (is.null(label_nudge)) TOP_NUDGE else label_nudge, label_top - y_tr(top_labels$ly)))
  axis_hi <- max(c(y_tr(drawn_y), y_tr(top_labels$ly) + top_room), na.rm = TRUE)
  y_per_pt <- (axis_hi - axis_lo) * 1.1 / 176                               # axis units per point
  x_per_pt <- (end_year + 1 + 2 * SEASON_HALF - start_year) * 1.1 / 1400    # years per point
  # ...so this is roughly the box each of those labels will fill (about 3.55 points
  # a letter at this size, 11 points tall)
  top_boxes <- top_labels %>%
    transmute(position = as.character(position), cx = lx, ct = y_tr(ly) + min(TOP_NUDGE, top_room),
              half_w = (nchar(name_common) * 3.55 + 5) / 2 * x_per_pt, half_h = 5.5 * y_per_pt)

  # The names of the gap-year runs. One name per run, written upward, so every run
  # has its name and the name stands on its own line. (Until December 2026 ggrepel
  # laid the names out flat beside each run's last season: they crowded the panel,
  # and the ones it found no room for were left out, 47 runs on the
  # Baseball-Reference linear charts.) The names are a switchable layer.
  # Where a name goes (name_candidates() and line_span() are below this function):
  #  - over the middle of its run, starting just above the line at that spot;
  #  - but not on a season in which the club has a postseason line, which would run
  #    through the name: half a season to one side instead;
  #  - and not where a top player's label is expected: then over the nearest spot
  #    along the run that is clear, or failing that below the line, ending just
  #    under it, or failing that over the middle but starting above that label;
  #  - never reaching above or below the ends of the y axis, so that no name
  #    stretches the axis for the whole chart.
  NAME_GAP_PT <- 4                                   # clear of the line by this much
  NAME_HALF_PT <- 3.6                                # half the width of a name's box
  name_len_pt <- function(name) nchar(name) * 2.9 + 4
  postseason_years <- if (is.null(postseason_all <- get_postseason_data(team_code, since)) || nrow(postseason_all) == 0) numeric(0) else postseason_all$yearID
  runs <- team_cum %>%
    filter(is_best_ghost, ghost_run_len >= 2) %>%
    group_by(position, ghost_run_id) %>%
    arrange(year_ID, .by_group = TRUE) %>%
    summarise(name_common = first(name_common), player_ID = first(player_ID),
              first_year = first(year_ID), last_year = last(year_ID),
              # the run's line: where its first season starts, then where each season ends
              path_x = list(c(first(year_ID) - SEASON_HALF, year_ID + SEASON_HALF)),
              path_t = list(y_tr(c(first(cumWAR) - first(WAR), cumWAR))),
              .groups = "drop") %>%
    # one name per player and position, on his longest gap-year run (the last of equals)
    group_by(position, player_ID) %>%
    arrange(desc(last_year - first_year), desc(last_year), .by_group = TRUE) %>%
    slice(1) %>%
    ungroup()
  place_name <- function(pos, first_year, last_year, path_x, path_t, name) {
    len <- name_len_pt(name) * y_per_pt
    boxes <- top_boxes[top_boxes$position == pos, , drop = FALSE]
    clear <- function(x, lo, hi) !any(abs(boxes$cx - x) < boxes$half_w + (NAME_HALF_PT + 1) * x_per_pt &
                                      lo < boxes$ct + boxes$half_h + 2 * y_per_pt &
                                      hi > boxes$ct - boxes$half_h - 2 * y_per_pt)
    xs <- name_candidates(first_year, last_year, postseason_years)
    spot <- function(x, side) {                      # where the name would start (above) or end (below) at x
      span <- line_span(path_x, path_t, x, NAME_HALF_PT * x_per_pt)
      if (side == "above") span[2] + NAME_GAP_PT * y_per_pt else span[1] - NAME_GAP_PT * y_per_pt
    }
    extent <- function(t, side) if (side == "above") c(t, t + len) else c(t - len, t)
    on_axis <- function(e) e[1] >= axis_lo && e[2] <= axis_hi
    for (side in c("above", "below")) for (x in xs) {
      t <- spot(x, side); e <- extent(t, side)
      if (on_axis(e) && clear(x, e[1], e[2])) return(data.frame(name_x = x, name_t = t, name_side = side))
    }
    # no clear spot beside the run: over the first choice, starting above the label(s) in the way
    x <- xs[1]; t <- spot(x, "above")
    for (i in 1:5) {
      hit <- boxes[abs(boxes$cx - x) < boxes$half_w + (NAME_HALF_PT + 1) * x_per_pt &
                   t < boxes$ct + boxes$half_h + 2 * y_per_pt & t + len > boxes$ct - boxes$half_h - 2 * y_per_pt, , drop = FALSE]
      if (nrow(hit) == 0) break
      t <- max(hit$ct + hit$half_h) + 3 * y_per_pt
    }
    if (clear(x, t, t + len) && on_axis(c(t, t + len))) return(data.frame(name_x = x, name_t = t, name_side = "above"))
    # nothing clear at all: beside the line at the first choice (settle_team_chart() takes it from there)
    side <- if (on_axis(extent(spot(x, "above"), "above")) || !on_axis(extent(spot(x, "below"), "below"))) "above" else "below"
    data.frame(name_x = x, name_t = spot(x, side), name_side = side)
  }
  spot <- if (nrow(runs) == 0) data.frame(name_x = numeric(0), name_t = numeric(0), name_side = character(0)) else
    bind_rows(Map(place_name, as.character(runs$position), runs$first_year, runs$last_year, runs$path_x, runs$path_t, runs$name_common))
  gap_names <- bind_cols(runs, spot)
  # That rule works from where a label is expected. ggrepel decides where the labels
  # really go only when the chart is drawn, so settle_team_chart() draws it, sees
  # where they went and hands back better spots for the names (and, where a name
  # has no room beside its line because of a label, a new place for that label).
  if (!is.null(name_spots)) {
    gap_names <- gap_names %>%
      left_join(name_spots %>% select(ghost_run_id, new_x = name_x, new_t = name_t, new_side = name_side), by = "ghost_run_id") %>%
      mutate(name_x = coalesce(new_x, name_x), name_t = coalesce(new_t, name_t), name_side = coalesce(new_side, name_side)) %>%
      select(-new_x, -new_t, -new_side)
  }
  # a name is written upward either way; one below its run ends at its anchor instead of starting there
  gap_names <- gap_names %>% mutate(name_y = y_inv(name_t), name_hjust = if_else(name_side == "above", 0, 1))
  # The top players' labels: laid out by ggrepel, or drawn where settle_team_chart() says
  if (!is.null(label_spots)) {
    top_labels <- top_labels %>% left_join(label_spots %>% select(stint_id, fx, fy), by = "stint_id")
    if (anyNA(top_labels$fx)) stop("label_spots has no place for ", sum(is.na(top_labels$fx)), " label(s)")
  }

  # Color scale + labels
  p <- p +
    scale_color_manual(name = NULL,
      # the legend's order: the top five first, then the gap years (alphabetical until December 7, 2026)
      breaks = c(TOP_KEY, GAP_KEY, OTHER_KEY),
      values = setNames(c(team_color, ghost_highlight_color, "gray75"), c(TOP_KEY, GAP_KEY, OTHER_KEY))
    ) +
    # the names first and the top players' labels over them: should the two still
    # touch after settle_team_chart(), it is the label that stays whole
    switchable("names", layer_marks, geom_label(
      data = gap_names,
      aes(x = name_x, y = name_y, label = name_common, hjust = name_hjust),
      angle = 90, vjust = 0.5,
      colour = ghost_highlight_color, size = 2, fill = alpha("white", 0.8),
      linewidth = 0, label.padding = unit(0.06, "lines")
    )) +
    switchable("labels", layer_marks, geom_label_placed(
      data = top_labels,
      mapping = if (is.null(label_spots)) aes(x = lx, y = ly, label = name_common) else
        aes(x = lx, y = ly, label = name_common, fx = fx, fy = fy),
      color = team_color,
      size = 2.5, fill = alpha("white", 0.9), label.size = 0,
      segment.size = 0.3, segment.alpha = 0.5,
      # (max.overlaps and max.time: see the grid's label layer in franchise_war_functions.R)
      max.overlaps = Inf, max.time = 5, nudge_y = start_nudge, box.padding = 0.2, seed = LABEL_SEED, record = label_record
    )) +
    ggh4x::facet_wrap2(~ position, ncol = 1, axes = "x") +
    # from the start of the first season to a year past the end of the latest one
    coord_cartesian(xlim = c(start_year - SEASON_HALF, end_year + SEASON_HALF + 1)) +
    scale_x_continuous(
      breaks = seq(ceiling(start_year / 10) * 10, floor(end_year / 10) * 10, 10)
    )
  if (!is.null(label_room) && nrow(top_labels) > 0) p <- p + expand_limits(y = y_inv(label_top))
  
  if (log_scale) {
    p <- p + scale_y_continuous(
      trans = "pseudo_log",
      breaks = c(0, 5, 10, 20, 50, 100, 150)
    )
  }
  
  # Build subtitle
  subtitle_parts <- paste0("Top ", top_n, " players per position highlighted")
  if (!is.null(top_segments) && nrow(top_segments) > 0) {
    subtitle_parts <- paste0(subtitle_parts, " | Line width = positional dominance (σ)")
  }
  
  p <- p +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.justification = "left",
      legend.box = "horizontal",
      legend.box.just = "left",
      # the legend is two rows since December 7, 2026 (two_row_legend() below): the rows'
      # heights and the room under them are set there, in LEGEND_ROW_PT and LEGEND_BELOW_PT
      legend.margin = margin(0, 0, 0, 0),
      legend.key.height = unit(LEGEND_KEY_PT, "pt"),
      legend.box.spacing = unit(LEGEND_BELOW_PT, "pt"),
      legend.spacing.x = unit(0.6, "cm"),
      legend.key.width = unit(1.6, "cm"),
      panel.spacing = unit(0.8, "lines"),
      strip.text = element_text(face = "bold", size = 13),
      axis.text = element_text(size = 8),
      panel.grid.major = element_line(color = "gray92", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 11, color = "#666")
    ) +
    # The four legends share one row, 1,440 points wide. With every legend at the
    # 1.6 cm key width the postseason line styles need, the row ran off the right edge
    # of the z-score charts whenever both overlays were on (the +1σ to +4σ keys were cut
    # off), and every chart carries both overlays now. The award keys are points and
    # the width keys plain lines, so those two legends get narrower keys; the
    # postseason keys keep their 1.6 cm. The width keys went from 1 cm to 0.7 cm when the
    # award keys were spelled out ("Cy Young", "All Star": 37 pt more), which put the
    # +4σ label 12 pt past the edge; at 0.7 cm the row ends 30 pt inside it.
    guides(
      # the three line keys at the widths of the constant-width charts' lines (a z-score
      # chart's top-five lines have every width; its key is drawn at this one too)
      color = guide_legend(order = 1, override.aes = list(linewidth = c(1.2, 0.7, 0.3))),
      linetype = guide_legend(order = 2),
      shape = guide_legend(order = 3, theme = theme(legend.key.width = unit(0.6, "cm"))),
      size = guide_legend(order = 3, theme = theme(legend.key.width = unit(0.6, "cm"))),
      fill = guide_legend(order = 3, theme = theme(legend.key.width = unit(0.6, "cm"))),
      linewidth = guide_legend(order = 4, theme = theme(legend.key.width = unit(0.7, "cm")))
    ) +
    labs(
      title = paste0(team_name, " — Cumulative WAR by Position"),
      subtitle = paste0(subtitle_parts, " (", start_year, "-Present)"),
      x = "Year", y = "Cumulative WAR",
      caption = paste0("Source: ", war_source_label(), " WAR + Lahman")
    )
  
  p <- two_row_legend(p)

  # Attach position count for dynamic sizing, and the top-N lists per position
  attr(p, "n_positions") <- length(positions_with_data)
  attr(p, "meta") <- list(
    max_year = end_year, caption = paste0("Source: ", war_source_label(), " WAR + Lahman"),
    n_top = sum(top_players$is_top),
    postseason_years = if (!is.null(postseason_data) && nrow(postseason_data) > 0) sort(unique(postseason_data$yearID)) else NULL,
    postseason_max_year = if (!is.null(postseason_data) && nrow(postseason_data) > 0) max(postseason_data$yearID) else NULL,
    # how many elements each switchable layer draws (the validator counts them in the
    # file); a postseason line is drawn once in every panel
    layers = list(
      awards = if (!is.null(award_markers)) nrow(award_markers) else 0L,
      postseason = (if (!is.null(postseason_data)) nrow(postseason_data) else 0L) * length(positions_with_data),
      names = nrow(gap_names), labels = nrow(top_labels)))
  attr(p, "gap_names") <- gap_names %>% mutate(position = as.character(position))
  attr(p, "label_rows") <- top_labels %>% transmute(stint_id, position = as.character(position), label = name_common)
  attr(p, "name_geometry") <- list(gap_pt = NAME_GAP_PT, postseason_years = postseason_years)
  # every season of every player of the chart at each position, the one-season stays the
  # chart does not draw included: the years and WAR the page's tooltip gives for a player
  # (tag_svg.R; his labels and gap-year names are read from the label layers themselves)
  attr(p, "hover_seasons") <- p$data %>%
    mutate(panel = as.character(position)) %>%
    group_by(player_ID, panel, year_ID) %>%
    summarise(WAR = sum(WAR), name = first(name_common), .groups = "drop")
  attr(p, "top_players") <- team_cum %>%
    filter(is_top) %>%
    group_by(position, player_ID, name_common) %>%
    summarise(total_WAR = round(sum(WAR), 1), first_year = min(year_ID),
              last_year = max(year_ID), .groups = "drop") %>%
    arrange(position, desc(total_WAR))
  
  return(p)
}

# =============================================================================
# THE LEGEND IN TWO ROWS
# =============================================================================
# Row 1: the line legend (the three kinds of line). Row 2: every other legend (Postseason,
# Awards, the line-width legend of the z-score charts), side by side as before. ggplot lays
# the legends of one side out in one row or one column, so the plot's guides are given a
# box of their own making: the first legend (order = 1, the colour legend) over the others.
#
# The two rows take exactly the room the one row and the space under it took (a row of
# 22.3448 pt, the 17.34 pt key and 5 pt under it, and 11 pt of space to the panels:
# LEGEND_BLOCK_PT), so nothing under the legend moved when the second row came: every
# panel, line, label and axis of a team chart stands where it stood. The keys are 13 pt
# high instead of 17.34.
LEGEND_BLOCK_PT <- 22.3448 + 11     # one row and the space under it, until December 7, 2026
LEGEND_BELOW_PT <- 3                # the space under the two rows
LEGEND_ROW_PT <- (LEGEND_BLOCK_PT - LEGEND_BELOW_PT) / 2
LEGEND_KEY_PT <- 13

two_row_legend <- function(p) {
  one_row <- p$guides
  p$guides <- ggproto(NULL, one_row,
    package_box = function(self, grobs, position, theme) {
      if (position != "top" || !is.list(grobs) || length(grobs) < 2 || !all(vapply(grobs, inherits, logical(1), "gtable")))
        return(ggproto_parent(one_row, self)$package_box(grobs, position, theme))
      # a row: its legends side by side from the left, in a cell LEGEND_ROW_PT high
      spacing <- grid::convertWidth(theme$legend.spacing.x, "cm")
      row_of <- function(legends) {
        widths <- do.call(grid::unit.c, lapply(legends, function(g) sum(g$widths)))
        legends <- lapply(legends, function(g) grid::editGrob(g, vp = grid::viewport(x = 0, y = 1, just = c("left", "top"),
                                                                                    width = sum(g$widths), height = sum(g$heights))))
        row <- gtable::gtable_row("legend-row", grobs = legends, widths = widths, height = grid::unit(LEGEND_ROW_PT, "pt"))
        gtable::gtable_add_col_space(row, spacing)
      }
      rows <- list(row_of(grobs[1]), row_of(grobs[-1]))
      stacked <- theme
      stacked$legend.box <- "vertical"
      stacked$legend.box.just <- c("left", "top")
      stacked$legend.spacing.y <- grid::unit(0, "pt")
      ggproto_parent(one_row, self)$package_box(rows, position, stacked)
    })
  p
}

# =============================================================================
# GAP-YEAR NAMES AND THE TOP PLAYERS' LABELS
# =============================================================================
# The names of the gap-year runs are placed by rule (see the function above), away
# from where a label is expected. The top players' labels are placed by ggrepel, and
# only when the chart is drawn; ggrepel knows nothing of the names, the award markers
# or the lines.
#
# So the chart is drawn once to a scratch file to see where the labels really went
# (label_repair.R), and settle_team_chart() puts right what that drawing shows, panel
# by panel:
#  1. A label that covers an award marker is moved off it if it has a clean place
#     to go (repair_panel_labels() and find_label_spot() in label_repair.R).
#  2. A name gets a new spot if a label or a label's connector is on it, if it is cut
#     by the edge of its panel, or if it does not stand beside its own line (the rule
#     above starts a name above a label it expects in its way). The new spot is, in
#     this order: the nearest clear spot along its run, just above the line; just
#     below the line; over the middle of its run, after moving the label(s) in the
#     way (on the spot, or with a connector through it) to the nearest clean place
#     (a label has a connector to show whose it is, a name has only its place; a
#     label with no clean place to go stays, and so does the name); and failing all
#     that, whichever is least bad of starting above the label and standing by the
#     line with part of the name covered.
# A label that moves, for a marker or for a name, keeps its box and its connector off
# every name: off the name where it stands, if that is beside its line, and otherwise
# off the place over the middle of its run where the name belongs, so that moving one
# label does not take the place of another name.
# The chart is then built again with those spots, every label drawn at the place
# ggrepel gave it the first time or at its new one. The y axis is the same: a moved
# name starts and ends between the lowest and highest points already on it, and where
# a label is drawn is not part of the axis.

# Where along its run a name may stand, best first: every season and every half
# season from the run's first season to its last, nearest the middle first. A season
# in which the club has a postseason line comes after all the others: the line would
# run through the name.
name_candidates <- function(first_year, last_year, postseason_years) {
  mid <- (first_year + last_year) / 2
  xs <- seq(first_year, last_year, by = 0.5)
  xs[order(xs %in% postseason_years, abs(xs - mid))]
}

# The lowest and highest points of a line (vertices path_x, path_t) between x - w and x + w
line_span <- function(path_x, path_t, x, w) {
  ends <- pmin(pmax(c(x - w, x + w), min(path_x)), max(path_x))
  range(c(stats::approx(path_x, path_t, xout = ends)$y, path_t[path_x > x - w & path_x < x + w]))
}

.overlap_area <- function(b, L) {
  if (nrow(L) == 0) return(0)
  sum(pmax(0, pmin(b[3], L[, 3]) - pmax(b[1], L[, 1])) * pmax(0, pmin(b[4], L[, 4]) - pmax(b[2], L[, 2])))
}

# when ggrepel joins a team-page label to its point (its defaults: min.segment.length half a line, point.padding next to nothing)
TEAM_CONNECTORS <- connector_rule(min.segment.length = 0.5, point.padding = 1e-06)

# p: a team chart built with label_record = key. Returns list(label_spots, name_spots,
# tally): where to draw every label (NULL if none had to move), where to write the
# names that get a new spot (NULL if none), and what was done.
settle_team_chart <- function(p, key, width = 20, height = 3 * attr(p, "n_positions") + 2, with_cost = FALSE) {
  names_tbl <- attr(p, "gap_names"); geo <- attr(p, "name_geometry")
  seg <- TEAM_CONNECTORS
  panels <- read_drawn_labels(p, key, width, height, seg)
  built <- attr(panels, "built")
  pos <- as.character(built$layout$layout$position)             # facet order = the order of the panels in the file
  no_boxes <- .no_boxes
  label_spots <- list(); name_spots <- list()
  tally <- c(labels_off_markers = 0L, labels_moved_for_names = 0L,
             names_moved = 0L, names_below = 0L, names_off_line = 0L)
  by_panel <- list()
  for (k in seq_along(panels)) {
    tally_before <- tally; n_name_spots <- length(name_spots)
    pn <- panels[[k]]; cl <- pn$clip; marks <- pn$marks; lab <- pn$rows; zero_y <- pn$zero_y
    L <- marks$labels; L0 <- L; N <- marks$names; N0 <- N
    nL <- nrow(L)
    anchors <- if (nL == 0) matrix(numeric(0), ncol = 2) else cbind(lab$px, lab$py)
    label_moved <- rep(FALSE, nL)
    here <- names_tbl[names_tbl$position == pos[k], , drop = FALSE]
    nN <- nrow(here)
    if (nrow(N) != nN) stop("settle_team_chart: ", nrow(N), " names drawn in panel ", pos[k], ", expected ", nN)
    pp <- built$layout$panel_params[[k]]; xr <- pp$x.range; yr <- pp$y.range
    yrs_per_pt <- diff(xr) / cl$w; t_per_pt <- diff(yr) / cl$h
    to_px <- function(year) cl$x + (year - xr[1]) / yrs_per_pt
    to_py <- function(t) cl$y + cl$h - (t - yr[1]) / t_per_pt
    to_t <- function(py) yr[1] + (cl$y + cl$h - py) * t_per_pt

    # The labels' connectors, one per label at most: as drawn (read_drawn_labels()),
    # and for a label that has moved the one ggrepel will draw (.connector()).
    conn <- pn$connectors
    all_connectors <- function() .bind_connectors(conn)
    move_label <- function(j, d) {
      L[j, ] <<- L[j, ] + c(d["dx"], d["dy"], d["dx"], d["dy"])
      conn[j] <<- list(.connector(anchors[j, ], L[j, ], cl, seg))
      label_moved[j] <<- TRUE
      label_far[j] <<- sqrt(sum((L[j, 1:2] - L0[j, 1:2])^2)) > SHORT_REACH_PT
    }
    # everything a label of this panel that moves has to reckon with (find_label_spot())
    around <- function(j, names) list(cl = cl, zero_y = zero_y, anchor = anchors[j, ], seg = seg, drawn = L0[j, ], markers = marks$markers,
      labels = L[-j, , drop = FALSE], anchors = anchors[-j, , drop = FALSE], connectors = .bind_connectors(conn[-j]),
      names = names, lines = marks$lines, gap_lines = marks$gap_lines, dotted = marks$dotted,
      line_w = marks$line_w, dotted_w = marks$dotted_w, link_w = .link_width(marks),
      far_links = .bind_connectors(conn[setdiff(which(label_far), j)]))
    covers <- function(b) if (nL == 0) logical(0) else b[1] < L[, 3] - 0.3 & L[, 1] < b[3] - 0.3 & b[2] < L[, 4] - 0.3 & L[, 2] < b[4] - 0.3
    crossed_by <- function(b) vapply(conn, function(cn) !is.null(cn) && .line_inside(b, cn) > 1, logical(1))
    hit <- function(b) any(covers(b)) || .line_inside(b, all_connectors()) > 1

    # The names of this panel: each one's box at a spot along its run, the spots it
    # may take (best first), and its "home", the first of them that fits in the panel.
    half_w <- (N0[, 3] - N0[, 1]) / 2; len <- N0[, 4] - N0[, 2]
    box_at <- function(i, x, side) {              # name i at x, just above or just below its line there
      span <- line_span(here$path_x[[i]], here$path_t[[i]], x, half_w[i] * yrs_per_pt); cx <- to_px(x)
      if (side == "above") { base <- to_py(span[2]) - geo$gap_pt; c(cx - half_w[i], base - len[i], cx + half_w[i], base) }
      else { top <- to_py(span[1]) + geo$gap_pt; c(cx - half_w[i], top, cx + half_w[i], top + len[i]) }
    }
    room <- diff(yr) * 0.05 / 1.1                                   # the 5% the axis adds beyond its lowest and highest points
    # a spot is usable if the whole name is inside the panel and it starts and ends between
    # the lowest and highest points already on the axis (so the axis does not move)
    inside <- function(b) b[2] >= cl$y + 1 && b[4] <= cl$y + cl$h - 1 &&
      to_t(b[4]) >= yr[1] + room && to_t(b[2]) <= yr[2] - room
    cut_off <- function(b) b[2] < cl$y || b[4] > cl$y + cl$h
    spots_of <- lapply(seq_len(nN), function(i) name_candidates(here$first_year[i], here$last_year[i], geo$postseason_years))
    now_x <- here$name_x; now_side <- here$name_side; new_spot <- vector("list", nN)
    # beside its line: where it stands is (within the first pass's rough arithmetic) just above or below the line
    beside <- function(i) abs(box_at(i, now_x[i], now_side[i])[2] - N[i, 2]) < 3
    home <- if (nN == 0) no_boxes else t(vapply(seq_len(nN), function(i) {
      for (x in spots_of[[i]]) { bx <- box_at(i, x, "above"); if (inside(bx)) return(bx) }
      N[i, ]
    }, numeric(4)))
    # What a label that moves must keep off, box and connector alike, for the names'
    # sake: each name where it stands if that is beside its line, and otherwise the
    # place over the middle of its run where it belongs.
    name_room <- function(except = integer(0)) {
      i <- setdiff(seq_len(nN), except)
      if (length(i) == 0) return(no_boxes)
      at_home <- vapply(i, beside, logical(1))
      rbind(N[i[at_home], , drop = FALSE], home[i[!at_home], , drop = FALSE])
    }

    # 1. labels off the award markers, where they have a clean place to go (repair_panel_labels())
    label_far <- rep(FALSE, nL)       # the labels that step 1 takes further than a short step (find_label_spot())
    if (nL > 0) {
      fix <- repair_panel_labels(L, anchors, marks, cl, seg, zero_y, conn, names = name_room())
      L <- fix$labels; label_moved <- fix$moved; conn <- fix$connectors; label_far <- fix$far
      tally["labels_off_markers"] <- tally["labels_off_markers"] + sum(fix$moved)
    }

    # 2. the names
    if (nN > 0) {
      # how bad a spot is when no spot by the line is clear. Under a label or a connector is
      # worst of all: a name that is partly hidden is worse off than one that is whole but
      # away from its line, so a name is never moved under a label to bring it to its line.
      # Then not standing by its line at all; then how much of it is covered.
      badness <- function(bx, by_line) (if (hit(bx)) 1000 else 0) + .overlap_area(bx, L) + 3 * .line_inside(bx, all_connectors()) + if (by_line) 0 else 60
      for (round in 1:3) {
        changed <- FALSE
        for (i in seq_len(nN)) {
          b <- N[i, ]
          if (!hit(b) && !cut_off(b) && beside(i)) next
          xs <- spots_of[[i]]
          take <- function(x, side, bx) list(x = x, side = side, bx = bx)
          found <- NULL
          # the nearest clear spot along the run: just above the line, else just below it
          for (side in c("above", "below")) {
            for (x in xs) {
              bx <- box_at(i, x, side)
              if (inside(bx) && !hit(bx)) { found <- take(x, side, bx); break }
            }
            if (!is.null(found)) break
          }
          if (is.null(found) && nL > 0) {
            # none: make room over the middle of the run by moving the label(s) in the way,
            # those on the spot and those whose connector runs through it, each to a clean
            # place (find_label_spot()). If one of them has no such place, they all stay.
            for (x in xs[seq_len(min(3, length(xs)))]) {
              bx <- box_at(i, x, "above")
              if (!inside(bx)) next
              in_way <- which(covers(bx) | crossed_by(bx))
              if (length(in_way) == 0) next
              was <- list(L = L, conn = conn, moved = label_moved, far = label_far)
              keep_off <- rbind(name_room(except = i), bx)
              ok <- TRUE
              for (j in in_way) {
                d <- find_label_spot(L[j, ], around(j, keep_off))
                if (is.null(d)) { ok <- FALSE; break }
                move_label(j, d)
              }
              if (ok && !hit(bx)) {
                found <- take(x, "above", bx)
                tally["labels_moved_for_names"] <- tally["labels_moved_for_names"] + sum(!was$moved[in_way])
                break
              }
              L <- was$L; conn <- was$conn; label_moved <- was$moved; label_far <- was$far      # no room made: the labels stay
            }
          }
          if (is.null(found)) {
            # still none. Over the first choice, starting above the label(s) in the way...
            x <- xs[1]; bx <- box_at(i, x, "above")
            for (step in 1:5) {
              over <- L[covers(bx), , drop = FALSE]
              if (nrow(over) == 0) break
              bx <- c(bx[1], min(over[, 2]) - 3 - len[i], bx[3], min(over[, 2]) - 3)
            }
            options <- list(list(x = x, side = "above", bx = bx, by_line = FALSE))
            # ...or beside the line after all, where the least of the name is covered
            for (side in c("above", "below")) for (x in xs) {
              bx <- box_at(i, x, side)
              if (inside(bx)) options[[length(options) + 1]] <- list(x = x, side = side, bx = bx, by_line = TRUE)
            }
            options <- Filter(function(o) inside(o$bx), options)
            if (length(options) > 0) {
              cost <- vapply(options, function(o) badness(o$bx, o$by_line), numeric(1))
              stay <- badness(b, beside(i)) + if (cut_off(b)) 1e6 else 0
              if (min(cost) < stay - 0.5) found <- options[[which.min(cost)]][c("x", "side", "bx")]
            }
          }
          if (is.null(found) || max(abs(found$bx - b)) < 0.01) next
          N[i, ] <- found$bx; now_x[i] <- found$x; now_side[i] <- found$side
          new_spot[[i]] <- data.frame(ghost_run_id = here$ghost_run_id[i], name_x = found$x,
                                      name_t = to_t(if (found$side == "above") found$bx[4] else found$bx[2]), name_side = found$side)
          changed <- TRUE
        }
        if (!changed) break
      }
      # the names that end somewhere else than they started (one moved and moved back does not count)
      got <- !vapply(new_spot, is.null, logical(1)) & apply(abs(N - N0), 1, max) >= 0.01
      if (any(got)) name_spots[[length(name_spots) + 1]] <- do.call(rbind, new_spot[got])
      tally["names_moved"] <- tally["names_moved"] + sum(got)
      for (i in seq_len(nN)) {
        if (!beside(i)) tally["names_off_line"] <- tally["names_off_line"] + 1L
        else if (now_side[i] == "below") tally["names_below"] <- tally["names_below"] + 1L
      }
    }

    if (nL > 0) {
      lab$fx <- lab$fx + (L[, 1] - L0[, 1]) / cl$w; lab$fy <- lab$fy - (L[, 2] - L0[, 2]) / cl$h
      lab$moved <- label_moved; lab$moved_pt <- sqrt((L[, 1] - L0[, 1])^2 + (L[, 2] - L0[, 2])^2)
      label_spots[[length(label_spots) + 1]] <- lab[, c("stint_id", "position", "label", "fx", "fy", "moved", "moved_pt")]
    }
    # the panel on its own, and what its layout costs (see SEVERAL LAYOUTS OF A TEAM CHART)
    if (with_cost) by_panel[[pos[k]]] <- list(
      label_spots = if (nL > 0) label_spots[[length(label_spots)]] else NULL,
      name_spots = if (length(name_spots) > n_name_spots) name_spots[[length(name_spots)]] else NULL,
      tally = tally - tally_before,
      cost = (if (nL > 0) panel_layout_cost(L, anchors, marks, zero_y, conn, weights = TEAM_LAYOUT_COST) else 0) +
        sum((tally - tally_before)[names(TEAM_NAME_COST)] * TEAM_NAME_COST))
  }
  label_spots <- if (length(label_spots) == 0) NULL else do.call(rbind, label_spots)
  list(label_spots = label_spots,
       name_spots = if (length(name_spots) == 0) NULL else do.call(rbind, name_spots),
       tally = as.list(tally), by_panel = by_panel)
}

# The team chart with its labels and gap-year names settled (see above): what the site renders
generate_team_position_plot_settled <- function(..., width = 20) {
  if (!is.null(list(...)$since)) return(generate_team_position_plot_best_layout(..., width = width))
  key <- new_label_key()
  p <- generate_team_position_plot(..., label_record = key)
  s <- settle_team_chart(p, key, width = width)
  p2 <- generate_team_position_plot(..., name_spots = s$name_spots, label_spots = s$label_spots)
  attr(p2, "settled") <- s$tally
  attr(p2, "names_moved") <- s$tally$names_moved
  attr(p2, "labels_moved") <- if (is.null(s$label_spots)) 0L else sum(s$label_spots$moved)
  attr(p2, "label_spots") <- s$label_spots
  p2
}

# =============================================================================
# SEVERAL LAYOUTS OF A TEAM CHART (the charts of the current club only)
# =============================================================================
# On a chart of the current club only (since = <year>) the five labelled players of a
# position are on the club at the same time about twice as often as on the chart of the
# whole history, and a season is two to six times as wide, so their lines lie over one
# another and run flat. A label that starts TOP_NUDGE above the end of its line then lies
# along the lines of the others (linear scale) or hangs on a connector through them (on
# the log scale TOP_NUDGE is a third of the panel's height).
# So such a chart is laid out several times, ggrepel starting the labels at a different
# height above the ends of their lines each time (CURRENT_CLUB_NUDGES, in the y axis's own
# units: WAR on the linear scale, asinh(WAR / 2) on the log scale), each layout is settled
# as before (settle_team_chart()), and every panel keeps the layout that costs it least:
# panel_layout_cost() in label_repair.R, the cost the grid's 1876 era is laid out by, with
# the team charts' own weights (TEAM_LAYOUT_COST), plus TEAM_NAME_COST for a gap-year name
# that ends below its line or away from it. The first where two cost the same.
# The y axis is the same in every layout: it reaches CURRENT_CLUB_ROOM above the highest
# end of a labelled line (label_room of generate_team_position_plot()), and no label
# starts above that. On the linear scale that is the axis of every other team chart
# (TOP_NUDGE), and the first layout is theirs. On the log scale it is 0.6 instead of 2:
# the lines get the height of the panel that the labels hanging high above them no longer
# need (the Nationals' axis ends above 50 WAR instead of above 150).
# TEAM_LAYOUT_COST: a label reaching below the zero line costs 3 here, not 1. Every panel
# of a team chart has the same y axis, so a position whose best players stand near zero
# (the DH of a club that has had one for a few years) has its lines on the zero line and
# plenty of empty room above them.
# Every other team chart is laid out once, as before.
CURRENT_CLUB_NUDGES <- list(linear = c(2, 3, 4, 5.5, 7, 12), log = c(0.6, 0.45, 0.3))
CURRENT_CLUB_ROOM <- list(linear = 2, log = 0.6)
TEAM_LAYOUT_COST <- replace(LAYOUT_COST, "below_zero", 3)
TEAM_NAME_COST <- c(names_off_line = 5, names_below = 1)
generate_team_position_plot_best_layout <- function(..., width = 20) {
  scale <- if (isTRUE(list(...)$log_scale)) "log" else "linear"
  room <- CURRENT_CLUB_ROOM[[scale]]
  best <- NULL
  for (nudge in CURRENT_CLUB_NUDGES[[scale]]) {
    key <- new_label_key()
    p <- generate_team_position_plot(..., label_record = key, label_nudge = nudge, label_room = room)
    s <- settle_team_chart(p, key, width = width, with_cost = TRUE)$by_panel
    for (pos in names(s)) s[[pos]]$nudge <- nudge
    if (is.null(best)) { best <- s; next }
    if (!identical(names(s), names(best))) stop("generate_team_position_plot_best_layout: two layouts of one chart do not hold the same panels")
    for (pos in names(s)) if (s[[pos]]$cost < best[[pos]]$cost) best[[pos]] <- s[[pos]]
  }
  bind <- function(what) { parts <- Filter(Negate(is.null), lapply(best, `[[`, what)); if (length(parts) == 0) NULL else do.call(rbind, parts) }
  label_spots <- bind("label_spots"); name_spots <- bind("name_spots")
  tally <- as.list(Reduce(`+`, lapply(best, `[[`, "tally")))
  p2 <- generate_team_position_plot(..., name_spots = name_spots, label_spots = label_spots, label_room = room)
  attr(p2, "settled") <- tally
  attr(p2, "names_moved") <- tally$names_moved
  attr(p2, "labels_moved") <- if (is.null(label_spots)) 0L else sum(label_spots$moved)
  attr(p2, "label_spots") <- label_spots
  attr(p2, "label_layouts") <- vapply(best, function(b) b$nudge, numeric(1))
  attr(p2, "layout_costs") <- vapply(best, function(b) b$cost, numeric(1))
  p2
}

# =============================================================================
# USAGE EXAMPLE (uncomment to test individual teams)
# =============================================================================

# # Load data first
# war_data <- load_war_data()
# WAR_bat <- war_data$batting
# WAR_pitch <- war_data$pitching
#
# # Generate a single team plot
# p <- generate_team_position_plot(
#   WAR_bat,
#   WAR_pitch,
#   team_code = "SEA",
#   team_name = "Seattle Mariners",
#   show_postseason = TRUE,
#   log_scale = FALSE
# )
#
# # Save it
# n_pos <- attr(p, "n_positions")
# ggsave("test_output.png", plot = p, width = 20, height = 3 * n_pos + 2, dpi = 150)

