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
    name_spots = NULL        # where to write the gap-year names instead of the default spots: see settle_gap_names()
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
  dh_players <- club_dh_players() %>%
    filter(franchise == team_code) %>%
    select(playerID, is_primary_dh)

  # Starter or reliever by his games for this franchise
  pitcher_type <- club_pitcher_roles() %>%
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
      is_top ~ "Top 5 (Team WAR)",
      is_best_ghost ~ "Best in Gap Years (2+ yr)",
      TRUE ~ "Other Players"
    ))
  
  # --- Z-score width for top players ---
  top_segments <- NULL
  if (variable_width && !is.null(pos_year_stats)) {
    team_cum <- team_cum %>%
      left_join(pos_year_stats, by = c("position", "year_ID")) %>%
      mutate(
        war_zscore = (WAR - mean_WAR) / sd_WAR,
        war_zscore_clamped = pmin(pmax(war_zscore, 0), 4)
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
    postseason_data <- get_postseason_data(team_code)
  }
  
  # Create the plot. Every line is drawn season by season, each season a rise
  # across its own year (season_path(); see SEASONS ON THE YEAR AXIS in
  # franchise_war_functions.R).
  # Players outside the top five: one thin grey line per unbroken run of two or
  # more seasons, through every season of the run. A stretch in which the player
  # was the best in gap years is drawn over it in colour below. (Until December
  # 2026 the grey line left those seasons out and cut straight across them.)
  # A stay of a single season is not drawn, as it never was while a season was a
  # point: there are 400 to 1,400 of them per club, and as rises along the zero
  # line they did nothing but thicken it (they were drawn for one day, in the
  # build of December 4, 2026). The y axis still reaches as far as the lowest and
  # highest of those seasons (expand_limits), as it did that day, so that taking
  # them out moved nothing else on any chart.
  grey_stints <- team_cum %>% filter(!is_top) %>% group_by(stint_id) %>% filter(n() >= 2 | GREY_ONE_SEASON_STAYS) %>% ungroup()
  p <- ggplot(team_cum, aes(x = year_ID, y = cumWAR)) +
    geom_line(
      data = season_path(grey_stints, "stint_id", "cumWAR"),
      aes(x = px, y = py, group = stint_id),
      color = "gray75", linewidth = 0.3, alpha = 0.5
    ) +
    expand_limits(y = range(c(team_cum$cumWAR, team_cum$cumWAR - team_cum$WAR)))
  
  # Postseason vertical lines
  if (show_postseason && !is.null(postseason_data) && nrow(postseason_data) > 0) {
    p <- p + switchable("postseason", layer_marks, geom_vline(
      data = postseason_data,
      aes(xintercept = yearID, linetype = achievement),
      alpha = 0.35, linewidth = 0.4,
      key_glyph = "path"     # horizontal key: dashed, dotted and dot-dash can be told apart
    )) +
    postseason_linetype_scale()
  }
  
  # Best ghost lines: only runs of 2+ consecutive seasons, as the legend says.
  # A single-season best is not highlighted (see ghost_runs above).
  # The line layers appear in the colour legend only; with show.legend = TRUE
  # they were also drawn through every postseason and award key.
  LINE_LEGEND <- c(colour = TRUE, linetype = FALSE, shape = FALSE, size = FALSE, fill = FALSE, linewidth = FALSE)
  p <- p + geom_line(
    data = season_path(filter(team_cum, is_best_ghost, ghost_run_len >= 2), "ghost_run_id", "cumWAR"),
    aes(x = px, y = py, group = ghost_run_id, color = player_category),
    linewidth = 0.7, show.legend = LINE_LEGEND
  )

  # Top players: z-score segments or constant lines
  if (!is.null(top_segments) && nrow(top_segments) > 0) {
    p <- p + geom_segment(
      data = top_segments,
      aes(x = year_ID - SEASON_HALF, xend = year_ID + SEASON_HALF, y = cumWAR - WAR, yend = cumWAR,
          linewidth = width_z, color = player_category),
      lineend = "round", linejoin = "round",
      show.legend = replace(LINE_LEGEND, "linewidth", TRUE)
    ) +
    scale_linewidth_continuous(
      name = "Positional Dominance (σ)",        # was "(σ above mean)": see the legend note at guides() below
      range = c(0.3, 5),
      breaks = c(0, 1, 2, 3, 4),
      labels = c("Avg", "+1σ", "+2σ", "+3σ", "+4σ")
    )
  } else {
    # A one-season stint (a one-year return, a season before or after military
    # service, the 2020 opt-outs) is a line like any other: that season's rise.
    # (It was a dot from November to December 2026, when a season was a point.)
    p <- p + geom_line(
      data = season_path(filter(team_cum, is_top), "stint_id", "cumWAR"),
      aes(x = px, y = py, group = stint_id, color = player_category),
      linewidth = 1.2, show.legend = LINE_LEGEND
    )
  }

  # Award markers
  if (!is.null(award_markers) && nrow(award_markers) > 0) {
    p <- p + switchable("awards", layer_marks, geom_point(
      data = award_markers,
      aes(shape = award, size = award, fill = award),
      color = "black", stroke = 0.5
    )) +
    scale_shape_manual(name = "Awards",
      values = c("MVP" = 23, "CYA" = 24, "AS" = 21)) +
    scale_size_manual(name = "Awards",
      values = c("MVP" = 4, "CYA" = 4, "AS" = 1.5)) +
    scale_fill_manual(name = "Awards",
      values = c("MVP" = "gold", "CYA" = "gold", "AS" = "gray80"))
  }
  
  # --- Labels: the top players' (ggrepel) and the names of the gap-year runs ---
  y_tr  <- if (log_scale) function(y) asinh(y / 2) else identity   # WAR -> the y axis's own units
  y_inv <- if (log_scale) function(t) 2 * sinh(t) else identity
  # One label per stint of a top player, at the end of its last season. ggrepel
  # places it: nudged up by TOP_NUDGE axis units, then moved off whatever it hits.
  TOP_NUDGE <- 2
  top_labels <- team_cum %>%
    filter(is_top) %>%
    group_by(position, player_ID, stint_id) %>%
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
  axis_hi <- max(c(y_tr(drawn_y), y_tr(top_labels$ly) + TOP_NUDGE), na.rm = TRUE)
  y_per_pt <- (axis_hi - axis_lo) * 1.1 / 176                               # axis units per point
  x_per_pt <- (end_year + 1 + 2 * SEASON_HALF - start_year) * 1.1 / 1400    # years per point
  # ...so this is roughly the box each of those labels will fill (about 3.55 points
  # a letter at this size, 11 points tall)
  top_boxes <- top_labels %>%
    transmute(position = as.character(position), cx = lx, ct = y_tr(ly) + TOP_NUDGE,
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
  postseason_years <- if (is.null(postseason_all <- get_postseason_data(team_code)) || nrow(postseason_all) == 0) numeric(0) else postseason_all$yearID
  runs <- team_cum %>%
    filter(is_best_ghost, ghost_run_len >= 2) %>%
    group_by(position, ghost_run_id) %>%
    arrange(year_ID, .by_group = TRUE) %>%
    summarise(name_common = first(name_common), player_ID = first(player_ID),
              first_year = first(year_ID), last_year = last(year_ID),
              # the run's line: where its first season starts, then where each season ends
              path_x = list(c(first(year_ID) - SEASON_HALF, year_ID + SEASON_HALF)),
              path_t = list(y_tr(c(first(cumWAR) - first(WAR), cumWAR))),
              .groups = "drop")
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
    # nothing clear at all: beside the line at the first choice (settle_gap_names() takes it from there)
    side <- if (on_axis(extent(spot(x, "above"), "above")) || !on_axis(extent(spot(x, "below"), "below"))) "above" else "below"
    data.frame(name_x = x, name_t = spot(x, side), name_side = side)
  }
  spot <- if (nrow(runs) == 0) data.frame(name_x = numeric(0), name_t = numeric(0), name_side = character(0)) else
    bind_rows(Map(place_name, as.character(runs$position), runs$first_year, runs$last_year, runs$path_x, runs$path_t, runs$name_common))
  gap_names <- bind_cols(runs, spot)
  # That rule works from where a label is expected. ggrepel decides where the labels
  # really go only when the chart is drawn, so settle_gap_names() draws it, sees
  # where they went and hands back better spots for the names they landed on. The
  # labels themselves are never moved for a name's sake: they sit exactly where they
  # would without any names.
  if (!is.null(name_spots)) {
    gap_names <- gap_names %>%
      left_join(name_spots %>% select(ghost_run_id, new_x = name_x, new_t = name_t, new_side = name_side), by = "ghost_run_id") %>%
      mutate(name_x = coalesce(new_x, name_x), name_t = coalesce(new_t, name_t), name_side = coalesce(new_side, name_side)) %>%
      select(-new_x, -new_t, -new_side)
  }
  # a name is written upward either way; one below its run ends at its anchor instead of starting there
  gap_names <- gap_names %>% mutate(name_y = y_inv(name_t), name_hjust = if_else(name_side == "above", 0, 1))

  # Color scale + labels
  p <- p +
    scale_color_manual(name = NULL,
      values = c("Top 5 (Team WAR)" = team_color,
                 "Best in Gap Years (2+ yr)" = ghost_highlight_color),
      guide = guide_legend(override.aes = list(linewidth = 2))
    ) +
    # the names first and the top players' labels over them: should the two still
    # touch after settle_gap_names(), it is the label that stays whole
    switchable("names", layer_marks, geom_label(
      data = gap_names,
      aes(x = name_x, y = name_y, label = name_common, hjust = name_hjust),
      angle = 90, vjust = 0.5,
      colour = ghost_highlight_color, size = 2, fill = alpha("white", 0.8),
      linewidth = 0, label.padding = unit(0.06, "lines")
    )) +
    geom_label_repel(
      data = top_labels,
      aes(x = lx, y = ly, label = name_common),
      color = team_color,
      size = 2.5, fill = alpha("white", 0.9), label.size = 0,
      segment.size = 0.3, segment.alpha = 0.5,
      max.overlaps = 10, nudge_y = TOP_NUDGE, box.padding = 0.2, seed = LABEL_SEED
    ) +
    ggh4x::facet_wrap2(~ position, ncol = 1, axes = "x") +
    # from the start of the first season to a year past the end of the latest one
    coord_cartesian(xlim = c(start_year - SEASON_HALF, end_year + SEASON_HALF + 1)) +
    scale_x_continuous(
      breaks = seq(ceiling(start_year / 10) * 10, floor(end_year / 10) * 10, 10)
    )
  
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
      legend.margin = margin(0, 0, 5, 0),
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
    # postseason keys keep their 1.6 cm.
    guides(
      color = guide_legend(order = 1),
      linetype = guide_legend(order = 2),
      shape = guide_legend(order = 3, theme = theme(legend.key.width = unit(0.6, "cm"))),
      size = guide_legend(order = 3, theme = theme(legend.key.width = unit(0.6, "cm"))),
      fill = guide_legend(order = 3, theme = theme(legend.key.width = unit(0.6, "cm"))),
      linewidth = guide_legend(order = 4, theme = theme(legend.key.width = unit(1, "cm")))
    ) +
    labs(
      title = paste0(team_name, " — Cumulative WAR by Position"),
      subtitle = paste0(subtitle_parts, " (", start_year, "-Present)"),
      x = "Year", y = "Cumulative WAR",
      caption = paste0("Source: ", war_source_label(), " WAR + Lahman")
    )
  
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
      names = nrow(gap_names)))
  attr(p, "gap_names") <- gap_names %>% mutate(position = as.character(position))
  attr(p, "name_geometry") <- list(gap_pt = NAME_GAP_PT, postseason_years = postseason_years)
  attr(p, "top_players") <- team_cum %>%
    filter(is_top) %>%
    group_by(position, player_ID, name_common) %>%
    summarise(total_WAR = round(sum(WAR), 1), first_year = min(year_ID),
              last_year = max(year_ID), .groups = "drop") %>%
    arrange(position, desc(total_WAR))
  
  return(p)
}

# =============================================================================
# GAP-YEAR NAMES AND THE TOP PLAYERS' LABELS
# =============================================================================
# The names of the gap-year runs are placed by rule (see the function above); the
# top players' labels are placed by ggrepel, and only when the chart is drawn. The
# rule keeps a name away from where a label is expected, but ggrepel moves its
# labels off one another, so on a crowded chart a label still ends up on a name here
# and there.
#
# So the chart is drawn once to a scratch file to see where the labels really went.
# settle_gap_names() reads the label boxes and the name boxes out of that file and,
# for every name a label sits on, looks for a clear spot by the same rule as before,
# now against the real boxes: the nearest spot along its run, above the line or
# below it, as long as the whole name stays inside the panel; failing that, over its
# first choice but starting above the label; failing that, wherever the least of the
# name is covered. The chart is then built again with those spots. The labels do not
# move the second time: ggrepel is given the same labels and nothing else, and the y
# axis is unchanged, since a moved name starts and ends between the lowest and
# highest points already on it. (A name that would stick out of its panel is given a
# new spot in the same way.)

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

# For one drawn panel: the boxes of the top players' labels and of the gap-year names,
# in points (left, top, right, bottom), read from the lines of the SVG between the
# panel's <g clip-path=...> and its </g>.
.svg_boxes <- function(body) {
  bbox <- function(line) {
    v <- as.numeric(strsplit(gsub(",", " ", sub(".*points='([^']*)'.*", "\\1", line)), " +")[[1]])
    xs <- v[c(TRUE, FALSE)]; ys <- v[c(FALSE, TRUE)]
    c(min(xs), min(ys), max(xs), max(ys))
  }
  as_matrix <- function(lines) if (length(lines) == 0) matrix(numeric(0), ncol = 4) else t(vapply(lines, bbox, numeric(4), USE.NAMES = FALSE))
  labels <- body[grepl("^<polygon ", body) & grepl("fill: #FFFFFF; fill-opacity: 0.90;", body, fixed = TRUE)]
  name_text <- which(grepl("^<text transform='translate\\(", body) & grepl("rotate(-90)", body, fixed = TRUE))
  list(labels = as_matrix(labels), names = as_matrix(body[name_text - 1]))    # a name's box is the polygon before its text
}
.overlap_area <- function(b, L) {
  if (nrow(L) == 0) return(0)
  sum(pmax(0, pmin(b[3], L[, 3]) - pmax(b[1], L[, 1])) * pmax(0, pmin(b[4], L[, 4]) - pmax(b[2], L[, 2])))
}
# The panels of a drawn team chart: their rectangles and the lines of the file inside each
.svg_panels <- function(svg, height_pt) {
  txt <- paste(svg, collapse = "\n")
  cm <- regmatches(txt, gregexpr("<clipPath id='[^']+'>\\s*<rect x='[-0-9.]+' y='[-0-9.]+' width='[0-9.]+' height='[0-9.]+' />", txt))[[1]]
  clip <- data.frame(id = sub("<clipPath id='([^']+)'.*", "\\1", cm),
                     x = as.numeric(sub(".*<rect x='([-0-9.]+)'.*", "\\1", cm)), y = as.numeric(sub(".* y='([-0-9.]+)'.*", "\\1", cm)),
                     w = as.numeric(sub(".* width='([0-9.]+)'.*", "\\1", cm)), h = as.numeric(sub(".* height='([0-9.]+)'.*", "\\1", cm)))
  clip <- clip[clip$h > 100 & clip$h < 0.5 * height_pt & clip$w > 500, ]
  clip <- clip[!duplicated(clip$id), ]
  open_at <- grep("^<g clip-path='url\\(#", svg)
  ids <- sub("^<g clip-path='url\\(#([^)]+)\\)'>.*", "\\1", svg[open_at])
  closes <- which(svg == "</g>")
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

settle_gap_names <- function(p, width = 20, height = 3 * attr(p, "n_positions") + 2) {
  names_tbl <- attr(p, "gap_names"); geo <- attr(p, "name_geometry")
  if (is.null(names_tbl) || nrow(names_tbl) == 0) return(NULL)
  tmp <- tempfile(fileext = ".svg"); on.exit(unlink(tmp), add = TRUE)
  ggsave(tmp, plot = p, width = width, height = height, device = svglite::svglite)
  svg <- readLines(tmp, warn = FALSE, encoding = "UTF-8")
  built <- ggplot_build(p)
  panels <- as.character(built$layout$layout$position)             # facet order = the order of the panels in the file
  clip <- .svg_panels(svg, height * 72)
  if (nrow(clip) != length(panels)) stop("settle_gap_names: found ", nrow(clip), " panels in the drawing, expected ", length(panels))
  spots <- list()
  for (k in seq_along(panels)) {
    boxes <- .svg_boxes(clip$body[[k]]); L <- boxes$labels; N <- boxes$names
    here <- names_tbl[names_tbl$position == panels[k], , drop = FALSE]
    if (nrow(N) != nrow(here)) stop("settle_gap_names: ", nrow(N), " names drawn in panel ", panels[k], ", expected ", nrow(here))
    if (nrow(here) == 0) next
    pp <- built$layout$panel_params[[k]]; xr <- pp$x.range; yr <- pp$y.range
    yrs_per_pt <- diff(xr) / clip$w[k]; t_per_pt <- diff(yr) / clip$h[k]
    to_px <- function(year) clip$x[k] + (year - xr[1]) / yrs_per_pt
    to_py <- function(t) clip$y[k] + clip$h[k] - (t - yr[1]) / t_per_pt
    to_t <- function(py) yr[1] + (clip$y[k] + clip$h[k] - py) * t_per_pt
    hit <- function(b) nrow(L) > 0 && any(b[1] < L[, 3] - 0.3 & L[, 1] < b[3] - 0.3 & b[2] < L[, 4] - 0.3 & L[, 2] < b[4] - 0.3)
    room <- diff(yr) * 0.05 / 1.1                                   # the 5% the axis adds beyond its lowest and highest points
    # a spot is usable if the whole name is inside the panel and it starts and ends between
    # the lowest and highest points already on the axis (so the axis does not move)
    inside <- function(b) b[2] >= clip$y[k] + 1 && b[4] <= clip$y[k] + clip$h[k] - 1 &&
      to_t(b[4]) >= yr[1] + room && to_t(b[2]) <= yr[2] - room
    cut_off <- function(b) b[2] < clip$y[k] || b[4] > clip$y[k] + clip$h[k]
    for (i in seq_len(nrow(here))) {
      b <- N[i, ]
      if (!hit(b) && !cut_off(b)) next
      half_w <- (b[3] - b[1]) / 2; len <- b[4] - b[2]
      px <- here$path_x[[i]]; pt <- here$path_t[[i]]
      xs <- name_candidates(here$first_year[i], here$last_year[i], geo$postseason_years)
      box_at <- function(x, side) {                 # the name's box at x, just above or just below the line there
        span <- line_span(px, pt, x, half_w * yrs_per_pt); cx <- to_px(x)
        if (side == "above") { base <- to_py(span[2]) - geo$gap_pt; c(cx - half_w, base - len, cx + half_w, base) }
        else { top <- to_py(span[1]) + geo$gap_pt; c(cx - half_w, top, cx + half_w, top + len) }
      }
      as_spot <- function(x, side, bx) data.frame(ghost_run_id = here$ghost_run_id[i], name_x = x,
                                                  name_t = to_t(if (side == "above") bx[4] else bx[2]), name_side = side)
      found <- NULL; best <- NULL; best_area <- .overlap_area(b, L) + if (cut_off(b)) 1e6 else 0
      for (side in c("above", "below")) {
        for (x in xs) {
          bx <- box_at(x, side)
          if (!inside(bx)) next
          if (!hit(bx)) { found <- as_spot(x, side, bx); break }
          a <- .overlap_area(bx, L); if (a < best_area - 0.5) { best_area <- a; best <- as_spot(x, side, bx) }
        }
        if (!is.null(found)) break
      }
      if (is.null(found)) {
        # no clear spot beside the run: over the first choice, starting above the label(s) in the way
        x <- xs[1]; bx <- box_at(x, "above")
        for (step in 1:5) {
          over <- L[bx[1] < L[, 3] - 0.3 & L[, 1] < bx[3] - 0.3 & bx[2] < L[, 4] - 0.3 & L[, 2] < bx[4] - 0.3, , drop = FALSE]
          if (nrow(over) == 0) break
          bx <- c(bx[1], min(over[, 2]) - 3 - len, bx[3], min(over[, 2]) - 3)
        }
        if (!hit(bx) && inside(bx)) found <- as_spot(x, "above", bx)
      }
      if (is.null(found)) found <- best             # still nothing clear: the spot where the least of the name is covered
      if (!is.null(found)) spots[[length(spots) + 1]] <- found
    }
  }
  if (length(spots) == 0) NULL else do.call(rbind, spots)
}

# After the final drawing: how many names still touch a top player's label box, and how
# many are cut by the edge of their panel. render.R records both in the manifest and the
# output check refuses a build with a name cut off.
count_name_problems <- function(svg_file, height_pt) {
  svg <- readLines(svg_file, warn = FALSE, encoding = "UTF-8")
  clip <- .svg_panels(svg, height_pt)
  on_label <- 0L; cut <- 0L
  for (k in seq_len(nrow(clip))) {
    boxes <- .svg_boxes(clip$body[[k]]); L <- boxes$labels; N <- boxes$names
    for (i in seq_len(nrow(N))) {
      b <- N[i, ]
      if (nrow(L) > 0 && any(b[1] < L[, 3] - 0.3 & L[, 1] < b[3] - 0.3 & b[2] < L[, 4] - 0.3 & L[, 2] < b[4] - 0.3)) on_label <- on_label + 1L
      if (b[2] < clip$y[k] || b[4] > clip$y[k] + clip$h[k] || b[1] < clip$x[k] || b[3] > clip$x[k] + clip$w[k]) cut <- cut + 1L
    }
  }
  list(names_on_labels = on_label, names_cut = cut)
}

# The team chart with its gap-year names settled (see above): what the site renders
generate_team_position_plot_settled <- function(...) {
  p <- generate_team_position_plot(...)
  spots <- settle_gap_names(p)
  if (is.null(spots)) return(p)
  p2 <- generate_team_position_plot(..., name_spots = spots)
  attr(p2, "names_moved") <- nrow(spots)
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

