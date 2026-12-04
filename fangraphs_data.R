# fangraphs_data.R
# FanGraphs WAR as an alternate source for every plot.
#
# FanGraphs has no public API and its leaderboard endpoint sits behind
# Cloudflare bot protection, so the data is pulled through a real browser
# session (one request per season and stat type, "split teams" mode) and
# cached as data_cache/fg/{bat|pit}_{year}.json. Each file holds
# {season, stats, totalCount, rows: [{Season, TeamName, xMLBAMID, playerid,
# PlayerName, WAR, G, GS, IP, PA, Pos, position}, ...]}.
#
# load_fg_war_data() reshapes those rows to the same columns the pipeline
# uses for the Baseball-Reference feeds and maps players to Baseball-Reference
# IDs through MLBAM ids (the BR feeds carry mlb_ID for every player), so
# positions, awards, postseason and franchise mapping work unchanged.

FG_DIR <- file.path(SUPP_DIR, "fg")

# FanGraphs team abbreviations differ from Baseball-Reference's for several
# historical clubs, and some FanGraphs codes are reused across unrelated
# franchises in different eras, so the translation is year-aware. Output codes
# are Baseball-Reference's, which franchise_map() understands. Anything not
# listed passes through unchanged; unmapped post-1900 codes are reported by
# load_fg_war_data().
fg_team_to_br <- function(fg_team, year) {
  case_when(
    fg_team == "WAS" & year >= 1901 & year <= 1960 ~ "WSH",  # original Senators -> MIN
    fg_team == "WAS" & year >= 1961 & year <= 1971 ~ "WSA",  # expansion Senators -> TEX
    fg_team == "MIL" & year == 1901                 ~ "MLA",  # 1901 Milwaukee Brewers -> BAL
    fg_team == "BAL" & year >= 1901 & year <= 1902 ~ "BLA",  # original Orioles (not the modern BAL); BR drops them too
    fg_team == "MIL" & year >= 1953 & year <= 1965 ~ "MLN",  # Milwaukee Braves -> ATL
    fg_team == "SEA" & year == 1969                 ~ "SEP",  # Seattle Pilots -> MIL
    fg_team == "NYH" & year >= 1903 & year <= 1912 ~ "NYY",  # Highlanders -> NYY
    fg_team == "CHI" & year >= 1876 & year <= 1902 ~ "CHC",  # Chicago NL -> CHC
    TRUE ~ fg_team
  )
}

# When a FanGraphs file was pulled, as well as can be known. The files are tracked in
# git, so after a clone or a checkout their modification time is the checkout, not the
# pull: a file unchanged since its last commit is dated by that commit; only a file
# changed since (pulled here and not yet committed) is dated by its modification time.
fg_file_date <- function(path) {
  git <- function(...) tryCatch(suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE)),
                                error = function(e) character(0))
  changed   <- git("status", "--porcelain", "--", shQuote(path))
  committed <- git("log", "-1", "--format=%cI", "--", shQuote(path))
  if (length(changed) == 0 && length(committed) == 1 && nzchar(committed)) return(committed)
  format(file.mtime(path), "%Y-%m-%dT%H:%M:%S%z")
}

# Returns list(rows, file): the season's rows (NULL if none) and one line about the
# file itself (rows held, rows FanGraphs reported) for the checks.
read_fg_season <- function(path) {
  d <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  rows <- d$rows
  n_rows <- if (is.null(nrow(rows))) 0L else nrow(rows)
  file_info <- tibble::tibble(file = path, rows = n_rows,
                              total = suppressWarnings(as.numeric(d$totalCount %||% NA)))
  if (n_rows == 0) return(list(rows = NULL, file = file_info))
  for (col in c("GS", "IP", "PA", "G", "Pos", "position", "xMLBAMID", "playerid")) {
    if (!col %in% names(rows)) rows[[col]] <- NA
  }
  season <- tibble::tibble(
    year_ID   = as.integer(rows$Season),
    fg_team   = as.character(rows$TeamName),
    mlb_ID    = suppressWarnings(as.integer(rows$xMLBAMID)),
    fg_id     = as.character(rows$playerid),
    name_common = as.character(rows$PlayerName),
    WAR       = suppressWarnings(as.numeric(rows$WAR)),
    G         = suppressWarnings(as.integer(rows$G)),
    GS        = suppressWarnings(as.integer(rows$GS)),
    PA        = suppressWarnings(as.numeric(rows$PA)),
    # bat files carry a numeric positional share in `Pos`; the label is `position`
    fg_pos    = as.character(if (is.character(rows$position)) rows$position else if (is.character(rows$Pos)) rows$Pos else NA)
  )
  list(rows = season, file = file_info)
}

# All seasons of one stat type; attr "fg_files" carries the per-file line from read_fg_season()
load_fg_table <- function(stats) {
  files <- list.files(FG_DIR, pattern = sprintf("^%s_\\d{4}\\.json$", stats), full.names = TRUE)
  if (length(files) == 0) stop("No FanGraphs ", stats, " files in ", FG_DIR,
                               "; run the browser pull first (see fangraphs_data.R header).")
  seasons <- lapply(files, read_fg_season)
  out <- bind_rows(lapply(seasons, function(s) s$rows))
  attr(out, "fg_files") <- bind_rows(lapply(seasons, function(s) s$file))
  out
}

# Returns list(batting, pitching) shaped like load_war_data()'s output.
# `war_bat_br` / `war_pitch_br` are the Baseball-Reference feeds, used for the
# MLBAM -> BR id crosswalk and for primary positions.
load_fg_war_data <- function(war_bat_br, war_pitch_br) {
  message("Loading FanGraphs WAR from ", FG_DIR, "...")
  id_map <- br_id_map(war_bat_br, war_pitch_br)

  # Players are labelled with the Baseball-Reference feeds' common name (latest season),
  # so both sources name a player the same way. FanGraphs' PlayerName carries legal
  # suffixes and birth names that no chart reader uses ("Nolan Ryan Jr.", "Chipper Jones Jr.").
  br_names <- bind_rows(war_bat_br %>% select(player_ID, year_ID, name_common),
                        war_pitch_br %>% select(player_ID, year_ID, name_common)) %>%
    filter(!is.na(player_ID), !is.na(name_common)) %>%
    group_by(player_ID) %>%
    slice_max(order_by = year_ID, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(player_ID, br_name = name_common)

  # Secondary crosswalk (FanGraphs id -> BR id, from the Chadwick register) for
  # the few rows that carry no MLBAM id. Built once; see data_cache/fg_id_crosswalk.csv.
  xwalk_path <- file.path(SUPP_DIR, "fg_id_crosswalk.csv")
  fg_xwalk <- if (file.exists(xwalk_path)) {
    x <- readr::read_csv(xwalk_path, show_col_types = FALSE, col_types = "cc")
    setNames(x$bbref_id, x$fg_id)
  } else c()

  # FanGraphs files both St. Louis clubs of 1884-86 under "STL": the American
  # Association Browns (today's Cardinals) and the Maroons (Union Association 1884,
  # National League 1885-86), who belong to no current franchise. Baseball-Reference
  # keeps them apart (STL and SLM), so its feed decides which club a FanGraphs row
  # belongs to: the club the player appeared for that season or, if he played for
  # both, the one whose games played match the row (his batting games for a batting
  # row, pitching games for a pitching row, when that feed has him).
  # validate_war_data() compares every franchise-season's plate appearances between
  # the two sources, which is how this was found and how any other shared code
  # would show up.
  st_louis_clubs <- bind_rows(
    war_bat_br   %>% transmute(player_ID, year_ID, team_ID, feed = "batter",  G = suppressWarnings(as.numeric(G))),
    war_pitch_br %>% transmute(player_ID, year_ID, team_ID, feed = "pitcher", G = suppressWarnings(as.numeric(G)))) %>%
    filter(year_ID %in% 1884:1886, team_ID %in% c("STL", "SLM")) %>%
    group_by(player_ID, year_ID, team_ID, feed) %>%
    summarise(G = sum(G, na.rm = TRUE), .groups = "drop")
  split_st_louis <- function(d, player_type) {
    hit <- which(d$fg_team == "STL" & d$year_ID %in% 1884:1886 & !is.na(d$player_ID))
    if (length(hit) == 0) return(d)
    unknown <- character(0); unclear <- character(0)
    for (i in hit) {
      who <- sprintf("%s %d", d$name_common[i], d$year_ID[i])
      clubs <- st_louis_clubs[st_louis_clubs$player_ID == d$player_ID[i] & st_louis_clubs$year_ID == d$year_ID[i], ]
      if (nrow(clubs) == 0) { unknown <- c(unknown, who); next }
      if (any(clubs$feed == player_type)) clubs <- clubs[clubs$feed == player_type, ]
      if (length(unique(clubs$team_ID)) == 1) { d$team_ID[i] <- clubs$team_ID[1]; next }
      # on both clubs that season: the row's games must single out one of them
      gap <- abs(clubs$G - d$G[i])
      if (anyNA(gap) || sum(gap == min(gap)) != 1) { unclear <- c(unclear, who); next }
      d$team_ID[i] <- clubs$team_ID[which.min(gap)]
    }
    if (length(unknown) > 0) {
      stop("FanGraphs lists St. Louis players of 1884-86 whom Baseball-Reference has on neither St. Louis club: ",
           paste(unknown, collapse = ", "))
    }
    twice <- d[hit, ] %>% count(player_ID, year_ID, team_ID) %>% filter(n > 1)
    if (length(unclear) > 0 || nrow(twice) > 0) {
      stop("cannot tell which St. Louis club these FanGraphs rows of 1884-86 belong to (games played do not single one out): ",
           paste(unique(c(unclear, sprintf("%s %d", twice$player_ID, twice$year_ID))), collapse = ", "))
    }
    d
  }

  convert <- function(d, player_type) {
    d <- d %>%
      mutate(
        team_ID   = fg_team_to_br(fg_team, year_ID),
        player_ID = coalesce(unname(id_map[as.character(mlb_ID)]), unname(fg_xwalk[fg_id])),
        stint_ID  = 1L,
        player_type = player_type
      ) %>%
      left_join(br_names, by = "player_ID") %>%
      mutate(name_common = coalesce(br_name, name_common)) %>%
      select(-br_name) %>%
      split_st_louis(player_type) %>%
      group_by(player_ID, year_ID, team_ID) %>%
      mutate(stint_ID = row_number()) %>%
      ungroup()
    # Report only rows that would otherwise reach a chart (post-1900, mapped
    # franchise); Negro League rows have no MLBAM ids and no franchise either way.
    unmatched <- d %>% filter(is.na(player_ID), year_ID >= 1901, !is.na(franchise_map(team_ID, year_ID)))
    if (nrow(unmatched) > 0) {
      message(sprintf("  %s: %d franchise rows (%.1f WAR) have no Baseball-Reference id and are dropped: %s",
                      player_type, nrow(unmatched), sum(unmatched$WAR, na.rm = TRUE),
                      paste(head(unique(unmatched$name_common), 8), collapse = ", ")))
    }
    d %>% filter(!is.na(player_ID))
  }

  bat_raw <- load_fg_table("bat"); pit_raw <- load_fg_table("pit")
  fg_files <- bind_rows(attr(bat_raw, "fg_files"), attr(pit_raw, "fg_files"))
  bat   <- convert(bat_raw, "batter")
  pitch <- convert(pit_raw, "pitcher") %>% mutate(primary_pos = "P")

  # Same primary-position rule as the BR path (most career games at a position)
  bat <- bat %>% left_join(primary_position_table(), by = c("player_ID" = "playerID"))

  unmapped <- bind_rows(bat, pitch) %>%
    mutate(franchise = franchise_map(team_ID, year_ID)) %>%
    filter(is.na(franchise), year_ID >= 1901) %>%
    count(team_ID, name = "rows")
  if (nrow(unmapped) > 0) {
    message("  FanGraphs team codes not in franchise_map (post-1900 rows dropped downstream): ",
            paste(sprintf("%s(%d)", unmapped$team_ID, unmapped$rows), collapse = " "))
  }

  message(sprintf("FanGraphs data loaded: seasons %d-%d, %d batting + %d pitching rows.",
                  min(bat$year_ID), max(bat$year_ID), nrow(bat), nrow(pitch)))
  list(batting = bat, pitching = pitch, fg_files = fg_files)
}
