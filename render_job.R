# render_job.R
# How ONE job of pipeline_jobs.R is drawn and saved. This is the only place that knows
# which plotting function a job is drawn with, with which arguments and at which size.
# render.R calls render_one_job() for every job of a build; the QA's plain render
# (criterion D1) calls the same function with layer_marks = FALSE, so the two cannot
# drift apart when an argument is added here.
#
# Source it after franchise_war_functions.R and team_position_breakdown.R. The function
# reads the data of the WAR source at hand from the global environment, under the names
# the plotting functions use: WAR_bat, WAR_pitch, WAR_combined, WAR_pitchers,
# pos_year_stats, award_data (render.R loads them and gives them to its workers), and on
# FanGraphs, FG_IDS (player_fg_ids() in tag_svg.R; worked out here if it is not there).

PLOT_WIDTH <- 20; GRID_HEIGHT <- 24; PLOT_DPI <- 150

# Draw one job and save it at job$fname. Returns the plot (its attributes hold what the
# manifest records); a grid_csv job writes the table and returns the plot it came from.
#
# layer_marks: TRUE for the file the site serves (the switchable layers and the legends
#   become groups, see SWITCHABLE LAYERS in franchise_war_functions.R; the finished file
#   is then read back and its label problems counted). FALSE draws the plain picture of
#   the same job: the same function, arguments and size, no marks, written straight
#   through ggsave, so the file is what ggplot draws and nothing has rewritten it. A job
#   of the site (job$lm) is drawn in two passes either way, its labels settled.
# player_tags: TRUE (with layer marks, the default) tags the file's player lines, labels and
#   names and writes the chart's table of players into it, for the pages' hover names and
#   links (tag_svg.R). FALSE draws the site's chart without them: with the tags and the
#   table taken out, a tagged file is byte for byte that untagged one (the tagger checks
#   it). The plain picture (layer_marks = FALSE) is never tagged.
render_one_job <- function(job, layer_marks = isTRUE(job$lm), player_tags = layer_marks) {
  if (layer_marks && !isTRUE(job$lm)) stop("render_one_job: layer marks asked for a job that is not a chart of the site: ", job$id)
  if (player_tags && !layer_marks) stop("render_one_job: player tags are written only into a chart drawn with layer marks: ", job$id)
  tagged <- NULL
  save_it <- function(p, height) {
    if (layer_marks || tolower(tools::file_ext(job$fname)) != "svg") {
      tagged <<- attr(save_plot(job$fname, p, PLOT_WIDTH, height, PLOT_DPI,
                                player_tags = if (player_tags) player_tags_of(job, p) else NULL), "player_tags")
    } else ggsave(job$fname, plot = p, width = PLOT_WIDTH, height = height, device = svglite::svglite)
  }
  if (job$kind == "grid" || job$kind == "grid_csv") {
    war_src <- switch(job$sn, batting = WAR_bat, pitching = WAR_pitchers, combined = WAR_combined)
    if (job$kind == "grid_csv") {
      p <- generate_franchise_war_plot(war_src, job$tl, start_year = job$era, position_filter = job$pf)
      export_plot_data(p, job$fname)
    } else {
      # the site's charts get their labels moved off the award markers (a second pass:
      # see label_repair.R); the landing-card PNG is drawn in one pass
      grid_plot <- if (isTRUE(job$lm)) function(...) generate_franchise_war_plot_settled(..., width = PLOT_WIDTH, height = GRID_HEIGHT, last_resort = isTRUE(job$lr)) else generate_franchise_war_plot
      p <- grid_plot(war_src, job$tl, start_year = job$era, position_filter = job$pf,
        variable_width = job$vw, pos_year_stats = if (job$vw) pos_year_stats else NULL,
        show_awards = job$sa, award_data = if (job$sa) award_data else NULL, show_postseason = job$sp,
        layer_marks = layer_marks)
      save_it(p, GRID_HEIGHT)
      # how the labels came out in the file itself: the award markers still under one
      if (layer_marks) attr(p, "problems") <- count_chart_problems(job$fname, GRID_HEIGHT * 72)
    }
  } else {
    # the site's charts get their labels and gap-year names settled against where the labels
    # really land (a second pass: see settle_team_chart()); the landing-card PNG is drawn in one pass
    team_plot <- if (isTRUE(job$lm)) function(...) generate_team_position_plot_settled(..., width = PLOT_WIDTH) else generate_team_position_plot
    p <- team_plot(WAR_bat, WAR_pitch, team_code = job$tc, team_name = job$tn,
      show_postseason = job$sp, log_scale = job$il,
      variable_width = job$iz, pos_year_stats = if (job$iz) pos_year_stats else NULL,
      show_awards = job$sa, award_data = if (job$sa) award_data else NULL,
      layer_marks = layer_marks,
      since = job$since)      # NULL but for the six clubs' "current club only" charts (pipeline_jobs.R)
    save_it(p, 3 * attr(p, "n_positions") + 2)
    # how the labels and gap-year names came out in the file itself: any marker under a
    # label, any name with a label or a connector on it, any name cut off
    if (layer_marks) attr(p, "problems") <- count_chart_problems(job$fname, (3 * attr(p, "n_positions") + 2) * 72)
  }
  attr(p, "player_tags") <- tagged
  p
}

# What the tagger needs for one chart of the site: its WAR source, its name as the pages
# ask for it (folder/name), the column its panels are drawn by, the chart's own seasons
# per player and panel (attr "hover_seasons" of the plotting functions) and, on FanGraphs,
# every player's FanGraphs id.
player_tags_of <- function(job, p) {
  src <- if (identical(WAR_SOURCE, "fg")) "fg" else "br"
  if (src == "fg" && is.null(get0("FG_IDS", envir = globalenv()))) assign("FG_IDS", player_fg_ids(WAR_bat, WAR_pitch), envir = globalenv())
  seasons <- attr(p, "hover_seasons")
  if (is.null(seasons)) stop("render_one_job: the plot of ", job$id, " carries no seasons for the hover names")
  list(src = src, chart = paste0(basename(dirname(job$fname)), "/", job$id),
       panel_col = if (job$kind == "grid") "franchise" else "position",
       seasons = seasons, fg_ids = if (src == "fg") get("FG_IDS", envir = globalenv()) else NULL)
}
