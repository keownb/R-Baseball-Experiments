# render.R
# Renders one family of plots (grid explorer or team breakdowns) for one WAR
# source, in parallel, and writes a manifest describing exactly what was
# rendered from which data. Replaces generate_all_plots.R / generate_team_breakdowns.R
# (kept as thin wrappers).
#
#   Rscript render.R grid       br|fg [--root DIR] [--cores N] [--only REGEX]
#   Rscript render.R breakdowns br|fg [--root DIR] [--cores N] [--only REGEX]
#                                     [--untagged]
#
# --root  folder to write under (default build/stage, the folder build.sh renders into;
#         nothing is rendered into a folder that git tracks)
# --only  render just the jobs whose id matches REGEX (debugging)
# --untagged  draw the site's charts without the player tags of the hover names
#         (tag_svg.R): the files the site served before them (comparisons, debugging;
#         the site's build always tags)
#
# Safety properties:
#   * the data is validated (pipeline_checks.R) before any plot is rendered;
#   * workers source the function library FIRST and receive the parent's data
#     and reference tables AFTER, then prove they hold the same seasons as the
#     parent (the previous scripts did this in the other order, so workers
#     silently fell back to bare Lahman tables and the default WAR source);
#   * every job error is collected and the run fails if any job failed;
#   * a manifest (root/build/manifest_<kind>_<src>.json) records inputs and
#     per-plot facts (seasons, postseason years drawn, caption) for validation.

suppressPackageStartupMessages({
  source("franchise_war_functions.R")
  source("team_position_breakdown.R")
  source("render_job.R")
  source("pipeline_jobs.R")
  source("pipeline_checks.R")
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("usage: Rscript render.R grid|breakdowns br|fg [--root DIR] [--cores N] [--only REGEX] [--untagged]")
KIND <- match.arg(args[1], c("grid", "breakdowns"))
SRC  <- match.arg(args[2], WAR_SOURCES)
opt  <- function(flag, default) { i <- match(flag, args); if (is.na(i) || i == length(args)) default else args[i + 1] }
ROOT    <- opt("--root", "build/stage")
N_CORES <- as.integer(opt("--cores", parallel::detectCores()))
ONLY    <- opt("--only", NULL)
PLAYER_TAGS <- !"--untagged" %in% args

message(sprintf("=== render %s / %s -> %s ===", KIND, SRC, ROOT))
war_data <- load_war_data(source = SRC)
WAR_bat <- war_data$batting; WAR_pitch <- war_data$pitching
common_cols <- c("year_ID", "player_ID", "name_common", "team_ID", "WAR", "player_type", "primary_pos")
WAR_combined <- bind_rows(WAR_bat %>% select(all_of(common_cols)),
                          WAR_pitch %>% select(all_of(common_cols)))
# The grid's pitcher views: pitching WAR plus the pitchers' own hitting (see pitcher_view_rows())
WAR_pitchers <- pitcher_view_rows(WAR_bat, WAR_pitch)

# Refuse to render from data that fails the hard checks
validate_war_data(war_data, SRC, stop_on_failure = TRUE)
DATA_MAX_YEAR <- max(WAR_bat$year_ID)
REF_MAX_YEARS <- vapply(REF_TABLES, function(t) max(t$yearID, na.rm = TRUE), numeric(1))

message("=== Shared data ===")
pos_year_stats <- compute_position_year_stats(WAR_bat, WAR_pitch)
award_data <- load_award_data()
# every player's FanGraphs id, for the links of the fWAR charts (tag_svg.R)
FG_IDS <- if (SRC == "fg") player_fg_ids(WAR_bat, WAR_pitch) else NULL

jobs <- all_jobs(KIND, SRC, ROOT, PLOT_EXT)
if (!is.null(ONLY)) jobs <- Filter(function(j) grepl(ONLY, j$id), jobs)
for (d in unique(dirname(vapply(jobs, function(j) j$fname, character(1))))) dir.create(d, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(ROOT, "build"), showWarnings = FALSE, recursive = TRUE)
message(sprintf("=== %d jobs | %d cores | player tags %s ===", length(jobs), N_CORES, if (PLAYER_TAGS) "on" else "OFF (--untagged)"))

# ---- Workers: source FIRST, then export state, then verify -------------------
cl <- parallel::makeCluster(N_CORES)
on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
invisible(parallel::clusterEvalQ(cl, suppressPackageStartupMessages({
  source("franchise_war_functions.R"); source("team_position_breakdown.R"); source("render_job.R")
})))
parallel::clusterExport(cl, c("WAR_bat", "WAR_pitch", "WAR_combined", "WAR_pitchers", "pos_year_stats", "award_data",
                              "REF_TABLES", "WAR_SOURCE", "FG_IDS", "PLAYER_TAGS"))
worker_state <- parallel::clusterCall(cl, function() {
  list(src = WAR_SOURCE, ref_null = is.null(REF_TABLES),
       ref_max = vapply(REF_TABLES, function(t) max(t$yearID, na.rm = TRUE), numeric(1)),
       bat_max = max(WAR_bat$year_ID), pitch_max = max(WAR_pitch$year_ID))
})
for (w in worker_state) {
  if (!identical(w$src, SRC) || w$ref_null || !identical(w$ref_max[names(REF_MAX_YEARS)], REF_MAX_YEARS) ||
      w$bat_max != DATA_MAX_YEAR) {
    stop("worker state does not match parent: ", paste(capture.output(str(w)), collapse = "\n"))
  }
}
message("workers verified: source=", SRC, ", reference tables through ",
        paste(sprintf("%s=%d", names(REF_MAX_YEARS), REF_MAX_YEARS), collapse = " "))

# ---- Job runner ---------------------------------------------------------------
render_job <- function(job) {
  t0 <- Sys.time()
  out <- tryCatch({
    p <- render_one_job(job, player_tags = isTRUE(job$lm) && PLAYER_TAGS)   # render_job.R: which function, which arguments, which size
    meta <- attr(p, "meta")
    tags <- attr(p, "player_tags")
    list(id = job$id, file = job$fname, ok = TRUE, bytes = file.info(job$fname)$size,
         seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")),
         max_year = meta$max_year, caption = meta$caption,
         postseason_years = meta$postseason_years, postseason_max_year = meta$postseason_max_year,
         n_top = meta$n_top, layers = if (isTRUE(job$lm)) meta$layers else NULL,
         # what the second pass did (label_repair.R, settle_team_chart()) and what the finished file shows
         labels_moved = attr(p, "labels_moved"),
         names_moved = attr(p, "names_moved"), names_below = attr(p, "settled")$names_below,
         names_off_line = attr(p, "settled")$names_off_line,
         markers_found = attr(p, "problems")$markers,
         gold_under_labels = attr(p, "problems")$gold_under_labels, dots_under_labels = attr(p, "problems")$dots_under_labels,
         labels_on_labels = attr(p, "problems")$labels_on_labels, labels_hidden = attr(p, "problems")$labels_hidden, labels_on_gap_lines = attr(p, "problems")$labels_on_gap_lines,
         names_on_labels = attr(p, "problems")$names_on_labels, names_on_connectors = attr(p, "problems")$names_on_connectors,
         names_cut = attr(p, "problems")$names_cut,
         # the hover names' player tags (tag_svg.R): how many players and elements were tagged,
         # ids missing or malformed, and tooltip totals that differ from the end of the drawn
         # line for no reason the tagger knows (each must be 0; the output check reads them)
         tag_entities = tags$entities, tag_line_elements = tags$line_elements, tag_texts = tags$texts_tagged,
         tag_ids_missing = tags$ids_missing, tag_ids_malformed = tags$ids_malformed,
         tag_war_checked = tags$war_checked, tag_war_one_season_stays = tags$war_one_season_stays,
         tag_war_unexplained = tags$war_unexplained, tag_dup_groups = tags$dup_groups)
  }, error = function(e) list(id = job$id, file = job$fname, ok = FALSE, error = conditionMessage(e)))
  out
}

t0 <- Sys.time()
results <- parallel::parLapplyLB(cl, jobs, render_job)
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
parallel::stopCluster(cl); on.exit()

failed <- Filter(function(r) !isTRUE(r$ok), results)
manifest <- list(
  kind = KIND, source = SRC, root = ROOT, rendered_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  r_version = R.version.string, lahman_version = as.character(packageVersion("Lahman")),
  data_max_year = DATA_MAX_YEAR, ref_max_years = as.list(REF_MAX_YEARS),
  br_feed_mtime = lapply(c(bat = "bat", pitch = "pitch"), function(w)
    format(file.mtime(file.path(SUPP_DIR, sprintf("br_war_daily_%s.txt", w))), "%Y-%m-%dT%H:%M:%S%z")),
  # FanGraphs is pulled by hand: record when the latest season's files were pulled
  # (their last commit, or their modification time if changed since; see fg_file_date())
  fg_feed_date = if (is.null(war_data$fg_files)) NULL else lapply(c(bat = "bat", pit = "pit"), function(w) {
    f <- war_data$fg_files %>% filter(basename(file) == sprintf("%s_%d.json", w, DATA_MAX_YEAR))
    if (nrow(f) == 1) fg_file_date(f$file) else NA_character_
  }),
  n_jobs = length(jobs), n_failed = length(failed), seconds = round(elapsed, 1),
  player_tags = PLAYER_TAGS,
  plots = results)
jsonlite::write_json(manifest, manifest_path(KIND, SRC, ROOT), auto_unbox = TRUE, pretty = TRUE, null = "null")

if (length(failed) > 0) {
  for (f in failed) message(sprintf("FAILED %s: %s", f$id, f$error))
  stop(sprintf("%d of %d jobs failed", length(failed), length(jobs)))
}
message(sprintf("=== Done: %d items in %.0fs (%.1f/s); manifest %s ===",
                length(results), elapsed, length(results) / elapsed, manifest_path(KIND, SRC, ROOT)))
