#!/usr/bin/env bash
# build.sh — the one way to update the site.
#
#   ./build.sh                 refresh data, validate, render both WAR sources into a
#                              staging dir, validate the outputs, swap them into docs/
#   ./build.sh --deploy        ...then `npx wrangler deploy` and verify the live site
#   ./build.sh --no-refresh    reuse cached feeds (debugging only; freshness check becomes a warning)
#   ./build.sh --br-only | --fg-only
#   ./build.sh --from-stage [--deploy]   skip refresh and render; validate and install the existing build/stage
#                              under the stamp of the build that rendered it
#
# Every step must succeed for the next to run (set -e, pipefail). Rendering goes
# to build/stage/ and only replaces docs/ after pipeline_checks.R has verified
# the rendered files against the data, so docs/ is never left half-updated.
# Logs for each build are kept under build/logs/<stamp>/.
set -euo pipefail
cd "$(dirname "$0")"

# The last line this script prints, on every way out (the end, a step that failed under set -e, an
# argument it refused, an interrupt): BUILD_EXIT=<status>. The QA's criterion A1 reads that line,
# so the output caught with `> build.log 2>&1` is the build log, with nothing to add by hand.
trap 'echo "BUILD_EXIT=$?"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

RSCRIPT=${RSCRIPT:-$([ -x /opt/homebrew/bin/Rscript ] && echo /opt/homebrew/bin/Rscript || command -v Rscript)}
DEPLOY=0; REFRESH=1; FROM_STAGE=0; SOURCES="br fg"
for a in "$@"; do
  case "$a" in
    --deploy) DEPLOY=1 ;;
    --from-stage) FROM_STAGE=1; REFRESH=0 ;;
    --no-refresh) REFRESH=0 ;;
    --br-only) SOURCES="br" ;;
    --fg-only) SOURCES="fg" ;;
    *) echo "unknown argument: $a" >&2; exit 2 ;;
  esac
done

NOW=$(date +%Y%m%d%H%M)
STAMP=$NOW
STAGE=build/stage
LOG=build/logs/$NOW
if [ "$FROM_STAGE" = 1 ]; then
  [ -d "$STAGE/build" ] || { echo "no $STAGE to resume from" >&2; exit 2; }
  # A stage keeps the stamp of the build that rendered it. Installed or deployed again it
  # goes out under that stamp, so what is published is byte for byte what was built and
  # checked, the build record included, and that build's log names it. (A stage from
  # before December 2026 has no stamp of its own and gets a new one.)
  if [ -f "$STAGE/BUILD_STAMP" ]; then
    STAMP=$(tr -d '[:space:]' < "$STAGE/BUILD_STAMP")
    printf '%s' "$STAMP" | grep -Eq '^[0-9]{12}$' || { echo "$STAGE/BUILD_STAMP is not a build stamp" >&2; exit 2; }
  fi
else
  rm -rf "$STAGE"; mkdir -p "$STAGE"
  echo "$STAMP" > "$STAGE/BUILD_STAMP"
fi
mkdir -p "$LOG"
log() { printf '[%s] %s\n' "$(date +%H:%M:%S)" "$*" | tee -a "$LOG/build.log"; }
log "build $STAMP  sources: $SOURCES  refresh: $REFRESH  deploy: $DEPLOY  R: $RSCRIPT"

# 1. Fresh data: Baseball-Reference feeds and the MLB Stats API supplement for
#    seasons newer than the installed Lahman package.
if [ "$REFRESH" = 1 ]; then
  log "step 1/7  refreshing data"
  "$RSCRIPT" -e 'suppressMessages(source("franchise_war_functions.R")); invisible(load_war_data(refresh = TRUE))' 2>&1 | tee "$LOG/refresh.log"
else
  log "step 1/7  skipping data refresh (--no-refresh)"
  # ...and keep what is cached whatever its age: the Baseball-Reference feeds and an open
  # season's supplement (see keep_cached_data() in supplemental_data.R)
  export WAR_KEEP_CACHED_FEEDS=1
fi

# 2. Hard data checks per source (season coverage, mappings, positions, postseason, awards)
FRESH_FLAG=""; [ "$REFRESH" = 1 ] && FRESH_FLAG="--require-fresh"
[ "$FROM_STAGE" = 1 ] || for s in $SOURCES; do
  log "step 2/7  validating data ($s)"
  "$RSCRIPT" pipeline_checks.R data "$s" $FRESH_FLAG 2>&1 | tee "$LOG/data_$s.log"
done

# 3. Render into the staging directory
if [ "$FROM_STAGE" = 1 ]; then log "step 3/7  reusing rendered $STAGE (--from-stage)"; fi
[ "$FROM_STAGE" = 1 ] || for s in $SOURCES; do
  for k in grid breakdowns; do
    log "step 3/7  rendering $k ($s)"
    "$RSCRIPT" render.R "$k" "$s" --root "$STAGE" 2>&1 | tee "$LOG/render_${k}_$s.log"
  done
done

# 4. Validate the rendered files against the data (completeness, manifests,
#    captions, latest postseason lines actually drawn, HTML filename contract)
log "step 4/7  validating outputs"
"$RSCRIPT" pipeline_checks.R outputs "$STAGE" --sources "$(echo $SOURCES | tr ' ' ,)" 2>&1 | tee "$LOG/outputs.log"

# 5. Install staged output into docs/ (old dir is moved aside first, then removed).
#    The stage is copied, not moved, so --from-stage can re-validate and redeploy it.
log "step 5/7  installing into docs/"
for s in $SOURCES; do
  sfx=""; [ "$s" = fg ] && sfx="_fg"
  for d in "plots$sfx" "data$sfx" "team_breakdowns$sfx"; do
    rm -rf "docs/$d.old"
    [ -d "docs/$d" ] && mv "docs/$d" "docs/$d.old"
    cp -R "$STAGE/$d" "docs/$d"
    rm -rf "docs/$d.old"
  done
done
mkdir -p docs/build; cp "$STAGE"/build/*.json docs/build/

# 6. Stamp: cache-buster in the pages and a build record the live check reads back.
#    A stage installed again under its own stamp keeps the record docs/ already has of it
#    (built_at is when the charts were built), so nothing in docs/ changes.
log "step 6/7  stamping build $STAMP"
perl -pi -e "s/\?v=\d+/?v=$STAMP/g" docs/war_explorer.html docs/team_breakdown.html
"$RSCRIPT" -e '
  suppressPackageStartupMessages(source("pipeline_jobs.R"))
  args <- commandArgs(TRUE); stamp <- args[1]; srcs <- strsplit(args[2], " ")[[1]]
  old <- if (args[3] == "1" && file.exists("docs/build.json")) tryCatch(jsonlite::fromJSON("docs/build.json"), error = function(e) NULL)
  if (!is.null(old) && identical(as.character(old$build), stamp) && identical(as.character(old$sources), srcs)) quit(save = "no")
  m <- lapply(srcs, function(s) jsonlite::fromJSON(manifest_path("grid", s, "docs"), simplifyVector = FALSE))
  fg <- if ("fg" %in% srcs) m[[match("fg", srcs)]]$fg_feed_date else NULL   # hand-pulled: when the latest season was fetched
  b <- list(build = stamp, built_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), sources = srcs,
            data_max_year = m[[1]]$data_max_year, lahman_version = m[[1]]$lahman_version,
            br_feed_mtime = m[[1]]$br_feed_mtime, fg_feed_date = fg, r_version = m[[1]]$r_version,
            files = sum(vapply(srcs, function(s) length(expected_files(s, "docs")), numeric(1))))
  b <- b[!vapply(b, is.null, logical(1))]
  jsonlite::write_json(b, "docs/build.json", auto_unbox = TRUE, pretty = TRUE)' "$STAMP" "$SOURCES" "$FROM_STAGE"
cat docs/build.json | tee -a "$LOG/build.log"

# 7. Deploy and verify the live site serves exactly what is in docs/
if [ "$DEPLOY" = 1 ]; then
  # What the live check will compare, chosen before anything is deployed: the pages, and
  # for every source in this build two fixed charts plus three picked at random (so a
  # FanGraphs-only build is checked against FanGraphs files, and repeated deploys sample
  # different charts), and the zoom library the pages load from this site. HTML is served
  # extensionless (/war_explorer); assets by exact path.
  files="war_explorer.html team_breakdown.html index.html about.html changelog.html vendor/panzoom-4.5.1.min.js"
  for s in $SOURCES; do
    sfx=""; [ "$s" = fg ] && sfx="_fg"
    files="$files plots$sfx/all_1901.svg team_breakdowns$sfx/MIL_linear_const.svg"
    files="$files $(cd docs && ls "plots$sfx"/*.svg "team_breakdowns$sfx"/*.svg | awk 'BEGIN { srand() } { print rand() "\t" $0 }' | sort -n | awk 'NR <= 3' | cut -f2 | tr '\n' ' ')"
  done
  log "step 7/7  deploying"
  npx wrangler deploy 2>&1 | tee "$LOG/deploy.log"
  SITE=${SITE:-https://baseball.bricekeown.net}
  log "verifying live site"
  # Edge nodes can serve the previous version for a minute after a deploy, so a
  # mismatch is retried before it counts as a failure.
  bad=""
  for attempt in 1 2 3 4 5 6; do
    bad=""
    live=$(curl -fsS "$SITE/build.json?nocache=$NOW-$attempt" 2>/dev/null | "$RSCRIPT" -e 'cat(tryCatch(jsonlite::fromJSON(file("stdin"))$build, error = function(e) "unreadable"))' 2>/dev/null) || live="unreachable"
    [ "$live" = "$STAMP" ] || bad=" build.json(says:$live)"
    for f in $files; do
      [ -f "docs/$f" ] || { bad="$bad $f(not-in-docs)"; continue; }
      url="$SITE/${f%.html}"; [ "$f" = index.html ] && url="$SITE/"
      want=$(shasum -a 256 "docs/$f" | cut -d' ' -f1)
      got=$(curl -fsSL "$url?nocache=$NOW-$attempt" 2>/dev/null | shasum -a 256 | cut -d' ' -f1) || got="unreachable"
      [ "$want" = "$got" ] || bad="$bad $f"
    done
    # ...and an address from before the overlays were layers still leads to its chart (docs/_redirects)
    rd=$(curl -s -o /dev/null -w '%{http_code} %{redirect_url}' "$SITE/plots/all_1901_all.svg" 2>/dev/null) || rd="unreachable"
    case "$rd" in "301 "*"/plots/all_1901.svg") ;; *) bad="$bad old-chart-address(answers:$rd)" ;; esac
    [ -z "$bad" ] && break
    log "live site does not match docs/ yet (attempt $attempt of 6):$bad"
    [ "$attempt" = 6 ] || sleep 20
  done
  [ -z "$bad" ] || { log "LIVE CHECK FAILED: the live site differs from docs/ for:$bad"; exit 1; }
  log "live site verified: build.json and $(echo $files | wc -w | tr -d ' ') files match docs/, and an old chart address redirects"
else
  log "step 7/7  not deploying (pass --deploy)"
fi
log "build $STAMP complete"
