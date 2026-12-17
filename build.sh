#!/usr/bin/env bash
# build.sh — the one way to build the site's charts, and to put the charts online.
#
#   ./build.sh                 refresh data, validate, render both WAR sources into build/stage,
#                              validate the outputs against the built pages, put the data
#                              tables and the build record into site/public/, build the pages
#                              (Astro) and assemble build/served: the whole site as it is served
#   ./build.sh --deploy        ...then upload the charts that changed to the R2 bucket and
#                              verify every chart there. THE PAGES ARE NOT DEPLOYED FROM HERE:
#                              pages, data tables and build record go live when the commit
#                              that carries them reaches master (GitHub Actions deploys it)
#   ./build.sh --no-refresh    reuse cached feeds (debugging only; freshness check becomes a warning)
#   ./build.sh --br-only | --fg-only   one WAR source; the other's charts and the Bottom 5 charts
#                              stay as they are in build/served
#   ./build.sh --b5-only       only the Bottom 5 charts (bottom5/render_bottom5.R, about 2 minutes
#                              and the pages); the WAR charts stay as they are in build/served.
#                              Never refreshes: the Baseball-Reference feeds are read from the
#                              cache as they are, and their age is a warning (as with --no-refresh)
#   ./build.sh --from-stage [--deploy]   skip refresh and render; validate and install the existing
#                              build/stage under the stamp of the build that rendered it
#   ./build.sh --check-live    build nothing: compare the live site with build/served (the build
#                              record, every page, the zoom library, every chart, an old chart
#                              address). For after GitHub Actions has deployed the pages.
#
# Every step must succeed for the next to run (set -e, pipefail). Rendering goes to build/stage/
# and nothing tracked by git (site/public/) is touched before pipeline_checks.R has verified the
# rendered files against the data and the built pages. Logs: build/logs/<stamp>/.
#
# Where things are after the move to Astro and R2 (December 2026):
#   site/src/        the pages' sources (Astro), the About texts and the blog (Markdown)
#   site/public/     files served as they are: data/, data_fg/ and build.json (written by this
#                    script), vendor/.
#                    Where one of them is a link, this script writes through it and never
#                    replaces it.
#   site/dist/       what `npm run build` makes of the two: pages + everything in public/. Not tracked.
#   build/stage/     one build's rendered output (charts, PNG previews, data tables, manifests)
#   bottom5/         the Bottom 5 page's charts: a chart family of its own (render_bottom5.R,
#                    check_bottom5.R) that this script calls as it calls render.R for a WAR
#                    source. bottom5/build.sh runs the two alone, for work on the chart itself.
#   build/served/    site/dist/ + the five chart folders + build/manifest_*.json: byte for byte
#                    what the live site serves once the charts are synced and the pages deployed.
#                    This is the folder that is verified before a deploy and that the live
#                    checks compare with.
#                    Not tracked; kept between builds (a --br-only build takes the other
#                    source's charts from it).
#   R2 bucket        baseball-charts: plots/, plots_fg/, team_breakdowns/, team_breakdowns_fg/
#                    (442 SVG + 4 PNG) and bottom5_charts/ (36 SVG + 1 PNG). The Worker serves
#                    those addresses from it.
set -euo pipefail
cd "$(dirname "$0")"

# The last line this script prints, on every way out (the end, a step that failed under set -e, an
# argument it refused, an interrupt): BUILD_EXIT=<status>. The QA's criterion A1 reads that line,
# so the output caught with `> build.log 2>&1` is the build log, with nothing to add by hand.
trap 'echo "BUILD_EXIT=$?"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

RSCRIPT=${RSCRIPT:-$([ -x /opt/homebrew/bin/Rscript ] && echo /opt/homebrew/bin/Rscript || command -v Rscript)}
# SOURCES: the WAR sources this build renders. B5: 1 if it renders the Bottom 5 charts too.
DEPLOY=0; REFRESH=1; FROM_STAGE=0; CHECK_LIVE=0; SOURCES="br fg"; B5=1; ONLY=""
for a in "$@"; do
  case "$a" in
    --deploy) DEPLOY=1 ;;
    --from-stage) FROM_STAGE=1; REFRESH=0 ;;
    --no-refresh) REFRESH=0 ;;
    --br-only) SOURCES="br"; B5=0; ONLY="$ONLY$a" ;;
    --fg-only) SOURCES="fg"; B5=0; ONLY="$ONLY$a" ;;
    --b5-only) SOURCES=""; B5=1; REFRESH=0; ONLY="$ONLY$a" ;;
    --check-live) CHECK_LIVE=1 ;;
    *) echo "unknown argument: $a" >&2; exit 2 ;;
  esac
done
[ "$CHECK_LIVE" = 0 ] || [ $# = 1 ] || { echo "--check-live goes alone" >&2; exit 2; }
case "$ONLY" in ""|--br-only|--fg-only|--b5-only) ;; *) echo "one of --br-only, --fg-only, --b5-only at a time" >&2; exit 2 ;; esac
[ "$B5" = 0 ] || [ "$ONLY" != --b5-only ] || REFRESH=0     # whatever the order of the arguments
# what this build renders, as the log and the build record name it: the WAR sources, then b5
FAMILIES="$SOURCES"; [ "$B5" = 0 ] || FAMILIES="${SOURCES:+$SOURCES }b5"

SITE_DIR=site
PUBLIC=$SITE_DIR/public            # files served as they are (or links to them)
DIST=$SITE_DIR/dist                # what `npm run build` writes
STAMP_FILE=$PUBLIC/build.json      # the build record; Astro takes the pages' ?v= stamp from it (site/src/lib/build.ts)
SERVED=build/served                # the whole site as served: $DIST plus the charts
CHART_DIRS="plots plots_fg team_breakdowns team_breakdowns_fg bottom5_charts"
PAGES="war_explorer.html team_breakdown.html bottom5.html index.html about.html changelog.html"
BUCKET=${BUCKET:-baseball-charts}
WRANGLER=${WRANGLER:-$SITE_DIR/node_modules/.bin/wrangler}
SITE=${SITE:-https://baseball.bricekeown.net}
R2_KEYS=build/r2_keys.txt          # the chart keys this Mac last left in the bucket
# Nothing about this project goes to Astro's or wrangler's usage statistics, and npm asks no registry.
export ASTRO_TELEMETRY_DISABLED=1 WRANGLER_SEND_METRICS=false npm_config_update_notifier=false

NOW=$(date +%Y%m%d%H%M)
STAMP=$NOW
STAGE=build/stage
LOG=build/logs/$NOW
if [ "$CHECK_LIVE" = 1 ]; then
  [ -f "$SERVED/build.json" ] || { echo "no $SERVED to compare the live site with (run ./build.sh --from-stage first)" >&2; exit 2; }
  STAMP=$(sed -n 's/.*"build": *"\([0-9]\{12\}\)".*/\1/p' "$SERVED/build.json")
  [ -n "$STAMP" ] || { echo "$SERVED/build.json names no build" >&2; exit 2; }
elif [ "$FROM_STAGE" = 1 ]; then
  [ -d "$STAGE/build" ] || { echo "no $STAGE to resume from" >&2; exit 2; }
  # A stage keeps the stamp of the build that rendered it. Installed or deployed again it
  # goes out under that stamp, so what is published is byte for byte what was built and
  # checked, the build record included, and that build's log names it.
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

# ---- the pages -------------------------------------------------------------------------------

# Astro: site/src + site/public -> site/dist. Installs nothing: site/node_modules must be there
# (`npm ci` in site/ is a download; it is asked for, never done from here).
build_pages() {   # $1: a word for the log file's name
  [ -x "$SITE_DIR/node_modules/.bin/astro" ] || { echo "$SITE_DIR/node_modules is missing (npm ci in $SITE_DIR/ first: a download)" >&2; exit 2; }
  (cd "$SITE_DIR" && npm run build) 2>&1 | tee "$LOG/pages_$1.log"
  local p
  for p in $PAGES; do
    [ -f "$DIST/$p" ] || { echo "the pages' build did not write $DIST/$p" >&2; exit 1; }
  done
}

# build/served = all of site/dist, the five chart folders, the render manifests. Copies are
# APFS clones (cp -c): no time and no disk space, yet real folders, which QA's file list needs
# (it does not look inside a linked folder). Charts of a family this build rendered (a WAR
# source, Bottom 5) come from the stage; the others stay as they were in build/served.
assemble_served() {
  local d from built="" s sfx
  for s in $SOURCES; do
    sfx=""; [ "$s" = fg ] && sfx="_fg"
    built="$built plots$sfx team_breakdowns$sfx"
  done
  [ "$B5" = 0 ] || built="$built bottom5_charts"
  rm -rf "$SERVED.new"; mkdir -p "$SERVED.new"
  cp -cR "$DIST"/. "$SERVED.new"/
  for d in $CHART_DIRS; do
    from="$SERVED/$d"
    case " $built " in *" $d "*) from="$STAGE/$d" ;; esac
    [ -d "$from" ] || { echo "no charts for $d: not rendered in this build and not in $SERVED (build everything once: ./build.sh)" >&2; exit 1; }
    [ ! -e "$SERVED.new/$d" ] || { echo "$DIST holds $d/: charts do not belong in the pages' build" >&2; exit 1; }
    cp -cR "$from" "$SERVED.new/$d"
  done
  mkdir -p "$SERVED.new/build"
  if ls "$SERVED"/build/manifest_*.json > /dev/null 2>&1; then cp -c "$SERVED"/build/manifest_*.json "$SERVED.new/build/"; fi
  cp -c "$STAGE"/build/manifest_*.json "$SERVED.new/build/"
  rm -rf "$SERVED.old"
  [ ! -d "$SERVED" ] || mv "$SERVED" "$SERVED.old"
  mv "$SERVED.new" "$SERVED"
  rm -rf "$SERVED.old"
}

# ---- the charts in the bucket -----------------------------------------------------------------

# Writes $1: one line per chart of build/served (SVG and PNG): key, MD5 of the file here, what
# the site answers for it (HTTP status), the ETag it is served with, and a verdict:
#   same     the ETag is the file's MD5: the bucket holds exactly this file
#   changed  it is served, with another ETag
#   new      404: the bucket does not have it
#   unknown  anything else: no answer, another status, no ETag
# The Worker passes on R2's ETag, and R2 gives an object uploaded in one request the MD5 of its
# bytes as ETag (wrangler uploads every object in one request). An ETag marked weak (W/"...",
# as an edge that compresses the answer may mark it) counts the same. HEAD requests, 12 at a time.
chart_state() {
  local out=$1 tag="$NOW-$$-$RANDOM" here=$PWD key
  (cd "$SERVED" && find $CHART_DIRS -type f \( -name '*.svg' -o -name '*.png' \) | sort) > "$LOG/r2_keys_now.txt"
  (cd "$SERVED" && xargs md5 -r < "$here/$LOG/r2_keys_now.txt") > "$LOG/r2_md5.txt"
  while read -r key; do
    printf 'url = "%s/%s?nocache=%s"\noutput = "/dev/null"\n' "$SITE" "$key" "$tag"
  done < "$LOG/r2_keys_now.txt" > "$LOG/r2_heads.cfg"
  curl -sI --parallel --parallel-max 12 -w '%{response_code}\t%header{etag}\t%{url_effective}\n' \
    --config "$LOG/r2_heads.cfg" > "$LOG/r2_heads.tsv" 2> /dev/null || true
  awk -v site="$SITE/" '
    FILENAME == ARGV[1] { md5[$2] = $1; next }
    { split($0, f, "\t"); key = substr(f[3], length(site) + 1); sub(/\?.*/, "", key)
      etag = f[2]; sub(/^W\//, "", etag); gsub(/"/, "", etag); code[key] = f[1] ""; served[key] = etag }
    END {
      for (k in md5) {
        c = (k in code) ? code[k] : "000"; e = served[k]
        v = "unknown"
        if (c == "200" && e == md5[k]) v = "same"; else if (c == "200" && e != "") v = "changed"; else if (c == "404") v = "new"
        printf "%s\t%s\t%s\t%s\t%s\n", k, md5[k], c, e, v
      } }' "$LOG/r2_md5.txt" "$LOG/r2_heads.tsv" | sort > "$out"
}
count_of() { awk -F'\t' -v v="$2" '$5 == v' "$1" | wc -l | tr -d ' '; }

# Upload the changed and new charts of one file ending ($1) with its content type ($2).
# --content-type is one value for a whole run of `r2 bulk put`, hence one run per ending.
# --remote: without it wrangler writes into a simulated bucket on this Mac. -y: no question.
put_charts() {
  local ending=$1 n
  n=$(awk -F'\t' -v e=".$ending" '$5 != "same" && substr($1, length($1) - length(e) + 1) == e' "$LOG/r2_state.tsv" | wc -l | tr -d ' ')
  [ "$n" != 0 ] || return 0
  awk -F'\t' -v e=".$ending" -v root="$PWD/$SERVED" '
    BEGIN { printf "[" }
    $5 != "same" && substr($1, length($1) - length(e) + 1) == e { printf "%s\n{\"key\": \"%s\", \"file\": \"%s/%s\"}", (c++ ? "," : ""), $1, root, $1 }
    END { print "\n]" }' "$LOG/r2_state.tsv" > "$LOG/r2_put_$ending.json"
  log "uploading $n .$ending files to the bucket $BUCKET"
  "$WRANGLER" r2 bulk put "$BUCKET" -f "$LOG/r2_put_$ending.json" --remote -y --content-type "$2" --concurrency 8 2>&1 | tee -a "$LOG/r2_sync.log"
}

# The chart deploy: only what differs goes up; what no chart of this build is called any more
# comes out of the bucket.
sync_charts() {
  [ -x "$WRANGLER" ] || { echo "no wrangler at $WRANGLER" >&2; exit 2; }
  "$WRANGLER" r2 bulk put --help > /dev/null 2>&1 || { echo "this wrangler has no 'r2 bulk put' (it was an experimental command in 4.172.0): see BUILD_SH_CHANGES.md" >&2; exit 2; }
  chart_state "$LOG/r2_state.tsv"
  local total same changed new unknown gone="" n_gone=0 key
  total=$(wc -l < "$LOG/r2_state.tsv" | tr -d ' ')
  same=$(count_of "$LOG/r2_state.tsv" same); changed=$(count_of "$LOG/r2_state.tsv" changed)
  new=$(count_of "$LOG/r2_state.tsv" new); unknown=$(count_of "$LOG/r2_state.tsv" unknown)
  if [ -f "$R2_KEYS" ]; then
    gone=$(sort "$R2_KEYS" | comm -23 - "$LOG/r2_keys_now.txt")
    [ -z "$gone" ] || n_gone=$(printf '%s\n' "$gone" | wc -l | tr -d ' ')
  fi
  log "charts: $total here; in the bucket (asked at $SITE) $same the same, $changed changed, $new not there, $unknown could not be told; $n_gone to remove"
  [ "$unknown" = 0 ] || { log "SYNC STOPPED: no clear answer for $unknown charts, first: $(awk -F'\t' '$5 == "unknown" { print $1 " (HTTP " $3 ", ETag \"" $4 "\")"; exit }' "$LOG/r2_state.tsv")"; exit 1; }
  # A wrong or half-empty folder here must not empty the bucket: more than 20 removals are a person's decision.
  [ "$n_gone" -le 20 ] || { log "SYNC STOPPED: $n_gone charts would be removed from the bucket (more than 20); see $R2_KEYS"; exit 1; }
  put_charts svg image/svg+xml
  put_charts png image/png
  for key in $gone; do
    log "removing $key from the bucket (no chart of this build has that name)"
    "$WRANGLER" r2 object delete "$BUCKET/$key" --remote 2>&1 | tee -a "$LOG/r2_sync.log"
  done
  [ -f "$R2_KEYS" ] || log "no record of an earlier sync ($R2_KEYS): nothing was looked for to remove"
}

# ---- the live check ---------------------------------------------------------------------------

url_of() {   # a file of build/served -> its address: HTML is served without its ending
  case "$1" in
    index.html) echo "$SITE/" ;;
    */index.html) echo "$SITE/${1%index.html}" ;;
    *.html) echo "$SITE/${1%.html}" ;;
    *) echo "$SITE/$1" ;;
  esac
}

# verify_live charts   after a chart sync: every chart's ETag is the MD5 of the file here, the
#                      sampled charts and the PNG previews byte for byte, an old address redirects
# verify_live all      the same, and the build record names this build, and every page and the
#                      zoom library byte for byte
# Edge nodes can serve the previous version for a minute after a deploy, so a mismatch is
# retried before it counts as a failure.
verify_live() {
  local what=$1 files="" s sfx f url want got live rd bad="" attempt n
  # the sample, chosen before anything is compared: for every source two fixed charts, three
  # picked at random and the PNG previews; the same of the Bottom 5 charts
  for s in $SOURCES; do
    sfx=""; [ "$s" = fg ] && sfx="_fg"
    files="$files plots$sfx/all_1901.svg team_breakdowns$sfx/MIL_linear_const.svg plots$sfx/all_1901.png team_breakdowns$sfx/SEA_linear_const.png"
    files="$files $(cd "$SERVED" && ls "plots$sfx"/*.svg "team_breakdowns$sfx"/*.svg | awk 'BEGIN { srand() } { print rand() "\t" $0 }' | sort -n | awk 'NR <= 3' | cut -f2 | tr '\n' ' ')"
  done
  if [ "$B5" = 1 ]; then
    files="$files bottom5_charts/SEA.svg bottom5_charts/MIL.svg bottom5_charts/SEA.png"
    files="$files $(cd "$SERVED" && ls bottom5_charts/*.svg | awk 'BEGIN { srand() } { print rand() "\t" $0 }' | sort -n | awk 'NR <= 3' | cut -f2 | tr '\n' ' ')"
  fi
  if [ "$what" = all ]; then
    files="$files vendor/panzoom-4.5.1.min.js $(cd "$SERVED" && find . -name '*.html' | sed 's|^\./||' | sort | tr '\n' ' ')"
  fi
  for attempt in 1 2 3 4 5 6; do
    bad=""
    if [ "$what" = all ]; then
      live=$(curl -fsS "$SITE/build.json?nocache=$NOW-$attempt" 2>/dev/null | sed -n 's/.*"build": *"\([0-9]\{12\}\)".*/\1/p') || live="unreachable"
      [ "$live" = "$STAMP" ] || bad=" build.json(says:${live:-nothing})"
    fi
    for f in $files; do
      [ -f "$SERVED/$f" ] || { bad="$bad $f(not-in-$SERVED)"; continue; }
      url=$(url_of "$f")
      want=$(shasum -a 256 "$SERVED/$f" | cut -d' ' -f1)
      got=$(curl -fsSL "$url?nocache=$NOW-$attempt" 2>/dev/null | shasum -a 256 | cut -d' ' -f1) || got="unreachable"
      [ "$want" = "$got" ] || bad="$bad $f"
    done
    chart_state "$LOG/r2_state_after.tsv"
    n=$(awk -F'\t' '$5 != "same"' "$LOG/r2_state_after.tsv" | wc -l | tr -d ' ')
    [ "$n" = 0 ] || bad="$bad $n-charts-not-as-here(first:$(awk -F'\t' '$5 != "same" { print $1 "=" $5; exit }' "$LOG/r2_state_after.tsv"))"
    # ...and an address from before the overlays were layers still leads to its chart (site/src/worker.ts)
    rd=$(curl -s -o /dev/null -w '%{http_code} %{redirect_url}' "$SITE/plots/all_1901_all.svg" 2>/dev/null) || rd="unreachable"
    case "$rd" in "301 "*"/plots/all_1901.svg") ;; *) bad="$bad old-chart-address(answers:$rd)" ;; esac
    [ -z "$bad" ] && break
    log "the live site does not match $SERVED yet (attempt $attempt of 6):$bad"
    [ "$attempt" = 6 ] || sleep 20
  done
  [ -z "$bad" ] || { log "LIVE CHECK FAILED: $SITE differs from $SERVED for:$bad"; exit 1; }
  n=$(wc -l < "$LOG/r2_state_after.tsv" | tr -d ' ')
  if [ "$what" = all ]; then
    log "live site verified: build.json says $STAMP; $(echo $files | wc -w | tr -d ' ') files (pages, library, sampled charts) match $SERVED byte for byte; all $n charts are served with the MD5 of the file here as ETag; an old chart address redirects"
  else
    log "charts verified: all $n are served with the MD5 of the file here as ETag; $(echo $files | wc -w | tr -d ' ') sampled files match byte for byte; an old chart address redirects"
  fi
}

if [ "$CHECK_LIVE" = 1 ]; then
  log "comparing $SITE with $SERVED (build $STAMP)"
  verify_live all
  exit 0
fi

log "build $STAMP  sources: $FAMILIES  refresh: $REFRESH  deploy: $DEPLOY  R: $RSCRIPT"

# 1. Fresh data: Baseball-Reference feeds and the MLB Stats API supplement for
#    seasons newer than the installed Lahman package.
if [ "$REFRESH" = 1 ]; then
  log "step 1/9  refreshing data"
  "$RSCRIPT" -e 'suppressMessages(source("franchise_war_functions.R")); invisible(load_war_data(refresh = TRUE))' 2>&1 | tee "$LOG/refresh.log"
else
  log "step 1/9  skipping data refresh ($([ "$ONLY" = --b5-only ] && echo "--b5-only never refreshes" || echo "--no-refresh"))"
  # ...and keep what is cached whatever its age: the Baseball-Reference feeds and an open
  # season's supplement (see keep_cached_data() in supplemental_data.R)
  export WAR_KEEP_CACHED_FEEDS=1
fi

# 2. Hard data checks per source (season coverage, mappings, positions, postseason, awards)
FRESH_FLAG=""; [ "$REFRESH" = 1 ] && FRESH_FLAG="--require-fresh"
# (Bottom 5 is drawn from the Baseball-Reference feeds: a build of it alone validates those)
[ "$FROM_STAGE" = 1 ] || for s in ${SOURCES:-br}; do
  log "step 2/9  validating data ($s)"
  "$RSCRIPT" pipeline_checks.R data "$s" $FRESH_FLAG 2>&1 | tee "$LOG/data_$s.log"
done

# 3. Render into the staging directory
if [ "$FROM_STAGE" = 1 ]; then log "step 3/9  reusing rendered $STAGE (--from-stage)"; fi
[ "$FROM_STAGE" = 1 ] || for s in $SOURCES; do
  for k in grid breakdowns; do
    log "step 3/9  rendering $k ($s)"
    "$RSCRIPT" render.R "$k" "$s" --root "$STAGE" 2>&1 | tee "$LOG/render_${k}_$s.log"
  done
done
# ...and the Bottom 5 charts: their own renderer (bottom5/), into the stage like the others. Its
# manifest goes beside theirs, so it reaches build/served with them.
if [ "$FROM_STAGE" = 0 ] && [ "$B5" = 1 ]; then
  log "step 3/9  rendering the Bottom 5 charts"
  "$RSCRIPT" bottom5/render_bottom5.R "$STAGE/bottom5" --charts "$STAGE/bottom5_charts" 2>&1 | tee "$LOG/render_bottom5.log"
  rm -f Rplots.pdf
  mkdir -p "$STAGE/build"; cp "$STAGE/bottom5/manifest.json" "$STAGE/build/manifest_bottom5.json"
fi

# 4. The pages as the tree has them (Astro), for the check that follows. Nothing tracked changes.
log "step 4/9  building the pages ($SITE_DIR -> $DIST)"
build_pages check

# 5. Validate the rendered files against the data (completeness, manifests, captions, latest
#    postseason lines actually drawn) and against the built pages (the file names their menus
#    can build, the layers they switch, the zoom library)
log "step 5/9  validating outputs"
#    Bottom 5: first its own chart check (bottom5/check_bottom5.R), then its page with the rest.
if [ "$B5" = 1 ]; then
  "$RSCRIPT" bottom5/check_bottom5.R "$STAGE/bottom5" --charts "$STAGE/bottom5_charts" 2>&1 | tee "$LOG/outputs_bottom5.log"
  rm -f Rplots.pdf
fi
"$RSCRIPT" pipeline_checks.R outputs "$STAGE" --sources "$(echo $SOURCES | tr ' ' ,)" $([ "$B5" = 0 ] || echo --bottom5) --html-dir "$DIST" 2>&1 | tee "$LOG/outputs.log"

# 6. Install the staged data tables where the pages' build takes them from (old dir is moved
#    aside first, then removed). They are tracked and go live with the pages. site/public/data
#    may be the folder itself or a link to another folder: the tables go to
#    the real folder and a link stays a link. The charts are not installed anywhere tracked:
#    they stay in the stage and are assembled into build/served below.
log "step 6/9  installing the data tables and the player index ($PUBLIC/data*)"
for s in $SOURCES; do
  sfx=""; [ "$s" = fg ] && sfx="_fg"
  d="data$sfx"
  if [ -d "$PUBLIC/$d" ]; then home=$(cd "$PUBLIC/$d" && pwd -P); else home="$PWD/$PUBLIC/$d"; fi
  rm -rf "$home.old"
  [ ! -d "$home" ] || mv "$home" "$home.old"
  cp -R "$STAGE/$d" "$home"
  rm -rf "$home.old"
  # the player index of the "Find a player" box, read from the charts (player_index.R): this
  # stage's, and from build/served those of a family this build did not render
  "$RSCRIPT" player_index.R "$STAGE" "$s" "$home/players.json" "$SERVED" 2>&1 | tee -a "$LOG/build.log"
done
# The index of a source this build did not render is written again too, from build/served: the
# Baseball-Reference one names the Bottom 5 charts (a --b5-only build may change it), and so
# both files are always of the code that built the pages
for s in br fg; do
  case " $SOURCES " in *" $s "*) continue ;; esac
  sfx=""; [ "$s" = fg ] && sfx="_fg"
  if [ -d "$PUBLIC/data$sfx" ]; then home=$(cd "$PUBLIC/data$sfx" && pwd -P); else home="$PWD/$PUBLIC/data$sfx"; fi
  "$RSCRIPT" player_index.R "$STAGE" "$s" "$home/players.json" "$SERVED" 2>&1 | tee -a "$LOG/build.log"
done

# 7. Stamp: the build record the pages take their cache-buster from and the live check reads
#    back. A stage installed again under its own stamp keeps the record the tree already has of
#    it (built_at is when the charts were built), so nothing tracked changes.
log "step 7/9  stamping build $STAMP"
"$RSCRIPT" -e '
  suppressPackageStartupMessages(source("pipeline_jobs.R"))
  args <- commandArgs(TRUE); stamp <- args[1]; fams <- strsplit(args[2], " ")[[1]]; stage <- args[4]; record <- args[5]
  srcs <- setdiff(fams, "b5")     # the WAR sources of this build; b5: the Bottom 5 charts (bottom5/)
  old <- if (file.exists(record)) tryCatch(jsonlite::fromJSON(record), error = function(e) NULL)
  if (args[3] == "1" && !is.null(old) && identical(as.character(old$build), stamp) && identical(as.character(old$sources), fams)) quit(save = "no")
  b5_files <- if ("b5" %in% fams) length(list.files(file.path(stage, "bottom5_charts"))) else 0
  if (length(srcs) == 0) {
    # a build of the Bottom 5 charts alone: the record of the WAR data stays what the last
    # build of them wrote (the data tables in site/public are still of that build)
    if (is.null(old)) stop("no build record to keep the WAR facts of: ", record, " (build everything once)")
    b <- old; b$build <- stamp; b$built_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"); b$sources <- fams; b$files <- b5_files
    jsonlite::write_json(b, record, auto_unbox = TRUE, pretty = TRUE); quit(save = "no")
  }
  m <- lapply(srcs, function(s) jsonlite::fromJSON(manifest_path("grid", s, stage), simplifyVector = FALSE))
  fg <- if ("fg" %in% srcs) m[[match("fg", srcs)]]$fg_feed_date else NULL   # hand-pulled: when the latest season was fetched
  b <- list(build = stamp, built_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), sources = srcs,
            data_max_year = m[[1]]$data_max_year, lahman_version = m[[1]]$lahman_version,
            br_feed_mtime = m[[1]]$br_feed_mtime, fg_feed_date = fg, r_version = m[[1]]$r_version,
            files = sum(vapply(srcs, function(s) length(expected_files(s)), numeric(1))) + b5_files)
  b$sources <- fams
  b <- b[!vapply(b, is.null, logical(1))]
  jsonlite::write_json(b, record, auto_unbox = TRUE, pretty = TRUE)' "$STAMP" "$FAMILIES" "$FROM_STAGE" "$STAGE" "$STAMP_FILE"
cat "$STAMP_FILE" | tee -a "$LOG/build.log"

# 8. The pages again, now with this build's stamp and data tables, and the whole site as served
log "step 8/9  building the pages with stamp $STAMP and assembling $SERVED"
build_pages final
assemble_served
grep -q "\"$STAMP\"" "$SERVED/build.json" || { log "the pages' build did not carry the build record of $STAMP into $SERVED/build.json"; exit 1; }
for p in war_explorer.html team_breakdown.html bottom5.html; do
  grep -q "?v=$STAMP" "$SERVED/$p" || { log "$p does not carry ?v=$STAMP: the pages' build did not take the stamp from $STAMP_FILE"; exit 1; }
done
log "$SERVED holds $(find "$SERVED" -type f | wc -l | tr -d ' ') files ($(cd "$SERVED" && find $CHART_DIRS -name '*.svg' | wc -l | tr -d ' ') charts)"

# 9. The chart deploy: sync the charts to the bucket and verify every one of them there
if [ "$DEPLOY" = 1 ]; then
  log "step 9/9  syncing the charts to the bucket $BUCKET"
  sync_charts
  log "verifying the charts on $SITE"
  verify_live charts
  (cd "$SERVED" && find $CHART_DIRS -type f \( -name '*.svg' -o -name '*.png' \) | sort) > "$R2_KEYS"
  log "the charts of build $STAMP are live. Pages, data tables and build record go live when their commit ($PUBLIC/, $SITE_DIR/src/) reaches master; after that: ./build.sh --check-live"
else
  log "step 9/9  not deploying (pass --deploy)"
fi
log "build $STAMP complete"
