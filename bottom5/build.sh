#!/usr/bin/env bash
# The Bottom 5 / WAA view's own build: render its 36 charts and the landing card's picture into
# build/bottom5/ (not tracked), then run its own checks. The site's build.sh never calls this,
# and this never calls the site's build or its QA. The BR feeds are read from data_cache as
# they are: nothing is downloaded.
#   bottom5/build.sh            render + check          bottom5/build.sh --check   check only
# The page (site/src/pages/bottom5.astro) asks for bottom5_charts/{TEAM}.svg and {TEAM}_current.svg,
# the landing page for bottom5_charts/SEA.png: build/bottom5/charts/ is what goes to the bucket's
# bottom5_charts/ (the page's own address is /bottom5, so the folder cannot have that name).
set -euo pipefail
cd "$(dirname "$0")/.."
RSCRIPT=${RSCRIPT:-$([ -x /opt/homebrew/bin/Rscript ] && echo /opt/homebrew/bin/Rscript || command -v Rscript)}
OUT=build/bottom5
trap 'rm -f Rplots.pdf' EXIT
ls data_cache/br_war_daily_bat.txt data_cache/br_war_daily_pitch.txt >/dev/null || { echo "no BR feeds in data_cache (the site's build fetches them)" >&2; exit 2; }
[ "${1:-}" = "--check" ] || "$RSCRIPT" bottom5/render_bottom5.R "$OUT"
"$RSCRIPT" bottom5/check_bottom5.R "$OUT"
