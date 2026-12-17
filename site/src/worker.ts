// Serves the charts from the R2 bucket bound as CHARTS, and sends the old chart addresses on to
// the charts that replaced them.  Everything else on the site is a file in dist/, which
// Cloudflare answers before this Worker is called at all.
interface Chart { httpEtag: string; body?: ReadableStream }
interface Env {
  ASSETS: { fetch(request: Request): Promise<Response> };
  CHARTS: {
    get(key: string, options: { onlyIf: Headers }): Promise<Chart | null>;
    head(key: string): Promise<Chart | null>;
  };
}

// bottom5_charts/: the Bottom 5 page's charts (their own build, bottom5/build.sh)
const CHART = /^\/((?:(?:plots|team_breakdowns)(?:_fg)?|bottom5_charts)\/\w+\.(svg|png))$/;
// Until December 2026 every overlay combination of a chart was a file of its own:
// {name}_awards.svg, {name}_postseason.svg and {name}_all.svg beside {name}.svg.  Those addresses
// answer with a redirect to the one chart that now holds every overlay as a switchable layer, so
// a link or an embedded image from before still shows the chart.  No chart's own name ends that way.
const OLD_OVERLAY_CHART = /^(\/(?:plots|team_breakdowns)(?:_fg)?\/\w+?)_(?:awards|postseason|all)\.svg$/;

export default {
  async fetch(request: Request, env: Env): Promise<Response> {
    const url = new URL(request.url);
    const old = url.pathname.match(OLD_OVERLAY_CHART);
    if (old) return new Response(null, { status: 301, headers: { Location: `${old[1]}.svg${url.search}` } });
    const found = url.pathname.match(CHART);
    if (!found || !['GET', 'HEAD'].includes(request.method)) return env.ASSETS.fetch(request);
    const [, key, kind] = found;
    const head = request.method === 'HEAD';
    // onlyIf: with a matching If-None-Match, R2 returns the object without its body
    const chart = head ? await env.CHARTS.head(key) : await env.CHARTS.get(key, { onlyIf: request.headers });
    // not in the bucket: the site's 404
    if (!chart) return env.ASSETS.fetch(request);
    const headers = {
      'Content-Type': kind === 'png' ? 'image/png' : 'image/svg+xml',
      'ETag': chart.httpEtag,
      'Cache-Control': 'public, max-age=0, must-revalidate',
    };
    return new Response(chart.body ?? null, { status: chart.body || head ? 200 : 304, headers });
  },
};
