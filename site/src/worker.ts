// Serves the charts from the R2 bucket bound as CHARTS.  Everything else on the site is a file
// in dist/, which Cloudflare answers before this Worker is called at all.
interface Chart { httpEtag: string; body?: ReadableStream }
interface Env {
  ASSETS: { fetch(request: Request): Promise<Response> };
  CHARTS: {
    get(key: string, options: { onlyIf: Headers }): Promise<Chart | null>;
    head(key: string): Promise<Chart | null>;
  };
}

const CHART = /^\/((?:plots|team_breakdowns)(?:_fg)?\/\w+\.(svg|png))$/;

export default {
  async fetch(request: Request, env: Env): Promise<Response> {
    const found = new URL(request.url).pathname.match(CHART);
    if (!found || !['GET', 'HEAD'].includes(request.method)) return env.ASSETS.fetch(request);
    const [, key, kind] = found;
    const head = request.method === 'HEAD';
    // onlyIf: with a matching If-None-Match, R2 returns the object without its body
    const chart = head ? await env.CHARTS.head(key) : await env.CHARTS.get(key, { onlyIf: request.headers });
    // not in the bucket: an old chart address (dist/_redirects sends it on) or a plain 404
    if (!chart) return env.ASSETS.fetch(request);
    const headers = {
      'Content-Type': kind === 'png' ? 'image/png' : 'image/svg+xml',
      'ETag': chart.httpEtag,
      'Cache-Control': 'public, max-age=0, must-revalidate',
    };
    return new Response(chart.body ?? null, { status: chart.body || head ? 200 : 304, headers });
  },
};
