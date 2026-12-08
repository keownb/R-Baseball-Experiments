// The build stamp: the twelve digits that name a chart build (the "?v=" on every chart address).
// Its one record is build.json, which build.sh writes with each chart build and which the site
// also serves as /build.json.  The pages read it from the public folder at build time.
import { readFileSync } from 'node:fs';
import { publicDir } from 'astro:config/server';

const record = JSON.parse(readFileSync(new URL('build.json', publicDir), 'utf8'));
if (!/^\d{12}$/.test(String(record.build))) {
  throw new Error(`public/build.json: "build" should be twelve digits, found ${JSON.stringify(record.build)}`);
}

export const stamp: string = String(record.build);

const PLACEHOLDER = '__BUILD_STAMP__';

/** A page script (src/scripts/*.js) with the stamp written into its chart address. */
export function stamped(script: string): string {
  if (!script.includes(PLACEHOLDER)) throw new Error(`the page script has no ${PLACEHOLDER}`);
  return script.replaceAll(PLACEHOLDER, stamp);
}
