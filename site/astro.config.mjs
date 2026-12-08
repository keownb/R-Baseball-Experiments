// @ts-check
import { defineConfig } from 'astro/config';
import { satteri } from '@astrojs/markdown-satteri';

export default defineConfig({
  site: 'https://baseball.bricekeown.net',
  build: {
    // A page keeps its file name: war_explorer.astro becomes war_explorer.html (served as
    // /war_explorer), not war_explorer/index.html.  The pages link to each other and to their
    // charts by relative addresses, and the QA page test opens them by these names.
    format: 'preserve',
  },
  // Astro 7 would otherwise take out line breaks inside the pages' markup.
  compressHTML: false,
  markdown: {
    // The texts are published as they are typed: no automatic curly quotes, dashes or ellipses.
    processor: satteri({ features: { smartPunctuation: false } }),
  },
});
