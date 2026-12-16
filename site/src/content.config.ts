import { defineCollection } from 'astro:content';
import { glob } from 'astro/loaders';
import { z } from 'astro/zod';

// The texts of the existing pages: about.md, grid_explorer.md, team_breakdown.md, bottom5.md.
// `intro` is the paragraph above the controls of a chart page; the Markdown under the
// frontmatter is the "About this view" fold (for about.md: the page's text).
const pages = defineCollection({
  loader: glob({ pattern: '*.md', base: './src/content/pages' }),
  schema: z.strictObject({
    intro: z.string().optional(),
    // bottom5.md: its card on the landing page
    card_title: z.string().optional(),
    card: z.string().optional(),
  }),
});

// The baseball blog: src/content/blog/<year>/<name>.md, or <name>/index.md with its pictures
// beside it.  The file or folder name is the address: /blog/<name>/.
const postIds = new Map<string, string>();

function postId({ entry }: { entry: string }): string {
  const parts = entry.replace(/\.md$/, '').split('/');
  if (parts.at(-1) === 'index') parts.pop();
  const id = parts.at(-1) ?? '';
  if (!/^[a-z0-9_-]+$/.test(id)) {
    throw new Error(
      `Post "${entry}": the file or folder name becomes the URL, so use lowercase letters, numbers, - or _.`,
    );
  }
  const prior = postIds.get(id);
  if (prior && prior !== entry) {
    throw new Error(`Posts "${prior}" and "${entry}" would both be /blog/${id}/. Rename one.`);
  }
  postIds.set(id, entry);
  return id;
}

const blog = defineCollection({
  loader: glob({ pattern: '**/*.md', base: './src/content/blog', generateId: postId }),
  schema: z.strictObject({
    title: z.string(),
    date: z.coerce.date(),
    summary: z.string().optional(),
    draft: z.boolean().default(false),
    // `crosspost: true` also publishes the post on bricekeown.net (/writing/<name>/): that
    // site's build reads this folder and takes the flagged posts.  `tags` are that site's
    // tags for the post; this site does not show them.
    crosspost: z.boolean().default(false),
    tags: z.array(z.string()).optional(),
  }),
});

export const collections = { pages, blog };
