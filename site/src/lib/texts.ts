// The owner's texts for the pages: src/content/pages/<name>.md.
import { getEntry, render } from 'astro:content';

export async function pageText(name: 'about' | 'grid_explorer' | 'team_breakdown' | 'bottom5') {
  const text = await getEntry('pages', name);
  if (!text) throw new Error(`src/content/pages/${name}.md is missing`);
  const { Content } = await render(text);
  return { text, Content };
}
