// The blog's feed for readers: /blog/rss.xml.
// PLACEHOLDERS (the owner's to word): the feed's title and description.
import rss from '@astrojs/rss';
import type { APIContext } from 'astro';
import { publishedPosts } from '../../lib/posts';

export async function GET(context: APIContext) {
  const posts = await publishedPosts();
  return rss({
    title: 'Blog — MLB Franchise WAR',
    description: 'The blog of the MLB Franchise WAR visualizations.',
    site: context.site!,
    items: posts.map((post) => ({
      title: post.data.title,
      pubDate: post.data.date,
      description: post.data.summary,
      link: `/blog/${post.id}/`,
    })),
  });
}
