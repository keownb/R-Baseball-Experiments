import { getCollection } from 'astro:content';

/** The blog's posts, newest first.  A draft shows only in `npm run dev`. */
export async function publishedPosts() {
  const posts = await getCollection('blog', ({ data }) => !data.draft || import.meta.env.DEV);
  return posts.sort((a, b) => b.data.date.valueOf() - a.data.date.valueOf());
}
