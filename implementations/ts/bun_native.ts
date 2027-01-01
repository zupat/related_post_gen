import { genRelatedPosts } from "./related";
import type { Post } from "./related";

const posts = (await Bun.file("../../posts.json").json()) as Post[];

const start = Date.now();

const allRelatedPosts = genRelatedPosts(posts);

console.log(`Processing time (w/o IO): ${Date.now() - start}ms`);

await Bun.write(
    "../../related_posts_bun_native_ts.json",
    JSON.stringify(allRelatedPosts)
);
