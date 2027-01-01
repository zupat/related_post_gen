# Foundation

Single-threaded Foundation 1.7.4 implementation of the related-posts benchmark.
It reads `../../posts.json` at runtime with `std.json`'s read-only document view,
writes `../../related_posts_foundation.json`, and uses the default LLVM backend.

## Build / run

```bash
foundationc build main.fn -o related
./related
```

## Algorithm

Each unique tag gets a bitset of post indexes (`tagBits`, `ceil(n / 64)` words
per tag). For each post, the bitsets of its tags are added into bit-sliced
8-bit counters one 64-post word at a time, then compared against the current
fifth-best score to emit candidate hits directly into a sorted top five. The
number of counter planes is derived from the largest tag count in the input
(3 planes for the benchmark's 4-5 tags instead of always 8).

## Why the timings scale quadratically

The timed region is dominated by `top5`, not bitset construction:

| Posts | `top5` | `buildTagBitsets` | write output (untimed) |
| --- | --- | --- | --- |
| 5k | ~11 ms | <0.1 ms | ~19 ms |
| 20k | ~134 ms | ~0.3 ms | ~83 ms |
| 60k | ~1.13 s | ~0.9 ms | ~280 ms |

The bitset index keeps the constant small, but every post still scans all
`ceil(n / 64)` words for each of its tags and compares the bit-sliced counters
against the current threshold. That is

```
n posts * ceil(n / 64) words * (tags per post + counter planes)
```

word operations: at 60k posts that is 60,000 * 938 = 56.3 million word visits,
with ~4.5 tag-bitset additions plus 3 plane comparisons each. The work is
therefore quadratic in the post count (`n^2 / 64`); growing from 5k to 60k
multiplies the scan by roughly 100-144x, which matches the measured growth.

The output serialization and JSON parsing are linear and are outside the timed
region. Halving the counter planes and hoisting the per-tag word offsets out of
the word loop reduced the 60k median from ~1.17 s to ~0.94 s (~20%). Further
large gains require changing the all-pairs approach (for example a multicore
variant, which this single-core entry does not use) or sparse candidate
indexing; SIMD is not allowed for single-threaded solutions.
