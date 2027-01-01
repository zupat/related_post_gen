# UltraLang

Single-threaded UltraLang v0.89 implementation of the related-posts benchmark.
It parses `../../posts.json` at runtime with the pure-Ultra `std/json` library, builds
a tag -> post-index index, computes the top 5 related posts by shared tag count,
and writes `../../related_posts_ultra.json` as raw source slices from the parsed
JSON.

## Build / run

```bash
ultrac build --native main.ultra -o related
./related
```

`ULTRA_LIB_PATH` must point at an UltraLang v0.89 `lib/` directory (the image
sets it to `/opt/ultralang/share/ultralang/lib`).

## Pitfalls / notes

- **Use `ultrac build --native`, not `ultra build`.** `ultra build` emits a
  ~17 MB runtime/JIT artifact with much slower execution (5k took multiple
  seconds); `ultrac build --native` emits a ~88 KB standalone static ELF and
  runs in milliseconds.
- **The v0.89 release tarball bundles the standard library.** It ships the
  pinned release binaries and `share/ultralang/lib`; no separate source fetch is
  needed (v0.83 did not bundle `lib/`).
- **No `#precompile` block in the image yet.** The upstream `main` branch does
  not contain `ultra/` until this PR is merged, so a clone-and-run precompile
  step would fail during image build.
- **Output uses original JSON slices.** The parser stores raw `_id`, `tags`
  array, and post object slices and writes them back inside the result object.
  This preserves UTF-8/escapes without re-encoding; escaped tag keys are
  canonicalised only for map lookup.
- **Timing line format matters.** `extract_results.py` only accepts `ms`,
  `s`, or `milliseconds` after `Processing time (w/o IO):`; printing `us`
  would not be extracted.
- **Performance is compiler-bound, not algorithm-bound.** The algorithm matches
  the C/D v2 approach (shared-tag count array + top-5 scan), but Ultra's
  self-hosted native compiler emits scalar code with repeated null guards on
  every array/pointer access and does not auto-vectorise. C and D v2 vectorise
  their chunked scans via `clang -O3` / optimized D compilers.
- **Measured local breakdown (60k):** index build ~48 ms, count increments
  ~3.1 s, scan/top-5 ~3.2 s. Direct pointer lists instead of index indirection
  and maintaining top-5 incrementally with a `mem_set` reset can reduce this
  (prototype ~5.4 s at 60k), but the scalar increment loop remains the limit.
- **Verification is only run on the 5k dataset by `run.sh`** (`verify.py` uses
  the committed 5k `correct_related.json`). Vercel Sandbox verification passed
  with `Success: related_posts_ultra.json is valid!`.
