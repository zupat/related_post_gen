# Rul

Single-threaded pure [Rul](https://github.com/rul-lang/rul) (v1.3.4) implementation
of the related-posts benchmark.

It compiles directly to a standalone static Linux `x86_64` ELF64 binary via Rul's
zero-LLVM AOT backend (`--optimize`, portable `baseline` target CPU, `SIMD=false`,
`AVX2=false`, zero `CAP_FFI` imports, zero unsafe code, runtime bounds checks
enabled).

## Build / run

```bash
rul build --optimize -o related main.rul
./related
```

## Implementation notes

- **I/O & JSON (untimed)**: Reads `../../posts.json` with capability-gated Linux
  syscalls (`FS_READ`, `FS_WRITE`, `CLOCK`, `STDIO`, `DIVERGE`), parses RFC 8259
  JSON at runtime with full UTF-8, escape sequence, UTF-16 surrogate pair, arbitrary
  key order, and unknown-field support, then releases the raw input buffer before
  processing. Output is streamed to `../../related_posts_rul.json` through a 1 MiB
  buffer.
- **Tag interning & bitsets (timed)**: Tags are retained as UTF-8 strings from
  parsing and interned inside the timed region via a dynamically resizing FNV-1a
  open-addressed hash table with exact byte comparison (supporting arbitrary unique
  tag counts and deduplicating repeated tags within a post). Each unique tag gets a
  64-bit word bitset of post indices (`ceil(n / 64)` words per tag).
- **Top-5 scan (timed)**: Computes the required bitplane width dynamically from the
  maximum per-post tag count in the input (3-plane register path with general 3-way
  carry-save addition + tail for `<= 7` tags per post, and a general up-to-8-plane
  bit-sliced counter for `8..=255` tags per post — no dataset-shape specialization
  or early exit). A branchless bitwise comparator filters each 64-post word against
  the current 5th-best threshold and extracts candidate bits into a sorted top 5.
