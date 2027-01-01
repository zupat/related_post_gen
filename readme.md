### Problem:

Given a list of posts, compute the top 5 related posts for each post based on the number of shared tags.

<details>
<summary> Steps </summary>

-   Read the posts JSON file.
-   Iterate over the posts and populate a map containing: `tag -> List<int>`, with the int representing the post index of each post with that tag.
-   Iterate over the posts and for each post:
    -   Create a map: `PostIndex -> int` to track the number of shared tags
    -   For each tag, Iterate over the posts that have that tag
    -   For each post, increment the shared tag count in the map.
-   Sort the related posts by the number of shared tags.
-   Write the top 5 related posts for each post to a new JSON file.
</details>

### Run Benchmark

See [setup.md](setup.md) for complete guide.

```bash
./run.sh go | rust | python | all

# windows (powershell)
./run.ps1 go | rust | python | all
# OR
pwsh ./run.ps1 go | rust | python | all

# Docker (check the dockerfiles/base.Dockerfile for available variables)
./scripts/gen_dockerfile.sh -b go | rust | python | all
# THEN

./scripts/docker_run.sh go | rust | python | all
# OR use the image directly
docker run -e TEST_NAME=go -it --rm go_databench
```

<details>
<summary> Rules </summary>

<h3>No:</h3>

-   FFI (including assembly inlining)
-   Unsafe code blocks
-   Custom benchmarking
-   Disabling runtime checks (bounds etc)
-   Specific hardware targeting
-   SIMD for single threaded solutions
-   Hardcoding number of posts
-   Lazy evaluation (Unless results are computed at runtime and timed)
-   Computation Caching

<h3>Must:</h3>

-   Support up to 100,000 posts
-   Support UTF8 strings
-   Parse json at runtime
-   Support up to 100 tags
-   Represent tags as strings
-   Be production ready
-   Use less than 8GB of memory
</details>

### Single Core Results ([raw data](https://github.com/jinyus/related_post_gen/blob/main/results))

##### VM Specs ( OVHcloud bm-s1-8vCPU-32GB-RAM-Ubuntu 26.04 )

| Language         | Time (5k posts)                       | 20k posts                              | 60k posts                           | Total     |
| ---------------- | ------------------------------------- | -------------------------------------- | ----------------------------------- | --------- |
| x86-64 Assembly | 9.27 ms | 124.99 ms | 1.06 s | 1.20 s |
| D (v2) | 13.38 ms | 153.50 ms | $\textsf{\color{lightgreen}1.20 s}$ | 1.36 s |
| Fortran | $\textsf{\color{lightgreen}11.30 ms}$ | $\textsf{\color{lightgreen}139.00 ms}$ | 1.24 s | 1.39 s |
| Rust | 12.67 ms | 162.05 ms | 1.26 s | 1.43 s |
| c3 | 13.40 ms | 176.00 ms | 1.29 s | 1.48 s |
| C | 12.79 ms | 173.78 ms | 1.36 s | 1.54 s |
| C++ | 14.00 ms | 161.67 ms | 1.37 s | 1.55 s |
| Blood | 12.67 ms | 157.98 ms | 1.43 s | 1.60 s |
| Zig | 14.20 ms | 168.67 ms | 1.42 s | 1.60 s |
| Odin | 14.38 ms | 178.97 ms | 1.43 s | 1.62 s |
| Go | 16.66 ms | 233.08 ms | 1.96 s | 2.21 s |
| D | 18.76 ms | 236.75 ms | 1.98 s | 2.24 s |
| Kova | 22.92 ms | 256.96 ms | 2.06 s | 2.34 s |
| Neat | 21.99 ms | 260.59 ms | 2.16 s | 2.45 s |
| C# (AOT) | 18.68 ms | 255.26 ms | 2.20 s | 2.47 s |
| C# (JIT) | 20.53 ms | 276.16 ms | 2.17 s | 2.47 s |
| Goose | 19.43 ms | 255.80 ms | 2.20 s | 2.48 s |
| Nim | 18.34 ms | 251.48 ms | 2.25 s | 2.52 s |
| Osprey | 171.60 ms | 681.67 ms | 2.10 s | 2.96 s |
| F# (JIT) | 24.04 ms | 352.32 ms | 3.06 s | 3.43 s |
| Java (GraalVM) | 25.00 ms | 356.33 ms | 3.38 s | 3.76 s |
| Hare | 26.88 ms | 381.67 ms | 3.39 s | 3.80 s |
| Java (JIT) | 27.50 ms | 370.67 ms | 3.43 s | 3.83 s |
| F# (AOT) | 26.28 ms | 387.39 ms | 3.44 s | 3.85 s |
| Haskell | 34.04 ms | 437.22 ms | 3.71 s | 4.18 s |
| Swift | 28.01 ms | 395.84 ms | 3.99 s | 4.41 s |
| Common Lisp (SBCL) | 36.00 ms | 470.00 ms | 4.11 s | 4.62 s |
| Julia | 31.63 ms | 497.78 ms | 4.63 s | 5.16 s |
| Ultra | 33.27 ms | 508.33 ms | 4.73 s | 5.27 s |
| Copper | 38.10 ms | 537.67 ms | 4.74 s | 5.32 s |
| TypeScript (scriptc) | 40.70 ms | 572.00 ms | 5.04 s | 5.65 s |
| Numba | 49.71 ms | 619.20 ms | 5.00 s | 5.66 s |
| MoonBit | 41.52 ms | 587.73 ms | 5.18 s | 5.81 s |
| Crystal | 48.53 ms | 670.68 ms | 5.71 s | 6.43 s |
| Scala Native | 65.80 ms | 751.67 ms | 6.22 s | 7.04 s |
| Dart VM | 62.50 ms | 554.00 ms | 7.08 s | 7.69 s |
| Ada | 59.08 ms | 802.16 ms | 6.90 s | 7.76 s |
| TypeScript (Bun Native) | 54.40 ms | 804.33 ms | 7.37 s | 8.22 s |
| JS (Bun) | 70.60 ms | 904.67 ms | 7.86 s | 8.83 s |
| Dart AOT | 60.80 ms | 898.00 ms | 7.97 s | 8.93 s |
| LuaJIT | 85.55 ms | 931.89 ms | 8.28 s | 9.30 s |
| Haxe | 66.20 ms | 961.33 ms | 8.42 s | 9.45 s |
| Flix | 116.60 ms | 1.16 s | 9.80 s | 11.08 s |
| JS (Deno) | 93.10 ms | 1.17 s | 10.33 s | 11.59 s |
| JS (Node) | 101.80 ms | 1.16 s | 10.40 s | 11.66 s |
| Pypy | 86.47 ms | 1.18 s | 10.83 s | 12.09 s |
| Clojure | 94.30 ms | 1.08 s | 10.98 s | 12.15 s |
| Ocaml | 90.10 ms | 1.33 s | 11.86 s | 13.28 s |
| JS (Bun Native) | 101.30 ms | 1.54 s | 14.02 s | 15.66 s |
| Nax | 127.90 ms | 1.70 s | 14.89 s | 16.72 s |
| Lobster (JIT) | 152.55 ms | 2.28 s | 20.55 s | 22.99 s |
| Racket | 166.72 ms | 2.51 s | 21.78 s | 24.46 s |
| Typed Racket | 167.70 ms | 2.46 s | 22.34 s | 24.97 s |
| R (tabulate) | 380.07 ms | 3.45 s | 32.23 s | 36.06 s |
| LuaJIT (JIT OFF) | 470.18 ms | 7.23 s | 64.28 s | 71.98 s |
| TypeScript (Perry) | 594.30 ms | 9.08 s | 80.55 s | 90.22 s |
| PHP | 597.30 ms | 9.35 s | 83.54 s | 93.49 s |
| Erlang | 616.03 ms | 9.87 s | 101.74 s | 112.23 s |
| Python | 1.08 s | 17.48 s | 156.86 s | 175.42 s |
| Gleam | 793.95 ms | 12.61 s | 173.79 s | 187.19 s |
| Ruby | 1.18 s | 18.62 s | 170.60 s | 190.41 s |
| Lua | 1.33 s | 20.73 s | 184.99 s | 207.05 s |
| R | 2.20 s | 28.60 s | 255.10 s | 285.90 s |
| Vlang | 654.90 ms | 10.44 s | OOM | N/A |

### Multicore Results

| Language       | Time (5k posts) | 20k posts        | 60k posts        | Total     |
| -------------- | --------------- | ---------------- | ---------------- | --------- | 
| Blood Concurrent | $\textsf{\color{lightgreen}3.90 ms}$ | $\textsf{\color{lightgreen}39.62 ms}$ | $\textsf{\color{lightgreen}321.34 ms}$ | 364.86 ms |
| C# Concurrent (JIT) | 4.95 ms | 44.82 ms | 362.31 ms | 412.09 ms |
| Rust Concurrent | 4.05 ms | 48.49 ms | 400.64 ms | 453.18 ms |
| C# Concurrent (AOT) | 4.56 ms | 48.95 ms | 400.71 ms | 454.21 ms |
| D Concurrent | 5.79 ms | 52.34 ms | 398.19 ms | 456.32 ms |
| C++ Concurrent | 5.00 ms | 61.67 ms | 435.33 ms | 502.00 ms |
| D Concurrent (v2) | 5.26 ms | 47.11 ms | 464.53 ms | 516.90 ms |
| Zig Concurrent | 5.70 ms | 61.68 ms | 499.79 ms | 567.17 ms |
| Go Concurrent | 5.02 ms | 68.11 ms | 572.03 ms | 645.16 ms |
| F# Concurrent | 5.40 ms | 71.00 ms | 603.00 ms | 679.40 ms |
| Julia Concurrent | 8.33 ms | 103.32 ms | 906.07 ms | 1.02 s |
| F# Concurrent (AOT) | 7.00 ms | 104.67 ms | 911.67 ms | 1.02 s |
| Swift Concurrent | 10.54 ms | 115.50 ms | 1.02 s | 1.15 s |
| Nim Concurrent | 8.65 ms | 118.73 ms | 1.04 s | 1.16 s |
| Java (GraalVM) Concurrent | 10.00 ms | 143.00 ms | 1.18 s | 1.33 s |
| Java Concurrent (JIT) | 132.90 ms | 249.33 ms | 1.23 s | 1.61 s |
| Numba Concurrent | 29.22 ms | 231.25 ms | 1.56 s | 1.82 s |

### Highly Optimised Results

| Language       | Time (5k posts) | 20k posts        | 60k posts        | Total     |
| -------------- | --------------- | ---------------- | ---------------- | --------- | 
| _Rust HO_[^1] | $\textsf{\color{lightgreen}4.28 ms}$ | $\textsf{\color{lightgreen}13.58 ms}$ | $\textsf{\color{lightgreen}34.02 ms}$ | 51.87 ms |
| _Go HO_[^1] | 4.55 ms | 15.13 ms | 37.64 ms | 57.32 ms |
| _Julia HO_[^1] | 4.70 ms | 35.00 ms | 74.00 ms | 113.70 ms |
| _D HO_[^1] | 9.69 ms | 38.25 ms | 97.45 ms | 145.39 ms |

> **Disclaimer:** These results are not directly comparable to the other implementations. The HO entries hardcode the top-5 output (`NUM_TOP_ITEMS`/`TopN`/`SVector{5}`) and exploit constraints of the benchmark dataset that don't generalize:
> - **Rust HO** uses 8-bit tag IDs, so it fails with more than 256 unique tags, and posts with more than 8 tags fall back to the standard, unoptimized algorithm.
> - **D HO** requires posts to have at most 8 tags (it aborts otherwise) and uses lookup tables limited to 256 entries.
> - **Julia HO** always returns exactly 5 related posts via a specialized data structure.
> - **Go HO** requires posts to have at most 8 tags and the dataset to have at most 256 unique tags (it exits with an error otherwise), and always returns exactly 5 related posts.
>
> They only produce these speeds for this specific dataset/shape of input; an arbitrary number of tags would break them or require changes.

<details>
<summary> Old Results with details (on my machine) </summary>

| Language   | Processing Time | Total (+ I/O) | Details                                                                                                                                                                                                                                                                                         |
| ---------- | --------------- | ------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Rust       | -               | 4.5s          | Initial                                                                                                                                                                                                                                                                                         |
| Rust v2    | -               | 2.60s         | Replace std HashMap with fxHashMap by [phazer99](https://www.reddit.com/r/rust/comments/16plgok/comment/k1rtr4x/?utm_source=share&utm_medium=web2x&context=3)                                                                                                                                   |
| Rust v3    | -               | 1.28s         | Preallocate and reuse map and unstable sort by [vdrmn](https://www.reddit.com/r/rust/comments/16plgok/comment/k1rzo7g/?utm_source=share&utm_medium=web2x&context=3) and [Darksonn](https://www.reddit.com/r/rust/comments/16plgok/comment/k1rzwdx/?utm_source=share&utm_medium=web2x&context=3) |
| Rust v4    | -               | 0.13s         | Use Post index as key instead of Pointer and Binary Heap by [RB5009](https://www.reddit.com/r/rust/comments/16plgok/comment/k1s5ea0/?utm_source=share&utm_medium=web2x&context=3)                                                                                                               |
| Rust v5    | 38ms            | 52ms          | Rm hashing from loop and use vec[count] instead of map[index]count by RB5009                                                                                                                                                                                                                    |
| Rust v6    | 23ms            | 36ms          | Optimized Binary Heap Ops by [scottlamb](https://github.com/jinyus/related_post_gen/pull/12)                                                                                                                                                                                                    |
| Rust Rayon | 9ms             | 22ms          | Parallelize by [masmullin2000](https://github.com/jinyus/related_post_gen/pull/4)                                                                                                                                                                                                               |
| Rust Rayon | 8ms             | 22ms          | Remove comparison out of hot loop                                                                                                                                                                                                                                                               |
| ⠀          | ⠀               | ⠀             | ⠀                                                                                                                                                                                                                                                                                               |
| Go         | -               | 1.5s          | Initial                                                                                                                                                                                                                                                                                         |
| Go v2      | -               | 80ms          | Add rust optimizations                                                                                                                                                                                                                                                                          |
| Go v3      | 56ms            | 70ms          | Use goccy/go-json                                                                                                                                                                                                                                                                               |
| Go v3      | 34ms            | 55ms          | Use generic binaryheap by [DrBlury](https://github.com/jinyus/related_post_gen/pull/7)                                                                                                                                                                                                          |
| Go v4      | 26ms            | 50ms          | Replace binary heap with custom priority queue                                                                                                                                                                                                                                                  |
| Go v5      | 20ms            | 43ms          | Remove comparison out of hot loop                                                                                                                                                                                                                                                               |
| Go Con     | 10ms            | 33ms          | Go concurrency by [tirprox](https://github.com/jinyus/related_post_gen/pull/17) and [DrBlury](https://github.com/jinyus/related_post_gen/pull/8)                                                                                                                                                |
| Go Con v2  | 5ms             | 29ms          | Use arena, use waitgroup, rm binheap by [DrBlury](https://github.com/jinyus/related_post_gen/pull/20)                                                                                                                                                                                           |
| ⠀          | ⠀               | ⠀             | ⠀                                                                                                                                                                                                                                                                                               |
| Python     | -               | 7.81s         | Initial                                                                                                                                                                                                                                                                                         |
| Python v2  | 1.35s           | 1.53s         | Add rust optimizations by [dave-andersen](https://github.com/jinyus/related_post_gen/pull/10)                                                                                                                                                                                                   |
| Numpy      | 0.57s           | 0.85s         | Numpy implementation by [Copper280z](https://github.com/jinyus/related_post_gen/pull/11)                                                                                                                                                                                                        |
| ⠀          | ⠀               | ⠀             | ⠀                                                                                                                                                                                                                                                                                               |
| Crystal    | 50ms            | 96ms          | Inital w/ previous optimizations                                                                                                                                                                                                                                                                |
| Crystal v2 | 33ms            | 72ms          | Replace binary heap with custom priority queue                                                                                                                                                                                                                                                  |
| ⠀          | ⠀               | ⠀             | ⠀                                                                                                                                                                                                                                                                                               |
| Odin       | 110ms           | 397ms         | Ported from golang code                                                                                                                                                                                                                                                                         |
| Odin v2    | 104ms           | 404ms         | Remove comparison out of hot loop                                                                                                                                                                                                                                                               |
| ⠀          | ⠀               | ⠀             | ⠀                                                                                                                                                                                                                                                                                               |
| Dart VM    | 125ms           | 530ms         | Ported from golang code                                                                                                                                                                                                                                                                         |
| Dart bin   | 274ms           | 360ms         | Compiled executable                                                                                                                                                                                                                                                                             |
| ⠀          | ⠀               | ⠀             | ⠀                                                                                                                                                                                                                                                                                               |
| Vlang      | 339ms           | 560ms         | Ported from golang code                                                                                                                                                                                                                                                                         |
| ⠀          | ⠀               | ⠀             | ⠀                                                                                                                                                                                                                                                                                               |
| Zig        | 80ms            | 110ms         | Provided by [akhildevelops](https://github.com/jinyus/related_post_gen/pull/30)                                                                                                                                                                                                                 |

</details>

[^1]: Uses specialized datastructures meant for demonstration purposes: [more](https://github.com/LilithHafner/Jokes/tree/main/SuperDataStructures.jl)

[^2]: Inko is currently in beta and optimizations haven't been applied. [more](https://github.com/jinyus/related_post_gen/pull/440#issuecomment-1816583612)