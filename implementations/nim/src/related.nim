import std/[hashes, math, monotimes, tables, times]
import pkg/[decimal, jsony, xxhash]

const N: Positive = 5

type
  Post = ref object
    `"_id"`: string
    title: string
    tags : ref seq[string]

  RelatedPosts = ref object
    `"_id"`: string
    tags : ref seq[string]
    related: array[N, Post]

const
  input = "../../posts.json"
  output = "../../related_posts_nim.json"

proc fmt(ns: int64): string =
  const mil = 1_000_000
  let msi = ns div mil
  var
    expo = 0
    prec = 2
  while msi >= 10^expo:
    inc expo
    inc prec
  let ms = $(newDecimal(ns) / newDecimal(mil))
  setPrec(prec)
  $newDecimal(ms) & "ms"

func hash(x: string): Hash {.inline.} =
  cast[Hash](XXH3_64bits(x))

proc readPosts(path: string): seq[Post] =
  path.readFile.fromJson(seq[Post])

proc writePosts(path: string, posts: seq[RelatedPosts]) =
  path.writeFile(posts.toJson)

{.push inline.}

func genTagMap(posts: seq[Post]): Table[string, seq[int]] =
  result = initTable[string, seq[int]](100)
  for i, post in posts:
    for tag in post.tags[]:
      result.withValue(tag, val):
        val[].add i
      do:
        result[tag] = @[i]

func countTaggedPost(
    posts: seq[Post],
    tagMap: Table[string, seq[int]],
    i: int,
    counts: var seq[uint8]) =
  for tag in posts[i].tags[]:
    try:
      for relatedIDX in tagMap[tag]:
        inc counts[relatedIDX]
    except KeyError as e:
      raise (ref Defect)(msg: e.msg)
  counts[i] = 0 # remove self

func findTopN(
    posts: seq[Post],
    tagMap: Table[string, seq[int]],
    i: int,
    counts: var seq[uint8]): array[N, Post] =
  countTaggedPost(posts, tagMap, i, counts)
  var
    minCount = 0
    topN: array[N*2, int]
  # counts for related posts in even indices of topN
  # indices of related posts in odd indices of topN
  for j in 0..<counts.len:
    let count = int(counts[j])
    counts[j] = 0
    if count > minCount:
      var pos = (N-2)*2
      while (pos >= 0) and (count > topN[pos]):
        dec(pos, 2)
      inc(pos, 2)
      if pos < (N-1)*2:
        for k in countdown((N-2)*2, pos, 2):
          topN[k+2] = topN[k]
          topN[k+3] = topN[k+1]
      topN[pos] = count
      topN[pos+1] = j
      minCount = topN[(N-1)*2]
  for idx in 0..<N:
    result[idx] = posts[topN[idx*2+1]]

func process(posts: seq[Post]): seq[RelatedPosts] =
  let tagMap = posts.genTagMap
  # Reuse one count buffer across posts; findTopN clears each slot while scanning.
  var counts = newSeq[uint8](posts.len)
  result = newSeq[RelatedPosts](posts.len)
  for i, post in posts:
    result[i] = RelatedPosts(
      `"_id"`: post.`"_id"`,
      tags: post.tags,
      related: posts.findTopN(tagMap, i, counts))

{.pop.}

proc main() =
  let
    posts = input.readPosts
    t0 = getMonotime()
    relatedPosts = posts.process
    t1 = getMonotime()
    time: int64 = (t1 - t0).inNanoseconds
  output.writePosts(relatedPosts)
  echo "Processing time (w/o IO): ", time.fmt

when isMainModule:
  main()
