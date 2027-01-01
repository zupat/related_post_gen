#define _POSIX_C_SOURCE 200809L

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define TOPN 5

typedef struct {
    char *ptr;
    size_t len;
} Str;

typedef struct {
    Str id;
    Str title;
    Str *tags;
    size_t ntags;
} Post;

typedef struct ArenaBlock {
    struct ArenaBlock *next;
    size_t used;
    size_t cap;
    unsigned char data[];
} ArenaBlock;

typedef struct {
    ArenaBlock *head;
} Arena;

static void *xmalloc(size_t n) {
    void *p = malloc(n ? n : 1);
    if (!p) {
        fprintf(stderr, "out of memory\n");
        exit(1);
    }
    return p;
}

static void *xrealloc(void *p, size_t n) {
    void *q = realloc(p, n ? n : 1);
    if (!q) {
        fprintf(stderr, "out of memory\n");
        exit(1);
    }
    return q;
}

static void arena_init(Arena *a) { a->head = NULL; }

static void *arena_alloc(Arena *a, size_t n) {
    ArenaBlock *b = a->head;
    if (!b || b->cap - b->used < n) {
        size_t cap = n > (1ULL << 20) ? n : (1ULL << 20);
        b = xmalloc(sizeof(ArenaBlock) + cap);
        b->next = a->head;
        b->used = 0;
        b->cap = cap;
        a->head = b;
    }
    void *p = b->data + b->used;
    b->used += n;
    return p;
}

static void arena_free(Arena *a) {
    ArenaBlock *b = a->head;
    while (b) {
        ArenaBlock *next = b->next;
        free(b);
        b = next;
    }
    a->head = NULL;
}

typedef struct {
    const char *buf;
    size_t len;
    size_t pos;
} Parser;

static void parse_fail(const char *msg) {
    fprintf(stderr, "%s\n", msg);
    exit(1);
}

static void skip_ws(Parser *p) {
    while (p->pos < p->len) {
        char c = p->buf[p->pos];
        if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
            p->pos++;
        } else {
            break;
        }
    }
}

static char peek(Parser *p) {
    if (p->pos >= p->len) parse_fail("unexpected end of JSON");
    return p->buf[p->pos];
}

static void expect(Parser *p, char c) {
    skip_ws(p);
    if (peek(p) != c) parse_fail("invalid JSON");
    p->pos++;
}

static uint32_t hex_digit(char c) {
    if (c >= '0' && c <= '9') return (uint32_t)(c - '0');
    if (c >= 'a' && c <= 'f') return (uint32_t)(c - 'a' + 10);
    if (c >= 'A' && c <= 'F') return (uint32_t)(c - 'A' + 10);
    parse_fail("invalid escape in JSON string");
    return 0;
}

static uint32_t parse_hex4(const char *s) {
    return (hex_digit(s[0]) << 12) | (hex_digit(s[1]) << 8) |
           (hex_digit(s[2]) << 4) | hex_digit(s[3]);
}

static void append_rune(char *out, size_t *len, uint32_t cp) {
    if (cp < 0x80) {
        out[(*len)++] = (char)cp;
    } else if (cp < 0x800) {
        out[(*len)++] = (char)(0xC0 | (cp >> 6));
        out[(*len)++] = (char)(0x80 | (cp & 0x3F));
    } else if (cp < 0x10000) {
        out[(*len)++] = (char)(0xE0 | (cp >> 12));
        out[(*len)++] = (char)(0x80 | ((cp >> 6) & 0x3F));
        out[(*len)++] = (char)(0x80 | (cp & 0x3F));
    } else {
        out[(*len)++] = (char)(0xF0 | (cp >> 18));
        out[(*len)++] = (char)(0x80 | ((cp >> 12) & 0x3F));
        out[(*len)++] = (char)(0x80 | ((cp >> 6) & 0x3F));
        out[(*len)++] = (char)(0x80 | (cp & 0x3F));
    }
}

static Str parse_string(Parser *p, Arena *a) {
    skip_ws(p);
    if (peek(p) != '"') parse_fail("expected string in JSON input");
    p->pos++;

    size_t start = p->pos;
    size_t scan = start;
    while (scan < p->len) {
        char c = p->buf[scan];
        if (c == '"') break;
        if (c == '\\') {
            scan += 2;
        } else {
            scan++;
        }
    }
    if (scan >= p->len) parse_fail("unterminated string in JSON input");

    size_t raw_len = scan - start;
    char *out = arena_alloc(a, raw_len + 1);
    size_t out_len = 0;
    p->pos = start;

    while (p->pos < scan) {
        char c = p->buf[p->pos++];
        if (c != '\\') {
            out[out_len++] = c;
            continue;
        }
        if (p->pos >= scan) parse_fail("invalid escape in JSON string");
        char e = p->buf[p->pos++];
        switch (e) {
            case '"':
            case '\\':
            case '/':
                out[out_len++] = e;
                break;
            case 'b':
                out[out_len++] = '\b';
                break;
            case 'f':
                out[out_len++] = '\f';
                break;
            case 'n':
                out[out_len++] = '\n';
                break;
            case 'r':
                out[out_len++] = '\r';
                break;
            case 't':
                out[out_len++] = '\t';
                break;
            case 'u': {
                if (p->pos + 4 > scan) parse_fail("invalid unicode escape in JSON string");
                uint32_t cp = parse_hex4(p->buf + p->pos);
                p->pos += 4;
                if (cp >= 0xD800 && cp <= 0xDBFF) {
                    if (p->pos + 6 > scan || p->buf[p->pos] != '\\' || p->buf[p->pos + 1] != 'u') {
                        parse_fail("invalid surrogate pair in JSON string");
                    }
                    uint32_t low = parse_hex4(p->buf + p->pos + 2);
                    if (low < 0xDC00 || low > 0xDFFF) {
                        parse_fail("invalid surrogate pair in JSON string");
                    }
                    p->pos += 6;
                    cp = 0x10000 + ((cp - 0xD800) << 10) + (low - 0xDC00);
                } else if (cp >= 0xDC00 && cp <= 0xDFFF) {
                    parse_fail("invalid surrogate pair in JSON string");
                }
                append_rune(out, &out_len, cp);
                break;
            }
            default:
                parse_fail("invalid escape in JSON string");
        }
    }

    if (p->pos != scan) parse_fail("unterminated string in JSON input");
    p->pos++; // closing quote
    out[out_len] = '\0';
    Str s = {out, out_len};
    return s;
}

static void skip_value(Parser *p, Arena *a) {
    skip_ws(p);
    char c = peek(p);
    if (c == '"') {
        (void)parse_string(p, a);
    } else if (c == '{') {
        p->pos++;
        for (;;) {
            skip_ws(p);
            if (peek(p) == '}') {
                p->pos++;
                break;
            }
            (void)parse_string(p, a);
            expect(p, ':');
            skip_value(p, a);
            skip_ws(p);
            if (peek(p) == ',') {
                p->pos++;
            } else if (peek(p) == '}') {
                p->pos++;
                break;
            } else {
                parse_fail("invalid object in JSON input");
            }
        }
    } else if (c == '[') {
        p->pos++;
        for (;;) {
            skip_ws(p);
            if (peek(p) == ']') {
                p->pos++;
                break;
            }
            skip_value(p, a);
            skip_ws(p);
            if (peek(p) == ',') {
                p->pos++;
            } else if (peek(p) == ']') {
                p->pos++;
                break;
            } else {
                parse_fail("invalid array in JSON input");
            }
        }
    } else {
        while (p->pos < p->len) {
            char b = p->buf[p->pos];
            if (b == ',' || b == '}' || b == ']' || b == ' ' || b == '\t' ||
                b == '\n' || b == '\r') {
                break;
            }
            p->pos++;
        }
    }
}

static int str_is(Str s, const char *lit) {
    size_t n = strlen(lit);
    return s.len == n && memcmp(s.ptr, lit, n) == 0;
}

static void parse_tags(Parser *p, Arena *a, Post *post) {
    expect(p, '[');
    Str *tags = NULL;
    size_t count = 0;
    size_t cap = 0;
    skip_ws(p);
    if (peek(p) == ']') {
        p->pos++;
        post->tags = tags;
        post->ntags = 0;
        return;
    }
    for (;;) {
        Str s = parse_string(p, a);
        if (count == cap) {
            cap = cap ? cap * 2 : 8;
            tags = xrealloc(tags, cap * sizeof(Str));
        }
        tags[count++] = s;
        skip_ws(p);
        char c = peek(p);
        if (c == ',') {
            p->pos++;
        } else if (c == ']') {
            p->pos++;
            break;
        } else {
            parse_fail("invalid tags array in JSON input");
        }
    }
    post->tags = tags;
    post->ntags = count;
}

static Post parse_post(Parser *p, Arena *a) {
    Post post;
    memset(&post, 0, sizeof(post));
    expect(p, '{');
    skip_ws(p);
    if (peek(p) == '}') {
        p->pos++;
        return post;
    }
    for (;;) {
        Str key = parse_string(p, a);
        expect(p, ':');
        if (str_is(key, "_id")) {
            post.id = parse_string(p, a);
        } else if (str_is(key, "title")) {
            post.title = parse_string(p, a);
        } else if (str_is(key, "tags")) {
            parse_tags(p, a, &post);
        } else {
            skip_value(p, a);
        }
        skip_ws(p);
        char c = peek(p);
        if (c == ',') {
            p->pos++;
        } else if (c == '}') {
            p->pos++;
            break;
        } else {
            parse_fail("invalid post object in JSON input");
        }
    }
    return post;
}

static Post *parse_posts(const char *buf, size_t len, Arena *a, size_t *out_count) {
    Parser p = {buf, len, 0};
    expect(&p, '[');
    Post *posts = NULL;
    size_t count = 0;
    size_t cap = 0;
    skip_ws(&p);
    if (peek(&p) == ']') {
        p.pos++;
        *out_count = 0;
        return posts;
    }
    for (;;) {
        if (count == cap) {
            cap = cap ? cap * 2 : 8192;
            posts = xrealloc(posts, cap * sizeof(Post));
        }
        posts[count++] = parse_post(&p, a);
        skip_ws(&p);
        char c = peek(&p);
        if (c == ',') {
            p.pos++;
        } else if (c == ']') {
            p.pos++;
            break;
        } else {
            parse_fail("invalid root array in JSON input");
        }
    }
    skip_ws(&p);
    if (p.pos != len) parse_fail("trailing data in JSON input");
    *out_count = count;
    return posts;
}

typedef struct {
    Str key;
    uint32_t hash;
    size_t count;
    size_t cap;
    uint8_t **ptrs;
} TagEntry;

typedef struct {
    uint32_t *slots;
    size_t cap;
    TagEntry *entries;
    size_t count;
    size_t entry_cap;
} TagTable;

static uint32_t hash_bytes(const char *s, size_t len) {
    uint32_t h = 2166136261u;
    for (size_t i = 0; i < len; i++) {
        h ^= (unsigned char)s[i];
        h *= 16777619u;
    }
    return h;
}

static void tag_table_grow_slots(TagTable *tt, size_t new_cap) {
    uint32_t *slots = xmalloc(new_cap * sizeof(uint32_t));
    for (size_t i = 0; i < new_cap; i++) slots[i] = UINT32_MAX;
    size_t mask = new_cap - 1;
    for (size_t i = 0; i < tt->count; i++) {
        uint32_t h = tt->entries[i].hash;
        size_t pos = h & mask;
        while (slots[pos] != UINT32_MAX) pos = (pos + 1) & mask;
        slots[pos] = (uint32_t)i;
    }
    free(tt->slots);
    tt->slots = slots;
    tt->cap = new_cap;
}

static TagEntry *tag_table_get_or_add(TagTable *tt, Str key, uint32_t h) {
    if (tt->cap == 0) {
        tt->cap = 256;
        tt->slots = xmalloc(tt->cap * sizeof(uint32_t));
        for (size_t i = 0; i < tt->cap; i++) tt->slots[i] = UINT32_MAX;
    } else if ((tt->count + 1) * 10 >= tt->cap * 7) {
        tag_table_grow_slots(tt, tt->cap * 2);
    }
    size_t mask = tt->cap - 1;
    size_t pos = h & mask;
    for (;;) {
        uint32_t id = tt->slots[pos];
        if (id == UINT32_MAX) {
            if (tt->count == tt->entry_cap) {
                tt->entry_cap = tt->entry_cap ? tt->entry_cap * 2 : 128;
                tt->entries = xrealloc(tt->entries, tt->entry_cap * sizeof(TagEntry));
            }
            uint32_t new_id = (uint32_t)tt->count++;
            TagEntry *e = &tt->entries[new_id];
            e->key = key;
            e->hash = h;
            e->count = 0;
            e->cap = 0;
            e->ptrs = NULL;
            tt->slots[pos] = new_id;
            return e;
        }
        TagEntry *e = &tt->entries[id];
        if (e->hash == h && e->key.len == key.len &&
            memcmp(e->key.ptr, key.ptr, key.len) == 0) {
            return e;
        }
        pos = (pos + 1) & mask;
    }
}

static void write_json_string(FILE *f, Str s) {
    fputc('"', f);
    for (size_t i = 0; i < s.len; i++) {
        unsigned char c = (unsigned char)s.ptr[i];
        if (c == '"') {
            fputs("\\\"", f);
        } else if (c == '\\') {
            fputs("\\\\", f);
        } else if (c == '\b') {
            fputs("\\b", f);
        } else if (c == '\f') {
            fputs("\\f", f);
        } else if (c == '\n') {
            fputs("\\n", f);
        } else if (c == '\r') {
            fputs("\\r", f);
        } else if (c == '\t') {
            fputs("\\t", f);
        } else if (c < 0x20) {
            fprintf(f, "\\u%04x", (uint32_t)c);
        } else {
            fputc(c, f);
        }
    }
    fputc('"', f);
}

static void write_post(FILE *f, const Post *p) {
    fputs("{\"_id\":", f);
    write_json_string(f, p->id);
    fputs(",\"title\":", f);
    write_json_string(f, p->title);
    fputs(",\"tags\":[", f);
    for (size_t i = 0; i < p->ntags; i++) {
        if (i) fputc(',', f);
        write_json_string(f, p->tags[i]);
    }
    fputs("]}", f);
}

static double elapsed_ms(struct timespec start, struct timespec end) {
    return (double)(end.tv_sec - start.tv_sec) * 1000.0 +
           (double)(end.tv_nsec - start.tv_nsec) / 1000000.0;
}

int main(void) {
    const char *path = "../../posts.json";
    FILE *in = fopen(path, "rb");
    if (!in) {
        fprintf(stderr, "failed to open %s\n", path);
        return 1;
    }
    if (fseek(in, 0, SEEK_END) != 0) {
        fprintf(stderr, "failed to seek %s\n", path);
        fclose(in);
        return 1;
    }
    long file_len = ftell(in);
    if (file_len < 0) {
        fprintf(stderr, "failed to size %s\n", path);
        fclose(in);
        return 1;
    }
    rewind(in);
    char *buf = xmalloc((size_t)file_len + 1);
    size_t nread = fread(buf, 1, (size_t)file_len, in);
    fclose(in);
    if (nread != (size_t)file_len) {
        fprintf(stderr, "failed to read %s\n", path);
        free(buf);
        return 1;
    }
    buf[nread] = '\0';

    Arena arena;
    arena_init(&arena);
    size_t n = 0;
    Post *posts = parse_posts(buf, nread, &arena, &n);

    struct timespec t0, t1;
    clock_gettime(CLOCK_MONOTONIC, &t0);

    uint8_t *counts = calloc(n ? n : 1, 1);
    if (!counts) {
        fprintf(stderr, "out of memory\n");
        return 1;
    }

    TagTable tt;
    memset(&tt, 0, sizeof(tt));

    // Build per-tag lists of direct pointers into the count array.
    for (size_t i = 0; i < n; i++) {
        const Post *post = &posts[i];
        for (size_t k = 0; k < post->ntags; k++) {
            Str tag = post->tags[k];
            uint32_t h = hash_bytes(tag.ptr, tag.len);
            TagEntry *e = tag_table_get_or_add(&tt, tag, h);
            if (e->count == e->cap) {
                e->cap = e->cap ? e->cap * 2 : 16;
                e->ptrs = xrealloc(e->ptrs, e->cap * sizeof(uint8_t *));
            }
            e->ptrs[e->count++] = &counts[i];
        }
    }

    uint32_t *top_indices = xmalloc((n ? n * 5 : 1) * sizeof(uint32_t));

    for (size_t i = 0; i < n; i++) {
        const Post *post = &posts[i];
        for (size_t k = 0; k < post->ntags; k++) {
            Str tag = post->tags[k];
            uint32_t h = hash_bytes(tag.ptr, tag.len);
            size_t mask = tt.cap - 1;
            size_t pos = h & mask;
            TagEntry *e = NULL;
            for (;;) {
                uint32_t id = tt.slots[pos];
                if (id == UINT32_MAX) break;
                TagEntry *cand = &tt.entries[id];
                if (cand->hash == h && cand->key.len == tag.len &&
                    memcmp(cand->key.ptr, tag.ptr, tag.len) == 0) {
                    e = cand;
                    break;
                }
                pos = (pos + 1) & mask;
            }
            if (e) {
                uint8_t **ptrs = e->ptrs;
                size_t len = e->count;
                for (size_t p = 0; p < len; p++) {
                    (*ptrs[p])++;
                }
            }
        }

        counts[i] = 0;

        uint8_t top_score[5] = {0, 0, 0, 0, 0};
        uint32_t top_idx[5] = {0, 0, 0, 0, 0};
        uint8_t threshold = 0;

        for (size_t base = 0; base < n; base += 64) {
            size_t end = base + 64;
            if (end > n) end = n;
            bool any = false;
            for (size_t j = base; j < end; j++) {
                if (counts[j] > threshold) any = true;
            }
            if (any) {
                for (size_t j = base; j < end; j++) {
                    uint8_t score = counts[j];
                    if (score > threshold) {
                        size_t pos = 4;
                        while (pos > 0 && score > top_score[pos - 1]) {
                            top_score[pos] = top_score[pos - 1];
                            top_idx[pos] = top_idx[pos - 1];
                            pos--;
                        }
                        top_score[pos] = score;
                        top_idx[pos] = (uint32_t)j;
                        threshold = top_score[4];
                    }
                }
            }
            for (size_t j = base; j < end; j++) counts[j] = 0;
        }

        uint32_t *out = &top_indices[i * 5];
        for (size_t k = 0; k < 5; k++) out[k] = top_idx[k];
    }

    clock_gettime(CLOCK_MONOTONIC, &t1);
    printf("Processing time (w/o IO): %.3fms\n", elapsed_ms(t0, t1));

    const char *out_path = "../../related_posts_c.json";
    FILE *out = fopen(out_path, "wb");
    if (!out) {
        fprintf(stderr, "failed to open %s\n", out_path);
        return 1;
    }
    static char out_buf[1 << 20];
    setvbuf(out, out_buf, _IOFBF, sizeof(out_buf));

    fputc('[', out);
    for (size_t i = 0; i < n; i++) {
        if (i) fputc(',', out);
        fputs("{\"_id\":", out);
        write_json_string(out, posts[i].id);
        fputs(",\"tags\":[", out);
        for (size_t k = 0; k < posts[i].ntags; k++) {
            if (k) fputc(',', out);
            write_json_string(out, posts[i].tags[k]);
        }
        fputs("],\"related\":[", out);
        const uint32_t *related = &top_indices[i * 5];
        for (size_t k = 0; k < 5; k++) {
            if (k) fputc(',', out);
            write_post(out, &posts[related[k]]);
        }
        fputs("]}", out);
    }
    fputs("]\n", out);
    if (fclose(out) != 0) {
        fprintf(stderr, "failed to write %s\n", out_path);
        return 1;
    }

    for (size_t i = 0; i < n; i++) free(posts[i].tags);
    free(posts);
    free(top_indices);
    free(counts);
    for (size_t i = 0; i < tt.count; i++) free(tt.entries[i].ptrs);
    free(tt.entries);
    free(tt.slots);
    free(buf);
    arena_free(&arena);
    return 0;
}
