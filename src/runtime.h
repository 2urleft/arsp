/* ---- Arsp runtime: arenas, panics, checked division, float->int casts ---- */
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <inttypes.h>

#if defined(__GNUC__) || defined(__clang__)
#define ARSP_NORETURN __attribute__((noreturn))
#define ARSP_UNUSED __attribute__((unused))
#else
#define ARSP_NORETURN
#define ARSP_UNUSED
#endif

/* A runtime error stops the program with exit code 101 (like a Rust panic). */
ARSP_NORETURN static inline void arsp_panic(const char *msg, int line, int col) {
    fflush(stdout);
    fprintf(stderr, "panic at %d:%d: %s\n", line, col, msg);
    exit(101);
}

ARSP_NORETURN static inline void arsp_panic_bounds(uint64_t index, uint64_t len, int line, int col) {
    fflush(stdout);
    fprintf(stderr, "panic at %d:%d: index out of bounds: the length is %llu but the index is %llu\n",
            line, col, (unsigned long long)len, (unsigned long long)index);
    exit(101);
}

/* An arena is a list of blocks. Allocating just moves a pointer forward;
   freeing the arena releases every block at once. Nothing is freed one by one.
   Blocks start small (so a tiny arena stays tiny) and double up to a maximum. */
#define ARSP_BLOCK_FIRST ((size_t)512)
#define ARSP_BLOCK_MAX ((size_t)65536)

typedef struct arsp_block {
    struct arsp_block *next;
    char *data; /* 16-byte aligned start of the usable space */
    size_t used;
    size_t cap;
} arsp_block;

typedef struct {
    arsp_block *head;
    size_t next_cap; /* size of the next block; 0 means "use the first size" */
} arsp_arena;

static inline void *arsp_alloc(arsp_arena *a, size_t size) {
    arsp_block *b = a->head;
    void *p;
    size = (size + 15) & ~(size_t)15;
    if (b == NULL || b->cap - b->used < size) {
        size_t cap = a->next_cap != 0 ? a->next_cap : ARSP_BLOCK_FIRST;
        if (cap < size) cap = size;
        a->next_cap = cap >= ARSP_BLOCK_MAX ? ARSP_BLOCK_MAX : cap * 2;
        b = (arsp_block *)malloc(sizeof(arsp_block) + cap + 16);
        if (b == NULL) {
            fputs("panic: out of memory\n", stderr);
            exit(101);
        }
        b->data = (char *)(((uintptr_t)(b + 1) + 15) & ~(uintptr_t)15);
        b->used = 0;
        b->cap = cap;
        b->next = a->head;
        a->head = b;
    }
    p = b->data + b->used;
    b->used += size;
    return p;
}

/* Room for `count` elements. Refuses sizes that don't fit in memory. */
static inline void *arsp_alloc_array(arsp_arena *a, uint64_t count, size_t elem_size, int line, int col) {
    if (count == 0) return NULL;
    if (count > (uint64_t)(SIZE_MAX / elem_size)) arsp_panic("array too large", line, col);
    return arsp_alloc(a, (size_t)count * elem_size);
}

static inline void arsp_arena_free(arsp_arena *a) {
    arsp_block *b = a->head;
    while (b != NULL) {
        arsp_block *next = b->next;
        free(b);
        b = next;
    }
    a->head = NULL;
    a->next_cap = 0;
}

/* Empty the arena but keep its newest block, so a loop that allocates a little
   on every iteration doesn't hit malloc and free every time around. */
static inline void arsp_arena_reset(arsp_arena *a) {
    arsp_block *b = a->head;
    arsp_block *rest;
    if (b == NULL) return;
    rest = b->next;
    b->next = NULL;
    b->used = 0;
    while (rest != NULL) {
        arsp_block *next = rest->next;
        free(rest);
        rest = next;
    }
}

/* Integer division and remainder: truncate toward zero, stop on a zero divisor.
   MIN / -1 wraps around (like every other overflow in Arsp) instead of crashing. */
#define ARSP_DIV_S(NAME, T, U)                                              \
    static inline T NAME(T a, T b, int line, int col) {                     \
        if (b == 0) arsp_panic("division by zero", line, col);              \
        if (b == -1) return (T)((U)0 - (U)a);                               \
        return (T)(a / b);                                                  \
    }
#define ARSP_REM_S(NAME, T)                                                 \
    static inline T NAME(T a, T b, int line, int col) {                     \
        if (b == 0) arsp_panic("remainder by zero", line, col);             \
        if (b == -1) return 0;                                              \
        return (T)(a % b);                                                  \
    }
#define ARSP_DIV_U(NAME, T)                                                 \
    static inline T NAME(T a, T b, int line, int col) {                     \
        if (b == 0) arsp_panic("division by zero", line, col);              \
        return (T)(a / b);                                                  \
    }
#define ARSP_REM_U(NAME, T)                                                 \
    static inline T NAME(T a, T b, int line, int col) {                     \
        if (b == 0) arsp_panic("remainder by zero", line, col);             \
        return (T)(a % b);                                                  \
    }

ARSP_DIV_S(arsp_div_i8, int8_t, uint32_t)
ARSP_DIV_S(arsp_div_i16, int16_t, uint32_t)
ARSP_DIV_S(arsp_div_i32, int32_t, uint32_t)
ARSP_DIV_S(arsp_div_i64, int64_t, uint64_t)
ARSP_DIV_U(arsp_div_u8, uint8_t)
ARSP_DIV_U(arsp_div_u16, uint16_t)
ARSP_DIV_U(arsp_div_u32, uint32_t)
ARSP_DIV_U(arsp_div_u64, uint64_t)
ARSP_REM_S(arsp_rem_i8, int8_t)
ARSP_REM_S(arsp_rem_i16, int16_t)
ARSP_REM_S(arsp_rem_i32, int32_t)
ARSP_REM_S(arsp_rem_i64, int64_t)
ARSP_REM_U(arsp_rem_u8, uint8_t)
ARSP_REM_U(arsp_rem_u16, uint16_t)
ARSP_REM_U(arsp_rem_u32, uint32_t)
ARSP_REM_U(arsp_rem_u64, uint64_t)

/* Float -> integer casts saturate: too big becomes the maximum, too small the
   minimum, and NaN becomes 0. (A plain C cast would be undefined behavior.) */
#define ARSP_F2I(NAME, T, LO, HI)                                           \
    static inline T NAME(double x) {                                        \
        if (x != x) return 0;                                               \
        if (x <= (double)(LO)) return (T)(LO);                              \
        if (x >= (double)(HI)) return (T)(HI);                              \
        return (T)x;                                                        \
    }

ARSP_F2I(arsp_f2i_i8, int8_t, INT8_MIN, INT8_MAX)
ARSP_F2I(arsp_f2i_i16, int16_t, INT16_MIN, INT16_MAX)
ARSP_F2I(arsp_f2i_i32, int32_t, INT32_MIN, INT32_MAX)
ARSP_F2I(arsp_f2i_i64, int64_t, INT64_MIN, INT64_MAX)
ARSP_F2I(arsp_f2i_u8, uint8_t, 0, UINT8_MAX)
ARSP_F2I(arsp_f2i_u16, uint16_t, 0, UINT16_MAX)
ARSP_F2I(arsp_f2i_u32, uint32_t, 0, UINT32_MAX)
ARSP_F2I(arsp_f2i_u64, uint64_t, 0, UINT64_MAX)
/* ---- strings ---- */
/* A string is a run of bytes (normally UTF-8 text) and its length. */
typedef struct {
    uint8_t *data;
    uint64_t len;
} arsp_str;

static inline bool arsp_str_eq(arsp_str a, arsp_str b) {
    return a.len == b.len && (a.len == 0 || memcmp(a.data, b.data, (size_t)a.len) == 0);
}

/* does `s` equal the n bytes at `lit`? (used by string patterns in match) */
static inline bool arsp_str_is(arsp_str s, const char *lit, uint64_t n) {
    return s.len == n && (n == 0 || memcmp(s.data, lit, (size_t)n) == 0);
}

/* ---- text output ----
   Everything that prints writes to an arsp_out. For `print` that is stdout; for
   `show` it is a buffer that grows inside an arena and becomes a string. */
typedef struct {
    FILE *file;         /* write here if not NULL... */
    arsp_arena *arena;  /* ...otherwise collect the text in this arena */
    uint8_t *data;
    size_t len;
    size_t cap;
} arsp_out;

static inline void arsp_out_bytes(arsp_out *o, const char *s, size_t n) {
    if (n == 0) return;
    if (o->file != NULL) {
        fwrite(s, 1, n, o->file);
        return;
    }
    if (o->len + n > o->cap) {
        size_t cap = o->cap != 0 ? o->cap : 32;
        uint8_t *d;
        while (cap < o->len + n) cap *= 2;
        d = (uint8_t *)arsp_alloc(o->arena, cap);
        if (o->len > 0) memcpy(d, o->data, o->len);
        o->data = d;
        o->cap = cap;
    }
    memcpy(o->data + o->len, s, n);
    o->len += n;
}

static inline void arsp_out_cstr(arsp_out *o, const char *s) { arsp_out_bytes(o, s, strlen(s)); }
static inline void arsp_out_char(arsp_out *o, char c) { arsp_out_bytes(o, &c, 1); }

static inline void arsp_put_i64(arsp_out *o, int64_t x) {
    char b[32];
    int n = snprintf(b, sizeof b, "%" PRId64, x);
    arsp_out_bytes(o, b, (size_t)n);
}
static inline void arsp_put_i8(arsp_out *o, int8_t x) { arsp_put_i64(o, (int64_t)x); }
static inline void arsp_put_i16(arsp_out *o, int16_t x) { arsp_put_i64(o, (int64_t)x); }
static inline void arsp_put_i32(arsp_out *o, int32_t x) { arsp_put_i64(o, (int64_t)x); }

static inline void arsp_put_u64(arsp_out *o, uint64_t x) {
    char b[32];
    int n = snprintf(b, sizeof b, "%" PRIu64, x);
    arsp_out_bytes(o, b, (size_t)n);
}
static inline void arsp_put_u8(arsp_out *o, uint8_t x) { arsp_put_u64(o, (uint64_t)x); }
static inline void arsp_put_u16(arsp_out *o, uint16_t x) { arsp_put_u64(o, (uint64_t)x); }
static inline void arsp_put_u32(arsp_out *o, uint32_t x) { arsp_put_u64(o, (uint64_t)x); }

static inline void arsp_put_bool(arsp_out *o, bool x) { arsp_out_cstr(o, x ? "true" : "false"); }

/* Floats print the shortest text that reads back as the same number. */
static inline void arsp_put_float_text(arsp_out *o, const char *s) {
    arsp_out_cstr(o, s);
    if (strpbrk(s, ".en") == NULL) arsp_out_cstr(o, ".0"); /* 100 -> 100.0 */
}

static inline void arsp_put_f64(arsp_out *o, double x) {
    char buf[40];
    int p;
    if (x != x) { arsp_out_cstr(o, "nan"); return; }
    for (p = 15; p <= 17; p++) {
        snprintf(buf, sizeof buf, "%.*g", p, x);
        if (strtod(buf, NULL) == x) break;
    }
    arsp_put_float_text(o, buf);
}

static inline void arsp_put_f32(arsp_out *o, float x) {
    char buf[40];
    int p;
    if (x != x) { arsp_out_cstr(o, "nan"); return; }
    for (p = 6; p <= 9; p++) {
        snprintf(buf, sizeof buf, "%.*g", p, (double)x);
        if (strtof(buf, NULL) == x) break;
    }
    arsp_put_float_text(o, buf);
}

/* A string on its own prints as plain text... */
static inline void arsp_put_str(arsp_out *o, arsp_str s) {
    arsp_out_bytes(o, (const char *)s.data, (size_t)s.len);
}

/* ...but inside an array, tuple or Option it is quoted, with escapes. */
static inline void arsp_put_str_q(arsp_out *o, arsp_str s) {
    uint64_t i;
    arsp_out_char(o, '"');
    for (i = 0; i < s.len; i++) {
        uint8_t c = s.data[i];
        if (c == '"') arsp_out_cstr(o, "\\\"");
        else if (c == '\\') arsp_out_cstr(o, "\\\\");
        else if (c == '\n') arsp_out_cstr(o, "\\n");
        else if (c == '\t') arsp_out_cstr(o, "\\t");
        else if (c == '\r') arsp_out_cstr(o, "\\r");
        else if (c < 32) {
            char b[8];
            snprintf(b, sizeof b, "\\x%02x", (unsigned)c);
            arsp_out_cstr(o, b);
        } else arsp_out_char(o, (char)c);
    }
    arsp_out_char(o, '"');
}

/* ---- end of runtime ---- */