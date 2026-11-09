#include "backend.h"
#ifdef B68_NOALLOC
#define NOMALLOC
#include "prefix_68_noalloc.h"
#define b68_and b68n_and
#define b68_false b68n_false
#define b68_make b68n_make
#define b68_multi_and b68n_multi_and
#define b68_not b68n_not
#define b68_or b68n_or
#define b68_release b68n_release
#define b68_retain b68n_retain
#define b68_robdd_of_table b68n_robdd_of_table
#define b68_true b68n_true
#else
#include "prefix_68.h"
#endif
#include "robdd_68_src.h"
#include "unprefix_68.h"
#include <limits.h>
#include <stdint.h>
#ifdef B68_NOALLOC
extern void b68n_and_create_caches(void);
extern void b68n_and_remove_caches(void);
#define B68_CACHE_SCOPE_BEGIN b68n_and_create_caches
#define B68_CACHE_SCOPE_END b68n_and_remove_caches
#else
extern void b68_and_create_caches(void);
extern void b68_and_remove_caches(void);
#define B68_CACHE_SCOPE_BEGIN b68_and_create_caches
#define B68_CACHE_SCOPE_END b68_and_remove_caches
#endif
#ifdef B68_NOALLOC
extern const struct robdd_backend backend_68_noalloc;
void backend_68_noalloc_cache_profile_reset(void) {
  and_cache_profile68 = (struct and_cache_profile){0};
  and_function_profile_enabled68 = 1;
}
void backend_68_noalloc_cache_profile_snapshot(uint64_t *out) {
  out[0] = and_cache_profile68.create_calls;
  out[1] = and_cache_profile68.create_nanoseconds;
  out[2] = and_cache_profile68.remove_calls;
  out[3] = and_cache_profile68.remove_nanoseconds;
  out[4] = and_cache_profile68.create_in_remove_calls;
  out[5] = and_cache_profile68.create_in_remove_nanoseconds;
  out[6] = and_cache_profile68.remove_in_remove_calls;
  out[7] = and_cache_profile68.remove_in_remove_nanoseconds;
  out[8] = and_cache_profile68.and_calls;
  out[9] = and_cache_profile68.and_inclusive_nanoseconds;
  out[10] = and_cache_profile68.and_exclusive_nanoseconds;
  out[11] = and_cache_profile68.find_calls;
  out[12] = and_cache_profile68.find_nanoseconds;
  out[13] = and_cache_profile68.find_probes;
  out[14] = and_cache_profile68.find_max_probes;
  out[15] = and_cache_profile68.find_misses;
}
#else
extern const struct robdd_backend backend_68;
void backend_68_cache_profile_reset(void) {
  and_cache_profile68 = (struct and_cache_profile){0};
  and_function_profile_enabled68 = 1;
}
void backend_68_cache_profile_snapshot(uint64_t *out) {
  out[0] = and_cache_profile68.create_calls;
  out[1] = and_cache_profile68.create_nanoseconds;
  out[2] = and_cache_profile68.remove_calls;
  out[3] = and_cache_profile68.remove_nanoseconds;
  out[4] = and_cache_profile68.create_in_remove_calls;
  out[5] = and_cache_profile68.create_in_remove_nanoseconds;
  out[6] = and_cache_profile68.remove_in_remove_calls;
  out[7] = and_cache_profile68.remove_in_remove_nanoseconds;
  out[8] = and_cache_profile68.and_calls;
  out[9] = and_cache_profile68.and_inclusive_nanoseconds;
  out[10] = and_cache_profile68.and_exclusive_nanoseconds;
  out[11] = and_cache_profile68.find_calls;
  out[12] = and_cache_profile68.find_nanoseconds;
  out[13] = and_cache_profile68.find_probes;
  out[14] = and_cache_profile68.find_max_probes;
  out[15] = and_cache_profile68.find_misses;
}
#endif

static void *constant(int x) {
  robdd *r = malloc(sizeof *r); if (r) *r = b68_robdd_of_table(x ? UINT64_MAX : 0); return r;
}
static void *node(int v, const void *t, const void *f) {
  if (v < 0 || v > UINT8_MAX) return NULL;
  robdd *r = malloc(sizeof *r); if (r) *r = b68_make(v, *(const robdd *)t, *(const robdd *)f); return r;
}
static int top(const void *p) {
  const robdd *r = p;
  return r->i == table ? table_top(r->r.table) : robdd_var(r->r.binary);
}
static int children(const void *p, void **t, void **f) {
  const robdd *r = p;
  robdd *a = malloc(sizeof *a), *b = malloc(sizeof *b);
  if (!a || !b) { free(a); free(b); *t = *f = NULL; return 0; }
  if (r->i == table) {
    int v = table_top(r->r.table);
    *a = b68_robdd_of_table(table_branch(r->r.table, v, 1));
    *b = b68_robdd_of_table(table_branch(r->r.table, v, 0));
  } else {
    *a = r->r.binary->b68_true; *b = r->r.binary->b68_false;
    if (r->b68_not) { *a = b68_not(*a); *b = b68_not(*b); }
    b68_retain(*a); b68_retain(*b);
  }
  *t = a; *f = b; return 1;
}
static void destroy(void *p) { if (p) { b68_release(*(robdd *)p); free(p); } }
static struct robdd_key key(const void *p) {
  const robdd *r = p;
  struct robdd_key k = { r->i == table ? 0 : 1, 0, 0, 0 };
  if (r->i == table) k.bits = r->r.table;
  else { k.pointer = (uintptr_t)r->r.binary; k.negated = !!r->b68_not; }
  return k;
}
static void init_terminals(void) {
  b68_true = b68_robdd_of_table(UINT64_MAX);
  b68_false = b68_robdd_of_table(0);
}
static void *negate(const void *a) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b68_not(*(const robdd *)a); b68_retain(*r); }
  return r;
}
static void *conjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b68_and(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *disjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b68_or(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *multi_conjunction(const void *const *values, size_t n) {
  robdd *args;
  robdd result;
  size_t i;
  if (!n || n > (size_t)INT_MAX || n > SIZE_MAX / sizeof(*args)) return NULL;
  args = malloc(n * sizeof(*args));
  if (!args) return NULL;
  for (i = 0; i < n; ++i) args[i] = *(const robdd *)values[i];
  init_terminals();
  result = b68_multi_and(args, (int)n);
  free(args);
  robdd *out = malloc(sizeof(*out));
  if (!out) { b68_release(result); return NULL; }
  *out = result;
  return out;
}

struct transform_key {
  uint64_t identity;
  int kind, negated;
};

struct key_entry {
  struct transform_key key;
  struct key_entry *next;
};

struct key_set {
  struct key_entry **buckets;
  size_t capacity, size;
};

struct memo_entry {
  struct transform_key key;
  robdd value;
  struct memo_entry *next;
};

struct transform_memo {
  struct memo_entry **buckets;
  size_t capacity, size;
};

struct transform_context {
  int remove_mode;
  const int *remove_indices;
  size_t remove_count;
  const int *from_indices;
  const int *to_indices;
  size_t rename_count;
  struct key_set seen;
  struct transform_memo memo;
  int *support;
  size_t support_count, support_capacity;
  int failed;
};

static struct transform_key transform_key_of(robdd value) {
  struct transform_key key;
  key.kind = value.i == table ? 0 : 1;
  key.negated = value.i == table ? 0 : !!value.b68_not;
  key.identity = value.i == table ? value.r.table : (uint64_t)value.r.binary->uid;
  return key;
}

static uint64_t transform_hash(struct transform_key key) {
  uint64_t x = key.identity ^ ((uint64_t)(unsigned)key.kind << 61) ^
               ((uint64_t)(unsigned)key.negated << 60);
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static int transform_key_equal(struct transform_key a, struct transform_key b) {
  return a.kind == b.kind && a.negated == b.negated && a.identity == b.identity;
}

static int resize_key_set(struct key_set *set) {
  size_t old_capacity = set->capacity, new_capacity = old_capacity ? old_capacity * 2 : 1024;
  struct key_entry **buckets;
  size_t i;
  if (new_capacity < old_capacity || new_capacity > SIZE_MAX / sizeof(*buckets)) return 0;
  buckets = calloc(new_capacity, sizeof(*buckets));
  if (!buckets) return 0;
  for (i = 0; i < old_capacity; ++i) {
    struct key_entry *entry = set->buckets[i];
    while (entry) {
      struct key_entry *next = entry->next;
      size_t bucket = (size_t)transform_hash(entry->key) & (new_capacity - 1);
      entry->next = buckets[bucket];
      buckets[bucket] = entry;
      entry = next;
    }
  }
  free(set->buckets);
  set->buckets = buckets;
  set->capacity = new_capacity;
  return 1;
}

/* -1 allocation failure, 0 already present, 1 inserted. */
static int key_set_insert(struct key_set *set, struct transform_key key) {
  size_t bucket;
  struct key_entry *entry;
  if (!set->capacity || set->size >= set->capacity - set->capacity / 4)
    if (!resize_key_set(set)) return -1;
  bucket = (size_t)transform_hash(key) & (set->capacity - 1);
  for (entry = set->buckets[bucket]; entry; entry = entry->next)
    if (transform_key_equal(entry->key, key)) return 0;
  entry = malloc(sizeof(*entry));
  if (!entry) return -1;
  entry->key = key;
  entry->next = set->buckets[bucket];
  set->buckets[bucket] = entry;
  ++set->size;
  return 1;
}

static int resize_transform_memo(struct transform_memo *memo) {
  size_t old_capacity = memo->capacity, new_capacity = old_capacity ? old_capacity * 2 : 1024;
  struct memo_entry **buckets;
  size_t i;
  if (new_capacity < old_capacity || new_capacity > SIZE_MAX / sizeof(*buckets)) return 0;
  buckets = calloc(new_capacity, sizeof(*buckets));
  if (!buckets) return 0;
  for (i = 0; i < old_capacity; ++i) {
    struct memo_entry *entry = memo->buckets[i];
    while (entry) {
      struct memo_entry *next = entry->next;
      size_t bucket = (size_t)transform_hash(entry->key) & (new_capacity - 1);
      entry->next = buckets[bucket];
      buckets[bucket] = entry;
      entry = next;
    }
  }
  free(memo->buckets);
  memo->buckets = buckets;
  memo->capacity = new_capacity;
  return 1;
}

static struct memo_entry *memo_find(struct transform_memo *memo, struct transform_key key) {
  size_t bucket;
  struct memo_entry *entry;
  if (!memo->capacity) return NULL;
  bucket = (size_t)transform_hash(key) & (memo->capacity - 1);
  for (entry = memo->buckets[bucket]; entry; entry = entry->next)
    if (transform_key_equal(entry->key, key)) return entry;
  return NULL;
}

static int memo_insert(struct transform_memo *memo, struct transform_key key, robdd value) {
  size_t bucket;
  struct memo_entry *entry;
  if (!memo->capacity || memo->size >= memo->capacity - memo->capacity / 4)
    if (!resize_transform_memo(memo)) return 0;
  bucket = (size_t)transform_hash(key) & (memo->capacity - 1);
  entry = malloc(sizeof(*entry));
  if (!entry) return 0;
  entry->key = key;
  entry->value = value;
  b68_retain(value);
  entry->next = memo->buckets[bucket];
  memo->buckets[bucket] = entry;
  ++memo->size;
  return 1;
}

static int contains_index(const int *indices, size_t count, int value) {
  size_t lo = 0, hi = count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (indices[mid] < value) lo = mid + 1;
    else hi = mid;
  }
  return lo < count && indices[lo] == value;
}

static int mapped_index(const struct transform_context *ctx, int value) {
  size_t lo = 0, hi = ctx->rename_count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (ctx->from_indices[mid] < value) lo = mid + 1;
    else hi = mid;
  }
  return lo < ctx->rename_count && ctx->from_indices[lo] == value
      ? ctx->to_indices[lo] : value;
}

static int support_add(struct transform_context *ctx, int var) {
  size_t i;
  int *support;
  for (i = 0; i < ctx->support_count; ++i)
    if (ctx->support[i] == var) return 1;
  if (ctx->support_count == ctx->support_capacity) {
    size_t capacity = ctx->support_capacity ? ctx->support_capacity * 2 : 32;
    if (capacity < ctx->support_capacity || capacity > SIZE_MAX / sizeof(*support)) return 0;
    support = realloc(ctx->support, capacity * sizeof(*support));
    if (!support) return 0;
    ctx->support = support;
    ctx->support_capacity = capacity;
  }
  ctx->support[ctx->support_count++] = var;
  return 1;
}

static void logical_children(robdd value, robdd *yes, robdd *no) {
  if (value.i == table) {
    int var = table_top(value.r.table);
    *yes = b68_robdd_of_table(table_branch(value.r.table, var, 1));
    *no = b68_robdd_of_table(table_branch(value.r.table, var, 0));
  } else {
    *yes = value.r.binary->b68_true;
    *no = value.r.binary->b68_false;
    if (value.b68_not) {
      *yes = b68_not(*yes);
      *no = b68_not(*no);
    }
  }
}

static int collect_support(struct transform_context *ctx, robdd value) {
  int var, inserted;
  robdd yes, no;
  struct transform_key key;
  if (value.i == table) var = table_top(value.r.table);
  else var = robdd_var(value.r.binary);
  if (var < 0) return 1;
  key = transform_key_of(value);
  inserted = key_set_insert(&ctx->seen, key);
  if (inserted < 0 || !support_add(ctx, var)) return 0;
  if (!inserted) return 1;
  logical_children(value, &yes, &no);
  return collect_support(ctx, yes) && collect_support(ctx, no);
}

static int compare_ints(const void *a, const void *b) {
  int x = *(const int *)a, y = *(const int *)b;
  return (x > y) - (x < y);
}

static int rename_order_valid(const struct transform_context *ctx) {
  size_t i;
  int previous = -1;
  qsort(ctx->support, ctx->support_count, sizeof(*ctx->support), compare_ints);
  for (i = 0; i < ctx->support_count; ++i) {
    int renamed = mapped_index(ctx, ctx->support[i]);
    if (renamed < 0 || (i && renamed <= previous)) return 0;
    previous = renamed;
  }
  return 1;
}

static robdd transform_node(struct transform_context *ctx, robdd value) {
  struct transform_key key;
  struct memo_entry *cached;
  int var;
  robdd yes, no, out;
  if (ctx->failed) return (robdd){0};
  if (value.i == table) var = table_top(value.r.table);
  else var = robdd_var(value.r.binary);
  if (var < 0) {
    b68_retain(value);
    return value;
  }
  key = transform_key_of(value);
  cached = memo_find(&ctx->memo, key);
  if (cached) {
    b68_retain(cached->value);
    return cached->value;
  }
  logical_children(value, &yes, &no);
  yes = transform_node(ctx, yes);
  if (ctx->failed) return (robdd){0};
  no = transform_node(ctx, no);
  if (ctx->failed) { b68_release(yes); return (robdd){0}; }
  if (ctx->remove_mode && contains_index(ctx->remove_indices, ctx->remove_count, var)) {
    int previous_context = and_cache_context_remove68;
    and_cache_context_remove68 = 1;
    out = b68_or(yes, no);
    and_cache_context_remove68 = previous_context;
  } else
    out = b68_make(ctx->remove_mode ? var : mapped_index(ctx, var), yes, no);
  b68_release(yes);
  b68_release(no);
  if (!memo_insert(&ctx->memo, key, out)) {
    b68_release(out);
    ctx->failed = 1;
    return (robdd){0};
  }
  return out;
}

static void transform_context_clear(struct transform_context *ctx) {
  size_t i;
  for (i = 0; i < ctx->seen.capacity; ++i) {
    struct key_entry *entry = ctx->seen.buckets[i];
    while (entry) { struct key_entry *next = entry->next; free(entry); entry = next; }
  }
  for (i = 0; i < ctx->memo.capacity; ++i) {
    struct memo_entry *entry = ctx->memo.buckets[i];
    while (entry) {
      struct memo_entry *next = entry->next;
      b68_release(entry->value);
      free(entry);
      entry = next;
    }
  }
  free(ctx->seen.buckets);
  free(ctx->memo.buckets);
}

static void *remove_variables_native(const void *root, const int *indices, size_t count) {
  struct transform_context ctx = {0};
  robdd result;
  robdd *boxed;
  int previous_context = and_cache_context_remove68;
  and_cache_context_remove68 = 1;
  B68_CACHE_SCOPE_BEGIN();
  ctx.remove_mode = 1;
  ctx.remove_indices = indices;
  ctx.remove_count = count;
  init_terminals();
  result = transform_node(&ctx, *(const robdd *)root);
  transform_context_clear(&ctx);
  if (ctx.failed) {
    B68_CACHE_SCOPE_END();
    and_cache_context_remove68 = previous_context;
    return NULL;
  }
  boxed = malloc(sizeof(*boxed));
  if (!boxed) {
    b68_release(result);
    B68_CACHE_SCOPE_END();
    and_cache_context_remove68 = previous_context;
    return NULL;
  }
  *boxed = result;
  B68_CACHE_SCOPE_END();
  and_cache_context_remove68 = previous_context;
  return boxed;
}

static int rename_variables_native(const void *root, const int *from, const int *to,
                                   size_t count, void **out, int **support,
                                   size_t *support_count) {
  struct transform_context ctx = {0};
  robdd result;
  robdd *boxed;
  size_t i;
  ctx.from_indices = from;
  ctx.to_indices = to;
  ctx.rename_count = count;
  for (i = 0; i < count; ++i)
    if (to[i] < 0 || to[i] > UINT8_MAX) return 2;
  for (i = 1; i < count; ++i)
    if (from[i - 1] >= from[i]) return 2;
  init_terminals();
  if (!collect_support(&ctx, *(const robdd *)root)) {
    transform_context_clear(&ctx);
    free(ctx.support);
    return 1;
  }
  if (!rename_order_valid(&ctx)) {
    transform_context_clear(&ctx);
    free(ctx.support);
    return 2;
  }
  result = transform_node(&ctx, *(const robdd *)root);
  if (ctx.failed) {
    transform_context_clear(&ctx);
    free(ctx.support);
    return 1;
  }
  boxed = malloc(sizeof(*boxed));
  if (!boxed) {
    b68_release(result);
    transform_context_clear(&ctx);
    free(ctx.support);
    return 1;
  }
  *boxed = result;
  *out = boxed;
  *support = ctx.support;
  *support_count = ctx.support_count;
  ctx.support = NULL;
  transform_context_clear(&ctx);
  return 0;
}

#ifdef B68_NOALLOC
const struct robdd_backend backend_68_noalloc = {
#else
const struct robdd_backend backend_68 = {
#endif
  constant, node, top, children, destroy, key, negate, conjunction,
  disjunction, multi_conjunction, remove_variables_native, rename_variables_native
};
