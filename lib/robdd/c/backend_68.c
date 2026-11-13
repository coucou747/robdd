#include "backend.h"
/* Les deux variantes compilent la même implémentation avec un allocateur différent. */
#ifdef B68_NOALLOC
#define NOMALLOC
#endif
#include "robdd_68.c"
#include <limits.h>
#include <stdint.h>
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

#ifdef B68_NOALLOC
#define CACHE_CONFIG68 backend_68_noalloc_cache_config
#define CACHE_STATS68 backend_68_noalloc_cache_stats
#define CACHE_CLEAR68 backend_68_noalloc_cache_clear
#else
#define CACHE_CONFIG68 backend_68_cache_config
#define CACHE_STATS68 backend_68_cache_stats
#define CACHE_CLEAR68 backend_68_cache_clear
#endif
int CACHE_CONFIG68(void) {
  return memory_configure68();
}
void CACHE_CLEAR68(void) { assert(created_and_cache == 0); and_clear68(); result_cache_clear68(&and_exists_cache68); result_cache_clear68(&polarity_flip_cache68); }
static void result_cache_stats68(const struct result_cache68 *c, uint64_t *out) {
  out[0] = c->new_generation ? kh_size(c->new_generation) : 0;
  out[1] = c->old_generation ? kh_size(c->old_generation) : 0;
  out[2] = c->hits_new; out[3] = c->hits_old; out[4] = c->misses;
  out[5] = c->promotions; out[6] = c->rotations; out[7] = live_nodes68;
}
void CACHE_STATS68(uint64_t *out) { result_cache_stats68(&and_cache68, out); }
#ifdef B68_NOALLOC
void backend_68_noalloc_and_exists_cache_stats(uint64_t *out)
#else
void backend_68_and_exists_cache_stats(uint64_t *out)
#endif
{
  result_cache_stats68(&and_exists_cache68, out);
  out[8] = and_exists_vars_changes68;
}

static void *constant(int x) {
  robdd *r = malloc(sizeof *r); if (r) *r = robdd_of_table(x ? UINT64_MAX : 0); return r;
}
static void *node(int v, const void *t, const void *f) {
  allocation_failed68 = 0;
  if (v < 0 || v > UINT8_MAX) return NULL;
  robdd *r = malloc(sizeof *r); if (r) {
    *r = make(v, *(const robdd *)t, *(const robdd *)f);
    if (allocation_failed68) { release(*r); free(r); return NULL; }
  } return r;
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
    *a = robdd_of_table(table_branch(r->r.table, v, 1));
    *b = robdd_of_table(table_branch(r->r.table, v, 0));
  } else {
    *a = r->r.binary->true; *b = r->r.binary->false;
    if (r->not) { *a = not(*a); *b = not(*b); }
    retain(*a); retain(*b);
  }
  *t = a; *f = b; return 1;
}
static void destroy(void *p) { if (p) { release(*(robdd *)p); free(p); } }
static int equal(const void *a, const void *b) { return robdd_eq(*(const robdd *)a, *(const robdd *)b); }
static struct robdd_key key(const void *p) {
  const robdd *r = p;
  struct robdd_key k = { r->i == table ? 0 : 1, 0, 0, 0 };
  if (r->i == table) k.bits = r->r.table;
  else { k.pointer = (uintptr_t)r->r.binary; k.negated = !!r->not; }
  return k;
}
static void init_terminals(void) {
  true = robdd_of_table(UINT64_MAX);
  false = robdd_of_table(0);
}
static void *negate(const void *a) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = not(*(const robdd *)a); retain(*r); }
  return r;
}
static void *conjunction(const void *a, const void *b) {
  allocation_failed68 = 0;
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = and(*(const robdd *)a, *(const robdd *)b);
    if (allocation_failed68) { release(*r); free(r); return NULL; } }
  return r;
}
static void *disjunction(const void *a, const void *b) {
  allocation_failed68 = 0;
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = or(*(const robdd *)a, *(const robdd *)b);
    if (allocation_failed68) { release(*r); free(r); return NULL; } }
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
  allocation_failed68 = 0;
  result = multi_and(args, (int)n);
  free(args);
  if (allocation_failed68) { release(result); return NULL; }
  robdd *out = malloc(sizeof(*out));
  if (!out) { release(result); return NULL; }
  *out = result;
  return out;
}

struct transform_key {
  uint64_t identity;
  int kind, negated;
};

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

KHASH_INIT(seen68, struct transform_key, char, 0, transform_hash, transform_key_equal)
KHASH_INIT(memo68, struct transform_key, robdd, 1, transform_hash, transform_key_equal)
struct key_set { khash_t(seen68) *h; };
struct transform_memo { khash_t(memo68) *h; };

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
  key.negated = value.i == table ? 0 : !!value.not;
  key.identity = value.i == table ? value.r.table : (uint64_t)value.r.binary->uid;
  return key;
}

/* -1 allocation failure, 0 already present, 1 inserted. */
static int key_set_insert(struct key_set *set, struct transform_key key) {
  if (!set->h) set->h = kh_init(seen68);
  if (!set->h) return -1;
  int added;
  kh_put(seen68, set->h, key, &added);
  return added < 0 ? -1 : added != 0;
}
static int memo_find(struct transform_memo *memo, struct transform_key key, robdd *out) {
  if (!memo->h) return 0;
  khiter_t k = kh_get(memo68, memo->h, key);
  if (k == kh_end(memo->h)) return 0;
  *out = kh_value(memo->h, k);
  return 1;
}
static void memo_insert(struct transform_memo *memo, struct transform_key key, robdd value) {
  if (!memo->h) memo->h = kh_init(memo68);
  if (!memo->h) return;
  int added;
  khiter_t k = kh_put(memo68, memo->h, key, &added);
  if (added > 0) { kh_value(memo->h, k) = value; retain(value); }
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
    *yes = robdd_of_table(table_branch(value.r.table, var, 1));
    *no = robdd_of_table(table_branch(value.r.table, var, 0));
  } else {
    *yes = value.r.binary->true;
    *no = value.r.binary->false;
    if (value.not) {
      *yes = not(*yes);
      *no = not(*no);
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
  /* The visited set is optional: on allocation failure, visit again. */
  if (!support_add(ctx, var)) return 0;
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
  robdd cached;
  int var;
  robdd yes, no, out;
  if (ctx->failed) return robdd_of_table(0);
  if (value.i == table) var = table_top(value.r.table);
  else var = robdd_var(value.r.binary);
  if (var < 0) {
    retain(value);
    return value;
  }
  key = transform_key_of(value);
  if (memo_find(&ctx->memo, key, &cached)) {
    retain(cached);
    return cached;
  }
  logical_children(value, &yes, &no);
  yes = transform_node(ctx, yes);
  if (ctx->failed) return robdd_of_table(0);
  no = transform_node(ctx, no);
  if (ctx->failed) { release(yes); return robdd_of_table(0); }
  if (ctx->remove_mode && contains_index(ctx->remove_indices, ctx->remove_count, var)) {
    int previous_context = and_cache_context_remove68;
    and_cache_context_remove68 = 1;
    out = or(yes, no);
    and_cache_context_remove68 = previous_context;
  } else
    out = make(ctx->remove_mode ? var : mapped_index(ctx, var), yes, no);
  release(yes);
  release(no);
  if (allocation_failed68) {
    release(out);
    ctx->failed = 1;
    return robdd_of_table(0);
  }
  memo_insert(&ctx->memo, key, out);
  return out;
}

static void transform_context_clear(struct transform_context *ctx) {
  kh_destroy(seen68, ctx->seen.h);
  if (ctx->memo.h) {
    for (khiter_t k = kh_begin(ctx->memo.h); k != kh_end(ctx->memo.h); ++k)
      if (kh_exist(ctx->memo.h, k)) release(kh_value(ctx->memo.h, k));
    kh_destroy(memo68, ctx->memo.h);
  }
}

static void *remove_variables_native(const void *root, const int *indices, size_t count) {
  allocation_failed68 = 0;
  struct transform_context ctx = {0};
  robdd result;
  robdd *boxed;
  int previous_context = and_cache_context_remove68;
  and_cache_context_remove68 = 1;
  and_create_caches();
  ctx.remove_mode = 1;
  ctx.remove_indices = indices;
  ctx.remove_count = count;
  init_terminals();
  result = transform_node(&ctx, *(const robdd *)root);
  transform_context_clear(&ctx);
  if (ctx.failed || allocation_failed68) {
    and_remove_caches();
    and_cache_context_remove68 = previous_context;
    return NULL;
  }
  boxed = malloc(sizeof(*boxed));
  if (!boxed) {
    release(result);
    and_remove_caches();
    and_cache_context_remove68 = previous_context;
    return NULL;
  }
  *boxed = result;
  and_remove_caches();
  and_cache_context_remove68 = previous_context;
  return boxed;
}

static int rename_variables_native(const void *root, const int *from, const int *to,
                                   size_t count, void **out, int **support,
                                   size_t *support_count) {
  allocation_failed68 = 0;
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
  if (ctx.failed || allocation_failed68) {
    transform_context_clear(&ctx);
    free(ctx.support);
    return 1;
  }
  boxed = malloc(sizeof(*boxed));
  if (!boxed) {
    release(result);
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

static void *and_exists_native(const void *a, const void *b, const int *vars, size_t count) {
  robdd *out = malloc(sizeof(*out));
  if (!out) return NULL;
  allocation_failed68 = 0;
  init_terminals();
  setcachevars_andexists(vars, count);
  *out = and_exists(*(const robdd *)a, *(const robdd *)b);
  if (allocation_failed68) { release(*out); free(out); return NULL; }
  return out;
}

static void *polarity_flip_native(const void *root, const int *vars, size_t count) {
  robdd *out = malloc(sizeof(*out));
  if (!out) return NULL;
  allocation_failed68 = 0;
  setcachevars_polarity_flip68(vars, count);
  *out = polarity_flip_rec68(*(const robdd *)root);
  if (allocation_failed68) { release(*out); free(out); return NULL; }
  return out;
}

static enum robdd_count_status count_native(const void *root, const int *vars,
                                            size_t nvars, uintptr_t *out) {
  uint64_t count;
  if (!count_positions_domain68(*(const robdd *)root, vars, nvars, &count))
    return COUNT_MISSING_VARIABLE;
  *out = (uintptr_t)count;
  return COUNT_OK;
}

#ifdef B68_NOALLOC
const struct robdd_backend backend_68_noalloc = {
#else
const struct robdd_backend backend_68 = {
#endif
  constant, node, top, children, destroy, key, equal, negate, conjunction,
  disjunction, multi_conjunction, remove_variables_native, rename_variables_native, count_native, and_exists_native, polarity_flip_native
};
