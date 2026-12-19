static _Thread_local int and_cache_context_remove68;
static void *mt_local_calloc(size_t n, size_t size) {
  if (size && n > SIZE_MAX / size)
    return NULL;
  return mt_alloc(n * size);
}
static void *mt_local_realloc(void *p, size_t bytes) {
  void *out = mt_alloc_uninitialized(bytes);
  if (!out)
    return NULL;
  if (p) {
    size_t old = ((union mt_header *)p - 1)->bytes - sizeof(union mt_header);
    memcpy(out, p, old < bytes ? old : bytes);
    mt_free(p);
  }
  return out;
}
struct transform_key {
  uint64_t identity;
  int kind, negated;
};

static uint64_t transform_hash(struct transform_key key) {
  uint64_t x =
      key.identity ^ ((uint64_t)(unsigned)key.kind << 61) ^ ((uint64_t)(unsigned)key.negated << 60);
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static int transform_key_equal(struct transform_key a, struct transform_key b) {
  return a.kind == b.kind && a.negated == b.negated && a.identity == b.identity;
}

#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(n) mt_alloc_uninitialized(n)
#define kcalloc(n, s) mt_local_calloc((n), (s))
#define krealloc(p, n) mt_local_realloc((p), (n))
#define kfree(p) mt_free(p)
KHASH_INIT(seen68, struct transform_key, char, 0, transform_hash, transform_key_equal)
KHASH_INIT(memo68, struct transform_key, robdd, 1, transform_hash, transform_key_equal)
#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(n) malloc(n)
#define kcalloc(n, s) calloc((n), (s))
#define krealloc(p, n) realloc((p), (n))
#define kfree(p) free(p)
struct key_set {
  khash_t(seen68) * h;
  int failed;
};
struct transform_memo {
  khash_t(memo68) * h;
  int failed;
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
  key.negated = value.i == table ? 0 : !!value.not ;
  key.identity = value.i == table ? value.r.table : (uint64_t)value.r.binary->uid;
  return key;
}

/* -1 allocation failure, 0 already present, 1 inserted. */
static int key_set_insert(struct key_set *set, struct transform_key key) {
  if (set->failed)
    return -1;
  if (!set->h)
    set->h = kh_init(seen68);
  if (!set->h) {
    set->failed = 1;
    return -1;
  }
  int added;
  kh_put(seen68, set->h, key, &added);
  if (added < 0) {
    set->failed = 1;
    return -1;
  }
  return added != 0;
}
static int memo_find(struct transform_memo *memo, struct transform_key key, robdd *out) {
  if (!memo->h)
    return 0;
  khiter_t k = kh_get(memo68, memo->h, key);
  if (k == kh_end(memo->h))
    return 0;
  *out = kh_value(memo->h, k);
  return 1;
}
static int memo_insert(struct transform_memo *memo, struct transform_key key, robdd value) {
  if (memo->failed)
    return 0;
  if (!memo->h)
    memo->h = kh_init(memo68);
  if (!memo->h) {
    memo->failed = 1;
    return 0;
  }
  int added;
  khiter_t k = kh_put(memo68, memo->h, key, &added);
  if (added < 0) {
    memo->failed = 1;
    return 0;
  }
  if (added > 0) {
    kh_value(memo->h, k) = value;
    retain(value);
  }
  return 1;
}

static int contains_index(const int *indices, size_t count, int value) {
  size_t lo = 0, hi = count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (indices[mid] < value)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo < count && indices[lo] == value;
}

static int mapped_index(const struct transform_context *ctx, int value) {
  size_t lo = 0, hi = ctx->rename_count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (ctx->from_indices[mid] < value)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo < ctx->rename_count && ctx->from_indices[lo] == value ? ctx->to_indices[lo] : value;
}

static int support_add(struct transform_context *ctx, int var) {
  size_t i;
  int *support;
  for (i = 0; i < ctx->support_count; ++i)
    if (ctx->support[i] == var)
      return 1;
  if (ctx->support_count == ctx->support_capacity) {
    size_t capacity = ctx->support_capacity ? ctx->support_capacity * 2 : 32;
    if (capacity < ctx->support_capacity || capacity > SIZE_MAX / sizeof(*support))
      return 0;
    support = mt_local_realloc(ctx->support, capacity * sizeof(*support));
    if (!support)
      return 0;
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
    *yes = robdd_high(value.r.binary);
    *no = robdd_low(value.r.binary);
    if (value.not ) {
      *yes = not(*yes);
      *no = not(*no);
    }
  }
}

static int collect_support(struct transform_context *ctx, robdd value) {
  mt_safe();
  int var, inserted;
  robdd yes, no;
  struct transform_key key;
  if (value.i == table)
    var = table_top(value.r.table);
  else
    var = robdd_var(value.r.binary);
  if (var < 0)
    return 1;
  key = transform_key_of(value);
  inserted = key_set_insert(&ctx->seen, key);
  /* A failed resize already tried cache recovery. Stop instead of retrying
     the same allocation at every node or revisiting a shared DAG uncached. */
  if (inserted < 0) {
    ctx->failed = 1;
    return 0;
  }
  if (!support_add(ctx, var))
    return 0;
  if (!inserted)
    return 1;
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
  if (ctx->support_count > 1)
    qsort(ctx->support, ctx->support_count, sizeof(*ctx->support), compare_ints);
  for (i = 0; i < ctx->support_count; ++i) {
    int renamed = mapped_index(ctx, ctx->support[i]);
    if (renamed < 0 || (i && renamed <= previous))
      return 0;
    previous = renamed;
  }
  return 1;
}

static robdd transform_node(struct transform_context *ctx, robdd value) {
  struct transform_key key;
  robdd cached;
  int var;
  robdd yes, no, out;
  mt_safe();
  if (ctx->failed)
    return robdd_of_table(0);
  if (value.i == table)
    var = table_top(value.r.table);
  else
    var = robdd_var(value.r.binary);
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
  mt_safe();
  if (ctx->failed)
    return robdd_of_table(0);
  no = transform_node(ctx, no);
  if (ctx->failed) {
    release(yes);
    return robdd_of_table(0);
  }
  if (ctx->remove_mode && contains_index(ctx->remove_indices, ctx->remove_count, var)) {
    int previous_context = and_cache_context_remove68;
    and_cache_context_remove68 = 1;
    out = or (yes, no);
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
  if (!memo_insert(&ctx->memo, key, out)) {
    release(out);
    ctx->failed = 1;
    return robdd_of_table(0);
  }
  return out;
}

static void transform_context_clear(struct transform_context *ctx) {
  kh_destroy(seen68, ctx->seen.h);
  if (ctx->memo.h) {
    for (khiter_t k = kh_begin(ctx->memo.h); k != kh_end(ctx->memo.h); ++k)
      if (kh_exist(ctx->memo.h, k))
        release(kh_value(ctx->memo.h, k));
    kh_destroy(memo68, ctx->memo.h);
  }
}

static void *mt_remove_impl(const void *root, const int *indices, size_t count) {
  atomic_store(&mt_current_context->failed, 0);
  struct transform_context ctx = {0};
  robdd result;
  robdd *boxed;
  int previous_context = and_cache_context_remove68;
  and_cache_context_remove68 = 1;
  and_create_caches();
  ctx.remove_mode = 1;
  ctx.remove_indices = indices;
  ctx.remove_count = count;
  /* C68 terminals are immutable after initialization. */
  result = transform_node(&ctx, *(const robdd *)root);
  transform_context_clear(&ctx);
  if (ctx.failed || allocation_failed68) {
    and_remove_caches();
    and_cache_context_remove68 = previous_context;
    return NULL;
  }
  boxed = mt_alloc(sizeof(*boxed));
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

/* Sequential reference for the native regression probe. The public backend
   dispatches to the shared-memo parallel implementation below. */
static int mt_rename_sequential_impl(const void *root, const int *from, const int *to, size_t count,
                                     void **out, int **support, size_t *support_count) {
  atomic_store(&mt_current_context->failed, 0);
  struct transform_context ctx = {0};
  robdd result;
  robdd *boxed;
  size_t i;
  ctx.from_indices = from;
  ctx.to_indices = to;
  ctx.rename_count = count;
  for (i = 0; i < count; ++i)
    if (to[i] < 0 || to[i] > UINT8_MAX)
      return 2;
  for (i = 1; i < count; ++i)
    if (from[i - 1] >= from[i])
      return 2;
  /* C68 terminals are immutable after initialization. */
  if (!collect_support(&ctx, *(const robdd *)root)) {
    transform_context_clear(&ctx);
    mt_free(ctx.support);
    return 1;
  }
  /* The support is complete. Its visited set is not needed by the transform
     memo, and keeping both tables alive needlessly increases the peak. */
  kh_destroy(seen68, ctx.seen.h);
  ctx.seen.h = NULL;
  if (!rename_order_valid(&ctx)) {
    transform_context_clear(&ctx);
    mt_free(ctx.support);
    return 2;
  }
  result = transform_node(&ctx, *(const robdd *)root);
  if (ctx.failed || allocation_failed68) {
    transform_context_clear(&ctx);
    mt_free(ctx.support);
    return 1;
  }
  boxed = mt_alloc(sizeof(*boxed));
  if (!boxed) {
    release(result);
    transform_context_clear(&ctx);
    mt_free(ctx.support);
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
