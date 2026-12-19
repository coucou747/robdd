#define allocation_failed68 atomic_load(&mt_current_context->failed)
static inline robdd make(int var, robdd t, robdd f) {
  mt_metric_add(MT_MAKE_CALLS, 1);
  /* Table construction and reduction are bounded, allocation-free paths.
     Nontrivial binary interning polls inside mt_intern's retry loop. */
  if (var < 6) {
    assert(t.i == table && f.i == table);
    int n = 1 << var;
    uint64_t masque = ((1L << n) - 1);
    uint64_t i_t = t.r.table & masque;
    uint64_t i_f = f.r.table & masque;
    uint64_t i = (i_t << n) | i_f;
    while (n < 32) {
      n = n << 1;
      i = (i << n) | i;
    }
    return robdd_of_table(i);
  } else {
    assert(f.i == table || robdd_var(f.r.binary) < var);
    assert(t.i == table || robdd_var(t.r.binary) < var);

    if (robdd_eq(t, f)) {
      retain(t);
      return t;
    }

    int not_;
    if ((f.i == binary && f.not ) || (f.i == table && f.r.table & 1)) {
      f = not(f);
      t = not(t);
      not_ = 1;
    } else {
      not_ = 0;
    }

    if (allocation_failed68)
      return robdd_of_table(0);
    return mt_intern(var, t, f, not_, mt_current_context);
  }
}
static mt_bdd mt_make(unsigned var, mt_bdd high, mt_bdd low, struct mt_context *ctx) {
  struct mt_context *saved = mt_current_context;
  mt_current_context = ctx;
  mt_bdd out = make(var, high, low);
  mt_current_context = saved;
  return out;
}
static void and_create_caches(void) {}
static void and_remove_caches(void) {}
static void profile_tick68(int multi, int hit) {
  (void)multi;
  (void)hit;
}
static int findInCacheAnd(robdd *out, const struct mt_key *key, uint64_t hash) {
  return mt_cache_find_hashed(key, hash, out);
}
static void and_insert68(const struct mt_key *key, uint64_t hash, robdd out) {
  mt_cache_insert_hashed(key, hash, out);
}
static mt_bdd mt_apply_iterative(mt_bdd, mt_bdd, unsigned);
static inline robdd and_(robdd, robdd);
static robdd and_exists_rec68(robdd, robdd, unsigned);
static void mt_pair(robdd ta, robdd tb, robdd fa, robdd fb, unsigned var, unsigned op, robdd *t,
                    robdd *f);
/* Count expanded cache misses, including ANDs performed by abstraction.
   All workers in an operation share the same remaining work. */
static inline int mt_binary_step(struct mt_context *ctx) {
  if (!ctx->limited)
    return 1;
  unsigned left = atomic_load_explicit(&ctx->remaining, memory_order_relaxed);
  while (left) {
    if (atomic_compare_exchange_weak_explicit(&ctx->remaining, &left, left - 1,
                                              memory_order_relaxed, memory_order_relaxed))
      return 1;
  }
  atomic_store(&ctx->failed, 1);
  return 0;
}
static inline int mt_cache_binary_pair(robdd a, robdd b) {
  if (a.i == table)
    return b.i == binary && robdd_var(b.r.binary) >= 10;
  if (b.i == table)
    return robdd_var(a.r.binary) >= 10;
  return 1;
}
static inline robdd and_body68(robdd a, robdd b) {
  mt_metric_add(MT_AND_CALLS, 1);
  if (allocation_failed68)
    return robdd_of_table(0);
  if (a.i == table && b.i == table)
    return robdd_of_table(a.r.table & b.r.table);
  if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table))
    return false;
  if (a.i == table && a.r.table == UINT64_MAX) {
    retain(b);
    return b;
  }
  if (b.i == table && b.r.table == UINT64_MAX) {
    retain(a);
    return a;
  }
  if (a.i == binary && b.i == binary && a.r.binary == b.r.binary) {
    if (a.not != b.not )
      return false;
    retain(a);
    return a;
  }
  int cached = mt_cache_binary_pair(a, b);
  struct mt_key key;
  uint64_t hash = 0;
  robdd out;
  if (cached) {
    key = mt_key_make(a, b, MT_CACHE_AND);
    hash = mt_key_hash(&key);
    if (findInCacheAnd(&out, &key, hash))
      return out;
  }
  if (!mt_binary_step(mt_current_context))
    return false;
  /* Poll before expanding a cache miss, including computations that reduce
     entirely to constants and consequently never reach mt_intern. */
  mt_safe();
  int va = a.i == table ? 5 : robdd_var(a.r.binary);
  int vb = b.i == table ? 5 : robdd_var(b.r.binary);
  int var = va > vb ? va : vb;
  robdd ta = a, fa = a, tb = b, fb = b;
  if (va == var) {
    ta = robdd_high(a.r.binary);
    fa = robdd_low(a.r.binary);
    if (a.not ) {
      ta = not(ta);
      fa = not(fa);
    }
  }
  if (vb == var) {
    tb = robdd_high(b.r.binary);
    fb = robdd_low(b.r.binary);
    if (b.not ) {
      tb = not(tb);
      fb = not(fb);
    }
  }
  robdd t, f;
  mt_pair(ta, tb, fa, fb, var, 0, &t, &f);
  out = make(var, t, f);
  release(t);
  release(f);
  if (cached)
    and_insert68(&key, hash, out);
  return out;
}

static inline robdd and_(robdd a, robdd b) {
  if (mt_current_depth >= 64)
    return mt_apply_iterative(a, b, 0);
  ++mt_current_depth;
  robdd out = and_body68(a, b);
  --mt_current_depth;
  return out;
}
static inline robdd and (robdd a, robdd b) {
  /* Une opération sur deux tables n'a pas besoin du cache récursif. */
  if (a.i == table && b.i == table)
    return robdd_of_table(table_and(a.r.table, b.r.table));
  if (a.i == table && a.r.table == 0)
    return a;
  if (b.i == table && b.r.table == 0)
    return b;
  if (a.i == table && a.r.table == UINT64_MAX) {
    retain(b);
    return b;
  }
  if (b.i == table && b.r.table == UINT64_MAX) {
    retain(a);
    return a;
  }
  and_create_caches();
  robdd out = and_(a, b);
  and_remove_caches();
  return out;
}

static robdd and_tab_(robdd *tab, int n, int *ntorelease, robdd *torelease) {
  if (n == 0)
    return true;
  if (n == 1) {
    retain(tab[0]);
    return tab[0];
  }
  if (n == 2)
    return and(tab[0], tab[1]);
  robdd a = and_tab_(tab, n / 2, ntorelease, torelease);
  robdd b = and_tab_(tab + n / 2, n - n / 2, ntorelease, torelease);
  robdd out = and(a, b);
  torelease[ntorelease[0]++] = a;
  torelease[ntorelease[0]++] = b;
  return out;
}

static robdd and_tab(robdd *tab, int n) {
  robdd *torelease;
  torelease = mt_alloc((size_t)n * sizeof(robdd) * 2);
  if (!torelease && n) {
    atomic_store(&mt_current_context->failed, 1);
    return false;
  }
  int ntorelease = 0;
  and_create_caches();
  int i, j;
  robdd tmp;
  for (i = 0; i < n; i++) {
    for (j = i + 1; j < n; j++) {
      if ((tab[i].i == table && tab[j].i == binary) ||
          (tab[i].i == binary && tab[j].i == binary &&
           robdd_var(tab[i].r.binary) < robdd_var(tab[j].r.binary))) {
        tmp = tab[i];
        tab[i] = tab[j];
        tab[j] = tmp;
      }
    }
  }

  robdd out = and_tab_(tab, n, &ntorelease, torelease);
  for (i = 0; i < ntorelease; i++) {
    release(torelease[i]);
  }
  mt_free(torelease);
  and_remove_caches();
  return out;
}

static robdd multi_and(robdd *tab, int n) {
  and_create_caches();
  robdd out = and_tab(tab, n);
  //robdd out = multi_and_(tab, n, true.r.table);
  and_remove_caches();
  return out;
}

static robdd or (robdd a, robdd b) {
  return not(and(not(a), not(b)));
}

/* Quantify table bits by ORing co-factors, then repeating the merged half. */
static inline uint64_t spread_table68(uint64_t value, uint64_t low, unsigned shift) {
  uint64_t merged = (value | (value >> shift)) & low;
  return merged | (merged << shift);
}
static inline uint64_t quantify_table68(uint64_t value, unsigned mask) {
  if (!mask || !value || value == UINT64_MAX)
    return value;
  if (mask == 63)
    return UINT64_MAX;
  if (mask & 1)
    value = spread_table68(value, UINT64_C(0x5555555555555555), 1);
  if (mask & 2)
    value = spread_table68(value, UINT64_C(0x3333333333333333), 2);
  if (mask & 4)
    value = spread_table68(value, UINT64_C(0x0f0f0f0f0f0f0f0f), 4);
  if (mask & 8)
    value = spread_table68(value, UINT64_C(0x00ff00ff00ff00ff), 8);
  if (mask & 16)
    value = spread_table68(value, UINT64_C(0x0000ffff0000ffff), 16);
  if (mask & 32)
    value = spread_table68(value, UINT64_C(0x00000000ffffffff), 32);
  return value;
}
static inline uint64_t project_table68(uint64_t value, unsigned mask, unsigned moves) {
  value = quantify_table68(value, mask & 63u);
  return mt_swap_table_pairs(value, (moves | (moves >> 1)) & 0x15u);
}
static inline uint64_t and_exists_table68(uint64_t value, struct mt_context *ctx, unsigned op) {
  return project_table68(value, (unsigned)ctx->vars[0],
                         op == MT_CACHE_EXISTS_FLIP ? (unsigned)ctx->flip[0] : 0);
}
static robdd and_exists_body68(robdd a, robdd b, unsigned op) {
  mt_metric_add(MT_AE_CALLS, 1);
  if (allocation_failed68)
    return false;
  if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table))
    return false;
  struct mt_context *ctx = mt_current_context;
  if (a.i == table && b.i == table)
    return robdd_of_table(and_exists_table68(a.r.table & b.r.table, ctx, op));
  if (a.i == binary && b.i == binary && a.r.binary == b.r.binary && a.not != b.not )
    return false;
  int va = a.i == table ? 5 : robdd_var(a.r.binary);
  int vb = b.i == table ? 5 : robdd_var(b.r.binary);
  int var = va > vb ? va : vb;
  if (ctx->minimum_selected > (unsigned)var)
    return and_(a, b);
  int cached = mt_cache_binary_pair(a, b);
  struct mt_key key;
  uint64_t hash = 0;
  robdd out;
  if (cached) {
    key = mt_key_make(a, b, op);
    hash = mt_key_hash(&key);
    if (mt_cache_find_hashed(&key, hash, &out))
      return out;
  }
  if (!mt_binary_step(mt_current_context))
    return false;
  mt_safe();
  robdd ta = a, fa = a, tb = b, fb = b;
  if (va == var) {
    ta = robdd_high(a.r.binary);
    fa = robdd_low(a.r.binary);
    if (a.not ) {
      ta = not(ta);
      fa = not(fa);
    }
  }
  if (vb == var) {
    tb = robdd_high(b.r.binary);
    fb = robdd_low(b.r.binary);
    if (b.not ) {
      tb = not(tb);
      fb = not(fb);
    }
  }
  robdd t, f;
  mt_pair(ta, tb, fa, fb, var, op, &t, &f);
  out = mt_selected(ctx, var)
            ? or (t, f)
            : make(var ^ (op == MT_CACHE_EXISTS_FLIP && mt_flip_selected(ctx, var)), t, f);
  release(t);
  release(f);
  if (cached)
    mt_cache_insert_hashed(&key, hash, out);
  return out;
}
static robdd and_exists_rec68(robdd a, robdd b, unsigned op) {
  if (mt_current_depth >= 64)
    return mt_apply_iterative(a, b, op);
  ++mt_current_depth;
  robdd out = and_exists_body68(a, b, op);
  --mt_current_depth;
  return out;
}
/* Resolve inexpensive cases before paying for a task. This is shared by the
   public entry point and recursion, including the preflight of a forked child. */
static int mt_apply_ready(mt_bdd a, mt_bdd b, unsigned *op, struct mt_context *ctx,
                          struct mt_key *key, mt_bdd *out) {
  mt_metric_add(MT_PREFLIGHT_CALLS, 1);
  if (atomic_load(&ctx->failed)) {
    *out = mt_table(0);
    return 1;
  }
  if (a.i == table && b.i == table) {
    uint64_t bits = a.r.table & b.r.table;
    if (*op)
      bits = and_exists_table68(bits, ctx, *op);
    *out = mt_table(bits);
    return 1;
  }
  if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table) ||
      (a.i == binary && b.i == binary && a.r.binary == b.r.binary && a.not != b.not )) {
    *out = mt_table(0);
    return 1;
  }
  unsigned va = a.i == binary ? robdd_var(a.r.binary) : 5,
           vb = b.i == binary ? robdd_var(b.r.binary) : 5;
  unsigned var = va > vb ? va : vb;
  if (*op && ctx->minimum_selected > (unsigned)var)
    *op = 0;
  if (!*op) {
    if (a.i == table && a.r.table == UINT64_MAX) {
      *out = mt_copy(b);
      return 1;
    }
    if (b.i == table && b.r.table == UINT64_MAX) {
      *out = mt_copy(a);
      return 1;
    }
    if (mt_eq(a, b)) {
      *out = mt_copy(a);
      return 1;
    }
  }
  if (!mt_cache_binary_pair(a, b))
    return 0;
  *key = mt_key_make(a, b, *op);
  mt_metric_add(MT_PREFLIGHT_LOOKUPS, 1);
  int found = mt_cache_find(key, out);
  if (found)
    mt_metric_add(MT_PREFLIGHT_HITS, 1);
  return found;
}
#include "c68mt/apply_iterative.inc"
static mt_bdd mt_apply(mt_bdd a, mt_bdd b, unsigned op, struct mt_context *ctx, unsigned depth) {
  struct mt_context *saved = mt_current_context;
  unsigned saved_depth = mt_current_depth;
  mt_current_context = ctx;
  mt_current_depth = depth;
  mt_bdd out = op ? and_exists_rec68(a, b, op) : and_(a, b);
  mt_current_context = saved;
  mt_current_depth = saved_depth;
  return out;
}
static void mt_pair(robdd ta, robdd tb, robdd fa, robdd fb, unsigned var, unsigned op, robdd *t,
                    robdd *f) {
  /* No task storage or duplicate child-cache preflight on a local path. */
#if MT_ADAPTIVE_SPLIT
  if (var <= MT_PARALLEL_THRESHOLD || !mt_need_work(mt_current_context)) {
#else
  if (var <= MT_PARALLEL_THRESHOLD || mt.workers == 1 || mt_current_depth > mt.split_depth) {
#endif
    *t = op ? and_exists_rec68(ta, tb, op) : and_(ta, tb);
    *f = op ? and_exists_rec68(fa, fb, op) : and_(fa, fb);
    return;
  }
  struct mt_context *ctx = mt_current_context;
  if (!mt_cache_binary_pair(ta, tb)) {
    *t = op ? and_exists_rec68(ta, tb, op) : and_(ta, tb);
    *f = op ? and_exists_rec68(fa, fb, op) : and_(fa, fb);
    return;
  }
  struct mt_task task = {.a = ta, .b = tb, .op = op, .ctx = ctx, .depth = mt_current_depth};
  atomic_init(&task.done, 0);
  struct mt_key key;
  unsigned child_op = op;
  if (mt_apply_ready(ta, tb, &child_op, ctx, &key, t)) {
    *f = op ? and_exists_rec68(fa, fb, op) : and_(fa, fb);
  } else if (mt_submit(&task)) {
    *f = op ? and_exists_rec68(fa, fb, op) : and_(fa, fb);
    mt_join(&task);
    *t = task.result;
  } else {
    *t = op ? and_exists_rec68(ta, tb, op) : and_(ta, tb);
    *f = op ? and_exists_rec68(fa, fb, op) : and_(fa, fb);
  }
}
static int mt_compare_top(const void *a, const void *b) {
  const robdd *x = a, *y = b;
  int va = x->i == table ? 5 : robdd_var(x->r.binary);
  int vb = y->i == table ? 5 : robdd_var(y->r.binary);
  return (va > vb) - (va < vb);
}
static mt_bdd mt_multi(const void *const *values, size_t n, struct mt_context *ctx,
                       unsigned depth) {
  mt_safe();
  if (atomic_load(&ctx->failed))
    return false;
  if (!n)
    return true;
  robdd *args = mt_alloc(n * sizeof(*args));
  if (!args) {
    atomic_store(&ctx->failed, 1);
    return false;
  }
  for (size_t i = 0; i < n; i++)
    args[i] = *(const robdd *)values[i];
  struct mt_context *saved = mt_current_context;
  unsigned saved_depth = mt_current_depth;
  mt_current_context = ctx;
  mt_current_depth = depth;
  int wide = 0;
  for (size_t i = 0; i < n; ++i)
    wide |= args[i].i == binary && robdd_var(args[i].r.binary) > 255;
  robdd out;
  if (wide) {
    qsort(args, n, sizeof(*args), mt_compare_top);
    out = true;
    for (size_t i = 0; i < n && !atomic_load(&ctx->failed); ++i) {
      robdd next = and_(out, args[i]);
      release(out);
      out = next;
    }
  } else
    out = multi_and(args, (int)n);
  mt_current_context = saved;
  mt_current_depth = saved_depth;
  mt_free(args);
  return out;
}
static int polarity_flip_selected68(int var) {
  return mt_selected(mt_current_context, var);
}
static mt_bdd mt_wide_flip(mt_bdd);
static robdd polarity_flip_rec68(robdd a) {
  if (a.i == binary && robdd_var(a.r.binary) > 255)
    return mt_wide_flip(a);
  mt_safe();
  if (allocation_failed68)
    return robdd_of_table(0);
  if (a.i == table) {
    uint64_t value = a.r.table;
    for (int var = 0; var < 6; ++var)
      if (polarity_flip_selected68(var)) {
        unsigned shift = 1u << var;
        uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
        value = ((value & mask) << shift) | ((value >> shift) & mask);
      }
    return robdd_of_table(value);
  }
  int var = robdd_var(a.r.binary);
  if (mt_current_context->minimum_selected > (unsigned)var) {
    retain(a);
    return a;
  }
  int negated = a.not ;
  a.not = 0;
  struct mt_key key = mt_key_make(a, robdd_of_table(0), 2);
  uint64_t hash = mt_key_hash(&key);
  robdd out;
  if (!mt_cache_find_hashed(&key, hash, &out)) {
    robdd yes = polarity_flip_rec68(robdd_high(a.r.binary));
    robdd no = polarity_flip_rec68(robdd_low(a.r.binary));
    out = polarity_flip_selected68(var) ? make(var, no, yes) : make(var, yes, no);
    release(yes);
    release(no);
    mt_cache_insert_hashed(&key, hash, out);
  }
  return negated ? not(out) : out;
}

/* Local count cache: the root keeps all pointer keys alive. */
struct count_key68 {
  const struct robdd_s *node;
  int count_true;
};
static uint64_t count_hash68(struct count_key68 k) {
  return hash_pair68((uintptr_t)k.node, k.count_true);
}
static int count_equal68(struct count_key68 a, struct count_key68 b) {
  return a.node == b.node && a.count_true == b.count_true;
}
KHASH_INIT(count68, struct count_key68, uint64_t, 1, count_hash68, count_equal68)
struct count_positions_cache68 {
  khash_t(count68) * h;
};
static int count_positions_cache_find68(struct count_positions_cache68 *c,
                                        const struct robdd_s *node, int count_true, uint64_t *out) {
  if (!c->h)
    return 0;
  khiter_t k = kh_get(count68, c->h, ((struct count_key68){node, count_true}));
  if (k == kh_end(c->h))
    return 0;
  *out = kh_value(c->h, k);
  return 1;
}
static void count_positions_cache_insert68(struct count_positions_cache68 *c,
                                           const struct robdd_s *node, int count_true,
                                           uint64_t count) {
  if (!c->h)
    c->h = kh_init(count68);
  if (!c->h)
    return;
  int added;
  khiter_t k = kh_put(count68, c->h, ((struct count_key68){node, count_true}), &added);
  if (added >= 0)
    kh_value(c->h, k) = count;
}

/* An explicit domain can omit unused indices, including table variables.
   levels[v] is the number of requested variables with index <= v. Extra
   variables above 255 are allowed: they only multiply the final count. */
struct count_domain68 {
  size_t levels[256];
  unsigned char present[256];
  int missing;
};
static uint64_t count_shift68(uint64_t value, size_t shift) {
  return shift >= 64 ? 0 : value << shift;
}

static uint64_t count_positions_cached68(robdd a, int countTrue,
                                         struct count_positions_cache68 *cache,
                                         struct count_domain68 *domain) {
  mt_safe();
  if (domain && domain->missing)
    return 0;
  if (a.i == table) {
    if (domain) {
      for (int v = 0; v < 6; ++v) {
        unsigned shift = 1u << v;
        uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
        if (!domain->present[v] && ((a.r.table ^ (a.r.table >> shift)) & mask)) {
          domain->missing = 1;
          return 0;
        }
      }
    }
    uint64_t count =
        countTrue ? __builtin_popcountll(a.r.table) : 64 - __builtin_popcountll(a.r.table);
    /* Every omitted independent table variable doubles the raw popcount. */
    return domain ? count >> (6 - domain->levels[5]) : count;
  }
  int var = robdd_var(a.r.binary);
  if (domain && !domain->present[var]) {
    domain->missing = 1;
    return 0;
  }
  if (a.not )
    countTrue = !countTrue;
  uint64_t cached;
  if (count_positions_cache_find68(cache, a.r.binary, countTrue, &cached))
    return cached;
  uint64_t t = count_positions_cached68(robdd_high(a.r.binary), countTrue, cache, domain);
  uint64_t f = count_positions_cached68(robdd_low(a.r.binary), countTrue, cache, domain);
  if (domain && domain->missing)
    return 0;
  int vt = robdd_high(a.r.binary).i == table ? 5 : robdd_var(robdd_high(a.r.binary).r.binary);
  int vf = robdd_low(a.r.binary).i == table ? 5 : robdd_var(robdd_low(a.r.binary).r.binary);
  assert(var > vt && var > vf);
  size_t level = domain ? domain->levels[var] : (size_t)var + 1;
  size_t lt = domain ? domain->levels[vt] : (size_t)vt + 1;
  size_t lf = domain ? domain->levels[vf] : (size_t)vf + 1;
  cached = count_shift68(t, level - lt - 1) + count_shift68(f, level - lf - 1);
  count_positions_cache_insert68(cache, a.r.binary, countTrue, cached);
  return cached;
}

static uint64_t count_positions(robdd a, int countTrue) {
  struct count_positions_cache68 cache = {0};
  uint64_t count = count_positions_cached68(a, countTrue, &cache, NULL);
  kh_destroy(count68, cache.h);
  return count;
}

/* Returns false only if a supported variable is absent from the domain.
   khash allocation failures simply skip optional memoization. */
static int count_positions_domain68(robdd a, const int *vars, size_t nvars, uint64_t *out) {
  struct count_domain68 domain = {0};
  size_t remaining = nvars;
  for (int v = 0; v < 256; ++v) {
    if (remaining && vars[remaining - 1] == v) {
      domain.present[v] = 1;
      --remaining;
    }
    domain.levels[v] = nvars - remaining;
  }
  struct count_positions_cache68 cache = {0};
  uint64_t count = count_positions_cached68(a, 1, &cache, &domain);
  kh_destroy(count68, cache.h);
  if (domain.missing)
    return 0;
  int top = a.i == table ? 5 : robdd_var(a.r.binary);
  *out = count_shift68(count, nvars - domain.levels[top]);
  return 1;
}
