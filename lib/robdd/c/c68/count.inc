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
  uint64_t t = count_positions_cached68(a.r.binary->true, countTrue, cache, domain);
  uint64_t f = count_positions_cached68(a.r.binary->false, countTrue, cache, domain);
  if (domain && domain->missing)
    return 0;
  int vt = a.r.binary->true.i == table ? 5 : robdd_var(a.r.binary->true.r.binary);
  int vf = a.r.binary->false.i == table ? 5 : robdd_var(a.r.binary->false.r.binary);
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
