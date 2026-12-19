struct operand_key68 {
  uint64_t identity;
  unsigned char kind, negated;
};
static struct operand_key68 operand_key68(robdd a) {
  return (struct operand_key68){a.i == table ? a.r.table : a.r.binary->uid, a.i,
                                a.i == binary && a.not };
}
static int operand_equal68(struct operand_key68 a, struct operand_key68 b) {
  return a.identity == b.identity && a.kind == b.kind && a.negated == b.negated;
}
static uint64_t operand_hash68(struct operand_key68 a) {
  return hash_pair68(a.identity, (unsigned)a.kind * 2 + a.negated);
}
struct and_key68 {
  struct operand_key68 a, b;
};
static struct and_key68 and_key68(robdd a, robdd b) {
  struct and_key68 k = {operand_key68(a), operand_key68(b)};
  if (k.a.kind > k.b.kind ||
      (k.a.kind == k.b.kind && (k.a.identity > k.b.identity ||
                                (k.a.identity == k.b.identity && k.a.negated > k.b.negated)))) {
    struct operand_key68 tmp = k.a;
    k.a = k.b;
    k.b = tmp;
  }
  return k;
}
static uint64_t and_hash68(struct and_key68 k) {
  return hash_pair68(operand_hash68(k.a), operand_hash68(k.b));
}
static int and_equal68(struct and_key68 a, struct and_key68 b) {
  return operand_equal68(a.a, b.a) && operand_equal68(a.b, b.b);
}
KHASH_INIT(and68, struct and_key68, robdd, 1, and_hash68, and_equal68)
#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(Z) malloc(Z)
#define kcalloc(N, Z) calloc(N, Z)
#define krealloc(P, Z) realloc(P, Z)
#define kfree(P) free(P)
/* Both operations share generation ownership and rotation, but not entries. */
struct result_cache68 {
  khash_t(and68) * new_generation, *old_generation;
  size_t limit;
  uint64_t hits_new, hits_old, misses, promotions, rotations;
};
static struct result_cache68 and_cache68;
static struct result_cache68 and_exists_cache68;
static struct result_cache68 polarity_flip_cache68;
/* Keep the historical probe/profile names for the AND cache. */
#define and_new68 and_cache68.new_generation
#define and_old68 and_cache68.old_generation
#define and_limit68 and_cache68.limit
#define hits_new68 and_cache68.hits_new
#define hits_old68 and_cache68.hits_old
#define misses68 and_cache68.misses
#define promotions68 and_cache68.promotions
#define rotations68 and_cache68.rotations
/* Capacity is refreshed only at growth points. Round down to a khash bucket
   count whose complete generation fits in one eighth of the remaining budget. */
static size_t result_cache_capacity68(void) {
  if (!memory_configure68() || memory_used68 >= memory_limit68)
    return 0;
  size_t target = (memory_limit68 - memory_used68) / 8;
  size_t buckets = 4;
  size_t overhead = sizeof(khash_t(and68)) + 4 * sizeof(union memory_header68);
  if (target < overhead)
    return 0;
  target -= overhead;
  if (target / (sizeof(struct and_key68) + sizeof(robdd) + 1) < buckets)
    return 0;
  while (buckets < (UINT32_C(1) << 30) &&
         buckets * 2 <= target / (sizeof(struct and_key68) + sizeof(robdd) + 1))
    buckets *= 2;
  return (size_t)(buckets * __ac_HASH_UPPER + 0.5);
}
static int and_configure68(void) {
  return memory_configure68();
}
static int and_exists_configure68(void) {
  return memory_configure68();
}
static void and_destroy_generation68(khash_t(and68) * h) {
  if (!h)
    return;
  for (khiter_t k = kh_begin(h); k != kh_end(h); ++k)
    if (kh_exist(h, k))
      release(kh_value(h, k));
  kh_destroy(and68, h);
}
static void memory_reclaim68(void) {
  khash_t(and68) *a = and_cache68.old_generation;
  khash_t(and68) *b = and_exists_cache68.old_generation;
  khash_t(and68) *c = polarity_flip_cache68.old_generation;
  and_cache68.old_generation = and_exists_cache68.old_generation =
      polarity_flip_cache68.old_generation = NULL;
  and_destroy_generation68(a);
  and_destroy_generation68(b);
  and_destroy_generation68(c);
}
static void result_cache_clear68(struct result_cache68 *cache) {
  and_destroy_generation68(cache->old_generation);
  cache->old_generation = NULL;
  and_destroy_generation68(cache->new_generation);
  cache->new_generation = NULL;
}
static void and_clear68(void) {
  result_cache_clear68(&and_cache68);
}
#ifndef C68_CACHE_CAPACITY68
#define C68_CACHE_CAPACITY68(cache) result_cache_capacity68()
#endif
static void result_cache_insert68(struct result_cache68 *cache, struct and_key68 key,
                                  robdd result) {
  if (allocation_failed68)
    return;
  if (!cache->new_generation ||
      cache->new_generation->n_occupied >= cache->new_generation->upper_bound) {
    cache->limit = C68_CACHE_CAPACITY68(cache);
  }
  if (!cache->limit)
    return;
  if (cache->new_generation && kh_size(cache->new_generation) >= cache->limit) {
    and_destroy_generation68(cache->old_generation);
    cache->old_generation = cache->new_generation;
    cache->new_generation = NULL;
    ++cache->rotations;
  }
  if (!cache->new_generation)
    cache->new_generation = kh_init(and68);
  if (!cache->new_generation)
    return;
  int added;
  khiter_t k = kh_put(and68, cache->new_generation, key, &added);
  if (added > 0) {
    retain(result);
    kh_value(cache->new_generation, k) = result;
  }
}
static void and_insert68(struct and_key68 key, robdd result) {
  result_cache_insert68(&and_cache68, key, result);
}
/* Return an owned copy, even when promotion destroys the old generation. */
static int result_cache_find68(struct result_cache68 *cache, struct and_key68 key, robdd *out) {
  khiter_t k;
  if (cache->new_generation &&
      (k = kh_get(and68, cache->new_generation, key)) != kh_end(cache->new_generation)) {
    *out = kh_value(cache->new_generation, k);
    retain(*out);
    ++cache->hits_new;
    return 1;
  }
  if (cache->old_generation &&
      (k = kh_get(and68, cache->old_generation, key)) != kh_end(cache->old_generation)) {
    *out = kh_value(cache->old_generation, k);
    retain(*out);
    kh_del(and68, cache->old_generation, k);
    ++cache->hits_old;
    ++cache->promotions;
    result_cache_insert68(cache, key, *out);
    release(*out); /* the removed entry's reference */
    return 1;
  }
  ++cache->misses;
  return 0;
}

/* A stable variable bitmap defines the persistent unary cache context.
   Complemented inputs share one entry: flipping commutes with negation. */
