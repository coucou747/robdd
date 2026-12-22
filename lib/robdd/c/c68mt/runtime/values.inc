static uint64_t mt_now(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}
static inline void mt_metric_add(enum mt_metric metric, uint64_t amount) {
  if (!mt_metrics_active)
    return;
  if (mt_worker_id)
    mt.worker_metrics[mt_worker_id - 1].counters[metric] += amount;
  else
    atomic_fetch_add_explicit(&mt.caller_metrics[metric], amount, memory_order_relaxed);
}
static mt_bdd mt_table(uint64_t bits) {
  return robdd_of_table(bits);
}
/* Bits 0, 2 and 4 select the adjacent pairs within the six-variable table. */
static inline uint64_t mt_swap_table_pair(uint64_t bits, uint64_t mask, unsigned shift) {
  uint64_t changed = (bits ^ (bits >> shift)) & mask;
  return bits ^ changed ^ (changed << shift);
}
static inline uint64_t mt_swap_table_pairs(uint64_t bits, unsigned pairs) {
  if (pairs & 1)
    bits = mt_swap_table_pair(bits, UINT64_C(0x2222222222222222), 1);
  if (pairs & 4)
    bits = mt_swap_table_pair(bits, UINT64_C(0x00f000f000f000f0), 4);
  if (pairs & 16)
    bits = mt_swap_table_pair(bits, UINT64_C(0x00000000ffff0000), 16);
  return bits;
}
static mt_bdd mt_not(mt_bdd a) {
  return not(a);
}
static int mt_eq(mt_bdd a, mt_bdd b) {
  return robdd_eq(a, b);
}
static void mt_pin(mt_bdd a) {
  retain(a);
}
static void mt_unpin(mt_bdd a) {
  release(a);
}
/* A live node uses only its two tag bits for logical child values. The two
   unused bits below belong to its parent node, not to the child reference.
   MARK is touched only while all mutators are stopped; PUBLISHED is immutable
   after insertion. Neither changes a child's table/binary or negation tag. */
#define MT_MARK 4u
#define MT_PUBLISHED 8u
static int mt_used(const struct robdd_s *n) {
  return atomic_load(&n->nref_var) != 0;
}
static int mt_marked(const struct robdd_s *n) {
  return !!(n->high_flags & MT_MARK);
}
static int mt_published(const struct robdd_s *n) {
  return !!(n->high_flags & MT_PUBLISHED);
}
/* Unused slots overlay the low edge, as C68 NOMALLOC overlays free nodes. */
static struct robdd_s *mt_next(const struct robdd_s *n) {
  return n->low_payload.binary;
}
static void mt_set_next(struct robdd_s *n, struct robdd_s *next) {
  n->low_payload.binary = next;
}
static mt_bdd mt_copy(mt_bdd a) {
  mt_pin(a);
  return a;
}
static uint64_t mt_mix(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}
static uint64_t mt_identity(mt_bdd a) {
  return a.i == binary ? a.r.binary->uid : a.r.table;
}
static unsigned mt_tag(mt_bdd a) {
  return a.i == binary ? 2 + a.not : 0;
}
static uint64_t mt_bdd_hash(mt_bdd a) {
  return mt_mix(mt_identity(a)) ^ mt_mix(mt_tag(a));
}
static uint64_t mt_node_hash(unsigned var, mt_bdd high, mt_bdd low) {
  return hash_node68(mt_identity(high), mt_identity(low), var, high.i == binary, low.i == binary,
                     high.not );
}
static uint64_t mt_key_hash(const struct mt_key *k) {
  return mt_mix(k->a) ^ mt_mix(k->b + 17) ^ mt_mix(k->tags + 8 * k->op);
}
static int mt_entry_matches(const struct mt_entry *entry, const struct mt_key *key, uint64_t hash) {
  /* Hash collisions never establish equality: check all logical key fields. */
  return entry->hash == hash && entry->a == key->a && entry->b == key->b &&
         entry->tags == key->tags;
}
static struct mt_key mt_key_make(mt_bdd a, mt_bdd b, unsigned op) {
  if (mt_tag(a) > mt_tag(b) || (mt_tag(a) == mt_tag(b) && mt_identity(a) > mt_identity(b))) {
    mt_bdd t = a;
    a = b;
    b = t;
  }
  unsigned context = 0;
  if (op) {
    struct mt_cache_context *contexts = &mt.cache_context[op - 1];
    context = atomic_load_explicit(&contexts->active, memory_order_relaxed);
    if (context && context != MT_CONTEXT_DISABLED) {
      unsigned top_a = a.i == binary ? robdd_var(a.r.binary) : 5;
      unsigned top_b = b.i == binary ? robdd_var(b.r.binary) : 5;
      unsigned top = top_a > top_b ? top_a : top_b;
      if (top < 256)
        context = contexts->low_context[top];
      else {
        unsigned lo = 0, hi = contexts->prefix_count;
        while (lo < hi) {
          unsigned mid = lo + (hi - lo) / 2;
          if (contexts->prefix_end[mid] <= top)
            lo = mid + 1;
          else
            hi = mid;
        }
        if (lo < contexts->prefix_count)
          context = contexts->prefix_slot[lo];
      }
    }
  }
  return (struct mt_key){.a = mt_identity(a),
                         .b = mt_identity(b),
                         .tags = mt_tag(a) + 4 * mt_tag(b) + 16 * context,
                         .op = op};
}
