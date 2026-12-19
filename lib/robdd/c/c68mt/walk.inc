/* Per-call parallel walks. Support/rename entries are immutable after CAS
   publication; hazards protect their resized slot arrays. Count uses numeric
   arrays that may be purged during a complete memory recovery. */
enum mt_walk_mode { MT_WALK_SUPPORT, MT_WALK_RENAME, MT_WALK_SWAP, MT_WALK_COUNT, MT_WALK_NODES };
struct mt_walk_entry {
  uint64_t identity, data;
  uint32_t tags, hash;
};
_Static_assert(sizeof(struct mt_walk_entry) == 24, "compact walk memo entry");
struct mt_walk_generation {
  size_t cap;
  _Atomic size_t count;
  _Atomic(struct mt_walk_entry *) slots[];
};
struct mt_walk_shard {
  _Alignas(MT_CACHE_LINE) _Atomic(struct mt_walk_generation *) current;
  _Atomic unsigned growing, frozen;
};
#define MT_WALK_BLOCK_ENTRIES 256
struct mt_walk_block {
  struct mt_walk_block *next;
  struct mt_walk_entry entries[MT_WALK_BLOCK_ENTRIES];
};
struct mt_walk_lane {
  _Alignas(MT_CACHE_LINE) _Atomic(struct mt_walk_generation *) hazard;
  struct mt_walk_block *block;
  size_t used;
  uint64_t support[4];
  uint64_t node_count;
};
/* Count memos contain scalar results only. Keep entries in each slot array
   so a full collection can reclaim them without retaining separate blocks.
   No allocation or safepoint is allowed while holding one of these locks. */
struct mt_count_entry {
  uint64_t identity, data;
};
struct mt_count_shard {
  _Alignas(MT_CACHE_LINE) pthread_mutex_t lock;
  struct mt_count_entry *slots;
  size_t cap, count;
  _Atomic unsigned growing;
};
struct mt_walk_cache {
  enum mt_walk_mode mode;
  struct mt_context *ctx;
  unsigned segments, shift, ready, serial;
  struct mt_walk_shard *shards;
  struct mt_walk_lane *lanes;
  void *shards_storage, *lanes_storage;
  _Atomic(struct mt_walk_block *) blocks;
  struct mt_count_shard *count_shards;
  struct mt_reclaimable reclaimable;
  unsigned registered;
};
struct mt_walk_job {
  struct mt_context *ctx;
  struct mt_walk_cache cache;
  enum mt_walk_mode mode;
  _Atomic int error;
  int map[256];
  struct count_domain68 domain;
  unsigned local_only;
};
static void mt_walk_fail(struct mt_walk_job *job, int error) {
  int expected = 0;
  atomic_compare_exchange_strong(&job->error, &expected, error);
  atomic_store(&job->ctx->failed, 1);
}
static uint32_t mt_walk_hash(uint64_t identity, unsigned tags) {
  uint64_t h = mt_mix(identity) ^ mt_mix(tags + UINT64_C(0x19));
  return (uint32_t)(h ^ (h >> 32));
}
static mt_bdd mt_walk_decode(uint64_t data, unsigned tags) {
  mt_bdd out;
  out.flags = (tags >> 2) & 3;
  if (out.i == binary)
    out.r.binary = (struct robdd_s *)(uintptr_t)data;
  else
    out.r.table = data;
  return out;
}
static void *mt_walk_aligned(size_t count, size_t size, void **storage) {
  if (count > (SIZE_MAX - (MT_CACHE_LINE - 1)) / size)
    return NULL;
  *storage = mt_alloc_uninitialized(count * size + MT_CACHE_LINE - 1);
  return *storage
             ? (void *)(((uintptr_t)*storage + MT_CACHE_LINE - 1) & ~(uintptr_t)(MT_CACHE_LINE - 1))
             : NULL;
}
static void mt_count_cache_purge(struct mt_reclaimable *entry) {
  struct mt_walk_cache *c = (void *)((char *)entry - offsetof(struct mt_walk_cache, reclaimable));
  for (unsigned i = 0; i < c->ready; i++) {
    struct mt_count_shard *s = &c->count_shards[i];
    mt_free(s->slots);
    s->slots = NULL;
    s->cap = s->count = 0;
  }
}
static int mt_walk_cache_init(struct mt_walk_job *job, enum mt_walk_mode mode) {
  struct mt_walk_cache *c = &job->cache;
  memset(c, 0, sizeof(*c));
  atomic_init(&c->blocks, NULL);
  c->mode = mode;
  c->ctx = job->ctx;
  c->segments = mt.segments;
  c->shift = mt.segment_shift;
  if (mode == MT_WALK_COUNT) {
    c->count_shards = mt_walk_aligned(c->segments, sizeof(*c->count_shards), &c->shards_storage);
    if (!c->count_shards) {
      mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
      return 0;
    }
    for (unsigned i = 0; i < c->segments; i++) {
      struct mt_count_shard *s = &c->count_shards[i];
      s->slots = NULL;
      s->cap = s->count = 0;
      atomic_init(&s->growing, 0);
      if (pthread_mutex_init(&s->lock, NULL)) {
        mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
        return 0;
      }
      ++c->ready;
    }
    c->reclaimable.purge = mt_count_cache_purge;
    mt_reclaimable_update(&c->reclaimable, 1);
    c->registered = 1;
    return 1;
  }
  c->shards = mt_walk_aligned(c->segments, sizeof(*c->shards), &c->shards_storage);
  if (!c->shards) {
    mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
    return 0;
  }
  for (unsigned i = 0; i < c->segments; i++) {
    atomic_init(&c->shards[i].current, NULL);
    atomic_init(&c->shards[i].growing, 0);
    atomic_init(&c->shards[i].frozen, 0);
    ++c->ready;
  }
  c->lanes = mt_walk_aligned(mt.workers + 1, sizeof(*c->lanes), &c->lanes_storage);
  if (!c->lanes) {
    mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
    return 0;
  }
  for (unsigned i = 0; i <= mt.workers; i++) {
    atomic_init(&c->lanes[i].hazard, NULL);
    c->lanes[i].block = NULL;
    c->lanes[i].used = MT_WALK_BLOCK_ENTRIES;
    memset(c->lanes[i].support, 0, sizeof(c->lanes[i].support));
    c->lanes[i].node_count = 0;
  }
  return 1;
}
static void mt_walk_cache_clear(struct mt_walk_cache *c) {
  /* All jobs have joined. Only published rename results own references. */
  if (c->mode == MT_WALK_COUNT) {
    if (c->registered)
      mt_reclaimable_update(&c->reclaimable, 0);
    mt_count_cache_purge(&c->reclaimable);
    for (unsigned i = 0; i < c->ready; i++)
      pthread_mutex_destroy(&c->count_shards[i].lock);
    mt_free(c->shards_storage);
    memset(c, 0, sizeof(*c));
    return;
  }
  for (unsigned s = 0; s < c->ready; s++) {
    mt_safe();
    struct mt_walk_generation *g = atomic_load(&c->shards[s].current);
    if (!g)
      continue;
    if ((c->mode == MT_WALK_RENAME || c->mode == MT_WALK_SWAP))
      for (size_t i = 0; i < g->cap; i++) {
        struct mt_walk_entry *e = atomic_load_explicit(&g->slots[i], memory_order_relaxed);
        if (e)
          mt_unpin(mt_walk_decode(e->data, e->tags));
        if (!(i & 1023))
          mt_safe();
      }
    mt_free(g);
  }
  struct mt_walk_block *block = atomic_load(&c->blocks);
  while (block) {
    struct mt_walk_block *next = block->next;
    mt_free(block);
    block = next;
  }
  mt_free(c->lanes_storage);
  mt_free(c->shards_storage);
  memset(c, 0, sizeof(*c));
}
static int mt_count_cache_get(struct mt_walk_cache *c, uint64_t identity, uint64_t *data) {
  uint32_t hash = mt_walk_hash(identity, 0);
  struct mt_count_shard *s = &c->count_shards[hash & (c->segments - 1)];
  if (!c->serial)
    pthread_mutex_lock(&s->lock);
  int found = 0;
  if (s->cap) {
    size_t k = ((size_t)hash >> c->shift) & (s->cap - 1);
    for (size_t n = 0; n < s->cap && s->slots[k].identity; n++, k = (k + 1) & (s->cap - 1))
      if (s->slots[k].identity == identity) {
        *data = s->slots[k].data;
        found = 1;
        break;
      }
  }
  if (!c->serial)
    pthread_mutex_unlock(&s->lock);
  return found;
}
static size_t mt_count_slot(struct mt_count_entry *slots, size_t cap, unsigned shift,
                            uint64_t identity) {
  size_t k = ((size_t)mt_walk_hash(identity, 0) >> shift) & (cap - 1);
  while (slots[k].identity && slots[k].identity != identity)
    k = (k + 1) & (cap - 1);
  return k;
}
static int mt_count_cache_put(struct mt_walk_cache *c, uint64_t identity, uint64_t data) {
  assert(identity);
  if (atomic_load(&c->ctx->failed))
    return -1;
  struct mt_count_shard *s = &c->count_shards[mt_walk_hash(identity, 0) & (c->segments - 1)];
  if (!c->serial)
    pthread_mutex_lock(&s->lock);
  if (s->cap && (s->count + 1) * 4 < s->cap * 3) {
    size_t k = mt_count_slot(s->slots, s->cap, c->shift, identity);
    int inserted = !s->slots[k].identity;
    if (inserted) {
      s->slots[k] = (struct mt_count_entry){identity, data};
      ++s->count;
    }
    if (!c->serial)
      pthread_mutex_unlock(&s->lock);
    return inserted;
  }
  size_t cap = s->cap ? s->cap * 2 : 16;
  if (!c->serial)
    pthread_mutex_unlock(&s->lock);
  unsigned expected = 0;
  if (!atomic_compare_exchange_strong(&s->growing, &expected, 1))
    return 0;
  /* No pointer to published memo storage crosses an allocation/safepoint:
     allocation may purge this very memo, or another concurrent count's. */
  struct mt_count_entry *fresh = NULL;
  if (cap <= SIZE_MAX / sizeof(*fresh))
    fresh = mt_try_alloc(cap * sizeof(*fresh), 1);
  if (!fresh) {
    cap = 16;
    fresh = mt_try_alloc(cap * sizeof(*fresh), 1);
    if (!fresh && atomic_load(&mt.old_generations)) {
      mt_recover(0);
      fresh = mt_try_alloc(cap * sizeof(*fresh), 1);
    }
    if (!fresh &&
        atomic_load(&mt.recovery_progress_bytes) >= atomic_load(&mt.cache_gc_retry_after)) {
      mt_recover(2);
      fresh = mt_try_alloc(cap * sizeof(*fresh), 1);
    }
  }
  if (!fresh) {
    /* Do not turn a DAG count into an unbounded exponential tree walk if
       even a minimal memo remains impossible after memory recovery. */
    atomic_store(&c->ctx->failed, 1);
    atomic_store(&s->growing, 0);
    return -1;
  }
  if (!c->serial)
    pthread_mutex_lock(&s->lock);
  struct mt_count_entry *retired = NULL;
  if (!s->cap || (s->count + 1) * 4 >= s->cap * 3) {
    if (cap > s->cap) {
      atomic_fetch_add_explicit(&mt.recovery_progress_bytes, (cap - s->cap) * sizeof(*fresh),
                                memory_order_relaxed);
      for (size_t i = 0; i < s->cap; i++)
        if (s->slots[i].identity) {
          size_t k = mt_count_slot(fresh, cap, c->shift, s->slots[i].identity);
          fresh[k] = s->slots[i];
        }
    } else
      s->count = 0; /* rotation: numeric memo entries can be recomputed */
    retired = s->slots;
    s->slots = fresh;
    fresh = NULL;
    s->cap = cap;
  }
  size_t k = mt_count_slot(s->slots, s->cap, c->shift, identity);
  int inserted = !s->slots[k].identity;
  if (inserted) {
    s->slots[k] = (struct mt_count_entry){identity, data};
    ++s->count;
  }
  if (!c->serial)
    pthread_mutex_unlock(&s->lock);
  mt_free(retired);
  mt_free(fresh);
  atomic_store(&s->growing, 0);
  return inserted;
}
static struct mt_walk_generation *mt_walk_generation_new(struct mt_walk_job *job, size_t cap) {
  if (cap >
      (SIZE_MAX - sizeof(struct mt_walk_generation)) / sizeof(_Atomic(struct mt_walk_entry *))) {
    mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
    return NULL;
  }
  struct mt_walk_generation *g = mt_alloc_uninitialized(sizeof(*g) + cap * sizeof(*g->slots));
  if (!g) {
    mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
    return NULL;
  }
  g->cap = cap;
  atomic_init(&g->count, 0);
  for (size_t i = 0; i < cap; i++) {
    atomic_init(&g->slots[i], NULL);
    if (!(i & 4095)) {
      mt_safe();
      if (atomic_load(&job->ctx->failed)) {
        mt_free(g);
        return NULL;
      }
    }
  }
  return g;
}
static void mt_walk_grow(struct mt_walk_job *job, unsigned index, int initial) {
  struct mt_walk_cache *c = &job->cache;
  struct mt_walk_shard *s = &c->shards[index];
  unsigned expected = 0;
  if (!atomic_compare_exchange_strong(&s->growing, &expected, 1))
    return;
  struct mt_walk_generation *old = atomic_load(&s->current);
  if (atomic_load(&job->ctx->failed) || (initial && old) ||
      (!initial && (!old || atomic_load(&old->count) < old->cap * 3 / 4)))
    goto done;
  size_t cap = old ? old->cap * 2 : 16;
  /* The stored 32-bit hash supplies the shard bits and the slot bits. */
  if (old && (old->cap >= (UINT64_C(1) << (32 - c->shift)) || cap < old->cap))
    goto done;
  struct mt_walk_generation *fresh = mt_walk_generation_new(job, cap);
  if (!fresh)
    goto done;
  if (atomic_load(&job->ctx->failed)) {
    mt_free(fresh);
    goto done;
  }
  /* SC publication of hazards and this freeze have a single total order:
     either the resizer observes a reader, or that reader observes the freeze
     (or the new generation) before dereferencing the old array. */
  atomic_store(&s->frozen, 1);
  if (old)
    for (;;) {
      unsigned readers = 0;
      for (unsigned i = 0; i <= mt.workers; i++)
        readers |= atomic_load(&c->lanes[i].hazard) == old;
      if (!readers)
        break;
      mt_safe();
      sched_yield();
    }
  size_t count = 0;
  if (old)
    for (size_t i = 0; i < old->cap; i++) {
      struct mt_walk_entry *e = atomic_load_explicit(&old->slots[i], memory_order_relaxed);
      if (e) {
        size_t k = ((size_t)e->hash >> c->shift) & (cap - 1);
        while (atomic_load_explicit(&fresh->slots[k], memory_order_relaxed))
          k = (k + 1) & (cap - 1);
        atomic_store_explicit(&fresh->slots[k], e, memory_order_relaxed);
        ++count;
      }
      if (!(i & 1023))
        mt_safe();
    }
  atomic_store_explicit(&fresh->count, count, memory_order_relaxed);
  atomic_store(&s->current, fresh);
  atomic_store(&s->frozen, 0);
  mt_free(old);
done:
  atomic_store(&s->growing, 0);
}
static struct mt_walk_generation *mt_walk_enter_shard(struct mt_walk_job *job, unsigned index) {
  struct mt_walk_cache *c = &job->cache;
  struct mt_walk_shard *s = &c->shards[index];
  /* A per-call memo can have a single mutator even in a multi-worker engine:
     no fork is possible below the threshold, or during a nested/local walk.
     GC does not resize or inspect these temporaries. */
  if (c->serial)
    return atomic_load_explicit(&s->current, memory_order_relaxed);
  struct mt_walk_lane *lane = &c->lanes[mt_worker_id];
  for (;;) {
    if (atomic_load(&job->ctx->failed))
      return NULL;
    if (atomic_load(&s->frozen)) {
      mt_safe();
      sched_yield();
      continue;
    }
    struct mt_walk_generation *g = atomic_load(&s->current);
    if (!g)
      return NULL;
    atomic_store(&lane->hazard, g);
    if (!atomic_load(&s->frozen) && g == atomic_load(&s->current))
      return g;
    atomic_store(&lane->hazard, NULL);
  }
}
static int mt_walk_get(struct mt_walk_job *job, uint64_t identity, unsigned tags, uint64_t *data,
                       unsigned *stored_tags) {
  if (job->mode == MT_WALK_COUNT) {
    *stored_tags = 0;
    return mt_count_cache_get(&job->cache, identity, data);
  }
  struct mt_walk_cache *c = &job->cache;
  uint32_t hash = mt_walk_hash(identity, tags);
  unsigned index = hash & (c->segments - 1);
  struct mt_walk_generation *g = mt_walk_enter_shard(job, index);
  if (!g)
    return 0;
  size_t k = ((size_t)hash >> c->shift) & (g->cap - 1);
  int found = 0;
  for (size_t n = 0; n < g->cap; n++, k = (k + 1) & (g->cap - 1)) {
    struct mt_walk_entry *e = atomic_load_explicit(&g->slots[k], memory_order_acquire);
    if (!e)
      break;
    if (e->hash == hash && e->identity == identity && (e->tags & 3) == tags) {
      *data = e->data;
      *stored_tags = e->tags;
      found = 1;
      break;
    }
    if (!(n & 255))
      mt_safe();
  }
  if (!c->serial)
    atomic_store(&c->lanes[mt_worker_id].hazard, NULL);
  return found;
}
static struct mt_walk_entry *mt_walk_entry_new(struct mt_walk_job *job) {
  struct mt_walk_cache *c = &job->cache;
  struct mt_walk_lane *lane = &c->lanes[mt_worker_id];
  if (lane->used == MT_WALK_BLOCK_ENTRIES) {
    struct mt_walk_block *block = mt_alloc_uninitialized(sizeof(*block));
    if (!block) {
      mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
      return NULL;
    }
    block->next = atomic_load_explicit(&c->blocks, memory_order_relaxed);
    while (!atomic_compare_exchange_weak_explicit(&c->blocks, &block->next, block,
                                                  memory_order_release, memory_order_relaxed)) {
    }
    lane->block = block;
    lane->used = 0;
  }
  return &lane->block->entries[lane->used++];
}
/* 1 inserted, 0 already present, -1 memory failure. No segment mutex. */
static int mt_walk_put(struct mt_walk_job *job, uint64_t identity, unsigned tags, uint64_t data,
                       unsigned result_tags) {
  if (job->mode == MT_WALK_COUNT)
    return mt_count_cache_put(&job->cache, identity, data);
  struct mt_walk_cache *c = &job->cache;
  uint32_t hash = mt_walk_hash(identity, tags);
  unsigned index = hash & (c->segments - 1);
  struct mt_walk_entry *candidate = NULL;
  mt_bdd pinned = mt_table(0);
  int owns_pin = 0;
  for (;;) {
    if (atomic_load(&job->ctx->failed))
      break;
    if (!atomic_load(&c->shards[index].current)) {
      mt_walk_grow(job, index, 1);
      mt_safe();
      sched_yield();
      continue;
    }
    if (!candidate) {
      candidate = mt_walk_entry_new(job);
      if (!candidate)
        break;
      candidate->identity = identity;
      candidate->data = data;
      candidate->tags = tags | (result_tags << 2);
      candidate->hash = hash;
      if ((c->mode == MT_WALK_RENAME || c->mode == MT_WALK_SWAP)) {
        pinned = mt_walk_decode(data, candidate->tags);
        mt_pin(pinned);
        owns_pin = 1;
      }
    }
    struct mt_walk_generation *g = mt_walk_enter_shard(job, index);
    if (!g)
      continue;
    size_t k = ((size_t)hash >> c->shift) & (g->cap - 1);
    int inserted = 0, duplicate = 0;
    for (size_t n = 0; n < g->cap; n++, k = (k + 1) & (g->cap - 1)) {
      struct mt_walk_entry *e = atomic_load_explicit(&g->slots[k], memory_order_acquire);
      if (!e) {
        if (c->serial) {
          atomic_store_explicit(&g->slots[k], candidate, memory_order_relaxed);
          atomic_store_explicit(&g->count,
                                atomic_load_explicit(&g->count, memory_order_relaxed) + 1,
                                memory_order_relaxed);
          inserted = 1;
          break;
        } else if (atomic_compare_exchange_strong_explicit(
                       &g->slots[k], &e, candidate, memory_order_acq_rel, memory_order_acquire)) {
          atomic_fetch_add_explicit(&g->count, 1, memory_order_relaxed);
          inserted = 1;
          break;
        }
      }
      if (e && e->hash == hash && e->identity == identity && (e->tags & 3) == tags) {
        duplicate = 1;
        break;
      }
      if (!(n & 255))
        mt_safe();
    }
    size_t count = atomic_load_explicit(&g->count, memory_order_relaxed), cap = g->cap;
    if (!c->serial)
      atomic_store(&c->lanes[mt_worker_id].hazard, NULL);
    if (duplicate) {
      if (owns_pin)
        mt_unpin(pinned);
      return 0;
    }
    if (!inserted && cap >= (UINT64_C(1) << (32 - c->shift))) {
      mt_walk_fail(job, COUNT_OUT_OF_MEMORY);
      break;
    }
    if (count >= cap * 3 / 4)
      mt_walk_grow(job, index, 0);
    if (inserted)
      return 1;
    mt_safe();
    sched_yield();
  }
  if (owns_pin)
    mt_unpin(pinned);
  return -1;
}

static uint64_t mt_walk_leaf_support(uint64_t bits) {
  uint64_t mask = 0;
  for (unsigned v = 0; v < 6; v++) {
    unsigned shift = 1u << v;
    uint64_t low = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
    if ((bits ^ (bits >> shift)) & low)
      mask |= UINT64_C(1) << v;
  }
  return mask;
}
static mt_bdd mt_walk_callback(void *, mt_bdd);
static int mt_walk_ready(struct mt_walk_job *, mt_bdd, mt_bdd *);
static void mt_walk_pair(struct mt_walk_job *job, mt_bdd high, mt_bdd low, unsigned var, mt_bdd *a,
                         mt_bdd *b) {
  if (job->local_only || var <= MT_PARALLEL_THRESHOLD || !mt_need_work(job->ctx)) {
    *a = mt_walk_callback(job, high);
    *b = mt_walk_callback(job, low);
    return;
  }
  if (mt_walk_ready(job, high, a)) {
    *b = mt_walk_callback(job, low);
    return;
  }
  struct mt_task task = {.a = high,
                         .b = mt_table(0),
                         .ctx = job->ctx,
                         .depth = mt_current_depth,
                         .walk = mt_walk_callback,
                         .walk_context = job};
  atomic_init(&task.done, 0);
  if (mt_submit(&task)) {
    *b = mt_walk_callback(job, low);
    mt_join(&task);
    *a = task.result;
  } else {
    *a = mt_walk_callback(job, high);
    *b = mt_walk_callback(job, low);
  }
}
static int mt_walk_normalize(mt_bdd *value) {
  if (value->i == binary) {
    int neg = value->not ;
    value->not = 0;
    return neg;
  }
  if (value->r.table > ~value->r.table) {
    value->r.table = ~value->r.table;
    return 1;
  }
  return 0;
}
static int mt_walk_ready(struct mt_walk_job *job, mt_bdd value, mt_bdd *out) {
  uint64_t data;
  unsigned tags;
  unsigned key_tags;
  uint64_t identity;
  if (atomic_load(&job->ctx->failed)) {
    *out = mt_table(0);
    return 1;
  }
  if (job->mode == MT_WALK_SUPPORT || job->mode == MT_WALK_NODES) {
    if (value.i == table) {
      if (job->mode == MT_WALK_SUPPORT)
        job->cache.lanes[mt_worker_id].support[0] |= mt_walk_leaf_support(value.r.table);
      *out = mt_table(1);
      return 1;
    }
    if (mt_walk_get(job, value.r.binary->uid, 0, &data, &tags)) {
      *out = mt_table(1);
      return 1;
    }
    return 0;
  }
  if (job->mode == MT_WALK_SWAP && value.i == table) {
    *out = mt_table(mt_swap_table_pairs(value.r.table, 0x15u));
    return 1;
  }
  int negate = 0;
  if (job->mode == MT_WALK_RENAME || job->mode == MT_WALK_SWAP) {
    negate = mt_walk_normalize(&value);
    if (value.i == table && table_top(value.r.table) < 0) {
      *out = negate ? mt_not(value) : value;
      return 1;
    }
    identity = value.i == table ? value.r.table : value.r.binary->uid;
    key_tags = value.i == table ? 1 : 0;
  } else {
    if (value.i == table) {
      if (mt_walk_leaf_support(value.r.table) &
          ~(uint64_t)(job->domain.present[0] | (job->domain.present[1] << 1) |
                      (job->domain.present[2] << 2) | (job->domain.present[3] << 3) |
                      (job->domain.present[4] << 4) | (job->domain.present[5] << 5))) {
        mt_walk_fail(job, COUNT_MISSING_VARIABLE);
        *out = mt_table(0);
        return 1;
      }
      *out = mt_table((uint64_t)__builtin_popcountll(value.r.table) >> (6 - job->domain.levels[5]));
      return 1;
    }
    if (!job->domain.present[robdd_var(value.r.binary)]) {
      mt_walk_fail(job, COUNT_MISSING_VARIABLE);
      *out = mt_table(0);
      return 1;
    }
    identity = value.r.binary->uid;
    key_tags = 0;
    negate = value.not ;
  }
  if (!mt_walk_get(job, identity, key_tags, &data, &tags))
    return 0;
  if (job->mode == MT_WALK_COUNT) {
    if (negate)
      data = count_shift68(1, job->domain.levels[robdd_var(value.r.binary)]) - data;
    *out = mt_table(data);
  } else {
    *out = mt_copy(mt_walk_decode(data, tags));
    if (negate)
      *out = mt_not(*out);
  }
  return 1;
}
static mt_bdd mt_walk_callback(void *context, mt_bdd value) {
  struct mt_walk_job *job = context;
  mt_bdd cached;
  mt_safe();
  if (mt_walk_ready(job, value, &cached))
    return cached;
  ++mt_current_depth;
  unsigned var =
      value.i == table ? (unsigned)table_top(value.r.table) : (unsigned)robdd_var(value.r.binary);
  mt_bdd high, low, a, b, out = mt_table(0);
  if (job->mode == MT_WALK_SUPPORT || job->mode == MT_WALK_NODES) {
    int inserted = mt_walk_put(job, value.r.binary->uid, 0, 0, 0);
    if (inserted <= 0)
      goto done;
    if (job->mode == MT_WALK_SUPPORT)
      job->cache.lanes[mt_worker_id].support[var / 64] |= UINT64_C(1) << (var % 64);
    else
      ++job->cache.lanes[mt_worker_id].node_count;
    high = robdd_high(value.r.binary);
    low = robdd_low(value.r.binary);
    mt_walk_pair(job, high, low, var, &a, &b);
    out = mt_table(1);
    goto done;
  }
  if (job->mode == MT_WALK_COUNT) {
    high = robdd_high(value.r.binary);
    low = robdd_low(value.r.binary);
    mt_walk_pair(job, high, low, var, &a, &b);
    if (atomic_load(&job->ctx->failed))
      goto done;
    unsigned vh = high.i == table ? 5 : robdd_var(high.r.binary),
             vl = low.i == table ? 5 : robdd_var(low.r.binary);
    uint64_t count =
        count_shift68(a.r.table, job->domain.levels[var] - job->domain.levels[vh] - 1) +
        count_shift68(b.r.table, job->domain.levels[var] - job->domain.levels[vl] - 1);
    mt_walk_put(job, value.r.binary->uid, 0, count, 0);
    if (value.not )
      count = count_shift68(1, job->domain.levels[var]) - count;
    out = mt_table(count);
    goto done;
  }
  int negate = mt_walk_normalize(&value);
  logical_children(value, &high, &low);
  if (job->mode == MT_WALK_SWAP && (var & 1)) {
    /* Original cofactors indexed by (upper,lower). After exchange the
       lower variable becomes the upper decision. Missing cofactors repeat. */
    mt_bdd hh = high, hl = high, lh = low, ll = low, c, d;
    if (high.i == binary && robdd_var(high.r.binary) == var - 1)
      logical_children(high, &hh, &hl);
    if (low.i == binary && robdd_var(low.r.binary) == var - 1)
      logical_children(low, &lh, &ll);
    mt_walk_pair(job, hh, hl, var, &a, &b);
    mt_walk_pair(job, lh, ll, var, &c, &d);
    if (!atomic_load(&job->ctx->failed)) {
      mt_bdd upper = make(var - 1, a, c), lower = make(var - 1, b, d);
      if (!atomic_load(&job->ctx->failed))
        out = make(var, upper, lower);
      mt_unpin(upper);
      mt_unpin(lower);
    }
    mt_unpin(a);
    mt_unpin(b);
    mt_unpin(c);
    mt_unpin(d);
  } else {
    mt_walk_pair(job, high, low, var, &a, &b);
    if (!atomic_load(&job->ctx->failed))
      out = make(job->mode == MT_WALK_SWAP ? var + 1 : job->map[var], a, b);
    mt_unpin(a);
    mt_unpin(b);
  }
  if (atomic_load(&job->ctx->failed)) {
    mt_unpin(out);
    out = mt_table(0);
    goto done;
  }
  uint64_t data = out.i == table ? out.r.table : (uint64_t)(uintptr_t)out.r.binary;
  mt_walk_put(job, value.i == table ? value.r.table : value.r.binary->uid, value.i == table ? 1 : 0,
              data, out.flags & 3);
  if (negate)
    out = mt_not(out);
done:
  --mt_current_depth;
  return out;
}
static mt_bdd mt_walk_run(struct mt_walk_job *job, mt_bdd value) {
  unsigned top = value.i == table ? 5 : robdd_var(value.r.binary);
  job->cache.serial =
      job->local_only || mt_entered > 1 || mt.workers == 1 || top <= MT_PARALLEL_THRESHOLD;
  if (job->cache.serial)
    job->local_only = 1;
  if (mt_entered > 1) {
    job->local_only = 1;
    struct mt_context *saved = mt_current_context;
    unsigned depth = mt_current_depth;
    mt_current_context = job->ctx;
    mt_current_depth = 0;
    mt_bdd out = mt_walk_callback(job, value);
    mt_current_context = saved;
    mt_current_depth = depth;
    return out;
  }
  struct mt_task root = {.a = value,
                         .b = mt_table(0),
                         .ctx = job->ctx,
                         .target = 1,
                         .walk = mt_walk_callback,
                         .walk_context = job};
  mt_run_tasks(&root, 1);
  return root.result;
}
