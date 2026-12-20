static void mt_lock(struct mt_shard *s) {
  if (!pthread_mutex_trylock(&s->lock))
    return;
  uint64_t t = mt_now();
  pthread_mutex_lock(&s->lock);
  uint64_t elapsed = mt_now() - t;
  s->wait_ns += elapsed;
  ++s->lock_contentions;
  if (elapsed > s->max_wait_ns)
    s->max_wait_ns = elapsed;
}
static void mt_cache_lock(struct mt_cache *cache) {
  if (!pthread_mutex_trylock(&cache->lock))
    return;
  uint64_t started = mt_now();
  pthread_mutex_lock(&cache->lock);
  uint64_t elapsed = mt_now() - started;
  cache->wait_ns += elapsed;
  ++cache->lock_contentions;
  if (elapsed > cache->max_wait_ns)
    cache->max_wait_ns = elapsed;
}
static struct robdd_s *mt_slot(void) {
  struct mt_worker_stats *worker = mt_worker_id ? &mt.worker_stats[mt_worker_id - 1] : NULL;
  if (worker && worker->local_free) {
    struct robdd_s *n = worker->local_free;
    worker->local_free = mt_next(n);
    return n;
  }
  for (int attempt = 0; attempt < 2; attempt++) {
    pthread_mutex_lock(&mt.slab_lock);
    struct robdd_s *n = mt.free_nodes;
    if (n) {
      mt.free_nodes = mt_next(n);
      /* At most 15 unpublished slots are held locally; GC revokes them before
         rebuilding free lists and returning empty slabs to the allocator. */
      if (worker)
        for (unsigned i = 0; i < 15 && mt.free_nodes; i++) {
          struct robdd_s *extra = mt.free_nodes;
          mt.free_nodes = mt_next(extra);
          mt_set_next(extra, worker->local_free);
          worker->local_free = extra;
        }
      pthread_mutex_unlock(&mt.slab_lock);
      return n;
    }
    pthread_mutex_unlock(&mt.slab_lock);
    struct mt_slab *s = mt_try_alloc(sizeof(*s), 0);
    if (s) {
      for (unsigned i = 0; i < MT_SLAB_N; i++)
        atomic_init(&s->nodes[i].nref_var, 0);
      pthread_mutex_lock(&mt.slab_lock);
      s->next = mt.slabs;
      mt.slabs = s;
      for (unsigned i = 1; i < MT_SLAB_N; i++) {
        mt_set_next(&s->nodes[i], mt.free_nodes);
        mt.free_nodes = &s->nodes[i];
      }
      pthread_mutex_unlock(&mt.slab_lock);
      return &s->nodes[0];
    }
    mt_recover(1);
  }
  return NULL;
}
static void mt_return_slot(struct robdd_s *n) {
  atomic_store(&n->nref_var, 0);
  pthread_mutex_lock(&mt.slab_lock);
  mt_set_next(n, mt.free_nodes);
  mt.free_nodes = n;
  pthread_mutex_unlock(&mt.slab_lock);
}
static inline void mt_candidate_init(struct robdd_s *node, unsigned var, mt_bdd high, mt_bdd low) {
  node->high_payload = high.r;
  node->low_payload = low.r;
  node->high_flags = high.flags & 3;
  node->low_flags = low.flags & 3;
  robdd_set_header(node, var, 1);
}
static mt_bdd mt_intern(unsigned var, mt_bdd high, mt_bdd low, unsigned neg,
                        struct mt_context *ctx) {
  uint64_t hash = mt_node_hash(var, high, low);
  struct mt_shard *s = &mt.shards[hash & (mt.segments - 1)];
  struct robdd_s *candidate = NULL;
  struct mt_worker_stats *worker = mt_worker_id ? &mt.worker_stats[mt_worker_id - 1] : NULL;
  uintptr_t *replacement = NULL;
  size_t replacement_cap = 0;
  uintptr_t fingerprint = (uintptr_t)(hash >> 61);
  for (;;) {
    mt_safe();
    mt_lock(s);
    ++s->make_calls;
    struct mt_unique *u = &s->unique;
    size_t k = u->cap ? (hash >> mt.segment_shift) & (u->cap - 1) : 0, probes = 0;
    while (u->cap && u->slots[k]) {
      uintptr_t slot = u->slots[k];
      ++probes;
      if ((slot & MT_UNIQUE_TAG_MASK) == fingerprint) {
        struct robdd_s *n = mt_unique_node(slot);
        if (robdd_var(n) == (int)var && mt_eq(robdd_high(n), high) && mt_eq(robdd_low(n), low)) {
          mt_bdd out = {.r.binary = n, .i = binary, .not = neg};
          mt_pin(out);
          ++s->unique_hits;
          s->probes += probes;
          if (probes > s->max_probe)
            s->max_probe = probes;
          pthread_mutex_unlock(&s->lock);
          if (candidate) {
            robdd_set_refcount(candidate, 0);
            mt_return_slot(candidate);
            atomic_fetch_add(&mt.duplicate, 1);
          }
          mt_free(replacement);
          return out;
        }
      }
      k = (k + 1) & (u->cap - 1);
    }
    s->probes += probes;
    if (probes > s->max_probe)
      s->max_probe = probes;
    /* A local slot and UID are already reserved and charged. When this
       table has room, creation is bounded and needs no allocation, global
       lock or safepoint. Keep the lookup lock until publishing the node. */
    if (!candidate && worker && worker->local_free && worker->uid_next < worker->uid_end &&
        u->cap && (u->count + 1) * 4 < u->cap * 3) {
      candidate = worker->local_free;
      worker->local_free = mt_next(candidate);
      mt_candidate_init(candidate, var, high, low);
      candidate->uid = worker->uid_next++;
      if (mt_metrics_active)
        ++mt.worker_metrics[mt_worker_id - 1].local_interned;
    }
    if (!candidate) {
      pthread_mutex_unlock(&s->lock);
      candidate = mt_slot();
      if (!candidate)
        break;
      mt_candidate_init(candidate, var, high, low);
      /* The candidate is pinned and fully initialized before a possible GC.
         It is not interned yet, so give it an identity before any safepoint. */
      if (worker && worker->uid_next < worker->uid_end)
        candidate->uid = worker->uid_next++;
      else {
        pthread_mutex_lock(&mt.slab_lock);
        if (mt.next_uid > UINT32_MAX - 256) {
          pthread_mutex_unlock(&mt.slab_lock);
          break;
        }
        if (worker) {
          worker->uid_next = mt.next_uid + 2;
          worker->uid_end = mt.next_uid + 257;
          candidate->uid = mt.next_uid + 1;
          mt.next_uid += 256;
        } else
          candidate->uid = ++mt.next_uid;
        pthread_mutex_unlock(&mt.slab_lock);
      }
      continue;
    }
    if (!u->cap || (u->count + 1) * 4 >= u->cap * 3) {
      size_t need = u->cap ? u->cap * 2 : 16;
      if (replacement_cap < need) {
        pthread_mutex_unlock(&s->lock);
        mt_free(replacement);
        if (need > SIZE_MAX / sizeof(*replacement))
          break;
        replacement = mt_alloc(need * sizeof(*replacement));
        replacement_cap = need;
        if (!replacement)
          break;
        continue;
      }
      for (size_t j = 0; j < u->cap; j++)
        if (u->slots[j]) {
          struct robdd_s *n = mt_unique_node(u->slots[j]);
          size_t pos =
              (mt_node_hash(robdd_var(n), robdd_high(n), robdd_low(n)) >> mt.segment_shift) &
              (replacement_cap - 1);
          while (replacement[pos])
            pos = (pos + 1) & (replacement_cap - 1);
          replacement[pos] = u->slots[j];
        }
      uintptr_t *old = u->slots;
      u->slots = replacement;
      u->cap = replacement_cap;
      replacement = NULL;
      replacement_cap = 0;
      k = (hash >> mt.segment_shift) & (u->cap - 1);
      while (u->slots[k])
        k = (k + 1) & (u->cap - 1);
      candidate->high_flags |= MT_PUBLISHED;
      u->slots[k] = mt_unique_pack(candidate, hash);
      ++u->count;
      ++s->inserts;
      pthread_mutex_unlock(&s->lock);
      mt_free(old);
    } else {
      candidate->high_flags |= MT_PUBLISHED;
      u->slots[k] = mt_unique_pack(candidate, hash);
      ++u->count;
      ++s->inserts;
      pthread_mutex_unlock(&s->lock);
    }
    mt_free(replacement);
    return (mt_bdd){.r.binary = candidate, .i = binary, .not = neg};
  }
  if (candidate) {
    robdd_set_refcount(candidate, 0);
    mt_return_slot(candidate);
  }
  mt_free(replacement);
  atomic_store(&ctx->failed, 1);
  return mt_table(0);
}
/* A deleted slot preserves probing chains, but can be reused after checking
   the rest of the chain for an existing key. Always bound the probe: context
   eviction can leave a generation containing only tombstones. */
static size_t mt_gen_pos(struct mt_generation *g, const struct mt_key *key, uint64_t h) {
  size_t k = (h >> mt.segment_shift) & (g->cap - 1), deleted = g->cap;
  for (size_t probes = 0; probes < g->cap; ++probes, k = (k + 1) & (g->cap - 1)) {
    struct mt_entry *entry = &g->slots[k];
    if (!entry->used)
      return deleted < g->cap ? deleted : k;
    if (entry->used == 1 && mt_entry_matches(entry, key, h))
      return k;
    if (entry->used == 2 && deleted == g->cap)
      deleted = k;
  }
  return deleted;
}
