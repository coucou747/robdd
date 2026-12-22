static void mt_enter(void) {
  if (mt_entered++)
    return;
  mt_metrics_active = mt.metrics_enabled;
  pthread_mutex_lock(&mt.world_lock);
  while (mt.collecting)
    pthread_cond_wait(&mt.world_cond, &mt.world_lock);
  ++mt.active;
  pthread_mutex_unlock(&mt.world_lock);
}
static void mt_leave(void) {
  assert(mt_entered);
  if (--mt_entered)
    return;
  pthread_mutex_lock(&mt.world_lock);
  --mt.active;
  /* Only a collecting/snapshot coordinator can be waiting for active==0. */
  if (mt.collecting && !mt.active)
    pthread_cond_broadcast(&mt.world_cond);
  pthread_mutex_unlock(&mt.world_lock);
}
static void mt_safe(void) {
  mt_deadline_poll(mt_current_context, 0);
  assert(mt_entered);
  if (!atomic_load_explicit(&mt.collecting, memory_order_acquire))
    return;
  pthread_mutex_lock(&mt.world_lock);
  if (mt.collecting) {
    --mt.active;
    pthread_cond_broadcast(&mt.world_cond);
    while (mt.collecting)
      pthread_cond_wait(&mt.world_cond, &mt.world_lock);
    ++mt.active;
  }
  pthread_mutex_unlock(&mt.world_lock);
}
static void mt_reclaimable_update(struct mt_reclaimable *entry, int add) {
  for (;;) {
    mt_safe();
    pthread_mutex_lock(&mt.world_lock);
    if (!mt.collecting)
      break;
    pthread_mutex_unlock(&mt.world_lock);
  }
  if (add) {
    entry->next = mt.reclaimables;
    mt.reclaimables = entry;
  } else {
    struct mt_reclaimable **link = &mt.reclaimables;
    while (*link && *link != entry)
      link = &(*link)->next;
    assert(*link == entry);
    *link = entry->next;
  }
  pthread_mutex_unlock(&mt.world_lock);
}
union mt_header {
  size_t bytes;
  max_align_t align;
};
static void *mt_try_alloc_mode(size_t bytes, int optional, int clear) {
  if (bytes > SIZE_MAX - sizeof(union mt_header))
    return NULL;
  size_t n = bytes + sizeof(union mt_header);
  pthread_mutex_lock(&mt.memory_lock);
  size_t ceiling = optional ? mt.limit - mt.limit / 10 : mt.limit;
  if (n > ceiling || mt.used > ceiling - n || (optional && n > (ceiling - mt.used) / 8)) {
    ++mt.refused;
    pthread_mutex_unlock(&mt.memory_lock);
    return NULL;
  }
  mt.used += n;
  if (mt.used > mt.peak)
    mt.peak = mt.used;
  pthread_mutex_unlock(&mt.memory_lock);
  union mt_header *h = clear ? calloc(1, n) : malloc(n);
  if (!h) {
    pthread_mutex_lock(&mt.memory_lock);
    mt.used -= n;
    ++mt.refused;
    pthread_mutex_unlock(&mt.memory_lock);
    return NULL;
  }
  h->bytes = n;
  if (!optional)
    atomic_fetch_add_explicit(&mt.recovery_progress_bytes, n, memory_order_relaxed);
  return h + 1;
}
static void *mt_try_alloc(size_t bytes, int optional) {
  return mt_try_alloc_mode(bytes, optional, 1);
}
static void mt_free(void *p) {
  if (!p)
    return;
  union mt_header *h = (union mt_header *)p - 1;
  size_t n = h->bytes;
  free(h);
  pthread_mutex_lock(&mt.memory_lock);
  assert(mt.used >= n);
  mt.used -= n;
  pthread_mutex_unlock(&mt.memory_lock);
}
static void mt_drop_generation(struct mt_generation *g) {
  for (size_t i = 0; i < g->cap; i++)
    if (g->slots[i].used == 1)
      mt_unpin(mt_entry_result(&g->slots[i]));
  mt_free(g->slots);
  memset(g, 0, sizeof(*g));
}
/* Caller holds the cache lock, or all mutators are stopped. Detached storage
   is no longer globally reclaimable, even if its owner has not freed it yet. */
static void mt_cache_set_old(struct mt_cache *cache, struct mt_generation generation) {
  if (!cache->old.cap && generation.cap)
    atomic_fetch_add(&mt.old_generations, 1);
  else if (cache->old.cap && !generation.cap) {
    size_t previous = atomic_fetch_sub(&mt.old_generations, 1);
    assert(previous);
  }
  cache->old = generation;
}
/* Stop-the-world pointer reversal: constant space, no allocation during GC.
   Bit 4 records which edge temporarily holds the parent. Every edge is restored. */
static void mt_mark(struct robdd_s *n) {
  struct robdd_s *parent = NULL, *child;
  if (!n || mt_marked(n))
    return;
enter:
  n->high_flags |= MT_MARK;
  if ((n->high_flags & 1) == binary && !mt_marked(n->high_payload.binary)) {
    child = n->high_payload.binary;
    n->high_payload.binary = parent;
    parent = n;
    n = child;
    goto enter;
  }
low:
  if ((n->low_flags & 1) == binary && !mt_marked(n->low_payload.binary)) {
    child = n->low_payload.binary;
    n->low_payload.binary = parent;
    n->high_flags |= 16;
    parent = n;
    n = child;
    goto enter;
  }
ascend:
  if (!parent)
    return;
  child = n;
  n = parent;
  if (n->high_flags & 16) {
    parent = n->low_payload.binary;
    n->low_payload.binary = child;
    n->high_flags &= (uint8_t)~16;
    goto ascend;
  }
  parent = n->high_payload.binary;
  n->high_payload.binary = child;
  goto low;
}
/* All mutators are parked. GC never allocates and never needs segment locks. */
static void mt_collect_world(int full) {
  uint64_t started = mt_now();
  size_t before;
  pthread_mutex_lock(&mt.memory_lock);
  before = mt.used;
  pthread_mutex_unlock(&mt.memory_lock);
  for (unsigned s = 0; s < mt.segments; s++)
    for (unsigned c = 0; c < MT_CACHE_COUNT; c++) {
      struct mt_cache *cache = &mt.shards[s].cache[c];
      struct mt_generation old = cache->old;
      cache->evictions += old.count;
      mt_cache_set_old(cache, (struct mt_generation){0});
      mt_drop_generation(&old);
      if (full) {
        cache->evictions += cache->recent.count;
        mt_drop_generation(&cache->recent);
      }
    }
  assert(!atomic_load(&mt.old_generations));
  ++mt.purges_old;
  if (full)
    ++mt.purges_new;
  if (full) {
    /* An operation may resume using keys made before this GC. Keep its
       descriptors until its entry gate is released. Idle descriptors have
       no result entries left after a full purge and can be freed outright. */
    for (unsigned op = 0; op < MT_CACHE_COUNT - 1; ++op) {
      struct mt_cache_context *cache = &mt.cache_context[op];
      if (!pthread_mutex_trylock(&cache->entry_lock)) {
        for (unsigned i = 0; i < cache->capacity; ++i) {
          mt_free(cache->slots[i].bits);
          cache->slots[i] = (struct mt_context_slot){0};
        }
        cache->bytes = 0;
        cache->capacity = cache->count = cache->prefix_count = 0;
        atomic_store_explicit(&cache->active, 0, memory_order_relaxed);
        pthread_mutex_unlock(&cache->entry_lock);
      }
    }
    for (struct mt_reclaimable *memo = mt.reclaimables; memo; memo = memo->next)
      memo->purge(memo);
    for (struct mt_slab *s = mt.slabs; s; s = s->next)
      for (unsigned i = 0; i < MT_SLAB_N; i++) {
        struct robdd_s *n = &s->nodes[i];
        if (mt_used(n) && robdd_refcount(n))
          mt_mark(n);
      }
    /* Rebuild in place: no allocation, no lost canonical nodes. */
    for (unsigned i = 0; i < mt.segments; i++) {
      struct mt_unique *u = &mt.shards[i].unique;
      if (u->cap)
        memset(u->slots, 0, u->cap * sizeof(*u->slots));
      u->count = 0;
    }
    mt.free_nodes = NULL;
    for (unsigned w = 0; w < mt.workers; w++)
      mt.worker_stats[w].local_free = NULL;
    struct mt_slab **link = &mt.slabs;
    while (*link) {
      struct mt_slab *s = *link;
      unsigned live = 0;
      for (unsigned i = 0; i < MT_SLAB_N; i++)
        if (mt_used(&s->nodes[i]) && mt_marked(&s->nodes[i]))
          ++live;
      if (!live) {
        *link = s->next;
        mt_free(s);
        continue;
      }
      for (unsigned i = 0; i < MT_SLAB_N; i++) {
        struct robdd_s *n = &s->nodes[i];
        if (mt_used(n) && mt_marked(n)) {
          n->high_flags &= ~MT_MARK;
          if (!mt_published(n))
            continue; /* pinned reservation, not published yet */
          uint64_t h = mt_node_hash(robdd_var(n), robdd_high(n), robdd_low(n));
          struct mt_unique *u = &mt.shards[h & (mt.segments - 1)].unique;
          size_t k = (h >> mt.segment_shift) & (u->cap - 1);
          while (u->slots[k])
            k = (k + 1) & (u->cap - 1);
          u->slots[k] = mt_unique_pack(n, h);
          ++u->count;
        } else {
          atomic_store(&n->nref_var, 0);
          mt_set_next(n, mt.free_nodes);
          mt.free_nodes = n;
        }
      }
      link = &s->next;
    }
    for (unsigned i = 0; i < mt.segments; i++) {
      struct mt_unique *u = &mt.shards[i].unique;
      if (!u->count) {
        mt_free(u->slots);
        memset(u, 0, sizeof(*u));
      }
    }
    ++mt.collections;
  }
  pthread_mutex_lock(&mt.memory_lock);
  mt.reclaimed += before - mt.used;
  pthread_mutex_unlock(&mt.memory_lock);
  mt.gc_ns += mt_now() - started;
}
/* 0: old generations; 1: mandatory/full GC; 2: optional cache-pressure GC. */
static void mt_recover(int mode) {
  assert(mt_entered);
  int full = mode != 0;
  for (;;) {
    pthread_mutex_lock(&mt.world_lock);
    if (mt.collecting) {
      uint64_t before = full ? mt.collections : mt.purges_old;
      /* A mandatory request upgrades a pending old-only recovery. A snapshot
         does not collect: after it completes, retry rather than report OOM. */
      if (full)
        mt.recovery_full = 1;
      --mt.active;
      pthread_cond_broadcast(&mt.world_cond);
      while (mt.collecting)
        pthread_cond_wait(&mt.world_cond, &mt.world_lock);
      ++mt.active;
      int fulfilled = (full ? mt.collections : mt.purges_old) != before;
      pthread_mutex_unlock(&mt.world_lock);
      if (fulfilled)
        return;
      continue;
    }
    if (mode == 2 && atomic_load_explicit(&mt.recovery_progress_bytes, memory_order_relaxed) <
                         atomic_load_explicit(&mt.cache_gc_retry_after, memory_order_relaxed)) {
      pthread_mutex_unlock(&mt.world_lock);
      return;
    }
    /* An optional cache allocation may remain impossible after a purge (the
       mandatory nodes can occupy its 10% reserve). Do not park every worker
       again for each insertion when no old storage remains to reclaim.
       Recheck under world_lock, after any concurrent recovery/snapshot. */
    if (!full && !atomic_load(&mt.old_generations)) {
      pthread_mutex_unlock(&mt.world_lock);
      return;
    }
    uint64_t pause_started = mt_now();
    mt.collecting = 1;
    mt.recovery_full = full;
    --mt.active;
    while (mt.active)
      pthread_cond_wait(&mt.world_cond, &mt.world_lock);
    mt.recovery_wait_ns += mt_now() - pause_started;
    mt_collect_world(mt.recovery_full);
    if (mt.recovery_full) {
      /* A cache that cannot be admitted even after GC must not repeatedly
         stop the world while pinned nodes still occupy the same budget.
         Growing caches can also rearm recovery when they refill this space.
         Mandatory allocation can still collect immediately when necessary. */
      uint64_t step = mt.limit / 100;
      if (step < 64 * 1024)
        step = 64 * 1024;
      uint64_t allocated = atomic_load_explicit(&mt.recovery_progress_bytes, memory_order_relaxed);
      atomic_store_explicit(&mt.cache_gc_retry_after,
                            allocated > UINT64_MAX - step ? UINT64_MAX : allocated + step,
                            memory_order_relaxed);
    }
    mt.recovery_pause_ns += mt_now() - pause_started;
    ++mt.active;
    mt.collecting = 0;
    pthread_cond_broadcast(&mt.world_cond);
    pthread_mutex_unlock(&mt.world_lock);
    return;
  }
}

static void *mt_alloc_mode(size_t n, int clear) {
  void *p = mt_try_alloc_mode(n, 0, clear);
  if (!p) {
    mt_recover(0);
    p = mt_try_alloc_mode(n, 0, clear);
  }
  if (!p) {
    mt_recover(1);
    p = mt_try_alloc_mode(n, 0, clear);
  }
  return p;
}
static void *mt_alloc(size_t n) {
  return mt_alloc_mode(n, 1);
}
/* Hash flags and reallocation buffers are initialized by their owner. */
static void *mt_alloc_uninitialized(size_t n) {
  return mt_alloc_mode(n, 0);
}
