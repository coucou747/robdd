void backend_68mt_collect(void) {
  pthread_mutex_lock(&mt.init_lock);
  if (mt.initialized) {
    mt_enter();
    mt_recover(1);
    mt_leave();
  }
  pthread_mutex_unlock(&mt.init_lock);
}
/* Stable snapshot layout: header followed by 16 counters per segment. */
size_t backend_68mt_stats(uint64_t *out, size_t capacity) {
  pthread_mutex_lock(&mt.init_lock);
  size_t n = 16 + (size_t)mt.segments * 16 + (size_t)mt.workers * 2 +
             (size_t)mt.segments * MT_CACHE_COUNT * 9 + 6 + 2 +
             (size_t)mt.segments * (1 + MT_CACHE_COUNT) * 3 +
             ((size_t)mt.workers + 1) * (MT_METRIC_COUNT + 2) + 4 * (MT_CACHE_COUNT - 1) + 3 +
             2 * mt.workers + 5 * (MT_CACHE_COUNT - 1) + 6;
  if (!out || capacity < n) {
    pthread_mutex_unlock(&mt.init_lock);
    return n;
  }
  mt_enter();
  pthread_mutex_lock(&mt.world_lock);
  /* Snapshot is a short stop-the-world pause, without purging caches. */
  while (mt.collecting) {
    pthread_mutex_unlock(&mt.world_lock);
    mt_safe();
    pthread_mutex_lock(&mt.world_lock);
  }
  mt.collecting = 1;
  mt.recovery_full = 0;
  --mt.active;
  while (mt.active)
    pthread_cond_wait(&mt.world_cond, &mt.world_lock);
  pthread_mutex_lock(&mt.memory_lock);
  out[0] = mt.used;
  out[1] = mt.peak;
  out[2] = mt.limit;
  out[3] = mt.refused;
  pthread_mutex_unlock(&mt.memory_lock);
  out[4] = mt.collections;
  out[5] = mt.purges_old;
  out[6] = mt.purges_new;
  out[7] = mt.gc_ns;
  out[8] = mt.reclaimed;
  out[9] = atomic_load(&mt.tasks);
  out[10] = atomic_load(&mt.helped);
  out[11] = atomic_load(&mt.duplicate);
  out[12] = atomic_load(&mt.operations);
  out[13] = mt.workers;
  out[14] = mt.segments;
  out[15] = 0;
  for (unsigned i = 0; i < mt.segments; i++) {
    struct mt_shard *s = &mt.shards[i];
    uint64_t *p = out + 16 + i * 16;
    p[0] = s->make_calls;
    p[1] = s->unique_hits;
    p[2] = s->inserts;
    p[3] = s->unique.count;
    p[4] = s->probes;
    p[5] = s->max_probe;
    p[6] = s->wait_ns;
    for (unsigned k = 7; k < 16; k++)
      p[k] = 0;
    for (unsigned c = 0; c < MT_CACHE_COUNT; c++) {
      struct mt_cache *cache = &s->cache[c];
      p[6] += cache->wait_ns;
      p[7] += cache->hits_new;
      p[8] += cache->hits_old;
      p[9] += cache->misses;
      p[10] += cache->promotions;
      p[11] += cache->rotations;
      p[12] += cache->evictions;
      p[13] += cache->recent.count;
      p[14] += cache->old.count;
      p[15] += (cache->recent.cap + cache->old.cap) * sizeof(struct mt_entry);
    }
    out[15] += s->unique.count;
  }
  for (unsigned i = 0; i < mt.workers; i++) {
    out[16 + mt.segments * 16 + i * 2] = mt.worker_stats[i].tasks;
    out[16 + mt.segments * 16 + i * 2 + 1] = mt.worker_stats[i].cpu_ns;
  }
  size_t base = 16 + (size_t)mt.segments * 16 + (size_t)mt.workers * 2;
  for (unsigned i = 0; i < mt.segments; i++)
    for (unsigned c = 0; c < MT_CACHE_COUNT; c++) {
      struct mt_cache *cache = &mt.shards[i].cache[c];
      uint64_t *p = out + base + (i * MT_CACHE_COUNT + c) * 9;
      p[0] = cache->hits_new;
      p[1] = cache->hits_old;
      p[2] = cache->misses;
      p[3] = cache->promotions;
      p[4] = cache->rotations;
      p[5] = cache->evictions;
      p[6] = cache->recent.count;
      p[7] = cache->old.count;
      p[8] = (cache->recent.cap + cache->old.cap) * sizeof(struct mt_entry);
    }
  base += (size_t)mt.segments * MT_CACHE_COUNT * 9;
  out[base] = out[base + 1] = 0;
  for (struct mt_slab *slab = mt.slabs; slab; slab = slab->next) {
    ++out[base];
    for (unsigned i = 0; i < MT_SLAB_N; i++)
      if (!mt_used(&slab->nodes[i]))
        ++out[base + 1];
  }
  out[base + 2] = out[base + 1] * sizeof(struct robdd_s);
  out[base + 3] = sizeof(struct robdd_s);
  out[base + 4] = mt.recovery_pause_ns;
  out[base + 5] = mt.recovery_wait_ns;
  base += 6;
  out[base++] = 5;
  out[base++] = mt.metrics_enabled;
  for (unsigned i = 0; i < mt.segments; i++) {
    struct mt_shard *shard = &mt.shards[i];
    out[base++] = shard->wait_ns;
    out[base++] = shard->lock_contentions;
    out[base++] = shard->max_wait_ns;
    for (unsigned op = 0; op < MT_CACHE_COUNT; op++) {
      struct mt_cache *cache = &shard->cache[op];
      out[base++] = cache->wait_ns;
      out[base++] = cache->lock_contentions;
      out[base++] = cache->max_wait_ns;
    }
  }
  /* Idle pool workers are outside the GC world: pool_lock protects their
     wait counters and lets snapshots include the currently open wait. */
  pthread_mutex_lock(&mt.pool_lock);
  uint64_t snapshot_now = mt_now();
  for (unsigned lane = 0; lane <= mt.workers; lane++) {
    struct mt_activity *activity = lane && mt.worker_metrics ? &mt.worker_metrics[lane - 1] : NULL;
    for (unsigned k = 0; k < MT_METRIC_COUNT; k++)
      out[base++] = lane ? (activity ? activity->counters[k] : 0)
                         : atomic_load_explicit(&mt.caller_metrics[k], memory_order_relaxed);
    out[base++] = activity ? activity->pool_waits : 0;
    out[base++] =
        activity
            ? activity->pool_wait_ns +
                  (activity->pool_wait_started ? snapshot_now - activity->pool_wait_started : 0)
            : 0;
  }
  pthread_mutex_unlock(&mt.pool_lock);
  for (unsigned op = 0; op < MT_CACHE_COUNT - 1; op++) {
    struct mt_cache_context *context = &mt.cache_context[op];
    out[base++] = context->comparisons;
    out[base++] = context->changes;
    out[base++] = context->cleared_entries;
    out[base++] = context->clear_ns;
  }
  out[base++] = (uint64_t)mt.socket_id;
  out[base++] = mt.socket_cores;
  out[base++] = mt.socket_cpus;
  for (unsigned w = 0; w < mt.workers; w++)
    out[base++] = (uint64_t)mt.worker_cpus[w];
  for (unsigned w = 0; w < mt.workers; w++)
    out[base++] = mt.worker_metrics ? mt.worker_metrics[w].local_interned : 0;
  for (unsigned op = 0; op < MT_CACHE_COUNT - 1; ++op) {
    struct mt_cache_context *context = &mt.cache_context[op];
    out[base++] = context->capacity;
    out[base++] = context->count;
    out[base++] = context->bytes;
    out[base++] = context->replacements;
    out[base++] = context->refused;
  }
  out[base++] = atomic_load(&mt.batch_calls);
  out[base++] = atomic_load(&mt.batch_sources);
  out[base++] = atomic_load(&mt.assign_calls);
  out[base++] = atomic_load(&mt.assign_except_calls);
  out[base++] = atomic_load(&mt.rename_calls);
  out[base++] = atomic_load(&mt.bounded_flip_calls);
  assert(base == n);
  ++mt.active;
  mt.collecting = 0;
  pthread_cond_broadcast(&mt.world_cond);
  pthread_mutex_unlock(&mt.world_lock);
  mt_leave();
  pthread_mutex_unlock(&mt.init_lock);
  return n;
}
