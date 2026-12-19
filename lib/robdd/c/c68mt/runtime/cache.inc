static void mt_gen_add(struct mt_generation *g, const struct mt_key *key, uint64_t h,
                       mt_bdd result) {
  size_t k = mt_gen_pos(g, key, h);
  if (!g->slots[k].used) {
    mt_bdd retained = mt_copy(result);
    g->slots[k] = (struct mt_entry){.a = key->a,
                                    .b = key->b,
                                    .hash = h,
                                    .tags = key->tags,
                                    .result_payload = retained.r,
                                    .result_flags = retained.flags & 3,
                                    .used = 1};
    ++g->count;
  }
}
/* Transfer an existing cache reference. The caller retires only the source
   storage (rehash), or leaves a tombstone (promotion), never unpins it. */
static void mt_gen_move(struct mt_generation *g, const struct mt_entry *source) {
  /* Rehash and promotion both prove that this key is absent. Transfer the
     entry and its reference using its saved hash, without recomputing a key. */
  size_t k = (source->hash >> mt.segment_shift) & (g->cap - 1);
  while (g->slots[k].used)
    k = (k + 1) & (g->cap - 1);
  g->slots[k] = *source;
  ++g->count;
}
static int mt_cache_find_hashed(const struct mt_key *key, uint64_t h, mt_bdd *out) {
  struct mt_shard *s = &mt.shards[h & (mt.segments - 1)];
  struct mt_cache *c = &s->cache[key->op];
  mt_cache_lock(c);
  if (c->recent.cap) {
    size_t k = mt_gen_pos(&c->recent, key, h);
    if (c->recent.slots[k].used == 1) {
      *out = mt_copy(mt_entry_result(&c->recent.slots[k]));
      ++c->hits_new;
      pthread_mutex_unlock(&c->lock);
      return 1;
    }
  }
  if (c->old.cap) {
    size_t k = mt_gen_pos(&c->old, key, h);
    if (c->old.slots[k].used == 1) {
      *out = mt_copy(mt_entry_result(&c->old.slots[k]));
      ++c->hits_old;
      /* Tombstones preserve old probing chains after a promotion. */
      if (c->recent.cap && (c->recent.count + 1) * 4 < c->recent.cap * 3) {
        mt_gen_move(&c->recent, &c->old.slots[k]);
        ++c->promotions;
        c->old.slots[k].used = 2;
        --c->old.count;
      }
      pthread_mutex_unlock(&c->lock);
      return 1;
    }
  }
  ++c->misses;
  pthread_mutex_unlock(&c->lock);
  return 0;
}
static void mt_cache_insert_hashed(const struct mt_key *key, uint64_t h, mt_bdd result) {
  /* As in C68's result_cache_insert68: a failed computation may have returned
     a placeholder false value. It must never become a persistent cache hit. */
  if (mt_current_context && atomic_load(&mt_current_context->failed))
    return;
  struct mt_shard *s = &mt.shards[h & (mt.segments - 1)];
  struct mt_cache *c = &s->cache[key->op];
  mt_cache_lock(c);
  if (c->recent.cap && (c->recent.count + 1) * 4 < c->recent.cap * 3) {
    mt_gen_add(&c->recent, key, h, result);
    pthread_mutex_unlock(&c->lock);
    return;
  }
  size_t cap = c->recent.cap ? c->recent.cap * 2 : 16;
  pthread_mutex_unlock(&c->lock);
  pthread_mutex_lock(&mt.memory_lock);
  size_t reserve = mt.limit / 10,
         remaining = mt.used + reserve < mt.limit ? mt.limit - mt.used - reserve : 0;
  pthread_mutex_unlock(&mt.memory_lock);
  struct mt_entry *slots = NULL;
  if (cap <= SIZE_MAX / sizeof(*slots) &&
      cap * sizeof(*slots) + sizeof(union mt_header) <= remaining / 8)
    slots = mt_try_alloc(cap * sizeof(*slots), 1);
  if (!slots) {
    /* Reaching a growth target is not itself global memory pressure. Reserve
       a small generation for local rotation before requesting a world stop. */
    cap = 16;
    slots = mt_try_alloc(cap * sizeof(*slots), 1);
    /* Old-only recovery is useful only while old storage remains attached.
       Escalation to a complete collection is separately bounded below. */
    if (!slots && atomic_load(&mt.old_generations)) {
      mt_recover(0);
      slots = mt_try_alloc(cap * sizeof(*slots), 1);
    }
    if (!slots && atomic_load_explicit(&mt.recovery_progress_bytes, memory_order_relaxed) >=
                      atomic_load_explicit(&mt.cache_gc_retry_after, memory_order_relaxed)) {
      /* Recent generations can retain most reclaimable nodes even when no
         old generation exists. Escalate only after the minimum rotation
         buffer still cannot be reserved, never for a failed growth target. */
      mt_recover(2);
      slots = mt_try_alloc(cap * sizeof(*slots), 1);
    }
    if (!slots)
      return;
  }
  mt_cache_lock(c);
  if (c->recent.cap && (c->recent.count + 1) * 4 < c->recent.cap * 3) {
    mt_gen_add(&c->recent, key, h, result);
    pthread_mutex_unlock(&c->lock);
    mt_free(slots);
    return;
  }
  struct mt_generation retired = {0};
  int transferred = 0;
  if (cap > c->recent.cap) {
    atomic_fetch_add_explicit(&mt.recovery_progress_bytes,
                              (cap - c->recent.cap) * sizeof(struct mt_entry),
                              memory_order_relaxed);
    struct mt_generation grown = {.slots = slots, .cap = cap};
    for (size_t i = 0; i < c->recent.cap; i++)
      if (c->recent.slots[i].used == 1) {
        struct mt_entry *e = &c->recent.slots[i];
        mt_gen_move(&grown, e);
      }
    retired = c->recent;
    c->recent = grown;
    /* The new generation owns every moved reference before unlocking. GC may
       run while freeing retired storage; it must never unpin these twice. */
    transferred = 1;
  } else {
    retired = c->old;
    mt_cache_set_old(c, c->recent);
    c->recent = (struct mt_generation){.slots = slots, .cap = cap};
    ++c->rotations;
    c->evictions += retired.count;
  }
  mt_gen_add(&c->recent, key, h, result);
  pthread_mutex_unlock(&c->lock);
  if (transferred)
    mt_free(retired.slots);
  else
    mt_drop_generation(&retired);
}
/* One-shot callers (preflights and native probes) do not retain a hash.
   Recursive bodies use the hashed forms to reuse it through insertion. */
static int mt_cache_find(const struct mt_key *key, mt_bdd *out) {
  return mt_cache_find_hashed(key, mt_key_hash(key), out);
}
static void mt_cache_insert(const struct mt_key *key, mt_bdd result) {
  mt_cache_insert_hashed(key, mt_key_hash(key), result);
}
/* The external caller holds this operation's entry_lock until all its
   native tasks have joined. Other caches and the unique table keep running. */
static void mt_cache_context_prepare(unsigned op, const struct mt_context *ctx) {
  assert(op > MT_CACHE_AND && op < MT_CACHE_COUNT);
  struct mt_cache_context *previous = &mt.cache_context[op - 1];
  unsigned words = 4;
  for (size_t i = 0; i < ctx->selected_count; ++i)
    if ((unsigned)ctx->selected[i] < 65536 && (unsigned)ctx->selected[i] / 64 + 1 > words)
      words = (unsigned)ctx->selected[i] / 64 + 1;
  if (op == MT_CACHE_EXISTS_FLIP && ctx->flip_words > words)
    words = ctx->flip_words;
  uint64_t vars[1024], flip[1024];
  memset(vars, 0, words * sizeof(*vars));
  memset(flip, 0, words * sizeof(*flip));
  memcpy(vars, ctx->vars, sizeof(ctx->vars));
  for (size_t i = 0; i < ctx->selected_count; ++i)
    if ((unsigned)ctx->selected[i] < 65536)
      vars[ctx->selected[i] / 64] |= UINT64_C(1) << (ctx->selected[i] % 64);
  if (op == MT_CACHE_EXISTS_FLIP) {
    memcpy(flip, ctx->flip, sizeof(ctx->flip));
    if (ctx->wide_flip && ctx->flip_words > 4)
      memcpy(flip + 4, ctx->wide_flip + 4, (ctx->flip_words - 4) * sizeof(*flip));
  }
  ++previous->comparisons;
  if (previous->valid && previous->words == words &&
      !memcmp(previous->vars, vars, words * sizeof(*vars)) &&
      (op != MT_CACHE_EXISTS_FLIP || !memcmp(previous->flip, flip, words * sizeof(*flip))))
    return;
  uint64_t started = mt_now(), cleared = 0;
  for (unsigned i = 0; i < mt.segments; i++) {
    mt_safe();
    struct mt_cache *cache = &mt.shards[i].cache[op];
    mt_cache_lock(cache);
    struct mt_generation recent = cache->recent, old = cache->old;
    cache->recent = (struct mt_generation){0};
    mt_cache_set_old(cache, (struct mt_generation){0});
    cache->evictions += recent.count + old.count;
    cleared += recent.count + old.count;
    pthread_mutex_unlock(&cache->lock);
    mt_drop_generation(&recent);
    mt_drop_generation(&old);
  }
  memcpy(previous->vars, vars, words * sizeof(*vars));
  previous->words = words;
  if (op == MT_CACHE_EXISTS_FLIP)
    memcpy(previous->flip, flip, words * sizeof(*flip));
  previous->valid = 1;
  ++previous->changes;
  previous->cleared_entries += cleared;
  previous->clear_ns += mt_now() - started;
}
