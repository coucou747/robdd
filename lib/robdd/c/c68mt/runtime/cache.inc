static void mt_gen_add(struct mt_generation *g, const struct mt_key *key, uint64_t h,
                       mt_bdd result) {
  size_t k = mt_gen_pos(g, key, h);
  if (k < g->cap && g->slots[k].used != 1) {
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
  while (g->slots[k].used == 1)
    k = (k + 1) & (g->cap - 1);
  g->slots[k] = *source;
  ++g->count;
}
/* Recent generations accept insertions after context eviction. Close the
   probing chain instead of accumulating tombstones which the live-entry load
   factor cannot see. Move references, without acquiring or releasing them. */
static void mt_gen_erase_recent(struct mt_generation *g, size_t hole) {
  assert(g->slots[hole].used == 1 && g->count < g->cap);
  mt_unpin(mt_entry_result(&g->slots[hole]));
  --g->count;
  size_t mask = g->cap - 1;
  for (size_t next = (hole + 1) & mask; g->slots[next].used; next = (next + 1) & mask) {
    assert(g->slots[next].used == 1);
    size_t home = (g->slots[next].hash >> mt.segment_shift) & mask;
    if (((hole - home) & mask) < ((next - home) & mask)) {
      g->slots[hole] = g->slots[next];
      hole = next;
    }
  }
  memset(&g->slots[hole], 0, sizeof(g->slots[hole]));
}
static int mt_cache_find_hashed(const struct mt_key *key, uint64_t h, mt_bdd *out) {
  if (key->op && (key->tags >> 4) == MT_CONTEXT_DISABLED)
    return 0;
  struct mt_shard *s = &mt.shards[h & (mt.segments - 1)];
  struct mt_cache *c = &s->cache[key->op];
  mt_cache_lock(c);
  if (c->recent.cap) {
    size_t k = mt_gen_pos(&c->recent, key, h);
    if (k < c->recent.cap && c->recent.slots[k].used == 1) {
      *out = mt_copy(mt_entry_result(&c->recent.slots[k]));
      ++c->hits_new;
      pthread_mutex_unlock(&c->lock);
      return 1;
    }
  }
  if (c->old.cap) {
    size_t k = mt_gen_pos(&c->old, key, h);
    if (k < c->old.cap && c->old.slots[k].used == 1) {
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
  if (key->op && (key->tags >> 4) == MT_CONTEXT_DISABLED)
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
/* Compare the complete masks, including zero extension. The first
   differing axis is the exclusive upper bound of a reusable suffix. */
static unsigned mt_context_difference(const struct mt_context_slot *a,
                                      const struct mt_context_slot *b, unsigned masks) {
  unsigned words = a->words > b->words ? a->words : b->words;
  for (unsigned w = 0; w < words; ++w) {
    uint64_t delta = 0;
    for (unsigned m = 0; m < masks; ++m)
      delta |= (w < a->words ? a->bits[m * a->capacity + w] : 0) ^
               (w < b->words ? b->bits[m * b->capacity + w] : 0);
    if (delta)
      return w * 64 + (unsigned)__builtin_ctzll(delta);
  }
  return 65536;
}
static void mt_context_activate(struct mt_cache_context *cache, unsigned index, unsigned masks) {
  unsigned extent = 0;
  cache->prefix_count = 0;
  for (unsigned i = 0; i < index; ++i) {
    if (!cache->slots[i].bits)
      continue;
    unsigned end = mt_context_difference(&cache->slots[index], &cache->slots[i], masks);
    if (end > extent) {
      unsigned p = cache->prefix_count++;
      cache->prefix_end[p] = end;
      cache->prefix_slot[p] = i + 1;
      extent = end;
    }
  }
  unsigned p = 0;
  for (unsigned top = 0; top < 256; ++top) {
    while (p < cache->prefix_count && cache->prefix_end[p] <= top)
      ++p;
    cache->low_context[top] = p < cache->prefix_count ? cache->prefix_slot[p] : index + 1;
  }
  atomic_store_explicit(&cache->active, index + 1, memory_order_relaxed);
}
static uint64_t mt_context_evict(unsigned op, unsigned victim) {
  uint64_t cleared = 0;
  for (unsigned i = 0; i < mt.segments; i++) {
    mt_safe();
    struct mt_cache *cache = &mt.shards[i].cache[op];
    mt_cache_lock(cache);
    struct mt_generation *generations[] = {&cache->recent, &cache->old};
    for (unsigned j = 0; j < 2; j++) {
      struct mt_generation *generation = generations[j];
      for (size_t k = 0; k < generation->cap;) {
        struct mt_entry *entry = &generation->slots[k];
        if (entry->used == 1 && (entry->tags >> 4) == victim + 1) {
          if (!j)
            mt_gen_erase_recent(generation, k);
          else {
            mt_unpin(mt_entry_result(entry));
            entry->used = 2;
            --generation->count;
          }
          ++cache->evictions;
          ++cleared;
          if (!j)
            continue;
        }
        ++k;
      }
      if (!generation->count && generation->cap)
        memset(generation->slots, 0, generation->cap * sizeof(*generation->slots));
    }
    pthread_mutex_unlock(&cache->lock);
  }
  return cleared;
}
/* The entry gate protects descriptors and the prefix map until every worker
   has joined. Allocation failure disables only contextual cache admissions. */
static void mt_cache_context_prepare(unsigned op, const struct mt_context *ctx) {
  assert(op > MT_CACHE_AND && op < MT_CACHE_COUNT);
  struct mt_cache_context *cache = &mt.cache_context[op - 1];
  unsigned masks = op == MT_CACHE_ASSIGN ? 3 : op == MT_CACHE_EXISTS_FLIP ? 2 : 1;
  unsigned words = 4;
  for (size_t i = 0; i < ctx->selected_count; ++i)
    if ((unsigned)ctx->selected[i] < 65536 && (unsigned)ctx->selected[i] / 64 + 1 > words)
      words = (unsigned)ctx->selected[i] / 64 + 1;
  if (masks == 2 && ctx->flip_words > words)
    words = ctx->flip_words;
  if (masks == 3 && ctx->fixed_words > words)
    words = ctx->fixed_words;
  uint64_t bits[3072];
  memset(bits, 0, masks * words * sizeof(*bits));
  memcpy(bits, ctx->vars, sizeof(ctx->vars));
  for (size_t i = 0; i < ctx->selected_count; ++i)
    if ((unsigned)ctx->selected[i] < 65536)
      bits[ctx->selected[i] / 64] |= UINT64_C(1) << (ctx->selected[i] % 64);
  if (masks == 2) {
    memcpy(bits + words, ctx->flip, sizeof(ctx->flip));
    if (ctx->wide_flip && ctx->flip_words > 4)
      memcpy(bits + words + 4, ctx->wide_flip + 4, (ctx->flip_words - 4) * sizeof(*bits));
  }
  if (masks == 3) {
    memcpy(bits + words, ctx->fixed_mask, ctx->fixed_words * sizeof(*bits));
    memcpy(bits + 2 * words, ctx->fixed_values, ctx->fixed_words * sizeof(*bits));
  }
  /* Trim the mask to the last nonzero word, including for sparse wide axes. */
  unsigned used = words;
  while (used > 1 && !bits[used - 1] && (masks == 1 || !bits[words + used - 1]) &&
         (masks < 3 || !bits[2 * words + used - 1]))
    --used;
  struct mt_context_slot candidate = {.bits = bits, .words = used, .capacity = words};
  ++cache->comparisons;
  if (!cache->capacity)
    cache->capacity = MT_CONTEXT_INITIAL;
  unsigned victim = 0, empty = MT_CONTEXT_SLOTS;
  for (unsigned i = 0; i < cache->capacity; ++i) {
    struct mt_context_slot *slot = &cache->slots[i];
    if (!slot->bits) {
      if (empty == MT_CONTEXT_SLOTS)
        empty = i;
      continue;
    }
    if (mt_context_difference(slot, &candidate, masks) == 65536) {
      slot->touched = ++cache->clock;
      if (atomic_load_explicit(&cache->active, memory_order_relaxed) != i + 1)
        mt_context_activate(cache, i, masks);
      return;
    }
    if (!cache->slots[victim].bits || slot->touched < cache->slots[victim].touched)
      victim = i;
  }
  size_t budget = mt.limit / 100;
  if (budget > 16u * 1024 * 1024)
    budget = 16u * 1024 * 1024;
  budget /= MT_CACHE_COUNT - 1;
  size_t bytes = masks * used * sizeof(*bits) + sizeof(union mt_header);
  if (empty == MT_CONTEXT_SLOTS && cache->capacity < MT_CONTEXT_SLOTS &&
      cache->bytes <= budget && bytes <= budget - cache->bytes) {
    empty = cache->capacity;
    cache->capacity *= 2;
  }
  unsigned index = empty != MT_CONTEXT_SLOTS ? empty : victim;
  struct mt_context_slot *slot = &cache->slots[index];
  uint64_t *storage = slot->bits;
  if (!storage || slot->capacity < used) {
    if (cache->bytes > budget || bytes > budget - cache->bytes ||
        !(storage = mt_try_alloc(masks * used * sizeof(*bits), 1))) {
      /* When growth is refused, try reusing the least-recent descriptor
         without allocating another bitmap. */
      index = victim;
      slot = &cache->slots[index];
      storage = slot->bits;
      if (!storage || slot->capacity < used) {
        ++cache->refused;
        atomic_store_explicit(&cache->active, MT_CONTEXT_DISABLED, memory_order_relaxed);
        return;
      }
    }
  }
  uint64_t started = mt_now();
  if (slot->bits) {
    cache->cleared_entries += mt_context_evict(op, index);
    ++cache->replacements;
  } else
    ++cache->count;
  if (storage != slot->bits) {
    if (slot->bits) {
      cache->bytes -= masks * slot->capacity * sizeof(*bits) + sizeof(union mt_header);
      mt_free(slot->bits);
    }
    slot->bits = storage;
    slot->capacity = used;
    cache->bytes += bytes;
  }
  for (unsigned m = 0; m < masks; ++m)
    memcpy(storage + m * slot->capacity, bits + m * words, used * sizeof(*bits));
  slot->words = used;
  slot->touched = ++cache->clock;
  ++cache->changes;
  cache->clear_ns += mt_now() - started;
  mt_context_activate(cache, index, masks);
}
