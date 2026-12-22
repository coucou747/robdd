/* Fused projection/assignment and general ordered transfer. Frame operands
   are borrowed from the pinned input roots; every computed value is owned.
   The explicit continuation stack also supports the full 16-bit universe. */
struct mt_project_key {
  uint64_t roots[4];
  unsigned tags;
};
struct mt_project_entry {
  struct mt_project_key key;
  mt_bdd result;
  int used;
};
struct mt_project_memo {
  struct mt_reclaimable reclaim;
  struct mt_project_entry *slots;
  size_t capacity, collisions, limit;
};
static void mt_project_purge(struct mt_reclaimable *reclaim) {
  struct mt_project_memo *memo = (struct mt_project_memo *)reclaim;
  for (size_t i = 0; i < memo->capacity; ++i)
    if (memo->slots[i].used)
      mt_unpin(memo->slots[i].result);
  mt_free(memo->slots);
  memo->slots = NULL;
  memo->capacity = memo->collisions = 0;
}
static struct mt_project_key mt_project_key(mt_bdd a, mt_bdd b, mt_bdd cube, mt_bdd known) {
  if (mt_tag(a) > mt_tag(b) || (mt_tag(a) == mt_tag(b) && mt_identity(a) > mt_identity(b))) {
    mt_bdd swap = a;
    a = b;
    b = swap;
  }
  return (struct mt_project_key){.roots = {mt_identity(a), mt_identity(b), mt_identity(cube),
                                            mt_identity(known)},
                                 .tags = mt_tag(a) | mt_tag(b) << 2 | mt_tag(cube) << 4 |
                                         mt_tag(known) << 6};
}
static uint64_t mt_project_hash(struct mt_project_key key) {
  return mt_mix(key.roots[0]) ^ mt_mix(key.roots[1] + 17) ^ mt_mix(key.roots[2] + 31) ^
         mt_mix(key.roots[3] + 47) ^ mt_mix(key.tags);
}
static int mt_project_equal(struct mt_project_key a, struct mt_project_key b) {
  return a.tags == b.tags && !memcmp(a.roots, b.roots, sizeof(a.roots));
}
static int mt_project_lookup(struct mt_project_memo *memo, struct mt_project_key key, mt_bdd *out) {
  if (!memo->capacity)
    return 0;
  struct mt_project_entry *entry = &memo->slots[mt_project_hash(key) & (memo->capacity - 1)];
  if (!entry->used || !mt_project_equal(entry->key, key))
    return 0;
  *out = mt_copy(entry->result);
  return 1;
}
static void mt_project_store(struct mt_project_memo *memo, struct mt_project_key key, mt_bdd value) {
  if (!memo->capacity || memo->collisions >= memo->capacity) {
    size_t next = memo->capacity ? memo->capacity * 2 : 256;
    if (next <= memo->limit) {
      struct mt_project_entry *slots = mt_try_alloc(next * sizeof(*slots), 1);
      if (slots) {
        for (size_t i = 0; i < memo->capacity; ++i) {
          struct mt_project_entry entry = memo->slots[i];
          if (!entry.used)
            continue;
          size_t pos = mt_project_hash(entry.key) & (next - 1);
          if (slots[pos].used)
            mt_unpin(slots[pos].result);
          slots[pos] = entry;
        }
        mt_free(memo->slots);
        memo->slots = slots;
        memo->capacity = next;
        memo->collisions = 0;
      } else
        memo->limit = memo->capacity;
    }
  }
  if (!memo->capacity)
    return;
  struct mt_project_entry *entry = &memo->slots[mt_project_hash(key) & (memo->capacity - 1)];
  if (entry->used) {
    ++memo->collisions;
    mt_unpin(entry->result);
  }
  *entry = (struct mt_project_entry){.key = key, .result = mt_copy(value), .used = 1};
}
static int mt_project_top(mt_bdd root) {
  return root.i == binary ? robdd_var(root.r.binary) : table_top(root.r.table);
}
static int mt_project_zero(mt_bdd root) {
  return root.i == table && !root.r.table;
}
static int mt_project_one(mt_bdd root) {
  return root.i == table && root.r.table == UINT64_MAX;
}
static void mt_project_children(mt_bdd root, int var, mt_bdd *high, mt_bdd *low) {
  if (mt_project_top(root) == var)
    logical_children(root, high, low);
  else
    *high = *low = root;
}
static int mt_project_cube(struct mt_context *ctx, mt_bdd cube, uint64_t *mask,
                           uint64_t *values, unsigned *count, unsigned *words) {
  *count = 0;
  *words = 0;
  while (!mt_project_one(cube)) {
    mt_safe();
    int var = mt_project_top(cube);
    if (atomic_load(&ctx->failed) || var < 0 || !mt_selected(ctx, var))
      return 0;
    mt_bdd high, low;
    logical_children(cube, &high, &low);
    int fixed = mt_project_zero(low);
    if (!fixed && !mt_project_zero(high))
      return 0;
    mask[var / 64] |= UINT64_C(1) << (var % 64);
    if (fixed)
      values[var / 64] |= UINT64_C(1) << (var % 64);
    if ((unsigned)(var / 64 + 1) > *words)
      *words = var / 64 + 1;
    ++*count;
    cube = fixed ? high : low;
  }
  return 1;
}
static int mt_project_target(int var, const int *from, const int *to, size_t count) {
  size_t lo = 0, hi = count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (from[mid] < var)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo < count && from[lo] == var ? to[lo] : var;
}
struct mt_project_frame {
  mt_bdd a, b, cube, known, high;
  mt_bdd al, bl, next_cube, kl;
  struct mt_project_key key;
  struct mt_key persistent_key;
  int var, fixed, quantified, stage, cached, same_children;
};
static mt_bdd mt_fused_project(struct mt_context *ctx, mt_bdd a, mt_bdd b, mt_bdd cube,
                              mt_bdd known, const int *from, const int *to, size_t moves,
                              int persistent, int *unsupported) {
  size_t capacity = 64, depth = 1;
  struct mt_project_frame *stack = mt_alloc(capacity * sizeof(*stack));
  mt_bdd result = mt_table(0);
  if (!stack) {
    atomic_store(&ctx->failed, 1);
    return result;
  }
  struct mt_project_memo memo = {.reclaim = {.purge = mt_project_purge},
                                 .limit = mt.limit / 100 / sizeof(struct mt_project_entry)};
  if (memo.limit > 262144)
    memo.limit = 262144;
  mt_reclaimable_update(&memo.reclaim, 1);
  stack[0] = (struct mt_project_frame){.a = a, .b = b, .cube = cube, .known = known};
  while (depth && !atomic_load(&ctx->failed) && !*unsupported) {
    mt_safe();
    struct mt_project_frame *frame = &stack[depth - 1];
    struct mt_project_frame child;
    if (!frame->stage) {
      mt_bdd a = frame->a, b = frame->b, cube = frame->cube, known = frame->known;
      if (mt_project_zero(a) || mt_project_zero(b) || mt_project_one(known))
        goto zero;
      int va = mt_project_top(a), vb = mt_project_top(b);
      int highest = va > vb ? va : vb;
      int vc = mt_project_top(cube), vk = mt_project_top(known);
      if (highest < vc) highest = vc;
      if (highest < vk) highest = vk;
      if (!moves && highest <= 5) {
        result = mt_table(quantify_table68(a.r.table & b.r.table, (unsigned)ctx->vars[0] & 63) &
                          cube.r.table & ~known.r.table);
        goto finish;
      }
      if (highest < 0) {
        result = mt_table(a.r.table & b.r.table);
        goto finish;
      }
      if ((!moves || from[0] > highest) && mt_project_one(cube) &&
          ctx->minimum_selected > (unsigned)highest) {
        result = mt_apply(a, b, MT_CACHE_AND, ctx, 0);
        if (!mt_project_zero(known)) {
          mt_bdd filtered = mt_apply(result, mt_not(known), MT_CACHE_AND, ctx, 0);
          mt_unpin(result);
          result = filtered;
        }
        goto finish;
      }
      frame->key = mt_project_key(a, b, cube, known);
      if (persistent && vc <= (va > vb ? va : vb)) {
        frame->persistent_key = mt_key_make(a, b, MT_CACHE_ASSIGN);
        frame->cached = 2;
        if (mt_cache_find(&frame->persistent_key, &result))
          goto finish;
      } else {
        frame->cached = 1;
        if (mt_project_lookup(&memo, frame->key, &result))
          goto finish;
      }
      if (!mt_binary_step(ctx))
        break;
      mt_bdd ah, al, bh, bl, kh, kl, ch, cl;
      mt_project_children(a, highest, &ah, &al);
      mt_project_children(b, highest, &bh, &bl);
      mt_project_children(known, highest, &kh, &kl);
      frame->fixed = -1;
      frame->next_cube = cube;
      if (vc == highest) {
        logical_children(cube, &ch, &cl);
        frame->fixed = mt_project_zero(cl);
        frame->next_cube = frame->fixed ? ch : cl;
        kh = kl = frame->fixed ? kh : kl;
      }
      frame->quantified = mt_selected(ctx, highest);
      frame->var = highest;
      frame->al = al;
      frame->bl = bl;
      frame->kl = kl;
      frame->same_children = mt_eq(ah, al) && mt_eq(bh, bl) && mt_eq(kh, kl);
      frame->stage = 1;
      child = (struct mt_project_frame){.a = ah, .b = bh, .known = kh,
                                       .cube = frame->next_cube};
    } else if (frame->stage == 1) {
      frame->high = result;
      result = mt_table(0);
      frame->stage = 2;
      if (frame->quantified &&
          (frame->same_children || mt_project_one(frame->high))) {
        result = mt_copy(frame->high);
        continue;
      }
      child = (struct mt_project_frame){.a = frame->al, .b = frame->bl,
                                       .known = frame->kl, .cube = frame->next_cube};
    } else {
      mt_bdd high = frame->high, low = result;
      if (frame->quantified) {
        result = mt_not(mt_apply(mt_not(high), mt_not(low), MT_CACHE_AND, ctx, 0));
        if (frame->fixed >= 0) {
          mt_bdd assigned = mt_make(frame->var, frame->fixed ? result : mt_table(0),
                                    frame->fixed ? mt_table(0) : result, ctx);
          mt_unpin(result);
          result = assigned;
        }
      } else {
        int target = mt_project_target(frame->var, from, to, moves);
        if (mt_eq(high, low))
          result = mt_copy(high);
        else if (mt_project_top(high) >= target || mt_project_top(low) >= target) {
          *unsupported = 1;
          result = mt_table(0);
        } else
          result = mt_make(target, high, low, ctx);
      }
      mt_unpin(high);
      mt_unpin(low);
      if (!atomic_load(&ctx->failed) && !*unsupported) {
        if (frame->cached == 2)
          mt_cache_insert(&frame->persistent_key, result);
        else if (frame->cached == 1)
          mt_project_store(&memo, frame->key, result);
      }
      goto finish;
    }
    if (depth == capacity) {
      size_t next = capacity * 2;
      struct mt_project_frame *grown = mt_alloc_uninitialized(next * sizeof(*grown));
      if (!grown) {
        atomic_store(&ctx->failed, 1);
        break;
      }
      memcpy(grown, stack, depth * sizeof(*grown));
      mt_free(stack);
      stack = grown;
      capacity = next;
    }
    stack[depth++] = child;
    continue;
zero:
    result = mt_table(0);
finish:
    --depth;
  }
  if (atomic_load(&ctx->failed) || *unsupported) {
    mt_unpin(result);
    result = mt_table(0);
    for (size_t i = 0; i < depth; ++i)
      if (stack[i].stage == 2)
        mt_unpin(stack[i].high);
  }
  mt_reclaimable_update(&memo.reclaim, 0);
  mt_project_purge(&memo.reclaim);
  mt_free(stack);
  return result;
}
void *backend_68mt_project_assign(const void *a, const void *b, const void *assigned,
                                  const void *known, const int *vars, size_t n,
                                  int *unsupported) {
  *unsupported = 0;
  mt_bdd cube = *(const mt_bdd *)assigned, excluded = *(const mt_bdd *)known;
  int simple = mt_project_zero(excluded);
  atomic_fetch_add(simple ? &mt.assign_calls : &mt.assign_except_calls, 1);
  if (simple && mt_project_one(cube))
    return backend_68mt_bounded_exists(a, b, vars, n, 0);
  if (((const mt_bdd *)a)->i == table && ((const mt_bdd *)b)->i == table &&
      cube.i == table && excluded.i == table) {
    mt_enter();
    uint64_t bits = quantify_table68(((const mt_bdd *)a)->r.table & ((const mt_bdd *)b)->r.table,
                                     mt_low_mask(vars, n)) & cube.r.table & ~excluded.r.table;
    void *boxed = mt_box(mt_table(bits));
    atomic_fetch_add(&mt.operations, 1);
    mt_leave();
    return boxed;
  }
  int persistent = simple;
  if (persistent && !mt_deadline_lock(&mt.cache_context[MT_CACHE_ASSIGN - 1].entry_lock))
    return NULL;
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, vars, n);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  mt_bdd result = mt_table(0);
  uint64_t mask[1024] = {0}, values[1024] = {0};
  unsigned fixed, words;
  if (!mt_project_zero(cube) && !mt_project_one(excluded)) {
    if (!mt_project_cube(&ctx, cube, mask, values, &fixed, &words) ||
        (!persistent && fixed != n))
      *unsupported = 1;
    else {
      ctx.fixed_mask = mask;
      ctx.fixed_values = values;
      ctx.fixed_words = words;
      if (persistent)
        mt_cache_context_prepare(MT_CACHE_ASSIGN, &ctx);
      result = mt_fused_project(&ctx, *(const mt_bdd *)a, *(const mt_bdd *)b, cube, excluded,
                                NULL, NULL, 0, persistent, unsupported);
    }
  }
  void *boxed = NULL;
  if (!atomic_load(&ctx.failed) && !*unsupported) {
    boxed = mt_box(result);
    atomic_fetch_add(&mt.operations, 1);
  } else
    mt_unpin(result);
  mt_current_context = saved;
  mt_leave();
  if (persistent)
    pthread_mutex_unlock(&mt.cache_context[MT_CACHE_ASSIGN - 1].entry_lock);
  return boxed;
}
void *backend_68mt_project_rename(const void *a, const void *b, const int *vars, size_t n,
                                  const int *from, const int *to, size_t moves,
                                  unsigned work, int *unsupported) {
  *unsupported = 0;
  atomic_fetch_add(&mt.rename_calls, 1);
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, vars, n);
  ctx.limited = work != 0;
  atomic_store(&ctx.remaining, work);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  mt_bdd result = mt_fused_project(&ctx, *(const mt_bdd *)a, *(const mt_bdd *)b,
                                  mt_table(UINT64_MAX), mt_table(0), from, to, moves, 0,
                                  unsupported);
  void *boxed = NULL;
  if (!atomic_load(&ctx.failed) && !*unsupported) {
    boxed = mt_box(result);
    atomic_fetch_add(&mt.operations, 1);
  } else
    mt_unpin(result);
  mt_current_context = saved;
  mt_leave();
  return boxed;
}
