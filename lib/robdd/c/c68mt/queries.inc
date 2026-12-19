#include "c68mt/wide.inc"
#include "c68mt/walk.inc"
#include "c68mt/exact.inc"

static int mt_rename_impl(const void *root, const int *from, const int *to, size_t n, void **out,
                          int **support, size_t *support_count) {
  int wide =
      ((const mt_bdd *)root)->i == binary && robdd_var(((const mt_bdd *)root)->r.binary) > 255;
  for (size_t i = 0; i < n; ++i)
    wide |= to[i] > 255;
  if (wide)
    return mt_wide_rename(root, from, to, n, out, support, support_count);
  struct mt_walk_job job = {.ctx = mt_current_context, .mode = MT_WALK_SUPPORT};
  atomic_init(&job.error, 0);
  for (unsigned i = 0; i < 256; i++)
    job.map[i] = (int)i;
  for (size_t i = 0; i < n; i++) {
    if (to[i] < 0 || to[i] > 255 || (i && from[i - 1] >= from[i]))
      return 2;
    if (from[i] >= 0 && from[i] < 256)
      job.map[from[i]] = to[i];
  }
  mt_bdd value = *(const mt_bdd *)root, result;
  uint64_t bits[4] = {0};
  if (value.i == table)
    bits[0] = mt_walk_leaf_support(value.r.table);
  else {
    if (mt_walk_cache_init(&job, MT_WALK_SUPPORT)) {
      (void)mt_walk_run(&job, value);
      for (unsigned lane = 0; lane <= mt.workers; lane++)
        for (unsigned k = 0; k < 4; k++)
          bits[k] |= job.cache.lanes[lane].support[k];
    }
    mt_walk_cache_clear(&job.cache);
    if (atomic_load(&job.ctx->failed))
      return 1;
  }
  int indices[256], previous = -1, changed = 0;
  size_t count = 0;
  for (unsigned i = 0; i < 256; i++)
    if (bits[i / 64] & (UINT64_C(1) << (i % 64))) {
      if (job.map[i] <= previous)
        return 2;
      previous = job.map[i];
      indices[count++] = (int)i;
      changed |= job.map[i] != (int)i;
    }
  if (!changed)
    result = mt_copy(value);
  else {
    job.mode = MT_WALK_RENAME;
    result = mt_table(0);
    if (mt_walk_cache_init(&job, MT_WALK_RENAME))
      result = mt_walk_run(&job, value);
    mt_walk_cache_clear(&job.cache);
    if (atomic_load(&job.ctx->failed)) {
      mt_unpin(result);
      return 1;
    }
  }
  int *original = count ? mt_alloc_uninitialized(count * sizeof(*original)) : NULL;
  if (count && !original) {
    mt_unpin(result);
    return 1;
  }
  if (count)
    memcpy(original, indices, count * sizeof(*original));
  void *boxed = mt_box(result);
  if (!boxed) {
    mt_free(original);
    return 1;
  }
  *out = boxed;
  *support = original;
  *support_count = count;
  return 0;
}

void *backend_68mt_swap_adjacent(const void *root) {
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  struct mt_walk_job job = {.ctx = &ctx, .mode = MT_WALK_SWAP};
  atomic_init(&job.error, 0);
  mt_bdd result = mt_table(0);
  mt_bdd input = *(const mt_bdd *)root;
  if (input.i == binary && robdd_var(input.r.binary) > 255) {
    struct mt_wide_job wide = {.mode = MT_WIDE_SWAP};
    result = mt_wide_visit(&wide, input);
  } else if (mt_walk_cache_init(&job, MT_WALK_SWAP))
    result = mt_walk_run(&job, *(const mt_bdd *)root);
  mt_walk_cache_clear(&job.cache);
  void *out = NULL;
  if (!atomic_load(&ctx.failed))
    out = mt_box(result);
  else
    mt_unpin(result);
  mt_current_context = saved;
  mt_leave();
  return out;
}

static void *mt_remove_native(const void *root, const int *vars, size_t n) {
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  mt_bdd input = *(const mt_bdd *)root;
  void *out;
  if (input.i == binary && robdd_var(input.r.binary) > 255) {
    struct mt_wide_job wide = {.mode = MT_WIDE_REMOVE,
                               .transform = {.remove_indices = vars, .remove_count = n}};
    mt_bdd result = mt_wide_visit(&wide, input);
    if (!atomic_load(&ctx.failed))
      out = mt_box(result);
    else {
      mt_unpin(result);
      out = NULL;
    }
  } else
    out = mt_remove_impl(root, vars, n);
  mt_current_context = saved;
  mt_leave();
  return out;
}
static int mt_rename_native(const void *root, const int *from, const int *to, size_t n, void **out,
                            int **support, size_t *count) {
  *out = NULL;
  *support = NULL;
  *count = 0;
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  int result = mt_rename_impl(root, from, to, n, out, support, count);
  mt_current_context = saved;
  mt_leave();
  return result;
}
static void mt_free_support(int *p) {
  mt_enter();
  mt_free(p);
  mt_leave();
}
/* Same domain and modulo-64 arithmetic as C68, with a per-call shared memo. */
static enum robdd_count_status mt_count_native(const void *root, const int *vars, size_t nvars,
                                               uintptr_t *out) {
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  mt_bdd input = *(const mt_bdd *)root;
  if (input.i == binary && robdd_var(input.r.binary) > 255) {
    struct mt_wide_job wide = {.mode = MT_WIDE_COUNT, .domain = vars, .domain_count = nvars};
    mt_bdd count = mt_wide_visit(&wide, input);
    enum robdd_count_status status = wide.status;
    if (atomic_load(&ctx.failed) && status == COUNT_OK)
      status = COUNT_OUT_OF_MEMORY;
    if (status == COUNT_OK)
      *out = (uintptr_t)count_shift68(
          count.r.table, nvars - mt_wide_level(&wide, robdd_var(input.r.binary), NULL));
    mt_current_context = saved;
    mt_leave();
    return status;
  }
  struct mt_walk_job job = {.ctx = &ctx, .mode = MT_WALK_COUNT};
  atomic_init(&job.error, 0);
  size_t remaining = nvars;
  for (unsigned v = 0; v < 256; v++) {
    if (remaining && vars[remaining - 1] == (int)v) {
      job.domain.present[v] = 1;
      --remaining;
    }
    job.domain.levels[v] = nvars - remaining;
  }
  mt_bdd value = *(const mt_bdd *)root, result = mt_table(0);
  if (value.i == table)
    (void)mt_walk_ready(&job, value, &result);
  else if (!job.domain.present[robdd_var(value.r.binary)])
    mt_walk_fail(&job, COUNT_MISSING_VARIABLE);
  else {
    if (mt_walk_cache_init(&job, MT_WALK_COUNT))
      result = mt_walk_run(&job, value);
    mt_walk_cache_clear(&job.cache);
  }
  enum robdd_count_status status = COUNT_OK;
  if (atomic_load(&ctx.failed)) {
    int error = atomic_load(&job.error);
    status = error ? error : COUNT_OUT_OF_MEMORY;
  } else {
    unsigned top = value.i == table ? 5 : robdd_var(value.r.binary);
    *out = (uintptr_t)count_shift68(result.r.table, nvars - job.domain.levels[top]);
  }
  mt_current_context = saved;
  mt_leave();
  return status;
}

enum robdd_count_status backend_68mt_count_nodes(const void *root, uintptr_t *out) {
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  mt_bdd input = *(const mt_bdd *)root;
  if (input.i == binary && robdd_var(input.r.binary) > 255) {
    struct mt_wide_job wide = {.mode = MT_WIDE_SUPPORT};
    (void)mt_wide_visit(&wide, input);
    enum robdd_count_status status = atomic_load(&ctx.failed) ? COUNT_OUT_OF_MEMORY : COUNT_OK;
    if (status == COUNT_OK)
      *out = wide.nodes;
    mt_current_context = saved;
    mt_leave();
    return status;
  }
  struct mt_walk_job job = {.ctx = &ctx, .mode = MT_WALK_NODES};
  atomic_init(&job.error, 0);
  mt_bdd value = *(const mt_bdd *)root;
  uintptr_t total = 0;
  if (value.i == binary) {
    if (mt_walk_cache_init(&job, MT_WALK_NODES)) {
      (void)mt_walk_run(&job, value);
      for (unsigned i = 0; i <= mt.workers; i++)
        total += job.cache.lanes[i].node_count;
    }
    mt_walk_cache_clear(&job.cache);
  }
  enum robdd_count_status status = atomic_load(&ctx.failed) ? COUNT_OUT_OF_MEMORY : COUNT_OK;
  if (status == COUNT_OK)
    *out = total;
  mt_current_context = saved;
  mt_leave();
  return status;
}

void *backend_68mt_restrict(const void *root, const int *vars, const int *values, size_t n) {
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  struct mt_wide_job job = {
      .mode = MT_WIDE_RESTRICT,
      .transform = {.from_indices = vars, .to_indices = values, .rename_count = n}};
  mt_bdd result = mt_wide_visit(&job, *(const mt_bdd *)root);
  void *out = NULL;
  if (!atomic_load(&ctx.failed))
    out = mt_box(result);
  else
    mt_unpin(result);
  mt_current_context = saved;
  mt_leave();
  return out;
}
