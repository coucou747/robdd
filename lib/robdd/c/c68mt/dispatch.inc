/* Publish the complete batch before notifying its workers. Per-worker
   conditions preserve targeted affinity without a collective wakeup. */
static void mt_run_tasks(struct mt_task *tasks, unsigned count) {
  for (unsigned i = 0; i < count; i++) {
    tasks[i].root = 1;
    tasks[i].priority = 65536;
    atomic_init(&tasks[i].done, 0);
  }
  for (;;) {
    mt_safe();
    pthread_mutex_lock(&mt.pool_lock);
    if (mt.queued <= mt.queue_cap - count)
      break;
    pthread_mutex_unlock(&mt.pool_lock);
    struct timespec delay = {.tv_nsec = 50000};
    nanosleep(&delay, NULL);
  }
  struct mt_task **tail = &mt.queue;
  while (*tail)
    tail = &(*tail)->next;
  for (unsigned i = 0; i < count; i++) {
    *tail = &tasks[i];
    tail = &tasks[i].next;
  }
  *tail = NULL;
  mt.queued += count;
  for (unsigned i = 0; i < count; i++) {
    /* Preserve the binary-root dispatch policy; only multi-AND batches and
       explicitly targeted roots restrict their notifications. */
    if (!tasks[i].multi && !tasks[i].target)
      mt_wake_all_workers_locked();
    else
      mt_wake_worker_locked(tasks[i].target);
  }
  pthread_mutex_unlock(&mt.pool_lock);
  mt_leave();
  pthread_mutex_lock(&mt.pool_lock);
  for (unsigned i = 0; i < count; i++)
    while (!atomic_load_explicit(&tasks[i].done, memory_order_acquire))
      pthread_cond_wait(&mt.completion_cond, &mt.pool_lock);
  pthread_mutex_unlock(&mt.pool_lock);
  mt_enter();
}
static mt_bdd mt_run(struct mt_task *t) {
  mt_run_tasks(t, 1);
  atomic_fetch_add(&mt.operations, 1);
  return t->result;
}
struct mt_job {
  struct mt_context ctx;
  struct mt_task task;
};
static inline int mt_table_operands(const void *a, const void *b) {
  return ((const mt_bdd *)a)->i == table && ((const mt_bdd *)b)->i == table;
}
/* No task or context cache can be touched by two immediate operands. */
static void *mt_binary_tables(const void *a, const void *b, unsigned mask, unsigned moves,
                              int disjunction) {
  mt_enter();
  uint64_t left = ((const mt_bdd *)a)->r.table, right = ((const mt_bdd *)b)->r.table;
  uint64_t bits = disjunction ? left | right : project_table68(left & right, mask, moves);
  mt_metric_add(MT_PREFLIGHT_CALLS, 1);
  atomic_fetch_add(&mt.operations, 1);
  void *result = mt_box(mt_table(bits));
  mt_leave();
  return result;
}
static unsigned mt_low_mask(const int *vars, size_t n) {
  unsigned mask = 0;
  for (size_t i = 0; i < n; i++)
    if ((unsigned)vars[i] < 6)
      mask |= 1u << vars[i];
  return mask;
}
static void *mt_binary_native(const void *a, const void *b, const int *vars, size_t n, int op,
                              unsigned work, const uint64_t *flip) {
  mt_enter();
  mt_bdd left = *(const mt_bdd *)a, right = *(const mt_bdd *)b;
  if (op == 2) {
    left = mt_not(left);
    right = mt_not(right);
  }
  unsigned va = left.i == binary ? robdd_var(left.r.binary) : 5,
           vb = right.i == binary ? robdd_var(right.r.binary) : 5;
  unsigned top = va > vb ? va : vb;
  struct mt_context ctx;
  mt_context_init_below(&ctx, vars, n, top);
  mt_context_flip_below(&ctx, flip, top);
  ctx.limited = work != 0;
  atomic_store(&ctx.remaining, work);
  if ((op == MT_CACHE_EXISTS || op == MT_CACHE_EXISTS_FLIP) && mt_cache_binary_pair(left, right))
    mt_cache_context_prepare(op, &ctx);
  unsigned actual_op = op == 2 ? 0 : (unsigned)op;
  struct mt_key key;
  mt_bdd out;
  int failed;
  if (mt_apply_ready(left, right, &actual_op, &ctx, &key, &out)) {
    failed = atomic_load(&ctx.failed);
    atomic_fetch_add(&mt.operations, 1);
  } else if (va <= MT_PARALLEL_THRESHOLD && vb <= MT_PARALLEL_THRESHOLD) {
    out = mt_apply(left, right, actual_op, &ctx, 0);
    failed = atomic_load(&ctx.failed);
    atomic_fetch_add(&mt.operations, 1);
  } else {
    struct mt_job *job = mt_alloc(sizeof(*job));
    if (!job) {
      mt_leave();
      return NULL;
    }
    mt_context_init_below(&job->ctx, vars, n, top);
    mt_context_flip_below(&job->ctx, flip, top);
    job->ctx.limited = work != 0;
    atomic_store(&job->ctx.remaining, work);
    job->task = (struct mt_task){.a = left, .b = right, .op = actual_op, .ctx = &job->ctx};
    out = mt_run(&job->task);
    failed = atomic_load(&job->ctx.failed);
    mt_free(job);
  }
  if (op == 2)
    out = mt_not(out);
  void *boxed = NULL;
  if (!failed)
    boxed = mt_box(out);
  else
    mt_unpin(out);
  mt_leave();
  return boxed;
}
static void *mt_and_native(const void *a, const void *b) {
  if (mt_table_operands(a, b))
    return mt_binary_tables(a, b, 0, 0, 0);
  return mt_binary_native(a, b, NULL, 0, 0, 0, NULL);
}
static void *mt_or_native(const void *a, const void *b) {
  if (mt_table_operands(a, b))
    return mt_binary_tables(a, b, 0, 0, 1);
  return mt_binary_native(a, b, NULL, 0, 2, 0, NULL);
}
void *backend_68mt_bounded_exists(const void *a, const void *b, const int *vars, size_t n,
                                  unsigned work) {
  if (mt_table_operands(a, b))
    return mt_binary_tables(a, b, mt_low_mask(vars, n), 0, 0);
  if (work && !n)
    return mt_binary_native(a, b, NULL, 0, 0, work, NULL);
  /* Splitting a mixed pair preserves its table operand and cannot raise the
     other operand's root. The recursion cannot touch this context cache. */
  if (!mt_cache_binary_pair(*(const mt_bdd *)a, *(const mt_bdd *)b))
    return mt_binary_native(a, b, vars, n, MT_CACHE_EXISTS, work, NULL);
  /* One external AndExists at a time; its workers never take this lock.
     Waiting outside mt_enter also keeps blocked callers out of the GC world. */
  if (!mt_deadline_lock(&mt.cache_context[0].entry_lock))
    return NULL;
  void *out = mt_binary_native(a, b, vars, n, MT_CACHE_EXISTS, work, NULL);
  pthread_mutex_unlock(&mt.cache_context[0].entry_lock);
  return out;
}
void *backend_68mt_bounded_exists_flip(const void *a, const void *b, const int *vars, size_t n,
                               const uint64_t *flip, unsigned work) {
  if (work) atomic_fetch_add(&mt.bounded_flip_calls, 1);
  if (mt_table_operands(a, b))
    return mt_binary_tables(a, b, mt_low_mask(vars, n), flip ? (unsigned)flip[0] : 0, 0);
  if (!mt_cache_binary_pair(*(const mt_bdd *)a, *(const mt_bdd *)b))
    return mt_binary_native(a, b, vars, n, MT_CACHE_EXISTS_FLIP, work, flip);
  struct mt_cache_context *context = &mt.cache_context[MT_CACHE_EXISTS_FLIP - 1];
  if (!mt_deadline_lock(&context->entry_lock))
    return NULL;
  void *out = mt_binary_native(a, b, vars, n, MT_CACHE_EXISTS_FLIP, work, flip);
  pthread_mutex_unlock(&context->entry_lock);
  return out;
}
void *backend_68mt_exists_flip(const void *a, const void *b, const int *vars, size_t n,
                               const uint64_t *flip) {
  return backend_68mt_bounded_exists_flip(a, b, vars, n, flip, 0);
}
static void *mt_exists_native(const void *a, const void *b, const int *vars, size_t n) {
  return backend_68mt_bounded_exists(a, b, vars, n, 0);
}
static void *mt_multi_native(const void *const *values, size_t n) {
  /* C68's reducer takes an int and materializes compact robdd values. */
  if (!n || n > (size_t)INT_MAX || n > SIZE_MAX / sizeof(robdd))
    return NULL;
  mt_enter();
  /* A single operand needs neither reduction nor pool work. */
  if (n == 1) {
    void *boxed = mt_box(mt_copy(*(const mt_bdd *)values[0]));
    atomic_fetch_add(&mt.operations, 1);
    mt_leave();
    return boxed;
  }
  /* One useful partition needs no heap job, pointer copy or partial arrays.
     The synchronous join keeps these descriptors and borrowed inputs alive. */
  if (n < 4 || mt.workers == 1) {
    struct mt_context ctx;
    mt_context_init(&ctx, NULL, 0);
    struct mt_task task = {.multi = 1, .target = 1, .values = values, .length = n, .ctx = &ctx};
    mt_run_tasks(&task, 1);
    void *boxed = NULL;
    if (!atomic_load(&ctx.failed))
      boxed = mt_box(task.result);
    else
      mt_unpin(task.result);
    atomic_fetch_add(&mt.operations, 1);
    mt_leave();
    return boxed;
  }
  struct mt_job *job = mt_alloc(sizeof(*job));
  struct mt_task *tasks = NULL;
  const void **copy = NULL, **pointers = NULL;
  mt_bdd *partials = NULL;
  void *boxed = NULL;
  if (!job)
    goto cleanup;
  mt_context_init(&job->ctx, NULL, 0);
  unsigned capacity = (unsigned)(n / 2 < mt.workers ? n / 2 : mt.workers);
  tasks = mt_alloc(capacity * sizeof(*tasks));
  copy = mt_alloc(n * sizeof(*copy));
  pointers = mt_alloc(capacity * sizeof(*pointers));
  partials = mt_alloc(2 * capacity * sizeof(*partials));
  if (!tasks || !copy || !pointers || !partials)
    goto cleanup;
  memcpy(copy, values, n * sizeof(*copy));
  const void *const *input = copy;
  size_t count = n;
  unsigned source = 0, owned = 0;
  for (;;) {
    /* Every published partition has at least two operands. Keep the final
       reduction on a worker too: its allocator has local slots and UIDs. */
    unsigned groups = (unsigned)(count / 2 < capacity ? count / 2 : capacity);
    if (!groups)
      groups = 1;
    size_t offset = 0;
    for (unsigned i = 0; i < groups; i++) {
      size_t length = count / groups + (i < count % groups);
      tasks[i] = (struct mt_task){.multi = 1,
                                  .target = i + 1,
                                  .values = input + offset,
                                  .length = length,
                                  .ctx = &job->ctx};
      offset += length;
    }
    mt_run_tasks(tasks, groups);
    if (owned)
      for (size_t i = 0; i < count; i++)
        mt_unpin(partials[source * capacity + i]);
    if (atomic_load(&job->ctx.failed)) {
      for (unsigned i = 0; i < groups; i++)
        mt_unpin(tasks[i].result);
      break;
    }
    unsigned destination = 1 - source;
    for (unsigned i = 0; i < groups; i++) {
      partials[destination * capacity + i] = tasks[i].result;
      pointers[i] = &partials[destination * capacity + i];
    }
    if (groups == 1) {
      boxed = mt_box(partials[destination * capacity]);
      break;
    }
    input = pointers;
    count = groups;
    source = destination;
    owned = 1;
  }
  atomic_fetch_add(&mt.operations, 1);
cleanup:
  mt_free(partials);
  mt_free(pointers);
  mt_free(copy);
  mt_free(tasks);
  mt_free(job);
  mt_leave();
  return boxed;
}
static mt_bdd mt_flip_rec(mt_bdd a, struct mt_context *ctx) {
  struct mt_context *saved = mt_current_context;
  mt_current_context = ctx;
  mt_bdd out = polarity_flip_rec68(a);
  mt_current_context = saved;
  return out;
}
static void *mt_flip_native(const void *a, const int *vars, size_t n) {
  if (!mt_deadline_lock(&mt.cache_context[1].entry_lock))
    return NULL;
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, vars, n);
  mt_cache_context_prepare(2, &ctx);
  mt_bdd out = mt_flip_rec(*(const mt_bdd *)a, &ctx);
  void *boxed = NULL;
  if (!atomic_load(&ctx.failed))
    boxed = mt_box(out);
  else
    mt_unpin(out);
  mt_leave();
  pthread_mutex_unlock(&mt.cache_context[1].entry_lock);
  return boxed;
}
/* The transformations below are copied from backend_68.c. Only context,
   safepoints and allocation wrappers differ for the shared manager. */

/* One prepared context and cache generation for the entire source batch. */
size_t backend_68mt_exists_many_bounded(const void *root, const void *const *sources, size_t count,
                             const int *vars, size_t nvars, void **results, unsigned work) {
  if (!count)
    return 0;
  atomic_fetch_add(&mt.batch_calls, 1);
  atomic_fetch_add(&mt.batch_sources, count);
  for (size_t i = 0; i < count; ++i)
    results[i] = NULL;
  int contextual = 0;
  if (nvars)
    for (size_t i = 0; i < count && !contextual; ++i)
      contextual = mt_cache_binary_pair(*(const mt_bdd *)root, *(const mt_bdd *)sources[i]);
  if (contextual)
    if (!mt_deadline_lock(&mt.cache_context[MT_CACHE_EXISTS - 1].entry_lock))
      return 0;
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, vars, nvars);
  if (contextual)
    mt_cache_context_prepare(MT_CACHE_EXISTS, &ctx);
  size_t completed = 0;
  for (; completed < count; ++completed) {
    mt_safe();
    if (mt_deadline_expired(ctx.deadline, 1)) break;
    ctx.limited = work != 0;
    atomic_store(&ctx.remaining, work);
    mt_bdd a = *(const mt_bdd *)root, b = *(const mt_bdd *)sources[completed], value;
    unsigned op = nvars ? MT_CACHE_EXISTS : MT_CACHE_AND;
    struct mt_key key;
    unsigned va = a.i == binary ? robdd_var(a.r.binary) : 5;
    unsigned vb = b.i == binary ? robdd_var(b.r.binary) : 5;
    if (!mt_apply_ready(a, b, &op, &ctx, &key, &value)) {
      if (mt_entered > 1 || (va <= MT_PARALLEL_THRESHOLD && vb <= MT_PARALLEL_THRESHOLD)) {
        value = mt_apply(a, b, op, &ctx, 0);
        atomic_fetch_add(&mt.operations, 1);
      } else {
        struct mt_task task = {.a = a, .b = b, .op = op, .ctx = &ctx};
        value = mt_run(&task);
      }
    } else
      atomic_fetch_add(&mt.operations, 1);
    if (atomic_load(&ctx.failed)) {
      mt_unpin(value);
      break;
    }
    results[completed] = mt_box(value);
    if (!results[completed])
      break;
  }
  mt_leave();
  if (contextual)
    pthread_mutex_unlock(&mt.cache_context[MT_CACHE_EXISTS - 1].entry_lock);
  return completed;
}
int backend_68mt_exists_many(const void *root, const void *const *sources, size_t count,
                             const int *vars, size_t nvars, void **results) {
  size_t completed=backend_68mt_exists_many_bounded(root, sources, count, vars, nvars, results, 0);
  if (completed==count)
    return 1;
  for (size_t i=0; i<completed; ++i) {
    mt_destroy(results[i]);
    results[i]=NULL;
  }
  return 0;
}
