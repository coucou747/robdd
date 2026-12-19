/* Keep half the native stack for ordinary BDD recursion after borrowing a
   branch. This measures native frames, independently of BDD/task depth. */
static int mt_stack_available(void) {
  uintptr_t frame = (uintptr_t)__builtin_frame_address(0);
  size_t used = frame > mt_stack_anchor ? frame - mt_stack_anchor : mt_stack_anchor - frame;
  return !mt_stack_anchor || used < MT_STACK / 2;
}
static int mt_need_work(struct mt_context *ctx) {
#if MT_ADAPTIVE_SPLIT
  unsigned wanted = atomic_load_explicit(&mt.seeking, memory_order_relaxed);
  unsigned ready = ctx ? atomic_load_explicit(&ctx->tasks, memory_order_relaxed) : 0;
  return mt.workers > 1 && wanted > ready && mt_stack_available();
#else
  (void)ctx;
  return mt.workers > 1 && mt_current_depth <= mt.split_depth;
#endif
}
/* pool_lock covers queue publication and each worker's sleep predicate.
   Targeted roots retain cache/allocator affinity without waking other CPUs.
   Recursive work wakes an idle worker, preferring the lower CPU lanes. */
static void mt_wake_worker_locked(unsigned target) {
  if (!target) {
    for (unsigned i = 0; i < mt.workers; i++)
      if (mt.worker_wakes[i].sleeping) {
        target = i + 1;
        break;
      }
    if (!target)
      return;
  }
  struct mt_worker_wake *wake = &mt.worker_wakes[target - 1];
  wake->sleeping = 0;
  pthread_cond_signal(&wake->condition);
}
static void mt_wake_all_workers_locked(void) {
  for (unsigned i = 0; i < mt.worker_wakes_ready; i++)
    if (mt.worker_wakes[i].sleeping)
      mt_wake_worker_locked(i + 1);
}
static void mt_unqueue_task(struct mt_task *t) {
#if MT_ADAPTIVE_SPLIT
  if (!t->root) {
    unsigned previous = atomic_fetch_sub_explicit(&t->ctx->tasks, 1, memory_order_relaxed);
    assert(previous > 0);
  }
#else
  (void)t;
#endif
}
#if MT_JOIN_POLICY >= 3
/* pool_lock protects both registration and notification. A completion wakes
   its parent(s); new work wakes at most one eligible, not-yet-notified helper.
   Do not replace this with signal on a shared condition: that could leave the
   parent whose predicate became true asleep indefinitely. */
static void mt_notify_done_locked(struct mt_task *task) {
  for (struct mt_join_waiter *w = mt.waiters; w; w = w->next)
    if (w->task == task && !w->notified) {
      w->notified = 1;
      pthread_cond_signal(&w->condition);
    }
}
static void mt_notify_work_locked(struct mt_task *task) {
  for (struct mt_join_waiter *w = mt.waiters; w; w = w->next) {
    if (!w->notified && (w->task == task || (w->ctx == task->ctx && !task->root && w->can_help &&
                                             task->depth >= w->minimum_depth))) {
      w->notified = 1;
      pthread_cond_signal(&w->condition);
      break;
    }
  }
}
#endif
static void mt_execute(struct mt_task *t) {
#if MT_ADAPTIVE_SPLIT
  uintptr_t saved_anchor = mt_stack_anchor;
  if (!saved_anchor)
    mt_stack_anchor = (uintptr_t)__builtin_frame_address(0);
#endif
  if (t->walk) {
    struct mt_context *saved = mt_current_context;
    unsigned depth = mt_current_depth;
    mt_current_context = t->ctx;
    mt_current_depth = t->depth;
    t->result = t->walk(t->walk_context, t->a);
    mt_current_context = saved;
    mt_current_depth = depth;
  } else
    t->result = t->multi ? mt_multi(t->values, t->length, t->ctx, t->depth)
                         : mt_apply(t->a, t->b, t->op, t->ctx, t->depth);
  if (mt_worker_id)
    ++mt.worker_stats[mt_worker_id - 1].tasks;
  atomic_fetch_add_explicit(&mt.tasks, 1, memory_order_relaxed);
  unsigned root = t->root; /* task storage can disappear as soon as done is set */
#if !MT_ADAPTIVE_SPLIT
  if (!root) {
    unsigned previous = atomic_fetch_sub_explicit(&t->ctx->tasks, 1, memory_order_relaxed);
    assert(previous > 0);
  }
#endif
#if MT_ADAPTIVE_SPLIT
  mt_stack_anchor = saved_anchor;
#endif
  /* Task storage and its context may disappear immediately after done. */
#if MT_JOIN_POLICY >= 3
  /* Publish under the same lock as parking: neither completion nor new work
     can be lost between the joiner's predicate check and its actual sleep. */
  pthread_mutex_lock(&mt.pool_lock);
  atomic_store_explicit(&t->done, 1, memory_order_release);
  if (mt.join_waiters)
    mt_notify_done_locked(t);
  if (root)
    pthread_cond_broadcast(&mt.completion_cond);
  pthread_mutex_unlock(&mt.pool_lock);
#else
  atomic_store_explicit(&t->done, 1, memory_order_release);
  if (root) {
    pthread_mutex_lock(&mt.pool_lock);
    pthread_cond_broadcast(&mt.completion_cond);
    pthread_mutex_unlock(&mt.pool_lock);
  }
#endif
}
#if MT_ADAPTIVE_SPLIT
/* pool_lock is held; no allocation or graph traversal occurs here. */
static int mt_submit_locked(struct mt_task *task) {
  if (mt.queued >= mt.queue_cap ||
      atomic_load_explicit(&task->ctx->tasks, memory_order_relaxed) >= 4 * mt.workers)
    return 0;
  atomic_fetch_add_explicit(&task->ctx->tasks, 1, memory_order_relaxed);
  task->next = mt.queue;
  mt.queue = task;
  ++mt.queued;
  mt_wake_worker_locked(task->target);
#if MT_JOIN_POLICY >= 3
  if (mt.join_waiters)
    mt_notify_work_locked(task);
#endif
  return 1;
}
static int mt_submit(struct mt_task *task) {
  if (!mt_need_work(task->ctx))
    return 0;
#if MT_JOIN_POLICY == 4
  unsigned va = task->a.i == binary ? robdd_var(task->a.r.binary) : 5;
  unsigned vb = task->b.i == binary ? robdd_var(task->b.r.binary) : 5;
  task->priority = va > vb ? va : vb;
#endif
  pthread_mutex_lock(&mt.pool_lock);
  int accepted = atomic_load_explicit(&mt.seeking, memory_order_relaxed) >
                     atomic_load_explicit(&task->ctx->tasks, memory_order_relaxed) &&
                 mt_submit_locked(task);
  pthread_mutex_unlock(&mt.pool_lock);
  return accepted;
}
#else
static int mt_submit(struct mt_task *task) {
  if (mt.workers == 1 || task->depth > mt.split_depth)
    return 0;
  unsigned count = atomic_load_explicit(&task->ctx->tasks, memory_order_relaxed);
  do {
    if (count >= 4 * mt.workers)
      return 0;
  } while (!atomic_compare_exchange_weak_explicit(&task->ctx->tasks, &count, count + 1,
                                                  memory_order_relaxed, memory_order_relaxed));
  pthread_mutex_lock(&mt.pool_lock);
  if (mt.queued >= mt.queue_cap) {
    atomic_fetch_sub(&task->ctx->tasks, 1);
    pthread_mutex_unlock(&mt.pool_lock);
    return 0;
  }
#if MT_JOIN_POLICY == 4
  /* Save the priority while active: idle/parked workers must not traverse BDD
     operands outside the GC world when inspecting scheduling metadata. */
  unsigned va = task->a.i == binary ? robdd_var(task->a.r.binary) : 5;
  unsigned vb = task->b.i == binary ? robdd_var(task->b.r.binary) : 5;
  task->priority = va > vb ? va : vb;
#endif
  task->next = mt.queue;
  mt.queue = task;
  ++mt.queued;
  mt_wake_worker_locked(task->target);
#if MT_JOIN_POLICY >= 3
  if (mt.join_waiters)
    mt_notify_work_locked(task);
#endif
  pthread_mutex_unlock(&mt.pool_lock);
  return 1;
}
#endif
static struct mt_task *mt_pop(struct mt_context *ctx, unsigned depth) {
  pthread_mutex_lock(&mt.pool_lock);
  /* Help descendants of this operation only. Executing unrelated top-level
     jobs while joining can otherwise grow the native stack without bound. */
  struct mt_task **link = &mt.queue;
  while (*link && ((*link)->ctx != ctx || (*link)->depth <= depth))
    link = &(*link)->next;
  struct mt_task *t = *link;
  if (t) {
    *link = t->next;
    --mt.queued;
    mt_unqueue_task(t);
  }
  pthread_mutex_unlock(&mt.pool_lock);
  return t;
}
#if MT_JOIN_POLICY
static _Thread_local unsigned mt_join_help_depth;
/* Caller holds pool_lock; returns a link even when no task is eligible. */
static struct mt_task **mt_find_waited_locked(struct mt_task *waited) {
#if MT_JOIN_POLICY == 4
  struct mt_task **link = &mt.queue, **best = NULL;
  while (*link) {
    struct mt_task *candidate = *link;
    if (candidate->ctx == waited->ctx && !candidate->root &&
#if MT_ADAPTIVE_SPLIT
        mt_stack_available() &&
#else
        (mt_join_help_depth < 2 || candidate->depth >= waited->depth) &&
#endif
        (!best || candidate->priority < (*best)->priority))
      best = link;
    link = &candidate->next;
  }
  if (best)
    link = best;
#else
  /* Reclaim our own queued branch before helping a different one. Its parent
     frame stays alive until the result is published, just as for a local call. */
  struct mt_task **link = &mt.queue;
  while (*link && *link != waited)
    link = &(*link)->next;
  if (!*link) {
    link = &mt.queue;
    /* Borrow recursive work from this context, preserving root affinity.
       Adaptive builds use actual native stack headroom; legacy comparisons
       retain their former helper-count and increasing-depth restrictions. */
    while (*link && ((*link)->ctx != waited->ctx || (*link)->root ||
#if MT_ADAPTIVE_SPLIT
                     !mt_stack_available()))
      link = &(*link)->next;
#else
                     (mt_join_help_depth >= 2 && (*link)->depth < waited->depth)))
      link = &(*link)->next;
#endif
  }
#endif
  return link;
}
static struct mt_task *mt_pop_waited(struct mt_task *waited) {
  pthread_mutex_lock(&mt.pool_lock);
  struct mt_task **link = mt_find_waited_locked(waited);
  struct mt_task *t = *link;
  if (t) {
    *link = t->next;
    --mt.queued;
    mt_unqueue_task(t);
  }
  pthread_mutex_unlock(&mt.pool_lock);
  return t;
}
#endif
#if MT_JOIN_POLICY >= 3
static void mt_wait_progress(struct mt_task *t) {
  /* All intermediates remain pinned. A parked joiner traverses no graph and
     must not hold up the stop-the-world rendezvous while awaiting a worker. */
  if (mt_entered != 1) {
    mt_safe();
    struct timespec delay = {.tv_nsec = 50000};
    nanosleep(&delay, NULL);
    return;
  }
  struct mt_join_waiter waiter = {
      .task = t,
      .ctx = t->ctx,
      .condition = PTHREAD_COND_INITIALIZER,
#if MT_ADAPTIVE_SPLIT
      .can_help = mt_stack_available(),
#else
      .can_help = 1,
      .minimum_depth = mt_join_help_depth >= 2 ? t->depth : 0,
#endif
  };
  mt_leave();
  uint64_t park_count = 0, park_ns = 0;
  pthread_mutex_lock(&mt.pool_lock);
  waiter.next = mt.waiters;
  mt.waiters = &waiter;
  ++mt.join_waiters;
  while (!atomic_load_explicit(&t->done, memory_order_acquire) && !*mt_find_waited_locked(t)) {
#if MT_ADAPTIVE_SPLIT
    atomic_fetch_add_explicit(&mt.seeking, 1, memory_order_relaxed);
#endif
    waiter.notified = 0;
    uint64_t started = mt.metrics_enabled ? mt_now() : 0;
    pthread_cond_wait(&waiter.condition, &mt.pool_lock);
    if (mt.metrics_enabled) {
      ++park_count;
      park_ns += mt_now() - started;
    }
#if MT_ADAPTIVE_SPLIT
    atomic_fetch_sub_explicit(&mt.seeking, 1, memory_order_relaxed);
#endif
  }
  struct mt_join_waiter **link = &mt.waiters;
  while (*link != &waiter) {
    assert(*link);
    link = &(*link)->next;
  }
  *link = waiter.next;
  --mt.join_waiters;
  pthread_mutex_unlock(&mt.pool_lock);
  pthread_cond_destroy(&waiter.condition);
  mt_enter();
  mt_metric_add(MT_JOIN_PARKS, park_count);
  mt_metric_add(MT_JOIN_WAIT_NS, park_ns);
}
#endif
static void mt_join(struct mt_task *t) {
  mt_metric_add(MT_JOIN_CALLS, 1);
#if MT_JOIN_POLICY == 2
  unsigned idle = 0;
#endif
  while (!atomic_load_explicit(&t->done, memory_order_acquire)) {
    mt_safe();
#if MT_JOIN_POLICY
    struct mt_task *other = mt_pop_waited(t);
#else
    struct mt_task *other = mt_pop(t->ctx, t->depth - 1);
#endif
    if (other) {
      atomic_fetch_add(&mt.helped, 1);
#if MT_JOIN_POLICY
      ++mt_join_help_depth;
#endif
      mt_execute(other);
#if MT_JOIN_POLICY
      --mt_join_help_depth;
#endif
#if MT_JOIN_POLICY == 2
      idle = 0;
#endif
    }
#if MT_JOIN_POLICY == 2
    else if (idle++ < 8)
      sched_yield();
#endif
#if MT_JOIN_POLICY >= 3
    else
      mt_wait_progress(t);
#else
    else {
      struct timespec delay = {.tv_nsec = 50000};
      nanosleep(&delay, NULL);
    }
#endif
  }
}
static void *mt_worker(void *arg) {
  mt_worker_id = (unsigned)(uintptr_t)arg;
  for (;;) {
    /* Stay registered across consecutive jobs, but poll with no pool lock
       held so a collector/snapshot can always complete its rendezvous. */
    if (mt_entered)
      mt_safe();
    pthread_mutex_lock(&mt.pool_lock);
    struct mt_task **link;
    for (;;) {
      link = &mt.queue;
#if MT_JOIN_POLICY == 4
      struct mt_task **best = NULL;
      while (*link) {
        struct mt_task *candidate = *link;
        if ((!candidate->target || candidate->target == mt_worker_id) &&
            (!best || candidate->priority < (*best)->priority))
          best = link;
        link = &candidate->next;
      }
      if (best)
        link = best;
#else
      while (*link && (*link)->target && (*link)->target != mt_worker_id)
        link = &(*link)->next;
#endif
      if (*link || mt.stopping)
        break;
      if (mt_entered) {
        /* Leave outside pool_lock, then recheck before sleeping: a producer
           can publish in this interval and its notification must not be lost. */
        pthread_mutex_unlock(&mt.pool_lock);
        mt_leave();
        pthread_mutex_lock(&mt.pool_lock);
        continue;
      }
#if MT_ADAPTIVE_SPLIT
      atomic_fetch_add_explicit(&mt.seeking, 1, memory_order_relaxed);
#endif
      struct mt_activity *metrics =
          mt.metrics_enabled ? &mt.worker_metrics[mt_worker_id - 1] : NULL;
      if (metrics) {
        ++metrics->pool_waits;
        metrics->pool_wait_started = mt_now();
      }
      struct mt_worker_wake *wake = &mt.worker_wakes[mt_worker_id - 1];
      wake->sleeping = 1;
      pthread_cond_wait(&wake->condition, &mt.pool_lock);
      wake->sleeping = 0;
      if (metrics) {
        metrics->pool_wait_ns += mt_now() - metrics->pool_wait_started;
        metrics->pool_wait_started = 0;
      }
#if MT_ADAPTIVE_SPLIT
      atomic_fetch_sub_explicit(&mt.seeking, 1, memory_order_relaxed);
#endif
    }
    if (mt.stopping) {
      pthread_mutex_unlock(&mt.pool_lock);
      if (mt_entered)
        mt_leave();
      break;
    }
    struct mt_task *task = *link;
    *link = task->next;
    --mt.queued;
    mt_unqueue_task(task);
    pthread_mutex_unlock(&mt.pool_lock);
    if (!mt_entered)
      mt_enter();
    struct timespec begin, end;
    clock_gettime(CLOCK_THREAD_CPUTIME_ID, &begin);
    mt_execute(task);
    clock_gettime(CLOCK_THREAD_CPUTIME_ID, &end);
    mt.worker_stats[mt_worker_id - 1].cpu_ns +=
        (uint64_t)(end.tv_sec - begin.tv_sec) * 1000000000 + end.tv_nsec - begin.tv_nsec;
  }
  return NULL;
}
